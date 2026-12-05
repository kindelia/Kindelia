// Exec
// ====
//
// The run of one transaction's body. The types, each action's rule and
// price, and when a body fails: SPEC.md, section 8.
//
//   IO S = Done(stat : S, retr : Data)         -(stat, retr)
//        | Exec(actn : Actn, stat : S)         +(actn, stat)
//
//   main : S & Hash & U64 & U64 & Data → IO S
//          (stat, from, coin, height, argm)
//
// A main is a pure function. To act, it returns Exec: the node does the
// action and calls the same main again, with the state it left and the
// action's answer as argm. Done ends it. The body's main starts from the
// state -$ and is called by its own account; a contract's main starts from
// its stored state, and what Done leaves is stored.
//
//   Defn(code)                    adds a file's definitions to the Book;
//                                 answers the number of the first. The
//                                 code is the file's bytes, 8 a number,
//                                 the low byte first, zeros after its end;
//                                 it costs a cell of size per 2 numbers,
//                                 2 per entry, 1 per type written. The
//                                 body that asks does not see them: it
//                                 was loaded before
//   Inst(main, init, salt, argm)  makes a contract of state init(argm), at
//                                 the address H(maker, salt); answers it.
//                                 An account there becomes the contract
//   Send(addr, coin, argm)        moves coin to addr; if a contract is
//                                 there, runs its main to its Done, and
//                                 answers what it returned
//   Hash(data)                    answers SHA3-256 of the numbers' bytes
//
// While a contract's main waits for an answer, the contract is BUSY: a
// Send to it fails, so a contract never runs inside itself. A body that
// fails (no work, stack or size left, no coin, a missing arm, a bad
// action) leaves the state as it was before it; its fee stays paid.
//
// The Tx's work pays, beside the run's own counts, for what the node does:
// each call of a main and each action, before it is done; each node of
// the map that an action's walks met, with the next call; each file that
// the Tx reaches, once (the Book keeps no code: it is made for the Tx);
// and, after the body's Done, each new cell of the state that it leaves
// (val_pay), before its size is asked. A Tx spends the larger of that
// work and of what its cold reads count (NanoBend's far rule).

// Types
// -----

// A main that is running or waits for an answer: whose it is (`self`, the
// sender or a contract), who called it, the type of its IO, and, of a
// contract, its Book number, its coin, and the state its last Exec left.
typedef struct {
  Hash self;
  Hash from;
  u32  retn;
  u64  main;
  u64  coin;
  Val  stat;
} Call;

// One body's run: the state it changes, the work left, the cells of what
// it added to the Book, the mains waiting (the body's first), where the
// body's own main starts, and why it failed.
typedef struct {
  Val*  root;
  u64   height;
  u64   work;
  u64   code;
  Call* calls;
  u32   depth;
  u32   room;
  u8*   entry;
  char  why[160];
} Exec;

// What an action comes to: it failed, it has an answer, or it entered a
// contract's main, whose IO is to follow.
enum { FAIL, ANSWER, CALLED };

// Constants
// ---------

// The work of what the node does for a body: each call of a main, and each
// action; of Hash, per number read; and each node of the state's map that
// an action's walks meet, as any address can be sent to, the deepest too.
// A Defn loads its file, so it costs what reaching that file costs
// (NanoBend's REACH_WORK, and REACH_BYTE a byte).
// Each price covers the time of its step on a state of a million accounts,
// at the pace of plain work or near it: a block full of any one step
// takes less than a second.
#define WORK_CALL ((u64)1 << 10)
#define WORK_INST ((u64)1 << 13)
#define WORK_SEND ((u64)1 << 12)
#define WORK_NODE ((u64)1 << 7)
#define WORK_HASH ((u64)1 << 8)

// Exec
// ----

static u32 exec_fail(Exec* e, const char* fmt, ...) {
  va_list ap;
  va_start(ap, fmt);
  vsnprintf(e->why, sizeof e->why, fmt, ap);
  va_end(ap);
  return FAIL;
}

static u32 exec_pay(Exec* e, u64 work) {
  if (e->work < work) {
    exec_fail(e, "out of work");
    return 0;
  }
  e->work -= work;
  return 1;
}

// The Book keeps no code: a body's code, and that of each file that it or
// a main or an init of its Tx calls into, is made for the Tx, and paid for
// from its work (NanoBend's reach), each file once.

// Where the code of the Book's entry n starts, its file reached with the
// work left: NULL if that ends (WHY).
static u8* exec_code(Exec* e, u64 n) {
  FUEL = e->work;
  u8* code = def_code(n);
  e->work = FUEL;
  return code;
}

// Runs the code at `code` (NULL: not reached) on arg, with the work left:
// its value in *out.
static u32 exec_run(Exec* e, u8* code, Val arg, Val* out) {
  FUEL = e->work;
  u32 ok = code && fun_call(code, arg, out);
  e->work = FUEL;
  return ok;
}

// Calls the main of c on (stat, from, coin, height, argm): its IO in *io.
// With it are paid the nodes that the map's walks met since the last call.
static u32 exec_call(Exec* e, Call* c, Val stat, u64 coin, Val argm, Val* io) {
  if (!exec_pay(e, WORK_CALL + MET * WORK_NODE)) {
    return 0;
  }
  MET = 0;
  u8*  code = c == e->calls ? e->entry : exec_code(e, c->main);
  Val  arg  = val_pair(coin, val_pair(e->height, argm));
  arg = val_pair(stat, val_pair(hash_val(c->from), arg));
  if (!exec_run(e, code, arg, io)) {
    return exec_fail(e, "%s", WHY);
  }
  return 1;
}

// Takes a list apart into b, paying `price` per number: 0 if work ends.
static u32 exec_data(Exec* e, Val v, Bytes* b, u64 price) {
  u64 n;
  while (val_side(&v, TYPE_DATA)) {
    if (!exec_pay(e, price)) {
      return 0;
    }
    val_open(v, TYPES[TYPE_DATA].b, &n, &v);
    bytes_push_u64(b, n);
  }
  return 1;
}

// Defn: the file is loaded and kept.
static u32 exec_defn(Exec* e, Val code, Val* answer) {
  Bytes text = {0};
  Mark  was  = book_mark();
  u64   from = was.book;
  if (!exec_pay(e, REACH_WORK) || !exec_data(e, code, &text, 8 * REACH_BYTE)) {
    bytes_free(&text);
    return FAIL;
  }
  bytes_push(&text, "", 1);
  u32 ok = vm_keep((char*)text.data);
  e->code += defn_cells(text.size / 8, was);
  bytes_free(&text);
  if (!ok) {
    return exec_fail(e, "Defn: %s", WHY);
  }
  *answer = data_val(&from, 1);
  return ANSWER;
}

// Inst: (main, init, salt, argm), of type t. An account at the address
// is of no wallet: it came of Sends to the address before its contract,
// which takes its coin.
static u32 exec_inst(Exec* e, Val v, u32 t, Val* answer) {
  Call* c = &e->calls[e->depth - 1];
  u64   numb[3];
  u32   stat;
  Val   first;
  for (u32 i = 0; i < 3; i++) {
    val_open(v, t, &numb[i], &v);
    t = TYPES[t].b;
  }
  if (!exec_pay(e, WORK_INST)) {
    return FAIL;
  }
  if (numb[0] >= BOOK_LEN || numb[1] >= BOOK_LEN) {
    return exec_fail(e, "Inst: the Book has no such entry");
  }
  if (!def_main(BOOK[numb[0]], &stat) || !def_init(BOOK[numb[1]], stat)) {
    return exec_fail(e, "Inst: not a main and the init of its state");
  }
  Hash  addr = hash_with(c->self, numb[2]);
  Entry at   = state_get(*e->root, addr);
  if (at.kind == CONT || at.kind == BUSY) {
    return exec_fail(e, "Inst: the address is taken");
  }
  if (!exec_run(e, exec_code(e, numb[1]), v, &first)) {
    return exec_fail(e, "Inst: %s", WHY);
  }
  state_put(e->root, addr, (Entry){CONT, {{0}}, at.coin, numb[0], first});
  u64 numbers[4];
  for (u32 i = 0; i < 4; i++) {
    numbers[i] = hash_numb(addr, i);
  }
  *answer = data_val(numbers, 4);
  return ANSWER;
}

// Send: (addr, coin, argm), of type t. To a contract, its main is called:
// its IO goes in *out, and the answer comes when it is Done.
static u32 exec_send(Exec* e, Val v, u32 t, Val* out) {
  Call* c = &e->calls[e->depth - 1];
  Val   a;
  u64   coin;
  val_open(v, t, &a, &v);
  val_open(v, TYPES[t].b, &coin, &v);
  Hash addr = val_hash(a);
  if (!exec_pay(e, WORK_SEND)) {
    return FAIL;
  }
  if (e->depth == 1) {
    Entry self = state_get(*e->root, c->self);
    if (self.coin < coin) {
      return exec_fail(e, "Send: not enough coin");
    }
    self.coin -= coin;
    state_put(e->root, c->self, self);
  } else {
    if (c->coin < coin) {
      return exec_fail(e, "Send: not enough coin");
    }
    c->coin -= coin;
  }
  Entry to = state_get(*e->root, addr);
  switch (to.kind) {
    case NONE:
      to = (Entry){USER, addr, 0, 0, 0};
      // falls through
    case USER:
      to.coin += coin;
      state_put(e->root, addr, to);
      val_drop(v, TYPE_DATA);
      *out = data_val(NULL, 0);
      return ANSWER;
    case CONT:
      to = state_take(e->root, addr);
      if (e->depth == e->room) {
        e->room  = 2 * e->room;
        e->calls = realloc(e->calls, e->room * sizeof *e->calls);
      }
      Call* into = &e->calls[e->depth++];
      Hash  from = e->calls[e->depth - 2].self;
      *into = (Call){addr, from, BOOK[to.main].ret, to.main, to.coin + coin, 0};
      return exec_call(e, into, to.stat, coin, v, out) ? CALLED : FAIL;
    default:
      return exec_fail(e, "Send: the contract is waiting");
  }
}

// Hash: the list's numbers, 8 bytes each.
static u32 exec_hash(Exec* e, Val data, Val* answer) {
  Bytes b = {0};
  if (!exec_data(e, data, &b, WORK_HASH)) {
    bytes_free(&b);
    return FAIL;
  }
  Hash h = hash_of(b.data, b.size);
  bytes_free(&b);
  u64 numbers[4];
  for (u32 i = 0; i < 4; i++) {
    numbers[i] = hash_numb(h, i);
  }
  *answer = data_val(numbers, 4);
  return ANSWER;
}

// Does the action that the last main asked for: in *out its answer, or the
// IO of the contract's main that it entered.
static u32 exec_actn(Exec* e, Val actn, Val* out) {
  u32 t = TYPE_ACTN;
  if (!val_side(&actn, t)) {
    return exec_defn(e, actn, out);
  }
  t = TYPES[t].b;
  if (!val_side(&actn, t)) {
    return exec_inst(e, actn, TYPES[t].a, out);
  }
  t = TYPES[t].b;
  if (!val_side(&actn, t)) {
    return exec_send(e, actn, TYPES[t].a, out);
  }
  return exec_hash(e, actn, out);
}

// Follows the IO of the last main, and of each main that it leads to,
// until the body's own is Done: 1, or 0 if anything failed.
static u32 exec_loop(Exec* e, Val io) {
  for (;;) {
    Call* c    = &e->calls[e->depth - 1];
    u32   done = TYPES[c->retn].a;
    Val   actn;
    Val   stat;
    Val   answer;
    if (val_side(&io, c->retn)) {
      val_open(io, TYPES[c->retn].b, &actn, &c->stat);
      u32 way = exec_actn(e, actn, &answer);
      if (way == FAIL) {
        return 0;
      }
      if (way == CALLED) {
        io = answer;
        continue;
      }
    } else {
      val_open(io, done, &stat, &answer);
      if (e->depth == 1) {
        val_drop(stat, TYPES[done].a);
        val_drop(answer, TYPE_DATA);
        return 1;
      }
      state_put(e->root, c->self, (Entry){CONT, {{0}}, c->coin, c->main, stat});
      e->depth--;
    }
    c = &e->calls[e->depth - 1];
    if (!exec_call(e, c, c->stat, 0, answer, &io)) {
      return 0;
    }
  }
}

// Tx
// --

// Whether S is a body's state: ⊤ | K, to start from -$.
static u32 type_body(u32 stat) {
  return TYPES[stat].tag == SUM && TYPES[TYPES[stat].a].tag == TOP;
}

// Applies tx to the state at *root, a kept value that the caller holds,
// in a block of this height. Returns 0 if tx is not valid there, with why:
// then nothing changed, and a block that holds it is not valid. A Tx is
// valid if its account can pay the fee, its size covers its bytes, and its
// signature is of the account's key. Else 1, and *root is the new state,
// kept and held: the fee is paid and the key is the next, and that state
// is kept; then the body runs on it, and its state is kept in turn, unless
// it failed, when the cells it was given are forgotten, or grew the state
// (a value, sized as a tree) and the Book by more cells than the Tx's size
// pays, 16 bytes each. why says how it failed (empty if it ran). A body
// that is no program, or whose last definition is no main, fails as any
// other: a key signs once, so what it signed must be able to land. FUEL is
// then the work that the Tx left: none if it failed, wherever it did. A Tx
// spends the larger of its work and 2^8 a cold read (NanoBend's far rule):
// LEFT is what its cold reads may still count, of the Tx's whole work.
static u32 tx_apply(Val* root, const Tx* tx, Hash kept, u64 height,
                    char* why) {
  Entry from  = state_get(*root, tx->from);
  Mark  mark  = book_mark();
  u8*   entry = NULL;
  Def   last  = {0};
  u32   stat  = 0;
  Val   io;
  why[0] = 0;
  if (from.kind != USER || from.coin < tx->fees) {
    snprintf(why, 160, "the account cannot pay the fee");
    return 0;
  }
  if (tx->size < tx_bytes(tx)) {
    snprintf(why, 160, "size is less than the bytes of the transaction");
    return 0;
  }
  if (!tx_signed(tx, kept, from.key)) {
    snprintf(why, 160, "the signature is not of the account's key");
    return 0;
  }
  from.coin -= tx->fees;
  from.key   = tx->next;
  Val paid = *root;
  state_put(&paid, tx->from, from);
  val_keep(&paid, TYPE_MAP);
  val_lose(*root);
  *root = paid;
  Val   next = paid;
  char* body = malloc(tx->body_size + 1);
  Exec  e    = {&next, height, tx->work, 0, malloc(4 * sizeof(Call)), 1, 4,
                NULL, {0}};
  memcpy(body, tx->body, tx->body_size);
  body[tx->body_size] = 0;
  FUEL = LEFT = e.work;
  u32 ok = body_load(body, &entry, &last);
  e.work = FUEL;
  if (!ok) {
    exec_fail(&e, "body: %s", WHY);
  } else if (!entry || !def_main(last, &stat) || !type_body(stat)) {
    ok = 0;
    exec_fail(&e, "body: its last definition is not a main");
  }
  if (ok) {
    MET        = 0;
    e.entry    = entry;
    e.calls[0] = (Call){tx->from, tx->from, last.ret, 0, 0, 0};
    ok = exec_call(&e, e.calls, val_sign(UNIT, TYPES[stat].a, 0), 0,
                   data_val(NULL, 0), &io)
      && exec_loop(&e, io);
  }
  if (!ok) {
    heap_back();
  } else if (FUEL = e.work, !val_pay(next, TYPE_MAP)) {
    ok = 0;
    heap_back();
    exec_fail(&e, "%s", WHY);
  } else if (val_keep(&next, TYPE_MAP) + e.code
             > val_size(paid) + (tx->size - tx_bytes(tx)) / 16) {
    ok = 0;
    val_lose(next);
    exec_fail(&e, "out of size");
  } else {
    val_lose(paid);
    *root = next;
  }
  if (!ok) {
    vm_undo(mark);
    FUEL = 0;
  } else if (LEFT < FUEL) {
    FUEL = LEFT;
  }
  snprintf(why, 160, "%s", e.why);
  free(e.calls);
  free(body);
  return 1;
}
