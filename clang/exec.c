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
// answer as argm; Done ends it. While a contract's main waits for an
// answer, the contract is BUSY: a Send to it fails, so no contract runs
// inside itself. A body that fails leaves the state as it was before it;
// its fee stays paid.
//
// The Tx's work pays, beside the run's own counts, for what the node does:
// each call of a main and each action, before it is done; what the node
// read of the state (Keep's pages), with the next call; and each file that
// the Tx reaches, once (the Book keeps no code: it is made for the Tx).
// Its size pays 16 bytes for each cell that it writes (Keep).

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

// One body's run: the state it changes, the cells of what it added to the
// Book, the mains waiting (the body's first), where the body's own main
// starts, and why it failed. The work left is NanoBend's FUEL.
typedef struct {
  Val*  root;
  u64   height;
  u64   code;
  Call* calls;
  u32   depth;
  u32   room;
  u32*  entry;
  char  why[160];
} Exec;

// What an action comes to: it failed, it has an answer, or it entered a
// contract's main, whose IO is to follow.
enum { FAIL, ANSWER, CALLED };

// Constants
// ---------

// The work of what the node does for a body: each call of a main, and each
// action; and of Hash, per number read. A Defn loads its file, so it costs what reaching that file costs
// (NanoBend's REACH_WORK, and REACH_BYTE a byte).
// Each price is the worst time measured of its step, on a state of 5.2 GB
// and the slower machine, over the unit's (SPEC "Work").
#define WORK_CALL ((u64)2560)
// The least work and room of a Tx: they pay its account's walk, 32 first
// reads of pages, and its set, 8 cells and 56 nodes, whatever the map is:
// no Tx's validity hangs on the map's shape, which others can change.
#define LEAST_WORK ((u64)1 << 22)
#define LEAST_ROOM 64
#define WORK_INST ((u64)1 << 13)
#define WORK_SEND ((u64)16)

// Whether a Tx is at SPEC 7's least: no block holds one under it.
static u32 tx_least(const Tx* tx) {
  return tx->work >= LEAST_WORK
      && tx->size >= tx_bytes(tx) + 16 * LEAST_ROOM;
}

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
  if (FUEL < work) {
    exec_fail(e, "out of work");
    return 0;
  }
  FUEL -= work;
  return 1;
}

// The Book keeps no code, and none of its files is in memory but in a Tx
// that reaches it (NanoBend's book_reach): a file that its body names, the
// file of a main it calls or of an init it runs, one that a Defn's file
// names, and each that a file reached names. The Tx pays for each from its
// work, once, before it loads it; what the load makes, the next Tx forgets.

// The Book's entry n in *d, its file reached with the work left: 0 if
// that ends, or n is none (the Tx's why).
static u32 exec_def(Exec* e, u64 n, Def* d) {
  return book_def(n, d) || exec_fail(e, "%s", WHY);
}

// Calls the main of c on (stat, from, coin, height, argm): its IO in *io.
static u32 exec_call(Exec* e, Call* c, Val stat, u64 coin, Val argm, Val* io) {
  if (!exec_pay(e, WORK_CALL)) {
    return 0;
  }
  Def  main = {.code = e->entry};
  if (c != e->calls && !exec_def(e, c->main, &main)) {
    return 0;
  }
  u32* code = main.code;
  Val  arg  = hash_val(c->from);
  arg = val_pair(arg, val_pair(coin, val_pair(e->height, argm)));
  if (!fun_call(code, val_pair(stat, arg), io)) {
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
    val_open(v, &n, &v);
    bytes_push_u64(b, n);
  }
  return 1;
}

// Defn: the file is loaded and kept.
static u32 exec_defn(Exec* e, Val code, Val* answer) {
  Bytes text = {0};
  u64   from = book_len();
  u64   kept = 0;
  if (!exec_pay(e, REACH_WORK) || !exec_data(e, code, &text, 8 * REACH_BYTE)) {
    bytes_free(&text);
    return FAIL;
  }
  bytes_push(&text, "", 1);
  u32 ok = vm_keep((char*)text.data, &kept);
  e->code += kept;
  bytes_free(&text);
  if (!ok) {
    return exec_fail(e, "Defn: %s", WHY);
  }
  *answer = data_val(&from, 1);
  return ANSWER;
}

// Inst: (main, init, salt, argm). An account at the address
// is of no wallet: it came of Sends to the address before its contract,
// which takes its coin.
static u32 exec_inst(Exec* e, Val v, Val* answer) {
  Call* c = &e->calls[e->depth - 1];
  u64   numb[3];
  u32   stat;
  Val   first;
  for (u32 i = 0; i < 3; i++) {
    val_open(v, &numb[i], &v);
  }
  if (!exec_pay(e, WORK_INST)) {
    return FAIL;
  }
  Def main;
  Def init;
  if (!exec_def(e, numb[0], &main) || !exec_def(e, numb[1], &init)) {
    return exec_fail(e, "Inst: %s", WHY);
  }
  if (!def_main(main, &stat, 1) || !def_init(init, stat)) {
    return exec_fail(e, "Inst: not a main and the init of its state");
  }
  Hash  addr = hash_with(c->self, numb[2]);
  Entry at   = state_get(*e->root, addr);
  if (at.kind == CONT || at.kind == BUSY) {
    return exec_fail(e, "Inst: the address is taken");
  }
  if (!fun_call(init.code, v, &first)) {
    return exec_fail(e, "Inst: %s", WHY);
  }
  state_put(e->root, addr, (Entry){CONT, {{0}}, at.coin, numb[0], first});
  u64 numbers[4];
  memcpy(numbers, addr.byte, 32);
  *answer = data_val(numbers, 4);
  return ANSWER;
}

// Send: (addr, coin, argm). To a contract, its main is called:
// its IO goes in *out, and the answer comes when it is Done.
static u32 exec_send(Exec* e, Val v, Val* out) {
  Call* c = &e->calls[e->depth - 1];
  Val   a;
  u64   coin;
  val_open(v, &a, &v);
  val_open(v, &coin, &v);
  Hash addr = val_see_hash(a);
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
      *out = data_val(NULL, 0);
      return ANSWER;
    case CONT: {
      Def main;
      if (!exec_def(e, to.main, &main)) {
        return FAIL;
      }
      state_put(e->root, addr, (Entry){.kind = BUSY});
      if (e->depth == e->room) {
        e->room  = 2 * e->room;
        e->calls = realloc(e->calls, e->room * sizeof *e->calls);
      }
      Call* into = &e->calls[e->depth++];
      Hash  from = e->calls[e->depth - 2].self;
      *into = (Call){addr, from, main.ret, to.main, to.coin + coin, 0};
      return exec_call(e, into, to.stat, coin, v, out) ? CALLED : FAIL;
    }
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
  memcpy(numbers, h.byte, 32);
  *answer = data_val(numbers, 4);
  return ANSWER;
}

// Does the action that the last main asked for: in *out its answer, or the
// IO of the contract's main that it entered.
static u32 exec_actn(Exec* e, Val actn, Val* out) {
  Call* c = &e->calls[e->depth - 1];
  // def_main admits the wrapper only for a contract, never for the Tx body.
  u32 action_type = TYPES[TYPES[c->retn].b].a;
  if (action_type != TYPE_ACTN && val_side(&actn, action_type)) {
    *out = data_val(&c->coin, 1);
    return ANSWER;
  }
  u32 t = TYPE_ACTN;
  if (!val_side(&actn, t)) {
    return exec_defn(e, actn, out);
  }
  t = TYPES[t].b;
  if (!val_side(&actn, t)) {
    return exec_inst(e, actn, out);
  }
  t = TYPES[t].b;
  if (!val_side(&actn, t)) {
    return exec_send(e, actn, out);
  }
  return exec_hash(e, actn, out);
}

// Follows the IO of the last main, and of each main that it leads to,
// until the body's own is Done: 1, or 0 if anything failed.
static u32 exec_loop(Exec* e, Val io) {
  for (;;) {
    Call* c    = &e->calls[e->depth - 1];
    Val   actn;
    Val   stat;
    Val   answer;
    if (val_side(&io, c->retn)) {
      val_open(io, &actn, &c->stat);
      u32 way = exec_actn(e, actn, &answer);
      if (way == FAIL) {
        return 0;
      }
      if (way == CALLED) {
        io = answer;
        continue;
      }
    } else {
      val_open(io, &stat, &answer);
      if (e->depth == 1) {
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

// Applies tx to the state at *root, a kept value, in a block of this
// height. Returns 0 if tx is not valid there, with why: then nothing
// changed, and a block that holds it is not valid. A Tx is valid if its
// account can pay the fee, its work and its size are at least a Tx's
// (LEAST_WORK, and its bytes and LEAST_ROOM cells), and its signature is of the
// account's key. Else 1, and
// *root is the new state, kept: the fee is paid and the key is the next;
// and the body's state, if it ran and its size pays the cells that the Tx
// writes, 16 bytes each (Keep). why says how it failed (empty if it ran).
// A body that is no program, or whose last definition is no main, fails
// as any other: a key signs once, so what it signed must be able to land.
// FUEL is then the work that the Tx left: none if it failed, wherever it
// did.
static u32 tx_apply(Val* root, const Tx* tx, Hash key, u64 height,
                    char* why) {
  u64 work = tx->work;
  page_clear();
  PAY = &work;
  if (setjmp(UNPAID)) {
    PAY = NULL;
    snprintf(why, 160, "the work does not pay its account's walk");
    return 0;
  }
  Entry from  = state_get(*root, tx->from);
  PAY = NULL;
  Mark  mark  = book_mark();
  u64   room  = (tx->size - tx_bytes(tx)) / 16;
  u32*  entry = NULL;
  Def   last  = {0};
  u32   stat  = 0;
  Val   io;
  why[0] = 0;
  const char* no =
      from.kind != USER || from.coin < tx->fees ? "the account cannot pay the fee"
    : !tx_least(tx) ? "the work or the size is under a Tx's least"
    : !hash_same(key, from.key) ? "the signature is not of the account's key"
    : NULL;
  if (no) {
    snprintf(why, 160, "%s", no);
    return 0;
  }
  from.coin -= tx->fees;
  from.key   = tx->next;
  Val   next = *root;
  char* body = malloc(tx->body_size + 1);
  Exec  e    = {&next, height, 0, malloc(4 * sizeof(Call)), 1, 4, NULL, {0}};
  memcpy(body, tx->body, tx->body_size);
  body[tx->body_size] = 0;
  book_new();
  FUEL   = work;
  u32 ok = body_load(body, &entry, &last);
  if (!ok) {
    exec_fail(&e, "body: %s", WHY);
  } else if (!entry || !def_main(last, &stat, 0) || TYPES[stat].tag != SUM
             || TYPES[TYPES[stat].a].tag != TOP) {
    ok = 0;
    exec_fail(&e, "body: its last definition is not a main");
  }
  if (ok) {
    PAY = &FUEL;
    if (setjmp(UNPAID)) {
      ok = exec_fail(&e, "out of work");
    } else {
      state_put(&next, tx->from, from);
      e.entry    = entry;
      e.calls[0] = (Call){tx->from, tx->from, last.ret, 0, 0, 0};
      ok = exec_call(&e, e.calls, val_sign(UNIT, TYPES[stat].a, 0), 0,
                     data_val(NULL, 0), &io)
        && exec_loop(&e, io);
    }
  }
  if (ok && (e.code > room || val_keep(&next, TYPE_MAP, room - e.code)
                              > room - e.code)) {
    ok = 0;
    exec_fail(&e, "out of size");
  }
  PAY = NULL;
  if (!ok) {
    heap_back();
    book_undo(mark);
    next = *root;
    state_put(&next, tx->from, from);
    val_keep(&next, TYPE_MAP, HEAP_RUN);
  }
  FUEL  = ok ? FUEL : 0;
  *root = next;
  snprintf(why, 160, "%s", e.why);
  free(e.calls);
  free(body);
  return 1;
}
