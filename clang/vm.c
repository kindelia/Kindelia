// Vm
// ==
//
// The node's side of NanoBend (nanobend.c): the Book's first entries, the
// files it keeps (on disk), and the values the node hands to programs and reads from
// them. Hash, Data and Actn: SPEC.md, sections 5 and 8.
//
// To a program, a Hash is four numbers and Data is a list of numbers:
//
//   Hash = U64 & U64 & U64 & U64        (a, (b, (c, d)))
//   Data = μX. ⊤ | U64 & X              -$ is empty, +(n, rest) is n first
//   Actn = Data                         Defn(code)
//        | U64 & U64 & U64 & Data       Inst(main, init, salt, argm)
//        | Hash & U64 & Data            Send(addr, coin, argm)
//        | Data                         Hash(data)
//
// These three types are the Book's entries 0, 1 and 2, before the first
// block. A number is its 64 bits, and a value is made and read by its
// type.

// Constants
// ---------

static const char* GENESIS =
  "Hash = U64 & U64 & U64 & U64;\n"
  "Data = μX. ⊤ | U64 & X;\n"
  "Actn = Data | (U64 & U64 & U64 & Data) | (Hash & U64 & Data) | Data;\n";

// Globals
// -------

// The types of the node's values. The first three are the Book's; the
// others are made by hand, so that no program can name them (State says
// what they are).
static u32   TYPE_UNIT; // ⊤
static u32   TYPE_NUMB; // U64
static u32   TYPE_HASH;
static u32   TYPE_DATA;
static u32   TYPE_ACTN;
static u32   TYPE_OPEN; // U64 & S: a main's number, and a state of its S
static u32   TYPE_CONT; // U64 & Open
static u32   TYPE_USER; // Hash & U64
static u32   TYPE_BODY; // User | Cont | ⊤
static u32   TYPE_LEAF; // Hash & Body
static u32   TYPE_NODE[9]; // Map & Map, then under 1 to 8 signs
static u32   TYPE_MAP;  // ⊤ | Leaf | Node

// Book
// ----

// Keeps a file (a Defn's): its definitions take the Book's next numbers
// (book_keep); in *cells, the cells of size that a Defn pays for the bytes
// that the Book's two files keep of it, 16 a cell, rounded up: its text's
// size (8), its text with its 0, and an index word (8) an entry (SPEC 8,
// Defn). Returns as book_keep does.
static u32 vm_keep(const char* text, u64* cells) {
  u64 defs = 0;
  u32 ok   = book_keep(text, &defs);
  *cells   = (8 + strlen(text) + 1 + 8 * defs + 15) / 16;
  return ok;
}

// The type S of the states of the main numbered `main`, as a keep walks a
// contract's entry. A contract's state gains cells only inside a Tx that
// reached its main (a run of it makes them), and that Tx keeps them before
// it ends (exec.c, tx_apply's val_keep). So an entry whose main the Tx did
// not reach (a block's reward to a contract, chain.c) holds a kept state:
// no cell to walk, and no type.
static u32 type_stat(u64 main) {
  u32 i = book_find(main);
  return i == ABSENT ? NIL : TYPES[BOOK[i].arg].a;
}

// Opens NanoBend, loads the Book's first entries, and makes the types of
// the state.
static void vm_init(void) {
  book_init();
  if (!load_run(GENESIS, NULL, NULL)) {
    die("genesis: %s", WHY);
  }
  TYPE_HASH = BOOK[0].type;
  TYPE_DATA = BOOK[1].type;
  TYPE_ACTN = BOOK[2].type;
  TYPE_UNIT = TYPES[TYPE_DATA].a;
  TYPE_NUMB = type_num();
  TYPE_OPEN = type_new(AND, TYPE_NUMB, TYPE_UNIT);
  TYPE_CONT = type_new(AND, TYPE_NUMB, TYPE_OPEN);
  TYPE_USER = type_new(AND, TYPE_HASH, TYPE_NUMB);
  TYPE_BODY = type_new(SUM, TYPE_USER, type_new(SUM, TYPE_CONT, TYPE_UNIT));
  TYPE_LEAF = type_new(AND, TYPE_HASH, TYPE_BODY);
  TYPE_MAP  = type_new(SUM, TYPE_UNIT, 0);
  TYPE_NODE[0] = type_new(AND, TYPE_MAP, TYPE_MAP);
  for (u32 i = 1; i < 9; i++) {
    TYPE_NODE[i] = type_new(SUM, TYPE_NODE[i - 1], TYPE_NODE[i - 1]);
  }
  TYPES[TYPE_MAP].b = type_new(SUM, TYPE_LEAF, TYPE_NODE[8]);
  OPEN_PAIR = TYPE_OPEN;
  OPEN_TYPE = type_stat;
  book_base();
}

// Whether types a and b are one: the same node, or both ⊤, or both U64. A
// program names the Book's types by their numbers, and a type that it
// writes twice is two.
static u32 type_one(u32 a, u32 b) {
  return a == b || (TYPES[a].tag < SUM && TYPES[a].tag == TYPES[b].tag);
}

// Whether the definition d is a main, and of which state S:
//   S & Hash & U64 & U64 & Data → (S & Data) | (Actn & S)
static u32 def_main(Def d, u32* stat, u32 contract) {
  u32  want[3] = {TYPE_HASH, TYPE_NUMB, TYPE_NUMB};
  u32  arg     = d.arg;
  Type ret     = TYPES[d.ret];
  Type done    = TYPES[ret.a];
  Type exec    = TYPES[ret.b];
  if (d.type || TYPES[arg].tag != AND || ret.tag != SUM) {
    return 0;
  }
  *stat = TYPES[arg].a;
  for (u32 i = 0; i < 3; i++) {
    arg = TYPES[arg].b;
    if (TYPES[arg].tag != AND || !type_one(TYPES[arg].a, want[i])) {
      return 0;
    }
  }
  return type_one(TYPES[arg].b, TYPE_DATA)
      && done.tag == AND
      && exec.tag == AND
      && type_one(done.a, *stat)
      && type_one(done.b, TYPE_DATA)
      && (exec.a == TYPE_ACTN || (contract && TYPES[exec.a].tag == SUM
          && TYPES[exec.a].a == TYPE_ACTN && TYPES[TYPES[exec.a].b].tag == TOP))
      && type_one(exec.b, *stat);
}

// Whether the definition d makes a first state of type S from Data.
static u32 def_init(Def d, u32 stat) {
  return !d.type && d.arg && type_one(d.arg, TYPE_DATA)
      && type_one(d.ret, stat);
}

// Hash
// ----

static Val hash_val(Hash h) {
  Val v = hash_numb(h, 3);
  for (u32 i = 3; i--;) {
    v = val_pair(hash_numb(h, i), v);
  }
  return v;
}

// Reads a Hash, which stays whole.
static Hash val_see_hash(Val v) {
  Hash h;
  u64  numb[4];
  for (u32 i = 0; i < 3; i++) {
    numb[i] = val_fst(v);
    v       = val_snd(v);
  }
  numb[3] = v;
  memcpy(h.byte, numb, 32);
  return h;
}

// Data
// ----

// The list of `size` numbers.
static Val data_val(const u64* numb, u64 size) {
  Val v = val_sign(UNIT, TYPE_UNIT, 0);
  while (size--) {
    v = val_sign(val_pair(numb[size], v), TYPES[TYPE_DATA].b, 1);
  }
  return v;
}
