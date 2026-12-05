// Vm
// ==
//
// The node's side of NanoBend (nanobend.c): the Book's first entries, the
// files it keeps, and the values the node hands to programs and reads from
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
static u32   TYPE_NODE; // U64 & Map & Map
static u32   TYPE_MAP;  // ⊤ | Leaf | Node

// Book
// ----

// Loads a file and adds its definitions to the Book, which then owns a
// copy of the text (FILES, NanoBend's, has it). Returns as book_load does.
// A file that adds no entry is not kept: the Book holds nothing of it.
static u32 vm_keep(const char* text) {
  u32   from = BOOK_LEN;
  char* copy = strdup(text);
  u32   ok   = book_load(copy);
  if (BOOK_LEN == from) {
    free(copy);
  }
  return ok;
}

// Goes back to a mark of the Book: the files kept since are forgotten.
static void vm_undo(Mark m) {
  for (u32 i = FILES_LEN; i && FILES[i - 1].book >= m.book; i--) {
    free((char*)FILES[i - 1].text);
  }
  book_undo(m);
}

// The number after the last entry of the Book's file i.
static u32 file_end(u32 i) {
  return i + 1 < FILES_LEN ? FILES[i + 1].book : BOOK_LEN;
}

// The cells of size that a Defn pays for what the Book keeps of its file,
// loaded since `was`: 1 per 2 numbers of its text, 2 per entry, and 1 per
// type written.
static u64 defn_cells(u64 numbers, Mark was) {
  Mark now = book_mark();
  return (numbers + 1) / 2 + 2 * (u64)(now.book - was.book)
       + (now.types - was.types);
}

// The type S of the states of the main numbered `main`.
static u32 type_stat(u64 main) {
  return TYPES[BOOK[main].arg].a;
}

// Opens NanoBend, loads the Book's first entries, and makes the types of
// the state.
static void vm_init(const char* dir) {
  if (dir) {
    book_state(dir);
  }
  book_init();
  if (!vm_keep(GENESIS)) {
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
  TYPE_NODE = type_new(AND, TYPE_NUMB, type_new(AND, TYPE_MAP, TYPE_MAP));
  TYPES[TYPE_MAP].b = type_new(SUM, TYPE_LEAF, TYPE_NODE);
  OPEN_PAIR = TYPE_OPEN;
  OPEN_TYPE = type_stat;
}

// Whether types a and b are one: the same node, or both ⊤, or both U64. A
// program names the Book's types by their numbers, and a type that it
// writes twice is two.
static u32 type_one(u32 a, u32 b) {
  return a == b || (TYPES[a].tag < SUM && TYPES[a].tag == TYPES[b].tag);
}

// Whether the definition d is a main, and of which state S:
//   S & Hash & U64 & U64 & Data → (S & Data) | (Actn & S)
static u32 def_main(Def d, u32* stat) {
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
      && type_one(exec.a, TYPE_ACTN)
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

// Takes a Hash apart.
static Hash val_hash(Val v) {
  u64 numb[4];
  u32 t = TYPE_HASH;
  for (u32 i = 0; i < 3; i++) {
    val_open(v, t, &numb[i], &v);
    t = TYPES[t].b;
  }
  numb[3] = v;
  return hash_from(numb);
}

// Reads a Hash, which stays whole.
static Hash val_see_hash(Val v) {
  u64 numb[4];
  for (u32 i = 0; i < 3; i++) {
    numb[i] = val_fst(v);
    v       = val_snd(v);
  }
  numb[3] = v;
  return hash_from(numb);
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
