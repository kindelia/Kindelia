// Keep
// ====
//
// What the node does with values outside the runs: a value is made and
// read by hand, by its type; and a value kept (val_keep) outlives the
// runs: the state (state.c) and the texts of the Book's files.
//
// The kept cells are the heap's first part, the cells under HEAP_RUN / 2,
// and a run's come after them. They are the cells of one file, `state` in
// the node's directory (with none, a file with no name), mapped there: the
// system reads a page of it when a cell of the page is read, and writes
// back the pages written. The Book's texts are another, `book`, one after
// another, each with its 0.
//
// A kept cell is written once, at the end (END), and never again. A keep
// appends the cells of a value that are in the runs' part, each once for
// each path that reaches it, and shares the kept ones, which it does not
// enter. No cell is counted or freed: a value kept never changes, so a
// state held is its root and the end after it (Mark), going back to it
// sets the end back, and the cells after it are written over. Where a
// cell lies is a rule (SPEC 10): a read pays by it.
//
// A read of a kept cell pays FIRST_WORK, the disk's read, the first time
// that a cell of its page (PAGE_CELLS cells) is read in a Tx, and
// KEPT_WORK after (SPEC 6). The runs pay theirs; the reads by hand are
// owed (OWED), and the Tx pays them. The file's first HEAD_CELLS cells are
// the two heads of a start (state.c): its cells start after them.

// Constants
// ---------

#define PAGE_CELLS 256
#define FIRST_WORK ((u64)1 << 18)
#define HEAD_CELLS 512
#define GROW       ((u64)1 << 20)
#define PAGES_ROOM 4096

// Globals
// -------

// The state's file, its bytes, and the word of the next cell; the texts'
// file, mapped, and its bytes.
static int KEEP_FILE;
static u64 KEEP_SIZE;
static u64 END = 2 * HEAD_CELLS;
static int TEXT_FILE;
static u8* TEXTS;
static u64 TEXT_END;

// The pages read in the Tx, each plus 1, how many, and the work that the
// reads by hand owe.
static u64 PAGES[PAGES_ROOM];
static u64 PAGES_LEN;
static u64 OWED;

// The cells that a keep has yet to see: each a word to write, under its
// type.
static u64* WALK;
static u64  WALK_LEN;
static u64  WALK_ROOM;

// Page
// ----

// A Tx starts: no page is read, nothing is owed.
static void page_clear(void) {
  memset(PAGES, 0, sizeof PAGES);
  PAGES_LEN = 0;
  OWED     = 0;
}

// The work of a read of the kept cell `loc`. A Tx's work pays fewer first
// reads than half of PAGES's places; reads by hand outside a Tx (HTTP, the
// pool) may reach it, and then PAGES forgets them.
static u64 page_read(u64 loc) {
  u64 page = loc / PAGE_CELLS + 1;
  u64 i    = page * 0x9e3779b97f4a7c15ull >> 52;
  if (PAGES_LEN == PAGES_ROOM / 2) {
    memset(PAGES, 0, sizeof PAGES);
    PAGES_LEN = 0;
  }
  while (PAGES[i] && PAGES[i] != page) {
    i = (i + 1) % PAGES_ROOM;
  }
  u64 work  = PAGES[i] ? KEPT_WORK : FIRST_WORK;
  PAGES_LEN += !PAGES[i];
  PAGES[i]   = page;
  return work;
}

// Val, by hand
// ------------

// A value is made and read by its type. A number is its 64 bits, and needs
// no call. A kept cell read by hand is owed.
static Val* val_read(Val v) {
  u64 loc = val_loc(v);
  OWED += loc < HEAP_RUN / 2 ? page_read(loc) : 0;
  return HEAP + 2 * loc;
}

static Val val_pair(Val a, Val b) {
  u64 loc = hand_new();
  HEAP[loc + 0] = a;
  HEAP[loc + 1] = b;
  return val_cell(loc);
}

// v, of type t, under one more sign: side 0 is "-", 1 is "+". A number
// goes in a cell, and a full chain is boxed.
static Val val_sign(Val v, u32 t, u32 side) {
  v = TYPES[t].tag == U64 ? val_pair(v, 0) : v & FULL ? hand_box(v) : v;
  return val_wrap(v, 1, side);
}

// Takes the outermost sign off *v, of the sum type t, and returns its
// side: a number then comes out of its cell, and a sum left no sign in
// its word out of its box.
static u32 val_side(Val* v, u32 t) {
  u32 side = *v & 1;
  Val w    = val_peel(*v);
  u32 tag  = TYPES[side ? TYPES[t].b : TYPES[t].a].tag;
  *v = tag == U64 ? val_read(w)[0]
       : tag != SUM || (w & ~HIGH) != UNIT ? w
       : w & ROW2 ? val_rest(w) : val_read(w)[0];
  return side;
}

// The two parts of the pair v.
static void val_open(Val v, Val* a, Val* b) {
  Val* cell = val_read(v);
  *a = cell[0];
  *b = cell[1];
}

// A pair's parts, one at a time.
static Val val_fst(Val v) {
  return val_read(v)[0];
}

static Val val_snd(Val v) {
  return val_read(v)[1];
}

// The text of v, of type t, in the `room` bytes at text: cut if longer.
static void val_text(Val v, u32 t, char* text, u64 room) {
  SHOW     = text;
  SHOW_LEN = 0;
  SHOW_MAX = room - 1;
  val_show(v, t);
  text[SHOW_LEN] = 0;
}

// Keep
// ----

// Opens the file `name` of the directory `dir`, or one with no name.
static int keep_file(const char* dir, const char* name) {
  char path[1024];
  snprintf(path, sizeof path, "%s/%s", dir, name);
  int n = dir ? open(path, O_RDWR | O_CREAT, 0644) : fileno(tmpfile());
  if (n < 0) {
    machine_die("the state's files: cannot open");
  }
  return n;
}

// Writes `size` bytes at byte `at` of a file.
static void keep_write(int file, const void* data, u64 size, u64 at) {
  if (pwrite(file, data, size, (off_t)at) != (ssize_t)size) {
    machine_die("the state's files: cannot write");
  }
}

// Makes room for the cell at END: the file grows by GROW bytes of zeros
// ahead of it, so that a full disk is a line here, never a fault in a
// store. The kept cells end WINDOW cells under the runs' first.
static void keep_room(void) {
  static u8 zeros[GROW];
  if (END + 2 * WINDOW + 2 >= HEAP_RUN) {
    machine_die("out of memory");
  }
  while (8 * END + 16 > KEEP_SIZE) {
    keep_write(KEEP_FILE, zeros, GROW, KEEP_SIZE);
    KEEP_SIZE += GROW;
  }
}

// Maps the state's file over the kept cells, which it then holds, and the
// texts' file; the system reads their pages as they are touched, one at a
// time (MADV_RANDOM). Its heads' pages are there from the first.
static void keep_open(const char* dir) {
  KEEP_FILE = keep_file(dir, "state");
  TEXT_FILE = keep_file(dir, "book");
  KEEP_SIZE = (u64)lseek(KEEP_FILE, 0, SEEK_END);
  void* map = mmap(HEAP, 8 * HEAP_RUN, PROT_READ | PROT_WRITE,
                   MAP_SHARED | MAP_FIXED, KEEP_FILE, 0);
  TEXTS     = mmap(NULL, (u64)1 << 40, PROT_READ, MAP_SHARED, TEXT_FILE, 0);
  if (map == MAP_FAILED || TEXTS == MAP_FAILED) {
    machine_die("the state's files: cannot map");
  }
  madvise(HEAP, 8 * HEAP_RUN, MADV_RANDOM);
  keep_room();
}

// What a start may stand on is on the disk, whole: both files.
static void keep_sync(void) {
  for (u32 i = 0; i < 2; i++) {
#ifdef F_FULLFSYNC
    int bad = fcntl(i ? TEXT_FILE : KEEP_FILE, F_FULLFSYNC);
#else
    int bad = fdatasync(i ? TEXT_FILE : KEEP_FILE);
#endif
    if (bad) {
      machine_die("the state's files: cannot sync");
    }
  }
}

static void walk_push(u64 word, u64 t) {
  if (WALK_LEN + 2 > WALK_ROOM) {
    WALK_ROOM = WALK_ROOM ? 2 * WALK_ROOM : 1024;
    WALK      = realloc(WALK, WALK_ROOM * sizeof *WALK);
  }
  WALK[WALK_LEN++] = word;
  WALK[WALK_LEN++] = t;
}

// Keeps the value *v, of type t: each cell that it reaches in the runs'
// part is written at the end, once for each path that reaches it, its
// words the copies of its parts. The walk writes a cell, then its first
// part's cells, then its second's (SPEC 10). Returns how many cells it
// wrote; or, past `room`, room + 1, and then no cell stays written and
// *v is no value. The runs' cells are then forgotten.
static u64 val_keep(Val* v, u32 t, u64 room) {
  u64 from = END;
  walk_push((u64)v, t);
  while (WALK_LEN) {
    u32  t   = (u32)WALK[--WALK_LEN];
    Val* at  = (Val*)WALK[--WALK_LEN];
    u32  k   = NIL;
    u64  old = val_in(*at, t, &k);
    if (old < HEAP_RUN / 2) {
      continue;
    }
    if ((END - from) / 2 == room) {
      END      = from;
      WALK_LEN = 0;
      heap_back();
      return room + 1;
    }
    keep_room();
    Val* cell = HEAP + END;
    memcpy(cell, HEAP + 2 * old, 2 * sizeof *cell);
    *at  = (val_cell(END) ^ UNIT) | (*at & ~HIGH);
    END += 2;
    for (u32 i = 2; i--;) {
      u32 w = word_type(k, cell, i);
      if (w) {
        walk_push((u64)(cell + i), w);
      }
    }
  }
  heap_back();
  return (END - from) / 2;
}

// Keeps a file's text and its 0 at the texts' end, and returns the copy.
static const char* keep_text(const char* text) {
  u64 at = TEXT_END;
  TEXT_END += strlen(text) + 1;
  keep_write(TEXT_FILE, text, TEXT_END - at, at);
  return (const char*)TEXTS + at;
}
