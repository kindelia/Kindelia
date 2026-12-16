// Chain
// =====
//
// The tree of the blocks known, and the state after the best of them: the
// valid block with the most summed difficulty, the first seen if two tie.
// Which block is the best: SPEC.md, section 9 (fork choice). Which
// blocks join the tree, the states held and the blocks' file: section 10
// (Sync, Storage) and section 13 (Deep reorgs).
//
// A node spends memory and disk on a block only when work pays for it. So
// the tree holds whole blocks alone, each after its parent, and a block
// that comes from the network joins it in two cases: it would be the best
// block; or it is wanted, the next block of a line that a peer's heads
// proved to be worth more than the best (Node). No other block is taken:
// a line of little work costs a node nothing. Bytes that do not read as a
// block within its limits, or are more than an applied block can have (a
// Tx's size is its bytes at the least), are no block; a block whose time
// is over LEAD seconds ahead of the clock is not taken yet.
//
// The state stands after one block (`at`), on one line of the tree. Each
// of the last HELD blocks of that line holds the state's root as it was
// after it, and the mark of the Book and of the state's files (Keep): a
// kept value never changes, so holding one costs nothing. To stand
// elsewhere, the state goes back to the last block of the new line whose
// state is held (none: before the first block), which sets the files' ends
// back, and the blocks from there are applied again. A start stands on
// the newest head that the state's file holds (Head), and applies only the
// blocks after it. A block is
// applied whole or not at all: if one of its Txs is not valid, the state
// is the one before the block again, and the block is bad, with all that
// follow it.
//
// The blocks are kept in one file, in the order they were taken, each
// after its length, and nothing else. The file is mapped,
// and a block is read where it lies. One node writes a directory: it
// holds the blocks file locked while it lives (the system frees the lock
// however it ends), and a node started on it while another runs ends
// before it writes a byte. Two would each count only their own records
// and read others' bytes as their blocks, and write the state's cells
// over each other's. A start reads the blocks back, which
// builds the tree and the state again, and cuts the file, saying so, at
// the first record that the chain does not take again (a node that died
// while it wrote left one cut short), so that the next one is written
// where it can be read. It asks no clock: a block of the file passed it
// when written. The tree lies in two tables (its links, which hold their
// index by hash, and the state's line by height): files with no name,
// mapped, that grow as blocks are taken and that each start makes anew, so
// the tree is no memory of the process's.

#include <fcntl.h>
#include <sys/file.h>

// Types
// -----

// The most blocks back that a state is held (2^16): the steps' ring. Every
// SEAL blocks, a head is written.
#ifndef HELD
#define HELD ((u32)1 << 16)
#endif
#define SEAL 64

// A block of the tree: where it lies in the file, its time, the hash of
// its Txs (so that its head is said without hashing them again), its hash,
// its height, the summed difficulty up to it, its parent's place, whether
// it or one before it is not valid (written once, as it is taken), and the
// places, plus 1, of the 16 under it in the index (0: none).
typedef struct {
  u64  lies;
  u64  time;
  Hash pack;
  Hash hash;
  u64  height;
  u128 work;
  u32  prev;
  u32  bad;
  u32  kids[16];
} Link;

// A block applied, whose state is held: its place, and its root and mark.
typedef struct {
  u32  place;
  Val  root;
  Mark mark;
} Step;

// Where a start may stand: a block, its height and its step's root and
// mark, sealed by the hash of the rest. The state's file holds two, in
// its first two pages: a start takes the higher of those whose seal holds.
typedef struct {
  Hash block;
  u64  height;
  Val  root;
  Mark mark;
  Hash seal;
} Head;

// The tree, its index by hash (the first block's place; the 16 under each
// are in its Link) and the line that the state stands on by height (each
// a table, with its file), the best block, the block the state stands
// after, whether Txs were applied past it (a block being built), the
// state, the Book's mark before any block, the step at each height of
// HELD, and the blocks' file: mapped, its size at start, where it ends,
// and to write.
typedef struct {
  Link* links;
  FILE* links_file;
  u32   size;
  u32   index;
  u32*  line;
  FILE* line_file;
  u32   best;
  u32   at;
  u32   ahead;
  Val   root;
  Mark  origin;
  Step  steps[HELD];
  u8*   map;
  u64   full;
  u64   end;
  FILE* file;
} Chain;

// What became of a block given to the chain: it took it; it has it
// already; its parent is not known; it is not taken (it would not be the
// best block, and is not wanted); its time is ahead of the clock; or it is
// no block. A head is each of the last three, or else TOOK.
enum { TOOK, HAVE, LONE, WAIT, SOON, VOID };

// Constants
// ---------

#define NOWHERE (~(u32)0)

// The seconds that a block's time may lead a node's clock and be taken:
// clocks wander, and a block held is a block lost to its miner.
#define LEAD 8

// The bytes mapped for the blocks' file, which grows under them, and for
// a table, which 2^32 links fit.
#define BLOCKS_ROOM ((u64)1 << 44)
#define TABLE_ROOM  ((u64)1 << 40)

// Chain
// -----

// The path of the file NAME ("table", "blocks") of the node's directory
// DIR, which node_network made with room for the longest.
static char* dir_path(char path[1024], const char* dir, const char* name) {
  snprintf(path, 1024, "%s/%s", dir, name);
  return path;
}

// A table: a file of the directory, with no name there (with no directory,
// as the blocks' file), that grows under its map: no memory of the
// process's, and never moved. No start reads one: each makes it anew.
static void* table_make(const char* dir, FILE** file) {
  char path[1024];
  *file = dir ? fopen(dir_path(path, dir, "table"), "w+b") : tmpfile();
  if (!*file || (dir && unlink(path))) {
    die("cannot write a table");
  }
  void* map = mmap(NULL, TABLE_ROOM, PROT_READ | PROT_WRITE, MAP_SHARED,
                   fileno(*file), 0);
  if (map == MAP_FAILED) {
    die("cannot map a table");
  }
  return map;
}

// Grows a table's file by 1024 rows of `row` bytes, written: a hole in it
// would end the node with no word at the write that a full disk refuses.
static void table_grow(FILE* file, u64 row) {
  static const u8 none[1024];
  while (row--) {
    fwrite(none, 1, sizeof none, file);
  }
  fflush(file);
  if (ferror(file)) {
    die("a table: cannot write");
  }
}

// What the best block is worth: 0 if there is none, less than any block.
static u128 chain_work(Chain* c) {
  return c->best == NOWHERE ? 0 : c->links[c->best].work;
}

static u32 hash_zero(Hash h) {
  static const Hash zero;
  return hash_same(h, zero);
}

// Where the index holds the place, plus 1, of the block of this hash, or
// 0 where it would: a tree of the blocks, walked from the first to the kid
// that the hash's next four bits name. No block of it ever moves.
static u32* chain_slot(Chain* c, Hash hash) {
  u32* slot = &c->index;
  for (u32 i = 0; *slot && !hash_same(c->links[*slot - 1].hash, hash); i++) {
    slot = &c->links[*slot - 1].kids[hash.byte[i / 2] >> 4 * (i % 2) & 15];
  }
  return slot;
}

// The place of the block of this hash, or NOWHERE.
static u32 chain_find(Chain* c, Hash hash) {
  return *chain_slot(c, hash) - 1;
}

// Adds a link to the tree, and to its index at the slot of its hash.
static u32 chain_push(Chain* c, Link link, u32* slot) {
  if (c->size % 1024 == 0) {
    table_grow(c->links_file, sizeof link);
    table_grow(c->line_file, sizeof *c->line);
  }
  c->links[c->size] = link;
  return (*slot = ++c->size) - 1;
}

// The step of the block at `place`: NULL if its state is not held: it was
// not applied, or a block was since at its height, or HELD above, or the
// state went back before it.
static Step* chain_step(Chain* c, u32 place) {
  Step* s = &c->steps[c->links[place].height % HELD];
  return s->place == place ? s : NULL;
}

// The state that is settled: the one after the best block.
static Val chain_root(Chain* c) {
  return c->best == NOWHERE ? map_none() : chain_step(c, c->best)->root;
}

// Whether the block at `place` is on the line that the state stands on.
static u32 chain_leads(Chain* c, u32 place) {
  u64 height = c->links[place].height;
  u32 inside = c->at != NOWHERE && height <= c->links[c->at].height;
  return inside && c->line[height] == place;
}

// The state after the block at `place` is held no more.
static void chain_lose(Chain* c, u32 place) {
  Step* s = chain_step(c, place);
  if (s) {
    s->place = NOWHERE;
  }
}

// The head of the block at `place`, sealed (NOWHERE: a head of nothing,
// which no start takes).
static Head head_make(Chain* c, u32 place) {
  Head h = {0};
  if (place != NOWHERE) {
    Step* s  = chain_step(c, place);
    h.block  = c->links[place].hash;
    h.height = c->links[place].height;
    h.root   = s->root;
    h.mark   = s->mark;
    h.seal   = hash_of((u8*)&h, offsetof(Head, seal));
  }
  return h;
}

// The head in slot i of the state's file.
static Head* head_at(u32 i) {
  return (Head*)((u8*)HEAP + 4096 * i);
}

// Writes h in slot i, after the files are on the disk; and it too.
static void head_write(Head h, u32 i, int blocks) {
  keep_sync(blocks);
  keep_write(KEEP_FILE, &h, sizeof h, 4096 * i);
  keep_sync(blocks);
}

// Puts the state back after the block `to` of its line, whose state is
// kept (NOWHERE: before the first block). The blocks after it keep none,
// and their cells are written over: a head that names one is first made
// that of `to`.
static void chain_back(Chain* c, u32 to) {
  u64 from = to == NOWHERE ? 0 : c->links[to].height + 1;
  u64 upto = c->at == NOWHERE ? 0 : c->links[c->at].height + 1;
  Mark mark = to == NOWHERE ? c->origin : chain_step(c, to)->mark;
  for (u64 h = from; h < upto; h++) {
    chain_lose(c, c->line[h]);
  }
  for (u32 i = 0; i < 2; i++) {
    if (head_at(i)->mark.end > mark.end) {
      head_write(head_make(c, to), i, fileno(c->file));
    }
  }
  c->root  = to == NOWHERE ? map_none() : chain_step(c, to)->root;
  c->at    = to;
  c->ahead = 0;
  book_undo(mark);
}

// The bytes of the block that lies at `at` in the file, after its length.
static Reader chain_bytes(Chain* c, u64 at) {
  Reader r = {c->map + at, 8, 0};
  r.size = reader_u64(&r);
  return r;
}

// The block at `place`, read: the caller frees it.
static Block chain_block(Chain* c, u32 place) {
  Block  b;
  Reader r = chain_bytes(c, c->links[place].lies);
  block_read(r.data, r.size, &b);
  return b;
}

// Candidate and validator must credit exactly the same reward and fees.
static Val chain_credit_miner(Val root, Hash addr, u64 height, u64 fees) {
  Entry mine = state_get(root, addr);
  if (mine.kind == NONE) mine = (Entry){USER, addr, 0, 0, 0};
  mine.coin += block_reward(height) + fees;
  state_put(&root, addr, mine);
  return root;
}

// Applies the block at `place`, whose parent the state stands after: each
// Tx in order, then the reward and the fees to `mine`. Returns 0, the
// state as it was, if a Tx is not valid. Every SEAL blocks, its head.
static u32 chain_apply(Chain* c, u32 place) {
  Link*  l    = &c->links[place];
  Block  full = chain_block(c, place);
  Block* b    = &full;
  char   why[160];
  Mark   mark = book_mark();
  Val    past = c->root;
  u64    fees = 0;
  for (u64 i = 0; i < b->count; i++) {
    Hash key;
    if (!tx_open(&b->txns[i], &key)
        || !tx_apply(&c->root, &b->txns[i], key, l->height, why)) {
      c->root = past;
      book_undo(mark);
      block_free(b);
      return 0;
    }
    fees += b->txns[i].fees;
  }
  c->root = chain_credit_miner(c->root, b->mine, l->height, fees);
#ifdef KIND_POST_STATE_V1
  if (!hash_same(state_commit(c->root), b->post_state)) {
    heap_back();
    c->root = past;
    book_undo(mark);
    block_free(b);
    return 0;
  }
#endif
  val_keep(&c->root, TYPE_MAP, HEAP_RUN);
  c->at   = place;
  Step* s = &c->steps[l->height % HELD];
  *s = (Step){place, c->root, book_mark()};
  if (c->file && l->height % SEAL == 0) {
    head_write(head_make(c, place), l->height / SEAL % 2, fileno(c->file));
  }
  block_free(b);
  return 1;
}

// Marks the block at `place` and all that follow it as not valid. A block
// comes after its parent in the tree, so one pass finds them.
static void chain_bad(Chain* c, u32 place) {
  c->links[place].bad = 1;
  for (u32 i = place + 1; i < c->size; i++) {
    u32 prev = c->links[i].prev;
    c->links[i].bad |= prev != NOWHERE && c->links[prev].bad;
  }
}

// Makes the state stand after the block `to`: back to the last kept block
// of its line, then forward. Returns 0 if a block on the way is not valid:
// it is marked, and the state stands before it.
static u32 chain_stand(Chain* c, u32 to) {
  u32 top  = to;
  u64 upto = to == NOWHERE ? 0 : c->links[to].height + 1;
  u64 from = upto;
  u32 ok   = 1;
  while (to != NOWHERE && !chain_step(c, to)) {
    to = c->links[to].prev;
  }
  if (to != c->at || c->ahead) {
    chain_back(c, to);
  }
  for (; top != to; top = c->links[top].prev) {
    c->line[--from] = top;
  }
  for (; ok && from < upto; from++) {
    ok = chain_apply(c, c->line[from]);
    if (!ok) {
      chain_bad(c, c->line[from]);
    }
  }
  return ok;
}

// Finds the best block and makes the state stand after it, until one
// holds: a best that is found not valid is marked, and the next is tried.
static void chain_lead(Chain* c) {
  do {
    c->best = NOWHERE;
    for (u32 i = 0; i < c->size; i++) {
      Link* l = &c->links[i];
      if (!l->bad && l->work > chain_work(c)) {
        c->best = i;
      }
    }
  } while (!chain_stand(c, c->best));
}

// What a head is, as the head of the block at `height` whose parent's time
// is `after`: VOID if its time is before that, or its hash does not meet
// its difficulty, which goes in *diff; SOON if its time is over LEAD
// seconds ahead of the clock; else TOOK.
static u32 head_fits(const u8* head, u64 height, u64 after, Diff* diff) {
  u64 time = head_time(head);
  *diff = diff_at(height, after);
  if (time < after || !diff_meets(*diff, head_hash(head))) {
    return VOID;
  }
  return time > time_now() + LEAD ? SOON : TOOK;
}

// Gives a block's bytes to the chain: no block (VOID) unless its Txs read
// as Txs, in no more bytes than an applied block's (a Tx's size is its
// bytes at the least). It is taken if its parent is in the tree, its head
// is that of a block there, and it would be the best block or is wanted
// (`want`: a block of the file, or of a line that a peer proved). A block
// taken goes to the file; if it is now the best, the state stands after it
// (once the file is read: a start applies the best line only).
static u32 chain_add(Chain* c, const u8* data, u64 size, u32 want) {
  u8    head[HEAD_BYTES];
  Link  l     = {.prev = NOWHERE, .lies = c->end};
  u64   after = START;
  u32   took  = HAVE;
  u32   more  = 0;
  Hash  prev;
  Diff  diff;
  Block b;
  if (size < BLOCK_BYTES || size > BLOCK_BYTES + BLOCK_SIZE
      || !block_read(data, size, &b)) {
    return VOID;
  }
  block_head(data, size, head);
  l.time = head_time(head);
  memcpy(prev.byte, head, 32);
  memcpy(l.pack.byte, head + 80, 32);
  l.hash = head_hash(head);
  l.prev = hash_zero(prev) ? NOWHERE : chain_find(c, prev);
  if (l.prev != NOWHERE) {
    Link* parent = &c->links[l.prev];
    l.height = parent->height + 1;
    l.work   = parent->work;
    l.bad    = parent->bad;
    after    = parent->time;
  }
  u32* slot = chain_slot(c, l.hash);
  if (!*slot) {
    took = l.prev == NOWHERE && !hash_zero(prev)
         ? LONE : head_fits(head, l.height, after, &diff);
    took = took == SOON && !c->file ? TOOK : took;
  }
  if (took == TOOK) {
    l.work += diff_work(diff);
    more    = l.work > chain_work(c);
    took    = want || more ? TOOK : WAIT;
  }
  if (!c->file && c->end + 8 + size > c->full) {
    took = VOID;
  }
  if (took != TOOK) {
    block_free(&b);
    return took;
  }
  u32 place = chain_push(c, l, slot);
  if (c->file) {
    fwrite(&size, 1, 8, c->file);
    fwrite(data, 1, size, c->file);
    fflush(c->file);
    if (ferror(c->file)) {
      die("the blocks file: cannot write");
    }
  }
  c->end += 8 + size;
  block_free(&b);
  if (!l.bad && more) {
    c->best = place;
    if (c->file && !chain_stand(c, place)) {
      chain_lead(c);
    }
  }
  return TOOK;
}

// Stands on the higher head whose seal holds, whose block the tree has,
// and whose mark the state's files hold: the state is then its root, held
// at its block, and the Book its mark's (nothing is loaded). With none,
// nothing is held, and the blocks are applied from the first.
static void chain_start(Chain* c) {
  for (u32 i = 0; i < HELD; i++) {
    c->steps[i].place = NOWHERE;
  }
  u32 i = head_at(1)->height > head_at(0)->height;
  for (u32 n = 0; n < 2; n++, i = !i) {
    Head h     = *head_at(i);
    u32  place = chain_find(c, h.block);
    Hash seal  = hash_of((u8*)&h, offsetof(Head, seal));
    if (!hash_same(seal, h.seal) || place == NOWHERE
        || h.mark.end > KEEP_FOUND / 8
        || h.mark.text > (u64)lseek(TEXT_FILE, 0, SEEK_END)
        || h.mark.book > (u64)lseek(ENTRY_FILE, 0, SEEK_END) / 8) {
      continue;
    }
#ifdef KIND_POST_STATE_V1
    // Check the commitment against this head's persisted Book prefix.
    book_undo(h.mark);
    Block saved = chain_block(c, place);
    u32 matches = h.height == c->links[place].height
               && hash_same(state_commit(h.root), saved.post_state);
    block_free(&saved);
    if (!matches) {
      book_undo(c->origin);
      continue;
    }
#endif
    c->steps[h.height % HELD] = (Step){place, h.root, h.mark};
    for (u32 p = place; p != NOWHERE; p = c->links[p].prev) {
      c->line[c->links[p].height] = p;
    }
    chain_back(c, place);
    return;
  }
  if (c->size) {
    fprintf(stderr, "kindelia: the state's file has no good head: "
                    "the blocks are applied from the first\n");
  }
  chain_back(c, NOWHERE);
}

// Starts a chain with the blocks of its directory's file, to which the
// next ones go; with no directory, the file is new, and has no name. The
// state's files there (Keep) are opened once the blocks file is: a
// directory refused is left as it was.
static void chain_init(Chain* c, const char* dir) {
  char path[1024];
  *c = (Chain){.best = NOWHERE, .at = NOWHERE};
  c->links  = table_make(dir, &c->links_file);
  c->line   = table_make(dir, &c->line_file);
  FILE* file = dir ? fopen(dir_path(path, dir, "blocks"), "a+b") : tmpfile();
  if (!file) {
    die("cannot write the blocks file");
  }
  int fd = fileno(file);
  if (flock(fd, LOCK_EX | LOCK_NB)) {
    die(errno == EWOULDBLOCK ? "another node runs on this directory"
                             : "cannot lock the blocks file");
  }
  u64 full = c->full = (u64)lseek(fd, 0, SEEK_END);
  // The map reads the file through a descriptor of its own, so that the
  // lock is the open file's alone and ends when it is closed (on Linux, a
  // map of the locked descriptor would hold the lock while the map lives).
  int m = dir ? open(path, O_RDONLY) : dup(fd);
  c->map = mmap(NULL, BLOCKS_ROOM, PROT_READ, MAP_SHARED, m, 0);
  close(m);
  if (c->map == MAP_FAILED) {
    die("cannot map the blocks file");
  }
  if (dir) {
    keep_open(dir);
  }
  c->origin = book_mark();
  while (c->end + 8 <= full) {
    Reader b = chain_bytes(c, c->end);
    if (b.size > full - c->end - 8 || chain_add(c, b.data, b.size, 1) != TOOK) {
      break;
    }
  }
  if (c->end < full) {
    fprintf(stderr, "kindelia: the blocks file: %llu bytes cut\n",
            full - c->end);
  }
  if (ftruncate(fd, (off_t)c->end)) {
    die("cannot write the blocks file");
  }
  c->file = file;
  chain_start(c);
  chain_lead(c);
}
