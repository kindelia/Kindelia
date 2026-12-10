// Chain: block tree, settled state, mapped `blocks`, unlinked `stage` file for
// one sticky active tail past `save` (2 s lease unless out-worked), lazy Tx
// key opening with backfill on apply, and a 4,096-slot bad-hash cache `bads`.

// Types
// -----

// How many blocks back a state is kept, and a block whole.
#ifndef KEEP
#define KEEP 256
#endif

// The cells that the blocks after a state may keep anew while it is held;
// and BACK, the most blocks back that a state is held (2^16): the steps'
// ring.
#define HOLD ((u64)1 << 26)
#define BACK (KEEP << 8)

// Tree entry metadata; written when staged or replayed.
typedef struct {
  u64  lies;
  u64  time;
  Hash pack;
  Hash hash;
  u64  height;
  u128 work;
  u32  prev;
  u32  bad;
} Link;

// Retained state checkpoint in the BACK ring.
typedef struct {
  u32  place;
  u32  kept;
  u64  spent;
  u64  since;
  Val  root;
  Mark mark;
} Step;

// Decoded block cache entry in the KEEP ring.
typedef struct {
  u32   place;
  Block block;
  char  why[BLOCK_SIZE / TX_BYTES][160];
} Near;

// Block tree, index, active line, checkpoints, `blocks` file, and staging state.
typedef struct {
  Link* links;
  FILE* links_file;
  u32   size;
  u32   room;
  u32   save;
  u32   cut;
  u32   shift;
  u32   fail;
  u8*   stage;
  FILE* stage_file;
  u64   stage_end;
  u64   stage_time;
  u128  stage_work;
  Hash  bads[1024][4];
  u8    bad_at[1024];
  u32   index;
  u32   (*kids)[16];
  FILE* kids_file;
  u32*  line;
  FILE* line_file;
  u32   best;
  u32   at;
  u32   ahead;
  Val   root;
  Mark  origin;
  Near  near[KEEP];
  Step  steps[BACK];
  u8*   map;
  u64   full;
  u64   end;
  FILE* file;
} Chain;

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

static char* dir_path(char path[1024], const char* dir, const char* name) {
  if (strlen(dir) + sizeof "/blocks" > 1024) {
    die("--dir is too long");
  }
  snprintf(path, 1024, "%s/%s", dir, name);
  return path;
}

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

static u32* chain_slot(Chain* c, Hash hash) {
  u32* slot = &c->index;
  for (u32 i = 0; *slot && !hash_same(c->links[*slot - 1].hash, hash); i++) {
    slot = &c->kids[*slot - 1][hash.byte[i / 2] >> 4 * (i % 2) & 15];
  }
  return slot;
}

// The place of the block of this hash, or NOWHERE.
static u32 chain_find(Chain* c, Hash hash) {
  return *chain_slot(c, hash) - 1;
}

// Adds a link to the tree, and to its index at the slot of its hash.
static u32 chain_push(Chain* c, Link link, u32* slot) {
  if (c->size == c->room) {
    c->room += 1024;
    table_grow(c->links_file, sizeof link);
    table_grow(c->kids_file, sizeof *c->kids);
    table_grow(c->line_file, sizeof *c->line);
  }
  c->links[c->size] = link;
  return (*slot = ++c->size) - 1;
}

// The step of the block at `place`: NULL if it was not applied, or a
// block was since at its height, or BACK above.
static Step* chain_step(Chain* c, u32 place) {
  Step* s = &c->steps[c->links[place].height % BACK];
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
  if (s && s->kept) {
    val_lose(s->root);
    s->kept = 0;
  }
}

// Puts the state back after the block `to` of its line, whose state is
// kept (NOWHERE: before the first block). The blocks after it keep none.
static void chain_back(Chain* c, u32 to) {
  u64 from = to == NOWHERE ? 0 : c->links[to].height + 1;
  u64 upto = c->at == NOWHERE ? 0 : c->links[c->at].height + 1;
  for (u64 h = from; h < upto; h++) {
    chain_lose(c, c->line[h]);
  }
  val_lose(c->root);
  c->root  = to == NOWHERE ? map_none() : val_hold(chain_step(c, to)->root);
  c->at    = to;
  c->ahead = 0;
  vm_undo(to == NOWHERE ? c->origin : chain_step(c, to)->mark);
}

static u32 chain_bad_hash(Chain* c, Hash h, u32 add) {
  if (hash_zero(h)) {
    return 0;
  }
  u32 s = hash_numb(h, 0) & 1023;
  for (u32 i = 0; i < 4; i++) {
    if (hash_same(c->bads[s][i], h)) {
      return 1;
    }
  }
  if (add) {
    c->bads[s][c->bad_at[s]++ & 3] = h;
  }
  return 0;
}

static void file_flush(FILE* f, const char* what) {
  fflush(f);
  if (ferror(f)) {
    die(what);
  }
}

static Reader chain_at(u8* map, u64 at) {
  Reader r = {map + at, 8, 0};
  r.size = reader_u64(&r);
  return r;
}

static Reader chain_bytes(Chain* c, u32 place) {
  return chain_at(place < c->save ? c->map : c->stage, c->links[place].lies);
}

static Block chain_block(Chain* c, u32 place) {
  Block b;
  Reader r = chain_bytes(c, place);
  block_read(r.data, r.size, &b);
  return b;
}

static Hash chain_key(Chain* c, u32 place, u64 i) {
  Reader r = chain_bytes(c, place);
  Hash key;
  memcpy(key.byte, r.data + r.size + 32 * i, 32);
  return key;
}

static void chain_stage_cut(Chain* c, u64 end) {
  c->stage_end = end;
  if (fseeko(c->stage_file, (off_t)end, SEEK_SET)
      || ftruncate(fileno(c->stage_file), (off_t)end)) {
    die("the stage file: cannot write");
  }
}

static void chain_clear(Chain* c, u32 from, u32 to) {
  for (u32 i = from; i < to; i++) {
    Link* l = &c->links[i];
    chain_lose(c, i);
    Step* s = &c->steps[l->height % BACK];
    s->place = s->place == i ? NOWHERE : s->place;
    Near* n = &c->near[l->height % KEEP];
    if (n->place == i) {
      block_free(&n->block);
      n->place = NOWHERE;
    }
  }
}

static void chain_relink(Chain* c, u32 from, u32 to, u64 h) {
  c->line[h] = c->at = to;
  Step* s = &c->steps[h % BACK];
  Near* n = &c->near[h % KEEP];
  s->place = s->place == from ? to : s->place;
  n->place = n->place == from ? to : n->place;
}

static void chain_flush_range(Chain* c, u32 first, u32 last) {
  for (u32 i = first; i <= last; i++) {
    u8* rec = c->stage + c->links[i].lies;
    u64 size, count;
    memcpy(&size, rec, 8);
    memcpy(&count, rec + 88, 8);
    u64 len = 8 + size + 32 * count;
    fwrite(rec, 1, len, c->file);
    c->links[i].lies = c->end;
    c->end += len;
  }
  file_flush(c->file, "the blocks file: cannot write");
}

static void chain_refresh(Chain* c, u32 first, u32 last) {
  for (u32 i = first; i <= last; i++) {
    Near* n = &c->near[c->links[i].height % KEEP];
    if (n->place == i) {
      block_free(&n->block);
      n->block = chain_block(c, i);
    }
  }
}

static void chain_drop(Chain* c, u32 to) {
  if (c->size <= to) {
    return;
  }
  chain_clear(c, to, c->size);
  while (c->size > to) {
    *chain_slot(c, c->links[--c->size].hash) = 0;
  }
  c->cut = to < c->cut ? to : c->cut;
  c->stage_work = c->size == c->save ? 0 : c->stage_work;
  chain_stage_cut(c, c->links[to].lies);
}

static void chain_commit(Chain* c, u32 place) {
  u32  save = c->save;
  Link win  = c->links[place];
  u32  ext  = win.prev != NOWHERE && win.prev >= save;
  if (!ext && place > save) {
    u64 x_lies = win.lies;
    chain_flush_range(c, place, place);
    win.lies = c->links[place].lies;
    chain_stage_cut(c, x_lies);
    chain_clear(c, save, place);
    for (u32 i = c->size; i-- > save;) {
      *chain_slot(c, c->links[i].hash) = 0;
    }
    for (u32 i = place; i > save; i--) {
      c->links[i] = c->links[i - 1];
      c->links[i].prev += c->links[i].prev != NOWHERE && c->links[i].prev >= save;
    }
    c->links[save] = win;
    for (u32 i = save; i < c->size; i++) {
      *chain_slot(c, c->links[i].hash) = i + 1;
    }
    c->save = save + 1;
    c->best = save;
    chain_relink(c, place, save, win.height);
    chain_refresh(c, save, save);
    c->shift++;
    return;
  }
  u32 dst = ext ? win.prev + 1 : save;
  if (dst < place) {
    chain_clear(c, dst, place);
    while (c->size > dst) {
      *chain_slot(c, c->links[--c->size].hash) = 0;
    }
    c->links[dst] = win;
    *chain_slot(c, win.hash) = ++c->size;
    c->cut = dst < c->cut ? dst : c->cut;
    chain_relink(c, place, dst, win.height);
  }
  chain_flush_range(c, save, dst);
  c->save       = c->size;
  c->best       = dst;
  c->stage_work = 0;
  chain_refresh(c, save, dst);
  chain_stage_cut(c, 0);
}

static u32 chain_apply(Chain* c, u32 place) {
  static Near tmp;
  Link*  l     = &c->links[place];
  Near*  n     = &c->near[l->height % KEEP];
  Block* b     = &tmp.block;
  Mark   mark  = book_mark();
  Val    past  = val_hold(c->root);
  u64    fees  = 0;
  u64    spent = l->prev == NOWHERE ? 0 : chain_step(c, l->prev)->spent;
  u64    since = l->prev == NOWHERE ? 0 : chain_step(c, l->prev)->since;
  u64    keeps = KEEPS;
  u32    fill  = 0;
  Hash   keys[BLOCK_SIZE / TX_BYTES];
  *b        = chain_block(c, place);
  tmp.place = place;
  for (u64 i = 0; i < b->count; i++) {
    Hash key = chain_key(c, place, i);
    u32  z   = hash_zero(key);
    keys[i]  = z ? state_get(c->root, b->txns[i].from).key : key;
    fill    |= z;
    if (!tx_apply(&c->root, &b->txns[i], key, l->height, tmp.why[i])) {
      block_free(b);
      val_lose(c->root);
      c->root = past;
      vm_undo(mark);
      return 0;
    }
    fees += b->txns[i].fees;
  }
  if (fill && place >= c->save) {
    memcpy(c->stage + l->lies + 8 + b->size, keys, 32 * b->count);
  }
  Entry mine = state_get(c->root, b->mine);
  if (mine.kind == NONE) {
    mine = (Entry){USER, b->mine, 0, 0, 0};
  }
  mine.coin += block_reward(l->height) + fees;
  Val next = c->root;
  state_put(&next, b->mine, mine);
  block_free(&n->block);
  *n = tmp;
  tmp.block = (Block){0};
  val_keep(&next, TYPE_MAP);
  val_lose(c->root);
  val_lose(past);
  c->root = next;
  c->at   = place;
  Step* s = &c->steps[l->height % BACK];
  if (s->kept) {
    val_lose(s->root);
  }
  spent += KEEPS - keeps;
  *s = (Step){place, 1, spent, since, val_hold(c->root), book_mark()};
  for (;; s->since++) {
    Step* o = chain_step(c, c->line[s->since]);
    if (o && spent - o->spent <= HOLD) {
      break;
    }
    chain_lose(c, c->line[s->since]);
  }
  return 1;
}

// Marks the block at `place` and all that follow it as not valid. A block
// comes after its parent in the tree, so one pass finds them.
static void chain_bad(Chain* c, u32 place) {
  chain_bad_hash(c, c->links[place].hash, 1);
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
  while (to != NOWHERE && !(chain_step(c, to) && chain_step(c, to)->kept)) {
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
      c->fail = c->line[from];
      chain_bad(c, c->fail);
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

// Validates header/encoding and replays, stages, or commits a block.
static u32 chain_add(Chain* c, const u8* data, u64 size, u128 want) {
  u8    head[HEAD_BYTES];
  Link  l     = {.prev = NOWHERE};
  u64   after = START;
  u32   took  = HAVE;
  u32   more  = 0;
  u32   swapped = 0;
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
  if (chain_bad_hash(c, l.hash, 0) || chain_bad_hash(c, prev, 0)) {
    block_free(&b);
    return VOID;
  }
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
    took = l.prev == NOWHERE && !hash_zero(prev) ? LONE
         : l.bad ? VOID : head_fits(head, l.height, after, &diff);
    took = took == SOON && !c->file ? TOOK : took;
  }
  if (took == TOOK) {
    l.work += diff_work(diff);
    more    = l.work > chain_work(c);
    took    = want || more ? TOOK : WAIT;
  }
  u64 rec = 8 + size + 32 * b.count;
  if (!c->file && c->end + rec > c->full) {
    took = VOID;
  }
  if (c->file && took == TOOK && !more) {
    u32 keep = l.prev != NOWHERE && l.prev >= c->save ? l.prev + 1 : c->save;
    if (keep < c->size) {
      if (want <= c->stage_work && time_ms() - c->stage_time < 2000) {
        took = WAIT;
      } else {
        chain_drop(c, keep);
        slot    = chain_slot(c, l.hash);
        swapped = 1;
      }
    }
  }
  if (took != TOOK) {
    block_free(&b);
    return took;
  }
  l.lies = c->file ? c->stage_end : c->end;
  u32 place = chain_push(c, l, slot);
  block_free(&b);
  if (!c->file) {
    c->end += rec;
    c->save = c->size;
    c->best = !l.bad && more ? place : c->best;
    return TOOK;
  }
  if (c->stage_end + rec > TABLE_ROOM) {
    die("the stage file: full");
  }
  static const u8 zero[32 * (BLOCK_SIZE / TX_BYTES)];
  fwrite(&size, 1, 8, c->stage_file);
  fwrite(data, 1, size, c->stage_file);
  fwrite(zero, 1, rec - 8 - size, c->stage_file);
  file_flush(c->stage_file, "the stage file: cannot write");
  c->stage_end += rec;
  if (!more) {
    c->stage_time = time_ms();
    c->stage_work = swapped || want > c->stage_work ? want : c->stage_work;
    return TOOK;
  }
  u32 was = c->best;
  if (!chain_stand(c, place)) {
    u32 to = c->fail >= c->save ? c->fail
           : c->links[c->save].bad ? c->save : place;
    u32 on_tip = l.prev != NOWHERE && l.prev + 1 == place;
    chain_stand(c, was);
    chain_drop(c, to);
    c->stage_work = to < place || on_tip ? 0 : c->stage_work;
    return VOID;
  }
  chain_commit(c, place);
  return TOOK;
}

// Starts a chain with the blocks of its directory's file, to which the
// next ones go; with no directory, the file is new, and has no name.
static void chain_init(Chain* c, const char* dir) {
  char path[1024];
  *c = (Chain){.best = NOWHERE, .at = NOWHERE, .cut = NOWHERE};
  c->links  = table_make(dir, &c->links_file);
  c->kids   = table_make(dir, &c->kids_file);
  c->line   = table_make(dir, &c->line_file);
  c->stage  = table_make(dir, &c->stage_file);
  c->root   = map_none();
  c->origin = book_mark();
  FILE* file = dir ? fopen(dir_path(path, dir, "blocks"), "a+b") : tmpfile();
  if (!file) {
    die("cannot write the blocks file");
  }
  int fd   = fileno(file);
  u64 full = c->full = (u64)lseek(fd, 0, SEEK_END);
  c->map = mmap(NULL, BLOCKS_ROOM, PROT_READ, MAP_SHARED, fd, 0);
  if (c->map == MAP_FAILED) {
    die("cannot map the blocks file");
  }
  while (c->end + 8 <= full) {
    Reader b = chain_at(c->map, c->end);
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
  chain_lead(c);
}
