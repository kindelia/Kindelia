// Node
// ====
//
// A node: the chain, the transactions that wait for a block (the pool),
// the block being built from them, the miners that try to place it, and
// the peers it tells and hears. Nothing here is the chain's rule. Which
// blocks are taken, what a peer's walk proves, what is asked (node_ask)
// and answered (node_serve), and which Txs the pool holds: SPEC.md,
// section 10 (Sync, Pool).
//
// The pool holds only Txs that can land. A key signs once, so the Txs of
// one account are a chain, each signed by the key that the one before it
// names; a Tx joins if its key is its account's after the pool's Txs of
// that account, and if the account can pay their fees and its own. Its
// signature is opened once, as it is read, and the pool keeps the key
// (Tx). When the best block changes, each Tx is asked the same again, in
// the order they came: one that landed, or whose chain broke, can never
// land, and leaves. The block being built takes units: an account's Txs
// in no block, up to one of them, bid as one, their fees against the
// share of a block that their sums ask (the larger of their work's and of
// their size's). The unit that pays most goes in whole or not at all,
// while one fits: so a Tx that pays well lands its account's Txs before
// it. A unit of several, one of which cannot pay, leaves the state as it
// was; its share is lost to this block's units of several, one block's at
// most, and that Tx bids alone from then on. A full pool takes a Tx only
// if it pays more than one that is the last of its chain, which leaves.
// When blocks leave the best line, their Txs go back to the pool, first in
// it. A Tx that comes builds no block: the block being built is built by
// the second's tick, or by a new best block, and only by a node that
// mines: no other runs a body that no block holds.
//
// A node hears its peers alone, but for a hello and a question that says
// its token (see Net), and spends on a block only what work pays for (see
// Chain). What a peer says waits at that peer, its Txs apart, and is done
// in turns: so no peer keeps a node from what the others say, and no Tx
// from a block.
//
// The heads that a peer shows are that peer's walk: each is
// checked against the one before it, from a block of the tree on, and only
// its hash is kept, 2^16 of them at most (a longer line is proved through
// marks, a walk at a time: peer_head). What a peer sends is of its line: a
// head or a block that the tree has and the walk does not hold starts the
// walk anew after it. While a walk is worth more than the best block, its
// blocks are wanted: one that comes with the walk's next hash is taken,
// whatever it is worth alone. So what is taken of a line is what its heads
// proved, and nothing else. A block that is not taken (it lost a race, its
// parent is not known, its time has not come) is held, 64 at the most, and
// unless its time has not come its head is given to its sender's walk:
// when the next block of that line comes, the two are a walk worth more
// than the best, and both are taken.
//
// A node asks a peer that names a best block it does not know, or sends a
// block that joins nothing it knows or holds: for blocks, or for the heads
// of a walk not yet worth enough (node_ask), and is answered after the
// last block that the two lines share (node_serve), by one message; a
// peer is asked one question at a time (see Net). What a peer's place may
// be sent this way is bounded: 16 times BLOCK_SIZE bytes a second, 64
// times at once; and so is, as one, each 64th of the IPs with no place.

// Types
// -----

// A Tx of the pool, over its own bytes, the key that its signature opened
// to, and its place in the block being built, from 1 (0: it is not in
// it). `late`: 2, it could not pay alone, until any Tx lands; 1, it could
// not pay in a unit, and bids alone from then on. `told` is the clock's
// second when it was last told to the peers. The rest is node_pack's own,
// written anew each time before it is read: `prev`, its account's Tx
// before it in the pool; `fees`, `work` and `room`, the sums of its unit:
// its account's Txs in no block, up to it.
typedef struct Wait Wait;
struct Wait {
  u8*   data;
  u64   size;
  Tx    tx;
  Hash  key;
  u32   used;
  u32   late;
  u64   told;
  Wait* prev;
  u64   fees;
  u64   work;
  u64   room;
};

// A block that is not taken yet, and its hash: its parent is not known, it
// is not the best nor wanted, or its time has not come.
typedef struct {
  u8*  data;
  u64  size;
  Hash hash;
} Held;

// What the miners work on: the block's core hash and difficulty, under a
// number that changes with it (`turn`); and the nonce one found, with the
// turn it was found for. `wake` is a pipe that tells the loop.
typedef struct {
  pthread_mutex_t lock;
  Hash core;
  Diff diff;
  u64  turn;
  u32  done;
  u64  done_nonc;
  u64  done_turn;
  int  wake[2];
} Job;

// The most Txs that wait.
#ifndef POOL_SIZE
#define POOL_SIZE 1024
#endif

typedef struct {
  Chain chain;
  Net   net;
  Wait  pool[POOL_SIZE];
  u32   pool_size;
  u32   least[2];
  Held  held[64];
  u32   held_next;
  Hash  mine;
  u32   mining;
  Bytes block;
  u64   block_work;
  u64   block_size;
  u32   block_txns;
  u32   stale;
  Job   job;
  int   http;
  char  why[160];
} Node;

// Constants
// ---------

// The bytes of blocks that a peer may be sent a second, on its asking, and
// the most that it may be sent at once.
#define SERVE_RATE (16 * BLOCK_SIZE)
#define SERVE_MOST (64 * BLOCK_SIZE)

// A peer is not asked twice within this long (ms), unless its answer came
// and brought a head or a block: one that is lost, or brought nothing, is
// not asked again before the peer next says its best block.
#define ASK_WAIT 1000

// While fewer of its peers than this speak, a node asks one of them each
// second for a name, and says hello to the address named.
#define SEEK 8

// The heads that a peer is sent at once.
#define SERVE_HEADS 256

// The most heads of a walk, and the most marks of a line.
#ifndef WALK_MOST
#define WALK_MOST ((u32)1 << 16)
#endif

// Peer
// ----

// Starts a peer's walk anew, after the block of the tree at `base`. The
// marks of a line that is not proved are forgotten: this is another line.
static void peer_start(Chain* c, Peer* p, u32 base) {
  Link* l = base == NOWHERE ? NULL : &c->links[base];
  p->size = 0;
  p->took = 0;
  p->open = 0;
  p->base = base;
  p->high = l ? l->height + 1 : 0;
  p->time = l ? l->time : START;
  p->work = l ? l->work : 0;
  p->full = p->goal ? p->full : 0;
}

// Takes a head into a peer's walk: TOOK if it is the walk's next, or its
// first, come again (the blocks of a walk come after its heads). The
// head of a block of the tree that the walk does not hold starts the walk
// anew after that block (HAVE): the peer's line is another now. So does
// any other head whose parent is in the tree, and is not the walk's
// last. A head whose parent is neither is left (LONE), and so is
// one that is no head there (VOID) and one ahead of the clock (SOON): the
// walk stands as it was.
//
// A line may be longer than a walk. A full walk of a line not yet proved
// keeps its last hash as a mark, and goes on from it. Proved, the line's
// last head is its last mark, its worth its goal, and the walk starts anew
// from the line's first block: each walk of it now ends at the next mark
// (a head past it is left: WAIT), and one that is full before that is of
// another line: the proof is void.
static u32 peer_head(Chain* c, Peer* p, const u8* head) {
  Hash hash  = head_hash(head);
  u32  place = chain_find(c, hash);
  Hash prev;
  Diff diff;
  memcpy(prev.byte, head, 32);
  if (place != NOWHERE) {
    u64 nth = c->links[place].height + p->size - p->high;
    if (nth >= p->size || !hash_same(hash, p->line[nth])) {
      peer_start(c, p, place);
    }
    return HAVE;
  }
  if (p->size && hash_same(hash, p->line[0])) {
    return TOOK;
  }
  if (!p->size || !hash_same(prev, p->line[p->size - 1])) {
    place = chain_find(c, prev);
    if (place == NOWHERE && !hash_zero(prev)) {
      return LONE;
    }
    peer_start(c, p, place);
  }
  u32 fits = head_fits(head, p->high, p->time, &diff);
  u32 over = p->size == WALK_MOST;
  u32 ends = p->goal && p->size
          && hash_same(p->line[p->size - 1], p->marks[p->mark]);
  if (fits != TOOK || ends) {
    return fits != TOOK ? fits : WAIT;
  }
  if (over && (p->goal || p->full == WALK_MOST)) {
    p->goal = 0;
    peer_start(c, p, p->base);
    return VOID;
  }
  p->line  = p->line ? p->line : malloc(WALK_MOST * sizeof *p->line);
  p->marks = p->marks ? p->marks : malloc((WALK_MOST + 1) * sizeof *p->marks);
  if (over) {
    p->marks[p->full++] = p->line[0] = p->line[p->size - 1];
    p->size = 1;
  }
  p->line[p->size++] = hash;
  p->high++;
  p->time  = head_time(head);
  p->work += diff_work(diff);
  if (!p->goal && p->full && p->work > chain_work(c)) {
    p->marks[p->full++] = hash;
    p->goal = p->work;
    p->mark = 0;
    peer_start(c, p, p->base);
  }
  return TOOK;
}

// The heads of an answer that a peer's walk is yet to take. An answer
// starts after the newest block that the question named and the peer's
// line holds. When that block is the walk's base, the answer brings again
// the heads that the walk holds, from its first on. If it brings them all,
// the heads after them are the walk's next. If it leaves them before the
// walk's last and goes on, the peer's line is another from there: the walk
// starts anew after its base, and takes the answer whole. An answer that
// ends before the walk's last says nothing new, and a line with marks is
// walked as it was.
static Reader peer_again(Chain* c, Peer* p, Reader r) {
  Reader rest = r;
  u32    same = 0;
  while (rest.size >= HEAD_BYTES && same < p->size &&
         hash_same(head_hash(rest.data), p->line[same])) {
    reader_take(&rest, HEAD_BYTES);
    same++;
  }
  if (same == p->size && !p->full) {
    return rest;
  }
  if (same && rest.size >= HEAD_BYTES && !p->full) {
    peer_start(c, p, p->base);
  }
  return r;
}

// Whether a block of a peer's walk is wanted: the tree lacks one (`took`
// steps over those that it has), and the walk is worth more than the best
// block; or, of a line with marks, its goal is, and the walk ends at its
// mark. Once the tree has such a walk whole, the next starts after it.
static u32 peer_wants(Chain* c, Peer* p) {
  while (p->took < p->size && chain_find(c, p->line[p->took]) != NOWHERE) {
    p->took++;
  }
  if (!p->goal) {
    return p->work > chain_work(c) && p->took < p->size;
  }
  Hash mark = p->marks[p->mark];
  u32  ends = p->size && hash_same(p->line[p->size - 1], mark);
  if (p->goal <= chain_work(c)) {
    p->goal = 0;
  } else if (ends && p->took == p->size) {
    p->mark++;
    p->goal = p->mark < p->full ? p->goal : 0;
    peer_start(c, p, chain_find(c, mark));
  }
  return p->goal && ends && p->took < p->size;
}

// Node
// ----

static u64 node_height(Node* n) {
  Chain* c = &n->chain;
  return c->best == NOWHERE ? 0 : c->links[c->best].height + 1;
}

// Builds the next block from the pool's used Txs, in the order they were
// applied, at the clock's time, and hands it to the miners: unless a Tx
// joined the pool since those were applied, when the miners keep the last
// block built until the tick builds the next.
static void node_job(Node* n) {
  Chain* c    = &n->chain;
  Link*  best = c->best == NOWHERE ? NULL : &c->links[c->best];
  u64    time = time_now();
  u64    last = START;
  Hash   prev = {{0}};
  if (!n->mining || n->stale) {
    return;
  }
  if (best) {
    prev = best->hash;
    last = best->time;
    time = time > last ? time : last;
  }
  n->block.size = 0;
  bytes_push_hash(&n->block, prev);
  bytes_push_u64(&n->block, time);
  bytes_push_u64(&n->block, 0);
  bytes_push_hash(&n->block, n->mine);
  bytes_push_u64(&n->block, n->block_txns);
  for (u32 place = 1; place <= n->block_txns; place++) {
    for (u32 i = 0; i < n->pool_size; i++) {
      if (n->pool[i].used == place) {
        bytes_push(&n->block, n->pool[i].data, n->pool[i].size);
      }
    }
  }
  pthread_mutex_lock(&n->job.lock);
  n->job.core = block_core(n->block.data, n->block.size);
  n->job.diff = diff_at(node_height(n), last);
  n->job.turn++;
  pthread_mutex_unlock(&n->job.lock);
}

// Pool
// ----

// The share of a block that a work and a size ask, the larger of the two
// (times the two limits).
static u128 wait_share(u64 work, u64 size) {
  u128 a = (u128)work * BLOCK_SIZE;
  u128 b = (u128)size * BLOCK_WORK;
  return a > b ? a : b;
}

// Whether the Tx a pays more than b for the share that it asks.
static u32 wait_more(const Wait* a, const Wait* b) {
  return (u128)a->tx.fees * wait_share(b->tx.work, b->tx.size)
       > (u128)b->tx.fees * wait_share(a->tx.work, a->tx.size);
}

// The least fee that a pool takes of a Tx: FLOOR units a byte of the share
// of a block that it asks. The pools' rule, not the chain's: a block may
// hold a Tx that pays less.
#ifndef FLOOR
#define FLOOR 1
#endif

static u128 fee_least(const Tx* tx) {
  u128 asks = (u128)FLOOR * wait_share(tx->work, tx->size);
  return (asks + BLOCK_WORK - 1) / BLOCK_WORK;
}

// Whether the Tx w pays the least fee, and can land after the best block
// and the first `size` Txs of the pool: its account has the coin for their
// fees and its own, and its key is the account's after them. If not,
// n->why says.
static u32 pool_takes(Node* n, const Wait* w, u32 size) {
  Entry from = state_get(chain_root(&n->chain), w->tx.from);
  Hash  key  = from.key;
  u64   coin = from.coin;
  u32   ok   = from.kind == USER;
  for (u32 i = 0; ok && i < size; i++) {
    Wait* before = &n->pool[i];
    if (hash_same(before->tx.from, w->tx.from)) {
      key   = before->tx.next;
      ok    = coin >= before->tx.fees;
      coin -= ok ? before->tx.fees : 0;
    }
  }
  if (!ok || coin < w->tx.fees || w->tx.fees < fee_least(&w->tx)) {
    snprintf(n->why, sizeof n->why, "the fee is under the least, or more "
             "than the account has");
    return 0;
  }
  if (!hash_same(key, w->key)) {
    snprintf(n->why, sizeof n->why, "the signature is not of the account's "
             "key, after the transactions of it that wait");
    return 0;
  }
  return 1;
}

// Reads a Tx's bytes: 1, and the Tx over a copy of them in *w; or 0, and
// n->why says (*same: its equal in the pool). The cheap checks come first:
// the signature's is the last.
static u32 wait_read(Node* n, const u8* data, u64 size, Wait* w,
                     Wait** same) {
  *w = (Wait){.data = malloc(size + 1), .size = size};
  memcpy(w->data, data, size);
  Reader r = {w->data, size, 0};
  snprintf(n->why, sizeof n->why, "not a transaction");
  u32 ok = size <= BLOCK_SIZE && tx_read(&r, &w->tx) && !r.size;
  ok = ok && w->tx.work <= BLOCK_WORK && w->tx.size <= BLOCK_SIZE;
  ok = ok && w->tx.size >= tx_bytes(&w->tx);
  ok = ok && hash_sum(tx_digest(&w->tx)) == SIGN_SUM;
  for (u32 i = 0; ok && i < n->pool_size; i++) {
    if (hash_same(n->pool[i].tx.hash, w->tx.hash)) {
      snprintf(n->why, sizeof n->why, "already in the pool");
      *same = &n->pool[i];
      ok    = 0;
    }
  }
  if (!ok) {
    free(w->data);
    return 0;
  }
  w->key = tx_key(&w->tx);
  return 1;
}

// Puts a Tx in the pool, at a place of it.
static void pool_put(Node* n, Wait w, u32 place) {
  Wait* at = &n->pool[place];
  memmove(at + 1, at, (n->pool_size++ - place) * sizeof *at);
  *at = w;
}

// Takes the Tx at a place out of the pool.
static void pool_drop(Node* n, u32 place) {
  Wait* at = &n->pool[place];
  free(at->data);
  memmove(at, at + 1, (--n->pool_size - place) * sizeof *at);
}

// After the pool changed, if it is full: the places of the two Txs that
// pay least of those that are the last of their account's (the latest
// come, of two that pay the same), least first. A Tx that pays more than
// the first, or than the second if the first is of its account, takes its
// place: so a refusal costs one comparison. Whatever changes the pool calls
// this after: the Tx at the first place is read with no check of the place.
static void pool_least(Node* n) {
  u32* l = n->least;
  l[0] = l[1] = POOL_SIZE;
  for (u32 i = n->pool_size; n->pool_size == POOL_SIZE && i--;) {
    Wait* at   = &n->pool[i];
    u32   last = 1;
    for (u32 k = i + 1; last && k < n->pool_size; k++) {
      last = !hash_same(n->pool[k].tx.from, at->tx.from);
    }
    if (last && (l[0] == POOL_SIZE || wait_more(&n->pool[l[0]], at))) {
      l[1] = l[0];
      l[0] = i;
    } else if (last && (l[1] == POOL_SIZE || wait_more(&n->pool[l[1]], at))) {
      l[1] = i;
    }
  }
}

// Puts in the block being built the units of the pool, while one fits
// whole: the one whose sums pay most, all of it or none: a Tx that pays
// well lands its account's Txs before it. If one of a unit of many cannot
// pay, the state is as it was, and the unit's share is lost to this
// block's units of many: one block's at most.
static void node_pack(Node* n) {
  static Wait none;
  Chain* c    = &n->chain;
  Wait*  end  = n->pool + n->pool_size;
  u128   lost = 0;
  for (u32 i = 0; i < n->pool_size; i++) {
    Wait* w = &n->pool[i];
    w->prev = &none;
    for (u32 k = i; k-- && w->prev == &none;) {
      Wait* p = &n->pool[k];
      w->prev = hash_same(p->tx.from, w->tx.from) ? p : &none;
    }
  }
  for (;;) {
    Wait* best = NULL;
    u128  most = 0;
    for (Wait* w = n->pool; w < end; w++) {
      Wait* p   = w->prev;
      u32   bad = w->late & 2 || (p->room && (w->late || p->late));
      w->fees = w->used ? 0 : w->tx.fees + p->fees;
      w->work = w->used ? 0 : w->tx.work + p->work;
      w->room = w->used ? 0 : bad ? BLOCK_SIZE + 1 : w->tx.size + p->room;
      u128  asks = wait_share(w->work, w->room);
      if (w->room && n->block_work + w->work <= BLOCK_WORK
          && n->block_size + w->room <= BLOCK_SIZE
          && (!p->room || lost + asks <= (u128)BLOCK_WORK * BLOCK_SIZE)
          && (!best || (u128)w->fees * most > (u128)best->fees * asks)) {
        best = w;
        most = asks;
      }
    }
    if (!best) {
      return;
    }
    Mark  mark = book_mark();
    Val   past = val_hold(c->root);
    u32   many = best->room > best->tx.size;
    Wait* fail = NULL;
    for (Wait* w = n->pool; !fail && w <= best; w++) {
      u32 of = w->room && hash_same(w->tx.from, best->tx.from);
      if (of && !tx_apply(&c->root, &w->tx, w->key, node_height(n), n->why)) {
        fail = w;
      }
    }
    if (fail) {
      val_lose(c->root);
      c->root = past;
      vm_undo(mark);
      fail->late |= many ? 1 : 2;
      lost       += many ? most : 0;
      continue;
    }
    val_lose(past);
    n->block_work += best->work;
    n->block_size += best->room;
    c->ahead       = 1;
    for (Wait* w = n->pool; w < end; w++) {
      if (w <= best && w->room && hash_same(w->tx.from, best->tx.from)) {
        w->used = ++n->block_txns;
      }
      w->late &= 1;
    }
  }
}

// After the best block changed, from the one at `was`: the state stands
// after it; the Txs of the blocks that left the best line go back to the
// pool if it takes them, before the others, as they came, while it has room
// (walked back with each `prev` turned to the block after, then forth with
// it turned back); the Txs that can no longer land leave it; and a node
// that mines builds its block again: no other runs a Tx that no block
// holds.
static void node_fill(Node* n, u32 was) {
  Chain* c    = &n->chain;
  u32    left = NOWHERE;
  u32    at   = 0;
  chain_stand(c, c->best);
  while (was != NOWHERE && !chain_leads(c, was)) {
    u32 prev = c->links[was].prev;
    c->links[was].prev = left;
    left = was;
    was  = prev;
  }
  while (left != NOWHERE) {
    Block b = chain_block(c, left);
    for (u64 i = 0; i < b.count && n->pool_size < POOL_SIZE; i++) {
      Bytes tx = {0};
      tx_push(&tx, &b.txns[i]);
      Wait w = {tx.data, tx.size, b.txns[i], chain_key(c, left, i)};
      w.tx.body = tx.data + tx.size - w.tx.body_size - sizeof w.tx.sign.byte;
      if (pool_takes(n, &w, at)) {
        pool_put(n, w, at++);
      } else {
        free(tx.data);
      }
    }
    block_free(&b);
    u32 next = c->links[left].prev;
    c->links[left].prev = was;
    was  = left;
    left = next;
  }
  u32 kept = 0;
  for (u32 i = 0; i < n->pool_size; i++) {
    Wait w = n->pool[i];
    w.used  = 0;
    w.late &= 1;
    if (pool_takes(n, &w, kept)) {
      n->pool[kept++] = w;
    } else {
      free(w.data);
    }
  }
  n->pool_size  = kept;
  pool_least(n);
  n->block_work = 0;
  n->block_size = 0;
  n->block_txns = 0;
  n->stale      = 0;
  if (n->mining) {
    node_pack(n);
  }
  n->why[0] = 0;
  node_job(n);
}

// Takes a Tx's bytes, from a peer or a wallet (from NULL): 1 if it joined
// the pool, or waits in it and a wallet gives it again, in a second when
// it was not told: then it is told to the peers, and waits for the next
// block that is built; 0 if not. n->why says which.
static u32 node_tx(Node* n, const u8* data, u64 size, Addr* from) {
  Wait  w;
  Wait* same = NULL;
  if (!wait_read(n, data, size, &w, &same)) {
    if (!same || from || same->told == time_now()) {
      return 0;
    }
    same->told = time_now();
  } else {
    u32 ok = pool_takes(n, &w, n->pool_size);
    if (ok && n->pool_size == POOL_SIZE) {
      u32 least = n->least[hash_same(n->pool[n->least[0]].tx.from, w.tx.from)];
      ok = least < POOL_SIZE && wait_more(&w, &n->pool[least]);
      if (ok) {
        pool_drop(n, least);
      }
      snprintf(n->why, sizeof n->why, "the pool is full, and pays more");
    }
    if (!ok) {
      free(w.data);
      return 0;
    }
    w.told = time_now();
    pool_put(n, w, n->pool_size);
    pool_least(n);
    n->stale = 1;
  }
  net_tell(&n->net, from, 't', data, size);
  snprintf(n->why, sizeof n->why, "waits for the next block");
  return 1;
}

// Whether the block of this hash is wanted: it is the next of a walk.
static u32 node_wants(Node* n, Hash hash) {
  for (u32 i = 0; i < n->net.size; i++) {
    Peer* p = &n->net.peers[i];
    if (peer_wants(&n->chain, p) && hash_same(p->line[p->took], hash)) {
      return 1;
    }
  }
  return 0;
}

// Whether a block of this hash is held.
static u32 node_holds(Node* n, Hash hash) {
  for (u32 i = 0; i < 64; i++) {
    if (n->held[i].data && hash_same(n->held[i].hash, hash)) {
      return 1;
    }
  }
  return 0;
}

// Holds a block for later, in place of the oldest one held.
static void node_hold(Node* n, const u8* data, u64 size, Hash hash) {
  Held* h = &n->held[n->held_next++ % 64];
  free(h->data);
  h->data = malloc(size);
  h->size = size;
  h->hash = hash;
  memcpy(h->data, data, size);
}

// Gives a block's bytes to the chain, as wanted if it is the next of a
// walk. Of a block that is not taken now, *head is its head. The job is
// locked meanwhile: no miner works beside a block that is being applied.
static u32 node_add(Node* n, const u8* data, u64 size, u8* head) {
  pthread_mutex_lock(&n->job.lock);
  u32 took = chain_add(&n->chain, data, size, 0);
  if (took != TOOK && took != VOID) {
    block_head(data, size, head);
  }
  if (took == WAIT && node_wants(n, head_hash(head))) {
    took = chain_add(&n->chain, data, size, 1);
  }
  pthread_mutex_unlock(&n->job.lock);
  return took;
}

// Asks a peer for what this node lacks of its line. With a walk of it that
// is wanted, the blocks ('g') after the last block that the tree has of
// the walk; with one that is not, the heads ('n') after its last, or after
// its base if it has none, if the peer's last answer of heads was full (a
// short one is the end of the peer's line: such a walk is stale) or its
// line has a mark to reach; else the blocks after this node's best. The
// question says the peer's token, names that block, then the best line's
// hashes: the last one,
// each of the first 4 one lower than the one before, then twice as far
// each time, then 32 zeros (the hash before the first block). Not twice
// within ASK_WAIT, unless it `must`: the last answer came.
static void node_ask(Node* n, Peer* p, u32 must) {
  Chain* c    = &n->chain;
  Bytes  b    = {0};
  u64    now  = time_ms();
  u64    step = 1;
  u32    want = peer_wants(c, p);
  u32    more = !want && (p->goal || p->open);
  Hash   at   = {{0}};
  if (!must && now - p->asked < ASK_WAIT) {
    return;
  }
  p->asked = now;
  if (p->base != NOWHERE && (want || more)) {
    at = c->links[p->base].hash;
  }
  if (want && p->took) {
    at = p->line[p->took - 1];
  } else if (more && p->size) {
    at = p->line[p->size - 1];
  }
  bytes_push_u64(&b, p->token);
  if (want || more) {
    bytes_push_hash(&b, at);
  }
  for (u64 h = node_height(n), i = 0; h && i < 29; i++) {
    h    = h > step ? h - step : 0;
    step = i < 3 ? 1 : 2 * step;
    bytes_push_hash(&b, c->links[c->line[h]].hash);
  }
  bytes_push_hash(&b, (Hash){{0}});
  net_send(&n->net, p->addr, more ? 'n' : 'g', b.data, b.size);
  bytes_free(&b);
}

// The bytes of blocks that an address may be sent now: its place's, or
// with no place those of its IP's share, one of 64.
static u64* node_owes(Net* net, Addr to) {
  Peer* p = net_find(net, to);
  to.sin_port = 0;
  u32 i    = p ? (u32)(p - net->peers) : 64 + net_token(net, to) % 64;
  u64 now  = time_ms();
  u64 more = net->owed[i] + (now - net->paid[i]) * SERVE_RATE / 1000;
  net->owed[i] = more < SERVE_MOST ? more : SERVE_MOST;
  net->paid[i] = now;
  return &net->owed[i];
}

// Answers an address that named blocks, after the first of them that the best
// line holds (32 zeros name the one before the first block), with one
// message: the line's next heads ('d'), if it asked for heads ('n'), or if
// that block is not the first that it named (the two lines part there, and
// the heads say what this one is worth); else the line's next blocks
// ('a'), each after its size, as many as a message holds. If the line
// holds none of them, or no block after, nothing.
static void node_serve(Node* n, Addr to, u8 kind, Reader r) {
  Chain* c     = &n->chain;
  u64    top   = node_height(n);
  u64    from  = top;
  u32    named = 0;
  Bytes  all   = {0};
  u64*   owed  = node_owes(&n->net, to);
  for (u32 held = 0; r.size >= 32 && !held; named++) {
    Hash hash  = reader_hash(&r);
    u32  place = chain_find(c, hash);
    u32  zero  = hash_zero(hash);
    held = zero || (place != NOWHERE && chain_leads(c, place));
    from = !held ? top : zero ? 0 : c->links[place].height + 1;
  }
  kind = kind == 'n' || named > 1 ? 'd' : 'a';
  for (u64 h = from; h < top && (kind == 'a' || h < from + SERVE_HEADS); h++) {
    Link*  l    = &c->links[c->line[h]];
    Reader b    = chain_bytes(c, l->lies);
    u64    size = kind == 'd' ? HEAD_BYTES : 8 + b.size;
    if (all.size + size > 32 * CHUNK || *owed < size) {
      break;
    }
    *owed -= size;
    if (kind == 'd') {
      bytes_push(&all, b.data, 80);
      bytes_push_hash(&all, l->pack);
    } else {
      bytes_push_u64(&all, b.size);
      bytes_push(&all, b.data, b.size);
    }
  }
  if (all.size) {
    net_send(&n->net, to, kind, all.data, all.size);
  }
  bytes_free(&all);
}

// After a block's bytes were taken: if the best block is no longer the
// one at `was`, it is said, the block is told to the peers but `not`, and
// the pool follows.
static void node_best(Node* n, u32 was, const u8* data, u64 size, Addr* not) {
  Chain* c = &n->chain;
  if (c->best == was) {
    return;
  }
  Link* l = &c->links[c->best];
  printf("block %llu %s, %llu txs\n", (unsigned long long)l->height,
         hash_text(l->hash),
         (unsigned long long)c->near[l->height % KEEP].block.count);
  fflush(stdout);
  net_tell(&n->net, not, 'b', data, size);
  node_fill(n, was);
}

// Tries the blocks held again, while any of them joins.
static void node_held(Node* n) {
  for (u32 again = 1; again;) {
    again = 0;
    for (u32 i = 0; i < 64; i++) {
      Held h = n->held[i];
      u8   head[HEAD_BYTES];
      if (!h.data) {
        continue;
      }
      n->held[i] = (Held){0};
      u32 best = n->chain.best;
      u32 took = node_add(n, h.data, h.size, head);
      if (took == LONE || took == WAIT || took == SOON) {
        n->held[i] = h;
        continue;
      }
      again |= took == TOOK;
      node_best(n, best, h.data, h.size, NULL);
      free(h.data);
    }
  }
}

// Takes a block's bytes, from a peer or a miner (from NULL). One that is
// not taken now is held; if its time has come, its head joins its sender's
// walk, as does the head of one that the tree has: what a peer sends is of
// its line. If it does not (its parent is not known, in the tree or in the
// walk) and its parent is not held either, its sender is asked. A new best
// block is told to the peers. After a block that joined, or made its
// sender's walk wanted, the blocks held are tried.
static u32 node_block(Node* n, const u8* data, u64 size, Peer* from) {
  Chain* c    = &n->chain;
  u32    best = c->best;
  u8     head[HEAD_BYTES];
  Hash   prev;
  u32    took = node_add(n, data, size, head);
  if (took == LONE || took == WAIT || took == SOON) {
    node_hold(n, data, size, head_hash(head));
  }
  if (from && took >= HAVE && took <= WAIT) {
    memcpy(prev.byte, head, 32);
    if (peer_head(c, from, head) > HAVE && !node_holds(n, prev)) {
      node_ask(n, from, 0);
    }
  }
  node_best(n, best, data, size, from ? &from->addr : NULL);
  if (took == TOOK || (from && peer_wants(c, from))) {
    node_held(n);
  }
  return took;
}

// Whether a peer speaks: it proved its address, and spoke of late.
static u32 peer_speaks(Peer* p) {
  return p->known && time_ms() - p->seen < QUIET;
}

// Says hello to addr: the network's two numbers, this node's token for the
// address, `yours`, the token that the address gave (0: none yet),
// whether an answer is asked, and any one peer that speaks (its IP, then
// its port; 0: none).
static void node_hello(Node* n, Addr addr, u64 yours, u32 ask) {
  Net*  net = &n->net;
  Peer* q   = &net->peers[net->size ? net->name % net->size : 0];
  u32   say = peer_speaks(q) && !addr_same(q->addr, addr);
  u64   ip  = ntohl(q->addr.sin_addr.s_addr);
  u64   who = say ? ip << 16 | ntohs(q->addr.sin_port) : 0;
  Bytes b   = {0};
  bytes_push_u64(&b, START);
  bytes_push_u64(&b, LEVEL);
  bytes_push_u64(&b, net_token(&n->net, addr));
  bytes_push_u64(&b, yours);
  bytes_push_u64(&b, ask);
  bytes_push_u64(&b, who);
  net_send(net, addr, 'h', b.data, b.size);
  bytes_free(&b);
}

// Takes a hello. One that does not say this node's token back is answered
// with it and with the sender's own, asking for an answer: nothing more is
// done for it. One that does takes a place if it has none and there is
// one, and is answered if it asks; a peer that says it is asked: so a node
// follows a peer that has no place for it. The address that it names is
// said hello, if it has no place and the hello answers one that asked for
// a name (node_tick): so a node finds peers, past those given by hand, at
// its own pace. Its own hello (`mine` is its token for the sender) is
// dropped.
static void node_greet(Node* n, Addr from, Reader r) {
  u64 start = reader_u64(&r);
  u64 level = reader_u64(&r);
  u64 mine  = reader_u64(&r);
  u64 yours = reader_u64(&r);
  u64 ask   = reader_u64(&r);
  u64 who   = reader_u64(&r);
  u64 token = net_token(&n->net, from);
  if (r.bad || start != START || level != LEVEL || mine == token) {
    return;
  }
  if (yours != token) {
    node_hello(n, from, mine, 1);
    return;
  }
  Peer* p = net_peer(&n->net, from, 0);
  if (p) {
    p->known = 1;
    p->token = mine;
  }
  if (ask) {
    node_hello(n, from, mine, 0);
  }
  if (!p) {
    return;
  }
  node_ask(n, p, 0);
  from.sin_port        = htons((uint16_t)who);
  from.sin_addr.s_addr = htonl((uint32_t)(who >> 16));
  if (p->sought && who && !net_find(&n->net, from)) {
    node_hello(n, from, 0, 1);
  }
  p->sought = 0;
}

// Takes a message: a hello of anyone, a question of any address that says
// its token; what else a peer says waits at its place, a Tx apart, each
// SERVE_MOST bytes at the most: one that does not fit is as if not heard.
static void node_hear(Node* n, u8 kind, Addr from, Reader r) {
  Peer* p = net_find(&n->net, from);
  if (kind == 'h') {
    node_greet(n, from, r);
    return;
  }
  if ((kind == 'n' || kind == 'g') &&
      reader_u64(&r) == net_token(&n->net, from)) {
    node_serve(n, from, kind, r);
  }
  if (!p || !p->known) {
    return;
  }
  p->seen = time_ms();
  Bytes* b = &p->waits[kind == 't'];
  if (b->size + 8 + r.size <= SERVE_MOST) {
    bytes_push_u64(b, r.size << 8 | kind);
    bytes_push(b, r.data, r.size);
  }
}

// Does a peer's message.
static void node_take(Node* n, Peer* p, u8 kind, Reader r) {
  Chain* c = &n->chain;
  switch (kind) {
    case 'p': {
      Hash hash = reader_hash(&r);
      if (!r.bad && (chain_find(c, hash) == NOWHERE || peer_wants(c, p))) {
        node_ask(n, p, 0);
      }
      return;
    }
    case 'd': {
      u32 full = r.size == SERVE_HEADS * HEAD_BYTES;
      u32 took = TOOK;
      r = peer_again(c, p, r);
      while (r.size >= HEAD_BYTES && took <= HAVE) {
        took = peer_head(c, p, reader_take(&r, HEAD_BYTES));
      }
      p->open = full && took <= HAVE;
      if (peer_wants(c, p)) {
        node_held(n);
      }
      if (peer_wants(c, p) || p->open) {
        node_ask(n, p, 1);
      }
      return;
    }
    case 'a': {
      u32 tree = c->size;
      while (r.size) {
        u64       size = reader_u64(&r);
        const u8* data = reader_take(&r, size);
        if (!r.bad) {
          node_block(n, data, size, p);
        }
      }
      if (c->size > tree) {
        node_ask(n, p, 1);
      }
      return;
    }
    case 'b':
      node_block(n, r.data, r.size, p);
      return;
    case 't':
      node_tx(n, r.data, r.size, &p->addr);
      return;
  }
}

// Does the first message that waits at one peer (`txs`: the first Tx), the
// peers in turn, and says whether one did: one waits 64 such at most. The
// loop does a message after each reading of its socket, and a Tx if the
// socket is empty; the tick does one Tx more.
static u32 node_turn(Node* n, u32 txs) {
  static u32 next[2];
  for (u32 i = 0; i < 64; i++) {
    Peer*  p = &n->net.peers[next[txs]++ % 64];
    Bytes* b = &p->waits[txs];
    if (b->size) {
      Reader r    = {b->data, b->size, 0};
      u64    head = reader_u64(&r);
      u64    size = head >> 8;
      node_take(n, p, (u8)head, (Reader){r.data, size, 0});
      memmove(b->data, r.data + size, r.size - size);
      b->size = r.size - size;
      return 1;
    }
  }
  return 0;
}

// What a node does every second: says its best block, says hello to the
// peers that it does not know or hear (so a link that fell silent comes
// back), and, while fewer than SEEK peers speak, asks one of them for a
// name, each in its turn: so a peer lost is replaced. It tries the blocks
// held, opens one Tx that waits at a peer, and builds the block again if a
// Tx joined the pool since, or else gives the miners the new time. Then
// the pool's Tx that was told longest ago is told again, if QUIET passed
// since: it may have been lost. QUIET, as a peer that stops reading is told
// that long: its lost Tx comes again when it reads, and one that lands
// sooner is told once. One Tx a second: each within the pool's size and
// QUIET.
static void node_tick(Node* n) {
  Chain* c = &n->chain;
  if (c->best != NOWHERE) {
    net_tell(&n->net, NULL, 'p', c->links[c->best].hash.byte, 32);
  }
  u32 live = 0;
  for (u32 i = 0; i < n->net.size; i++) {
    Peer* p = &n->net.peers[i];
    live += peer_speaks(p);
    if (!p->known || time_ms() - p->seen > QUIET / 3) {
      node_hello(n, p->addr, p->token, 1);
    }
  }
  u32 turn = live && live < SEEK ? time_now() % live + 1 : 0;
  for (u32 i = 0; i < n->net.size && turn; i++) {
    Peer* p = &n->net.peers[i];
    if (peer_speaks(p) && !--turn) {
      p->sought = 1;
      node_hello(n, p->addr, p->token, 1);
    }
  }
  node_held(n);
  node_turn(n, 1);
  if (n->stale) {
    node_fill(n, n->chain.best);
  } else {
    node_job(n);
  }
  Wait* old = NULL;
  for (u32 i = 0; i < n->pool_size; i++) {
    if (!old || n->pool[i].told < old->told) {
      old = &n->pool[i];
    }
  }
  u64 now = time_now();
  if (old && old->told + QUIET / 1000 <= now) {
    old->told = now;
    net_tell(&n->net, NULL, 't', old->data, old->size);
  }
}

// Job
// ---

// A miner: tries nonces on the job of the turn, from its own start, and
// reads the job again every few thousand. One that meets the difficulty is
// left in the job, and the loop is woken.
static void* job_mine(void* arg) {
  Job* job  = arg;
  u64  nonc = (u64)(uintptr_t)pthread_self() << 32;
  for (;;) {
    pthread_mutex_lock(&job->lock);
    Hash core = job->core;
    Diff diff = job->diff;
    u64  turn = job->turn;
    u32  open = turn && !job->done;
    pthread_mutex_unlock(&job->lock);
    if (!open) {
      usleep(10000);
      continue;
    }
    for (u32 i = 0; i < 4096; i++, nonc++) {
      if (!diff_meets(diff, core_hash(core, nonc))) {
        continue;
      }
      pthread_mutex_lock(&job->lock);
      job->done      = 1;
      job->done_nonc = nonc;
      job->done_turn = turn;
      pthread_mutex_unlock(&job->lock);
      if (write(job->wake[1], "", 1) < 0) {
        return NULL;
      }
      break;
    }
  }
}

// A miner found a nonce: if it is for the block being built, the block is
// taken as any block is.
static void node_mined(Node* n) {
  Job* job = &n->job;
  char woke[64];
  if (read(job->wake[0], woke, sizeof woke) < 0) {
    return;
  }
  pthread_mutex_lock(&job->lock);
  u32 done = job->done && job->done_turn == job->turn;
  u64 nonc = job->done_nonc;
  job->done = 0;
  pthread_mutex_unlock(&job->lock);
  if (!done) {
    return;
  }
  memcpy(n->block.data + 40, &nonc, 8);
  Bytes block = {0};
  bytes_push(&block, n->block.data, n->block.size);
  node_block(n, block.data, block.size, NULL);
  node_job(n);
  bytes_free(&block);
}
