// Node
// ====
//
// A node: the chain, the Txs that wait for a block (the pool), the block
// that it mines, and the peers that it tells and hears. Nothing here is
// the chain's rule: SPEC.md, section 10, says what is asked and answered,
// which blocks are taken and which Txs the pool holds.
//
// A node spends on a block only what work pays for (see Chain): a block
// comes in if it is the best, or the next of a peer's walk (peer_head)
// that is worth more than the best. What peers say is done in turns: one
// message of each, and one Tx of one, its Txs kept apart (TXS_MOST bytes
// a peer; more are not heard): so no peer keeps a node from what the
// others say, and no flood of Txs keeps it from a block. A peer's message
// is done only when what was sent to it went out, but for a message's
// worth: so a peer is answered as fast as it reads, and no faster. Only a
// node that mines runs a body that no block holds.

// Types
// -----

// A Tx of the pool, over its own bytes, the key that its signature opened
// to, whether it is in the block being built, and the clock's second when
// it was last told to the peers.
typedef struct {
  u8*  data;
  u64  size;
  Tx   tx;
  Hash key;
  u32  used;
  u64  told;
} Wait;

// The most Txs that wait.
#ifndef POOL_SIZE
#define POOL_SIZE 1024
#endif

// The node. Of one that mines, the block being built: its bytes, the hash
// of all of it but the nonce, its difficulty, the next nonce to try, its
// sums, and whether a Tx joined the pool since (`stale`).
typedef struct {
  Chain chain;
  Net   net;
  Addr  fixed[64];
  u32   fixeds;
  Wait  pool[POOL_SIZE];
  u32   pool_size;
  Hash  mine;
  u32   mining;
  Bytes block;
  Hash  core;
  Diff  diff;
  u64   nonc;
  u64   block_work;
  u64   block_size;
  u32   block_txns;
  u32   stale;
  int   http;
  char  why[160];
} Node;

// Constants
// ---------

// The heads that a peer is sent at once.
#define SERVE_HEADS 4096

// The most hashes a question names (each is looked up at its height).
#define ASK_MOST 64

// The bytes of a peer's Txs that may wait to be done.
#define TXS_MOST (64 * BLOCK_SIZE)

// The most heads of a walk, and the most marks of a line.
#ifndef WALK_MOST
#define WALK_MOST ((u32)1 << 16)
#endif

// Peer
// ----

// Starts a peer's walk anew, after the block of the tree at `base`; the
// marks of a line not proved are forgotten.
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

// Takes a head into a peer's walk (SPEC 10, Sync): TOOK if it is the walk's
// next (a head whose parent the tree has starts the walk anew after it, so
// heads sent again from where the lines part rebuild the walk); HAVE if the
// tree has it (a walk that does not hold it starts anew after it: the
// peer's line is another); LONE if its parent is neither in the tree nor
// the walk's last, VOID if it is no head there, SOON if it leads the clock:
// the walk stands. Of a line with marks, a head past the next mark is left
// (WAIT), and a walk full before it is of another line: the proof is void.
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

// Whether a peer is heard this turn: only while less than a block's bytes
// wait to go to it.
static u32 peer_heard(Peer* p) {
  return p->conn.sock >= 0 && p->conn.out.size - p->conn.sent < BLOCK_SIZE;
}

// The next message of a peer, its Txs put aside: 1 if one is whole.
static u32 peer_next(Peer* p, u8* kind, Reader* r) {
  u32 bad = 0;
  while (conn_message(&p->conn, kind, r, &bad)) {
    if (*kind != 't') {
      return 1;
    }
    if (p->txs.size + 8 + r->size <= TXS_MOST) {
      bytes_push_u64(&p->txs, r->size);
      bytes_push(&p->txs, r->data, r->size);
    }
    conn_take(&p->conn, 5 + r->size);
  }
  if (bad) {
    conn_shut(&p->conn);
  }
  return 0;
}

// Node
// ----

static u64 node_height(Node* n) {
  Chain* c = &n->chain;
  return c->best == NOWHERE ? 0 : c->links[c->best].height + 1;
}

// Gives the block being built the clock's time, its count of Txs, and
// its hash but the nonce and its difficulty for the miner: unless a Tx
// joined the pool since its Txs were picked, when the tick picks anew.
static void node_job(Node* n) {
  Chain* c    = &n->chain;
  u64    last = c->best == NOWHERE ? START : c->links[c->best].time;
  u64    time = time_now() > last ? time_now() : last;
  u64    txns = n->block_txns;
  if (!n->mining || n->stale) {
    return;
  }
  memcpy(n->block.data + 32, &time, 8);
#ifdef KIND_POST_STATE_V1
  u64 fees = 0;
  for (u32 i = 0; i < n->pool_size; ++i) {
    if (n->pool[i].used) fees += n->pool[i].tx.fees;
  }
  Val rewarded = chain_credit_miner(c->root, n->mine, node_height(n), fees);
  Hash post = state_commit(rewarded);
  heap_back();
  memcpy(n->block.data + 80, post.byte, 32);
#endif
  memcpy(n->block.data + BLOCK_BYTES - 8, &txns, 8);
  n->core = block_core(n->block.data, n->block.size);
  n->diff = diff_at(node_height(n), last);
}

// Pool
// ----

// The share of a block that a work and a size ask (times the two limits).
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
// of a block that it asks. The pools' rule, not the chain's.
#define FLOOR 1

static u128 fee_least(const Tx* tx) {
  u128 asks = (u128)FLOOR * wait_share(tx->work, tx->size);
  return (asks + BLOCK_WORK - 1) / BLOCK_WORK;
}

// Whether the Tx w pays the least fee, and can land after the best block
// and the first `size` Txs of the pool: its account has the coin for their
// fees and its own, and its key is the account's after them (a key signs
// once: an account's Txs are a chain). If not, n->why says.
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

// Reads a Tx's bytes into *w, over a copy of them, and opens its
// signature: 0 if they are no Tx that a block can hold.
static u32 wait_make(Node* n, const u8* data, u64 size, Wait* w) {
  *w = (Wait){.data = malloc(size + 1), .size = size};
  memcpy(w->data, data, size);
  Reader r  = {w->data, size, 0};
  u32    ok = size <= BLOCK_SIZE && tx_read(&r, &w->tx) && !r.size;
  ok = ok && w->tx.work <= BLOCK_WORK && w->tx.size <= BLOCK_SIZE;
  ok = ok && w->tx.size >= tx_bytes(&w->tx) && tx_open(&w->tx, &w->key);
  if (!ok) {
    snprintf(n->why, sizeof n->why, "not a transaction");
    free(w->data);
    *w = (Wait){0};
    return 0;
  }
  return 1;
}

static void pool_put(Node* n, Wait w, u32 place) {
  Wait* at = &n->pool[place];
  memmove(at + 1, at, (n->pool_size++ - place) * sizeof *at);
  *at = w;
}

static void pool_drop(Node* n, u32 place) {
  Wait* at = &n->pool[place];
  free(at->data);
  memmove(at, at + 1, (--n->pool_size - place) * sizeof *at);
}

// The place of the Tx that w puts out of a full pool: of those that end
// their account's chain, but of w's account, the one that pays least for
// its share (the latest come, of two that pay the same), if w pays more;
// else POOL_SIZE.
static u32 pool_out(Node* n, const Wait* w) {
  u32 out = POOL_SIZE;
  for (u32 i = n->pool_size; i--;) {
    Wait* at   = &n->pool[i];
    u32   last = !hash_same(at->tx.from, w->tx.from);
    for (u32 k = i + 1; last && k < n->pool_size; k++) {
      last = !hash_same(n->pool[k].tx.from, at->tx.from);
    }
    if (last && (out == POOL_SIZE || wait_more(&n->pool[out], at))) {
      out = i;
    }
  }
  return out < POOL_SIZE && wait_more(w, &n->pool[out]) ? out : POOL_SIZE;
}

// Puts in the block being built the units of the pool while one fits
// whole: a unit is an account's Txs in no block up to one of them, bid as
// one (their fees against the share of a block that their sums ask), so a
// Tx that pays well lands its account's Txs before it. The unit that pays
// most goes in all or none: if a Tx of it cannot pay (a body before it
// sent the coin away), the state and the block are as they were, and its
// Txs bid alone from then on (`alone`; one that cannot pay alone keeps its
// account's later Txs out). Units of several that failed may spend one
// block's work in all (`lost`): no more is run for nothing.
static void node_pack(Node* n) {
  Chain* c    = &n->chain;
  u64    lost = 0;
  u32    out[POOL_SIZE]   = {0};
  u32    alone[POOL_SIZE] = {0};
  for (;;) {
    u32 best = POOL_SIZE;
    u64 bid[3];
    for (u32 i = 0; i < n->pool_size; i++) {
      u64 sum[3] = {0};
      u32 many   = 0;
      u32 fits   = !n->pool[i].used;
      for (u32 k = 0; fits && k <= i; k++) {
        Tx* tx = &n->pool[k].tx;
        if (!n->pool[k].used && hash_same(tx->from, n->pool[i].tx.from)) {
          fits    = !out[k];
          many   += k < i;
          sum[0] += tx->fees;
          sum[1] += tx->work;
          sum[2] += tx->size;
        }
      }
      fits = fits && !(many && (alone[i] || lost + sum[1] > BLOCK_WORK))
          && n->block_work + sum[1] <= BLOCK_WORK
          && n->block_size + sum[2] <= BLOCK_SIZE;
      if (fits && (best == POOL_SIZE
                   || (u128)sum[0] * wait_share(bid[1], bid[2])
                    > (u128)bid[0] * wait_share(sum[1], sum[2]))) {
        best = i;
        memcpy(bid, sum, sizeof sum);
      }
    }
    if (best == POOL_SIZE) {
      return;
    }
    u32  unit[POOL_SIZE];
    u32  size = 0;
    u32  ok   = 1;
    u64  had  = n->block.size;
    u32  txns = n->block_txns;
    u64  load = n->block_work;
    u64  fill = n->block_size;
    Mark mark = book_mark();
    Val  past = c->root;
    for (u32 i = 0; i <= best; i++) {
      Wait* w = &n->pool[i];
      if (!w->used && hash_same(w->tx.from, n->pool[best].tx.from)) {
        unit[size++] = i;
      }
    }
    for (u32 k = 0; k < size && ok; k++) {
      Wait* w = &n->pool[unit[k]];
      ok = tx_apply(&c->root, &w->tx, w->key, node_height(n), n->why);
      if (ok) {
        w->used        = 1;
        n->block_txns += 1;
        n->block_work += w->tx.work;
        n->block_size += w->tx.size;
        bytes_push(&n->block, w->data, w->size);
      }
    }
    if (ok) {
      c->ahead = 1;
      continue;
    }
    c->root       = past;
    book_undo(mark);
    n->block.size = had;
    n->block_txns = txns;
    n->block_work = load;
    n->block_size = fill;
    lost         += size > 1 ? bid[1] : 0;
    out[best]    |= size == 1;
    for (u32 k = 0; k < size; k++) {
      n->pool[unit[k]].used = 0;
      alone[unit[k]]        = 1;
    }
  }
}

// After the best block changed, from the one at `was`: the Txs of the
// blocks that left the best line go back to the pool, first, while it has
// room; those that can no longer land leave it; the block is built anew.
static void node_fill(Node* n, u32 was) {
  Chain* c    = &n->chain;
  u32*   left = NULL;
  u64    size = 0;
  u32    at   = 0;
  chain_stand(c, c->best);
  for (; was != NOWHERE && !chain_leads(c, was); was = c->links[was].prev) {
    left = realloc(left, (size + 1) * sizeof *left);
    left[size++] = was;
  }
  while (size--) {
    Block b = chain_block(c, left[size]);
    for (u64 i = 0; i < b.count && n->pool_size < POOL_SIZE; i++) {
      Bytes tx = {0};
      Wait  w;
      tx_push(&tx, &b.txns[i]);
      if (wait_make(n, tx.data, tx.size, &w) && pool_takes(n, &w, at)) {
        pool_put(n, w, at++);
      } else {
        free(w.data);
      }
      bytes_free(&tx);
    }
    block_free(&b);
  }
  free(left);
  u32 kept = 0;
  for (u32 i = 0; i < n->pool_size; i++) {
    Wait w = n->pool[i];
    w.used = 0;
    if (pool_takes(n, &w, kept)) {
      n->pool[kept++] = w;
    } else {
      free(w.data);
    }
  }
  n->pool_size  = kept;
  Hash prev = c->best == NOWHERE ? (Hash){{0}} : c->links[c->best].hash;
  n->block.size = 0;
  bytes_push_hash(&n->block, prev);
  bytes_push(&n->block, (u8[16]){0}, 16);
  bytes_push_hash(&n->block, n->mine);
#ifdef KIND_POST_STATE_V1
  bytes_push_hash(&n->block, (Hash){{0}});
#endif
  bytes_push_u64(&n->block, 0);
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

// Takes a Tx's bytes, from a peer or a wallet (from NULL): 1, and it is
// told to the peers, if it joined the pool; else 0, and it is told to
// nobody (n->why says why): one that the pool holds, given again, too.
static u32 node_tx(Node* n, const u8* data, u64 size, Peer* from) {
  Wait w;
  Hash hash = hash_of(data, size);
  for (u32 i = 0; i < n->pool_size; i++) {
    if (hash_same(n->pool[i].tx.hash, hash)) {
      snprintf(n->why, sizeof n->why, "already in the pool");
      return 0;
    }
  }
  if (!wait_make(n, data, size, &w)) {
    return 0;
  }
  u32 out = POOL_SIZE;
  u32 ok  = pool_takes(n, &w, n->pool_size);
  if (ok && n->pool_size == POOL_SIZE) {
    out = pool_out(n, &w);
    ok  = out < POOL_SIZE;
    snprintf(n->why, sizeof n->why, "the pool is full, and pays more");
  }
  if (!ok) {
    free(w.data);
    return 0;
  }
  if (out < POOL_SIZE) {
    pool_drop(n, out);
  }
  w.told = time_now();
  pool_put(n, w, n->pool_size);
  n->stale = 1;
  net_tell(&n->net, from, 't', data, size);
  snprintf(n->why, sizeof n->why, "waits for the next block");
  return 1;
}

// Blocks
// ------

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

// Gives a block's bytes to the chain, as wanted if it is the next of a
// walk; *head is its head.
static u32 node_add(Node* n, const u8* data, u64 size, u8* head) {
  u32 took = chain_add(&n->chain, data, size, 0);
  if (took != TOOK && took != VOID) {
    block_head(data, size, head);
  }
  if (took == WAIT && node_wants(n, head_hash(head))) {
    took = chain_add(&n->chain, data, size, 1);
  }
  return took;
}

// Asks a peer ('g'), unless a question to it waits, for what this node
// lacks of its line: the blocks of a walk that is wanted, after the last
// that the tree has; the heads after a walk's last (the first byte: 1), if
// the peer's last answer of heads was full or its line has a mark to
// reach; else the blocks after the best. Then the best line's hashes: the
// last one, each of the first 4 one lower, then twice as far each time,
// then 32 zeros. Each hash goes after its height (zeros: 0).
static void node_ask(Node* n, Peer* p) {
  Chain* c    = &n->chain;
  Bytes  b    = {0};
  u64    step = 1;
  u32    want = peer_wants(c, p);
  u32    more = !want && (p->goal || p->open);
  u64    k    = want ? p->took : more ? p->size : 0;
  u64    high = 0;
  Hash   at   = {{0}};
  if (p->asked || !p->known) {
    return;
  }
  p->asked = 1;
  if (k) {
    at   = p->line[k - 1];
    high = p->high - p->size + k - 1;
  } else if (p->base != NOWHERE && (want || more)) {
    at   = c->links[p->base].hash;
    high = c->links[p->base].height;
  }
  bytes_push(&b, &(u8){more}, 1);
  if (want || more) {
    bytes_push_u64(&b, high);
    bytes_push_hash(&b, at);
  }
  for (u64 h = node_height(n), i = 0; h && i < 29; i++) {
    h    = h > step ? h - step : 0;
    step = i < 3 ? 1 : 2 * step;
    bytes_push_u64(&b, h);
    bytes_push_hash(&b, c->links[c->line[h]].hash);
  }
  bytes_push_u64(&b, 0);
  bytes_push_hash(&b, (Hash){{0}});
  net_send(p, 'g', b.data, b.size);
  bytes_free(&b);
}

// Answers a question with one message, after the first block named that
// the best line holds at the height named with it (32 zeros: before the
// first block; a question naming over ASK_MOST ends the stream): the line's
// next heads ('d'), if it asked for heads or that block is not the first
// named (the lines part there); else as many of its blocks as a message
// holds ('a'). An empty answer says that there is none.
static void node_serve(Node* n, Peer* p, Reader r) {
  Chain* c     = &n->chain;
  u64    top   = node_height(n);
  u64    from  = top;
  u32    named = 0;
  u32    heads = *reader_take(&r, 1);
  Bytes  all   = {0};
  if (r.size > ASK_MOST * 40) {
    conn_shut(&p->conn);
    return;
  }
  for (u32 held = 0; r.size >= 40 && !held; named++) {
    u64  high = reader_u64(&r);
    Hash hash = reader_hash(&r);
    u32  zero = hash_zero(hash);
    held = zero
           || (high < top && hash_same(c->links[c->line[high]].hash, hash));
    from = !held ? top : zero ? 0 : high + 1;
  }
  u8 kind = heads || named > 1 ? 'd' : 'a';
  for (u64 h = from; h < top && (kind == 'a' || h < from + SERVE_HEADS); h++) {
    Link*  l    = &c->links[c->line[h]];
    Reader b    = chain_bytes(c, l->lies);
    u64    size = kind == 'd' ? HEAD_BYTES : 8 + b.size;
    if (all.size + size >= MESSAGE_MOST) {
      break;
    }
    if (kind == 'd') {
      bytes_push(&all, b.data, 80);
      bytes_push_hash(&all, l->pack);
    } else {
      bytes_push_u64(&all, b.size);
      bytes_push(&all, b.data, b.size);
    }
  }
  net_send(p, kind, all.data, all.size);
  bytes_free(&all);
}

// If the best block is no longer the one at `was`: it is said, its tip is
// told at once to the peers but `not` (who lacks it asks), and the pool
// follows.
static void node_best(Node* n, u32 was, Peer* not) {
  Chain* c = &n->chain;
  if (c->best == was) {
    return;
  }
  Link* l = &c->links[c->best];
  printf("block %llu %s\n", (unsigned long long)l->height, hash_text(l->hash));
  fflush(stdout);
  Bytes b = {0};
  bytes_push_hash(&b, l->hash);
  bytes_push_u64(&b, 0);
  net_tell(&n->net, not, 'p', b.data, b.size);
  bytes_free(&b);
  node_fill(n, was);
}

// Takes a block's bytes, from a peer or the miner (from NULL). The head
// of one not taken, or that the tree has, joins its sender's walk (what a
// peer sends is of its line); if the walk does not take it, or now wants
// its block, the sender is asked.
static u32 node_block(Node* n, const u8* data, u64 size, Peer* from) {
  Chain* c    = &n->chain;
  u32    best = c->best;
  u8     head[HEAD_BYTES];
  u32    took = node_add(n, data, size, head);
  if (from && took >= HAVE && took <= WAIT
      && (peer_head(c, from, head) > HAVE || peer_wants(c, from))) {
    node_ask(n, from);
  }
  node_best(n, best, from);
  return took;
}

// Peers
// -----

// Says hello to a peer: the network's two numbers, this node's name and
// the port it listens on.
static void node_hello(Node* n, Peer* to) {
  u64 hello[4] = {START, LEVEL, n->net.name, n->net.port};
  net_send(to, 'h', (u8*)hello, sizeof hello);
}

// The address in a tip's `who` (IP << 16 | port).
static Addr addr_of(u64 who) {
  Addr a = {.sin_family = AF_INET};
  a.sin_port        = htons((uint16_t)who);
  a.sin_addr.s_addr = htonl((uint32_t)(who >> 16));
  return a;
}

static void node_dial(Node* n, Addr addr) {
  Peer* p = net_peer(&n->net, conn_dial(addr), addr, 1);
  if (p) {
    node_hello(n, p);
  }
}

static void node_accept(Node* n) {
  Addr      addr;
  socklen_t size = sizeof addr;
  int       sock = accept(n->net.sock, (struct sockaddr*)&addr, &size);
  Peer*     p    = sock < 0 ? NULL : net_peer(&n->net, conn_make(sock), addr, 0);
  if (p) {
    node_hello(n, p);
  }
}

// Takes a hello: 0 if the stream must end (another network, this node
// itself, or a node that is a peer already). The first makes the peer
// known and asks it for its line. A stream that came is put at the port
// that its hello says it listens on; a dialed one keeps the address it was
// dialed at, so an address given by hand is found whatever its hello says.
static u32 node_greet(Node* n, Peer* p, Reader r) {
  u64 start = reader_u64(&r);
  u64 level = reader_u64(&r);
  u64 name  = reader_u64(&r);
  u64 port  = reader_u64(&r);
  u32 first = !p->known;
  if (r.bad || start != START || level != LEVEL || name == n->net.name) {
    return 0;
  }
  for (u32 i = 0; i < n->net.size; i++) {
    Peer* q = &n->net.peers[i];
    if (q != p && q->known && q->name == name) {
      return 0;
    }
  }
  p->known = 1;
  p->name  = name;
  if (!p->dialed) {
    p->addr.sin_port = htons((uint16_t)port);
  }
  if (first) {
    node_ask(n, p);
  }
  return 1;
}

// Answers a wallet's question ('w'), by its first byte, with lines of
// `name value`: 'e' ADDR, the entry's kind, coin, and key (an account) or
// main (a contract); 't' TX, whether the Tx joined the pool, its hash and
// why. Asked one at a time, as any question; nothing is kept.
static void node_wallet(Node* n, Peer* p, Reader r) {
  Bytes b  = {0};
  u8    op = *reader_take(&r, 1);
  if (op == 'e' && r.size == 32) {
    Entry e = state_get(chain_root(&n->chain), reader_hash(&r));
    bytes_print(&b, "kind %s\ncoin %llu\n", e.kind == USER ? "account"
                : e.kind == CONT ? "contract" : "none", e.coin);
    if (e.kind == USER) {
      bytes_print(&b, "key %s\n", hash_text(e.key));
    } else if (e.kind == CONT) {
      bytes_print(&b, "main %llu\n", e.main);
    }
  } else if (op == 't') {
    u32 ok = node_tx(n, r.data, r.size, NULL);
    bytes_print(&b, "ok %u\nhash %s\nwhy %s\n", ok,
                hash_text(hash_of(r.data, r.size)), n->why);
  }
  net_send(p, 'w', b.data, b.size);
  bytes_free(&b);
}

// Does a peer's message. Of a peer whose hello has not come, a hello alone.
static void node_take(Node* n, Peer* p, u8 kind, Reader r) {
  Chain* c = &n->chain;
  if (kind == 'h') {
    if (!node_greet(n, p, r)) {
      conn_shut(&p->conn);
    }
    return;
  }
  if (!p->known) {
    return;
  }
  switch (kind) {
    case 'p': {
      Hash hash = reader_hash(&r);
      u64  who  = reader_u64(&r);
      u32  new  = !hash_zero(hash) && chain_find(c, hash) == NOWHERE;
      p->tip    = hash;
      if (!r.bad && (new || peer_wants(c, p))) {
        node_ask(n, p);
      }
      if (!r.bad && who) {
        net_told(&n->net, p->addr, addr_of(who));
      }
      return;
    }
    case 'b':
      node_block(n, r.data, r.size, p);
      return;
    case 'g':
      node_serve(n, p, r);
      return;
    case 'w':
      node_wallet(n, p, r);
      return;
    case 'd': {
      u32 full = r.size == SERVE_HEADS * HEAD_BYTES;
      u32 took = TOOK;
      p->asked = 0;
      while (r.size >= HEAD_BYTES && took <= HAVE) {
        took = peer_head(c, p, reader_take(&r, HEAD_BYTES));
      }
      p->open = full && took <= HAVE;
      if (peer_wants(c, p) || p->open) {
        node_ask(n, p);
      }
      return;
    }
    case 'a': {
      // One block a turn: the answer stays where it came, `done` of its
      // bytes applied, and nothing else of the peer is heard until it is
      // spent; then, if its last block grew the tree, the next is asked.
      u64 whole = r.size;
      if (!p->done) {
        p->asked = 0;
      }
      reader_take(&r, p->done);
      u64       size = reader_u64(&r);
      const u8* data = reader_take(&r, size);
      u32       took = r.bad ? VOID : node_block(n, data, size, p);
      p->done        = r.bad || !r.size ? 0 : whole - r.size;
      if (!p->done && took == TOOK) {
        node_ask(n, p);
      }
      return;
    }
  }
}

// Reads and writes the streams that the wait found ready, takes a new one,
// and does a turn of what came: of each peer heard, one message, or one
// block of an answer. A stream that ended leaves its place.
static void node_talk(Node* n, fd_set* reads, fd_set* writes) {
  static u32 next;
  Net* net = &n->net;
  for (u32 i = 0; i < net->size; i++) {
    Peer*  p  = &net->peers[i];
    Conn*  c  = &p->conn;
    u32    ok = 1;
    u8     kind;
    Reader r;
    if (c->sock >= 0 && FD_ISSET(c->sock, writes)) {
      ok = conn_write(c);
    }
    if (ok && c->sock >= 0 && FD_ISSET(c->sock, reads)) {
      ok = conn_read(c, MESSAGE_MOST + 5);
    }
    if (!ok) {
      conn_shut(c);
    }
    if (peer_heard(p) && peer_next(p, &kind, &r)) {
      u64 size = r.size;
      node_take(n, p, kind, r);
      if (c->sock >= 0 && !p->done) {
        conn_take(c, 5 + size);
      }
    }
  }
  if (FD_ISSET(net->sock, reads)) {
    node_accept(n);
  }
  for (u32 i = 0; i < net->size; i++) {
    Peer* p = &net->peers[next++ % net->size];
    if (p->known && p->txs.size) {
      Reader r    = {p->txs.data, p->txs.size, 0};
      u64    size = reader_u64(&r);
      node_tx(n, r.data, size, p);
      memmove(p->txs.data, r.data + size, r.size - size);
      p->txs.size = r.size - size;
      break;
    }
  }
  for (u32 i = net->size; i--;) {
    if (net->peers[i].conn.sock < 0) {
      net_drop(net, &net->peers[i]);
    }
  }
}

// Adds the streams to the loop's wait: to read while less than a message
// waits, to write what waits to go. 1 if an answer heard is not spent:
// the loop does not wait then.
static u32 node_wait(Node* n, fd_set* reads, fd_set* writes, int* top) {
  Net* net  = &n->net;
  u32  busy = 0;
  FD_SET(net->sock, reads);
  *top = *top > net->sock ? *top : net->sock;
  for (u32 i = 0; i < net->size; i++) {
    Peer* p = &net->peers[i];
    Conn* c = &p->conn;
    conn_wait(c, c->in.size < MESSAGE_MOST + 5, reads, writes, top);
    busy |= p->done && peer_heard(p);
  }
  return busy;
}

// What a node does every second: says its best block (32 zeros: none) and
// one of its peers, in turn; ends the streams quiet for QUIET; calls the
// addresses given by hand that have no peer, and, while it dials fewer
// than DIALS, a told one, of a network that it dials none of; builds the
// block anew; and tells again the pool's Tx told longest ago, once QUIET
// passed: it may have been lost.
static void node_tick(Node* n) {
  static u32 turn;
  Chain* c   = &n->chain;
  Net*   net = &n->net;
  Hash   tip = c->best == NOWHERE ? (Hash){{0}} : c->links[c->best].hash;
  Addr   to  = net_draw(net);
  Peer*  q   = &net->peers[turn++ % (net->size ? net->size : 1)];
  u64    ip  = ntohl(q->addr.sin_addr.s_addr);
  Bytes  b   = {0};
  bytes_push_hash(&b, tip);
  bytes_push_u64(&b, q->known ? ip << 16 | ntohs(q->addr.sin_port) : 0);
  net_tell(net, NULL, 'p', b.data, b.size);
  bytes_free(&b);
  for (u32 i = 0; i < net->size; i++) {
    if (time_ms() - net->peers[i].conn.seen > QUIET) {
      conn_shut(&net->peers[i].conn);
    }
  }
  for (u32 i = 0; i < n->fixeds; i++) {
    if (!net_find(net, n->fixed[i])) {
      node_dial(n, n->fixed[i]);
    }
  }
  if (net_count(net, 1, NULL) < DIALS && to.sin_port && !net_find(net, to)
      && !net_count(net, 1, &to)) {
    node_dial(n, to);
  }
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
    net_tell(net, NULL, 't', old->data, old->size);
  }
}

// Tries 4,096 nonces on the block being built. One that meets its
// difficulty makes it a block: it goes whole ('b') to each peer whose last
// tip is its parent, then it is taken as any block is.
static void node_mine(Node* n) {
  for (u32 i = 0; n->block.size && i < 4096; i++) {
    u64 nonc = n->nonc++;
    if (diff_meets(n->diff, hash_with(n->core, nonc))) {
      Bytes block = {0};
      memcpy(n->block.data + 40, &nonc, 8);
      bytes_push(&block, n->block.data, n->block.size);
      for (u32 k = 0; k < n->net.size; k++) {
        Peer* p = &n->net.peers[k];
        if (p->known && !memcmp(p->tip.byte, block.data, 32)) {
          net_send(p, 'b', block.data, block.size);
        }
      }
      node_block(n, block.data, block.size, NULL);
      bytes_free(&block);
      return;
    }
  }
}
