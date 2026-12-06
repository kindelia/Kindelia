// Block
// =====
//
// A block: transactions in an order, after a block before it, with the
// work that was done to place them there. Its bytes, its head, its hash,
// its difficulty, when it is valid and what it pays: SPEC.md, section 9.
//
//   Block = (prev, time, nonc, mine, txns)
//
//   prev   the hash of the block before (the first block's is 32 zeros)
//   time   its time, in seconds since 1970: its parent's at the least
//   nonc   any number: the miner's tries
//   mine   the address that gets the reward and the fees
//   txns   the transactions
//
// Bytes: prev 32 | time 8 | nonc 8 | mine 32 | how many Txs 8 | the Txs.
//
// A block's head is the block with the hash of its Txs in their place:
//
//   Head = (prev, time, nonc, mine, pack)    pack = H(how many | Txs)
//
// Bytes: prev 32 | time 8 | nonc 8 | mine 32 | pack 32.
//
//   hash = H(H(prev | time | mine | pack) | nonc)
//
// so a miner hashes the transactions once, and 40 bytes per try. A block
// is worth its difficulty (2^127 at the most, in a line's sum), and proves
// it: hash * difficulty < 2^256, the hash read as a number, its first byte
// lowest. The head alone proves it: what a line of blocks is worth is
// known from 112 bytes a block, before any of its Txs is asked for.
//
// Block number `height` (the first is 0) is due `height` seconds after the
// network started. A block's difficulty comes from the block before it,
// never from itself: with x = height - (prev.time - START), how far ahead
// of its hour the chain is (the first block's prev.time is START), the
// difficulty doubles for every 2^10 blocks ahead, and is linear between
// two doublings:
//
//   q          = floor(x / 2^10)
//   r          = x mod 2^10
//   difficulty = max(1, floor(D0 * (2^10 + r) * 2^q / 2^10))
//
// Here D0 = 2^LEVEL, and a Diff holds mant = 2^10 + r and
// expo = LEVEL + q - 10: the difficulty is mant * 2^expo.

// Types
// -----

// A block, read: its Txs lie in `data`, which is not its own.
typedef struct {
  Hash      prev;
  u64       time;
  u64       nonc;
  Hash      mine;
#ifdef KIND_POST_STATE_V1
  Hash      post_state;
#endif
  Tx*       txns;
  u64       count;
  const u8* data;
  u64       size;
} Block;

typedef struct {
  u64     mant;
  int64_t expo;
} Diff;

typedef unsigned __int128 u128;

// Constants
// ---------

// A block's Txs may ask for this much work and this many bytes, in all.
#define BLOCK_WORK ((u64)1 << 28)
#define BLOCK_SIZE ((u64)1 << 14)

// The bytes of a block with no Tx, and of a head.
#ifdef KIND_POST_STATE_V1
#define BLOCK_BYTES 120
#else
#define BLOCK_BYTES 88
#endif
#define HEAD_BYTES  112

// The units of a Ki, and the Ki of a block's reward until the first
// halving; it halves every 2^26 blocks.
#define KI     ((u64)1000000)
#define REWARD ((u64)10)
#define HALVE  26

// Diff
// ----

// The difficulty of the block at `height`, whose parent's time is `time`.
static Diff diff_at(u64 height, u64 time) {
  int64_t x = (int64_t)height - ((int64_t)time - (int64_t)START);
  int64_t q = x >= 0 ? x / 1024 : -((1023 - x) / 1024);
  Diff d = {(u64)(1024 + (x - q * 1024)), (int64_t)LEVEL + q - 10};
  return d;
}

// The difficulty as a number, which stops at 2^127.
static u128 diff_work(Diff d) {
  if (d.expo >= 0) {
    return d.expo > 116 ? (u128)1 << 127 : (u128)d.mant << d.expo;
  }
  u64 n = d.expo > -64 ? d.mant >> -d.expo : 0;
  return n ? n : 1;
}

// Whether hash * difficulty < 2^256.
static u32 diff_meets(Diff d, Hash hash) {
  u64     mult = d.expo >= 0 ? d.mant : (u64)diff_work(d);
  int64_t bits = d.expo >= 0 ? 256 - d.expo : 256;
  u64     limb[5];
  u128    carry = 0;
  for (u32 i = 0; i < 4; i++) {
    carry  += (u128)hash_numb(hash, i) * mult;
    limb[i] = (u64)carry;
    carry >>= 64;
  }
  limb[4] = (u64)carry;
  for (int64_t i = 0; i < 5; i++) {
    int64_t low  = 64 * i;
    u64     over = bits <= low        ? limb[i]
                 : bits >= low + 64   ? 0
                 : limb[i] >> (bits - low);
    if (over) {
      return 0;
    }
  }
  return 1;
}

// Block
// -----

static u64 block_reward(u64 height) {
  u64 era = height >> HALVE;
  return era < 64 ? (REWARD * KI) >> era : 0;
}

static void block_free(Block* b) {
  free(b->txns);
  *b = (Block){0};
}

// Reads a block of the bytes, which must outlast it: whether they are
// one, whole, and within a block's limits of work and size.
static u32 block_read(const u8* data, u64 size, Block* b) {
  u64 work = 0;
  u64 used = 0;
  Reader r = {data, size, 0};
  b->data  = data;
  b->size  = size;
  b->prev  = reader_hash(&r);
  b->time  = reader_u64(&r);
  b->nonc  = reader_u64(&r);
  b->mine  = reader_hash(&r);
#ifdef KIND_POST_STATE_V1
  b->post_state = reader_hash(&r);
#endif
  b->count = reader_u64(&r);
  u32 ok   = !r.bad && b->count <= BLOCK_SIZE / TX_BYTES;
  b->txns  = ok ? malloc((b->count + 1) * sizeof *b->txns) : NULL;
  for (u64 i = 0; ok && i < b->count; i++) {
    Tx* tx = &b->txns[i];
    ok     = tx_read(&r, tx);
    ok     = ok && tx->work <= BLOCK_WORK && tx->size <= BLOCK_SIZE;
    work  += ok ? tx->work : 0;
    used  += ok ? tx->size : 0;
  }
  if (!ok || r.size || work > BLOCK_WORK || used > BLOCK_SIZE) {
    block_free(b);
    return 0;
  }
  return 1;
}

#ifdef KIND_POST_STATE_V1
// The legacy transaction commitment is retained inside the new pack.
static Hash block_pack(Hash tx_root, Hash post_state) {
  u8 data[64];
  memcpy(data, tx_root.byte, 32);
  memcpy(data + 32, post_state.byte, 32);
  return state_hash_item('P', 1, data, 64);
}

static Hash block_tx_root(const u8* data, u64 size) {
  return hash_of(size >= BLOCK_BYTES ? data + 112 : data,
                 size >= BLOCK_BYTES ? size - 112 : 0);
}

// The caller supplies a header already selected under its chain policy.
static u32 block_verify_state(const u8 head[HEAD_BYTES], Hash tx_root,
                             Hash tree, Hash book, Hash addr,
                             const StateProof* proof) {
  Hash pack = block_pack(tx_root, state_post_hash(tree, book));
  return !memcmp(head + 80, pack.byte, 32) && state_verify(tree, addr, proof);
}
#endif

// The head of a block's bytes.
static void block_head(const u8* data, u64 size, u8* head) {
#ifdef KIND_POST_STATE_V1
  Hash post = {{0}};
  if (size >= BLOCK_BYTES) memcpy(post.byte, data + 80, 32);
  Hash txs = block_tx_root(data, size);
  Hash pack = block_pack(txs, post);
#else
  Hash pack = hash_of(data + 80, size - 80);
#endif
  memcpy(head, data, 80);
  memcpy(head + 80, pack.byte, 32);
}

// The hash of all of a head but its nonc.
static Hash head_core(const u8* head) {
  u8 seed[HEAD_BYTES - 8];
  memcpy(seed, head, 40);
  memcpy(seed + 40, head + 48, HEAD_BYTES - 48);
  return hash_of(seed, sizeof seed);
}

// The hash of all of a block but its nonc.
static Hash block_core(const u8* data, u64 size) {
  u8 head[HEAD_BYTES];
  block_head(data, size, head);
  return head_core(head);
}

static Hash core_hash(Hash core, u64 nonc) {
  return hash_with(core, nonc);
}

static u64 head_time(const u8* head) {
  Reader r = {head + 32, 8, 0};
  return reader_u64(&r);
}

static Hash head_hash(const u8* head) {
  u64 nonc;
  memcpy(&nonc, head + 40, 8);
  return core_hash(head_core(head), nonc);
}
