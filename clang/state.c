// State
// =====
//
// All that the chain holds, as one kept value (Keep): a map from addresses
// to entries. An entry is an account (the key of its next signature, and
// its coin) or a contract (the Book number of its main, its coin, and its
// state, a value of the main's own type S). SPEC.md, section 5.
//
//   Map  = ⊤ | Leaf | Node           -$, +-(addr, body), ++(bits, zero, one)
//   Leaf = Hash & Body
//   Node = Bits(Map & Map)              Bits(X): 8 signs over X, a bit's
//   Body = Hash & U64                   -(key, coin): an account
//        | U64 & U64 & S                +-(coin, main, stat): a contract
//        | ⊤                            ++$: a contract whose main waits
//
// These are types of NanoBend (vm.c makes them), which keeps a value by
// its type. S is not one type: the pair (main, stat) is the one whose
// second part has the type that its first says, the S of that main.
//
// A node parts the addresses under it by one bit: the first at which they
// are not all the same; `zero` has those where it is 0. So a set of
// addresses has one map, and a map of n entries has n - 1 nodes. Setting
// an entry makes a new path to it, which shares the rest: an old root is
// the old state whole. A set of an address writes its leaf (the pair and
// the address, 4 cells), its body (an account's 4) and each node over it
// (1).

// Types
// -----

enum { NONE, USER, CONT, BUSY };

// An entry, read. Of a CONT, stat is the state.
typedef struct {
  u32  kind;
  Hash key;
  u64  coin;
  u64  main;
  Val  stat;
} Entry;

// Entry
// -----

static Val entry_val(Entry e) {
  Val v;
  switch (e.kind) {
    case USER:
      v = val_pair(hash_val(e.key), e.coin);
      return val_sign(v, TYPE_USER, 0);
    case CONT:
      v = val_pair(e.coin, val_pair(e.main, e.stat));
      return val_sign(val_sign(v, TYPE_CONT, 0), TYPES[TYPE_BODY].b, 1);
    default:
      v = val_sign(UNIT, TYPE_UNIT, 1);
      return val_sign(v, TYPES[TYPE_BODY].b, 1);
  }
}

// Reads a body, which stays whole.
static Entry val_see_entry(Val v) {
  Entry e = {0};
  if (!val_side(&v, TYPE_BODY)) {
    e.kind = USER;
    e.key  = val_see_hash(val_fst(v));
    e.coin = val_snd(v);
  } else if (!val_side(&v, TYPES[TYPE_BODY].b)) {
    e.kind = CONT;
    e.coin = val_fst(v);
    v      = val_snd(v);
    e.main = val_fst(v);
    e.stat = val_snd(v);
  } else {
    e.kind = BUSY;
  }
  return e;
}

// Map
// ---

// The work of a node of the map that a walk meets, beside its cell's read:
// taking its bit's 8 signs (SPEC 6; measured on the node row's deepmap).
#define NODE_WORK 512

static Val map_none(void) {
  return val_sign(UNIT, TYPE_UNIT, 0);
}

// The leaf of the address `addr`, a Hash's value, and its body.
static Val map_leaf(Val addr, Val body) {
  return val_sign(val_sign(val_pair(addr, body), TYPE_LEAF, 0),
                  TYPES[TYPE_MAP].b, 1);
}

// The node of the bit `bit` and its two sides: their pair, under eight
// signs that are the bit's, its highest the outermost.
static Val map_node(u32 bit, Val zero, Val one) {
  Val v = val_pair(zero, one);
  for (u32 i = 0; i < 8; i++) {
    v = val_sign(v, TYPE_NODE[i], bit >> i & 1);
  }
  return val_sign(val_sign(v, TYPE_NODE[8], 1), TYPES[TYPE_MAP].b, 1);
}

// Takes the bit's eight signs off the node *v, which is then the pair of
// its sides, and returns the bit.
static u32 node_open(Val* v) {
  u32 bit = 0;
  for (u32 i = 8; i > 0; i--) {
    bit = bit << 1 | val_side(v, TYPE_NODE[i]);
  }
  return bit;
}

// What Hash counts a number that it hashes (exec.c).
#define WORK_HASH ((u64)23)

// The key that places addr in the map, H(addr) (SPEC 5): a deep path costs
// its maker hashes. A walk pays it as 4 numbers hashed.
static Hash map_key(Hash addr) {
  keep_pay(4 * WORK_HASH);
  return hash_of(addr.byte, 32);
}

// The leaf that the key's bits lead to, as its pair (address, body),
// borrowed (0: the map is empty). If the key's address is in the map, that
// is its leaf; if not, no key of the map shares more first bits with it.
static Val map_near(Val map, Hash key) {
  if (!val_side(&map, TYPE_MAP)) {
    return 0;
  }
  while (val_side(&map, TYPES[TYPE_MAP].b)) {
    u32 bit = node_open(&map);
    keep_pay(NODE_WORK);
    map = hash_bit(key, bit) ? val_snd(map) : val_fst(map);
    val_side(&map, TYPE_MAP);
  }
  return map;
}

// The map with `leaf`, made anew, at the key `key`, and in *old the body
// that was there (0: none). Takes the map. `split` is the first bit at
// which the key is not its nearest leaf's (256: it is that leaf's). A new
// leaf goes, under a new node, above the first node of its path whose bit
// comes after the split.
static Val map_set(Val map, u32 split, Hash key, Val leaf, Val* old) {
  Val whole = map;
  Val zero;
  Val one;
  *old = 0;
  if (!val_side(&map, TYPE_MAP)) {
    return leaf;
  }
  u32 bit = val_side(&map, TYPES[TYPE_MAP].b) ? node_open(&map) : 256;
  if (bit < split) {
    keep_pay(NODE_WORK);
    val_open(map, &zero, &one);
    if (hash_bit(key, bit)) {
      one = map_set(one, split, key, leaf, old);
    } else {
      zero = map_set(zero, split, key, leaf, old);
    }
    return map_node(bit, zero, one);
  }
  if (split == 256) {
    val_open(map, &one, old);
    return leaf;
  }
  return hash_bit(key, split) ? map_node(split, whole, leaf)
                              : map_node(split, leaf, whole);
}

// State
// -----

// The entry at addr, read: a NONE if there is none.
static Entry state_get(Val root, Hash addr) {
  Val leaf = map_near(root, map_key(addr));
  return leaf && hash_same(val_see_hash(val_fst(leaf)), addr)
       ? val_see_entry(val_snd(leaf)) : (Entry){0};
}

// Puts e at addr: in *old, the body that was there (0: none).
static void state_set(Val* root, Hash addr, Entry e, Val* old) {
  Hash key   = map_key(addr);
  Val  near  = map_near(*root, key);
  u32  split = 256;
  if (near) {
    Hash at = val_see_hash(val_fst(near));
    at    = hash_same(at, addr) ? key : map_key(at);
    split = 0;
    while (split < 256 && hash_bit(at, split) == hash_bit(key, split)) {
      split++;
    }
  }
  Val leaf = map_leaf(hash_val(addr), entry_val(e));
  *root = map_set(*root, split, key, leaf, old);
}

// Puts e at addr; the entry that was there is erased.
static void state_put(Val* root, Hash addr, Entry e) {
  Val old;
  state_set(root, addr, e, &old);
}

// Canonical hashes of logical values, independent of heap locations,
// boxed signs, sharing, and the kept/new representation. Each tag is
// local to the value domain. Integers are little endian.
static void state_hash_u64(u8* out, u64 n) {
  for (u32 i = 0; i < 8; i++) {
    out[i] = (u8)(n >> (8 * i));
  }
}

static Hash state_hash_item(u8 domain, u8 tag, const u8* data, u32 size) {
  u8 bytes[82] = {domain, tag};
  memcpy(bytes + 2, data, size);
  return hash_of(bytes, size + 2);
}

#ifdef KIND_POST_STATE_V1
// Optional acceleration only. Cache by the immutable kept cell and its
// complete logical interpretation; invalidate before a cell is reused.
// A collision is just a miss, and run-heap cells are never cached.
#define STATE_HASH_CACHE (1u << 18)
#define STATE_HASH_TREE ((u32)-1)
typedef struct {
  Val value;
  u32 type;
  Hash hash;
} StateHashCache;
static StateHashCache STATE_HASH[STATE_HASH_CACHE];
static void state_hash_reset(void) {
  memset(STATE_HASH, 0, sizeof STATE_HASH);
}
static StateHashCache* state_hash_slot(u64 loc) {
  return &STATE_HASH[loc & (STATE_HASH_CACHE - 1)];
}

static void state_hash_recycled(u64 loc) {
  StateHashCache* slot = state_hash_slot(loc);
  if (val_loc(slot->value) == loc) slot->value = 0;
}

static u32 state_hash_cached(Val value, u32 type, Hash* hash) {
  u64 loc = val_loc(value);
  if ((type != STATE_HASH_TREE && type >= BASE.types) || !loc || loc >= HEAP_RUN / 2) return 0;
  StateHashCache* slot = state_hash_slot(loc);
  if (slot->value != value || slot->type != type) return 0;
  *hash = slot->hash;
  return 1;
}

static void state_hash_remember(Val value, u32 type, Hash hash) {
  u64 loc = val_loc(value);
  if ((type != STATE_HASH_TREE && type >= BASE.types) || !loc || loc >= HEAP_RUN / 2) return;
  *state_hash_slot(loc) = (StateHashCache){value, type, hash};
}
#endif

typedef struct {
  Val v;
  u32 type;
  u8 stage;
  Hash first;
} StateHashFrame;

// Fold using a resizable work list rather than the native call stack:
// a contract can store logical values much deeper than a map path.
static Hash state_hash_value(Val v, u32 type) {
  size_t cap = 32, len = 1;
  StateHashFrame* work = malloc(cap * sizeof *work);
  if (!work) machine_die("out of memory");
  work[0] = (StateHashFrame){.v = v, .type = type};
  Hash hash = {{0}};
  while (len) {
    StateHashFrame* f = &work[len - 1];
    Type t = TYPES[f->type];
#ifdef KIND_POST_STATE_V1
    if (!f->stage && t.tag >= SUM && state_hash_cached(f->v, f->type, &hash)) {
      len--;
      continue;
    }
#endif
    u8 data[64] = {0};
    Val child = 0;
    u32 kind = 0;
    switch (t.tag) {
      case TOP:
        hash = state_hash_item('V', 0, data, 0);
        break;
      case U64:
        state_hash_u64(data, f->v);
        hash = state_hash_item('V', 1, data, 8);
        break;
      case AND:
        if (f->stage == 0) {
          f->stage = 1;
          child = val_fst(f->v);
          kind = t.a;
        } else if (f->stage == 1) {
          f->stage = 2;
          f->first = hash;
          child = val_snd(f->v);
          kind = f->type == OPEN_PAIR ? OPEN_TYPE(val_fst(f->v)) : t.b;
        } else {
          memcpy(data, f->first.byte, 32);
          memcpy(data + 32, hash.byte, 32);
          hash = state_hash_item('V', 2, data, 64);
        }
        break;
      case SUM:
        if (f->stage == 0) {
          child = f->v;
          u32 side = val_side(&child, f->type);
          f->stage = 1 + side;
          kind = side ? t.b : t.a;
        } else {
          hash = state_hash_item('V', 2 + f->stage, hash.byte, 32);
        }
        break;
      default:
        machine_die("invalid state value type");
    }
    if (!kind) {
#ifdef KIND_POST_STATE_V1
      if (t.tag >= SUM) state_hash_remember(f->v, f->type, hash);
#endif
      len--;
      continue;
    }
    if (len == cap) {
      if (cap > SIZE_MAX / sizeof *work / 2) machine_die("out of memory");
      cap *= 2;
      StateHashFrame* more = realloc(work, cap * sizeof *work);
      if (!more) machine_die("out of memory");
      work = more;
    }
    work[len++] = (StateHashFrame){.v = child, .type = kind};
  }
  free(work);
  return hash;
}

static Hash state_hash_entry(Val v) {
  Entry e = val_see_entry(v);
  u8 data[48];
  state_hash_u64(data, e.coin);
  if (e.kind == USER) {
    memcpy(data + 8, e.key.byte, 32);
    return state_hash_item('E', 0, data, 40);
  }
  if (e.kind == CONT) {
    state_hash_u64(data + 8, e.main);
#ifdef KIND_POST_STATE_V1
    u64 saved_fuel = FUEL;
    book_new();
    FUEL = ~0ULL;
    if (e.main >= book_len() || !book_reach(e.main)) machine_die("cannot open committed contract type");
    FUEL = saved_fuel;
#endif
    Hash stat = state_hash_value(e.stat, OPEN_TYPE(e.main));
    memcpy(data + 16, stat.byte, 32);
    return state_hash_item('E', 1, data, 48);
  }
  return state_hash_item('E', 2, data, 0);
}

// Each recursive call descends one strictly increasing address bit.
static Hash state_root_hash(Val root);

static Hash state_root_fold(Val root) {
  u8 data[72] = {0};
  if (!val_side(&root, TYPE_MAP)) return state_hash_item('S', 0, data, 0);
  if (!val_side(&root, TYPES[TYPE_MAP].b)) {
    Hash addr = val_see_hash(val_fst(root));
    Hash body = state_hash_entry(val_snd(root));
    memcpy(data, addr.byte, 32);
    memcpy(data + 32, body.byte, 32);
    return state_hash_item('S', 1, data, 64);
  }
  u64 bit = node_open(&root);
  Val sides = root;
  Hash zero = state_root_hash(val_fst(sides));
  Hash one  = state_root_hash(val_snd(sides));
  state_hash_u64(data, bit);
  memcpy(data + 8, zero.byte, 32);
  memcpy(data + 40, one.byte, 32);
  return state_hash_item('S', 2, data, 72);
}

static Hash state_root_hash(Val root) {
#ifdef KIND_POST_STATE_V1
  Hash hash;
  if (state_hash_cached(root, STATE_HASH_TREE, &hash)) return hash;
  hash = state_root_fold(root);
  state_hash_remember(root, STATE_HASH_TREE, hash);
  return hash;
#else
  return state_root_fold(root);
#endif
}

// An opening authenticates the entry digest (or absence), not its
// interpretation. A caller opens an account by hashing its key and coin,
// or a contract by hashing its balance, main and logical value digest.
typedef struct {
  u64  bit;
  Hash sibling;
} StateHop;

typedef struct {
  u32 count;
  u32 leaf;
  Hash addr;
  Hash entry;
  StateHop hop[256];
} StateProof;

static StateProof state_prove(Val root, Hash addr) {
  StateProof proof = {0};
  if (!val_side(&root, TYPE_MAP)) return proof;
  while (val_side(&root, TYPES[TYPE_MAP].b)) {
    u64 bit = node_open(&root);
    Val pair = root;
    u32 side = hash_bit(map_key(addr), bit);
    Val next = side ? val_snd(pair) : val_fst(pair);
    Val sibling = side ? val_fst(pair) : val_snd(pair);
    proof.hop[proof.count++] = (StateHop){bit, state_root_hash(sibling)};
    root = next;
    val_side(&root, TYPE_MAP);
  }
  proof.leaf = 1;
  proof.addr = val_see_hash(val_fst(root));
  proof.entry = state_hash_entry(val_snd(root));
  return proof;
}

static u32 state_verify(Hash root, Hash addr, const StateProof* proof) {
  u8 data[72] = {0};
  if (proof->leaf > 1 || proof->count > 256) return 0;
  if (!proof->leaf) {
    return !proof->count && hash_same(root, state_hash_item('S', 0, data, 0));
  }
  for (u32 i = 0; i < proof->count; i++) {
    u64 bit = proof->hop[i].bit;
    if (bit >= 256 || (i && bit <= proof->hop[i - 1].bit) ||
        hash_bit(map_key(addr), bit) != hash_bit(map_key(proof->addr), bit)) return 0;
  }
  memcpy(data, proof->addr.byte, 32);
  memcpy(data + 32, proof->entry.byte, 32);
  Hash at = state_hash_item('S', 1, data, 64);
  for (u32 i = proof->count; i--;) {
    u64 bit = proof->hop[i].bit;
    u32 side = hash_bit(map_key(addr), bit);
    state_hash_u64(data, bit);
    memcpy(data + 8 + 32 * side, at.byte, 32);
    memcpy(data + 40 - 32 * side, proof->hop[i].sibling.byte, 32);
    at = state_hash_item('S', 2, data, 72);
  }
  return hash_same(root, at);
}


// Commit to the accepted Book alongside the address map. The first
// file is the fixed V1 genesis program, covered by the protocol version.
// Cache/compilation flags are intentionally excluded.
#ifdef KIND_POST_STATE_V1
static Hash state_book_hash(void) {
  u8 data[72] = {0};
  Hash book = state_hash_item('B', 0, data, 0);
  u64 entry = 0;
  for (u64 at = 0; at < TEXT_END;) {
    u64 size;
    memcpy(&size, TEXTS + at, sizeof size);
    Hash text = hash_of(TEXTS + at + 8, size);
    memcpy(data, book.byte, 32);
    state_hash_u64(data + 32, BASE.book + entry);
    memcpy(data + 40, text.byte, 32);
    book = state_hash_item('B', 1, data, 72);
    while (entry < ENTRY_END && (ENTRIES[entry] >> 16) == at) entry++;
    at += 9 + size;
  }
  return book;
}

static Hash state_post_hash(Hash tree, Hash book) {
  u8 data[64];
  memcpy(data, tree.byte, 32);
  memcpy(data + 32, book.byte, 32);
  return state_hash_item('G', 1, data, 64);
}

static Hash state_commit(Val root) {
  return state_post_hash(state_root_hash(root), state_book_hash());
}
#endif
