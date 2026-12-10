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
#define WORK_HASH ((u64)325)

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
