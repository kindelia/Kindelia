// State
// =====
//
// All that the chain holds, as one value in NanoBend's heap: a map from
// addresses to entries. An entry is an account (the key of its next
// signature, and its coin) or a contract (the Book number of its main, its
// coin, and its state, a value of the main's own type S). What an entry
// is, the state's size and the map's shape: SPEC.md, section 5; that it
// is a kept value (val_keep), which no run writes: section 10 (Storage).
//
//   Map  = ⊤ | Leaf | Node           -$, +-(addr, body), ++(bit, zero, one)
//   Leaf = Hash & Body
//   Node = U64 & Map & Map
//   Body = Hash & U64                   -(key, coin): an account
//        | U64 & U64 & S                +-(coin, main, stat): a contract
//        | ⊤                            ++$: a contract whose main waits
//
// These are types of NanoBend (vm.c makes them), which keeps and erases a
// value by its type. S is not one type: the pair (main, stat) is the one
// whose second part has the type that its first says, the S of that main.
//
// A node parts the addresses under it by one bit: the first at which they
// are not all the same; `zero` has those where it is 0. So a set of
// addresses has one map, a map of n entries has n - 1 nodes, and a new
// entry adds its leaf and one node, wherever its address falls. Setting an
// entry makes a new path to it, which shares the rest, so an old root,
// while held, is the old state whole, for the price of the paths changed
// since. A walk counts the nodes whose side it takes (MET): a body pays
// for each (exec.c).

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
  if (!val_peek(&v, TYPE_BODY)) {
    e.kind = USER;
    e.key  = val_see_hash(val_fst(v));
    e.coin = val_snd(v);
  } else if (!val_peek(&v, TYPES[TYPE_BODY].b)) {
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

// The cells that a new account adds to a map that is not empty: its leaf's
// 8 (the address and the key, 3 each, and the two pairs that hold them)
// and its node's 2. A number takes no cell.
#define SIZE_USER 10

// The nodes that walks have met, each as a walk takes a side of it: a
// body pays for them (exec.c).
static u64 MET;

static Val map_none(void) {
  return val_sign(UNIT, TYPE_UNIT, 0);
}

// The leaf of the address `addr`, a Hash's value, and its body.
static Val map_leaf(Val addr, Val body) {
  return val_sign(val_sign(val_pair(addr, body), TYPE_LEAF, 0),
                  TYPES[TYPE_MAP].b, 1);
}

// The node of the bit `bit` and its two sides.
static Val map_node(u64 bit, Val zero, Val one) {
  return val_sign(val_sign(val_pair(bit, val_pair(zero, one)), TYPE_NODE, 1),
                  TYPES[TYPE_MAP].b, 1);
}

// The leaf that addr's bits lead to, as its pair (address, body), borrowed
// (0: the map is empty). If addr is in the map, that is its leaf; if not,
// no address of the map shares more first bits with addr.
static Val map_near(Val map, Hash addr) {
  if (!val_peek(&map, TYPE_MAP)) {
    return 0;
  }
  while (val_peek(&map, TYPES[TYPE_MAP].b)) {
    u64 bit   = val_fst(map);
    Val sides = val_snd(map);
    MET++;
    map = hash_bit(addr, bit) ? val_snd(sides) : val_fst(sides);
    val_peek(&map, TYPE_MAP);
  }
  return map;
}

// The map with `body` at addr, and in *old the body that was there (0:
// none). Takes the map. `split` is the first bit at which addr is not the
// address of its nearest leaf (256: it is that address). A leaf is made
// anew, its address too, where one was or not; a new one goes, under a new
// node, above the first node of its path whose bit comes after the split.
static Val map_set(Val map, u32 split, Hash addr, Val body, Val* old) {
  Val whole = map;
  u64 bit;
  Val zero;
  Val one;
  *old = 0;
  if (!val_peek(&map, TYPE_MAP)) {
    return map_leaf(hash_val(addr), body);
  }
  u32 leaf = !val_peek(&map, TYPES[TYPE_MAP].b);
  if (!leaf && val_fst(map) < split) {
    val_side(&whole, TYPE_MAP);
    val_side(&whole, TYPES[TYPE_MAP].b);
    val_open(whole, TYPE_NODE, &bit, &one);
    val_open(one, TYPES[TYPE_NODE].b, &zero, &one);
    MET++;
    if (hash_bit(addr, bit)) {
      one = map_set(one, split, addr, body, old);
    } else {
      zero = map_set(zero, split, addr, body, old);
    }
    return map_node(bit, zero, one);
  }
  if (split == 256) {
    val_side(&whole, TYPE_MAP);
    val_side(&whole, TYPES[TYPE_MAP].b);
    val_open(whole, TYPE_LEAF, &one, old);
    val_drop(one, TYPE_HASH);
    return map_leaf(hash_val(addr), body);
  }
  one = map_leaf(hash_val(addr), body);
  return hash_bit(addr, split) ? map_node(split, whole, one)
                               : map_node(split, one, whole);
}

// The body at addr, borrowed (0: none). The map stays whole.
static Val map_get(Val map, Hash addr) {
  Val leaf = map_near(map, addr);
  return leaf && hash_same(val_see_hash(val_fst(leaf)), addr) ? val_snd(leaf)
                                                              : 0;
}

// State
// -----

// The entry at addr, read: a NONE if there is none.
static Entry state_get(Val root, Hash addr) {
  Val body = map_get(root, addr);
  return body ? val_see_entry(body) : (Entry){0};
}

// Puts e at addr: in *old, the body that was there (0: none).
static void state_set(Val* root, Hash addr, Entry e, Val* old) {
  Val  near  = map_near(*root, addr);
  u32  split = 256;
  if (near) {
    Hash at = val_see_hash(val_fst(near));
    split = 0;
    while (split < 256 && hash_bit(at, split) == hash_bit(addr, split)) {
      split++;
    }
  }
  *root = map_set(*root, split, addr, entry_val(e), old);
}

// Takes out the contract at addr, its body apart: a BUSY stays there.
static Entry state_take(Val* root, Hash addr) {
  Entry e = {.kind = CONT};
  Val   old;
  state_set(root, addr, (Entry){.kind = BUSY}, &old);
  val_side(&old, TYPE_BODY);
  val_side(&old, TYPES[TYPE_BODY].b);
  val_open(old, TYPE_CONT, &e.coin, &old);
  val_open(old, TYPE_OPEN, &e.main, &e.stat);
  return e;
}

// Puts e at addr; the entry that was there is erased.
static void state_put(Val* root, Hash addr, Entry e) {
  Val old;
  state_set(root, addr, e, &old);
  if (old) {
    val_drop(old, TYPE_BODY);
  }
}
