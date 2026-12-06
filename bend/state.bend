# State
# =====
#
# All that the chain holds: a map from addresses to entries. An entry is
# an account (the key of its next signature, and its coin) or a contract
# (its coin, the Book number of its main, and its state, a value of the
# main's own type S), or Busy: a contract whose main waits.
#
#   Tree  = Void | Leaf(kept, addr, body) | Node(kept, bit, zero, one)
#   Entry = User(key, coin) | Cont(coin, main, stat) | Busy
#
# A node parts the addresses under it by one bit: the first at which they
# are not all the same; `zero` has those where it is 0. So a set of
# addresses has one map, a map of n entries has n - 1 nodes, and a new
# entry adds its leaf and one node, wherever its address falls.
#
# In the C the state is one value in NanoBend's heap, a Map, and its size
# is the cells of that value. Here it is a Tree (Bend's Base has a Map of
# its own: map_set is Tree.set), and Tree.size counts the same cells: 4
# and its body's a leaf, 2 a node; 4 an account, 2 and its state's a
# contract. An old tree, while held, is the old state whole: so val_hold
# and val_lose have no twin, state_put is State.set, and an entry is
# read (state_get) as it is (no entry_val, val_see_entry).
#
# A leaf and a node are old or new, as a value's pair is (nanobend.Val),
# and as the C's cells are KEPT or not: a set makes its leaf, with its
# address and its body, and each node above it new, and leaves the rest
# as it was; val_keep is Tree.kept, which leaves the tree old.

import Base
import ./word.bend as word
import ./hash.bend as hash
import ./bytes.bend as bytes
import ./nanobend.bend as nanobend

# Types
# -----

type Entry is Data:
  User{key: hash.Hash, coin: word.U64}
  Cont{coin: word.U64, main: word.U64, stat: nanobend.Val}
  Busy{}

type Tree is Data:
  Void{}
  Leaf{kept: Bool, addr: hash.Hash, body: Entry}
  Node{kept: Bool, bit: Nat, zero: Tree, one: Tree}

# Constants
# ---------

# The cells that a new account adds to a tree that is not empty: its
# leaf's 8 (the address and the key, 3 each, and the two pairs that hold
# them) and its node's 2. A number takes no cell.
def SIZE_USER() -> Nat:
  10n

# Entry
# -----

# The cells of an entry.
def Entry.size(e: Entry) -> Nat:
  match e:
    case User{key, coin}:
      4n
    case Cont{coin, main, stat}:
      2n+nanobend.Val.size(stat)
    case Busy{}:
      0n

# The cells that a hand makes for an entry's value (the C's entry_val):
# an account's 4, its key's 3 and its own pair; a contract's 2, as its
# state is a run's, or kept; none for a Busy.
def Entry.made(e: Entry) -> Nat:
  match e:
    case User{key, coin}:
      4n
    case Cont{coin, main, stat}:
      2n
    case Busy{}:
      0n

# The room left after an entry's cells: None if they are more.
def Entry.left(e: Entry, room: Nat) -> Maybe<&2, Nat>:
  match e:
    case User{key, coin}:
      nanobend.Nat.left(room, 4n)
    case Cont{coin, main, stat}:
      do Maybe<&2, Nat>:
        room : Nat <- nanobend.Nat.left(room, 2n)
        nanobend.Val.left(stat, room)
    case Busy{}:
      Some{room}

# An entry, old: its state, if it has one, kept.
def Entry.kept(e: Entry) -> Entry:
  match e:
    case User{key, coin}:
      User{key, coin}
    case Cont{coin, main, stat}:
      Cont{coin, main, nanobend.Val.kept(stat)}
    case Busy{}:
      Busy{}

# The room left after an entry's new cells, the entry being new: its own,
# and its state's new ones. None if they are more.
def Entry.news(e: Entry, room: Nat) -> Maybe<&2, Nat>:
  match e:
    case User{key, coin}:
      nanobend.Nat.left(room, 4n)
    case Cont{coin, main, stat}:
      do Maybe<&2, Nat>:
        room : Nat <- nanobend.Nat.left(room, 2n)
        nanobend.Val.news(stat, room)
    case Busy{}:
      Some{room}

# Tree
# ----

# The cells of a tree.
def Tree.size(tree: Tree) -> Nat:
  match tree:
    case Void{}:
      0n
    case Leaf{kept, addr, body}:
      4n+Entry.size(body)
    case Node{kept, bit, zero, one}:
      2n+Nat.add(Tree.size(zero), Tree.size(one))

# The room left after a tree's cells: None if they are more. It walks no
# further than the room goes, where Tree.size walks the whole tree.
def Tree.left(tree: Tree, room: Nat) -> Maybe<&2, Nat>:
  match tree:
    case Void{}:
      Some{room}
    case Leaf{kept, addr, body}:
      do Maybe<&2, Nat>:
        room : Nat <- nanobend.Nat.left(room, 4n)
        Entry.left(body, room)
    case Node{kept, bit, zero, one}:
      do Maybe<&2, Nat>:
        room : Nat <- nanobend.Nat.left(room, 2n)
        room : Nat <- Tree.left(zero, room)
        Tree.left(one, room)

# The room left after a tree's new cells: 4 and its body's a new leaf, 2
# a new node, none an old one, which is not entered. None if they are
# more than room.
def Tree.news(tree: Tree, room: Nat) -> Maybe<&2, Nat>:
  match tree:
    case Void{}:
      Some{room}
    case Leaf{True{}, addr, body}:
      Some{room}
    case Leaf{False{}, addr, body}:
      do Maybe<&2, Nat>:
        room : Nat <- nanobend.Nat.left(room, 4n)
        Entry.news(body, room)
    case Node{True{}, bit, zero, one}:
      Some{room}
    case Node{False{}, bit, zero, one}:
      do Maybe<&2, Nat>:
        room : Nat <- nanobend.Nat.left(room, 2n)
        room : Nat <- Tree.news(zero, room)
        Tree.news(one, room)

# Whether `work` pays for keeping the tree: KEEP_WORK for each new cell
# of it, counted as a size counts cells, a cell that is reached twice
# twice (the C's val_pay of a map). An old part was paid for when it was
# kept.
def Tree.pay(tree: Tree, work: Nat) -> Bool:
  room = Nat.div(work, nanobend.KEEP_WORK())
  Maybe.is_some(&2, Nat, Tree.news(tree, room))

# The tree, old: each new leaf and node of it, kept (the C's val_keep of
# a map). The walk stops at an old one, under which all is old.
def Tree.kept(tree: Tree) -> Tree:
  match tree:
    case Void{}:
      Void{}
    case Leaf{True{}, addr, body}:
      Leaf{True{}, addr, body}
    case Leaf{False{}, addr, body}:
      Leaf{True{}, addr, Entry.kept(body)}
    case Node{True{}, bit, zero, one}:
      Node{True{}, bit, zero, one}
    case Node{False{}, bit, zero, one}:
      Node{True{}, bit, Tree.kept(zero), Tree.kept(one)}

# The leaf that addr's bits lead to (Void: the tree is empty). If addr is
# in the tree, that is its leaf; if not, no address of the tree shares
# more first bits with addr.
def Tree.near(tree: Tree, +addr: hash.Hash) -> Tree:
  match tree:
    case Void{}:
      Void{}
    case Leaf{kept, a, b}:
      Leaf{kept, a, b}
    case Node{kept, bit, zero, one}:
      word.Bool.if(
        Tree,
        hash.Hash.bit(addr, bit),
        u => Tree.near(one, addr),
        u => Tree.near(zero, addr)
      )

# The nodes that the walk to addr's nearest leaf meets, each as the walk
# takes a side of it (the C's MET, as map_near counts): a leaf and the
# empty map are no nodes.
def Tree.near.met(tree: Tree, +addr: hash.Hash) -> Nat:
  match tree:
    case Node{kept, bit, zero, one}:
      word.Bool.if(
        Nat,
        hash.Hash.bit(addr, bit),
        u => 1n+Tree.near.met(one, addr),
        u => 1n+Tree.near.met(zero, addr)
      )
    case _:
      0n

# The first bit at which two addresses differ: 256 if they are one.
def Hash.split(x: hash.Hash, y: hash.Hash) -> Nat:
  word.Word.split(256n, hash.Hash.word(x), hash.Hash.word(y))

def Tree.set.new(whole: Tree, split: Nat, leaf: Tree, side: Bool) -> Tree:
  match side:
    case True{}:
      Node{False{}, split, whole, leaf}
    case False{}:
      Node{False{}, split, leaf, whole}

# A new leaf put where `whole` was: in its place, if it is the same
# address (split is 256); else beside it, under a new node of the bit
# `split`.
def Tree.set.end(
  whole: Tree, +split: Nat, +addr: hash.Hash, body: Entry, same: Bool
) -> Tree:
  match whole same:
    case Leaf{kept, a, b} True{}:
      Leaf{False{}, a, body}
    case whole same:
      side = hash.Hash.bit(addr, split)
      Tree.set.new(whole, split, Leaf{False{}, addr, body}, side)

def Tree.set.if(
  kept: Bool,
  bit: Nat,
  zero: Tree,
  one: Tree,
  +split: Nat,
  addr: hash.Hash,
  body: Entry,
  in_zero: Unit -> Tree,
  in_one: Unit -> Tree,
  below: Bool,
  side: Bool
) -> Tree:
  match below side:
    case True{} True{}:
      Node{False{}, bit, zero, in_one(Unit{})}
    case True{} False{}:
      Node{False{}, bit, in_zero(Unit{}), one}
    case False{} _:
      same = Nat.is_eq(split, 256n)
      Tree.set.end(Node{kept, bit, zero, one}, split, addr, body, same)

# The tree with `body` at addr. `split` is the first bit at which addr is
# not the address of its nearest leaf (256: it is that address). A body
# put where one was shares its address; a new leaf goes, under a new node,
# above the first node of its path whose bit comes after the split. The
# leaf and the nodes above it are new.
def Tree.set(tree: Tree, +split: Nat, +addr: hash.Hash, +body: Entry) ->
  Tree:
  match tree:
    case Void{}:
      Leaf{False{}, addr, body}
    case Leaf{kept, a, b}:
      same = Nat.is_eq(split, 256n)
      Tree.set.end(Leaf{kept, a, b}, split, addr, body, same)
    case Node{kept, +bit, +zero, +one}:
      Tree.set.if(
        kept,
        bit,
        zero,
        one,
        split,
        addr,
        body,
        u => Tree.set(zero, split, addr, body),
        u => Tree.set(one, split, addr, body),
        Nat.is_lt(bit, split),
        hash.Hash.bit(addr, bit)
      )

def Tree.set.met.if(
  in_zero: Unit -> Nat, in_one: Unit -> Nat, below: Bool, side: Bool
) -> Nat:
  match below side:
    case True{} True{}:
      1n+in_one(Unit{})
    case True{} False{}:
      1n+in_zero(Unit{})
    case False{} _:
      0n

# The nodes that Tree.set's walk meets (the C's MET, as map_set counts):
# those of addr's path whose bit is before the split: all of the way, if
# addr is in the tree.
def Tree.set.met(tree: Tree, +split: Nat, +addr: hash.Hash) -> Nat:
  match tree:
    case Node{kept, +bit, zero, one}:
      Tree.set.met.if(
        u => Tree.set.met(zero, split, addr),
        u => Tree.set.met(one, split, addr),
        Nat.is_lt(bit, split),
        hash.Hash.bit(addr, bit)
      )
    case _:
      0n

def Tree.get.if(body: Entry, same: Bool) -> Maybe<&2, Entry>:
  match same:
    case True{}:
      Some{body}
    case False{}:
      None{}

def Tree.get.go(leaf: Tree, addr: hash.Hash) -> Maybe<&2, Entry>:
  match leaf:
    case Leaf{kept, a, b}:
      Tree.get.if(b, hash.Hash.same(a, addr))
    case _:
      None{}

# The body at addr (None: none).
def Tree.get(tree: Tree, +addr: hash.Hash) -> Maybe<&2, Entry>:
  Tree.get.go(Tree.near(tree, addr), addr)

# State
# -----

# The entry at addr, read: None if there is none.
def State.get(root: Tree, addr: hash.Hash) -> Maybe<&2, Entry>:
  Tree.get(root, addr)

# The nodes that State.get's walk meets: one walk, to the nearest leaf,
# whether addr is there or not.
def State.get.met(root: Tree, addr: hash.Hash) -> Nat:
  Tree.near.met(root, addr)

def State.set.go(near: Tree, addr: hash.Hash) -> Nat:
  match near:
    case Leaf{kept, a, b}:
      Hash.split(a, addr)
    case _:
      256n

# Puts e at addr.
def State.set(+root: Tree, +addr: hash.Hash, e: Entry) -> Tree:
  split = State.set.go(Tree.near(root, addr), addr)
  Tree.set(root, split, addr, e)

# The nodes that State.set's two walks meet: the first as a read's, the
# second the way of the new path.
def State.set.met(+root: Tree, +addr: hash.Hash) -> Nat:
  split = State.set.go(Tree.near(root, addr), addr)
  Nat.add(Tree.near.met(root, addr), Tree.set.met(root, split, addr))

# The cells that State.set's hand makes (the C's state_set: entry_val,
# then map_set), each born as a run's cell is, inside a Tx: the entry's,
# the leaf's 4 (its address's 3, and its pair), 2 for each node that the
# set's walk met, made anew, and 2 for the new node, if addr was not in
# the tree. No run reads one of them: a run is handed a state, never the
# pair that holds it. So they have no numbers here, but they take them:
# what is born after them is that many cells later.
def State.set.cells(+root: Tree, +addr: hash.Hash, e: Entry) -> Nat:
  +split = State.set.go(Tree.near(root, addr), addr)
  node = Bool.pick(Nat, Nat.is_eq(split, 256n), 0n, 1n)
  path = Nat.add(Tree.set.met(root, split, addr), node)
  Nat.add(Entry.made(e), 4n+Nat.mul(2n, path))

# Takes out the contract at addr: a Busy stays there. The C's state_take
# gives the contract too, its body apart: here it was read (State.get).
def State.take(+root: Tree, +addr: hash.Hash) -> Tree:
  State.set(root, addr, Busy{})

# Canonical hashes of logical values, ignoring kept/new and sharing.
def Commit.tag(domain: U32, tag: U32) -> bytes.Bytes:
  bytes.BCon{word.Byte.from_u32(domain),
    bytes.BCon{word.Byte.from_u32(tag), bytes.BNil{}}}

def Commit.hash(domain: U32, tag: U32, data: bytes.Bytes) -> hash.Hash:
  hash.Hash.of(bytes.Bytes.push(Commit.tag(domain, tag), data))

def Commit.value(v: nanobend.Val) -> hash.Hash:
  match v:
    case nanobend.VOne{}:
      Commit.hash(86, 0, bytes.BNil{})
    case nanobend.VNum{n}:
      Commit.hash(86, 1, bytes.Bytes.push_u64(bytes.BNil{}, n))
    case nanobend.VTup{_, a, b}:
      data = hash.Bytes.push_hash(bytes.BNil{}, Commit.value(a))
      Commit.hash(86, 2, hash.Bytes.push_hash(data, Commit.value(b)))
    case nanobend.VInj{_, x, a}:
      tag = Bool.pick(U32, x, 4, 3)
      Commit.hash(86, tag, hash.Bytes.push_hash(bytes.BNil{}, Commit.value(a)))

def Entry.commit(e: Entry) -> hash.Hash:
  match e:
    case User{key, coin}:
      data = bytes.Bytes.push_u64(bytes.BNil{}, coin)
      Commit.hash(69, 0, hash.Bytes.push_hash(data, key))
    case Cont{coin, main, stat}:
      data = bytes.Bytes.push_u64(bytes.BNil{}, coin)
      data = bytes.Bytes.push_u64(data, main)
      Commit.hash(69, 1, hash.Bytes.push_hash(data, Commit.value(stat)))
    case Busy{}:
      Commit.hash(69, 2, bytes.BNil{})

def Tree.commit(tree: Tree) -> hash.Hash:
  match tree:
    case Void{}:
      Commit.hash(83, 0, bytes.BNil{})
    case Leaf{_, addr, body}:
      data = hash.Bytes.push_hash(bytes.BNil{}, addr)
      Commit.hash(83, 1, hash.Bytes.push_hash(data, Entry.commit(body)))
    case Node{_, bit, zero, one}:
      data = bytes.Bytes.push_u64(bytes.BNil{}, word.U64.from_nat(bit))
      data = hash.Bytes.push_hash(data, Tree.commit(zero))
      Commit.hash(83, 2, hash.Bytes.push_hash(data, Tree.commit(one)))
