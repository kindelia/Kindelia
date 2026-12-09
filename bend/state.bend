# State
# =====
#
# All that the chain holds: a map from addresses to entries. An entry is
# an account (the key of its next signature, and its coin) or a contract
# (its coin, the Book number of its main, and its state, a value of the
# main's own type S), or Busy: a contract whose main waits.
#
#   Tree  = Void | Leaf(age, addr, body) | Node(age, bit, zero, one)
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
# as it was; val_keep is Tree.kept, which leaves the tree old. An old
# leaf and an old node carry the cells of the tree at them, counted when
# they were kept (the C's SIZE): so the state's size is read, and a Tx's
# end walks what the Tx made new, not the state.

import Base
import ./word.bend as word
import ./hash.bend as hash
import ./nanobend.bend as nanobend

# Types
# -----

type Entry is Data:
  User{key: hash.Hash, coin: word.U64}
  Cont{coin: word.U64, main: word.U64, stat: nanobend.Val}
  Busy{}

# A leaf or a node is new, or old with the cells of the tree at it.
type Age is Data:
  New{}
  Old{cells: Nat}

type Tree is Data:
  Void{}
  Leaf{age: Age, addr: hash.Hash, body: Entry}
  Node{age: Age, bit: Nat, zero: Tree, one: Tree}

# Constants
# ---------

# The cells that a new account adds to a tree that is not empty: its
# leaf's 8 (the address and the key, 3 each, and the two pairs that hold
# them) and its node's 2. A number takes no cell.
def SIZE_USER() -> Nat:
  10n

# Entry
# -----

def Entry.size(e: Entry) -> Nat:
  match e:
    case User{key, coin}:
      4n
    case Cont{coin, main, stat}:
      2n+nanobend.Val.cells(stat)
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

def Entry.kept(e: Entry) -> Entry:
  match e:
    case User{key, coin}:
      User{key, coin}
    case Cont{coin, main, stat}:
      Cont{coin, main, nanobend.Val.kept(stat)}
    case Busy{}:
      Busy{}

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

def Tree.size(tree: Tree) -> Nat:
  match tree:
    case Void{}:
      0n
    case Leaf{Old{n}, addr, body}:
      n
    case Leaf{New{}, addr, body}:
      4n+Entry.size(body)
    case Node{Old{n}, bit, zero, one}:
      n
    case Node{New{}, bit, zero, one}:
      2n+Nat.add(Tree.size(zero), Tree.size(one))

# The room left after a tree's cells: None if they are more. It walks no
# further than the room goes, and enters nothing old: an old leaf's and
# an old node's cells are read.
def Tree.left(tree: Tree, room: Nat) -> Maybe<&2, Nat>:
  match tree:
    case Void{}:
      Some{room}
    case Leaf{Old{n}, addr, body}:
      nanobend.Nat.left(room, n)
    case Leaf{New{}, addr, body}:
      do Maybe<&2, Nat>:
        room : Nat <- nanobend.Nat.left(room, 4n)
        Entry.left(body, room)
    case Node{Old{n}, bit, zero, one}:
      nanobend.Nat.left(room, n)
    case Node{New{}, bit, zero, one}:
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
    case Leaf{Old{n}, addr, body}:
      Some{room}
    case Leaf{New{}, addr, body}:
      do Maybe<&2, Nat>:
        room : Nat <- nanobend.Nat.left(room, 4n)
        Entry.news(body, room)
    case Node{Old{n}, bit, zero, one}:
      Some{room}
    case Node{New{}, bit, zero, one}:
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
# a map), with the cells of the tree at it: its own, after its parts'.
# The walk stops at an old one, under which all is old.
def Tree.kept(tree: Tree) -> Tree:
  match tree:
    case Void{}:
      Void{}
    case Leaf{Old{n}, addr, body}:
      Leaf{Old{n}, addr, body}
    case Leaf{New{}, addr, body}:
      +body = Entry.kept(body)
      Leaf{Old{4n+Entry.size(body)}, addr, body}
    case Node{Old{n}, bit, zero, one}:
      Node{Old{n}, bit, zero, one}
    case Node{New{}, bit, zero, one}:
      +zero = Tree.kept(zero)
      +one = Tree.kept(one)
      Node{Old{2n+Nat.add(Tree.size(zero), Tree.size(one))}, bit, zero, one}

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

def Hash.split.if(x: hash.Hash, y: hash.Hash, same: Bool) -> Nat:
  match same:
    case True{}:
      256n
    case False{}:
      word.Word.split(256n, hash.Hash.word(x), hash.Hash.word(y))

# The first bit at which two addresses differ: 256 if they are one.
def Hash.split(+x: hash.Hash, +y: hash.Hash) -> Nat:
  Hash.split.if(x, y, hash.Hash.same(x, y))

def Tree.set.new(whole: Tree, split: Nat, leaf: Tree, side: Bool) -> Tree:
  match side:
    case True{}:
      Node{New{}, split, whole, leaf}
    case False{}:
      Node{New{}, split, leaf, whole}

# A new leaf put where `whole` was: in its place, if it is the same
# address (split is 256); else beside it, under a new node of the bit
# `split`.
def Tree.set.end(
  whole: Tree, +split: Nat, +addr: hash.Hash, body: Entry, same: Bool
) -> Tree:
  match whole same:
    case Leaf{kept, a, b} True{}:
      Leaf{New{}, a, body}
    case whole same:
      side = hash.Hash.bit(addr, split)
      Tree.set.new(whole, split, Leaf{New{}, addr, body}, side)

def Tree.set.if(
  kept: Age,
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
      Node{New{}, bit, zero, in_one(Unit{})}
    case True{} False{}:
      Node{New{}, bit, in_zero(Unit{}), one}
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
      Leaf{New{}, addr, body}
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

def Tree.get(tree: Tree, +addr: hash.Hash) -> Maybe<&2, Entry>:
  Tree.get.go(Tree.near(tree, addr), addr)

# State
# -----

def State.get(root: Tree, addr: hash.Hash) -> Maybe<&2, Entry>:
  Tree.get(root, addr)

def State.get.met(root: Tree, addr: hash.Hash) -> Nat:
  Tree.near.met(root, addr)

def State.set.go(near: Tree, addr: hash.Hash) -> Nat:
  match near:
    case Leaf{kept, a, b}:
      Hash.split(a, addr)
    case _:
      256n

def State.set(+root: Tree, +addr: hash.Hash, e: Entry) -> Tree:
  split = State.set.go(Tree.near(root, addr), addr)
  Tree.set(root, split, addr, e)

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
