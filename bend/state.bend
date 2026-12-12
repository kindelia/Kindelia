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
# In the C the state is one value in NanoBend's heap, a Map, whose cells are
# the state's file's (SPEC 5, Storage). Here it is a Tree whose leaves and
# nodes are new, or old: kept, at the number of their cell in that file, as
# the C's are (Tree.kept writes them as the C's val_keep does: a node's cell,
# then its zero side's, then its one side's; a leaf's cell, its address's 3,
# its body's). An old tree, while held, is the old state whole, and an entry
# is read (state_get) as it is. What the C's walks read by hand of the old
# cells (Tree.near.reads, Tree.set.reads) the Tx pays by their pages (SPEC 6).

import Base
import ./bytes.bend as bytes
import ./word.bend as word
import ./hash.bend as hash
import ./nanobend.bend as nanobend

# Types
# -----

type Entry is Data:
  User{key: hash.Hash, coin: word.U64}
  Cont{coin: word.U64, main: word.U64, stat: nanobend.Val}
  Cold{coin: word.U64, main: word.U64, word: word.U64}
  Busy{}

# A leaf or a node is new, or old: kept, its cell the `at`-th of the file.
type Age is Data:
  New{}
  Old{at: Nat}

# A tree, or an entry, kept, and the number of the file's next cell.
type Grown is Data:
  Grown{tree: Tree, end: Nat}

type Filled is Data:
  Filled{entry: Entry, end: Nat}

# Far: a part of the map that is not in memory, whose root is the state file's
# cell `at` (kept, as Old{at}). No walk enters it: who walks to a key asks
# Tree.wants first, and Tree.load puts the cell, read, in its place. The walks
# (Tree.near, Tree.set) read it as the empty map: a walk that met it would
# have waited.
type Tree is Data:
  Void{}
  Leaf{age: Age, addr: hash.Hash, body: Entry}
  Node{age: Age, bit: Nat, zero: Tree, one: Tree}
  Far{at: Nat}

# Entry
# -----
#
# A contract read from the state's files is Cold: its state is its word, read
# by its main's type once a Tx reaches the main (the main's file may be in no
# Book in memory when its leaf is read).

# The cells a hand makes for an entry's value (the C's entry_val): an account's
# 4 (its key's 3 and its pair), a contract's 2, a Busy's none.
def Entry.made(e: Entry) -> Nat:
  match e:
    case User{key, coin}:
      4n
    case Cont{coin, main, stat}:
      2n
    case Cold{coin, main, word}:
      2n
    case Busy{}:
      0n

def Entry.cont(coin: word.U64, main: word.U64, w: nanobend.Wrote) -> Filled:
  match w:
    case nanobend.Wrote{stat, end}:
      Filled{Cont{coin, main, stat}, end}

# e's body kept from the cell `end` on: an account's pair and key (4), a
# contract's two pairs, then its state's new cells.
def Entry.kept(e: Entry, end: Nat) -> Filled:
  match e:
    case User{key, coin}:
      Filled{User{key, coin}, 4n+end}
    case Cont{coin, main, stat}:
      Entry.cont(coin, main, nanobend.Val.kept(stat, 2n+end))
    case Cold{coin, main, word}:
      Filled{Cold{coin, main, word}, 2n+end}
    case Busy{}:
      Filled{Busy{}, end}

# The cells that the C's val_see_entry reads of the body at the leaf's cell
# `at`: its pair (at + 4) and an account's key (at + 5 to 7), each as a Hash
# is read, a pair once a part.
def Hash.reads(+at: Nat, rest: List<&2, Nat>) -> List<&2, Nat>:
  Con{1n+at, Con{1n+at, Con{2n+at, Con{2n+at, Con{3n+at, Con{3n+at, rest}}}}}}

def Entry.reads(+at: Nat, e: Entry) -> List<&2, Nat>:
  match e:
    case User{key, coin}:
      Con{4n+at, Hash.reads(4n+at, Con{4n+at, Nil{}})}
    case Cont{coin, main, stat}:
      Con{4n+at, Con{4n+at, Con{5n+at, Con{5n+at, Nil{}}}}}
    case Cold{coin, main, word}:
      Con{4n+at, Con{4n+at, Con{5n+at, Con{5n+at, Nil{}}}}}
    case Busy{}:
      Nil{}

def Nats.append(xs: List<&2, Nat>, ys: List<&2, Nat>) -> List<&2, Nat>:
  match xs:
    case Nil{}:
      ys
    case Con{x, xs}:
      Con{x, Nats.append(xs, ys)}

# Tree
# ----

def Tree.leaf.kept(+at: Nat, addr: hash.Hash, f: Filled) -> Grown:
  match f:
    case Filled{body, end}:
      Grown{Leaf{Old{at}, addr, body}, end}

def Tree.node.end(+at: Nat, bit: Nat, zero: Tree, g: Grown) -> Grown:
  match g:
    case Grown{one, end}:
      Grown{Node{Old{at}, bit, zero, one}, end}

def Tree.node.kept(+at: Nat, bit: Nat, g: Grown, rest: Nat -> Grown) -> Grown:
  match g:
    case Grown{zero, end}:
      Tree.node.end(at, bit, zero, rest(end))

# The tree kept from the file's cell `end` on (the C's val_keep of a map):
# each new leaf and node is written; an old one, under which all is old,
# stays where it is.
def Tree.kept(tree: Tree, end: Nat) -> Grown:
  match tree:
    case Void{}:
      Grown{Void{}, end}
    case Leaf{Old{at}, addr, body}:
      Grown{Leaf{Old{at}, addr, body}, end}
    case Leaf{New{}, addr, body}:
      +at = end
      Tree.leaf.kept(at, addr, Entry.kept(body, 4n+at))
    case Node{Old{at}, bit, zero, one}:
      Grown{Node{Old{at}, bit, zero, one}, end}
    case Far{at}:
      Grown{Far{at}, end}
    case Node{New{}, bit, zero, one}:
      +at = end
      Tree.node.kept(at, bit, Tree.kept(zero, 1n+at), e => Tree.kept(one, e))

def Age.reads(age: Age, rest: List<&2, Nat>) -> List<&2, Nat>:
  match age:
    case Old{at}:
      Con{at, rest}
    case New{}:
      rest

def Leaf.reads(+at: Nat, body: Entry, same: Bool) -> List<&2, Nat>:
  match same:
    case True{}:
      Con{at, Entry.reads(at, body)}
    case False{}:
      Nil{}

# The old cells that the C's map_near reads by hand, in order, on its way to
# addr's nearest leaf (each node's cell), then that leaf's cell and its
# address's; and, if `get` and that address is addr, as state_get goes on,
# the leaf's cell again and its body's (Entry.reads).
def Tree.near.reads(tree: Tree, +key: hash.Hash, +addr: hash.Hash, +get: Bool) -> List<&2, Nat>:
  match tree:
    case Void{}:
      Nil{}
    case Leaf{Old{+at}, a, body}:
      same = get && hash.Hash.same(a, addr)
      Con{at, Hash.reads(at, Leaf.reads(at, body, same))}
    case Leaf{New{}, a, body}:
      Nil{}
    case Far{at}:
      Con{at, Nil{}}
    case Node{age, +bit, zero, one}:
      Age.reads(
        age,
        word.Bool.if(
          List<&2, Nat>,
          hash.Hash.bit(key, bit),
          u => Tree.near.reads(one, key, addr, get),
          u => Tree.near.reads(zero, key, addr, get)
        )
      )

# The old cells that the C's map_set reads by hand: the cell of each node of
# addr's path whose bit is before the split, and the leaf's if it is addr's.
def Tree.set.reads(tree: Tree, +split: Nat, +key: hash.Hash) -> List<&2, Nat>:
  match tree:
    case Node{age, +bit, zero, one}:
      word.Bool.if(
        List<&2, Nat>,
        Nat.is_lt(bit, split),
        u => Age.reads(
          age,
          word.Bool.if(
            List<&2, Nat>,
            hash.Hash.bit(key, bit),
            u => Tree.set.reads(one, split, key),
            u => Tree.set.reads(zero, split, key)
          )
        ),
        u => Nil{}
      )
    case Leaf{Old{at}, a, b}:
      Bool.pick(List<&2, Nat>, Nat.is_eq(split, 256n), Con{at, Nil{}}, Nil{})
    case _:
      Nil{}

# If addr is not in the tree, no address of it shares more first bits with addr
# than the leaf given.
def Tree.near(tree: Tree, +key: hash.Hash) -> Tree:
  match tree:
    case Void{}:
      Void{}
    case Leaf{kept, a, b}:
      Leaf{kept, a, b}
    case Far{at}:
      Void{}
    case Node{kept, bit, zero, one}:
      word.Bool.if(
        Tree,
        hash.Hash.bit(key, bit),
        u => Tree.near(one, key),
        u => Tree.near(zero, key)
      )

# The nodes the walk meets (the C's MET, as map_near counts): a leaf and the
# empty map are none.
def Tree.near.met(tree: Tree, +key: hash.Hash) -> Nat:
  match tree:
    case Node{kept, bit, zero, one}:
      word.Bool.if(
        Nat,
        hash.Hash.bit(key, bit),
        u => 1n+Tree.near.met(one, key),
        u => 1n+Tree.near.met(zero, key)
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

# In `whole`'s place if it is the same address (split 256); else beside it,
# under a new node of the bit `split`.
def Tree.set.end(
  whole: Tree, +split: Nat, +key: hash.Hash, +addr: hash.Hash, body: Entry, same: Bool
) -> Tree:
  match whole same:
    case Leaf{kept, a, b} True{}:
      Leaf{New{}, a, body}
    case whole same:
      side = hash.Hash.bit(key, split)
      Tree.set.new(whole, split, Leaf{New{}, addr, body}, side)

def Tree.set.if(
  kept: Age,
  bit: Nat,
  zero: Tree,
  one: Tree,
  +split: Nat,
  key: hash.Hash,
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
      Tree.set.end(Node{kept, bit, zero, one}, split, key, addr, body, same)

# `split`: the first bit at which addr is not its nearest leaf's address (256:
# it is). A new leaf goes under a new node above the first node of its path
# whose bit comes after the split.
def Tree.set(tree: Tree, +split: Nat, +key: hash.Hash, +addr: hash.Hash, +body: Entry) ->
  Tree:
  match tree:
    case Void{}:
      Leaf{New{}, addr, body}
    case Leaf{kept, a, b}:
      same = Nat.is_eq(split, 256n)
      Tree.set.end(Leaf{kept, a, b}, split, key, addr, body, same)
    case Far{at}:
      Leaf{New{}, addr, body}
    case Node{kept, +bit, +zero, +one}:
      Tree.set.if(
        kept,
        bit,
        zero,
        one,
        split,
        key,
        addr,
        body,
        u => Tree.set(zero, split, key, addr, body),
        u => Tree.set(one, split, key, addr, body),
        Nat.is_lt(bit, split),
        hash.Hash.bit(key, bit)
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

# The nodes met (the C's MET, as map_set counts): those of addr's path whose bit
# is before the split.
def Tree.set.met(tree: Tree, +split: Nat, +key: hash.Hash) -> Nat:
  match tree:
    case Node{kept, +bit, zero, one}:
      Tree.set.met.if(
        u => Tree.set.met(zero, split, key),
        u => Tree.set.met(one, split, key),
        Nat.is_lt(bit, split),
        hash.Hash.bit(key, bit)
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

# The key of an address in the map: H of its 32 bytes (SPEC 5), so that a
# deep path costs its maker hashes. A walk pays it as Hash pays 4 numbers.
def Hash.key(h: hash.Hash) -> hash.Hash:
  hash.Hash.again(h)

def Tree.get(tree: Tree, +addr: hash.Hash) -> Maybe<&2, Entry>:
  Tree.get.go(Tree.near(tree, Hash.key(addr)), addr)

# The cell of the first Far that the walk of `key` meets (Tree.near's path and
# its leaf): none if that walk is all in memory.
def Tree.wants(tree: Tree, +key: hash.Hash) -> Maybe<&2, Nat>:
  match tree:
    case Far{at}:
      Some{at}
    case Node{kept, bit, zero, one}:
      word.Bool.if(
        Maybe<&2, Nat>,
        hash.Hash.bit(key, bit),
        u => Tree.wants(one, key),
        u => Tree.wants(zero, key)
      )
    case _:
      None{}

# The first Far on the walk of `key` replaced by `cell` (as read: a Node whose
# sides may be Far, or a Leaf).
def Tree.load(tree: Tree, +key: hash.Hash, +cell: Tree) -> Tree:
  match tree:
    case Far{at}:
      cell
    case Node{+kept, +bit, +zero, +one}:
      word.Bool.if(
        Tree,
        hash.Hash.bit(key, bit),
        u => Node{kept, bit, zero, Tree.load(one, key, cell)},
        u => Node{kept, bit, Tree.load(zero, key, cell), one}
      )
    case tree:
      tree

# The tree as the state file holds it once kept: its root cell Far, nothing
# in memory (a block's driver cuts the state so after the block's keep).
def Tree.cut(tree: Tree) -> Tree:
  match tree:
    case Node{Old{at}, bit, zero, one}:
      Far{at}
    case Leaf{Old{at}, addr, body}:
      Far{at}
    case tree:
      tree

# State
# -----

def State.get(root: Tree, addr: hash.Hash) -> Maybe<&2, Entry>:
  Tree.get(root, addr)

def State.get.met(root: Tree, addr: hash.Hash) -> Nat:
  Tree.near.met(root, Hash.key(addr))

# The first bit at which the key is not that of the nearest leaf's address
# (256: it is that address), and the keys hashed for it beside addr's.
def State.set.go(near: Tree, +addr: hash.Hash, +key: hash.Hash) -> Nat:
  match near:
    case Leaf{kept, +a, b}:
      Bool.pick(Nat, hash.Hash.same(a, addr), 256n, Hash.split(Hash.key(a), key))
    case _:
      256n

def State.set.keys(near: Tree, addr: hash.Hash) -> Nat:
  match near:
    case Leaf{kept, a, b}:
      Bool.pick(Nat, hash.Hash.same(a, addr), 1n, 2n)
    case _:
      1n

def State.set.hashed(+root: Tree, +addr: hash.Hash) -> Nat:
  State.set.keys(Tree.near(root, Hash.key(addr)), addr)

def State.set(+root: Tree, +addr: hash.Hash, e: Entry) -> Tree:
  +key = Hash.key(addr)
  split = State.set.go(Tree.near(root, key), addr, key)
  Tree.set(root, split, key, addr, e)

def State.set.met(+root: Tree, +addr: hash.Hash) -> Nat:
  +key = Hash.key(addr)
  split = State.set.go(Tree.near(root, key), addr, key)
  Nat.add(Tree.near.met(root, key), Tree.set.met(root, split, key))

# The cells that State.set's hand makes (the C's state_set), each born as a
# run's: the entry's, the leaf's 4, 1 a node met, 1 for a new node.
def State.set.cells(+root: Tree, +addr: hash.Hash, e: Entry) -> Nat:
  +key = Hash.key(addr)
  +split = State.set.go(Tree.near(root, key), addr, key)
  node = Bool.pick(Nat, Nat.is_eq(split, 256n), 0n, 1n)
  path = Nat.add(Tree.set.met(root, split, key), node)
  Nat.add(Entry.made(e), 4n+path)

# The old cells that the C's state_get reads, and state_set.
def State.get.reads(root: Tree, +addr: hash.Hash) -> List<&2, Nat>:
  Tree.near.reads(root, Hash.key(addr), addr, True{})

def State.set.reads(+root: Tree, +addr: hash.Hash) -> List<&2, Nat>:
  +key = Hash.key(addr)
  +split = State.set.go(Tree.near(root, key), addr, key)
  Nats.append(Tree.near.reads(root, key, addr, False{}), Tree.set.reads(root, split, key))

def Commit.tag(domain: U32, tag: U32) -> bytes.Bytes:
  bytes.BCon{word.Byte.from_u32(domain),
    bytes.BCon{word.Byte.from_u32(tag), bytes.BNil{}}}

def Commit.hash(domain: U32, tag: U32, data: bytes.Bytes) -> hash.Hash:
  hash.Hash.of(bytes.Bytes.push(Commit.tag(domain, tag), data))

def Commit.signs(n: Nat, +bits: U32, h: hash.Hash) -> hash.Hash:
  match n:
    case 0n:
      h
    case 1n+m:
      +k = m
      tag = Bool.pick(U32, nanobend.Val.bit(bits, k), 4, 3)
      Commit.signs(k, bits, Commit.hash(86, tag, hash.Bytes.push_hash(bytes.BNil{}, h)))

# A disk address requests a read. Only logical data contributes to a digest.
type Missing is Data:
  BookDisk{}
  MapCell{at: Nat}
  ValCell{at: Nat, t: U32}

def Digest() -> Data:
  Result<&2, &2, Missing, hash.Hash>

def Commit.value(v: nanobend.Val) -> Digest():
  match v:
    case nanobend.VFar{at, t}:
      Fail{ValCell{at, t}}
    case nanobend.VRow{n, bits, a}:
      do Result<&2, &2, Missing, hash.Hash>:
        h : hash.Hash <- Commit.value(a)
        return Commit.signs(n, bits, h)
    case nanobend.VOne{}:
      Done{Commit.hash(86, 0, bytes.BNil{})}
    case nanobend.VNum{n}:
      Done{Commit.hash(86, 1, bytes.Bytes.push_u64(bytes.BNil{}, n))}
    case nanobend.VTup{_, a, b}:
      do Result<&2, &2, Missing, hash.Hash>:
        x : hash.Hash <- Commit.value(a)
        y : hash.Hash <- Commit.value(b)
        return Commit.hash(86, 2, hash.Bytes.push_hash(hash.Bytes.push_hash(bytes.BNil{}, x), y))
    case nanobend.VInj{_, x, a}:
      tag = Bool.pick(U32, x, 4, 3)
      do Result<&2, &2, Missing, hash.Hash>:
        h : hash.Hash <- Commit.value(a)
        return Commit.hash(86, tag, hash.Bytes.push_hash(bytes.BNil{}, h))

def Entry.commit(e: Entry) -> Digest():
  match e:
    case User{key, coin}:
      data = bytes.Bytes.push_u64(bytes.BNil{}, coin)
      Done{Commit.hash(69, 0, hash.Bytes.push_hash(data, key))}
    case Cont{coin, main, stat}:
      data = bytes.Bytes.push_u64(bytes.BNil{}, coin)
      data = bytes.Bytes.push_u64(data, main)
      do Result<&2, &2, Missing, hash.Hash>:
        h : hash.Hash <- Commit.value(stat)
        return Commit.hash(69, 1, hash.Bytes.push_hash(data, h))
    case Cold{_, _, _}:
      Fail{BookDisk{}}
    case Busy{}:
      Done{Commit.hash(69, 2, bytes.BNil{})}

def Tree.commit(tree: Tree) -> Digest():
  match tree:
    case Far{at}:
      Fail{MapCell{at}}
    case Void{}:
      Done{Commit.hash(83, 0, bytes.BNil{})}
    case Leaf{_, addr, body}:
      data = hash.Bytes.push_hash(bytes.BNil{}, addr)
      do Result<&2, &2, Missing, hash.Hash>:
        h : hash.Hash <- Entry.commit(body)
        return Commit.hash(83, 1, hash.Bytes.push_hash(data, h))
    case Node{_, bit, zero, one}:
      data = bytes.Bytes.push_u64(bytes.BNil{}, word.U64.from_nat(bit))
      do Result<&2, &2, Missing, hash.Hash>:
        x : hash.Hash <- Tree.commit(zero)
        y : hash.Hash <- Tree.commit(one)
        return Commit.hash(83, 2, hash.Bytes.push_hash(hash.Bytes.push_hash(data, x), y))
