# Chain
# =====
#
# The tree of the blocks known, and the state after the best of them: the
# valid block with the most summed difficulty, the first seen if two tie.
#
# The state stands after one block (`at`), on one line of the tree. Each
# of the last KEEP blocks of that line holds the state as it was after it
# (a state shares all but what changed since), and the Book; and so does
# an older one, thinner with age: the block at a height that 2^j divides,
# 2^j times as far back (2^8 at most); but only while the blocks after it
# spent no more work than HOLD cells kept anew cost (the block at a height
# that 2^15 divides, whatever they spent). To stand elsewhere, the state
# goes back to the last such block that both lines share, and the blocks
# from there are applied again. A block is applied whole or not at all: if
# one of its Txs is not valid, the state is the one before the block
# again, and the block is bad, with all that follow it.
#
# The blocks are kept in one file, in the order they were taken, each
# after its length and before its Txs' keys: what the signature of each
# opened to, 32 bytes a Tx, so that it is opened once. At start they are
# read back, which builds the state again: a kept key that is the
# account's signs the Tx, and any other is opened as before, so a wrong
# byte of the file costs an opening, never a verdict. A block of the tree
# is its head's numbers and where it lies in the file: its Txs are read
# there when it is applied or asked for.
#
# Here a Chain is a value, and the network's two numbers and the clock
# come to it as arguments. The links, the line and the blocks near are
# tables by number (word's Tab), and the index by hash is the C's: slots
# that hold a place and one, tried in a row from the hash's first number.
# A block of the tree keeps the state and the Book after it as they are
# (Kept), with no mark. The C maps the file's bytes; here `map` is a table
# of the blocks' bytes, each by where it lies in the file (the place of
# its length), so a block is read with no walk of the bytes before it,
# and of each block's keys, by where they lie (after the block); and
# `end` is the file's length. The real file is not here: Chain.add
# says Took, and who called it writes the block and its keys at the
# file's end; who reads the file at a start (kindelia.bend) gives its
# records one at a time, so the C's `full` (the file's length at start) is
# no field: the chain is given no record whose keys do not end in the
# file. A height is under 2^32, and so is the file's length. Each loop
# takes the most turns it may make.

import Base
import ./word.bend as word
import ./bytes.bend as bytes
import ./hash.bend as hash
import ./sign.bend as sign
import ./vm.bend as vm
import ./state.bend as state
import ./tx.bend as tx
import ./exec.bend as exec
import ./block.bend as block
import ./profile.bend as profile
import ./wire.bend as wire
import ./post.bend as post
import ./nanobend.bend as nanobend

# Types
# -----

type Kept is Data:
  Kept{root: state.Tree, book: vm.Vm}

# A block of the tree: it keeps the hash of its Txs (its head is said without
# hashing them again), the work that its line spent up to it and the height from
# which that work still holds the line's states, and whether it or one before it
# is not valid.
type Link is Data:
  Link{
    lies: word.U64,
    time: word.U64,
    pack: hash.Hash,
    hash: hash.Hash,
    height: word.U64,
    spent: word.U64,
    since: U32,
    work: word.U128,
    prev: U32,
    bad: Bool,
    kept: Maybe<&2, Kept>
  }

type Near is Data:
  Near{place: U32, block: block.Block, why: List<&2, String>}

type Index is Data:
  Index{slots: word.Tab<U32>, many: U32, room: U32}

# The tree, its index by hash, the line the state stands on, the best block, the
# block the state stands after and whether Txs were applied past it (a block
# being built), the last block applied at each height of KEEP, and the file.
type Chain is Data:
  Chain{
    links: word.Tab<Link>,
    size: U32,
    index: Index,
    line: word.Tab<U32>,
    best: U32,
    at: U32,
    ahead: Bool,
    root: state.Tree,
    book: vm.Vm,
    origin: vm.Vm,
    near: word.Tab<Near>,
    map: word.Tab<bytes.Bytes>,
    end: word.U64
  }

# What a block's Txs leave; the work is what each Tx asked for less what it
# left; why each body failed, the last Tx's first.
type After is Data:
  After{
    book: vm.Vm,
    root: state.Tree,
    fees: word.U64,
    spent: word.U64,
    why: List<&2, String>
  }

# What became of a block given: taken; had already; its parent not known; not
# taken (neither the best nor wanted); its time ahead of the clock; no block.
# (The C's WAIT is Pass here: Bend's Base has a Wait.)
type Took is Data:
  Took{}
  Have{}
  Lone{}
  Pass{}
  Soon{}
  Void{}

# Constants
# ---------

def NOWHERE() -> U32:
  4294967295

# The seconds that a block's time may lead a node's clock and be taken:
# clocks wander, and a block held is a block lost to its miner.
def LEAD() -> word.U64:
  word.U64{8, 0}

# How many blocks back a state is kept, and a block whole.
def KEEP() -> U32:
  256

# The cells that the blocks after a held state may keep anew, by the work their
# Txs spent and 520 a Tx and a block (the unpaid path of a fee or reward). The
# newest 127 blocks' states are held whatever, and those at heights that 2^15
# divides.
def HOLD() -> word.U64:
  word.U64{134217728, 0}

# Link
# ----

def Block.none() -> block.Block:
  +z = word.U64.zero()
  block.Block{hash.Hash.zero(), z, z, hash.Hash.zero(), Nil{}}

def U128.none() -> word.U128:
  word.U128{word.U64.zero(), word.U64.zero()}

def Link.none() -> Link:
  +h = hash.Hash.zero()
  +z = word.U64.zero()
  Link{z, z, h, h, z, z, 0, U128.none(), NOWHERE(), False{}, None{}}

def Link.lies(l: Link) -> word.U64:
  match l:
    case Link{
      lies, time, pack, hash, height, spent, since, work, prev, bad, kept
    }:
      lies

def Link.time(l: Link) -> word.U64:
  match l:
    case Link{
      lies, time, pack, hash, height, spent, since, work, prev, bad, kept
    }:
      time

def Link.pack(l: Link) -> hash.Hash:
  match l:
    case Link{
      lies, time, pack, hash, height, spent, since, work, prev, bad, kept
    }:
      pack

def Link.hash(l: Link) -> hash.Hash:
  match l:
    case Link{
      lies, time, pack, hash, height, spent, since, work, prev, bad, kept
    }:
      hash

def Link.height(l: Link) -> U32:
  match l:
    case Link{
      lies, time, pack, hash, height, spent, since, work, prev, bad, kept
    }:
      word.U64.lo(height)

def Link.work(l: Link) -> word.U128:
  match l:
    case Link{
      lies, time, pack, hash, height, spent, since, work, prev, bad, kept
    }:
      work

def Link.prev(l: Link) -> U32:
  match l:
    case Link{
      lies, time, pack, hash, height, spent, since, work, prev, bad, kept
    }:
      prev

def Link.bad(l: Link) -> Bool:
  match l:
    case Link{
      lies, time, pack, hash, height, spent, since, work, prev, bad, kept
    }:
      bad

def Link.spent(l: Link) -> word.U64:
  match l:
    case Link{
      lies, time, pack, hash, height, spent, since, work, prev, bad, kept
    }:
      spent

def Link.since(l: Link) -> U32:
  match l:
    case Link{
      lies, time, pack, hash, height, spent, since, work, prev, bad, kept
    }:
      since

def Link.kept(l: Link) -> Maybe<&2, Kept>:
  match l:
    case Link{
      lies, time, pack, hash, height, spent, since, work, prev, bad, kept
    }:
      kept

def Block.mine(b: block.Block) -> hash.Hash:
  match b:
    case block.Block{prev, time, nonc, mine, txns}:
      mine

def Block.txns(b: block.Block) -> List<&2, tx.Tx>:
  match b:
    case block.Block{prev, time, nonc, mine, txns}:
      txns

def Near.none() -> Near:
  Near{NOWHERE(), Block.none(), Nil{}}

def Near.place(n: Near) -> U32:
  match n:
    case Near{place, block, why}:
      place

def Near.block(n: Near) -> block.Block:
  match n:
    case Near{place, block, why}:
      block

def Near.why(n: Near) -> List<&2, String>:
  match n:
    case Near{place, block, why}:
      why

def Link.spoil(l: Link, more: Bool) -> Link:
  match l:
    case Link{
      lies, time, pack, hash, height, spent, since, work, prev, bad, kept
    }:
      Link{
        lies, time, pack, hash, height, spent, since, work, prev,
        bad || more, kept
      }

def Link.hold(l: Link, since: U32) -> Link:
  match l:
    case Link{lies, time, pack, hash, height, spent, _, work, prev, bad, kept}:
      Link{
        lies, time, pack, hash, height, spent, since, work, prev, bad, kept
      }

def Link.keep(l: Link, kept: Maybe<&2, Kept>) -> Link:
  match l:
    case Link{lies, time, pack, hash, height, spent, since, work, prev, bad, _}:
      Link{lies, time, pack, hash, height, spent, since, work, prev, bad, kept}

# Chain
# -----

def Chain.tip(c: Chain) -> U32:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, origin, near,
      map, end
    }:
      best

def Chain.line(c: Chain, h: U32) -> U32:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, origin, near,
      map, end
    }:
      word.Tab.get(U32, NOWHERE(), line, h)

def Chain.state(c: Chain) -> state.Tree:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, origin, near,
      map, end
    }:
      root

def Chain.book(c: Chain) -> vm.Vm:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, origin, near,
      map, end
    }:
      book

def Chain.built(c: Chain, book: vm.Vm, root: state.Tree) -> Chain:
  match c:
    case Chain{
      links, size, index, line, best, at, _, _, _, origin, near, map, end
    }:
      Chain{
        links, size, index, line, best, at, True{}, root, book, origin, near,
        map, end
      }

def Hash.zero(h: hash.Hash) -> Bool:
  hash.Hash.same(h, hash.Hash.zero())

def Chain.near(c: Chain, h: U32) -> Near:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, origin, near,
      map, end
    }:
      word.Tab.get(Near, Near.none(), near, (h % KEEP() : U32))

def Chain.bytes(c: Chain, lies: word.U64) -> bytes.Bytes:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, origin, near,
      map, end
    }:
      word.Tab.get(bytes.Bytes, bytes.BNil{}, map, word.U64.lo(lies))

def Chain.link(c: Chain, place: U32) -> Link:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, origin, near,
      map, end
    }:
      word.Tab.get(Link, Link.none(), links, place)

def Index.find(
  turns: Nat,
  +slots: word.Tab<U32>,
  +many: U32,
  +links: word.Tab<Link>,
  +hash: hash.Hash,
  +i: U32
) -> U32:
  match turns:
    case 0n:
      NOWHERE()
    case 1n+turns:
      +slot = word.Tab.get(U32, 0, slots, (i % many : U32))
      +place = (slot - 1 : U32)
      l = word.Tab.get(Link, Link.none(), links, place)
      word.Bool.if(
        U32,
        U32.is_eq(slot, 0),
        u => NOWHERE(),
        u => word.Bool.if(
          U32,
          hash.Hash.same(Link.hash(l), hash),
          u => place,
          u => Index.find(turns, slots, many, links, hash, (i + 1 : U32))
        )
      )

def Index.start(hash: hash.Hash, many: U32) -> U32:
  numb = hash.Hash.numb(hash, 0n)
  word.U64.lo(word.U64.mod(numb, word.U64.from_u32(many)))

def Index.look(index: Index, links: word.Tab<Link>, +hash: hash.Hash) ->
  U32:
  match index:
    case Index{slots, +many, room}:
      i = Index.start(hash, many)
      Index.find(U32.to_nat(many), slots, many, links, hash, i)

def Chain.find(c: Chain, hash: hash.Hash) -> U32:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, origin, near,
      map, end
    }:
      Index.look(index, links, hash)

def Index.put(
  turns: Nat, slots: word.Tab<U32>, +many: U32, +i: U32, +place: U32
) -> word.Tab<U32>:
  match turns:
    case 0n:
      slots
    case 1n+turns:
      +at = (i % many : U32)
      +slots = slots
      word.Bool.if(
        word.Tab<U32>,
        U32.is_eq(word.Tab.get(U32, 0, slots, at), 0),
        u => word.Tab.set(U32, slots, at, (place + 1 : U32)),
        u => Index.put(turns, slots, many, (i + 1 : U32), place)
      )

def Index.fill(
  k: Nat,
  slots: word.Tab<U32>,
  +many: U32,
  +links: word.Tab<Link>,
  +place: U32
) -> word.Tab<U32>:
  match k:
    case 0n:
      slots
    case 1n+k:
      l = word.Tab.get(Link, Link.none(), links, place)
      i = Index.start(Link.hash(l), many)
      slots = Index.put(U32.to_nat(many), slots, many, i, place)
      Index.fill(k, slots, many, links, (place + 1 : U32))

# The index after one more link, the `size`-th: it stays half empty.
def Index.grow(index: Index, +links: word.Tab<Link>, +size: U32) -> Index:
  match index:
    case Index{+slots, +many, +room}:
      twice = Bool.pick(U32, U32.is_eq(room, 0), 1024, (room * 2 : U32))
      +room = Bool.pick(U32, U32.is_eq((size - 1 : U32), room), twice, room)
      +more = (room * 4 : U32)
      word.Bool.if(
        Index,
        U32.is_gt((size * 2 : U32), many),
        u => Index{
          Index.fill(U32.to_nat(size), word.Tip{}, more, links, 0),
          more,
          room
        },
        u => Index{
          Index.fill(1n, slots, many, links, (size - 1 : U32)),
          many,
          room
        }
      )

def Chain.block(+c: Chain, place: U32) -> block.Block:
  data = Chain.bytes(c, Link.lies(Chain.link(c, place)))
  Maybe.default(&2, block.Block, wire.Block.read(data), Block.none())

# What each Tx's signature opened to, 32 bytes a Tx, after the block in the
# file. (The C writes them where it opens them, in chain_add; here who writes
# the file asks for them.)
def Chain.keys(+c: Chain, place: U32) -> bytes.Bytes:
  +lies = Link.lies(Chain.link(c, place))
  size = Nat.add(8n, bytes.Bytes.size(Chain.bytes(c, lies)))
  Chain.bytes(c, word.U64.add(lies, word.U64.from_nat(size)))

def Head.at(head: bytes.Bytes, from: Nat) -> hash.Hash:
  r = {bytes.Left{bytes.Bytes.drop(from, head)} : bytes.Reader}
  Pair.fst(hash.Hash, bytes.Reader, hash.Reader.hash()(r))

def Keys.at(keys: bytes.Bytes, i: Nat) -> hash.Hash:
  Head.at(keys, Nat.mul(i, 32n))

def Chain.key(c: Chain, place: U32, i: Nat) -> hash.Hash:
  Keys.at(Chain.keys(c, place), i)

def Chain.push(c: Chain, l: Link) -> Chain & U32:
  match c:
    case Chain{
      links, +size, index, line, best, at, ahead, root, book, origin, near,
      map, end
    }:
      +links = word.Tab.set(Link, links, size, l)
      +next = (size + 1 : U32)
      index = Index.grow(index, links, next)
      (
        Chain{
          links, next, index, line, best, at, ahead, root, book, origin, near,
          map, end
        },
        size
      )

def Kept.root(k: Maybe<&2, Kept>) -> state.Tree:
  match k:
    case None{}:
      state.Void{}
    case Some{Kept{root, book}}:
      root

def Chain.root(+c: Chain) -> state.Tree:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, origin, near,
      map, end
    }:
      Kept.root(Link.kept(Chain.link(c, best)))

def Chain.leads(+c: Chain, +place: U32) -> Bool:
  match c:
    case Chain{
      links, size, index, line, best, +at, ahead, root, book, origin, near,
      map, end
    }:
      +height = Link.height(Chain.link(c, place))
      top = Link.height(Chain.link(c, at))
      inside = U32.is_ne(at, NOWHERE()) && U32.is_le(height, top)
      on = U32.is_eq(word.Tab.get(U32, NOWHERE(), line, height), place)
      inside && on

def Chain.back.go(
  k: Nat, links: word.Tab<Link>, +line: word.Tab<U32>, +h: U32
) -> word.Tab<Link>:
  match k:
    case 0n:
      links
    case 1n+k:
      +place = word.Tab.get(U32, NOWHERE(), line, h)
      +links = links
      l = Link.keep(word.Tab.get(Link, Link.none(), links, place), None{})
      links = word.Tab.set(Link, links, place, l)
      Chain.back.go(k, links, line, (h + 1 : U32))

def Chain.count(+c: Chain, +place: U32) -> U32:
  top = (Link.height(Chain.link(c, place)) + 1 : U32)
  Bool.pick(U32, U32.is_eq(place, NOWHERE()), 0, top)

def Chain.back.end(c: Chain, links: word.Tab<Link>, +to: U32, kept: Kept) ->
  Chain:
  match c:
    case Chain{
      _, size, index, line, best, at, ahead, _, _, origin, near, map, end
    }:
      Kept{root, book} = kept
      Chain{
        links, size, index, line, best, to, False{}, root, book, origin, near,
        map, end
      }

def Chain.back.kept(k: Maybe<&2, Kept>, origin: vm.Vm) -> Kept:
  match k:
    case None{}:
      Kept{state.Void{}, origin}
    case Some{k}:
      k

# The block `to` keeps its state (NOWHERE: before the first block); the blocks
# after it keep none.
def Chain.back(+c: Chain, +to: U32) -> Chain:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, origin, near,
      map, end
    }:
      +from = Chain.count(c, to)
      upto = Chain.count(c, at)
      k = U32.to_nat((upto - from : U32))
      kept = Chain.back.kept(Link.kept(Chain.link(c, to)), origin)
      links = Chain.back.go(k, links, line, from)
      Chain.back.end(c, links, to, kept)

def Txns.apply.go(
  d: After,
  +fees: word.U64,
  +work: word.U64,
  r: Result<&2, &2, String, exec.Land>
) -> Maybe<&2, After>:
  match d r:
    case d Fail{why}:
      None{}
    case After{_, _, sum, spent, whys} Done{exec.Land{book, root, why, left}}:
      sum = word.U64.add(sum, fees)
      used = word.U64.sub(work, word.U64.from_nat(left))
      Some{After{book, root, sum, word.U64.add(spent, used), why <> whys}}

def Tx.sign(t: tx.Tx) -> sign.Sign:
  match t:
    case tx.Tx{from, next, fees, work, size, salt, body, sign, name}:
      sign

def Txns.keys(txns: List<&2, tx.Tx>, +net: tx.Net, keys: bytes.Bytes) ->
  bytes.Bytes:
  match txns:
    case Nil{}:
      keys
    case +t <> txns:
      key = sign.Sign.open(Tx.sign(t), tx.Tx.digest(net, t))
      Txns.keys(txns, net, hash.Bytes.push_hash(keys, key))

def Txns.apply(
  txns: List<&2, tx.Tx>,
  +c: Chain,
  +place: U32,
  +i: Nat,
  +net: tx.Net,
  +high: word.U64,
  d: After
) -> Maybe<&2, After>:
  match txns d:
    case Nil{} d:
      Some{d}
    case +t <> txns After{+book, +root, sum, spent, whys}:
      kept = Chain.key(c, place, i)
      land = exec.Tx.apply(net, book, root, t, kept, high)
      d = {After{book, root, sum, spent, whys} : After}
      do Maybe<&2, After>:
        d : After <- Txns.apply.go(d, tx.Tx.fees(t), tx.Tx.work(t), land)
        Txns.apply(txns, c, place, 1n+i, net, high, d)

def Entry.gain(e: Maybe<&2, state.Entry>, addr: hash.Hash, more: word.U64) ->
  state.Entry:
  match e:
    case None{}:
      state.User{addr, more}
    case Some{state.User{key, coin}}:
      state.User{key, word.U64.add(coin, more)}
    case Some{state.Cont{coin, main, stat}}:
      state.Cont{word.U64.add(coin, more), main, stat}
    case Some{state.Busy{}}:
      state.Busy{}

def Link.high(l: Link) -> word.U64:
  match l:
    case Link{
      lies, time, pack, hash, height, spent, since, work, prev, bad, kept
    }:
      height

def Link.done(l: Link, kept: Kept, spent: word.U64) -> Link:
  match l:
    case Link{lies, time, pack, hash, height, _, since, work, prev, bad, _}:
      Link{
        lies, time, pack, hash, height, spent, since, work, prev, bad,
        Some{kept}
      }

# The block `span` (KEEP * 2^j) under a new one keeps its state if 2 * 2^j
# divides its height and j is under 8.
def Chain.thin.stay(+old: U32, +span: U32) -> Bool:
  +gap = (span / 128 : U32)
  U32.is_lt(span, 65536) && U32.is_eq((old % gap : U32), 0)

# For each j, the block KEEP * 2^j under the new height keeps its state only if
# it still may (Chain.thin.stay).
def Chain.thin(
  left: Nat,
  more: Bool,
  links: word.Tab<Link>,
  +line: word.Tab<U32>,
  +h: U32,
  +span: U32
) -> word.Tab<Link>:
  match left more:
    case 0n more:
      links
    case 1n+left False{}:
      links
    case 1n+left True{}:
      +old = (h - span : U32)
      drop = U32.to_nat(Bool.to_u32(Bool.not(Chain.thin.stay(old, span))))
      links = Chain.back.go(drop, links, line, old)
      +next = (span * 2 : U32)
      Chain.thin(left, U32.is_ge(h, next), links, line, h, next)

# States are held no more from `old` up while the blocks after one spent more
# work than HOLD cells kept anew cost, but at heights that 2^15 divides. The
# walk ends where the next one starts: no block is walked twice. Its turns
# are the heights from `old` to the block's own and one, 65,537 at most: a
# turn walks one height, and at the block's own no work was spent since.
def Chain.hold(
  turns: Nat,
  links: word.Tab<Link>,
  +line: word.Tab<U32>,
  +spent: word.U64,
  +top: U32,
  +old: U32
) -> word.Tab<Link>:
  match turns:
    case 0n:
      links
    case 1n+turns:
      +links = links
      +place = word.Tab.get(U32, NOWHERE(), line, old)
      +l = word.Tab.get(Link, Link.none(), links, place)
      most = word.U64.mul(HOLD(), word.U64.from_nat(nanobend.KEEP_WORK()))
      over = word.U64.is_lt(most, word.U64.sub(spent, Link.spent(l)))
      goes = U32.is_ne((old % 32768 : U32), 0)
      lost = word.Tab.set(Link, links, place, Link.keep(l, None{}))
      word.Bool.if(
        word.Tab<Link>,
        over,
        u => Chain.hold(
          turns,
          Bool.pick(word.Tab<Link>, goes, lost, links),
          line,
          spent,
          top,
          (old + 1 : U32)
        ),
        u => word.Tab.set(
          Link,
          links,
          top,
          Link.hold(word.Tab.get(Link, Link.none(), links, top), old)
        )
      )

def Chain.apply.put(
  c: Chain, +place: U32, +h: U32, +l: Link, k: Kept, n: Near
) -> Chain:
  match c:
    case Chain{
      links, size, index, line, best, _, _, _, _, origin, near, map, end
    }:
      Kept{root, book} = k
      links = word.Tab.set(Link, links, place, l)
      +line = word.Tab.set(U32, line, h, place)
      links = Chain.thin(9n, U32.is_ge(h, KEEP()), links, line, h, KEEP())
      +old = Link.since(l)
      +left = (h - old : U32)
      most = Bool.pick(U32, U32.is_lt(left, 65536), left, 65536)
      turns = Nat.add(1n, U32.to_nat(most))
      links = Chain.hold(turns, links, line, Link.spent(l), place, old)
      near = word.Tab.set(Near, near, (h % KEEP() : U32), n)
      Chain{
        links, size, index, line, best, place, False{}, root, book, origin,
        near, map, end
      }

def Miner.credit(+root: state.Tree, +mine: hash.Hash, high: word.U64, fees: word.U64) -> state.Tree:
  more = word.U64.add(block.Block.reward(high), fees)
  to = Entry.gain(state.State.get(root, mine), mine, more)
  state.State.set(root, mine, to)

# A mismatch returns the parent chain before any state or Book is installed.
def Chain.check.post(
  enabled: Bool, +c: Chain, l: Link, root: state.Tree, book: vm.Vm,
  accepted: Chain -> (Chain & Bool)
) -> Chain & Bool:
  ok = word.Bool.if(Bool, enabled,
    u => post.State.matches(wire.Block.claim(Chain.bytes(c, Link.lies(l))), root, book),
    u => True{})
  word.Bool.if(Chain & Bool, ok, u => accepted(c), u => (c, False{}))

# The block at `place` applied: the reward and the fees go to `mine`, and
# its link keeps the state and the Book.
def Chain.apply.end(
  c: Chain, +place: U32, +l: Link, +b: block.Block, d: After
) -> Chain & Bool:
  match d:
    case After{+book, root, fees, spent, whys}:
      +mine = Block.mine(b)
      +high = Link.high(l)
      +root = state.Tree.kept(Miner.credit(root, mine, high, fees))
      +k = {Kept{root, book} : Kept}
      many = Nat.add(1n, List.length(&2, tx.Tx, Block.txns(b)))
      each = word.U64.mul(
        word.U64.from_nat(520n), word.U64.from_nat(nanobend.KEEP_WORK())
      )
      path = word.U64.mul(word.U64.from_nat(many), each)
      +l = Link.done(l, k, word.U64.add(spent, path))
      n = {Near{place, b, List.reverse(&2, String, whys)} : Near}
      Chain.check.post(
        profile.POST_STATE_V1(), c, l, root, book,
        c => (Chain.apply.put(c, place, word.U64.lo(high), l, k, n), True{})
      )

def Chain.apply.near(c: Chain, h: U32, n: Near) -> Chain:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, origin, near,
      map, end
    }:
      near = word.Tab.set(Near, near, (h % KEEP() : U32), n)
      Chain{
        links, size, index, line, best, at, ahead, root, book, origin, near,
        map, end
      }

def Chain.apply.go(
  +c: Chain, +place: U32, +l: Link, +b: block.Block, d: Maybe<&2, After>
) -> Chain & Bool:
  match d:
    case None{}:
      n = {Near{place, b, Nil{}} : Near}
      (Chain.apply.near(c, Link.height(l), n), False{})
    case Some{d}:
      Chain.apply.end(c, place, l, b, d)

# Each Tx in order, with the key that the file keeps for it, then the reward and
# the fees to `mine`. False, the state as it was, if a Tx is not valid.
def Chain.apply(net: tx.Net, +c: Chain, +place: U32) -> Chain & Bool:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, origin, near,
      map, end
    }:
      +l = Chain.link(c, place)
      +b = Chain.block(c, place)
      +parent = Chain.link(c, Link.prev(l))
      +l = Link.hold(l, Link.since(parent))
      spent = Link.spent(parent)
      d = {After{book, root, word.U64.zero(), spent, Nil{}} : After}
      d = Txns.apply(Block.txns(b), c, place, 0n, net, Link.high(l), d)
      Chain.apply.go(c, place, l, b, d)

def Chain.bad.go(k: Nat, links: word.Tab<Link>, +i: U32) ->
  word.Tab<Link>:
  match k:
    case 0n:
      links
    case 1n+k:
      +links = links
      +l = word.Tab.get(Link, Link.none(), links, i)
      +prev = Link.prev(l)
      p = word.Tab.get(Link, Link.none(), links, prev)
      more = U32.is_ne(prev, NOWHERE()) && Link.bad(p)
      links = word.Tab.set(Link, links, i, Link.spoil(l, more))
      Chain.bad.go(k, links, (i + 1 : U32))

# A block comes after its parent in the tree, so one pass marks all that follow.
def Chain.bad(+c: Chain, +place: U32) -> Chain:
  match c:
    case Chain{
      links, +size, index, line, best, at, ahead, root, book, origin, near,
      map, end
    }:
      l = Link.spoil(Chain.link(c, place), True{})
      links = word.Tab.set(Link, links, place, l)
      k = U32.to_nat((size - place - 1 : U32))
      links = Chain.bad.go(k, links, (place + 1 : U32))
      Chain{
        links, size, index, line, best, at, ahead, root, book, origin, near,
        map, end
      }

def Chain.path(turns: Nat, +c: Chain, +to: U32, +path: List<&2, U32>) ->
  List<&2, U32>:
  match turns:
    case 0n:
      to <> path
    case 1n+turns:
      +l = Chain.link(c, to)
      kept = Maybe.is_some(&2, Kept, Link.kept(l))
      word.Bool.if(
        List<&2, U32>,
        U32.is_eq(to, NOWHERE()) || kept,
        u => to <> path,
        u => Chain.path(turns, c, Link.prev(l), to <> path)
      )

def Chain.walk.go(
  p: Chain & Bool, +place: U32, rest: Chain -> Chain & Bool
) -> Chain & Bool:
  match p:
    case (c, True{}):
      rest(c)
    case (c, False{}):
      (Chain.bad(c, place), False{})

def Chain.walk(path: List<&2, U32>, +net: tx.Net, c: Chain) -> Chain & Bool:
  match path:
    case Nil{}:
      (c, True{})
    case +place <> path:
      Chain.walk.go(
        Chain.apply(net, c, place), place, c => Chain.walk(path, net, c)
      )

def Chain.at(c: Chain) -> U32:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, origin, near,
      map, end
    }:
      at

def Chain.ahead(c: Chain) -> Bool:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, origin, near,
      map, end
    }:
      ahead

def Chain.stand.go(net: tx.Net, +c: Chain, path: List<&2, U32>) ->
  Chain & Bool:
  match path:
    case +to <> path:
      moved = U32.is_ne(to, Chain.at(c)) || Chain.ahead(c)
      c = word.Bool.if(Chain, moved, u => Chain.back(c, to), u => c)
      Chain.walk(path, net, c)
    case Nil{}:
      (c, True{})

def Chain.size(c: Chain) -> U32:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, origin, near,
      map, end
    }:
      size

# Back to the last kept block of the line, then forward. False if a block on the
# way is not valid: it is marked, and the state stands before it.
def Chain.stand(net: tx.Net, +c: Chain, to: U32) -> Chain & Bool:
  turns = U32.to_nat(Chain.size(c))
  Chain.stand.go(net, c, Chain.path(turns, c, to, Nil{}))

# What the best block is worth: 0 if there is none, less than any block.
def Chain.work(+c: Chain) -> word.U128:
  Link.work(Chain.link(c, Chain.tip(c)))

# The block of most work not known not valid; of two that tie, the first.
def Chain.most(k: Nat, +links: word.Tab<Link>, +i: U32, +best: U32) ->
  U32:
  match k:
    case 0n:
      best
    case 1n+k:
      +l = word.Tab.get(Link, Link.none(), links, i)
      top = Link.work(word.Tab.get(Link, Link.none(), links, best))
      more = U32.is_eq(best, NOWHERE()) || word.U128.is_lt(top, Link.work(l))
      pick = Bool.not(Link.bad(l)) && more
      Chain.most(k, links, (i + 1 : U32), Bool.pick(U32, pick, i, best))

def Chain.best(c: Chain, best: U32) -> Chain:
  match c:
    case Chain{
      links, size, index, line, _, at, ahead, root, book, origin, near, map,
      end
    }:
      Chain{
        links, size, index, line, best, at, ahead, root, book, origin, near,
        map, end
      }

def Chain.lead.go(p: Chain & Bool, rest: Chain -> Chain) -> Chain:
  match p:
    case (c, True{}):
      c
    case (c, False{}):
      rest(c)

def Chain.links(c: Chain) -> word.Tab<Link>:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, origin, near,
      map, end
    }:
      links

# A best block found not valid is marked, and the next is tried.
def Chain.lead(turns: Nat, +net: tx.Net, +c: Chain) -> Chain:
  match turns:
    case 0n:
      c
    case 1n+turns:
      k = U32.to_nat(Chain.size(c))
      +best = Chain.most(k, Chain.links(c), 0, NOWHERE())
      Chain.lead.go(
        Chain.stand(net, Chain.best(c, best), best),
        c => Chain.lead(turns, net, c)
      )

# Void if its time is before its parent's or its hash does not meet its
# difficulty; Soon if its time is over LEAD seconds ahead of the clock; else
# Took.
def Head.fits(
  +d: block.Diff, +head: bytes.Bytes, +after: word.U64, now: word.U64
) -> Took:
  +time = block.Head.time(head)
  late = word.U64.is_lt(time, after)
  meets = block.Diff.meets(d, block.Head.hash(head))
  most = word.U64.add(now, LEAD())
  soon = Bool.pick(Took, word.U64.is_lt(most, time), Soon{}, Took{})
  Bool.pick(Took, late || Bool.not(meets), Void{}, soon)

# A block of the file passed the clock when it was written: read back, one ahead
# of the clock is taken.
def Took.read(took: Took, file: Bool) -> Took:
  match took file:
    case Soon{} False{}:
      Took{}
    case took file:
      took

def Chain.add.lead(turns: Nat, +net: tx.Net, p: Chain & Bool) -> Chain:
  match p:
    case (c, True{}):
      c
    case (c, False{}):
      Chain.lead(turns, net, c)

def Chain.lay(c: Chain, +data: bytes.Bytes, keys: bytes.Bytes) -> Chain:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, origin, near,
      map, end
    }:
      +end = end
      past = word.U64.from_nat(Nat.add(8n, bytes.Bytes.size(data)))
      map = word.Tab.set(bytes.Bytes, map, word.U64.lo(end), data)
      there = word.U64.lo(word.U64.add(end, past))
      map = word.Tab.set(bytes.Bytes, map, there, keys)
      Chain{
        links, size, index, line, best, at, ahead, root, book, origin, near,
        map, end
      }

def Chain.past(c: Chain, size: Nat) -> Chain:
  match c:
    case Chain{
      links, size_, index, line, best, at, ahead, root, book, origin, near,
      map, end
    }:
      end = word.U64.add(end, word.U64.from_nat(Nat.add(8n, size)))
      Chain{
        links, size_, index, line, best, at, ahead, root, book, origin, near,
        map, end
      }

# A block taken goes to the file's end, before its Txs' keys: each signature is
# opened here, once.
def Chain.add.file(
  p: Chain & U32, net: tx.Net, +data: bytes.Bytes, b: block.Block, file: Bool
) -> Chain & U32:
  match p file:
    case (c, place) False{}:
      (c, place)
    case (c, place) True{}:
      +keys = Txns.keys(Block.txns(b), net, bytes.BNil{})
      size = Nat.add(bytes.Bytes.size(data), bytes.Bytes.size(keys))
      (Chain.past(Chain.lay(c, data, keys), size), place)

# The state stands after the best valid block only once the file is read: a
# start just names it.
def Chain.add.best(
  +net: tx.Net, +c: Chain, +place: U32, lead: Bool, file: Bool
) -> Chain:
  match lead file:
    case False{} _:
      c
    case True{} False{}:
      Chain.best(c, place)
    case True{} True{}:
      turns = Nat.add(1n, U32.to_nat(Chain.size(c)))
      p = Chain.stand(net, Chain.best(c, place), place)
      Chain.add.lead(turns, net, p)

def Chain.add.push(net: tx.Net, p: Chain & U32, lead: Bool, file: Bool) ->
  Chain:
  match p:
    case (c, place):
      Chain.add.best(net, c, place, lead, file)

# A Took head is taken if it is wanted or would be the best; the state stands
# after it if it is the best of the valid.
def Chain.add.end(
  +net: tx.Net,
  +c: Chain,
  l: Link,
  took: Took,
  take: Bool,
  lead: Bool,
  data: bytes.Bytes,
  b: block.Block,
  +file: Bool
) -> Chain & Took:
  match took:
    case Took{}:
      word.Bool.if(
        Chain & Took,
        take,
        u => (
          Chain.add.push(
            net,
            Chain.add.file(Chain.push(c, l), net, data, b, file),
            lead,
            file
          ),
          Took{}
        ),
        u => (c, Pass{})
      )
    case took:
      (c, took)

def Chain.add.more(c: Chain, work: word.U128) -> Bool:
  word.U128.is_lt(Chain.work(c), work)

def Chain.end(c: Chain) -> word.U64:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, origin, near,
      map, end
    }:
      end

def Chain.add.go(
  +net: tx.Net,
  +c: Chain,
  +data: bytes.Bytes,
  b: block.Block,
  want: Bool,
  now: word.U64,
  +file: Bool
) -> Chain & Took:
  match net:
    case tx.Net{start, level}:
      +head = wire.Block.head(data)
      +prev = Head.at(head, 0n)
      +hash = block.Head.hash(head)
      +free = Hash.zero(prev)
      +p = Bool.pick(U32, free, NOWHERE(), Chain.find(c, prev))
      +first = U32.is_eq(p, NOWHERE())
      +parent = Chain.link(c, p)
      one = word.U64.from_u32(1)
      next = word.U64.add(Link.high(parent), one)
      +height = Bool.pick(word.U64, first, word.U64.zero(), next)
      +after = Bool.pick(word.U64, first, start, Link.time(parent))
      +d = block.Diff.at(net, height, after)
      have = U32.is_ne(Chain.find(c, hash), NOWHERE())
      lone = first && Bool.not(free)
      took = Took.read(Head.fits(d, head, after, now), file)
      took = Bool.pick(Took, lone, Lone{}, took)
      took = Bool.pick(Took, have, Have{}, took)
      +work = word.U128.add(Link.work(parent), block.Diff.work(d))
      +bad = Link.bad(parent)
      +more = Chain.add.more(c, work)
      pack = Head.at(head, 80n)
      time = block.Head.time(head)
      zero = word.U64.zero()
      l = {
        Link{
          Chain.end(c), time, pack, hash, height, zero, 0, work, p, bad,
          None{}
        } : Link
      }
      lead = Bool.not(bad) && more
      Chain.add.end(net, c, l, took, want || more, lead, data, b, file)

def Chain.add.read(
  net: tx.Net,
  c: Chain,
  data: bytes.Bytes,
  want: Bool,
  now: word.U64,
  file: Bool,
  b: Maybe<&2, block.Block>,
  whole: Bool
) -> Chain & Took:
  match b whole:
    case Some{b} True{}:
      Chain.add.go(net, c, data, b, want, now, file)
    case _ _:
      (c, Void{})

def Chain.take(
  net: tx.Net,
  c: Chain,
  +data: bytes.Bytes,
  want: Bool,
  now: word.U64,
  file: Bool
) -> Chain & Took:
  most = Nat.add(wire.Block.minimum(), block.BLOCK_ROOM())
  whole = bytes.Bytes.has(wire.Block.minimum(), data)
  short = Bool.not(bytes.Bytes.has(1n+most, data))
  read = wire.Block.read(data)
  Chain.add.read(net, c, data, want, now, file, read, whole && short)

# No block (Void) unless its Txs read as Txs, in no more bytes than an applied
# block's. Taken if its parent is in the tree, its head fits, and it would be
# the best block or is wanted (a block of the file, or of a line that a peer
# proved). A block taken lies at the file's end, before its Txs' keys: who
# called writes both there.
def Chain.add(
  net: tx.Net, c: Chain, data: bytes.Bytes, want: Bool, now: word.U64
) -> Chain & Took:
  Chain.take(net, c, data, want, now, True{})

def Chain.init(+book: vm.Vm) -> Chain:
  index = {Index{word.Tip{}, 0, 0} : Index}
  Chain{
    word.Tip{},
    0,
    index,
    word.Tip{},
    NOWHERE(),
    NOWHERE(),
    False{},
    state.Void{},
    book,
    book,
    word.Tip{},
    word.Tip{},
    word.U64.zero()
  }

# 32 bytes of keys for each Tx that the block says it holds.
def Block.keys(data: bytes.Bytes) -> word.U64:
  many = bytes.Bytes.vec(8n, bytes.Bytes.drop(wire.Count.offset(), data))
  word.U64.shln(word.U64.from_bytes(many), 5n)

# Reads one length-prefixed block from an in-memory fixture.
def Chain.load.size(p: word.U64 & bytes.Reader) -> bytes.Bytes & bytes.Reader:
  match p:
    case (size, r):
      bytes.Reader.take_many(r, size)

# The state stands once, after the best block of the valid: a best found not
# valid is marked with all that follow it, and the next is tried.
def Chain.load.lead(net: tx.Net, r: Chain & Nat) -> Chain & Nat:
  match r:
    case (+c, whole):
      turns = Nat.add(1n, U32.to_nat(Chain.size(c)))
      (Chain.lead(turns, net, c), whole)
