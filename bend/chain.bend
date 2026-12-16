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
# after its length; the walked line's blocks, one record a height, in another
# (the driver's: kindelia.bend's Line). The tree holds only the blocks within
# KEEP of the best (the floor, Chain.floor); a start stands on its head and
# the line's last records (kindelia.bend). A block of the tree is its head's
# numbers and where it lies in the file: its Txs are read there when it is
# applied or asked for.
#
# Here a Chain is a value, and the network's two numbers and the clock
# come to it as arguments. The links, the line and the blocks near are
# tables by number (word's Tab), and the index by hash is the C's: slots
# that hold a place and one, tried in a row from the hash's first number.
# A block of the tree keeps the state and the Book after it as they are
# (Kept), with no mark. No block's bytes are held: a block lies in the
# file at the place of its length (`lies`), where who needs it reads it,
# as the C reads its map; `end` is the file's length. Chain.add is given
# the bytes of the block it takes and names the best, applying none;
# who reads the file walks to the best block: Chain.plan names the
# blocks, each runs once (Run.start, then Run.go with each cell it waits
# for) and is laid (Chain.lay). The real file is not here: Chain.add
# says Took, and who called it writes the block at the file's end; who reads the file at a start
# (kindelia.bend) gives its records one at a time, so the C's `full`
# (the file's length at start) is no field. A height is under 2^32, and
# so is the file's length. Each loop takes the most turns it may make.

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
import ./disk.bend as disk

# Types
# -----

type Kept is Data:
  Kept{root: state.Tree, kept: word.U64, text: Nat, fill: Nat, out: List<&2, disk.Out>}

# A block of the tree: it keeps the hash of its Txs (its head is said without
# hashing them again), the work that its line spent up to it and the height from
# which that work still holds the line's states, and whether it or one before it
# is not valid.
type Link is Data:
  Link{
    lies: word.U64,
    size: U32,
    time: word.U64,
    pack: hash.Hash,
    hash: hash.Hash,
    height: word.U64,
    spent: word.U64,
    since: U32,
    work: word.U128,
    prev: U32,
    bad: Bool
  }

type Near is Data:
  Near{place: U32, block: block.Block, why: List<&2, String>}

type Index is Data:
  Index{slots: word.Tab<U32>, many: U32, room: U32}

# The tree, its index by hash, the line the state stands on, the best block, the
# block the state stands after and whether Txs were applied past it (a block
# being built), the last block applied at each height of KEEP, the file, and
# the cells that the blocks applied kept, which the loop writes to the state's
# files (out, the last first).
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
    near: word.Tab<Near>,
    end: word.U64,
    held: Held
  }

# The line's memory: each block of the walked line that keeps the state after
# it (by its place), the work that line spent up to each height (Chain.hold
# reads it as deep as 2^16 under the top), the lowest place of a link in
# memory and the lowest height the line holds (the floor's: Chain.floor), and
# the line's blocks under the floor that the driver read from the line's file,
# by height (`deep`: the locator's foot, Chain.foot, and what a question names).
type Held is Data:
  Held{
    kept: word.Tab<Maybe<&2, Kept>>,
    spent: word.Tab<word.U64>,
    low: U32,
    lowh: U32,
    deep: word.Tab<Link>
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
  Needs{s: exec.Stop}

# What applying blocks gave: they went (the state stands after them); one was
# not valid (marked); or a step met a part of the state that is not in memory
# (Waits, from a Tx or from the chain's own walks): then nothing is judged and
# the chain is as it came, and the caller reads that cell and steps again.
# A block's Took is Needs then.
type Applied is Data:
  Went{}
  Bad{}
  Waits{s: exec.Stop}

# A block's run, its Txs in order from the state it is applied on, then its
# reward's walk: Ran when done (what its Txs left, as Txns.apply folds it, the
# miner's path in memory; None if a Tx is not valid); else it waits for the
# cell `at`, of the Tx t's run (InTx: k goes on with it; the Txs after t; what
# those before t left; `cells`, the cells t's run was given so far) or of the
# reward's walk (InPaid). Run.go goes on with the cell read, and with each
# cell t's run was given already, by itself: a Tx's run asks for a cell once.
type Run is Data:
  Ran{d: Maybe<&2, After>}
  InTx{
    at: Nat,
    k: exec.Rest,
    net: tx.Net,
    high: word.U64,
    mine: hash.Hash,
    t: tx.Tx,
    txns: List<&2, tx.Tx>,
    d: After,
    cells: word.Tab<exec.Read>
  }
  InPaid{at: Nat, mine: hash.Hash, d: After}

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

# How deep the line's places and spent stay in memory: Chain.hold walks 2^16
# heights under a new block, and KEEP more.
def SPAN() -> U32:
  65792

# How far the floor passes the lowest height of the line's tables before they
# are made anew (so a cut does not copy them each time).
def REMAKE() -> U32:
  4096

# The cells that the blocks after a held state may keep anew, by the work their
# Txs spent and 520 a Tx and a block (the unpaid path of a fee or reward). The
# newest 127 blocks' states are held whatever, and those at heights that 2^15
# divides.
def HOLD() -> word.U64:
  word.U64{134217728, 0}

# The work that HOLD counts a cell: the old price of a cell kept anew. Which
# states a node holds is no consensus: a Tx's cell is written once, so the C
# holds the line's last 2^16 blocks' states for nothing (SPEC 13).
def HOLD_WORK() -> Nat:
  2304n

# The state that a block leaves, kept, with its Book and the file's end.
# A held state's Book: the genesis's, at its mark (no Book is held: a Tx
# reaches what it runs from the files, as the C's Step holds a mark).
def Kept.book(k: Kept) -> vm.Vm:
  match k:
    case Kept{root, kept, text, fill, out}:
      vm.Vm.start(kept, text, fill)

def Kept.tree(k: Kept) -> state.Tree:
  match k:
    case Kept{root, kept, text, fill, out}:
      root

# Link
# ----

def Block.none() -> block.Block:
  +z = word.U64.zero()
  block.Block{hash.Hash.zero(), z, z, hash.Hash.zero(), hash.Hash.zero(), Nil{}}

def U128.none() -> word.U128:
  word.U128{word.U64.zero(), word.U64.zero()}

def Link.none() -> Link:
  +h = hash.Hash.zero()
  +z = word.U64.zero()
  Link{z, 0, z, h, h, z, z, 0, U128.none(), NOWHERE(), False{}}

def Link.lies(l: Link) -> word.U64:
  match l:
    case Link{
      lies, size, time, pack, hash, height, spent, since, work, prev, bad
    }:
      lies

def Link.size(l: Link) -> U32:
  match l:
    case Link{
      lies, size, time, pack, hash, height, spent, since, work, prev, bad
    }:
      size

def Link.time(l: Link) -> word.U64:
  match l:
    case Link{
      lies, size, time, pack, hash, height, spent, since, work, prev, bad
    }:
      time

def Link.pack(l: Link) -> hash.Hash:
  match l:
    case Link{
      lies, size, time, pack, hash, height, spent, since, work, prev, bad
    }:
      pack

def Link.hash(l: Link) -> hash.Hash:
  match l:
    case Link{
      lies, size, time, pack, hash, height, spent, since, work, prev, bad
    }:
      hash

def Link.height(l: Link) -> U32:
  match l:
    case Link{
      lies, size, time, pack, hash, height, spent, since, work, prev, bad
    }:
      word.U64.lo(height)

def Link.work(l: Link) -> word.U128:
  match l:
    case Link{
      lies, size, time, pack, hash, height, spent, since, work, prev, bad
    }:
      work

def Link.prev(l: Link) -> U32:
  match l:
    case Link{
      lies, size, time, pack, hash, height, spent, since, work, prev, bad
    }:
      prev

def Link.bad(l: Link) -> Bool:
  match l:
    case Link{
      lies, size, time, pack, hash, height, spent, since, work, prev, bad
    }:
      bad

def Link.spent(l: Link) -> word.U64:
  match l:
    case Link{
      lies, size, time, pack, hash, height, spent, since, work, prev, bad
    }:
      spent

def Link.since(l: Link) -> U32:
  match l:
    case Link{
      lies, size, time, pack, hash, height, spent, since, work, prev, bad
    }:
      since

def Block.mine(b: block.Block) -> hash.Hash:
  match b:
    case block.Block{prev, time, nonc, mine, claim, txns}:
      mine

def Block.txns(b: block.Block) -> List<&2, tx.Tx>:
  match b:
    case block.Block{prev, time, nonc, mine, claim, txns}:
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
      lies, size, time, pack, hash, height, spent, since, work, prev, bad
    }:
      Link{
        lies, size, time, pack, hash, height, spent, since, work, prev,
        bad || more
      }

def Link.hold(l: Link, since: U32) -> Link:
  match l:
    case Link{
      lies, size, time, pack, hash, height, spent, _, work, prev, bad
    }:
      Link{
        lies, size, time, pack, hash, height, spent, since, work, prev, bad
      }

# Chain
# -----

def Held.init() -> Held:
  Held{word.Tip{}, word.Tip{}, 0, 0, word.Tip{}}

def Held.kept(h: Held, +place: U32) -> Maybe<&2, Kept>:
  match h:
    case Held{kept, spent, low, lowh, deep}:
      word.Tab.get(Maybe<&2, Kept>, None{}, kept, place)

def Held.keep(h: Held, +place: U32, k: Maybe<&2, Kept>) -> Held:
  match h:
    case Held{kept, spent, low, lowh, deep}:
      Held{word.Tab.set(Maybe<&2, Kept>, kept, place, k), spent, low, lowh, deep}

def Held.spent(h: Held, +height: U32) -> word.U64:
  match h:
    case Held{kept, spent, low, lowh, deep}:
      word.Tab.get(word.U64, word.U64.zero(), spent, height)

def Held.spend(h: Held, +height: U32, s: word.U64) -> Held:
  match h:
    case Held{kept, spent, low, lowh, deep}:
      Held{kept, word.Tab.set(word.U64, spent, height, s), low, lowh, deep}

def Held.low(h: Held) -> U32:
  match h:
    case Held{kept, spent, low, lowh, deep}:
      low

def Held.deep(h: Held) -> word.Tab<Link>:
  match h:
    case Held{kept, spent, low, lowh, deep}:
      deep

def Held.dig(h: Held, deep: word.Tab<Link>) -> Held:
  match h:
    case Held{kept, spent, low, lowh, _}:
      Held{kept, spent, low, lowh, deep}

def Chain.held(c: Chain) -> Held:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, near, end, held
    }:
      held

def Chain.tip(c: Chain) -> U32:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, near,
      end, held
    }:
      best

def Chain.line(c: Chain, h: U32) -> U32:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, near,
      end, held
    }:
      word.Tab.get(U32, NOWHERE(), line, h)

def Chain.state(c: Chain) -> state.Tree:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, near,
      end, held
    }:
      root

def Chain.book(c: Chain) -> vm.Vm:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, near,
      end, held
    }:
      book

def Chain.built(c: Chain, book: vm.Vm, root: state.Tree) -> Chain:
  match c:
    case Chain{
      links, size, index, line, best, at, _, _, _, near, end, held
    }:
      Chain{
        links, size, index, line, best, at, True{}, root, book, near,
        end, held
      }

def Hash.zero(h: hash.Hash) -> Bool:
  hash.Hash.same(h, hash.Hash.zero())

def Chain.near(c: Chain, h: U32) -> Near:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, near,
      end, held
    }:
      word.Tab.get(Near, Near.none(), near, (h % KEEP() : U32))

def Chain.link(c: Chain, place: U32) -> Link:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, near,
      end, held
    }:
      word.Tab.get(Link, Link.none(), links, place)

# The block at the height h on the best's line: from `place` (on that line, at
# h or above) back by the parents until a block of the walked line (Chain.line:
# below it the two lines are one), or the block at h. A block named best is
# walked after (Chain.add.best), so above the walked line only the parents know
# the best's line.
def Chain.best.line.go(fuel: Nat, +c: Chain, +place: U32, +h: U32) -> U32:
  match fuel:
    case 0n:
      NOWHERE()
    case 1n+fuel:
      +l = Chain.link(c, place)
      +high = Link.height(l)
      walked = U32.is_eq(Chain.line(c, high), place)
      word.Bool.if(
        U32,
        walked,
        u => Chain.line(c, h),
        u => word.Bool.if(
          U32,
          U32.is_gt(high, h),
          v => Chain.best.line.go(fuel, c, Link.prev(l), h),
          v => Bool.pick(U32, U32.is_eq(high, h), place, NOWHERE())
        )
      )

def Chain.best.line(+c: Chain, +h: U32) -> U32:
  +best = Chain.tip(c)
  +high = Link.height(Chain.link(c, best))
  steps = Bool.pick(Nat, U32.is_lt(high, h), 0n, 1n+U32.to_nat((high - h : U32)))
  Chain.best.line.go(steps, c, best, h)

# The best line's block at the height h: in memory, or under the floor as the
# driver read it from the line's file (Held's deep); none if neither holds it.
def Chain.on(+c: Chain, +h: U32) -> Link:
  +l = Chain.link(c, Chain.best.line(c, h))
  word.Bool.if(
    Link,
    Hash.zero(Link.hash(l)),
    u => word.Tab.get(Link, Link.none(), Held.deep(Chain.held(c)), h),
    u => l
  )

def Chain.foot.go(k: Nat, +f: U32, +step: U32) -> List<&2, U32>:
  match k:
    case 0n:
      Nil{}
    case 1n+k:
      word.Bool.if(
        List<&2, U32>,
        U32.is_lt(step, f),
        u => (f - step : U32) <> Chain.foot.go(k, f, (step * 2 : U32)),
        u => [0]
      )

# The locator's foot: under the lowest block in memory (its height f), the
# heights f - 1, f - 2, f - 4, ... while above 0, then 0, the highest first.
# It moves only when the floor does, so the driver reads those blocks from the
# line's file at each cut; a fork under the floor is found within twice its
# depth under it.
def Chain.foot(+c: Chain) -> List<&2, U32>:
  +f = Link.height(Chain.link(c, Held.low(Chain.held(c))))
  word.Bool.if(
    List<&2, U32>,
    U32.is_eq(f, 0),
    u => Nil{},
    u => Chain.foot.go(33n, f, 1)
  )

def Chain.deep(c: Chain) -> word.Tab<Link>:
  Held.deep(Chain.held(c))

def Chain.dig(c: Chain, deep: word.Tab<Link>) -> Chain:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, near, end, held
    }:
      Chain{
        links, size, index, line, best, at, ahead, root, book, near, end,
        Held.dig(held, deep)
      }

def Chain.foot.keep(hs: List<&2, U32>, +deep: word.Tab<Link>, acc: word.Tab<Link>) ->
  word.Tab<Link>:
  match hs:
    case Nil{}:
      acc
    case +h <> hs:
      acc = word.Tab.set(Link, acc, h, word.Tab.get(Link, Link.none(), deep, h))
      Chain.foot.keep(hs, deep, acc)

# The foot's blocks of `deep`, alone (what a cut read).
def Chain.foot.deep(+c: Chain) -> word.Tab<Link>:
  Chain.foot.keep(Chain.foot(c), Chain.deep(c), word.Tip{})

# The bytes of the block at `place`, read from the file at `path`, where it
# lies after its length: none if the file does not hold them yet.
def Link.bytes(path: String, +l: Link) -> IO(bytes.Bytes):
  at = word.U64.lo(word.U64.add(Link.lies(l), word.U64{8, 0}))
  bytes.Bytes.read(path, at, Link.size(l))

def Chain.bytes(path: String, +c: Chain, place: U32) -> IO(bytes.Bytes):
  Link.bytes(path, Chain.link(c, place))

# The block of l, read from the file: Block.none if it is not there yet.
def Link.read(path: String, +l: Link) -> IO(block.Block):
  do IO<block.Block>:
    data : bytes.Bytes <- Link.bytes(path, l)
    return Maybe.default(&2, block.Block, block.Block.read(data), Block.none())

def Chain.read(path: String, +c: Chain, place: U32) -> IO(block.Block):
  Link.read(path, Chain.link(c, place))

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
      links, size, index, line, best, at, ahead, root, book, near,
      end, held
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
      +slots = slots
      +l = word.Tab.get(Link, Link.none(), links, place)
      there = Bool.not(Hash.zero(Link.hash(l)))
      i = Index.start(Link.hash(l), many)
      put = word.Bool.if(
        word.Tab<U32>,
        there,
        u => Index.put(U32.to_nat(many), slots, many, i, place),
        u => slots
      )
      Index.fill(k, put, many, links, (place + 1 : U32))

# The index after one more link, the `size`-th: it stays half empty.
# The index made anew over the links from the place `low` on: half empty.
def Index.made(links: word.Tab<Link>, +low: U32, +size: U32) -> Index:
  +left = (size - low : U32)
  +many = Bool.pick(U32, U32.is_gt(left, 256), (left * 4 : U32), 1024)
  {Index{Index.fill(U32.to_nat(left), word.Tip{}, many, links, low), many, left} : Index}

def Index.grow(index: Index, +links: word.Tab<Link>, +size: U32, +low: U32) -> Index:
  match index:
    case Index{+slots, +many, +room}:
      +held = (size - low : U32)
      twice = Bool.pick(U32, U32.is_eq(room, 0), 1024, (room * 2 : U32))
      +room = Bool.pick(U32, U32.is_ge(held, room), twice, room)
      +more = (room * 4 : U32)
      word.Bool.if(
        Index,
        U32.is_gt((held * 2 : U32), many),
        u => Index{
          Index.fill(U32.to_nat(held), word.Tip{}, more, links, low),
          more,
          room
        },
        u => Index{
          Index.fill(1n, slots, many, links, (size - 1 : U32)),
          many,
          room
        }
      )

def Head.at(head: bytes.Bytes, from: Nat) -> hash.Hash:
  r = {bytes.Left{bytes.Bytes.drop(from, head)} : bytes.Reader}
  Pair.fst(hash.Hash, bytes.Reader, hash.Reader.hash()(r))

def Chain.push(c: Chain, l: Link) -> Chain & U32:
  match c:
    case Chain{
      links, +size, index, line, best, at, ahead, root, book, near,
      end, +held
    }:
      +links = word.Tab.set(Link, links, size, l)
      +next = (size + 1 : U32)
      index = Index.grow(index, links, next, Held.low(held))
      (
        Chain{
          links, next, index, line, best, at, ahead, root, book, near,
          end, held
        },
        size
      )

def Kept.root(k: Maybe<&2, Kept>) -> state.Tree:
  match k:
    case None{}:
      state.Void{}
    case Some{Kept{root, kept, text, fill, out}}:
      root

def Chain.root(+c: Chain) -> state.Tree:
  Kept.root(Held.kept(Chain.held(c), Chain.tip(c)))

def Chain.leads(+c: Chain, +place: U32) -> Bool:
  match c:
    case Chain{
      links, size, index, line, best, +at, ahead, root, book, near,
      end, held
    }:
      +height = Link.height(Chain.link(c, place))
      top = Link.height(Chain.link(c, at))
      inside = U32.is_ne(at, NOWHERE()) && U32.is_le(height, top)
      on = U32.is_eq(word.Tab.get(U32, NOWHERE(), line, height), place)
      inside && on

def Chain.back.go(
  k: Nat, held: Held, +line: word.Tab<U32>, +h: U32
) -> Held:
  match k:
    case 0n:
      held
    case 1n+k:
      +place = word.Tab.get(U32, NOWHERE(), line, h)
      held = Held.keep(held, place, None{})
      Chain.back.go(k, held, line, (h + 1 : U32))

def Chain.count(+c: Chain, +place: U32) -> U32:
  top = (Link.height(Chain.link(c, place)) + 1 : U32)
  Bool.pick(U32, U32.is_eq(place, NOWHERE()), 0, top)

def Chain.back.end(c: Chain, held: Held, +to: U32, kept: Kept) ->
  Chain:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, _, _, near, end, _
    }:
      +kept = kept
      Chain{
        links, size, index, line, best, to, False{}, Kept.tree(kept),
        Kept.book(kept), near, end, held
      }

def Chain.back.kept(k: Maybe<&2, Kept>) -> Kept:
  match k:
    case None{}:
      Kept{state.Void{}, word.U64.zero(), 0n, vm.FILL(), Nil{}}
    case Some{k}:
      k

# The block `to` keeps its state (NOWHERE: before the first block); the blocks
# after it keep none.
def Chain.back(+c: Chain, +to: U32) -> Chain:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, near,
      end, held
    }:
      +from = Chain.count(c, to)
      upto = Chain.count(c, at)
      k = U32.to_nat((upto - from : U32))
      +held = held
      kept = Chain.back.kept(Held.kept(held, to))
      held = Chain.back.go(k, held, line, from)
      Chain.back.end(c, held, to, kept)

def Txns.apply.go(
  d: After,
  +fees: word.U64,
  +work: word.U64,
  r: Result<&2, &2, exec.Stop, exec.Land>
) -> Result<&2, &2, exec.Stop, After>:
  match d r:
    case d Fail{s}:
      Fail{s}
    case After{_, _, sum, spent, whys} Done{exec.Land{book, root, why, left}}:
      sum = word.U64.add(sum, fees)
      used = word.U64.sub(work, word.U64.from_nat(left))
      Done{After{book, root, sum, word.U64.add(spent, used), why <> whys}}

def Txns.apply.next(
  r: Result<&2, &2, exec.Stop, After>,
  rest: After -> Result<&2, &2, exec.Stop, After>
) -> Result<&2, &2, exec.Stop, After>:
  match r:
    case Fail{s}:
      Fail{s}
    case Done{d}:
      rest(d)

def Txns.apply(
  txns: List<&2, tx.Tx>,
  +net: tx.Net,
  +high: word.U64,
  d: After
) -> Result<&2, &2, exec.Stop, After>:
  match txns d:
    case Nil{} d:
      Done{d}
    case +t <> txns After{+book, +root, sum, spent, whys}:
      land = exec.Tx.apply(net, book, root, t, high)
      d = {After{book, root, sum, spent, whys} : After}
      Txns.apply.next(
        Txns.apply.go(d, tx.Tx.fees(t), tx.Tx.work(t), land),
        d => Txns.apply(txns, net, high, d)
      )

def Entry.gain(e: Maybe<&2, state.Entry>, addr: hash.Hash, more: word.U64) ->
  state.Entry:
  match e:
    case None{}:
      state.User{addr, more}
    case Some{state.User{key, coin}}:
      state.User{key, word.U64.add(coin, more)}
    case Some{state.Cont{coin, main, stat}}:
      state.Cont{word.U64.add(coin, more), main, stat}
    case Some{state.Cold{coin, main, w}}:
      state.Cold{word.U64.add(coin, more), main, w}
    case Some{state.Busy{}}:
      state.Busy{}

def Link.high(l: Link) -> word.U64:
  match l:
    case Link{
      lies, size, time, pack, hash, height, spent, since, work, prev, bad
    }:
      height

def Link.done(l: Link, spent: word.U64) -> Link:
  match l:
    case Link{
      lies, size, time, pack, hash, height, _, since, work, prev, bad
    }:
      Link{lies, size, time, pack, hash, height, spent, since, work, prev, bad}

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
  held: Held,
  +line: word.Tab<U32>,
  +h: U32,
  +span: U32
) -> Held:
  match left more:
    case 0n more:
      held
    case 1n+left False{}:
      held
    case 1n+left True{}:
      +old = (h - span : U32)
      drop = U32.to_nat(Bool.to_u32(Bool.not(Chain.thin.stay(old, span))))
      held = Chain.back.go(drop, held, line, old)
      +next = (span * 2 : U32)
      Chain.thin(left, U32.is_ge(h, next), held, line, h, next)

# States are held no more from `old` up while the blocks after one spent more
# work than HOLD cells kept anew cost, but at heights that 2^15 divides. The
# walk ends where the next one starts: no block is walked twice. Its turns
# are the heights from `old` to the block's own and one, 65,537 at most: a
# turn walks one height, and at the block's own no work was spent since.
def Chain.hold(
  turns: Nat,
  links: word.Tab<Link>,
  held: Held,
  +line: word.Tab<U32>,
  +spent: word.U64,
  +top: U32,
  +old: U32
) -> word.Tab<Link> & Held:
  match turns:
    case 0n:
      (links, held)
    case 1n+turns:
      +links = links
      +held = held
      +place = word.Tab.get(U32, NOWHERE(), line, old)
      most = word.U64.mul(HOLD(), word.U64.from_nat(HOLD_WORK()))
      over = word.U64.is_lt(most, word.U64.sub(spent, Held.spent(held, old)))
      goes = U32.is_ne((old % 32768 : U32), 0)
      lost = Held.keep(held, place, None{})
      word.Bool.if(
        word.Tab<Link> & Held,
        over,
        u => Chain.hold(
          turns,
          links,
          Bool.pick(Held, goes, lost, held),
          line,
          spent,
          top,
          (old + 1 : U32)
        ),
        u => (
          word.Tab.set(
            Link,
            links,
            top,
            Link.hold(word.Tab.get(Link, Link.none(), links, top), old)
          ),
          held
        )
      )

def Chain.apply.held(
  r: word.Tab<Link> & Held, size: U32, index: Index, line: word.Tab<U32>,
  best: U32, place: U32, root: state.Tree, book: vm.Vm, near: word.Tab<Near>,
  end: word.U64
) -> Chain:
  match r:
    case (links, held):
      Chain{
        links, size, index, line, best, place, False{}, root, book,
        near, end, held
      }

def Chain.apply.put(
  c: Chain, +place: U32, +h: U32, +l: Link, +k: Kept, book: vm.Vm, n: Near
) -> Chain:
  match c:
    case Chain{
      links, size, index, line, best, _, _, _, _, near, end, held
    }:
      root = Kept.tree(k)
      links = word.Tab.set(Link, links, place, l)
      +line = word.Tab.set(U32, line, h, place)
      held = Held.keep(held, place, Some{k})
      held = Held.spend(held, h, Link.spent(l))
      held = Chain.thin(9n, U32.is_ge(h, KEEP()), held, line, h, KEEP())
      +old = Link.since(l)
      +left = (h - old : U32)
      most = Bool.pick(U32, U32.is_lt(left, 65536), left, 65536)
      turns = Nat.add(1n, U32.to_nat(most))
      r = Chain.hold(turns, links, held, line, Link.spent(l), place, old)
      near = word.Tab.set(Near, near, (h % KEEP() : U32), n)
      Chain.apply.held(r, size, index, line, best, place, root, book, near, end)

def Miner.credit(+root: state.Tree, +mine: hash.Hash, high: word.U64, fees: word.U64) -> state.Tree:
  more = word.U64.add(block.Block.reward(high), fees)
  to = Entry.gain(state.State.get(root, mine), mine, more)
  state.State.set(root, mine, to)

# The state a block leaves, kept, with the cells it kept from `from` (its
# parent's end) on, which the loop writes to the state's files.
def Kept.texts(cells: List<&2, disk.Out>, root: state.Tree, +end: Nat, r: List<&2, vm.Fresh> & vm.Vm) -> Kept & vm.Vm:
  match r:
    case (fs, book):
      +book = vm.Vm.fill.put(book, end)
      (Kept{root, vm.Vm.kept(book), vm.Vm.text(book), end, disk.Disk.freshes(fs, cells)}, book)

# ... and the files its Txs kept (their texts, their entries' words).
def Kept.made(book: vm.Vm, g: state.Grown, +from: Nat) -> Kept & vm.Vm:
  match g:
    case state.Grown{+root, end}:
      cells = disk.Disk.runs(disk.Disk.tree(root, from, Nil{}))
      Kept.texts(cells, root, end, vm.Vm.fresh(book))

def Chain.apply.kept(
  c: Chain, +place: U32, +h: U32, +l: Link, kb: Kept & vm.Vm, n: Near
) -> Chain:
  match kb:
    case (k, book):
      Chain.apply.put(c, place, h, l, k, book, n)

def Chain.apply.end(
  c: Chain, +place: U32, +l: Link, +b: block.Block, d: After, +from: Nat
) -> Chain:
  match d:
    case After{+book, +root, fees, spent, whys}:
      +mine = Block.mine(b)
      +high = Link.high(l)
      g = state.Tree.kept(Miner.credit(root, mine, high, fees), vm.Vm.fill(book))
      kb = Kept.made(book, g, from)
      many = Nat.add(1n, List.length(&2, tx.Tx, Block.txns(b)))
      each = word.U64.mul(
        word.U64.from_nat(520n), word.U64.from_nat(HOLD_WORK())
      )
      path = word.U64.mul(word.U64.from_nat(many), each)
      l = Link.done(l, word.U64.add(spent, path))
      n = {Near{place, b, List.reverse(&2, String, whys)} : Near}
      Chain.apply.kept(c, place, word.U64.lo(high), l, kb, n)

def Chain.apply.near(c: Chain, h: U32, n: Near) -> Chain:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, near,
      end, held
    }:
      near = word.Tab.set(Near, near, (h % KEEP() : U32), n)
      Chain{
        links, size, index, line, best, at, ahead, root, book, near,
        end, held
      }

def Post.wait(m: state.Missing) -> exec.Stop:
  match m:
    case state.BookDisk{}:
      exec.Why{"commitment needs the persisted Book"}
    case state.MapCell{at}:
      exec.Want{at, hash.Hash.zero()}
    case state.ValCell{at, t}:
      exec.Lack{at, t}

def Post.compare(claim: hash.Hash, d: state.Digest()) -> Applied:
  match d:
    case Fail{m}:
      Waits{Post.wait(m)}
    case Done{h}:
      Bool.pick(Applied, hash.Hash.same(claim, h), Went{}, Bad{})

def After.check(d: After, b: block.Block, high: word.U64) -> Applied:
  match d:
    case After{book, root, fees, spent, whys}:
      +b = b
      root = Miner.credit(root, Block.mine(b), high, fees)
      Post.compare(wire.Block.post(b), post.State.commit(root, book))

def Chain.install(status: Applied, +c: Chain, place: U32, l: Link, b: block.Block, d: After, from: Nat) -> Chain & Applied:
  match status:
    case Went{}:
      (Chain.apply.end(c, place, l, b, d, from), Went{})
    case s:
      (c, s)

def Chain.checked(+c: Chain, +place: U32, +l: Link, +b: block.Block, +d: After, +from: Nat) -> Chain & Applied:
  status = word.Bool.if(Applied, profile.POST_STATE_V1(), u => After.check(d, b, Link.high(l)), u => Went{})
  Chain.install(status, c, place, l, b, d, from)

# The reward's walk reads the map as a Tx's does: a far part on it waits.
def Chain.apply.paid(
  want: Maybe<&2, Nat>, +key: hash.Hash, +c: Chain, +place: U32, +l: Link,
  +b: block.Block, d: After, +from: Nat
) -> Chain & Applied:
  match want:
    case Some{at}:
      (c, Waits{exec.Want{at, key}})
    case None{}:
      Chain.checked(c, place, l, b, d, from)

def Chain.apply.go(
  +c: Chain, +place: U32, +l: Link, +b: block.Block,
  d: Result<&2, &2, exec.Stop, After>, +from: Nat
) -> Chain & Applied:
  match d:
    case Fail{exec.Why{why}}:
      n = {Near{place, b, Nil{}} : Near}
      (Chain.apply.near(c, Link.height(l), n), Bad{})
    case Fail{s}:
      (c, Waits{s})
    case Done{After{+book, +root, fees, spent, whys}}:
      +key = state.Hash.key(Block.mine(b))
      want = state.Tree.wants(root, key)
      d = {After{book, root, fees, spent, whys} : After}
      Chain.apply.paid(want, key, c, place, l, b, d, from)

# Where a block's Txs start: the state, its Book, no fee yet, and the work
# that its line spent.
def Chain.apply.start(+c: Chain, +place: U32) -> After:
  +l = Chain.link(c, place)
  spent = Link.spent(Chain.link(c, Link.prev(l)))
  {After{Chain.book(c), Chain.state(c), word.U64.zero(), spent, Nil{}} : After}

# The block's link, held as long as its parent's.
def Chain.apply.link(+c: Chain, +place: U32) -> Link:
  +l = Chain.link(c, place)
  Link.hold(l, Link.since(Chain.link(c, Link.prev(l))))

# Each Tx in order, then the reward and the fees to `mine`. Bad, the state as
# it was, if a Tx is not valid; Waits, the chain as it came, if a step met a
# part of the state not in memory.
def Chain.apply(net: tx.Net, +c: Chain, +place: U32, +b: block.Block) ->
  Chain & Applied:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, near,
      end, held
    }:
      +l = Chain.link(c, place)
      +parent = Chain.link(c, Link.prev(l))
      +l = Link.hold(l, Link.since(parent))
      spent = Link.spent(parent)
      +book = book
      from = vm.Vm.fill(book)
      d = {After{book, root, word.U64.zero(), spent, Nil{}} : After}
      d = Txns.apply(Block.txns(b), net, Link.high(l), d)
      Chain.apply.go(c, place, l, b, d, from)

def Run.paid.at(want: Maybe<&2, Nat>, +mine: hash.Hash, d: After) -> Run:
  match want:
    case Some{at}:
      InPaid{at, mine, d}
    case None{}:
      Ran{Some{d}}

# The reward's walk to the miner's leaf: done, or waits for a far cell on it.
def Run.paid(+mine: hash.Hash, d: After) -> Run:
  match d:
    case After{book, +root, fees, spent, whys}:
      want = state.Tree.wants(root, state.Hash.key(mine))
      Run.paid.at(want, mine, After{book, root, fees, spent, whys})

def Run.next(r: Result<&2, &2, exec.Stop, After>, rest: After -> Run) -> Run:
  match r:
    case Fail{s}:
      Ran{None{}}
    case Done{d}:
      rest(d)

# The Tx t's run gave r: it waits, or its result is folded and `rest` goes on.
def Run.tx(
  +net: tx.Net, +high: word.U64, +mine: hash.Hash, +t: tx.Tx,
  txns: List<&2, tx.Tx>, d: After, cells: word.Tab<exec.Read>,
  r: Result<&2, &2, exec.Stop, exec.Land>, rest: After -> Run
) -> Run:
  match r:
    case Fail{exec.Wants{at, k}}:
      InTx{at, k, net, high, mine, t, txns, d, cells}
    case r:
      Run.next(Txns.apply.go(d, tx.Tx.fees(t), tx.Tx.work(t), r), rest)

# Each Tx's run starts with no cell given.
def Run.txs(
  +net: tx.Net, +high: word.U64, +mine: hash.Hash, txns: List<&2, tx.Tx>, d: After
) -> Run:
  match txns d:
    case Nil{} d:
      Run.paid(mine, d)
    case +t <> +txns After{+book, +root, sum, spent, whys}:
      r = exec.Tx.apply(net, book, root, t, high)
      d = {After{book, root, sum, spent, whys} : After}
      rest = {d => Run.txs(net, high, mine, txns, d) : After -> Run}
      Run.tx(net, high, mine, t, txns, d, word.Tip{}, r, rest)

# The cells a Tx's run was given, with `read` (a cell's; a file comes back
# in the Tx's Vm, never here).
def Cells.put(cells: word.Tab<exec.Read>, +at: Nat, read: exec.Read) -> word.Tab<exec.Read>:
  match read:
    case exec.ReadFile{f}:
      cells
    case read:
      word.Tab.set(exec.Read, cells, U32.from_nat(at), read)

# The run with the cell `read` that it waits for (a Tx's, kept among its
# cells).
def Run.step(r: Run, +read: exec.Read) -> Run:
  match r read:
    case InTx{+at, k, +net, +high, +mine, +t, +txns, d, cells} +read:
      cells = Cells.put(cells, at, read)
      rest = {d => Run.txs(net, high, mine, txns, d) : After -> Run}
      Run.tx(net, high, mine, t, txns, d, cells, exec.Tx.resume(k, read), rest)
    case InPaid{at, +mine, After{book, root, fees, spent, whys}} exec.ReadMap{node}:
      root = state.Tree.load(root, state.Hash.key(mine), node)
      Run.paid(mine, After{book, root, fees, spent, whys})
    case InPaid{at, mine, d} exec.ReadVal{v}:
      Ran{None{}}
    case InPaid{at, mine, d} exec.ReadFile{f}:
      Ran{None{}}
    case Ran{d} read:
      Ran{d}

def Run.known.go(found: Maybe<&2, exec.Read>, r: Run, again: Run -> Run) -> Run:
  match found:
    case Some{read}:
      again(Run.step(r, read))
    case None{}:
      r

# The most waits of a block's run: BLOCK_TXNS Txs, each's account's walk 257
# cells at the most and its work (at most a block's, 2^24) waiting at most a
# third as many times (a read costs KEPT_WORK, 3), and the reward's walk:
# under 2^28.
def Run.WAITS() -> Nat:
  268435456n

# The run goes on by itself while a Tx's run waits for a cell it was given
# already (a map's cell, once read, is in the state: only a value's comes back).
def Run.known(fuel: Nat, r: Run) -> Run:
  match fuel r:
    case 1n+f InTx{+at, +k, net, high, mine, t, txns, d, +cells}:
      known = word.Tab.find(exec.Read, cells, U32.from_nat(at))
      found = Bool.pick(Maybe<&2, exec.Read>, exec.Rest.file(k), None{}, known)
      r = {InTx{at, k, net, high, mine, t, txns, d, cells} : Run}
      Run.known.go(found, r, r => Run.known(f, r))
    case _ r:
      r

# The run goes on with the cell `read` that it waits for, then by itself.
def Run.go(r: Run, +read: exec.Read) -> Run:
  Run.known(Run.WAITS(), Run.step(r, read))

# A block's run: the cells it waits for are read by its driver from the state's
# files and given to Run.go; each step is a Tx's (exec.Tx.apply, then
# exec.Tx.resume with the cell), its result folded as Txns.apply folds it
# (Txns.apply.go), or the reward's walk's (state.Tree.load).
def Run.start(+net: tx.Net, +c: Chain, +place: U32, +b: block.Block) -> Run:
  +high = Link.high(Chain.link(c, place))
  Run.txs(net, high, Block.mine(b), Block.txns(b), Chain.apply.start(c, place))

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
      links, +size, index, line, best, at, ahead, root, book, near,
      end, held
    }:
      l = Link.spoil(Chain.link(c, place), True{})
      links = word.Tab.set(Link, links, place, l)
      k = U32.to_nat((size - place - 1 : U32))
      links = Chain.bad.go(k, links, (place + 1 : U32))
      Chain{
        links, size, index, line, best, at, ahead, root, book, near,
        end, held
      }

# A block whose run is done laid: the state after it and True; or, if a Tx is
# not valid, False, the state as it was, the block marked with all after it.
def Chain.lay.result(+c: Chain, +place: U32, +b: block.Block, d: Maybe<&2, After>) ->
  Chain & Applied:
  match d:
    case Some{d}:
      l = Chain.apply.link(c, place)
      Chain.checked(c, place, l, b, d, vm.Vm.fill(Chain.book(c)))
    case None{}:
      l = Chain.apply.link(c, place)
      n = {Near{place, b, Nil{}} : Near}
      (Chain.apply.near(c, Link.height(l), n), Bad{})

def Chain.lay.status(place: U32, r: Chain & Applied) -> Chain & Bool:
  match r:
    case (c, Went{}):
      (c, True{})
    case (c, Bad{}):
      (Chain.bad(c, place), False{})
    case (c, Waits{s}):
      (c, False{})

def Chain.lay(c: Chain, +place: U32, b: block.Block, d: Maybe<&2, After>) -> Chain & Bool:
  Chain.lay.status(place, Chain.lay.result(c, place, b, d))

def Chain.path(turns: Nat, +c: Chain, +to: U32, +path: List<&2, U32>) ->
  List<&2, U32>:
  match turns:
    case 0n:
      to <> path
    case 1n+turns:
      +l = Chain.link(c, to)
      kept = Maybe.is_some(&2, Kept, Held.kept(Chain.held(c), to))
      word.Bool.if(
        List<&2, U32>,
        U32.is_eq(to, NOWHERE()) || kept,
        u => to <> path,
        u => Chain.path(turns, c, Link.prev(l), to <> path)
      )

def Chain.at(c: Chain) -> U32:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, near,
      end, held
    }:
      at

def Chain.ahead(c: Chain) -> Bool:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, near,
      end, held
    }:
      ahead

def Chain.plan.go(+c: Chain, path: List<&2, U32>) ->
  Chain & List<&2, U32>:
  match path:
    case +to <> path:
      moved = U32.is_ne(to, Chain.at(c)) || Chain.ahead(c)
      (word.Bool.if(Chain, moved, u => Chain.back(c, to), u => c), path)
    case Nil{}:
      (c, Nil{})

def Chain.size(c: Chain) -> U32:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, near,
      end, held
    }:
      size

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
      there = Bool.not(Hash.zero(Link.hash(l)))
      top = Link.work(word.Tab.get(Link, Link.none(), links, best))
      more = U32.is_eq(best, NOWHERE()) || word.U128.is_lt(top, Link.work(l))
      pick = there && Bool.not(Link.bad(l)) && more
      Chain.most(k, links, (i + 1 : U32), Bool.pick(U32, pick, i, best))

def Chain.best(c: Chain, best: U32) -> Chain:
  match c:
    case Chain{
      links, size, index, line, _, at, ahead, root, book, near, end, held
    }:
      Chain{
        links, size, index, line, best, at, ahead, root, book, near,
        end, held
      }

def Chain.links(c: Chain) -> word.Tab<Link>:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, near,
      end, held
    }:
      links

# Whether the state stands after the best block.
def Chain.stands(+c: Chain) -> Bool:
  U32.is_eq(Chain.at(c), Chain.tip(c))

# The state after the block that it stands after: a block being built goes.
def Chain.rest(+c: Chain) -> Chain:
  word.Bool.if(Chain, Chain.ahead(c), u => Chain.back(c, Chain.at(c)), u => c)

# To stand after the best block of the valid: the state goes back to the last
# block of that line that keeps its state, and the blocks after it, the first
# first, are named. Who reads the file runs and lays each (Chain.lay); if one is
# not valid, the plan is made again.
def Chain.plan(+c: Chain) -> Chain & List<&2, U32>:
  +low = Held.low(Chain.held(c))
  +k = U32.to_nat((Chain.size(c) - low : U32))
  +best = Chain.most(k, Chain.links(c), low, NOWHERE())
  +c = Chain.best(c, best)
  Chain.plan.go(c, Chain.path(k, c, best, Nil{}))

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

def Chain.past(c: Chain, size: Nat) -> Chain:
  match c:
    case Chain{
      links, size_, index, line, best, at, ahead, root, book, near,
      end, held
    }:
      end = word.U64.add(end, word.U64.from_nat(Nat.add(8n, size)))
      Chain{
        links, size_, index, line, best, at, ahead, root, book, near,
        end, held
      }

# The chain on a file whose first `end` bytes it skipped (a start on the line's
# file).
def Chain.ended(c: Chain, end: word.U64) -> Chain:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, near, _, held
    }:
      Chain{
        links, size, index, line, best, at, ahead, root, book, near, end, held
      }

# A block taken goes to the file's end: its size, then its bytes.
def Chain.add.file(
  p: Chain & U32, +data: bytes.Bytes, file: Bool
) -> Chain & U32:
  match p file:
    case (c, place) False{}:
      (c, place)
    case (c, place) True{}:
      (Chain.past(c, bytes.Bytes.size(data)), place)

# A block that would be the best is named the best here, never run: every
# block is run by the walk from the file (Chain.plan; the loop's Node.run.settle,
# each block run once on the state it is applied on, chain.Run, and laid,
# Chain.lay), whatever path brought it.
def Chain.add.best(
  +net: tx.Net,
  +c: Chain,
  +place: U32,
  +b: block.Block,
  lead: Bool,
  file: Bool
) -> Chain & Applied:
  match lead:
    case False{}:
      (c, Went{})
    case True{}:
      (Chain.best(c, place), Went{})

def Chain.add.push(
  net: tx.Net, p: Chain & U32, b: block.Block, lead: Bool, file: Bool
) -> Chain & Applied:
  match p:
    case (c, place):
      Chain.add.best(net, c, place, b, lead, file)

def Chain.add.took(p: Chain & Applied) -> Chain & Took:
  match p:
    case (c, Waits{s}):
      (c, Needs{s})
    case (c, a):
      (c, Took{})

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
  +b: block.Block,
  +file: Bool
) -> Chain & Took:
  match took:
    case Took{}:
      word.Bool.if(
        Chain & Took,
        take,
        u => Chain.add.took(
          Chain.add.push(
            net,
            Chain.add.file(Chain.push(c, l), data, file),
            b,
            lead,
            file
          )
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
      links, size, index, line, best, at, ahead, root, book, near,
      end, held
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
          Chain.end(c), U32.from_nat(bytes.Bytes.size(data)), time, pack,
          hash, height, zero, 0, work, p, bad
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
# proved). A block taken lies at the file's end: who called writes it there.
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
    word.Tip{},
    word.U64.zero(),
    Held.init()
  }

# The state on the disk
# ---------------------

# The cells kept by the blocks of the line not written yet (the blocks on top
# whose Kept has its out), the lowest first; they are marked written.
def Kept.taken(k: Maybe<&2, Kept>) -> Maybe<&2, Kept>:
  match k:
    case Some{Kept{root, kept, text, fill, out}}:
      Some{Kept{root, kept, text, fill, Nil{}}}
    case None{}:
      None{}

def Kept.out(k: Maybe<&2, Kept>) -> List<&2, disk.Out>:
  match k:
    case Some{Kept{root, kept, text, fill, out}}:
      out
    case None{}:
      Nil{}

def Chain.out.one(
  o: List<&2, disk.Out>, +held: Held, +place: U32,
  outs: List<&2, disk.Out>,
  rest: Held -> List<&2, disk.Out> -> Held & List<&2, disk.Out>
) -> Held & List<&2, disk.Out>:
  match o:
    case Nil{}:
      (held, outs)
    case o:
      put = Held.keep(held, place, Kept.taken(Held.kept(held, place)))
      rest(put, List.append(&2, disk.Out, o, outs))

# Down the line from the height h (below 0 the line has no block: it stops).
def Chain.out.go(
  k: Nat, +held: Held, +line: word.Tab<U32>, +h: U32,
  outs: List<&2, disk.Out>
) -> Held & List<&2, disk.Out>:
  match k:
    case 0n:
      (held, outs)
    case 1n+k:
      +place = word.Tab.get(U32, NOWHERE(), line, h)
      Chain.out.one(
        Kept.out(Held.kept(held, place)), held, place, outs,
        put => more => Chain.out.go(k, put, line, (h - 1 : U32), more)
      )

def Chain.out.set(c: Chain, held: Held) -> Chain:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, near, end, _
    }:
      Chain{
        links, size, index, line, best, at, ahead, root, book, near,
        end, held
      }

def Chain.out.put(c: Chain, r: Held & List<&2, disk.Out>) ->
  Chain & List<&2, disk.Out>:
  match r:
    case (held, outs):
      (Chain.out.set(c, held), outs)

def Chain.lines(c: Chain) -> word.Tab<U32>:
  match c:
    case Chain{
      links, size, index, line, best, at, ahead, root, book, near, end, held
    }:
      line

def Chain.out(+c: Chain) -> Chain & List<&2, disk.Out>:
  +at = Chain.at(c)
  +h = Link.height(Chain.link(c, at))
  r = Chain.out.go(U32.to_nat(KEEP()), Chain.held(c), Chain.lines(c), h, Nil{})
  Chain.out.put(c, r)

def Kept.cut(k: Maybe<&2, Kept>, base: nanobend.Book) -> Maybe<&2, Kept>:
  match k:
    case Some{Kept{root, kept, text, fill, out}}:
      Some{Kept{state.Tree.cut(root), kept, text, fill, out}}
    case None{}:
      None{}

# The links from place p on (k of them) whose height is `lo` or more, put in
# `acc`; and the lowest place put (`size` if none).
def Floor.links(
  k: Nat, +old: word.Tab<Link>, acc: word.Tab<Link>, +p: U32, +lo: U32,
  +low: U32, +size: U32
) -> word.Tab<Link> & U32:
  match k:
    case 0n:
      (acc, Bool.pick(U32, U32.is_eq(low, NOWHERE()), size, low))
    case 1n+k:
      +l = word.Tab.get(Link, Link.none(), old, p)
      there = Bool.not(Hash.zero(Link.hash(l)))
      +stays = there && U32.is_ge(Link.height(l), lo)
      first = U32.is_eq(low, NOWHERE()) && stays
      +acc = acc
      acc = Bool.pick(word.Tab<Link>, stays, word.Tab.set(Link, acc, p, l), acc)
      Floor.links(k, old, acc, (p + 1 : U32), lo, Bool.pick(U32, first, p, low), size)

def Floor.keep(
  kept: word.Tab<Maybe<&2, Kept>>, +place: U32, m: Maybe<&2, Kept>
) -> word.Tab<Maybe<&2, Kept>>:
  match m:
    case None{}:
      kept
    case Some{x}:
      word.Tab.set(Maybe<&2, Kept>, kept, place, Some{x})

# The line's places, its spent and the held states of the heights from h on
# (k of them), put in new tables.
def Floor.line(
  k: Nat, +line: word.Tab<U32>, +held: Held, places: word.Tab<U32>,
  spent: word.Tab<word.U64>, kept: word.Tab<Maybe<&2, Kept>>, +h: U32
) -> word.Tab<U32> & (word.Tab<word.U64> & word.Tab<Maybe<&2, Kept>>):
  match k:
    case 0n:
      (places, (spent, kept))
    case 1n+k:
      +place = word.Tab.get(U32, NOWHERE(), line, h)
      places = word.Tab.set(U32, places, h, place)
      spent = word.Tab.set(word.U64, spent, h, Held.spent(held, h))
      kept = Floor.keep(kept, place, Held.kept(held, place))
      Floor.line(k, line, held, places, spent, kept, (h + 1 : U32))

def Floor.held(held: Held, +low: U32, +lowh: U32) -> Held:
  match held:
    case Held{kept, spent, _, _, deep}:
      Held{kept, spent, low, lowh, deep}

def Floor.made(held: Held, r: word.Tab<word.U64> & word.Tab<Maybe<&2, Kept>>, +low: U32, +lowh: U32) -> Held:
  match r:
    case (spent, kept):
      Held{kept, spent, low, lowh, Held.deep(held)}

def Held.lowh(h: Held) -> U32:
  match h:
    case Held{kept, spent, low, lowh, deep}:
      lowh

def Floor.lined(
  r: word.Tab<U32> & (word.Tab<word.U64> & word.Tab<Maybe<&2, Kept>>),
  held: Held, +low: U32, +lol: U32
) -> word.Tab<U32> & Held:
  match r:
    case (places, rest):
      (places, Floor.made(held, rest, low, lol))

# The line's tables made anew from the height lol up (remake), or kept as
# they are; the lowest place of a link in memory, low, in either.
def Chain.floor.lines(
  remake: Bool, +line: word.Tab<U32>, +held: Held, +low: U32, +lol: U32,
  +ha: U32
) -> word.Tab<U32> & Held:
  word.Bool.if(
    word.Tab<U32> & Held,
    remake,
    u => Floor.lined(
      Floor.line(
        U32.to_nat((ha - lol + 1 : U32)), line, held, word.Tip{}, word.Tip{},
        word.Tip{}, lol
      ),
      held,
      low,
      lol
    ),
    u => (line, Floor.held(held, low, Held.lowh(held)))
  )

def Chain.floor.set(
  lh: word.Tab<U32> & Held, links: word.Tab<Link>, size: U32, index: Index,
  best: U32, at: U32, ahead: Bool, root: state.Tree, book: vm.Vm,
  near: word.Tab<Near>, end: word.U64
) -> Chain:
  match lh:
    case (line, held):
      Chain{
        links, size, index, line, best, at, ahead, root, book, near, end, held
      }

def Chain.floor.got(
  r: word.Tab<Link> & U32, +size: U32, line: word.Tab<U32>, best: U32,
  at: U32, ahead: Bool, root: state.Tree, book: vm.Vm, near: word.Tab<Near>,
  end: word.U64, +held: Held, +lol: U32, +ha: U32
) -> Chain:
  match r:
    case (kept_links, +low2):
      +kept_links = kept_links
      remake = U32.is_ge(lol, (Held.lowh(held) + REMAKE() : U32))
      index = Index.made(kept_links, low2, size)
      lh = Chain.floor.lines(remake, line, held, low2, lol, ha)
      Chain.floor.set(lh, kept_links, size, index, best, at, ahead, root, book, near, end)

def Chain.floor.go(c: Chain) -> Chain:
  match c:
    case Chain{
      links, +size, index, line, +best, +at, ahead, root, book, near, end,
      +held
    }:
      +links = links
      +ha = Link.height(word.Tab.get(Link, Link.none(), links, at))
      +hb = Link.height(word.Tab.get(Link, Link.none(), links, best))
      +top = Bool.pick(U32, U32.is_lt(ha, hb), ha, hb)
      lo = Bool.pick(U32, U32.is_ge(top, KEEP()), (top - KEEP() : U32), 0)
      lol = Bool.pick(U32, U32.is_ge(top, SPAN()), (top - SPAN() : U32), 0)
      +low = Held.low(held)
      r = Floor.links(U32.to_nat((size - low : U32)), links, word.Tip{}, low, lo, NOWHERE(), size)
      Chain.floor.got(r, size, line, best, at, ahead, root, book, near, end, held, lol, ha)

# The tree's memory past its floor let go (design F, bend_tree.md): the links
# deeper than KEEP under its top (the lower of the state's block and the
# best) leave, with their side branches; the line's places, its spent and its
# held states keep SPAN heights, made anew once the floor passed their lowest
# by REMAKE; the Index is filled anew over the links left. The blocks file
# keeps every block; the line's file (the driver's) every height.
def Chain.floor(+c: Chain) -> Chain:
  word.Bool.if(
    Chain,
    U32.is_eq(Chain.at(c), NOWHERE()),
    u => c,
    u => Chain.floor.go(c)
  )

# A fork under the floor (design F): the walked line's blocks from the nearest
# one that holds its state up to the fork's point come back into the tree, each
# at its own place (the line's table), from the line's file (the driver's); the
# reorg is then as any, and the next cut lets them go again.

# The highest height at or under h whose block of the walked line holds its
# state; NOWHERE if the line's tables hold none.
def Chain.kept.under(k: Nat, +c: Chain, +h: U32) -> U32:
  match k:
    case 0n:
      NOWHERE()
    case 1n+k:
      +kept = Maybe.is_some(&2, Kept, Held.kept(Chain.held(c), Chain.line(c, h)))
      word.Bool.if(
        U32,
        kept || U32.is_eq(h, 0),
        u => Bool.pick(U32, kept, h, NOWHERE()),
        u => Chain.kept.under(k, c, (h - 1 : U32))
      )

def Link.under(l: Link, prev: U32, spent: word.U64) -> Link:
  match l:
    case Link{lies, size, time, pack, hash, height, _, since, work, _, bad}:
      Link{lies, size, time, pack, hash, height, spent, since, work, prev, bad}

# The block l of the walked line at the height h, back at its place, after the
# line's block under it, with the work its line spent.
def Chain.raise(c: Chain, +h: U32, l: Link) -> Chain:
  match c:
    case Chain{
      links, size, index, +line, best, at, ahead, root, book, near, end, +held
    }:
      +place = word.Tab.get(U32, NOWHERE(), line, h)
      prev = word.Tab.get(U32, NOWHERE(), line, (h - 1 : U32))
      links = word.Tab.set(Link, links, place, Link.under(l, prev, Held.spent(held, h)))
      Chain{
        links, size, index, line, best, at, ahead, root, book, near, end, held
      }

# The tree after a raise from the place `low`: its index made anew from there.
def Chain.raised(c: Chain, +low: U32) -> Chain:
  match c:
    case Chain{
      +links, +size, index, line, best, at, ahead, root, book, near, end, +held
    }:
      +low = Bool.pick(U32, U32.is_lt(low, Held.low(held)), low, Held.low(held))
      Chain{
        links, size, Index.made(links, low, size), line, best, at, ahead, root,
        book, near, end, Floor.held(held, low, Held.lowh(held))
      }

def Chain.cut.held(k: Nat, held: Held, +line: word.Tab<U32>, +h: U32, +base: nanobend.Book) ->
  Held:
  match k:
    case 0n:
      held
    case 1n+k:
      +held = held
      +place = word.Tab.get(U32, NOWHERE(), line, h)
      +cut = Held.keep(held, place, Kept.cut(Held.kept(held, place), base))
      more = U32.is_gt(h, 0)
      word.Bool.if(
        Held,
        more,
        u => Chain.cut.held(k, cut, line, (h - 1 : U32), base),
        u => cut
      )

# Memory let go: the state and every state held on the line (the last KEEP
# blocks') become far, read again from the state's files as walks need them,
# and their Books the genesis's (a value's type is of its Book: both go).
def Chain.cut(c: Chain) -> Chain:
  match c:
    case Chain{
      links, size, index, +line, best, +at, ahead, root, book, near,
      end, +held
    }:
      +links = links
      some = U32.is_ne(at, NOWHERE())
      +h = Link.height(word.Tab.get(Link, Link.none(), links, at))
      many = U32.to_nat(KEEP())
      +base = vm.Vm.genesis()
      held = word.Bool.if(
        Held,
        some,
        u => Chain.cut.held(many, held, line, h, base),
        u => held
      )
      Chain.floor(
        Chain{
          links, size, index, line, best, at, ahead, state.Tree.cut(root),
          vm.Vm.cut(book, base), near, end, held
        }
      )

def Kept.fill(+cells: word.Tab<exec.Read>, k: Maybe<&2, Kept>) -> Maybe<&2, Kept>:
  match k:
    case Some{Kept{root, kept, text, fill, out}}:
      Some{Kept{exec.Tree.fill(65536n, root, cells), kept, text, fill, out}}
    case None{}:
      None{}

def Chain.fill.held(
  k: Nat, held: Held, +line: word.Tab<U32>, +h: U32,
  +cells: word.Tab<exec.Read>
) -> Held:
  match k:
    case 0n:
      held
    case 1n+k:
      +held = held
      +place = word.Tab.get(U32, NOWHERE(), line, h)
      +put = Held.keep(held, place, Kept.fill(cells, Held.kept(held, place)))
      word.Bool.if(
        Held,
        U32.is_gt(h, 0),
        u => Chain.fill.held(k, put, line, (h - 1 : U32), cells),
        u => put
      )

# The cells read (by their numbers) put in the state and in each state held on
# the line, where they are far.
def Chain.fill(c: Chain, +cells: word.Tab<exec.Read>) -> Chain:
  match c:
    case Chain{
      links, size, index, +line, best, +at, ahead, root, book, near,
      end, +held
    }:
      +links = links
      some = U32.is_ne(at, NOWHERE())
      +h = Link.height(word.Tab.get(Link, Link.none(), links, at))
      many = U32.to_nat(KEEP())
      held = word.Bool.if(
        Held,
        some,
        u => Chain.fill.held(many, held, line, h, cells),
        u => held
      )
      root = exec.Tree.fill(65536n, root, cells)
      Chain{
        links, size, index, line, best, at, ahead, root, book, near,
        end, held
      }

# A start on a head: the line's places, from the block `place` back by the
# parents.
def Chain.start.line(k: Nat, +links: word.Tab<Link>, line: word.Tab<U32>, +place: U32) ->
  word.Tab<U32>:
  match k:
    case 0n:
      line
    case 1n+k:
      +l = word.Tab.get(Link, Link.none(), links, place)
      +put = word.Tab.set(U32, line, Link.height(l), place)
      word.Bool.if(
        word.Tab<U32>,
        U32.is_eq(Link.prev(l), NOWHERE()),
        u => put,
        u => Chain.start.line(k, links, put, Link.prev(l))
      )

# The state stands after the block `place` as a head kept it (its root far in
# the state's files, its Book, its work spent and since when), no block run.
def Chain.start(
  c: Chain, +place: U32, +root: state.Tree, +book: vm.Vm, +spent: word.U64, since: U32
) -> Chain:
  match c:
    case Chain{
      links, size, index, line, best, _, _, _, _, near, end, held
    }:
      +links = links
      +l = word.Tab.get(Link, Link.none(), links, place)
      +k = U32.to_nat(Link.height(l))
      line = Chain.start.line(1n+k, links, line, place)
      +l = Link.done(Link.hold(l, since), spent)
      links = word.Tab.set(Link, links, place, l)
      held = Held.keep(held, place, Some{Kept{root, vm.Vm.kept(book), vm.Vm.text(book), vm.Vm.fill(book), Nil{}}})
      held = Held.spend(held, Link.height(l), spent)
      Chain{
        links, size, index, line, best, place, False{}, root, book, near,
        end, held
      }
