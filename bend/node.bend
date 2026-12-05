# Node
# ====
#
# A node: the chain, the transactions that wait for a block (the pool),
# the block being built from them, the miners that try to place it, and
# the peers it tells and hears. Nothing here is the chain's rule.
#
# The pool holds only Txs that can land. A key signs once, so the Txs of
# one account are a chain, each signed by the key that the one before it
# names; a Tx joins if its key is its account's after the pool's Txs of
# that account, and if the account can pay their fees and its own. When
# the best block changes, each Tx is asked the same again, in the order
# they came: one that landed, or whose chain broke, can never land, and
# leaves. So a Tx of the pool waits for one thing, room in a block. The
# block being built takes the Txs that pay most for the share of a block
# that they ask (the larger of their work's and of their size's), each
# after those of its chain. A full pool takes a Tx only if it pays more
# than one that is the last of its chain, which leaves. When blocks leave
# the best line, their Txs go back to the pool, first in it. A Tx that
# comes builds no block: the block being built is built by the second's
# tick, or by a new best block. So only work makes a node run a body. A Tx
# that a peer says waits at that peer, 16 blocks' bytes at the most, and a
# node takes the first of each peer between two readings of the socket: so
# no peer's Txs keep it from the blocks that come.
#
# A node hears its peers alone (see Net), and spends on a block only what
# work pays for (see Chain). The heads that a peer shows are that peer's
# walk: each is checked against the one before it, from a block of the
# tree on, and only its hash is kept, 2^16 of them at most. While a walk
# is worth more than the best block, its blocks are wanted: one that
# comes with the walk's next hash is taken, whatever it is worth alone.
# So what is taken of a line is what its heads proved, and nothing else.
# A block that is not taken (it lost a race, its parent is not known, its
# time has not come) is held for a while, and its head joins its sender's
# walk: when the next block of that line comes, the two are a walk worth
# more than the best, and both are taken.
#
# A node asks a peer that names a best block it does not know, or sends a
# block that joins nothing it knows: for blocks, or for the heads of a
# walk not yet worth enough (Node.ask), and is answered after the last
# block that the two lines share (Node.serve), by one message; a peer is
# asked one question at a time (see Net). What a peer may be sent this way
# is bounded: the bytes of 16 full blocks a second.
#
# Here a peer is a value in the Net's list, not a place in memory: what
# moves a peer's walk (Peer.head, Peer.wants) gives the peer
# back, and the node puts it where the one of its address was (Node.put);
# a function that goes on after the node changed takes the peer again by
# its address (Node.with). A block's head is made by who needs it
# (node_add's `head`). A line and its marks are tables by number, with no
# room asked first. The Peer section comes after the node's first
# functions, which it uses.
#
# The miners are no threads: Bend has none that share memory. The loop
# mines: between two looks at its socket it tries a slice of nonces
# (Job.mine), on as many cores as it is told at once (Job.mine.fork, by
# Bend's parallel calls), and gives the nonce that it finds to
# Node.mined. So a Job has no lock, no pipe, and no nonce that waits
# (done, done_nonc, done_turn).
#
# Here a Node is a value. It holds what the C has as globals or asks of
# the system: the network's two numbers (home) and the clock as its loop
# last read it (now, in ms). It leaves to its loop what the C does on
# the spot (todo): the lines to print, the blocks to write to the
# chain's file, and why the process must end (dead: the C dies there).
# The C's Wait is Pend (Base has a Wait): it keeps no bytes, Tx.push
# writes them again. The block being built is a record (Draft: the C's
# block, block_work, block_size, block_txns, stale); mine and mining are
# one Maybe. The pool is a list, as long as it is. pool_takes gives why
# not, and wait_read the Tx or why not: who calls them writes `why`.
# POOL_SIZE is no build's choice.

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
import ./chain.bend as chain
import ./net.bend as net

# Types
# -----

# A Tx of the pool: the key that signed it, and its place in the block
# being built, from 1 (0: it is not in it). `late` is why it cannot join
# that block: 2, it could not pay alone, until any Tx lands; 1, it could
# not pay in a unit, and bids alone from then on. `told` is the clock's
# second when it was last told to the peers. (The C's prev, fees, work
# and room are a walk's own here: Bid.)
type Pend is Data:
  Pend{tx: tx.Tx, key: hash.Hash, used: U32, late: U32, told: word.U64}

# A block that is not taken yet, and its hash: its parent is not known, it
# is not the best nor wanted, or its time has not come.
type Held is Data:
  Held{data: bytes.Bytes, hash: hash.Hash}

# The block being built (the C's block, block_work, block_size and
# block_txns): its bytes, the work and the size that its Txs ask, and how
# many they are; and the C's stale, which is said of it: whether a Tx
# joined the pool since they were applied.
type Draft is Data:
  Draft{
    block: bytes.Bytes,
    work: word.U64,
    size: word.U64,
    txns: U32,
    stale: Bool
  }

# What the miners work on: the block's core hash and difficulty, under a
# number that changes with it (`turn`).
type Job is Data:
  Job{core: hash.Hash, diff: block.Diff, turn: word.U64}

# One thing that a node leaves to its loop: a block to write at the end
# of the chain's file, before its Txs' keys; a line to print; or a packet
# to send.
type Act is Data:
  Keep{block: bytes.Bytes, keys: bytes.Bytes}
  Say{line: String}
  Send{sent: net.Sent}

# What a node leaves to its loop: what to do, in the order that the C does
# it (the last first here), and why the process must end ("": it need
# not). A block is written before it is said, and said before it is told.
type Todo is Data:
  Todo{acts: List<&2, Act>, dead: String}

# A node. `mine` is the C's mining and mine: the address that it mines
# for, if it mines. The last three are Bend's own:
#   home   the network's two numbers (the C's START and LEVEL)
#   now    the clock as the loop last read it, in ms (the C asks it)
#   todo   what waits for the loop (the C does it at once)
type Node is Data:
  Node{
    chain: chain.Chain,
    net: net.Net,
    pool: List<&2, Pend>,
    held: List<&2, Maybe<&2, Held>>,
    held_next: U32,
    mine: Maybe<&2, hash.Hash>,
    draft: Draft,
    job: Job,
    why: String,
    home: tx.Net,
    now: word.U64,
    todo: Todo
  }

# Constants
# ---------

# The most Txs that wait.
def POOL_SIZE() -> Nat:
  1024n

# The bytes of blocks that a peer may be sent a second, on its asking, and
# the most that it may be sent at once: 16 and 64 times a block's size.
def SERVE_RATE() -> word.U64:
  word.U64{262144, 0}

def SERVE_MOST() -> word.U64:
  word.U64{1048576, 0}

# The most bytes of Txs that wait at a peer: 16 blocks'. One that does not
# fit is as if not heard.
def WAITS_SIZE() -> word.U64:
  word.U64{262144, 0}

# A peer is not asked twice within this long (ms), unless its answer came
# and brought a head or a block: one that is lost, or brought nothing, is
# not asked again before the peer next says its best block.
def ASK_WAIT() -> word.U64:
  word.U64{1000, 0}

# While fewer of its peers than this speak, a node asks one of them each
# second for a name, and says hello to the address named.
def SEEK() -> Nat:
  8n

# The heads that a peer is sent at once.
def SERVE_HEADS() -> U32:
  256

# The most heads of a walk, and the most marks of a line.
def WALK_MOST() -> U32:
  65536

# The most bytes of a message: 32 packets' (net.c's Part).
def PART_ROOM() -> Nat:
  32544n

# Node
# ----

def Node.get.chain(n: Node) -> chain.Chain:
  match n:
    case Node{c, net, pool, held, next, mine, draft, job, why, home, now, todo}:
      c

def Node.get.net(n: Node) -> net.Net:
  match n:
    case Node{c, net, pool, held, next, mine, draft, job, why, home, now, todo}:
      net

def Node.get.pool(n: Node) -> List<&2, Pend>:
  match n:
    case Node{c, net, pool, held, next, mine, draft, job, why, home, now, todo}:
      pool

def Node.get.held(n: Node) -> List<&2, Maybe<&2, Held>>:
  match n:
    case Node{c, net, pool, held, next, mine, draft, job, why, home, now, todo}:
      held

def Node.get.held_next(n: Node) -> U32:
  match n:
    case Node{c, net, pool, held, next, mine, draft, job, why, home, now, todo}:
      next

def Node.get.mine(n: Node) -> Maybe<&2, hash.Hash>:
  match n:
    case Node{c, net, pool, held, next, mine, draft, job, why, home, now, todo}:
      mine

def Node.get.draft(n: Node) -> Draft:
  match n:
    case Node{c, net, pool, held, next, mine, draft, job, why, home, now, todo}:
      draft

def Node.get.job(n: Node) -> Job:
  match n:
    case Node{c, net, pool, held, next, mine, draft, job, why, home, now, todo}:
      job

def Node.get.why(n: Node) -> String:
  match n:
    case Node{c, net, pool, held, next, mine, draft, job, why, home, now, todo}:
      why

def Node.get.home(n: Node) -> tx.Net:
  match n:
    case Node{c, net, pool, held, next, mine, draft, job, why, home, now, todo}:
      home

def Node.get.now(n: Node) -> word.U64:
  match n:
    case Node{c, net, pool, held, next, mine, draft, job, why, home, now, todo}:
      now

def Node.get.todo(n: Node) -> Todo:
  match n:
    case Node{c, net, pool, held, next, mine, draft, job, why, home, now, todo}:
      todo

def Node.set.chain(n: Node, x: chain.Chain) -> Node:
  match n:
    case Node{_, net, pool, held, next, mine, draft, job, why, home, now, todo}:
      Node{x, net, pool, held, next, mine, draft, job, why, home, now, todo}

def Node.set.net(n: Node, x: net.Net) -> Node:
  match n:
    case Node{c, _, pool, held, next, mine, draft, job, why, home, now, todo}:
      Node{c, x, pool, held, next, mine, draft, job, why, home, now, todo}

def Node.set.pool(n: Node, x: List<&2, Pend>) -> Node:
  match n:
    case Node{c, net, _, held, next, mine, draft, job, why, home, now, todo}:
      Node{c, net, x, held, next, mine, draft, job, why, home, now, todo}

def Node.set.held(n: Node, x: List<&2, Maybe<&2, Held>>) -> Node:
  match n:
    case Node{c, net, pool, _, next, mine, draft, job, why, home, now, todo}:
      Node{c, net, pool, x, next, mine, draft, job, why, home, now, todo}

def Node.set.held_next(n: Node, x: U32) -> Node:
  match n:
    case Node{c, net, pool, held, _, mine, draft, job, why, home, now, todo}:
      Node{c, net, pool, held, x, mine, draft, job, why, home, now, todo}

def Node.set.mine(n: Node, x: Maybe<&2, hash.Hash>) -> Node:
  match n:
    case Node{c, net, pool, held, next, _, draft, job, why, home, now, todo}:
      Node{c, net, pool, held, next, x, draft, job, why, home, now, todo}

def Node.set.draft(n: Node, x: Draft) -> Node:
  match n:
    case Node{c, net, pool, held, next, mine, _, job, why, home, now, todo}:
      Node{c, net, pool, held, next, mine, x, job, why, home, now, todo}

def Node.set.job(n: Node, x: Job) -> Node:
  match n:
    case Node{c, net, pool, held, next, mine, draft, _, why, home, now, todo}:
      Node{c, net, pool, held, next, mine, draft, x, why, home, now, todo}

def Node.set.why(n: Node, x: String) -> Node:
  match n:
    case Node{c, net, pool, held, next, mine, draft, job, _, home, now, todo}:
      Node{c, net, pool, held, next, mine, draft, job, x, home, now, todo}

def Node.set.home(n: Node, x: tx.Net) -> Node:
  match n:
    case Node{c, net, pool, held, next, mine, draft, job, why, _, now, todo}:
      Node{c, net, pool, held, next, mine, draft, job, why, x, now, todo}

def Node.set.now(n: Node, x: word.U64) -> Node:
  match n:
    case Node{c, net, pool, held, next, mine, draft, job, why, home, _, todo}:
      Node{c, net, pool, held, next, mine, draft, job, why, home, x, todo}

def Node.set.todo(n: Node, x: Todo) -> Node:
  match n:
    case Node{c, net, pool, held, next, mine, draft, job, why, home, now, _}:
      Node{c, net, pool, held, next, mine, draft, job, why, home, now, x}

# A node of a network, on a chain, with a Net, that mines for an address
# or does not: its pool is empty.
def Node.init(
  home: tx.Net, c: chain.Chain, net: net.Net, mine: Maybe<&2, hash.Hash>
) -> Node:
  +zero = word.U64.zero()
  diff = {block.Diff{word.U64.zero(), word.U64.zero()} : block.Diff}
  job = {Job{chain.Hash.none(), diff, zero} : Job}
  held = List.replicate(Maybe<&2, Held>, 64n, None{})
  draft = {Draft{bytes.BNil{}, zero, zero, 0, False{}} : Draft}
  todo = {Todo{Nil{}, ""} : Todo}
  Node{c, net, Nil{}, held, 0, mine, draft, job, "", home, zero, todo}

def Todo.dead(t: Todo, why: String) -> Todo:
  match t:
    case Todo{acts, dead}:
      Todo{acts, why}

# The node, which must end: the C dies here, saying why.
def Node.dead(+n: Node, why: String) -> Node:
  Node.set.todo(n, Todo.dead(Node.get.todo(n), why))

def Net.start(home: tx.Net) -> word.U64:
  match home:
    case tx.Net{start, level}:
      start

def Net.level(home: tx.Net) -> word.U64:
  match home:
    case tx.Net{start, level}:
      level

def Draft.work(d: Draft) -> word.U64:
  match d:
    case Draft{block, work, size, txns, stale}:
      work

def Draft.size(d: Draft) -> word.U64:
  match d:
    case Draft{block, work, size, txns, stale}:
      size

def Draft.txns(d: Draft) -> U32:
  match d:
    case Draft{block, work, size, txns, stale}:
      txns

def Draft.stale(d: Draft) -> Bool:
  match d:
    case Draft{block, work, size, txns, stale}:
      stale

# d with its bytes built.
def Draft.built(d: Draft, b: bytes.Bytes) -> Draft:
  match d:
    case Draft{_, work, size, txns, stale}:
      Draft{b, work, size, txns, stale}

# d with one more Tx, which asks this work and size.
def Draft.add(d: Draft, more: word.U64, room: word.U64) -> Draft:
  match d:
    case Draft{block, work, size, txns, stale}:
      work = word.U64.add(work, more)
      size = word.U64.add(size, room)
      Draft{block, work, size, (txns + 1 : U32), stale}

# d with no Tx.
def Draft.none(d: Draft) -> Draft:
  match d:
    case Draft{block, work, size, txns, stale}:
      Draft{block, word.U64.zero(), word.U64.zero(), 0, False{}}

# d after a Tx joined the pool.
def Draft.old(d: Draft) -> Draft:
  match d:
    case Draft{block, work, size, txns, stale}:
      Draft{block, work, size, txns, True{}}

# The job of a new block: its turn is the next.
def Job.give(j: Job, core: hash.Hash, diff: block.Diff) -> Job:
  match j:
    case Job{_, _, turn}:
      turn = word.U64.add(turn, word.U64{1, 0})
      Job{core, diff, turn}

def Node.height(n: Node) -> word.U64:
  +c = Node.get.chain(n)
  +best = chain.Chain.tip(c)
  high = chain.Link.high(chain.Chain.link(c, best))
  high = word.U64.add(high, word.U64{1, 0})
  Bool.pick(word.U64, U32.is_eq(best, chain.NOWHERE()), word.U64.zero(), high)

def Pend.tx(w: Pend) -> tx.Tx:
  match w:
    case Pend{t, key, used, late, told}:
      t

def Pend.key(w: Pend) -> hash.Hash:
  match w:
    case Pend{t, key, used, late, told}:
      key

def Pend.used(w: Pend) -> U32:
  match w:
    case Pend{t, key, used, late, told}:
      used

def Pend.late(w: Pend) -> U32:
  match w:
    case Pend{t, key, used, late, told}:
      late

# w at a place of the block being built (0: at none).
def Pend.use(w: Pend, place: U32) -> Pend:
  match w:
    case Pend{t, key, _, late, told}:
      Pend{t, key, place, late, told}

# w with a mark (0: with none).
def Pend.mark(w: Pend, late: U32) -> Pend:
  match w:
    case Pend{t, key, used, _, told}:
      Pend{t, key, used, late, told}

def Pend.told(w: Pend) -> word.U64:
  match w:
    case Pend{t, key, used, late, told}:
      told

# w told again at a second.
def Pend.tell(w: Pend, time: word.U64) -> Pend:
  match w:
    case Pend{t, key, used, late, _}:
      Pend{t, key, used, late, time}

def Tx.from(t: tx.Tx) -> hash.Hash:
  match t:
    case tx.Tx{from, next, fees, work, size, salt, body, sign, name}:
      from

def Tx.next(t: tx.Tx) -> hash.Hash:
  match t:
    case tx.Tx{from, next, fees, work, size, salt, body, sign, name}:
      next

def Tx.fees(t: tx.Tx) -> word.U64:
  match t:
    case tx.Tx{from, next, fees, work, size, salt, body, sign, name}:
      fees

def Tx.work(t: tx.Tx) -> word.U64:
  match t:
    case tx.Tx{from, next, fees, work, size, salt, body, sign, name}:
      work

def Tx.size(t: tx.Tx) -> word.U64:
  match t:
    case tx.Tx{from, next, fees, work, size, salt, body, sign, name}:
      size

def Tx.sign(t: tx.Tx) -> sign.Sign:
  match t:
    case tx.Tx{from, next, fees, work, size, salt, body, sign, name}:
      sign

# Pushes the Txs of the pool that are at a place of the block being built.
def Draft.push.at(pool: List<&2, Pend>, +place: U32, +b: bytes.Bytes) ->
  bytes.Bytes:
  match pool:
    case Nil{}:
      b
    case Pend{t, key, used, late, told} <> pool:
      b = word.Bool.if(
        bytes.Bytes,
        U32.is_eq(used, place),
        u => tx.Tx.push(b, t),
        u => b
      )
      Draft.push.at(pool, place, b)

# Pushes the pool's used Txs, in the order they were applied: those of
# the `left` places from `place` on.
def Draft.push(left: Nat, +pool: List<&2, Pend>, +place: U32, b: bytes.Bytes) ->
  bytes.Bytes:
  match left:
    case 0n:
      b
    case 1n+left:
      b = Draft.push.at(pool, place, b)
      Draft.push(left, pool, (place + 1 : U32), b)

def Node.job.put(+n: Node, +b: bytes.Bytes, last: word.U64) -> Node:
  core = block.Block.core(b)
  diff = block.Diff.at(Node.get.home(n), Node.height(n), last)
  job = Job.give(Node.get.job(n), core, diff)
  Node.set.job(Node.set.draft(n, Draft.built(Node.get.draft(n), b)), job)

def Node.job.go(+n: Node, mine: Maybe<&2, hash.Hash>, stale: Bool) -> Node:
  match mine stale:
    case Some{mine} False{}:
      +c = Node.get.chain(n)
      +l = chain.Chain.link(c, chain.Chain.tip(c))
      +none = U32.is_eq(chain.Chain.tip(c), chain.NOWHERE())
      +start = Net.start(Node.get.home(n))
      +time = word.U64.div(Node.get.now(n), word.U64{1000, 0})
      +last = chain.Link.time(l)
      late = Bool.pick(word.U64, word.U64.is_lt(last, time), time, last)
      time = Bool.pick(word.U64, none, time, late)
      +last = Bool.pick(word.U64, none, start, last)
      prev = Bool.pick(hash.Hash, none, chain.Hash.none(), chain.Link.hash(l))
      +txns = Draft.txns(Node.get.draft(n))
      b = hash.Bytes.push_hash(bytes.BNil{}, prev)
      b = bytes.Bytes.push_u64(b, time)
      b = bytes.Bytes.push_u64(b, word.U64.zero())
      b = hash.Bytes.push_hash(b, mine)
      b = bytes.Bytes.push_u64(b, word.U64.from_u32(txns))
      b = Draft.push(U32.to_nat(txns), Node.get.pool(n), 1, b)
      Node.job.put(n, b, last)
    case _ _:
      n

# Builds the next block from the pool's used Txs, in the order they were
# applied, at the clock's time, and hands it to the miners: unless a Tx
# joined the pool since those were applied, when the miners keep the last
# block built until the tick builds the next.
def Node.job(+n: Node) -> Node:
  Node.job.go(n, Node.get.mine(n), Draft.stale(Node.get.draft(n)))

# Peer
# ----

# A peer's fields, read and written: those of its walk, and when it was
# asked.
def Peer.get.asked(p: net.Peer) -> word.U64:
  match p:
    case net.Peer{
      _, _, _, _, _, _, _, asked, _, _, _, _, _, _, _, _, _, _, _, _, _
    }:
      asked

def Peer.get.line(p: net.Peer) -> word.Tab<hash.Hash>:
  match p:
    case net.Peer{
      _, _, _, _, _, _, _, _, _, line, _, _, _, _, _, _, _, _, _, _, _
    }:
      line

def Peer.get.size(p: net.Peer) -> U32:
  match p:
    case net.Peer{
      _, _, _, _, _, _, _, _, _, _, size, _, _, _, _, _, _, _, _, _, _
    }:
      size

def Peer.get.took(p: net.Peer) -> U32:
  match p:
    case net.Peer{
      _, _, _, _, _, _, _, _, _, _, _, took, _, _, _, _, _, _, _, _, _
    }:
      took

def Peer.get.base(p: net.Peer) -> U32:
  match p:
    case net.Peer{
      _, _, _, _, _, _, _, _, _, _, _, _, base, _, _, _, _, _, _, _, _
    }:
      base

def Peer.get.high(p: net.Peer) -> word.U64:
  match p:
    case net.Peer{
      _, _, _, _, _, _, _, _, _, _, _, _, _, high, _, _, _, _, _, _, _
    }:
      high

def Peer.get.time(p: net.Peer) -> word.U64:
  match p:
    case net.Peer{
      _, _, _, _, _, _, _, _, _, _, _, _, _, _, time, _, _, _, _, _, _
    }:
      time

def Peer.get.work(p: net.Peer) -> word.U128:
  match p:
    case net.Peer{
      _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, work, _, _, _, _, _
    }:
      work

def Peer.get.open(p: net.Peer) -> Bool:
  match p:
    case net.Peer{
      _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, open, _, _, _, _
    }:
      open

def Peer.get.marks(p: net.Peer) -> word.Tab<hash.Hash>:
  match p:
    case net.Peer{
      _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, marks, _, _, _
    }:
      marks

def Peer.get.full(p: net.Peer) -> U32:
  match p:
    case net.Peer{
      _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, full, _, _
    }:
      full

def Peer.get.mark(p: net.Peer) -> U32:
  match p:
    case net.Peer{
      _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, mark, _
    }:
      mark

def Peer.get.goal(p: net.Peer) -> word.U128:
  match p:
    case net.Peer{
      _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, goal
    }:
      goal

def Peer.set.asked(p: net.Peer, x: word.U64) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, waits, _, parts, line, size,
      took, base, high, time, work, open, marks, full, mark, goal
    }:
      net.Peer{
        addr, seen, fixed, known, token, sought, waits, x, parts, line, size,
        took, base, high, time, work, open, marks, full, mark, goal
      }

def Peer.set.line(p: net.Peer, x: word.Tab<hash.Hash>) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, waits, asked, parts, _, size,
      took, base, high, time, work, open, marks, full, mark, goal
    }:
      net.Peer{
        addr, seen, fixed, known, token, sought, waits, asked, parts, x, size,
        took, base, high, time, work, open, marks, full, mark, goal
      }

def Peer.set.size(p: net.Peer, x: U32) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, waits, asked, parts, line, _,
      took, base, high, time, work, open, marks, full, mark, goal
    }:
      net.Peer{
        addr, seen, fixed, known, token, sought, waits, asked, parts, line, x,
        took, base, high, time, work, open, marks, full, mark, goal
      }

def Peer.set.took(p: net.Peer, x: U32) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, waits, asked, parts, line, size,
      _, base, high, time, work, open, marks, full, mark, goal
    }:
      net.Peer{
        addr, seen, fixed, known, token, sought, waits, asked, parts, line,
        size, x, base, high, time, work, open, marks, full, mark, goal
      }

def Peer.set.base(p: net.Peer, x: U32) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, waits, asked, parts, line, size,
      took, _, high, time, work, open, marks, full, mark, goal
    }:
      net.Peer{
        addr, seen, fixed, known, token, sought, waits, asked, parts, line,
        size, took, x, high, time, work, open, marks, full, mark, goal
      }

def Peer.set.high(p: net.Peer, x: word.U64) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, waits, asked, parts, line, size,
      took, base, _, time, work, open, marks, full, mark, goal
    }:
      net.Peer{
        addr, seen, fixed, known, token, sought, waits, asked, parts, line,
        size, took, base, x, time, work, open, marks, full, mark, goal
      }

def Peer.set.time(p: net.Peer, x: word.U64) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, waits, asked, parts, line, size,
      took, base, high, _, work, open, marks, full, mark, goal
    }:
      net.Peer{
        addr, seen, fixed, known, token, sought, waits, asked, parts, line,
        size, took, base, high, x, work, open, marks, full, mark, goal
      }

def Peer.set.work(p: net.Peer, x: word.U128) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, waits, asked, parts, line, size,
      took, base, high, time, _, open, marks, full, mark, goal
    }:
      net.Peer{
        addr, seen, fixed, known, token, sought, waits, asked, parts, line,
        size, took, base, high, time, x, open, marks, full, mark, goal
      }

def Peer.set.open(p: net.Peer, x: Bool) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, waits, asked, parts, line, size,
      took, base, high, time, work, _, marks, full, mark, goal
    }:
      net.Peer{
        addr, seen, fixed, known, token, sought, waits, asked, parts, line,
        size, took, base, high, time, work, x, marks, full, mark, goal
      }

def Peer.set.marks(p: net.Peer, x: word.Tab<hash.Hash>) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, waits, asked, parts, line, size,
      took, base, high, time, work, open, _, full, mark, goal
    }:
      net.Peer{
        addr, seen, fixed, known, token, sought, waits, asked, parts, line,
        size, took, base, high, time, work, open, x, full, mark, goal
      }

def Peer.set.full(p: net.Peer, x: U32) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, waits, asked, parts, line, size,
      took, base, high, time, work, open, marks, _, mark, goal
    }:
      net.Peer{
        addr, seen, fixed, known, token, sought, waits, asked, parts, line,
        size, took, base, high, time, work, open, marks, x, mark, goal
      }

def Peer.set.mark(p: net.Peer, x: U32) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, waits, asked, parts, line, size,
      took, base, high, time, work, open, marks, full, _, goal
    }:
      net.Peer{
        addr, seen, fixed, known, token, sought, waits, asked, parts, line,
        size, took, base, high, time, work, open, marks, full, x, goal
      }

def Peer.set.goal(p: net.Peer, x: word.U128) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, waits, asked, parts, line, size,
      took, base, high, time, work, open, marks, full, mark, _
    }:
      net.Peer{
        addr, seen, fixed, known, token, sought, waits, asked, parts, line,
        size, took, base, high, time, work, open, marks, full, mark, x
      }

def Peer.get.waits(p: net.Peer) -> bytes.Bytes:
  match p:
    case net.Peer{
      _, _, _, _, _, _, waits, _, _, _, _, _, _, _, _, _, _, _, _, _, _
    }:
      waits

def Peer.set.waits(p: net.Peer, x: bytes.Bytes) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, _, asked, parts, line, size,
      took, base, high, time, work, open, marks, full, mark, goal
    }:
      net.Peer{
        addr, seen, fixed, known, token, sought, x, asked, parts, line, size,
        took, base, high, time, work, open, marks, full, mark, goal
      }

def Peer.left.go(waits: bytes.Bytes) -> Bool:
  match waits:
    case bytes.BNil{}:
      False{}
    case bytes.BCon{h, t}:
      True{}

# Whether a Tx waits at the peer.
def Peer.left(p: net.Peer) -> Bool:
  Peer.left.go(Peer.get.waits(p))

def Peer.start.put(
  p: net.Peer, base: U32, high: word.U64, time: word.U64, work: word.U128
) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, waits, asked, parts, line, _, _,
      _, _, _, _, _, marks, full, mark, +goal
    }:
      proved = word.U128.is_lt(chain.U128.none(), goal)
      net.Peer{
        addr, seen, fixed, known, token, sought, waits, asked, parts, line, 0,
        0, base, high, time, work, False{}, marks,
        Bool.pick(U32, proved, full, 0), mark, goal
      }

# Starts a peer's walk anew, after the block of the tree at `base`. The
# marks of a line that is not proved are forgotten: this is another line.
def Peer.start(home: tx.Net, c: chain.Chain, p: net.Peer, +base: U32) ->
  net.Peer:
  +l = chain.Chain.link(c, base)
  +none = U32.is_eq(base, chain.NOWHERE())
  next = word.U64.add(chain.Link.high(l), word.U64.from_u32(1))
  high = Bool.pick(word.U64, none, word.U64.zero(), next)
  time = Bool.pick(word.U64, none, Net.start(home), chain.Link.time(l))
  Peer.start.put(p, base, high, time, chain.Link.work(l))

# The place of a verdict among the C's: TOOK 0, HAVE 1, LONE 2, WAIT 3,
# SOON 4, VOID 5.
def Took.rank(t: chain.Took) -> U32:
  match t:
    case chain.Took{}:
      0
    case chain.Have{}:
      1
    case chain.Lone{}:
      2
    case chain.Pass{}:
      3
    case chain.Soon{}:
      4
    case chain.Void{}:
      5

# The hash at a place of a walk's line, or of its marks.
def Line.at(line: word.Tab<hash.Hash>, i: U32) -> hash.Hash:
  word.Tab.get(hash.Hash, chain.Hash.none(), line, i)

# Whether a peer's line is proved: its goal is not 0.
def Peer.aims(p: net.Peer) -> Bool:
  word.U128.is_lt(chain.U128.none(), Peer.get.goal(p))

# The walk of a line that is proved, with the mark that the proof ends at:
# the line's last head is its last mark, its worth its goal, and the walk
# starts anew.
def Peer.head.mark(home: tx.Net, +c: chain.Chain, +p: net.Peer, hash: hash.Hash)
  -> net.Peer:
  +full = Peer.get.full(p)
  +work = Peer.get.work(p)
  more = word.U128.is_lt(chain.Chain.work(c), work)
  ends = Bool.not(Peer.aims(p)) && U32.is_ne(full, 0) && more
  marks = word.Tab.set(hash.Hash, Peer.get.marks(p), full, hash)
  q = Peer.set.full(Peer.set.marks(p, marks), (full + 1 : U32))
  q = Peer.set.mark(Peer.set.goal(q, work), 0)
  word.Bool.if(
    net.Peer,
    ends,
    u => Peer.start(home, c, q, Peer.get.base(p)),
    u => p
  )

def Peer.head.push.put(
  p: net.Peer, hash: hash.Hash, time: word.U64, more: word.U128
) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, waits, asked, parts, line, +size,
      took, base, high, _, work, open, marks, full, mark, goal
    }:
      net.Peer{
        addr, seen, fixed, known, token, sought, waits, asked, parts,
        word.Tab.set(hash.Hash, line, size, hash), (size + 1 : U32), took, base,
        word.U64.add(high, word.U64.from_u32(1)), time,
        word.U128.add(work, more), open, marks, full, mark, goal
      }

# The walk with a head more.
def Peer.head.push(
  home: tx.Net,
  c: chain.Chain,
  p: net.Peer,
  head: bytes.Bytes,
  +hash: hash.Hash,
  d: block.Diff
) -> net.Peer:
  p = Peer.head.push.put(p, hash, block.Head.time(head), block.Diff.work(d))
  Peer.head.mark(home, c, p, hash)

# A full walk of a line not yet proved keeps its last hash as a mark, and
# goes on from it.
def Peer.head.over(+p: net.Peer, over: Bool) -> net.Peer:
  match over:
    case False{}:
      p
    case True{}:
      +full = Peer.get.full(p)
      +last = Line.at(Peer.get.line(p), (Peer.get.size(p) - 1 : U32))
      marks = word.Tab.set(hash.Hash, Peer.get.marks(p), full, last)
      line = word.Tab.set(hash.Hash, Peer.get.line(p), 0, last)
      q = Peer.set.full(Peer.set.marks(p, marks), (full + 1 : U32))
      Peer.set.size(Peer.set.line(q, line), 1)

def Peer.head.take(
  +home: tx.Net,
  +c: chain.Chain,
  +p: net.Peer,
  head: bytes.Bytes,
  hash: hash.Hash,
  d: block.Diff
) -> net.Peer & chain.Took:
  +over = U32.is_eq(Peer.get.size(p), WALK_MOST())
  void = Peer.aims(p) || U32.is_eq(Peer.get.full(p), WALK_MOST())
  word.Bool.if(
    net.Peer & chain.Took,
    over && void,
    u => (
      Peer.start(
        home, c, Peer.set.goal(p, chain.U128.none()), Peer.get.base(p)
      ),
      chain.Void{}
    ),
    u => (
      Peer.head.push(home, c, Peer.head.over(p, over), head, hash, d),
      chain.Took{}
    )
  )

def Peer.head.fits.if(
  home: tx.Net,
  c: chain.Chain,
  +p: net.Peer,
  head: bytes.Bytes,
  hash: hash.Hash,
  d: block.Diff,
  fits: chain.Took,
  ends: Bool
) -> net.Peer & chain.Took:
  match fits ends:
    case chain.Took{} False{}:
      Peer.head.take(home, c, p, head, hash, d)
    case chain.Took{} True{}:
      (p, chain.Pass{})
    case fits _:
      (p, fits)

# A head whose parent is the walk's last, or its base: it is checked as
# the head of the block after it.
def Peer.head.fits(
  +home: tx.Net,
  c: chain.Chain,
  +p: net.Peer,
  +head: bytes.Bytes,
  hash: hash.Hash,
  now: word.U64
) -> net.Peer & chain.Took:
  +time = Peer.get.time(p)
  +d = block.Diff.at(home, Peer.get.high(p), time)
  +size = Peer.get.size(p)
  last = Line.at(Peer.get.line(p), (size - 1 : U32))
  mark = Line.at(Peer.get.marks(p), Peer.get.mark(p))
  ends = Peer.aims(p) && U32.is_ne(size, 0) && hash.Hash.same(last, mark)
  fits = chain.Head.fits(d, head, time, now)
  Peer.head.fits.if(home, c, p, head, hash, d, fits, ends)

def Peer.head.base(
  +home: tx.Net,
  +c: chain.Chain,
  +p: net.Peer,
  head: bytes.Bytes,
  hash: hash.Hash,
  +prev: hash.Hash,
  now: word.U64
) -> net.Peer & chain.Took:
  +place = chain.Chain.find(c, prev)
  lone = U32.is_eq(place, chain.NOWHERE()) && Bool.not(chain.Hash.zero(prev))
  word.Bool.if(
    net.Peer & chain.Took,
    lone,
    u => (p, chain.Lone{}),
    u => Peer.head.fits(
      home, c, Peer.start(home, c, p, place), head, hash, now
    )
  )

def Peer.head.next(
  +home: tx.Net,
  +c: chain.Chain,
  +p: net.Peer,
  +head: bytes.Bytes,
  +hash: hash.Hash,
  +now: word.U64
) -> net.Peer & chain.Took:
  +prev = chain.Head.at(head, 0n)
  +size = Peer.get.size(p)
  last = Line.at(Peer.get.line(p), (size - 1 : U32))
  word.Bool.if(
    net.Peer & chain.Took,
    U32.is_ne(size, 0) && hash.Hash.same(prev, last),
    u => Peer.head.fits(home, c, p, head, hash, now),
    u => Peer.head.base(home, c, p, head, hash, prev, now)
  )

# The head of a block of the tree: the walk starts anew after that block
# unless it holds it.
def Peer.head.have(
  home: tx.Net, +c: chain.Chain, +p: net.Peer, hash: hash.Hash, +place: U32
) -> net.Peer:
  +size = word.U64.from_u32(Peer.get.size(p))
  high = chain.Link.high(chain.Chain.link(c, place))
  +nth = word.U64.sub(word.U64.add(high, size), Peer.get.high(p))
  at = Line.at(Peer.get.line(p), word.U64.lo(nth))
  word.Bool.if(
    net.Peer,
    word.U64.is_lt(nth, size) && hash.Hash.same(hash, at),
    u => p,
    u => Peer.start(home, c, p, place)
  )

# Takes a head into a peer's walk: Took if it is the walk's next, or its
# first, come again (the blocks of a walk come after its heads). The
# head of a block of the tree that the walk does not hold starts the walk
# anew after that block (Have): the peer's line is another now. So does
# any other head whose parent is in the tree, and is not the walk's
# last. A head whose parent is neither is left (Lone), and so is
# one that is no head there (Void) and one ahead of the clock (Soon): the
# walk stands as it was.
#
# A line may be longer than a walk. A full walk of a line not yet proved
# keeps its last hash as a mark, and goes on from it. Proved, the line's
# last head is its last mark, its worth its goal, and the walk starts anew
# from the line's first block: each walk of it now ends at the next mark
# (a head past it is left: Pass), and one that is full before that is of
# another line: the proof is void.
def Peer.head(
  +home: tx.Net,
  +c: chain.Chain,
  +p: net.Peer,
  +head: bytes.Bytes,
  now: word.U64
) -> net.Peer & chain.Took:
  +hash = block.Head.hash(head)
  +place = chain.Chain.find(c, hash)
  first = hash.Hash.same(hash, Line.at(Peer.get.line(p), 0))
  again = U32.is_ne(Peer.get.size(p), 0) && first
  word.Bool.if(
    net.Peer & chain.Took,
    U32.is_ne(place, chain.NOWHERE()),
    u => (Peer.head.have(home, c, p, hash, place), chain.Have{}),
    u => word.Bool.if(
      net.Peer & chain.Took,
      again,
      u => (p, chain.Took{}),
      u => Peer.head.next(home, c, p, head, hash, now)
    )
  )

# The walk, `took` stepped over the blocks that the tree has: `left` are
# those from `took` on.
def Peer.wants.took(left: Nat, +c: chain.Chain, +p: net.Peer) -> net.Peer:
  match left:
    case 0n:
      p
    case 1n+left:
      +took = Peer.get.took(p)
      place = chain.Chain.find(c, Line.at(Peer.get.line(p), took))
      word.Bool.if(
        net.Peer,
        U32.is_ne(place, chain.NOWHERE()),
        u => Peer.wants.took(left, c, Peer.set.took(p, (took + 1 : U32))),
        u => p
      )

# Of a line with marks: its goal is no more than the best block (the proof
# is over), or the walk ends at its mark and the tree has it whole (the
# next walk starts after it), or it is wanted if it ends at its mark.
def Peer.wants.goal(home: tx.Net, +c: chain.Chain, +p: net.Peer) ->
  net.Peer & Bool:
  +size = Peer.get.size(p)
  +took = Peer.get.took(p)
  +mark = Line.at(Peer.get.marks(p), Peer.get.mark(p))
  last = Line.at(Peer.get.line(p), (size - 1 : U32))
  +ends = U32.is_ne(size, 0) && hash.Hash.same(last, mark)
  +next = (Peer.get.mark(p) + 1 : U32)
  none = chain.U128.none()
  goal = Bool.pick(
    word.U128, U32.is_lt(next, Peer.get.full(p)), Peer.get.goal(p), none
  )
  word.Bool.if(
    net.Peer & Bool,
    Bool.not(word.U128.is_lt(chain.Chain.work(c), Peer.get.goal(p))),
    u => (Peer.set.goal(p, chain.U128.none()), False{}),
    u => word.Bool.if(
      net.Peer & Bool,
      ends && U32.is_eq(took, size),
      u => (
        Peer.start(
          home,
          c,
          Peer.set.goal(Peer.set.mark(p, next), goal),
          chain.Chain.find(c, mark)
        ),
        False{}
      ),
      u => (p, ends && U32.is_lt(took, size))
    )
  )

def Peer.wants.go(home: tx.Net, +c: chain.Chain, +p: net.Peer) ->
  net.Peer & Bool:
  more = word.U128.is_lt(chain.Chain.work(c), Peer.get.work(p))
  left = U32.is_lt(Peer.get.took(p), Peer.get.size(p))
  word.Bool.if(
    net.Peer & Bool,
    Peer.aims(p),
    u => Peer.wants.goal(home, c, p),
    u => (p, more && left)
  )

# Whether a block of a peer's walk is wanted: the tree lacks one (`took`
# steps over those that it has), and the walk is worth more than the best
# block; or, of a line with marks, its goal is, and the walk ends at its
# mark. Once the tree has such a walk whole, the next starts after it.
# The peer is given back: asking moves its walk.
def Peer.wants(home: tx.Net, +c: chain.Chain, +p: net.Peer) ->
  net.Peer & Bool:
  left = U32.to_nat((Peer.get.size(p) - Peer.get.took(p) : U32))
  Peer.wants.go(home, c, Peer.wants.took(left, c, p))

# Pool
# ----

# The share of a block that a work and a size ask, the larger of the two
# (times the two limits).
def Pool.share(work: word.U64, size: word.U64) -> word.U128:
  +work = word.U128.mul(work, block.BLOCK_SIZE())
  +size = word.U128.mul(size, block.BLOCK_WORK())
  Bool.pick(word.U128, word.U128.is_lt(size, work), work, size)

# The share of a block that a Tx asks.
def Pend.share(w: Pend) -> word.U128:
  +t = Pend.tx(w)
  Pool.share(Tx.work(t), Tx.size(t))

# Whether a pays more than b for the share that it asks.
def Pend.more(+a: Pend, +b: Pend) -> Bool:
  left = word.U128.scale(Tx.fees(Pend.tx(a)), Pend.share(b))
  right = word.U128.scale(Tx.fees(Pend.tx(b)), Pend.share(a))
  word.U128.is_lt(right, left)

# Why a Tx that its account cannot pay for does not join.
def Pool.poor() -> String:
  "the account cannot pay the fee"

def Pool.takes.end(key: hash.Hash, coin: word.U64, w: Pend) ->
  Maybe<&2, String>:
  match w:
    case Pend{t, mine, used, late, told}:
      poor = word.U64.is_lt(coin, Tx.fees(t))
      same = hash.Hash.same(key, mine)
      why = String.append(
        "the signature is not of the account's ",
        "key, after the transactions of it that wait"
      )
      why = Bool.pick(Maybe<&2, String>, same, None{}, Some{why})
      poor = Bool.pick(Maybe<&2, String>, poor, Some{Pool.poor()}, None{})
      Maybe.or(&2, String, poor, why)

def Pool.takes.one(
  +before: tx.Tx,
  key: hash.Hash,
  +coin: word.U64,
  rest: hash.Hash -> word.U64 -> Maybe<&2, String>,
  same: Bool
) -> Maybe<&2, String>:
  match same:
    case False{}:
      rest(key, coin)
    case True{}:
      +fees = Tx.fees(before)
      word.Bool.if(
        Maybe<&2, String>,
        word.U64.is_lt(coin, fees),
        u => Some{Pool.poor()},
        u => rest(Tx.next(before), word.U64.sub(coin, fees))
      )

# After the first `size` Txs of a pool: of their account, the key and
# the coin that are left for w.
def Pool.takes.go(
  size: Nat, pool: List<&2, Pend>, key: hash.Hash, coin: word.U64, +w: Pend
) -> Maybe<&2, String>:
  match size pool:
    case 0n _:
      Pool.takes.end(key, coin, w)
    case 1n+size Nil{}:
      Pool.takes.end(key, coin, w)
    case 1n+size before <> pool:
      +before = Pend.tx(before)
      Pool.takes.one(
        before,
        key,
        coin,
        key => coin => Pool.takes.go(size, pool, key, coin, w),
        hash.Hash.same(Tx.from(before), Tx.from(Pend.tx(w)))
      )

def Pool.takes.from(
  pool: List<&2, Pend>, w: Pend, size: Nat, from: Maybe<&2, state.Entry>
) -> Maybe<&2, String>:
  match from:
    case Some{state.User{key, coin}}:
      Pool.takes.go(size, pool, key, coin, w)
    case _:
      Some{Pool.poor()}

# Whether the Tx w can land after the best block and the first `size` Txs
# of the pool: its account has the coin for their fees and its own, and
# its key is the account's after them. None if it can; if not, why.
def Pool.takes(+n: Node, +w: Pend, size: Nat) -> Maybe<&2, String>:
  root = chain.Chain.root(Node.get.chain(n))
  from = state.State.get(root, Tx.from(Pend.tx(w)))
  Pool.takes.from(Node.get.pool(n), w, size, from)

# The place in a pool, from `at`, of the Tx of a name.
def Pool.same(pool: List<&2, Pend>, +name: hash.Hash, +at: Nat) ->
  Maybe<&2, Nat>:
  match pool:
    case Nil{}:
      None{}
    case w <> pool:
      word.Bool.if(
        Maybe<&2, Nat>,
        hash.Hash.same(tx.Tx.hash(Pend.tx(w)), name),
        u => Some{at},
        u => Pool.same(pool, name, 1n+at)
      )

def Pend.read.not() -> Result<&2, &2, String, Pend> & Maybe<&2, Nat>:
  (Fail{"not a transaction"}, None{})

def Pend.read.end(+t: tx.Tx, digest: hash.Hash, same: Maybe<&2, Nat>) ->
  Result<&2, &2, String, Pend> & Maybe<&2, Nat>:
  match same:
    case Some{place}:
      (Fail{"already in the pool"}, Some{place})
    case None{}:
      key = sign.Sign.open(Tx.sign(t), digest)
      (Done{Pend{t, key, 0, 0, word.U64.zero()}}, None{})

def Pend.read.new(+n: Node, +t: tx.Tx, digest: hash.Hash, sums: Bool) ->
  Result<&2, &2, String, Pend> & Maybe<&2, Nat>:
  match sums:
    case False{}:
      Pend.read.not()
    case True{}:
      same = Pool.same(Node.get.pool(n), tx.Tx.hash(t), 0n)
      Pend.read.end(t, digest, same)

def Pend.read.sum(+n: Node, +t: tx.Tx, cheap: Bool) ->
  Result<&2, &2, String, Pend> & Maybe<&2, Nat>:
  match cheap:
    case False{}:
      Pend.read.not()
    case True{}:
      +digest = tx.Tx.digest(Node.get.home(n), t)
      sums = Nat.is_eq(sign.Hash.sum(digest), sign.SIGN_SUM())
      Pend.read.new(n, t, digest, sums)

def Pend.read.tx(n: Node, small: Bool, r: Maybe<&2, tx.Tx> & bytes.Reader) ->
  Result<&2, &2, String, Pend> & Maybe<&2, Nat>:
  match r:
    case (None{}, r):
      Pend.read.not()
    case (Some{+t}, r):
      done = Pair.fst(Bool, bytes.Reader, bytes.Reader.done(r))
      +size = Tx.size(t)
      light = word.U64.is_le(Tx.work(t), block.BLOCK_WORK())
      short = word.U64.is_le(size, block.BLOCK_SIZE())
      holds = word.U64.is_le(word.U64.from_nat(tx.Tx.bytes(t)), size)
      Pend.read.sum(n, t, small && done && light && short && holds)

# Reads a Tx's bytes: the Tx, as one of the pool; or why it is none, and
# the place of its equal in the pool. The cheap checks come first: the
# signature's is the last.
def Pend.read(n: Node, +data: bytes.Bytes) ->
  Result<&2, &2, String, Pend> & Maybe<&2, Nat>:
  size = word.U64.from_nat(bytes.Bytes.size(data))
  small = word.U64.is_le(size, block.BLOCK_SIZE())
  Pend.read.tx(n, small, tx.Tx.read()(bytes.Left{data}))

def Pool.put.go(pool: List<&2, Pend>, w: Pend, place: Nat) -> List<&2, Pend>:
  match pool place:
    case pool 0n:
      w <> pool
    case Nil{} 1n+place:
      [w]
    case h <> pool 1n+place:
      h <> Pool.put.go(pool, w, place)

# Puts a Tx in the pool, at a place of it.
def Pool.put(+n: Node, w: Pend, place: Nat) -> Node:
  Node.set.pool(n, Pool.put.go(Node.get.pool(n), w, place))

def Pool.drop.go(pool: List<&2, Pend>, place: Nat) -> List<&2, Pend>:
  match pool place:
    case Nil{} _:
      Nil{}
    case h <> pool 0n:
      pool
    case h <> pool 1n+place:
      h <> Pool.drop.go(pool, place)

# Takes the Tx at a place out of the pool.
def Pool.drop(+n: Node, place: Nat) -> Node:
  Node.set.pool(n, Pool.drop.go(Node.get.pool(n), place))

def Pool.least.more(least: Maybe<&2, Pend>, at: Pend) -> Bool:
  match least:
    case None{}:
      True{}
    case Some{least}:
      Pend.more(least, at)

def Pool.least.last(later: List<&2, hash.Hash>, +from: hash.Hash) -> Bool:
  match later:
    case Nil{}:
      True{}
    case h <> later:
      Bool.not(hash.Hash.same(h, from)) && Pool.least.last(later, from)

# Over the pool, the last Tx first: `i` is the place of the first of them,
# `later` the accounts of those after it, `least` the Tx to give up, of
# those, and `at` its place.
def Pool.least.go(
  rev: List<&2, Pend>,
  +i: Nat,
  +later: List<&2, hash.Hash>,
  +w: Pend,
  +least: Maybe<&2, Pend>,
  +at: Nat
) -> Nat:
  match rev:
    case Nil{}:
      at
    case +p <> rev:
      +from = Tx.from(Pend.tx(p))
      other = Bool.not(hash.Hash.same(from, Tx.from(Pend.tx(w))))
      last = other && Pool.least.last(later, from)
      +less = last && Pend.more(w, p) && Pool.least.more(least, p)
      least = Bool.pick(Maybe<&2, Pend>, less, Some{p}, least)
      at = Bool.pick(Nat, less, i, at)
      Pool.least.go(rev, Nat.sub(i, 1n), from <> later, w, least, at)

# The place of the Tx that a full pool gives up for w: of those that are
# the last of their account's, the one that pays least, if w pays more
# (the latest come, of two that pay the same). The pool's size if there
# is none.
def Pool.least(n: Node, w: Pend) -> Nat:
  +pool = Node.get.pool(n)
  +size = List.length(&2, Pend, pool)
  rev = List.reverse(&2, Pend, pool)
  Pool.least.go(rev, Nat.sub(size, 1n), Nil{}, w, None{}, size)

# A unit: an account's Txs that are in no block, up to one of them: the
# account, that last Tx's hash, the sums of their fees, work and sizes,
# whether they are more than one, whether it may not bid (`out`: one of
# them is marked, or the first could not pay), and the last one's mark.
type Bid is Data:
  Bid{
    from: hash.Hash,
    last: hash.Hash,
    fees: word.U64,
    work: word.U64,
    room: word.U64,
    many: Bool,
    out: Bool,
    late: U32
  }

def Bid.from(u: Bid) -> hash.Hash:
  match u:
    case Bid{from, last, fees, work, room, many, out, late}:
      from

# The unit of an account among those of a walk so far, if it has one.
def Bids.of(units: List<&2, Bid>, +from: hash.Hash) -> Maybe<&2, Bid>:
  match units:
    case Nil{}:
      None{}
    case +u <> units:
      word.Bool.if(
        Maybe<&2, Bid>,
        hash.Hash.same(Bid.from(u), from),
        x => Some{u},
        x => Bids.of(units, from)
      )

# The units of a walk without an account's.
def Bids.less(units: List<&2, Bid>, +from: hash.Hash) -> List<&2, Bid>:
  match units:
    case Nil{}:
      Nil{}
    case +u <> units:
      +rest = Bids.less(units, from)
      same = hash.Hash.same(Bid.from(u), from)
      Bool.pick(List<&2, Bid>, same, rest, u <> rest)

# A unit with one Tx more, of a mark: no marked Tx bids after another,
# and none after a marked one.
def Bid.more(+t: tx.Tx, +late: U32, before: Bid) -> Bid:
  match before:
    case Bid{from, _, fees, work, room, _, out, mark}:
      free = U32.is_eq(late, 0) && U32.is_eq(mark, 0)
      fees = word.U64.add(Tx.fees(t), fees)
      work = word.U64.add(Tx.work(t), work)
      room = word.U64.add(Tx.size(t), room)
      out = out || Bool.not(free)
      Bid{from, tx.Tx.hash(t), fees, work, room, True{}, out, late}

# The unit of a Tx that is in no block: itself, after its account's unit
# so far, if it has one. A Tx that could not pay alone bids in none.
def Bid.next(w: Pend, before: Maybe<&2, Bid>) -> Bid:
  match w before:
    case Pend{+t, _, _, +late, _} None{}:
      out = U32.is_eq((late .&. 2 : U32), 2)
      Bid{
        Tx.from(t), tx.Tx.hash(t), Tx.fees(t), Tx.work(t), Tx.size(t),
        False{}, out, late
      }
    case Pend{t, _, _, late, _} Some{before}:
      Bid.more(t, late, before)

# Whether fees for a share pay more than the best unit so far does for its
# own.
def Node.pack.more(
  fees: word.U64, asks: word.U128, best: Maybe<&2, Bid>
) -> Bool:
  match best:
    case None{}:
      True{}
    case Some{Bid{from, last, paid, work, room, many, out, late}}:
      left = word.U128.scale(fees, Pool.share(work, room))
      right = word.U128.scale(paid, asks)
      word.U128.is_lt(right, left)

# The better of a unit and the best before it, to put next in the block
# being built: it may bid, fits whole in what the block has left (`work`
# and `size` are in it), pays more, and, if it is of many, its share fits
# what the units of many that failed left of one block's (`lost`).
def Node.pack.pick(
  +u: Bid,
  work: word.U64,
  size: word.U64,
  lost: word.U128,
  +best: Maybe<&2, Bid>
) -> Maybe<&2, Bid>:
  match u:
    case Bid{from, last, fees, +load, +room, many, out, late}:
      +asks = Pool.share(load, room)
      light = word.U64.is_le(word.U64.add(work, load), block.BLOCK_WORK())
      short = word.U64.is_le(word.U64.add(size, room), block.BLOCK_SIZE())
      whole = Pool.share(block.BLOCK_WORK(), block.BLOCK_SIZE())
      spare = Bool.not(word.U128.is_lt(whole, word.U128.add(lost, asks)))
      fits = Bool.not(out) && light && short && (Bool.not(many) || spare)
      more = fits && Node.pack.more(fees, asks, best)
      Bool.pick(Maybe<&2, Bid>, more, Some{u}, best)

def Node.pack.best.one(
  +units: List<&2, Bid>,
  work: word.U64,
  size: word.U64,
  lost: word.U128,
  best: Maybe<&2, Bid>,
  w: Pend,
  +from: hash.Hash,
  rest: List<&2, Bid> -> Maybe<&2, Bid> -> Maybe<&2, Bid>,
  free: Bool
) -> Maybe<&2, Bid>:
  match free:
    case False{}:
      rest(Bids.less(units, from), best)
    case True{}:
      +u = Bid.next(w, Bids.of(units, from))
      best = Node.pack.pick(u, work, size, lost, best)
      rest(u <> Bids.less(units, from), best)

# The unit that pays most, of a pool walked in its order: each Tx that is
# in no block makes its account's unit one longer.
def Node.pack.best(
  pool: List<&2, Pend>,
  units: List<&2, Bid>,
  +work: word.U64,
  +size: word.U64,
  +lost: word.U128,
  best: Maybe<&2, Bid>
) -> Maybe<&2, Bid>:
  match pool:
    case Nil{}:
      best
    case +w <> pool:
      Node.pack.best.one(
        units,
        work,
        size,
        lost,
        best,
        w,
        Tx.from(Pend.tx(w)),
        units => best => Node.pack.best(pool, units, work, size, lost, best),
        U32.is_eq(Pend.used(w), 0)
      )

# The Txs of a unit, in their order: its account's that are in no block,
# up to its last.
def Bid.txs(pool: List<&2, Pend>, +from: hash.Hash, +last: hash.Hash) ->
  List<&2, Pend>:
  match pool:
    case Nil{}:
      Nil{}
    case +w <> pool:
      +t = Pend.tx(w)
      of = U32.is_eq(Pend.used(w), 0) && hash.Hash.same(Tx.from(t), from)
      +rest = word.Bool.if(
        List<&2, Pend>,
        hash.Hash.same(tx.Tx.hash(t), last),
        x => Nil{},
        x => Bid.txs(pool, from, last)
      )
      Bool.pick(List<&2, Pend>, of, w <> rest, rest)

def Bid.land.took(
  name: hash.Hash,
  rest: exec.Land -> Result<&2, &2, hash.Hash, exec.Land>,
  land: Result<&2, &2, String, exec.Land>
) -> Result<&2, &2, hash.Hash, exec.Land>:
  match land:
    case Fail{why}:
      Fail{name}
    case Done{land}:
      rest(land)

def Bid.land.one(
  +w: Pend,
  home: tx.Net,
  height: word.U64,
  rest: exec.Land -> Result<&2, &2, hash.Hash, exec.Land>,
  land: exec.Land
) -> Result<&2, &2, hash.Hash, exec.Land>:
  match land:
    case exec.Land{book, root, why, left}:
      +t = Pend.tx(w)
      took = exec.Tx.apply(home, book, root, t, Pend.key(w), height)
      Bid.land.took(tx.Tx.hash(t), rest, took)

# Runs a unit's Txs in their order, each on what the one before left: what
# the last left, or the hash of the first that is not valid.
def Bid.land(
  txs: List<&2, Pend>, +home: tx.Net, +height: word.U64, land: exec.Land
) -> Result<&2, &2, hash.Hash, exec.Land>:
  match txs:
    case Nil{}:
      Done{land}
    case w <> txs:
      Bid.land.one(
        w, home, height, land => Bid.land(txs, home, height, land), land
      )

# The pool with each Tx of a unit at its place of the block being built,
# after `txns` others (`open`: the unit's last was not passed yet).
def Pool.land(
  pool: List<&2, Pend>,
  +from: hash.Hash,
  +last: hash.Hash,
  +txns: U32,
  +open: Bool
) -> List<&2, Pend>:
  match pool:
    case Nil{}:
      Nil{}
    case +w <> pool:
      +t = Pend.tx(w)
      mine = hash.Hash.same(Tx.from(t), from)
      +of = open && U32.is_eq(Pend.used(w), 0) && mine
      +place = (txns + 1 : U32)
      ends = hash.Hash.same(tx.Tx.hash(t), last)
      txns = Bool.pick(U32, of, place, txns)
      rest = Pool.land(pool, from, last, txns, open && Bool.not(ends))
      Bool.pick(Pend, of, Pend.use(w, place), w) <> rest

# The pool after a unit landed: every 2 falls (a Tx that could not pay
# alone may be paid now).
def Pool.fall(pool: List<&2, Pend>) -> List<&2, Pend>:
  match pool:
    case Nil{}:
      Nil{}
    case +w <> pool:
      +late = Pend.late(w)
      falls = U32.is_eq((late .&. 2 : U32), 2)
      w = Bool.pick(Pend, falls, Pend.mark(w, (late .&. 1 : U32)), w)
      w <> Pool.fall(pool)

# The pool with one more mark on the Tx of a name.
def Pool.late(pool: List<&2, Pend>, +name: hash.Hash, +bit: U32) ->
  List<&2, Pend>:
  match pool:
    case Nil{}:
      Nil{}
    case +w <> pool:
      same = hash.Hash.same(tx.Tx.hash(Pend.tx(w)), name)
      marked = Pend.mark(w, (Pend.late(w) .|. bit : U32))
      Bool.pick(Pend, same, marked, w) <> Pool.late(pool, name, bit)

# The block being built with a unit's Txs more.
def Draft.adds(txs: List<&2, Pend>, d: Draft) -> Draft:
  match txs:
    case Nil{}:
      d
    case w <> txs:
      +t = Pend.tx(w)
      Draft.adds(txs, Draft.add(d, Tx.work(t), Tx.size(t)))

# A unit that was run. If it landed, its Txs are in the block being built;
# if one of them is not valid, the node is as it was but for that Tx's
# mark (1 in a unit of many, whose share is then lost; 2 alone).
def Node.pack.took(
  +n: Node,
  +u: Bid,
  +lost: word.U128,
  rest: Node -> word.U128 -> Node,
  txs: List<&2, Pend>,
  land: Result<&2, &2, hash.Hash, exec.Land>
) -> Node:
  match u land:
    case Bid{from, last, fees, work, room, +many, out, late} Fail{name}:
      pool = Pool.late(Node.get.pool(n), name, Bool.pick(U32, many, 1, 2))
      more = word.U128.add(lost, Pool.share(work, room))
      rest(Node.set.pool(n, pool), Bool.pick(word.U128, many, more, lost))
    case Bid{from, last, _, _, _, _, _, _} Done{exec.Land{book, root, why, _}}:
      +d = Node.get.draft(n)
      pool = Pool.land(Node.get.pool(n), from, last, Draft.txns(d), True{})
      pool = Pool.fall(pool)
      c = chain.Chain.built(Node.get.chain(n), book, root)
      n = Node.set.draft(Node.set.chain(n, c), Draft.adds(txs, d))
      rest(Node.set.why(Node.set.pool(n, pool), why), lost)

def Node.pack.txs(pool: List<&2, Pend>, u: Bid) -> List<&2, Pend>:
  match u:
    case Bid{from, last, fees, work, room, many, out, late}:
      Bid.txs(pool, from, last)

# The unit that pays most is run on the state of the block being built,
# all of it or none.
def Node.pack.put(
  +n: Node,
  +lost: word.U128,
  rest: Node -> word.U128 -> Node,
  best: Maybe<&2, Bid>
) -> Node:
  match best:
    case None{}:
      n
    case Some{+u}:
      +c = Node.get.chain(n)
      +txs = Node.pack.txs(Node.get.pool(n), u)
      land = Bid.land(
        txs,
        Node.get.home(n),
        Node.height(n),
        exec.Land{chain.Chain.book(c), chain.Chain.state(c), "", 0n}
      )
      Node.pack.took(n, u, lost, rest, txs, land)

def Node.pack.go(turns: Nat, +n: Node, +lost: word.U128) -> Node:
  match turns:
    case 0n:
      n
    case 1n+turns:
      +d = Node.get.draft(n)
      pool = Node.get.pool(n)
      best = Node.pack.best(
        pool, Nil{}, Draft.work(d), Draft.size(d), lost, None{}
      )
      Node.pack.put(n, lost, n => lost => Node.pack.go(turns, n, lost), best)

# Puts in the block being built the units of the pool, while one fits
# whole: the one whose sums pay most, all of it or none: a Tx that pays
# well lands its account's Txs before it. If one of a unit of many cannot
# pay, the state is as it was, and the unit's share is lost to this
# block's units of many: one block's at most. (A turn puts a unit in the
# block or marks a Tx, each of which has two marks: three times the
# pool's Txs and one are the most.)
def Node.pack(+n: Node) -> Node:
  turns = List.length(&2, Pend, Node.get.pool(n))
  Node.pack.go(1n+Nat.mul(3n, turns), n, word.U128.wide(word.U64.zero(), 0n))

# The blocks that left the best line, the first of them first: from the
# block at `was` back, `turns` of them at the most.
def Node.fill.left(
  turns: Nat, +c: chain.Chain, +was: U32, +left: List<&2, U32>
) -> List<&2, U32>:
  match turns:
    case 0n:
      left
    case 1n+turns:
      stays = U32.is_eq(was, chain.NOWHERE()) || chain.Chain.leads(c, was)
      prev = chain.Link.prev(chain.Chain.link(c, was))
      word.Bool.if(
        List<&2, U32>,
        stays,
        u => left,
        u => Node.fill.left(turns, c, prev, was <> left)
      )

def Node.fill.one(
  +n: Node, +at: Nat, next: Node -> Nat -> Node, w: Pend, room: Bool
) -> Node:
  match room:
    case True{}:
      next(Pool.put(n, w, at), 1n+at)
    case False{}:
      next(n, at)

# Puts a block's Txs back in the pool, from the place `at` on, while it
# has room: the Txs of the block at `place`, from the Tx i on, each as
# the block has it, with the key that the file keeps for it; no signature
# is opened.
def Node.fill.txns(
  txns: List<&2, tx.Tx>,
  +place: U32,
  +i: Nat,
  +n: Node,
  at: Nat,
  rest: Node -> Nat -> Node
) -> Node:
  match txns:
    case Nil{}:
      rest(n, at)
    case t <> txns:
      size = List.length(&2, Pend, Node.get.pool(n))
      key = chain.Chain.key(Node.get.chain(n), place, i)
      Node.fill.one(
        n,
        at,
        n => at => Node.fill.txns(txns, place, 1n+i, n, at, rest),
        Pend{t, key, 0, 0, word.U64.zero()},
        Nat.is_lt(size, POOL_SIZE())
      )

def Node.fill.back(left: List<&2, U32>, +n: Node, at: Nat) -> Node:
  match left:
    case Nil{}:
      n
    case +place <> left:
      b = chain.Chain.block(Node.get.chain(n), place)
      Node.fill.txns(
        chain.Block.txns(b),
        place,
        0n,
        n,
        at,
        n => at => Node.fill.back(left, n, at)
      )

def Node.fill.kept(+n: Node, +w: Pend, why: Maybe<&2, String>) -> Node:
  match why:
    case None{}:
      pool = List.append(&2, Pend, Node.get.pool(n), [w])
      Node.set.pool(n, pool)
    case Some{why}:
      n

# Asks each Tx of a pool again, in the order they came, whether it can
# land after those kept so far, which are the node's pool.
def Node.fill.keep(pool: List<&2, Pend>, +n: Node) -> Node:
  match pool:
    case Nil{}:
      n
    case +w <> pool:
      +w = Pend.mark(Pend.use(w, 0), (Pend.late(w) .&. 1 : U32))
      n = Node.fill.kept(n, w, Pool.takes(n, w, POOL_SIZE()))
      Node.fill.keep(pool, n)

# A node that mines builds its block again: no other runs a Tx that no
# block holds.
def Node.fill.pack(+n: Node, mine: Maybe<&2, hash.Hash>) -> Node:
  match mine:
    case None{}:
      n
    case Some{mine}:
      Node.pack(n)

def Node.fill.end(+n: Node) -> Node:
  +n = Node.set.draft(n, Draft.none(Node.get.draft(n)))
  Node.job(Node.set.why(Node.fill.pack(n, Node.get.mine(n)), ""))

def Node.fill.go(+n: Node, +was: U32, stood: chain.Chain & Bool) -> Node:
  match stood:
    case (+c, ok):
      turns = U32.to_nat(chain.Chain.size(c))
      left = Node.fill.left(turns, c, was, Nil{})
      +n = Node.fill.back(left, Node.set.chain(n, c), 0n)
      pool = Node.get.pool(n)
      Node.fill.end(Node.fill.keep(pool, Node.set.pool(n, Nil{})))

# After the best block changed, from the one at `was`: the state stands
# after it; the Txs of the blocks that left the best line go back to the
# pool, before the others, as they came before them, while it has room;
# the Txs that can no longer land leave it; and a node that mines builds
# its block again.
def Node.fill(+n: Node, was: U32) -> Node:
  +c = Node.get.chain(n)
  home = Node.get.home(n)
  Node.fill.go(n, was, chain.Chain.stand(home, c, chain.Chain.tip(c)))

# The clock, in seconds.
def Node.clock(n: Node) -> word.U64:
  word.U64.div(Node.get.now(n), word.U64{1000, 0})

# Tells a Tx of the pool to the peers, but to the one it came from.
def Node.tx.tell(+n: Node, data: bytes.Bytes, from: Maybe<&2, net.Addr>) ->
  Node & Bool:
  net = net.Net.tell(Node.get.net(n), Node.get.now(n), from, 't', data)
  (Node.set.why(Node.set.net(n, net), "waits for the next block"), True{})

# A Tx joins the pool, told in this second of the clock.
def Node.tx.put(
  +n: Node, data: bytes.Bytes, from: Maybe<&2, net.Addr>, w: Pend
) -> Node & Bool:
  w = Pend.tell(w, Node.clock(n))
  pool = List.append(&2, Pend, Node.get.pool(n), [w])
  n = Node.set.draft(n, Draft.old(Node.get.draft(n)))
  Node.tx.tell(Node.set.pool(n, pool), data, from)

# The second in which the Tx at a place of a pool was last told again.
def Pool.told(pool: List<&2, Pend>, place: Nat) -> word.U64:
  match pool place:
    case Nil{} place:
      word.U64.zero()
    case w <> pool 0n:
      Pend.told(w)
    case w <> pool 1n+place:
      Pool.told(pool, place)

# A pool, the Tx at a place of it told again at a second.
def Pool.tell(pool: List<&2, Pend>, place: Nat, time: word.U64) ->
  List<&2, Pend>:
  match pool place:
    case Nil{} place:
      Nil{}
    case w <> pool 0n:
      Pend.tell(w, time) <> pool
    case w <> pool 1n+place:
      w <> Pool.tell(pool, place, time)

# A Tx that came, and that the pool has at the place `same`: one that a
# wallet gives again, in a second when it was not told, is told again as
# the first time.
def Node.tx.same(
  +n: Node,
  data: bytes.Bytes,
  from: Maybe<&2, net.Addr>,
  same: Maybe<&2, Nat>
) -> Node & Bool:
  match from same:
    case None{} Some{+place}:
      +pool = Node.get.pool(n)
      +time = Node.clock(n)
      word.Bool.if(
        Node & Bool,
        word.U64.is_eq(Pool.told(pool, place), time),
        u => (n, False{}),
        u =>
          Node.tx.tell(
            Node.set.pool(n, Pool.tell(pool, place, time)), data, None{}
          )
      )
    case _ _:
      (n, False{})

def Node.tx.full(
  +n: Node,
  data: bytes.Bytes,
  from: Maybe<&2, net.Addr>,
  w: Pend,
  +least: Nat,
  full: Bool
) -> Node & Bool:
  match full:
    case False{}:
      Node.tx.put(n, data, from, w)
    case True{}:
      size = List.length(&2, Pend, Node.get.pool(n))
      +n = Node.set.why(n, "the pool is full, and pays more")
      word.Bool.if(
        Node & Bool,
        Nat.is_lt(least, size),
        u => Node.tx.put(Pool.drop(n, least), data, from, w),
        u => (n, False{})
      )

def Node.tx.takes(
  +n: Node,
  data: bytes.Bytes,
  from: Maybe<&2, net.Addr>,
  +w: Pend,
  why: Maybe<&2, String>
) -> Node & Bool:
  match why:
    case Some{why}:
      (Node.set.why(n, why), False{})
    case None{}:
      size = List.length(&2, Pend, Node.get.pool(n))
      full = Nat.is_eq(size, POOL_SIZE())
      Node.tx.full(n, data, from, w, Pool.least(n, w), full)

def Node.tx.read(
  +n: Node,
  data: bytes.Bytes,
  from: Maybe<&2, net.Addr>,
  w: Result<&2, &2, String, Pend> & Maybe<&2, Nat>
) -> Node & Bool:
  match w:
    case (Fail{why}, same):
      Node.tx.same(Node.set.why(n, why), data, from, same)
    case (Done{+w}, same):
      size = List.length(&2, Pend, Node.get.pool(n))
      Node.tx.takes(n, data, from, w, Pool.takes(n, w, size))

# Takes a Tx's bytes, from a peer or a wallet (from None): True if it
# joined the pool, or waits in it and a wallet gives it again, in a second
# when it was not told: then it is told to the peers, and waits for the
# next block that is built; False if not. The node's `why` says which.
def Node.tx(+n: Node, +data: bytes.Bytes, from: Maybe<&2, net.Addr>) ->
  Node & Bool:
  Node.tx.read(n, data, from, Pend.read(n, data))

# Acts, the last first, after these packets, the first first.
def Acts.sent(sent: List<&2, net.Sent>, acts: List<&2, Act>) -> List<&2, Act>:
  match sent:
    case Nil{}:
      acts
    case s <> sent:
      Acts.sent(sent, Send{s} <> acts)

def Node.drain.put(n: Node, sent: List<&2, net.Sent>, t: Todo) -> Node:
  match t:
    case Todo{acts, dead}:
      Node.set.todo(n, Todo{Acts.sent(sent, acts), dead})

def Node.drain.go(+n: Node, r: net.Net & List<&2, net.Sent>) -> Node:
  match r:
    case (nets, sent):
      Node.drain.put(Node.set.net(n, nets), sent, Node.get.todo(n))

# The node with the packets that its Net was told to send among what it
# leaves to its loop, in their order: so what it leaves is one list, in
# the order it was asked.
def Node.drain(+n: Node) -> Node:
  Node.drain.go(n, net.Net.flush(Node.get.net(n)))

def Node.act.go(+n: Node, a: Act, t: Todo) -> Node:
  match t:
    case Todo{acts, dead}:
      Node.set.todo(n, Todo{a <> acts, dead})

# The node with one thing more left to its loop, after its packets so far.
def Node.act(n: Node, a: Act) -> Node:
  +n = Node.drain(n)
  Node.act.go(n, a, Node.get.todo(n))

# A line to print.
def Node.say(n: Node, line: String) -> Node:
  Node.act(n, Say{line})

# A block to write at the end of the chain's file, before its keys.
def Node.keep(n: Node, block: bytes.Bytes, keys: bytes.Bytes) -> Node:
  Node.act(n, Keep{block, keys})

def Net.peers(net: net.Net) -> List<&2, net.Peer>:
  match net:
    case net.Net{sent, name, secret, peers, seen, owed, paid}:
      peers

# A Net with these peers.
def Net.set.peers(net: net.Net, peers: List<&2, net.Peer>) -> net.Net:
  match net:
    case net.Net{sent, name, secret, _, seen, owed, paid}:
      net.Net{sent, name, secret, peers, seen, owed, paid}

# The node with this peer where the one of its address was.
def Node.put(+n: Node, p: net.Peer) -> Node:
  Node.set.net(n, net.Net.put(Node.get.net(n), p))

def Node.with.go(n: Node, f: Node -> net.Peer -> Node, p: Maybe<&2, net.Peer>)
  -> Node:
  match p:
    case None{}:
      n
    case Some{p}:
      f(n)(p)

# What f makes of the node and of its peer at addr: the node, if it has
# none there.
def Node.with(+n: Node, addr: net.Addr, f: Node -> net.Peer -> Node) -> Node:
  Node.with.go(n, f, net.Net.find(Node.get.net(n), addr))

# The first Tx that waits at the peer is taken, as one that it says.
def Node.turn.take(n: Node, +p: net.Peer) -> Node:
  +waits = Peer.get.waits(p)
  size = word.U64.from_bytes(bytes.Bytes.vec(8n, waits))
  +size = word.U64.to_nat(size)
  +body = bytes.Bytes.drop(8n, waits)
  n = Node.put(n, Peer.set.waits(p, bytes.Bytes.drop(size, body)))
  took = Node.tx(n, bytes.Bytes.take(size, body), Some{net.Peer.addr(p)})
  Pair.fst(Node, Bool, took)

def Node.turn.one(+n: Node, +p: net.Peer) -> Node:
  word.Bool.if(Node, Peer.left(p), u => Node.turn.take(n, p), u => n)

def Node.turn.go(peers: List<&2, net.Peer>, n: Node) -> Node:
  match peers:
    case Nil{}:
      n
    case p <> peers:
      at = net.Peer.addr(p)
      Node.turn.go(peers, Node.with(n, at, n => p => Node.turn.one(n, p)))

# Takes the first Tx that waits at each peer: so between two readings of
# the socket a node opens one signature a peer, whatever the peers say, and
# loses no Tx for it.
def Node.turn(+n: Node) -> Node:
  Node.turn.go(Net.peers(Node.get.net(n)), n)

def Node.left.go(peers: List<&2, net.Peer>) -> Bool:
  match peers:
    case Nil{}:
      False{}
    case p <> peers:
      Peer.left(p) || Node.left.go(peers)

# Whether a Tx still waits at a peer.
def Node.left(n: Node) -> Bool:
  Node.left.go(Net.peers(Node.get.net(n)))

def Node.wants.con(p: net.Peer, r: List<&2, net.Peer> & Bool) ->
  List<&2, net.Peer> & Bool:
  match r:
    case (peers, found):
      (p <> peers, found)

def Node.wants.one(
  r: net.Peer & Bool,
  +peers: List<&2, net.Peer>,
  hash: hash.Hash,
  rest: Unit -> List<&2, net.Peer> & Bool
) -> List<&2, net.Peer> & Bool:
  match r:
    case (+p, wants):
      next = Line.at(Peer.get.line(p), Peer.get.took(p))
      word.Bool.if(
        List<&2, net.Peer> & Bool,
        wants && hash.Hash.same(next, hash),
        u => (p <> peers, True{}),
        u => Node.wants.con(p, rest(Unit{}))
      )

# The peers, each asked in turn whether it wants a block, up to the first
# whose walk's next is the block of this hash: whether there is one.
def Node.wants.go(
  peers: List<&2, net.Peer>, +home: tx.Net, +c: chain.Chain, +hash: hash.Hash
) -> List<&2, net.Peer> & Bool:
  match peers:
    case Nil{}:
      (Nil{}, False{})
    case p <> +peers:
      Node.wants.one(
        Peer.wants(home, c, p),
        peers,
        hash,
        u => Node.wants.go(peers, home, c, hash)
      )

def Node.wants.end(+n: Node, r: List<&2, net.Peer> & Bool) -> Node & Bool:
  match r:
    case (peers, found):
      (Node.set.net(n, Net.set.peers(Node.get.net(n), peers)), found)

# Whether the block of this hash is wanted: it is the next of a walk.
def Node.wants(+n: Node, hash: hash.Hash) -> Node & Bool:
  peers = Net.peers(Node.get.net(n))
  home = Node.get.home(n)
  Node.wants.end(n, Node.wants.go(peers, home, Node.get.chain(n), hash))

def Node.holds.go(held: List<&2, Maybe<&2, Held>>, +hash: hash.Hash) -> Bool:
  match held:
    case Nil{}:
      False{}
    case None{} <> held:
      Node.holds.go(held, hash)
    case Some{Held{data, at}} <> held:
      hash.Hash.same(at, hash) || Node.holds.go(held, hash)

# Whether a block of this hash is held.
def Node.holds(n: Node, hash: hash.Hash) -> Bool:
  Node.holds.go(Node.get.held(n), hash)

# Holds a block for later, in place of the oldest one held.
def Node.hold(+n: Node, data: bytes.Bytes, hash: hash.Hash) -> Node:
  +next = Node.get.held_next(n)
  at = U32.to_nat((next % 64 : U32))
  held = {Some{Held{data, hash}} : Maybe<&2, Held>}
  held = List.set(&2, Maybe<&2, Held>, Node.get.held(n), at, held)
  Node.set.held_next(Node.set.held(n, held), (next + 1 : U32))

def Took.took(t: chain.Took) -> Bool:
  match t:
    case chain.Took{}:
      True{}
    case _:
      False{}

# A block taken is left to the loop, which writes it to the chain's
# file, before its keys: it is the tree's last.
def Node.add.keep(n: Node, +c: chain.Chain, data: bytes.Bytes) -> Node:
  last = (chain.Chain.size(c) - 1 : U32)
  Node.keep(n, data, chain.Chain.keys(c, last))

# The node after its chain was given a block's bytes.
def Node.add.took(+n: Node, data: bytes.Bytes, r: chain.Chain & chain.Took) ->
  Node & chain.Took:
  match r:
    case (+c, +t):
      +n = Node.set.chain(n, c)
      took = Took.took(t)
      (word.Bool.if(Node, took, u => Node.add.keep(n, c, data), u => n), t)

def Node.add.want(+data: bytes.Bytes, r: Node & Bool) -> Node & chain.Took:
  match r:
    case (n, False{}):
      (n, chain.Pass{})
    case (+n, True{}):
      home = Node.get.home(n)
      c = Node.get.chain(n)
      r = chain.Chain.add(home, c, data, True{}, Node.clock(n))
      Node.add.took(n, data, r)

def Node.add.go(+data: bytes.Bytes, r: Node & chain.Took) ->
  Node & chain.Took:
  match r:
    case (n, chain.Pass{}):
      hash = block.Head.hash(block.Block.head(data))
      Node.add.want(data, Node.wants(n, hash))
    case (n, t):
      (n, t)

# Gives a block's bytes to the chain, as wanted if it is the next of a
# walk. (Who needs the head of a block that is not taken makes it.)
def Node.add(+n: Node, +data: bytes.Bytes) -> Node & chain.Took:
  home = Node.get.home(n)
  r = chain.Chain.add(home, Node.get.chain(n), data, False{}, Node.clock(n))
  Node.add.go(data, Node.add.took(n, data, r))

# The hashes of the best line that a question names, after b: `turns` at
# the most, from the height h down, by `step`; i were named.
def Node.ask.line(
  turns: Nat,
  +c: chain.Chain,
  +h: word.U64,
  +step: word.U64,
  +i: U32,
  +b: bytes.Bytes
) -> bytes.Bytes:
  match turns:
    case 0n:
      b
    case 1n+turns:
      under = word.U64.is_lt(step, h)
      +low = Bool.pick(word.U64, under, word.U64.sub(h, step), word.U64.zero())
      one = word.U64.from_u32(1)
      next = Bool.pick(word.U64, U32.is_lt(i, 3), one, word.U64.add(step, step))
      place = chain.Chain.line(c, word.U64.lo(low))
      hash = chain.Link.hash(chain.Chain.link(c, place))
      word.Bool.if(
        bytes.Bytes,
        word.U64.is_zero(h),
        u => b,
        u => Node.ask.line(
          turns, c, low, next, (i + 1 : U32), hash.Bytes.push_hash(b, hash)
        )
      )

# The block that a question's answer comes after.
def Node.ask.at(c: chain.Chain, +p: net.Peer, +want: Bool, +more: Bool) ->
  hash.Hash:
  +base = Peer.get.base(p)
  +took = Peer.get.took(p)
  +size = Peer.get.size(p)
  based = U32.is_ne(base, chain.NOWHERE()) && (want || more)
  at = chain.Link.hash(chain.Chain.link(c, base))
  at = Bool.pick(hash.Hash, based, at, chain.Hash.none())
  +first = want && U32.is_ne(took, 0)
  last = Bool.not(first) && more && U32.is_ne(size, 0)
  a = Line.at(Peer.get.line(p), (took - 1 : U32))
  b = Line.at(Peer.get.line(p), (size - 1 : U32))
  Bool.pick(hash.Hash, last, b, Bool.pick(hash.Hash, first, a, at))

def Node.ask.send(+n: Node, p: net.Peer, +want: Bool, +more: Bool) -> Node:
  +c = Node.get.chain(n)
  +p = Peer.set.asked(p, Node.get.now(n))
  +b = bytes.Bytes.push_u64(bytes.BNil{}, net.Peer.token(p))
  at = hash.Bytes.push_hash(b, Node.ask.at(c, p, want, more))
  b = Bool.pick(bytes.Bytes, want || more, at, b)
  one = word.U64.from_u32(1)
  b = Node.ask.line(29n, c, Node.height(n), one, 0, b)
  b = hash.Bytes.push_hash(b, chain.Hash.none())
  kind = Bool.pick(Char, more, 'n', 'g')
  net = net.Net.put(Node.get.net(n), p)
  Node.set.net(n, net.Net.send(net, net.Peer.addr(p), kind, b))

def Node.ask.go(+n: Node, must: Bool, r: net.Peer & Bool) -> Node:
  match r:
    case (+p, +want):
      more = Bool.not(want) && (Peer.aims(p) || Peer.get.open(p))
      since = word.U64.sub(Node.get.now(n), Peer.get.asked(p))
      early = Bool.not(must) && word.U64.is_lt(since, ASK_WAIT())
      word.Bool.if(
        Node,
        early,
        u => Node.put(n, p),
        u => Node.ask.send(n, p, want, more)
      )

# Asks a peer for what this node lacks of its line. With a walk of it that
# is wanted, the blocks ('g') after the last block that the tree has of
# the walk; with one that is not, the heads ('n') after its last, or after
# its base if it has none, if the peer's last answer of heads was full (a
# short one is the end of the peer's line: such a walk is stale) or its
# line has a mark to reach; else the blocks after this node's best. The
# question says the peer's token, names that block, then the best line's
# hashes: the last one,
# each of the first 4 one lower than the one before, then twice as far
# each time, then 32 zeros (the hash before the first block). Not twice
# within ASK_WAIT, unless it `must`: the last answer came.
def Node.ask(+n: Node, p: net.Peer, must: Bool) -> Node:
  home = Node.get.home(n)
  Node.ask.go(n, must, Peer.wants(home, Node.get.chain(n), p))

def Net.get.owed(net: net.Net, i: U32) -> word.U64:
  match net:
    case net.Net{sent, name, secret, peers, seen, owed, paid}:
      word.Tab.get(word.U64, word.U64.zero(), owed, i)

def Net.set.owed(net: net.Net, i: U32, x: word.U64) -> net.Net:
  match net:
    case net.Net{sent, name, secret, peers, seen, owed, paid}:
      owed = word.Tab.set(word.U64, owed, i, x)
      net.Net{sent, name, secret, peers, seen, owed, paid}

# The count of an address that has no place: after the 64 places, that of
# its IP's share, one of 64 (by this node's token for the IP alone).
def Node.owes.share(net: net.Net, to: net.Addr) -> U32:
  match to:
    case net.Addr{host, port}:
      token = net.Net.token(net, net.Addr{host, 0})
      (64 + (word.U64.lo(token) .&. 63 : U32) : U32)

def Node.owes.at(net: net.Net, to: net.Addr, place: Maybe<&2, U32>) -> U32:
  match place:
    case Some{i}:
      i
    case None{}:
      Node.owes.share(net, to)

# The count i as of now: what it had, and SERVE_RATE bytes a second since
# it was last asked, SERVE_MOST at the most.
def Node.owes.go(net: net.Net, +i: U32, +now: word.U64) -> net.Net & U32:
  match net:
    case net.Net{sent, name, secret, peers, seen, +owed, +paid}:
      +zero = word.U64.zero()
      since = word.U64.sub(now, word.Tab.get(word.U64, zero, paid, i))
      more = word.U64.mul(since, SERVE_RATE())
      more = word.U64.div(more, word.U64{1000, 0})
      +more = word.U64.add(word.Tab.get(word.U64, zero, owed, i), more)
      under = word.U64.is_lt(more, SERVE_MOST())
      most = Bool.pick(word.U64, under, more, SERVE_MOST())
      owed = word.Tab.set(word.U64, owed, i, most)
      paid = word.Tab.set(word.U64, paid, i, now)
      (net.Net{sent, name, secret, peers, seen, owed, paid}, i)

# The bytes of blocks that an address may be sent now: its place's, or
# with no place those of its IP's share, one of 64. Gives the Net with
# that count as of now, and which count it is (the C gives where it is).
def Node.owes(+net: net.Net, +to: net.Addr, now: word.U64) -> net.Net & U32:
  i = Node.owes.at(net, to, net.Net.place(net, to))
  Node.owes.go(net, i, now)

# Where an answer starts: after the first of the blocks that r names that
# the best line holds (32 zeros name the one before the first block), or
# at `top` if it holds none; and how many were named up to that one.
def Node.serve.from(
  turns: Nat, +c: chain.Chain, +r: bytes.Bytes, +top: word.U64, +named: U32
) -> word.U64 & U32:
  match turns:
    case 0n:
      (top, named)
    case 1n+turns:
      +hash = chain.Head.at(r, 0n)
      +place = chain.Chain.find(c, hash)
      +zero = chain.Hash.zero(hash)
      leads = U32.is_ne(place, chain.NOWHERE()) && chain.Chain.leads(c, place)
      high = chain.Link.high(chain.Chain.link(c, place))
      next = word.U64.add(high, word.U64.from_u32(1))
      from = Bool.pick(word.U64, zero, word.U64.zero(), next)
      +count = (named + 1 : U32)
      word.Bool.if(
        word.U64 & U32,
        bytes.Bytes.has(32n, r),
        u => word.Bool.if(
          word.U64 & U32,
          zero || leads,
          u => (from, count),
          u => Node.serve.from(turns, c, bytes.Bytes.drop(32n, r), top, count)
        ),
        u => (top, named)
      )

# The pieces of an answer, the last first, after `all` (of `size` bytes):
# of the line's blocks from the height h on, the heads (`heads`: up to
# the height `last`) or the blocks, each after its size, while a message
# holds them and the bytes `owed` cover them; and what is left of `owed`.
def Node.serve.go(
  turns: Nat,
  +c: chain.Chain,
  +owed: word.U64,
  +heads: Bool,
  +h: word.U64,
  +top: word.U64,
  +last: word.U64,
  +size: Nat,
  +all: List<&2, bytes.Bytes>
) -> word.U64 & List<&2, bytes.Bytes>:
  match turns:
    case 0n:
      (owed, all)
    case 1n+turns:
      +l = chain.Chain.link(c, chain.Chain.line(c, word.U64.lo(h)))
      +b = chain.Chain.bytes(c, chain.Link.lies(l))
      +many = bytes.Bytes.size(b)
      whole = bytes.Bytes.push_u64(bytes.BNil{}, word.U64.from_nat(many))
      whole = bytes.Bytes.push(whole, b)
      head = hash.Bytes.push_hash(bytes.Bytes.take(80n, b), chain.Link.pack(l))
      piece = Bool.pick(bytes.Bytes, heads, head, whole)
      +more = Bool.pick(Nat, heads, block.HEAD_BYTES(), Nat.add(8n, many))
      fits = Nat.is_le(Nat.add(size, more), PART_ROOM())
      near = Bool.not(heads) || word.U64.is_lt(h, last)
      on = word.U64.is_lt(h, top) && near
      next = word.U64.add(h, word.U64.from_u32(1))
      +cost = word.U64.from_nat(more)
      pays = Bool.not(word.U64.is_lt(owed, cost))
      word.Bool.if(
        word.U64 & List<&2, bytes.Bytes>,
        on && fits && pays,
        u => Node.serve.go(
          turns,
          c,
          word.U64.sub(owed, cost),
          heads,
          next,
          top,
          last,
          Nat.add(size, more),
          piece <> all
        ),
        u => (owed, all)
      )

def Bytes.join(pieces: List<&2, bytes.Bytes>) -> bytes.Bytes:
  match pieces:
    case Nil{}:
      bytes.BNil{}
    case b <> pieces:
      bytes.Bytes.push(b, Bytes.join(pieces))

def Node.serve.send(
  +n: Node,
  to: net.Addr,
  i: U32,
  heads: Bool,
  r: word.U64 & List<&2, bytes.Bytes>
) -> Node:
  match r:
    case (owed, pieces):
      +all = Bytes.join(List.reverse(&2, bytes.Bytes, pieces))
      +net = Net.set.owed(Node.get.net(n), i, owed)
      kind = Bool.pick(Char, heads, 'd', 'a')
      sent = net.Net.send(net, to, kind, all)
      some = bytes.Bytes.has(1n, all)
      Node.set.net(n, Bool.pick(net.Net, some, sent, net))

def Node.serve.owed(
  +n: Node,
  to: net.Addr,
  +heads: Bool,
  +from: word.U64,
  top: word.U64,
  r: net.Net & U32
) -> Node:
  match r:
    case (+net, +i):
      last = word.U64.add(from, word.U64.from_u32(SERVE_HEADS()))
      c = Node.get.chain(n)
      owed = Net.get.owed(net, i)
      sent = Node.serve.go(4096n, c, owed, heads, from, top, last, 0n, Nil{})
      Node.serve.send(Node.set.net(n, net), to, i, heads, sent)

def Node.serve.end(
  +n: Node, +to: net.Addr, kind: Char, top: word.U64, r: word.U64 & U32
) -> Node:
  match r:
    case (from, named):
      heads = Char.is_eq(kind, 'n') || U32.is_gt(named, 1)
      owed = Node.owes(Node.get.net(n), to, Node.get.now(n))
      Node.serve.owed(n, to, heads, from, top, owed)

# Answers an address that named blocks, after the first of them that the
# best line holds (32 zeros name the one before the first block), with one
# message: the line's next heads ('d'), if it asked for heads ('n'), or if
# that block is not the first that it named (the two lines part there, and
# the heads say what this one is worth); else the line's next blocks
# ('a'), each after its size, as many as a message holds. If the line
# holds none of them, or no block after, nothing.
def Node.serve(+n: Node, to: net.Addr, kind: Char, +r: bytes.Bytes) -> Node:
  +top = Node.height(n)
  turns = Nat.add(1n, Nat.div(bytes.Bytes.size(r), 32n))
  from = Node.serve.from(turns, Node.get.chain(n), r, top, 0)
  Node.serve.end(n, to, kind, top, from)

def Node.best.go(
  +n: Node, was: U32, data: bytes.Bytes, not: Maybe<&2, net.Addr>, same: Bool
) -> Node:
  match same:
    case True{}:
      n
    case False{}:
      +c = Node.get.chain(n)
      +l = chain.Chain.link(c, chain.Chain.tip(c))
      b = chain.Near.block(chain.Chain.near(c, chain.Link.height(l)))
      txns = List.length(&2, tx.Tx, chain.Block.txns(b))
      line = String.concat([
        "block ",
        word.U64.show(chain.Link.high(l)),
        " ",
        hash.Hash.text(chain.Link.hash(l)),
        ", ",
        Nat.show(txns),
        " txs"
      ])
      +n = Node.say(n, line)
      net = net.Net.tell(Node.get.net(n), Node.get.now(n), not, 'b', data)
      Node.fill(Node.set.net(n, net), was)

# After a block's bytes were taken: if the best block is no longer the
# one at `was`, it is said, the block is told to the peers but `not`, and
# the pool follows.
def Node.best(
  +n: Node, +was: U32, data: bytes.Bytes, not: Maybe<&2, net.Addr>
) -> Node:
  same = U32.is_eq(chain.Chain.tip(Node.get.chain(n)), was)
  Node.best.go(n, was, data, not, same)

def Node.held.took(
  r: Node & chain.Took,
  +i: Nat,
  +data: bytes.Bytes,
  hash: hash.Hash,
  best: U32
) -> Node & Bool:
  match r:
    case (+n, t):
      +rank = Took.rank(t)
      held = {Some{Held{data, hash}} : Maybe<&2, Held>}
      held = List.set(&2, Maybe<&2, Held>, Node.get.held(n), i, held)
      word.Bool.if(
        Node & Bool,
        U32.is_ge(rank, 2) && U32.is_le(rank, 4),
        u => (Node.set.held(n, held), False{}),
        u => (Node.best(n, best, data, None{}), U32.is_eq(rank, 0))
      )

# Tries the block held at a place again: the node, and whether it joined.
def Node.held.one(+n: Node, +i: Nat, h: Maybe<&2, Held>) -> Node & Bool:
  match h:
    case None{}:
      (n, False{})
    case Some{Held{+data, hash}}:
      best = chain.Chain.tip(Node.get.chain(n))
      none = {None{} : Maybe<&2, Held>}
      held = List.set(&2, Maybe<&2, Held>, Node.get.held(n), i, none)
      r = Node.add(Node.set.held(n, held), data)
      Node.held.took(r, i, data, hash, best)

def Node.held.next(
  r: Node & Bool, again: Bool, rest: Node -> Bool -> Node & Bool
) -> Node & Bool:
  match r:
    case (n, joined):
      rest(n)(again || joined)

# Tries each block held from the place i on, `left` of them: the node, and
# whether one joined.
def Node.held.pass(left: Nat, +n: Node, +i: Nat, again: Bool) -> Node & Bool:
  match left:
    case 0n:
      (n, again)
    case 1n+left:
      h = List.get(&2, Maybe<&2, Held>, Node.get.held(n), i)
      h = Maybe.default(&2, Maybe<&2, Held>, h, None{})
      Node.held.next(
        Node.held.one(n, i, h),
        again,
        n => a => Node.held.pass(left, n, 1n+i, a)
      )

def Node.held.end(r: Node & Bool, rest: Node -> Bool -> Node) -> Node:
  match r:
    case (n, joined):
      rest(n)(joined)

def Node.held.go(turns: Nat, n: Node, again: Bool) -> Node:
  match turns again:
    case 0n _:
      n
    case 1n+turns False{}:
      n
    case 1n+turns True{}:
      Node.held.end(
        Node.held.pass(64n, n, 0n, False{}),
        n => again => Node.held.go(turns, n, again)
      )

# Tries the blocks held again, while any of them joins.
def Node.held(n: Node) -> Node:
  Node.held.go(66n, n, True{})

def Node.block.head(+n: Node, head: bytes.Bytes, r: net.Peer & chain.Took) ->
  Node:
  match r:
    case (+p, t):
      +n = Node.put(n, p)
      held = Node.holds(n, chain.Head.at(head, 0n))
      word.Bool.if(
        Node,
        U32.is_gt(Took.rank(t), 1) && Bool.not(held),
        u => Node.ask(n, p, False{}),
        u => n
      )

# The head of a block that was not taken joins its sender's walk; if it
# does not, and its parent is not held either, its sender is asked.
def Node.block.peer(+n: Node, +head: bytes.Bytes, p: net.Peer) -> Node:
  home = Node.get.home(n)
  c = Node.get.chain(n)
  Node.block.head(n, head, Peer.head(home, c, p, head, Node.clock(n)))

def Node.block.from(
  +n: Node, head: bytes.Bytes, joins: Bool, from: Maybe<&2, net.Addr>
) -> Node:
  match joins from:
    case True{} Some{from}:
      Node.with(n, from, n => p => Node.block.peer(n, head, p))
    case _ _:
      n

# A block that was not taken now (its verdict is of this rank): it is held
# if it may join later; and its head goes to its sender's walk if its time
# has come.
def Node.block.left(
  +n: Node, +data: bytes.Bytes, from: Maybe<&2, net.Addr>, +rank: U32
) -> Node:
  +head = block.Block.head(data)
  held = Node.hold(n, data, block.Head.hash(head))
  n = Bool.pick(Node, U32.is_ge(rank, 2), held, n)
  Node.block.from(n, head, U32.is_le(rank, 3), from)

def Node.block.wants(+n: Node, r: net.Peer & Bool) -> Node:
  match r:
    case (p, wants):
      +n = Node.put(n, p)
      word.Bool.if(Node, wants, u => Node.held(n), u => n)

def Node.block.asks(+n: Node, p: net.Peer) -> Node:
  home = Node.get.home(n)
  Node.block.wants(n, Peer.wants(home, Node.get.chain(n), p))

def Node.block.held(+n: Node, took: Bool, from: Maybe<&2, net.Addr>) -> Node:
  match took from:
    case True{} _:
      Node.held(n)
    case False{} None{}:
      n
    case False{} Some{from}:
      Node.with(n, from, n => p => Node.block.asks(n, p))

def Node.block.go(
  +data: bytes.Bytes,
  +from: Maybe<&2, net.Addr>,
  best: U32,
  r: Node & chain.Took
) -> Node & chain.Took:
  match r:
    case (+n, +t):
      +rank = Took.rank(t)
      n = word.Bool.if(
        Node,
        U32.is_ge(rank, 1) && U32.is_le(rank, 4),
        u => Node.block.left(n, data, from, rank),
        u => n
      )
      n = Node.best(n, best, data, from)
      (Node.block.held(n, U32.is_eq(rank, 0), from), t)

# Takes a block's bytes, from a peer or a miner (from None). One that is
# not taken now is held; if its time has come, its head joins its sender's
# walk, as does the head of one that the tree has: what a peer sends is of
# its line. If it does not (its parent is not known, in the tree or in the
# walk) and its parent is not held either, its sender is asked. A new best
# block is told to the peers. After a block that joined, or made its
# sender's walk wanted, the blocks held are tried.
def Node.block(+n: Node, +data: bytes.Bytes, from: Maybe<&2, net.Addr>) ->
  Node & chain.Took:
  best = chain.Chain.tip(Node.get.chain(n))
  Node.block.go(data, from, best, Node.add(n, data))

# Whether a peer speaks: it proved its address, and spoke of late.
def Peer.speaks(p: net.Peer, now: word.U64) -> Bool:
  match p:
    case net.Peer{
      _, s, _, k, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _
    }:
      k && word.U64.is_lt(word.U64.sub(now, s), net.QUIET())

def Net.name(net: net.Net) -> U32:
  match net:
    case net.Net{sent, name, secret, peers, seen, owed, paid}:
      name

# The four bytes of x in the other order.
def U32.swap(+x: U32) -> U32:
  a = ((x .&. 255 : U32) << 24n : U32)
  b = (((x >> 8n : U32) .&. 255 : U32) << 16n : U32)
  c = (((x >> 16n : U32) .&. 255 : U32) << 8n : U32)
  (a .|. b .|. c .|. (x >> 24n : U32) : U32)

# An address as a hello names it: its IP, then the 16 bits of its port.
def Addr.who(addr: net.Addr) -> word.U64:
  match addr:
    case net.Addr{host, port}:
      +ip = U32.swap(host)
      low = (((ip .&. 65535 : U32) << 16n : U32) .|. port : U32)
      word.U64{low, (ip >> 16n : U32)}

# The address that a hello names.
def Addr.named(who: word.U64) -> net.Addr:
  match who:
    case word.U64{+low, high}:
      ip = ((high << 16n : U32) .|. (low >> 16n : U32) : U32)
      net.Addr{U32.swap(ip), (low .&. 65535 : U32)}

def Peers.at(peers: List<&2, net.Peer>, i: Nat) -> Maybe<&2, net.Peer>:
  match peers i:
    case Nil{} i:
      None{}
    case p <> peers 0n:
      Some{p}
    case p <> peers 1n+i:
      Peers.at(peers, i)

def Node.hello.said(q: Maybe<&2, net.Peer>, addr: net.Addr, now: word.U64) ->
  word.U64:
  match q:
    case None{}:
      word.U64.zero()
    case Some{+q}:
      +to = net.Peer.addr(q)
      say = Peer.speaks(q, now) && Bool.not(net.Addr.same(to, addr))
      Bool.pick(word.U64, say, Addr.who(to), word.U64.zero())

# The peer that a hello names: the one whose place the next message's name
# falls on, if it speaks and is not who is said hello; else 0.
def Node.hello.who(+net: net.Net, addr: net.Addr, now: word.U64) -> word.U64:
  +peers = Net.peers(net)
  +size = U32.from_nat(List.length(&2, net.Peer, peers))
  word.Bool.if(
    word.U64,
    U32.is_eq(size, 0),
    u => word.U64.zero(),
    u => Node.hello.said(
      Peers.at(peers, U32.to_nat((Net.name(net) % size : U32))), addr, now
    )
  )

# Says hello to addr: the network's two numbers, this node's token for the
# address, `yours`, the token that the address gave (0: none yet),
# whether an answer is asked, and any one peer that speaks (its IP, then
# its port; 0: none).
def Node.hello(+n: Node, +addr: net.Addr, yours: word.U64, ask: Bool) -> Node:
  +home = Node.get.home(n)
  +net = Node.get.net(n)
  b = bytes.Bytes.push_u64(bytes.BNil{}, Net.start(home))
  b = bytes.Bytes.push_u64(b, Net.level(home))
  b = bytes.Bytes.push_u64(b, net.Net.token(net, addr))
  b = bytes.Bytes.push_u64(b, yours)
  b = bytes.Bytes.push_u64(b, word.U64.from_u32(Bool.to_u32(ask)))
  b = bytes.Bytes.push_u64(b, Node.hello.who(net, addr, Node.get.now(n)))
  Node.set.net(n, net.Net.send(net, addr, 'h', b))

# A peer whose hello said this node's token back: it is known; `mine` is
# its token for this node.
def Peer.met(p: net.Peer, mine: word.U64) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, waits, asked, parts, line, size,
      took, base, high, time, work, open, marks, full, mark, goal
    }:
      net.Peer{
        addr, seen, fixed, True{}, mine, sought, waits, asked, parts, line,
        size, took, base, high, time, work, open, marks, full, mark, goal
      }

def Peer.get.sought(p: net.Peer) -> Bool:
  match p:
    case net.Peer{
      _, _, _, _, _, sought, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _
    }:
      sought

def Peer.set.sought(p: net.Peer, x: Bool) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, _, waits, asked, parts, line, size, took,
      base, high, time, work, open, marks, full, mark, goal
    }:
      net.Peer{
        addr, seen, fixed, known, token, x, waits, asked, parts, line, size,
        took, base, high, time, work, open, marks, full, mark, goal
      }

# The address that a hello names is said hello, if it has no place and
# the hello answers one that asked for a name (`sought`).
def Node.greet.seek(+n: Node, sought: Bool, +who: word.U64) -> Node:
  +named = Addr.named(who)
  free = Maybe.is_none(&2, net.Peer, net.Net.find(Node.get.net(n), named))
  word.Bool.if(
    Node,
    sought && Bool.not(word.U64.is_zero(who)) && free,
    u => Node.hello(n, named, word.U64.zero(), True{}),
    u => n
  )

# A peer whose hello came is sought no more.
def Node.greet.done(+n: Node, p: net.Peer) -> Node:
  Node.put(n, Peer.set.sought(p, False{}))

def Node.greet.peer(
  +n: Node,
  +from: net.Addr,
  +mine: word.U64,
  ask: Bool,
  who: word.U64,
  p: net.Net & Maybe<&2, net.Peer>
) -> Node:
  match p:
    case (net, None{}):
      +n = Node.set.net(n, net)
      word.Bool.if(
        Node,
        ask,
        u => Node.hello(n, from, mine, False{}),
        u => n
      )
    case (net, Some{+p}):
      sought = Peer.get.sought(p)
      +p = Peer.met(p, mine)
      +n = Node.set.net(n, net.Net.put(net, p))
      +n = word.Bool.if(
        Node,
        ask,
        u => Node.hello(n, from, mine, False{}),
        u => n
      )
      n = Node.greet.seek(Node.ask(n, p, False{}), sought, who)
      Node.with(n, from, n => p => Node.greet.done(n, p))

def Node.greet.go(
  +n: Node,
  +from: net.Addr,
  +mine: word.U64,
  yours: word.U64,
  ask: Bool,
  who: word.U64,
  token: word.U64,
  ours: Bool
) -> Node:
  match ours:
    case False{}:
      n
    case True{}:
      +net = Node.get.net(n)
      word.Bool.if(
        Node,
        word.U64.is_eq(yours, token),
        u => Node.greet.peer(
          n,
          from,
          mine,
          ask,
          who,
          net.Net.peer(net, Node.get.now(n), from, False{})
        ),
        u => Node.hello(n, from, mine, True{})
      )

# A hello's six numbers, and whether they were all there.
def Node.greet.read() -> bytes.Read(List<&2, word.U64> & Bool):
  do bytes.Read<List<&2, word.U64> & Bool>:
    start : word.U64 <- bytes.Reader.u64
    level : word.U64 <- bytes.Reader.u64
    mine : word.U64 <- bytes.Reader.u64
    yours : word.U64 <- bytes.Reader.u64
    ask : word.U64 <- bytes.Reader.u64
    who : word.U64 <- bytes.Reader.u64
    bad : Bool <- bytes.Reader.bad
    return ([start, level, mine, yours, ask, who], Bool.not(bad))

def Node.greet.said(
  +n: Node, +from: net.Addr, said: List<&2, word.U64> & Bool
) -> Node:
  match said:
    case (a <> b <> +mine <> yours <> ask <> who <> Nil{}, whole):
      +home = Node.get.home(n)
      ours = word.U64.is_eq(a, Net.start(home))
      ours = ours && word.U64.is_eq(b, Net.level(home))
      ask = Bool.not(word.U64.is_zero(ask))
      +token = net.Net.token(Node.get.net(n), from)
      own = word.U64.is_eq(mine, token)
      ours = whole && ours && Bool.not(own)
      Node.greet.go(n, from, mine, yours, ask, who, token, ours)
    case _:
      n

# Takes a hello. One that does not say this node's token back is answered
# with it and with the sender's own, asking for an answer: nothing more is
# done for it. One that does takes a place if it has none and there is
# one, and is answered if it asks; a peer that says it is asked: so a node
# follows a peer that has no place for it. The address that it names is
# said hello, if it has no place and the hello answers one that asked for
# a name (Node.tick): so a node finds peers, past those given by hand, at
# its own pace. Its own hello (`mine` is its token for the sender) is
# dropped.
def Node.greet(n: Node, from: net.Addr, r: bytes.Bytes) -> Node:
  said = Node.greet.read()(bytes.Left{r})
  said = Pair.fst(List<&2, word.U64> & Bool, bytes.Reader, said)
  Node.greet.said(n, from, said)

def Node.hear.tip.wants(+n: Node, r: net.Peer & Bool) -> Node:
  match r:
    case (+p, wants):
      +n = Node.put(n, p)
      word.Bool.if(Node, wants, u => Node.ask(n, p, False{}), u => n)

# A peer says its best block: it is asked if the tree lacks that block,
# or wants a block of its walk.
def Node.hear.tip(+n: Node, +p: net.Peer, +r: bytes.Bytes) -> Node:
  +c = Node.get.chain(n)
  place = chain.Chain.find(c, chain.Head.at(r, 0n))
  word.Bool.if(
    Node,
    bytes.Bytes.has(32n, r),
    u => word.Bool.if(
      Node,
      U32.is_eq(place, chain.NOWHERE()),
      u => Node.ask(n, p, False{}),
      u => Node.hear.tip.wants(n, Peer.wants(Node.get.home(n), c, p))
    ),
    u => n
  )

# How many heads of r, from its first on, are those of the walk in its
# order: `same` of them are counted, and the count goes on from there.
def Peer.again.same(turns: Nat, +p: net.Peer, +r: bytes.Bytes, +same: U32) ->
  U32:
  match turns:
    case 0n:
      same
    case 1n+turns:
      +one = block.HEAD_BYTES()
      word.Bool.if(
        U32,
        bytes.Bytes.has(one, r) && U32.is_lt(same, Peer.get.size(p)),
        u => word.Bool.if(
          U32,
          hash.Hash.same(
            block.Head.hash(bytes.Bytes.take(one, r)),
            Line.at(Peer.get.line(p), same)
          ),
          u => Peer.again.same(
            turns, p, bytes.Bytes.drop(one, r), (same + 1 : U32)
          ),
          u => same
        ),
        u => same
      )

# The heads of an answer that a peer's walk is yet to take. An answer
# starts after the newest block that the question named and the peer's
# line holds. When that block is the walk's base, the answer brings again
# the heads that the walk holds, from its first on. If it brings them all,
# the heads after them are the walk's next. If it leaves them before the
# walk's last and goes on, the peer's line is another from there: the walk
# starts anew after its base, and takes the answer whole. An answer that
# ends before the walk's last says nothing new, and a line with marks is
# walked as it was.
def Peer.again(home: tx.Net, c: chain.Chain, +p: net.Peer, +r: bytes.Bytes) ->
  net.Peer & bytes.Bytes:
  +one = block.HEAD_BYTES()
  turns = Nat.add(1n, Nat.div(bytes.Bytes.size(r), one))
  +same = Peer.again.same(turns, p, r, 0)
  +rest = bytes.Bytes.drop(Nat.mul(U32.to_nat(same), one), r)
  parts = U32.is_ne(same, 0) && bytes.Bytes.has(one, rest)
  +plain = U32.is_eq(Peer.get.full(p), 0)
  word.Bool.if(
    net.Peer & bytes.Bytes,
    U32.is_eq(same, Peer.get.size(p)) && plain,
    u => (p, rest),
    u => word.Bool.if(
      net.Peer & bytes.Bytes,
      parts && plain,
      u => (Peer.start(home, c, p, Peer.get.base(p)), r),
      u => (p, r)
    )
  )

def Node.hear.heads.one(
  r: net.Peer & chain.Took,
  rest: net.Peer -> chain.Took -> net.Peer & chain.Took
) -> net.Peer & chain.Took:
  match r:
    case (p, took):
      rest(p)(took)

# Takes the heads of r into a peer's walk, while each is its next or of
# the tree: the peer, and what became of the last.
def Node.hear.heads.go(
  turns: Nat,
  +home: tx.Net,
  +c: chain.Chain,
  +now: word.U64,
  +p: net.Peer,
  +r: bytes.Bytes,
  +took: chain.Took
) -> net.Peer & chain.Took:
  match turns:
    case 0n:
      (p, took)
    case 1n+turns:
      size = block.HEAD_BYTES()
      more = bytes.Bytes.has(size, r) && U32.is_le(Took.rank(took), 1)
      word.Bool.if(
        net.Peer & chain.Took,
        more,
        u => Node.hear.heads.one(
          Peer.head(home, c, p, bytes.Bytes.take(block.HEAD_BYTES(), r), now),
          q => t => Node.hear.heads.go(
            turns, home, c, now, q, bytes.Bytes.drop(block.HEAD_BYTES(), r), t
          )
        ),
        u => (p, took)
      )

# The heads that the walk is yet to take go to it (Peer.again).
def Node.hear.heads.rest(
  turns: Nat,
  +home: tx.Net,
  +c: chain.Chain,
  now: word.U64,
  r: net.Peer & bytes.Bytes
) -> net.Peer & chain.Took:
  match r:
    case (p, rest):
      Node.hear.heads.go(turns, home, c, now, p, rest, chain.Took{})

def Node.hear.heads.ask(+n: Node, r: net.Peer & Bool) -> Node:
  match r:
    case (+p, wants):
      +n = Node.put(n, p)
      word.Bool.if(
        Node,
        wants || Peer.get.open(p),
        u => Node.ask(n, p, True{}),
        u => n
      )

def Node.hear.heads.again(+n: Node, p: net.Peer) -> Node:
  home = Node.get.home(n)
  Node.hear.heads.ask(n, Peer.wants(home, Node.get.chain(n), p))

def Node.hear.heads.held(+n: Node, addr: net.Addr, r: net.Peer & Bool) ->
  Node:
  match r:
    case (p, wants):
      +n = Node.put(n, p)
      n = word.Bool.if(Node, wants, u => Node.held(n), u => n)
      Node.with(n, addr, n => p => Node.hear.heads.again(n, p))

def Node.hear.heads.end(+n: Node, full: Bool, r: net.Peer & chain.Took) ->
  Node:
  match r:
    case (p, took):
      open = full && U32.is_le(Took.rank(took), 1)
      +p = Peer.set.open(p, open)
      home = Node.get.home(n)
      wants = Peer.wants(home, Node.get.chain(n), p)
      Node.hear.heads.held(n, net.Peer.addr(p), wants)

# A peer's heads: each goes to its walk; its answer was full if it had
# SERVE_HEADS of them. If the walk is wanted now, the blocks held are
# tried; and the peer is asked on, for its blocks or its next heads.
def Node.hear.heads(+n: Node, p: net.Peer, +r: bytes.Bytes) -> Node:
  +size = bytes.Bytes.size(r)
  whole = Nat.mul(U32.to_nat(SERVE_HEADS()), block.HEAD_BYTES())
  turns = Nat.add(1n, Nat.div(size, block.HEAD_BYTES()))
  +home = Node.get.home(n)
  +c = Node.get.chain(n)
  rest = Peer.again(home, c, p, r)
  took = Node.hear.heads.rest(turns, home, c, Node.clock(n), rest)
  Node.hear.heads.end(n, Nat.is_eq(size, whole), took)

def Node.hear.blocks.took(r: Node & chain.Took) -> Node:
  match r:
    case (n, took):
      n

def Node.hear.blocks.one(
  +n: Node, +from: net.Addr, r: bytes.Bytes & bytes.Reader, rest: Node ->
  bytes.Reader -> Node
) -> Node:
  match r:
    case (data, bytes.Over{}):
      n
    case (data, bytes.Left{left}):
      n = Node.hear.blocks.took(Node.block(n, data, Some{from}))
      rest(n)(bytes.Left{left})

def Node.hear.blocks.size(
  n: Node, +from: net.Addr, r: word.U64 & bytes.Reader, rest: Node ->
  bytes.Reader -> Node
) -> Node:
  match r:
    case (size, r):
      Node.hear.blocks.one(n, from, bytes.Reader.take_many(r, size), rest)

# Takes the blocks of r, each after its size, as of the peer at `from`.
def Node.hear.blocks.go(turns: Nat, n: Node, +from: net.Addr, r: bytes.Reader)
  -> Node:
  match turns r:
    case 0n r:
      n
    case 1n+turns bytes.Over{}:
      n
    case 1n+turns bytes.Left{bytes.BNil{}}:
      n
    case 1n+turns bytes.Left{data}:
      Node.hear.blocks.size(
        n,
        from,
        bytes.Reader.u64(bytes.Left{data}),
        n => r => Node.hear.blocks.go(turns, n, from, r)
      )

# A peer's blocks: each is taken as a block of it; if the tree grew, the
# peer is asked on.
def Node.hear.blocks(+n: Node, +from: net.Addr, +r: bytes.Bytes) -> Node:
  tree = chain.Chain.size(Node.get.chain(n))
  turns = Nat.add(1n, Nat.div(bytes.Bytes.size(r), 8n))
  +n = Node.hear.blocks.go(turns, n, from, bytes.Left{r})
  word.Bool.if(
    Node,
    U32.is_gt(chain.Chain.size(Node.get.chain(n)), tree),
    u => Node.with(n, from, n => p => Node.ask(n, p, True{})),
    u => n
  )

# A Tx that a peer says waits at that peer, if WAITS_SIZE holds it with
# those that wait there: else it is as if not heard.
def Node.hear.waits(+n: Node, +p: net.Peer, +r: bytes.Bytes) -> Node:
  +waits = Peer.get.waits(p)
  +size = word.U64.from_nat(bytes.Bytes.size(r))
  held = word.U64.from_nat(bytes.Bytes.size(waits))
  most = word.U64.add(word.U64.add(held, word.U64{8, 0}), size)
  word.Bool.if(
    Node,
    word.U64.is_le(most, WAITS_SIZE()),
    u => Node.put(
      n,
      Peer.set.waits(p, bytes.Bytes.push(bytes.Bytes.push_u64(waits, size), r))
    ),
    u => n
  )

# A message of a peer that proved its address, by its kind.
def Node.hear.kind(+n: Node, +kind: Char, +from: net.Addr, +r: bytes.Bytes) ->
  Node:
  +k = Char.to_u32(kind)
  word.Bool.if(Node, U32.is_eq(k, 116), u =>
    Node.with(n, from, n => p => Node.hear.waits(n, p, r)),
  u => word.Bool.if(Node, U32.is_eq(k, 112), u =>
    Node.with(n, from, n => p => Node.hear.tip(n, p, r)),
  u => word.Bool.if(Node, U32.is_eq(k, 100), u =>
    Node.with(n, from, n => p => Node.hear.heads(n, p, r)),
  u => word.Bool.if(Node, U32.is_eq(k, 97), u =>
    Node.hear.blocks(n, from, r),
  u => word.Bool.if(Node, U32.is_eq(k, 98), u =>
    Node.hear.blocks.took(Node.block(n, r, Some{from})),
  u => n)))))

def Node.hear.peer(
  +n: Node, kind: Char, from: net.Addr, r: bytes.Bytes, p: Maybe<&2, net.Peer>
) -> Node:
  match p:
    case None{}:
      n
    case Some{+p}:
      spoke = net.Peer.spoke(p, Node.get.now(n), False{})
      word.Bool.if(
        Node,
        net.Peer.known(p),
        u => Node.hear.kind(Node.put(n, spoke), kind, from, r),
        u => n
      )

# A question ('n', 'g') that starts with this node's token for its sender
# is answered, whoever asks.
def Node.hear.said(+n: Node, kind: Char, +from: net.Addr, +r: bytes.Bytes) ->
  Node:
  yours = bytes.Reader.u64(bytes.Left{r})
  yours = Pair.fst(word.U64, bytes.Reader, yours)
  mine = net.Net.token(Node.get.net(n), from)
  word.Bool.if(
    Node,
    word.U64.is_eq(yours, mine),
    u => Node.serve(n, from, kind, bytes.Bytes.drop(8n, r)),
    u => n
  )

def Node.hear.asks(+n: Node, +kind: Char, from: net.Addr, r: bytes.Bytes) ->
  Node:
  +k = Char.to_u32(kind)
  word.Bool.if(
    Node,
    U32.is_eq(k, 110) || U32.is_eq(k, 103),
    u => Node.hear.said(n, kind, from, r),
    u => n
  )

def Node.hear.rest(+n: Node, kind: Char, +from: net.Addr, r: bytes.Bytes) ->
  Node:
  Node.hear.peer(n, kind, from, r, net.Net.find(Node.get.net(n), from))

# Takes a message: a hello of anyone, a question of any address that says
# its token, the others of a peer alone.
def Node.hear(+n: Node, +kind: Char, +from: net.Addr, +r: bytes.Bytes) -> Node:
  word.Bool.if(
    Node,
    Char.is_eq(kind, 'h'),
    u => Node.greet(n, from, r),
    u => Node.hear.rest(Node.hear.asks(n, kind, from, r), kind, from, r)
  )

def Node.tick.hello(peers: List<&2, net.Peer>, +n: Node) -> Node:
  match peers:
    case Nil{}:
      n
    case +p <> peers:
      calls = net.Peer.calls(p, Node.get.now(n))
      hello = Node.hello(n, net.Peer.addr(p), net.Peer.token(p), True{})
      Node.tick.hello(peers, Bool.pick(Node, calls, hello, n))

def Node.tick.tell(+n: Node, +best: U32) -> Node:
  hash = chain.Link.hash(chain.Chain.link(Node.get.chain(n), best))
  tip = hash.Bytes.push_hash(bytes.BNil{}, hash)
  net = net.Net.tell(Node.get.net(n), Node.get.now(n), None{}, 'p', tip)
  Bool.pick(Node, U32.is_eq(best, chain.NOWHERE()), n, Node.set.net(n, net))

# How many of the peers speak.
def Peers.speak(peers: List<&2, net.Peer>, +now: word.U64) -> Nat:
  match peers:
    case Nil{}:
      0n
    case p <> peers:
      +rest = Peers.speak(peers, now)
      Bool.pick(Nat, Peer.speaks(p, now), Nat.add(1n, rest), rest)

# A peer is asked for a name: it is sought, and said hello.
def Node.tick.sought(+n: Node, p: net.Peer) -> Node:
  +q = Peer.set.sought(p, True{})
  Node.hello(Node.put(n, q), net.Peer.addr(q), net.Peer.token(q), True{})

# The peer that speaks whose turn it is, from 1, is asked for a name.
def Node.tick.seek.go(peers: List<&2, net.Peer>, +n: Node, +turn: Nat) ->
  Node:
  match peers:
    case Nil{}:
      n
    case +p <> +peers:
      word.Bool.if(
        Node,
        Peer.speaks(p, Node.get.now(n)),
        u => word.Bool.if(
          Node,
          Nat.is_le(turn, 1n),
          u => Node.tick.sought(n, p),
          u => Node.tick.seek.go(peers, n, Nat.sub(turn, 1n))
        ),
        u => Node.tick.seek.go(peers, n, turn)
      )

def Node.tick.seek.turn(+n: Node, peers: List<&2, net.Peer>, live: Nat) ->
  Node:
  turn = word.U64.mod(Node.clock(n), word.U64.from_nat(live))
  Node.tick.seek.go(peers, n, Nat.add(1n, word.U64.to_nat(turn)))

# While fewer than SEEK peers speak, one of them is asked for a name, each
# in its turn, by the clock's second.
def Node.tick.seek(+n: Node) -> Node:
  +peers = Net.peers(Node.get.net(n))
  +live = Peers.speak(peers, Node.get.now(n))
  some = Bool.not(Nat.is_eq(live, 0n)) && Nat.is_lt(live, SEEK())
  word.Bool.if(
    Node,
    some,
    u => Node.tick.seek.turn(n, peers, live),
    u => n
  )

# What a node does every second: says its best block, says hello to the
# peers given by hand that it does not know or hear, and, while fewer than
# SEEK peers speak, asks one of them for a name, each in its turn: so a
# peer lost is replaced. It tries the blocks held, and builds the block
# again if a Tx joined the pool since, or else gives the miners the new
# time.
def Node.tick(+n: Node) -> Node:
  +n = Node.tick.tell(n, chain.Chain.tip(Node.get.chain(n)))
  +n = Node.tick.hello(Net.peers(Node.get.net(n)), n)
  +n = Node.held(Node.tick.seek(n))
  +best = chain.Chain.tip(Node.get.chain(n))
  stale = Draft.stale(Node.get.draft(n))
  word.Bool.if(Node, stale, u => Node.fill(n, best), u => Node.job(n))

# Job
# ---

def Job.open(j: Job) -> Bool:
  match j:
    case Job{core, diff, turn}:
      Bool.not(word.U64.is_zero(turn))

# A miner's slice: tries `tries` nonces on a job, from nonc on. The first
# that meets the difficulty, or None.
def Job.mine(
  tries: Nat, +core: hash.Hash, +diff: block.Diff, +nonc: word.U64
) -> Maybe<&2, word.U64>:
  match tries:
    case 0n:
      None{}
    case 1n+tries:
      next = word.U64.add(nonc, word.U64{1, 0})
      word.Bool.if(
        Maybe<&2, word.U64>,
        block.Diff.meets(diff, block.Core.hash(core, nonc)),
        u => Some{nonc},
        u => Job.mine(tries, core, diff, next)
      )

def Job.core(j: Job) -> hash.Hash:
  match j:
    case Job{core, diff, turn}:
      core

def Job.diff(j: Job) -> block.Diff:
  match j:
    case Job{core, diff, turn}:
      diff

# 2^depth slices of a job at once, each of n nonces, the first from nonc
# on, each next after the one before.
def Job.mine.fork(+depth: Nat, +n: Nat, +j: Job, +nonc: word.U64) ->
  Maybe<&2, word.U64>:
  match depth:
    case 0n:
      Job.mine(n, Job.core(j), Job.diff(j), nonc)
    case 1n+depth:
      half = word.Nat.u64(Nat.mul(n, Nat.pow(2n, depth)))
      +far = word.U64.add(nonc, half)
      a b = Job.mine.fork(depth, n, j, nonc) Job.mine.fork(depth, n, j, far)
      Maybe.or(&2, word.U64, a, b)

def Draft.block(d: Draft) -> bytes.Bytes:
  match d:
    case Draft{block, work, size, txns, stale}:
      block

def Node.mined.took(r: Node & chain.Took) -> Node:
  match r:
    case (n, took):
      n

# A miner found a nonce for the block being built: the block is taken as
# any block is, and the next is built.
def Node.mined(+n: Node, nonc: word.U64) -> Node:
  +block = Draft.block(Node.get.draft(n))
  head = bytes.Bytes.push_u64(bytes.Bytes.take(40n, block), nonc)
  block = bytes.Bytes.push(head, bytes.Bytes.drop(48n, block))
  Node.job(Node.mined.took(Node.block(n, block, None{})))
