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
import ./profile.bend as profile
import ./wire.bend as wire
import ./post.bend as post
import ./chain.bend as chain
import ./net.bend as net

# Types
# -----

# A Tx of the pool. Its place in the block being built is from 1 (0: not in it).
# `late`: 2, it could not pay alone, until any Tx lands; 1, it could not pay in
# a unit, and bids alone from then on. `told`: the second it was last told to
# the peers.
type Pend is Data:
  Pend{tx: tx.Tx, key: hash.Hash, used: U32, late: U32, told: word.U64}

# A block that is not taken yet, and its hash: its parent is not known, it
# is not the best nor wanted, or its time has not come.
type Held is Data:
  Held{data: bytes.Bytes, hash: hash.Hash}

# The block being built (the C's block, block_work, block_size, block_txns), and
# the C's stale: whether a Tx joined the pool since its Txs were applied.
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

# What a node leaves to its loop: a block to write at the file's end before its
# Txs' keys, a line to print, or a packet to send.
type Act is Data:
  Keep{block: bytes.Bytes}
  Say{line: String}
  Send{sent: net.Sent}
  Fetch{need: exec.Need}
  DraftPost{}
  DraftFile{parent: U32, file: vm.Read}

# In the C's order (the last first here): a block is written before it is said,
# and said before it is told. `why`: why the process must end ("": it need not).
type Todo is Data:
  Todo{acts: List<&2, Act>, dead: String}

# `mine`: the address it mines for, if it mines. Bend's own: `home` (the C's
# START and LEVEL), `now` (the clock as the loop last read it, ms), `todo` (what
# waits for the loop: the C does it at once).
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

# A unit: an account's Txs that are in no block, up to one of them, with the
# sums of their fees, work and sizes. `out`: it may not bid (one of them is
# marked, or the first could not pay).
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

# Constants
# ---------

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

def SERVE_HEADS() -> U32:
  256

# The most hashes a question names (each is read at its height).
def ASK_MOST() -> U32:
  64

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

def Node.clock(n: Node) -> word.U64:
  word.U64.div(Node.get.now(n), word.U64{1000, 0})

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

def Node.set.now(n: Node, x: word.U64) -> Node:
  match n:
    case Node{c, net, pool, held, next, mine, draft, job, why, home, _, todo}:
      Node{c, net, pool, held, next, mine, draft, job, why, home, x, todo}

def Node.set.todo(n: Node, x: Todo) -> Node:
  match n:
    case Node{c, net, pool, held, next, mine, draft, job, why, home, now, _}:
      Node{c, net, pool, held, next, mine, draft, job, why, home, now, x}

# A step that met a part of the state not in memory says so among its acts
# (Fetch); the loop reads that cell and does the step again from the node as it
# was.
def Acts.wait(acts: List<&2, Act>) -> Maybe<&2, exec.Need>:
  match acts:
    case Nil{}:
      None{}
    case Fetch{need} <> acts:
      Some{need}
    case a <> acts:
      Acts.wait(acts)

def Node.get.wait(n: Node) -> Maybe<&2, exec.Need>:
  match n:
    case Node{c, net, pool, held, next, mine, draft, job, why, home, now, Todo{acts, dead}}:
      Acts.wait(acts)

# n with the step's wait said among its acts: what it waits for (exec.Stop.need),
# not the step, which the loop does again from the node as it was.
def Node.wait(n: Node, need: Maybe<&2, exec.Need>) -> Node:
  match n need:
    case Node{c, net, pool, held, next, mine, draft, job, why, home, now, Todo{acts, dead}} Some{need}:
      Node{c, net, pool, held, next, mine, draft, job, why, home, now, Todo{Fetch{need} <> acts, dead}}
    case n None{}:
      n

def Node.init(
  home: tx.Net, c: chain.Chain, net: net.Net, mine: Maybe<&2, hash.Hash>
) -> Node:
  +zero = word.U64.zero()
  diff = {block.Diff{word.U64.zero(), word.U64.zero()} : block.Diff}
  job = {Job{hash.Hash.zero(), diff, zero} : Job}
  held = List.replicate(Maybe<&2, Held>, 64n, None{})
  draft = {Draft{bytes.BNil{}, zero, zero, 0, False{}} : Draft}
  todo = {Todo{Nil{}, ""} : Todo}
  Node{c, net, Nil{}, held, 0, mine, draft, job, "", home, zero, todo}

def Todo.dead(t: Todo, why: String) -> Todo:
  match t:
    case Todo{acts, dead}:
      Todo{acts, why}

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

def Draft.built(d: Draft, b: bytes.Bytes) -> Draft:
  match d:
    case Draft{_, work, size, txns, stale}:
      Draft{b, work, size, txns, stale}

def Draft.add(d: Draft, more: word.U64, room: word.U64) -> Draft:
  match d:
    case Draft{block, work, size, txns, stale}:
      work = word.U64.add(work, more)
      size = word.U64.add(size, room)
      Draft{block, work, size, (txns + 1 : U32), stale}

def Draft.none(d: Draft) -> Draft:
  match d:
    case Draft{block, work, size, txns, stale}:
      Draft{block, word.U64.zero(), word.U64.zero(), 0, False{}}

def Draft.old(d: Draft) -> Draft:
  match d:
    case Draft{block, work, size, txns, stale}:
      Draft{block, work, size, txns, True{}}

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

def Pend.use(w: Pend, place: U32) -> Pend:
  match w:
    case Pend{t, key, _, late, told}:
      Pend{t, key, place, late, told}

def Pend.mark(w: Pend, late: U32) -> Pend:
  match w:
    case Pend{t, key, used, _, told}:
      Pend{t, key, used, late, told}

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

def Tx.size(t: tx.Tx) -> word.U64:
  match t:
    case tx.Tx{from, next, fees, work, size, salt, body, sign, name}:
      size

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

def Draft.push(left: Nat, +pool: List<&2, Pend>, +place: U32, b: bytes.Bytes) ->
  bytes.Bytes:
  match left:
    case 0n:
      b
    case 1n+left:
      b = Draft.push.at(pool, place, b)
      Draft.push(left, pool, (place + 1 : U32), b)

def Node.job.put(+n: Node, +b: bytes.Bytes, last: word.U64) -> Node:
  core = block.Head.core(wire.Block.head(b))
  diff = block.Diff.at(Node.get.home(n), Node.height(n), last)
  job = Job.give(Node.get.job(n), core, diff)
  Node.set.job(Node.set.draft(n, Draft.built(Node.get.draft(n), b)), job)

def Draft.fees(pool: List<&2, Pend>) -> word.U64:
  match pool:
    case Nil{}:
      word.U64.zero()
    case Pend{t, key, used, late, told} <> rest:
      fee = Bool.pick(word.U64, U32.is_eq(used, 0), word.U64.zero(), tx.Tx.fees(t))
      word.U64.add(fee, Draft.fees(rest))

def Draft.claim.at(w: Maybe<&2, Nat>, +root: state.Tree, mine: hash.Hash, high: word.U64, fees: word.U64, book: vm.Vm) -> state.Digest():
  match w:
    case Some{at}:
      Fail{state.MapCell{at}}
    case None{}:
      post.State.commit(chain.Miner.credit(root, mine, high, fees), book)

def Draft.claim(+n: Node, +mine: hash.Hash) -> state.Digest():
  +c = Node.get.chain(n)
  +root = chain.Chain.state(c)
  fees = Draft.fees(Node.get.pool(n))
  Draft.claim.at(state.Tree.wants(root, state.Hash.key(mine)), root, mine, Node.height(n), fees, chain.Chain.book(c))

def Draft.Claim() -> Data:
  Result<&2, &2, state.Missing, Maybe<&2, hash.Hash>>

def Draft.claimed(n: Node, mine: hash.Hash, enabled: Bool) -> Draft.Claim():
  match enabled:
    case False{}:
      Done{None{}}
    case True{}:
      do Result<&2, &2, state.Missing, Maybe<&2, hash.Hash>>:
        h : hash.Hash <- Draft.claim(n, mine)
        return Some{h}

def Draft.prefix(b: bytes.Bytes, claim: Maybe<&2, hash.Hash>) -> bytes.Bytes:
  match claim:
    case Some{h}:
      hash.Bytes.push_hash(b, h)
    case None{}:
      b

def Node.job.build(+n: Node, +mine: hash.Hash, claim: Maybe<&2, hash.Hash>) -> Node:
  +c = Node.get.chain(n)
  +l = chain.Chain.link(c, chain.Chain.tip(c))
  +none = U32.is_eq(chain.Chain.tip(c), chain.NOWHERE())
  +start = Net.start(Node.get.home(n))
  +time = Node.clock(n)
  +last = chain.Link.time(l)
  late = Bool.pick(word.U64, word.U64.is_lt(last, time), time, last)
  time = Bool.pick(word.U64, none, time, late)
  +last = Bool.pick(word.U64, none, start, last)
  prev = Bool.pick(hash.Hash, none, hash.Hash.zero(), chain.Link.hash(l))
  +txns = Draft.txns(Node.get.draft(n))
  b = hash.Bytes.push_hash(bytes.BNil{}, prev)
  b = bytes.Bytes.push_u64(b, time)
  b = bytes.Bytes.push_u64(b, word.U64.zero())
  +b = hash.Bytes.push_hash(b, mine)
  b = Draft.prefix(b, claim)
  b = bytes.Bytes.push_u64(b, word.U64.from_u32(txns))
  b = Draft.push(U32.to_nat(txns), Node.get.pool(n), 1, b)
  Node.job.put(n, b, last)

def Node.job.request(n: Node) -> Node:
  match n:
    case Node{c, net, pool, held, next, mine, draft, job, why, home, now, Todo{acts, dead}}:
      Node{c, net, pool, held, next, mine, draft, job, why, home, now, Todo{DraftPost{} <> acts, dead}}

def Node.job.propose(n: Node, mine: hash.Hash, p: Draft.Claim()) -> Node:
  match p:
    case Done{claim}:
      Node.job.build(n, mine, claim)
    case Fail{m}:
      Node.job.request(n)

def Node.job.go(+n: Node, mine: Maybe<&2, hash.Hash>, stale: Bool) -> Node:
  match mine stale:
    case Some{+mine} False{}:
      Node.job.propose(n, mine, Draft.claimed(n, mine, profile.POST_STATE_V1()))
    case _ _:
      n

# Unless a Tx joined the pool since the used Txs were applied: then the miners
# keep the last block built until the tick builds the next.
def Node.job(+n: Node) -> Node:
  Node.job.go(n, Node.get.mine(n), Draft.stale(Node.get.draft(n)))

# Peer
# ----

def Peer.get.asked(p: net.Peer) -> word.U64:
  match p:
    case net.Peer{
      _, _, _, _, _, _, _, _, _, asked, _, _, _, _, _, _, _, _, _, _, _, _, _, tip
    }:
      asked

def Peer.get.line(p: net.Peer) -> word.Tab<hash.Hash>:
  match p:
    case net.Peer{
      _, _, _, _, _, _, _, _, _, _, _, line, _, _, _, _, _, _, _, _, _, _, _, tip
    }:
      line

def Peer.get.size(p: net.Peer) -> U32:
  match p:
    case net.Peer{
      _, _, _, _, _, _, _, _, _, _, _, _, size, _, _, _, _, _, _, _, _, _, _, tip
    }:
      size

def Peer.get.took(p: net.Peer) -> U32:
  match p:
    case net.Peer{
      _, _, _, _, _, _, _, _, _, _, _, _, _, took, _, _, _, _, _, _, _, _, _, tip
    }:
      took

def Peer.get.base(p: net.Peer) -> U32:
  match p:
    case net.Peer{
      _, _, _, _, _, _, _, _, _, _, _, _, _, _, base, _, _, _, _, _, _, _, _, tip
    }:
      base

def Peer.get.high(p: net.Peer) -> word.U64:
  match p:
    case net.Peer{
      _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, high, _, _, _, _, _, _, _, tip
    }:
      high

def Peer.get.time(p: net.Peer) -> word.U64:
  match p:
    case net.Peer{
      _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, time, _, _, _, _, _, _, tip
    }:
      time

def Peer.get.work(p: net.Peer) -> word.U128:
  match p:
    case net.Peer{
      _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, work, _, _, _, _, _, tip
    }:
      work

def Peer.get.open(p: net.Peer) -> Bool:
  match p:
    case net.Peer{
      _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, open, _, _, _, _, tip
    }:
      open

def Peer.get.marks(p: net.Peer) -> word.Tab<hash.Hash>:
  match p:
    case net.Peer{
      _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, marks, _, _, _, tip
    }:
      marks

def Peer.get.full(p: net.Peer) -> U32:
  match p:
    case net.Peer{
      _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, full, _, _, tip
    }:
      full

def Peer.get.mark(p: net.Peer) -> U32:
  match p:
    case net.Peer{
      _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, mark, _, tip
    }:
      mark

def Peer.get.goal(p: net.Peer) -> word.U128:
  match p:
    case net.Peer{
      _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, goal, tip
    }:
      goal

def Peer.tip(p: net.Peer) -> hash.Hash:
  match p:
    case net.Peer{_, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, tip}:
      tip

def Peer.set.tip(p: net.Peer, x: hash.Hash) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, waits, blocks, tree, asked, parts, line, size,
      took, base, high, time, work, open, marks, full, mark, goal, _
    }:
      net.Peer{
        addr, seen, fixed, known, token, sought, waits, blocks, tree, asked, parts, line, size,
        took, base, high, time, work, open, marks, full, mark, goal, x
      }

def Peer.set.asked(p: net.Peer, x: word.U64) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, waits, blocks, tree, _, parts, line, size,
      took, base, high, time, work, open, marks, full, mark, goal, tip
    }:
      net.Peer{
        addr, seen, fixed, known, token, sought, waits, blocks, tree, x, parts, line, size,
        took, base, high, time, work, open, marks, full, mark, goal, tip
      }

def Peer.set.line(p: net.Peer, x: word.Tab<hash.Hash>) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, waits, blocks, tree, asked, parts, _, size,
      took, base, high, time, work, open, marks, full, mark, goal, tip
    }:
      net.Peer{
        addr, seen, fixed, known, token, sought, waits, blocks, tree, asked, parts, x, size,
        took, base, high, time, work, open, marks, full, mark, goal, tip
      }

def Peer.set.size(p: net.Peer, x: U32) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, waits, blocks, tree, asked, parts, line, _,
      took, base, high, time, work, open, marks, full, mark, goal, tip
    }:
      net.Peer{
        addr, seen, fixed, known, token, sought, waits, blocks, tree, asked, parts, line, x,
        took, base, high, time, work, open, marks, full, mark, goal, tip
      }

def Peer.set.took(p: net.Peer, x: U32) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, waits, blocks, tree, asked, parts, line, size,
      _, base, high, time, work, open, marks, full, mark, goal, tip
    }:
      net.Peer{
        addr, seen, fixed, known, token, sought, waits, blocks, tree, asked, parts, line,
        size, x, base, high, time, work, open, marks, full, mark, goal, tip
      }

def Peer.set.open(p: net.Peer, x: Bool) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, waits, blocks, tree, asked, parts, line, size,
      took, base, high, time, work, _, marks, full, mark, goal, tip
    }:
      net.Peer{
        addr, seen, fixed, known, token, sought, waits, blocks, tree, asked, parts, line,
        size, took, base, high, time, work, x, marks, full, mark, goal, tip
      }

def Peer.set.marks(p: net.Peer, x: word.Tab<hash.Hash>) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, waits, blocks, tree, asked, parts, line, size,
      took, base, high, time, work, open, _, full, mark, goal, tip
    }:
      net.Peer{
        addr, seen, fixed, known, token, sought, waits, blocks, tree, asked, parts, line,
        size, took, base, high, time, work, open, x, full, mark, goal, tip
      }

def Peer.set.full(p: net.Peer, x: U32) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, waits, blocks, tree, asked, parts, line, size,
      took, base, high, time, work, open, marks, _, mark, goal, tip
    }:
      net.Peer{
        addr, seen, fixed, known, token, sought, waits, blocks, tree, asked, parts, line,
        size, took, base, high, time, work, open, marks, x, mark, goal, tip
      }

def Peer.set.mark(p: net.Peer, x: U32) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, waits, blocks, tree, asked, parts, line, size,
      took, base, high, time, work, open, marks, full, _, goal, tip
    }:
      net.Peer{
        addr, seen, fixed, known, token, sought, waits, blocks, tree, asked, parts, line,
        size, took, base, high, time, work, open, marks, full, x, goal, tip
      }

def Peer.set.goal(p: net.Peer, x: word.U128) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, waits, blocks, tree, asked, parts, line, size,
      took, base, high, time, work, open, marks, full, mark, _, tip
    }:
      net.Peer{
        addr, seen, fixed, known, token, sought, waits, blocks, tree, asked, parts, line,
        size, took, base, high, time, work, open, marks, full, mark, x, tip
      }

def Peer.get.waits(p: net.Peer) -> bytes.Bytes:
  match p:
    case net.Peer{
      _, _, _, _, _, _, waits, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, tip
    }:
      waits

def Peer.set.waits(p: net.Peer, x: bytes.Bytes) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, _, blocks, tree, asked, parts, line, size,
      took, base, high, time, work, open, marks, full, mark, goal, tip
    }:
      net.Peer{
        addr, seen, fixed, known, token, sought, x, blocks, tree, asked, parts, line, size,
        took, base, high, time, work, open, marks, full, mark, goal, tip
      }

def Peer.get.blocks(p: net.Peer) -> bytes.Bytes:
  match p:
    case net.Peer{
      _, _, _, _, _, _, _, blocks, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, tip
    }:
      blocks

def Peer.get.tree(p: net.Peer) -> Maybe<&2, U32>:
  match p:
    case net.Peer{
      _, _, _, _, _, _, _, _, tree, _, _, _, _, _, _, _, _, _, _, _, _, _, _, tip
    }:
      tree

# p with the blocks of an answer that wait (x), and the tree's size when that
# answer came whole (t; None: no answer is whole yet).
def Peer.set.blocks(p: net.Peer, x: bytes.Bytes, t: Maybe<&2, U32>) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, waits, _, _, asked, parts, line, size,
      took, base, high, time, work, open, marks, full, mark, goal, tip
    }:
      net.Peer{
        addr, seen, fixed, known, token, sought, waits, x, t, asked, parts, line, size,
        took, base, high, time, work, open, marks, full, mark, goal, tip
      }

def Peer.left.go(waits: bytes.Bytes) -> Bool:
  match waits:
    case bytes.BNil{}:
      False{}
    case bytes.BCon{h, t}:
      True{}

# Whether a Tx of the peer waits to be taken.
def Peer.left(p: net.Peer) -> Bool:
  Peer.left.go(Peer.get.waits(p))

# Whether a block of the peer's answer waits to be taken.
def Peer.left.blocks(p: net.Peer) -> Bool:
  Peer.left.go(Peer.get.blocks(p))

def Peer.start.put(
  p: net.Peer, base: U32, high: word.U64, time: word.U64, work: word.U128
) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, waits, blocks, tree, asked, parts, line, _, _,
      _, _, _, _, _, marks, full, mark, +goal, tip
    }:
      proved = word.U128.is_lt(chain.U128.none(), goal)
      net.Peer{
        addr, seen, fixed, known, token, sought, waits, blocks, tree, asked, parts, line, 0,
        0, base, high, time, work, False{}, marks,
        Bool.pick(U32, proved, full, 0), mark, goal, tip
      }

# The marks of a line that is not proved are forgotten: this is another line.
def Peer.start(home: tx.Net, c: chain.Chain, p: net.Peer, +base: U32) ->
  net.Peer:
  +l = chain.Chain.link(c, base)
  +none = U32.is_eq(base, chain.NOWHERE())
  next = word.U64.add(chain.Link.high(l), word.U64.from_u32(1))
  high = Bool.pick(word.U64, none, word.U64.zero(), next)
  time = Bool.pick(word.U64, none, Net.start(home), chain.Link.time(l))
  Peer.start.put(p, base, high, time, chain.Link.work(l))

# The place of a verdict among the C's: TOOK 0, HAVE 1, LONE 2, WAIT 3,
# SOON 4, VOID 5. A block whose step needs a cell is not judged: WAIT, and
# the step is done again once the cell is read (Node.wait).
def Took.rank(t: chain.Took) -> U32:
  match t:
    case chain.Needs{s}:
      3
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

def Line.at(line: word.Tab<hash.Hash>, i: U32) -> hash.Hash:
  word.Tab.get(hash.Hash, hash.Hash.zero(), line, i)

def Peer.aims(p: net.Peer) -> Bool:
  word.U128.is_lt(chain.U128.none(), Peer.get.goal(p))

# Proved: the line's last head is its last mark, its worth its goal, and the
# walk starts anew.
def Peer.head.mark(
  home: tx.Net, +c: chain.Chain, +p: net.Peer, hash: hash.Hash
) -> net.Peer:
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
      addr, seen, fixed, known, token, sought, waits, blocks, tree, asked, parts, line, +size,
      took, base, high, _, work, open, marks, full, mark, goal, tip
    }:
      net.Peer{
        addr, seen, fixed, known, token, sought, waits, blocks, tree, asked, parts,
        word.Tab.set(hash.Hash, line, size, hash), (size + 1 : U32), took, base,
        word.U64.add(high, word.U64.from_u32(1)), time,
        word.U128.add(work, more), open, marks, full, mark, goal, tip
      }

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

# A head whose parent is the walk's last, or its base, is checked as the head of
# the block after it.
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

# A head of a block of the tree starts the walk anew after that block, unless
# the walk holds it.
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

# Of a line with marks: nothing if its goal is no more than the best block; the
# next walk starts after its mark once the tree has it whole; wanted if it ends
# at its mark.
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

def Pend.share(w: Pend) -> word.U128:
  +t = Pend.tx(w)
  Pool.share(tx.Tx.work(t), Tx.size(t))

def Pend.more(+a: Pend, +b: Pend) -> Bool:
  left = word.U128.scale(tx.Tx.fees(Pend.tx(a)), Pend.share(b))
  right = word.U128.scale(tx.Tx.fees(Pend.tx(b)), Pend.share(a))
  word.U128.is_lt(right, left)

def Pool.poor() -> String:
  "the account cannot pay the fee"

def Pool.takes.end(key: hash.Hash, coin: word.U64, w: Pend) ->
  Maybe<&2, String>:
  match w:
    case Pend{t, mine, used, late, told}:
      poor = word.U64.is_lt(coin, tx.Tx.fees(t))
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
      +fees = tx.Tx.fees(before)
      word.Bool.if(
        Maybe<&2, String>,
        word.U64.is_lt(coin, fees),
        u => Some{Pool.poor()},
        u => rest(Tx.next(before), word.U64.sub(coin, fees))
      )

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

# A Tx can land after the best block and the pool's first `size` Txs if its
# account has the coin for their fees and its own, and its key is the account's
# after them.
def Pool.takes(+n: Node, +w: Pend, size: Nat) -> Maybe<&2, String>:
  root = chain.Chain.root(Node.get.chain(n))
  from = state.State.get(root, Tx.from(Pend.tx(w)))
  Pool.takes.from(Node.get.pool(n), w, size, from)

# The first cell not in memory on the walk to addr's leaf, as a step's wait.
def Node.far.go(w: Maybe<&2, Nat>, +key: hash.Hash) -> Maybe<&2, exec.Stop>:
  match w:
    case None{}:
      None{}
    case Some{at}:
      Some{exec.Want{at, key}}

def Node.far(+n: Node, addr: hash.Hash) -> Maybe<&2, exec.Stop>:
  +key = state.Hash.key(addr)
  Node.far.go(state.Tree.wants(chain.Chain.root(Node.get.chain(n)), key), key)

def Pool.has(pool: List<&2, Pend>, +name: hash.Hash) -> Bool:
  match pool:
    case Nil{}:
      False{}
    case w <> pool:
      hash.Hash.same(tx.Tx.hash(Pend.tx(w)), name) || Pool.has(pool, name)

def Pend.read.not() -> Result<&2, &2, String, Pend>:
  Fail{"not a transaction"}

def Pend.read.end(+t: tx.Tx, digest: hash.Hash, same: Bool) ->
  Result<&2, &2, String, Pend>:
  match same:
    case True{}:
      Fail{"already in the pool"}
    case False{}:
      key = sign.Sign.open(tx.Tx.sig(t), digest)
      Done{Pend{t, key, 0, 0, word.U64.zero()}}

def Pend.read.new(+n: Node, +t: tx.Tx, digest: hash.Hash, sums: Bool) ->
  Result<&2, &2, String, Pend>:
  match sums:
    case False{}:
      Pend.read.not()
    case True{}:
      Pend.read.end(t, digest, Pool.has(Node.get.pool(n), tx.Tx.hash(t)))

def Pend.read.sum(+n: Node, +t: tx.Tx, cheap: Bool) ->
  Result<&2, &2, String, Pend>:
  match cheap:
    case False{}:
      Pend.read.not()
    case True{}:
      +digest = tx.Tx.digest(Node.get.home(n), t)
      sums = Nat.is_eq(sign.Hash.sum(digest), sign.SIGN_SUM())
      Pend.read.new(n, t, digest, sums)

def Pend.read.tx(n: Node, small: Bool, r: Maybe<&2, tx.Tx> & bytes.Reader) ->
  Result<&2, &2, String, Pend>:
  match r:
    case (None{}, r):
      Pend.read.not()
    case (Some{+t}, r):
      done = Pair.fst(Bool, bytes.Reader, bytes.Reader.done(r))
      +size = Tx.size(t)
      light = word.U64.is_le(tx.Tx.work(t), block.BLOCK_WORK())
      short = word.U64.is_le(size, block.BLOCK_SIZE())
      holds = word.U64.is_le(word.U64.from_nat(tx.Tx.bytes(t)), size)
      Pend.read.sum(n, t, small && done && light && short && holds)

# The cheap checks come first: the signature's is the last.
def Pend.read(n: Node, +data: bytes.Bytes) ->
  Result<&2, &2, String, Pend>:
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

# A full pool gives up, for w, the Tx that pays least of those that are their
# account's last, if w pays more (of two that pay the same, the latest come).
def Pool.least(n: Node, w: Pend) -> Nat:
  +pool = Node.get.pool(n)
  +size = List.length(&2, Pend, pool)
  rev = List.reverse(&2, Pend, pool)
  Pool.least.go(rev, Nat.sub(size, 1n), Nil{}, w, None{}, size)

def Bid.from(u: Bid) -> hash.Hash:
  match u:
    case Bid{from, last, fees, work, room, many, out, late}:
      from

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
      fees = word.U64.add(tx.Tx.fees(t), fees)
      work = word.U64.add(tx.Tx.work(t), work)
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
        Tx.from(t), tx.Tx.hash(t), tx.Tx.fees(t), tx.Tx.work(t), Tx.size(t),
        False{}, out, late
      }
    case Pend{t, _, _, late, _} Some{before}:
      Bid.more(t, late, before)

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

# A unit is put next if it may bid, fits whole in what the block has left, pays
# more than the best so far, and, if of many, its share fits what failed units
# of many left of one block's (`lost`).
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

# Why a bid stopped: its Tx `name` cannot land (it leaves the pool), or a
# step of it met a part of the state not in memory (the bid stops there, the
# block built so far; the Tx stays).
type Halt is Data:
  Drop{name: hash.Hash}
  Hold{s: exec.Stop}

def Bid.land.took(
  name: hash.Hash,
  rest: exec.Land -> Result<&2, &2, Halt, exec.Land>,
  land: Result<&2, &2, exec.Stop, exec.Land>
) -> Result<&2, &2, Halt, exec.Land>:
  match land:
    case Fail{exec.Why{why}}:
      Fail{Drop{name}}
    case Fail{s}:
      Fail{Hold{s}}
    case Done{land}:
      rest(land)

# File reads belong to one local packing attempt and the parent that was read.
# The transaction keeps its own continuation, including the charged work.
def Draft.files(acts: List<&2, Act>, +parent: U32) -> List<&2, vm.Got>:
  match acts:
    case DraftFile{p, f} <> rest:
      +more = Draft.files(rest, parent)
      Bool.pick(List<&2, vm.Got>, U32.is_eq(p, parent), vm.File{f} <> more, more)
    case a <> rest:
      Draft.files(rest, parent)
    case Nil{}:
      Nil{}

def Draft.reads(todo: Todo, parent: U32) -> List<&2, vm.Got>:
  match todo:
    case Todo{acts, why}:
      word.Bool.if(List<&2, vm.Got>, profile.POST_STATE_V1(), u => Draft.files(acts, parent), u => Nil{})

def Bid.file(found: Maybe<&2, vm.Read>, stop: exec.Stop, next: vm.Read -> Result<&2, &2, exec.Stop, exec.Land>) ->
  Result<&2, &2, exec.Stop, exec.Land>:
  match found:
    case Some{f}:
      next(f)
    case None{}:
      Fail{stop}

def Bid.resume(k: Nat, +files: List<&2, vm.Got>, r: Result<&2, &2, exec.Stop, exec.Land>) ->
  Result<&2, &2, exec.Stop, exec.Land>:
  match k r:
    case 1n+k Fail{exec.Wants{at, exec.Again{net, book, held, root, t, high, +n}}}:
      +w = {exec.Again{net, book, held, root, t, high, n} : exec.Rest}
      Bid.file(vm.Read.find(files, n), exec.Wants{at, w}, f => Bid.resume(k, files, exec.Tx.resume(w, exec.ReadFile{f})))
    case _ r:
      r

def Bid.land.one(
  +w: Pend,
  +files: List<&2, vm.Got>,
  home: tx.Net,
  height: word.U64,
  rest: exec.Land -> Result<&2, &2, Halt, exec.Land>,
  land: exec.Land
) -> Result<&2, &2, Halt, exec.Land>:
  match land:
    case exec.Land{book, root, why, left}:
      +t = Pend.tx(w)
      took = exec.Tx.apply(home, book, root, t, height)
      Bid.land.took(tx.Tx.hash(t), rest, Bid.resume(List.length(&2, vm.Got, files), files, took))

def Bid.land(
  txs: List<&2, Pend>, +files: List<&2, vm.Got>, +home: tx.Net, +height: word.U64, land: exec.Land
) -> Result<&2, &2, Halt, exec.Land>:
  match txs:
    case Nil{}:
      Done{land}
    case w <> txs:
      Bid.land.one(
        w, files, home, height, land => Bid.land(txs, files, home, height, land), land
      )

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

def Pool.late(pool: List<&2, Pend>, +name: hash.Hash, +bit: U32) ->
  List<&2, Pend>:
  match pool:
    case Nil{}:
      Nil{}
    case +w <> pool:
      same = hash.Hash.same(tx.Tx.hash(Pend.tx(w)), name)
      marked = Pend.mark(w, (Pend.late(w) .|. bit : U32))
      Bool.pick(Pend, same, marked, w) <> Pool.late(pool, name, bit)

def Draft.adds(txs: List<&2, Pend>, d: Draft) -> Draft:
  match txs:
    case Nil{}:
      d
    case w <> txs:
      +t = Pend.tx(w)
      Draft.adds(txs, Draft.add(d, tx.Tx.work(t), Tx.size(t)))

# If a Tx of the unit is not valid, the node is as it was but for that Tx's
# mark: 1 in a unit of many (whose share is then lost), 2 alone.
def Node.pack.took(
  +n: Node,
  +u: Bid,
  +lost: word.U128,
  rest: Node -> word.U128 -> Node,
  txs: List<&2, Pend>,
  land: Result<&2, &2, Halt, exec.Land>
) -> Node:
  match u land:
    case _ Fail{Hold{s}}:
      Node.wait(n, exec.Stop.need(s))
    case Bid{from, last, fees, work, room, +many, out, late} Fail{Drop{name}}:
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
        txs, Draft.reads(Node.get.todo(n), chain.Chain.at(c)),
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
  +n: Node,
  +at: Nat,
  next: Node -> Nat -> Node,
  t: tx.Tx,
  room: Bool,
  key: Maybe<&2, hash.Hash>
) -> Node:
  match room key:
    case True{} Some{key}:
      next(Pool.put(n, Pend{t, key, 0, 0, word.U64.zero()}, at), 1n+at)
    case _ _:
      next(n, at)

# A block's Txs go back as the block has them, each with the key that its
# signature opens to (one that opens to none is not put back).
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
    case +t <> txns:
      size = List.length(&2, Pend, Node.get.pool(n))
      key = tx.Tx.open(Node.get.home(n), t)
      Node.fill.one(
        n,
        at,
        n => at => Node.fill.txns(txns, place, 1n+i, n, at, rest),
        t,
        Nat.is_lt(size, POOL_SIZE()),
        key
      )

# The Txs of blocks that left the best line go back, the first block's first;
# who walked the state there read the blocks from the file (Node.run.settle).
def Node.fill.back(blocks: List<&2, block.Block>, +n: Node, at: Nat) -> Node:
  match blocks:
    case Nil{}:
      n
    case b <> blocks:
      Node.fill.txns(
        chain.Block.txns(b),
        0,
        0n,
        n,
        at,
        n => at => Node.fill.back(blocks, n, at)
      )

# A Tx of the pool whose account is not in memory stays: it is asked again
# when a block would take it.
def Node.fill.why(far: Maybe<&2, exec.Stop>, +n: Node, +w: Pend) ->
  Maybe<&2, String>:
  match far:
    case Some{s}:
      None{}
    case None{}:
      Pool.takes(n, w, POOL_SIZE())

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
      far = Node.far(n, Tx.from(Pend.tx(w)))
      n = Node.fill.kept(n, w, Node.fill.why(far, n, w))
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

# The pool asked again, after the Txs of the blocks that left the best line
# went back to it, and the block built again.
def Node.fill.keeps(+n: Node) -> Node:
  pool = Node.get.pool(n)
  Node.fill.end(Node.fill.keep(pool, Node.set.pool(n, Nil{})))

# After the best block changed, from the one at `was`: the state stands
# after it; the Txs of the blocks that left the best line go back to the
# pool, before the others, as they came before them, while it has room;
# the Txs that can no longer land leave it; and a node that mines builds
# its block again. Here the state already stands after the best block,
# which `was` leads to (Chain.add applied it on the state's own line), or
# it does not yet: then the walk from the file does all this after it
# (Node.run.settle), and here nothing is done.
def Node.fill(+n: Node, was: U32) -> Node:
  +c = Node.get.chain(n)
  word.Bool.if(
    Node,
    chain.Chain.stands(c),
    u => Node.fill.keeps(Node.set.chain(n, chain.Chain.rest(c))),
    u => n
  )

def Node.tx.tell(+n: Node, data: bytes.Bytes, from: Maybe<&2, net.Addr>) ->
  Node & Bool:
  net = net.Net.tell(Node.get.net(n), Node.get.now(n), from, 't', data)
  (Node.set.why(Node.set.net(n, net), "waits for the next block"), True{})

def Node.tx.put(
  +n: Node, data: bytes.Bytes, from: Maybe<&2, net.Addr>, w: Pend
) -> Node & Bool:
  w = Pend.tell(w, Node.clock(n))
  pool = List.append(&2, Pend, Node.get.pool(n), [w])
  n = Node.set.draft(n, Draft.old(Node.get.draft(n)))
  Node.tx.tell(Node.set.pool(n, pool), data, from)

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

# A Tx whose account is not in memory waits for its cell (Node.wait).
def Node.tx.near(
  far: Maybe<&2, exec.Stop>, +n: Node, data: bytes.Bytes,
  from: Maybe<&2, net.Addr>, +w: Pend
) -> Node & Bool:
  match far:
    case Some{s}:
      (Node.wait(n, exec.Stop.need(s)), False{})
    case None{}:
      size = List.length(&2, Pend, Node.get.pool(n))
      Node.tx.takes(n, data, from, w, Pool.takes(n, w, size))

def Node.tx.read(
  +n: Node,
  data: bytes.Bytes,
  from: Maybe<&2, net.Addr>,
  w: Result<&2, &2, String, Pend>
) -> Node & Bool:
  match w:
    case Fail{why}:
      (Node.set.why(n, why), False{})
    case Done{+w}:
      Node.tx.near(Node.far(n, Tx.from(Pend.tx(w))), n, data, from, w)

# True if it joined the pool: then it is told to the peers. Else the node's
# `why` says why, and it is told to nobody: one that the pool holds, given
# again, too.
def Node.tx(+n: Node, +data: bytes.Bytes, from: Maybe<&2, net.Addr>) ->
  Node & Bool:
  Node.tx.read(n, data, from, Pend.read(n, data))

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

# What a node leaves to its loop is one list, in the order it was asked: the
# packets its Net was told to send among it.
def Node.drain(+n: Node) -> Node:
  Node.drain.go(n, net.Net.flush(Node.get.net(n)))

def Node.act.go(+n: Node, a: Act, t: Todo) -> Node:
  match t:
    case Todo{acts, dead}:
      Node.set.todo(n, Todo{a <> acts, dead})

def Node.act(n: Node, a: Act) -> Node:
  +n = Node.drain(n)
  Node.act.go(n, a, Node.get.todo(n))

def Node.say(n: Node, line: String) -> Node:
  Node.act(n, Say{line})

def Node.keep(n: Node, block: bytes.Bytes) -> Node:
  Node.act(n, Keep{block})

def Net.peers(net: net.Net) -> List<&2, net.Peer>:
  match net:
    case net.Net{sent, name, secret, peers, seen, owed, paid}:
      peers

def Net.set.peers(net: net.Net, peers: List<&2, net.Peer>) -> net.Net:
  match net:
    case net.Net{sent, name, secret, _, seen, owed, paid}:
      net.Net{sent, name, secret, peers, seen, owed, paid}

def Node.put(+n: Node, p: net.Peer) -> Node:
  Node.set.net(n, net.Net.put(Node.get.net(n), p))

def Node.with.go(
  n: Node, f: Node -> net.Peer -> Node, p: Maybe<&2, net.Peer>
) -> Node:
  match p:
    case None{}:
      n
    case Some{p}:
      f(n)(p)

def Node.with(+n: Node, addr: net.Addr, f: Node -> net.Peer -> Node) -> Node:
  Node.with.go(n, f, net.Net.find(Node.get.net(n), addr))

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

def Node.add.keep(n: Node, +c: chain.Chain, data: bytes.Bytes) -> Node:
  Node.keep(n, data)

def Node.add.took(+n: Node, data: bytes.Bytes, r: chain.Chain & chain.Took) ->
  Node & chain.Took:
  match r:
    case (c, chain.Needs{+s}):
      (Node.wait(n, exec.Stop.need(s)), chain.Needs{s})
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
      hash = block.Head.hash(wire.Block.head(data))
      Node.add.want(data, Node.wants(n, hash))
    case (n, t):
      (n, t)

def Node.add(+n: Node, +data: bytes.Bytes) -> Node & chain.Took:
  home = Node.get.home(n)
  r = chain.Chain.add(home, Node.get.chain(n), data, False{}, Node.clock(n))
  Node.add.go(data, Node.add.took(n, data, r))

def Node.peer.wants(+n: Node, p: net.Peer) -> net.Peer & Bool:
  Peer.wants(Node.get.home(n), Node.get.chain(n), p)

# A hash of the question, after its height.
def Node.ask.push(b: bytes.Bytes, +h: word.U64, hash: hash.Hash) -> bytes.Bytes:
  hash.Bytes.push_hash(bytes.Bytes.push_u64(b, h), hash)

# The locator's foot (Chain.foot) under the height `under`: each block the line's
# file gave (a height it did not give is not named).
def Node.ask.foot(hs: List<&2, U32>, +c: chain.Chain, +under: U32, +b: bytes.Bytes) ->
  bytes.Bytes:
  match hs:
    case Nil{}:
      b
    case +h <> hs:
      +hash = chain.Link.hash(chain.Chain.on(c, h))
      named = U32.is_lt(h, under) && Bool.not(chain.Hash.zero(hash))
      +more = Node.ask.push(b, word.U64.from_u32(h), hash)
      Node.ask.foot(hs, c, under, Bool.pick(bytes.Bytes, named, more, b))

# The best line's hashes from the top down, as long as memory holds them, then
# the locator's foot.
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
      Node.ask.foot(chain.Chain.foot(c), c, word.U64.lo(h), b)
    case 1n+turns:
      under = word.U64.is_lt(step, h)
      +low = Bool.pick(word.U64, under, word.U64.sub(h, step), word.U64.zero())
      one = word.U64.from_u32(1)
      next = Bool.pick(word.U64, U32.is_lt(i, 3), one, word.U64.add(step, step))
      +hash = chain.Link.hash(chain.Chain.on(c, word.U64.lo(low)))
      gone = chain.Hash.zero(hash)
      word.Bool.if(
        bytes.Bytes,
        word.U64.is_zero(h) || gone,
        u => Node.ask.foot(chain.Chain.foot(c), c, word.U64.lo(h), b),
        u => Node.ask.line(
          turns, c, low, next, (i + 1 : U32), Node.ask.push(b, low, hash)
        )
      )

# The block the question names first, after its height: the walk's last taken
# (want) or last (more) hash, at the height the walk gives it; else the walk's
# base block; else none.
def Node.ask.at(c: chain.Chain, +p: net.Peer, +want: Bool, +more: Bool) ->
  word.U64 & hash.Hash:
  +base = Peer.get.base(p)
  +took = Peer.get.took(p)
  +size = Peer.get.size(p)
  +based = U32.is_ne(base, chain.NOWHERE()) && (want || more)
  +l = chain.Chain.link(c, base)
  at = Bool.pick(hash.Hash, based, chain.Link.hash(l), hash.Hash.zero())
  high = Bool.pick(word.U64, based, chain.Link.high(l), word.U64.zero())
  +first = want && U32.is_ne(took, 0)
  last = Bool.not(first) && more && U32.is_ne(size, 0)
  +k = Bool.pick(U32, first, took, size)
  +walk = first || last
  +top = word.U64.add(Peer.get.high(p), word.U64.from_u32(k))
  walked = word.U64.sub(top, word.U64.from_u32((size + 1 : U32)))
  hash = Bool.pick(hash.Hash, walk, Line.at(Peer.get.line(p), (k - 1 : U32)), at)
  {(Bool.pick(word.U64, walk, walked, high), hash) : word.U64 & hash.Hash}

def Node.ask.named(b: bytes.Bytes, r: word.U64 & hash.Hash) -> bytes.Bytes:
  match r:
    case (h, hash):
      Node.ask.push(b, h, hash)

def Node.ask.send(+n: Node, p: net.Peer, +want: Bool, +more: Bool) -> Node:
  +c = Node.get.chain(n)
  +p = Peer.set.asked(p, Node.get.now(n))
  +b = {bytes.BCon{word.Byte.from_u32(Bool.to_u32(more)), bytes.BNil{}} : bytes.Bytes}
  at = Node.ask.named(b, Node.ask.at(c, p, want, more))
  b = Bool.pick(bytes.Bytes, want || more, at, b)
  one = word.U64.from_u32(1)
  b = Node.ask.line(29n, c, Node.height(n), one, 0, b)
  b = Node.ask.push(b, word.U64.zero(), hash.Hash.zero())
  net = net.Net.put(Node.get.net(n), p)
  Node.set.net(n, net.Net.send(net, net.Peer.addr(p), 'g', b))

def Node.ask.go(+n: Node, must: Bool, r: net.Peer & Bool) -> Node:
  match r:
    case (+p, +want):
      more = Bool.not(want) && (Peer.aims(p) || Peer.get.open(p))
      since = word.U64.sub(Node.get.now(n), Peer.get.asked(p))
      early = Bool.not(must) && word.U64.is_lt(since, ASK_WAIT())
      held = Peer.left.blocks(p)
      word.Bool.if(
        Node,
        early || held,
        u => Node.put(n, p),
        u => Node.ask.send(n, p, want, more)
      )

# Asks a peer for what this node lacks of its line. With a walk of it that
# is wanted, the blocks ('g') after the last block that the tree has of
# the walk; with one that is not, the heads ('n') after its last, or after
# its base if it has none, if the peer's last answer of heads was full (a
# short one is the end of the peer's line: such a walk is stale) or its
# line has a mark to reach; else the blocks after this node's best. The
# question names that block, then the best line's hashes: the last one,
# each of the first 4 one lower than the one before, then twice as far
# each time while memory holds them, then the locator's foot, then 32 zeros
# (the hash before the first block); each hash after its height. Not twice
# within ASK_WAIT, unless it `must`: the last answer came; never while blocks
# of its last answer wait to be taken (the answer would be those again: the
# last of them taken asks, Node.turn.asked).
def Node.ask(+n: Node, p: net.Peer, must: Bool) -> Node:
  Node.ask.go(n, must, Node.peer.wants(n, p))

def Net.get.owed(net: net.Net, i: U32) -> word.U64:
  match net:
    case net.Net{sent, name, secret, peers, seen, owed, paid}:
      word.Tab.get(word.U64, word.U64.zero(), owed, i)

def Net.set.owed(net: net.Net, i: U32, x: word.U64) -> net.Net:
  match net:
    case net.Net{sent, name, secret, peers, seen, owed, paid}:
      owed = word.Tab.set(word.U64, owed, i, x)
      net.Net{sent, name, secret, peers, seen, owed, paid}

# An address with no place has its IP's share, one of 64 (by this node's token
# for the IP alone).
def Node.owes.share(net: net.Net, to: net.Addr) -> U32:
  match to:
    case net.Addr{host, port}:
      (64 + (host .&. 63 : U32) : U32)

def Node.owes.at(net: net.Net, to: net.Addr, place: Maybe<&2, U32>) -> U32:
  match place:
    case Some{i}:
      i
    case None{}:
      Node.owes.share(net, to)

# What it had, and SERVE_RATE bytes a second since it was last asked, SERVE_MOST
# at the most.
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

# An address may be sent its place's count of bytes, or with no place its IP's
# share's.
def Node.owes(+net: net.Net, +to: net.Addr, now: word.U64) -> net.Net & U32:
  i = Node.owes.at(net, to, net.Net.place(net, to))
  Node.owes.go(net, i, now)

# An answer starts after the first block that r names that the best line holds
# at the height named with it (32 zeros name the one before the first block),
# or at `top`.
def Node.serve.from(
  turns: Nat, +c: chain.Chain, +r: bytes.Bytes, +top: word.U64, +named: U32
) -> word.U64 & U32:
  match turns:
    case 0n:
      (top, named)
    case 1n+turns:
      +high = word.U64.from_bytes(bytes.Bytes.vec(8n, r))
      +hash = chain.Head.at(r, 8n)
      +zero = chain.Hash.zero(hash)
      line = chain.Link.hash(chain.Chain.on(c, word.U64.lo(high)))
      held = word.U64.is_lt(high, top) && hash.Hash.same(line, hash)
      next = word.U64.add(high, word.U64.from_u32(1))
      from = Bool.pick(word.U64, zero, word.U64.zero(), next)
      +count = (named + 1 : U32)
      word.Bool.if(
        word.U64 & U32,
        bytes.Bytes.has(40n, r),
        u => word.Bool.if(
          word.U64 & U32,
          zero || held,
          u => (from, count),
          u => Node.serve.from(turns, c, bytes.Bytes.drop(40n, r), top, count)
        ),
        u => (top, named)
      )

def Node.serve.go(
  turns: Nat,
  +c: chain.Chain,
  +owed: word.U64,
  +heads: Bool,
  +h: word.U64,
  +top: word.U64,
  +last: word.U64,
  +size: Nat,
  +all: List<&2, net.Piece>
) -> word.U64 & List<&2, net.Piece>:
  match turns:
    case 0n:
      (owed, all)
    case 1n+turns:
      +l = chain.Chain.on(c, word.U64.lo(h))
      +lies = chain.Link.lies(l)
      +many = chain.Link.size(l)
      pack = hash.Bytes.push_hash(bytes.BNil{}, chain.Link.pack(l))
      +at = word.U64.add(lies, word.U64{8, 0})
      head = {net.Piece{at, 80, pack} : net.Piece}
      whole = {net.Piece{lies, (many + 8 : U32), bytes.BNil{}} : net.Piece}
      piece = Bool.pick(net.Piece, heads, head, whole)
      long = Nat.add(8n, U32.to_nat(many))
      +more = Bool.pick(Nat, heads, block.HEAD_BYTES(), long)
      fits = Nat.is_le(Nat.add(size, more), PART_ROOM())
      near = Bool.not(heads) || word.U64.is_lt(h, last)
      there = Bool.not(chain.Hash.zero(chain.Link.hash(l)))
      on = word.U64.is_lt(h, top) && near && there
      next = word.U64.add(h, word.U64.from_u32(1))
      +cost = word.U64.from_nat(more)
      pays = Bool.not(word.U64.is_lt(owed, cost))
      word.Bool.if(
        word.U64 & List<&2, net.Piece>,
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

def Pieces.size(pieces: List<&2, net.Piece>) -> Nat:
  match pieces:
    case Nil{}:
      0n
    case net.Piece{at, many, tail} <> pieces:
      more = Nat.add(U32.to_nat(many), bytes.Bytes.size(tail))
      Nat.add(more, Pieces.size(pieces))

def Node.serve.send(
  +n: Node,
  to: net.Addr,
  i: U32,
  heads: Bool,
  r: word.U64 & List<&2, net.Piece>
) -> Node:
  match r:
    case (owed, +pieces):
      +size = Pieces.size(pieces)
      +net = Net.set.owed(Node.get.net(n), i, owed)
      kind = Bool.pick(Char, heads, 'd', 'a')
      pieces = List.reverse(&2, net.Piece, pieces)
      Node.set.net(n, net.Net.read(net, to, kind, size, pieces))

# The turns are the heights left to serve and one, 4,096 at most: a turn
# serves one height, and the turn at the top serves none.
def Node.serve.owed(
  +n: Node,
  to: net.Addr,
  +heads: Bool,
  +from: word.U64,
  +top: word.U64,
  r: net.Net & U32
) -> Node:
  match r:
    case (+net, +i):
      last = word.U64.add(from, word.U64.from_u32(SERVE_HEADS()))
      c = Node.get.chain(n)
      owed = Net.get.owed(net, i)
      +left = word.U64.sub(top, from)
      few = word.U64.is_lt(left, word.U64.from_u32(4095))
      most = Bool.pick(U32, few, word.U64.lo(left), 4095)
      turns = Nat.add(1n, U32.to_nat(most))
      sent = Node.serve.go(turns, c, owed, heads, from, top, last, 0n, Nil{})
      Node.serve.send(Node.set.net(n, net), to, i, heads, sent)

def Node.serve.end(
  +n: Node, +to: net.Addr, asked: Bool, top: word.U64, r: word.U64 & U32
) -> Node:
  match r:
    case (from, named):
      heads = asked || U32.is_gt(named, 1)
      owed = Node.owes(Node.get.net(n), to, Node.get.now(n))
      Node.serve.owed(n, to, heads, from, top, owed)

# Answers an address that named blocks, after the first of them that the
# best line holds (32 zeros name the one before the first block), with one
# message: the line's next heads ('d'), if it asked for heads ('n'), or if
# that block is not the first that it named (the two lines part there, and
# the heads say what this one is worth); else the line's next blocks
# ('a'), each after its size, as many as a message holds. If the line
# holds none of them, or no block after, an empty answer: there is none
# (a peer asks again only once its answer came).
def Node.serve.heads(r: bytes.Bytes) -> Bool:
  match r:
    case bytes.BCon{h, t}:
      Bool.not(U32.is_eq(word.Byte.to_u32(h), 0))
    case bytes.BNil{}:
      False{}

def Node.serve.ask(+n: Node, +to: net.Addr, +q: bytes.Bytes) -> Node:
  +top = Node.height(n)
  asked = Node.serve.heads(q)
  +r = bytes.Bytes.drop(1n, q)
  turns = Nat.add(1n, Nat.div(bytes.Bytes.size(r), 40n))
  from = Node.serve.from(turns, Node.get.chain(n), r, top, 0)
  Node.serve.end(n, to, asked, top, from)

# A question naming more than ASK_MOST hashes ends the stream.
def Node.serve(+n: Node, +to: net.Addr, +q: bytes.Bytes) -> Node:
  long = Nat.is_lt(Nat.mul(40n, U32.to_nat(ASK_MOST())), Nat.sub(bytes.Bytes.size(q), 1n))
  word.Bool.if(
    Node,
    long,
    u => Node.set.net(n, net.Net.shut(Node.get.net(n), to)),
    u => Node.serve.ask(n, to, q)
  )

# The best block said, and its tip told to the peers but `not` (who lacks
# it asks).
def Node.best.say(+n: Node, not: Maybe<&2, net.Addr>) -> Node:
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
  tip = bytes.Bytes.push_u64(hash.Bytes.push_hash(bytes.BNil{}, chain.Link.hash(l)), word.U64.zero())
  net = net.Net.tell(Node.get.net(n), Node.get.now(n), not, 'p', tip)
  Node.set.net(n, net)

def Node.best.go(
  +n: Node, was: U32, not: Maybe<&2, net.Addr>, same: Bool
) -> Node:
  match same:
    case True{}:
      n
    case False{}:
      Node.fill(Node.best.say(n, not), was)

# If the best block changed: it is said, its tip is told at once to the
# peers but `not` (who lacks it asks), and the pool follows; if the state
# does not stand after it yet, the walk from the file does this after it
# (Node.run.settle).
def Node.best(+n: Node, +was: U32, not: Maybe<&2, net.Addr>) -> Node:
  +c = Node.get.chain(n)
  moved = U32.is_ne(chain.Chain.tip(c), was) && chain.Chain.stands(c)
  same = Bool.not(moved)
  Node.best.go(n, was, not, same)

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
        u => (Node.best(n, best, None{}), U32.is_eq(rank, 0))
      )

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

# A block not taken now is held if it may join later; its head goes to its
# sender's walk if its time has come.
def Node.block.left(
  +n: Node, +data: bytes.Bytes, from: Maybe<&2, net.Addr>, +rank: U32
) -> Node:
  +head = wire.Block.head(data)
  held = Node.hold(n, data, block.Head.hash(head))
  n = Bool.pick(Node, U32.is_ge(rank, 2), held, n)
  Node.block.from(n, head, U32.is_le(rank, 3), from)

def Node.block.wants(+n: Node, r: net.Peer & Bool) -> Node:
  match r:
    case (p, wants):
      +n = Node.put(n, p)
      word.Bool.if(Node, wants, u => Node.held(n), u => n)

def Node.block.asks(+n: Node, p: net.Peer) -> Node:
  Node.block.wants(n, Node.peer.wants(n, p))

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
      n = Node.best(n, best, from)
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

def Net.name(net: net.Net) -> U32:
  match net:
    case net.Net{sent, name, secret, peers, seen, owed, paid}:
      name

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

def Peers.at(peers: List<&2, net.Peer>, i: Nat) -> Maybe<&2, net.Peer>:
  match peers i:
    case Nil{} i:
      None{}
    case p <> peers 0n:
      Some{p}
    case p <> peers 1n+i:
      Peers.at(peers, i)

# A hello (SPEC 10), the first message of each side of a stream: the
# network's two numbers, this node's name (drawn at its start) and the port
# that it takes streams on.
def Node.hello(+n: Node, +addr: net.Addr) -> Node:
  +home = Node.get.home(n)
  +net = Node.get.net(n)
  b = bytes.Bytes.push_u64(bytes.BNil{}, Net.start(home))
  b = bytes.Bytes.push_u64(b, Net.level(home))
  b = bytes.Bytes.push_u64(b, net.Net.me(net))
  b = bytes.Bytes.push_u64(b, word.U64.from_u32(net.Net.port(net)))
  Node.set.net(n, net.Net.send(net, addr, 'h', b))

def Peer.met(p: net.Peer, mine: word.U64) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, sought, waits, blocks, tree, asked, parts, line, size,
      took, base, high, time, work, open, marks, full, mark, goal, tip
    }:
      net.Peer{
        addr, seen, fixed, True{}, mine, sought, waits, blocks, tree, asked, parts, line,
        size, took, base, high, time, work, open, marks, full, mark, goal, tip
      }

def Peer.get.sought(p: net.Peer) -> Bool:
  match p:
    case net.Peer{
      _, _, _, _, _, sought, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, tip
    }:
      sought

def Peer.set.sought(p: net.Peer, x: Bool) -> net.Peer:
  match p:
    case net.Peer{
      addr, seen, fixed, known, token, _, waits, blocks, tree, asked, parts, line, size, took,
      base, high, time, work, open, marks, full, mark, goal, tip
    }:
      net.Peer{
        addr, seen, fixed, known, token, x, waits, blocks, tree, asked, parts, line, size,
        took, base, high, time, work, open, marks, full, mark, goal, tip
      }

def Node.greet.read() -> bytes.Read(List<&2, word.U64> & Bool):
  do bytes.Read<List<&2, word.U64> & Bool>:
    start : word.U64 <- bytes.Reader.u64
    level : word.U64 <- bytes.Reader.u64
    name : word.U64 <- bytes.Reader.u64
    port : word.U64 <- bytes.Reader.u64
    bad : Bool <- bytes.Reader.bad
    return ([start, level, name, port], Bool.not(bad))

# Whether a peer but the one at `from` has the name.
def Peers.named(peers: List<&2, net.Peer>, +name: word.U64, +from: net.Addr) -> Bool:
  match peers:
    case Nil{}:
      False{}
    case +p <> peers:
      +same = word.U64.is_eq(net.Peer.name(p), name) && net.Peer.known(p)
      +other = Bool.not(net.Addr.same(net.Peer.addr(p), from))
      (same && other) || Peers.named(peers, name, from)

def Node.greet.ok(+n: Node, +from: net.Addr, +name: word.U64, r: net.Net & Maybe<&2, net.Peer>) ->
  Node:
  match r:
    case (net, None{}):
      Node.set.net(n, net.Net.shut(net, from))
    case (net, Some{p}):
      +p = Peer.met(p, name)
      Node.ask(Node.set.net(n, net.Net.put(net, p)), p, False{})

def Node.greet.said(
  +n: Node, +from: net.Addr, said: List<&2, word.U64> & Bool
) -> Node:
  match said:
    case (a <> b <> +name <> port <> Nil{}, whole):
      +home = Node.get.home(n)
      +net = Node.get.net(n)
      ours = whole && word.U64.is_eq(a, Net.start(home)) && word.U64.is_eq(b, Net.level(home))
      self = word.U64.is_eq(name, net.Net.me(net))
      twice = Peers.named(Net.peers(net), name, from)
      word.Bool.if(
        Node,
        ours && Bool.not(self) && Bool.not(twice),
        u => Node.greet.ok(n, from, name, net.Net.peer(net, Node.get.now(n), from, False{})),
        u => Node.set.net(n, net.Net.shut(net, from))
      )
    case _:
      Node.set.net(n, net.Net.shut(Node.get.net(n), from))

# Takes a hello: one of another network, of this node itself, or of a node
# that is a peer already ends the stream; else its sender is a known peer,
# under its name, and is asked where its line stands.
def Node.greet(n: Node, from: net.Addr, r: bytes.Bytes) -> Node:
  said = Node.greet.read()(bytes.Left{r})
  said = Pair.fst(List<&2, word.U64> & Bool, bytes.Reader, said)
  Node.greet.said(n, from, said)

def Node.hear.tip.wants(+n: Node, r: net.Peer & Bool) -> Node:
  match r:
    case (+p, wants):
      +n = Node.put(n, p)
      word.Bool.if(Node, wants, u => Node.ask(n, p, False{}), u => n)

# A peer says its best block, kept as its tip: it is asked if the tree
# lacks that block, or wants a block of its walk.
def Node.hear.tip(+n: Node, p: net.Peer, +r: bytes.Bytes) -> Node:
  +p = Peer.set.tip(p, chain.Head.at(r, 0n))
  +n = Node.put(n, p)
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

def Node.hear.heads.one(
  r: net.Peer & chain.Took,
  rest: net.Peer -> chain.Took -> net.Peer & chain.Took
) -> net.Peer & chain.Took:
  match r:
    case (p, took):
      rest(p)(took)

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
  Node.hear.heads.ask(n, Node.peer.wants(n, p))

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
      wants = Node.peer.wants(n, p)
      Node.hear.heads.held(n, net.Peer.addr(p), wants)

# A peer's answer of heads was full if it had SERVE_HEADS of them. If its walk
# is wanted now, the blocks held are tried, and the peer is asked on.
def Node.hear.heads(+n: Node, p: net.Peer, +r: bytes.Bytes) -> Node:
  +size = bytes.Bytes.size(r)
  each = word.U64.from_nat(block.HEAD_BYTES())
  whole = word.U64.mul(word.U64.from_u32(SERVE_HEADS()), each)
  full = word.U64.is_eq(word.U64.from_nat(size), whole)
  turns = Nat.add(1n, Nat.div(size, block.HEAD_BYTES()))
  home = Node.get.home(n)
  c = Node.get.chain(n)
  took = Node.hear.heads.go(turns, home, c, Node.clock(n), p, r, chain.Took{})
  Node.hear.heads.end(n, full, took)

# An answer's whole blocks ('A': those of an answer not whole yet; 'a': its
# last part) wait in the peer, each its size and bytes, to be taken one a turn
# (Node.turn); once the answer is whole, the tree's size then is kept, to ask
# the peer again if its blocks grew the tree.
def Peer.answer(+p: net.Peer, r: bytes.Bytes, whole: Bool, tree: U32) -> net.Peer:
  +blocks = bytes.Bytes.push(Peer.get.blocks(p), r)
  t = Bool.pick(Maybe<&2, U32>, whole && Peer.left.go(blocks), Some{tree}, Peer.get.tree(p))
  Peer.set.blocks(p, blocks, t)

def Node.hear.blocks.part(n: Node, +from: net.Addr, +r: bytes.Bytes) -> Node:
  Node.with(n, from, n => p => Node.put(n, Peer.answer(p, r, False{}, 0)))

def Node.hear.blocks(+n: Node, +from: net.Addr, +r: bytes.Bytes) -> Node:
  +tree = chain.Chain.size(Node.get.chain(n))
  Node.with(n, from, n => p => Node.put(n, Peer.answer(p, r, True{}, tree)))

# p asked again if the tree grew past `tree` (Some: its answer is all taken).
def Node.turn.asked(+n: Node, addr: net.Addr, tree: Maybe<&2, U32>) -> Node:
  match tree:
    case None{}:
      n
    case Some{t}:
      grew = U32.is_gt(chain.Chain.size(Node.get.chain(n)), t)
      word.Bool.if(Node, grew, u => Node.with(n, addr, n => p => Node.ask(n, p, True{})), u => n)

# The block next in p's answer taken, and p's answer left without it; once the
# answer came whole and all of it is taken, p is asked again if the tree grew
# (the C asks so after an answer: node.c's 'a').
def Node.turn.block(n: Node, +p: net.Peer) -> Node:
  +blocks = Peer.get.blocks(p)
  +tree = Peer.get.tree(p)
  +size = word.U64.to_nat(word.U64.from_bytes(bytes.Bytes.vec(8n, blocks)))
  +body = bytes.Bytes.drop(8n, blocks)
  +rest = bytes.Bytes.drop(size, body)
  +addr = net.Peer.addr(p)
  +done = Bool.not(Peer.left.go(rest))
  n = Node.put(n, Peer.set.blocks(p, rest, Bool.pick(Maybe<&2, U32>, done, None{}, tree)))
  n = Pair.fst(Node, chain.Took, Node.block(n, bytes.Bytes.take(size, body), Some{addr}))
  Node.turn.asked(n, addr, Bool.pick(Maybe<&2, U32>, done, tree, None{}))

# One block a turn, of the first peer whose answer has one: a turn's silence is
# one block's run (the C takes one Tx a turn so: node.c's node_talk).
def Node.turn.blocks(peers: List<&2, net.Peer>, +n: Node) -> Node:
  match peers:
    case Nil{}:
      n
    case +p <> peers:
      word.Bool.if(
        Node,
        Peer.left.blocks(p),
        u => Node.with(n, net.Peer.addr(p), n => p => Node.turn.block(n, p)),
        u => Node.turn.blocks(peers, n)
      )

# Between two readings of the socket a node opens one signature a peer, whatever
# the peers say, and loses no Tx for it; and takes one block of an answer.
def Node.turn(+n: Node) -> Node:
  +m = Node.turn.go(Net.peers(Node.get.net(n)), n)
  Node.turn.blocks(Net.peers(Node.get.net(m)), m)

def Node.left.go(peers: List<&2, net.Peer>) -> Bool:
  match peers:
    case Nil{}:
      False{}
    case +p <> peers:
      Peer.left(p) || Peer.left.blocks(p) || Node.left.go(peers)

# Whether a Tx or a block waits at a peer, or the state is not after the best
# block yet (the walk lays one block a turn): the next turn does not wait on
# the socket.
def Node.left(+n: Node) -> Bool:
  stands = chain.Chain.stands(Node.get.chain(n))
  Node.left.go(Net.peers(Node.get.net(n))) || Bool.not(stands)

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

def Wallet.entry(e: Maybe<&2, state.Entry>) -> String:
  match e:
    case Some{state.User{key, coin}}:
      String.concat(["kind account\ncoin ", word.U64.show(coin), "\nkey ", hash.Hash.text(key), "\n"])
    case Some{state.Cont{coin, main, stat}}:
      String.concat(["kind contract\ncoin ", word.U64.show(coin), "\nmain ", word.U64.show(main), "\n"])
    case _:
      "kind none\ncoin 0\n"

def Wallet.op(r: bytes.Bytes) -> U32:
  match r:
    case bytes.BCon{h, t}:
      word.Byte.to_u32(h)
    case bytes.BNil{}:
      0

def Wallet.said(+n: Node, +to: net.Addr, text: String) -> Node:
  Node.set.net(n, net.Net.send(Node.get.net(n), to, 'w', bytes.Bytes.print(bytes.BNil{}, text)))

def Wallet.tx(+data: bytes.Bytes, +to: net.Addr, r: Node & Bool) -> Node:
  match r:
    case (+n, ok):
      text = String.concat([
        "ok ", U32.show(Bool.to_u32(ok)), "\nhash ", hash.Hash.text(hash.Hash.of(data)),
        "\nwhy ", Node.get.why(n), "\n"
      ])
      Wallet.said(n, to, text)

# An entry asked of a far part of the state waits for its cell (Node.wait).
def Wallet.look(
  far: Maybe<&2, exec.Stop>, +n: Node, from: net.Addr, root: state.Tree,
  addr: hash.Hash
) -> Node:
  match far:
    case Some{s}:
      Node.wait(n, exec.Stop.need(s))
    case None{}:
      Wallet.said(n, from, Wallet.entry(state.State.get(root, addr)))

# A wallet's question ('w', SPEC 10), by its first byte, answered with lines of
# `name value`: 'e' ADDR, the entry's kind, coin, and key (an account) or main
# (a contract); 't' TX, whether the Tx joined the pool, its hash and why.
# Asked of any stream, one at a time; nothing is kept.
def Node.wallet(+n: Node, +from: net.Addr, +r: bytes.Bytes) -> Node:
  +op = Wallet.op(r)
  +q = bytes.Bytes.drop(1n, r)
  +entry = U32.is_eq(op, 101) && Nat.is_eq(bytes.Bytes.size(q), 32n)
  +addr = Pair.fst(hash.Hash, bytes.Reader, hash.Reader.hash()(bytes.Left{q}))
  root = chain.Chain.root(Node.get.chain(n))
  word.Bool.if(
    Node,
    entry,
    u => Wallet.look(Node.far(n, addr), n, from, root, addr),
    u => word.Bool.if(
      Node,
      U32.is_eq(op, 116),
      v => Wallet.tx(q, from, Node.tx(n, q, None{})),
      v => Wallet.said(n, from, "")
    )
  )

def Node.hear.kind(+n: Node, +kind: Char, +from: net.Addr, +r: bytes.Bytes) ->
  Node:
  +k = Char.to_u32(kind)
  word.Bool.if(Node, U32.is_eq(k, 119), u =>
    Node.wallet(n, from, r),
  u => word.Bool.if(Node, U32.is_eq(k, 116), u =>
    Node.with(n, from, n => p => Node.hear.waits(n, p, r)),
  u => word.Bool.if(Node, U32.is_eq(k, 112), u =>
    Node.with(n, from, n => p => Node.hear.tip(n, p, r)),
  u => word.Bool.if(Node, U32.is_eq(k, 100), u =>
    Node.with(n, from, n => p => Node.hear.heads(n, p, r)),
  u => word.Bool.if(Node, U32.is_eq(k, 97) || U32.is_eq(k, 66), u =>
    Node.hear.blocks(n, from, r),
  u => word.Bool.if(Node, U32.is_eq(k, 65), u =>
    Node.hear.blocks.part(n, from, r),
  u => word.Bool.if(Node, U32.is_eq(k, 98), u =>
    Pair.fst(Node, chain.Took, Node.block(n, r, Some{from})),
  u => n)))))))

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

def Node.hear.asks(+n: Node, +kind: Char, from: net.Addr, r: bytes.Bytes) ->
  Node:
  +k = Char.to_u32(kind)
  word.Bool.if(
    Node,
    U32.is_eq(k, 103),
    u => Node.serve(n, from, r),
    u => n
  )

def Node.hear.rest(+n: Node, kind: Char, +from: net.Addr, r: bytes.Bytes) ->
  Node:
  Node.hear.peer(n, kind, from, r, net.Net.find(Node.get.net(n), from))

# Takes a message: a hello of anyone, a question ('g') of any stream, the
# others of a known peer alone.
def Node.hear(+n: Node, +kind: Char, +from: net.Addr, +r: bytes.Bytes) -> Node:
  word.Bool.if(
    Node,
    Char.is_eq(kind, 'h'),
    u => Node.greet(n, from, r),
    u => Node.hear.rest(Node.hear.asks(n, kind, from, r), kind, from, r)
  )

# Each second the best block's hash is told, and `who` names no peer (0: SPEC
# 10's tip; this node tells no address).
def Node.tick.tell(+n: Node, +best: U32) -> Node:
  hash = chain.Link.hash(chain.Chain.link(Node.get.chain(n), best))
  tip = bytes.Bytes.push_u64(hash.Bytes.push_hash(bytes.BNil{}, hash), word.U64.zero())
  net = net.Net.tell(Node.get.net(n), Node.get.now(n), None{}, 'p', tip)
  Bool.pick(Node, U32.is_eq(best, chain.NOWHERE()), n, Node.set.net(n, net))

def Peers.speak(peers: List<&2, net.Peer>, +now: word.U64) -> Nat:
  match peers:
    case Nil{}:
      0n
    case p <> peers:
      +rest = Peers.speak(peers, now)
      Bool.pick(Nat, net.Peer.live(p, now), Nat.add(1n, rest), rest)

# What a node does every second: says its best block, says hello to the
# peers given by hand that it does not know or hear, and, while fewer than
# SEEK peers speak, asks one of them for a name, each in its turn: so a
# peer lost is replaced. It tries the blocks held, and builds the block
# again if a Tx joined the pool since, or else gives the miners the new
# time.
def Node.tick(+n: Node) -> Node:
  +n = Node.tick.tell(n, chain.Chain.tip(Node.get.chain(n)))
  +n = Node.held(n)
  +best = chain.Chain.tip(Node.get.chain(n))
  stale = Draft.stale(Node.get.draft(n))
  word.Bool.if(Node, stale, u => Node.fill(n, best), u => Node.job(n))

# Job
# ---

def Job.open(j: Job) -> Bool:
  match j:
    case Job{core, diff, turn}:
      Bool.not(word.U64.is_zero(turn))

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

# The block made here goes whole ('b') to each peer whose last tip is its
# parent (a block's first 32 bytes).
def Net.push.go(
  peers: List<&2, net.Peer>, net: net.Net, +parent: hash.Hash, +block: bytes.Bytes
) -> net.Net:
  match peers:
    case Nil{}:
      net
    case +p <> peers:
      go = net.Peer.known(p) && hash.Hash.same(Peer.tip(p), parent)
      net = net.Net.tell.if(net, net.Peer.addr(p), 'b', block, go)
      Net.push.go(peers, net, parent, block)

def Net.push(+net: net.Net, +block: bytes.Bytes) -> net.Net:
  match net:
    case net.Net{sent, name, secret, peers, seen, owed, paid}:
      Net.push.go(peers, net, chain.Head.at(block, 0n), block)

# A miner found a nonce for the block being built: the block goes whole to
# the peers on its parent (Net.push), then it is taken as any block is, and
# the next is built.
def Node.mined(+n: Node, nonc: word.U64) -> Node:
  +block = Draft.block(Node.get.draft(n))
  head = bytes.Bytes.push_u64(bytes.Bytes.take(40n, block), nonc)
  +block = bytes.Bytes.push(head, bytes.Bytes.drop(48n, block))
  n = Node.set.net(n, Net.push(Node.get.net(n), block))
  Node.job(Pair.fst(Node, chain.Took, Node.block(n, block, None{})))
