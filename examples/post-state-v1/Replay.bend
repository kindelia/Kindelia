import Base
import ../Settle.bend as settle
import ../../bend/state_io.bend as state_io
import ../../bend/kindelia.bend as kindelia
import ../../bend/bytes.bend as bytes
import ../../bend/block.bend as block
import ../../bend/net.bend as net
import ../../bend/exec.bend as exec
import ../../bend/node.bend as node
import ../../bend/wire.bend as wire
import ../../bend/chain.bend as chain
import ../../bend/hash.bend as hash
import ../../bend/word.bend as word
import ../../bend/tx.bend as tx
import ../../bend/vm.bend as vm
import ../../bend/state.bend as state
import ../../bend/post.bend as post

def Home() -> tx.Net:
  tx.Net{word.U64{1000, 0}, word.U64.zero()}

def Now() -> word.U64:
  word.U64{2000, 0}

def trace(phase: String, +c: chain.Chain) -> IO(Unit):
  +last = chain.Chain.link(c, (chain.Chain.size(c) - 1 : U32))
  best = chain.Chain.link(c, chain.Chain.tip(c))
  do IO<Unit>:
    digest : hash.Hash <- state_io.Disk.root(".", chain.Chain.state(c), chain.Chain.book(c))
    book : hash.Hash <- state_io.Disk.book(".", chain.Chain.book(c))
    IO.print(String.concat([
      "trace ", phase, " ", word.U64.show(chain.Chain.end(c)), " ",
      U32.show(Bool.to_u32(chain.Link.bad(last))), " ",
      hash.Hash.text(chain.Link.hash(last)), " ", hash.Hash.text(chain.Link.hash(best)), " ",
      hash.Hash.text(digest), " ",
      hash.Hash.text(book)
    ]))

def Bytes.equal(x: bytes.Bytes, y: bytes.Bytes) -> Bool:
  match x y:
    case bytes.BNil{} bytes.BNil{}:
      True{}
    case bytes.BCon{a, x} bytes.BCon{b, y}:
      U32.is_eq(word.Byte.to_u32(a), word.Byte.to_u32(b)) && Bytes.equal(x, y)
    case _ _:
      False{}

def Miner.pool(ts: List<&2, tx.Tx>, n: node.Node) -> node.Node:
  match ts:
    case Nil{}:
      n
    case t <> ts:
      r = node.Node.tx(n, tx.Tx.push(bytes.BNil{}, t), None{})
      Miner.pool(ts, Pair.fst(node.Node, Bool, r))

# The C fixture flips bit zero of the claim in its two invalid records.
def Claim.flip(tail: bytes.Bytes) -> bytes.Bytes:
  match tail:
    case bytes.BCon{h, t}:
      b = word.Byte.from_u32((word.Byte.to_u32(h) .^. 1 : U32))
      bytes.BCon{b, t}
    case bytes.BNil{}:
      bytes.BNil{}

# A cut may have left part of the draft on disk. Retry the same fixture
# operation from its initial node after supplying the requested cell.
def Miner.deferred(acts: List<&2, node.Act>) -> Bool:
  match acts:
    case node.DraftPost{} <> rest:
      True{}
    case a <> rest:
      Miner.deferred(rest)
    case Nil{}:
      False{}

def Miner.pending(todo: node.Todo) -> Bool:
  match todo:
    case node.Todo{acts, dead}:
      Miner.deferred(acts)

def Miner.job(+n: node.Node) -> IO(node.Node):
  word.Bool.if(IO(node.Node), Miner.pending(node.Node.get.todo(n)),
    u => kindelia.Disk.draft(".", n, node.Node.get.mine(n), node.Draft.stale(node.Node.get.draft(n))),
    u => IO.pure(node.Node, n))

def Miner.fill(turns: Nat, +ts: List<&2, tx.Tx>, +n: node.Node) -> IO(node.Node):
  match turns:
    case 0n:
      bytes.die(node.Node, "fixture did not finish building its job")
    case 1n+k:
      +m = node.Node.fill.end(Miner.pool(ts, n))
      kindelia.Disk.step.seen(node.Node, ".", n, node.Node.get.wait(m), m, x => Miner.fill(k, ts, x))

# A side-branch job must use its own parent, even when it is not the best.
def Miner.path(places: List<&2, U32>, c: chain.Chain) -> IO(chain.Chain):
  match places:
    case Nil{}:
      IO.pure(chain.Chain, c)
    case +place <> rest:
      do IO<chain.Chain>:
        +c : chain.Chain <- kindelia.Node.run.step("./blocks", Home(), (c, [place]))
        word.Bool.if(IO(chain.Chain), U32.is_eq(chain.Chain.at(c), place),
          u => Miner.path(rest, c), u => bytes.die(chain.Chain, "fixture parent did not apply"))

def Miner.parent(plan: chain.Chain & List<&2, U32>) -> IO(chain.Chain):
  match plan:
    case (c, places):
      Miner.path(places, c)

# Rebuild the same job at the fixture timestamp, including on a side branch.
def Miner.check(+c: chain.Chain, +data: bytes.Bytes, b: Maybe<&2, block.Block>, bad: Bool) -> IO(Bool):
  match b:
    case None{}:
      IO.pure(Bool, False{})
    case Some{block.Block{prev, time, nonc, mine, claim, ts}}:
      +parent = chain.Chain.find(c, prev)
      path = chain.Chain.path(U32.to_nat(chain.Chain.size(c)), c, parent, Nil{})
      plan = chain.Chain.plan.go(chain.Chain.best(c, parent), path)
      do IO<Bool>:
        c : chain.Chain <- Miner.parent(plan)
        n : node.Node = node.Node.init(Home(), c, net.Net.init(hash.Hash.zero(), 0), Some{mine})
        n : node.Node = node.Node.set.now(n, word.U64.mul(time, word.U64{1000, 0}))
        n : node.Node <- Miner.fill(kindelia.Disk.TRIES(), ts, n)
        +n : node.Node <- Miner.job(n)
        +built : bytes.Bytes = node.Draft.block(node.Node.get.draft(n))
        core : hash.Hash = node.Job.core(node.Node.get.job(n))
        hashed : hash.Hash = block.Head.core(wire.Block.head(built))
        prefix : bytes.Bytes = bytes.Bytes.push_u64(bytes.Bytes.take(40n, built), nonc)
        sealed : bytes.Bytes = bytes.Bytes.push(prefix, bytes.Bytes.drop(48n, built))
        expected : bytes.Bytes = word.Bool.if(bytes.Bytes, bad,
          u => bytes.Bytes.push(bytes.Bytes.take(80n, data), Claim.flip(bytes.Bytes.drop(80n, data))),
          u => data)
        return hash.Hash.same(core, hashed) && Bytes.equal(expected, sealed)

# Live admission opens each signature. The block file stores a size and the block.
def Live.next(+c: chain.Chain, rest: chain.Chain -> IO(Unit)) -> IO(Unit):
  do IO<Unit>:
    trace("add", c)
    rest(c)

def Live.add(parent: chain.Chain, +data: bytes.Bytes, r: chain.Chain & chain.Took, rest: chain.Chain -> IO(Unit)) -> IO(Unit):
  match r:
    case (+c, chain.Took{}):
      do IO<Unit>:
        +settled : chain.Chain <- settle.Settle.run(c, Home())
        last : chain.Link = chain.Chain.link(settled, (chain.Chain.size(settled) - 1 : U32))
        ok : Bool <- Miner.check(parent, data, wire.Block.read(data), chain.Link.bad(last))
        word.Bool.if(IO(Unit), ok,
          u => Live.next(settled, rest),
          u => bytes.die(Unit, "mining job differs from fixture"))

    case _:
      bytes.die(Unit, "fixture block was not taken")

def Live.block(+c: chain.Chain, record: bytes.Bytes & bytes.Reader,
               rest: chain.Chain -> bytes.Bytes -> IO(Unit)) -> IO(Unit):
  match record:
    case (+data, bytes.Left{more}):
      Live.add(c, data, chain.Chain.add(Home(), c, data, True{}, Now()), c => rest(c)(more))
    case _:
      bytes.die(Unit, "truncated record")

def Live.run(turns: Nat, c: chain.Chain, all: bytes.Bytes) -> IO(Unit):
  match turns all:
    case _ bytes.BNil{}:
      IO.pure(Unit, Unit{})
    case 1n+left all:
      record = wire.Record.read(bytes.Reader.u64(bytes.Left{all}))
      Live.block(c, record, c => tail => Live.run(left, c, tail))
    case _ _:
      bytes.die(Unit, "too many fixture blocks")

def Replay.run(data: Maybe<&2, bytes.Bytes>) -> IO(Unit):
  match data:
    case Some{all}:
      Live.run(96n, chain.Chain.init(vm.Vm.init()), all)
    case None{}:
      bytes.die(Unit, "cannot read fixture blocks")

def Replay.start(restart: Bool) -> IO(Unit):
  match restart:
    case True{}:
      do IO<Unit>:
        c : chain.Chain <- kindelia.Node.run.chain(Home(), "./blocks", Now())
        c : chain.Chain <- settle.Settle.run(c, Home())
        trace("restart", c)
    case False{}:
      do IO<Unit>:
        data : Maybe<&2, bytes.Bytes> <- bytes.Bytes.load("./blocks")
        Replay.run(data)

def Args.restart(argv: List<List<&2, U32>>) -> Bool:
  match argv:
    case prog <> arg <> Nil{}:
      String.eq(exec.Bytes.text(bytes.Bytes.from_list(arg)), "restart")
    case _:
      False{}

def main() -> IO(Unit):
  do IO<Unit>:
    argv : List<List<&2, U32>> <- IO.args_bytes()
    Replay.start(Args.restart(argv))
