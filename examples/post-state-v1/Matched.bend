import Base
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

# Timing wraps the normal live admission. Framing, output and the
# independent post-state trace are outside the timed interval.
def Bench.end(+a: word.U64, r: chain.Chain & chain.Took, rest: chain.Chain -> IO(Unit)) -> IO(Unit):
  match r:
    case (+c, chain.Took{}):
      do IO<Unit>:
        +c : chain.Chain <- word.Bool.if(IO(chain.Chain), chain.Chain.stands(c),
          u => IO.pure(chain.Chain, c),
          u => kindelia.Node.run.lead(1n+U32.to_nat(chain.Chain.size(c)), "./blocks", Home(), c))
        +seen : word.U64 = chain.Chain.end(c)
        b : word.U64 <- bytes.Time.ms(seen)
        IO.print(String.concat(["ms ", word.U64.show(word.U64.sub(word.U64.sub(b, seen), a))]))
        trace("add", c)
        rest(c)
    case _:
      bytes.die(Unit, "fixture block was not taken")

def Bench.add(+c: chain.Chain, data: bytes.Bytes, rest: chain.Chain -> IO(Unit)) -> IO(Unit):
  do IO<Unit>:
    a : word.U64 <- bytes.Time.ms(word.U64.zero())
    Bench.end(a, chain.Chain.add(Home(), c, data, True{}, Now()), rest)

def Live.block(+c: chain.Chain, record: bytes.Bytes & bytes.Reader,
               rest: chain.Chain -> bytes.Bytes -> IO(Unit)) -> IO(Unit):
  match record:
    case (+data, bytes.Left{more}):
      Bench.add(c, data, c => rest(c)(more))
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
