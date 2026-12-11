import Base
import ../../bend/kindelia.bend as kindelia
import ../../bend/wire.bend as wire
import ../../bend/bytes.bend as bytes
import ../../bend/chain.bend as chain
import ../../bend/hash.bend as hash
import ../../bend/state.bend as state
import ../../bend/tx.bend as tx
import ../../bend/vm.bend as vm
import ../../bend/word.bend as word

def Client.entry(e: Maybe<&2, state.Entry>) -> IO(Unit):
  match e:
    case Some{state.User{key, coin}}:
      IO.print(String.concat([word.U64.show(coin), " ", hash.Hash.text(key)]))
    case None{}:
      IO.print("absent")
    case _:
      bytes.die(Unit, "expected an account")

def Client.end(+c: chain.Chain, addr: hash.Hash) -> IO(Unit):
  best = chain.Chain.link(c, chain.Chain.tip(c))
  e = state.State.get(chain.Chain.state(c), addr)
  do IO<Unit>:
    genesis : bytes.Bytes <- chain.Chain.bytes("raw-blocks", c, chain.Chain.line(c, 0))
    IO.print(hash.Hash.text(hash.Hash.of(genesis)))
    IO.print(hash.Hash.text(chain.Link.hash(best)))
    Client.entry(e)

def Client.next(r: chain.Chain & chain.Took,
                rest: chain.Chain -> IO(Unit)) -> IO(Unit):
  match r:
    case (+c, chain.Took{}):
      net = {tx.Net{word.U64{1000, 0}, word.U64.zero()} : tx.Net}
      do IO<Unit>:
        settled : chain.Chain <- word.Bool.if(IO(chain.Chain), chain.Chain.stands(c),
          u => IO.pure(chain.Chain, c),
          u => kindelia.Node.run.lead(1n+U32.to_nat(chain.Chain.size(c)), "raw-blocks", net, c))
        rest(settled)
    case _:
      bytes.die(Unit, "did not take the fixture block")

def Client.record(c: chain.Chain, p: bytes.Bytes & bytes.Reader,
                  rest: chain.Chain -> bytes.Bytes -> IO(Unit)) -> IO(Unit):
  match p:
    case (data, bytes.Left{tail}):
      net = {tx.Net{word.U64{1000, 0}, word.U64.zero()} : tx.Net}
      r = chain.Chain.add(net, c, data, True{}, word.U64{2000, 0})
      Client.next(r, c => rest(c)(tail))
    case _:
      bytes.die(Unit, "truncated fixture block")

# Replay only raw block bytes. No peer-supplied signature opening or disk keys.
def Client.run(turns: Nat, c: chain.Chain, +addr: hash.Hash, all: bytes.Bytes) -> IO(Unit):
  match turns all:
    case _ bytes.BNil{}:
      Client.end(c, addr)
    case 1n+left all:
      p = wire.Record.read(bytes.Reader.u64(bytes.Left{all}))
      Client.record(c, p, c => tail => Client.run(left, c, addr, tail))
    case _ _:
      bytes.die(Unit, "too many fixture records")

def Client.read(a: Maybe<&2, bytes.Bytes>, raw: Maybe<&2, bytes.Bytes>) -> IO(Unit):
  match a raw:
    case Some{addr} Some{all}:
      Client.run(10n, chain.Chain.init(vm.Vm.init()), chain.Head.at(addr, 0n), all)
    case _ _:
      bytes.die(Unit, "missing fixture input")

def main() -> IO(Unit):
  do IO<Unit>:
    a : Maybe<&2, bytes.Bytes> <- bytes.Bytes.load("address")
    raw : Maybe<&2, bytes.Bytes> <- bytes.Bytes.load("raw-blocks")
    Client.read(a, raw)
