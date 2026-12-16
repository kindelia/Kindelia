import Base
import ../../bend/hash.bend as hash
import ../../bend/bytes.bend as bytes
import ../../bend/block.bend as block
import ../../bend/chain.bend as chain
import ../../bend/wire.bend as wire
import ../../bend/word.bend as word
import ../../bend/tx.bend as tx

# The fixture pays repeatedly from one account with a rotated signing key.
def opened(txs: List<&2, tx.Tx>, key: hash.Hash) -> Bool:
  match txs:
    case Nil{}:
      True{}
    case +t <> tail:
      tx.Tx{_, next, _, _, _, _, _, _, _} = t
      ok = tx.Tx.signed.by(tx.Tx.open(tx.Net{word.U64{1000,0}, word.U64.zero()}, t), key)
      ok && opened(tail, next)

def first(txs: List<&2, tx.Tx>) -> Bool:
  match txs:
    case +t <> tail:
      tx.Tx{from, _, _, _, _, _, _, _, _} = t
      opened(t <> tail, from)
    case Nil{}:
      False{}

def stamp(ok: Bool) -> IO(word.U64):
  match ok:
    case True{}:
      bytes.Time.ms(word.U64.zero())
    case False{}:
      bytes.die(word.U64, "unexpected signing key")

def measure(b: Maybe<&2, block.Block>) -> IO(Unit):
  match b:
    case Some{b}:
      +txs = chain.Block.txns(b)
      do IO<Unit>:
        a : word.U64 <- bytes.Time.ms(word.U64.zero())
        m : word.U64 <- stamp(first(txs))
        IO.print(String.concat(["opening_ms ", word.U64.show(word.U64.sub(m, a))]))
    case None{}:
      bytes.die(Unit, "invalid fixture block")

def record(p: bytes.Bytes & bytes.Reader, rest: bytes.Bytes -> bytes.Bytes -> IO(Unit)) -> IO(Unit):
  match p:
    case (data, bytes.Left{more}):
      rest(data)(more)
    case _:
      bytes.die(Unit, "truncated record")

def find(i: Nat, +all: bytes.Bytes) -> IO(Unit):
  match i:
    case 0n:
      record(wire.Record.read(bytes.Reader.u64(bytes.Left{all})), data => more => measure(wire.Block.read(data)))
    case 1n+i:
      record(wire.Record.read(bytes.Reader.u64(bytes.Left{all})), data => more => find(i, more))

def run(data: Maybe<&2, bytes.Bytes>) -> IO(Unit):
  match data:
    case Some{all}:
      find(37n, all)
    case None{}:
      bytes.die(Unit, "cannot load blocks")

def main() -> IO(Unit):
  do IO<Unit>:
    data : Maybe<&2, bytes.Bytes> <- bytes.Bytes.load("blocks")
    run(data)
