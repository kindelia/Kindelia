import Base
import ../../bend/bytes.bend as bytes
import ../../bend/block.bend as block
import ../../bend/chain.bend as chain
import ../../bend/wire.bend as wire
import ../../bend/word.bend as word
import ../../bend/tx.bend as tx

def same(a: List<&2, U32>, b: List<&2, U32>) -> Bool:
  match a b:
    case Nil{} Nil{}:
      True{}
    case x <> xs y <> ys:
      U32.is_eq(x, y) && same(xs, ys)
    case _ _:
      False{}

# Force all opened keys to be compared before reading the end clock.
def stamp(ok: Bool) -> IO(word.U64):
  match ok:
    case True{}:
      bytes.Time.ms(word.U64.zero())
    case False{}:
      bytes.die(word.U64, "stored keys and opened keys differ")

def measure(b: Maybe<&2, block.Block>, +keys: bytes.Bytes) -> IO(Unit):
  match b:
    case Some{b}:
      +txs = chain.Block.txns(b)
      do IO<Unit>:
        a : word.U64 <- bytes.Time.ms(word.U64.zero())
        m : word.U64 <- stamp(same(bytes.Bytes.list(keys),
          bytes.Bytes.list(chain.Txns.keys(txs, tx.Net{word.U64{1000, 0}, word.U64.zero()}, bytes.BNil{}))))
        IO.print(String.concat(["opening_ms ", word.U64.show(word.U64.sub(m, a))]))
    case None{}:
      bytes.die(Unit, "invalid fixture block")

# The matched fixture must contain eight stored 32-byte keys at index 38.
def target.if(ok: Bool, data: bytes.Bytes, more: bytes.Bytes) -> IO(Unit):
  match ok:
    case True{}:
      measure(wire.Block.read(data), bytes.Bytes.take(256n, more))
    case False{}:
      bytes.die(Unit, "expected eight stored keys in the matched fixture")

def target(data: bytes.Bytes, n: Nat, +more: bytes.Bytes) -> IO(Unit):
  target.if(Nat.is_eq(n, 256n) && bytes.Bytes.has(256n, more), data, more)

def record(p: bytes.Bytes & bytes.Reader, rest: bytes.Bytes -> Nat -> bytes.Bytes -> IO(Unit)) -> IO(Unit):
  match p:
    case (+data, bytes.Left{more}):
      rest(data)(word.U64.size(chain.Block.keys(data)))(more)
    case _:
      bytes.die(Unit, "truncated record")

def find(i: Nat, all: bytes.Bytes) -> IO(Unit):
  match i:
    case 0n:
      record(chain.Chain.load.size(bytes.Reader.u64(bytes.Left{all})),
        data => n => more => target(data, n, more))
    case 1n+i:
      record(chain.Chain.load.size(bytes.Reader.u64(bytes.Left{all})),
        data => n => more => find(i, bytes.Bytes.drop(n, more)))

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
