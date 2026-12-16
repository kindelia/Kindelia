import Base
import ../../bend/bytes.bend as bytes
import ../../bend/hash.bend as hash
import ../../bend/state.bend as state

# Synthetic fixtures built entirely in memory must produce a digest immediately.
def expect(d: state.Digest()) -> IO(hash.Hash):
  match d:
    case Done{h}:
      IO.pure(hash.Hash, h)
    case Fail{m}:
      bytes.die(hash.Hash, "fixture expected a resident tree")
