import Base
import ../../bend/hash.bend as hash
import ../../bend/word.bend as word
import ../../bend/state.bend as state

def main() -> IO(Unit):
  +addr : hash.Hash = hash.Hash{word.U64{1, 0}, word.U64.zero(), word.U64.zero(), word.U64.zero()}
  +entry : state.Entry = state.User{addr, word.U64{21, 0}}
  new = state.Tree.commit(state.Leaf{False{}, addr, entry})
  old = state.Tree.commit(state.Leaf{True{}, addr, entry})
  do IO<Unit>:
    IO.print(hash.Hash.text(new))
    IO.print(hash.Hash.text(old))
