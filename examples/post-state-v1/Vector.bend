import Base
import ../../bend/hash.bend as hash
import ../../bend/word.bend as word
import ../../bend/state.bend as state

def held(g: state.Grown) -> hash.Hash:
  match g:
    case state.Grown{tree, end}:
      state.Tree.commit(tree)

def main() -> IO(Unit):
  +addr : hash.Hash = hash.Hash{word.U64{1, 0}, word.U64.zero(), word.U64.zero(), word.U64.zero()}
  entry : state.Entry = state.User{addr, word.U64{21, 0}}
  +leaf : state.Tree = state.Leaf{state.New{}, addr, entry}
  new = state.Tree.commit(leaf)
  old = held(state.Tree.kept(leaf, 0n))
  do IO<Unit>:
    IO.print(hash.Hash.text(new))
    IO.print(hash.Hash.text(old))
