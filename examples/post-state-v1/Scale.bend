import Base
import ./Resident.bend as resident
import ../../bend/hash.bend as hash
import ../../bend/bytes.bend as bytes
import ../../bend/word.bend as word
import ../../bend/state.bend as state

def build(n: Nat, tree: state.Tree) -> state.Tree:
  match n:
    case 0n:
      tree
    case 1n+n:
      +n = n
      +k = hash.Hash.with(hash.Hash.zero(), word.U64.from_nat(n))
      e : state.Entry = state.User{k, word.U64.from_nat(n)}
      build(n, state.State.set(tree, k, e))

def sample(n: Nat) -> IO(Unit):
  do IO<Unit>:
    tree : state.Tree = build(n, state.Void{})
    +a : word.U64 <- bytes.Time.ms(word.U64.zero())
    digest : hash.Hash <- resident.expect(state.Tree.commit(tree))
    IO.print(hash.Hash.text(digest))
    b : word.U64 <- bytes.Time.ms(word.U64.zero())
    IO.print(word.U64.show(word.U64.sub(b, a)))

def main() -> IO(Unit):
  do IO<Unit>:
    sample(100n)
    sample(1000n)
