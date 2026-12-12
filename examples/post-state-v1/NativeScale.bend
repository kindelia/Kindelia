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
      +i = word.U64.from_nat(1n+n)
      +k = hash.Hash.with(hash.Hash.zero(), i)
      build(n, state.State.set(tree, k, state.User{k, i}))

def marker(h: hash.Hash) -> word.U64:
  match h:
    case hash.Hash{a, b, c, d}:
      word.U64.add(word.U64.add(a, b), word.U64.add(c, d))

def timed(+n: Nat, tree: state.Tree) -> IO(Unit):
  do IO<Unit>:
    a : word.U64 <- bytes.Time.ms(word.U64.zero())
    +root : hash.Hash <- resident.expect(state.Tree.commit(tree))
    +m : word.U64 = marker(root)
    b : word.U64 <- bytes.Time.ms(m)
    IO.print(String.concat(["root ", Nat.show(n), " ", hash.Hash.text(root)]))
    IO.print(String.concat(["ms ", word.U64.show(word.U64.sub(word.U64.sub(b, m), a))]))

def main() -> IO(Unit):
  do IO<Unit>:
    timed(100n, build(100n, state.Void{}))
    timed(1000n, build(1000n, state.Void{}))
    timed(10000n, build(10000n, state.Void{}))
