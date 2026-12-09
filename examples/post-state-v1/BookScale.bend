import Base
import ../../bend/bytes.bend as bytes
import ../../bend/hash.bend as hash
import ../../bend/post.bend as post
import ../../bend/state.bend as state
import ../../bend/vm.bend as vm
import ../../bend/word.bend as word

# Synthetic retained file records, not deployed contracts: only the
# post-state commitment reads them. The admission fixture remains separate.
def grow(n: Nat, +i: U32, files: List<&2, vm.Kept>) -> List<&2, vm.Kept>:
  match n:
    case 0n:
      files
    case 1n+n:
      grow(n, (i + 1 : U32), vm.Kept{"entry : U64 = 23;\n", i, False{}} <> files)

def sample.book(n: Nat, base: vm.Vm) -> vm.Vm:
  match base:
    case vm.Vm{book, files, at, code}:
      vm.Vm{book, grow(n, 3, files), at, code}

def sample(+n: Nat) -> IO(Unit):
  do IO<Unit>:
    +book : vm.Vm = sample.book(n, vm.Vm.init())
    a : word.U64 <- bytes.Time.ms(word.U64.zero())
    +digest : hash.Hash = post.State.commit(state.Void{}, book)
    +dependency : word.U64 = hash.Hash.numb(digest, 0n)
    b : word.U64 <- bytes.Time.ms(dependency)
    IO.print(Nat.show(n))
    IO.print(word.U64.show(word.U64.sub(word.U64.sub(b, dependency), a)))
    IO.print(hash.Hash.text(digest))

def main() -> IO(Unit):
  do IO<Unit>:
    sample(0n)
    sample(25n)
    sample(100n)
