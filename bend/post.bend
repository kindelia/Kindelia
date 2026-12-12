import Base
import ./bytes.bend as bytes
import ./hash.bend as hash
import ./word.bend as word
import ./state.bend as state
import ./vm.bend as vm

def Book.empty() -> hash.Hash:
  state.Commit.hash(66, 0, bytes.BNil{})

def Book.step(h: hash.Hash, from: word.U64, text: bytes.Bytes) -> hash.Hash:
  data = bytes.Bytes.push_u64(hash.Bytes.push_hash(bytes.BNil{}, h), from)
  state.Commit.hash(66, 1, hash.Bytes.push_hash(data, hash.Hash.of(text)))

def Book.fresh(fs: List<&2, vm.Fresh>, h: hash.Hash) -> hash.Hash:
  match fs:
    case Nil{}:
      h
    case vm.Fresh{at, from, len, src} <> fs:
      Book.fresh(fs, Book.step(h, from, bytes.Bytes.print(bytes.BNil{}, src)))

def Book.prefix(fs: List<&2, vm.Fresh>, end: Nat) -> Nat:
  match fs:
    case vm.Fresh{at, from, len, src} <> fs:
      at
    case Nil{}:
      end

def State.join(h: hash.Hash, book: hash.Hash) -> hash.Hash:
  data = hash.Bytes.push_hash(bytes.BNil{}, h)
  state.Commit.hash(71, 1, hash.Bytes.push_hash(data, book))

def State.commit(root: state.Tree, +book: vm.Vm) -> state.Digest():
  +fs = Pair.fst(List<&2, vm.Fresh>, vm.Vm, vm.Vm.fresh(book))
  word.Bool.if(state.Digest(), Nat.is_eq(Book.prefix(fs, vm.Vm.text(book)), 0n),
    u => do Result<&2, &2, state.Missing, hash.Hash>:
      h : hash.Hash <- state.Tree.commit(root)
      return State.join(h, Book.fresh(fs, Book.empty())),
    u => Fail{state.BookDisk{}})
