import Base
import ./bytes.bend as bytes
import ./hash.bend as hash
import ./word.bend as word
import ./state.bend as state
import ./vm.bend as vm

# Files are newest first. The oldest is the fixed genesis file.
def Book.files(files: List<&2, vm.Kept>) -> hash.Hash:
  match files:
    case vm.Kept{text, start, made} <> +tail <> +rest:
      prev = Book.files(tail <> rest)
      data = hash.Bytes.push_hash(bytes.BNil{}, prev)
      data = bytes.Bytes.push_u64(data, word.U64.from_u32(start))
      text = hash.Hash.of(bytes.Bytes.print(bytes.BNil{}, text))
      state.Commit.hash(66, 1, hash.Bytes.push_hash(data, text))
    case _:
      state.Commit.hash(66, 0, bytes.BNil{})

def Book.commit(book: vm.Vm) -> hash.Hash:
  match book:
    case vm.Vm{_, files, _, _}:
      Book.files(files)

def State.commit(root: state.Tree, book: vm.Vm) -> hash.Hash:
  data = hash.Bytes.push_hash(bytes.BNil{}, state.Tree.commit(root))
  state.Commit.hash(71, 1, hash.Bytes.push_hash(data, Book.commit(book)))

def State.matches(claim: hash.Hash, root: state.Tree, book: vm.Vm) -> Bool:
  hash.Hash.same(claim, State.commit(root, book))
