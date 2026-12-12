import Base
import ./bytes.bend as bytes
import ./hash.bend as hash
import ./word.bend as word
import ./state.bend as state
import ./nanobend.bend as nanobend
import ./disk.bend as disk
import ./vm.bend as vm
import ./exec.bend as exec
import ./post.bend as post
import ./chain.bend as chain
import ./block.bend as block
import ./wire.bend as wire
import ./profile.bend as profile

def Disk.read.map(+dir: String, +at: Nat) -> IO(exec.Read):
  do IO<exec.Read>:
    head : bytes.Bytes <- disk.Disk.read(dir, at, 1n)
    n : Nat = Pair.fst(Nat, bytes.Reader, disk.Disk.map.size()(bytes.Left{head}))
    all : bytes.Bytes <- disk.Disk.read(dir, at, n)
    t : state.Tree = Pair.fst(state.Tree, bytes.Reader, disk.Disk.map(at)(bytes.Left{all}))
    return exec.ReadMap{t}

def Disk.read.val(+dir: String, +at: Nat, +t: U32, +book: nanobend.Book) ->
  IO(exec.Read):
  do IO<exec.Read>:
    cell : bytes.Bytes <- disk.Disk.read(dir, at, 1n)
    v : nanobend.Val = Pair.fst(nanobend.Val, bytes.Reader, disk.Disk.value(book, at, t)(bytes.Left{cell}))
    return exec.ReadVal{v}

# Expand only the temporary input to the logical hash. The bound counts disk
# edges along one path, so shared subtrees do not consume a global read quota.
def Disk.val_read(r: exec.Read) -> IO(nanobend.Val):
  match r:
    case exec.ReadVal{v}:
      IO.pure(nanobend.Val, v)
    case _:
      bytes.die(nanobend.Val, "expected a value cell")

def Disk.tree_read(r: exec.Read) -> IO(state.Tree):
  match r:
    case exec.ReadMap{v}:
      IO.pure(state.Tree, v)
    case _:
      bytes.die(state.Tree, "expected a map cell")

def Disk.value(depth: Nat, v: nanobend.Val, +dir: String, +book: nanobend.Book) -> IO(nanobend.Val):
  match depth v:
    case 1n+k nanobend.VFar{at, t}:
      do IO<nanobend.Val>:
        r : exec.Read <- Disk.read.val(dir, at, t, book)
        v : nanobend.Val <- Disk.val_read(r)
        Disk.value(k, v, dir, book)
    case 0n nanobend.VFar{at, t}:
      bytes.die(nanobend.Val, "post-state value exceeds its file depth")
    case +k nanobend.VTup{loc, x, y}:
      do IO<nanobend.Val>:
        x : nanobend.Val <- Disk.value(k, x, dir, book)
        y : nanobend.Val <- Disk.value(k, y, dir, book)
        return nanobend.VTup{loc, x, y}
    case k nanobend.VInj{loc, tag, x}:
      do IO<nanobend.Val>:
        x : nanobend.Val <- Disk.value(k, x, dir, book)
        return nanobend.VInj{loc, tag, x}
    case k nanobend.VRow{n, bits, x}:
      do IO<nanobend.Val>:
        x : nanobend.Val <- Disk.value(k, x, dir, book)
        return nanobend.VRow{n, bits, x}
    case _ x:
      IO.pure(nanobend.Val, x)

# Resolve a persisted global main and its dependencies in a temporary VM.
def Disk.main.go(k: Nat, +dir: String, +book: vm.Vm, +main: word.U64, r: Result<&2, &2, exec.Stop, exec.Reached>) -> IO(nanobend.Book):
  match k r:
    case _ Done{exec.Reached{v, left}}:
      IO.pure(nanobend.Book, vm.Vm.book(v))
    case 1n+k Fail{exec.Unread{+n, v}}:
      do IO<nanobend.Book>:
        f : vm.Read <- disk.Disk.read.file(dir, n)
        +next : vm.Vm = vm.Vm.read.put(book, f)
        Disk.main.go(k, dir, next, main, exec.Reach.all(next, disk.Disk.nat(block.BLOCK_WORK()), [main]))
    case _ _:
      bytes.die(nanobend.Book, "cannot open committed contract type")

def Disk.main(k: Nat, +dir: String, +book: vm.Vm, +main: word.U64) -> IO(nanobend.Book):
  Disk.main.go(k, dir, book, main, exec.Reach.all(book, disk.Disk.nat(block.BLOCK_WORK()), [main]))

def Disk.tree(depth: Nat, root: state.Tree, +dir: String, +book: vm.Vm) -> IO(state.Tree):
  match depth root:
    case 1n+k state.Far{at}:
      do IO<state.Tree>:
        r : exec.Read <- Disk.read.map(dir, at)
        root : state.Tree <- Disk.tree_read(r)
        Disk.tree(k, root, dir, book)
    case 0n state.Far{at}:
      bytes.die(state.Tree, "post-state map exceeds its file depth")
    case +k state.Node{age, bit, x, y}:
      do IO<state.Tree>:
        x : state.Tree <- Disk.tree(k, x, dir, book)
        y : state.Tree <- Disk.tree(k, y, dir, book)
        return state.Node{age, bit, x, y}
    case k state.Leaf{age, addr, state.Cont{coin, main, v}}:
      do IO<state.Tree>:
        v : nanobend.Val <- Disk.value(k, v, dir, vm.Vm.book(book))
        return state.Leaf{age, addr, state.Cont{coin, main, v}}
    case k state.Leaf{age, addr, state.Cold{coin, +main, w}}:
      do IO<state.Tree>:
        +b : nanobend.Book <- Disk.main(Nat.add(1n, disk.Disk.nat(vm.Vm.kept(book))), dir, book, main)
        +t : U32 = Maybe.default(&2, U32, vm.Def.main(b, nanobend.Book.def(b, nanobend.Book.find(b, main))), 0)
        v : nanobend.Val <- Disk.value(k, disk.Disk.part(b, t, w), dir, b)
        return state.Leaf{age, addr, state.Cont{coin, main, v}}
    case _ x:
      IO.pure(state.Tree, x)

def Disk.done(d: state.Digest()) -> IO(hash.Hash):
  match d:
    case Done{h}:
      IO.pure(hash.Hash, h)
    case Fail{m}:
      bytes.die(hash.Hash, "post-state still needs a cell")

def Disk.digest(dir: String, root: state.Tree, +book: vm.Vm, d: state.Digest()) -> IO(hash.Hash):
  match d:
    case Done{h}:
      IO.pure(hash.Hash, h)
    case Fail{m}:
      do IO<hash.Hash>:
        tree : state.Tree <- Disk.tree(vm.Vm.fill(book), root, dir, book)
        Disk.done(state.Tree.commit(tree))

def Disk.root(dir: String, +root: state.Tree, book: vm.Vm) -> IO(hash.Hash):
  Disk.digest(dir, root, book, state.Tree.commit(root))

# The two ends are those of this ancestor, even if newer bytes still exist.
def Disk.next(k: Nat, +dir: String, +at: Nat, +entry: Nat) -> IO(Nat):
  match k:
    case 0n:
      IO.pure(Nat, entry)
    case 1n+k:
      do IO<Nat>:
        e : bytes.Bytes <- disk.Disk.bytes.read(dir, "index", Nat.mul(8n, entry), 8n)
        w : word.U64 = Pair.fst(word.U64, bytes.Reader, bytes.Reader.u64(bytes.Left{e}))
        same : Bool = Nat.is_eq(disk.Disk.nat(word.U64.shrn(w, 16n)), at)
        word.Bool.if(IO(Nat), same, u => Disk.next(k, dir, at, 1n+entry), u => IO.pure(Nat, entry))

def Disk.prefix(k: Nat, more: Bool, +dir: String, +at: Nat, +end: Nat, +entry: Nat, +entries: Nat, h: hash.Hash) -> IO(hash.Hash):
  match k more:
    case _ False{}:
      IO.pure(hash.Hash, h)
    case 0n True{}:
      bytes.die(hash.Hash, "invalid Book prefix")
    case 1n+k True{}:
      do IO<hash.Hash>:
        b : bytes.Bytes <- disk.Disk.bytes.read(dir, "book", at, 8n)
        +size : Nat = disk.Disk.nat(Pair.fst(word.U64, bytes.Reader, bytes.Reader.u64(bytes.Left{b})))
        t : bytes.Bytes <- disk.Disk.bytes.read(dir, "book", Nat.add(8n, at), size)
        next : Nat <- Disk.next(Nat.sub(entries, entry), dir, at, entry)
        +after : Nat = Nat.add(at, Nat.add(9n, size))
        from : word.U64 = word.U64.add(vm.BASE(), word.U64.from_nat(entry))
        Disk.prefix(k, Nat.is_lt(after, end), dir, after, end, next, entries, post.Book.step(h, from, t))

def Disk.entries(fs: List<&2, vm.Fresh>, kept: word.U64) -> Nat:
  match fs:
    case vm.Fresh{at, from, len, text} <> rest:
      disk.Disk.nat(word.U64.sub(from, vm.BASE()))
    case Nil{}:
      disk.Disk.nat(kept)

def Disk.book(+dir: String, +book: vm.Vm) -> IO(hash.Hash):
  +fs = Pair.fst(List<&2, vm.Fresh>, vm.Vm, vm.Vm.fresh(book))
  do IO<hash.Hash>:
    +end : Nat = post.Book.prefix(fs, vm.Vm.text(book))
    entries : Nat = Disk.entries(fs, vm.Vm.kept(book))
    p : hash.Hash <- Disk.prefix(Nat.add(1n, Nat.div(end, 9n)), Nat.is_lt(0n, end), dir, 0n, end, 0n, entries, post.Book.empty())
    return post.Book.fresh(fs, p)

def Disk.post(+dir: String, root: state.Tree, +book: vm.Vm) -> IO(hash.Hash):
  do IO<hash.Hash>:
    h : hash.Hash <- Disk.root(dir, root, book)
    b : hash.Hash <- Disk.book(dir, book)
    return post.State.join(h, b)

# Called only after Run has finished the transactions and the reward walk.
# The digest uses a transient view. Install the original After only on a match.
def Disk.install(dir: String, +c: chain.Chain, +place: U32, +b: block.Block, h: word.U64, d: chain.After) -> IO(chain.Chain & Bool):
  match d:
    case chain.After{+book, +root, +fees, spent, whys}:
      d = {chain.After{book, root, fees, spent, whys} : chain.After}
      root = chain.Miner.credit(root, chain.Block.mine(b), h, fees)
      l = chain.Chain.apply.link(c, place)
      do IO<chain.Chain & Bool>:
        digest : hash.Hash <- Disk.post(dir, root, book)
        status : chain.Applied = chain.Post.compare(wire.Block.post(b), Done{digest})
        r : chain.Chain & chain.Applied = chain.Chain.install(status, c, place, l, b, d, vm.Vm.fill(chain.Chain.book(c)))
        return chain.Chain.lay.status(place, r)

def Disk.lay.go(dir: String, +c: chain.Chain, +place: U32, +b: block.Block, h: word.U64, d: Maybe<&2, chain.After>, enabled: Bool) -> IO(chain.Chain & Bool):
  match d enabled:
    case Some{d} True{}:
      Disk.install(dir, c, place, b, h, d)
    case d _:
      IO.pure(chain.Chain & Bool, chain.Chain.lay(c, place, b, d))

def Disk.lay(dir: String, c: chain.Chain, place: U32, b: block.Block, h: word.U64, d: Maybe<&2, chain.After>) -> IO(chain.Chain & Bool):
  Disk.lay.go(dir, c, place, b, h, d, profile.POST_STATE_V1())

# A cached head is usable in the opt-in profile only if its logical state
# and Book reproduce the commitment in the indexed block.
def Head.checked(+path: String, +dir: String, +before: chain.Chain, +candidate: chain.Chain, enabled: Bool, present: Bool) -> IO(chain.Chain):
  match enabled present:
    case True{} True{}:
      +at = chain.Chain.at(candidate)
      do IO<chain.Chain>:
        b : block.Block <- chain.Chain.read(path, candidate, at)
        digest : hash.Hash <- Disk.post(dir, chain.Chain.state(candidate), chain.Chain.book(candidate))
        return Bool.pick(chain.Chain, hash.Hash.same(wire.Block.post(b), digest), candidate, before)
    case _ _:
      IO.pure(chain.Chain, candidate)
