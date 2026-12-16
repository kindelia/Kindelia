# Laws
# ====
#
# What must hold of Kindelia: eleven laws, each a type. PROOF.bend proves ten,
# with the lemmas each stands on; a law is proved when `bend PROOF.bend
# --verdict` says ALL PROOFS CHECK of it. The eleventh, reach_held, is proved
# as written, but its condition (Files.whole, which speaks of every Book) holds
# of no chain with a file that loads (found Sat Dec 12 11:46: on a Book whose
# ids map is not well formed, a load drops the other entries): counted not
# proved.
#
# Of the ten, three are proved of less than a node runs (found Sat Dec 12
# 11:54): tx_coin speaks of a state that sets made from nothing (Tree.made:
# every node New), and a state a node has saved is not one (its nodes are
# Old, or Far); made_signed and made_refuses speak of Chain.apply, which the
# node does not call: it runs a block by chain.Run and lays it by Chain.lay,
# and no law here, proved or stated, says those give what Chain.apply gives
# (the run law below is stated for a Tx, not for a block). Counted not
# proved of a node's chain: these three, reach_held and tx_resume.
#
# A law is here because its breach would lose someone's coin, or would
# make two honest nodes disagree: a payment lands only if signed by its
# account (tx_signed); it makes and destroys no coin but its fee, unless
# two addresses share a SHA3 key (tx_coin); it uses no more work than it
# asked (tx_bound); it leaves nothing but its
# fee when its body fails (tx_failed); it leaves no more cells than its size
# pays (chain_pays); a run ends within its work (work_bound), and more work
# changes no answer (work_own); every block a chain applies holds only
# signed payments (made_signed), and a stranger's payment makes its block
# refused (made_refuses); the blocks file changes only where a block is
# taken (node_files); and the files a Tx loaded before it waited for one
# change nothing of it (reach_held, below; for the
# chain's own files, read for a Tx that starts as the C's does: Read.chain).
#
# What no law here says: that SHA3-256 is strong (that no one finds two
# inputs of one hash, or an input of a given hash). On that alone rest that
# only a secret's holder signs, that a Tx or a block is not swapped for
# another of the same name, and that no one makes the path to an account
# deeper than its least room pays.
#
# The state may be partly on disk: a part of the map not in memory is a
# Far (state.bend), and a Tx whose walk meets one waits (exec.Stop: Want,
# Wants) and lands nothing yet. A node runs each block once: chain.Run
# (Run.start, then Run.go with each cell the run waits for: Tx.resume for a
# Tx's, state.Tree.load for the reward's walk; each Tx's result folded by
# Txns.apply.go), and Chain.lay lays what it gave. What carries the ten to
# the disk state is far_done, below, and the run law: a block's run, given
# the cells and files its parent's state holds, gives what Chain.apply gives
# on that state in memory. Of these, PROVED: far_done; engine_far, the
# engine's part of far_done (a run whose argument has a far part, a kept cell
# read in there, ends as it did with it on disk unless it stopped for that
# cell); and engine_resume, the engine's half of the run law (a run stopped for
# a cell and resumed with it, as Fun.resume does, ends as the run with that
# cell read in from its start). STATED, NOT PROVED: tx_resume (the Tx's half:
# Tx.resume ends as Tx.apply on the root with that cell, or on the Book with
# that file, read in; a file of an entry the Tx has not read, as the driver
# reads only what a Tx waits for: Read.fresh; a file of the chain's, for a Tx
# that starts as the C's does: Read.chain: that file and every file the Tx read
# before it are the chain's own, each numbering its own entries, at or past its
# first, which is its own, and naming only entries before it; the Tx's Vm holds
# no file past the genesis's and has reached none), with one gap: a file read (Again,
# PFile: the files loaded before the wait, reach_held). Of a file read, both
# are false without Read.chain: a read file that numbers not the entry it was
# read for is loaded once from the start and twice by the run again on the
# Book of the files loaded before the wait; a reach list that names a file the
# Book lacks makes the run again take that file unpaid. Tested by
# the node's rows (the vectors, the kit's chains: 0 differing from the C). Under
# no law: that the node's driver (kindelia.bend, Node.run.drive) gives
# Run.go the cell that the state's files hold at the number it waits for,
# and that those files hold the state of the block's parent.

import Base
import ./word.bend as word
import ./bytes.bend as bytes
import ./hash.bend as hash
import ./sign.bend as sign
import ./tx.bend as tx
import ./block.bend as block
import ./nanobend.bend as nanobend
import ./vm.bend as vm
import ./state.bend as state
import ./exec.bend as exec
import ./chain.bend as chain
import ./net.bend as net
import ./node.bend as node
import ./http.bend as http

# Bytes
# -----

# A set: an address, and what it is to hold.
type Put is Data:
  Put{addr: hash.Hash, body: state.Entry}

# The state that these sets made of the empty one, the last first. Every
# state of a chain is one: no node makes a tree another way, and a tree
# that no set made can hide an entry.
def Tree.made(sets: List<&2, Put>) -> state.Tree:
  match sets:
    case Nil{}:
      state.Void{}
    case Put{addr, body} <> rest:
      state.State.set(Tree.made(rest), addr, body)

# A Tx whose body failed leaves the stored programs (the Book's files) as they
# were, and of the state only the fee paid and the next key. Else a failed body
# could move coin. What a Tx that failed leaves: the stored programs as they
# were; of the Book in memory, what the Tx itself loaded is let go (and what it
# reached and read: vm.Vm.tx); its file's end past the cells that the keep of
# the state wrote; the state after the fee alone, kept; no work.
def Grown.land(book: vm.Vm, why: String, g: state.Grown) -> exec.Land:
  match g:
    case state.Grown{tree, end}:
      exec.Land{vm.Vm.tx(vm.Vm.fill.put(book, end)), tree, why, 0n}

law tx_failed:
  for +net: tx.Net
  for +book: vm.Vm
  for +root: state.Tree
  for +from: hash.Hash
  for +next: hash.Hash
  for +fees: word.U64
  for +work: word.U64
  for +size: word.U64
  for +salt: word.U64
  for +body: bytes.Bytes
  for +link: word.Vec(hash.Hash, 32n)
  for +name: hash.Hash
  for +high: word.U64
  for +key: hash.Hash
  for +coin: word.U64
  for +left: vm.Vm
  for +after: state.Tree
  for +why: String
  for +rest: Nat
  -s: sign.Sign = sign.Sign{link}
  -t: tx.Tx = tx.Tx{from, next, fees, work, size, salt, body, s, name}
  -Got: Type = Maybe<&2, state.Entry>
  -user: state.Entry = state.User{key, coin}
  -payer: Type = {state.State.get(root, from) == Some{user} : Got}
  -Out: Type = Result<&2, &2, exec.Stop, exec.Land>
  -land: exec.Land = exec.Land{left, after, why, rest}
  -ran: Out = exec.Tx.apply(net, book, root, t, high)
  -lands: Type = {ran == Done{land} : Out}
  -to: state.Entry = state.User{next, word.U64.sub(coin, fees)}
  -paid: state.Grown = state.Tree.kept(state.State.set(root, from, to), vm.Vm.fill(book))
  -fails: Type = {String.is_empty(why) == False{} : Bool}
  (payer -> lands -> fails -> {land == Grown.land(book, why, paid) : exec.Land})

# A Tx that lands was signed by the key of its account, if what its giver
# kept for it is what its signature opens to (opened): the pool keeps
# what its read opened, the chain what it wrote after the block
# (chain_keeps). Of a file that another hand wrote it is taken on trust.
# Else anyone could spend an account's coin.
law tx_signed:
  for +net: tx.Net
  for +book: vm.Vm
  for +root: state.Tree
  for +from: hash.Hash
  for +next: hash.Hash
  for +fees: word.U64
  for +work: word.U64
  for +size: word.U64
  for +salt: word.U64
  for +body: bytes.Bytes
  for +link: word.Vec(hash.Hash, 32n)
  for +name: hash.Hash
  for +high: word.U64
  for +key: hash.Hash
  for +coin: word.U64
  for +left: vm.Vm
  for +after: state.Tree
  for +why: String
  for +rest: Nat
  -s: sign.Sign = sign.Sign{link}
  -t: tx.Tx = tx.Tx{from, next, fees, work, size, salt, body, s, name}
  -Got: Type = Maybe<&2, state.Entry>
  -user: state.Entry = state.User{key, coin}
  -payer: Type = {state.State.get(root, from) == Some{user} : Got}
  -Out: Type = Result<&2, &2, exec.Stop, exec.Land>
  -land: exec.Land = exec.Land{left, after, why, rest}
  -digest: hash.Hash = tx.Tx.digest(net, t)
  -fits: Bool = Nat.is_eq(sign.Hash.sum(digest), sign.SIGN_SUM())
  -ran: Out = exec.Tx.apply(net, book, root, t, high)
  -lands: Type = {ran == Done{land} : Out}
  -Signed: Type = Bool & hash.Hash
  (payer -> lands ->
    {(fits, sign.Sign.open(s, digest)) == (True{}, key) : Signed})

# A Tx leaves no more work than it asked for, valid as it is and whatever
# its body did. Else the work that a block's line spent, what each Tx
# asked for less what it left, would count some Tx below nothing.
law tx_bound:
  for +net: tx.Net
  for +book: vm.Vm
  for +root: state.Tree
  for +from: hash.Hash
  for +next: hash.Hash
  for +fees: word.U64
  for +work: word.U64
  for +size: word.U64
  for +salt: word.U64
  for +body: bytes.Bytes
  for +link: word.Vec(hash.Hash, 32n)
  for +name: hash.Hash
  for +high: word.U64
  for +left: vm.Vm
  for +after: state.Tree
  for +why: String
  for +rest: Nat
  -s: sign.Sign = sign.Sign{link}
  -t: tx.Tx = tx.Tx{from, next, fees, work, size, salt, body, s, name}
  -Out: Type = Result<&2, &2, exec.Stop, exec.Land>
  -land: exec.Land = exec.Land{left, after, why, rest}
  -ran: Out = exec.Tx.apply(net, book, root, t, high)
  -lands: Type = {ran == Done{land} : Out}
  (lands -> Nat.le(rest, word.U64.size(work)))

# The coin of an entry, and of all the entries of a state, modulo 2^64
# (all coin ever made is less: reward_sum).
def Entry.coin(e: state.Entry) -> word.U64:
  match e:
    case state.User{key, coin}:
      coin
    case state.Cont{coin, main, stat}:
      coin
    case state.Cold{coin, main, w}:
      coin
    case state.Busy{}:
      word.U64.zero()

def Tree.coin(tree: state.Tree) -> word.U64:
  match tree:
    case state.Void{}:
      word.U64.zero()
    case state.Leaf{age, addr, body}:
      Entry.coin(body)
    case state.Node{age, bit, zero, one}:
      word.U64.add(Tree.coin(zero), Tree.coin(one))
    case state.Far{at}:
      word.U64.zero()

# Two addresses, not the same, of one key in the map (Hash.key: SHA3-256 of
# the address): a collision of SHA3-256.
def Keys.clash() -> Type:
  Exists(hash.Hash, a => Exists(hash.Hash, b =>
    {hash.Hash.same(a, b) == False{} : Bool} & {state.Hash.key(a) == state.Hash.key(b) : hash.Hash}))

# A Tx makes no coin and destroys none: the state after it holds what the
# state before (one that sets made) held, less the fee (which the block
# gives to its miner), whatever its body did: Send, Inst on an address
# that had coin, a contract's main, or a failure. Else coin could be made
# from nothing. Coin is kept unless two addresses share a SHA3 key: then
# the run shows the two (Keys.clash), as a set at one overwrites the
# other's leaf.
law tx_coin:
  for +net: tx.Net
  for +book: vm.Vm
  for +sets: List<&2, Put>
  for +from: hash.Hash
  for +next: hash.Hash
  for +fees: word.U64
  for +work: word.U64
  for +size: word.U64
  for +salt: word.U64
  for +body: bytes.Bytes
  for +link: word.Vec(hash.Hash, 32n)
  for +name: hash.Hash
  for +high: word.U64
  for +key: hash.Hash
  for +coin: word.U64
  for +left: vm.Vm
  for +after: state.Tree
  for +why: String
  for +rest: Nat
  -root: state.Tree = Tree.made(sets)
  -s: sign.Sign = sign.Sign{link}
  -t: tx.Tx = tx.Tx{from, next, fees, work, size, salt, body, s, name}
  -Got: Type = Maybe<&2, state.Entry>
  -user: state.Entry = state.User{key, coin}
  -payer: Type = {state.State.get(root, from) == Some{user} : Got}
  -Out: Type = Result<&2, &2, exec.Stop, exec.Land>
  -land: exec.Land = exec.Land{left, after, why, rest}
  -ran: Out = exec.Tx.apply(net, book, root, t, high)
  -lands: Type = {ran == Done{land} : Out}
  -to: state.Entry = state.User{next, word.U64.sub(coin, fees)}
  -paid: state.Tree = state.State.set(root, from, to)
  -held: word.U64 = word.U64.add(Tree.coin(after), fees)
  (payer -> lands -> Or(Keys.clash, {held == Tree.coin(root) : word.U64}))

# The state on disk
# -----------------

def Read.tree(r: exec.Read, +b: Nat) -> state.Tree:
  match r:
    case exec.ReadMap{node}:
      node
    case exec.ReadVal{v}:
      state.Void{}
    case exec.ReadFile{f}:
      state.Far{b}

def Read.val(r: exec.Read) -> nanobend.Val:
  match r:
    case exec.ReadVal{v}:
      v
    case exec.ReadMap{node}:
      nanobend.VOne{}
    case exec.ReadFile{f}:
      nanobend.VOne{}

# A cell as the state file holds it: kept, no top part new (a map's cell Old,
# a value's pair or sum under its kept cell, its signs bare; never a number,
# which has no cell), so the keep of a state writes nothing for it and leaves
# it as it is. disk.bend reads no other.
def Tree.top_kept(t: state.Tree) -> Bool:
  match t:
    case state.Node{state.New{}, bit, z, o}:
      False{}
    case state.Leaf{state.New{}, addr, b}:
      False{}
    case _:
      True{}

def Val.top_kept(v: nanobend.Val) -> Bool:
  match v:
    case nanobend.VTup{nanobend.CKept{at}, a, b}:
      True{}
    case nanobend.VTup{c, a, b}:
      False{}
    case nanobend.VInj{nanobend.CKept{at}, x, a}:
      True{}
    case nanobend.VInj{nanobend.CBare{}, x, a}:
      Val.top_kept(a)
    case nanobend.VInj{c, x, a}:
      False{}
    case nanobend.VRow{n, bits, a}:
      False{}
    case nanobend.VNum{x}:
      False{}
    case _:
      True{}

# A kept cell: a pair or a sign under a cell of the state's file, what
# disk.bend reads for a value (Disk.value) at every far part the client
# makes (Disk.part: a pair's or an owning sign's cell).
def Val.cell(c: nanobend.Val) -> Bool:
  match c:
    case nanobend.VTup{nanobend.CKept{k}, a, b}:
      True{}
    case nanobend.VInj{nanobend.CKept{k}, x, a}:
      True{}
    case _:
      False{}

def Read.kept(r: exec.Read) -> Bool:
  match r:
    case exec.ReadMap{t}:
      Tree.top_kept(t)
    case exec.ReadVal{v}:
      Val.cell(v)
    case exec.ReadFile{f}:
      True{}

# v with the read r in its far parts at the cell `at`, as the client reads a
# cell in (exec.bend: Val.fill takes a value's read, Tree.fill a map's): a
# value's read in place of each VFar{at}; a map's read leaves v as it is.
def Read.far(r: exec.Read, +at: Nat, +b: Nat, t: U32) -> nanobend.Val:
  match r:
    case exec.ReadVal{c}:
      Bool.pick(nanobend.Val, Nat.is_eq(at, b), c, nanobend.VFar{b, t})
    case exec.ReadMap{node}:
      nanobend.VFar{b, t}
    case exec.ReadFile{f}:
      nanobend.VFar{b, t}

def Read.load(v: nanobend.Val, +at: Nat, +r: exec.Read) -> nanobend.Val:
  match v:
    case nanobend.VFar{+b, t}:
      Read.far(r, at, b, t)
    case nanobend.VTup{c, a, b}:
      nanobend.VTup{c, Read.load(a, at, r), Read.load(b, at, r)}
    case nanobend.VInj{c, x, a}:
      nanobend.VInj{c, x, Read.load(a, at, r)}
    case nanobend.VRow{n, bits, a}:
      nanobend.VRow{n, bits, Read.load(a, at, r)}
    case v:
      v

# What a run ended as, as a step uses it: the value it gave and its heat; a
# failure's words; or a stop for a far cell.
type RanView is Data:
  RDone{gave: nanobend.Val, heat: nanobend.Heat}
  RFail{why: String}
  RMiss{}

def Ran.view(x: Result<&2, &2, nanobend.Ran, nanobend.Run>) -> RanView:
  match x:
    case Done{nanobend.Run{gave, heat}}:
      RDone{gave, heat}
    case Fail{nanobend.Miss{b, t, s, ks, mg, mf}}:
      RMiss{}
    case Fail{ran}:
      RFail{nanobend.Ran.why(ran)}

# x, the cell `at` read in (c) in what it gave.
def Ran.load(x: Result<&2, &2, nanobend.Ran, nanobend.Run>, +at: Nat, +c: nanobend.Val) -> Result<&2, &2, nanobend.Ran, nanobend.Run>:
  match x:
    case Done{nanobend.Run{gave, heat}}:
      Done{nanobend.Run{exec.Val.load(gave, at, c), heat}}
    case Fail{ran}:
      Fail{ran}

# y, unless x stopped for a far cell (then x).
def Ran.pick(x: Result<&2, &2, nanobend.Ran, nanobend.Run>, y: Result<&2, &2, nanobend.Ran, nanobend.Run>) -> Result<&2, &2, nanobend.Ran, nanobend.Run>:
  match x:
    case Fail{nanobend.Miss{b, t, s, ks, mg, mf}}:
      Fail{nanobend.Miss{b, t, s, ks, mg, mf}}
    case _:
      y

# engine_far (PROVED): the engine's part of far_done. For every cell number
# at, every kept cell c (Val.cell), every f, a and heat h: the run of f on a
# with c read in at `at` ends as the run on a did, the value it gave with c
# in place and the same heat, or a failure in the same words, unless that
# run stopped for a far cell. The cell decides nothing but where a run stops
# for it. (Not for any c: with c = $, a run that erases a far value pays for
# a cell, and one that erases $ does not.)
def Laws.engine_far() -> Type:
  @at: Nat -> @c: nanobend.Val -> @f: nanobend.Fun -> @a: nanobend.Val -> @h: nanobend.Heat ->
  {Val.cell(c) == True{} : Bool} ->
  {Ran.view(Ran.pick(nanobend.Fun.call(f, a, h), nanobend.Fun.call(f, exec.Val.load(a, at, c), h))) == Ran.view(Ran.load(nanobend.Fun.call(f, a, h), at, c)) : RanView}

# engine_resume (PROVED): a run that stopped for the far cell `at`, resumed
# with c, that cell as the file holds it (a kept cell whose parts never name
# `at` itself), ends as the run on its argument with c read in does: the
# value it gave with c in place and the same heat, or a failure in the same
# words, unless it stops again for a far cell. With engine_far: a run read
# in one cell at a time, stopping at each, ends as the run on the state in
# memory. (Fun.resume goes on with the gas and rounds the stop kept.)
def Laws.engine_resume() -> Type:
  -R = Result<&2, &2, nanobend.Ran, nanobend.Run>
  @at: Nat -> @c: nanobend.Val -> @f: nanobend.Fun -> @a: nanobend.Val -> @h: nanobend.Heat ->
  @t: U32 -> @s: nanobend.Step -> @ks: List<&2, nanobend.Wait> -> @mg: Nat -> @mf: Nat ->
  {Val.cell(c) == True{} : Bool} ->
  {exec.Val.load(c, at, c) == c : nanobend.Val} ->
  {nanobend.Fun.call(f, a, h) == Fail{nanobend.Miss{at, t, s, ks, mg, mf}} : R} ->
  {Ran.view(Ran.pick(nanobend.Fun.resume(nanobend.Miss{at, t, s, ks, mg, mf}, c), nanobend.Fun.call(f, exec.Val.load(a, at, c), h)))
    == Ran.view(Ran.load(nanobend.Fun.resume(nanobend.Miss{at, t, s, ks, mg, mf}, c), at, c)) : RanView}

# A state with the cell `at` read in (r): every part of it on disk at that
# cell, the cell read in its place (a map's part, the tree read; a value's,
# the value read); and what a Tx leaves, so.
def Entry.load(e: state.Entry, +at: Nat, +r: exec.Read) -> state.Entry:
  match e:
    case state.Cont{coin, main, stat}:
      state.Cont{coin, main, Read.load(stat, at, r)}
    case e:
      e

def Tree.load_all(t: state.Tree, +at: Nat, +r: exec.Read) -> state.Tree:
  match t:
    case state.Far{+b}:
      Bool.pick(state.Tree, Nat.is_eq(at, b), Read.tree(r, b), state.Far{b})
    case state.Node{age, bit, z, o}:
      state.Node{age, bit, Tree.load_all(z, at, r), Tree.load_all(o, at, r)}
    case state.Leaf{age, addr, body}:
      state.Leaf{age, addr, Entry.load(body, at, r)}
    case t:
      t

def Land.load(l: exec.Land, +at: Nat, +r: exec.Read) -> exec.Land:
  match l:
    case exec.Land{book, root, why, left}:
      exec.Land{book, Tree.load_all(root, at, r), why, left}

# The Book with the read r in: a file's read among the files the driver read
# for the Tx at hand (as Tx.resume puts it); a value's cell among the cells
# read in for it (vm.Got.Cell: a contract read from the files reads them into
# its state at its Send); a map's cell leaves it.
def Read.book(book: vm.Vm, +at: Nat, r: exec.Read) -> vm.Vm:
  match r:
    case exec.ReadFile{f}:
      vm.Vm.read.put(book, f)
    case exec.ReadMap{n}:
      book
    case exec.ReadVal{v}:
      vm.Vm.cell.put(book, at, v)

# A file read is of an entry the Tx at hand has not read (the driver reads only
# what a Tx waits for); a cell's read, any.
def Read.fresh(book: vm.Vm, r: exec.Read) -> Type:
  match r:
    case exec.ReadFile{vm.Read{n, from, text}}:
      {vm.Vm.read(book, n) == None{} : Maybe<&2, vm.Read>}
    case exec.ReadMap{t}:
      Unit
    case exec.ReadVal{v}:
      Unit

# far_done (PROVED): a Tx that lands on a state
# partly on disk lands on that state with one of its cells, or that file of
# the Book, read in (as the state file holds a cell: a map's cell in the map;
# a value's, a kept cell, in the values and among the cells the Book holds for
# the Tx, which a contract read from the files reads into its state at its
# Send; a file, of an entry it has not read), with the same Book, failure
# words and work left, and leaves the state it left with that cell read in; a
# Tx that fails in words w there fails in w on it. Cells read in one at a
# time, so for any of them: the ten carry to the disk state. (A Tx that waits
# decides nothing yet: Tx.resume goes on with the cell read.)
def Laws.far_done() -> Type:
  -R = Result<&2, &2, exec.Stop, exec.Land>
  @net: tx.Net -> @book: vm.Vm -> @root: state.Tree -> @t: tx.Tx -> @high: word.U64 -> @at: Nat -> @r: exec.Read ->
  @land: exec.Land -> @why: String ->
  {Read.kept(r) == True{} : Bool} -> Read.fresh(book, r) ->
  ({exec.Tx.apply(net, book, root, t, high) == Done{land} : R} ->
    {exec.Tx.apply(net, Read.book(book, at, r), Tree.load_all(root, at, r), t, high) == Done{Land.load(land, at, r)} : R}) &
  ({exec.Tx.apply(net, book, root, t, high) == Fail{exec.Why{why}} : R} ->
    {exec.Tx.apply(net, Read.book(book, at, r), Tree.load_all(root, at, r), t, high) == Fail{exec.Why{why}} : R})

# The read is of the kind the waiting Tx asks for: a map's cell for a wait on
# a walk (on its account's path, Anew; in a step, PMap), a value's for one on a
# value (in a step's io, PVal; in an engine's run, PRun), the file of the entry
# waited for for one on a file (for the files its body names, Again; in a step,
# PFile).
def Rest.fits(k: exec.Rest, r: exec.Read) -> Bool:
  match k r:
    case exec.Anew{net, book, root, t, high, key} exec.ReadMap{n}:
      True{}
    case exec.Rest{book, root, from, user, room, exec.PMap{key, e}, turns} exec.ReadMap{n}:
      True{}
    case exec.Rest{book, root, from, user, room, exec.PVal{a, t, e}, turns} exec.ReadVal{v}:
      True{}
    case exec.Rest{book, root, from, user, room, exec.PRun{t, ran, e, th}, turns} exec.ReadVal{v}:
      True{}
    case exec.Again{net, book, held, root, t, high, n} exec.ReadFile{vm.Read{m, from, text}}:
      word.U64.is_eq(n, m)
    case exec.Rest{book, root, from, user, room, exec.PFile{n, e}, turns} exec.ReadFile{vm.Read{m, f, text}}:
      word.U64.is_eq(n, m)
    case _ _:
      False{}

# The cell read names not its own number (a file's cell is written after
# every cell it names).
def Read.self(r: exec.Read, +at: Nat) -> Type:
  match r:
    case exec.ReadMap{n}:
      {Tree.load_all(n, at, exec.ReadMap{n}) == n : state.Tree}
    case exec.ReadVal{v}:
      {exec.Val.load(v, at, v) == v : nanobend.Val}
    case exec.ReadFile{f}:
      {True{} == True{} : Bool}

# The chain's files, as a node's driver reads them: `files` gives the file of
# the entry n (vm.Read{n, from, text}: its first entry's number and its text)
# as the chain's Book on disk holds it. Each of them numbers its own entries
# and no other: loaded into a Book from its first number, it numbers every
# entry whose file has that first number, at the load's new indexes (the
# Book grows), and leaves every other entry's number as it was; every entry
# whose file has that first number has that file's text; its first entry is its
# own; its entries are at or past
# its first number, and it names only entries before it (a Defn's load finds
# every number its text names in the Book, before its own are numbered).
def File.from(f: Maybe<&2, vm.Read>, +fr: word.U64) -> Bool:
  match f:
    case Some{vm.Read{n, from, text}}:
      word.U64.is_eq(from, fr)
    case None{}:
      False{}

def Files.of(files: word.U64 -> Maybe<&2, vm.Read>, +e: word.U64, +fr: word.U64) -> Bool:
  File.from(files(e), fr)

def Names.before(ns: List<&2, word.U64>, +fr: word.U64) -> Type:
  match ns:
    case Nil{}:
      Unit
    case m <> ns:
      {Nat.is_lt(word.U64.to_nat(m), word.U64.to_nat(fr)) == True{} : Bool} & Names.before(ns, fr)

# Of the chain's file whose first number is fr and text tx (the file of an
# entry e: Files.of): e's file is that one, at or past fr.
def File.entry(files: word.U64 -> Maybe<&2, vm.Read>, +e: word.U64, +fr: word.U64, tx: String) -> Type:
  {files(e) == Some{vm.Read{e, fr, tx}} : Maybe<&2, vm.Read>} & {Nat.is_le(word.U64.to_nat(fr), word.U64.to_nat(e)) == True{} : Bool}

# The load of the chain's file (first number fr, text tx) into b gave next:
# for an entry e, numbered at the load's new indexes if e is of the file, else
# as in b.
def File.load(files: word.U64 -> Maybe<&2, vm.Read>, +fr: word.U64, b: nanobend.Book, next: nanobend.Book, +e: word.U64) -> Type:
  ({Files.of(files, e, fr) == True{} : Bool} ->
    {Nat.is_le(U32.to_nat(nanobend.Book.size(b)), U32.to_nat(nanobend.Book.find(next, e))) && Nat.is_lt(U32.to_nat(nanobend.Book.find(next, e)), U32.to_nat(nanobend.Book.size(next))) == True{} : Bool}) &
  ({Files.of(files, e, fr) == False{} : Bool} -> {nanobend.Book.find(next, e) == nanobend.Book.find(b, e) : U32})

def Files.whole(files: word.U64 -> Maybe<&2, vm.Read>) -> Type:
  @m: word.U64 -> @fr: word.U64 -> @tx: String -> {files(m) == Some{vm.Read{m, fr, tx}} : Maybe<&2, vm.Read>} ->
  {files(fr) == Some{vm.Read{fr, fr, tx}} : Maybe<&2, vm.Read>} &
  Names.before(nanobend.Book.names(nanobend.String.cut(tx)), fr) &
  (@e: word.U64 -> {Files.of(files, e, fr) == True{} : Bool} -> File.entry(files, e, fr, tx)) &
  (@b: nanobend.Book -> @next: nanobend.Book -> {nanobend.Book.load(b, nanobend.String.cut(tx), fr) == Done{next} : Result<&2, &2, String, nanobend.Book>} ->
    {Nat.is_le(U32.to_nat(nanobend.Book.size(b)), U32.to_nat(nanobend.Book.size(next))) == True{} : Bool} &
    (@e: word.U64 -> File.load(files, fr, b, next, e)))

# The file f is the chain's file of its entry.
def File.chain(files: word.U64 -> Maybe<&2, vm.Read>, f: vm.Read) -> Type:
  match f:
    case vm.Read{m, from, text}:
      {files(m) == Some{vm.Read{m, from, text}} : Maybe<&2, vm.Read>}

# Every file among the reads rd is the chain's.
def Reads.chain(files: word.U64 -> Maybe<&2, vm.Read>, rd: List<&2, vm.Got>) -> Type:
  match rd:
    case Nil{}:
      Unit
    case vm.File{f} <> rd:
      File.chain(files, f) & Reads.chain(files, rd)
    case vm.Cell{at, v} <> rd:
      Reads.chain(files, rd)

# A Tx's start as the C's: the Book in memory numbers no entry past the
# genesis's (the C forgets the files a Tx loaded once it ends), no file
# reached yet.
def Vm.bare(v: vm.Vm) -> Type:
  match v:
    case vm.Vm{book, held, reach, read, kept, text, fresh, fill}:
      (@e: word.U64 -> {word.U64.is_lt(e, vm.BASE()) == False{} : Bool} -> {nanobend.Book.find(book, e) == nanobend.ABSENT() : U32}) &
      {reach == Nil{} : List<&2, word.U64>}

# A file read is of the chain's files, every file the Tx read before too, and
# the Tx starts as the C's (what a node's driver gives, as it reads only the
# chain's own files); a cell's read, any.
def Read.chain(files: word.U64 -> Maybe<&2, vm.Read>, book: vm.Vm, r: exec.Read) -> Type:
  match r:
    case exec.ReadFile{f}:
      Files.whole(files) & File.chain(files, f) & Reads.chain(files, vm.Vm.reads(book)) & Vm.bare(book)
    case exec.ReadMap{t}:
      Unit
    case exec.ReadVal{v}:
      Unit

# tx_resume (STATED, NOT PROVED; see the head; the Tx's half of the run law):
# a Tx that waited for the cell `at` (Tx.apply gave Wants) and goes on with
# it read (Tx.resume), the cell as the state file holds it (kept, naming not
# its own number) and of the kind the Tx waits for, lands as the Tx from its
# start lands on the state with that cell, or that file of the Book (of an
# entry it has not read; of the chain's files, the Tx starting as the C's:
# Read.chain), read in:
# the same Book, words and work left, the state it leaves with that cell read
# in; or fails in the same words; unless it waits again.
def Laws.tx_resume() -> Type:
  -R = Result<&2, &2, exec.Stop, exec.Land>
  @net: tx.Net -> @book: vm.Vm -> @root: state.Tree -> @t: tx.Tx -> @high: word.U64 -> @at: Nat -> @r: exec.Read -> @k: exec.Rest ->
  @land: exec.Land -> @why: String -> @files: (word.U64 -> Maybe<&2, vm.Read>) ->
  {Read.kept(r) == True{} : Bool} -> Read.self(r, at) -> Read.fresh(book, r) -> Read.chain(files, book, r) -> {Rest.fits(k, r) == True{} : Bool} ->
  {exec.Tx.apply(net, book, root, t, high) == Fail{exec.Wants{at, k}} : R} ->
  ({exec.Tx.resume(k, r) == Done{land} : R} ->
    {exec.Tx.apply(net, Read.book(book, at, r), Tree.load_all(root, at, r), t, high) == Done{Land.load(land, at, r)} : R}) &
  ({exec.Tx.resume(k, r) == Fail{exec.Why{why}} : R} ->
    {exec.Tx.apply(net, Read.book(book, at, r), Tree.load_all(root, at, r), t, high) == Fail{exec.Why{why}} : R})

# reach_held (NOT PROVED: proved as written, but its condition Files.whole
# speaks of every Book and so holds of no chain with a file that loads; found
# Sat Dec 12 11:46): the files a Tx loaded before it waited for a
# file change nothing of it. A Tx that waits for a file its body names (Wants
# with Again: `held` is its first Vm with the Book of the files it loaded
# before the wait) and runs again on `held` with that file read (Tx.resume)
# lands as it lands on its first Vm with that file read: the same Book in
# memory, state, words and work left; or fails in the same words: of the
# chain's files, the Tx starting as the C's (Read.chain). Not said
# here: that the files earlier Txs left in memory (a node keeps them till the
# state is let go of; the C forgets them after each Tx) change no verdict;
# tested by the node's rows, as tx_resume is.
def Laws.reach_held() -> Type:
  -R = Result<&2, &2, exec.Stop, exec.Land>
  @net: tx.Net -> @book: vm.Vm -> @root: state.Tree -> @t: tx.Tx -> @high: word.U64 -> @at: Nat -> @n: word.U64 ->
  @held: vm.Vm -> @f: vm.Read -> @land: exec.Land -> @why: String -> @files: (word.U64 -> Maybe<&2, vm.Read>) ->
  Read.chain(files, book, exec.ReadFile{f}) ->
  {exec.Tx.apply(net, book, root, t, high) == Fail{exec.Wants{at, exec.Again{net, book, held, root, t, high, n}}} : R} ->
  ({exec.Tx.resume(exec.Again{net, book, held, root, t, high, n}, exec.ReadFile{f}) == Done{land} : R} ->
    {exec.Tx.apply(net, vm.Vm.read.put(book, f), root, t, high) == Done{land} : R}) &
  ({exec.Tx.resume(exec.Again{net, book, held, root, t, high, n}, exec.ReadFile{f}) == Fail{exec.Why{why}} : R} ->
    {exec.Tx.apply(net, vm.Vm.read.put(book, f), root, t, high) == Fail{exec.Why{why}} : R})

# NanoBend
# --------

# Each of these is here because its breach would make two honest nodes
# disagree on a run, or let a run count less than it did.

# a is no more than b: some d added to a gives b.
def Nat.le(a: Nat, b: Nat) -> Type:
  &d: Nat -> {Nat.add(d, a) == b : Nat}

# What a step has left at hand: its heat's work (a step that waits for a
# far cell: the step that runs again once it is read).
def Step.left(s: nanobend.Step) -> Nat:
  match s:
    case nanobend.Walk{t, f, d, o, h}:
      nanobend.Heat.left(h)
    case nanobend.Eval{t, n, f, d, o, h}:
      nanobend.Heat.left(h)
    case nanobend.Give{v, f, o, h}:
      nanobend.Heat.left(h)
    case nanobend.Need{at, t, s, w}:
      Step.left(s)

# What a run's end says of the work it was given: a run that ends has
# left no more than it had; one that stopped for a far cell, no more at the
# step that it stopped at.
def Run.within(r: Result<&2, &2, nanobend.Ran, nanobend.Run>, fuel: Nat) -> Type:
  match r:
    case Fail{nanobend.Miss{at, t, s, ks, mg, mf}}:
      Nat.le(Step.left(s), fuel)
    case Fail{ran}:
      Unit
    case Done{nanobend.Run{gave, heat}}:
      Nat.le(nanobend.Heat.left(heat), fuel)

# What a run gives: its value and what it has left at hand, or how it
# stopped (End: why it failed; Miss: the far cell it waits for).
def Ran() -> Type:
  Result<&2, &2, nanobend.Ran, nanobend.Run>

# A Tx pays the cells that it writes: the file's end moves by no more than its
# room (16 bytes of its size beyond its own bytes each: the code that its body
# adds and the cells that the keep of its state writes, its fee's set among
# them); or its body failed and it left the state after its fee alone, kept
# (tx_failed's words). Else space would be had for nothing. Not said here:
# how many cells the keep of a fee's set writes (a leaf and its path, paid by
# the least room while the account's path is not deeper than 56 nodes: that
# no one makes it deeper rests on SHA3-256, as the map's keys are hashes).
law chain_pays:
  for +net: tx.Net
  for +book: vm.Vm
  for +root: state.Tree
  for +from: hash.Hash
  for +next: hash.Hash
  for +fees: word.U64
  for +work: word.U64
  for +size: word.U64
  for +salt: word.U64
  for +body: bytes.Bytes
  for +link: word.Vec(hash.Hash, 32n)
  for +name: hash.Hash
  for +high: word.U64
  for +key: hash.Hash
  for +coin: word.U64
  for +left: vm.Vm
  for +after: state.Tree
  for +why: String
  for +rest: Nat
  -s: sign.Sign = sign.Sign{link}
  -t: tx.Tx = tx.Tx{from, next, fees, work, size, salt, body, s, name}
  -Got: Type = Maybe<&2, state.Entry>
  -user: state.Entry = state.User{key, coin}
  -payer: Type = {state.State.get(root, from) == Some{user} : Got}
  -Out: Type = Result<&2, &2, exec.Stop, exec.Land>
  -land: exec.Land = exec.Land{left, after, why, rest}
  -ran: Out = exec.Tx.apply(net, book, root, t, high)
  -lands: Type = {ran == Done{land} : Out}
  -bytes: word.U64 = word.U64.from_nat(tx.Tx.bytes(t))
  -room: Nat = exec.Tx.room(size, bytes)
  -wrote: Type = Nat.le(vm.Vm.fill(left), Nat.add(vm.Vm.fill(book), room))
  -to: state.Entry = state.User{next, word.U64.sub(coin, fees)}
  -paid: state.Grown = state.Tree.kept(state.State.set(root, from, to), vm.Vm.fill(book))
  -fee: Type = {land == Grown.land(book, why, paid) : exec.Land}
  (payer -> lands -> Or(wrote, fee))

# A run ends within its work: one that ends, or stops for a far cell, has
# left no more work than it was given; one that goes on from such a stop,
# with the cell read, no more than it had there. Else a body could run past
# what its Tx paid.
law work_bound:
  for +f: nanobend.Fun
  for +arg: nanobend.Val
  for +heat: nanobend.Heat
  for +at: Nat
  for +t: U32
  for +s: nanobend.Step
  for +ks: List<&2, nanobend.Wait>
  for +mg: Nat
  for +mf: Nat
  for +v: nanobend.Val
  -call: Ran() = nanobend.Fun.call(f, arg, heat)
  -went: Ran() = nanobend.Fun.resume(nanobend.Miss{at, t, s, ks, mg, mf}, v)
  Run.within(call, nanobend.Heat.left(heat)) & Run.within(went, Step.left(s))

# What a run has at hand, with `more` more work to spend: that much more
# work left; the rest as it is. A run that has stopped stays stopped.
def Heat.more(h: nanobend.Heat, +more: Nat) -> nanobend.Heat:
  match h:
    case nanobend.Heat{left, cells, held, peak, many, most, seen}:
      nanobend.Heat{Nat.add(left, more), cells, held, peak, many, most, seen}
    case nanobend.Cold{why}:
      nanobend.Cold{why}

# A step with `more` more work at hand.
def Step.more(s: nanobend.Step, +more: Nat) -> nanobend.Step:
  match s:
    case nanobend.Walk{t, f, d, o, h}:
      nanobend.Walk{t, f, d, o, Heat.more(h, more)}
    case nanobend.Eval{t, n, f, d, o, h}:
      nanobend.Eval{t, n, f, d, o, Heat.more(h, more)}
    case nanobend.Give{v, f, o, h}:
      nanobend.Give{v, f, o, Heat.more(h, more)}
    case nanobend.Need{at, t, s, w}:
      nanobend.Need{at, t, Step.more(s, more), w}

# A run's end with `more` more work at hand: one that ended has that much
# more left; one that stopped for a far cell stops at the same step with
# that much more; a failure stays.
def Res.more(r: Ran(), +more: Nat) -> Ran():
  match r:
    case Done{nanobend.Run{gave, last}}:
      Done{nanobend.Run{gave, Heat.more(last, more)}}
    case Fail{nanobend.Miss{at, t, s, ks, mg, mf}}:
      Fail{nanobend.Miss{at, t, Step.more(s, more), ks, mg, mf}}
    case Fail{ran}:
      Fail{ran}

# Whether a run's end is not a failure: it ended (Done), or it stopped for
# a far cell (Miss).
def Res.goes(r: Ran()) -> Type:
  match r:
    case Done{run}:
      Unit
    case Fail{nanobend.Miss{at, t, s, ks, mg, mf}}:
      Unit
    case Fail{ran}:
      Empty

# The work a run counts is its own: with more work to spend, a run that
# ended ends with the same value, and has that much more left; one that
# stopped for a far cell stops at the same step, with that much more; and
# so does a run that goes on from such a stop. So "out of work" has one
# threshold, and what a run reports is what it did; else the limit that a
# sender writes would change what a body answers, or which cells it reads.
law work_own:
  for +f: nanobend.Fun
  for +arg: nanobend.Val
  for +heat: nanobend.Heat
  for +more: Nat
  for +at: Nat
  for +t: U32
  for +s: nanobend.Step
  for +ks: List<&2, nanobend.Wait>
  for +mg: Nat
  for +mf: Nat
  for +v: nanobend.Val
  for r: Ran()
  for q: Ran()
  -call: Ran() = nanobend.Fun.call(f, arg, heat)
  -call2: Ran() = nanobend.Fun.call(f, arg, Heat.more(heat, more))
  -went: Ran() = nanobend.Fun.resume(nanobend.Miss{at, t, s, ks, mg, mf}, v)
  -went2: Ran() = nanobend.Fun.resume(nanobend.Miss{at, t, Step.more(s, more), ks, mg, mf}, v)
  -calls: Type = {call == r : Ran()} -> Res.goes(r) -> {call2 == Res.more(r, more) : Ran()}
  -goes: Type = {went == q : Ran()} -> Res.goes(q) -> {went2 == Res.more(q, more) : Ran()}
  calls & goes

# The file of a chain: its map and its end.
def Laws.file(c: chain.Chain) -> word.U64:
  match c:
    case chain.Chain{
      links, size, index, line, best, at, ahead, root, book, near, end, held
    }:
      end

# The file of a node's chain changes only where a block is taken: so of
# the two other steps by which node.bend gives its node a chain. The
# state and the book that a block being built left (Chain.built, at each
# unit of the pool that lands: Node.pack.took) leave the file
# (Laws.file: the file's end) as it was; and the chain of a node
# after Node.fill (the stand after the best block, the Txs of the blocks
# that left the line put back, the pool asked again, the block built
# again by Node.pack, the job) has the file of the node's chain before
# it. With add_files and add_keeps (a block taken lays its two records
# at the end; an add that takes none leaves the file), every step that
# a node's chain takes is said. Else a node could move the file's end
# back between two blocks, and the next block taken would be laid over
# the keys of the newest one: the chain would read, as the key of a Tx
# of that block, bytes that the next block's maker chose. Not said
# here: the chain's other fields after these steps (where each block
# lies, the size: Chain.built and a stand write neither, by reading and
# by the lemmas `_file` and `_sizes`, under no law of a node); that
# node.bend gives its node a chain by these steps alone (read:
# Node.set.chain, in Node.add.took, Node.pack.took and Node.fill);
# and the chain that kindelia.bend reads from a file at a start
# (Chain.past, Chain.take with `file` False, a head it trusts set by
# Chain.start, and the walk that reads the file, Chain.plan, chain.Run and
# Chain.lay): no law reads kindelia.bend (nor imports it), and what a
# node does at its start is on trust, as the file's keys are.
law node_files:
  for +n: node.Node
  for +was: U32
  for +c: chain.Chain
  for +book: vm.Vm
  for +root: state.Tree
  -F: Type = word.U64
  -built: chain.Chain = chain.Chain.built(c, book, root)
  -held: chain.Chain = node.Node.get.chain(n)
  -filled: chain.Chain = node.Node.get.chain(node.Node.fill(n, was))
  {Laws.file(built) == Laws.file(c) : F} &
  {Laws.file(filled) == Laws.file(held) : F}

# Who pays for a Tx: its sender.
def Laws.from(t: tx.Tx) -> hash.Hash:
  match t:
    case tx.Tx{from, next, fees, work, size, salt, body, sign, name}:
      from

# Whether the account at a Tx's sender is one whose key its signature opens to.
def Laws.user_signed(net: tx.Net, t: tx.Tx, e: Maybe<&2, state.Entry>) -> Type:
  match e:
    case Some{state.User{key, coin}}:
      {tx.Tx.signed(net, t, key) == True{} : Bool}
    case e:
      Empty

# What `rest` says of what a Done holds; Unit of a Fail.
def Maybe.or_unit(m: Result<&2, &2, exec.Stop, chain.After>, rest: chain.After -> Type) -> Type:
  match m:
    case Fail{s}:
      Unit
    case Done{d}:
      rest(d)

# One Tx of Laws.signed, r what Tx.apply gave it (e: its sender's entry, d: what
# the Txs before it left), and `rest` what is said of the Txs after it.
def Laws.signed.go(
  +net: tx.Net,
  +t: tx.Tx,
  d: chain.After,
  e: Maybe<&2, state.Entry>,
  r: Result<&2, &2, exec.Stop, exec.Land>,
  rest: chain.After -> Type
) -> Type:
  match r:
    case Fail{why}:
      Unit
    case Done{land}:
      after = chain.Txns.apply.go(d, tx.Tx.fees(t), tx.Tx.work(t), Done{land})
      Laws.user_signed(net, t, e) & Maybe.or_unit(after, rest)

# What a block's Txs, applied in order from d as Txns.apply applies them (each
# Tx.apply'd to the Book and the state that those before it left), say of the
# signatures: of each Tx that landed, its sender's entry in the state that it
# was applied to is an account whose key its signature opens to; after one
# that is not valid, or that waits for a cell, nothing (the block is not
# taken).
def Laws.signed(
  txns: List<&2, tx.Tx>, +net: tx.Net, +high: word.U64, d: chain.After
) -> Type:
  match txns d:
    case Nil{} d:
      Unit
    case +t <> txns chain.After{+book, +root, sum, spent, whys}:
      land = exec.Tx.apply(net, book, root, t, high)
      e = state.State.get(root, Laws.from(t))
      d = {chain.After{book, root, sum, spent, whys} : chain.After}
      Laws.signed.go(net, t, d, e, land, d => Laws.signed(txns, net, high, d))

# What a chain applies a block from: the Book and the state that it stands on,
# no fee yet, the work spent by the block's parent, no failed body.
def Laws.first(+c: chain.Chain, parent: chain.Link) -> chain.After:
  chain.After{
    chain.Chain.book(c), chain.Chain.state(c), word.U64.zero(),
    chain.Link.spent(parent), Nil{}
  }

# Every block that a chain applies holds only payments signed by their
# accounts: when Chain.apply takes a block b at `place` (Went; b as read from
# the file, whatever its bytes), each of its
# Txs, applied in order from the Book and the state that the chain stood on
# at the block's height, was signed by the key of the account that paid for
# it. Else a block could carry a stranger's payment. Not said here: which
# chain and which place a node applies (node.bend), and that SHA3-256 is
# strong (only a secret's holder signs: see the head).
law made_signed:
  for +net: tx.Net
  for +c: chain.Chain
  for +place: U32
  for +b: block.Block
  -own: chain.Link = chain.Chain.link(c, place)
  -parent: chain.Link = chain.Chain.link(c, chain.Link.prev(own))
  -l: chain.Link = chain.Link.hold(own, chain.Link.since(parent))
  -took: chain.Applied = Pair.snd(chain.Chain, chain.Applied, chain.Chain.apply(net, c, place, b))
  -txns: List<&2, tx.Tx> = chain.Block.txns(b)
  {took == chain.Went{} : chain.Applied} -> Laws.signed(txns, net, chain.Link.high(l), Laws.first(c, parent))

# A stranger's payment makes its block refused: if, when a block's Txs are
# applied in order, the Txs before one Tx land and leave its sender an account
# whose key its signature does not open to, Chain.apply refuses the block
# (Bad): a refusal, never a wait for a cell (Waits), whatever of the state is
# on disk. Else a block could carry a stranger's payment.
law made_refuses:
  for +net: tx.Net
  for +c: chain.Chain
  for +place: U32
  for +b: block.Block
  for +before: List<&2, tx.Tx>
  for +t: tx.Tx
  for +rest: List<&2, tx.Tx>
  for +book1: vm.Vm
  for +root1: state.Tree
  for +sum: word.U64
  for +spent: word.U64
  for +whys: List<&2, String>
  for +key: hash.Hash
  for +coin: word.U64
  -own: chain.Link = chain.Chain.link(c, place)
  -parent: chain.Link = chain.Chain.link(c, chain.Link.prev(own))
  -l: chain.Link = chain.Link.hold(own, chain.Link.since(parent))
  -high: word.U64 = chain.Link.high(l)
  -holds: Type = {chain.Block.txns(b) == List.append(&2, tx.Tx, before, t <> rest) : List<&2, tx.Tx>}
  -d: chain.After = chain.After{book1, root1, sum, spent, whys}
  -A: Type = Result<&2, &2, exec.Stop, chain.After>
  -led: Type = {chain.Txns.apply(before, net, high, Laws.first(c, parent)) == Done{d} : A}
  -Got: Type = Maybe<&2, state.Entry>
  -payer: Type = {state.State.get(root1, Laws.from(t)) == Some{state.User{key, coin}} : Got}
  -stranger: Type = {tx.Tx.signed(net, t, key) == False{} : Bool}
  -took: chain.Applied = Pair.snd(chain.Chain, chain.Applied, chain.Chain.apply(net, c, place, b))
  holds -> led -> payer -> stranger -> {took == chain.Bad{} : chain.Applied}

# The frame's entire U64 is the singleton answer; all other state and work
# are exactly those of the usual answer constructor.
law balance_answer:
  for +e: exec.Exec
  for +coin: word.U64
  for +loc: nanobend.Cell
  -read: nanobend.Val = nanobend.VInj{loc, True{}, nanobend.VOne{}}
  {exec.Exec.select(Some{coin}, read, e) == Done{exec.Exec.answer(e, [coin])} : Result<&2, &2, exec.Stop, exec.Exec>}

# Both routes to an old action preserve the entire result, including its price.
law balance_legacy:
  for +e: exec.Exec
  for +actn: nanobend.Val
  {exec.Exec.select(None{}, actn, e) == exec.Exec.actn(actn, e, 0n) : Result<&2, &2, exec.Stop, exec.Exec>}

law balance_forward:
  for +e: exec.Exec
  for +coin: word.U64
  for +loc: nanobend.Cell
  for +actn: nanobend.Val
  -forward: nanobend.Val = nanobend.VInj{loc, False{}, actn}
  {exec.Exec.select(Some{coin}, forward, e) == exec.Exec.actn(actn, e, 0n) : Result<&2, &2, exec.Stop, exec.Exec>}

law balance_body:
  for +book: nanobend.Book
  for +body: exec.Call
  {exec.Call.balance(book, [body]) == None{} : Maybe<&2, word.U64>}
