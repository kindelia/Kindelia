# Laws
# ====
#
# What must hold of Kindelia: ten laws, each a type. PROOF.bend proves them,
# with the lemmas each stands on; a law is proved when `bend PROOF.bend
# --verdict` says ALL PROOFS CHECK of it.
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
# taken (node_files).
#
# What no law here says: that SHA3-256 is strong (that no one finds two
# inputs of one hash, or an input of a given hash). On that alone rest that
# only a secret's holder signs, that a Tx or a block is not swapped for
# another of the same name, and that no one makes the path to an account
# deeper than its least room pays.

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
import ./kindelia.bend as kindelia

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

# A Tx whose body failed leaves the Book as it was, and of the state only
# the fee paid and the next key. Else a failed body could move coin.
# What a Tx that failed leaves: the Book as it was, its file's end past the
# cells that the keep of the state wrote; the state after the fee alone, kept;
# no work.
def Grown.land(book: vm.Vm, why: String, g: state.Grown) -> exec.Land:
  match g:
    case state.Grown{tree, end}:
      exec.Land{vm.Vm.fill.put(book, end), tree, why, 0n}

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
  -Out: Type = Result<&2, &2, String, exec.Land>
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
  -Out: Type = Result<&2, &2, String, exec.Land>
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
  -Out: Type = Result<&2, &2, String, exec.Land>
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
  -Out: Type = Result<&2, &2, String, exec.Land>
  -land: exec.Land = exec.Land{left, after, why, rest}
  -ran: Out = exec.Tx.apply(net, book, root, t, high)
  -lands: Type = {ran == Done{land} : Out}
  -to: state.Entry = state.User{next, word.U64.sub(coin, fees)}
  -paid: state.Tree = state.State.set(root, from, to)
  -held: word.U64 = word.U64.add(Tree.coin(after), fees)
  (payer -> lands -> Or(Keys.clash, {held == Tree.coin(root) : word.U64}))

# NanoBend
# --------

# Each of these is here because its breach would make two honest nodes
# disagree on a run, or let a run count less than it did.

# a is no more than b: some d added to a gives b.
def Nat.le(a: Nat, b: Nat) -> Type:
  &d: Nat -> {Nat.add(d, a) == b : Nat}

# What a run's end says of the work it was given: a run that ends has
# left no more than it had.
def Run.within(r: Result<&2, &2, String, nanobend.Run>, fuel: Nat) -> Type:
  match r:
    case Fail{why}:
      Unit
    case Done{nanobend.Run{gave, heat}}:
      Nat.le(nanobend.Heat.left(heat), fuel)

# What a run gives: its value and what it has left at hand, or why it failed.
def Ran() -> Type:
  Result<&2, &2, String, nanobend.Run>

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
  -Out: Type = Result<&2, &2, String, exec.Land>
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

# A run ends within its work: one that ends has left no more work than
# it was given. Else a body could run past what its Tx paid.
law work_bound:
  for +f: nanobend.Fun
  for +arg: nanobend.Val
  for +heat: nanobend.Heat
  -call: Ran() = nanobend.Fun.call(f, arg, heat)
  Run.within(call, nanobend.Heat.left(heat))

# What a run has at hand, with `more` more work to spend: that much more
# work left; the rest as it is. A run that has stopped stays stopped.
def Heat.more(h: nanobend.Heat, +more: Nat) -> nanobend.Heat:
  match h:
    case nanobend.Heat{left, cells, held, peak, many, most, seen}:
      nanobend.Heat{Nat.add(left, more), cells, held, peak, many, most, seen}
    case nanobend.Cold{why}:
      nanobend.Cold{why}

# The work a run counts is its own: with more work to spend, a run that
# ended ends with the same value, and has that much more left. So "out of
# work" has one threshold, and what a run reports is what it did; else
# the limit that a sender writes would change what a body answers.
law work_own:
  for +f: nanobend.Fun
  for +arg: nanobend.Val
  for +heat: nanobend.Heat
  for +more: Nat
  for gave: nanobend.Val
  for last: nanobend.Heat
  -ran: Ran() = Done{nanobend.Run{gave, last}}
  -got: Ran() = Done{nanobend.Run{gave, Heat.more(last, more)}}
  -ends: Type = {nanobend.Fun.call(f, arg, heat) == ran : Ran()}
  -heat: nanobend.Heat = Heat.more(heat, more)
  -call: Ran() = nanobend.Fun.call(f, arg, heat)
  ends -> {call == got : Ran()}

# The file of a chain: its map and its end.
def Laws.file(c: chain.Chain) -> word.Tab<bytes.Bytes> & word.U64:
  match c:
    case chain.Chain{
      links, size, index, line, best, at, ahead, root, book, origin, near,
      map, end
    }:
      (map, end)

# The file of a node's chain changes only where a block is taken: so of
# the two other steps by which node.bend gives its node a chain. The
# state and the book that a block being built left (Chain.built, at each
# unit of the pool that lands: Node.pack.took) leave the file
# (Laws.file: the map and the end) as it was; and the chain of a node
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
# Node.set.chain, in Node.add.took, Node.pack.took and Node.fill.go);
# and the chain that kindelia.bend reads from a file at a start
# (Chain.lay, Chain.past, Chain.take with `file` False,
# Chain.load.lead): no law reads kindelia.bend, and what a node does at
# its start is on trust, as the file's keys are.
law node_files:
  for +n: node.Node
  for +was: U32
  for +c: chain.Chain
  for +book: vm.Vm
  for +root: state.Tree
  -B: Data = bytes.Bytes
  -F: Type = word.Tab<B> & word.U64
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

# What `rest` says of what a Maybe holds; Unit of none.
def Maybe.or_unit(m: Maybe<&2, chain.After>, rest: chain.After -> Type) -> Type:
  match m:
    case None{}:
      Unit
    case Some{d}:
      rest(d)

# One Tx of Laws.signed, r what Tx.apply gave it (e: its sender's entry, d: what
# the Txs before it left), and `rest` what is said of the Txs after it.
def Laws.signed.go(
  +net: tx.Net,
  +t: tx.Tx,
  d: chain.After,
  e: Maybe<&2, state.Entry>,
  r: Result<&2, &2, String, exec.Land>,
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
# that is not valid nothing (the block is not taken).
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
# accounts: when Chain.apply takes the block at `place` (True), each of its
# Txs, applied in order from the Book and the state that the chain stood on
# at the block's height, was signed by the key of the account that paid for
# it. Else a block could carry a stranger's payment. Not said here: which
# chain and which place a node applies (node.bend), and that SHA3-256 is
# strong (only a secret's holder signs: see the head).
law made_signed:
  for +net: tx.Net
  for +c: chain.Chain
  for +place: U32
  -own: chain.Link = chain.Chain.link(c, place)
  -parent: chain.Link = chain.Chain.link(c, chain.Link.prev(own))
  -l: chain.Link = chain.Link.hold(own, chain.Link.since(parent))
  -b: block.Block = chain.Chain.block(c, place)
  -took: Bool = Pair.snd(chain.Chain, Bool, chain.Chain.apply(net, c, place))
  -txns: List<&2, tx.Tx> = chain.Block.txns(b)
  {took == True{} : Bool} -> Laws.signed(txns, net, chain.Link.high(l), Laws.first(c, parent))

# A stranger's payment makes its block refused: if, when a block's Txs are
# applied in order, the Txs before one Tx land and leave its sender an account
# whose key its signature does not open to, Chain.apply does not take the
# block (False). Else a block could carry a stranger's payment.
law made_refuses:
  for +net: tx.Net
  for +c: chain.Chain
  for +place: U32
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
  -b: block.Block = chain.Chain.block(c, place)
  -holds: Type = {chain.Block.txns(b) == List.append(&2, tx.Tx, before, t <> rest) : List<&2, tx.Tx>}
  -d: chain.After = chain.After{book1, root1, sum, spent, whys}
  -A: Type = Maybe<&2, chain.After>
  -led: Type = {chain.Txns.apply(before, net, high, Laws.first(c, parent)) == Some{d} : A}
  -Got: Type = Maybe<&2, state.Entry>
  -payer: Type = {state.State.get(root1, Laws.from(t)) == Some{state.User{key, coin}} : Got}
  -stranger: Type = {tx.Tx.signed(net, t, key) == False{} : Bool}
  -took: Bool = Pair.snd(chain.Chain, Bool, chain.Chain.apply(net, c, place))
  holds -> led -> payer -> stranger -> {took == False{} : Bool}

# The frame's entire U64 is the singleton answer; all other state and work
# are exactly those of the usual answer constructor.
law balance_answer:
  for +e: exec.Exec
  for +coin: word.U64
  for +loc: nanobend.Cell
  -read: nanobend.Val = nanobend.VInj{loc, True{}, nanobend.VOne{}}
  {exec.Exec.select(Some{coin}, read, e) == Done{exec.Exec.answer(e, [coin])} : Result<&2, &2, String, exec.Exec>}

# Both routes to an old action preserve the entire result, including its price.
law balance_legacy:
  for +e: exec.Exec
  for +actn: nanobend.Val
  {exec.Exec.select(None{}, actn, e) == exec.Exec.actn(actn, e, 0n) : Result<&2, &2, String, exec.Exec>}

law balance_forward:
  for +e: exec.Exec
  for +coin: word.U64
  for +loc: nanobend.Cell
  for +actn: nanobend.Val
  -forward: nanobend.Val = nanobend.VInj{loc, False{}, actn}
  {exec.Exec.select(Some{coin}, forward, e) == exec.Exec.actn(actn, e, 0n) : Result<&2, &2, String, exec.Exec>}

law balance_body:
  for +book: nanobend.Book
  for +body: exec.Call
  {exec.Call.balance(book, [body]) == None{} : Maybe<&2, word.U64>}
