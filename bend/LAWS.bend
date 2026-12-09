# Laws
# ====
#
# What must hold of Kindelia, each law a type. PROOF.bend proves them: a
# law is proved when `bend PROOF.bend` says ALL PROOFS CHECK.
#
# A law is here because its breach would lose someone's coin, or would
# make two honest nodes disagree. What no law here says: that SHA3-256 is
# strong (that no one finds two inputs of one hash, or an input of a given
# hash). On that alone rests that only a secret's holder signs, and that a
# Tx or a block is not swapped for another of the same name.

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

# Bytes
# -----

# A number pushed is the number read, and what came after it is left to
# read. Else a node would not read what another wrote.
law u64_read:
  for +n: word.U64
  for +rest: bytes.Bytes
  -pushed: bytes.Bytes = bytes.Bytes.push_u64(bytes.BNil{}, n)
  -reader: bytes.Reader = bytes.Left{bytes.Bytes.push(pushed, rest)}
  -result: word.U64 & bytes.Reader = (n, bytes.Left{rest})
  {bytes.Reader.u64(reader) == result : word.U64 & bytes.Reader}

# Hash
# ----

# A hash pushed is the hash read, and what came after it is left to read.
law hash_read:
  for +h: hash.Hash
  for +rest: bytes.Bytes
  -pushed: bytes.Bytes = hash.Bytes.push_hash(bytes.BNil{}, h)
  -reader: bytes.Reader = bytes.Left{bytes.Bytes.push(pushed, rest)}
  -result: hash.Hash & bytes.Reader = (h, bytes.Left{rest})
  {hash.Reader.hash()(reader) == result : hash.Hash & bytes.Reader}

# Sign
# ----

# The signature that a secret makes of a digest opens to that secret's key.
# Else an account could not spend: its own Tx would be refused.
law sign_opens:
  for +secret: hash.Hash
  for +digest: hash.Hash
  -made: sign.Sign = sign.Sign.make(secret, digest)
  {sign.Sign.open(made, digest) == sign.Sign.key(secret) : hash.Hash}

# Whether each byte of a is at most the byte of b at its place.
def Bytes.under(
  n: Nat, a: word.Vec(word.Byte, n), b: word.Vec(word.Byte, n)
) -> Bool:
  match n:
    case 0n:
      True{}
    case 1n+p:
      (x, a) = a
      (y, b) = b
      least = Nat.is_le(word.Byte.to_nat(x), word.Byte.to_nat(y))
      least && Bytes.under(p, a, b)

# From a signature, who has no secret can only hash each link forward: to
# the signature of a digest whose every byte is at least as much. Two
# digests whose bytes sum to the same, one nowhere under the other, are
# one digest: so a signature is of its digest alone. Else whoever saw a
# Tx could sign another from the same account.
law sign_guard:
  for +n: Nat
  for +a: word.Vec(word.Byte, n)
  for +b: word.Vec(word.Byte, n)
  -under: Type = {Bytes.under(n, a, b) == True{} : Bool}
  -equal: Type = {sign.Hash.sum.go(n, a) == sign.Hash.sum.go(n, b) : Nat}
  (under -> equal -> {a == b : word.Vec(word.Byte, n)})

# Tx
# --

# A Tx pushed is the Tx read, with the hash of its bytes as its name
# (whatever it had), and what came after it is left to read, if its
# body's length is a number under 2^32. Else a node would apply another Tx
# than the one that was signed.
law tx_read:
  for +from: hash.Hash
  for +next: hash.Hash
  for +fees: word.U64
  for +work: word.U64
  for +size: word.U64
  for +salt: word.U64
  for +body: bytes.Bytes
  for +link: word.Vec(hash.Hash, 32n)
  for +rest: bytes.Bytes
  for +name: hash.Hash
  -many: Nat = bytes.Bytes.size(body)
  -s: sign.Sign = sign.Sign{link}
  -t: tx.Tx = tx.Tx{from, next, fees, work, size, salt, body, s, name}
  -pushed: bytes.Bytes = tx.Tx.push(bytes.BNil{}, t)
  -reader: bytes.Reader = bytes.Left{bytes.Bytes.push(pushed, rest)}
  -Result: Type = Maybe<&2, tx.Tx> & bytes.Reader
  -result: Result = (Some{tx.Tx.named(t)}, bytes.Left{rest})
  -fits: Type = {U32.to_nat(U32.from_nat(many)) == many : Nat}
  (fits -> {tx.Tx.read()(reader) == result : Result})

# The bytes that read as a Tx are the bytes that the Tx pushes, if its
# body is under 2^32 bytes: no two strings of bytes are one Tx. Else one
# signed Tx would have two names.
law tx_one:
  for +data: bytes.Bytes
  for +from: hash.Hash
  for +next: hash.Hash
  for +fees: word.U64
  for +work: word.U64
  for +size: word.U64
  for +salt: word.U64
  for +body: bytes.Bytes
  for +link: word.Vec(hash.Hash, 32n)
  for +rest: bytes.Bytes
  for +name: hash.Hash
  -many: Nat = bytes.Bytes.size(body)
  -s: sign.Sign = sign.Sign{link}
  -t: tx.Tx = tx.Tx{from, next, fees, work, size, salt, body, s, name}
  -pushed: bytes.Bytes = tx.Tx.push(bytes.BNil{}, t)
  -Result: Type = Maybe<&2, tx.Tx> & bytes.Reader
  -result: Result = (Some{t}, bytes.Left{rest})
  -read: Type = {tx.Tx.read()(bytes.Left{data}) == result : Result}
  -fits: Type = {U32.to_nat(U32.from_nat(many)) == many : Nat}
  (read -> fits -> {data == bytes.Bytes.push(pushed, rest) : bytes.Bytes})

# A Tx that was read has the hash of its bytes, its name. Else a node
# would say of one Tx that it is another.
law tx_named:
  for +data: bytes.Bytes
  for +t: tx.Tx
  for +rest: bytes.Bytes
  -Result: Type = Maybe<&2, tx.Tx> & bytes.Reader
  -result: Result = (Some{t}, bytes.Left{rest})
  -read: Type = {tx.Tx.read()(bytes.Left{data}) == result : Result}
  -name: hash.Hash = hash.Hash.of(tx.Tx.push(bytes.BNil{}, t))
  (read -> {tx.Tx.hash(t) == name : hash.Hash})

# Block
# -----

# The head of a block's bytes has the hash that the block's miner found,
# H(core | nonc): so 112 bytes prove the work of a block, and a line of
# heads the work of a line of blocks.
law head_hash:
  for +prev: hash.Hash
  for +time: word.U64
  for +nonc: word.U64
  for +mine: hash.Hash
  for +txns: List<&2, tx.Tx>
  -b: block.Block = block.Block{prev, time, nonc, mine, txns}
  -data: bytes.Bytes = block.Block.push(bytes.BNil{}, b)
  -found: hash.Hash = block.Core.hash(block.Block.core(data), nonc)
  {block.Head.hash(block.Block.head(data)) == found : hash.Hash}

# Whether the length of each Tx's body is a number under 2^32.
def Txns.small(txns: List<&2, tx.Tx>) -> Bool:
  match txns:
    case Nil{}:
      True{}
    case tx.Tx{from, next, fees, work, size, salt, +body, sign, name} <> txns:
      +many = bytes.Bytes.size(body)
      back = U32.to_nat(U32.from_nat(many))
      Nat.is_eq(back, many) && Txns.small(txns)

# Each Tx with its name, as a read gives it.
def Txns.named(txns: List<&2, tx.Tx>) -> List<&2, tx.Tx>:
  match txns:
    case Nil{}:
      Nil{}
    case t <> txns:
      tx.Tx.named(t) <> Txns.named(txns)

# A block pushed is the block read, each Tx of it with its name, if it is
# within a block's limits (14 Txs, and the work and the size that
# Block.fits says) and its bodies are under 2^32 bytes. Else a node would
# not take the block that another made.
law block_read:
  for +prev: hash.Hash
  for +time: word.U64
  for +nonc: word.U64
  for +mine: hash.Hash
  for +txns: List<&2, tx.Tx>
  -zero: word.U64 = word.U64.zero()
  -b: block.Block = block.Block{prev, time, nonc, mine, txns}
  -data: bytes.Bytes = block.Block.push(bytes.BNil{}, b)
  -few: Type = {Nat.is_le(List.length(&2, tx.Tx, txns), 14n) == True{} : Bool}
  -fits: Type = {block.Block.fits(txns, zero, zero) == True{} : Bool}
  -small: Type = {Txns.small(txns) == True{} : Bool}
  -Result: Type = Maybe<&2, block.Block>
  -read: block.Block = block.Block{prev, time, nonc, mine, Txns.named(txns)}
  (few -> fits -> small -> {block.Block.read(data) == Some{read} : Result})

# The coin of the blocks of the first `eras` eras: 2^26 blocks an era,
# each paid what the first of its era is (a reward reads its height's era
# alone).
def Reward.sum(+eras: Nat) -> word.U128:
  match eras:
    case 0n:
      word.U128{word.U64.zero(), word.U64.zero()}
    case 1n+era:
      first = word.U64.shln(word.U64.from_nat(era), 26n)
      coin = word.U128.wide(block.Block.reward(first), 26n)
      word.U128.add(coin, Reward.sum(era))

# All the coin that blocks ever make is under 2^64 units: after 64 eras
# the reward is 0. So no sum of coin wraps a number of 64 bits. Else an
# account's coin could turn to little by getting more.
law reward_sum:
  -most: word.U128 = word.U128{word.U64.zero(), word.U64{1, 0}}
  {word.U128.is_lt(Reward.sum(64n), most) == True{} : Bool}

# The difficulty of a block is 1 at the least, whatever its height and
# its parent's time: no block is worth nothing, so the chain of most work
# has no free blocks.
law diff_least:
  for +net: tx.Net
  for +height: word.U64
  for +time: word.U64
  -zero: word.U128 = word.U128{word.U64.zero(), word.U64.zero()}
  -work: word.U128 = block.Diff.work(block.Diff.at(net, height, time))
  {word.U128.is_lt(zero, work) == True{} : Bool}

# State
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

# What was set at an address is what is got there. Else an account would
# not hold what it was given.
law state_read:
  for +sets: List<&2, Put>
  for +addr: hash.Hash
  for +body: state.Entry
  -root: state.Tree = state.State.set(Tree.made(sets), addr, body)
  -Got: Type = Maybe<&2, state.Entry>
  {state.State.get(root, addr) == Some{body} : Got}

# A set at an address leaves what every other address holds. Else a Tx
# would take, or hide, the coin of an account that it does not name.
law state_keep:
  for +sets: List<&2, Put>
  for +addr: hash.Hash
  for +body: state.Entry
  for +other: hash.Hash
  -root: state.Tree = Tree.made(sets)
  -next: state.Tree = state.State.set(root, addr, body)
  -Got: Type = Maybe<&2, state.Entry>
  -differ: Type = {hash.Hash.same(addr, other) == False{} : Bool}
  -was: Got = state.State.get(root, other)
  (differ -> {state.State.get(next, other) == was : Got})

# Exec
# ----
#
# In each law here a Tx is valid after a state: its account is there with
# `key` and `coin` (payer), and Tx.apply gives the Book `left`, the state
# `after`, `why` and the work `rest` that it left (lands). `paid` is the
# state with the fee paid and the key that is next (in tx_failed kept, as
# a Tx leaves it: old, which says nothing of what it holds). A Tx that is
# not valid gives no state at all.

# A Tx whose body failed leaves the Book as it was, and of the state only
# the fee paid and the next key. Else a failed body could move coin.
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
  for +kept: hash.Hash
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
  -ran: Out = exec.Tx.apply(net, book, root, t, kept, high)
  -lands: Type = {ran == Done{land} : Out}
  -to: state.Entry = state.User{next, word.U64.sub(coin, fees)}
  -paid: state.Tree = state.Tree.kept(state.State.set(root, from, to))
  -fails: Type = {String.is_empty(why) == False{} : Bool}
  -Both: Type = vm.Vm & state.Tree
  (payer -> lands -> fails -> {(left, after) == (book, paid) : Both})

# A Tx whose body failed leaves no work: it spent all that it asked for,
# whatever the why. Else the work that a block's line spent would hang on
# where a body failed.
law tx_spent:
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
  for +kept: hash.Hash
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
  -ran: Out = exec.Tx.apply(net, book, root, t, kept, high)
  -lands: Type = {ran == Done{land} : Out}
  -fails: Type = {String.is_empty(why) == False{} : Bool}
  (payer -> lands -> fails -> {rest == 0n : Nat})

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
  for +kept: hash.Hash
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
  -opened: Type = {sign.Sign.open(s, digest) == kept : hash.Hash}
  -ran: Out = exec.Tx.apply(net, book, root, t, kept, high)
  -lands: Type = {ran == Done{land} : Out}
  -Signed: Type = Bool & hash.Hash
  (payer -> opened -> lands ->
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
  for +kept: hash.Hash
  for +left: vm.Vm
  for +after: state.Tree
  for +why: String
  for +rest: Nat
  -s: sign.Sign = sign.Sign{link}
  -t: tx.Tx = tx.Tx{from, next, fees, work, size, salt, body, s, name}
  -Out: Type = Result<&2, &2, String, exec.Land>
  -land: exec.Land = exec.Land{left, after, why, rest}
  -ran: Out = exec.Tx.apply(net, book, root, t, kept, high)
  -lands: Type = {ran == Done{land} : Out}
  (lands -> Nat.le(rest, word.U64.size(work)))

# A Tx grew the state by no more cells than its size pays, 16 bytes each,
# over its own bytes, whether its body ran or failed. Else space would be
# had for nothing.
law tx_grows:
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
  for +kept: hash.Hash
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
  -ran: Out = exec.Tx.apply(net, book, root, t, kept, high)
  -lands: Type = {ran == Done{land} : Out}
  -to: state.Entry = state.User{next, word.U64.sub(coin, fees)}
  -paid: state.Tree = state.State.set(root, from, to)
  -bytes: word.U64 = word.U64.from_nat(tx.Tx.bytes(t))
  -room: Nat = word.U64.size(word.U64.shrn(word.U64.sub(size, bytes), 4n))
  -most: Nat = Nat.add(state.Tree.size(paid), room)
  -fits: Type = {Nat.is_le(state.Tree.size(after), most) == True{} : Bool}
  (payer -> lands -> fits)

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
    case state.Leaf{kept, addr, body}:
      Entry.coin(body)
    case state.Node{kept, bit, zero, one}:
      word.U64.add(Tree.coin(zero), Tree.coin(one))

# A Tx makes no coin and destroys none: the state after it holds what the
# state before (one that sets made) held, less the fee (which the block
# gives to its miner), whatever its body did: Send, Inst on an address
# that had coin, a contract's main, or a failure. Else coin could be made
# from nothing.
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
  for +kept: hash.Hash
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
  -ran: Out = exec.Tx.apply(net, book, root, t, kept, high)
  -lands: Type = {ran == Done{land} : Out}
  -to: state.Entry = state.User{next, word.U64.sub(coin, fees)}
  -paid: state.Tree = state.State.set(root, from, to)
  -held: word.U64 = word.U64.add(Tree.coin(after), fees)
  (payer -> lands -> {held == Tree.coin(root) : word.U64})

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

# A sign: its cell (none, a kept one, or one born in a run), and its side.
type Sign is Data:
  Sign{cell: nanobend.Cell, side: Bool}

# v under the signs xs, the outermost first.
def Val.signs(xs: List<&2, Sign>, v: nanobend.Val) -> nanobend.Val:
  match xs:
    case Nil{}:
      v
    case Con{Sign{cell, x}, t}:
      nanobend.VInj{cell, x, Val.signs(t, v)}

# The type numbered t of the Book: none, if the Book has no such type
# (what is past its types in their table is no type of it).
def Book.form(+book: nanobend.Book, +t: U32) -> nanobend.Typ:
  in = U32.is_lt(t, nanobend.Book.types_len(book))
  Bool.pick(nanobend.Typ, in, nanobend.Book.type(book, t), nanobend.TNil{})

# Whether the value v has the type numbered t of the Book.
def Val.has(+book: nanobend.Book, v: nanobend.Val, +t: U32) -> Bool:
  match v:
    case nanobend.VOne{}:
      nanobend.Typ.is_top(Book.form(book, t))
    case nanobend.VNum{n}:
      nanobend.Typ.is_u64(Book.form(book, t))
    case nanobend.VTup{cell, a, b}:
      +form = Book.form(book, t)
      fst = Val.has(book, a, nanobend.Typ.a(form))
      snd = Val.has(book, b, nanobend.Typ.b(form))
      nanobend.Typ.is_and(form) && fst && snd
    case nanobend.VInj{cell, x, a}:
      +form = Book.form(book, t)
      to = Bool.pick(U32, x, nanobend.Typ.b(form), nanobend.Typ.a(form))
      nanobend.Typ.is_sum(form) && Val.has(book, a, to)

# A Book, or none.
def Kept() -> Type:
  Maybe<&2, nanobend.Book>

def Book.kept.if(
  r: Result<&2, &2, String, nanobend.Book>,
  next: nanobend.Book -> Kept()
) -> Kept():
  match r:
    case Fail{why}:
      None{}
    case Done{book}:
      next(book)

# The Book that the files `texts` make, each kept in turn: None if one is
# refused.
def Book.kept(texts: List<&2, String>, book: nanobend.Book) -> Kept():
  match texts:
    case Nil{}:
      Some{book}
    case Con{text, rest}:
      Book.kept.if(nanobend.Book.load(book, text), b => Book.kept(rest, b))

def Def.arg(d: nanobend.Def) -> U32:
  match d:
    case nanobend.Def{name, typ, arg, ret, code}:
      arg

def Def.ret(d: nanobend.Def) -> U32:
  match d:
    case nanobend.Def{name, typ, arg, ret, code}:
      ret

# What a run gives: its value and what it has left at hand, or why it failed.
def Ran() -> Type:
  Result<&2, &2, String, nanobend.Run>

# The sign that the node writes on a value by hand, it reads back, with
# the value under it. Else a contract's state, or an action, would not be
# read as it was written.
law sign_side:
  for v: nanobend.Val
  for s: Bool
  -r: Maybe<(Bool & nanobend.Val)> = Some{(s, v)}
  {nanobend.Val.side(nanobend.Val.sign(v, s)) == r
    : Maybe<(Bool & nanobend.Val)>}

# The pair that the node writes by hand, it reads back, with its two
# parts: for the same reason.
law pair_open:
  for a: nanobend.Val
  for b: nanobend.Val
  -r: Maybe<(nanobend.Val & nanobend.Val)> = Some{(a, b)}
  {nanobend.Val.open(nanobend.Val.pair(a, b)) == r
    : Maybe<(nanobend.Val & nanobend.Val)>}

# `$` has no cell (SPEC.md, section 5). The size is what a Tx pays for:
# a size that is not the one written there makes two nodes disagree on
# whether a Tx fits what it paid.
law size_one:
  {nanobend.Val.size(nanobend.VOne{}) == 0n : Nat}

# A number that is under no sign has no cell.
law size_num:
  for n: word.U64
  {nanobend.Val.size(nanobend.VNum{n}) == 0n : Nat}

# A pair is one cell, and its parts' cells.
law size_tup:
  for cell: nanobend.Cell
  for a: nanobend.Val
  for b: nanobend.Val
  -n: Nat = Nat.add(nanobend.Val.size(a), nanobend.Val.size(b))
  {nanobend.Val.size(nanobend.VTup{cell, a, b}) == 1n+n : Nat}

# 1 + k signs over `$` are k / 20 - 1 cells, whatever their sides, and
# none while k < 40: 20 signs are free, and 20 more over `$`, which has
# no number; then each 20 more take a cell.
law size_signs_one:
  for cell: nanobend.Cell
  for x: Bool
  for +xs: List<&2, Sign>
  -k: Nat = List.length(&2, Sign, xs)
  -v: nanobend.Val = nanobend.VInj{cell, x, Val.signs(xs, nanobend.VOne{})}
  {nanobend.Val.size(v) == Nat.sub(Nat.div(k, 20n), 1n) : Nat}

# 1 + k signs over a number are one cell more: the number's.
law size_signs_num:
  for cell: nanobend.Cell
  for x: Bool
  for +xs: List<&2, Sign>
  for +n: word.U64
  -k: Nat = List.length(&2, Sign, xs)
  -v: nanobend.Val = nanobend.VInj{cell, x, Val.signs(xs, nanobend.VNum{n})}
  {nanobend.Val.size(v) == 1n+Nat.div(k, 20n) : Nat}

# 1 + k signs over a pair are k / 20 cells more than the pair.
law size_signs_tup:
  for cell: nanobend.Cell
  for x: Bool
  for +xs: List<&2, Sign>
  for old: nanobend.Cell
  for +a: nanobend.Val
  for +b: nanobend.Val
  -k: Nat = List.length(&2, Sign, xs)
  -p: nanobend.Val = nanobend.VTup{old, a, b}
  -v: nanobend.Val = nanobend.VInj{cell, x, Val.signs(xs, p)}
  -n: Nat = Nat.add(nanobend.Val.size(a), nanobend.Val.size(b))
  {nanobend.Val.size(v) == 1n+Nat.add(Nat.div(k, 20n), n) : Nat}

# The bounded walk gives what the cells say: the room left after v's
# cells (Val.cells: a pair's cell, a sign's cell, a kept cell's count),
# exactly when they are no more than the room. A node weighs a state by
# this walk, so that a value that shares its parts without end costs it
# no more than what the Tx paid: a walk that said otherwise would take
# or refuse a Tx against the count.
law left_cells:
  for +v: nanobend.Val
  for +n: Nat
  {nanobend.Val.left(v, n) == nanobend.Nat.left(n, nanobend.Val.cells(v))
    : Maybe<&2, Nat>}

# Whether a sign's cell is there: a bare sign has none.
def Cell.there(c: nanobend.Cell) -> Bool:
  match c:
    case nanobend.CBare{}:
      False{}
    case nanobend.CKept{cells}:
      True{}
    case nanobend.CBorn{at}:
      True{}

# What a cell says of a value of n cells: a kept cell's count is n. A
# cell that is not kept counts nothing.
def Cell.says(c: nanobend.Cell, n: Nat) -> Data:
  match c:
    case nanobend.CBare{}:
      Unit
    case nanobend.CKept{cells}:
      {cells == n : Nat}
    case nanobend.CBorn{at}:
      Unit

# The marks of v are right: what its cells say of themselves is what its
# shape says (SPEC.md, section 5). A kept cell's count is the size of the
# pair, or of the sign, whose cell it is; a sign has a cell exactly where
# a run puts one (nanobend's Val.boxed: over a number, or over a full
# word, 20 signs since the last cell, 40 over `$`); and the parts of a
# pair, and what is under a sign, are right too.
def Val.right(v: nanobend.Val) -> Data:
  match v:
    case nanobend.VOne{}:
      Unit
    case nanobend.VNum{n}:
      Unit
    case nanobend.VTup{+c, +a, +b}:
      -size: Nat = nanobend.Val.size(nanobend.VTup{c, a, b})
      -parts: Data = +Sigma<Val.right(a), _ => Val.right(b)>
      +Sigma<Cell.says(c, size), _ => parts>
    case nanobend.VInj{+c, x, +a}:
      -size: Nat = nanobend.Val.size(nanobend.VInj{c, x, a})
      -cell: Data = {Cell.there(c) == nanobend.Val.boxed(a) : Bool}
      -rest: Data = +Sigma<Cell.says(c, size), _ => Val.right(a)>
      +Sigma<cell, _ => rest>

# The cells of a value whose marks are right, counted by its cells
# themselves (Val.cells), are its size. So what a node counts of a value
# without walking what is kept in it is what the value weighs: else a Tx
# would pay for fewer cells than it leaves in the state.
law right_size:
  for +v: nanobend.Val
  Val.right(v) ->
    {nanobend.Val.cells(v) == nanobend.Val.size(v) : Nat}

# A value kept has the size it had: a keep changes cells, and no shape.
law kept_size:
  for +v: nanobend.Val
  {nanobend.Val.size(nanobend.Val.kept(v)) == nanobend.Val.size(v) : Nat}

# A value whose marks are right, kept, has right marks: each count that
# the keep writes is the size of what it keeps, and no sign gains or
# loses its cell. Else what a contract keeps would weigh in the state
# otherwise than it did when its Tx paid for it.
law right_kept:
  for +v: nanobend.Val
  Val.right(v) -> Val.right(nanobend.Val.kept(v))

# What a hand makes has right marks, if its parts have: a hand's pair
# has no count (nanobend's Val.pair has no cell yet; vm's is born), and
# a hand puts a bare sign only over `$` or over a pair. Else a value that
# no run made (a hash, an action's answer, a main's argument) would
# enter a run or the state with marks that its size denies.
law right_pair:
  for a: nanobend.Val
  for b: nanobend.Val
  Val.right(a) -> Val.right(b) -> Val.right(nanobend.Val.pair(a, b))

# The pair that the node's hand bears inside a Tx.
law right_born:
  for at: Nat
  for a: nanobend.Val
  for b: nanobend.Val
  Val.right(a) -> Val.right(b) -> Val.right(vm.Val.pair(at, a, b))

# A hash's value.
law right_hash:
  for h: hash.Hash
  for +at: Nat
  Val.right(vm.Hash.val(h, at))

# An action's answer: the list of its numbers.
law right_data:
  for +numbs: List<&2, word.U64>
  for +at: Nat
  Val.right(vm.Data.val(numbs, at))

# The argument of a main that waits, if its contract's state and what
# the last step gave have right marks.
law right_arg:
  for self: hash.Hash
  for from: hash.Hash
  for n: word.U64
  for coin: word.U64
  for stat: nanobend.Val
  for wait: List<&2, exec.Call>
  for +at: Nat
  for rest: nanobend.Val
  -call: exec.Call = exec.Call{self, from, n, coin, stat}
  Val.right(stat) -> Val.right(rest) ->
    Val.right(exec.Call.arg(call <> wait, at, rest))

# A run keeps the marks right: a function called on a value whose marks
# are right gives, if its run ends, a value whose marks are right,
# whatever the function, its lay and the code that its Tx reached. A run
# puts a cell on a sign exactly where the size counts one, a pair that
# it bears has no count, and what it takes apart of a right value is
# right. Else a run could make a value that a node weighs for less than
# its size, and a Tx would pay for fewer cells than it leaves.
law right_run:
  for +f: nanobend.Fun
  for +n: nanobend.Lain
  for +lays: word.Tab<nanobend.Lain>
  for +code: word.Tab<nanobend.Coded>
  for +arg: nanobend.Val
  for +heat: nanobend.Heat
  for gave: nanobend.Val
  for last: nanobend.Heat
  -ran: Ran() = Done{nanobend.Run{gave, last}}
  -call: Ran() = nanobend.Fun.call(f, n, lays, code, arg, heat)
  -ends: Type = {call == ran : Ran()}
  Val.right(arg) -> ends -> Val.right(gave)

# The bounded walk gives what the size says, of a value whose marks are
# right: the room left after the cells that its shape says (SPEC.md,
# section 5), exactly when they are no more than the room. A run on such
# a value gives one (right_run), a keep keeps one (right_kept), and what
# a hand makes is one (right_pair to right_arg). Of such a value, a node
# that weighs by this walk weighs what the size says: else a Tx would
# leave more cells than it paid for.
law left_size:
  for +v: nanobend.Val
  for +n: Nat
  Val.right(v) ->
    {nanobend.Val.left(v, n) == nanobend.Nat.left(n, nanobend.Val.size(v))
      : Maybe<&2, Nat>}

# A run ends within its work: one that ends has left no more work than
# it was given. Else a body could run past what its Tx paid.
law work_bound:
  for +f: nanobend.Fun
  for +n: nanobend.Lain
  for +lays: word.Tab<nanobend.Lain>
  for +code: word.Tab<nanobend.Coded>
  for +arg: nanobend.Val
  for +heat: nanobend.Heat
  -call: Ran() = nanobend.Fun.call(f, n, lays, code, arg, heat)
  Run.within(call, nanobend.Heat.left(heat))

# What a run has at hand, with `more` more work to spend: that much more
# work left; the cells born, the hot pages, the cells paid and the
# stack's mark as they are.
def Heat.more(h: nanobend.Heat, +more: Nat) -> nanobend.Heat:
  match h:
    case nanobend.Heat{left, cells, hot, paid, mark}:
      nanobend.Heat{Nat.add(left, more), cells, hot, paid, mark}

# The work a run counts is its own: with more work to spend, a run that
# ended ends with the same value, and has that much more left. So "out of
# work" has one threshold, and what a run reports is what it did; else
# the limit that a sender writes would change what a body answers.
law work_own:
  for +f: nanobend.Fun
  for +n: nanobend.Lain
  for +lays: word.Tab<nanobend.Lain>
  for +code: word.Tab<nanobend.Coded>
  for +arg: nanobend.Val
  for +heat: nanobend.Heat
  for +more: Nat
  for gave: nanobend.Val
  for last: nanobend.Heat
  -ran: Ran() = Done{nanobend.Run{gave, last}}
  -got: Ran() = Done{nanobend.Run{gave, Heat.more(last, more)}}
  -ends: Type = {nanobend.Fun.call(f, n, lays, code, arg, heat) == ran : Ran()}
  -heat: nanobend.Heat = Heat.more(heat, more)
  -call: Ran() = nanobend.Fun.call(f, n, lays, code, arg, heat)
  ends -> {call == got : Ran()}

# The hot pages that a run has at hand.
def Heat.hot(h: nanobend.Heat) -> nanobend.Hot():
  match h:
    case nanobend.Heat{left, cells, hot, paid, mark}:
      hot

# A run that bears few cells enters no page: one that ends with under
# 2^11 cells born in its Tx (the far rule's window: a cell is fresh while
# fewer cells than that were born after it) leaves the hot pages as it
# found them. So no cold read was made. It does NOT say that no read was
# charged on a hot page, nor that the run pays no far price: that law,
# far_free (the same work left as the run with both far prices at 0), is
# not proved here.
law far_hot_pages:
  for +f: nanobend.Fun
  for +n: nanobend.Lain
  for +lays: word.Tab<nanobend.Lain>
  for +code: word.Tab<nanobend.Coded>
  for +arg: nanobend.Val
  for +heat: nanobend.Heat
  for gave: nanobend.Val
  for last: nanobend.Heat
  -ran: Ran() = Done{nanobend.Run{gave, last}}
  -ends: Type = {nanobend.Fun.call(f, n, lays, code, arg, heat) == ran : Ran()}
  -born: Nat = nanobend.Heat.cells(last)
  -near: Type = {Nat.is_lt(born, nanobend.WINDOW()) == True{} : Bool}
  ends -> near ->
    {Heat.hot(last) == Heat.hot(heat) : nanobend.Hot()}

# A checked program's value has its type: the function of an entry of a
# Book made of kept files, run on a value of its argument's type, gives,
# if its run ends, a value of its result's type. Else the node would read
# a state, or an action, that is not what its type says.
law value_typed:
  for texts: List<&2, String>
  for book: nanobend.Book
  for n: U32
  for lain: nanobend.Lain
  for lays: word.Tab<nanobend.Lain>
  for code: word.Tab<nanobend.Coded>
  for arg: nanobend.Val
  for heat: nanobend.Heat
  for gave: nanobend.Val
  for last: nanobend.Heat
  -d: nanobend.Def = nanobend.Book.def(book, n)
  -ran: Ran() = Done{nanobend.Run{gave, last}}
  -f: nanobend.Fun = nanobend.Def.fun(d)
  -call: Ran() = nanobend.Fun.call(f, lain, lays, code, arg, heat)
  -kept: Type = {Book.kept(texts, nanobend.Book.init()) == Some{book} : Kept()}
  -fits: Type = {Val.has(book, arg, Def.arg(d)) == True{} : Bool}
  -ends: Type = {call == ran : Ran()}
  kept -> fits -> ends -> {Val.has(book, gave, Def.ret(d)) == True{} : Bool}

# A kept file adds entries to the Book, and changes none: else a contract
# deployed could be replaced under those that name it.
law load_adds:
  for book: nanobend.Book
  for text: String
  for kept: nanobend.Book
  for n: U32
  -done: Result<&2, &2, String, nanobend.Book> = Done{kept}
  -load: Type = {nanobend.Book.load(book, text) == done
    : Result<&2, &2, String, nanobend.Book>}
  -old: Type = {U32.is_lt(n, nanobend.Book.size(book)) == True{} : Bool}
  load -> old -> {nanobend.Book.def(kept, n) == nanobend.Book.def(book, n)
    : nanobend.Def}

# A value that has a type of the Book has it under the Book that a kept
# file made of this one: a load changes no type that was there. Else a
# contract's state would stop being what its main's type says when
# another file is kept.
law typed_load:
  for book: nanobend.Book
  for text: String
  for kept: nanobend.Book
  for v: nanobend.Val
  for t: U32
  -done: Result<&2, &2, String, nanobend.Book> = Done{kept}
  -load: Type = {nanobend.Book.load(book, text) == done
    : Result<&2, &2, String, nanobend.Book>}
  -has: Type = {Val.has(book, v, t) == True{} : Bool}
  load -> has -> {Val.has(kept, v, t) == True{} : Bool}

# Chain
# -----

# Whether an entry is not a contract in the middle of its own run. Between
# two Txs every entry is so: Busy is what a contract is while its main runs.
def Entry.idle(e: Maybe<&2, state.Entry>) -> Bool:
  match e:
    case None{}:
      True{}
    case Some{state.User{key, coin}}:
      True{}
    case Some{state.Cont{coin, main, stat}}:
      True{}
    case Some{state.Busy{}}:
      False{}

# A block's reward and fees reach its miner: the state (one that sets
# made) with the miner's gain holds that much more coin; and no other
# address changes (state_keep). Else a miner would work for nothing, or a
# block would make more coin than its reward.
law mine_coin:
  for +sets: List<&2, Put>
  for +mine: hash.Hash
  for +more: word.U64
  -root: state.Tree = Tree.made(sets)
  -Got: Type = Maybe<&2, state.Entry>
  -was: Got = state.State.get(root, mine)
  -idle: Type = {Entry.idle(was) == True{} : Bool}
  -to: state.Entry = chain.Entry.gain(was, mine, more)
  -next: state.Tree = state.State.set(root, mine, to)
  -held: word.U64 = word.U64.add(Tree.coin(root), more)
  (idle -> {Tree.coin(next) == held : word.U64})

# Whether j is one of the k places from i on.
def Place.among(k: Nat, +i: U32, +j: U32) -> Bool:
  match k:
    case 0n:
      False{}
    case 1n+k:
      U32.is_eq(i, j) || Place.among(k, (i + 1 : U32), j)

# The best block is one of most work: of the k blocks from i on (NOWHERE
# is no block's place), none that is not known not valid has more work
# than the one that Chain.most picks. Else a node would stand on a line
# that less work made, and two nodes that know the same blocks could stay
# on two lines.
law most_work:
  for +k: Nat
  for +links: word.Tab<chain.Link>
  for +i: U32
  for +best: U32
  for +j: U32
  -most: U32 = chain.Chain.most(k, links, i, best)
  -none: chain.Link = chain.Link.none()
  -at: chain.Link = word.Tab.get(chain.Link, none, links, j)
  -top: chain.Link = word.Tab.get(chain.Link, none, links, most)
  -among: Type = {Place.among(k, i, j) == True{} : Bool}
  -free: Type = {Place.among(k, i, chain.NOWHERE()) == False{} : Bool}
  -good: Type = {chain.Link.bad(at) == False{} : Bool}
  -less: Bool = word.U128.is_lt(chain.Link.work(top), chain.Link.work(at))
  (among -> free -> good -> {less == False{} : Bool})

# The keys that the chain writes after a block, read back: the key of the
# Tx i is what the signature of the Tx i opens to (tx_signed's opened).
# It is a record's write, then its read: that Chain.add lays the keys
# where Chain.key reads them is not said here. Else the file could keep,
# for a Tx that no one signed, the key of its account.
law chain_keeps:
  for +net: tx.Net
  for +txns: List<&2, tx.Tx>
  for +i: Nat
  for +t: tx.Tx
  -keys: bytes.Bytes = chain.Txns.keys(txns, net, bytes.BNil{})
  -there: Type = {List.get(&2, tx.Tx, txns, i) == Some{t} : Maybe<&2, tx.Tx>}
  -opens: hash.Hash = sign.Sign.open(chain.Tx.sign(t), tx.Tx.digest(net, t))
  (there -> {chain.Keys.at(keys, i) == opens : hash.Hash})

# Net
# ---
#
# How two of our nodes talk is not the chain's rule: a breach of this law
# loses no coin, but a message.

def Laws.feed.one(
  r: net.Net & Maybe<&1, Char & bytes.Bytes>,
  rest: net.Net ->
    Maybe<&1, Char & bytes.Bytes> ->
    Maybe<&1, Char & bytes.Bytes>
) -> Maybe<&1, Char & bytes.Bytes>:
  match r:
    case (n, made):
      rest(n, made)

# Gives packets to a Net, the first first, each from `from` at `now`:
# what the last made whole (`made`, if there is none).
def Laws.feed(
  packets: List<&2, net.Sent>,
  n: net.Net,
  +now: word.U64,
  +from: net.Addr,
  made: Maybe<&1, Char & bytes.Bytes>
) -> Maybe<&1, Char & bytes.Bytes>:
  match packets:
    case Nil{}:
      made
    case net.Sent{to, data} <> packets:
      Laws.feed.one(
        net.Net.recv(n, from, data),
        n => made => Laws.feed(packets, n, now, from, made)
      )

def Laws.sent(r: net.Net & List<&2, net.Sent>) -> List<&2, net.Sent>:
  match r:
    case (n, sent):
      sent

# A message cut in packets and joined is the message: what one node sends
# to another, of 32 packets at the most and of a kind that is a byte, the
# other makes whole from its packets, if the sender is a peer of its that
# proved its address (a message of more than one packet is taken from no
# other), whatever the two nodes' secrets, the addresses and the clock.
# Else nodes would not hear each other.
law net_whole:
  for +mine: hash.Hash
  for +yours: hash.Hash
  for +to: net.Addr
  for +from: net.Addr
  for +kind: word.Byte
  for +data: bytes.Bytes
  for +now: word.U64
  -k: Char = Chr{word.Byte.to_u32(kind)}
  -sender: net.Net = net.Net.send(net.Net.init(mine), to, k, data)
  -packets: List<&2, net.Sent> = Laws.sent(net.Net.flush(sender))
  -Made: Type = Maybe<&1, Char & bytes.Bytes>
  -hears: net.Net = net.Net.meet(net.Net.init(yours), now, from)
  -made: Made = Laws.feed(packets, hears, now, from, None{})
  -most: Nat = Nat.mul(32n, net.CHUNK())
  -fits: Type = {Nat.is_le(bytes.Bytes.size(data), most) == True{} : Bool}
  (fits -> {made == Some{(k, data)} : Made})

# Node
# ----
#
# Which Txs a node holds in its pool is not the chain's rule: a breach of
# this law loses no coin, but a place in the pool.

# Whether each Tx of a pool, from its place `at` on, can land after the
# best block and the Txs before it.
def Laws.lands(pool: List<&2, node.Pend>, +n: node.Node, +at: Nat) -> Bool:
  match pool:
    case Nil{}:
      True{}
    case w <> pool:
      takes = Maybe.is_none(&2, String, node.Pool.takes(n, w, at))
      takes && Laws.lands(pool, n, 1n+at)

# The pool holds only Txs that can land: after the best block changed and
# the pool followed, each Tx of the pool has its account's key after
# those before it, and its account can pay their fees and its own. Else a
# Tx would wait for a block that can never take it, in the place of one
# that can. The pool was no longer than POOL_SIZE, as Node.tx and
# Node.fill.back keep it: the fill asks Pool.takes of its first POOL_SIZE
# only, so of a longer one it is false (1,026 Txs of one account, the
# last two of one key).
law pool_lands:
  for +n: node.Node
  for +was: U32
  -size: Nat = List.length(&2, node.Pend, node.Node.get.pool(n))
  -small: Type = {Nat.is_le(size, node.POOL_SIZE()) == True{} : Bool}
  -after: node.Node = node.Node.fill(n, was)
  -pool: List<&2, node.Pend> = node.Node.get.pool(after)
  (small -> {Laws.lands(pool, after, 0n) == True{} : Bool})

# A Tx that joins a pool that held only Txs that can land leaves it so,
# whatever the read of the bytes gave: no Tx, one that the pool has and
# may tell again, one that it refuses, one that joins, or one for which a
# full pool gives another up. Each Tx of the pool still has its account's
# key after those before it, and its account can pay their fees and its
# own. Else a Tx would wait for a block that can never take it, in the
# place of one that can.
law pool_joins:
  for +n: node.Node
  for +data: bytes.Bytes
  for +from: Maybe<&2, net.Addr>
  for read: Result<&2, &2, String, node.Pend> & Maybe<&2, Nat>
  -before: Type = {Laws.lands(node.Node.get.pool(n), n, 0n) == True{} : Bool}
  -took: node.Node & Bool = node.Node.tx.read(n, data, from, read)
  -after: node.Node = Pair.fst(node.Node, Bool, took)
  -pool: List<&2, node.Pend> = node.Node.get.pool(after)
  (before -> {Laws.lands(pool, after, 0n) == True{} : Bool})

# A head put on a peer's walk leaves the walk with that head's hash at its
# end, a head more, a block more, the head's time, and the head's work
# more. The next head is checked against the walk's height and last time:
# with another time an honest line's next head would be refused, or a
# line's work summed wrong, and two honest nodes would follow two lines.
law walk_grows:
  for +p: net.Peer
  for +hash: hash.Hash
  for +time: word.U64
  for +more: word.U128
  -q: net.Peer = node.Peer.head.push.put(p, hash, time, more)
  -H: Data = word.Tab<hash.Hash>
  -size: U32 = node.Peer.get.size(p)
  -line: H = word.Tab.set(hash.Hash, node.Peer.get.line(p), size, hash)
  -high: word.U64 = word.U64.add(node.Peer.get.high(p), word.U64.from_u32(1))
  -work: word.U128 = word.U128.add(node.Peer.get.work(p), more)
  {node.Peer.get.line(q) == line : H} &
  {node.Peer.get.size(q) == (size + 1 : U32) : U32} &
  {node.Peer.get.high(q) == high : word.U64} &
  {node.Peer.get.time(q) == time : word.U64} &
  {node.Peer.get.work(q) == work : word.U128}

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
