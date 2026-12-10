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
import ./post.bend as post
import ./wire.bend as wire
import ./exec.bend as exec
import ./chain.bend as chain
import ./net.bend as net
import ./node.bend as node
import ./http.bend as http
import ./kindelia.bend as kindelia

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

# The 32 bytes of a hash, read, are the hash, and none is left: Hash.bytes
# gives the bytes that the hash is pushed as, and two hashes have not the
# same 32 bytes. Else Hash.bytes could give the same bytes for every hash:
# every digest would be signed as one, and a Tx carrying the signature of
# another Tx of its account would land.
law bytes_read:
  for +h: hash.Hash
  -row: bytes.Bytes = bytes.Bytes.from_vec(32n, hash.Hash.bytes(h))
  -Result: Type = hash.Hash & bytes.Reader
  -result: Result = (h, bytes.Left{bytes.BNil{}})
  {hash.Reader.hash()(bytes.Left{row}) == result : Result}

# A hash hashed again is the hash of its 32 bytes: Hash.again, which takes
# the state straight from the hash's four numbers, is Hash.of of the bytes
# that the hash is pushed as. Else Hash.again could give the hash back:
# each link of a signature would be its own top, the signature would open
# to its key against any digest, and a Tx carrying the signature of another
# Tx of its account would land. Not said here: that Hash.of is SHA3-256,
# nor that a hash cannot be undone.
law again_hashes:
  for +h: hash.Hash
  -pushed: bytes.Bytes = hash.Bytes.push_hash(bytes.BNil{}, h)
  {hash.Hash.again(h) == hash.Hash.of(pushed) : hash.Hash}

# The hash that the bytes left make of a state of 50 numbers, as SHA3-256
# soaks them, 136 bytes a block. Four bytes are one number, mixed into the
# slot i; when the block's 34th slot is mixed, the 24 rounds turn the state
# and the next block starts at slot 0 (`left`: the slots that the block
# still lacks, less one). Under four bytes left, each is mixed at its own
# place, then the pads: 0x06 after the last byte, 0x80 at the block's last;
# the state turned once more gives its first 32 bytes.
def Laws.soak.end(
  data: bytes.Bytes, +i: U32, a: Array<U32>
) -> hash.Hash:
  match data:
    case bytes.BNil{}:
      hash.Hash.out(hash.Keccak.byte(hash.Keccak.byte(a, i, 6), 135, 128))
    case bytes.BCon{h, t}:
      a = hash.Keccak.byte(a, i, word.Byte.to_u32(h))
      Laws.soak.end(t, (i + 1 : U32), a)

def Laws.soak(
  data: bytes.Bytes, +left: Nat, +i: U32, a: Array<U32>
) -> hash.Hash:
  match data left:
    case bytes.BCon{b, bytes.BCon{c, bytes.BCon{d, bytes.BCon{e, t}}}} 0n:
      a = hash.Keccak.mix(a[33], 33, bytes.Bytes.u32(b, c, d, e))
      Laws.soak(t, 33n, 0, hash.Keccak.keccak(a))
    case bytes.BCon{b, bytes.BCon{c, bytes.BCon{d, bytes.BCon{e, t}}}} 1n+p:
      a = hash.Keccak.mix(a[i], i, bytes.Bytes.u32(b, c, d, e))
      Laws.soak(t, p, (i + 1 : U32), a)
    case data left:
      Laws.soak.end(data, (4 * i : U32), a)

# The hash of some bytes is what all of them, soaked from the state of
# zeros, make: no byte is left out, whatever their count. Else Hash.of could
# hash the first bytes alone: a Tx's digest would leave out its body, and
# the Tx that an account signed would land with another body. Trusted, not
# said: the 24 rounds are Keccak-f[1600] at every input: read, and one
# vector.
law hash_soaks:
  for +data: bytes.Bytes
  -zeros: Array<U32> = [0 : U32^6n]
  {hash.Hash.of(data) == Laws.soak(data, 33n, 0, zeros) : hash.Hash}

# The hash of no bytes is SHA3-256 of no bytes, a7ffc6f8 bf1ed766 51c14756
# a061d662 f580ff4d e43b49fa 82d80a4b 80f8434a: its 32 bytes as eight
# numbers, the low byte of each first. One vector: the 24 rounds run once,
# on the state of the two pads. Else a round could be wrong (a constant, a
# turn of a lane): the node's hashes would be no other node's. Trusted, not
# said: the 24 rounds are Keccak-f[1600] at every input: read, and one
# vector.
law hash_empty:
  -a: word.U64 = word.U64{4173791143, 1725374143}
  -b: word.U64 = word.U64{1447543121, 1658216864}
  -c: word.U64 = word.U64{1308590325, 4199103460}
  -d: word.U64 = word.U64{1259001986, 1245968512}
  {hash.Hash.of(bytes.BNil{}) == hash.Hash{a, b, c, d} : hash.Hash}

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

# The sum of a digest is the sum of its 32 bytes, each as a number. Else
# Hash.sum could say 4,080 of every digest: none would be refused for its
# sum, and who saw one signature could sign every digest whose bytes are
# each at least the signed one's, by hashing the links forward.
law sum_reads:
  for +digest: hash.Hash
  -row: word.Vec(word.Byte, 32n) = hash.Hash.bytes(digest)
  {sign.Hash.sum(digest) == sign.Hash.sum.go(32n, row) : Nat}

# A hash, hashed again k times.
def Laws.hashed(k: Nat, x: hash.Hash) -> hash.Hash:
  match k:
    case 0n:
      x
    case 1n+p:
      Laws.hashed(p, hash.Hash.again(x))

# The tops of n links under n bytes: each link hashed forward as many
# times as its byte lacks to 255.
def Laws.tops(
  n: Nat, link: word.Vec(hash.Hash, n), row: word.Vec(word.Byte, n)
) -> word.Vec(hash.Hash, n):
  match n:
    case 0n:
      Unit{}
    case 1n+p:
      (l, link) = link
      (d, row) = row
      lacks = Nat.sub(255n, word.Byte.to_nat(d))
      (Laws.hashed(lacks, l), Laws.tops(p, link, row))

# A signature is opened against its digest: Sign.open hashes each link
# forward as many times as the digest's byte at that place lacks to 255
# (Laws.tops, of n links and n bytes, by Laws.hashed: Hash.again that
# many times), and the key that a signature opens to is the hash of the
# 32 tops that this gives, in their order. Who holds a signature can
# hash each link further: by this law the tops then come out the same
# against a digest whose byte there is more by as much; and by
# sign_guard two rows of bytes of one sum, one nowhere under the other,
# are one row. That a signature is of its digest alone needs more,
# which no law says: that a link cannot be hashed backward and that two
# rows of tops have not one key (Hash.again, Hash.of: trust in
# SHA3-256). That two digests have not the same 32 bytes is bytes_read.
# Else Sign.open could hash each link
# 255 times whatever the digest (and Sign.make give the secret's parts):
# sign_opens would hold, and a Tx carrying the signature of another Tx
# of its account would open to the account's key and land. Not said
# here: what Sign.make and Sign.key give (sign_makes); that the digest
# is the Tx's, and that only a digest whose bytes sum to 4,080 is taken
# (tx_signed, sum_reads); that a hash cannot be undone, nor that
# Hash.again and Hash.of are SHA3-256 (again_hashes, hash_soaks and
# hash_empty: the loop and one vector; the 24 rounds are trusted).
law sign_steps:
  for +n: Nat
  for +link: word.Vec(hash.Hash, n)
  for +row: word.Vec(word.Byte, n)
  for +s: word.Vec(hash.Hash, 32n)
  for +digest: hash.Hash
  -H: Data = hash.Hash
  -V: Type = word.Vec(H, n)
  -W: Type = word.Vec(H, 32n)
  -steps: Type = {
    sign.Sign.open.go(n, link, row) == Laws.tops(n, link, row) : V
  }
  -tops: W = sign.Sign.open.go(32n, s, hash.Hash.bytes(digest))
  -key: H = hash.Hash.of(sign.Bytes.push_hashes(32n, bytes.BNil{}, tops))
  -opens: Type = {sign.Sign.open(sign.Sign{s}, digest) == key : H}
  steps & opens

# The part of a secret at the place i: the hash of the secret's 32 bytes
# and the byte i.
def Laws.part(secret: hash.Hash, i: U32) -> hash.Hash:
  seed = hash.Bytes.push_hash(bytes.BNil{}, secret)
  last = word.Byte.from_u32(i)
  hash.Hash.of(bytes.Bytes.push(seed, bytes.BCon{last, bytes.BNil{}}))

# The links that a secret makes of n bytes, from the place i: each part
# hashed as many times as its byte.
def Laws.links(
  n: Nat, +secret: hash.Hash, +i: U32, row: word.Vec(word.Byte, n)
) -> word.Vec(hash.Hash, n):
  match n:
    case 0n:
      Unit{}
    case 1n+p:
      (d, row) = row
      link = Laws.hashed(word.Byte.to_nat(d), Laws.part(secret, i))
      (link, Laws.links(p, secret, (i + 1 : U32), row))

# The n tops of a secret, from the place i: each part hashed 255 times.
def Laws.keys(n: Nat, +secret: hash.Hash, +i: U32) ->
  word.Vec(hash.Hash, n):
  match n:
    case 0n:
      Unit{}
    case 1n+p:
      top = Laws.hashed(255n, Laws.part(secret, i))
      (top, Laws.keys(p, secret, (i + 1 : U32)))

# What a secret makes. Its part at each of the 32 places is the hash of
# its 32 bytes and the place's byte (Laws.part); its key is the hash of
# the 32 parts, each hashed 255 times (Laws.keys), in their order; and
# its signature of a digest is the 32 parts, each hashed as many times as
# the digest's byte at its place (Laws.links). With sign_steps: opening
# hashes each link the rest of the way to 255. Else Sign.part could be
# blind to the secret: every secret would have one key and one signature
# of a digest, and a Tx signed by a stranger's secret would open to the
# account's key and land. Not said here: that a part, a link or a key
# cannot be undone (Hash.of, Hash.again: under no law), nor who holds a
# secret.
law sign_makes:
  for +n: Nat
  for +secret: hash.Hash
  for +i: U32
  for +row: word.Vec(word.Byte, n)
  for +digest: hash.Hash
  -H: Data = hash.Hash
  -V: Type = word.Vec(H, n)
  -W: Type = word.Vec(H, 32n)
  -links: Type = {
    sign.Sign.make.go(n, secret, i, row) == Laws.links(n, secret, i, row) : V
  }
  -tops: Type = {
    sign.Sign.key.go(n, secret, i) == Laws.keys(n, secret, i) : V
  }
  -made: W = sign.Sign.make.go(32n, secret, 0, hash.Hash.bytes(digest))
  -signs: Type = {
    sign.Sign.make(secret, digest) == sign.Sign{made} : sign.Sign
  }
  -all: W = sign.Sign.key.go(32n, secret, 0)
  -key: H = hash.Hash.of(sign.Bytes.push_hashes(32n, bytes.BNil{}, all))
  -keys: Type = {sign.Sign.key(secret) == key : H}
  (links & tops) & (signs & keys)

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

# The opt-in validator checks the claim after transaction execution and
# miner credit. A passing comparison binds both the tree and the Book.
law post_claim_sound:
  for +claim: hash.Hash
  for +root: state.Tree
  for +book: vm.Vm
  ({True{} == post.State.matches(claim, root, book) : Bool} ->
   {claim == post.State.commit(root, book) : hash.Hash})

# At the install step a failing candidate comparison preserves the entire
# parent chain, including its VM, independent of the install continuation.
law post_reject_atomic:
  for +c: chain.Chain
  for +l: chain.Link
  for +root: state.Tree
  for +book: vm.Vm
  for accepted: chain.Chain -> (chain.Chain & Bool)
  -claim: hash.Hash = wire.Block.claim(chain.Chain.bytes(c, chain.Link.lies(l)))
  -R: Type = chain.Chain & Bool
  ({False{} == post.State.matches(claim, root, book) : Bool} ->
   {(c, False{}) == chain.Chain.check.post(True{}, c, l, root, book, accepted) : R})

# The sizes of Txs added to `used` one by one, as Block.fits adds them: a
# sum of 64 bits.
def Txns.sizes(txns: List<&2, tx.Tx>, used: word.U64) -> word.U64:
  match txns:
    case Nil{}:
      used
    case tx.Tx{from, next, fees, work, +size, salt, body, sign, name} <> txns:
      Txns.sizes(txns, word.U64.add(used, size))

# Their work, added to `load` the same way.
def Txns.works(txns: List<&2, tx.Tx>, load: word.U64) -> word.U64:
  match txns:
    case Nil{}:
      load
    case tx.Tx{from, next, fees, +work, size, salt, body, sign, name} <> txns:
      Txns.works(txns, word.U64.add(load, work))

# The Txs of a block that is read (Block.fits, which the read alone
# calls) have sizes that sum to no more than 16,384 (2^14) bytes and work
# that sums to no more than 268,435,456 (2^28), as sums of 64 bits: a
# bound from above, on blocks read. That these are the bounds (a smaller
# room meets the law too), that a block the node builds is within them
# (the build has its own sums), and how many Txs a block holds are not
# said here.
law block_room:
  for +txns: List<&2, tx.Tx>
  -zero: word.U64 = word.U64.zero()
  -fits: Type = {block.Block.fits(txns, zero, zero) == True{} : Bool}
  -sum: word.U64 = Txns.sizes(txns, zero)
  -load: word.U64 = Txns.works(txns, zero)
  -room: Type = {word.U64.is_le(sum, word.U64{16384, 0}) == True{} : Bool}
  -light: Type = {
    word.U64.is_le(load, word.U64{268435456, 0}) == True{} : Bool
  }
  (fits -> (room & light))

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

# What an entry and a state weigh by their shape (SPEC.md, section 5):
# an account 4 cells, a contract 2 and its state's size; a leaf 4 and
# its entry's, a node 2 and its two sides'.
def Entry.weight(e: state.Entry) -> Nat:
  match e:
    case state.User{key, coin}:
      4n
    case state.Cont{coin, main, stat}:
      2n+nanobend.Val.size(stat)
    case state.Busy{}:
      0n

def Tree.weight(t: state.Tree) -> Nat:
  match t:
    case state.Void{}:
      0n
    case state.Leaf{age, addr, body}:
      4n+Entry.weight(body)
    case state.Node{age, bit, zero, one}:
      2n+Nat.add(Tree.weight(zero), Tree.weight(one))

# What the age of a leaf or of a node says of a tree of n cells: an old
# one's count is n. A new one counts nothing.
def Age.says(a: state.Age, n: Nat) -> Data:
  match a:
    case state.New{}:
      Unit
    case state.Old{cells}:
      {cells == n : Nat}

# The marks of an entry are right: those of a contract's state.
def Entry.right(e: state.Entry) -> Data:
  match e:
    case state.User{key, coin}:
      Unit
    case state.Cont{coin, main, stat}:
      Val.right(stat)
    case state.Busy{}:
      Unit

# The marks of a state are right: the count of each old leaf and of each
# old node is the weight of the tree at it, and the marks of each
# contract's state are right (Val.right).
def Tree.right(t: state.Tree) -> Data:
  match t:
    case state.Void{}:
      Unit
    case state.Leaf{+age, addr, +body}:
      -n: Nat = 4n+Entry.weight(body)
      +Sigma<Age.says(age, n), _ => Entry.right(body)>
    case state.Node{+age, bit, +zero, +one}:
      -n: Nat = 2n+Nat.add(Tree.weight(zero), Tree.weight(one))
      -sides: Data = +Sigma<Tree.right(zero), _ => Tree.right(one)>
      +Sigma<Age.says(age, n), _ => sides>

# A step of a chain, by chain.bend's own functions: a block given
# (Chain.take: Chain.add is the one of a block not read from the file), a
# block's bytes and keys laid in the file's map, the file's end moved
# past them, the state stood after the best valid block once the file is
# read (Chain.load.lead), the state stood after a block (Chain.stand),
# the two steps that a stand is made of: back to a block that keeps its
# state, and a block applied; and, by node.bend's own function, the
# block that a node's pool builds ahead of the chain (Node.pack, of any
# node, given the chain to hold: each unit of its pool that pays most is
# applied to the state that the chain stands on, and the chain is given
# what it left, Chain.built). And the three steps inside a take, a lead
# and a stand, between which they apply blocks: a block's link put in
# the tree (Chain.push, of a link that keeps no state yet, as a take
# makes it), the best block set (Chain.best), and a block and those
# after it marked bad (Chain.bad): so each chain that those pass
# through is one that the steps make.
type Move is Data:
  Take{data: bytes.Bytes, want: Bool, now: word.U64, file: Bool}
  Lay{data: bytes.Bytes, keys: bytes.Bytes}
  Past{size: Nat}
  Lead{}
  Stand{to: U32}
  Back{to: U32}
  Apply{place: U32}
  Pack{n: node.Node}
  Push{
    lies: word.U64,
    time: word.U64,
    pack: hash.Hash,
    hash: hash.Hash,
    height: word.U64,
    spent: word.U64,
    since: U32,
    work: word.U128,
    prev: U32,
    bad: Bool
  }
  Best{to: U32}
  Bad{place: U32}

def Chain.move(+net: tx.Net, +c: chain.Chain, m: Move) -> chain.Chain:
  match m:
    case Take{data, want, now, file}:
      r = chain.Chain.take(net, c, data, want, now, file)
      Pair.fst(chain.Chain, chain.Took, r)
    case Lay{data, keys}:
      chain.Chain.lay(c, data, keys)
    case Past{size}:
      chain.Chain.past(c, size)
    case Lead{}:
      Pair.fst(chain.Chain, Nat, chain.Chain.load.lead(net, (c, 0n)))
    case Stand{to}:
      Pair.fst(chain.Chain, Bool, chain.Chain.stand(net, c, to))
    case Back{to}:
      chain.Chain.back(c, to)
    case Apply{place}:
      Pair.fst(chain.Chain, Bool, chain.Chain.apply(net, c, place))
    case Pack{n}:
      node.Node.get.chain(node.Node.pack(node.Node.set.chain(n, c)))
    case Push{lies, time, pack, hash, height, spent, since, work, prev, bad}:
      l = {
        chain.Link{
          lies, time, pack, hash, height, spent, since, work, prev, bad, None{}
        } : chain.Link
      }
      Pair.fst(chain.Chain, U32, chain.Chain.push(c, l))
    case Best{to}:
      chain.Chain.best(c, to)
    case Bad{place}:
      chain.Chain.bad(c, place)

# The chain that the steps `moves` made, the last one first, from the
# chain of no block (Chain.init).
def Chain.made(+net: tx.Net, +book: vm.Vm, moves: List<&2, Move>) ->
  chain.Chain:
  match moves:
    case Nil{}:
      chain.Chain.init(book)
    case m <> moves:
      Chain.move(net, Chain.made(net, book, moves), m)

# Every state that a chain holds has right marks: the state that it
# stands on, and the state that each block of its tree keeps (a block
# that keeps none stands for the empty state), whatever steps made the
# chain from the chain of no block. The empty state's marks are right; a
# block's Txs in their order, each one valid, whether its body ran or
# failed, keep them right (every value that a body's run holds has right
# marks, and the keep at a Tx's end counts each new leaf and node as it
# weighs), and so do the reward and the fees put to the miner's entry
# and kept; a block that holds a Tx that is not valid is not valid, and
# leaves the state as it was; a stand back takes a state that a block
# kept, or the empty one; and the units of a node's pool, each Tx of
# them valid, applied ahead of the chain keep them right. It is said of
# the chains that these steps make: that a node holds no other chain is
# read in node.bend, and is not said here. Else a Tx could leave a
# value, or a count, that the next Tx's size denies.
law chain_right:
  for +net: tx.Net
  for +book: vm.Vm
  for +moves: List<&2, Move>
  for +place: U32
  -c: chain.Chain = Chain.made(net, book, moves)
  -kept: Maybe<&2, chain.Kept> = chain.Link.kept(chain.Chain.link(c, place))
  Tree.right(chain.Chain.state(c)) & Tree.right(chain.Kept.root(kept))

# Every Tx of a block that a chain applies pays for the cells that it
# leaves: from the state that a chain stands on, whatever steps made the
# chain from the chain of no block, and after any Txs of a block applied
# in their order as Chain.apply applies them (Txns.apply), a valid Tx
# leaves a state that weighs, by its shape (SPEC.md, section 5), no more
# than the state after the fee and the cells that the Tx's size pays, 16
# bytes each, over its own bytes, whether its body ran or failed. The
# size of a valid Tx covers its own bytes, so the room is what is left
# of the size over them, 16 bytes a cell, and never a wrap of the
# subtraction. The state's marks are right there (chain_right), so what
# the node counts is what the state weighs: its own walk of that state
# within n cells (Tree.left) leaves exactly n less what the state weighs
# by its shape, or nothing if the state weighs more; so the bound is not
# met by counting less. A Tx that lands has an account as its sender:
# with no entry there, or one that is no account, Tx.apply fails (the
# fee cannot be paid, and a block that holds the Tx is not valid), so no
# Tx lands there and the law leaves none out; the state after the fee is
# the one where that account holds its coin, read from the state, less
# the fee, under its next key. It is said of the chains that the steps
# make: that a node holds no other chain is read in node.bend, and is
# not said here; and it is a bound from above, not the exact count. Else
# space would be had for nothing.
law chain_pays:
  for +net: tx.Net
  for +start: vm.Vm
  for +moves: List<&2, Move>
  for +place: U32
  for +before: List<&2, tx.Tx>
  for +spent: word.U64
  for +book: vm.Vm
  for +root: state.Tree
  for +sum: word.U64
  for +used: word.U64
  for +said: List<&2, String>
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
  for +n: Nat
  -c: chain.Chain = Chain.made(net, start, moves)
  -A: Type = Maybe<&2, chain.After>
  -zero: word.U64 = word.U64.zero()
  -stood: state.Tree = chain.Chain.state(c)
  -held: vm.Vm = chain.Chain.book(c)
  -first: chain.After = chain.After{held, stood, zero, spent, Nil{}}
  -then: chain.After = chain.After{book, root, sum, used, said}
  -txns: A = chain.Txns.apply(before, c, place, 0n, net, high, first)
  -reached: Type = {txns == Some{then} : A}
  -s: sign.Sign = sign.Sign{link}
  -t: tx.Tx = tx.Tx{from, next, fees, work, size, salt, body, s, name}
  -got: Maybe<&2, state.Entry> = state.State.get(root, from)
  -sender: state.Entry = Maybe.default(&2, state.Entry, got, state.Busy{})
  -coin: word.U64 = Entry.coin(sender)
  -Out: Type = Result<&2, &2, String, exec.Land>
  -land: exec.Land = exec.Land{left, after, why, rest}
  -ran: Out = exec.Tx.apply(net, book, root, t, kept, high)
  -lands: Type = {ran == Done{land} : Out}
  -to: state.Entry = state.User{next, word.U64.sub(coin, fees)}
  -paid: state.Tree = state.State.set(root, from, to)
  -bytes: word.U64 = word.U64.from_nat(tx.Tx.bytes(t))
  -room: Nat = word.U64.size(word.U64.shrn(word.U64.sub(size, bytes), 4n))
  -most: Nat = Nat.add(Tree.weight(paid), room)
  -covers: Type = {word.U64.is_lt(size, bytes) == False{} : Bool}
  -fits: Type = {Nat.is_le(Tree.weight(after), most) == True{} : Bool}
  -Left: Type = Maybe<&2, Nat>
  -walk: Left = state.Tree.left(root, n)
  -exact: Type = {walk == nanobend.Nat.left(n, Tree.weight(root)) : Left}
  (reached -> (exact & (lands -> (covers & fits))))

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
# It is a record's write, then its read: that the chain lays the keys
# where Chain.key reads them is chain_lays. Else the file could keep,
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

# The chain lays the keys where it reads them: when Chain.add takes a
# block (it says Took), the key that the chain reads for the Tx i of that
# block (Chain.key) is what the signature of the Tx i opens to. The block
# goes to the file's end, its keys after it, and the rest of Chain.add
# (the best block named, the stand, the lead) keeps the two records and
# where the block lies. `apart`, a premise: the block and its keys are
# two records of the map (the low 32 bits of their places in the file
# differ). It is said of the chain as Chain.add leaves it. Not said here:
# that a later block keeps the two records; the keys of a chain read from
# a file; that Txns.apply gives the key i to the Tx i.
law chain_lays:
  for +net: tx.Net
  for +c: chain.Chain
  for +data: bytes.Bytes
  for +want: Bool
  for +now: word.U64
  for +i: Nat
  for +t: tx.Tx
  -end: word.U64 = chain.Chain.end(c)
  -past: word.U64 = word.U64.from_nat(Nat.add(8n, bytes.Bytes.size(data)))
  -added: chain.Chain & chain.Took = chain.Chain.add(net, c, data, want, now)
  -after: chain.Chain = Pair.fst(chain.Chain, chain.Took, added)
  -said: chain.Took = Pair.snd(chain.Chain, chain.Took, added)
  -place: U32 = chain.Chain.size(c)
  -took: Type = {said == chain.Took{} : chain.Took}
  -keys: U32 = word.U64.lo(word.U64.add(end, past))
  -apart: Type = {keys == word.U64.lo(end) : U32} -> Empty
  -txns: List<&2, tx.Tx> = chain.Block.txns(chain.Chain.block(after, place))
  -there: Type = {List.get(&2, tx.Tx, txns, i) == Some{t} : Maybe<&2, tx.Tx>}
  -opens: hash.Hash = sign.Sign.open(chain.Tx.sign(t), tx.Tx.digest(net, t))
  -key: hash.Hash = chain.Chain.key(after, place, i)
  (took -> apart -> there -> {key == opens : hash.Hash})

# The key that the chain gives a Tx: when Chain.add takes a block (it
# says Took) and the Tx i of that block is t, Txns.apply, at t with the
# index i on the chain that the add leaves, is its own step (Tx.apply,
# Txns.apply.go, then the Txs after t at i + 1) with the key that the
# signature of t opens to, whatever Txs come after t and whatever state
# comes before. `apart` is chain_lays' premise. It is said of the chain
# as Chain.add leaves it. Not said here: the chain inside Chain.add, when
# its lead applies the block; a later block; a chain read from a file;
# that the block read back is the one given.
law apply_opens:
  for +net: tx.Net
  for +c: chain.Chain
  for +data: bytes.Bytes
  for +want: Bool
  for +now: word.U64
  for +i: Nat
  for +t: tx.Tx
  for +rest: List<&2, tx.Tx>
  for +high: word.U64
  for +book: vm.Vm
  for +root: state.Tree
  for +sum: word.U64
  for +spent: word.U64
  for +whys: List<&2, String>
  -A: Type = chain.After
  -M: Type = Maybe<&2, chain.After>
  -end: word.U64 = chain.Chain.end(c)
  -past: word.U64 = word.U64.from_nat(Nat.add(8n, bytes.Bytes.size(data)))
  -added: chain.Chain & chain.Took = chain.Chain.add(net, c, data, want, now)
  -after: chain.Chain = Pair.fst(chain.Chain, chain.Took, added)
  -said: chain.Took = Pair.snd(chain.Chain, chain.Took, added)
  -place: U32 = chain.Chain.size(c)
  -took: Type = {said == chain.Took{} : chain.Took}
  -keys: U32 = word.U64.lo(word.U64.add(end, past))
  -apart: Type = {keys == word.U64.lo(end) : U32} -> Empty
  -txns: List<&2, tx.Tx> = chain.Block.txns(chain.Chain.block(after, place))
  -there: Type = {List.get(&2, tx.Tx, txns, i) == Some{t} : Maybe<&2, tx.Tx>}
  -opens: hash.Hash = sign.Sign.open(chain.Tx.sign(t), tx.Tx.digest(net, t))
  -d: A = chain.After{book, root, sum, spent, whys}
  -does: M = chain.Txns.apply(t <> rest, after, place, i, net, high, d)
  -land: Result<&2, &2, String, exec.Land> =
    exec.Tx.apply(net, book, root, t, opens, high)
  -went: M = chain.Txns.apply.go(d, tx.Tx.fees(t), tx.Tx.work(t), land)
  -next: A -> M = d => chain.Txns.apply(rest, after, place, 1n+i, net, high, d)
  -step: M = Maybe.bind(&2, chain.After, chain.After, went, next)
  (took -> apart -> there -> {does == step : M})

# The key that the chain gives a Tx, said of any chain (beside
# apply_opens, which is of the chain that Chain.add leaves): on any chain
# that reads, where the block of a place lies, bytes that read as a
# block, and after them, at the index i, the key written at i of that
# block's Txs if its Tx i is t (`kept`; Txns.keys: the two records are
# those that Chain.add.file lays), when the Tx i of the block at that
# place is t, Txns.apply, at t with the index i, is its own step
# (Tx.apply, Txns.apply.go, then the Txs after t at i + 1) with the key
# that the signature of t opens to, whatever Txs come after t and
# whatever state comes before. `kept` asks the key of the one Tx, not the
# whole keys record. As it stood before (the bytes read after the block
# are the keys written of its Txs), the premise `kept` of laws 50 and 51
# was false on the right client at a block of no Tx once a later block
# is laid (such a block writes no key, and the next block's bytes lie
# where its keys record is read); so the two laws said nothing of
# applying such a block again (a walk after a stand back). Now `kept` is
# what the Txs need: this law, of one Tx, asks one key; apply_signed, of
# a block, asks one of each of its Txs, and nothing of a block of no Tx
# (Laws.kept). That closes this fault of the statement, not the gap by
# which a forged Tx lands. Not said here: that the chain on which the
# lead of Chain.add applies a block is such a chain (the best block
# named, a stand back and the walk keep the two records: walk_keeps;
# that the lead is those steps on the chain laid: lemmas and reading,
# not a law), nor that Chain.apply starts at the index 0, at the block's
# own place, with that block's Txs (apply_signed); that a later
# block leaves the keys record (the file's end moved past the block alone
# lets the next block's bytes go over it); the keys record of a chain
# read from a file; that the two records are two (chain_lays' `apart`);
# that add.file lays the block's bytes.
law apply_reads:
  for +net: tx.Net
  for +c: chain.Chain
  for +place: U32
  for +data: bytes.Bytes
  for +b: block.Block
  for +i: Nat
  for +t: tx.Tx
  for +rest: List<&2, tx.Tx>
  for +high: word.U64
  for +book: vm.Vm
  for +root: state.Tree
  for +sum: word.U64
  for +spent: word.U64
  for +whys: List<&2, String>
  -A: Type = chain.After
  -M: Type = Maybe<&2, chain.After>
  -lies: word.U64 = chain.Link.lies(chain.Chain.link(c, place))
  -past: word.U64 = word.U64.from_nat(Nat.add(8n, bytes.Bytes.size(data)))
  -laid: bytes.Bytes = chain.Txns.keys(chain.Block.txns(b), net, bytes.BNil{})
  -after: bytes.Bytes = chain.Chain.bytes(c, word.U64.add(lies, past))
  -held: Type = {chain.Chain.bytes(c, lies) == data : bytes.Bytes}
  -has: Type = {
    List.get(&2, tx.Tx, chain.Block.txns(b), i) == Some{t} : Maybe<&2, tx.Tx>
  }
  -key: Type = {chain.Keys.at(after, i) == chain.Keys.at(laid, i) : hash.Hash}
  -kept: Type = has -> key
  -read: Type = {wire.Block.read(data) == Some{b} : Maybe<&2, block.Block>}
  -txns: List<&2, tx.Tx> = chain.Block.txns(chain.Chain.block(c, place))
  -there: Type = {List.get(&2, tx.Tx, txns, i) == Some{t} : Maybe<&2, tx.Tx>}
  -opens: hash.Hash = sign.Sign.open(chain.Tx.sign(t), tx.Tx.digest(net, t))
  -d: A = chain.After{book, root, sum, spent, whys}
  -does: M = chain.Txns.apply(t <> rest, c, place, i, net, high, d)
  -land: Result<&2, &2, String, exec.Land> =
    exec.Tx.apply(net, book, root, t, opens, high)
  -went: M = chain.Txns.apply.go(d, tx.Tx.fees(t), tx.Tx.work(t), land)
  -next: A -> M = d => chain.Txns.apply(rest, c, place, 1n+i, net, high, d)
  -step: M = Maybe.bind(&2, chain.After, chain.After, went, next)
  (held -> kept -> read -> there -> {does == step : M})

# What a block's Txs leave when each is applied, in order, with the key
# that its signature opens to: Txns.apply's own steps (Tx.apply,
# Txns.apply.go, then the Txs after), with that key where Txns.apply has
# the key that the chain reads for the Tx.
def Laws.signed(
  txns: List<&2, tx.Tx>, +net: tx.Net, +high: word.U64, d: chain.After
) -> Maybe<&2, chain.After>:
  match txns d:
    case Nil{} d:
      Some{d}
    case +t <> txns chain.After{+book, +root, sum, spent, whys}:
      opens = sign.Sign.open(chain.Tx.sign(t), tx.Tx.digest(net, t))
      land = exec.Tx.apply(net, book, root, t, opens, high)
      d = {chain.After{book, root, sum, spent, whys} : chain.After}
      do Maybe<&2, chain.After>:
        d : chain.After <- chain.Txns.apply.go(
          d, tx.Tx.fees(t), tx.Tx.work(t), land
        )
        Laws.signed(txns, net, high, d)

# The keys record that a chain reads for a block holds the key of each of
# the block's Txs: the key at i of the bytes read (`after`) is the key at
# i of the keys written of the block's Txs (`laid`), for the first of
# `txns` at the index i, the next at i + 1, and so on; of no Tx it asks
# nothing. It is apply_reads' premise of every Tx ("for every i and t, if
# the Tx i is t, the two keys at i are one") written as Data, one
# equation for each Tx: the checker lets a premise that is a function be
# used once in a proof (MintOx's measure, its test ka_t1: "consumed more
# than once"), and a block's Txs need one use each. PROOF.bend's
# Keys.kept_at ties the two wordings: where the Tx i of `txns` is t, this
# Data gives the equation at i past the index that it starts from.
def Laws.kept(
  txns: List<&2, tx.Tx>, +after: bytes.Bytes, +laid: bytes.Bytes, +i: Nat
) -> Data:
  match txns:
    case Nil{}:
      Unit
    case t <> txns:
      -read: hash.Hash = chain.Keys.at(after, i)
      -made: hash.Hash = chain.Keys.at(laid, i)
      -rest: Data = Laws.kept(txns, after, laid, 1n+i)
      +Sigma<{read == made : hash.Hash}, _ => rest>

# A block applied, said of any chain (apply_reads' chain): on any chain
# that reads, where the block of a place lies, bytes that read as a block
# b, and after them, for each Tx of b, the key written of it (Laws.kept:
# what the Txs need; the fault of the premise as it stood before is told
# at apply_reads: restating it closes that fault of the statement, not
# the gap by which a forged Tx lands), Chain.apply at that place is
# Chain.apply.go, at that place, of b and of what b's Txs leave
# when applied in order from the first, each with the key that its
# signature opens to (Laws.signed), from the state that the chain stands
# on, with no fees yet and the work spent up to the block before. What
# Chain.apply.go does with a block that this refuses is go_refuses, not
# this law. Not said here: that the chain on which the lead of Chain.add
# applies a block is such a chain (the best block named, a stand back
# and the walk keep the two records: walk_keeps; that the lead is those
# steps on the chain laid: lemmas and reading, not a law); that the
# state the chain stands on is the one that the block before left (the
# walk stands back at a kept block and applies in order: under no law);
# that the walk applies each place of its path; what Chain.apply.go does
# with what the Txs of a block that lands leave (Chain.apply.end, the
# reward and the fees: no equation; chain_right and chain_pays bound the
# marks and the weight of the state); that a later block leaves the keys
# record; the keys record of a chain read from a file; that the two
# records are two (chain_lays' `apart`); that a Tx landed or was refused
# (tx_signed is of one Tx.apply).
law apply_signed:
  for +net: tx.Net
  for +c: chain.Chain
  for +place: U32
  for +data: bytes.Bytes
  for +b: block.Block
  -lies: word.U64 = chain.Link.lies(chain.Chain.link(c, place))
  -past: word.U64 = word.U64.from_nat(Nat.add(8n, bytes.Bytes.size(data)))
  -laid: bytes.Bytes = chain.Txns.keys(chain.Block.txns(b), net, bytes.BNil{})
  -after: bytes.Bytes = chain.Chain.bytes(c, word.U64.add(lies, past))
  -held: Type = {chain.Chain.bytes(c, lies) == data : bytes.Bytes}
  -kept: Type = Laws.kept(chain.Block.txns(b), after, laid, 0n)
  -read: Type = {wire.Block.read(data) == Some{b} : Maybe<&2, block.Block>}
  -own: chain.Link = chain.Chain.link(c, place)
  -parent: chain.Link = chain.Chain.link(c, chain.Link.prev(own))
  -l: chain.Link = chain.Link.hold(own, chain.Link.since(parent))
  -high: word.U64 = chain.Link.high(l)
  -first: chain.After = chain.After{
    chain.Chain.book(c),
    chain.Chain.state(c),
    word.U64.zero(),
    chain.Link.spent(parent),
    Nil{}
  }
  -signed: Maybe<&2, chain.After> =
    Laws.signed(chain.Block.txns(b), net, high, first)
  -R: Type = chain.Chain & Bool
  -does: R = chain.Chain.apply(net, c, place)
  -goes: R = chain.Chain.apply.go(c, place, l, b, signed)
  (held -> kept -> read -> {does == goes : R})

# A block that its Txs refuse leaves the chain as it was: Chain.apply.go,
# given that the Txs left nothing, says False, and the chain that it
# leaves is the chain that it was given, field by field (the links, the
# best block, the block that the state stands after, the state, the Book,
# the file's map and its end), but for the note of the last block tried
# at that height (`near`: the place, the block, no reason). The law is
# of the chain's fields: it names no function of the client that writes
# them. With apply_signed: on a chain that reads a block's two records,
# Chain.apply of a block that Laws.signed refuses says False and leaves
# the state and the Book. Not said here: what Chain.apply.go does with a
# block whose Txs all land (Chain.apply.end); that Laws.signed refuses a
# block (a Tx whose signature does not open to its account's key:
# tx_signed is of one Tx.apply); that the walk stops at a block refused
# and marks it (Chain.walk, Chain.bad); that a later block leaves the
# keys record.
law go_refuses:
  for +links: word.Tab<chain.Link>
  for +size: U32
  for +index: chain.Index
  for +line: word.Tab<U32>
  for +best: U32
  for +at: U32
  for +ahead: Bool
  for +root: state.Tree
  for +book: vm.Vm
  for +origin: vm.Vm
  for +near: word.Tab<chain.Near>
  for +map: word.Tab<bytes.Bytes>
  for +end: word.U64
  for +place: U32
  for +l: chain.Link
  for +b: block.Block
  -C: Type = chain.Chain
  -c: C = chain.Chain{
    links, size, index, line, best, at, ahead, root, book, origin, near, map,
    end
  }
  -slot: U32 = (chain.Link.height(l) % chain.KEEP() : U32)
  -note: chain.Near = chain.Near{place, b, Nil{}}
  -noted: word.Tab<chain.Near> = word.Tab.set(chain.Near, near, slot, note)
  -left: C = chain.Chain{
    links, size, index, line, best, at, ahead, root, book, origin, noted, map,
    end
  }
  {chain.Chain.apply.go(c, place, l, b, None{}) == (left, False{}) : C & Bool}

# A block taken goes to the file's end, its keys after it, and the file's
# end moves past both: Chain.add.file, of a chain and a block to be kept,
# leaves the chain that it was given, field by field, but for the file:
# the map holds the block's bytes at the end and, 8 bytes and the block's
# bytes further, the keys that the client writes for the block's Txs
# (Txns.keys: chain_keeps); the end is 8 bytes, the block's bytes and the
# keys' bytes further. Else the next block taken would be laid over the
# keys of this one, and the chain would read, as the key of a Tx of this
# block, bytes that the next block's maker chose. The law is of the
# chain's fields. Not said here: that the rest of Chain.add (the best
# block named, the stand, the lead) leaves the file's end (read: none of
# them writes it; under no law); that a block laid at the end leaves
# every record that starts before the end (the map is keyed by the low
# 32 bits of a place in the file); that the keys of a block with no Tx,
# a record of no bytes, start where the next block is laid; that
# Chain.add hands this the block that it read.
law file_grows:
  for +links: word.Tab<chain.Link>
  for +size: U32
  for +index: chain.Index
  for +line: word.Tab<U32>
  for +best: U32
  for +at: U32
  for +ahead: Bool
  for +root: state.Tree
  for +book: vm.Vm
  for +origin: vm.Vm
  for +near: word.Tab<chain.Near>
  for +map: word.Tab<bytes.Bytes>
  for +end: word.U64
  for +place: U32
  for +net: tx.Net
  for +data: bytes.Bytes
  for +b: block.Block
  -C: Type = chain.Chain
  -B: Data = bytes.Bytes
  -c: C = chain.Chain{
    links, size, index, line, best, at, ahead, root, book, origin, near, map,
    end
  }
  -keys: B = chain.Txns.keys(chain.Block.txns(b), net, bytes.BNil{})
  -many: Nat = bytes.Bytes.size(data)
  -both: Nat = Nat.add(many, bytes.Bytes.size(keys))
  -there: word.U64 = word.U64.add(end, word.U64.from_nat(Nat.add(8n, many)))
  -past: word.U64 = word.U64.add(end, word.U64.from_nat(Nat.add(8n, both)))
  -held: word.Tab<B> = word.Tab.set(B, map, word.U64.lo(end), data)
  -laid: word.Tab<B> = word.Tab.set(B, held, word.U64.lo(there), keys)
  -left: C = chain.Chain{
    links, size, index, line, best, at, ahead, root, book, origin, near, laid,
    past
  }
  -does: C & U32 = chain.Chain.add.file((c, place), net, data, b, True{})
  {does == (left, place) : C & U32}

# The lead's steps keep the file: the best block named (Chain.best), then
# a stand back or none (Chain.back), then a walk of any path (Chain.walk:
# each block applied, the first not valid marked) leave every record of
# the file's map as it was, and every block lying where it lay. These are
# the steps of Chain.stand (Chain.stand.go is that expression: read, four
# lines of chain.bend); with no stand back and no path it is Chain.best
# alone. So a chain that reads a block's two records (apply_reads,
# apply_signed) still reads them after these steps, and at each of them.
# Not said here: that the lead of Chain.add is these steps on the chain
# that add.file laid (Chain.lead's turns: lemmas and reading); that a
# later block keeps the records (the map is keyed by the low 32 bits of
# the place in the file); the file's end and the chain's size, so where
# the next block is laid; the other fields of a block's link; the state.
law walk_keeps:
  for +net: tx.Net
  for +c: chain.Chain
  for +place: U32
  for +moved: Bool
  for +to: U32
  for +mid: List<&2, U32>
  for +j: U32
  for +y: word.U64
  -C: Type = chain.Chain
  -named: C = chain.Chain.best(c, place)
  -back: Unit -> C = u => chain.Chain.back(named, to)
  -stay: Unit -> C = u => named
  -stood: C = word.Bool.if(C, moved, back, stay)
  -walked: C = Pair.fst(C, Bool, chain.Chain.walk(mid, net, stood))
  -lay: word.U64 = chain.Link.lies(chain.Chain.link(c, j))
  -lies: word.U64 = chain.Link.lies(chain.Chain.link(walked, j))
  -was: bytes.Bytes = chain.Chain.bytes(c, y)
  {chain.Chain.bytes(walked, y) == was : bytes.Bytes} &
  {lies == lay : word.U64}

# The file of a chain: its map and its end.
def Laws.file(c: chain.Chain) -> word.Tab<bytes.Bytes> & word.U64:
  match c:
    case chain.Chain{
      links, size, index, line, best, at, ahead, root, book, origin, near,
      map, end
    }:
      (map, end)

# What Chain.add leaves of the file: when Chain.add takes a block (it
# says Took) whose bytes read as the block b, the file of the chain that
# it gives (Laws.file: the map and the end) is the one that
# Chain.add.file lays (file_grows' `laid` and `past`): the map of the
# chain given, with the block's bytes at its end and, 8 bytes and the
# block's bytes further, the keys that the client writes for b's Txs;
# the end 8 bytes, the block's bytes and the keys' bytes further. So the
# rest of Chain.add (the best block named, the stand, the lead) writes
# neither the map nor the end: file_grows left the end to reading. Else
# a step after the block is laid could move the end back: the next block
# taken would be laid over the keys of this one, and the chain would
# read, as the key of a Tx of this block, bytes that the next block's
# maker chose. In the proofs the end has its own family of lemmas
# (`_ends`: each step of the rest of Chain.add leaves the file's end),
# beside the map's (`_file`, under laws 47, 48 and 52). Not said here:
# that each older block lies where it lay (the links: walk_keeps says it
# of the lead's steps, add_keeps of the whole of Chain.add); a block not
# taken (add_keeps); anything of Chain.add when the bytes do not read as
# a block;
# that a block laid at the end leaves every record that starts before
# the end (the map is keyed by the low 32 bits of a place in the file);
# the keys of a block with no Tx, a record of no bytes.
law add_files:
  for +net: tx.Net
  for +c: chain.Chain
  for +data: bytes.Bytes
  for +want: Bool
  for +now: word.U64
  for +b: block.Block
  -C: Type = chain.Chain
  -B: Data = bytes.Bytes
  -F: Type = word.Tab<B> & word.U64
  -added: C & chain.Took = chain.Chain.add(net, c, data, want, now)
  -after: C = Pair.fst(C, chain.Took, added)
  -said: chain.Took = Pair.snd(C, chain.Took, added)
  -took: Type = {said == chain.Took{} : chain.Took}
  -read: Type = {wire.Block.read(data) == Some{b} : Maybe<&2, block.Block>}
  -map: word.Tab<B> = Pair.fst(word.Tab<B>, word.U64, Laws.file(c))
  -end: word.U64 = Pair.snd(word.Tab<B>, word.U64, Laws.file(c))
  -keys: B = chain.Txns.keys(chain.Block.txns(b), net, bytes.BNil{})
  -many: Nat = bytes.Bytes.size(data)
  -both: Nat = Nat.add(many, bytes.Bytes.size(keys))
  -there: word.U64 = word.U64.add(end, word.U64.from_nat(Nat.add(8n, many)))
  -past: word.U64 = word.U64.add(end, word.U64.from_nat(Nat.add(8n, both)))
  -held: word.Tab<B> = word.Tab.set(B, map, word.U64.lo(end), data)
  -laid: word.Tab<B> = word.Tab.set(B, held, word.U64.lo(there), keys)
  (took -> read -> {Laws.file(after) == (laid, past) : F})

# An add that takes no block (add_keeps): the chain that it gives is the
# chain given, field by field.
def Laws.same(+c: chain.Chain, +after: chain.Chain) -> Data:
  {after == c : chain.Chain}

# What an add leaves, by what it says (add_keeps). Took: the size is one
# more, and the block of the new place, the old size, lies at the old
# end of the file. Any other word: Laws.same.
def Laws.added(said: chain.Took, +c: chain.Chain, +after: chain.Chain) ->
  Data:
  match said:
    case chain.Took{}:
      -size: U32 = chain.Chain.size(c)
      -last: chain.Link = chain.Chain.link(after, size)
      -grows: Data = {chain.Chain.size(after) == (size + 1 : U32) : U32}
      -lies: Data = {chain.Link.lies(last) == chain.Chain.end(c) : word.U64}
      +Sigma<grows, _ => lies>
    case chain.Have{}:
      Laws.same(c, after)
    case chain.Lone{}:
      Laws.same(c, after)
    case chain.Pass{}:
      Laws.same(c, after)
    case chain.Soon{}:
      Laws.same(c, after)
    case chain.Void{}:
      Laws.same(c, after)

# What Chain.add keeps of where the blocks lie, whatever it says: over
# the whole of Chain.add, the block of every place but the chain's size
# lies in the file where it lay. If Chain.add does not say Took (Have,
# Lone, Pass, Soon, Void), the chain that it gives is the chain given
# (Laws.same, an equality of chains: the tree, the size, the line, the
# best block, the state that the chain stands on and where, the book,
# the file); if it says Took, the size is one more, and the block of the
# new place, the old size, lies at the old end of the file (Laws.added).
# The laws before say Chain.add only when it takes a block (laws 47, 48
# and 55: their premise `took`), and where a block lies only over the
# lead's steps (walk_keeps). Else an add that takes no block could move
# the end back, and the next block taken would be laid over the keys of
# an older one (add_files' fault by another arm); or bytes that are no
# block could empty the state that the chain stands on, or drop its best
# block; or an add could move an older block's place, and the chain
# would read there another block's bytes and keys. In the proofs the
# size has its own family of lemmas (`_sizes`), beside the end's
# (`_ends`) and the map's (`_file`). Not said here, all of a chain that
# takes a block (the equality is of the other five words alone): the
# other fields of a link (its time, its hashes, its height, its work,
# its parent; the bad mark, the work spent and the state kept, which the
# lead writes); the line, the best block and the state of the chain
# after; that a block laid at the end leaves every record that starts
# before the end (the map is keyed by the low 32 bits of a place in the
# file: add_files gives the map); a size past 2^32 - 1 (the sum wraps).
# And of any add: a chain read from a file (Chain.take with `file`
# False); and anything over more than one add: that every block ever
# taken keeps its place and its two records is no law yet.
law add_keeps:
  for +net: tx.Net
  for +c: chain.Chain
  for +data: bytes.Bytes
  for +want: Bool
  for +now: word.U64
  for +j: U32
  -C: Type = chain.Chain
  -added: C & chain.Took = chain.Chain.add(net, c, data, want, now)
  -after: C = Pair.fst(C, chain.Took, added)
  -said: chain.Took = Pair.snd(C, chain.Took, added)
  -lay: word.U64 = chain.Link.lies(chain.Chain.link(c, j))
  -lies: word.U64 = chain.Link.lies(chain.Chain.link(after, j))
  -other: Type = {chain.Chain.size(c) == j : U32} -> Empty
  (other -> {lies == lay : word.U64}) & Laws.added(said, c, after)

# The link of a block of the tree, less what the lead writes on it: the
# work that its line spent, the height from which that work holds, the
# bad mark and the state kept.
def Laws.block(l: chain.Link) -> chain.Link:
  match l:
    case chain.Link{
      lies, time, pack, hash, height, spent, since, work, prev, bad, kept
    }:
      chain.Link{
        lies, time, pack, hash, height, word.U64.zero(), 0, work, prev,
        False{}, None{}
      }

# The link of a block given, as its bytes and the chain say it
# (add_links): it lies at the file's end; its time is its head's, its
# two hashes the hash of its Txs that the head says and the head's own;
# its parent is the place of the block that the head names, or nowhere
# for a head that names none; its height is one more than the parent's,
# or zero with no parent; its work is the parent's and the work of the
# difficulty of that height after the parent's time (after the net's
# start with no parent); no work spent, no state kept; and it is bad as
# its parent is.
def Laws.link(net: tx.Net, +c: chain.Chain, +data: bytes.Bytes) -> chain.Link:
  match net:
    case tx.Net{+start, +level}:
      +home = {tx.Net{start, level} : tx.Net}
      +head = wire.Block.head(data)
      +prev = chain.Head.at(head, 0n)
      +free = chain.Hash.zero(prev)
      +p = Bool.pick(U32, free, chain.NOWHERE(), chain.Chain.find(c, prev))
      +first = U32.is_eq(p, chain.NOWHERE())
      +parent = chain.Chain.link(c, p)
      +next = word.U64.add(chain.Link.high(parent), word.U64.from_u32(1))
      +height = Bool.pick(word.U64, first, word.U64.zero(), next)
      +after = Bool.pick(word.U64, first, start, chain.Link.time(parent))
      +d = block.Diff.at(home, height, after)
      +work = word.U128.add(chain.Link.work(parent), block.Diff.work(d))
      chain.Link{
        chain.Chain.end(c), block.Head.time(head), chain.Head.at(head, 80n),
        block.Head.hash(head), height, word.U64.zero(), 0, work, p,
        chain.Link.bad(parent), None{}
      }

# A link that is the link x but for what the lead writes, and is bad if
# x is.
def Laws.kin(-l: chain.Link, -x: chain.Link) -> Type:
  -same: Type = {Laws.block(l) == Laws.block(x) : chain.Link}
  -was: Type = {chain.Link.bad(x) == True{} : Bool}
  -bad: Type = {chain.Link.bad(l) == True{} : Bool}
  same & (was -> bad)

# The link that a block taken gets is the block's. When Chain.add says
# Took, the link at the new place, the old size, is the one that the
# block's bytes and the chain given say (Laws.link: where it lies, its
# time, the hash of its Txs and its own, its height, its work and its
# parent's place), but for what the lead writes on a link (Laws.block:
# the work spent, the height from which it holds, the bad mark, the
# state kept); and if the parent is bad, the block is bad after the
# whole of Chain.add (Laws.kin). The next block's time and difficulty
# are checked against this link's time and height, the best block is
# picked by its work, and a line is walked by its parent's place: else a
# node could keep every block with the time zero or with the parent 0
# and pass every law before this one, and two honest nodes would take
# different blocks after it. In the proofs the links have their own
# family of lemmas (`_kin`: each step of the rest of Chain.add leaves
# each link the same but for the lead's four fields, and leaves a bad
# block bad), beside the map's (`_file`). Not said here: the same of the
# older blocks' links (the family gives it; no law says it); that a
# block is bad only if its parent is or one of its Txs fails (the lead
# marks; a good parent's block may be marked or not); the work spent,
# the height it holds from and the state kept; that the parent found is
# the block with that hash (Chain.find, the index); the line, the best
# block and the state of the chain after; a chain read from a file
# (Chain.take with `file` False); what the block's head must be for the
# block to be taken (Head.fits).
law add_links:
  for +net: tx.Net
  for +c: chain.Chain
  for +data: bytes.Bytes
  for +want: Bool
  for +now: word.U64
  -C: Type = chain.Chain
  -added: C & chain.Took = chain.Chain.add(net, c, data, want, now)
  -after: C = Pair.fst(C, chain.Took, added)
  -said: chain.Took = Pair.snd(C, chain.Took, added)
  -took: Type = {said == chain.Took{} : chain.Took}
  -last: chain.Link = chain.Chain.link(after, chain.Chain.size(c))
  (took -> Laws.kin(last, Laws.link(net, c, data)))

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

# Where the file starts: the chain of no block (Chain.init, of any Book)
# has its file's end at zero. Every chain that steps made starts from it
# (Chain.grown), and a block taken or a record loaded is laid at the end
# and moves it on (add_files, load_steps). Else a client could start the
# end at 2^32 - 1 (the judge's z4): no block could then be laid under
# 2^32, the premise `under` of made_signed would hold of no chain that
# took one, and laws 59 and 60 would say nothing of that node. Not said
# here: the map of that chain (a record is read only where a block's
# link says that it lies); that the end stays under 2^32 (`under`, still
# asked).
law file_starts:
  for +book: vm.Vm
  {chain.Chain.end(chain.Chain.init(book)) == word.U64.zero() : word.U64}

# A step that a node's chain takes (made_signed): a block's bytes given
# to Chain.add (with whether the block is wanted, and the clock); the
# Txs of a unit that a block being built takes: applied in their order
# to the Book and the state that the chain stands on, at the height of
# the block being built, what they left is kept (Chain.built), and if
# one of them is not valid the chain is as it was; the state stood after
# a block (Chain.stand); a record of the chain's file read at a start:
# its block's bytes and its Txs' keys laid at the file's end, the block
# taken as the file's own, and the end moved past the record if the
# chain took it (Chain.lay, Chain.take, Chain.past: kindelia.bend's
# reading, load_steps); and the state stood after the best valid block
# once the file is read (Chain.load.lead).
type Grow is Data:
  Add{data: bytes.Bytes, want: Bool, now: word.U64}
  Build{txs: List<&2, node.Pend>}
  Stood{to: U32}
  Load{data: bytes.Bytes, keys: bytes.Bytes, now: word.U64}
  Led{}

# The height of the block that a chain's node builds: one over its best
# block's, 0 with no block (Node.height's own lines, of a chain).
def Laws.high(+c: chain.Chain) -> word.U64:
  +best = chain.Chain.tip(c)
  high = chain.Link.high(chain.Chain.link(c, best))
  high = word.U64.add(high, word.U64{1, 0})
  Bool.pick(word.U64, U32.is_eq(best, chain.NOWHERE()), word.U64.zero(), high)

# The chain given what a unit's Txs left, or as it was.
def Laws.built(
  c: chain.Chain, land: Result<&2, &2, hash.Hash, exec.Land>
) -> chain.Chain:
  match land:
    case Fail{name}:
      c
    case Done{exec.Land{book, root, why, left}}:
      chain.Chain.built(c, book, root)

# The chain after a record of its file: past the record if the chain
# took its block (the end moved by the 8 bytes of its length and `size`
# bytes), else as the take left it.
def Laws.loaded(r: chain.Chain & chain.Took, size: Nat) -> chain.Chain:
  match r:
    case (c, chain.Took{}):
      chain.Chain.past(c, size)
    case (c, took):
      c

def Chain.grow(+net: tx.Net, +c: chain.Chain, g: Grow) -> chain.Chain:
  match g:
    case Add{data, want, now}:
      -T: Type = chain.Took
      Pair.fst(chain.Chain, T, chain.Chain.add(net, c, data, want, now))
    case Build{txs}:
      -L: Type = exec.Land
      first = {
        exec.Land{chain.Chain.book(c), chain.Chain.state(c), "", 0n} : L
      }
      Laws.built(c, node.Bid.land(txs, net, Laws.high(c), first))
    case Stood{to}:
      Pair.fst(chain.Chain, Bool, chain.Chain.stand(net, c, to))
    case Load{+data, +keys, now}:
      size = Nat.add(bytes.Bytes.size(data), bytes.Bytes.size(keys))
      laid = chain.Chain.lay(c, data, keys)
      took = chain.Chain.take(net, laid, data, True{}, now, False{})
      Laws.loaded(took, size)
    case Led{}:
      Pair.fst(chain.Chain, Nat, chain.Chain.load.lead(net, (c, 0n)))

# The chain that the steps made, the last one first, from the chain of
# no block (Chain.init).
def Chain.grown(+net: tx.Net, +book: vm.Vm, steps: List<&2, Grow>) ->
  chain.Chain:
  match steps:
    case Nil{}:
      chain.Chain.init(book)
    case g <> steps:
      Chain.grow(net, Chain.grown(net, book, steps), g)

# A block taken is laid under 2^32 (made_signed): the number of the
# slot of the file's end (its low 32 bits), 8, the block's bytes and its
# keys' bytes make no more than a number that 32 bits hold. An add that
# takes no block lays none.
def Laws.fits(
  said: chain.Took,
  +net: tx.Net,
  +end: word.U64,
  +data: bytes.Bytes,
  +most: U32
) -> Data:
  match said:
    case chain.Took{}:
      -K: Data = block.Block
      -read: Maybe<&2, K> = wire.Block.read(data)
      -b: K = Maybe.default(&2, K, read, chain.Block.none())
      -keys: bytes.Bytes =
        chain.Txns.keys(chain.Block.txns(b), net, bytes.BNil{})
      -both: Nat = Nat.add(bytes.Bytes.size(data), bytes.Bytes.size(keys))
      -slot: Nat = U32.to_nat(word.U64.lo(end))
      -sum: Nat = Nat.add(slot, Nat.add(8n, both))
      {Nat.is_le(sum, U32.to_nat(most)) == True{} : Bool}
    case chain.Have{}:
      Unit
    case chain.Lone{}:
      Unit
    case chain.Pass{}:
      Unit
    case chain.Soon{}:
      Unit
    case chain.Void{}:
      Unit

def Laws.fit(+net: tx.Net, +c: chain.Chain, g: Grow, +most: U32) -> Data:
  match g:
    case Add{+data, want, now}:
      -C: Type = chain.Chain
      -T: Type = chain.Took
      said = Pair.snd(C, T, chain.Chain.add(net, c, data, want, now))
      Laws.fits(said, net, chain.Chain.end(c), data, most)
    case Build{txs}:
      Unit
    case Stood{to}:
      Unit
    case Load{data, keys, now}:
      -slot: Nat = U32.to_nat(word.U64.lo(chain.Chain.end(c)))
      -both: Nat = Nat.add(bytes.Bytes.size(data), bytes.Bytes.size(keys))
      -sum: Nat = Nat.add(slot, Nat.add(8n, both))
      {Nat.is_le(sum, U32.to_nat(most)) == True{} : Bool}
    case Led{}:
      Unit

# Every block that the steps took was laid under 2^32 (Laws.fits), and
# every record that they loaded from a file, taken or not: the reading
# lays a record before the chain answers. For this to hold, a node's
# operator must believe that the chain's file ends under 2^32 bytes: the
# blocks themselves, once they fill 4 GB, make it false.
def Laws.under(
  +net: tx.Net, +book: vm.Vm, steps: List<&2, Grow>, +most: U32
) -> Data:
  match steps:
    case Nil{}:
      Unit
    case g <> steps:
      -c: chain.Chain = Chain.grown(net, book, steps)
      -rest: Data = Laws.under(net, book, steps, most)
      +Sigma<Laws.fit(net, c, g, most), _ => rest>

# The keys that a file gave for a block that the chain took are the keys
# that its Txs' signatures open to; of a record not taken, nothing.
def Laws.tells(
  said: chain.Took, +net: tx.Net, +data: bytes.Bytes, keys: bytes.Bytes
) -> Data:
  match said:
    case chain.Took{}:
      -K: Data = block.Block
      -read: Maybe<&2, K> = wire.Block.read(data)
      -b: K = Maybe.default(&2, K, read, chain.Block.none())
      -opens: bytes.Bytes =
        chain.Txns.keys(chain.Block.txns(b), net, bytes.BNil{})
      {keys == opens : bytes.Bytes}
    case chain.Have{}:
      Unit
    case chain.Lone{}:
      Unit
    case chain.Pass{}:
      Unit
    case chain.Soon{}:
      Unit
    case chain.Void{}:
      Unit

def Laws.told(+net: tx.Net, +c: chain.Chain, g: Grow) -> Data:
  match g:
    case Add{data, want, now}:
      Unit
    case Build{txs}:
      Unit
    case Stood{to}:
      Unit
    case Load{+data, +keys, now}:
      -C: Type = chain.Chain
      -T: Type = chain.Took
      laid = chain.Chain.lay(c, data, keys)
      took = chain.Chain.take(net, laid, data, True{}, now, False{})
      Laws.tells(Pair.snd(C, T, took), net, data, keys)
    case Led{}:
      Unit

# R2, a STATED TRUST: of every record that the steps loaded from a file
# and the chain took, the keys that the file gave are the ones that its
# block's Txs' signatures open to (Laws.tells). No law checks a file's
# keys: a chain read from a file believes them. For this to hold, a
# node's operator must believe that the chain's file is as his node
# wrote it: whoever can write that file makes it false.
def Laws.trusted(+net: tx.Net, +book: vm.Vm, steps: List<&2, Grow>) -> Data:
  match steps:
    case Nil{}:
      Unit
    case g <> steps:
      -c: chain.Chain = Chain.grown(net, book, steps)
      -rest: Data = Laws.trusted(net, book, steps)
      +Sigma<Laws.told(net, c, g), _ => rest>

# The end statement of the chain's keys. On every chain that the steps
# of a node make from the chain of no block (Chain.grown: Chain.add,
# whatever it says, Chain.built, Chain.stand, and a file's reading, its
# records loaded and its lead, in any order), at every
# place under the chain's size: the bytes that the chain reads where the
# block of the place lies read as a block b, the one that Chain.block
# gives; and Chain.apply at the place is Chain.apply.go of what b's Txs
# leave when each is applied, in order, from the state that the chain
# stands on, with the key that its own signature opens to (Laws.signed;
# tx_signed says who signed a Tx that lands with such a key). It joins
# the laws of the file and of the keys: the keys laid are those that the
# signatures open to (chain_keeps, chain_lays), an add keeps the file
# and where each block lies (file_grows, add_files, add_keeps,
# walk_keeps), a block applied reads its keys there (apply_signed),
# and, in PROOF.bend, a later block is laid past every older record
# (File.laid_keeps, Chain.add_reads).
# Its four premises:
# 1. The chain is made by those steps from Chain.init. A node that holds
#    such a chain holds one after every move (node_grows, node_stays),
#    and the chain that kindelia.bend reads from a file at a start is
#    one: a Load for each record, then the lead, Led (load_steps). That
#    Node.run gives Node.init the chain that it read is run_steps'
#    (`run`, `open`).
# 2. Every block taken, and every record loaded, was laid under 2^32
#    (Laws.under): it is said on the low 32 bits of the file's end, by
#    which the map is keyed; past it a record is laid over older ones.
# 3. R2 (a file's lying keys) is a STATED TRUST, named premise `trusted`
#    (Laws.trusted); refused by no law: of a record loaded and taken,
#    the keys that the file gave are the ones that its Txs' signatures
#    open to. A chain that loaded no record needs no trust.
# 4. The place is under the chain's size.
# Else a block applied again (a stand back, a new best line) could read,
# as the key of one of its Txs, bytes that a later block's maker chose.
# Not said here: that the state that the chain stands on when a block is
# applied is the one that its parent left, nor that the walk applies
# each block of its path once and in order (Chain.stand, Chain.walk:
# under no law); that a block with a Tx whose key is not its account's
# is refused (made_refuses says it of this chain, of a Tx that no user
# of its account signed);
# the work that a kept path costs (`each`, 520 x KEEP_WORK in
# `Chain.apply.end`) and a link's `spent`: under no law; by reading they
# choose only which states `Chain.hold` keeps (memory, and the time of a
# reorg), never a block's verdict nor the tip;
# the fields of a link but where it lies; a size past 2^32 - 1.
law made_signed:
  for +net: tx.Net
  for +book: vm.Vm
  for +steps: List<&2, Grow>
  for +most: U32
  for +place: U32
  -C: Type = chain.Chain
  -K: Data = block.Block
  -c: C = Chain.grown(net, book, steps)
  -under: Type = Laws.under(net, book, steps, most)
  -trusted: Type = Laws.trusted(net, book, steps)
  -has: Type = {True{} == U32.is_lt(place, chain.Chain.size(c)) : Bool}
  -lies: word.U64 = chain.Link.lies(chain.Chain.link(c, place))
  -data: bytes.Bytes = chain.Chain.bytes(c, lies)
  -b: K = chain.Chain.block(c, place)
  -read: Data = {wire.Block.read(data) == Some{b} : Maybe<&2, K>}
  -own: chain.Link = chain.Chain.link(c, place)
  -parent: chain.Link = chain.Chain.link(c, chain.Link.prev(own))
  -l: chain.Link = chain.Link.hold(own, chain.Link.since(parent))
  -high: word.U64 = chain.Link.high(l)
  -first: chain.After = chain.After{
    chain.Chain.book(c),
    chain.Chain.state(c),
    word.U64.zero(),
    chain.Link.spent(parent),
    Nil{}
  }
  -signed: Maybe<&2, chain.After> =
    Laws.signed(chain.Block.txns(b), net, high, first)
  -R: Type = chain.Chain & Bool
  -does: R = chain.Chain.apply(net, c, place)
  -goes: R = chain.Chain.apply.go(c, place, l, b, signed)
  (under -> trusted -> has -> read & {does == goes : R})

# The chain c with one note of a block tried set (made_refuses): field
# by field the chain, but for `near` at the slot.
def Laws.noted(c: chain.Chain, +slot: U32, +note: chain.Near) -> chain.Chain:
  match c:
    case chain.Chain{
      links, size, index, line, best, at, ahead, root, book, origin, near,
      map, end
    }:
      noted = word.Tab.set(chain.Near, near, slot, note)
      chain.Chain{
        links, size, index, line, best, at, ahead, root, book, origin, noted,
        map, end
      }

# The end statement of a block that a stranger's Tx refuses. On every
# chain that the steps of a node make from the chain of no block
# (made_signed's chain, under its four premises: the steps, every block
# taken and record loaded laid under 2^32, a file's keys trusted, the
# place under the chain's size), if the Txs
# of the block at the place are some Txs, then a Tx t, then the rest
# (`whole`); the Txs before t, applied in order from the state that the
# chain stands on, each with the key that its own signature opens to,
# all land (`lands`: Laws.signed leaves a state); and, in the state that
# they leave, the entry at t's account is no user's with a key that t's
# signature is of (`stranger`: the digest's sum fits and the signature
# opens to the key, tx_signed's words): then Chain.apply at the place
# says False, and leaves the chain field by field as it was, but for the
# note of the last block tried at that height (Laws.noted: the place,
# the block, no reason). It joins made_signed to PROOF.bend's lemma
# Chain.apply_refuses: such a chain reads its two records at the place,
# so what the lemma asks of the records is shown here, not asked.
# Not said here: that the state that the chain stands on when a block is
# applied is the one that its parent left, nor that the walk applies
# each place of its path once and in order (Chain.stand, Chain.walk:
# under no law); that the walk stops at a block refused and marks it
# (Chain.walk, Chain.bad), nor what Chain.add then says of the block;
# that a block is refused for a Tx that fails otherwise (a fee that its
# account cannot pay, a size below its bytes); a Tx after one that
# refuses the block; that a node holds no chain but one so made (premise
# 1 of made_signed: node_grows says it of Node.add, Node.pack and
# Node.fill; node_stays of every move; a start from a file is a Load for
# each record and the lead, load_steps); a size past 2^32 - 1.
law made_refuses:
  for +net: tx.Net
  for +book: vm.Vm
  for +steps: List<&2, Grow>
  for +most: U32
  for +place: U32
  for +before: List<&2, tx.Tx>
  for +from: hash.Hash
  for +next: hash.Hash
  for +fees: word.U64
  for +work: word.U64
  for +room: word.U64
  for +salt: word.U64
  for +body: bytes.Bytes
  for +link: word.Vec(hash.Hash, 32n)
  for +name: hash.Hash
  for +rest: List<&2, tx.Tx>
  for +book1: vm.Vm
  for +root1: state.Tree
  for +sum: word.U64
  for +spent: word.U64
  for +whys: List<&2, String>
  -C: Type = chain.Chain
  -A: Data = chain.After
  -c: C = Chain.grown(net, book, steps)
  -under: Type = Laws.under(net, book, steps, most)
  -trusted: Type = Laws.trusted(net, book, steps)
  -has: Type = {True{} == U32.is_lt(place, chain.Chain.size(c)) : Bool}
  -b: block.Block = chain.Chain.block(c, place)
  -own: chain.Link = chain.Chain.link(c, place)
  -parent: chain.Link = chain.Chain.link(c, chain.Link.prev(own))
  -l: chain.Link = chain.Link.hold(own, chain.Link.since(parent))
  -high: word.U64 = chain.Link.high(l)
  -first: A = chain.After{
    chain.Chain.book(c),
    chain.Chain.state(c),
    word.U64.zero(),
    chain.Link.spent(parent),
    Nil{}
  }
  -s: sign.Sign = sign.Sign{link}
  -t: tx.Tx = tx.Tx{from, next, fees, work, room, salt, body, s, name}
  -T: Type = List<&2, tx.Tx>
  -whole: Type = {
    chain.Block.txns(b) == List.append(&2, tx.Tx, before, t <> rest) : T
  }
  -d: A = chain.After{book1, root1, sum, spent, whys}
  -M: Type = Maybe<&2, A>
  -lands: Type = {Laws.signed(before, net, high, first) == Some{d} : M}
  -Got: Type = Maybe<&2, state.Entry>
  -digest: hash.Hash = tx.Tx.digest(net, t)
  -fits: Bool = Nat.is_eq(sign.Hash.sum(digest), sign.SIGN_SUM())
  -Signed: Type = Bool & hash.Hash
  -stranger: Type = (
    @key: hash.Hash ->
    @coin: word.U64 ->
    {state.State.get(root1, from) == Some{state.User{key, coin}} : Got} ->
    {(fits, sign.Sign.open(s, digest)) == (True{}, key) : Signed} ->
    Empty
  )
  -slot: U32 = (chain.Link.height(l) % chain.KEEP() : U32)
  -note: chain.Near = chain.Near{place, b, Nil{}}
  -left: C = Laws.noted(c, slot, note)
  -does: C & Bool = chain.Chain.apply(net, c, place)
  (under -> trusted -> has -> whole -> lands -> stranger ->
    {does == (left, False{}) : C & Bool})

# A node whose chain steps made (node_grows): there are steps by which
# its chain is the one made from the chain of no block of the book
# (Chain.grown), under the node's own net (its `home`).
def Laws.made(+n: node.Node, +book: vm.Vm) -> Data:
  -C: Type = chain.Chain
  -net: tx.Net = node.Node.get.home(n)
  -c: C = node.Node.get.chain(n)
  +Sigma<List<&2, Grow>, steps => {c == Chain.grown(net, book, steps) : C}>

# Premise 1 of made_signed, of the three node functions that give their
# node a chain. A node whose chain steps made (Laws.made), given a block
# (Node.add), after its pool's build (Node.pack), or after its best
# block changed (Node.fill), holds a chain that steps made, from the
# same book and under its own net: the steps before and, of Node.add,
# one Chain.add or two (the block given again, wanted, if a peer wants
# it); of Node.pack, one Chain.built for each unit that landed; of
# Node.fill, one Chain.stand and the Chain.built of the build that
# follows. So what Node.set.chain sets in its three places
# (Node.add.took, Node.pack.took, Node.fill.go) is no longer read: a
# node that sets there a chain that it cannot show to be so made is
# refused.
# Not said: which steps they are, only that there are some; that every
# block they took was laid under 2^32 (premise 2 of made_signed, still
# asked of them); that the node's other functions (Node.tx, Node.tick,
# Node.hear, Node.mined, Node.job and the rest) change the chain only by
# these three: that is READ in node.bend, not proved (the chain field is
# written only by Node.set.chain, called in those three places, and by
# the Node constructor, in Node.init and in the setters; no other file
# builds a Node), and a fourth writer passes this law; that those other
# functions keep the node's `home` (read: it has no setter); and that a
# node starts with such a chain: Node.init takes any chain, and one read
# from a file at a start (kindelia.bend) is so made only by this law's
# premise, which no law shows.
law node_grows:
  for +n: node.Node
  for +book: vm.Vm
  for +data: bytes.Bytes
  for +was: U32
  -N: Type = node.Node
  -made: Data = Laws.made(n, book)
  -added: N = Pair.fst(N, chain.Took, node.Node.add(n, data))
  -a: Type = Laws.made(added, book)
  -b: Type = Laws.made(node.Node.pack(n), book)
  -c: Type = Laws.made(node.Node.fill(n, was), book)
  (made -> (a & b & c))

# A move of a node: one of the steps of node.bend that kindelia.bend's
# loop and http.bend take with the node that they hold (node_stays): a
# hello sent to an address; a message heard, of a kind, from an address;
# a nonce that a miner found; the messages drained; a tick; a turn; the
# pool filled again after the best block changed; a Tx given; and the
# five fields that they set (the net, the clock, the acts to do, who
# mines, the `why`).
type Does is Data:
  Hello{addr: net.Addr, yours: word.U64, ask: Bool}
  Hear{kind: Char, from: net.Addr, data: bytes.Bytes}
  Mined{nonc: word.U64}
  Drain{}
  Tick{}
  Turn{}
  Fill{was: U32}
  Given{data: bytes.Bytes, from: Maybe<&2, net.Addr>}
  Nets{nets: net.Net}
  Clock{now: word.U64}
  Acts{todo: node.Todo}
  Miner{mine: Maybe<&2, hash.Hash>}
  Said{why: String}

# The node after a move.
def Laws.does(+n: node.Node, m: Does) -> node.Node:
  match m:
    case Hello{addr, yours, ask}:
      node.Node.hello(n, addr, yours, ask)
    case Hear{kind, from, data}:
      node.Node.hear(n, kind, from, data)
    case Mined{nonc}:
      node.Node.mined(n, nonc)
    case Drain{}:
      node.Node.drain(n)
    case Tick{}:
      node.Node.tick(n)
    case Turn{}:
      node.Node.turn(n)
    case Fill{was}:
      node.Node.fill(n, was)
    case Given{data, from}:
      Pair.fst(node.Node, Bool, node.Node.tx(n, data, from))
    case Nets{nets}:
      node.Node.set.net(n, nets)
    case Clock{now}:
      node.Node.set.now(n, now)
    case Acts{todo}:
      node.Node.set.todo(n, todo)
    case Miner{mine}:
      node.Node.set.mine(n, mine)
    case Said{why}:
      node.Node.set.why(n, why)

# Every move of a node keeps its home, and its chain one that steps made
# under it; and a node starts with the chain and the home that it is
# given. A node whose chain steps made under its own net (Laws.made: law
# 61's), after any move (Laws.does: a hello, a message heard, a nonce
# found, the drain, a tick, a turn, a fill, a Tx given, or one of the
# five fields set), holds a chain that steps made under its own net
# (`grown`), and its home is the home it had (`kept`). And the node
# that Node.init makes holds the chain given, whatever chain (`holds`),
# and the home given (`homed`); made with the chain of no block, its
# chain is one that steps made (`first`). Law 61 said the first of
# these of Node.add, Node.pack and Node.fill, the three functions that
# write the node's chain; that node.bend has no fourth writer was read.
# Here it is said of every function of node.bend that kindelia.bend and
# http.bend call with the node they hold. Else a step that no law names
# (a block mined, a message heard, the clock set) could keep the node's
# chain with the file's end moved back, and the next block taken would
# be laid over an older one's keys; or a start could keep another net
# as the node's home, and Txs signed for that net would land: a node
# that passes every law before this one. Not said here: that Node.run
# gives Node.init the chain that it read from the file (read: that chain
# is one that steps made, a Load for each record and the lead,
# load_steps, and Node.init holds the chain given); that a file's keys
# are the ones its Txs' signatures open to (R2: the premise `trusted` of
# made_signed, a stated trust); that http.bend changes
# the node by these moves alone (it holds the node: read; of
# kindelia.bend's start and loop, run_steps says it); which steps made
# the chain; what a move does to the node's other fields; the home of a
# node whose chain no steps made.
law node_stays:
  for +n: node.Node
  for +book: vm.Vm
  for +m: Does
  for +home: tx.Net
  for +c: chain.Chain
  for +nets: net.Net
  for +mine: Maybe<&2, hash.Hash>
  -N: Type = node.Node
  -after: N = Laws.does(n, m)
  -grown: Type = Laws.made(after, book)
  -kept: Type = {node.Node.get.home(after) == node.Node.get.home(n) : tx.Net}
  -new: N = node.Node.init(home, c, nets, mine)
  -holds: Type = {node.Node.get.chain(new) == c : chain.Chain}
  -homed: Type = {node.Node.get.home(new) == home : tx.Net}
  -none: N = node.Node.init(home, chain.Chain.init(book), nets, mine)
  -first: Type = Laws.made(none, book)
  (Laws.made(n, book) -> (grown & kept)) & (holds & (homed & first))

# The newest act that a node left to its loop, if any (a Todo keeps the
# last first).
def Laws.newest(t: node.Todo) -> Maybe<&2, node.Act>:
  match t:
    case node.Todo{Nil{}, dead}:
      None{}
    case node.Todo{a <> acts, dead}:
      Some{a}

# What a node hands its writer: when Node.add takes a block (it says
# Took), the newest act that the node left to its loop (Laws.newest) is
# a Keep of the bytes given and of the keys record that the node's chain
# reads for its newest block (Chain.keys, of the place under the chain's
# size). These are the two records that kindelia.bend's loop writes at
# the end of the chain's file, that a start reads back (load_steps) and
# that it believes (the premise `trusted` of made_signed). Every law
# before this one is of the chain that the node holds, none of what it
# leaves to be written. Else a node could hand its writer another
# block's keys, and after a start its chain would read, as the key of a
# Tx of that block, bytes that no signature of that Tx opened to (the
# judge's z5p). Not said here: that the keys record of the newest block
# is what its Txs' signatures open to (made_signed says it, of a chain
# that steps made and laid under 2^32); that the newest block is the
# one given (add_keeps: it lies at the old end, where add_files laid the
# bytes given); that the loop writes the Keep, whole, in the order
# asked, and nothing else at the file's end (run_steps names the arm
# that takes the acts; what the machine answers is not said); that no
# other function leaves a Keep (read: Keep is built only in Node.keep,
# called only in Node.add.keep); the acts under the newest one.
law node_hands:
  for +n: node.Node
  for +data: bytes.Bytes
  -N: Type = node.Node
  -A: Data = node.Act
  -added: N & chain.Took = node.Node.add(n, data)
  -after: N = Pair.fst(N, chain.Took, added)
  -said: chain.Took = Pair.snd(N, chain.Took, added)
  -took: Type = {said == chain.Took{} : chain.Took}
  -c: chain.Chain = node.Node.get.chain(after)
  -last: U32 = (chain.Chain.size(c) - 1 : U32)
  -keep: A = node.Keep{data, chain.Chain.keys(c, last)}
  -left: Maybe<&2, A> = Laws.newest(node.Node.get.todo(after))
  (took -> {left == Some{keep} : Maybe<&2, A>})

# The start
# ---------

# The reading of the chain's file at a start (kindelia.bend's
# Node.run.chain.*), in the laws' words. The steps of an arm that asks the
# file something, each written here as the arm does them: a record's
# length is asked;
def Laws.load.next(
  turns: Nat, +home: tx.Net, +now: word.U64, c: chain.Chain, whole: Nat,
  file: File
) -> IO(kindelia.Laid()):
  do IO<kindelia.Laid()>:
    size : File & Maybe<&2, bytes.Bytes> <-
      kindelia.Node.run.chain.read(file, 8)
    kindelia.Node.run.chain.size(
      home, now, c, whole, size,
      c => whole => file =>
        kindelia.Node.run.chain.next(turns, home, now, c, whole, file)
    )

# its block's bytes are asked;
def Laws.load.size(
  +home: tx.Net, +now: word.U64, c: chain.Chain, whole: Nat, file: File,
  size: word.U64, rest: chain.Chain -> Nat -> File -> IO(kindelia.Laid())
) -> IO(kindelia.Laid()):
  do IO<kindelia.Laid()>:
    data : File & Maybe<&2, bytes.Bytes> <-
      kindelia.Node.run.chain.many(file, size)
    kindelia.Node.run.chain.data(home, now, c, whole, data, rest)

# its Txs' keys are asked, as many bytes as the block says;
def Laws.load.data(
  +home: tx.Net, +now: word.U64, c: chain.Chain, whole: Nat, file: File,
  +data: bytes.Bytes, rest: chain.Chain -> Nat -> File -> IO(kindelia.Laid())
) -> IO(kindelia.Laid()):
  do IO<kindelia.Laid()>:
    keys : File & Maybe<&2, bytes.Bytes> <-
      kindelia.Node.run.chain.many(file, chain.Block.keys(data))
    kindelia.Node.run.chain.keys(home, now, c, whole, data, keys, rest)

# the file read from its first byte, with a turn for each 8 bytes and one,
# onto the chain of no block of the first Book;
def Laws.load.start(
  +home: tx.Net, +path: String, now: word.U64, +full: Nat, file: File
) -> IO(chain.Chain):
  turns = Nat.add(1n, Nat.div(full, 8n))
  c = chain.Chain.init(vm.Vm.init())
  do IO<chain.Chain>:
    l : kindelia.Laid() <-
      kindelia.Node.run.chain.next(turns, home, now, c, 0n, file)
    kindelia.Node.run.chain.laid(home, path, full, l)

# the file closed, once read;
def Laws.load.laid(
  +path: String, +full: Nat, file: File, r: chain.Chain & Nat
) -> IO(chain.Chain):
  do IO<chain.Chain>:
    File.close(file)
    kindelia.Node.run.chain.done(path, full, r)

# and the file cut where the reading ended, with a word.
def Laws.load.done(+path: String, +full: Nat, c: chain.Chain, +whole: Nat) ->
  IO(chain.Chain):
  do IO<chain.Chain>:
    said : Bool <- kindelia.Node.run.chain.cut(path, Nat.sub(full, whole))
    ok : Bool <-
      kindelia.Node.run.chain.short(path, whole, Nat.is_lt(whole, full))
    kindelia.Node.run.chain.end(c, path, ok)

# What the reading of the chain's file does to the chain: every arm of
# kindelia.bend's reading that holds the chain, said. The chain starts as
# the chain of no block (`start`, `none`: Chain.init). A record whose
# length, block or keys the file cuts short, or the turns' end, ends the
# reading with the chain as it is (`out`, `cut`, `short`, `lost`); else
# the chain goes on unchanged to the next question (`next`, `sized`,
# `some`). A record whole is laid at the file's end and its block taken,
# as the file's own and wanted (`whole`: Chain.lay, then Chain.take); if
# the chain took it, the end goes past the record and the reading goes on
# (`took`: Chain.past); any other answer ends the reading with the chain
# that the take left (`ends`). Once read, the state stands after the best
# valid block (`laid`: Chain.load.lead), and that chain is the one given
# back (`done`, `kept`). These are the steps Lay, Take, Past and Lead of
# Chain.made, on the chain of no block. Else the reading could change the
# chain between them: move the file's end back before the lead, and the
# next block taken would be laid over an older one's keys. Not said here:
# what the file answers (File.*, read, many: the machine's); that the
# chain read is the one given to Node.init (Node.run.start, read); that a
# record's keys are the ones its Txs' signatures open to (the take with
# `file` reads them from the file: trusted).
law load_steps:
  for +home: tx.Net
  for +now: word.U64
  for +path: String
  for +c: chain.Chain
  for +whole: Nat
  for +full: Nat
  for +turns: Nat
  for +size: Nat
  for +data: bytes.Bytes
  for +keys: bytes.Bytes
  for +long: bytes.Bytes
  for +bytes: U32
  for why: U32 & String
  for file: File
  for rest: chain.Chain -> Nat -> File -> IO(kindelia.Laid())
  -L: Type = kindelia.Laid()
  -C: Type = chain.Chain
  -B: Type = Maybe<&2, bytes.Bytes>
  -stop: IO(L) = IO.pure(L, (file, c, whole))
  -none: C = chain.Chain.init(vm.Vm.init())
  -n: word.U64 = word.U64.from_bytes(bytes.Bytes.vec(8n, long))
  -both: Nat = Nat.add(bytes.Bytes.size(data), bytes.Bytes.size(keys))
  -taken: C & chain.Took = chain.Chain.take(
    home, chain.Chain.lay(c, data, keys), data, True{}, now, False{}
  )
  -past: Nat = Nat.add(whole, Nat.add(8n, size))
  -led: C & Nat = chain.Chain.load.lead(home, (c, whole))
  -ends: chain.Took -> Type = t => {
    kindelia.Node.run.chain.took(whole, size, file, (c, t), rest) == stop
    : IO(L)
  }
  -out: Type = {
    kindelia.Node.run.chain.next(0n, home, now, c, whole, file) == stop
    : IO(L)
  }
  -next: Type = {
    kindelia.Node.run.chain.next(1n+turns, home, now, c, whole, file)
    == Laws.load.next(turns, home, now, c, whole, file) : IO(L)
  }
  -cut: Type = {
    kindelia.Node.run.chain.size(
      home, now, c, whole, (file, {None{} : B}), rest
    ) == stop : IO(L)
  }
  -sized: Type = {
    kindelia.Node.run.chain.size(
      home, now, c, whole, (file, {Some{long} : B}), rest
    ) == Laws.load.size(home, now, c, whole, file, n, rest) : IO(L)
  }
  -short: Type = {
    kindelia.Node.run.chain.data(
      home, now, c, whole, (file, {None{} : B}), rest
    ) == stop : IO(L)
  }
  -some: Type = {
    kindelia.Node.run.chain.data(
      home, now, c, whole, (file, {Some{data} : B}), rest
    ) == Laws.load.data(home, now, c, whole, file, data, rest) : IO(L)
  }
  -lost: Type = {
    kindelia.Node.run.chain.keys(
      home, now, c, whole, data, (file, {None{} : B}), rest
    ) == stop : IO(L)
  }
  -whole_: Type = {
    kindelia.Node.run.chain.keys(
      home, now, c, whole, data, (file, {Some{keys} : B}), rest
    ) == kindelia.Node.run.chain.took(whole, both, file, taken, rest)
    : IO(L)
  }
  -took: Type = {
    kindelia.Node.run.chain.took(whole, size, file, (c, chain.Took{}), rest)
    == rest(chain.Chain.past(c, size))(past)(file) : IO(L)
  }
  -start: Type = {
    kindelia.Node.run.chain.sized(home, path, now, (file, Done{bytes}))
    == Laws.load.start(home, path, now, U32.to_nat(bytes), file) : IO(C)
  }
  -first: Type = {
    kindelia.Node.run.chain.open(home, path, now, Fail{why})
    == kindelia.Node.run.chain.done(
      path, 0n, chain.Chain.load.lead(home, (none, 0n))
    ) : IO(C)
  }
  -laid: Type = {
    kindelia.Node.run.chain.laid(home, path, full, (file, c, whole))
    == Laws.load.laid(path, full, file, led) : IO(C)
  }
  -done: Type = {
    kindelia.Node.run.chain.done(path, full, (c, whole))
    == Laws.load.done(path, full, c, whole) : IO(C)
  }
  -kept: Type = {
    kindelia.Node.run.chain.end(c, path, True{}) == IO.pure(C, c) : IO(C)
  }
  out & next & cut & sized & short & some & lost & whole_ & took &
  ends(chain.Have{}) & ends(chain.Lone{}) & ends(chain.Pass{}) &
  ends(chain.Soon{}) & ends(chain.Void{}) &
  start & first & laid & done & kept

# The loop
# --------

# The node's start and loop (kindelia.bend's Node.run.*), in the laws'
# words. The steps of an arm that asks the machine something, each written
# here as the arm does them. The start: a hello to each peer given, the
# door of the explorer opened, the miner's address read and set (Miner);
def Laws.run.open(
  turns: Nat, +a: kindelia.Args, zero: word.U64, path: String, sock: Socket,
  +port: U32, n: node.Node
) -> IO(U32):
  +opts = kindelia.Args.opts(a)
  open = String.eq(kindelia.Opt.word(opts, "--open"), kindelia.ON())
  host = Bool.pick(String, open, "0.0.0.0", "127.0.0.1")
  do IO<U32>:
    n : node.Node <- kindelia.Node.run.peers(kindelia.Args.peer(a), n)
    door : Result<&1, &1, U32 & String, Listener> <- TCP.listen(host, port)
    door : Listener <- kindelia.Node.run.http(port, door)
    mine : Maybe<&2, hash.Hash> <-
      kindelia.Node.run.mine(kindelia.Opt.text(opts, "--mine"))
    kindelia.Node.run.start(
      turns, a, zero, path, sock, door, Laws.does(n, Miner{mine})
    )

# a peer given, then the peers after it;
def Laws.run.peers(+text: String, peers: List<&2, String>, n: node.Node) ->
  IO(node.Node):
  do IO<node.Node>:
    n : node.Node <- kindelia.Node.run.peer(n, text, net.Addr.read(text))
    kindelia.Node.run.peers(peers, n)

# the node's word of itself said, then the loop of the turns given, with
# the node `filled`;
def Laws.run.start(
  turns: Nat, +a: kindelia.Args, zero: word.U64, path: String, sock: Socket,
  door: Listener, +n: node.Node, filled: node.Node
) -> IO(U32):
  +opts = kindelia.Args.opts(a)
  +home = node.Node.get.home(n)
  threads = word.U64.lo(kindelia.Opt.numb(opts, "--threads"))
  level = U32.show(word.U64.lo(node.Net.level(home)))
  line = String.concat([
    "network ",
    word.U64.show(node.Net.start(home)),
    ":",
    level,
    ", ",
    word.U64.show(node.Node.height(n)),
    " blocks, UDP ",
    word.U64.show(kindelia.Opt.numb(opts, "--port")),
    ", explorer http://127.0.0.1:",
    word.U64.show(kindelia.Opt.numb(opts, "--http")),
    "/"
  ])
  nonc = {word.U64{0, word.U64.lo(node.Node.get.now(n))} : word.U64}
  depth = U32.log2(threads)
  web = {(door, Nil{}) : kindelia.Node.Web()}
  last = word.U64.zero()
  do IO<U32>:
    bytes.say(line)
    kindelia.Node.run.loop(
      turns, zero, path, depth, sock, web, filled, nonc, last
    )
    return 0

# a turn of the loop: the clock read, the turn, then the turns left, with
# the nonces tried counted on;
def Laws.run.loop(
  turns: Nat, +zero: word.U64, +path: String, +depth: Nat, sock: Socket,
  web: kindelia.Node.Web(), n: node.Node, +nonc: word.U64, last: word.U64
) -> IO(Unit):
  tried = Nat.mul(kindelia.Node.run.slice(), Nat.pow(2n, depth))
  next = word.U64.add(nonc, word.Nat.u64(tried))
  do IO<Unit>:
    now : word.U64 <- bytes.Time.ms(zero)
    kindelia.Node.run.turn(
      path, depth, sock, web, n, nonc, last, now,
      s => w => n => l =>
        kindelia.Node.run.loop(turns, zero, path, depth, s, w, n, next, l)
    )

# the packets that came taken, 256 at most, waiting for the first only if
# the node neither mines nor has a Tx left to ask for;
def Laws.run.turn(
  path: String, sock: Socket, web: kindelia.Node.Web(), last: word.U64,
  rest: Socket -> kindelia.Node.Web() -> node.Node -> word.U64 -> IO(Unit),
  +n: node.Node
) -> IO(Unit):
  busy = kindelia.Node.run.mines(n) || node.Node.left(n)
  wait = Bool.pick(U32, busy, 0, 20)
  do IO<Unit>:
    pumped : Socket & node.Node <-
      kindelia.Node.run.pump(256n, sock, n, wait)
    kindelia.Node.run.turn.web(path, web, last, rest, pumped)

# a packet asked of the socket;
def Laws.run.pump(left: Nat, sock: Socket, +n: node.Node, ms: U32) ->
  IO(Socket & node.Node):
  do IO<Socket & node.Node>:
    took : Socket & Maybe<&1, net.Addr & bytes.Bytes> <-
      net.Net.take(sock, ms)
    kindelia.Node.run.pump.one(
      n, took, s => n => kindelia.Node.run.pump(left, s, n, 0)
    )

# the explorer's connections served;
def Laws.run.web(
  path: String, sock: Socket, web: kindelia.Node.Web(), last: word.U64,
  rest: Socket -> kindelia.Node.Web() -> node.Node -> word.U64 -> IO(Unit),
  n: node.Node
) -> IO(Unit):
  do IO<Unit>:
    served : kindelia.Node.Web() & node.Node <-
      kindelia.Node.run.serve(web, n)
    kindelia.Node.run.turn.tick(path, sock, last, rest, served)

# what the node left to do, done;
def Laws.run.tick(
  path: String, sock: Socket, web: kindelia.Node.Web(), secs: word.U64,
  rest: Socket -> kindelia.Node.Web() -> node.Node -> word.U64 -> IO(Unit),
  n: node.Node
) -> IO(Unit):
  do IO<Unit>:
    flushed : Socket & node.Node <- kindelia.Node.run.flush(path, sock, n)
    kindelia.Node.run.turn.end(web, secs, rest, flushed)

# and its acts, the first first: a block to the file, a line said, a
# message sent; then the node ended if it said it is dead.
def Laws.run.flush(
  path: String, sock: Socket, acts: List<&2, node.Act>, +dead: String,
  n: node.Node
) -> IO(Socket & node.Node):
  do IO<Socket & node.Node>:
    sock : Socket <- kindelia.Node.run.acts(
      List.reverse(&2, node.Act, acts), path, sock
    )
    kindelia.Node.run.dead(dead, String.is_empty(dead))
    return (sock, n)

# the explorer's connections, each one's turn (http.bend's IO: it holds
# no node), then the requests that they read answered by the node, the
# first first (Http.answers: answers_stay);
def Laws.run.serve(
  door: Listener, conns: List<&1, http.Conn>, +n: node.Node
) -> IO(kindelia.Node.Web() & node.Node):
  +now = node.Node.get.now(n)
  do IO<kindelia.Node.Web() & node.Node>:
    gots : List<&1, http.Got> <- http.Http.serve.all(conns, now)
    kindelia.Node.run.serve.end(door, now, http.Http.answers(gots, n, Nil{}))

# and a connection taken, the node handed on.
def Laws.run.opened(
  door: Listener, now: word.U64, conns: List<&1, http.Conn>, n: node.Node
) -> IO(kindelia.Node.Web() & node.Node):
  do IO<kindelia.Node.Web() & node.Node>:
    open : kindelia.Node.Web() <- http.Http.serve.end(door, now, conns)
    return (open, n)

# the start: the clock's zero, the folder made, the network, the chain
# read from the folder's file (load_steps), the socket opened, the turns
# of the loop, and Node.run.open given that chain.
def Laws.run(turns: Nat, +a: kindelia.Args) -> IO(U32):
  do IO<U32>:
    +zero : word.U64 <- bytes.Time.zero()
    +opts : List<&2, kindelia.Opt> = kindelia.Args.opts(a)
    +dir : String = kindelia.Opt.word(opts, "--dir")
    http : U32 <- kindelia.Node.run.port(opts, "--http")
    made : Result<&1, &1, U32 & String, U32 & (String & String)> <-
      Process.run("mkdir", [dir], "", 64, 1000)
    +home : tx.Net <- kindelia.Node.network(a, zero)
    +now : word.U64 <- bytes.Time.ms(zero)
    +path : String = String.append(dir, "/blocks")
    secs : word.U64 = word.U64.div(now, word.U64{1000, 0})
    c : chain.Chain <- kindelia.Node.run.chain(home, path, secs)
    port : U32 <- kindelia.Node.run.port(opts, "--port")
    opened : Socket & net.Net <- net.Net.open(port)
    kindelia.Node.run.open(turns, a, zero, path, home, now, http, c, opened)

# What kindelia.bend's start and loop do to the node: every arm of
# Node.run.* that holds the node, said. Where an arm changes the node, it
# is by a move of node_stays (Laws.does), named in its equation: Node.run
# (Node.run.go, which Node.run calls with the turns) gives Node.run.open
# the chain that it read from the file (`run`: its own lines); the node
# is Node.init's, with the chain, the home and the net given, then its
# clock set (`open`: Clock); a hello to each peer given, in the net that
# the peer was put in (`put`: Nets, Hello); the miner set (Laws.run.open:
# Miner); the pool filled after the tip (`start`: Fill); each turn the
# clock set (`turn`: Clock), a nonce found (`mined`: Mined), each packet
# heard in the net that received it (`part`, `whole`, `heard`: Nets,
# Hear), the node's own turn (`served`: Turn), a tick when the second
# changed (`tick`: Tick), the messages drained (`flush`: Drain) and the
# acts taken (`done`: Acts). Every other equation says only that its arm
# hands the node on unchanged (`lone`, `each`, `peer`, `ends`, `loop`,
# `mine`, `idle`, `dry`, `pump`, `quiet`, `came`, `serve`, `end`), or
# ends the run and hands on none (`bad`, `none`, `full`). Else the loop
# could change the node between two moves: move the file's end back
# after a tick, and the next block taken would be laid over an older
# one's keys: a node that passes every law before this one. The
# explorer's requests meet the node in Http.answers alone (`serve`; the
# node is then handed on, `opened`): answers_stay says what they do to
# it; http.bend's IO holds no node. Not said
# here: what the machine answers (the clock, the socket,
# the file); the wallet's verbs.
law run_steps:
  for +n: node.Node
  for +a: kindelia.Args
  for +zero: word.U64
  for +path: String
  for +depth: Nat
  for +nonc: word.U64
  for +last: word.U64
  for +now: word.U64
  for +secs: word.U64
  for +turns: Nat
  for +left: Nat
  for +ms: U32
  for +port: U32
  for +home: tx.Net
  for +c: chain.Chain
  for +nets: net.Net
  for +from: net.Addr
  for +kind: Char
  for +data: bytes.Bytes
  for +found: word.U64
  for +text: String
  for +peers: List<&2, String>
  for +acts: List<&2, node.Act>
  for +dead: String
  for +p: net.Peer
  for +why: String
  for sock: Socket
  for door: Listener
  for conns: List<&1, http.Conn>
  for web: kindelia.Node.Web()
  for rest: Socket -> kindelia.Node.Web() -> node.Node -> word.U64 -> IO(Unit)
  for more: Socket -> node.Node -> IO(Socket & node.Node)
  -run: Type = {
    kindelia.Node.run.go(turns, a) == Laws.run(turns, a) : IO(U32)
  }
  -open: Type = {
    kindelia.Node.run.open(
      turns, a, zero, path, home, now, port, c, (sock, nets)
    )
    == Laws.run.open(
      turns, a, zero, path, sock, port,
      Laws.does(node.Node.init(home, c, nets, None{}), Clock{now})
    ) : IO(U32)
  }
  -lone: Type = {
    kindelia.Node.run.peers(Nil{}, n)
    == IO.pure(node.Node, n) : IO(node.Node)
  }
  -each: Type = {
    kindelia.Node.run.peers(text <> peers, n)
    == Laws.run.peers(text, peers, n) : IO(node.Node)
  }
  -bad: Type = {
    kindelia.Node.run.peer(n, text, Fail{why})
    == bytes.die(node.Node, why) : IO(node.Node)
  }
  -none: Type = {
    kindelia.Node.run.peer(n, text, Done{None{}})
    == bytes.die(node.Node, String.append("no such peer: ", text))
    : IO(node.Node)
  }
  -peer: Type = {
    kindelia.Node.run.peer(n, text, Done{Some{from}})
    == kindelia.Node.run.peer.put(
      n, text, from,
      net.Net.peer(node.Node.get.net(n), node.Node.get.now(n), from, True{})
    ) : IO(node.Node)
  }
  -full: Type = {
    kindelia.Node.run.peer.put(n, text, from, (nets, None{}))
    == bytes.die(node.Node, String.append("no place for the peer ", text))
    : IO(node.Node)
  }
  -put: Type = {
    kindelia.Node.run.peer.put(n, text, from, (nets, Some{p}))
    == IO.pure(
      node.Node,
      Laws.does(
        Laws.does(n, Nets{nets}), Hello{from, word.U64.zero(), True{}}
      )
    ) : IO(node.Node)
  }
  -start: Type = {
    kindelia.Node.run.start(turns, a, zero, path, sock, door, n)
    == Laws.run.start(
      turns, a, zero, path, sock, door, n,
      Laws.does(n, Fill{chain.Chain.tip(node.Node.get.chain(n))})
    ) : IO(U32)
  }
  -ends: Type = {
    kindelia.Node.run.loop(0n, zero, path, depth, sock, web, n, nonc, last)
    == Socket.close(sock) : IO(Unit)
  }
  -loop: Type = {
    kindelia.Node.run.loop(
      1n+turns, zero, path, depth, sock, web, n, nonc, last
    )
    == Laws.run.loop(turns, zero, path, depth, sock, web, n, nonc, last)
    : IO(Unit)
  }
  -turn: Type = {
    kindelia.Node.run.turn(path, depth, sock, web, n, nonc, last, now, rest)
    == Laws.run.turn(
      path, sock, web, last, rest,
      kindelia.Node.run.mine.go(depth, Laws.does(n, Clock{now}), nonc)
    ) : IO(Unit)
  }
  -mine: Type = {
    kindelia.Node.run.mine.go(depth, n, nonc)
    == word.Bool.if(
      node.Node, kindelia.Node.run.mines(n),
      u => kindelia.Node.run.mined(
        n,
        node.Job.mine.fork(
          depth, kindelia.Node.run.slice(), node.Node.get.job(n), nonc
        )
      ),
      u => n
    ) : node.Node
  }
  -idle: Type = {
    kindelia.Node.run.mined(n, None{})
    == n : node.Node
  }
  -mined: Type = {
    kindelia.Node.run.mined(n, Some{found})
    == Laws.does(n, Mined{found}) : node.Node
  }
  -dry: Type = {
    kindelia.Node.run.pump(0n, sock, n, ms)
    == IO.pure(Socket & node.Node, (sock, n)) : IO(Socket & node.Node)
  }
  -pump: Type = {
    kindelia.Node.run.pump(1n+left, sock, n, ms)
    == Laws.run.pump(left, sock, n, ms) : IO(Socket & node.Node)
  }
  -quiet: Type = {
    kindelia.Node.run.pump.one(n, (sock, None{}), more)
    == IO.pure(Socket & node.Node, (sock, n)) : IO(Socket & node.Node)
  }
  -came: Type = {
    kindelia.Node.run.pump.one(n, (sock, Some{(from, data)}), more)
    == more(sock)(
      kindelia.Node.run.hear(
        n, from, net.Net.recv(node.Node.get.net(n), from, data)
      )
    ) : IO(Socket & node.Node)
  }
  -part: Type = {
    kindelia.Node.run.hear(n, from, (nets, None{}))
    == Laws.does(n, Nets{nets}) : node.Node
  }
  -whole: Type = {
    kindelia.Node.run.hear(n, from, (nets, Some{(kind, data)}))
    == kindelia.Node.run.hear.go(Laws.does(n, Nets{nets}), from, (kind, data))
    : node.Node
  }
  -heard: Type = {
    kindelia.Node.run.hear.go(n, from, (kind, data))
    == Laws.does(n, Hear{kind, from, data}) : node.Node
  }
  -served: Type = {
    kindelia.Node.run.turn.web(path, web, last, rest, (sock, n))
    == Laws.run.web(path, sock, web, last, rest, Laws.does(n, Turn{}))
    : IO(Unit)
  }
  -serve: Type = {
    kindelia.Node.run.serve((door, conns), n)
    == Laws.run.serve(door, conns, n) : IO(kindelia.Node.Web() & node.Node)
  }
  -opened: Type = {
    kindelia.Node.run.serve.end(door, now, (n, conns))
    == Laws.run.opened(door, now, conns, n)
    : IO(kindelia.Node.Web() & node.Node)
  }
  -tick: Type = {
    kindelia.Node.run.turn.tick(path, sock, last, rest, (web, n))
    == Laws.run.tick(
      path, sock, web, node.Node.clock(n), rest,
      word.Bool.if(
        node.Node, word.U64.is_eq(node.Node.clock(n), last), u => n,
        u => Laws.does(n, Tick{})
      )
    ) : IO(Unit)
  }
  -flush: Type = {
    kindelia.Node.run.flush(path, sock, n)
    == kindelia.Node.run.flush.go(
      path, sock, Laws.does(n, Drain{}),
      node.Node.get.todo(Laws.does(n, Drain{}))
    ) : IO(Socket & node.Node)
  }
  -done: Type = {
    kindelia.Node.run.flush.go(path, sock, n, node.Todo{acts, dead})
    == Laws.run.flush(
      path, sock, acts, dead, Laws.does(n, Acts{node.Todo{Nil{}, ""}})
    ) : IO(Socket & node.Node)
  }
  -end: Type = {
    kindelia.Node.run.turn.end(web, secs, rest, (sock, n))
    == rest(sock)(web)(n)(secs) : IO(Unit)
  }
  run & open & lone & each & bad & none & peer & full & put & start & ends &
  loop &
  turn & mine & idle & mined & dry & pump & quiet & came & part & whole &
  heard & served & serve & opened & tick & flush & done & end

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

# A Tx of a pool is kept with the key that its signature opens to under
# the net `home`.
def Laws.opens(w: node.Pend, +home: tx.Net) -> Data:
  match w:
    case node.Pend{+t, key, used, late, told}:
      -digest: hash.Hash = tx.Tx.digest(home, t)
      {key == sign.Sign.open(chain.Tx.sign(t), digest) : hash.Hash}

# Each Tx of a pool is.
def Laws.opened(pool: List<&2, node.Pend>, +home: tx.Net) -> Data:
  match pool:
    case Nil{}:
      Unit
    case +w <> pool:
      +Sigma<Laws.opens(w, home), _ => Laws.opened(pool, home)>

# A Tx that a node reads from bytes given to it waits in the pool with
# the key that its signature opens to, under the node's net: the pool
# opens each signature that it is given, and keeps no other key for it.
# Else a Tx that its account never signed could land in a block that the
# node builds (a Tx kept with its account's key is asked no signature:
# tx_signed).
law pool_opens:
  for +n: node.Node
  for +data: bytes.Bytes
  for +w: node.Pend
  for +same: Maybe<&2, Nat>
  -Read: Type = Result<&2, &2, String, node.Pend> & Maybe<&2, Nat>
  -read: Type = {node.Pend.read(n, data) == (Done{w}, same) : Read}
  (read -> Laws.opens(w, node.Node.get.home(n)))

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

# The pool keeps each of its Txs with the key that its signature opens
# to: a Tx given joins so (Node.tx puts the Tx that its read gave, as the
# read gave it: pool_opens), and neither a Tx given nor a build
# (Node.pack) changes a Tx that waits or the key kept for it. The law is
# of Node.tx and Node.pack alone: the Txs that Node.fill takes back from
# blocks left are kept with the keys of the node's file (Chain.key),
# under no law. So that only a Tx its account signed lands in a block
# that the node builds is not said here.
law pool_opened:
  for +n: node.Node
  for +data: bytes.Bytes
  for +from: Maybe<&2, net.Addr>
  -N: Type = node.Node
  -before: Data = Laws.opened(node.Node.get.pool(n), node.Node.get.home(n))
  -given: N = Pair.fst(N, Bool, node.Node.tx(n, data, from))
  -built: N = node.Node.pack(n)
  -a: Type = Laws.opened(node.Node.get.pool(given), node.Node.get.home(given))
  -b: Type = Laws.opened(node.Node.get.pool(built), node.Node.get.home(built))
  (before -> (a & b))

# What a block being built counts of one more Tx: one Tx more, its work
# and its size (sums of 64 bits, a count of 32); its bytes and its mark
# are not counted.
def Laws.count(+d: node.Draft, +t: tx.Tx) -> node.Draft:
  node.Draft{
    bytes.BNil{},
    word.U64.add(node.Draft.work(d), tx.Tx.work(t)),
    word.U64.add(node.Draft.size(d), node.Tx.size(t)),
    (node.Draft.txns(d) + 1 : U32),
    False{}
  }

# What a block being built counts: itself, less its bytes and its mark.
def Laws.plain(+d: node.Draft) -> node.Draft:
  node.Draft{
    bytes.BNil{},
    node.Draft.work(d),
    node.Draft.size(d),
    node.Draft.txns(d),
    False{}
  }

# What the Txs of a pool that have a place in the block being built
# count.
def Laws.counts(pool: List<&2, node.Pend>) -> node.Draft:
  match pool:
    case Nil{}:
      node.Draft{bytes.BNil{}, word.U64.zero(), word.U64.zero(), 0, False{}}
    case +w <> pool:
      +rest = Laws.counts(pool)
      free = U32.is_eq(node.Pend.used(w), 0)
      Bool.pick(node.Draft, free, rest, Laws.count(rest, node.Pend.tx(w)))

# How many Txs of a pool have no place in it.
def Laws.waits(pool: List<&2, node.Pend>) -> Nat:
  match pool:
    case Nil{}:
      0n
    case w <> pool:
      +rest = Laws.waits(pool)
      Bool.pick(Nat, U32.is_eq(node.Pend.used(w), 0), 1n+rest, rest)

# The block that a node builds counts the Txs of its pool that have a
# place in it; and the Txs that have none, were each given one, would
# bring the count to POOL_SIZE at the most (a place is the count and
# one: a count that wrapped would place a Tx at 0, the place of none).
def Laws.counted(+n: node.Node) -> Data:
  +pool = node.Node.get.pool(n)
  +d = node.Node.get.draft(n)
  -left: Nat = Nat.add(Laws.waits(pool), U32.to_nat(node.Draft.txns(d)))
  -same: Data = {Laws.plain(d) == Laws.counts(pool) : node.Draft}
  -room: Data = {Nat.is_le(left, node.POOL_SIZE()) == True{} : Bool}
  +Sigma<same, _ => room>

# The block that a node builds counts what it holds. When the pool
# follows the best block (Node.fill), the Txs that it keeps have no
# place, the block being built starts with no count, and the build
# (Node.pack) gives places to the Txs of the units that it takes, and
# counts each of them: one Tx more, its work and its size; a unit that
# it refuses leaves the counts as they were. The pool was no longer than
# POOL_SIZE, as in pool_lands. The law is of the counts alone: which
# place a Tx has, the bytes of the block that a miner is handed, that
# the sums are within a block's room, that the counts hold after a Tx is
# given (Node.tx marks the block being built as old, and a full pool may
# give up a Tx that has a place), and that the Txs placed are the ones
# applied, are not said here.
law fill_counts:
  for +n: node.Node
  for +was: U32
  -size: Nat = List.length(&2, node.Pend, node.Node.get.pool(n))
  -small: Type = {Nat.is_le(size, node.POOL_SIZE()) == True{} : Bool}
  (small -> Laws.counted(node.Node.fill(n, was)))

# The block that a node builds counts what it holds, unless it is marked
# as old.
def Laws.fresh(+n: node.Node) -> Type:
  -stale: Bool = node.Draft.stale(node.Node.get.draft(n))
  ({stale == False{} : Bool} -> Laws.counted(n))

# A Tx given leaves the block that a node builds counting what it holds,
# or marked as old: a Tx that joins the pool is not of the block, and a
# full pool may give up for it a Tx that has a place in the block, so
# Node.tx marks the block as old (Draft.old); one that does not join
# leaves the pool's Txs and their places. Else a miner would be handed a
# block whose count the Txs placed deny: Node.job hands no block marked
# as old, and the pool's next fill builds one that counts (fill_counts).
# That Node.job hands none is not said here.
law tx_counts:
  for +n: node.Node
  for +data: bytes.Bytes
  for +from: Maybe<&2, net.Addr>
  -N: Type = node.Node
  -given: N = Pair.fst(N, Bool, node.Node.tx(n, data, from))
  (Laws.fresh(n) -> Laws.fresh(given))

# The block being built after a tick is not marked as old. Not said
# here: that a tick which finds it marked builds it again (the mark is
# cleared before any build: a tick that only clears it keeps this law);
# that the Tx that marked the block is in the next block built; which Txs
# or which parent that block has; the bytes handed to the miners.
law tick_fills:
  for +n: node.Node
  -d: node.Draft = node.Node.get.draft(node.Node.tick(n))
  {node.Draft.stale(d) == False{} : Bool}

# A Tx that waits, with its key and a place in the block being built:
# less its late mark and the time it was last told.
def Laws.place(+w: node.Pend, place: U32) -> node.Pend:
  +zero = word.U64.zero()
  node.Pend{node.Pend.tx(w), node.Pend.key(w), place, 0, zero}

# The Txs of a pool, each with its key and its place.
def Laws.places(pool: List<&2, node.Pend>) -> List<&2, node.Pend>:
  match pool:
    case Nil{}:
      Nil{}
    case +w <> pool:
      Laws.place(w, node.Pend.used(w)) <> Laws.places(pool)

# A Tx that waits alone, may bid and fits is picked for a block with
# nothing in it. The unit of a Tx that bids after no other of its
# account (Bid.next of it and of no unit before: a unit of one Tx): if
# its late mark does not put it out (`bids`: the mark's second bit is
# clear: it did not fail alone in a block), its work is no more than a
# block's (`light`) and its size no more than a block's (`short`), then
# Node.pack.pick, for a block with no work and no size in it yet and no
# unit picked before, picks that unit, whatever failed units left of a
# block's share (`lost`). Else a miner whose picker never picks would
# pass every law before this one and build blocks of no Tx for ever: no
# Tx given to it would be in a block. Not said here: a unit of more than
# one Tx (it is picked only if its share fits what failed units of many
# left, `spare` in Node.pack.pick: under no law); which of two units is
# picked (Node.pack.more: the one that pays more for its share); a block
# with a Tx in it already; that the pool's walk gives the picker this
# unit (Node.pack.best, Bids.of), and that the unit picked is built and
# lands. The Tx of tick_places may bid: its mark is the low bit of the
# mark it had (`late .&. 1`), whose second bit is clear, so that law
# has no premise of the picker: it takes `light` and `short`.
law pack_picks:
  for +w: node.Pend
  for +lost: word.U128
  -t: tx.Tx = node.Pend.tx(w)
  -late: U32 = node.Pend.late(w)
  -u: node.Bid = node.Bid.next(w, None{})
  -zero: word.U64 = word.U64.zero()
  -work: word.U64 = block.BLOCK_WORK()
  -size: word.U64 = block.BLOCK_SIZE()
  -bids: Type = {U32.is_eq((late .&. 2 : U32), 2) == False{} : Bool}
  -light: Type = {word.U64.is_le(tx.Tx.work(t), work) == True{} : Bool}
  -short: Type = {word.U64.is_le(node.Tx.size(t), size) == True{} : Bool}
  -picked: Type = {
    node.Node.pack.pick(u, zero, zero, lost, None{}) == Some{u}
    : Maybe<&2, node.Bid>
  }
  (bids -> light -> short -> picked)

# A Tx that waits alone is in the block that a tick builds again, at the
# first place. Of a node that mines, after the tick's first three lines
# (it says its best block, says hello, tries the blocks held), whose
# block being built is marked as old and whose pool is one Tx: if no
# block left the best line (`stays`), the pool still takes the Tx on the
# chain that the tick stands on (`takes`), the Tx's work and its size
# are no more than a block's (`light`, `short`), and the Tx lands on
# that chain's state (`lands`), then after Node.tick the block being
# built counts one Tx, and the pool is that Tx alone, with the place 1.
# That the picker picks the Tx's unit is no premise: the fill leaves the
# Tx the low bit of the mark it had, such a mark does not put it out,
# and pack_picks then gives its unit from `light` and `short`. Else a
# miner whose picker never picks passed this law, and no Tx given to it
# was ever in a block. Three premises stay under no law, each a trust
# named here: `stays`, that the stand keeps the best block and that it
# leads (then Node.fill.left has no block); `takes`, that the pool's
# ask (Pool.takes) refuses no Tx whose account has the key and the coin
# for it; `lands`, that the unit of a Tx that is valid lands (Bid.land).
# `light` and `short` are of the Tx's own two numbers: Pend.read asks
# them of every Tx that Node.tx reads, which no law says. Not said
# either: a pool of more than one Tx; the Tx's late mark after; a node
# that does not mine; the chain and the state after; the bytes handed
# to the miners (Node.job's block).
law tick_places:
  for +n: node.Node
  for +w: node.Pend
  for +mine: hash.Hash
  for +land: exec.Land
  -N: Type = node.Node
  -C: Type = chain.Chain
  -a: N = node.Node.tick.tell(n, chain.Chain.tip(node.Node.get.chain(n)))
  -b: N = node.Node.tick.hello(node.Net.peers(node.Node.get.net(a)), a)
  -m: N = node.Node.held(node.Node.tick.seek(b))
  -c: C = node.Node.get.chain(m)
  -home: tx.Net = node.Node.get.home(m)
  -best: U32 = chain.Chain.tip(c)
  -stood: C = Pair.fst(C, Bool, chain.Chain.stand(home, c, best))
  -turns: Nat = U32.to_nat(chain.Chain.size(stood))
  -late: U32 = (node.Pend.late(w) .&. 1 : U32)
  -x: node.Pend = node.Pend.mark(node.Pend.use(w, 0), late)
  -kept: N = node.Node.set.pool(node.Node.set.chain(m, stood), Nil{})
  -t: tx.Tx = node.Pend.tx(w)
  -work: word.U64 = block.BLOCK_WORK()
  -size: word.U64 = block.BLOCK_SIZE()
  -high: word.U64 = node.Node.height(kept)
  -book: vm.Vm = chain.Chain.book(stood)
  -first: exec.Land = exec.Land{book, chain.Chain.state(stood), "", 0n}
  -L: Type = Result<&2, &2, hash.Hash, exec.Land>
  -after: N = node.Node.tick(n)
  -T: Type = List<&2, node.Pend>
  -mines: Type = {node.Node.get.mine(m) == Some{mine} : Maybe<&2, hash.Hash>}
  -marked: Type = {node.Draft.stale(node.Node.get.draft(m)) == True{} : Bool}
  -one: Type = {node.Node.get.pool(m) == [w] : T}
  -stays: Type = {
    node.Node.fill.left(turns, stood, best, Nil{}) == Nil{} : List<&2, U32>
  }
  -takes: Type = {
    node.Pool.takes(kept, x, node.POOL_SIZE()) == None{} : Maybe<&2, String>
  }
  -light: Type = {word.U64.is_le(tx.Tx.work(t), work) == True{} : Bool}
  -short: Type = {word.U64.is_le(node.Tx.size(t), size) == True{} : Bool}
  -lands: Type = {node.Bid.land([x], home, high, first) == Done{land} : L}
  -count: Type = {node.Draft.txns(node.Node.get.draft(after)) == 1 : U32}
  -place: Type = {
    Laws.places(node.Node.get.pool(after)) == [Laws.place(w, 1)] : T
  }
  (mines -> marked -> one -> stays -> takes -> light -> short -> lands ->
    (count & place))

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

# What the explorer's requests do to the node. http.bend answers a request
# with the node in hand (Http.answer), and the requests that one turn read,
# the first first (Http.answers): a node whose chain steps made (Laws.made)
# is, after them, a node whose chain steps made, from the same book, with
# the same home. One request alone gives the node anything: POST /tx, a Tx
# given (Node.tx) or the reason said; every other route reads, and its
# type gives no node back. Else a node's explorer could write the chain:
# one that gave an account 4,000,000,000 coins at a request passed every
# law before this one (hp1), and so did one that moved the file's end back
# before a Tx given (hp2). Not said: what the answers' texts are; which
# steps made the chain after, only that there are some; http.bend's IO
# (the connections read and written): its defs take and give no node, by
# their types alone, under no law's statement.
law answers_stay:
  for +n: node.Node
  for +book: vm.Vm
  for +text: String
  for gots: List<&1, http.Got>
  -N: Type = node.Node
  -L: Type = List<&1, http.Conn>
  -one: N = Pair.fst(N, String, http.Http.answer(n, text))
  -all: N = Pair.fst(N, L, http.Http.answers(gots, n, Nil{}))
  -home: tx.Net = node.Node.get.home(n)
  -a: Type = Laws.made(one, book) & {node.Node.get.home(one) == home : tx.Net}
  -b: Type = Laws.made(all, book) & {node.Node.get.home(all) == home : tx.Net}
  (Laws.made(n, book) -> (a & b))

# What a build leaves never reaches a block. A node that builds a block
# applies its pool's Txs to the state that its chain stands on
# (Chain.built: the standing state, ahead of the block stood on). A stand
# (Chain.stand: back to the last block of the line that kept its state,
# then each block after it applied) gives the same chain whatever was
# built: of two chains that differ only by the Book and the state that a
# build left, the stands to any place are one. So a block is never
# applied over Txs that are in no block. Else a client whose stand kept
# the standing state when asked for the place stood on passed every law
# before this one, with its proof's five lines changed alike (st1p): the
# next block was applied over the pool's Txs, and that node's state was
# no longer the one that its blocks make. Not said: what the stand
# gives, only that the build has no part in it (the state kept at a
# block: under no law); a chain that stands ahead by another road than
# Chain.built (there is none in the client: read).
law stand_drops:
  for +net: tx.Net
  for +c: chain.Chain
  for +to: U32
  for +b1: vm.Vm
  for +r1: state.Tree
  for +b2: vm.Vm
  for +r2: state.Tree
  -T: Type = chain.Chain & Bool
  {
    chain.Chain.stand(net, chain.Chain.built(c, b1, r1), to)
    == chain.Chain.stand(net, chain.Chain.built(c, b2, r2), to) : T
  }

# One state kept is another, or none: `same` says which.
def Laws.dims(
  -new: Maybe<&2, chain.Kept>, -old: Maybe<&2, chain.Kept>
) -> Data:
  -K: Data = Maybe<&2, chain.Kept>
  +Sigma<Bool, same => {new == Bool.pick(K, same, old, None{}) : K}>

# What a link keeps is what another kept, or nothing.
def Laws.fades(-l: chain.Link, -x: chain.Link) -> Data:
  Laws.dims(chain.Link.kept(l), chain.Link.kept(x))

# On acceptance the installed link keeps the post-state or nothing. On
# rejection the entire chain is the one supplied to the installer.
def Laws.install_keeps(
  +c: chain.Chain, +place: U32, +j: U32, result: chain.Chain & Bool
) -> Data:
  match result:
    case (after, False{}):
      Laws.same(c, after)
    case (+after, True{}):
      -K: Data = Maybe<&2, chain.Kept>
      -own: K = {
        Some{chain.Kept{chain.Chain.state(after), chain.Chain.book(after)}} : K
      }
      -was: K = chain.Link.kept(chain.Chain.link(c, j))
      Laws.dims(
        chain.Link.kept(chain.Chain.link(after, j)),
        Bool.pick(K, U32.is_eq(place, j), own, was)
      )

# The state that a block keeps is the one that its Txs left. When a block
# is applied (Chain.apply.end, with what its Txs left), the link at each
# place keeps, after, the state that it kept before, or none; and the
# block's own link keeps the Book and the state that the chain then
# stands on, or none. So a stand, which goes back to a state kept
# (Chain.back) and applies the blocks after it, never starts from a
# state that no block's Txs left. Else a client whose block applied kept
# the state of no block in its link passed every law before this one,
# with seven lines of its proof changed alike (k1r): after a stand back
# to that block the node stood on that state. Not said: that the state
# kept at the block's own place is not dropped at once (it is kept until
# the chain grows past it: read); the links of Chain.back, Chain.bad and
# Chain.add's other steps (they keep or drop, by their lemmas: under no
# law's statement); what the Txs left (tx_signed, apply_signed).
law apply_keeps:
  for +c: chain.Chain
  for +place: U32
  for +l: chain.Link
  for +b: block.Block
  for +d: chain.After
  for +j: U32
  Laws.install_keeps(c, place, j, chain.Chain.apply.end(c, place, l, b, d))
