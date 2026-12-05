# Block
# =====
#
# A block: transactions in an order, after a block before it, with the
# work that was done to place them there.
#
#   Block = (prev, time, nonc, mine, txns)
#
#   prev   the hash of the block before (the first block's is 32 zeros)
#   time   when it was made, in seconds since 1970
#   nonc   any number: the miner's tries
#   mine   the account that gets the reward and the fees
#   txns   the transactions
#
# Bytes: prev 32 | time 8 | nonc 8 | mine 32 | how many Txs 8 | the Txs.
#
# A block's head is the block with the hash of its Txs in their place:
#
#   Head = (prev, time, nonc, mine, pack)    pack = H(how many | Txs)
#
# Bytes: prev 32 | time 8 | nonc 8 | mine 32 | pack 32.
#
#   hash = H(H(prev | time | mine | pack) | nonc)
#
# so a miner hashes the transactions once, and 40 bytes per try. A block
# is worth its difficulty, and proves it: hash * difficulty < 2^256, the
# hash read as a number, its first byte lowest. The head alone proves it:
# what a line of blocks is worth is known from 112 bytes a block, before
# any of its Txs is asked for.
#
# Block number `height` (the first is 0) is due `height` seconds after the
# network started. A block's difficulty comes from the block before it,
# never from itself: with x = height - (prev.time - start), how far ahead
# of its hour the chain is (the first block's prev.time is start), the
# difficulty doubles for every 2^10 blocks ahead, and is linear between
# two doublings:
#
#   q          = floor(x / 2^10)
#   r          = x mod 2^10
#   difficulty = max(1, floor(D0 * (2^10 + r) * 2^q / 2^10))
#
# Here D0 = 2^level, and a Diff holds mant = 2^10 + r and
# expo = level + q - 10: the difficulty is mant * 2^expo.
#
# Here a Block is what its bytes say and does not keep them: Block.push
# writes them again, and block_free has no twin. A head is its 112 bytes.
# x, q and expo are int64: each the U64 of the same bits.

import Base
import ./word.bend as word
import ./bytes.bend as bytes
import ./hash.bend as hash
import ./tx.bend as tx

# Types
# -----

type Block is Data:
  Block{
    prev: hash.Hash,
    time: word.U64,
    nonc: word.U64,
    mine: hash.Hash,
    txns: List<&2, tx.Tx>
  }

type Diff is Data:
  Diff{mant: word.U64, expo: word.U64}

# Constants
# ---------

# A block's Txs may ask for this much work and this many bytes, in all.
def BLOCK_WORK() -> word.U64:
  word.U64{268435456, 0}

def BLOCK_SIZE() -> word.U64:
  word.U64{16384, 0}

# The most Txs of a block: BLOCK_SIZE / TX_BYTES.
def BLOCK_TXNS() -> Nat:
  14n

# The bytes of a block with no Tx, and of a head.
def BLOCK_BYTES() -> Nat:
  88n

def HEAD_BYTES() -> Nat:
  112n

# The units of a Ki, and the Ki of a block's reward until the first
# halving; it halves every 2^26 blocks.
def KI() -> word.U64:
  word.U64{1000000, 0}

def REWARD() -> word.U64:
  word.U64{10, 0}

def HALVE() -> Nat:
  26n

# Diff
# ----

# floor(x / 1024), of an int64.
def Diff.at.q(x: word.U64, under: Bool) -> word.U64:
  match under:
    case True{}:
      x = word.U64.sub(word.U64{1023, 0}, x)
      word.U64.neg(word.U64.shrn(x, 10n))
    case False{}:
      word.U64.shrn(x, 10n)

# The difficulty of the block at `height`, whose parent's time is `time`.
def Diff.at(net: tx.Net, height: word.U64, time: word.U64) -> Diff:
  match net:
    case tx.Net{start, level}:
      +x = word.U64.sub(height, word.U64.sub(time, start))
      +q = Diff.at.q(x, word.U64.is_neg(x))
      # The C writes x - (q << 10): the same number for every x (x less
      # 1024 times its floor is its low 10 bits, in two's complement).
      # This form is the one that a proof can read.
      r = word.U64.and(word.U64{1023, 0}, x)
      mant = word.U64.add(word.U64{1024, 0}, r)
      expo = word.U64.sub(word.U64.add(level, q), word.U64{10, 0})
      Diff{mant, expo}

# The difficulty of an expo under 0: mant >> -expo, and 1 at the least.
def Diff.work.low(mant: word.U64, expo: word.U64) -> word.U64:
  +by = word.U64.neg(expo)
  near = word.U64.is_lt(by, word.U64{64, 0})
  n = word.U64.shrn(mant, word.U64.size(by))
  +n = Bool.pick(word.U64, near, n, word.U64.zero())
  Bool.pick(word.U64, word.U64.is_zero(n), word.U64{1, 0}, n)

# The difficulty of an expo of 0 or more: mant << expo, 2^127 at the most.
def Diff.work.high(mant: word.U64, +expo: word.U64) -> word.U128:
  far = word.U64.is_lt(word.U64{116, 0}, expo)
  most = {word.U128{word.U64.zero(), word.U64{0, 2147483648}} : word.U128}
  n = word.U128.wide(mant, word.U64.size(expo))
  Bool.pick(word.U128, far, most, n)

def Diff.work.if(mant: word.U64, expo: word.U64, under: Bool) -> word.U128:
  match under:
    case True{}:
      word.U128{Diff.work.low(mant, expo), word.U64.zero()}
    case False{}:
      Diff.work.high(mant, expo)

# The difficulty as a number, which stops at 2^127.
def Diff.work(d: Diff) -> word.U128:
  match d:
    case Diff{mant, +expo}:
      Diff.work.if(mant, expo, word.U64.is_neg(expo))

# The limbs of numbs * mult + carry, the low one first.
def Diff.limbs(numbs: List<&2, word.U64>, +mult: word.U64, +carry: word.U64) ->
  List<&2, word.U64>:
  match numbs:
    case Nil{}:
      [carry]
    case +n <> numbs:
      +limb = word.U64.add(word.U64.mul(n, mult), carry)
      over = Bool.to_u32(word.U64.is_lt(limb, carry))
      high = word.U64.add(word.U64.mulh(n, mult), word.U64.from_u32(over))
      limb <> Diff.limbs(numbs, mult, high)

# Whether the number of these limbs is under 2^bits.
def Diff.under(limbs: List<&2, word.U64>, bits: Nat) -> Bool:
  match limbs bits:
    case Nil{} _:
      True{}
    case limb <> limbs 64n+bits:
      Diff.under(limbs, bits)
    case limb <> limbs bits:
      over = word.U64.shrn(limb, bits)
      word.U64.is_zero(over) && Diff.under(limbs, 0n)

# Whether hash * difficulty < 2^256.
def Diff.meets(+d: Diff, hash: hash.Hash) -> Bool:
  match d hash:
    case Diff{+mant, +expo} hash.Hash{a, b, c, e}:
      +under = word.U64.is_neg(expo)
      low = Diff.work.low(mant, expo)
      mult = Bool.pick(word.U64, under, low, mant)
      bits = Nat.sub(256n, word.U64.size(expo))
      bits = Bool.pick(Nat, under, 256n, bits)
      Diff.under(Diff.limbs([a, b, c, e], mult, word.U64.zero()), bits)

# Block
# -----

def Block.reward(height: word.U64) -> word.U64:
  +era = word.U64.shrn(height, HALVE())
  early = word.U64.is_lt(era, word.U64{64, 0})
  coin = word.U64.mul(REWARD(), KI())
  coin = word.U64.shrn(coin, word.U64.size(era))
  Bool.pick(word.U64, early, coin, word.U64.zero())

# Pushes the Txs: they come first, as Bend's proof that it ends wants.
def Txns.push(txns: List<&2, tx.Tx>, b: bytes.Bytes) -> bytes.Bytes:
  match txns:
    case Nil{}:
      b
    case t <> txns:
      Txns.push(txns, tx.Tx.push(b, t))

# Pushes a block's bytes.
def Block.push(b: bytes.Bytes, block: Block) -> bytes.Bytes:
  match block:
    case Block{prev, time, nonc, mine, +txns}:
      b = hash.Bytes.push_hash(b, prev)
      b = bytes.Bytes.push_u64(b, time)
      b = bytes.Bytes.push_u64(b, nonc)
      b = hash.Bytes.push_hash(b, mine)
      many = word.U64.from_nat(List.length(&2, tx.Tx, txns))
      Txns.push(txns, bytes.Bytes.push_u64(b, many))

def Reader.txs.con(t: Maybe<&2, tx.Tx>, txns: Maybe<&2, List<&2, tx.Tx>>) ->
  Maybe<&2, List<&2, tx.Tx>>:
  match t txns:
    case Some{t} Some{txns}:
      Some{t <> txns}
    case _ _:
      None{}

# Reads n Txs: None if one is none.
def Reader.txs(n: Nat) -> bytes.Read(Maybe<&2, List<&2, tx.Tx>>):
  match n:
    case 0n:
      bytes.Read.pure(Maybe<&2, List<&2, tx.Tx>>, Some{Nil{}})
    case 1n+p:
      do bytes.Read<Maybe<&2, List<&2, tx.Tx>>>:
        t : Maybe<&2, tx.Tx> <- tx.Tx.read()
        txns : Maybe<&2, List<&2, tx.Tx>> <- Reader.txs(p)
        return Reader.txs.con(t, txns)

def Reader.txs.if(many: Nat, few: Bool) ->
  bytes.Read(Maybe<&2, List<&2, tx.Tx>>):
  match few:
    case True{}:
      Reader.txs(many)
    case False{}:
      bytes.Read.pure(Maybe<&2, List<&2, tx.Tx>>, None{})

# Reads as many Txs as a block says it has: none if they are too many.
def Reader.txs.most(+many: Nat) -> bytes.Read(Maybe<&2, List<&2, tx.Tx>>):
  Reader.txs.if(many, Nat.is_le(many, BLOCK_TXNS()))

# Whether the Txs are within a block's limits, each and in all, after
# those that ask for `work` and `used`.
def Block.fits(txns: List<&2, tx.Tx>, work: word.U64, used: word.U64) -> Bool:
  match txns:
    case Nil{}:
      a = word.U64.is_le(work, BLOCK_WORK())
      b = word.U64.is_le(used, BLOCK_SIZE())
      a && b
    case tx.Tx{from, next, fees, +w, +s, salt, body, sign, name} <> txns:
      a = word.U64.is_le(w, BLOCK_WORK())
      b = word.U64.is_le(s, BLOCK_SIZE())
      work = word.U64.add(work, w)
      used = word.U64.add(used, s)
      a && b && Block.fits(txns, work, used)

def Block.read.if(
  block: Block, txns: Maybe<&2, List<&2, tx.Tx>>, done: Bool
) -> Maybe<&2, Block>:
  match block txns done:
    case Block{prev, time, nonc, mine, _} Some{+txns} True{}:
      fits = Block.fits(txns, word.U64.zero(), word.U64.zero())
      Bool.pick(
        Maybe<&2, Block>,
        fits,
        Some{Block{prev, time, nonc, mine, txns}},
        None{}
      )
    case _ _ _:
      None{}

def Block.read.all() -> bytes.Read(Maybe<&2, Block>):
  do bytes.Read<Maybe<&2, Block>>:
    prev : hash.Hash <- hash.Reader.hash()
    time : word.U64 <- bytes.Reader.u64
    nonc : word.U64 <- bytes.Reader.u64
    mine : hash.Hash <- hash.Reader.hash()
    many : word.U64 <- bytes.Reader.u64
    many : Nat = word.U64.size(many)
    txns : Maybe<&2, List<&2, tx.Tx>> <- Reader.txs.most(many)
    done : Bool <- bytes.Reader.done
    block : Block = Block{prev, time, nonc, mine, Nil{}}
    return Block.read.if(block, txns, done)

# Reads a block: None if the bytes are not one, whole, and within a
# block's limits of work and size.
def Block.read(data: bytes.Bytes) -> Maybe<&2, Block>:
  Pair.fst(Maybe<&2, Block>, bytes.Reader, Block.read.all()(bytes.Left{data}))

# The head of a block's bytes.
def Block.head(+data: bytes.Bytes) -> bytes.Bytes:
  pack = hash.Hash.of(bytes.Bytes.drop(80n, data))
  hash.Bytes.push_hash(bytes.Bytes.take(80n, data), pack)

# The hash of all of a head but its nonc.
def Head.core(+head: bytes.Bytes) -> hash.Hash:
  seed = bytes.Bytes.take(40n, head)
  hash.Hash.of(bytes.Bytes.push(seed, bytes.Bytes.drop(48n, head)))

# The hash of all of a block but its nonc.
def Block.core(data: bytes.Bytes) -> hash.Hash:
  Head.core(Block.head(data))

def Core.hash(core: hash.Hash, nonc: word.U64) -> hash.Hash:
  hash.Hash.with(core, nonc)

# The time of a head.
def Head.time(head: bytes.Bytes) -> word.U64:
  word.U64.from_bytes(bytes.Bytes.vec(8n, bytes.Bytes.drop(32n, head)))

def Head.hash(+head: bytes.Bytes) -> hash.Hash:
  nonc = bytes.Bytes.vec(8n, bytes.Bytes.drop(40n, head))
  Core.hash(Head.core(head), word.U64.from_bytes(nonc))
