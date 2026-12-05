# Hash
# ====
#
# SHA3-256, the chain's one cryptographic primitive: 32 bytes that stand
# for any bytes. An address, a key, a block's and a transaction's name are
# each a Hash. To a program a Hash is four numbers, its bytes 8 by 8, and
# as a number (the proof of work's) it is those bytes, the low one first.
#
# Here a Hash is those four numbers, so hash_numb and hash_from are its
# fields and its constructor. The 25 lanes are a list, and what C does to
# lane[i] in place is done here by a walk to the i-th.

import Base
import ./word.bend as word
import ./bytes.bend as bytes

# Types
# -----

type Hash is Data:
  Hash{a: word.U64, b: word.U64, c: word.U64, d: word.U64}

# Constants
# ---------

def KECCAK_ROUND() -> List<&2, word.U64>:
  [
    word.U64{1, 0},
    word.U64{32898, 0},
    word.U64{32906, 2147483648},
    word.U64{2147516416, 2147483648},
    word.U64{32907, 0},
    word.U64{2147483649, 0},
    word.U64{2147516545, 2147483648},
    word.U64{32777, 2147483648},
    word.U64{138, 0},
    word.U64{136, 0},
    word.U64{2147516425, 0},
    word.U64{2147483658, 0},
    word.U64{2147516555, 0},
    word.U64{139, 2147483648},
    word.U64{32905, 2147483648},
    word.U64{32771, 2147483648},
    word.U64{32770, 2147483648},
    word.U64{128, 2147483648},
    word.U64{32778, 0},
    word.U64{2147483658, 2147483648},
    word.U64{2147516545, 2147483648},
    word.U64{32896, 2147483648},
    word.U64{2147483649, 0},
    word.U64{2147516424, 2147483648},
  ]

def KECCAK_TURN() -> List<&2, Nat>:
  [
    1n,  3n,  6n,  10n, 15n, 21n, 28n, 36n, 45n, 55n, 2n,  14n,
    27n, 41n, 56n, 8n,  25n, 43n, 62n, 18n, 39n, 61n, 20n, 44n,
  ]

def KECCAK_LANE() -> List<&2, Nat>:
  [
    10n, 7n,  11n, 17n, 18n, 3n, 5n,  16n, 8n,  21n, 24n, 4n,
    15n, 23n, 19n, 13n, 12n, 2n, 20n, 14n, 22n, 9n,  6n,  1n,
  ]

# Keccak
# ------

# The halves (a, b) turned left by n bits, 0 < n < 32.
def Keccak.roll.low(+a: U32, +b: U32, +n: Nat) -> word.U64:
  +m = Nat.sub(32n, n)
  c = ((a << n : U32) .|. (b >> m : U32) : U32)
  d = ((b << n : U32) .|. (a >> m : U32) : U32)
  word.U64{c, d}

def Keccak.roll.if(x: word.U64, n: Nat, low: Bool) -> word.U64:
  match x low:
    case word.U64{a, b} True{}:
      Keccak.roll.low(a, b, n)
    case word.U64{a, b} False{}:
      Keccak.roll.low(b, a, Nat.sub(n, 32n))

# x turned left by n bits: n is under 64, and not 0 or 32.
def Keccak.roll(x: word.U64, +n: Nat) -> word.U64:
  Keccak.roll.if(x, n, Nat.is_lt(n, 32n))

# The lanes of x, each with the lane of y at its place.
def Keccak.mix(x: List<&2, word.U64>, y: List<&2, word.U64>) ->
  List<&2, word.U64>:
  match x y:
    case Nil{} _:
      Nil{}
    case a <> x Nil{}:
      a <> x
    case a <> x b <> y:
      (a .^. b : word.U64) <> Keccak.mix(x, y)

# Theta's c: the five lanes of each column, mixed.
def Keccak.sums(lane: List<&2, word.U64>) -> List<&2, word.U64>:
  match lane:
    case a <> b <> c <> d <> e <> lane:
      Keccak.mix([a, b, c, d, e], Keccak.sums(lane))
    case _:
      Nil{}

# Theta's d, from its c.
def Keccak.turn(c: List<&2, word.U64>) -> List<&2, word.U64>:
  match c:
    case +a <> +b <> +c <> +d <> +e <> _:
      f = (e .^. Keccak.roll(b, 1n) : word.U64)
      g = (a .^. Keccak.roll(c, 1n) : word.U64)
      h = (b .^. Keccak.roll(d, 1n) : word.U64)
      i = (c .^. Keccak.roll(e, 1n) : word.U64)
      j = (d .^. Keccak.roll(a, 1n) : word.U64)
      [f, g, h, i, j]
    case _:
      Nil{}

# Theta: each row mixed with d.
def Keccak.theta(lane: List<&2, word.U64>, +d: List<&2, word.U64>) ->
  List<&2, word.U64>:
  match lane:
    case a <> b <> c <> d5 <> e <> lane:
      row = Keccak.mix([a, b, c, d5, e], d)
      List.append(&2, word.U64, row, Keccak.theta(lane, d))
    case _:
      Nil{}

# The lane at i.
def Keccak.get(lane: List<&2, word.U64>, i: Nat) -> word.U64:
  match lane i:
    case Nil{} _:
      word.U64.zero()
    case a <> lane 0n:
      a
    case a <> lane 1n+i:
      Keccak.get(lane, i)

# Rho and pi: the lane held goes, turned, where the tables say, and the
# lane that was there is held next.
def Keccak.rho(
  to: List<&2, Nat>, by: List<&2, Nat>, +lane: List<&2, word.U64>, t: word.U64
) -> List<&2, word.U64>:
  match to by:
    case +j <> to n <> by:
      u = Keccak.get(lane, j)
      lane = List.set(&2, word.U64, lane, j, Keccak.roll(t, n))
      Keccak.rho(to, by, lane, u)
    case _ _:
      lane

# Chi: each lane of a row mixed with the next that is not and the one after.
def Keccak.chi(lane: List<&2, word.U64>) -> List<&2, word.U64>:
  match lane:
    case +a <> +b <> +c <> +d <> +e <> lane:
      f = (a .^. (word.U64.not(b) .&. c : word.U64) : word.U64)
      g = (b .^. (word.U64.not(c) .&. d : word.U64) : word.U64)
      h = (c .^. (word.U64.not(d) .&. e : word.U64) : word.U64)
      i = (d .^. (word.U64.not(e) .&. a : word.U64) : word.U64)
      j = (e .^. (word.U64.not(a) .&. b : word.U64) : word.U64)
      f <> g <> h <> i <> j <> Keccak.chi(lane)
    case _:
      Nil{}

# One round: theta, rho and pi, chi, iota.
def Keccak.round(+lane: List<&2, word.U64>, k: word.U64) -> List<&2, word.U64>:
  +lane = Keccak.theta(lane, Keccak.turn(Keccak.sums(lane)))
  lane = Keccak.rho(KECCAK_LANE(), KECCAK_TURN(), lane, Keccak.get(lane, 1n))
  Keccak.mix(Keccak.chi(lane), [k])

# Keccak-f[1600]: the permutation of the 25 lanes, a round per constant.
def Keccak.rounds(ks: List<&2, word.U64>, lane: List<&2, word.U64>) ->
  List<&2, word.U64>:
  match ks:
    case Nil{}:
      lane
    case k <> ks:
      Keccak.rounds(ks, Keccak.round(lane, k))

def keccak(lane: List<&2, word.U64>) -> List<&2, word.U64>:
  Keccak.rounds(KECCAK_ROUND(), lane)

# The lane x with n mixed into its byte i.
def Keccak.byte(x: word.U64, i: Nat, n: U32) -> word.U64:
  match x i:
    case word.U64{a, b} 4n+i:
      word.U64{a, (b .^. (n << Nat.mul(i, 8n) : U32) : U32)}
    case word.U64{a, b} i:
      word.U64{(a .^. (n << Nat.mul(i, 8n) : U32) : U32), b}

# The lanes with n mixed into byte i of the state: state[i] ^= n.
def Keccak.put(lane: List<&2, word.U64>, i: Nat, n: U32) ->
  List<&2, word.U64>:
  match lane i:
    case Nil{} _:
      Nil{}
    case a <> lane 8n+i:
      a <> Keccak.put(lane, i, n)
    case a <> lane i:
      Keccak.byte(a, i, n) <> lane

# Hash
# ----

# The hash of 32 zeros: the C's (Hash){0}.
def Hash.zero() -> Hash:
  Hash{word.U64.zero(), word.U64.zero(), word.U64.zero(), word.U64.zero()}

# The hash that the lanes begin with.
def Hash.lanes(lane: List<&2, word.U64>) -> Hash:
  match lane:
    case a <> b <> c <> d <> _:
      Hash{a, b, c, d}
    case _:
      Hash.zero()

# The hash that the padded lanes give: 24 rounds, then the first four. It
# matches, so that a proof meets the call whole until the lanes are known.
def Hash.of.end(lane: List<&2, word.U64>) -> Hash:
  match lane:
    case Nil{}:
      Hash.zero()
    case a <> lane:
      Hash.lanes(keccak(a <> lane))

# Absorbs data, of which a block lacks `left` bytes and one; then pads.
def Hash.of.go(data: bytes.Bytes, +left: Nat, lane: List<&2, word.U64>) ->
  Hash:
  match data left:
    case bytes.BNil{} left:
      lane = Keccak.put(lane, Nat.sub(135n, left), 6)
      Hash.of.end(Keccak.put(lane, 135n, 128))
    case bytes.BCon{h, t} 0n:
      lane = Keccak.put(lane, 135n, word.Byte.to_u32(h))
      Hash.of.go(t, 135n, keccak(lane))
    case bytes.BCon{h, t} 1n+left:
      lane = Keccak.put(lane, Nat.sub(134n, left), word.Byte.to_u32(h))
      Hash.of.go(t, left, lane)

# SHA3-256 of data: absorbed 136 bytes at a time, padded with 0x06 and
# 0x80, and the first 32 bytes of the state taken.
def Hash.of(data: bytes.Bytes) -> Hash:
  Hash.of.go(data, 135n, List.replicate(word.U64, 25n, word.U64.zero()))

def Hash.same(x: Hash, y: Hash) -> Bool:
  match x y:
    case Hash{a, b, c, d} Hash{e, f, g, h}:
      i = word.U64.is_eq(a, e) && word.U64.is_eq(b, f)
      j = word.U64.is_eq(c, g) && word.U64.is_eq(d, h)
      i && j

# The i-th of a hash's four numbers.
def Hash.numb(h: Hash, i: Nat) -> word.U64:
  match h i:
    case Hash{a, b, c, d} 0n:
      a
    case Hash{a, b, c, d} 1n:
      b
    case Hash{a, b, c, d} 2n:
      c
    case Hash{a, b, c, d} _:
      d

# The 256 bits of a hash, from its first byte's low bit.
def Hash.word(h: Hash) -> Word(256n):
  match h:
    case Hash{a, b, c, d}:
      w = word.Word.join(64n, 64n, word.U64.word(c), word.U64.word(d))
      w = word.Word.join(64n, 128n, word.U64.word(b), w)
      word.Word.join(64n, 192n, word.U64.word(a), w)

# The i-th bit of a hash, from its first byte's low bit: False past its
# last.
def Hash.bit(h: Hash, i: Nat) -> Bool:
  word.Word.bit(256n, Hash.word(h), i)

def Bytes.push_hash(b: bytes.Bytes, h: Hash) -> bytes.Bytes:
  match h:
    case Hash{a, b4, c, d}:
      b = bytes.Bytes.push_u64(b, a)
      b = bytes.Bytes.push_u64(b, b4)
      b = bytes.Bytes.push_u64(b, c)
      bytes.Bytes.push_u64(b, d)

# The hash of a hash and the number after it: 40 bytes.
def Hash.with(h: Hash, n: word.U64) -> Hash:
  Hash.of(bytes.Bytes.push_u64(Bytes.push_hash(bytes.BNil{}, h), n))

# The 32 bytes of a hash.
def Hash.bytes(h: Hash) -> word.Vec(word.Byte, 32n):
  bytes.Bytes.vec(32n, Bytes.push_hash(bytes.BNil{}, h))

# The hash that 32 bytes are: its four numbers, of 8 bytes each.
def Hash.from_bytes(+v: word.Vec(word.Byte, 32n)) -> Hash:
  a = word.U64.from_bytes(word.Vec.head(word.Byte, 8n, 24n, v))
  +v = word.Vec.tail(word.Byte, 8n, 24n, v)
  b = word.U64.from_bytes(word.Vec.head(word.Byte, 8n, 16n, v))
  +v = word.Vec.tail(word.Byte, 8n, 16n, v)
  c = word.U64.from_bytes(word.Vec.head(word.Byte, 8n, 8n, v))
  d = word.U64.from_bytes(word.Vec.tail(word.Byte, 8n, 8n, v))
  Hash{a, b, c, d}

def Reader.hash.go(p: bytes.Bytes & bytes.Reader) -> Hash & bytes.Reader:
  (b, r) = p
  (Hash.from_bytes(bytes.Bytes.vec(32n, b)), r)

# The hash that the next 32 bytes are; if there are not as many, the
# reading is Over from then on, and the hash is 32 zeros, as the C's.
def Reader.hash() -> bytes.Read(Hash):
  r => Reader.hash.go(bytes.Reader.take(r, 32n))

# A hash as 64 hex digits.
def Hash.text(h: Hash) -> String:
  bytes.Hex.show(Bytes.push_hash(bytes.BNil{}, h))

def Hash.read.if(b: bytes.Bytes, whole: Bool) -> Maybe<&2, Hash>:
  match whole:
    case True{}:
      Some{Pair.fst(Hash, bytes.Reader, Reader.hash()(bytes.Left{b}))}
    case False{}:
      None{}

def Hash.read.go(b: Maybe<&2, bytes.Bytes>) -> Maybe<&2, Hash>:
  match b:
    case None{}:
      None{}
    case Some{+b}:
      Hash.read.if(b, Nat.is_eq(bytes.Bytes.size(b), 32n))

def Hash.read(text: String) -> Maybe<&2, Hash>:
  Hash.read.go(bytes.Hex.read(text))
