# Word
# ====
#
# What C has built in and Bend has not: the byte (u8), the numbers of 64
# and of 128 bits (u64, u128), the array of n things (T[n]), the array
# that a number indexes and that grows (T*) and the choice that runs one
# side only (c ? a : b). No file of clang/ is this one's
# twin: there, these are the language.
#
# A byte is its 8 bits, so it has 256 values and no other. A U64 is two
# U32, which the machine holds whole; an int64 is the U64 of the same 64
# bits, under 0 when its high bit is set. A Vec is n things, by its type;
# a Tab has a thing or none under each number of 32 bits.

import Base

# Types
# -----

type Byte is Data:
  Byte{bits: Word(8n)}

type U64 is Data:
  U64{lo: U32, hi: U32}

type U128 is Data:
  U128{lo: U64, hi: U64}

def Vec(-A: Data, n: Nat) -> Data:
  match n:
    case 0n:
      Unit
    case 1n+p:
      +Sigma<A, _ => Vec(A, p)>

# The entries of a table, by their numbers: the entry of i is at the end
# of the path that i's bits say, the lowest first, down to its highest 1.
type Tab<-A: Data> is Data:
  Tip{}
  Bin{at: Maybe<&2, A>, lo: Tab<A>, hi: Tab<A>}

# Bool
# ----

# c ? yes : no, of which only one is worked out.
def Bool.if(-A: Type, c: Bool, yes: Unit -> A, no: Unit -> A) -> A:
  match c:
    case True{}:
      yes(Unit{})
    case False{}:
      no(Unit{})

# Word
# ----

# The n bits of a, then the m bits of b.
def Word.join(n: Nat, -m: Nat, a: Word(n), b: Word(m)) -> Word(Nat.add(n, m)):
  match n:
    case 0n:
      b
    case 1n+p:
      match a:
        case WCon{h, t}:
          WCon{h, Word.join(p, m, t, b)}

# The first n bits of w.
def Word.head(n: Nat, -m: Nat, w: Word(Nat.add(n, m))) -> Word(n):
  match n:
    case 0n:
      WNil{}
    case 1n+p:
      match w:
        case WCon{h, t}:
          WCon{h, Word.head(p, m, t)}

# The bits of w after its first n.
def Word.tail(n: Nat, -m: Nat, w: Word(Nat.add(n, m))) -> Word(m):
  match n:
    case 0n:
      w
    case 1n+p:
      match w:
        case WCon{h, t}:
          Word.tail(p, m, t)

# The i-th bit of w, from its low one: False past its last.
def Word.bit(n: Nat, w: Word(n), i: Nat) -> Bool:
  match n:
    case 0n:
      False{}
    case 1n+p:
      match w i:
        case WCon{b, t} 0n:
          b
        case WCon{b, t} 1n+j:
          Word.bit(p, t, j)

# The first bit at which a and b differ, from the low one: n if they are
# one.
def Word.split(n: Nat, a: Word(n), b: Word(n)) -> Nat:
  match n:
    case 0n:
      0n
    case 1n+p:
      match a b:
        case WCon{x, s} WCon{y, t}:
          Bool.if(Nat, Bool.xor(x, y), u => 0n, u => 1n+Word.split(p, s, t))

# The n bytes of a word of 8 n bits, the low one first.
def Word.bytes(n: Nat, +w: Word(Nat.mul(n, 8n))) -> Vec(Byte, n):
  match n:
    case 0n:
      Unit{}
    case 1n+p:
      h = Word.head(8n, Nat.mul(p, 8n), w)
      t = Word.tail(8n, Nat.mul(p, 8n), w)
      (Byte{h}, Word.bytes(p, t))

# The word of n bytes, the low one first.
def Word.from_bytes(n: Nat, v: Vec(Byte, n)) -> Word(Nat.mul(n, 8n)):
  match n:
    case 0n:
      WNil{}
    case 1n+p:
      (b, t) = v
      Byte{w} = b
      Word.join(8n, Nat.mul(p, 8n), w, Word.from_bytes(p, t))

# Byte
# ----

def Byte.zero() -> Byte:
  Byte{Word.zero(8n)}

def Byte.to_u32(b: Byte) -> U32:
  match b:
    case Byte{w}:
      U32{Word.join(8n, 24n, w, Word.zero(24n))}

def Byte.from_u32(x: U32) -> Byte:
  match x:
    case U32{w}:
      Byte{Word.head(8n, 24n, w)}

# b with each bit turned: 255 - b.
def Byte.not(b: Byte) -> Byte:
  match b:
    case Byte{w}:
      Byte{Word.not(8n, w)}

def Byte.to_nat(b: Byte) -> Nat:
  match b:
    case Byte{w}:
      Word.to_nat(8n, w)

# Vec
# ---

def Vec.join(-A: Data, n: Nat, -m: Nat, a: Vec(A, n), b: Vec(A, m)) ->
  Vec(A, Nat.add(n, m)):
  match n:
    case 0n:
      b
    case 1n+p:
      (h, t) = a
      (h, Vec.join(A, p, m, t, b))

def Vec.head(-A: Data, n: Nat, -m: Nat, v: Vec(A, Nat.add(n, m))) -> Vec(A, n):
  match n:
    case 0n:
      Unit{}
    case 1n+p:
      (h, t) = v
      (h, Vec.head(A, p, m, t))

def Vec.tail(-A: Data, n: Nat, -m: Nat, v: Vec(A, Nat.add(n, m))) -> Vec(A, m):
  match n:
    case 0n:
      v
    case 1n+p:
      (h, t) = v
      Vec.tail(A, p, m, t)

# U32
# ---

def U32.bytes(x: U32) -> Vec(Byte, 4n):
  match x:
    case U32{w}:
      Word.bytes(4n, w)

def U32.from_bytes(v: Vec(Byte, 4n)) -> U32:
  U32{Word.from_bytes(4n, v)}

def U32.is_odd(a: U32) -> Bool:
  U32.is_eq((a .&. 1 : U32), 1)

# What comes next on the path of i in a table: its end (0), or the way
# of its lowest bit, 0 (1) or 1 (2).
def U32.turn(+i: U32) -> Nat:
  way = Bool.pick(Nat, U32.is_odd(i), 2n, 1n)
  Bool.pick(Nat, U32.is_zero(i), 0n, way)

# U64
# ---

def U64.zero() -> U64:
  U64{0, 0}

def U64.from_u32(x: U32) -> U64:
  U64{x, 0}

# The 64 bits of x, the low one first.
def U64.word(x: U64) -> Word(64n):
  match x:
    case U64{U32{a}, U32{b}}:
      Word.join(32n, 32n, a, b)

# n as a number: n is under 2^32.
def U64.from_nat(n: Nat) -> U64:
  U64{U32.from_nat(n), 0}

def U64.size.if(a: U32, small: Bool) -> Nat:
  match small:
    case True{}:
      U32.to_nat(a)
    case False{}:
      Nat.mul(65536n, 65536n)

# x as a length: 2^32 if x is more, which no string of bytes here reaches.
def U64.size(x: U64) -> Nat:
  match x:
    case U64{a, b}:
      U64.size.if(a, U32.is_eq(b, 0))

def U64.bytes(x: U64) -> Vec(Byte, 8n):
  match x:
    case U64{a, b}:
      Vec.join(Byte, 4n, 4n, U32.bytes(a), U32.bytes(b))

def U64.from_bytes(+v: Vec(Byte, 8n)) -> U64:
  a = U32.from_bytes(Vec.head(Byte, 4n, 4n, v))
  b = U32.from_bytes(Vec.tail(Byte, 4n, 4n, v))
  U64{a, b}

def U64.not(x: U64) -> U64:
  match x:
    case U64{a, b}:
      U64{U32.not(a), U32.not(b)}

def U64.and(x: U64, y: U64) -> U64:
  match x y:
    case U64{a, b} U64{c, d}:
      U64{(a .&. c : U32), (b .&. d : U32)}

def U64.or(x: U64, y: U64) -> U64:
  match x y:
    case U64{a, b} U64{c, d}:
      U64{(a .|. c : U32), (b .|. d : U32)}

def U64.xor(x: U64, y: U64) -> U64:
  match x y:
    case U64{a, b} U64{c, d}:
      U64{(a .^. c : U32), (b .^. d : U32)}

def U64.is_eq(x: U64, y: U64) -> Bool:
  match x y:
    case U64{a, b} U64{c, d}:
      U32.is_eq(a, c) && U32.is_eq(b, d)

def U64.is_lt(x: U64, y: U64) -> Bool:
  match x y:
    case U64{+a, +b} U64{+c, +d}:
      U32.is_lt(b, d) || (U32.is_eq(b, d) && U32.is_lt(a, c))

def U64.is_le(x: U64, y: U64) -> Bool:
  Bool.not(U64.is_lt(y, x))

# x + y, less 2^64 if it is as much.
def U64.add(x: U64, y: U64) -> U64:
  match x y:
    case U64{+a, b} U64{c, d}:
      +e = (a + c : U32)
      carry = Bool.to_u32(U32.is_lt(e, a))
      U64{e, (b + d + carry : U32)}

# x - y, plus 2^64 if y is more.
def U64.sub(x: U64, y: U64) -> U64:
  match x y:
    case U64{+a, b} U64{+c, d}:
      carry = Bool.to_u32(U32.is_lt(a, c))
      U64{(a - c : U32), (b - d - carry : U32)}

def U64.lo(x: U64) -> U32:
  match x:
    case U64{a, b}:
      a

def U64.hi(x: U64) -> U32:
  match x:
    case U64{a, b}:
      b

def U64.is_zero(x: U64) -> Bool:
  match x:
    case U64{a, b}:
      U32.is_zero(a) && U32.is_zero(b)

# The whole product of two U32, by their halves of 16 bits.
def U32.wide(+x: U32, +y: U32) -> U64:
  +a = (x .&. 65535 : U32)
  +b = (x >> 16n : U32)
  +c = (y .&. 65535 : U32)
  +d = (y >> 16n : U32)
  +p = (a * c : U32)
  +q = (a * d : U32)
  +r = (b * c : U32)
  s = (b * d : U32)
  +m = ((p >> 16n : U32) + (q .&. 65535 : U32) + (r .&. 65535 : U32) : U32)
  lo = ((p .&. 65535 : U32) .|. (m << 16n : U32) : U32)
  hi = (s + (q >> 16n : U32) + (r >> 16n : U32) + (m >> 16n : U32) : U32)
  U64{lo, hi}

# x + k * 2^32, modulo 2^64.
def U64.bump(x: U64, k: U32) -> U64:
  match x:
    case U64{a, b}:
      U64{a, (b + k : U32)}

# x * y, modulo 2^64.
def U64.mul(x: U64, y: U64) -> U64:
  match x y:
    case U64{+a, b} U64{+c, d}:
      k = ((a * d : U32) + (b * c : U32) : U32)
      U64.bump(U32.wide(a, c), k)

# The high 64 bits of x * y, which has 128.
def U64.mulh(x: U64, y: U64) -> U64:
  match x y:
    case U64{+a, +b} U64{+c, +d}:
      p = U32.wide(a, c)
      +q = U32.wide(a, d)
      +r = U32.wide(b, c)
      s = U32.wide(b, d)
      m = U64.add(U64.from_u32(U64.hi(p)), U64.from_u32(U64.lo(q)))
      m = U64.add(m, U64.from_u32(U64.lo(r)))
      s = U64.add(s, U64.from_u32(U64.hi(q)))
      s = U64.add(s, U64.from_u32(U64.hi(r)))
      U64.add(s, U64.from_u32(U64.hi(m)))

def U64.shln.if(x: U64, +n: Nat, low: Bool) -> U64:
  match x low:
    case U64{+a, b} True{}:
      +m = Nat.sub(31n, n)
      c = ((a >> 1n : U32) >> m : U32)
      U64{(a << n : U32), ((b << n : U32) .|. c : U32)}
    case U64{a, b} False{}:
      U64{0, (a << Nat.sub(n, 32n) : U32)}

# x shifted left by n bits, n < 64.
def U64.shln(x: U64, +n: Nat) -> U64:
  U64.shln.if(x, n, Nat.is_lt(n, 32n))

def U64.shrn.if(x: U64, +n: Nat, low: Bool) -> U64:
  match x low:
    case U64{a, +b} True{}:
      +m = Nat.sub(31n, n)
      c = ((b << 1n : U32) << m : U32)
      U64{((a >> n : U32) .|. c : U32), (b >> n : U32)}
    case U64{a, b} False{}:
      U64{(b >> Nat.sub(n, 32n) : U32), 0}

# x shifted right by n bits, n < 64.
def U64.shrn(x: U64, +n: Nat) -> U64:
  U64.shrn.if(x, n, Nat.is_lt(n, 32n))

# The long division of x by d, a bit a step, the highest first: q is the
# quotient so far and r the rest, which is under d.
def U64.divmod.put(q: U64, r: U64, d: U64, ge: Bool) -> U64 & U64:
  match ge:
    case True{}:
      (U64.or(q, U64.from_u32(1)), U64.sub(r, d))
    case False{}:
      (q, r)

def U64.divmod.step(+p: Nat, x: U64, +d: U64, q: U64, +r: U64) -> U64 & U64:
  b = (U64.lo(U64.shrn(x, p)) .&. 1 : U32)
  +s = U64.or(U64.shln(r, 1n), U64.from_u32(b))
  t = U32.is_eq((U64.hi(r) >> 31n : U32), 1)
  g = t || Bool.not(U64.is_lt(s, d))
  U64.divmod.put(U64.shln(q, 1n), s, d, g)

def U64.divmod.go(+n: Nat, +x: U64, +d: U64, qr: U64 & U64) -> U64 & U64:
  match n:
    case 0n:
      qr
    case 1n+p:
      (q, r) = qr
      U64.divmod.go(p, x, d, U64.divmod.step(p, x, d, q, r))

# The quotient and the rest of x by d; with d = 0, some pair.
def U64.divmod(x: U64, d: U64) -> U64 & U64:
  U64.divmod.go(64n, x, d, (U64.zero(), U64.zero()))

def U64.div.if(zero: Bool, qr: U64 & U64) -> U64:
  match zero:
    case True{}:
      U64.zero()
    case False{}:
      (q, r) = qr
      q

# x / y, rounded down; 0 if y is 0.
def U64.div(x: U64, +y: U64) -> U64:
  U64.div.if(U64.is_zero(y), U64.divmod(x, y))

def U64.mod.if(zero: Bool, qr: U64 & U64) -> U64:
  match zero:
    case True{}:
      U64.zero()
    case False{}:
      (q, r) = qr
      r

# The rest of x / y; 0 if y is 0.
def U64.mod(x: U64, +y: U64) -> U64:
  U64.mod.if(U64.is_zero(y), U64.divmod(x, y))

# x as a Nat: a compiled Nat holds less than 2^48.
def U64.to_nat(x: U64) -> Nat:
  match x:
    case U64{a, b}:
      h = Nat.mul(Nat.mul(U32.to_nat(b), 65536n), 65536n)
      Nat.add(h, U32.to_nat(a))

def U64.show.go(n: Nat, +x: U64, acc: String, z: Bool) -> String:
  match n z:
    case 0n _:
      acc
    case 1n+p True{}:
      acc
    case 1n+p False{}:
      +q = U64.div(x, U64.from_u32(10))
      c = (48 + U64.lo(U64.mod(x, U64.from_u32(10))) : U32)
      U64.show.go(p, q, SCon{Chr{c}, acc}, U64.is_zero(q))

def U64.show.if(x: U64, z: Bool) -> String:
  match z:
    case True{}:
      "0"
    case False{}:
      U64.show.go(20n, x, "", False{})

# x in decimal.
def U64.show(+x: U64) -> String:
  U64.show.if(x, U64.is_zero(x))

# Whether x, as an int64, is under 0.
def U64.is_neg(x: U64) -> Bool:
  match x:
    case U64{a, b}:
      U32.is_ge(b, 2147483648)

# 0 - x: as an int64, x with its sign turned.
def U64.neg(x: U64) -> U64:
  U64.sub(U64.zero(), x)

# U128
# ----

# x shifted left by n bits, n < 128, as a number of 128 bits.
def U128.wide(+x: U64, n: Nat) -> U128:
  match n:
    case 64n+n:
      U128{U64.zero(), U64.shln(x, n)}
    case 0n:
      U128{x, U64.zero()}
    case +n:
      U128{U64.shln(x, n), U64.shrn(x, Nat.sub(64n, n))}

def U128.is_lt(x: U128, y: U128) -> Bool:
  match x y:
    case U128{a, +b} U128{c, +d}:
      U64.is_lt(b, d) || (U64.is_eq(b, d) && U64.is_lt(a, c))

# x + y, less 2^128 if it is as much.
def U128.add(x: U128, y: U128) -> U128:
  match x y:
    case U128{+a, b} U128{c, d}:
      +e = U64.add(a, c)
      carry = U64.from_u32(Bool.to_u32(U64.is_lt(e, a)))
      U128{e, U64.add(U64.add(b, d), carry)}

# x * y, which has 128 bits.
def U128.mul(+x: U64, +y: U64) -> U128:
  U128{U64.mul(x, y), U64.mulh(x, y)}

# x * y, modulo 2^128.
def U128.scale(+x: U64, y: U128) -> U128:
  match y:
    case U128{+a, b}:
      high = U64.add(U64.mulh(x, a), U64.mul(x, b))
      U128{U64.mul(x, a), high}

# Tab
# ---

# The entry of i in t, or d if it has none: n bits of i are left to read,
# and k says what its path does next.
def Tab.get.go(-A: Data, n: Nat, t: Tab<A>, i: U32, d: A, k: Nat) -> A:
  match n t k:
    case 0n _ _:
      d
    case 1n+p Tip{} _:
      d
    case 1n+p Bin{at, lo, hi} 0n:
      Maybe.default(&2, A, at, d)
    case 1n+p Bin{at, lo, hi} 1n:
      +j = (i >> 1n : U32)
      Tab.get.go(A, p, lo, j, d, U32.turn(j))
    case 1n+p Bin{at, lo, hi} 2n+q:
      +j = (i >> 1n : U32)
      Tab.get.go(A, p, hi, j, d, U32.turn(j))

def Tab.get(-A: Data, d: A, t: Tab<A>, +i: U32) -> A:
  Tab.get.go(A, 33n, t, i, d, U32.turn(i))

# t with x as the entry of i.
def Tab.set.go(-A: Data, n: Nat, t: Tab<A>, i: U32, x: A, k: Nat) -> Tab<A>:
  match n t k:
    case 0n t _:
      t
    case 1n+p Tip{} 0n:
      Bin{Some{x}, Tip{}, Tip{}}
    case 1n+p Tip{} 1n:
      +j = (i >> 1n : U32)
      Bin{None{}, Tab.set.go(A, p, Tip{}, j, x, U32.turn(j)), Tip{}}
    case 1n+p Tip{} 2n+q:
      +j = (i >> 1n : U32)
      Bin{None{}, Tip{}, Tab.set.go(A, p, Tip{}, j, x, U32.turn(j))}
    case 1n+p Bin{at, lo, hi} 0n:
      Bin{Some{x}, lo, hi}
    case 1n+p Bin{at, lo, hi} 1n:
      +j = (i >> 1n : U32)
      Bin{at, Tab.set.go(A, p, lo, j, x, U32.turn(j)), hi}
    case 1n+p Bin{at, lo, hi} 2n+q:
      +j = (i >> 1n : U32)
      Bin{at, lo, Tab.set.go(A, p, hi, j, x, U32.turn(j))}

def Tab.set(-A: Data, t: Tab<A>, +i: U32, x: A) -> Tab<A>:
  Tab.set.go(A, 33n, t, i, x, U32.turn(i))

# Text
# ----
#
# What the C's library does for it: strtoull, and printf's %llx.

# What a digit stands for, a letter 10 and more: 99 if c is none.
def Char.digit(c: Char) -> U32:
  +n = Char.to_u32(c)
  +a = Bool.to_u32(U32.is_ge(n, 48) && U32.is_le(n, 57))
  +b = Bool.to_u32(U32.is_ge(n, 97) && U32.is_le(n, 122))
  +c = Bool.to_u32(U32.is_ge(n, 65) && U32.is_le(n, 90))
  d = (1 - a - b - c : U32)
  (a * (n - 48) + b * (n - 87) + c * (n - 55) + d * 99 : U32)

# The char i of a text, as a number: 0 if it has none.
def String.at(text: String, i: Nat) -> U32:
  match text i:
    case SNil{} _:
      0
    case SCon{c, t} 0n:
      Char.to_u32(c)
    case SCon{c, t} 1n+i:
      String.at(t, i)

# The number of a Nat: a compiled Nat is under 2^48.
def Nat.u64(+n: Nat) -> U64:
  U64{U32.from_nat(n), U32.from_nat(Nat.div(n, Nat.mul(65536n, 65536n)))}

def U64.hex.go(n: Nat, +x: U64, acc: String, z: Bool) -> String:
  match n z:
    case 0n _:
      acc
    case 1n+p True{}:
      acc
    case 1n+p False{}:
      +q = U64.shrn(x, 4n)
      +d = (U64.lo(x) .&. 15 : U32)
      high = Bool.to_u32(U32.is_ge(d, 10))
      c = Char.from_u32((d + 48 + 39 * high : U32))
      U64.hex.go(p, q, SCon{c, acc}, U64.is_zero(q))

# x in hex, as printf's %llx writes it.
def U64.hex(+x: U64) -> String:
  U64.hex.go(16n, x, "", False{})

def U64.read.end(
  n: U64, any: Bool, over: Bool, neg: Bool, rest: String, whole: String
) -> U64 & String:
  match any over neg:
    case False{} _ _:
      (U64.zero(), whole)
    case True{} True{} _:
      (U64{4294967295, 4294967295}, rest)
    case True{} False{} True{}:
      (U64.neg(n), rest)
    case True{} False{} False{}:
      (n, rest)

# Whether n * base + d is 2^64 or more.
def U64.read.over(+n: U64, +base: U64, +d: U64) -> Bool:
  high = Bool.not(U64.is_zero(U64.mulh(n, base)))
  high || U64.is_lt(U64.add(U64.mul(n, base), d), d)

# Reads the digits of a number in a base, after n.
def U64.read.go(
  text: String,
  +base: U32,
  +n: U64,
  +any: Bool,
  +over: Bool,
  +neg: Bool,
  +whole: String
) -> U64 & String:
  match text:
    case SNil{}:
      U64.read.end(n, any, over, neg, SNil{}, whole)
    case SCon{+c, +t}:
      +d = Char.digit(c)
      +b = U64.from_u32(base)
      +e = U64.from_u32(d)
      Bool.if(
        U64 & String,
        U32.is_lt(d, base),
        u => U64.read.go(
          t,
          base,
          U64.add(U64.mul(n, b), e),
          True{},
          over || U64.read.over(n, b, e),
          neg,
          whole
        ),
        u => U64.read.end(n, any, over, neg, SCon{c, t}, whole)
      )

def U64.read.base.if(text: String, +base: U32, hex: Bool, oct: Bool) ->
  U32 & String:
  match hex oct:
    case True{} _:
      (16, String.drop(text, 2n))
    case False{} True{}:
      (8, text)
    case False{} False{}:
      (Bool.pick(U32, U32.is_eq(base, 0), 10, base), text)

# The base that a number's digits are in, and the digits: after "0x" they
# are in 16, where the base is 0 or 16; and where it is 0, after "0" in
# 8, and else in 10.
def U64.read.base(+text: String, +base: U32) -> U32 & String:
  +zero = U32.is_eq(String.at(text, 0n), 48)
  +x = String.at(text, 1n)
  x = U32.is_eq(x, 120) || U32.is_eq(x, 88)
  digit = U32.is_lt(Char.digit(Chr{String.at(text, 2n)}), 16)
  free = U32.is_eq(base, 0) || U32.is_eq(base, 16)
  hex = zero && x && digit && free
  U64.read.base.if(text, base, hex, zero && U32.is_eq(base, 0))

# Whether a number is under 0, and the text after its sign.
def U64.read.sign(text: String) -> Bool & String:
  match text:
    case SNil{}:
      (False{}, SNil{})
    case SCon{+c, +t}:
      +n = Char.to_u32(c)
      +neg = U32.is_eq(n, 45)
      rest = Bool.pick(String, neg || U32.is_eq(n, 43), t, SCon{c, t})
      (neg, rest)

def U64.read.two(p: U32 & String, neg: Bool, whole: String) -> U64 & String:
  match p:
    case (base, digits):
      zero = U64.zero()
      U64.read.go(digits, base, zero, False{}, False{}, neg, whole)

def U64.read.one(p: Bool & String, base: U32, whole: String) -> U64 & String:
  match p:
    case (neg, digits):
      U64.read.two(U64.read.base(digits, base), neg, whole)

# Reads a number as strtoull does (base 0: as C writes one): the number,
# and the text after its digits. After blanks, a sign and "0x" come the
# digits; a number of 2^64 or more reads as 2^64 - 1; with no digit, it
# is 0, and the whole text is left.
def U64.read(+text: String, base: U32) -> U64 & String:
  U64.read.one(U64.read.sign(String.trim_start(text)), base, text)

# The number that a text starts with (strtoull's, the rest unasked).
def U64.numb(text: String, base: U32) -> U64:
  Pair.fst(U64, String, U64.read(text, base))
