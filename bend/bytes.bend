# Bytes
# =====
#
# A string of bytes that grows at its end (Bytes), and one that is read
# from its start (Reader). On the chain every number is 8 bytes, the low
# byte first, and so they are pushed and read here.
#
# A Reader is what is left to read, or Over once more was asked than there
# was: from then on every read gives zeros. A Read is a step of reading: it
# takes a Reader and gives what it read and the Reader after it. A string
# of bytes is under 2^32 bytes here: the C's may be as long as memory.
#
# die, printf (say) and the clock are effects. Base's clock counts ms from
# a start of its own, so what the system's clock said at that start is
# asked once (Time.zero, of `date`, which says whole seconds): the clock
# here is the system's second at that start and what Base's counted
# since, late by under 1 s; Time.now and Time.ms take it. A text is a
# String, a char a byte, and grows by ++: bytes_print's twin pushes one
# on bytes, with no format (a number is written by U64.show), and
# bytes_quote's gives the text, and pushes on nothing. Base's effects
# take and give bytes as a List of U32 (Bytes.list, Bytes.from_list);
# Bytes.save, Bytes.read and Bytes.random are what the C does with fopen
# and its map: a file written, a file's bytes read, and bytes of the
# system's own. say writes to /dev/stdout, the
# bytes as they are (Base's print would write a byte over 127 as two).
# bytes_free has no twin: nothing here is freed by hand.

import Base
import ./word.bend as word

# Types
# -----

type Bytes is Data:
  BNil{}
  BCon{head: word.Byte, tail: Bytes}

type Reader is Data:
  Over{}
  Left{data: Bytes}

def Read(-A: Type) -> Type:
  Reader -> A & Reader

# Prelude
# -------

def die(-A: Type, why: String) -> IO(A):
  IO.die(A, 1, "kindelia: " ++ why)

def Time.zero.end(
  now: Nat, said: Result<&1, &1, U32 & String, U32 & (String & String)>
) -> IO(word.U64):
  match said:
    case Fail{(code, text)}:
      die(word.U64, "cannot read the clock: " ++ text)
    case Done{(status, (out, err))}:
      ms = word.U64.mul(word.U64.numb(out, 10), word.U64{1000, 0})
      IO.pure(word.U64, word.U64.sub(ms, word.Nat.u64(now)))

# What the clock said, in ms since 1970, when Base's clock was 0.
def Time.zero() -> IO(word.U64):
  do IO<word.U64>:
    said : Result<&1, &1, U32 & String, U32 & (String & String)> <-
      Process.run("date", ["+%s"], "", 64, 1000)
    now : Nat <- IO.now()
    Time.zero.end(now, said)

def Time.ms(zero: word.U64) -> IO(word.U64):
  do IO<word.U64>:
    now : Nat <- IO.now()
    return word.U64.add(zero, word.Nat.u64(now))

def Time.now(zero: word.U64) -> IO(word.U64):
  do IO<word.U64>:
    ms : word.U64 <- Time.ms(zero)
    return word.U64.div(ms, word.U64{1000, 0})

# Bytes
# -----

def Bytes.size(b: Bytes) -> Nat:
  match b:
    case BNil{}:
      0n
    case BCon{h, t}:
      1n+Bytes.size(t)

def Bytes.push(b: Bytes, data: Bytes) -> Bytes:
  match b:
    case BNil{}:
      data
    case BCon{h, t}:
      BCon{h, Bytes.push(t, data)}

def Bytes.from_vec(n: Nat, v: word.Vec(word.Byte, n)) -> Bytes:
  match n:
    case 0n:
      BNil{}
    case 1n+p:
      (h, t) = v
      BCon{h, Bytes.from_vec(p, t)}

def Bytes.vec(n: Nat, b: Bytes) -> word.Vec(word.Byte, n):
  match n b:
    case 0n _:
      Unit{}
    case 1n+p BNil{}:
      (word.Byte.zero(), Bytes.vec(p, BNil{}))
    case 1n+p BCon{h, t}:
      (h, Bytes.vec(p, t))

def Bytes.u32(a: word.Byte, b: word.Byte, c: word.Byte, d: word.Byte) -> U32:
  word.U32.from_bytes((a, (b, (c, (d, Unit{})))))

# The same number by one match on the four bytes' bits, the first byte's
# first: Bytes.u32 joins them bit by bit, and the hash takes a number for
# every four bytes that it soaks.
def Bytes.word(a: word.Byte, b: word.Byte, c: word.Byte, d: word.Byte) -> U32:
  match a b c d:
    case word.Byte{WCon{a0, WCon{a1, WCon{a2, WCon{a3, WCon{a4, WCon{a5,
    WCon{a6, WCon{a7, WNil{}}}}}}}}}} word.Byte{WCon{b0, WCon{b1, WCon{b2,
    WCon{b3, WCon{b4, WCon{b5, WCon{b6, WCon{b7, WNil{}}}}}}}}}}
    word.Byte{WCon{c0, WCon{c1, WCon{c2, WCon{c3, WCon{c4, WCon{c5, WCon{c6,
    WCon{c7, WNil{}}}}}}}}}} word.Byte{WCon{d0, WCon{d1, WCon{d2, WCon{d3,
    WCon{d4, WCon{d5, WCon{d6, WCon{d7, WNil{}}}}}}}}}}:
      U32{WCon{a0, WCon{a1, WCon{a2, WCon{a3, WCon{a4, WCon{a5, WCon{a6,
      WCon{a7, WCon{b0, WCon{b1, WCon{b2, WCon{b3, WCon{b4, WCon{b5, WCon{b6,
      WCon{b7, WCon{c0, WCon{c1, WCon{c2, WCon{c3, WCon{c4, WCon{c5, WCon{c6,
      WCon{c7, WCon{d0, WCon{d1, WCon{d2, WCon{d3, WCon{d4, WCon{d5, WCon{d6,
      WCon{d7, WNil{}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}}

def Bytes.push_u64(b: Bytes, n: word.U64) -> Bytes:
  Bytes.push(b, Bytes.from_vec(8n, word.U64.bytes(n)))

# Parts are written from the last to the first: a push walks the bytes before
# it.
def Bytes.put_u64(n: word.U64, rest: Bytes) -> Bytes:
  Bytes.push(Bytes.from_vec(8n, word.U64.bytes(n)), rest)

def Bytes.print.go(text: String) -> Bytes:
  match text:
    case SNil{}:
      BNil{}
    case SCon{c, t}:
      BCon{word.Byte.from_u32(Char.to_u32(c)), Bytes.print.go(t)}

def Bytes.print(b: Bytes, text: String) -> Bytes:
  Bytes.push(b, Bytes.print.go(text))

def Bytes.quote.if(+c: Char, mark: Bool, low: Bool) -> String:
  match mark low:
    case True{} _:
      SCon{Chr{92}, SCon{c, SNil{}}}
    case False{} True{}:
      n = (Char.to_u32(c) + 65536 : U32)
      String.append("\\u", String.drop(word.U64.hex(word.U64{n, 0}), 1n))
    case False{} False{}:
      SCon{c, SNil{}}

def Bytes.quote(text: String) -> String:
  match text:
    case SNil{}:
      SNil{}
    case SCon{+c, t}:
      +n = Char.to_u32(c)
      mark = U32.is_eq(n, 34) || U32.is_eq(n, 92)
      c = Bytes.quote.if(c, mark, U32.is_lt(n, 32))
      String.append(c, Bytes.quote(t))

def Bytes.list(b: Bytes) -> List<&2, U32>:
  match b:
    case BNil{}:
      Nil{}
    case BCon{h, t}:
      word.Byte.to_u32(h) <> Bytes.list(t)

def Bytes.from_list(data: List<&2, U32>) -> Bytes:
  match data:
    case Nil{}:
      BNil{}
    case h <> t:
      BCon{word.Byte.from_u32(h), Bytes.from_list(t)}

def Bytes.has(n: Nat, b: Bytes) -> Bool:
  match n b:
    case 0n _:
      True{}
    case 1n+p BNil{}:
      False{}
    case 1n+p BCon{h, t}:
      Bytes.has(p, t)

def Bytes.take(n: Nat, b: Bytes) -> Bytes:
  match n b:
    case 0n _:
      BNil{}
    case 1n+p BNil{}:
      BNil{}
    case 1n+p BCon{h, t}:
      BCon{h, Bytes.take(p, t)}

def Bytes.drop(n: Nat, b: Bytes) -> Bytes:
  match n b:
    case 0n b:
      b
    case 1n+p BNil{}:
      BNil{}
    case 1n+p BCon{h, t}:
      Bytes.drop(p, t)

def Bytes.load.end(
  read: File & Result<&1, &1, U32 & String, List<&2, U32>>
) -> IO(Maybe<&2, Bytes>):
  match read:
    case (file, Fail{why}):
      do IO<Maybe<&2, Bytes>>:
        File.close(file)
        return None{}
    case (file, Done{data}):
      do IO<Maybe<&2, Bytes>>:
        File.close(file)
        return Some{Bytes.from_list(data)}

def Bytes.load.all(size: File & Result<&1, &1, U32 & String, U32>) ->
  IO(Maybe<&2, Bytes>):
  match size:
    case (file, Fail{why}):
      do IO<Maybe<&2, Bytes>>:
        File.close(file)
        return None{}
    case (file, Done{size}):
      do IO<Maybe<&2, Bytes>>:
        read : File & Result<&1, &1, U32 & String, List<&2, U32>> <-
          File.read_bytes(file, (size + 1 : U32))
        Bytes.load.end(read)

def Bytes.load.go(file: Result<&1, &1, U32 & String, File>) ->
  IO(Maybe<&2, Bytes>):
  match file:
    case Fail{why}:
      IO.pure(Maybe<&2, Bytes>, None{})
    case Done{file}:
      do IO<Maybe<&2, Bytes>>:
        size : File & Result<&1, &1, U32 & String, U32> <- File.size(file)
        Bytes.load.all(size)

def Bytes.load(path: String) -> IO(Maybe<&2, Bytes>):
  do IO<Maybe<&2, Bytes>>:
    file : Result<&1, &1, U32 & String, File> <- File.open(path, "r")
    Bytes.load.go(file)

def Bytes.read.end(
  +many: U32, read: File & Result<&1, &1, U32 & String, List<&2, U32>>
) -> IO(Bytes):
  match read:
    case (file, Fail{why}):
      do IO<Bytes>:
        File.close(file)
        return BNil{}
    case (file, Done{+data}):
      whole = Nat.is_eq(List.length(&2, U32, data), U32.to_nat(many))
      do IO<Bytes>:
        File.close(file)
        return Bool.pick(Bytes, whole, Bytes.from_list(data), BNil{})

def Bytes.read.go(
  at: U32, +many: U32, file: Result<&1, &1, U32 & String, File>
) -> IO(Bytes):
  match file:
    case Fail{why}:
      IO.pure(Bytes, BNil{})
    case Done{file}:
      do IO<Bytes>:
        read : File & Result<&1, &1, U32 & String, List<&2, U32>> <-
          File.read_at(file, at, many)
        Bytes.read.end(many, read)

# The `many` bytes of a file from `at`: none if it does not hold them all.
def Bytes.read(path: String, at: U32, many: U32) -> IO(Bytes):
  do IO<Bytes>:
    file : Result<&1, &1, U32 & String, File> <- File.open(path, "r")
    Bytes.read.go(at, many, file)

def Bytes.save.end(wrote: File & Result<&1, &1, U32 & String, Unit>) ->
  IO(Bool):
  match wrote:
    case (file, Fail{why}):
      do IO<Bool>:
        File.close(file)
        return False{}
    case (file, Done{unit}):
      do IO<Bool>:
        File.close(file)
        return True{}

def Bytes.save.go(b: Bytes, file: Result<&1, &1, U32 & String, File>) ->
  IO(Bool):
  match file:
    case Fail{why}:
      IO.pure(Bool, False{})
    case Done{file}:
      do IO<Bool>:
        wrote : File & Result<&1, &1, U32 & String, Unit> <-
          File.write_bytes(file, Bytes.list(b))
        Bytes.save.end(wrote)

# `mode`: "w" anew, "a" after the file's end.
def Bytes.save(path: String, mode: String, b: Bytes) -> IO(Bool):
  do IO<Bool>:
    file : Result<&1, &1, U32 & String, File> <- File.open(path, mode)
    Bytes.save.go(b, file)

def Bytes.random.end(
  +n: U32, read: File & Result<&1, &1, U32 & String, List<&2, U32>>
) -> IO(Maybe<&2, Bytes>):
  match read:
    case (file, Fail{why}):
      do IO<Maybe<&2, Bytes>>:
        File.close(file)
        return None{}
    case (file, Done{+data}):
      whole = Nat.is_eq(List.length(&2, U32, data), U32.to_nat(n))
      b = {Some{Bytes.from_list(data)} : Maybe<&2, Bytes>}
      do IO<Maybe<&2, Bytes>>:
        File.close(file)
        return Bool.pick(Maybe<&2, Bytes>, whole, b, None{})

def Bytes.random.go(+n: U32, file: Result<&1, &1, U32 & String, File>) ->
  IO(Maybe<&2, Bytes>):
  match file:
    case Fail{why}:
      IO.pure(Maybe<&2, Bytes>, None{})
    case Done{file}:
      do IO<Maybe<&2, Bytes>>:
        read : File & Result<&1, &1, U32 & String, List<&2, U32>> <-
          File.read_bytes(file, n)
        Bytes.random.end(n, read)

def Bytes.random(n: U32) -> IO(Maybe<&2, Bytes>):
  do IO<Maybe<&2, Bytes>>:
    file : Result<&1, &1, U32 & String, File> <- File.open("/dev/urandom", "r")
    Bytes.random.go(n, file)

def say(text: String) -> IO(Unit):
  line = Bytes.print(BNil{}, String.append(text, "\n"))
  do IO<Unit>:
    wrote : Bool <- Bytes.save("/dev/stdout", "a", line)
    return Unit{}

# Read
# ----

def Read.pure(-A: Type, x: A) -> Read(A):
  r => (x, r)

def Read.bind.go(-A: Type, -B: Type, f: A -> Read(B), p: A & Reader) ->
  B & Reader:
  (x, r) = p
  f(x)(r)

def Read.bind(-A: Type, -B: Type, m: Read(A), f: A -> Read(B)) -> Read(B):
  r => Read.bind.go(A, B, f, m(r))

# Reader
# ------

def Reader.take.if(+data: Bytes, +size: Nat, has: Bool) -> Bytes & Reader:
  match has:
    case True{}:
      (Bytes.take(size, data), Left{Bytes.drop(size, data)})
    case False{}:
      (BNil{}, Over{})

# Past the end the reading is Over for good, and a number read there is zeros.
def Reader.take(r: Reader, +size: Nat) -> Bytes & Reader:
  match r:
    case Over{}:
      (BNil{}, Over{})
    case Left{+data}:
      Reader.take.if(data, size, Bytes.has(size, data))

def Reader.take_many.if(r: Reader, size: Nat, small: Bool) -> Bytes & Reader:
  match small:
    case True{}:
      Reader.take(r, size)
    case False{}:
      (BNil{}, Over{})

# Over if `size` is 2^32 or more: no string of bytes here is.
def Reader.take_many(r: Reader, size: word.U64) -> Bytes & Reader:
  match size:
    case word.U64{a, b}:
      Reader.take_many.if(r, U32.to_nat(a), U32.is_eq(b, 0))

def Reader.bad(r: Reader) -> Bool & Reader:
  match r:
    case Over{}:
      (True{}, Over{})
    case Left{data}:
      (False{}, Left{data})

def Reader.done(r: Reader) -> Bool & Reader:
  match r:
    case Left{BNil{}}:
      (True{}, Left{BNil{}})
    case r:
      (False{}, r)

def Reader.u64(r: Reader) -> word.U64 & Reader:
  match r:
    case Left{BCon{a, BCon{b, BCon{c, BCon{d,
      BCon{e, BCon{f, BCon{g, BCon{h, t}}}}}}}}}:
      (word.U64{Bytes.word(a, b, c, d), Bytes.word(e, f, g, h)}, Left{t})
    case _:
      (word.U64.zero(), Over{})

# Hex
# ---

def Hex.show(b: Bytes) -> String:
  match b:
    case BNil{}:
      SNil{}
    case BCon{h, t}:
      +n = word.Byte.to_u32(h)
      a = word.Hex.digit((n >> 4n : U32))
      b = word.Hex.digit((n .&. 15 : U32))
      SCon{a, SCon{b, Hex.show(t)}}

def Hex.read.con(a: U32, b: U32, rest: Maybe<&2, Bytes>, ok: Bool) ->
  Maybe<&2, Bytes>:
  match rest ok:
    case Some{t} True{}:
      Some{BCon{word.Byte.from_u32((a * 16 + b : U32)), t}}
    case _ _:
      None{}

def Hex.read.two(+a: U32, +b: U32, rest: Maybe<&2, Bytes>) -> Maybe<&2, Bytes>:
  Hex.read.con(a, b, rest, U32.is_lt(a, 16) && U32.is_lt(b, 16))

def Hex.read(text: String) -> Maybe<&2, Bytes>:
  match text:
    case SNil{}:
      Some{BNil{}}
    case SCon{a, SNil{}}:
      None{}
    case SCon{a, SCon{b, t}}:
      Hex.read.two(word.Char.digit(a), word.Char.digit(b), Hex.read(t))
