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
# Bytes.save and Bytes.random are what the C does with fopen: a file
# written, and bytes of the system's own. say writes to /dev/stdout, the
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

# Ends the process, saying why.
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

# The clock, in milliseconds since 1970, and in seconds.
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

# The n bytes of a Vec.
def Bytes.from_vec(n: Nat, v: word.Vec(word.Byte, n)) -> Bytes:
  match n:
    case 0n:
      BNil{}
    case 1n+p:
      (h, t) = v
      BCon{h, Bytes.from_vec(p, t)}

# The first n bytes of b, with zeros where it ends before.
def Bytes.vec(n: Nat, b: Bytes) -> word.Vec(word.Byte, n):
  match n b:
    case 0n _:
      Unit{}
    case 1n+p BNil{}:
      (word.Byte.zero(), Bytes.vec(p, BNil{}))
    case 1n+p BCon{h, t}:
      (h, Bytes.vec(p, t))

# The number that four bytes are, the low byte first.
def Bytes.u32(a: word.Byte, b: word.Byte, c: word.Byte, d: word.Byte) -> U32:
  word.U32.from_bytes((a, (b, (c, (d, Unit{})))))

def Bytes.push_u64(b: Bytes, n: word.U64) -> Bytes:
  Bytes.push(b, Bytes.from_vec(8n, word.U64.bytes(n)))

# The bytes of a text, a char a byte.
def Bytes.print.go(text: String) -> Bytes:
  match text:
    case SNil{}:
      BNil{}
    case SCon{c, t}:
      BCon{word.Byte.from_u32(Char.to_u32(c)), Bytes.print.go(t)}

# Pushes text.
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

# A text as the inside of a JSON string.
def Bytes.quote(text: String) -> String:
  match text:
    case SNil{}:
      SNil{}
    case SCon{+c, t}:
      +n = Char.to_u32(c)
      mark = U32.is_eq(n, 34) || U32.is_eq(n, 92)
      c = Bytes.quote.if(c, mark, U32.is_lt(n, 32))
      String.append(c, Bytes.quote(t))

# The bytes as Base's effects take them, and of what they give.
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

# Whether b has n bytes or more.
def Bytes.has(n: Nat, b: Bytes) -> Bool:
  match n b:
    case 0n _:
      True{}
    case 1n+p BNil{}:
      False{}
    case 1n+p BCon{h, t}:
      Bytes.has(p, t)

# The first n bytes of b.
def Bytes.take(n: Nat, b: Bytes) -> Bytes:
  match n b:
    case 0n _:
      BNil{}
    case 1n+p BNil{}:
      BNil{}
    case 1n+p BCon{h, t}:
      BCon{h, Bytes.take(p, t)}

# The bytes of b after its first n.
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

# The whole file at path; None if it cannot be read.
def Bytes.load(path: String) -> IO(Maybe<&2, Bytes>):
  do IO<Maybe<&2, Bytes>>:
    file : Result<&1, &1, U32 & String, File> <- File.open(path, "r")
    Bytes.load.go(file)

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

# Writes b to the file at path, opened as `mode` says ("w": anew, "a":
# after its end); False if it could not.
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

# n bytes of the system's own (/dev/urandom); None if it gives none.
def Bytes.random(n: U32) -> IO(Maybe<&2, Bytes>):
  do IO<Maybe<&2, Bytes>>:
    file : Result<&1, &1, U32 & String, File> <- File.open("/dev/urandom", "r")
    Bytes.random.go(n, file)

# Writes a line of text, as printf does: its bytes, as they are.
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

# The next `size` bytes; if there are not as many, the reading is Over from
# then on, and gives no byte: who reads a number from them reads zeros.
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

# The next `size` bytes, of a size that was read: Over if it is 2^32 or
# more, which no string of bytes here is.
def Reader.take_many(r: Reader, size: word.U64) -> Bytes & Reader:
  match size:
    case word.U64{a, b}:
      Reader.take_many.if(r, U32.to_nat(a), U32.is_eq(b, 0))

# Whether more was asked of r than there was.
def Reader.bad(r: Reader) -> Bool & Reader:
  match r:
    case Over{}:
      (True{}, Over{})
    case Left{data}:
      (False{}, Left{data})

# Whether all was read, and no more than there was.
def Reader.done(r: Reader) -> Bool & Reader:
  match r:
    case Left{BNil{}}:
      (True{}, Left{BNil{}})
    case r:
      (False{}, r)

# The number that the next 8 bytes are; if there are not as many, the
# reading is Over from then on, and the number is zero.
def Reader.u64(r: Reader) -> word.U64 & Reader:
  match r:
    case Left{BCon{a, BCon{b, BCon{c, BCon{d,
      BCon{e, BCon{f, BCon{g, BCon{h, t}}}}}}}}}:
      (word.U64{Bytes.u32(a, b, c, d), Bytes.u32(e, f, g, h)}, Left{t})
    case _:
      (word.U64.zero(), Over{})

# Hex
# ---

# The hex digit of a number under 16.
def Hex.digit(+n: U32) -> Char:
  high = Bool.to_u32(U32.is_ge(n, 10))
  Char.from_u32((n + 48 + 39 * high : U32))

# Bytes as 2 hex digits each.
def Hex.show(b: Bytes) -> String:
  match b:
    case BNil{}:
      SNil{}
    case BCon{h, t}:
      +n = word.Byte.to_u32(h)
      a = Hex.digit((n >> 4n : U32))
      b = Hex.digit((n .&. 15 : U32))
      SCon{a, SCon{b, Hex.show(t)}}

# What a hex digit stands for: 16 if c is none.
def Hex.value(c: Char) -> U32:
  +n = Char.to_u32(c)
  +a = Bool.to_u32(U32.is_ge(n, 48) && U32.is_le(n, 57))
  +b = Bool.to_u32(U32.is_ge(n, 97) && U32.is_le(n, 102))
  +c = Bool.to_u32(U32.is_ge(n, 65) && U32.is_le(n, 70))
  d = (1 - a - b - c : U32)
  (a * (n - 48) + b * (n - 87) + c * (n - 55) + d * 16 : U32)

def Hex.read.con(a: U32, b: U32, rest: Maybe<&2, Bytes>, ok: Bool) ->
  Maybe<&2, Bytes>:
  match rest ok:
    case Some{t} True{}:
      Some{BCon{word.Byte.from_u32((a * 16 + b : U32)), t}}
    case _ _:
      None{}

def Hex.read.two(+a: U32, +b: U32, rest: Maybe<&2, Bytes>) -> Maybe<&2, Bytes>:
  Hex.read.con(a, b, rest, U32.is_lt(a, 16) && U32.is_lt(b, 16))

# Reads bytes from 2 hex digits each; None if text is not that.
def Hex.read(text: String) -> Maybe<&2, Bytes>:
  match text:
    case SNil{}:
      Some{BNil{}}
    case SCon{a, SNil{}}:
      None{}
    case SCon{a, SCon{b, t}}:
      Hex.read.two(Hex.value(a), Hex.value(b), Hex.read(t))
