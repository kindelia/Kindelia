# Disk
# ====
#
# The state on the disk: its files, their cells, and how a part of the
# state that is not in memory (Far) is read.

import Base
import ./word.bend as word
import ./bytes.bend as bytes
import ./hash.bend as hash
import ./nanobend.bend as nanobend
import ./state.bend as state
import ./vm.bend as vm

# The state's files
# -----------------
#
# The state's cells are the C's, by number (SPEC 5, Storage: a read pays by its
# page), each 16 bytes in the node's own files: cell `at` is in DIR/state.F,
# F = at >> 27, at byte (at mod 2^27) x 16, so no file passes 2^31 bytes (a
# file's size is a U32 here). A
# cell is written once, in the order Tree.kept and Val.kept number them (a
# cell, then its first part's, then its second's), and read by its number.
# A map's cell says what it is, so a Far{at} is read alone:
#
#   node    [2^63 + bit x 2^48 + zero's cell, one's cell]
#   leaf    [0, its body's kind: 1 an account, 2 a contract, 3 busy]
#           at + 1 to at + 3: its address, [a, b], [c, d], [0, 0]
#           at + 4 on: its body: an account's [coin, 0] and its key's 3, as
#           the address's; a contract's [coin, main], [its state's word, 0]
#
# A value's cells are the C's words: a number, or a cell under its signs,
# at x 2^22 + its row (the signs after a leading 1, the outermost lowest); a
# sign's own cell (over a number, or a box) is [what is under it, its side], so
# it is read alone too.

# Cells to write: the first's number, and their bytes; or bytes of the Book's
# texts' file (Texts) or of its index file (Entries), from the byte `at` on.
type Out is Data:
  Out{at: Nat, cells: bytes.Bytes}
  Texts{at: Nat, data: bytes.Bytes}
  Entries{at: Nat, data: bytes.Bytes}

def Disk.CELLS() -> Nat:
  134217728n

def Disk.TOP() -> Nat:
  Nat.mul(65536n, 65536n)

# n, under 2^64, as a word.
def Disk.word(+n: Nat) -> word.U64:
  lo = word.U64.from_nat(Nat.mod(n, Disk.TOP()))
  hi = word.U64.from_nat(Nat.div(n, Disk.TOP()))
  word.U64.or(lo, word.U64.shln(hi, 32n))

def Disk.nat(+w: word.U64) -> Nat:
  lo = word.U64.to_nat(word.U64.and(w, word.U64.from_nat(4294967295n)))
  hi = word.U64.to_nat(word.U64.shrn(w, 32n))
  Nat.add(lo, Nat.mul(hi, Disk.TOP()))

# A cell's two words, before `rest`.
def Disk.put(a: word.U64, b: word.U64, rest: bytes.Bytes) -> bytes.Bytes:
  bytes.Bytes.put_u64(a, bytes.Bytes.put_u64(b, rest))

def Disk.zero() -> word.U64:
  word.U64.zero()

# The cell `at`, [a, b], before rest.
def Disk.one(+at: Nat, a: word.U64, b: word.U64, rest: List<&2, Out>) -> List<&2, Out>:
  Out{at, Disk.put(a, b, bytes.BNil{})} <> rest

# A hash's three cells, from `at`.
def Disk.hash(+at: Nat, +h: hash.Hash, rest: List<&2, Out>) -> List<&2, Out>:
  rest = Disk.one(2n+at, Disk.zero(), Disk.zero(), rest)
  rest = Disk.one(1n+at, hash.Hash.numb(h, 2n), hash.Hash.numb(h, 3n), rest)
  Disk.one(at, hash.Hash.numb(h, 0n), hash.Hash.numb(h, 1n), rest)

# Values
# ------

# The word of the cell `at` under the row `row`.
def Disk.cell(+at: Nat, +row: Nat) -> word.U64:
  word.U64.or(word.U64.shln(Disk.word(at), 22n), word.U64.from_nat(row))

# w under one more sign, x: its row shifted up by one, x its lowest bit.
def Disk.wrap(+w: word.U64, x: Bool) -> word.U64:
  +mask = word.U64.from_nat(2097151n)
  +low = word.U64.and(w, mask)
  high = word.U64.sub(w, low)
  side = Bool.pick(Nat, x, 1n, 0n)
  word.U64.or(high, word.U64.or(word.U64.shln(low, 1n), word.U64.from_nat(side)))

# w under the n signs of bits, the outermost bits' lowest.
def Disk.wraps(+w: word.U64, +n: Nat, +bits: U32) -> word.U64:
  +mask = word.U64.from_nat(2097151n)
  +low = word.U64.and(w, mask)
  high = word.U64.sub(w, low)
  some = word.U64.from_u32(nanobend.Val.low(bits, n))
  word.U64.or(high, word.U64.or(word.U64.shln(low, n), some))

# A kept value's word (the C's val_keep leaves it so).
def Disk.val.word(v: nanobend.Val) -> word.U64:
  match v:
    case nanobend.VOne{}:
      word.U64.from_nat(1n)
    case nanobend.VNum{n}:
      n
    case nanobend.VTup{nanobend.CKept{at}, a, b}:
      Disk.cell(at, 1n)
    case nanobend.VInj{nanobend.CKept{at}, x, a}:
      Disk.cell(at, Bool.pick(Nat, x, 3n, 2n))
    case nanobend.VInj{c, x, a}:
      Disk.wrap(Disk.val.word(a), x)
    case nanobend.VRow{n, bits, a}:
      Disk.wraps(Disk.val.word(a), n, bits)
    case nanobend.VFar{at, t}:
      Disk.cell(at, 1n)
    case _:
      Disk.zero()

# The cell `at`, [a, b], if new (old: none), then its parts' cells (more).
def Disk.new(
  old: Bool, +at: Nat, a: word.U64, b: word.U64, rest: List<&2, Out>,
  more: List<&2, Out> -> List<&2, Out>
) -> List<&2, Out>:
  match old:
    case True{}:
      rest
    case False{}:
      Disk.one(at, a, b, more(rest))

# The cells of v from `from` on, before rest: those a keep wrote anew.
def Disk.val(v: nanobend.Val, +from: Nat, rest: List<&2, Out>) -> List<&2, Out>:
  match v:
    case nanobend.VTup{nanobend.CKept{+at}, +a, +b}:
      Disk.new(
        Nat.is_lt(at, from), at, Disk.val.word(a), Disk.val.word(b), rest,
        r => Disk.val(a, from, Disk.val(b, from, r))
      )
    case nanobend.VInj{nanobend.CKept{+at}, x, +a}:
      side = word.U64.from_nat(Bool.pick(Nat, x, 1n, 0n))
      Disk.new(
        Nat.is_lt(at, from), at, Disk.val.word(a), side, rest,
        r => Disk.val(a, from, r)
      )
    case nanobend.VInj{c, x, a}:
      Disk.val(a, from, rest)
    case nanobend.VRow{n, bits, a}:
      Disk.val(a, from, rest)
    case _:
      rest

# The map
# -------

# The cell of a kept tree (a node's sides are never Void).
def Disk.at(t: state.Tree) -> Nat:
  match t:
    case state.Leaf{state.Old{at}, addr, body}:
      at
    case state.Node{state.Old{at}, bit, zero, one}:
      at
    case state.Far{at}:
      at
    case _:
      0n

def Disk.kind(e: state.Entry) -> word.U64:
  match e:
    case state.User{key, coin}:
      word.U64.from_nat(1n)
    case state.Cont{coin, main, stat}:
      word.U64.from_nat(2n)
    case state.Cold{coin, main, w}:
      word.U64.from_nat(2n)
    case state.Busy{}:
      word.U64.from_nat(3n)

# A body's cells, from `from` on (an account's and a contract's own are new
# with their leaf; a contract's state may share old cells).
def Disk.body(e: state.Entry, +at: Nat, +from: Nat, rest: List<&2, Out>) -> List<&2, Out>:
  match e:
    case state.User{key, coin}:
      Disk.one(at, coin, Disk.zero(), Disk.hash(1n+at, key, rest))
    case state.Cont{coin, main, +stat}:
      rest = Disk.one(1n+at, Disk.val.word(stat), Disk.zero(), Disk.val(stat, from, rest))
      Disk.one(at, coin, main, rest)
    case state.Cold{coin, main, w}:
      Disk.one(at, coin, main, Disk.one(1n+at, w, Disk.zero(), rest))
    case state.Busy{}:
      rest

# Cells whose numbers follow each other, joined: fewer writes.
def Disk.runs.join(o: Out, rest: List<&2, Out>) -> List<&2, Out>:
  match o rest:
    case Out{+at, +a} Out{+bt, +b} <> +rest:
      +next = Nat.add(at, Nat.div(bytes.Bytes.size(a), 16n))
      word.Bool.if(
        List<&2, Out>,
        Nat.is_eq(next, bt),
        u => Out{at, bytes.Bytes.push(a, b)} <> rest,
        u => Out{at, a} <> Out{bt, b} <> rest
      )
    case o rest:
      o <> rest

def Disk.runs(cells: List<&2, Out>) -> List<&2, Out>:
  match cells:
    case Nil{}:
      Nil{}
    case o <> cells:
      Disk.runs.join(o, Disk.runs(cells))

# The cells of the tree from `from` on, before rest: those Tree.kept wrote
# anew; under an old cell all is old.
def Disk.tree(t: state.Tree, +from: Nat, rest: List<&2, Out>) -> List<&2, Out>:
  match t:
    case state.Leaf{state.Old{+at}, addr, +body}:
      Disk.new(
        Nat.is_lt(at, from), at, Disk.zero(), Disk.kind(body), rest,
        r => Disk.hash(1n+at, addr, Disk.body(body, 4n+at, from, r))
      )
    case state.Node{state.Old{+at}, bit, +zero, +one}:
      top = word.U64.shln(word.U64.from_nat(Nat.add(32768n, bit)), 48n)
      Disk.new(
        Nat.is_lt(at, from), at, word.U64.or(top, Disk.word(Disk.at(zero))),
        Disk.word(Disk.at(one)), rest,
        r => Disk.tree(zero, from, Disk.tree(one, from, r))
      )
    case _:
      rest

# Reading a value's cell
# ----------------------

def Disk.mask() -> word.U64:
  word.U64.from_nat(2097151n)

def Disk.loc(+w: word.U64) -> Nat:
  Disk.nat(word.U64.shrn(w, 22n))

# w less its outermost sign.
def Disk.peel(+w: word.U64) -> word.U64:
  +low = word.U64.and(w, Disk.mask())
  word.U64.or(word.U64.sub(w, low), word.U64.shrn(low, 1n))

def Disk.boxed(+w: word.U64) -> Bool:
  word.U64.is_eq(word.U64.and(w, Disk.mask()), word.U64.from_nat(1n))

def Disk.numb(t: nanobend.Typ) -> Bool:
  match t:
    case nanobend.TU64{}:
      True{}
    case _:
      False{}

def Disk.sum(t: nanobend.Typ) -> Bool:
  match t:
    case nanobend.TSum{a, b}:
      True{}
    case _:
      False{}

def Disk.part.sign(
  own: Bool, +x: Bool, +w: word.U64, +t: U32, w2: word.U64,
  under: word.U64 -> nanobend.Val
) -> nanobend.Val:
  match own:
    case True{}:
      nanobend.VFar{Disk.loc(w), t}
    case False{}:
      nanobend.VInj{nanobend.CBare{}, x, under(w2)}

def Disk.part.typ(
  fuel: Nat, +book: nanobend.Book, +t: U32, typ: nanobend.Typ, +w: word.U64
) -> nanobend.Val:
  match fuel typ:
    case 1n+f nanobend.TSum{+a, +b}:
      +x = word.U64.is_eq(word.U64.and(w, word.U64.from_nat(1n)), word.U64.from_nat(1n))
      +t2 = Bool.pick(U32, x, b, a)
      +w2 = Disk.peel(w)
      +inner = nanobend.Book.type(book, t2)
      own = Disk.numb(inner) || (Disk.sum(inner) && Disk.boxed(w2))
      Disk.part.sign(
        own, x, w, t, w2,
        v => Disk.part.typ(f, book, t2, nanobend.Book.type(book, t2), v)
      )
    case _ nanobend.TU64{}:
      nanobend.VNum{w}
    case _ nanobend.TAnd{a, b}:
      nanobend.VFar{Disk.loc(w), t}
    case _ _:
      nanobend.VOne{}

# A part's word w of the type t, as Val.kept leaves a kept value: its signs
# that own no cell bare, a cell far (VFar: a pair's, or a sign's own).
def Disk.part(+book: nanobend.Book, +t: U32, +w: word.U64) -> nanobend.Val:
  Disk.part.typ(22n, book, t, nanobend.Book.type(book, t), w)

def Disk.cell.sign(+book: nanobend.Book, +at: Nat, x: Bool, +t2: U32, +w0: word.U64) ->
  nanobend.Val:
  inner = Disk.numb(nanobend.Book.type(book, t2))
  under = Bool.pick(nanobend.Val, inner, nanobend.VNum{w0}, Disk.part(book, t2, w0))
  nanobend.VInj{nanobend.CKept{at}, x, under}

def Disk.cell.typ(
  +book: nanobend.Book, +at: Nat, typ: nanobend.Typ, +w0: word.U64, +w1: word.U64
) -> nanobend.Val:
  match typ:
    case nanobend.TAnd{a, b}:
      nanobend.VTup{nanobend.CKept{at}, Disk.part(book, a, w0), Disk.part(book, b, w1)}
    case nanobend.TSum{+a, +b}:
      +x = word.U64.is_eq(w1, word.U64.from_nat(1n))
      Disk.cell.sign(book, at, x, Bool.pick(U32, x, b, a), w0)
    case _:
      nanobend.VOne{}

# The value VFar{at, t}, one level, from its cell's bytes: a pair's parts, or
# a sign's side and what is under it; their own cells far.
def Disk.value(+book: nanobend.Book, +at: Nat, +t: U32) -> bytes.Read(nanobend.Val):
  do bytes.Read<nanobend.Val>:
    w0 : word.U64 <- bytes.Reader.u64
    w1 : word.U64 <- bytes.Reader.u64
    return Disk.cell.typ(book, at, nanobend.Book.type(book, t), w0, w1)

# Reading a map's cell
# --------------------

def Disk.hash.read() -> bytes.Read(hash.Hash):
  do bytes.Read<hash.Hash>:
    a : word.U64 <- bytes.Reader.u64
    b : word.U64 <- bytes.Reader.u64
    c : word.U64 <- bytes.Reader.u64
    d : word.U64 <- bytes.Reader.u64
    y : word.U64 <- bytes.Reader.u64
    z : word.U64 <- bytes.Reader.u64
    return hash.Hash{a, b, c, d}

# A leaf's body of kind k, from its first cell's second word on (coin read).
# A contract's state is its word: Cold, read by its main's type in a Tx.
def Disk.body.read(+k: Nat, coin: word.U64, w: word.U64) -> bytes.Read(state.Entry):
  match k:
    case 1n:
      do bytes.Read<state.Entry>:
        key : hash.Hash <- Disk.hash.read()
        return state.User{key, coin}
    case 2n:
      do bytes.Read<state.Entry>:
        v : word.U64 <- bytes.Reader.u64
        z : word.U64 <- bytes.Reader.u64
        return state.Cold{coin, w, v}
    case _:
      busy = {state.Busy{} : state.Entry}
      r => (busy, r)

def Disk.leaf.read(+at: Nat, +k: Nat) -> bytes.Read(state.Tree):
  do bytes.Read<state.Tree>:
    addr : hash.Hash <- Disk.hash.read()
    coin : word.U64 <- bytes.Reader.u64
    w : word.U64 <- bytes.Reader.u64
    body : state.Entry <- Disk.body.read(k, coin, w)
    return state.Leaf{state.Old{at}, addr, body}

# Whether a map's first word is a node's (its top bit), its bit, its zero side.
def Disk.is.node(+w: word.U64) -> Bool:
  word.U64.is_eq(word.U64.shrn(w, 63n), word.U64.from_nat(1n))

def Disk.node.bit(+w: word.U64) -> Nat:
  word.U64.to_nat(word.U64.and(word.U64.shrn(w, 48n), word.U64.from_nat(255n)))

def Disk.node.zero(+w: word.U64) -> Nat:
  +low = word.U64.sub(word.U64.shln(word.U64.from_nat(1n), 48n), word.U64.from_nat(1n))
  Disk.nat(word.U64.and(w, low))

def Disk.map.go(node: Bool, +at: Nat, +w0: word.U64, w1: word.U64) ->
  bytes.Read(state.Tree):
  match node:
    case True{}:
      zero = {state.Far{Disk.node.zero(w0)} : state.Tree}
      one = {state.Far{Disk.nat(w1)} : state.Tree}
      node = {state.Node{state.Old{at}, Disk.node.bit(w0), zero, one} : state.Tree}
      r => (node, r)
    case False{}:
      Disk.leaf.read(at, Disk.nat(w1))

# The map's cell `at` (the bytes from it on): a node, its sides far, or a
# leaf, with its address and its body.
def Disk.map(+at: Nat) -> bytes.Read(state.Tree):
  do bytes.Read<state.Tree>:
    +w0 : word.U64 <- bytes.Reader.u64
    w1 : word.U64 <- bytes.Reader.u64
    t : state.Tree <- Disk.map.go(Disk.is.node(w0), at, w0, w1)
    return t

# The files
# ---------

# The file that holds cell `at`, and its first byte there.
def Disk.path(dir: String, +at: Nat) -> String:
  n = word.U64.show(word.U64.from_nat(Nat.div(at, Disk.CELLS())))
  String.append(dir, String.append("/state.", n))

def Disk.offset(+at: Nat) -> U32:
  U32.from_nat(Nat.mul(Nat.mod(at, Disk.CELLS()), 16n))

def Disk.room(+at: Nat) -> Nat:
  Nat.sub(Disk.CELLS(), Nat.mod(at, Disk.CELLS()))

def Disk.read.whole(+at: Nat, whole: Bool, data: List<&2, U32>) -> IO(bytes.Bytes):
  match whole:
    case True{}:
      IO.pure(bytes.Bytes, bytes.Bytes.from_list(data))
    case False{}:
      n = word.U64.show(word.U64.from_nat(at))
      bytes.die(bytes.Bytes, String.append("the state's files: a kept cell is not there: ", n))

# A state's file read short, or not opened, ends the node: the cell asked
# is of a kept state, so it was written.
def Disk.read.got(+at: Nat, +n: Nat, r: File & Result<&1, &1, U32 & String, List<&2, U32>>) ->
  IO(bytes.Bytes):
  match r:
    case (file, Done{+data}):
      whole = Nat.is_eq(List.length(&2, U32, data), Nat.mul(n, 16n))
      do IO<bytes.Bytes>:
        File.close(file)
        Disk.read.whole(at, whole, data)
    case (file, Fail{why}):
      do IO<bytes.Bytes>:
        File.close(file)
        bytes.die(bytes.Bytes, "the state's files: cannot read")

def Disk.read.open(+at: Nat, +n: Nat, f: Result<&1, &1, U32 & String, File>) ->
  IO(bytes.Bytes):
  match f:
    case Fail{why}:
      bytes.die(bytes.Bytes, "the state's files: cannot open")
    case Done{file}:
      max = U32.from_nat(Nat.mul(n, 16n))
      do IO<bytes.Bytes>:
        r : File & Result<&1, &1, U32 & String, List<&2, U32>> <-
          File.read_at(file, Disk.offset(at), max)
        Disk.read.got(at, n, r)

# n cells from at, of one file.
def Disk.read.one(dir: String, +at: Nat, +n: Nat) -> IO(bytes.Bytes):
  do IO<bytes.Bytes>:
    f : Result<&1, &1, U32 & String, File> <- File.open(Disk.path(dir, at), "r")
    Disk.read.open(at, n, f)

def Disk.read.split(fits: Bool, +dir: String, +at: Nat, +n: Nat) -> IO(bytes.Bytes):
  match fits:
    case True{}:
      Disk.read.one(dir, at, n)
    case False{}:
      +room = Disk.room(at)
      do IO<bytes.Bytes>:
        a : bytes.Bytes <- Disk.read.one(dir, at, room)
        b : bytes.Bytes <- Disk.read.one(dir, Nat.add(at, room), Nat.sub(n, room))
        return bytes.Bytes.push(a, b)

# The n cells from `at` on.
def Disk.read(+dir: String, +at: Nat, +n: Nat) -> IO(bytes.Bytes):
  Disk.read.split(Nat.is_le(n, Disk.room(at)), dir, at, n)

def Disk.write.end(r: File & Result<&1, &1, U32 & String, Unit>) -> IO(Unit):
  match r:
    case (file, Done{u}):
      File.close(file)
    case (file, Fail{why}):
      do IO<Unit>:
        File.close(file)
        bytes.die(Unit, "the state's files: cannot write")

def Disk.write.at(+at: Nat, data: List<&2, U32>, file: File) -> IO(Unit):
  do IO<Unit>:
    r : File & Result<&1, &1, U32 & String, Unit> <-
      File.write_at(file, Disk.offset(at), data)
    Disk.write.end(r)

def Disk.write.made(+at: Nat, data: List<&2, U32>, f: Result<&1, &1, U32 & String, File>) ->
  IO(Unit):
  match f:
    case Done{file}:
      Disk.write.at(at, data, file)
    case Fail{why}:
      bytes.die(Unit, "the state's files: cannot make")

def Disk.write.open(
  +path: String, +at: Nat, data: List<&2, U32>, f: Result<&1, &1, U32 & String, File>
) -> IO(Unit):
  match f:
    case Done{file}:
      Disk.write.at(at, data, file)
    case Fail{why}:
      do IO<Unit>:
        g : Result<&1, &1, U32 & String, File> <- File.open(path, "w")
        Disk.write.made(at, data, g)

# The cells `data` (16 bytes each) of one file, from `at` on: a file not
# there yet is made.
def Disk.write.one(+dir: String, +at: Nat, data: List<&2, U32>) -> IO(Unit):
  +path = Disk.path(dir, at)
  do IO<Unit>:
    f : Result<&1, &1, U32 & String, File> <- File.open(path, "r+")
    Disk.write.open(path, at, data, f)

# A step writes far under 2^28 cells: at most two files.
def Disk.write.split(fits: Bool, +dir: String, +at: Nat, +data: List<&2, U32>) -> IO(Unit):
  match fits:
    case True{}:
      Disk.write.one(dir, at, data)
    case False{}:
      +room = Disk.room(at)
      +cut = Nat.mul(room, 16n)
      do IO<Unit>:
        Disk.write.one(dir, at, List.take(&2, U32, data, cut))
        Disk.write.one(dir, Nat.add(at, room), List.drop(&2, U32, data, cut))

# The cells `cells` written from `at` on.
def Disk.write(+dir: String, +at: Nat, cells: bytes.Bytes) -> IO(Unit):
  +data = bytes.Bytes.list(cells)
  n = Nat.div(List.length(&2, U32, data), 16n)
  Disk.write.split(Nat.is_le(n, Disk.room(at)), dir, at, data)

# How many cells a map's cell is read with, from its first cell's words: a
# node alone; a leaf with its address and its body.
def Disk.map.size.of(node: Bool, +kind: Nat) -> Nat:
  match node:
    case True{}:
      1n
    case False{}:
      Bool.pick(Nat, Nat.is_eq(kind, 1n), 8n, Bool.pick(Nat, Nat.is_eq(kind, 2n), 6n, 4n))

def Disk.map.size() -> bytes.Read(Nat):
  do bytes.Read<Nat>:
    w0 : word.U64 <- bytes.Reader.u64
    w1 : word.U64 <- bytes.Reader.u64
    return Disk.map.size.of(Disk.is.node(w0), Disk.nat(w1))

# The Book's files
# ----------------
#
# The Book is on disk, as the C keeps it (SPEC 13): in DIR/book.F its texts,
# one after another, each after its size (8 bytes) and with a zero after it;
# in DIR/index.F, of each entry kept past the genesis's, a word: where its
# file's text is, times 2^16, plus its place in the file. Byte `at` is in
# file F = at >> 31, at its byte at mod 2^31.

def Disk.BYTES() -> Nat:
  2147483648n

def Disk.bytes.path(+dir: String, +name: String, +at: Nat) -> String:
  n = word.U64.show(word.U64.from_nat(Nat.div(at, Disk.BYTES())))
  String.concat([dir, "/", name, ".", n])

def String.bytes(s: String, rest: bytes.Bytes) -> bytes.Bytes:
  match s:
    case SNil{}:
      rest
    case SCon{c, t}:
      bytes.BCon{word.Byte.from_u32(Char.to_u32(c)), String.bytes(t, rest)}

def Entries.words(k: Nat, +at: Nat, +i: Nat, rest: bytes.Bytes) -> bytes.Bytes:
  match k:
    case 0n:
      rest
    case 1n+k:
      w = word.U64.or(word.U64.shln(Disk.word(at), 16n), word.U64.from_nat(i))
      bytes.Bytes.put_u64(w, Entries.words(k, at, 1n+i, rest))

# A file kept, as what to write: its text's bytes, and its entries' words.
def Disk.fresh(f: vm.Fresh, rest: List<&2, Out>) -> List<&2, Out>:
  match f:
    case vm.Fresh{+at, +from, +len, +text}:
      size = word.U64.from_nat(String.length(text))
      data = bytes.Bytes.put_u64(size, String.bytes(text, bytes.BCon{word.Byte.from_u32(0), bytes.BNil{}}))
      +place = Nat.mul(8n, Disk.nat(word.U64.sub(from, vm.BASE())))
      words = Entries.words(len, at, 0n, bytes.BNil{})
      Texts{at, data} <> Entries{place, words} <> rest

def Disk.freshes(fs: List<&2, vm.Fresh>, rest: List<&2, Out>) -> List<&2, Out>:
  match fs:
    case Nil{}:
      rest
    case f <> fs:
      Disk.fresh(f, Disk.freshes(fs, rest))

def Disk.bytes.got(+n: Nat, r: File & Result<&1, &1, U32 & String, List<&2, U32>>) ->
  IO(bytes.Bytes):
  match r:
    case (file, Done{+data}):
      whole = Nat.is_eq(List.length(&2, U32, data), n)
      do IO<bytes.Bytes>:
        File.close(file)
        word.Bool.if(
          IO(bytes.Bytes),
          whole,
          u => IO.pure(bytes.Bytes, bytes.Bytes.from_list(data)),
          u => bytes.die(bytes.Bytes, "the Book's files: a kept text is not there")
        )
    case (file, Fail{why}):
      do IO<bytes.Bytes>:
        File.close(file)
        bytes.die(bytes.Bytes, "the Book's files: cannot read")

def Disk.bytes.open(+at: Nat, +n: Nat, f: Result<&1, &1, U32 & String, File>) ->
  IO(bytes.Bytes):
  match f:
    case Fail{why}:
      bytes.die(bytes.Bytes, "the Book's files: cannot open")
    case Done{file}:
      off = U32.from_nat(Nat.mod(at, Disk.BYTES()))
      do IO<bytes.Bytes>:
        r : File & Result<&1, &1, U32 & String, List<&2, U32>> <-
          File.read_at(file, off, U32.from_nat(n))
        Disk.bytes.got(n, r)

def Disk.bytes.one(+dir: String, +name: String, +at: Nat, +n: Nat) -> IO(bytes.Bytes):
  do IO<bytes.Bytes>:
    f : Result<&1, &1, U32 & String, File> <- File.open(Disk.bytes.path(dir, name, at), "r")
    Disk.bytes.open(at, n, f)

def Disk.bytes.split(fits: Bool, +dir: String, +name: String, +at: Nat, +n: Nat) ->
  IO(bytes.Bytes):
  match fits:
    case True{}:
      Disk.bytes.one(dir, name, at, n)
    case False{}:
      +room = Nat.sub(Disk.BYTES(), Nat.mod(at, Disk.BYTES()))
      do IO<bytes.Bytes>:
        a : bytes.Bytes <- Disk.bytes.one(dir, name, at, room)
        b : bytes.Bytes <- Disk.bytes.one(dir, name, Nat.add(at, room), Nat.sub(n, room))
        return bytes.Bytes.push(a, b)

# The n bytes from `at` on of the Book's file `name`.
def Disk.bytes.read(+dir: String, +name: String, +at: Nat, +n: Nat) -> IO(bytes.Bytes):
  room = Nat.sub(Disk.BYTES(), Nat.mod(at, Disk.BYTES()))
  Disk.bytes.split(Nat.is_le(n, room), dir, name, at, n)

def Disk.bytes.write.at(+off: U32, data: List<&2, U32>, file: File) -> IO(Unit):
  do IO<Unit>:
    r : File & Result<&1, &1, U32 & String, Unit> <- File.write_at(file, off, data)
    Disk.write.end(r)

def Disk.bytes.write.made(+off: U32, data: List<&2, U32>, f: Result<&1, &1, U32 & String, File>) ->
  IO(Unit):
  match f:
    case Done{file}:
      Disk.bytes.write.at(off, data, file)
    case Fail{why}:
      bytes.die(Unit, "the Book's files: cannot make")

def Disk.bytes.write.open(
  +path: String, +off: U32, data: List<&2, U32>, f: Result<&1, &1, U32 & String, File>
) -> IO(Unit):
  match f:
    case Done{file}:
      Disk.bytes.write.at(off, data, file)
    case Fail{why}:
      do IO<Unit>:
        g : Result<&1, &1, U32 & String, File> <- File.open(path, "w")
        Disk.bytes.write.made(off, data, g)

def Disk.bytes.one.write(+dir: String, +name: String, +at: Nat, data: List<&2, U32>) -> IO(Unit):
  +path = Disk.bytes.path(dir, name, at)
  off = U32.from_nat(Nat.mod(at, Disk.BYTES()))
  do IO<Unit>:
    f : Result<&1, &1, U32 & String, File> <- File.open(path, "r+")
    Disk.bytes.write.open(path, off, data, f)

def Disk.bytes.write.split(fits: Bool, +dir: String, +name: String, +at: Nat, +data: List<&2, U32>) ->
  IO(Unit):
  match fits:
    case True{}:
      Disk.bytes.one.write(dir, name, at, data)
    case False{}:
      +room = Nat.sub(Disk.BYTES(), Nat.mod(at, Disk.BYTES()))
      do IO<Unit>:
        Disk.bytes.one.write(dir, name, at, List.take(&2, U32, data, room))
        Disk.bytes.one.write(dir, name, Nat.add(at, room), List.drop(&2, U32, data, room))

# The bytes `b` written from `at` on in the Book's file `name`.
def Disk.bytes.write(+dir: String, +name: String, +at: Nat, b: bytes.Bytes) -> IO(Unit):
  +data = bytes.Bytes.list(b)
  room = Nat.sub(Disk.BYTES(), Nat.mod(at, Disk.BYTES()))
  Disk.bytes.write.split(Nat.is_le(List.length(&2, U32, data), room), dir, name, at, data)

def Bytes.text(b: bytes.Bytes) -> String:
  match b:
    case bytes.BNil{}:
      SNil{}
    case bytes.BCon{h, t}:
      SCon{Chr{word.Byte.to_u32(h)}, Bytes.text(t)}

# The directory of the blocks file `path` (DIR/blocks).
def Disk.dir(+path: String) -> String:
  String.take(path, Nat.sub(String.length(path), 7n))

# The file of the entry n (past the genesis's): its entries' word, its size,
# its text.
def Disk.read.file(+dir: String, +n: word.U64) -> IO(vm.Read):
  +place = Nat.mul(8n, Disk.nat(word.U64.sub(n, vm.BASE())))
  do IO<vm.Read>:
    e : bytes.Bytes <- Disk.bytes.read(dir, "index", place, 8n)
    +w : word.U64 = Pair.fst(word.U64, bytes.Reader, bytes.Reader.u64(bytes.Left{e}))
    +at : Nat = Disk.nat(word.U64.shrn(w, 16n))
    i : word.U64 = word.U64.and(w, word.U64.from_nat(65535n))
    s : bytes.Bytes <- Disk.bytes.read(dir, "book", at, 8n)
    +size : Nat = Disk.nat(Pair.fst(word.U64, bytes.Reader, bytes.Reader.u64(bytes.Left{s})))
    t : bytes.Bytes <- Disk.bytes.read(dir, "book", Nat.add(8n, at), size)
    return vm.Read{n, word.U64.sub(n, i), Bytes.text(t)}
