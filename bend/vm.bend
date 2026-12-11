# Vm
# ==
#
# The node's side of NanoBend (nanobend.bend): the Book's first entries,
# the files it keeps, and the values the node hands to programs and reads
# from them.
#
# To a program, a Hash is four numbers and Data is a list of numbers:
#
#   Hash = U64 & U64 & U64 & U64        (a, (b, (c, d)))
#   Data = μX. ⊤ | U64 & X              -$ is empty, +(n, rest) is n first
#   Actn = Data                         Defn(code)
#        | U64 & U64 & U64 & Data       Inst(main, init, salt, argm)
#        | Hash & U64 & Data            Send(addr, coin, argm)
#        | Data                         Hash(data)
#
# These three types are the Book's entries 0, 1 and 2, from genesis.
#
# Here nothing is global: a Vm is the Book and the files kept, and an old
# Vm, while held, is the old Book whole. The state is no NanoBend value
# (state.bend), so the types that vm_init makes by hand for it have no
# twin, nor has type_of; the Book's own (TYPE_HASH ..) are read from the
# Book. A value says what it is, so it is made and read with no type, and
# val_see_hash is Val.hash.

import Base
import ./word.bend as word
import ./hash.bend as hash
import ./nanobend.bend as nanobend

# Types
# -----

# A file kept in the Book (the C's File): its text and where its entries start.
# The files are a list, the last kept first.
type Kept is Data:
  Kept{text: String, book: U32}

type Vm is Data:
  Vm{
    book: nanobend.Book,
    files: List<&2, Kept>,
    fill: Nat
  }

# Constants
# ---------

def GENESIS() -> String:
  String.concat([
    "Hash = U64 & U64 & U64 & U64;\n",
    "Data = ",
    nanobend.Sym.fix(),
    "X. ",
    nanobend.Sym.top(),
    " | U64 & X;\n",
    "Actn = Data | (U64 & U64 & U64 & Data) | (Hash & U64 & Data) | Data;\n"
  ])

# Book
# ----

# The state's file's first cell: its first 512 hold the two heads of a start
# (SPEC 13), so a page's cells are those of the C's.
def FILL() -> Nat:
  512n

# The number of the state's file's next cell, and vm with another.
def Vm.fill(vm: Vm) -> Nat:
  match vm:
    case Vm{book, files, fill}:
      fill

def Vm.fill.put(vm: Vm, fill: Nat) -> Vm:
  match vm:
    case Vm{book, files, _}:
      Vm{book, files, fill}

# vm with the Book `book`: the body's types in its first room.
def Vm.body(vm: Vm, book: nanobend.Book) -> Vm:
  match vm:
    case Vm{_, files, fill}:
      Vm{book, files, fill}

def Vm.book(vm: Vm) -> nanobend.Book:
  match vm:
    case Vm{book, files, fill}:
      book

def Vm.keep.if(vm: Vm, +text: String, +book: nanobend.Book, same: Bool) -> Vm:
  match vm same:
    case vm True{}:
      vm
    case Vm{old, files, fill} False{}:
      Vm{book, Kept{text, nanobend.Book.size(old)} <> files, fill}

def Vm.keep.go(
  +vm: Vm, text: String, r: Result<&2, &2, String, nanobend.Book>
) -> Result<&2, &2, String, Vm>:
  match vm r:
    case vm Fail{why}:
      Fail{why}
    case Vm{old, files, fill} Done{+book}:
      a = nanobend.Book.size(old)
      b = nanobend.Book.size(book)
      Done{Vm.keep.if(vm, text, book, U32.is_eq(a, b))}

def Vm.keep.cut(+vm: Vm, +text: String) -> Result<&2, &2, String, Vm>:
  match vm:
    case Vm{book, files, fill}:
      Vm.keep.go(vm, text, nanobend.Book.load(book, text))

# The file's text is its bytes before the first zero (a C string): what is kept,
# and what a reach pays for. A file that adds no entry is not kept.
def Vm.keep(vm: Vm, text: String) -> Result<&2, &2, String, Vm>:
  Vm.keep.cut(vm, nanobend.String.cut(text))

# Where the file kept after it starts, or the Book's length if none (the C's
# file_end). `next`: the files kept after it, the nearest first.
def Files.end(next: List<&2, Kept>, size: U32) -> U32:
  match next:
    case Nil{}:
      size
    case Kept{text, book} <> next:
      book

# What a Defn pays in cells of size: 1 per 2 numbers of its text, 2 per entry, 1
# per type written.
def Defn.cells(numbers: Nat, +was: nanobend.Book, +now: nanobend.Book) -> Nat:
  defs = U32.to_nat((nanobend.Book.size(now) - nanobend.Book.size(was) : U32))
  a = nanobend.Book.types_len(now)
  b = nanobend.Book.types_len(was)
  types = U32.to_nat((a - b : U32))
  Nat.add(Nat.div(1n+numbers, 2n), Nat.add(Nat.mul(2n, defs), types))

def Vm.init.go(r: Result<&2, &2, String, Vm>) -> Vm:
  match r:
    case Fail{why}:
      Vm{nanobend.Book.init(), Nil{}, FILL()}
    case Done{vm}:
      vm

def Vm.init() -> Vm:
  vm = {Vm{nanobend.Book.init(), Nil{}, FILL()} : Vm}
  Vm.init.go(Vm.keep(vm, GENESIS()))

def Typ.hash(book: nanobend.Book) -> U32:
  nanobend.Def.typ(nanobend.Book.def(book, 0))

def Typ.data(book: nanobend.Book) -> U32:
  nanobend.Def.typ(nanobend.Book.def(book, 1))

def Typ.actn(book: nanobend.Book) -> U32:
  nanobend.Def.typ(nanobend.Book.def(book, 2))

def Typ.parts(t: nanobend.Typ, sum: Bool) -> List<&2, U32>:
  match t sum:
    case nanobend.TSum{a, b} True{}:
      [a, b]
    case nanobend.TAnd{a, b} False{}:
      [a, b]
    case _ _:
      []

def Typ.spine.go(parts: List<&2, U32>, rest: U32 -> List<&2, U32>) ->
  List<&2, U32>:
  match parts:
    case a <> b <> Nil{}:
      a <> rest(b)
    case _:
      []

def Typ.spine(+book: nanobend.Book, n: Nat, t: U32) -> List<&2, U32>:
  match n:
    case 0n:
      [t]
    case 1n+n:
      parts = Typ.parts(nanobend.Book.type(book, t), False{})
      Typ.spine.go(parts, b => Typ.spine(book, n, b))

# One if the same node, or both ⊤, or both U64: a type that a program writes
# twice is two.
def Typ.one(+book: nanobend.Book, +a: U32, +b: U32) -> Bool:
  +x = nanobend.Book.type(book, a)
  y = nanobend.Book.type(book, b)
  flat = Bool.not(nanobend.Typ.is_sum(x) || nanobend.Typ.is_and(x))
  U32.is_eq(a, b) || (flat && nanobend.Typ.same_tag(x, y))

# A local sum with the actual Book action type on the left and unit on the right.
def Typ.balance(+book: nanobend.Book, shape: nanobend.Typ) -> Bool:
  match shape:
    case nanobend.TSum{a, b}:
      U32.is_eq(a, Typ.actn(book)) && nanobend.Typ.is_top(nanobend.Book.type(book, b))
    case _:
      False{}

# The action type in a checked contract main's return type.
def Def.action(+book: nanobend.Book, d: nanobend.Def) -> U32:
  match d:
    case nanobend.Def{_, _, _, ret, _}:
      pair = nanobend.Typ.b(nanobend.Book.type(book, ret))
      nanobend.Typ.a(nanobend.Book.type(book, pair))

def Def.main.end(
  contract: Bool,
  +book: nanobend.Book,
  +stat: U32,
  rest: U32,
  done: List<&2, U32>,
  exec: List<&2, U32>
) -> Maybe<&2, U32>:
  match done exec:
    case a <> b <> Nil{} +c <> d <> Nil{}:
      e = Typ.one(book, rest, Typ.data(book))
      f = Typ.one(book, a, stat) && Typ.one(book, b, Typ.data(book))
      action = U32.is_eq(c, Typ.actn(book)) || (contract && Typ.balance(book, nanobend.Book.type(book, c)))
      g = action && Typ.one(book, d, stat)
      Bool.pick(Maybe<&2, U32>, e && f && g, Some{stat}, None{})
    case _ _:
      None{}

def Def.main.go(contract: Bool, +book: nanobend.Book, arg: List<&2, U32>, ret: List<&2, U32>) ->
  Maybe<&2, U32>:
  match arg ret:
    case stat <> a <> b <> c <> rest <> Nil{} done <> exec <> Nil{}:
      +numb = nanobend.Book.type_num(book)
      e = Typ.one(book, a, Typ.hash(book))
      f = Typ.one(book, b, numb) && Typ.one(book, c, numb)
      done = Typ.parts(nanobend.Book.type(book, done), False{})
      exec = Typ.parts(nanobend.Book.type(book, exec), False{})
      word.Bool.if(
        Maybe<&2, U32>,
        e && f,
        u => Def.main.end(contract, book, stat, rest, done, exec),
        u => None{}
      )
    case _ _:
      None{}

# Whether the definition d is a main, and of which state S:
#   S & Hash & U64 & U64 & Data → (S & Data) | (Actn & S)
def Def.main(contract: Bool, +book: nanobend.Book, d: nanobend.Def) -> Maybe<&2, U32>:
  match d:
    case nanobend.Def{name, typ, arg, ret, code}:
      ret = Typ.parts(nanobend.Book.type(book, ret), True{})
      word.Bool.if(
        Maybe<&2, U32>,
        U32.is_eq(typ, 0),
        u => Def.main.go(contract, book, Typ.spine(book, 4n, arg), ret),
        u => None{}
      )

# Whether the definition d makes a first state of type S from Data.
def Def.init(+book: nanobend.Book, d: nanobend.Def, stat: U32) -> Bool:
  match d:
    case nanobend.Def{name, typ, +arg, ret, code}:
      a = U32.is_eq(typ, 0) && U32.is_ne(arg, 0)
      b = Typ.one(book, arg, Typ.data(book)) && Typ.one(book, ret, stat)
      a && b

# Hash
# ----

# A pair that a hand makes inside a Tx is born as a run's cell: `at` is its
# number, the cells born before it since the Tx's start (the C's val_pair).
def Val.pair(at: Nat, a: nanobend.Val, b: nanobend.Val) -> nanobend.Val:
  nanobend.VTup{nanobend.CBorn{at}, a, b}

# A hash's value, its 3 pairs born from `at` on: the last first.
def Hash.val(h: hash.Hash, +at: Nat) -> nanobend.Val:
  match h:
    case hash.Hash{a, b, c, d}:
      v = Val.pair(at, nanobend.VNum{c}, nanobend.VNum{d})
      v = Val.pair(1n+at, nanobend.VNum{b}, v)
      Val.pair(2n+at, nanobend.VNum{a}, v)

def Val.numbs(n: Nat, v: nanobend.Val) -> List<&2, word.U64>:
  match n v:
    case 0n nanobend.VNum{x}:
      [x]
    case 1n+n nanobend.VTup{_, nanobend.VNum{x}, v}:
      x <> Val.numbs(n, v)
    case _ _:
      []

def Val.hash.go(numbs: List<&2, word.U64>) -> hash.Hash:
  match numbs:
    case a <> b <> c <> d <> Nil{}:
      hash.Hash{a, b, c, d}
    case _:
      hash.Hash.zero()

# Takes a Hash apart: of a value that is none, 32 zeros.
def Val.hash(v: nanobend.Val) -> hash.Hash:
  Val.hash.go(Val.numbs(3n, v))

# Data
# ----

# A pair a number, born from `at` on, the last number's first (the C's data_val
# builds from the end).
def Data.val(numbs: List<&2, word.U64>, +at: Nat) -> nanobend.Val:
  match numbs:
    case Nil{}:
      nanobend.Val.sign(nanobend.VOne{}, False{})
    case n <> +numbs:
      here = Nat.add(at, List.length(&2, word.U64, numbs))
      v = Val.pair(here, nanobend.VNum{n}, Data.val(numbs, at))
      nanobend.Val.sign(v, True{})
