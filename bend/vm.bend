# Vm
# ==
#
# The node's side of NanoBend (nanobend.bend): the Book's first entries,
# the files it keeps (on disk), and the values the node hands to programs
# and reads from them.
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
# Here nothing is global: a Vm is the Book in memory and the ends of the
# Book's files, and an old Vm, while held, is the old Book whole (what is
# past its ends is not of it). The state is no NanoBend value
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

# A file kept since the state's files were last written, to write next: where
# its text goes in the texts' file, its first entry's number, how many
# entries it has, its text.
type Fresh is Data:
  Fresh{at: Nat, from: word.U64, len: Nat, text: String}

# A file the Book holds: its text's size and the numbers it names, which a Tx
# that reaches it reaches too.
type Held is Data:
  Held{size: Nat, names: List<&2, word.U64>}

# A file that the driver read for the Tx at hand: the entry asked, the file's
# first entry, its text.
type Read is Data:
  Read{n: word.U64, from: word.U64, text: String}

# The chain's Book is on disk: its texts (the texts' file), and of each entry
# kept, where its file's text is (the index file); `kept` entries past the
# genesis's, `text` bytes of texts. In memory, `book` holds the genesis and
# the files that Txs reached since the state was last let go of (Chain.cut),
# their entries by number (nanobend.Book.find); `first`, of each index past
# the genesis's, its file's first number; `held`, of each such file (by its
# first number), its size and names. A value in memory carries a type of
# `book`, so the Book is let go of with the state, never before. The Tx at
# hand: the files it reached (`reach`, by first number: each is paid once a
# Tx) and those the driver read for it (`read`). `fresh`: the files kept
# since the files were last written. `fill`: the state's file's next cell.
# Among what the driver read (`read`), value cells too (Got.Cell), which a
# contract read from the files (state.Cold) reads into its state at its Send
# (exec.Exec.stat): the driver gives none (it resumes the run that stopped for
# a cell); the run from the Tx's start that the laws speak of is given them
# (LAWS.bend: Read.book).
type Vm is Data:
  Vm{
    book: nanobend.Book,
    first: word.Tab<word.U64>,
    held: Map<&2, Held>,
    reach: List<&2, word.U64>,
    read: List<&2, Got>,
    kept: word.U64,
    text: Nat,
    fresh: List<&2, Fresh>,
    fill: Nat
  }

# What the driver read for the Tx at hand: a file, or a value cell (its number
# and the cell).
type Got is Data:
  File{r: Read}
  Cell{at: Nat, v: nanobend.Val}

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

# The genesis's entries: Hash, Data and Actn.
def BASE() -> word.U64:
  word.U64.from_nat(3n)

# Book
# ----

# The state's file's first cell: its first 512 hold the two heads of a start
# (SPEC 13), so a page's cells are those of the C's.
def FILL() -> Nat:
  512n

# The number of the state's file's next cell, and vm with another.
def Vm.fill(vm: Vm) -> Nat:
  match vm:
    case Vm{book, first, held, reach, read, kept, text, fresh, fill}:
      fill

def Vm.fill.put(vm: Vm, fill: Nat) -> Vm:
  match vm:
    case Vm{book, first, held, reach, read, kept, text, fresh, _}:
      Vm{book, first, held, reach, read, kept, text, fresh, fill}

def Vm.book(vm: Vm) -> nanobend.Book:
  match vm:
    case Vm{book, first, held, reach, read, kept, text, fresh, fill}:
      book

# vm with the Book `book`: the body's types in its first room.
def Vm.body(vm: Vm, book: nanobend.Book) -> Vm:
  match vm:
    case Vm{_, first, held, reach, read, kept, text, fresh, fill}:
      Vm{book, first, held, reach, read, kept, text, fresh, fill}

# The chain's Book's length: the number of its next entry.
def Vm.len(vm: Vm) -> word.U64:
  match vm:
    case Vm{book, first, held, reach, read, kept, text, fresh, fill}:
      word.U64.add(BASE(), kept)

def Vm.kept(vm: Vm) -> word.U64:
  match vm:
    case Vm{book, first, held, reach, read, kept, text, fresh, fill}:
      kept

def Vm.text(vm: Vm) -> Nat:
  match vm:
    case Vm{book, first, held, reach, read, kept, text, fresh, fill}:
      text

# The first number of the file of the entry at index i (held), and its record.
def Vm.first(vm: Vm, +i: U32) -> word.U64:
  match vm:
    case Vm{book, first, held, reach, read, kept, text, fresh, fill}:
      word.Tab.get(word.U64, word.U64.zero(), first, i)

def Vm.held(vm: Vm, +from: word.U64) -> Held:
  match vm:
    case Vm{book, first, held, reach, read, kept, text, fresh, fill}:
      none = {Held{0n, Nil{}} : Held}
      Pair.snd(Map<&2, Held>, Held, Map.get(Held, none, held, word.U64.show(from)))

def U64.elem(xs: List<&2, word.U64>, +n: word.U64) -> Bool:
  match xs:
    case Nil{}:
      False{}
    case x <> xs:
      word.U64.is_eq(n, x) || U64.elem(xs, n)

# Whether the Tx at hand reached the file whose first number is `from`.
def Vm.reached(vm: Vm, +from: word.U64) -> Bool:
  match vm:
    case Vm{book, first, held, reach, read, kept, text, fresh, fill}:
      U64.elem(reach, from)

def Vm.reach(vm: Vm, from: word.U64) -> Vm:
  match vm:
    case Vm{book, first, held, reach, read, kept, text, fresh, fill}:
      Vm{book, first, held, from <> reach, read, kept, text, fresh, fill}

def Read.find(rs: List<&2, Got>, +n: word.U64) -> Maybe<&2, Read>:
  match rs:
    case Nil{}:
      None{}
    case Cell{at, v} <> rs:
      Read.find(rs, n)
    case File{Read{+m, from, text}} <> rs:
      word.Bool.if(
        Maybe<&2, Read>,
        word.U64.is_eq(n, m),
        u => Some{Read{m, from, text}},
        u => Read.find(rs, n)
      )

# The file that the driver read for the Tx at hand, for the entry n.
def Vm.read(vm: Vm, +n: word.U64) -> Maybe<&2, Read>:
  match vm:
    case Vm{book, first, held, reach, read, kept, text, fresh, fill}:
      Read.find(read, n)

def Vm.reads(vm: Vm) -> List<&2, Got>:
  match vm:
    case Vm{book, first, held, reach, read, kept, text, fresh, fill}:
      read

def Vm.cell.put(vm: Vm, +at: Nat, v: nanobend.Val) -> Vm:
  match vm:
    case Vm{book, first, held, reach, read, kept, text, fresh, fill}:
      Vm{book, first, held, reach, Cell{at, v} <> read, kept, text, fresh, fill}

def Vm.read.put(vm: Vm, r: Read) -> Vm:
  match vm:
    case Vm{book, first, held, reach, read, kept, text, fresh, fill}:
      Vm{book, first, held, reach, File{r} <> read, kept, text, fresh, fill}

# vm with the Book in memory of v (a reach that stopped for a file: the files
# it loaded before stay, so the step that runs again loads none twice), all
# else its own.
def Vm.window(vm: Vm, v: Vm) -> Vm:
  match vm v:
    case Vm{_, _, _, reach, read, kept, text, fresh, fill} Vm{book, first, held, r, d, k, t, f, l}:
      Vm{book, first, held, reach, read, kept, text, fresh, fill}

# vm for a Tx's start, or after its end: it has reached nor read nothing.
def Vm.tx(vm: Vm) -> Vm:
  match vm:
    case Vm{book, first, held, reach, read, kept, text, fresh, fill}:
      Vm{book, first, held, Nil{}, Nil{}, kept, text, fresh, fill}

def First.put(k: Nat, first: word.Tab<word.U64>, +from: word.U64, +i: U32) ->
  word.Tab<word.U64>:
  match k:
    case 0n:
      first
    case 1n+k:
      First.put(k, word.Tab.set(word.U64, first, i, from), from, (i + 1 : U32))

# vm with the file loaded into `next` from the index i on (its entries from
# `from` on), held, and reached by the Tx at hand.
def Vm.hold(vm: Vm, +next: nanobend.Book, +i: U32, +from: word.U64, size: Nat, names: List<&2, word.U64>) -> Vm:
  match vm:
    case Vm{book, first, held, reach, read, kept, text, fresh, fill}:
      k = U32.to_nat((nanobend.Book.size(next) - i : U32))
      first = First.put(k, first, from, i)
      held = Map.set(&2, Held, held, word.U64.show(from), Held{size, names})
      Vm{next, first, held, from <> reach, read, kept, text, fresh, fill}

# vm with a Defn's file kept: its text after the texts, each of its entries
# the chain's Book's next number (its text's place, times 2^16, plus its place
# in the file, in the index file: SPEC 13).
def Vm.keep(vm: Vm, +size: Nat, +from: word.U64, +many: Nat, src: String) -> Vm:
  match vm:
    case Vm{book, first, held, reach, read, +kept, +text, fresh, fill}:
      f = {Fresh{text, from, many, src} : Fresh}
      kept = word.U64.add(kept, word.U64.from_nat(many))
      text = Nat.add(text, Nat.add(9n, size))
      Vm{book, first, held, reach, read, kept, text, f <> fresh, fill}

# The files kept since the files were last written (the oldest first), and vm
# with none.
def Vm.fresh(vm: Vm) -> List<&2, Fresh> & Vm:
  match vm:
    case Vm{book, first, held, reach, read, kept, text, fresh, fill}:
      next = {Vm{book, first, held, reach, read, kept, text, Nil{}, fill} : Vm}
      (List.reverse(&2, Fresh, fresh), next)

# What a Defn pays in cells of size: the bytes that the Book's two files keep
# of it, 16 a cell, rounded up: its text's size (8), its text of `size` bytes
# with its 0, and an index word (8) an entry (the C's vm_keep; SPEC 8, Defn).
def Defn.cells(size: Nat, entries: Nat) -> Nat:
  Nat.div(Nat.add(Nat.add(24n, size), Nat.mul(8n, entries)), 16n)

def Vm.genesis.go(r: Result<&2, &2, String, nanobend.Book>) -> nanobend.Book:
  match r:
    case Fail{why}:
      nanobend.Book.init()
    case Done{book}:
      book

# The genesis's Book: its three entries, numbered 0, 1 and 2.
def Vm.genesis() -> nanobend.Book:
  Vm.genesis.go(nanobend.Book.load(nanobend.Book.init(), GENESIS(), word.U64.zero()))

# The Vm of a state whose Book kept `kept` entries and `text` bytes of texts,
# and whose file's next cell is `fill`: the Book in memory is the genesis's.
def Vm.start(kept: word.U64, text: Nat, fill: Nat) -> Vm:
  Vm{Vm.genesis(), word.Tip{}, Map.new(&2, Held), Nil{}, Nil{}, kept, text, Nil{}, fill}

def Vm.init() -> Vm:
  Vm.start(word.U64.zero(), 0n, FILL())

# vm with its Book let go of, back to `base`, the genesis's (Chain.cut: the
# state is let go of too).
def Vm.cut(vm: Vm, base: nanobend.Book) -> Vm:
  match vm:
    case Vm{book, first, held, reach, read, kept, text, fresh, fill}:
      Vm{base, word.Tip{}, Map.new(&2, Held), Nil{}, Nil{}, kept, text, fresh, fill}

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
