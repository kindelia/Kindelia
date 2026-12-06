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

# A file kept in the Book: its text, where its entries start, and whether
# the Tx that runs has reached it (the C's File, which is NanoBend's
# there: Bend's Base has a File of its own). The C's `made` is the count
# of the body that the file's code was last made for, and it keeps where
# the file's types start, `types`, for the load that makes that code
# again: here no code is made, so a Tx starts from files not reached
# (Files.fresh) and no `types` is kept. The files are a list, the last
# kept first.
type Kept is Data:
  Kept{text: String, book: U32, made: Bool}

type Vm is Data:
  Vm{book: nanobend.Book, files: List<&2, Kept>}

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

# The Book's own.
def Vm.book(vm: Vm) -> nanobend.Book:
  match vm:
    case Vm{book, files}:
      book

def Vm.keep.if(vm: Vm, +text: String, +book: nanobend.Book, same: Bool) -> Vm:
  match vm same:
    case vm True{}:
      vm
    case Vm{old, files} False{}:
      Vm{book, Kept{text, nanobend.Book.size(old), False{}} <> files}

def Vm.keep.go(
  +vm: Vm, text: String, r: Result<&2, &2, String, nanobend.Book>
) -> Result<&2, &2, String, Vm>:
  match vm r:
    case vm Fail{why}:
      Fail{why}
    case Vm{old, files} Done{+book}:
      a = nanobend.Book.size(old)
      b = nanobend.Book.size(book)
      Done{Vm.keep.if(vm, text, book, U32.is_eq(a, b))}

def Vm.keep.cut(+vm: Vm, +text: String) -> Result<&2, &2, String, Vm>:
  match vm:
    case Vm{book, files}:
      Vm.keep.go(vm, text, nanobend.Book.load(book, text))

# Loads a file and adds its definitions to the Book, with its text, which
# is the bytes before the first zero (a C string: the text that is kept,
# and that a reach pays for, has no byte of what came after); a file that
# adds no entry is not kept. Fail, with why, if it does not load.
def Vm.keep(vm: Vm, text: String) -> Result<&2, &2, String, Vm>:
  Vm.keep.cut(vm, nanobend.String.cut(text))

def Vm.undo.go(files: List<&2, Kept>, +book: U32) -> List<&2, Kept>:
  match files:
    case Nil{}:
      Nil{}
    case Kept{text, +from, made} <> +files:
      word.Bool.if(
        List<&2, Kept>,
        U32.is_ge(from, book),
        u => Vm.undo.go(files, book),
        u => Kept{text, from, made} <> files
      )

# Goes back to a mark of the Book: the files kept since are forgotten.
def Vm.undo(vm: Vm, m: nanobend.Mark) -> Vm:
  match vm m:
    case Vm{book, files} nanobend.Mark{types, +entries}:
      book = nanobend.Book.undo(book, nanobend.Mark{types, entries})
      Vm{book, Vm.undo.go(files, entries)}

# The number after the last entry of a file: where the file kept after it
# starts, or the Book's length, `size`, if none was (the C's file_end(i),
# which reads FILES[i + 1]). `next` are the files kept after it, the
# nearest first: what is left of a walk from the first kept. A Vm's files
# are the last kept first, so a walk of them reads no list for it: the end
# of the first is the Book's length, and each file's start is the end of
# the one that follows it there (Files.take).
def Files.end(next: List<&2, Kept>, size: U32) -> U32:
  match next:
    case Nil{}:
      size
    case Kept{text, book, made} <> next:
      book

# The cells of size that a Defn pays for what the Book keeps of its file,
# which made `now` of `was`: 1 per 2 numbers of its text, 2 per entry, and
# 1 per type written.
def Defn.cells(numbers: Nat, +was: nanobend.Book, +now: nanobend.Book) -> Nat:
  defs = U32.to_nat((nanobend.Book.size(now) - nanobend.Book.size(was) : U32))
  a = nanobend.Book.types_len(now)
  b = nanobend.Book.types_len(was)
  types = U32.to_nat((a - b : U32))
  Nat.add(Nat.div(1n+numbers, 2n), Nat.add(Nat.mul(2n, defs), types))

# Reach
# -----

# The Book keeps no code: a Tx pays for the code of each file that it
# reaches, once (the C's file_reach, reach and def_reach, NanoBend's
# there, where the code is made: here none is, and the files are these).

# No file reached: what a Tx starts from.
def Files.fresh(files: List<&2, Kept>) -> List<&2, Kept>:
  match files:
    case Nil{}:
      Nil{}
    case Kept{text, book, _} <> files:
      Kept{text, book, False{}} <> Files.fresh(files)

# What a take leaves: the files, the file taken, and where its entries end.
type Took is Data:
  Took{files: List<&2, Kept>, file: Maybe<&2, Kept>, end: U32}

# What was taken of the files after k, with k before them.
def Took.after(k: Kept, t: Took) -> Took:
  match t:
    case Took{files, file, end}:
      Took{k <> files, file, end}

def Files.take.if(
  +text: String,
  +book: U32,
  end: U32,
  made: Bool,
  files: List<&2, Kept>,
  rest: Unit -> Took,
  here: Bool
) -> Took:
  match made here:
    case True{} True{}:
      Took{Kept{text, book, True{}} <> files, None{}, end}
    case False{} True{}:
      was = {Kept{text, book, False{}} : Kept}
      Took{Kept{text, book, True{}} <> files, Some{was}, end}
    case made False{}:
      Took.after(Kept{text, book, made}, rest(Unit{}))

# The files with the one that holds the Book's entry n reached, and that
# file if it was not (None: it was), with where its entries end. As the
# C's file_reach, the file is the last kept that starts at n or before;
# `end` is the Book's length: the end of the first file here, as each
# file's start is of the next (Files.end).
def Files.take(files: List<&2, Kept>, +n: U32, end: U32) -> Took:
  match files:
    case Nil{}:
      Took{Nil{}, None{}, end}
    case Kept{text, +book, made} <> +files:
      Files.take.if(
        text,
        book,
        end,
        made,
        files,
        u => Files.take(files, n, book),
        U32.is_le(book, n)
      )

# What a file's code costs a Tx that reaches it.
def Kept.work(k: Kept) -> Nat:
  match k:
    case Kept{text, book, made}:
      bytes = Nat.mul(nanobend.REACH_BYTE(), String.length(text))
      Nat.add(nanobend.REACH_WORK(), bytes)

# The Book's entries that the code of a file, whose entries end at `end`,
# calls into.
def Kept.calls(+book: nanobend.Book, k: Kept, end: U32) -> List<&2, U32>:
  match k:
    case Kept{text, from, made}:
      nanobend.Book.calls(book, from, end)

# What a reach leaves: the Vm with the files reached, and the work left.
type Reach is Data:
  Reach{vm: Vm, work: Nat}

# A round of a reach: `work` left.
type Round is Data:
  Round{vm: Vm, work: Nat, next: List<&2, U32>}

def Vm.reach.pay(
  +book: nanobend.Book,
  files: List<&2, Kept>,
  +work: Nat,
  next: List<&2, U32>,
  rest: Round -> Maybe<&2, Round>,
  file: Maybe<&2, Kept>,
  end: U32
) -> Maybe<&2, Round>:
  match file:
    case None{}:
      rest(Round{Vm{book, files}, work, next})
    case Some{+k}:
      +cost = Kept.work(k)
      next = List.append(&2, U32, Kept.calls(book, k, end), next)
      word.Bool.if(
        Maybe<&2, Round>,
        Nat.is_le(cost, work),
        u => rest(Round{Vm{book, files}, Nat.sub(work, cost), next}),
        u => None{}
      )

def Vm.reach.took(
  +book: nanobend.Book,
  work: Nat,
  next: List<&2, U32>,
  rest: Round -> Maybe<&2, Round>,
  t: Took
) -> Maybe<&2, Round>:
  match t:
    case Took{files, file, end}:
      Vm.reach.pay(book, files, work, next, rest, file, end)

# Reaches the file of each entry of `todo`, paid from `work`: None if it
# does not last. `next` are the entries that the files reached call into.
def Vm.reach.each(todo: List<&2, U32>, r: Round) -> Maybe<&2, Round>:
  match todo r:
    case Nil{} r:
      Some{r}
    case n <> todo Round{Vm{+book, files}, work, next}:
      Vm.reach.took(
        book,
        work,
        next,
        r => Vm.reach.each(todo, r),
        Files.take(files, n, nanobend.Book.size(book))
      )

def Vm.reach.end(
  r: Maybe<&2, Round>,
  more: Vm -> List<&2, U32> -> Nat -> Maybe<&2, Reach>
) -> Maybe<&2, Reach>:
  match r:
    case None{}:
      None{}
    case Some{Round{vm, work, Nil{}}}:
      Some{Reach{vm, work}}
    case Some{Round{vm, work, next}}:
      more(vm)(next)(work)

# A round reaches the files of `todo`; the next, those that they call
# into: each round but the last reaches a file, so the rounds are no more
# than the files, and one.
def Vm.reach.go(gas: Nat, vm: Vm, todo: List<&2, U32>, work: Nat) ->
  Maybe<&2, Reach>:
  match gas:
    case 0n:
      Some{Reach{vm, work}}
    case 1n+gas:
      Vm.reach.end(
        Vm.reach.each(todo, Round{vm, work, Nil{}}),
        v => t => w => Vm.reach.go(gas, v, t, w)
      )

# The Tx reaches the files of the Book's entries `todo`, and those that
# their code calls into, and so on: each file that it had not reached is
# paid from `work`, REACH_WORK and REACH_BYTE a byte of its text. The Vm
# with those files reached, and the work left: None if it does not last
# (out of work). No order of the payments shows: work is one count.
def Vm.reach(+vm: Vm, todo: List<&2, U32>, work: Nat) ->
  Maybe<&2, Reach>:
  match vm:
    case Vm{book, files}:
      gas = Nat.add(2n, List.length(&2, Kept, files))
      Vm.reach.go(gas, vm, todo, work)

def Vm.init.go(r: Result<&2, &2, String, Vm>) -> Vm:
  match r:
    case Fail{why}:
      Vm{nanobend.Book.init(), Nil{}}
    case Done{vm}:
      vm

# Opens NanoBend and loads the Book's first entries.
def Vm.init() -> Vm:
  Vm.init.go(Vm.keep(Vm{nanobend.Book.init(), Nil{}}, GENESIS()))

# The types of the Book's first three entries.
def Typ.hash(book: nanobend.Book) -> U32:
  nanobend.Def.typ(nanobend.Book.def(book, 0))

def Typ.data(book: nanobend.Book) -> U32:
  nanobend.Def.typ(nanobend.Book.def(book, 1))

def Typ.actn(book: nanobend.Book) -> U32:
  nanobend.Def.typ(nanobend.Book.def(book, 2))

# The two parts of a type, if it is a sum (`sum`) or a pair: else none.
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

# The firsts of the n pairs that the type t starts with, then what they
# leave: fewer things if it starts with fewer pairs.
def Typ.spine(+book: nanobend.Book, n: Nat, t: U32) -> List<&2, U32>:
  match n:
    case 0n:
      [t]
    case 1n+n:
      parts = Typ.parts(nanobend.Book.type(book, t), False{})
      Typ.spine.go(parts, b => Typ.spine(book, n, b))

def Def.arg(d: nanobend.Def) -> U32:
  match d:
    case nanobend.Def{name, typ, arg, ret, code}:
      arg

# The type S of the states of the main numbered `main`.
def Typ.stat(+book: nanobend.Book, main: U32) -> U32:
  arg = Def.arg(nanobend.Book.def(book, main))
  nanobend.Typ.a(nanobend.Book.type(book, arg))

# Whether types a and b are one: the same node, or both ⊤, or both U64. A
# program names the Book's types by their numbers, and a type that it
# writes twice is two.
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

# A pair that a hand makes inside a Tx: it is born as a run's cell is, and
# `at` is its number, the count of the cells born before it since the
# Tx's start (the C's val_pair, whose cell is the bump's next). A run that
# reads it finds it fresh, hot or cold by that number.
def Val.pair(at: Nat, a: nanobend.Val, b: nanobend.Val) -> nanobend.Val:
  nanobend.VTup{nanobend.CBorn{at}, a, b}

# A hash's value, its 3 pairs born from `at` on: the last first.
def Hash.val(h: hash.Hash, +at: Nat) -> nanobend.Val:
  match h:
    case hash.Hash{a, b, c, d}:
      v = Val.pair(at, nanobend.VNum{c}, nanobend.VNum{d})
      v = Val.pair(1n+at, nanobend.VNum{b}, v)
      Val.pair(2n+at, nanobend.VNum{a}, v)

# The numbers of the n pairs that v starts with, then the number that they
# leave: none if v is not that.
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
      +z = word.U64.zero()
      hash.Hash{z, z, z, z}

# Takes a Hash apart: of a value that is none, 32 zeros.
def Val.hash(v: nanobend.Val) -> hash.Hash:
  Val.hash.go(Val.numbs(3n, v))

# Data
# ----

# The list of the numbers, a pair each, born from `at` on: the last
# number's first (the C's data_val builds the list from its end). A sign
# over a pair has no cell.
def Data.val(numbs: List<&2, word.U64>, +at: Nat) -> nanobend.Val:
  match numbs:
    case Nil{}:
      nanobend.Val.sign(nanobend.VOne{}, False{})
    case n <> +numbs:
      here = Nat.add(at, List.length(&2, word.U64, numbs))
      v = Val.pair(here, nanobend.VNum{n}, Data.val(numbs, at))
      nanobend.Val.sign(v, True{})
