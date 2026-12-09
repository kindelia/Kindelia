# NanoBend
# ========
#
# The Linear Language, the language of Kindelia's contracts and of its
# transactions' bodies: first-order functions over units, sums, pairs and
# numbers of 64 bits, where a function uses each value once, unless a λ of
# it says that its variable is erased (λ-x.) or shared (λ+x.). SPEC.md
# states it (section 6: the files that load, what a run counts) and what
# a value weighs (section 5). This file is the twin of clang/nanobend.c:
# the same files load, or are refused for the same reason, and a run that
# ends gives the same value, counts the same work and the same cold
# reads, and leaves the same size.
#
# What has no twin here. The C compiles each definition, in one pass, to
# the processor's own code: its Assembler, its Path and its Compiler have
# none, nor have the heap's cells, their sharing and their erasure. Here
# a run walks the tree of λs that the parser made, and a value is a
# datatype: so it says what it is, and what the C reads by a type
# (val_side, val_open) is read here with none. Nothing is global: a load
# takes the Book and gives it back, and a run takes what its transaction
# has at hand (Heat) and gives back what it leaves. The C writes a file's
# types and entries in the Book as it reads, and takes them back if the
# load fails: here they are put after the given Book's at the load's end,
# which writes no other. A run of the C whose stack would pass 2^33 bytes
# ends "out of stack": the C says that no run of 2^28 work reaches it (16
# bytes of stack a unit of work at most: measured there, not proved). No
# run ends so here.
# When a run fails, that it fails is the same as in the C; why it does
# is the same where the order of a term's parts is (Evaluator, below):
# SPEC.md does not say the order.
#
# A file's text is a String of its bytes, a char a byte (0 to 255), as
# the C parses bytes: "⊤" is three of them. A work count is a Nat.
#
# A def that names itself where its argument is no part of the one it
# got does so by a count that it takes one of, its gas, set so that the
# count never ends first: the parser's is more than a file nests, the
# equality's more than a file's types can be joined, a run's more than
# the calls that its work pays.

import Base
import ./word.bend as word

# Types
# -----

# A type (the C's Type: here Type is the language's own word), by the
# numbers of its parts in the Book's types. TNil is no type: what a
# constant takes, and entry 0.
type Typ is Data:
  TNil{}
  TBot{}
  TTop{}
  TU64{}
  TSum{a: U32, b: U32}
  TAnd{a: U32, b: U32}

# An operation on numbers, as it is written.
type Oper is Data:
  OAdd{}
  OSub{}
  OMlh{}
  OMul{}
  ODiv{}
  OMod{}
  OAnd{}
  OIor{}
  OXor{}
  OShl{}
  OShr{}
  OEql{}
  OLth{}

# The cell of a pair or of a sign: none (a sign with no cell; a pair
# that a call handed, or that a hand made and no run numbered yet); a
# kept one, which a keep (Val.kept) left, with all its parts, kept too;
# or one born in a run, the `at`-th of the run's cells (from 0).
type Cell is Data:
  CBare{}
  CKept{}
  CBorn{at: Nat}

# A value: $, a number, a pair, or a value under a sign ("-": False). A
# pair and a sign are old (kept) or new, as the C's cells are KEPT or
# not; one that a run or a hand makes is new, even when an old one is
# equal to it, and an old one taken apart gives its parts, old.
type Val is Data:
  VOne{}
  VNum{numb: word.U64}
  VTup{cell: Cell, a: Val, b: Val}
  VInj{cell: Cell, x: Bool, a: Val}

# A term, which starts at line `at` of the file: an expression (x is a
# Var's variable, an Inj's side, a Cal's function, a Num's number, an
# Opr's operation, of a and b; a Var's b says that its body uses the
# variable again after it; a Cal of a constant has no argument, a is Non,
# and holds the constant's tree, b, so a run that enters it enters a part
# of the term), or a λ over the tree a: Lam (x is its name, and b how
# often a body uses it: once, never (λ-x.) or any number of times, 2
# (λ+x.)), Uni, Get, or Mat, over its "-:" arm a and its "+:" arm b. Non
# is no term: an arm left out.
type Term is Data:
  Non{}
  Var{at: U32, x: U32, b: Bool}
  One{at: U32}
  Inj{at: U32, x: Bool, a: Term}
  Tup{at: U32, a: Term, b: Term}
  Cal{at: U32, x: U32, a: Term, b: Term}
  Num{at: U32, x: word.U64}
  Opr{at: U32, x: Oper, a: Term, b: Term}
  Lam{at: U32, x: U32, a: Term, b: U32}
  Uni{at: U32, a: Term}
  Get{at: U32, a: Term}
  Mat{at: U32, a: Term, b: Term}

# A name, and the variable in scope that has it: its number, from 1 (0:
# none).
type Name is Data:
  Name{text: String, var: U32}

# A variable in scope, the outermost first: its name, its type, how often
# a body may use it (its λ's b), and how often the body numbered `body`
# does.
type Bind is Data:
  Bind{name: U32, typ: U32, mark: U32, uses: U32, body: U32}

# A function or a constant (arg = 0), under its name's id: its name, its
# two types and its tree. One of another file has that file's functions
# too, which its tree's calls name: so has the code of a Book's entry,
# which a run enters; and under a name of the file at hand it has the
# number of its entry and one (`entry`; 0: a function of this file).
type Fun is Data:
  Fun{
    name: String,
    arg: U32,
    ret: U32,
    tree: Term,
    book: Maybe<&2, word.Tab<Fun>>,
    entry: U32,
  }

# The Book's entry of a definition kept: its name; an alias's type, or
# else a function's two types (arg = 0: a constant's) and its code.
type Def is Data:
  Def{name: String, typ: U32, arg: U32, ret: U32, code: Fun}

# The Book: the types and the entries of the files kept, in the order
# they came. The types' first room is the body's.
type Book is Data:
  Book{types: word.Tab<Typ>, types_len: U32, defs: word.Tab<Def>, defs_len: U32}

# Where the Book stands: going back to a mark forgets every file kept
# after it.
type Mark is Data:
  Mark{types: U32, book: U32}

# What a body's load gives: the Book, and the body's last function or
# constant, if it has one.
type Body is Data:
  Body{book: Book, last: Maybe<&2, Def>}

# A value and a count of cells.
type Born is Data:
  Born{val: Val, cells: Nat}

# The hot pages of a transaction's cells: the last HOT() that a cold read
# entered, the last first (R.far).
def Hot() -> Data:
  List<&2, Nat>

# What a run has at hand, and its transaction's next run after it: the
# work left; how many cells were born since the transaction's start, by
# its runs or by hand; the hot pages; and the spare, what its cold reads
# may still count (the C's LEFT).
type Heat is Data:
  Heat{left: Nat, cells: Nat, hot: Hot(), spare: Nat}

# What a run gave, and what it leaves at hand.
type Run is Data:
  Run{gave: Val, heat: Heat}

# The file's text that is left to parse, and its line.
type Rest is Data:
  Rest{src: String, line: U32}

# The names of the file at hand, by their text and by their ids, from 1.
type Names is Data:
  Names{ids: Map<&2, U32>, tab: word.Tab<Name>, len: U32}

# The file's own tables: its names, and under each name's id its alias
# and its function; of each type of the file, the one found equal to it.
type Page is Data:
  Page{
    names: Names,
    alias: word.Tab<U32>,
    funs: word.Tab<Fun>,
    same: word.Tab<U32>,
  }

# The variables in scope, and how many; the number of the body at hand;
# the variables that a body's later part uses.
type Vars is Data:
  Vars{tab: word.Tab<Bind>, len: U32, body: U32, used: List<&2, U32>}

# The file's unit: its first type, how many types are its own, the Book's
# length before it, and whether it is the body.
type Home is Data:
  Home{types_from: U32, types_own: U32, book_base: U32, loose: Bool}

# What a load has at hand.
type Load is Data:
  Load{rest: Rest, book: Book, page: Page, vars: Vars, home: Home}

# What a step of a load gives: why it ends, or a value and the load.
type Out<-A: Data> is Data:
  Bad{why: String}
  Got{val: A, load: Load}

# What a step of a run gives: why the run ends, or a value and what the
# run then has.
type Ran<-A: Data> is Data:
  End{why: String}
  Has{val: A, heat: Heat}

# Which of the pairs that an argument writes its call hands (MTup: this
# one, and of its two parts those said): the others are born (MAny).
type Mask is Data:
  MAny{}
  MTup{a: Mask, b: Mask}

# What a function's head asks of a place of its argument: nothing (it
# is not reached: an arm left out), that it be erased, that it be whole
# (a variable takes it, or a body is reached with it still to take), or
# that it be taken apart, and of its two parts what is said.
type Claim is Data:
  KNone{}
  KDrop{}
  KWhole{}
  KOpen{a: Claim, b: Claim}

# What a call has at hand: its function's name, its file's functions,
# the values of its variables, how many they are, and the values still to
# take: a pair of the next one and of the rest ($: none is left).
type Frame is Data:
  Frame{
    name: String,
    funs: word.Tab<Fun>,
    vars: word.Tab<Val>,
    size: U32,
    todo: Val,
  }

# Constants
# ---------

# The words that the C parses as bytes of UTF-8: ⊤, ⊥, μ, λ and →.
def Sym.top() -> String:
  SCon{Chr{226}, SCon{Chr{138}, SCon{Chr{164}, SNil{}}}}

def Sym.bot() -> String:
  SCon{Chr{226}, SCon{Chr{138}, SCon{Chr{165}, SNil{}}}}

def Sym.fix() -> String:
  SCon{Chr{206}, SCon{Chr{188}, SNil{}}}

def Sym.lam() -> String:
  SCon{Chr{206}, SCon{Chr{187}, SNil{}}}

def Sym.to() -> String:
  SCon{Chr{226}, SCon{Chr{134}, SCon{Chr{146}, SNil{}}}}

# What a Tx pays, of its work, for a file that it reaches for the first
# time: REACH_WORK, and REACH_BYTE a byte of the file's text.
def REACH_WORK() -> Nat:
  4096n

def REACH_BYTE() -> Nat:
  64n

# How many bytes a file has at most, less one.
def File.most() -> U32:
  65535

# Whether n is at most m less i: i counts up to m. (A count in words:
# a proof can not compare a number with a Nat written 65535n, which is
# that many steps deep for the checker.)
def Nat.fits.go(n: Nat, +i: U32, +m: U32) -> Bool:
  match n:
    case 0n:
      True{}
    case 1n+p:
      next = {_ => Nat.fits.go(p, (i + 1 : U32), m) : Unit -> Bool}
      word.Bool.if(Bool, U32.is_lt(i, m), next, _ => False{})

# Whether n is at most m.
def Nat.fits(n: Nat, m: U32) -> Bool:
  Nat.fits.go(n, 0, m)

# The type of the numbers: one node, which the Book starts with, after
# the body's room.
def Typ.numb() -> U32:
  65539

# The operations, as they are written, in the order they are tried.
def Oper.words() -> List<&2, String>:
  ["+", "-", "*^", "*", "/", "%", "&", "|", "^", "<<", ">>", "==", "<"]

# Code
# ----

# What a byte of the text is, by its code, as C's isspace, isdigit,
# isalnum and isxdigit say.
def Code.is_space(+c: U32) -> Bool:
  U32.is_eq(c, 32) || (U32.is_le(9, c) && U32.is_le(c, 13))

def Code.is_digit(+c: U32) -> Bool:
  U32.is_le(48, c) && U32.is_le(c, 57)

def Code.is_alpha(+c: U32) -> Bool:
  +d = (c .|. 32 : U32)
  U32.is_le(97, d) && U32.is_le(d, 122)

def Code.is_name(+c: U32) -> Bool:
  Code.is_alpha(c) || Code.is_digit(c) || U32.is_eq(c, 95)

def Code.is_hex(+c: U32) -> Bool:
  +d = (c .|. 32 : U32)
  Code.is_digit(c) || (U32.is_le(97, d) && U32.is_le(d, 102))

# Whether c is of the kind k: a name's (0), a decimal digit (1), a hex
# digit (2).
def Code.is(k: Nat, c: U32) -> Bool:
  match k:
    case 0n:
      Code.is_name(c)
    case 1n:
      Code.is_digit(c)
    case 2n+p:
      Code.is_hex(c)

# The value of the hex digit c.
def Code.digit(+c: U32) -> U32:
  +d = (c .|. 32 : U32)
  Bool.pick(U32, Code.is_digit(c), (c - 48 : U32), (d - 87 : U32))

# What an expression is, by its first byte: `$` (0), a number (1), an
# operation (2), "+" (3), "-" (4), "(" (5), or a name (6).
def Code.term(+c: U32) -> Nat:
  k = Bool.pick(Nat, U32.is_eq(c, 40), 5n, 6n)
  k = Bool.pick(Nat, U32.is_eq(c, 45), 4n, k)
  k = Bool.pick(Nat, U32.is_eq(c, 43), 3n, k)
  k = Bool.pick(Nat, U32.is_eq(c, 91), 2n, k)
  k = Bool.pick(Nat, Code.is_digit(c), 1n, k)
  Bool.pick(Nat, U32.is_eq(c, 36), 0n, k)

# List
# ----

# Whether x is one of xs.
def List.has(xs: List<&2, U32>, +x: U32) -> Bool:
  match xs:
    case Nil{}:
      False{}
    case Con{h, t}:
      U32.is_eq(h, x) || List.has(t, x)

# The first of xs: d if it has none.
def List.top(-A: Data, xs: List<&2, A>, d: A) -> A:
  match xs:
    case Nil{}:
      d
    case Con{h, t}:
      h

# Typ
# ---

def Typ.is_nil(t: Typ) -> Bool:
  match t:
    case TNil{}:
      True{}
    case _:
      False{}

def Typ.is_top(t: Typ) -> Bool:
  match t:
    case TTop{}:
      True{}
    case _:
      False{}

def Typ.is_u64(t: Typ) -> Bool:
  match t:
    case TU64{}:
      True{}
    case _:
      False{}

def Typ.is_sum(t: Typ) -> Bool:
  match t:
    case TSum{a, b}:
      True{}
    case _:
      False{}

def Typ.is_and(t: Typ) -> Bool:
  match t:
    case TAnd{a, b}:
      True{}
    case _:
      False{}

# The first part's type of a sum or of a pair (0: t is neither), and the
# second's.
def Typ.a(t: Typ) -> U32:
  match t:
    case TSum{a, b}:
      a
    case TAnd{a, b}:
      a
    case _:
      0

def Typ.b(t: Typ) -> U32:
  match t:
    case TSum{a, b}:
      b
    case TAnd{a, b}:
      b
    case _:
      0

def Typ.same_tag(a: Typ, b: Typ) -> Bool:
  match a b:
    case TNil{} TNil{}:
      True{}
    case TBot{} TBot{}:
      True{}
    case TTop{} TTop{}:
      True{}
    case TU64{} TU64{}:
      True{}
    case TSum{a, b} TSum{c, d}:
      True{}
    case TAnd{a, b} TAnd{c, d}:
      True{}
    case _ _:
      False{}

# Oper
# ----

def Oper.at(k: Nat) -> Oper:
  match k:
    case 0n:
      OAdd{}
    case 1n:
      OSub{}
    case 2n:
      OMlh{}
    case 3n:
      OMul{}
    case 4n:
      ODiv{}
    case 5n:
      OMod{}
    case 6n:
      OAnd{}
    case 7n:
      OIor{}
    case 8n:
      OXor{}
    case 9n:
      OShl{}
    case 10n:
      OShr{}
    case 11n:
      OEql{}
    case 12n+p:
      OLth{}

def Oper.is_cmp(o: Oper) -> Bool:
  match o:
    case OEql{}:
      True{}
    case OLth{}:
      True{}
    case _:
      False{}

# x shifted by y bits, left or right: 0 if y is 64 or more.
def Oper.shift(left: Bool, +x: word.U64, +y: word.U64) -> word.U64:
  +n = U32.to_nat(word.U64.lo(y))
  in = word.U64.is_lt(y, word.U64.from_u32(64))
  to = Bool.pick(word.U64, left, word.U64.shln(x, n), word.U64.shrn(x, n))
  Bool.pick(word.U64, in, to, word.U64.zero())

# The value of the operation o, of x and y: all arithmetic is unsigned,
# modulo 2^64, and total; a comparison gives a sum, -$ if it does not
# hold, +$ if it does.
def Oper.apply(o: Oper, x: word.U64, y: word.U64) -> Val:
  match o:
    case OAdd{}:
      VNum{word.U64.add(x, y)}
    case OSub{}:
      VNum{word.U64.sub(x, y)}
    case OMlh{}:
      VNum{word.U64.mulh(x, y)}
    case OMul{}:
      VNum{word.U64.mul(x, y)}
    case ODiv{}:
      VNum{word.U64.div(x, y)}
    case OMod{}:
      VNum{word.U64.mod(x, y)}
    case OAnd{}:
      VNum{word.U64.and(x, y)}
    case OIor{}:
      VNum{word.U64.or(x, y)}
    case OXor{}:
      VNum{word.U64.xor(x, y)}
    case OShl{}:
      VNum{Oper.shift(True{}, x, y)}
    case OShr{}:
      VNum{Oper.shift(False{}, x, y)}
    case OEql{}:
      VInj{CBare{}, word.U64.is_eq(x, y), VOne{}}
    case OLth{}:
      VInj{CBare{}, word.U64.is_lt(x, y), VOne{}}

# Mask, Born
# ----------

def Mask.a(m: Mask) -> Mask:
  match m:
    case MAny{}:
      MAny{}
    case MTup{a, b}:
      a

def Mask.b(m: Mask) -> Mask:
  match m:
    case MAny{}:
      MAny{}
    case MTup{a, b}:
      b

def Born.val(b: Born) -> Val:
  match b:
    case Born{val, cells}:
      val

def Born.cells(b: Born) -> Nat:
  match b:
    case Born{val, cells}:
      cells

def Heat.left(h: Heat) -> Nat:
  match h:
    case Heat{left, cells, hot, spare}:
      left

def Heat.cells(h: Heat) -> Nat:
  match h:
    case Heat{left, cells, hot, spare}:
      cells

def Heat.hot(h: Heat) -> Hot():
  match h:
    case Heat{left, cells, hot, spare}:
      hot

def Heat.spare(h: Heat) -> Nat:
  match h:
    case Heat{left, cells, hot, spare}:
      spare

# What a transaction starts with, or the command: all its work left, and
# spare; no cell born; no hot page.
def Heat.start(+work: Nat) -> Heat:
  Heat{work, 0n, Nil{}, work}

# Val
# ---

# A value is made and read by hand as the node makes and reads it. A
# number is VNum, and needs no call. What a hand makes has no cell's
# number: Val.born numbers its cells, as the C's hand does when it makes
# them.
def Val.pair(a: Val, b: Val) -> Val:
  VTup{CBare{}, a, b}

# v under one more sign: False is "-", True is "+".
def Val.sign(v: Val, side: Bool) -> Val:
  VInj{CBare{}, side, v}

# The outermost sign of v, and v without it.
def Val.side(v: Val) -> Maybe<(Bool & Val)>:
  match v:
    case VOne{}:
      None{}
    case VNum{n}:
      None{}
    case VTup{c, a, b}:
      None{}
    case VInj{c, x, a}:
      Some{(x, a)}

# The two parts of the pair v.
def Val.open(v: Val) -> Maybe<(Val & Val)>:
  match v:
    case VOne{}:
      None{}
    case VNum{n}:
      None{}
    case VTup{c, a, b}:
      Some{(a, b)}
    case VInj{c, x, a}:
      None{}

# The cells of v, which is under k signs: SPEC.md's section 5.
#
#   cells($)              = 0
#   cells(n : U64)        = 0            a number in a pair
#   cells((a, b))         = 1 + cells(a) + cells(b)
#   cells(k signs over $) = k > 40 ? (k - 1) / 20 - 1 : 0
#   cells(k signs over x) = (k - 1) / 20 + (x : U64 ? 1 : cells(x))
def Val.size.go(v: Val, k: Nat) -> Nat:
  match v k:
    case VOne{} 0n:
      0n
    case VOne{} 1n+p:
      Nat.sub(Nat.div(p, 20n), 1n)
    case VNum{n} 0n:
      0n
    case VNum{n} 1n+p:
      1n+Nat.div(p, 20n)
    case VTup{c, a, b} 0n:
      1n+Nat.add(Val.size.go(a, 0n), Val.size.go(b, 0n))
    case VTup{c, a, b} 1n+p:
      n = Nat.add(Val.size.go(a, 0n), Val.size.go(b, 0n))
      1n+Nat.add(Nat.div(p, 20n), n)
    case VInj{c, x, a} k:
      Val.size.go(a, 1n+k)

def Val.size(v: Val) -> Nat:
  Val.size.go(v, 0n)

# The room left after n cells: None if n is more.
def Nat.left(+room: Nat, +n: Nat) -> Maybe<&2, Nat>:
  left = {Some{Nat.sub(room, n)} : Maybe<&2, Nat>}
  Bool.pick(Maybe<&2, Nat>, Nat.is_le(n, room), left, None{})

# The room left after the cells of v, which is under k signs: None if
# they are more. The walk ends where the room does, so its steps grow
# with the room, and not with the value.
def Val.left.go(v: Val, k: Nat, room: Nat) -> Maybe<&2, Nat>:
  match v k:
    case VOne{} 0n:
      Some{room}
    case VOne{} 1n+p:
      Nat.left(room, Nat.sub(Nat.div(p, 20n), 1n))
    case VNum{n} 0n:
      Some{room}
    case VNum{n} 1n+p:
      Nat.left(room, 1n+Nat.div(p, 20n))
    case VTup{c, a, b} 0n:
      r = Nat.left(room, 1n)
      r = Maybe.bind(&2, Nat, Nat, r, r => Val.left.go(a, 0n, r))
      Maybe.bind(&2, Nat, Nat, r, r => Val.left.go(b, 0n, r))
    case VTup{c, a, b} 1n+p:
      r = Nat.left(room, 1n+Nat.div(p, 20n))
      r = Maybe.bind(&2, Nat, Nat, r, r => Val.left.go(a, 0n, r))
      Maybe.bind(&2, Nat, Nat, r, r => Val.left.go(b, 0n, r))
    case VInj{c, x, a} k:
      Val.left.go(a, 1n+k, room)

# The room left after v's cells: None if v has more cells than room.
# Val.size is what a value weighs; this is how a node weighs one that may
# share its parts without end, against what a Tx paid.
def Val.left(v: Val, room: Nat) -> Maybe<&2, Nat>:
  Val.left.go(v, 0n, room)

# v, old: each new pair and sign of it, kept. The walk stops at an old
# one, whose parts are old: its steps grow with what is new.
def Val.kept(v: Val) -> Val:
  match v:
    case VOne{}:
      VOne{}
    case VNum{n}:
      VNum{n}
    case VTup{CKept{}, a, b}:
      VTup{CKept{}, a, b}
    case VTup{c, a, b}:
      VTup{CKept{}, Val.kept(a), Val.kept(b)}
    case VInj{CKept{}, x, a}:
      VInj{CKept{}, x, a}
    case VInj{c, x, a}:
      VInj{CKept{}, x, Val.kept(a)}

# What keeping a new cell costs, in work: more than the keep's walk of
# that cell, and the loss of it to come, take of the machine.
def KEEP_WORK() -> Nat:
  256n

# What a run pays before it reads a kept cell: no cache may have it.
def KEPT_WORK() -> Nat:
  128n

# The far rule's numbers (R.far): a run's cell is fresh while the cells
# born less its number are under WINDOW; then it is of a page of
# CELL_PAGE cells, hot while among the last HOT that entered; a cold
# read counts COLD_WORK.
def WINDOW() -> Nat:
  262144n

def CELL_PAGE() -> Nat:
  1024n

def HOT() -> Nat:
  256n

def COLD_WORK() -> Nat:
  256n

# The boxes of k signs in a row: (k - 1) / 20.
def Val.boxes(k: Nat) -> Nat:
  match k:
    case 0n:
      0n
    case 1n+p:
      Nat.div(p, 20n)

# The boxes of the signs that v starts with, and of k more over them, in
# one row: one less if they are over `$`, where the first 20 that fill
# are no cell (they stay in the value, beside the next 20).
def Val.rows(v: Val, k: Nat) -> Nat:
  match v:
    case VOne{}:
      Nat.sub(Val.boxes(k), 1n)
    case VInj{c, x, a}:
      Val.rows(a, 1n+k)
    case _:
      Val.boxes(k)

# Whether the sign over v has a cell, which taking that sign off reads:
# a number's, or the box of the 20 signs under it: the one that v's signs
# have not, and they and one more have (Val.rows). So 20 signs over `$`
# are under no cell, and reading them back reads none.
def Val.boxed(+v: Val) -> Bool:
  match v:
    case VNum{n}:
      True{}
    case _:
      Nat.is_lt(Val.rows(v, 0n), Val.rows(v, 1n))

# A value whose cells are numbered, and the count after them.
def Val.born.sign(+x: Bool, +v: Val, +n: Nat) -> Born:
  yes = {Born{VInj{CBorn{n}, x, v}, 1n+n} : Born}
  Bool.pick(Born, Val.boxed(v), yes, Born{VInj{CBare{}, x, v}, n})

# v, each of its cells that is not kept taking its number, from n, in
# the order of a run's births: a pair after its two parts, a sign's cell
# after what is under it. So is born, before a run, the argument that a
# hand made.
def Val.born(v: Val, +n: Nat) -> Born:
  match v:
    case VOne{}:
      Born{VOne{}, n}
    case VNum{k}:
      Born{VNum{k}, n}
    case VTup{CKept{}, a, b}:
      Born{VTup{CKept{}, a, b}, n}
    case VTup{c, a, b}:
      +l = Val.born(a, n)
      +r = Val.born(b, Born.cells(l))
      Born{
        VTup{CBorn{Born.cells(r)}, Born.val(l), Born.val(r)},
        1n+Born.cells(r),
      }
    case VInj{CKept{}, x, a}:
      Born{VInj{CKept{}, x, a}, n}
    case VInj{c, x, a}:
      +r = Val.born(a, n)
      Val.born.sign(x, Born.val(r), Born.cells(r))

# v as a function of the shape m finds it at its entry, and how many
# kept pairs of the shape it read there: a function reads every pair of
# its shape that was not handed when it is entered, before any of its
# λ{} runs, so a kept one is read (and counted) then, whatever the arm
# taken does with it, and its λ! reads no more: here a pair of the
# shape has no cell from there on (it is taken apart or erased, never
# kept). The read of one that the run bore is R.enter's.
def Val.enter(v: Val, m: Mask) -> Born:
  match v m:
    case VTup{CKept{}, a, b} MTup{p, q}:
      +l = Val.enter(a, p)
      +r = Val.enter(b, q)
      Born{
        VTup{CBare{}, Born.val(l), Born.val(r)},
        1n+Nat.add(Born.cells(l), Born.cells(r)),
      }
    case VTup{c, a, b} MTup{p, q}:
      +l = Val.enter(a, p)
      +r = Val.enter(b, q)
      Born{
        VTup{CBare{}, Born.val(l), Born.val(r)},
        Nat.add(Born.cells(l), Born.cells(r)),
      }
    case v m:
      Born{v, 0n}

# The cell that a λ! reads to open v, or a λ{} to take v's sign (the
# sign's: a number's, or a box's): CBare if it has none.
def Val.cell(v: Val) -> Cell:
  match v:
    case VTup{c, a, b}:
      c
    case VInj{c, x, a}:
      c
    case _:
      CBare{}

# What a λ! pays to open v, over its own work: a kept pair's cell is
# read.
def Val.open_work(v: Val) -> Nat:
  match v:
    case VTup{CKept{}, a, b}:
      KEPT_WORK()
    case _:
      0n

# What a λ{} pays to take v's sign, over its own work: the sign's cell,
# if it has one and is kept, is read. A sign that a run put over a kept
# value is the run's, and so is its cell.
def Val.peel_work(v: Val) -> Nat:
  match v:
    case VInj{CKept{}, x, a}:
      Bool.pick(Nat, Val.boxed(a), KEPT_WORK(), 0n)
    case _:
      0n

# The room left after the new cells of v, which is under n new signs:
# None if they are more. A cell is its sign's, new when the sign is: a
# number's is the sign's over it, a box that of the sign over its 20. So
# new signs over old ones add the boxes that all have and the old had
# not; over a number, its cell, and over a pair, the pair's if it is new.
# An old pair or sign is not entered: its cells are old.
def Val.news.go(v: Val, n: Nat, room: Nat) -> Maybe<&2, Nat>:
  match v n:
    case VOne{} n:
      Nat.left(room, Val.rows(VOne{}, n))
    case VNum{m} 0n:
      Some{room}
    case VNum{m} 1n+p:
      Nat.left(room, 1n+Nat.div(p, 20n))
    case VTup{CKept{}, a, b} n:
      Nat.left(room, Val.boxes(n))
    case VTup{c, a, b} n:
      r = Nat.left(room, 1n+Val.boxes(n))
      r = Maybe.bind(&2, Nat, Nat, r, r => Val.news.go(a, 0n, r))
      Maybe.bind(&2, Nat, Nat, r, r => Val.news.go(b, 0n, r))
    case VInj{CKept{}, x, +a} n:
      Nat.left(room, Nat.sub(Val.rows(a, 1n+n), Val.rows(a, 1n)))
    case VInj{c, x, a} n:
      Val.news.go(a, 1n+n, room)

# The room left after v's new cells, counted as Val.size counts cells, an
# old part counting none: None if they are more than room. A new cell
# that v reaches twice counts twice, and the walk ends where the room
# does.
def Val.news(v: Val, room: Nat) -> Maybe<&2, Nat>:
  Val.news.go(v, 0n, room)

# What a value of a checked program is, where its type says so: a
# number's 64 bits (0 if it is none), a sign's side and what is under it,
# a pair's parts.
def Val.numb(v: Val) -> word.U64:
  match v:
    case VNum{n}:
      n
    case _:
      word.U64.zero()

def Val.x(v: Val) -> Bool:
  match v:
    case VInj{c, x, a}:
      x
    case _:
      False{}

def Val.a(v: Val) -> Val:
  match v:
    case VInj{c, x, a}:
      a
    case VTup{c, a, b}:
      a
    case _:
      VOne{}

def Val.b(v: Val) -> Val:
  match v:
    case VTup{c, a, b}:
      b
    case _:
      VOne{}

# Term
# ----

# The line where the term t starts: 0 if it is none.
def Term.at(t: Term) -> U32:
  match t:
    case Non{}:
      0
    case Var{at, x, b}:
      at
    case One{at}:
      at
    case Inj{at, x, a}:
      at
    case Tup{at, a, b}:
      at
    case Cal{at, x, a, b}:
      at
    case Num{at, x}:
      at
    case Opr{at, x, a, b}:
      at
    case Lam{at, x, a, b}:
      at
    case Uni{at, a}:
      at
    case Get{at, a}:
      at
    case Mat{at, a, b}:
      at

def Term.is_non(t: Term) -> Bool:
  match t:
    case Non{}:
      True{}
    case _:
      False{}

def Term.is_var(t: Term) -> Bool:
  match t:
    case Var{at, x, b}:
      True{}
    case _:
      False{}

def Term.is_num(t: Term) -> Bool:
  match t:
    case Num{at, x}:
      True{}
    case _:
      False{}

# Whether a run has code for the expression t before the operation it is
# an operand of: not for a variable, read when the operation runs, nor
# for a number, counted with it.
def Term.is_code(+t: Term) -> Bool:
  Bool.not(Term.is_var(t) || Term.is_num(t))

# Name
# ----

def Name.text(n: Name) -> String:
  match n:
    case Name{text, var}:
      text

def Name.var(n: Name) -> U32:
  match n:
    case Name{text, var}:
      var

# Bind
# ----

# The variable b, used once more by the body numbered n.
def Bind.use(b: Bind, +n: U32) -> Bind:
  match b:
    case Bind{name, typ, mark, uses, body}:
      uses = Bool.pick(U32, U32.is_eq(body, n), (uses + 1 : U32), 1)
      Bind{name, typ, mark, uses, n}

def Bind.name(b: Bind) -> U32:
  match b:
    case Bind{name, typ, mark, uses, body}:
      name

def Bind.typ(b: Bind) -> U32:
  match b:
    case Bind{name, typ, mark, uses, body}:
      typ

# Whether the body numbered n uses b as often as its λ says; and how
# often it does.
def Bind.uses(b: Bind, n: U32) -> U32:
  match b:
    case Bind{name, typ, mark, uses, body}:
      Bool.pick(U32, U32.is_eq(body, n), uses, 0)

def Bind.fits(+b: Bind, n: U32) -> Bool:
  match b:
    case Bind{name, typ, +mark, uses, body}:
      U32.is_eq(mark, 2) || U32.is_eq(Bind.uses(b, n), mark)

# Fun
# ---

def Fun.none() -> Fun:
  Fun{"", 0, 0, Non{}, None{}, 0}

def Fun.name(f: Fun) -> String:
  match f:
    case Fun{name, arg, ret, tree, book, entry}:
      name

def Fun.arg(f: Fun) -> U32:
  match f:
    case Fun{name, arg, ret, tree, book, entry}:
      arg

def Fun.ret(f: Fun) -> U32:
  match f:
    case Fun{name, arg, ret, tree, book, entry}:
      ret

def Fun.tree(f: Fun) -> Term:
  match f:
    case Fun{name, arg, ret, tree, book, entry}:
      tree

# The functions that the tree of f names: its file's.
def Fun.home(f: Fun, funs: word.Tab<Fun>) -> word.Tab<Fun>:
  match f:
    case Fun{name, arg, ret, tree, None{}, entry}:
      funs
    case Fun{name, arg, ret, tree, Some{home}, entry}:
      home

def Fun.is_whole(f: Fun) -> Bool:
  match f:
    case Fun{name, arg, ret, tree, book, entry}:
      Bool.not(Term.is_non(tree)) && U32.is_zero(arg)

def Fun.is_own(f: Fun) -> Bool:
  match f:
    case Fun{name, arg, ret, tree, None{}, entry}:
      Bool.not(U32.is_zero(ret))
    case Fun{name, arg, ret, tree, Some{funs}, entry}:
      False{}

def Fun.entry(f: Fun) -> U32:
  match f:
    case Fun{name, arg, ret, tree, book, entry}:
      entry

# f, as the name of the file at hand has it: the code of the Book's
# entry numbered n (an alias has no code, and stays as it is).
def Fun.booked(f: Fun, n: U32, alias: Bool) -> Fun:
  match f alias:
    case Fun{name, arg, ret, tree, book, entry} False{}:
      Fun{name, arg, ret, tree, book, (n + 1 : U32)}
    case f alias:
      f

# Def
# ---

def Def.none() -> Def:
  Def{"", 0, 0, 0, Fun.none()}

# The function that a name of the Book's entry d has: its code.
def Def.fun(d: Def) -> Fun:
  match d:
    case Def{name, typ, arg, ret, code}:
      code

def Def.typ(d: Def) -> U32:
  match d:
    case Def{name, typ, arg, ret, code}:
      typ

# d, its code naming the functions `funs` of its file.
def Def.close(d: Def, funs: word.Tab<Fun>) -> Def:
  match d:
    case Def{name, typ, arg, ret, Fun{text, a, r, tree, none, entry}}:
      Def{name, typ, arg, ret, Fun{text, a, r, tree, Some{funs}, entry}}

# String
# ------

# The code of s's first byte: 0 if it has none.
def String.code(s: String) -> U32:
  match s:
    case SNil{}:
      0
    case SCon{Chr{c}, t}:
      c

# The bytes of s before its first that is not of the kind k.
def String.run(s: String, +k: Nat) -> String:
  match s:
    case SNil{}:
      SNil{}
    case SCon{Chr{+c}, t}:
      in = Code.is(k, c)
      word.Bool.if(String, in, _ => SCon{Chr{c}, String.run(t, k)}, _ => SNil{})

# The bytes of s before its first zero byte: a C string.
def String.cut(s: String) -> String:
  match s:
    case SNil{}:
      SNil{}
    case SCon{Chr{+c}, t}:
      word.Bool.if(
        String,
        U32.is_zero(c),
        _ => SNil{},
        _ => SCon{Chr{c}, String.cut(t)}
      )

# s without the spaces and the comments it starts with, and its line, l
# being that of s: `com` says that s starts inside a comment, which ends
# with its line.
def String.skip(s: String, +l: U32, com: Bool) -> Rest:
  match s com:
    case SNil{} _:
      Rest{SNil{}, l}
    case SCon{Chr{+c}, +t} True{}:
      +line = U32.is_eq(c, 10)
      String.skip(t, (l + Bool.to_u32(line) : U32), Bool.not(line))
    case SCon{Chr{+c}, +t} False{}:
      +line = U32.is_eq(c, 10)
      +com = U32.is_eq(c, 47) && U32.is_eq(String.code(t), 47)
      +m = (l + Bool.to_u32(line) : U32)
      on = Code.is_space(c) || com
      word.Bool.if(
        Rest,
        on,
        _ => String.skip(t, m, com),
        _ => Rest{SCon{Chr{c}, t}, l}
      )

# The number that the digits s write in `base`, after acc: None if it is
# 2^64 or more.
def String.numb(s: String, +base: U32, +acc: word.U64) -> Maybe<&2, word.U64>:
  match s:
    case SNil{}:
      Some{acc}
    case SCon{Chr{c}, t}:
      +b = word.U64.from_u32(base)
      +n = word.U64.mul(acc, b)
      +m = word.U64.add(n, word.U64.from_u32(Code.digit(c)))
      high = Bool.not(word.U64.is_zero(word.U64.mulh(acc, b)))
      past = high || word.U64.is_lt(m, n)
      word.Bool.if(
        Maybe<&2, word.U64>,
        past,
        _ => None{},
        _ => String.numb(t, base, m)
      )

# Rest
# ----

# r without the spaces and the comments that it starts with.
def Rest.skip(r: Rest) -> Rest:
  match r:
    case Rest{src, line}:
      String.skip(src, line, False{})

# The code of r's next byte: 0 at the end.
def Rest.code(r: Rest) -> U32:
  match r:
    case Rest{src, line}:
      String.code(src)

def Rest.line(r: Rest) -> U32:
  match r:
    case Rest{src, line}:
      line

# Whether the text w comes next.
def Rest.has(r: Rest, w: String) -> Bool:
  match r:
    case Rest{src, line}:
      String.starts_with(src, w)

# The bytes of the kind k that come next.
def Rest.run(r: Rest, k: Nat) -> String:
  match r:
    case Rest{src, line}:
      String.run(src, k)

# r without its n next bytes, none of which ends a line.
def Rest.drop(r: Rest, n: Nat) -> Rest:
  match r:
    case Rest{src, line}:
      Rest{String.drop(src, n), line}

# Names
# -----

# The id of the name `text`: 0 if the file has not that name.
def Names.find(n: Names, text: String) -> U32:
  match n:
    case Names{ids, tab, len}:
      Pair.snd(Map<&2, U32>, U32, Map.get(U32, 0, ids, text))

# n with one more name, `text`, whose id is n's length.
def Names.push(n: Names, +text: String) -> Names:
  match n:
    case Names{ids, tab, +len}:
      ids = Map.set(&2, U32, ids, text, len)
      tab = word.Tab.set(Name, tab, len, Name{text, 0})
      Names{ids, tab, (len + 1 : U32)}

def Names.len(n: Names) -> U32:
  match n:
    case Names{ids, tab, len}:
      len

# The name of id x.
def Names.get(n: Names, x: U32) -> Name:
  match n:
    case Names{ids, tab, len}:
      word.Tab.get(Name, Name{"", 0}, tab, x)

# n, the name of id x having the variable v.
def Names.set_var(n: Names, +x: U32, v: U32) -> Names:
  match n:
    case Names{ids, +tab, len}:
      text = Name.text(word.Tab.get(Name, Name{"", 0}, tab, x))
      Names{ids, word.Tab.set(Name, tab, x, Name{text, v}), len}

# Page
# ----

# The tables of a file before its first byte: no name has the id 0.
def Page.none() -> Page:
  names = {Names{Map.new(&2, U32), word.Tip{}, 1} : Names}
  Page{names, word.Tip{}, word.Tip{}, word.Tip{}}

def Page.names(p: Page) -> Names:
  match p:
    case Page{names, alias, funs, same}:
      names

def Page.alias(p: Page) -> word.Tab<U32>:
  match p:
    case Page{names, alias, funs, same}:
      alias

def Page.funs(p: Page) -> word.Tab<Fun>:
  match p:
    case Page{names, alias, funs, same}:
      funs

def Page.same(p: Page) -> word.Tab<U32>:
  match p:
    case Page{names, alias, funs, same}:
      same

def Page.set_names(p: Page, names: Names) -> Page:
  match p:
    case Page{old, alias, funs, same}:
      Page{names, alias, funs, same}

def Page.set_alias(p: Page, alias: word.Tab<U32>) -> Page:
  match p:
    case Page{names, old, funs, same}:
      Page{names, alias, funs, same}

def Page.set_funs(p: Page, funs: word.Tab<Fun>) -> Page:
  match p:
    case Page{names, alias, old, same}:
      Page{names, alias, funs, same}

def Page.set_same(p: Page, same: word.Tab<U32>) -> Page:
  match p:
    case Page{names, alias, funs, old}:
      Page{names, alias, funs, same}

# Vars
# ----

def Vars.len(v: Vars) -> U32:
  match v:
    case Vars{tab, len, body, used}:
      len

def Vars.body(v: Vars) -> U32:
  match v:
    case Vars{tab, len, body, used}:
      body

def Vars.used(v: Vars) -> List<&2, U32>:
  match v:
    case Vars{tab, len, body, used}:
      used

# The variable numbered x.
def Vars.get(v: Vars, x: U32) -> Bind:
  match v:
    case Vars{tab, len, body, used}:
      word.Tab.get(Bind, Bind{0, 0, 0, 0, 0}, tab, x)

def Vars.set(v: Vars, x: U32, b: Bind) -> Vars:
  match v:
    case Vars{tab, len, body, used}:
      Vars{word.Tab.set(Bind, tab, x, b), len, body, used}

def Vars.set_len(v: Vars, len: U32) -> Vars:
  match v:
    case Vars{tab, old, body, used}:
      Vars{tab, len, body, used}

def Vars.set_body(v: Vars, body: U32) -> Vars:
  match v:
    case Vars{tab, len, old, used}:
      Vars{tab, len, body, used}

def Vars.set_used(v: Vars, used: List<&2, U32>) -> Vars:
  match v:
    case Vars{tab, len, body, old}:
      Vars{tab, len, body, used}

# Home
# ----

def Home.types_from(h: Home) -> U32:
  match h:
    case Home{types_from, types_own, book_base, loose}:
      types_from

def Home.book_base(h: Home) -> U32:
  match h:
    case Home{types_from, types_own, book_base, loose}:
      book_base

def Home.loose(h: Home) -> Bool:
  match h:
    case Home{types_from, types_own, book_base, loose}:
      loose

# Whether the type t is of the file at hand: another file's is not, nor
# what the Book starts with.
def Home.own(h: Home, +t: U32) -> Bool:
  match h:
    case Home{+types_from, types_own, book_base, loose}:
      in = U32.is_lt((t - types_from : U32), types_own)
      U32.is_le(types_from, t) && in

# Book
# ----

def Book.types_len(book: Book) -> U32:
  match book:
    case Book{types, types_len, defs, defs_len}:
      types_len

# How many entries the Book has.
def Book.size(book: Book) -> U32:
  match book:
    case Book{types, types_len, defs, defs_len}:
      defs_len

# The type numbered t.
def Book.type(book: Book, t: U32) -> Typ:
  match book:
    case Book{types, types_len, defs, defs_len}:
      word.Tab.get(Typ, TNil{}, types, t)

def Book.set_type(book: Book, t: U32, typ: Typ) -> Book:
  match book:
    case Book{types, types_len, defs, defs_len}:
      Book{word.Tab.set(Typ, types, t, typ), types_len, defs, defs_len}

# The Book with one more type, whose number is the types' length.
def Book.type_push(book: Book, typ: Typ) -> Book:
  match book:
    case Book{types, +types_len, defs, defs_len}:
      types = word.Tab.set(Typ, types, types_len, typ)
      Book{types, (types_len + 1 : U32), defs, defs_len}

# The Book's entry of the number n: one with no name, if it has none.
def Book.def(book: Book, n: U32) -> Def:
  match book:
    case Book{types, types_len, defs, defs_len}:
      word.Tab.get(Def, Def.none(), defs, n)

# The Book with one more entry, d, whose number is the Book's size.
def Book.def_push(book: Book, d: Def) -> Book:
  match book:
    case Book{types, types_len, defs, +defs_len}:
      defs = word.Tab.set(Def, defs, defs_len, d)
      Book{types, types_len, defs, (defs_len + 1 : U32)}

# Whether a table of the Book has fewer than the same table of `given`.
def Book.under(book: Book, given: Book) -> Bool:
  match book given:
    case Book{t, types_len, d, defs_len} Book{types, tl, defs, dl}:
      U32.is_lt(types_len, tl) || U32.is_lt(defs_len, dl)

# Whether the Book's tables have room for a file of n bytes, a type a
# byte and two, an entry a byte: no table has 2^32.
def Book.fits(book: Book, +n: U32) -> Bool:
  match book:
    case Book{types, +types_len, defs, +defs_len}:
      fits = U32.is_le(types_len, (types_len + n + 2 : U32))
      fits && U32.is_le(defs_len, (defs_len + n : U32))

def Book.set_types_len(book: Book, n: U32) -> Book:
  match book:
    case Book{types, types_len, defs, defs_len}:
      Book{types, n, defs, defs_len}

# Load
# ----

def Load.rest(s: Load) -> Rest:
  match s:
    case Load{rest, book, page, vars, home}:
      rest

def Load.book(s: Load) -> Book:
  match s:
    case Load{rest, book, page, vars, home}:
      book

def Load.page(s: Load) -> Page:
  match s:
    case Load{rest, book, page, vars, home}:
      page

def Load.vars(s: Load) -> Vars:
  match s:
    case Load{rest, book, page, vars, home}:
      vars

def Load.home(s: Load) -> Home:
  match s:
    case Load{rest, book, page, vars, home}:
      home

def Load.set_rest(s: Load, rest: Rest) -> Load:
  match s:
    case Load{old, book, page, vars, home}:
      Load{rest, book, page, vars, home}

def Load.set_book(s: Load, book: Book) -> Load:
  match s:
    case Load{rest, old, page, vars, home}:
      Load{rest, book, page, vars, home}

def Load.set_page(s: Load, page: Page) -> Load:
  match s:
    case Load{rest, book, old, vars, home}:
      Load{rest, book, page, vars, home}

def Load.set_vars(s: Load, vars: Vars) -> Load:
  match s:
    case Load{rest, book, page, old, home}:
      Load{rest, book, page, vars, home}

# Hands
# -----

# What two arms ask of a place: whole if one asks so; else taken apart
# if one does, its parts by what both ask of them, and whole if the
# other erases it (under a pair that an arm erases no place is asked
# apart); else erased if one erases it; else nothing.
def Claim.join(x: Claim, y: Claim) -> Claim:
  match x y:
    case KNone{} y:
      y
    case KWhole{} y:
      KWhole{}
    case KDrop{} KNone{}:
      KDrop{}
    case KDrop{} KWhole{}:
      KWhole{}
    case KDrop{} KDrop{}:
      KDrop{}
    case KDrop{} KOpen{c, d}:
      KOpen{KWhole{}, KWhole{}}
    case KOpen{a, b} KNone{}:
      KOpen{a, b}
    case KOpen{a, b} KWhole{}:
      KWhole{}
    case KOpen{a, b} KDrop{}:
      KOpen{KWhole{}, KWhole{}}
    case KOpen{a, b} KOpen{c, d}:
      KOpen{Claim.join(a, c), Claim.join(b, d)}

def Claims.join(xs: List<&2, Claim>, ys: List<&2, Claim>) -> List<&2, Claim>:
  match xs ys:
    case Nil{} ys:
      ys
    case Con{x, xs} Nil{}:
      Con{x, xs}
    case Con{x, xs} Con{y, ys}:
      Con{Claim.join(x, y), Claims.join(xs, ys)}

def Claims.head(cs: List<&2, Claim>) -> Claim:
  match cs:
    case Nil{}:
      KNone{}
    case Con{c, r}:
      c

def Claims.tail(cs: List<&2, Claim>) -> List<&2, Claim>:
  match cs:
    case Nil{}:
      Nil{}
    case Con{c, r}:
      r

# Each of n things still to take, whole.
def Claims.whole(n: Nat) -> List<&2, Claim>:
  match n:
    case 0n:
      Nil{}
    case 1n+p:
      Con{KWhole{}, Claims.whole(p)}

# What the head of a function's tree asks of the n things that it has
# still to take, the next one first: a λ! takes the next thing apart,
# and its two parts come next; λx. and λ+x. take it whole, and so does
# λ$; λ-x. erases it; a λ{} takes it, and what it uncovers is no place
# of the argument: each arm is walked with the same things, and what the
# arms ask is joined (an arm left out asks nothing); a body asks that
# every thing still to take be whole.
def Head.walk(head: Term, +n: Nat) -> List<&2, Claim>:
  match head n:
    case head 0n:
      Nil{}
    case Get{at, h} 1n+p:
      +cs = Head.walk(h, 2n+p)
      open = {KOpen{Claims.head(cs), Claims.head(Claims.tail(cs))} : Claim}
      Con{open, Claims.tail(Claims.tail(cs))}
    case Lam{at, x, h, b} 1n+p:
      Con{Bool.pick(Claim, U32.is_zero(b), KDrop{}, KWhole{}), Head.walk(h, p)}
    case Uni{at, h} 1n+p:
      Con{KWhole{}, Head.walk(h, p)}
    case Mat{at, a, b} 1n+p:
      l = Claims.tail(Head.walk(a, 1n+p))
      r = Claims.tail(Head.walk(b, 1n+p))
      Con{KWhole{}, Claims.join(l, r)}
    case Non{} 1n+p:
      Nil{}
    case head 1n+p:
      Claims.whole(1n+p)

# A function's shape: the places of its argument that its head takes
# apart (MTup), by what it asks of them.
def Claim.mask(c: Claim) -> Mask:
  match c:
    case KOpen{a, b}:
      MTup{Claim.mask(a), Claim.mask(b)}
    case _:
      MAny{}

# Whether the argument a writes a pair at every place of the shape m.
def Term.fits(a: Term, m: Mask) -> Bool:
  match a m:
    case a MAny{}:
      True{}
    case Tup{at, x, y} MTup{p, q}:
      Term.fits(x, p) && Term.fits(y, q)
    case a MTup{p, q}:
      False{}

# A function's shape: the places of its argument that its head takes
# apart.
def Fun.shape(g: Fun) -> Mask:
  Claim.mask(Claims.head(Head.walk(Fun.tree(g), 1n)))

# A call of a function of the same file (g, of no other file's table)
# whose argument writes a pair at every place of the function's shape
# hands exactly those pairs: none of them is born. If the argument fails
# to write a pair at one place of the shape, the call hands nothing; and
# a call of another file's function (a Book's entry) hands nothing.
def Fun.hands(g: Fun, +a: Term) -> Mask:
  match g:
    case Fun{name, arg, ret, tree, None{}, entry}:
      +m = Claim.mask(Claims.head(Head.walk(tree, 1n)))
      Bool.pick(Mask, Term.fits(a, m), m, MAny{})
    case Fun{name, arg, ret, tree, Some{funs}, entry}:
      MAny{}

# Frame
# -----

# The frame of a call: of the function or the constant that the name x
# has in f's file, with the values `todo` to take.
def Frame.call(f: Frame, x: U32, todo: Val) -> Frame:
  match f:
    case Frame{name, +funs, vars, size, old}:
      +g = word.Tab.get(Fun, Fun.none(), funs, x)
      Frame{Fun.name(g), Fun.home(g, funs), word.Tip{}, 0, todo}

# The tree of the function that the name x has in f's file.
def Frame.tree(f: Frame, x: U32) -> Term:
  match f:
    case Frame{name, funs, vars, size, todo}:
      Fun.tree(word.Tab.get(Fun, Fun.none(), funs, x))

# The pairs that a call of the name x, of f's file, hands of the
# argument a.
def Frame.hands(f: Frame, x: U32, a: Term) -> Mask:
  match f:
    case Frame{name, funs, vars, size, todo}:
      Fun.hands(word.Tab.get(Fun, Fun.none(), funs, x), a)

# The shape of the function that the name x has in f's file.
def Frame.shape(f: Frame, x: U32) -> Mask:
  match f:
    case Frame{name, funs, vars, size, todo}:
      Fun.shape(word.Tab.get(Fun, Fun.none(), funs, x))

def Frame.name(f: Frame) -> String:
  match f:
    case Frame{name, funs, vars, size, todo}:
      name

# The value of the variable numbered x.
def Frame.var(f: Frame, x: U32) -> Val:
  match f:
    case Frame{name, funs, vars, size, todo}:
      word.Tab.get(Val, VOne{}, vars, x)

# The next value to take.
def Frame.top(f: Frame) -> Val:
  match f:
    case Frame{name, funs, vars, size, todo}:
      Val.a(todo)

# f less the next value: a λ$ took it.
def Frame.pop(f: Frame) -> Frame:
  match f:
    case Frame{name, funs, vars, size, todo}:
      Frame{name, funs, vars, size, Val.b(todo)}

# f, a new variable naming the next value: a λx. took it.
def Frame.bind(f: Frame) -> Frame:
  match f:
    case Frame{name, funs, vars, +size, +todo}:
      vars = word.Tab.set(Val, vars, size, Val.a(todo))
      Frame{name, funs, vars, (size + 1 : U32), Val.b(todo)}

# f, the two parts of the next value coming next: a λ! took that pair.
def Frame.open(f: Frame) -> Frame:
  match f:
    case Frame{name, funs, vars, size, +todo}:
      +v = Val.a(todo)
      rest = Val.pair(Val.b(v), Val.b(todo))
      Frame{name, funs, vars, size, Val.pair(Val.a(v), rest)}

# f, what is under the next value's sign coming next: a λ{} took it.
def Frame.peel(f: Frame) -> Frame:
  match f:
    case Frame{name, funs, vars, size, +todo}:
      Frame{name, funs, vars, size, Val.pair(Val.a(Val.a(todo)), Val.b(todo))}

# P
# -

# A step of a load: from what the load has at hand, a value and what it
# then has, or why the load ends. A `do P<A>:` threads the load through
# its steps; a step that takes arguments is its def, less the load.
def P(A: Data) -> Type:
  @+s: Load -> Out<A>

def P.pure(-A: Data, x: A) -> P(A):
  +s => Got{x, s}

def P.bind.go(-A: Data, -B: Data, r: Out<A>, f: A -> P(B)) -> Out<B>:
  match r:
    case Bad{e}:
      Bad{e}
    case Got{x, s}:
      f(x)(s)

def P.bind(-A: Data, -B: Data, m: P(A), f: A -> P(B)) -> P(B):
  +s => P.bind.go(A, B, m(s), f)

# The step that f gives, made only when it runs: so a parser may name
# itself where its text goes on.
def P.lazy(-A: Data, f: Unit -> P(A)) -> P(A):
  +s => f(Unit{})(s)

# Ends the load, and says why, with the line `at` (0: no line).
def P.fail(-A: Data, +at: U32, why: String) -> P(A):
  line = String.append("line ", String.append(U32.show(at), ": "))
  text = Bool.pick(String, U32.is_zero(at), "", line)
  +s => Bad{String.append(text, why)}

def P.unit() -> P(Unit):
  P.pure(Unit, Unit{})

# Fails if b does not hold.
def P.must(b: Bool, at: U32, why: String) -> P(Unit):
  word.Bool.if(P(Unit), b, _ => P.unit(), _ => P.fail(Unit, at, why))

# m, and then x.
def P.then(m: P(Unit), x: U32) -> P(U32):
  do P<U32>:
    m
    return x

# Skips the spaces and the comments that come next.
def P.skip() -> P(Unit):
  +s => Got{Unit{}, Load.set_rest(s, Rest.skip(Load.rest(s)))}

# The line where the parser is: the C's `at = P`.
def P.line() -> P(U32):
  +s => Got{Rest.line(Load.rest(s)), s}

# The code of the next byte, which stays: 0 at the end.
def P.code() -> P(U32):
  +s => Got{Rest.code(Load.rest(s)), s}

# Skips the next n bytes.
def P.drop(n: Nat) -> P(Unit):
  +s => Got{Unit{}, Load.set_rest(s, Rest.drop(Load.rest(s), n))}

def P.find.go(+s: Load, w: String, hit: Bool, eat: Bool) -> Out<Bool>:
  match hit eat:
    case True{} True{}:
      Got{True{}, Load.set_rest(s, Rest.drop(Load.rest(s), String.length(w)))}
    case hit eat:
      Got{hit, s}

# Whether w comes next, with no skip: if so, and `eat`, takes it.
def P.find(+w: String, eat: Bool) -> P(Bool):
  +s => P.find.go(s, w, Rest.has(Load.rest(s), w), eat)

# Whether w comes next, after spaces: if so, skips it.
def P.take(w: String) -> P(Bool):
  do P<Bool>:
    P.skip()
    P.find(w, True{})

def P.need.end(ok: Bool, show: String) -> P(Unit):
  match ok:
    case True{}:
      P.unit()
    case False{}:
      do P<Unit>:
        at : U32 <- P.line()
        P.fail(Unit, at, String.append("expected ", show))

# w comes next, or the load ends: `show` is w as the error writes it.
def P.need(w: String, show: String) -> P(Unit):
  do P<Unit>:
    ok : Bool <- P.take(w)
    P.need.end(ok, show)

# Takes the bytes of the kind k that come next.
def P.run(k: Nat) -> P(String):
  do P<String>:
    run : String <- +s => Got{Rest.run(Load.rest(s), k), s}
    +run : String = run
    P.drop(String.length(run))
    return run

# Which of the words ws comes next, after spaces: its number, and it is
# skipped; or how many they are, if none does.
def P.which.next(m: P(Nat)) -> P(Nat):
  do P<Nat>:
    n : Nat <- m
    return 1n+n

def P.which(ws: List<&2, String>) -> P(Nat):
  match ws:
    case Nil{}:
      P.pure(Nat, 0n)
    case Con{w, ws}:
      do P<Nat>:
        hit : Bool <- P.take(w)
        next : P(Nat) = P.which.next(P.lazy(Nat, _ => P.which(ws)))
        Bool.pick(P(Nat), hit, P.pure(Nat, 0n), next)

def P.names() -> P(Names):
  +s => Got{Page.names(Load.page(s)), s}

def P.set_names(names: Names) -> P(Unit):
  +s => Got{Unit{}, Load.set_page(s, Page.set_names(Load.page(s), names))}

# The id of the name `text`: a new one, if the file had not that name.
def P.name_id(+text: String) -> P(U32):
  do P<U32>:
    n : Names <- P.names()
    +n : Names = n
    +x : U32 = Names.find(n, text)
    +new : Bool = U32.is_zero(x)
    P.set_names(Bool.pick(Names, new, Names.push(n, text), n))
    return Bool.pick(U32, new, Names.len(n), x)

# The text of the name of id x.
def P.text(x: U32) -> P(String):
  do P<String>:
    n : Names <- P.names()
    return Name.text(Names.get(n, x))

# The variable in scope that has the name of id x: its number, from 1.
def P.var(x: U32) -> P(U32):
  do P<U32>:
    n : Names <- P.names()
    return Name.var(Names.get(n, x))

def P.set_var(x: U32, v: U32) -> P(Unit):
  do P<Unit>:
    n : Names <- P.names()
    P.set_names(Names.set_var(n, x, v))

def P.alias(x: U32) -> P(U32):
  +s => Got{word.Tab.get(U32, 0, Page.alias(Load.page(s)), x), s}

def P.set_alias.go(x: U32, t: U32, +p: Page) -> Page:
  Page.set_alias(p, word.Tab.set(U32, Page.alias(p), x, t))

def P.set_alias(x: U32, t: U32) -> P(Unit):
  +s => Got{Unit{}, Load.set_page(s, P.set_alias.go(x, t, Load.page(s)))}

def P.fun(x: U32) -> P(Fun):
  +s => Got{word.Tab.get(Fun, Fun.none(), Page.funs(Load.page(s)), x), s}

def P.set_fun.go(x: U32, f: Fun, +p: Page) -> Page:
  Page.set_funs(p, word.Tab.set(Fun, Page.funs(p), x, f))

def P.set_fun(x: U32, f: Fun) -> P(Unit):
  +s => Got{Unit{}, Load.set_page(s, P.set_fun.go(x, f, Load.page(s)))}

def P.home() -> P(Home):
  +s => Got{Load.home(s), s}

# The type that t was found equal to (0: none): a type of another file is
# alone.
def P.same.go(+t: U32, +s: Load) -> U32:
  same = word.Tab.get(U32, 0, Page.same(Load.page(s)), t)
  Bool.pick(U32, Home.own(Load.home(s), t), same, 0)

def P.same(t: U32) -> P(U32):
  +s => Got{P.same.go(t, s), s}

def P.set_same.go(t: U32, r: U32, +p: Page) -> Page:
  Page.set_same(p, word.Tab.set(U32, Page.same(p), t, r))

def P.set_same(t: U32, r: U32) -> P(Unit):
  +s => Got{Unit{}, Load.set_page(s, P.set_same.go(t, r, Load.page(s)))}

def P.own(t: U32) -> P(Bool):
  +s => Got{Home.own(Load.home(s), t), s}

def P.names_len() -> P(U32):
  +s => Got{Names.len(Page.names(Load.page(s))), s}

def P.book() -> P(Book):
  +s => Got{Load.book(s), s}

def P.type(t: U32) -> P(Typ):
  +s => Got{Book.type(Load.book(s), t), s}

def P.set_type(t: U32, typ: Typ) -> P(Unit):
  +s => Got{Unit{}, Load.set_book(s, Book.set_type(Load.book(s), t, typ))}

# A new type: its number.
def P.type_new(typ: Typ) -> P(U32):
  +s =>
    +book = Load.book(s)
    Got{Book.types_len(book), Load.set_book(s, Book.type_push(book, typ))}

def P.def(n: U32) -> P(Def):
  +s => Got{Book.def(Load.book(s), n), s}

# The Book's next entry is d.
def P.def_new(d: Def) -> P(Unit):
  +s => Got{Unit{}, Load.set_book(s, Book.def_push(Load.book(s), d))}

# More steps than the file's types can be joined in: the gas of a walk
# over them.
def P.room.go(+s: Load) -> Nat:
  from = Home.types_from(Load.home(s))
  n = (Book.types_len(Load.book(s)) - from : U32)
  Nat.add(2n, U32.to_nat(n))

def P.room() -> P(Nat):
  +s => Got{P.room.go(s), s}

def P.vars() -> P(Vars):
  +s => Got{Load.vars(s), s}

def P.set_vars(vars: Vars) -> P(Unit):
  +s => Got{Unit{}, Load.set_vars(s, vars)}

# How many variables are in scope.
def P.vars_len() -> P(U32):
  +s => Got{Vars.len(Load.vars(s)), s}

def P.set_vars_len(n: U32) -> P(Unit):
  +s => Got{Unit{}, Load.set_vars(s, Vars.set_len(Load.vars(s), n))}

# The variable numbered v.
def P.scope(v: U32) -> P(Bind):
  +s => Got{Vars.get(Load.vars(s), v), s}

def P.set_scope(v: U32, b: Bind) -> P(Unit):
  +s => Got{Unit{}, Load.set_vars(s, Vars.set(Load.vars(s), v, b))}

# The number of the body at hand; `more` is added to it first.
def P.body(more: U32) -> P(U32):
  do P<U32>:
    v : Vars <- P.vars()
    +v : Vars = v
    +n : U32 = (Vars.body(v) + more : U32)
    P.set_vars(Vars.set_body(v, n))
    return n

# Whether the body at hand uses the variable x after where its walk is,
# which goes from its end: x is listed from now on.
def P.used(+x: U32) -> P(Bool):
  do P<Bool>:
    v : Vars <- P.vars()
    +v : Vars = v
    P.set_vars(Vars.set_used(v, Con{x, Vars.used(v)}))
    return List.has(Vars.used(v), x)

def P.set_used(used: List<&2, U32>) -> P(Unit):
  +s => Got{Unit{}, Load.set_vars(s, Vars.set_used(Load.vars(s), used))}

# Counts a use of variable x by the body at hand.
def P.use(+x: U32) -> P(Bind):
  do P<Bind>:
    b : Bind <- P.scope(x)
    n : U32 <- P.body(0)
    +b : Bind = Bind.use(b, n)
    P.set_scope(x, b)
    return b

# The step that the gas's end gives: never taken.
def P.deep(-A: Data) -> P(A):
  P.fail(A, 0, "the program is too big")

# R
# -

# A step of a run: from what the run has (Heat), a value and what it
# then has, or why the run ends.
def R(A: Data) -> Type:
  @+h: Heat -> Ran<A>

def R.pure(-A: Data, x: A) -> R(A):
  +h => Has{x, h}

def R.bind.go(-A: Data, -B: Data, r: Ran<A>, f: A -> R(B)) -> Ran<B>:
  match r:
    case End{why}:
      End{why}
    case Has{x, h}:
      f(x)(h)

def R.bind(-A: Data, -B: Data, m: R(A), f: A -> R(B)) -> R(B):
  +h => R.bind.go(A, B, m(h), f)

# The step that f gives, made only when it runs.
def R.lazy(-A: Data, f: Unit -> R(A)) -> R(A):
  +h => f(Unit{})(h)

def R.fail(-A: Data, why: String) -> R(A):
  +h => End{why}

def R.pay.if(
  k: Nat, left: Nat, cells: Nat, hot: Hot(), spare: Nat, short: Bool
) -> Ran<Unit>:
  match short:
    case True{}:
      End{"out of work"}
    case False{}:
      Has{Unit{}, Heat{Nat.sub(left, k), cells, hot, spare}}

def R.pay.go(+k: Nat, h: Heat) -> Ran<Unit>:
  match h:
    case Heat{+left, cells, hot, spare}:
      R.pay.if(k, left, cells, hot, spare, Nat.is_lt(left, k))

# Counts k: the run ends if less work is left.
def R.pay(+k: Nat) -> R(Unit):
  +h => R.pay.go(k, h)

def R.born.go(h: Heat) -> Ran<Nat>:
  match h:
    case Heat{left, +cells, hot, spare}:
      Has{cells, Heat{left, 1n+cells, hot, spare}}

# A cell is born: its number, the count of those born before it.
def R.born() -> R(Nat):
  +h => R.born.go(h)

# Whether the page n is one of ps.
def Hot.has(+n: Nat, ps: Hot()) -> Bool:
  match ps:
    case Nil{}:
      False{}
    case Con{p, rest}:
      Nat.is_eq(p, n) || Hot.has(n, rest)

# The first k of ps.
def Hot.first(k: Nat, ps: Hot()) -> Hot():
  match k ps:
    case 0n ps:
      Nil{}
    case 1n+k Nil{}:
      Nil{}
    case 1n+k Con{p, rest}:
      Con{p, Hot.first(k, rest)}

# A cold read: the page enters, in the place of the one that entered
# HOT() pages before it, and the spare is COLD_WORK() less: the run
# ends if it has less.
def R.far.cold(
  left: Nat, cells: Nat, hot: Hot(), +spare: Nat, page: Nat, short: Bool
) -> Ran<Unit>:
  match short:
    case True{}:
      End{"out of work"}
    case False{}:
      hot = Hot.first(HOT(), Con{page, hot})
      Has{Unit{}, Heat{left, cells, hot, Nat.sub(spare, COLD_WORK())}}

# The read of an old cell of the page `page`: free if the page is hot.
def R.far.old(
  left: Nat, cells: Nat, hot: Hot(), +spare: Nat, page: Nat, warm: Bool
) -> Ran<Unit>:
  match warm:
    case True{}:
      Has{Unit{}, Heat{left, cells, hot, spare}}
    case False{}:
      short = Nat.is_lt(spare, COLD_WORK())
      R.far.cold(left, cells, hot, spare, page, short)

# The read of the cell numbered `at`: free if the cell is fresh.
def R.far.new(
  left: Nat, cells: Nat, +hot: Hot(), spare: Nat, at: Nat, fresh: Bool
) -> Ran<Unit>:
  match fresh:
    case True{}:
      Has{Unit{}, Heat{left, cells, hot, spare}}
    case False{}:
      +page = Nat.div(at, CELL_PAGE())
      R.far.old(left, cells, hot, spare, page, Hot.has(page, hot))

def R.far.go(+at: Nat, h: Heat) -> Ran<Unit>:
  match h:
    case Heat{left, +cells, hot, spare}:
      fresh = Nat.is_lt(Nat.sub(cells, at), WINDOW())
      R.far.new(left, cells, hot, spare, at, fresh)

# The far rule: the read of the cell c, if a run bore it (a kept cell's
# read is paid as work: KEPT_WORK). It is free while the cell is fresh:
# the cells born less its number are under WINDOW(). An older cell is
# of a page of CELL_PAGE() cells, by its number: its read is free while
# the page is hot, one of the last HOT() that entered. Any other read
# is cold: the page enters, and COLD_WORK() is taken from the spare; a
# cold read that finds less spare ends the run, out of work. A free
# read moves nothing.
def R.far(c: Cell) -> R(Unit):
  match c:
    case CBorn{+at}:
      +h => R.far.go(at, h)
    case _:
      R.pure(Unit, Unit{})

# The reads, when a function of the shape m is entered on v, of the
# pairs of the shape that the run bore (Val.enter): a pair's, then its
# first part's, then its second's.
def R.enter(v: Val, m: Mask) -> R(Unit):
  match v m:
    case VTup{c, a, b} MTup{p, q}:
      do R<Unit>:
        R.far(c)
        R.enter(a, p)
        R.enter(b, q)
    case v m:
      R.pure(Unit, Unit{})

# Show
# ====

# The text of v, before the text s.
def Val.show.go(v: Val, s: String) -> String:
  match v:
    case VOne{}:
      SCon{'$', s}
    case VNum{n}:
      String.append(word.U64.show(n), s)
    case VTup{c, a, b}:
      b = Val.show.go(b, SCon{')', s})
      SCon{'(', Val.show.go(a, SCon{',', b})}
    case VInj{c, False{}, a}:
      SCon{'-', Val.show.go(a, s)}
    case VInj{c, True{}, a}:
      SCon{'+', Val.show.go(a, s)}

def Val.show(v: Val) -> String:
  Val.show.go(v, "")

# Parser
# ======
#
# The file is parsed as the C parses it, byte by byte, so that the first
# thing wrong in a file is the same, and is said in the same words. A
# parser that names itself takes one of its gas where it does: a file of
# n bytes nests no deeper than 3 n such steps, and gets 4 (n + 4).

# The id of the name that comes next.
def Name.parse() -> P(U32):
  do P<U32>:
    P.skip()
    at : U32 <- P.line()
    w : String <- P.run(0n)
    +w : String = w
    +c : U32 = String.code(w)
    P.must(Bool.not(U32.is_zero(c) || Code.is_digit(c)), at, "expected a name")
    P.name_id(w)

# The entry of the Book that has the number n, if one has: the Book had
# `base` entries before the file.
def Book.parse.numb(n: Maybe<&2, word.U64>, +base: U32) -> Maybe<&2, U32>:
  match n:
    case None{}:
      None{}
    case Some{+n}:
      in = word.U64.is_lt(n, word.U64.from_u32(base))
      word.Bool.if(Maybe<&2, U32>, in, _ => Some{word.U64.lo(n)}, _ => None{})

def Book.parse.name(+x: U32, n: Maybe<&2, U32>, at: U32) -> P(U32):
  match n:
    case None{}:
      P.fail(U32, at, "the Book has no entry of that number")
    case Some{+n}:
      do P<U32>:
        d : Def <- P.def(n)
        +d : Def = d
        alias : Bool = Bool.not(U32.is_zero(Def.typ(d)))
        P.set_alias(x, Def.typ(d))
        P.set_fun(x, Fun.booked(Def.fun(d), n, alias))
        return x

# The name of the Book's entry whose number comes next, after a "@": one
# that a file loaded before this one defined. It is a name of this file
# as any other, by its text, which has what the entry has: an alias, or a
# function with no tree of this file.
def Book.parse() -> P(U32):
  do P<U32>:
    at : U32 <- P.line()
    +at : U32 = at
    d : String <- P.run(1n)
    +d : String = d
    P.must(Bool.not(String.is_empty(d)), at, "expected a number of the Book")
    h : Home <- P.home()
    x : U32 <- P.name_id(SCon{'@', d})
    n : Maybe<&2, word.U64> = String.numb(d, 10, word.U64.zero())
    Book.parse.name(x, Book.parse.numb(n, Home.book_base(h)), at)

def Typ.parse.two(and: Bool, +a: U32, rest: P(U32)) -> P(U32):
  do P<U32>:
    b : U32 <- rest
    +b : U32 = b
    P.type_new(Bool.pick(Typ, and, TAnd{a, b}, TSum{a, b}))

# A fixed point is its body's own node, which the body reaches by its
# name: types are graphs, and unrolling one is free.
def Typ.parse.fix(+at: U32, body: P(U32)) -> P(U32):
  do P<U32>:
    x : U32 <- Name.parse()
    +x : U32 = x
    t : U32 <- P.type_new(TNil{})
    +t : U32 = t
    old : U32 <- P.alias(x)
    P.need(".", ".")
    P.set_alias(x, t)
    b : U32 <- body
    typ : Typ <- P.type(b)
    +typ : Typ = typ
    P.set_type(t, typ)
    P.set_alias(x, old)
    P.must(Bool.not(Typ.is_nil(typ)), at, "a fixed point of nothing")
    return t

# U64 is a name that no file has to define.
def Typ.parse.numb(at: U32, +x: U32) -> P(U32):
  do P<U32>:
    u : U32 <- P.name_id("U64")
    text : String <- P.text(x)
    P.must(U32.is_eq(x, u), at, String.append("unknown type ", text))
    return Typ.numb()

def Typ.parse.ref(at: U32) -> P(U32):
  do P<U32>:
    book : Bool <- P.take("@")
    x : U32 <- word.Bool.if(P(U32), book, _ => Book.parse(), _ => Name.parse())
    +x : U32 = x
    a : U32 <- P.alias(x)
    +a : U32 = a
    word.Bool.if(
      P(U32),
      U32.is_zero(a),
      _ => Typ.parse.numb(at, x),
      _ => P.pure(U32, a)
    )

def Typ.parse.at(k: Nat, at: U32, body: P(U32)) -> P(U32):
  match k:
    case 0n:
      P.type_new(TTop{})
    case 1n:
      P.type_new(TBot{})
    case 2n:
      do P<U32>:
        t : U32 <- body
        P.need(")", ")")
        return t
    case 3n:
      Typ.parse.fix(at, body)
    case 4n+p:
      Typ.parse.ref(at)

def Typ.parse.atom(body: P(U32)) -> P(U32):
  do P<U32>:
    at : U32 <- P.line()
    k : Nat <- P.which([Sym.top(), Sym.bot(), "(", Sym.fix()])
    Typ.parse.at(k, at, body)

# A type, at the level `lvl`: a sum (0), a pair (1), or what a pair is
# of (2). "&" binds tighter than "|", and both are right associative.
def Typ.parse(+gas: Nat, lvl: Nat) -> P(U32):
  match gas lvl:
    case 0n _:
      P.deep(U32)
    case 1n+p 0n:
      do P<U32>:
        a : U32 <- Typ.parse(p, 1n)
        +a : U32 = a
        sum : Bool <- P.take("|")
        rest : P(U32) = P.lazy(U32, _ => Typ.parse(p, 0n))
        two : P(U32) = Typ.parse.two(False{}, a, rest)
        Bool.pick(P(U32), sum, two, P.pure(U32, a))
    case 1n+p 1n:
      do P<U32>:
        a : U32 <- Typ.parse(p, 2n)
        +a : U32 = a
        and : Bool <- P.take("&")
        rest : P(U32) = P.lazy(U32, _ => Typ.parse(p, 1n))
        two : P(U32) = Typ.parse.two(True{}, a, rest)
        Bool.pick(P(U32), and, two, P.pure(U32, a))
    case 1n+p 2n+k:
      Typ.parse.atom(P.lazy(U32, _ => Typ.parse(p, 0n)))

def Term.parse.num.at(at: U32, n: Maybe<&2, word.U64>) -> P(Term):
  match n:
    case None{}:
      P.fail(Term, at, "a number past 2^64")
    case Some{n}:
      P.pure(Term, Num{at, n})

# A number, in decimal, or in hex after "0x".
def Term.parse.num() -> P(Term):
  do P<Term>:
    at : U32 <- P.line()
    +at : U32 = at
    hex : Bool <- P.find("0x", True{})
    +hex : Bool = hex
    d : String <- P.run(Bool.pick(Nat, hex, 2n, 1n))
    +d : String = d
    P.must(Bool.not(String.is_empty(d)), at, "expected a hex digit")
    base : U32 = Bool.pick(U32, hex, 16, 10)
    Term.parse.num.at(at, String.numb(d, base, word.U64.zero()))

# An operation: its operator is what comes after its first operand.
def Term.parse.opr(a: P(Term), b: P(Term)) -> P(Term):
  do P<Term>:
    at : U32 <- P.line()
    P.drop(1n)
    l : Term <- a
    k : Nat <- P.which(Oper.words())
    +k : Nat = k
    here : U32 <- P.line()
    P.must(Nat.is_lt(k, 13n), here, "expected an operation")
    r : Term <- b
    P.need("]", "]")
    return Opr{at, Oper.at(k), l, r}

# A constant, whose tree is whole: one defined above, or of the Book.
def Term.parse.con(+at: U32, +x: U32) -> P(Term):
  do P<Term>:
    f : Fun <- P.fun(x)
    +f : Fun = f
    text : String <- P.text(x)
    why : String = " is no variable, and no constant defined above"
    P.must(Fun.is_whole(f), at, String.append(text, why))
    return Cal{at, x, Non{}, Fun.tree(f)}

def Term.parse.arg(at: U32, x: U32, tup: P(Term)) -> P(Term):
  do P<Term>:
    a : Term <- tup
    return Cal{at, x, a, Non{}}

def Term.parse.cal(+at: U32, +x: U32, tup: P(Term)) -> P(Term):
  do P<Term>:
    call : Bool <- P.take("(")
    arg : P(Term) = Term.parse.arg(at, x, tup)
    Bool.pick(P(Term), call, arg, Term.parse.con(at, x))

# A name is a variable if one in scope has it, or else a function, before
# its argument, or a constant.
def Term.parse.ref(+at: U32, tup: P(Term)) -> P(Term):
  do P<Term>:
    book : Bool <- P.take("@")
    x : U32 <- Bool.pick(P(U32), book, Book.parse(), Name.parse())
    +x : U32 = x
    v : U32 <- P.var(x)
    +v : U32 = v
    var : P(Term) = P.pure(Term, Var{at, (v - 1 : U32), False{}})
    Bool.pick(P(Term), U32.is_zero(v), Term.parse.cal(at, x, tup), var)

def Term.parse.inj(x: Bool, a: P(Term)) -> P(Term):
  do P<Term>:
    at : U32 <- P.line()
    P.drop(1n)
    t : Term <- a
    return Inj{at, x, t}

# The expression of the kind k (Code.term) that comes next: a and b
# parse an expression each, and tup what follows a "(".
def Term.parse.at(k: Nat, a: P(Term), b: P(Term), tup: P(Term)) -> P(Term):
  match k:
    case 0n:
      do P<Term>:
        at : U32 <- P.line()
        P.drop(1n)
        return One{at}
    case 1n:
      Term.parse.num()
    case 2n:
      Term.parse.opr(a, b)
    case 3n:
      Term.parse.inj(True{}, a)
    case 4n:
      Term.parse.inj(False{}, a)
    case 5n:
      do P<Term>:
        P.drop(1n)
        tup
    case 6n+p:
      do P<Term>:
        at : U32 <- P.line()
        Term.parse.ref(at, tup)

def Term.parse.tup(+a: Term, rest: P(Term)) -> P(Term):
  do P<Term>:
    P.need(",", ",")
    b : Term <- rest
    return Tup{Term.at(a), a, b}

# An expression; or, with `tup`, what follows a "(": x ")" is x, and
# x "," .. ")" is the pair of x and the rest.
def Term.parse(+gas: Nat, tup: Bool) -> P(Term):
  match gas tup:
    case 0n _:
      P.deep(Term)
    case 1n+p True{}:
      do P<Term>:
        a : Term <- P.lazy(Term, _ => Term.parse(p, False{}))
        +a : Term = a
        end : Bool <- P.take(")")
        rest : P(Term) = P.lazy(Term, _ => Term.parse(p, True{}))
        Bool.pick(P(Term), end, P.pure(Term, a), Term.parse.tup(a, rest))
    case 1n+p False{}:
      do P<Term>:
        P.skip()
        c : U32 <- P.code()
        a : P(Term) = P.lazy(Term, _ => Term.parse(p, False{}))
        b : P(Term) = P.lazy(Term, _ => Term.parse(p, False{}))
        tup : P(Term) = P.lazy(Term, _ => Term.parse(p, True{}))
        Term.parse.at(Code.term(c), a, b, tup)

# The arm of a λ{} under `sign`, if it comes next: Non if not.
def Tree.parse.end(tree: P(Term)) -> P(Term):
  do P<Term>:
    t : Term <- tree
    semi : Bool <- P.take(";")
    c : U32 <- P.code()
    at : U32 <- P.line()
    P.must(semi || U32.is_eq(c, 125), at, "expected ; or }")
    return t

def Tree.parse.arm(sign: String, tree: P(Term)) -> P(Term):
  do P<Term>:
    hit : Bool <- P.take(sign)
    Bool.pick(P(Term), hit, Tree.parse.end(tree), P.pure(Term, Non{}))

def Tree.parse.mat(at: U32, a: P(Term), b: P(Term)) -> P(Term):
  do P<Term>:
    l : Term <- Tree.parse.arm("-:", a)
    +l : Term = l
    r : Term <- Tree.parse.arm("+:", b)
    +r : Term = r
    P.need("}", "}")
    +at : U32 = at
    P.must(Bool.not(Term.is_non(l) && Term.is_non(r)), at, "a λ{} with no arm")
    return Mat{at, l, r}

# How often a body uses the variable of the λ at hand: never after a "-",
# any number of times (2) after a "+", or else once.
def Tree.parse.mark.at(k: Nat) -> U32:
  match k:
    case 0n:
      0
    case 1n:
      2
    case 2n+p:
      1

def Tree.parse.mark() -> P(U32):
  do P<U32>:
    k : Nat <- P.which(["-", "+"])
    return Tree.parse.mark.at(k)

# A λx. has x in scope in the tree under it.
def Tree.parse.lam(+at: U32, tree: P(Term)) -> P(Term):
  do P<Term>:
    b : U32 <- Tree.parse.mark()
    x : U32 <- Name.parse()
    +x : U32 = x
    v : U32 <- P.var(x)
    text : String <- P.text(x)
    P.must(U32.is_zero(v), at, String.append(text, " is bound twice"))
    P.need(".", ".")
    n : U32 <- P.vars_len()
    +n : U32 = n
    P.set_var(x, (n + 1 : U32))
    P.set_vars_len((n + 1 : U32))
    t : Term <- tree
    P.set_var(x, 0)
    P.set_vars_len(n)
    return Lam{at, x, t, b}

def Tree.parse.at(k: Nat, at: U32, a: P(Term), b: P(Term)) -> P(Term):
  match k:
    case 0n:
      do P<Term>:
        t : Term <- a
        return Get{at, t}
    case 1n:
      do P<Term>:
        t : Term <- a
        return Uni{at, t}
    case 2n:
      Tree.parse.mat(at, a, b)
    case 3n+p:
      Tree.parse.lam(at, a)

def Tree.parse.node(at: U32, a: P(Term), b: P(Term)) -> P(Term):
  do P<Term>:
    k : Nat <- P.which(["!", "$", "{"])
    Tree.parse.at(k, at, a, b)

# A function's tree: its λs, down to each body.
def Tree.parse(+gas: Nat) -> P(Term):
  match gas:
    case 0n:
      P.deep(Term)
    case 1n+p:
      do P<Term>:
        P.skip()
        at : U32 <- P.line()
        lam : Bool <- P.take(Sym.lam())
        a : P(Term) = P.lazy(Term, _ => Tree.parse(p))
        b : P(Term) = P.lazy(Term, _ => Tree.parse(p))
        node : P(Term) = Tree.parse.node(at, a, b)
        Bool.pick(P(Term), lam, node, Term.parse(p, False{}))

# An operation's operands, each saying so: of the two, the walk meets
# first the one that a run reads last, b unless they swap (s).
def Term.uses.opr(at: U32, x: Oper, s: Bool, a: P(Term), b: P(Term)) -> P(Term):
  match s:
    case False{}:
      do P<Term>:
        b : Term <- b
        a : Term <- a
        return Opr{at, x, a, b}
    case True{}:
      do P<Term>:
        a : Term <- a
        b : Term <- b
        return Opr{at, x, a, b}

# The expression t, each of its variables saying whether the body uses it
# again after it: the walk goes from the body's end, against the order of
# a run, which is that of the text, but that an operation's operand with
# code runs before one with none.
def Term.uses(+t: Term) -> P(Term):
  match t:
    case Var{at, x, b}:
      do P<Term>:
        b : Bool <- P.used(x)
        return Var{at, x, b}
    case Inj{at, x, a}:
      do P<Term>:
        a : Term <- Term.uses(a)
        return Inj{at, x, a}
    case Tup{at, a, b}:
      do P<Term>:
        b : Term <- Term.uses(b)
        a : Term <- Term.uses(a)
        return Tup{at, a, b}
    case Cal{at, x, a, b}:
      do P<Term>:
        a : Term <- Term.uses(a)
        return Cal{at, x, a, b}
    case Opr{at, x, a, b}:
      swap = Bool.not(Term.is_code(a)) && Term.is_code(b)
      Term.uses.opr(at, x, swap, Term.uses(a), Term.uses(b))
    case t:
      P.pure(Term, t)

# The tree t, its bodies' variables saying so.
def Tree.uses(t: Term) -> P(Term):
  match t:
    case Non{}:
      P.pure(Term, Non{})
    case Lam{at, x, a, b}:
      do P<Term>:
        a : Term <- Tree.uses(a)
        return Lam{at, x, a, b}
    case Uni{at, a}:
      do P<Term>:
        a : Term <- Tree.uses(a)
        return Uni{at, a}
    case Get{at, a}:
      do P<Term>:
        a : Term <- Tree.uses(a)
        return Get{at, a}
    case Mat{at, a, b}:
      do P<Term>:
        a : Term <- Tree.uses(a)
        b : Term <- Tree.uses(b)
        return Mat{at, a, b}
    case t:
      do P<Term>:
        P.set_used(Nil{})
        Term.uses(t)

# An alias: a type's name.
def File.parse.alias(at: U32, +x: U32, gas: Nat) -> P(Unit):
  do P<Unit>:
    old : U32 <- P.alias(x)
    text : String <- P.text(x)
    +text : String = text
    P.must(U32.is_zero(old), at, String.append(text, " is defined twice"))
    t : U32 <- Typ.parse(gas, 0n)
    +t : U32 = t
    P.set_alias(x, t)
    P.need(";", ";")
    h : Home <- P.home()
    kept : P(Unit) = P.def_new(Def{text, t, 0, 0, Fun.none()})
    Bool.pick(P(Unit), Home.loose(h), P.unit(), kept)

# A function, or a constant: its type and its tree. A kept file's takes
# the Book's next number; its code gets its file's functions when the
# file is whole.
def File.parse.def(at: U32, +x: U32, +gas: Nat) -> P(Unit):
  do P<Unit>:
    P.need(":", ":")
    f : Fun <- P.fun(x)
    text : String <- P.text(x)
    +text : String = text
    why : String = String.append(text, " is defined twice")
    P.must(U32.is_zero(Fun.ret(f)), at, why)
    a : U32 <- Typ.parse(gas, 0n)
    +a : U32 = a
    to : Bool <- P.take(Sym.to())
    +to : Bool = to
    r : U32 <- Bool.pick(P(U32), to, Typ.parse(gas, 0n), P.pure(U32, a))
    +r : U32 = r
    +arg : U32 = Bool.pick(U32, to, a, 0)
    P.set_fun(x, Fun{text, arg, r, Non{}, None{}, 0})
    P.need("=", "=")
    t : Term <- Tree.parse(gas)
    t : Term <- Tree.uses(t)
    +f : Fun = Fun{text, arg, r, t, None{}, 0}
    P.set_fun(x, f)
    P.need(";", ";")
    h : Home <- P.home()
    kept : P(Unit) = P.def_new(Def{text, 0, arg, r, f})
    Bool.pick(P(Unit), Home.loose(h), P.unit(), kept)

# The definition that comes next: the name of the file's last function
# or constant, which was `last` before it.
def File.parse.one(last: U32, +gas: Nat) -> P(U32):
  do P<U32>:
    at : U32 <- P.line()
    +at : U32 = at
    x : U32 <- Name.parse()
    +x : U32 = x
    eq : Bool <- P.take("=")
    alias : P(U32) = P.then(File.parse.alias(at, x, gas), last)
    fun : P(U32) = P.then(File.parse.def(at, x, gas), x)
    Bool.pick(P(U32), eq, alias, fun)

# Parses the file: the name of its last function or constant, or 0 if it
# has none.
def File.parse(+gas: Nat, +last: U32) -> P(U32):
  match gas:
    case 0n:
      P.deep(U32)
    case 1n+p:
      do P<U32>:
        P.skip()
        c : U32 <- P.code()
        one : P(U32) = File.parse.one(last, p)
        more : P(U32) = P.bind(U32, U32, one, x => File.parse(p, x))
        Bool.pick(P(U32), U32.is_zero(c), P.pure(U32, last), more)

# Equality
# ========

def Typ.root.set(+t: U32, root: P(U32)) -> P(U32):
  do P<U32>:
    r : U32 <- root
    +r : U32 = r
    P.set_same(t, r)
    return r

# The type that stands for t and for those found equal to it.
def Typ.root(+gas: Nat, +t: U32) -> P(U32):
  match gas:
    case 0n:
      P.pure(U32, t)
    case 1n+p:
      do P<U32>:
        r : U32 <- P.same(t)
        +r : U32 = r
        root : P(U32) = P.lazy(U32, _ => Typ.root(p, r))
        none : P(U32) = P.pure(U32, t)
        Bool.pick(P(U32), U32.is_zero(r), none, Typ.root.set(t, root))

# What two types that stand for themselves are: not equal (0), equal
# (1), or equal if their parts are (2). `one` says that they are one,
# `own` that both are of the file at hand.
def Typ.equal.kind(one: Bool, +a: Typ, b: Typ, own: Bool) -> Nat:
  k = Bool.pick(Nat, own, 2n, 0n)
  k = Bool.pick(Nat, Typ.is_sum(a) || Typ.is_and(a), k, 1n)
  k = Bool.pick(Nat, Typ.same_tag(a, b), k, 0n)
  Bool.pick(Nat, one, 1n, k)

def Typ.equal.at(k: Nat, join: P(Unit), a: P(Bool), b: P(Bool)) -> P(Bool):
  match k:
    case 0n:
      P.pure(Bool, False{})
    case 1n:
      P.pure(Bool, True{})
    case 2n+p:
      do P<Bool>:
        join
        same : Bool <- a
        Bool.pick(P(Bool), same, b, P.pure(Bool, False{}))

# Whether types a and b are equal. Two of the file at hand are, each
# fixed point being its unrolling, unless a path down both meets two
# different formers: a pair met is one type from then on, equal if the
# pairs under it are, and if not, the check fails, which ends the load. A
# type of another file is equal to itself only; and ⊤, ⊥ and U64 to
# themselves, whoever wrote them. Each step that goes on has joined two
# types of the file, of which `room` is more than there are: so neither
# gas ends first.
def Typ.equal(+gas: Nat, +room: Nat, a: U32, b: U32) -> P(Bool):
  match gas:
    case 0n:
      P.pure(Bool, False{})
    case 1n+p:
      do P<Bool>:
        a : U32 <- Typ.root(room, a)
        +a : U32 = a
        b : U32 <- Typ.root(room, b)
        +b : U32 = b
        s : Typ <- P.type(a)
        +s : Typ = s
        t : Typ <- P.type(b)
        +t : Typ = t
        oa : Bool <- P.own(a)
        ob : Bool <- P.own(b)
        k : Nat = Typ.equal.kind(U32.is_eq(a, b), s, t, oa && ob)
        l : P(Bool) = P.lazy(Bool, _ => Typ.equal(p, room, Typ.a(s), Typ.a(t)))
        r : P(Bool) = P.lazy(Bool, _ => Typ.equal(p, room, Typ.b(s), Typ.b(t)))
        Typ.equal.at(k, P.set_same(a, b), l, r)

def P.equal(a: U32, b: U32) -> P(Bool):
  do P<Bool>:
    n : Nat <- P.room()
    +n : Nat = n
    Typ.equal(n, n, a, b)

# Checker
# =======

# Checks that the expression t has the type numbered `typ`, and counts
# each variable's use.
#
#   x : A ∈ Γ       ───────      a : A          b : B          a : A   b : B
#   ─────────       $ : ⊤     ──────────     ──────────     ────────────────
#   x : A                     -a : A | B     +b : A | B     (a, b) : A & B
#
#   f : A → B   a : A        c : A
#   ─────────────────        ─────
#   f(a) : B                 c : A
#
#                      a : U64   b : U64       a : U64   b : U64
#   ───────            ─────────────────       ─────────────────
#   n : U64            [a + b] : U64           [a < b] : ⊤ | ⊤
def Term.check(+t: Term, +typ: U32) -> P(Unit):
  match t:
    case Var{at, x, b}:
      do P<Unit>:
        v : Bind <- P.use(x)
        +v : Bind = v
        same : Bool <- P.equal(Bind.typ(v), typ)
        text : String <- P.text(Bind.name(v))
        P.must(same, at, String.append(text, " has another type"))
    case One{at}:
      do P<Unit>:
        form : Typ <- P.type(typ)
        P.must(Typ.is_top(form), at, "$ where the type is not ⊤")
    case Inj{at, x, a}:
      do P<Unit>:
        form : Typ <- P.type(typ)
        +form : Typ = form
        sign : String = Bool.pick(String, x, "+", "-")
        why : String = String.append(sign, " where the type is not a sum")
        P.must(Typ.is_sum(form), at, why)
        Term.check(a, Bool.pick(U32, x, Typ.b(form), Typ.a(form)))
    case Tup{at, a, b}:
      do P<Unit>:
        form : Typ <- P.type(typ)
        +form : Typ = form
        P.must(Typ.is_and(form), at, "a pair where the type is not a pair")
        Term.check(a, Typ.a(form))
        Term.check(b, Typ.b(form))
    case Cal{at, x, a, b}:
      do P<Unit>:
        f : Fun <- P.fun(x)
        +f : Fun = f
        text : String <- P.text(x)
        +text : String = text
        none : Bool = U32.is_zero(Fun.ret(f))
        P.must(Bool.not(none), at, String.append(text, " is not defined"))
        const : Bool = Bool.not(Term.is_non(a)) && U32.is_zero(Fun.arg(f))
        P.must(Bool.not(const), at, String.append(text, " is a constant"))
        same : Bool <- P.equal(Fun.ret(f), typ)
        P.must(same, at, String.append(text, " gives another type"))
        Term.check(a, Fun.arg(f))
    case Num{at, x}:
      do P<Unit>:
        form : Typ <- P.type(typ)
        P.must(Typ.is_u64(form), at, "a number where the type is not U64")
    case Opr{at, x, a, b}:
      do P<Unit>:
        form : Typ <- P.type(typ)
        +form : Typ = form
        s : Typ <- P.type(Typ.a(form))
        t : Typ <- P.type(Typ.b(form))
        +cmp : Bool = Oper.is_cmp(x)
        num : Bool = cmp || Typ.is_u64(form)
        P.must(num, at, "an operation where the type is not U64")
        tops : Bool = Typ.is_sum(form) && Typ.is_top(s) && Typ.is_top(t)
        sum : Bool = Bool.not(cmp) || tops
        P.must(sum, at, "a comparison where the type is not ⊤ | ⊤")
        Term.check(a, Typ.numb())
        Term.check(b, Typ.numb())
    case _:
      P.unit()

# The law, of the k variables from v on, for the body at line `at`: it
# uses each as often as its λ says.
def Tree.check.law(k: Nat, +at: U32, +v: U32) -> P(Unit):
  match k:
    case 0n:
      P.unit()
    case 1n+p:
      do P<Unit>:
        b : Bind <- P.scope(v)
        +b : Bind = b
        n : U32 <- P.body(0)
        +n : U32 = n
        text : String <- P.text(Bind.name(b))
        uses : String = String.append(U32.show(Bind.uses(b, n)), " times")
        why : String = String.append(text, String.append(" is used ", uses))
        P.must(Bind.fits(b, n), at, why)
        Tree.check.law(p, at, (v + 1 : U32))

# A λ takes a value: one is left.
def Tree.check.some(todo: List<&2, U32>, at: U32) -> P(Unit):
  none = List.is_empty(&2, U32, todo)
  P.must(Bool.not(none), at, "a λ with no value to take")

# Checks the tree t of f, n variables named so far: each λ against the
# next of the types in `todo`, those of the values still to take, where
# what it finds comes next; each body against f's result type, and
# against the law.
def Tree.check(+f: U32, +t: Term, +todo: List<&2, U32>, +n: U32) -> P(Unit):
  match t:
    case Non{}:
      P.unit()
    case Lam{at, x, a, b}:
      do P<Unit>:
        Tree.check.some(todo, at)
        P.set_scope(n, Bind{x, List.top(U32, todo, 0), b, 0, 0})
        Tree.check(f, a, List.tail(&2, U32, todo), (n + 1 : U32))
    case Uni{at, a}:
      do P<Unit>:
        Tree.check.some(todo, at)
        form : Typ <- P.type(List.top(U32, todo, 0))
        P.must(Typ.is_top(form), at, "λ$ where the type is not ⊤")
        Tree.check(f, a, List.tail(&2, U32, todo), n)
    case Get{at, a}:
      do P<Unit>:
        Tree.check.some(todo, at)
        form : Typ <- P.type(List.top(U32, todo, 0))
        +form : Typ = form
        P.must(Typ.is_and(form), at, "λ! where the type is not a pair")
        rest : List<&2, U32> = Con{Typ.b(form), List.tail(&2, U32, todo)}
        Tree.check(f, a, Con{Typ.a(form), rest}, n)
    case Mat{at, a, b}:
      do P<Unit>:
        Tree.check.some(todo, at)
        form : Typ <- P.type(List.top(U32, todo, 0))
        +form : Typ = form
        P.must(Typ.is_sum(form), at, "λ{} where the type is not a sum")
        Tree.check(f, a, Con{Typ.a(form), List.tail(&2, U32, todo)}, n)
        Tree.check(f, b, Con{Typ.b(form), List.tail(&2, U32, todo)}, n)
    case t:
      do P<Unit>:
        none : Bool = List.is_empty(&2, U32, todo)
        P.must(none, Term.at(t), "a body with a value still to take")
        new : U32 <- P.body(1)
        fun : Fun <- P.fun(f)
        Term.check(t, Fun.ret(fun))
        Tree.check.law(U32.to_nat(n), Term.at(t), 0)

# Checks the function or the constant of the name x, if it has one of
# this file.
def File.check.fun(+x: U32) -> P(Unit):
  do P<Unit>:
    f : Fun <- P.fun(x)
    +f : Fun = f
    +arg : U32 = Fun.arg(f)
    none : Bool = U32.is_zero(arg)
    todo : List<&2, U32> = Bool.pick(List<&2, U32>, none, Nil{}, [arg])
    tree : P(Unit) = Tree.check(x, Fun.tree(f), todo, 0)
    Bool.pick(P(Unit), Fun.is_own(f), tree, P.unit())

# Checks every definition, of the k names from x on.
def File.check(k: Nat, +x: U32) -> P(Unit):
  match k:
    case 0n:
      P.unit()
    case 1n+p:
      do P<Unit>:
        File.check.fun(x)
        File.check(p, (x + 1 : U32))

# Evaluator
# =========
#
#   f(v)        (e the body that f's λs reach on v, naming w ..)
#   ----
#   e[x ← w ..]
#
# Calls are strict: an argument is a value before its function runs. A
# run counts its work, one by one, each count before what it counts is
# done (SPEC.md, "Work"):
#
#   1  a λ that takes a value: λx., λ-x., λ+x., λ$, λ!, λ{}
#   1  an operation on numbers
#   1  each pair, each sign and each number written
#   1  each use of a λ+x. variable but its body's last
#   1  a call that is not its body's last
#   0  a call that is its body's last, a `$`, an erasure
#   KEPT_WORK  each read of a kept cell: the pair that a λ! opens, the
#      number that a λ{} takes from under its sign, the box of the 20
#      signs that a λ{} goes on to (a copy or an erasure reads nothing,
#      and so a λ{} whose arm taken starts with λ-x. reads no cell, nor
#      does one whose arm is left out); a kept pair of a function's
#      shape, not handed, is read when the function is entered, whatever
#      the arm taken does with it
#
# Each of those reads, of a cell that the transaction's runs bore, is
# free or cold by the far rule (R.far): a cold read counts COLD_WORK of
# the spare, and no work.
#
# A run that would count past the work it was given ends, "out of work";
# one whose value reaches an arm that its λ{} leaves out ends too, and
# says which. A term counts before its parts run: a pair, a sign, an
# operation and a call that is not last, each before what it is made
# of, or called on. The parts run in the order they are written, but of
# an operation's operands a number, which the operation counts with
# itself, comes first (of two numbers, the second); and one with code (a
# call, a pair, an operation) runs before a variable, which is read when
# the operation runs.
#
# A run numbers its cells by their birth, from the count of those born
# since its transaction's start, by its runs or by hand (Val.born: the
# same order). A pair bears a cell, born after both its parts; a
# sign bears one if what is under it is a number, or starts with 20
# signs in a row, or 40, .. (but not with the first 20 over a `$`, which
# stay in the value): born after what is under it. No other term
# bears a cell, and a kept cell has no number. A function has a shape,
# by its own text: the places of its argument that its head takes apart
# (Head.walk: a place is in the shape if an arm takes it apart with a
# λ!, and every other arm that reaches it takes that very pair apart
# too, or erases it, or is left out; not if an arm takes it whole or
# reaches its body with it; nor is a place under a pair that an arm
# erases, or one that a λ{} uncovers under a sign: a pair there is born,
# and read by its own λ!). A call of a function of the same file whose
# argument writes a pair at every place of the shape hands exactly those
# pairs: none of them is born. If the argument fails to write one, the
# call hands nothing; nor does a call of another file's function.

# Why a run ends at a λ{} of the function `name` with no arm for the
# side x.
def Term.run.halt(name: String, x: Bool) -> String:
  side = Bool.pick(String, x, "+", "-")
  String.append(name, String.append(" has no arm for ", side))

# The operation o, of the values of l and r, counted before either: r
# runs first if `swap`.
def Term.run.opr(o: Oper, swap: Bool, l: R(Val), r: R(Val)) -> R(Val):
  match swap:
    case False{}:
      do R<Val>:
        R.pay(1n)
        x : Val <- l
        y : Val <- r
        return Oper.apply(o, Val.numb(x), Val.numb(y))
    case True{}:
      do R<Val>:
        R.pay(1n)
        y : Val <- r
        x : Val <- l
        return Oper.apply(o, Val.numb(x), Val.numb(y))

# The pair of v and w, as the mask says: handed, or born.
def Term.run.tup(m: Mask, v: Val, w: Val) -> R(Val):
  match m:
    case MAny{}:
      do R<Val>:
        n : Nat <- R.born()
        return VTup{CBorn{n}, v, w}
    case MTup{a, b}:
      R.pure(Val, VTup{CBare{}, v, w})

# v under the sign x: the sign's cell is born, if it has one.
def Term.run.inj(+x: Bool, +v: Val) -> R(Val):
  born = do R<Val>:
    n : Nat <- R.born()
    return VInj{CBorn{n}, x, v}
  Bool.pick(R(Val), Val.boxed(v), born, R.pure(Val, VInj{CBare{}, x, v}))

# Whether the tree t starts with a λ-x.: it erases the next value, and
# reads none of it.
def Term.drops(t: Term) -> Bool:
  match t:
    case Lam{at, x, a, b}:
      U32.is_zero(b)
    case _:
      False{}

# Runs the term t in the frame f: a tree's node takes the frame's next
# value, and what it finds inside comes next, before the values that
# were left; an expression gives its value, and no term gives $: the
# argument of a constant's mention, which runs the constant's tree, a
# part of the term. `last` says that t's value is its body's. A call
# takes one of the gas, which is more than the work left: its function's
# first λ counts before any call of its tree, so the gas never ends
# first. `m` says which of t's written pairs the call at hand hands.
def Term.run(+gas: Nat, +t: Term, +f: Frame, +last: Bool, +m: Mask) ->
  R(Val):
  match gas t:
    case 0n _:
      R.fail(Val, "out of work")
    case 1n+p Non{}:
      R.pure(Val, VOne{})
    case 1n+p Var{at, x, b}:
      do R<Val>:
        R.pay(Bool.pick(Nat, b, 1n, 0n))
        return Frame.var(f, x)
    case 1n+p One{at}:
      R.pure(Val, VOne{})
    case 1n+p Inj{at, x, a}:
      do R<Val>:
        R.pay(1n)
        v : Val <- Term.run(gas, a, f, False{}, MAny{})
        Term.run.inj(x, v)
    case 1n+p Tup{at, a, b}:
      do R<Val>:
        R.pay(1n)
        v : Val <- Term.run(gas, a, f, False{}, Mask.a(m))
        w : Val <- Term.run(gas, b, f, False{}, Mask.b(m))
        Term.run.tup(m, v, w)
    case 1n+p Cal{at, x, a, b}:
      do R<Val>:
        R.pay(Bool.pick(Nat, last, 0n, 1n))
        v : Val <- Term.run(gas, a, f, False{}, Frame.hands(f, x, a))
        +v : Val = v
        +e : Born = Val.enter(v, Frame.shape(f, x))
        R.pay(Nat.mul(KEPT_WORK(), Born.cells(e)))
        R.enter(v, Frame.shape(f, x))
        +g : Frame = Frame.call(f, x, VOne{})
        +h : Frame = Frame.call(f, x, Val.pair(Born.val(e), VOne{}))
        +t : Term = Frame.tree(f, x)
        con : R(Val) = R.lazy(Val, _ => Term.run(gas, b, g, True{}, MAny{}))
        fun : R(Val) = R.lazy(Val, _ => Term.run(p, t, h, True{}, MAny{}))
        Bool.pick(R(Val), Term.is_non(a), con, fun)
    case 1n+p Num{at, x}:
      do R<Val>:
        R.pay(1n)
        return VNum{x}
    case 1n+p Opr{at, x, a, b}:
      code = Term.is_var(a) && Term.is_code(b)
      swap = Term.is_num(b) || code
      l = Term.run(gas, a, f, False{}, MAny{})
      r = Term.run(gas, b, f, False{}, MAny{})
      Term.run.opr(x, swap, l, r)
    case 1n+p Lam{at, x, a, b}:
      do R<Val>:
        R.pay(1n)
        Term.run(gas, a, Frame.bind(f), True{}, MAny{})
    case 1n+p Uni{at, a}:
      do R<Val>:
        R.pay(1n)
        Term.run(gas, a, Frame.pop(f), True{}, MAny{})
    case 1n+p Get{at, a}:
      do R<Val>:
        R.pay(1n+Val.open_work(Frame.top(f)))
        R.far(Val.cell(Frame.top(f)))
        Term.run(gas, a, Frame.open(f), True{}, MAny{})
    case 1n+p Mat{at, a, b}:
      do R<Val>:
        +x : Bool = Val.x(Frame.top(f))
        +none : Bool = Term.is_non(Bool.pick(Term, x, b, a))
        +gone : Bool = none || Term.drops(Bool.pick(Term, x, b, a))
        R.pay(1n+Bool.pick(Nat, gone, 0n, Val.peel_work(Frame.top(f))))
        R.far(Bool.pick(Cell, gone, CBare{}, Val.cell(Frame.top(f))))
        +g : Frame = Frame.peel(f)
        halt : R(Val) = R.fail(Val, Term.run.halt(Frame.name(f), x))
        l : R(Val) = R.lazy(Val, _ => Term.run(gas, a, g, True{}, MAny{}))
        r : R(Val) = R.lazy(Val, _ => Term.run(gas, b, g, True{}, MAny{}))
        Bool.pick(R(Val), none, halt, Bool.pick(R(Val), x, r, l))

# Library
# =======
#
# What a node asks of NanoBend: a Book that grows file by file and can go
# back (Mark), a body, a run under a count of work (Fun.call), and, above,
# values made and read by hand, and sized.

# The Book before any file: its types' first room is the body's, for a
# type a byte of the longest file and two; the type of the numbers comes
# after it.
def Book.init() -> Book:
  types = word.Tab.set(Typ, word.Tip{}, Typ.numb(), TU64{})
  Book{types, 65540, word.Tip{}, 0}

def Book.type_num(book: Book) -> U32:
  Typ.numb()

def Book.undo(book: Book, m: Mark) -> Book:
  match book m:
    case Book{types, types_len, defs, defs_len} Mark{t, d}:
      Book{types, t, defs, d}

# What the load of the file `src` starts with: nothing of its own. A kept
# file's types are those from the Book's next on; the body's are the
# first room, 2^16 + 2 from 1.
def Load.open(+book: Book, src: String, +body: Bool) -> Load:
  +from = Bool.pick(U32, body, 1, Book.types_len(book))
  own = Bool.pick(U32, body, 65538, 4294967295)
  home = {Home{from, own, Book.size(book), body} : Home}
  book = Book.set_types_len(book, from)
  Load{Rest{src, 1}, book, Page.none(), Vars{word.Tip{}, 0, 0, Nil{}}, home}

# The gas of the parse of a file of n bytes.
def File.gas(n: Nat) -> Nat:
  Nat.mul(4n, Nat.add(n, 4n))

# Parses and checks the file at hand, of n bytes, which must be under
# 2^16: the name of its last function or constant.
def File.load(+n: Nat) -> P(U32):
  do P<U32>:
    P.must(Nat.fits(n, File.most()), 0, "the program is too big")
    book : Book <- P.book()
    P.must(Book.fits(book, U32.from_nat(n)), 0, "the program is too big")
    last : U32 <- File.parse(File.gas(n), 0)
    k : U32 <- P.names_len()
    File.check(U32.to_nat((k - 1 : U32)), 1)
    return last

# What `rest` makes of the Book, unless one of its tables has fewer than
# the given Book's: its numbers ran out, and the load fails (the C's
# next).
def Book.next(
  book: Book, given: Book, rest: Book -> Result<&2, &2, String, Book>
) -> Result<&2, &2, String, Book>:
  +book = book
  word.Bool.if(
    Result<&2, &2, String, Book>,
    Book.under(book, given),
    _ => Fail{"the program is too big"},
    _ => rest(book)
  )

# The Book `to` and, after its types and its entries, the next kt types
# and kd entries of `from`, each entry closed over its file's functions.
def Book.close(
  kt: Nat, kd: Nat, +from: Book, +to: Book, +given: Book, +funs: word.Tab<Fun>
) -> Result<&2, &2, String, Book>:
  match kt kd:
    case 0n 0n:
      Done{to}
    case 1n+p kd:
      next = Book.type_push(to, Book.type(from, Book.types_len(to)))
      Book.next(next, given, b => Book.close(p, kd, from, b, given, funs))
    case 0n 1n+q:
      d = Def.close(Book.def(from, Book.size(to)), funs)
      next = Book.def_push(to, d)
      Book.next(next, given, b => Book.close(0n, q, from, b, given, funs))

# The Book that a load of a kept file ends with: the one given and,
# after its types and its entries, the file's.
def Load.close(+given: Book, +s: Load) -> Result<&2, &2, String, Book>:
  +book = Load.book(s)
  kt = U32.to_nat((Book.types_len(book) - Book.types_len(given) : U32))
  kd = U32.to_nat((Book.size(book) - Book.size(given) : U32))
  Book.close(kt, kd, book, given, given, Page.funs(Load.page(s)))

# A load's end, of a kept file: the Book with it.
def Book.load.end(given: Book, out: Out<U32>) ->
  Result<&2, &2, String, Book>:
  match out:
    case Bad{why}:
      Fail{why}
    case Got{last, s}:
      Load.close(given, s)

# Loads the file `text`, a byte a char, up to its first zero byte, and
# keeps it: each of its definitions takes the Book's next number. Done,
# with the Book; or Fail, with why, and the Book that was given is as it
# was.
def Book.load(+book: Book, text: String) -> Result<&2, &2, String, Book>:
  +src = String.cut(text)
  load = File.load(String.length(src))
  Book.load.end(book, load(Load.open(book, src, False{})))

# The body's last function or constant, closed over its file's functions:
# None if `last`, its name, is none.
def Body.last(last: U32, +f: Fun, funs: word.Tab<Fun>) -> Maybe<&2, Def>:
  d = Def.close(Def{Fun.name(f), 0, Fun.arg(f), Fun.ret(f), f}, funs)
  Bool.pick(Maybe<&2, Def>, U32.is_zero(last), None{}, Some{d})

# A load's end, of the body: the Book, its length as it was (`top`), and
# the body's last definition.
def Book.body.end(top: U32, out: Out<U32>) -> Result<&2, &2, String, Body>:
  match out:
    case Bad{why}:
      Fail{why}
    case Got{+last, +s}:
      +funs = Page.funs(Load.page(s))
      f = word.Tab.get(Fun, Fun.none(), funs, last)
      book = Book.set_types_len(Load.book(s), top)
      Done{Body{book, Body.last(last, f, funs)}}

# Loads the file `text` as the body, in place of the one before: the one
# file that is not kept. It takes no number of the Book, which it names
# as a kept file does; its types are the first room of the Book's types,
# so the Book does not move for it.
def Book.body(+book: Book, text: String) -> Result<&2, &2, String, Body>:
  +src = String.cut(text)
  load = File.load(String.length(src))
  Book.body.end(Book.types_len(book), load(Load.open(book, src, True{})))

# The numbers of the Book's entries that the term t calls into, before
# `rest`: one for each call or mention of a name that another file's
# function or constant has (what the C emits as a call into the Book). A
# constant's mention holds its tree, which is its own entry's to count.
def Term.calls(t: Term, +funs: word.Tab<Fun>, rest: List<&2, U32>) ->
  List<&2, U32>:
  match t:
    case Inj{at, x, a}:
      Term.calls(a, funs, rest)
    case Tup{at, a, b}:
      Term.calls(a, funs, Term.calls(b, funs, rest))
    case Cal{at, x, a, b}:
      +n = Fun.entry(word.Tab.get(Fun, Fun.none(), funs, x))
      +rest = Term.calls(a, funs, rest)
      Bool.pick(List<&2, U32>, U32.is_zero(n), rest, (n - 1 : U32) <> rest)
    case Opr{at, x, a, b}:
      Term.calls(a, funs, Term.calls(b, funs, rest))
    case Lam{at, x, a, b}:
      Term.calls(a, funs, rest)
    case Uni{at, a}:
      Term.calls(a, funs, rest)
    case Get{at, a}:
      Term.calls(a, funs, rest)
    case Mat{at, a, b}:
      Term.calls(a, funs, Term.calls(b, funs, rest))
    case t:
      rest

# Those that the functions of the table t call into, t being of the file
# whose functions are `funs`: a name of another file's function is no
# code of this file.
def Funs.calls(t: word.Tab<Fun>, +funs: word.Tab<Fun>, rest: List<&2, U32>) ->
  List<&2, U32>:
  match t:
    case word.Tip{}:
      rest
    case word.Bin{None{}, lo, hi}:
      Funs.calls(lo, funs, Funs.calls(hi, funs, rest))
    case word.Bin{Some{+f}, lo, hi}:
      +rest = Funs.calls(lo, funs, Funs.calls(hi, funs, rest))
      own = U32.is_zero(Fun.entry(f))
      Bool.pick(
        List<&2, U32>, own, Term.calls(Fun.tree(f), funs, rest), rest
      )

def Book.calls.go(k: Nat, +book: Book, +n: U32, rest: List<&2, U32>) ->
  List<&2, U32>:
  match k:
    case 0n:
      rest
    case 1n+p:
      +f = Def.fun(Book.def(book, n))
      rest = Book.calls.go(p, book, (n + 1 : U32), rest)
      Term.calls(Fun.tree(f), Fun.home(f, word.Tip{}), rest)

# The numbers of the Book's entries that the code of its entries from
# `from` to `upto`, less one, calls into: a kept file's entries are its
# functions, all of them. A number comes once for each call written.
def Book.calls(+book: Book, +from: U32, upto: U32) -> List<&2, U32>:
  Book.calls.go(U32.to_nat((upto - from : U32)), book, from, Nil{})

# Those that a body's code calls into: the code of every function of the
# body, which its last definition's code has (none: a body with no
# function runs nothing).
def Body.calls(body: Body) -> List<&2, U32>:
  match body:
    case Body{book, None{}}:
      Nil{}
    case Body{book, Some{d}}:
      +funs = Fun.home(Def.fun(d), word.Tip{})
      Funs.calls(funs, funs, Nil{})

def Fun.call.end(r: Ran<Val>) -> Result<&2, &2, String, Run>:
  match r:
    case End{why}:
      Fail{why}
    case Has{v, h}:
      Done{Run{v, h}}

# Runs the function f (a Book's entry's code, or a body's last
# definition's) on arg, which it takes, from what its transaction has
# at hand (heat: Heat.start, or what its run before left), while the
# work left lasts, and the spare: Done, with its value and what it
# leaves at hand; or Fail, if it fails: out of work, or no arm (why
# says). The argument's cells have their numbers: a run's cell keeps
# its own, and who makes a value by hand numbers its cells (Val.born).
def Fun.call(+f: Fun, +arg: Val, +heat: Heat) ->
  Result<&2, &2, String, Run>:
  +e = Val.enter(arg, Fun.shape(f))
  todo = Val.pair(Born.val(e), VOne{})
  funs = Fun.home(f, word.Tip{})
  home = {Frame{Fun.name(f), funs, word.Tip{}, 0, todo} : Frame}
  gas = {1n+Heat.left(heat) : Nat}
  tree = Term.run(gas, Fun.tree(f), home, True{}, MAny{})
  read = R.bind(Unit, Val, R.enter(arg, Fun.shape(f)), u => tree)
  run = R.bind(
    Unit, Val, R.pay(Nat.mul(KEPT_WORK(), Born.cells(e))), u => read
  )
  Fun.call.end(run(heat))
