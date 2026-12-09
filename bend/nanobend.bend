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

# The cell of a pair or of a sign: none (a sign with no cell, new or
# old; a pair that a call handed, or that a hand made and no run numbered
# yet); a kept one, which a keep (Val.kept) left, with all its parts,
# kept too; or one born in a run, the `at`-th of the run's cells (from
# 0). A sign has a cell where it is over a number or over a full word
# (20 signs, 40 over `$`: Val.boxed), and nowhere else: so its cell says
# of itself whether it is there, and no reader walks a row to know. A
# kept cell carries the cells of its value, its own and those of its
# parts, counted when it was kept (the C's SIZE): so the size of what is
# kept is read, not walked.
type Cell is Data:
  CBare{}
  CKept{cells: Nat}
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

type Name is Data:
  Name{text: String, var: U32}

# A variable in scope, the outermost first: its name, its type, how often
# a body may use it (its λ's b), and how often the body numbered `body`
# does.
type Bind is Data:
  Bind{name: U32, typ: U32, mark: U32, uses: U32, body: U32}

# Which of the pairs that an argument writes its call hands (MTup: this
# one, and of its two parts those said): the others are born (MAny).
type Mask is Data:
  MAny{}
  MTup{a: Mask, b: Mask}

# A function or a constant (arg = 0), under its name's id: its name, its
# two types, its tree and its shape (Term.shape). One of another file
# has that file's functions too, which its tree's calls name: so has the
# code of a Book's entry, which a run enters; and under a name of the
# file at hand it has the number of its entry and one (`entry`; 0: a
# function of this file).
type Fun is Data:
  Fun{
    name: String,
    arg: U32,
    ret: U32,
    tree: Term,
    shape: Mask,
    book: Maybe<&2, word.Tab<Fun>>,
    entry: U32
  }

# The Book's entry of a definition kept: its name; an alias's type, or
# else a function's two types (arg = 0: a constant's) and its code.
type Def is Data:
  Def{name: String, typ: U32, arg: U32, ret: U32, code: Fun}

# The Book: the types and the entries of the files kept, in the order
# they came. The types' first room is the body's.
type Book is Data:
  Book{types: word.Tab<Typ>, types_len: U32, defs: word.Tab<Def>, defs_len: U32}

type Body is Data:
  Body{book: Book, last: Maybe<&2, Def>}

type Born is Data:
  Born{val: Val, cells: Nat}

# The hot pages of a transaction's cells: the last HOT() that a cold read
# entered, the last first (R.far).
def Hot() -> Data:
  List<&2, Nat>

# What a run has at hand, and its transaction's next run after it: the
# work left; how many cells were born since the transaction's start, by
# its runs or by hand; the hot pages; and how many cells were born when
# the transaction's last run ended: the pages of cells up to there are
# paid (Fun.call); and the stack's mark of the run at hand, in pages of
# STACK_PAGE() bytes over where a run's is first (R.deep).
type Heat is Data:
  Heat{left: Nat, cells: Nat, hot: Hot(), paid: Nat, mark: Nat}

type Run is Data:
  Run{gave: Val, heat: Heat}

type Rest is Data:
  Rest{src: String, line: U32}

type Names is Data:
  Names{ids: Map<&2, U32>, tab: word.Tab<Name>, len: U32}

# The file's own tables: its names, and under each name's id its alias
# and its function; of each type of the file, the one found equal to it.
type Page is Data:
  Page{
    names: Names,
    alias: word.Tab<U32>,
    funs: word.Tab<Fun>,
    same: word.Tab<U32>
  }

# The variables in scope, and how many; the number of the body at hand;
# the variables that a body's later part uses.
type Vars is Data:
  Vars{tab: word.Tab<Bind>, len: U32, body: U32, used: List<&2, U32>}

# The file's unit: its first type, how many types are its own, the Book's
# length before it, and whether it is the body.
type Home is Data:
  Home{types_from: U32, types_own: U32, book_base: U32, loose: Bool}

type Load is Data:
  Load{rest: Rest, book: Book, page: Page, vars: Vars, home: Home}

type Out<-A: Data> is Data:
  Bad{why: String}
  Got{val: A, load: Load}

type Ran<-A: Data> is Data:
  End{why: String}
  Has{val: A, heat: Heat}

# What a function's head asks of a place of its argument: nothing (it
# is not reached: an arm left out), that it be erased, that it be whole
# (a variable takes it, or a body is reached with it still to take), or
# that it be taken apart, and of its two parts what is said.
type Claim is Data:
  KNone{}
  KDrop{}
  KWhole{}
  KOpen{a: Claim, b: Claim}

# What a call has at hand: its function's name, its file's functions and
# their lays, what the Tx has of the Book's code it reached,
# the values of its variables, how many they are, and the values still to
# take: a pair of the next one and of the rest ($: none is left).
type Frame is Data:
  Frame{
    name: String,
    funs: word.Tab<Fun>,
    lays: word.Tab<Lain>,
    code: word.Tab<Coded>,
    vars: word.Tab<Val>,
    size: U32,
    todo: Val
  }

# The lay of a term, of the term's own shape as a run walks it: nothing
# to say (LNon); one part's (LOne: a λ's tree); two parts' (LTwo: a
# pair's, an operation's); a call's (LCal: the slots counted before it,
# whether its return is far, its argument's); a λ{}'s (LMat: whether its
# "-:" arm is far, its "+:" arm, and theirs). A row of signs has the lay
# of what is under it.
type Lay is Data:
  LNon{}
  LOne{a: Lay}
  LTwo{a: Lay, b: Lay}
  LCal{up: Nat, far: Bool, a: Lay}
  LMat{fa: Bool, fb: Bool, a: Lay, b: Lay}

# A function's lay: whether its entry is far, and its tree's.
type Lain is Data:
  Lain{far: Bool, lay: Lay}

# What a Tx has of the code of a Book's entry that it reached: whether
# the entry is far, its lay, and the lays of its file's functions.
type Coded is Data:
  Coded{far: Bool, lay: Lay, lays: word.Tab<Lain>}

# What a walk has at hand: the slots counted on its path, the weight of
# the Tx's code so far, and the calls into the Book written so far, the
# last first.
type Walk is Data:
  Walk{most: Nat, at: Nat, waits: List<&2, U32>}

type Laid<-A: Data> is Data:
  Laid{val: A, walk: Walk}

type Armed is Data:
  Armed{far: Bool, lay: Lay}

type Top is Data:
  Top{id: U32, any: Bool}

type Lays is Data:
  Lays{tab: word.Tab<Lain>, named: Map<&2, Lain>}

# What a file's lay gives: each function's, under its name's id and
# under its name; the weight after the file's code; and the Book's
# entries that its code calls into, in the order of the calls' code.
type Laying is Data:
  Laying{
    lays: word.Tab<Lain>,
    named: Map<&2, Lain>,
    at: Nat,
    waits: List<&2, U32>
  }

# What a Tx has after it reached a file: the weight after the file's
# code, the code of the Book's entries reached so far, and the entries
# that the file's code calls into, in the order of the calls' code.
type Booked is Data:
  Booked{at: Nat, code: word.Tab<Coded>, waits: List<&2, U32>}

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
  190n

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

def Nat.fits(n: Nat, m: U32) -> Bool:
  Nat.fits.go(n, 0, m)

# The type of the numbers: one node, which the Book starts with, after
# the body's room.
def Typ.numb() -> U32:
  65539

# The operations, as they are written, in the order they are tried.
def Oper.words() -> List<&2, String>:
  ["+", "-", "*^", "*", "/", "%", "&", "|", "^", "<<", ">>", "==", "<"]

# What keeping a new cell costs, in work: more than the keep's walk of
# that cell, and the loss of it to come, take of the machine.
def KEEP_WORK() -> Nat:
  2304n

# What a run pays before it reads a kept cell: no cache may have it.
def KEPT_WORK() -> Nat:
  260n

# The far rule's numbers (R.far): a run's cell is fresh while the cells
# born less its number are under WINDOW; then it is of a page of
# CELL_PAGE cells, hot while among the last HOT that entered: its read
# counts MISS_WORK, and a cold read COLD_WORK more.
def WINDOW() -> Nat:
  2048n

def CELL_PAGE() -> Nat:
  1024n

def HOT() -> Nat:
  256n

def COLD_WORK() -> Nat:
  1787n

def MISS_WORK() -> Nat:
  46n

# A run pays the memory that its cells reach: PAGE_WORK for each
# PAGE_CELLS cells born in its transaction, by its runs or by hand.
def PAGE_CELLS() -> Nat:
  256n

def PAGE_WORK() -> Nat:
  2560n

# What the C's helper counts when signs are put that do not fit the
# value's word, or when a sum is taken out of its box (SPEC.md, "Work").
def HELP_WORK() -> Nat:
  31n

def ZONE() -> Nat:
  131072n

def FAR_WORK() -> Nat:
  307n

def STACK_HELD() -> Nat:
  262144n

def STACK_PAGE() -> Nat:
  4096n

def STACK_WORK() -> Nat:
  3072n

# The key, in a Tx's code, of the body's last definition: no entry of the
# Book has that number.
def BODY() -> U32:
  4294967295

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

def List.has(xs: List<&2, U32>, +x: U32) -> Bool:
  match xs:
    case Nil{}:
      False{}
    case Con{h, t}:
      U32.is_eq(h, x) || List.has(t, x)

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

# What an operation counts: SPEC.md's table.
def Oper.work(o: Oper) -> Nat:
  match o:
    case OMlh{}:
      2n
    case OMul{}:
      2n
    case ODiv{}:
      6n
    case OMod{}:
      6n
    case _:
      1n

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
    case Heat{left, cells, hot, paid, mark}:
      left

def Heat.cells(h: Heat) -> Nat:
  match h:
    case Heat{left, cells, hot, paid, mark}:
      cells

def Heat.start(+work: Nat) -> Heat:
  Heat{work, 0n, Nil{}, 0n, 0n}

# Val
# ---

# A value is made and read by hand as the node makes and reads it. A
# number is VNum, and needs no call. What a hand makes has no cell's
# number: the node's hand numbers its cells (vm's Val.pair), as the C's
# hand does when it makes them.
def Val.pair(a: Val, b: Val) -> Val:
  VTup{CBare{}, a, b}

# v under one more sign: False is "-", True is "+".
def Val.sign(v: Val, side: Bool) -> Val:
  VInj{CBare{}, side, v}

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

# The cells of v, by its cells themselves: a pair is one, a sign's cell
# one, a bare sign none; a kept cell says its count, and is not entered.
# It is Val.size(v) for every value that a run, a hand or a keep made (a
# sign has a cell exactly where Val.size counts one), and its steps grow
# with what is new of v, not with v.
def Val.cells(v: Val) -> Nat:
  match v:
    case VOne{}:
      0n
    case VNum{n}:
      0n
    case VTup{CKept{n}, a, b}:
      n
    case VTup{c, a, b}:
      1n+Nat.add(Val.cells(a), Val.cells(b))
    case VInj{CKept{n}, x, a}:
      n
    case VInj{CBare{}, x, a}:
      Val.cells(a)
    case VInj{c, x, a}:
      1n+Val.cells(a)

def Nat.left(+room: Nat, +n: Nat) -> Maybe<&2, Nat>:
  left = {Some{Nat.sub(room, n)} : Maybe<&2, Nat>}
  Bool.pick(Maybe<&2, Nat>, Nat.is_le(n, room), left, None{})

# The room left after v's cells (Val.cells): None if v has more cells
# than room. Val.size is what a value weighs; this is how a node weighs
# one that may share its parts without end, against what a Tx paid: the
# walk ends where the room does, and a kept cell is not entered, so its
# steps grow with the room and with what is new, not with the value.
def Val.left(v: Val, room: Nat) -> Maybe<&2, Nat>:
  match v:
    case VOne{}:
      Some{room}
    case VNum{n}:
      Some{room}
    case VTup{CKept{n}, a, b}:
      Nat.left(room, n)
    case VTup{c, a, b}:
      do Maybe<&2, Nat>:
        room : Nat <- Nat.left(room, 1n)
        room : Nat <- Val.left(a, room)
        Val.left(b, room)
    case VInj{CKept{n}, x, a}:
      Nat.left(room, n)
    case VInj{CBare{}, x, a}:
      Val.left(a, room)
    case VInj{c, x, a}:
      do Maybe<&2, Nat>:
        room : Nat <- Nat.left(room, 1n)
        Val.left(a, room)

# v, old: each new pair of it and each new cell of a sign, kept, with
# the count of its cells: its own, after its parts'. A sign with no cell
# stays bare over what is kept under it: the C keeps cells, and such a
# sign is in its value's word. The walk stops at an old cell, whose
# parts are old: its steps grow with what is new, and with the bare
# signs over an old part, which are 40 a row at the most.
def Val.kept(v: Val) -> Val:
  match v:
    case VOne{}:
      VOne{}
    case VNum{n}:
      VNum{n}
    case VTup{CKept{n}, a, b}:
      VTup{CKept{n}, a, b}
    case VTup{c, a, b}:
      +a = Val.kept(a)
      +b = Val.kept(b)
      VTup{CKept{1n+Nat.add(Val.cells(a), Val.cells(b))}, a, b}
    case VInj{CKept{n}, x, a}:
      VInj{CKept{n}, x, a}
    case VInj{CBare{}, x, a}:
      VInj{CBare{}, x, Val.kept(a)}
    case VInj{c, x, a}:
      +a = Val.kept(a)
      VInj{CKept{1n+Val.cells(a)}, x, a}

# What the pages cost that a hand's cells reached since the
# transaction's last run ended: its next run pays it first.
def Heat.owed(h: Heat) -> Nat:
  match h:
    case Heat{left, cells, hot, paid, mark}:
      to = Nat.div(cells, PAGE_CELLS())
      Nat.mul(PAGE_WORK(), Nat.sub(to, Nat.div(paid, PAGE_CELLS())))

def Heat.end(h: Heat) -> Heat:
  match h:
    case Heat{left, +cells, hot, paid, mark}:
      Heat{left, cells, hot, cells, mark}

def Val.is_num(v: Val) -> Bool:
  match v:
    case VNum{n}:
      True{}
    case _:
      False{}

# The signs that v starts with, down to and with the first that has a
# cell: how many, and whether they end over `$` with none that has one.
# The C keeps a row's last signs in the value's word, 20 at the most
# (nanobend.c, CHAIN), and twice that over `$` (ROW2): the sign put over
# a full word has the cell of the 20 under it. So the walk ends within
# `gas`, however long the row is.
def Val.word.go(gas: Nat, v: Val, +n: Nat) -> Nat & Bool:
  match gas v:
    case 1n+g VInj{CBare{}, x, a}:
      Val.word.go(g, a, 1n+n)
    case 1n+g VInj{c, x, a}:
      (1n+n, False{})
    case 1n+g VOne{}:
      (n, True{})
    case _ _:
      (n, False{})

def Val.word.end(r: Nat & Bool) -> Nat:
  match r:
    case (+n, True{}):
      Bool.pick(Nat, Nat.is_lt(20n, n), Nat.sub(n, 20n), n)
    case (n, False{}):
      n

# The signs in v's word, as the C has them: 0 to 20.
def Val.word(v: Val) -> Nat:
  Val.word.end(Val.word.go(42n, v, 0n))

def Val.boxed.end(r: Nat & Bool) -> Bool:
  match r:
    case (n, True{}):
      Nat.is_eq(n, 40n)
    case (n, False{}):
      Nat.is_eq(n, 20n)

# Whether the sign over v has a cell, which taking that sign off reads:
# a number's, or the box of the 20 signs under it, when v's word is
# full. So 20 signs over `$` are under no cell, and reading them back
# reads none.
def Val.boxed(v: Val) -> Bool:
  match v:
    case VNum{n}:
      True{}
    case v:
      Val.boxed.end(Val.word.go(42n, v, 0n))

# What a λ{} counts more to take v's sign when the sign's cell is a box:
# the 20 signs under it come out of their cell by the C's helper, and by
# a λ!'s read.
def Val.box_work(v: Val) -> Nat:
  match v:
    case VInj{CBare{}, x, a}:
      0n
    case VInj{c, x, VNum{n}}:
      0n
    case VInj{c, x, a}:
      Nat.add(HELP_WORK(), 2n)
    case _:
      0n

# v as a function of the shape m finds it at its entry, and how many
# kept pairs of the shape it read there: a function reads every pair of
# its shape that was not handed when it is entered, before any of its
# λ{} runs, so a kept one is read (and counted) then, whatever the arm
# taken does with it, and its λ! reads no more: here a pair of the
# shape has no cell from there on (it is taken apart or erased, never
# kept). The read of one that the run bore is R.enter's.
def Val.enter(v: Val, m: Mask) -> Born:
  match v m:
    case VTup{CKept{_}, a, b} MTup{p, q}:
      +l = Val.enter(a, p)
      +r = Val.enter(b, q)
      Born{
        VTup{CBare{}, Born.val(l), Born.val(r)},
        1n+Nat.add(Born.cells(l), Born.cells(r))
      }
    case VTup{c, a, b} MTup{p, q}:
      +l = Val.enter(a, p)
      +r = Val.enter(b, q)
      Born{
        VTup{CBare{}, Born.val(l), Born.val(r)},
        Nat.add(Born.cells(l), Born.cells(r))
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
    case VTup{CKept{_}, a, b}:
      KEPT_WORK()
    case _:
      0n

# What a λ{} pays to take v's sign, over its own work: the sign's cell,
# if it has one and is kept, is read. A sign that a run put over a kept
# value is the run's, and so is its cell.
def Val.peel_work(v: Val) -> Nat:
  match v:
    case VInj{CKept{_}, x, a}:
      KEPT_WORK()
    case _:
      0n

# The room left after the new cells of v: None if they are more. A cell
# is a pair's, or its sign's (a number's is the sign's over it, a box
# that of the sign over its 20): new when the run or a hand made it. A
# bare sign has none; an old pair or an old sign's cell is not entered:
# its parts are old. So new signs over old ones count the cells that
# they got when they were put, and nothing of the row under them.
def Val.news(v: Val, room: Nat) -> Maybe<&2, Nat>:
  match v:
    case VOne{}:
      Some{room}
    case VNum{m}:
      Some{room}
    case VTup{CKept{_}, a, b}:
      Some{room}
    case VTup{c, a, b}:
      do Maybe<&2, Nat>:
        room : Nat <- Nat.left(room, 1n)
        room : Nat <- Val.news(a, room)
        Val.news(b, room)
    case VInj{CKept{_}, x, a}:
      Some{room}
    case VInj{CBare{}, x, a}:
      Val.news(a, room)
    case VInj{c, x, a}:
      do Maybe<&2, Nat>:
        room : Nat <- Nat.left(room, 1n)
        Val.news(a, room)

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
  Fun{"", 0, 0, Non{}, MAny{}, None{}, 0}

def Fun.name(f: Fun) -> String:
  match f:
    case Fun{name, arg, ret, tree, shape, book, entry}:
      name

def Fun.arg(f: Fun) -> U32:
  match f:
    case Fun{name, arg, ret, tree, shape, book, entry}:
      arg

def Fun.ret(f: Fun) -> U32:
  match f:
    case Fun{name, arg, ret, tree, shape, book, entry}:
      ret

def Fun.tree(f: Fun) -> Term:
  match f:
    case Fun{name, arg, ret, tree, shape, book, entry}:
      tree

def Fun.shape(f: Fun) -> Mask:
  match f:
    case Fun{name, arg, ret, tree, shape, book, entry}:
      shape

def Fun.home(f: Fun, funs: word.Tab<Fun>) -> word.Tab<Fun>:
  match f:
    case Fun{name, arg, ret, tree, shape, None{}, entry}:
      funs
    case Fun{name, arg, ret, tree, shape, Some{home}, entry}:
      home

def Fun.is_whole(f: Fun) -> Bool:
  match f:
    case Fun{name, arg, ret, tree, shape, book, entry}:
      Bool.not(Term.is_non(tree)) && U32.is_zero(arg)

def Fun.is_own(f: Fun) -> Bool:
  match f:
    case Fun{name, arg, ret, tree, shape, None{}, entry}:
      Bool.not(U32.is_zero(ret))
    case Fun{name, arg, ret, tree, shape, Some{funs}, entry}:
      False{}

def Fun.entry(f: Fun) -> U32:
  match f:
    case Fun{name, arg, ret, tree, shape, book, entry}:
      entry

# f, as the name of the file at hand has it: the code of the Book's
# entry numbered n (an alias has no code, and stays as it is).
def Fun.booked(f: Fun, n: U32, alias: Bool) -> Fun:
  match f alias:
    case Fun{name, arg, ret, tree, shape, book, entry} False{}:
      Fun{name, arg, ret, tree, shape, book, (n + 1 : U32)}
    case f alias:
      f

# Def
# ---

def Def.none() -> Def:
  Def{"", 0, 0, 0, Fun.none()}

def Def.fun(d: Def) -> Fun:
  match d:
    case Def{name, typ, arg, ret, code}:
      code

def Def.typ(d: Def) -> U32:
  match d:
    case Def{name, typ, arg, ret, code}:
      typ

def Def.close(d: Def, funs: word.Tab<Fun>) -> Def:
  match d:
    case Def{name, typ, arg, ret, Fun{text, a, r, tree, shape, none, entry}}:
      Def{name, typ, arg, ret, Fun{text, a, r, tree, shape, Some{funs}, entry}}

# String
# ------

def String.code(s: String) -> U32:
  match s:
    case SNil{}:
      0
    case SCon{Chr{c}, t}:
      c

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

def Rest.skip(r: Rest) -> Rest:
  match r:
    case Rest{src, line}:
      String.skip(src, line, False{})

def Rest.code(r: Rest) -> U32:
  match r:
    case Rest{src, line}:
      String.code(src)

def Rest.line(r: Rest) -> U32:
  match r:
    case Rest{src, line}:
      line

def Rest.has(r: Rest, w: String) -> Bool:
  match r:
    case Rest{src, line}:
      String.starts_with(src, w)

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

def Names.find(n: Names, text: String) -> U32:
  match n:
    case Names{ids, tab, len}:
      Pair.snd(Map<&2, U32>, U32, Map.get(U32, 0, ids, text))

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

def Names.get(n: Names, x: U32) -> Name:
  match n:
    case Names{ids, tab, len}:
      word.Tab.get(Name, Name{"", 0}, tab, x)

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

def Book.size(book: Book) -> U32:
  match book:
    case Book{types, types_len, defs, defs_len}:
      defs_len

def Book.type(book: Book, t: U32) -> Typ:
  match book:
    case Book{types, types_len, defs, defs_len}:
      word.Tab.get(Typ, TNil{}, types, t)

def Book.set_type(book: Book, t: U32, typ: Typ) -> Book:
  match book:
    case Book{types, types_len, defs, defs_len}:
      Book{word.Tab.set(Typ, types, t, typ), types_len, defs, defs_len}

def Book.type_push(book: Book, typ: Typ) -> Book:
  match book:
    case Book{types, +types_len, defs, defs_len}:
      types = word.Tab.set(Typ, types, types_len, typ)
      Book{types, (types_len + 1 : U32), defs, defs_len}

def Book.def(book: Book, n: U32) -> Def:
  match book:
    case Book{types, types_len, defs, defs_len}:
      word.Tab.get(Def, Def.none(), defs, n)

def Book.def_push(book: Book, d: Def) -> Book:
  match book:
    case Book{types, types_len, defs, +defs_len}:
      defs = word.Tab.set(Def, defs, defs_len, d)
      Book{types, types_len, defs, (defs_len + 1 : U32)}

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

def Term.fits(a: Term, m: Mask) -> Bool:
  match a m:
    case a MAny{}:
      True{}
    case Tup{at, x, y} MTup{p, q}:
      Term.fits(x, p) && Term.fits(y, q)
    case a MTup{p, q}:
      False{}

def Term.shape(tree: Term) -> Mask:
  Claim.mask(Claims.head(Head.walk(tree, 1n)))

# A call of a function of the same file (g, of no other file's table)
# whose argument writes a pair at every place of the function's shape
# hands exactly those pairs: none of them is born. If the argument fails
# to write a pair at one place of the shape, the call hands nothing; and
# a call of another file's function (a Book's entry) hands nothing.
def Fun.hands(g: Fun, +a: Term) -> Mask:
  match g:
    case Fun{name, arg, ret, tree, +shape, None{}, entry}:
      Bool.pick(Mask, Term.fits(a, shape), shape, MAny{})
    case Fun{name, arg, ret, tree, shape, Some{funs}, entry}:
      MAny{}

# Lay
# ===
#
# Where a file's code lies in its Tx's, and the slots of its paths'
# stacks, by SPEC.md's table of slots and weights ("Work"): what is
# written adds slots to its path and weight to the Tx's code. A lay is
# one walk of a file's functions, in the order that the C emits them (the
# rising order of their names' numbers: clang/nanobend.c, file_emit),
# from the weight of the Tx's code so far. It gives each call the slots
# counted before it, and each entry, arm and return whether it is far: at
# the weight ZONE or past it. The C has no such walk: its compiler knows
# these as it emits code. This one is the walk of the kit's counter
# (test/price_rows.c: lay, l_tree, l_term, l_call, l_hand), which counts
# by SPEC.md's words alone.

def Lay.a(l: Lay) -> Lay:
  match l:
    case LOne{a}:
      a
    case LTwo{a, b}:
      a
    case LCal{up, far, a}:
      a
    case LMat{fa, fb, a, b}:
      a
    case LNon{}:
      LNon{}

def Lay.b(l: Lay) -> Lay:
  match l:
    case LTwo{a, b}:
      b
    case LMat{fa, fb, a, b}:
      b
    case _:
      LNon{}

def Lay.up(l: Lay) -> Nat:
  match l:
    case LCal{up, far, a}:
      up
    case _:
      0n

def Lay.far(l: Lay) -> Bool:
  match l:
    case LCal{up, far, a}:
      far
    case _:
      False{}

def Lay.arm(l: Lay, x: Bool) -> Bool:
  match l x:
    case LMat{fa, fb, a, b} False{}:
      fa
    case LMat{fa, fb, a, b} True{}:
      fb
    case _ _:
      False{}

def Coded.none() -> Coded:
  Coded{False{}, LNon{}, word.Tip{}}

def Coded.lays(c: Coded) -> word.Tab<Lain>:
  match c:
    case Coded{far, lay, lays}:
      lays

def Coded.lain(c: Coded) -> Lain:
  match c:
    case Coded{far, lay, lays}:
      Lain{far, lay}

def Lain.none() -> Lain:
  Lain{False{}, LNon{}}

def Lain.far(n: Lain) -> Bool:
  match n:
    case Lain{far, lay}:
      far

def Lain.lay(n: Lain) -> Lay:
  match n:
    case Lain{far, lay}:
      lay

def Mask.is_tup(m: Mask) -> Bool:
  match m:
    case MAny{}:
      False{}
    case MTup{a, b}:
      True{}

def Mask.pairs(m: Mask) -> Nat:
  match m:
    case MAny{}:
      0n
    case MTup{a, b}:
      1n+Nat.add(Mask.pairs(a), Mask.pairs(b))

def Masks.head(q: List<&2, Mask>) -> Mask:
  match q:
    case Nil{}:
      MAny{}
    case Con{m, r}:
      m

def Masks.tail(q: List<&2, Mask>) -> List<&2, Mask>:
  match q:
    case Nil{}:
      Nil{}
    case Con{m, r}:
      r

def Term.is_inner(t: Term) -> Bool:
  match t:
    case Get{at, a}:
      True{}
    case Mat{at, a, b}:
      True{}
    case _:
      False{}

# W
# -

def W(A: Data) -> Type:
  @+w: Walk -> Laid<A>

def W.pure(-A: Data, x: A) -> W(A):
  +w => Laid{x, w}

def W.bind.go(-A: Data, -B: Data, r: Laid<A>, f: A -> W(B)) -> Laid<B>:
  match r:
    case Laid{x, w}:
      f(x)(w)

def W.bind(-A: Data, -B: Data, m: W(A), f: A -> W(B)) -> W(B):
  +w => W.bind.go(A, B, m(w), f)

def W.slot.go(k: Nat, w: Walk) -> Laid<Unit>:
  match w:
    case Walk{most, at, waits}:
      Laid{Unit{}, Walk{Nat.add(most, k), at, waits}}

def W.slot(+k: Nat) -> W(Unit):
  +w => W.slot.go(k, w)

def W.weigh.go(k: Nat, w: Walk) -> Laid<Unit>:
  match w:
    case Walk{most, at, waits}:
      Laid{Unit{}, Walk{most, Nat.add(at, k), waits}}

def W.weigh(+k: Nat) -> W(Unit):
  +w => W.weigh.go(k, w)

def W.most.go(w: Walk) -> Laid<Nat>:
  match w:
    case Walk{+most, at, waits}:
      Laid{most, Walk{most, at, waits}}

def W.most() -> W(Nat):
  +w => W.most.go(w)

def W.put.go(most: Nat, w: Walk) -> Laid<Unit>:
  match w:
    case Walk{_, at, waits}:
      Laid{Unit{}, Walk{most, at, waits}}

def W.put(+most: Nat) -> W(Unit):
  +w => W.put.go(most, w)

def W.far.go(w: Walk) -> Laid<Bool>:
  match w:
    case Walk{most, +at, waits}:
      Laid{Nat.is_le(ZONE(), at), Walk{most, at, waits}}

def W.far() -> W(Bool):
  +w => W.far.go(w)

def W.wait.go(n: U32, w: Walk) -> Laid<Unit>:
  match w:
    case Walk{most, at, waits}:
      Laid{Unit{}, Walk{most, at, Con{n, waits}}}

# A call into the Book's entry numbered `entry` less one is written: none
# if `entry` is 0.
def W.wait(+entry: U32) -> W(Unit):
  +w => word.Bool.if(
    Laid<Unit>,
    U32.is_zero(entry),
    u => Laid{Unit{}, w},
    u => W.wait.go((entry - 1 : U32), w)
  )

# The weight of a row of `row` signs, put 16 at a time: a pair's or a
# `$`'s innermost 16 weigh nothing.
def W.row(row: Nat, plain: Bool) -> W(Unit):
  groups = Nat.div(Nat.add(row, 15n), 16n)
  W.weigh(Nat.mul(140n, Nat.sub(groups, Bool.pick(Nat, plain, 1n, 0n))))

# The lay of the expression t (price_rows.c: l_term, l_call, l_hand):
# `any` says which variables are shared, m which of its written pairs
# the call at hand hands, `last` that it is its body's last call, and
# `row` how many signs are over it in its row.
def Lay.term(
  +t: Term,
  +any: word.Tab<Bool>,
  +funs: word.Tab<Fun>,
  +m: Mask,
  +last: Bool,
  +row: Nat
) -> W(Lay):
  match t:
    case Inj{at, x, a}:
      Lay.term(a, any, funs, MAny{}, False{}, 1n+row)
    case Var{at, x, b}:
      +shared = word.Tab.get(Bool, False{}, any, x)
      do W<Lay>:
        W.slot(Bool.pick(Nat, shared, 1n, 0n))
        W.weigh(Bool.pick(Nat, shared, 32n, 0n))
        W.row(row, False{})
        return LNon{}
    case One{at}:
      do W<Lay>:
        W.slot(1n)
        W.weigh(24n)
        W.row(row, True{})
        return LNon{}
    case Num{at, x}:
      do W<Lay>:
        W.slot(1n)
        W.weigh(32n)
        W.row(row, False{})
        return LNon{}
    case Tup{at, a, b}:
      do W<Lay>:
        la : Lay <- Lay.term(a, any, funs, Mask.a(m), False{}, 0n)
        lb : Lay <- Lay.term(b, any, funs, Mask.b(m), False{}, 0n)
        W.weigh(Bool.pick(Nat, Mask.is_tup(m), 0n, 114n))
        W.row(row, True{})
        return LTwo{la, lb}
    case Opr{at, x, a, b}:
      +litb = Term.is_num(b)
      skipa = (Bool.not(litb) && Term.is_num(a)) || Term.is_var(a)
      skipb = litb || Term.is_var(b)
      wa = Lay.term(a, any, funs, MAny{}, False{}, 0n)
      wb = Lay.term(b, any, funs, MAny{}, False{}, 0n)
      wa = Bool.pick(W(Lay), skipa, W.pure(Lay, LNon{}), wa)
      wb = Bool.pick(W(Lay), skipb, W.pure(Lay, LNon{}), wb)
      do W<Lay>:
        W.weigh(75n)
        la : Lay <- wa
        lb : Lay <- wb
        W.slot(1n)
        W.row(row, False{})
        return LTwo{la, lb}
    case Cal{at, x, a, b}:
      +g = word.Tab.get(Fun, Fun.none(), funs, x)
      +h = Fun.hands(g, a)
      +p = Mask.pairs(h)
      do W<Lay>:
        up : Nat <- W.most()
        W.slot(1n+Nat.mul(2n, p))
        W.weigh(Nat.add(460n, Nat.mul(87n, p)))
        la : Lay <- Lay.term(a, any, funs, h, False{}, 0n)
        W.slot(1n+p)
        far : Bool <- W.far()
        W.wait(Fun.entry(g))
        W.row(row, False{})
        return LCal{up, Bool.not(last) && far, la}
    case _:
      W.pure(Lay, LNon{})

# An arm of a λ{}: whether it is far; an arm left out weighs as one;
# its path starts at the λ{}'s slots, `most`; then its own walk, w.
def Lay.side(non: Bool, most: Nat, w: W(Lay)) -> W(Armed):
  do W<Armed>:
    far : Bool <- W.far()
    W.weigh(Bool.pick(Nat, non, 88n, 0n))
    W.put(most)
    l : Lay <- w
    return Armed{far, l}

def Lay.mat(first: Bool, x: Armed, y: Armed) -> Lay:
  match first x y:
    case True{} Armed{fb, lb} Armed{fa, la}:
      LMat{fa, fb, la, lb}
    case False{} Armed{fa, la} Armed{fb, lb}:
      LMat{fa, fb, la, lb}

# A λ{}'s two arms, whose walks are wa and wb: the "+:" arm's code comes
# first if `first` (it is a λ! or a λ{}: price_rows.c, l_tree; SPEC.md).
def Lay.arms.go(
  +first: Bool, nonx: Bool, nony: Bool, wx: W(Lay), wy: W(Lay)
) -> W(Lay):
  do W<Lay>:
    W.weigh(533n)
    m : Nat <- W.most()
    +most : Nat = m
    x : Armed <- Lay.side(nonx, most, wx)
    y : Armed <- Lay.side(nony, most, wy)
    return Lay.mat(first, x, y)

def Lay.arms(
  first: Bool, nona: Bool, nonb: Bool, wa: W(Lay), wb: W(Lay)
) -> W(Lay):
  match first:
    case True{}:
      Lay.arms.go(True{}, nonb, nona, wb, wa)
    case False{}:
      Lay.arms.go(False{}, nona, nonb, wa, wb)

# The lay of the tree t (price_rows.c: l_tree): `size` variables are
# named so far, and q says which of the values still to take are places
# of the function's shape.
def Lay.tree(
  +t: Term,
  +any: word.Tab<Bool>,
  +size: U32,
  +funs: word.Tab<Fun>,
  +q: List<&2, Mask>
) -> W(Lay):
  match t:
    case Non{}:
      W.pure(Lay, LNon{})
    case Lam{at, x, a, b}:
      any = word.Tab.set(Bool, any, size, U32.is_eq(b, 2))
      do W<Lay>:
        l : Lay <- Lay.tree(a, any, (size + 1 : U32), funs, Masks.tail(q))
        return LOne{l}
    case Uni{at, a}:
      do W<Lay>:
        l : Lay <- Lay.tree(a, any, size, funs, Masks.tail(q))
        return LOne{l}
    case Get{at, a}:
      +m = Masks.head(q)
      +shape = Mask.is_tup(m)
      rest = {Con{Mask.a(m), Con{Mask.b(m), Masks.tail(q)}} : List<&2, Mask>}
      do W<Lay>:
        W.slot(Bool.pick(Nat, shape, 0n, 2n))
        W.weigh(Bool.pick(Nat, shape, 0n, 307n))
        l : Lay <- Lay.tree(a, any, size, funs, rest)
        return LOne{l}
    case Mat{at, a, b}:
      +rest = {Con{MAny{}, Masks.tail(q)} : List<&2, Mask>}
      wa = Lay.tree(a, any, size, funs, rest)
      wb = Lay.tree(b, any, size, funs, rest)
      Lay.arms(Term.is_inner(b), Term.is_non(a), Term.is_non(b), wa, wb)
    case Cal{at, x, a, b}:
      Lay.term(Cal{at, x, a, b}, any, funs, MAny{}, True{}, 0n)
    case t:
      do W<Lay>:
        l : Lay <- Lay.term(t, any, funs, MAny{}, False{}, 0n)
        W.weigh(64n)
        return l

# The lay of the function g (price_rows.c: lay's loop; nanobend.c:
# fun_emit): its entry, the pairs of its shape, then its tree.
def Lay.fun(+g: Fun, +funs: word.Tab<Fun>) -> W(Lain):
  +shape = Fun.shape(g)
  +p = Mask.pairs(shape)
  q = {[shape] : List<&2, Mask>}
  do W<Lain>:
    far : Bool <- W.far()
    W.weigh(Nat.mul(307n, p))
    W.put(Nat.add(2n, Nat.mul(2n, p)))
    l : Lay <- Lay.tree(Fun.tree(g), word.Tip{}, 0, funs, q)
    return Lain{far, l}

def Funs.top.join(here: Bool, lo: Top, hi: Top) -> Top:
  match lo hi:
    case Top{a, +sa} Top{b, +sb}:
      x = Bool.pick(U32, sa, (a * 2 : U32), 0)
      y = Bool.pick(U32, sb, ((b * 2 : U32) + 1 : U32), 0)
      Top{U32.max(x, y), here || sa || sb}

def Funs.top(t: word.Tab<Fun>) -> Top:
  match t:
    case word.Tip{}:
      Top{0, False{}}
    case word.Bin{at, lo, hi}:
      Funs.top.join(Maybe.is_some(&2, Fun, at), Funs.top(lo), Funs.top(hi))

# Whether g is a function or a constant of the file at hand, which has
# code there: a name of another file's has none.
def Fun.is_code(g: Fun) -> Bool:
  match g:
    case Fun{name, arg, ret, tree, shape, None{}, entry}:
      Bool.not(Term.is_non(tree))
    case Fun{name, arg, ret, tree, shape, Some{home}, entry}:
      False{}

def Lays.put(code: Bool, lays: word.Tab<Lain>, id: U32, l: Lain) ->
  word.Tab<Lain>:
  match code:
    case True{}:
      word.Tab.set(Lain, lays, id, l)
    case False{}:
      lays

def Named.put(code: Bool, named: Map<&2, Lain>, name: String, l: Lain) ->
  Map<&2, Lain>:
  match code:
    case True{}:
      Map.set(&2, Lain, named, name, l)
    case False{}:
      named

def Lay.funs(
  k: Nat,
  +id: U32,
  +funs: word.Tab<Fun>,
  lays: word.Tab<Lain>,
  named: Map<&2, Lain>
) -> W(Lays):
  match k:
    case 0n:
      W.pure(Lays, Lays{lays, named})
    case 1n+k:
      +g = word.Tab.get(Fun, Fun.none(), funs, id)
      +code = Fun.is_code(g)
      w = word.Bool.if(
        W(Lain),
        code,
        u => Lay.fun(g, funs),
        u => W.pure(Lain, Lain.none())
      )
      do W<Lays>:
        n : Lain <- w
        +l : Lain = n
        tab : word.Tab<Lain> = Lays.put(code, lays, id, l)
        names : Map<&2, Lain> = Named.put(code, named, Fun.name(g), l)
        Lay.funs(k, (id + 1 : U32), funs, tab, names)

def Lay.file.end(r: Laid<Lays>) -> Laying:
  match r:
    case Laid{Lays{lays, named}, Walk{most, at, waits}}:
      Laying{lays, named, at, List.reverse(&2, U32, waits)}

def Lay.file.go(+funs: word.Tab<Fun>, at: Nat, top: Top) -> Laying:
  match top:
    case Top{most, any}:
      walk = Lay.funs(U32.to_nat(most), 1, funs, word.Tip{}, Map.new(&2, Lain))
      Lay.file.end(walk(Walk{0n, at, Nil{}}))

# The lay of the file whose functions are `funs`, its code after the
# weight `at` of its Tx's: its functions in the rising order of their
# names' ids, as the C emits them.
def Lay.file(+funs: word.Tab<Fun>, at: Nat) -> Laying:
  Lay.file.go(funs, at, Funs.top(funs))

def Fun.is_closed(f: Fun) -> Bool:
  match f:
    case Fun{name, arg, ret, tree, shape, None{}, entry}:
      False{}
    case Fun{name, arg, ret, tree, shape, Some{home}, entry}:
      True{}

def Coded.of(n: Lain, lays: word.Tab<Lain>) -> Coded:
  match n:
    case Lain{far, lay}:
      Coded{far, lay, lays}

def Coded.put(
  code: word.Tab<Coded>, has: Bool, n: U32, l: Lain, lays: word.Tab<Lain>
) -> word.Tab<Coded>:
  match has:
    case True{}:
      word.Tab.set(Coded, code, n, Coded.of(l, lays))
    case False{}:
      code

def Book.home(k: Nat, +book: Book, +n: U32) -> Maybe<&2, word.Tab<Fun>>:
  match k:
    case 0n:
      None{}
    case 1n+k:
      +f = Def.fun(Book.def(book, n))
      word.Bool.if(
        Maybe<&2, word.Tab<Fun>>,
        Fun.is_closed(f),
        u => Some{Fun.home(f, word.Tip{})},
        u => Book.home(k, book, (n + 1 : U32))
      )

def Lay.entries(
  k: Nat,
  +book: Book,
  +n: U32,
  +lays: word.Tab<Lain>,
  +named: Map<&2, Lain>,
  code: word.Tab<Coded>
) -> word.Tab<Coded>:
  match k:
    case 0n:
      code
    case 1n+k:
      +f = Def.fun(Book.def(book, n))
      got = Map.get(Lain, Lain.none(), named, Fun.name(f))
      l = Pair.snd(Map<&2, Lain>, Lain, got)
      more = Coded.put(code, Fun.is_closed(f), n, l, lays)
      Lay.entries(k, book, (n + 1 : U32), lays, named, more)

def Lay.book.end(
  k: Nat, +book: Book, +from: U32, code: word.Tab<Coded>, l: Laying
) -> Booked:
  match l:
    case Laying{+lays, named, at, waits}:
      Booked{at, Lay.entries(k, book, from, lays, named, code), waits}

def Lay.book.go(
  +k: Nat,
  +book: Book,
  +from: U32,
  at: Nat,
  code: word.Tab<Coded>,
  home: Maybe<&2, word.Tab<Fun>>
) -> Booked:
  match home:
    case None{}:
      Booked{at, code, Nil{}}
    case Some{funs}:
      Lay.book.end(k, book, from, code, Lay.file(funs, at))

# A Tx reaches the file whose entries are the Book's from `from` to
# `upto`, less one: its code weighs after `at` (the C makes it then:
# nanobend.c, file_reach), and each of its functions gets its lay in
# `code`.
def Lay.book(
  +book: Book, +from: U32, upto: U32, at: Nat, code: word.Tab<Coded>
) -> Booked:
  +k = U32.to_nat((upto - from : U32))
  Lay.book.go(k, book, from, at, code, Book.home(k, book, from))

def Lay.body.end(name: String, l: Laying) -> Booked:
  match l:
    case Laying{lays, named, at, waits}:
      got = Map.get(Lain, Lain.none(), named, name)
      n = Pair.snd(Map<&2, Lain>, Lain, got)
      code = word.Tab.set(Coded, word.Tip{}, BODY(), Coded.of(n, lays))
      Booked{at, code, waits}

# What a Tx has after its body loaded: the body's code weighs first, from
# 0 (the C's heap_back, then body_load), and its last definition's lay is
# under BODY().
def Lay.body(last: Maybe<&2, Def>) -> Booked:
  match last:
    case None{}:
      Booked{0n, word.Tip{}, Nil{}}
    case Some{d}:
      +f = Def.fun(d)
      Lay.body.end(Fun.name(f), Lay.file(Fun.home(f, word.Tip{}), 0n))

def Booked.waits(b: Booked) -> List<&2, U32>:
  match b:
    case Booked{at, code, waits}:
      waits

# Frame
# -----

def Frame.fun(f: Frame, x: U32) -> Fun:
  match f:
    case Frame{name, funs, lays, code, vars, size, todo}:
      word.Tab.get(Fun, Fun.none(), funs, x)

def Frame.coded.if(f: Frame, entry: U32, x: U32, own: Bool) -> Coded:
  match f own:
    case Frame{name, funs, +lays, code, vars, size, todo} True{}:
      Coded.of(word.Tab.get(Lain, Lain.none(), lays, x), lays)
    case Frame{name, funs, lays, code, vars, size, todo} False{}:
      word.Tab.get(Coded, Coded.none(), code, (entry - 1 : U32))

def Frame.coded(f: Frame, g: Fun, x: U32) -> Coded:
  +entry = Fun.entry(g)
  Frame.coded.if(f, entry, x, U32.is_zero(entry))

def Frame.call(f: Frame, +g: Fun, lays: word.Tab<Lain>, todo: Val) -> Frame:
  match f:
    case Frame{name, funs, here, code, vars, size, rest}:
      Frame{Fun.name(g), Fun.home(g, funs), lays, code, word.Tip{}, 0, todo}

def Frame.name(f: Frame) -> String:
  match f:
    case Frame{name, funs, lays, code, vars, size, todo}:
      name

def Frame.var(f: Frame, x: U32) -> Val:
  match f:
    case Frame{name, funs, lays, code, vars, size, todo}:
      word.Tab.get(Val, VOne{}, vars, x)

def Frame.top(f: Frame) -> Val:
  match f:
    case Frame{name, funs, lays, code, vars, size, todo}:
      Val.a(todo)

# f less the next value: a λ$ took it.
def Frame.pop(f: Frame) -> Frame:
  match f:
    case Frame{name, funs, lays, code, vars, size, todo}:
      Frame{name, funs, lays, code, vars, size, Val.b(todo)}

# f, a new variable naming the next value: a λx. took it.
def Frame.bind(f: Frame) -> Frame:
  match f:
    case Frame{name, funs, lays, code, vars, +size, +todo}:
      vars = word.Tab.set(Val, vars, size, Val.a(todo))
      Frame{name, funs, lays, code, vars, (size + 1 : U32), Val.b(todo)}

# f, the two parts of the next value coming next: a λ! took that pair.
def Frame.open(f: Frame) -> Frame:
  match f:
    case Frame{name, funs, lays, code, vars, size, +todo}:
      +v = Val.a(todo)
      rest = Val.pair(Val.b(v), Val.b(todo))
      Frame{name, funs, lays, code, vars, size, Val.pair(Val.a(v), rest)}

# f, what is under the next value's sign coming next: a λ{} took it.
def Frame.peel(f: Frame) -> Frame:
  match f:
    case Frame{name, funs, lays, code, vars, size, +todo}:
      todo = Val.pair(Val.a(Val.a(todo)), Val.b(todo))
      Frame{name, funs, lays, code, vars, size, todo}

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

def P.must(b: Bool, at: U32, why: String) -> P(Unit):
  word.Bool.if(P(Unit), b, _ => P.unit(), _ => P.fail(Unit, at, why))

def P.then(m: P(Unit), x: U32) -> P(U32):
  do P<U32>:
    m
    return x

def P.skip() -> P(Unit):
  +s => Got{Unit{}, Load.set_rest(s, Rest.skip(Load.rest(s)))}

# The line where the parser is: the C's `at = P`.
def P.line() -> P(U32):
  +s => Got{Rest.line(Load.rest(s)), s}

def P.code() -> P(U32):
  +s => Got{Rest.code(Load.rest(s)), s}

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

def P.run(k: Nat) -> P(String):
  do P<String>:
    +run : String <- +s => Got{Rest.run(Load.rest(s), k), s}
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

def P.name_id(+text: String) -> P(U32):
  do P<U32>:
    +n : Names <- P.names()
    +x : U32 = Names.find(n, text)
    +new : Bool = U32.is_zero(x)
    P.set_names(Bool.pick(Names, new, Names.push(n, text), n))
    return Bool.pick(U32, new, Names.len(n), x)

def P.text(x: U32) -> P(String):
  do P<String>:
    n : Names <- P.names()
    return Name.text(Names.get(n, x))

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

def P.type_new(typ: Typ) -> P(U32):
  +s =>
    +book = Load.book(s)
    Got{Book.types_len(book), Load.set_book(s, Book.type_push(book, typ))}

def P.def(n: U32) -> P(Def):
  +s => Got{Book.def(Load.book(s), n), s}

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

def P.vars_len() -> P(U32):
  +s => Got{Vars.len(Load.vars(s)), s}

def P.set_vars_len(n: U32) -> P(Unit):
  +s => Got{Unit{}, Load.set_vars(s, Vars.set_len(Load.vars(s), n))}

def P.scope(v: U32) -> P(Bind):
  +s => Got{Vars.get(Load.vars(s), v), s}

def P.set_scope(v: U32, b: Bind) -> P(Unit):
  +s => Got{Unit{}, Load.set_vars(s, Vars.set(Load.vars(s), v, b))}

# The number of the body at hand; `more` is added to it first.
def P.body(more: U32) -> P(U32):
  do P<U32>:
    +v : Vars <- P.vars()
    +n : U32 = (Vars.body(v) + more : U32)
    P.set_vars(Vars.set_body(v, n))
    return n

# Whether the body at hand uses the variable x after where its walk is,
# which goes from its end: x is listed from now on.
def P.used(+x: U32) -> P(Bool):
  do P<Bool>:
    +v : Vars <- P.vars()
    P.set_vars(Vars.set_used(v, Con{x, Vars.used(v)}))
    return List.has(Vars.used(v), x)

def P.set_used(used: List<&2, U32>) -> P(Unit):
  +s => Got{Unit{}, Load.set_vars(s, Vars.set_used(Load.vars(s), used))}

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

def R.lazy(-A: Data, f: Unit -> R(A)) -> R(A):
  +h => f(Unit{})(h)

def R.fail(-A: Data, why: String) -> R(A):
  +h => End{why}

def R.pay.if(
  k: Nat, left: Nat, cells: Nat, hot: Hot(), paid: Nat, mark: Nat, short: Bool
) -> Ran<Unit>:
  match short:
    case True{}:
      End{"out of work"}
    case False{}:
      Has{Unit{}, Heat{Nat.sub(left, k), cells, hot, paid, mark}}

def R.pay.go(+k: Nat, h: Heat) -> Ran<Unit>:
  match h:
    case Heat{+left, cells, hot, paid, mark}:
      R.pay.if(k, left, cells, hot, paid, mark, Nat.is_lt(left, k))

# Counts k: the run ends if less work is left.
def R.pay(+k: Nat) -> R(Unit):
  +h => R.pay.go(k, h)

def R.born.if(
  left: Nat,
  +cells: Nat,
  hot: Hot(),
  paid: Nat,
  mark: Nat,
  cost: Nat,
  short: Bool
) -> Ran<Nat>:
  match short:
    case True{}:
      End{"out of work"}
    case False{}:
      Has{cells, Heat{Nat.sub(left, cost), 1n+cells, hot, paid, mark}}

def R.born.go(h: Heat) -> Ran<Nat>:
  match h:
    case Heat{+left, +cells, hot, paid, mark}:
      full = Nat.is_eq(Nat.mod(1n+cells, PAGE_CELLS()), 0n)
      +cost = Bool.pick(Nat, full, PAGE_WORK(), 0n)
      R.born.if(left, cells, hot, paid, mark, cost, Nat.is_lt(left, cost))

# A cell is born: its number, the count of those born before it. The
# cell that fills a page of PAGE_CELLS() counts PAGE_WORK(): the run ends
# if less work is left.
def R.born() -> R(Nat):
  +h => R.born.go(h)

def Hot.has(+n: Nat, ps: Hot()) -> Bool:
  match ps:
    case Nil{}:
      False{}
    case Con{p, rest}:
      Nat.is_eq(p, n) || Hot.has(n, rest)

def Hot.first(k: Nat, ps: Hot()) -> Hot():
  match k ps:
    case 0n ps:
      Nil{}
    case 1n+k Nil{}:
      Nil{}
    case 1n+k Con{p, rest}:
      Con{p, Hot.first(k, rest)}

def R.far.pay(
  +left: Nat, cells: Nat, hot: Hot(), paid: Nat, mark: Nat, +cost: Nat
) -> Ran<Unit>:
  R.pay.if(cost, left, cells, hot, paid, mark, Nat.is_lt(left, cost))

# The read of a cell that is not fresh, of the page `page`: if the page
# is hot it counts MISS_WORK(); else the page enters, in the place of the
# one that entered HOT() pages before it, and the read counts COLD_WORK()
# more.
def R.far.old(
  left: Nat,
  cells: Nat,
  +hot: Hot(),
  paid: Nat,
  mark: Nat,
  page: Nat,
  warm: Bool
) -> Ran<Unit>:
  match warm:
    case True{}:
      R.far.pay(left, cells, hot, paid, mark, MISS_WORK())
    case False{}:
      hot = Hot.first(HOT(), Con{page, hot})
      R.far.pay(left, cells, hot, paid, mark, Nat.add(MISS_WORK(), COLD_WORK()))

# The read of the cell numbered `at`: free if the cell is fresh.
def R.far.new(
  left: Nat, cells: Nat, +hot: Hot(), paid: Nat, mark: Nat, at: Nat, fresh: Bool
) -> Ran<Unit>:
  match fresh:
    case True{}:
      Has{Unit{}, Heat{left, cells, hot, paid, mark}}
    case False{}:
      +page = Nat.div(at, CELL_PAGE())
      R.far.old(left, cells, hot, paid, mark, page, Hot.has(page, hot))

def R.far.go(+at: Nat, h: Heat) -> Ran<Unit>:
  match h:
    case Heat{left, +cells, hot, paid, mark}:
      fresh = Nat.is_lt(Nat.sub(cells, at), WINDOW())
      R.far.new(left, cells, hot, paid, mark, at, fresh)

# The far rule: the read of the cell c, if a run bore it (a kept cell's
# read counts KEPT_WORK, and no more). It is free while the cell is
# fresh: the cells born less its number are under WINDOW(). An older
# cell is of a page of CELL_PAGE() cells, by its number: its read counts
# MISS_WORK() while the page is hot, one of the last HOT() that entered.
# Any other read is cold: the page enters, and the read counts
# COLD_WORK() more. A free read moves nothing.
def R.far(c: Cell) -> R(Unit):
  match c:
    case CBorn{+at}:
      +h => R.far.go(at, h)
    case _:
      R.pure(Unit, Unit{})

def R.deep.go(+ends: Nat, h: Heat) -> Ran<Unit>:
  match h:
    case Heat{+left, cells, hot, paid, +mark}:
      +base = Nat.mul(STACK_PAGE(), mark)
      over = Nat.sub(ends, STACK_HELD())
      over = Nat.add(over, Nat.sub(STACK_PAGE(), 1n))
      +up = Nat.div(over, STACK_PAGE())
      +rise = Nat.is_lt(Nat.add(base, STACK_HELD()), ends)
      fall = Nat.is_lt(ends, base)
      down = Bool.pick(Nat, fall, Nat.div(ends, STACK_PAGE()), mark)
      +to = Bool.pick(Nat, rise, up, down)
      more = Nat.mul(STACK_WORK(), Nat.sub(to, mark))
      +cost = Bool.pick(Nat, rise, more, 0n)
      R.pay.if(cost, left, cells, hot, paid, to, Nat.is_lt(left, cost))

# The stack's test before a call that is not its body's last (SPEC.md,
# "Work"; price_rows.c: c_deep): the frames under it and its own slots
# end `ends` bytes over where the mark first is. Over STACK_HELD() bytes
# past the mark, the run counts STACK_WORK() and the mark rises a page,
# until they are not; under the mark, the mark falls a page, until they
# are not.
def R.deep(+ends: Nat) -> R(Unit):
  +h => R.deep.go(ends, h)

def R.mark.go(h: Heat) -> Ran<Unit>:
  match h:
    case Heat{left, cells, hot, paid, mark}:
      Has{Unit{}, Heat{left, cells, hot, paid, 0n}}

def R.mark() -> R(Unit):
  +h => R.mark.go(h)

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

def Name.parse() -> P(U32):
  do P<U32>:
    P.skip()
    at : U32 <- P.line()
    +w : String <- P.run(0n)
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
        +d : Def <- P.def(n)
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
    +at : U32 <- P.line()
    +d : String <- P.run(1n)
    P.must(Bool.not(String.is_empty(d)), at, "expected a number of the Book")
    h : Home <- P.home()
    x : U32 <- P.name_id(SCon{'@', d})
    n : Maybe<&2, word.U64> = String.numb(d, 10, word.U64.zero())
    Book.parse.name(x, Book.parse.numb(n, Home.book_base(h)), at)

def Typ.parse.two(and: Bool, +a: U32, rest: P(U32)) -> P(U32):
  do P<U32>:
    +b : U32 <- rest
    P.type_new(Bool.pick(Typ, and, TAnd{a, b}, TSum{a, b}))

# A fixed point is its body's own node, which the body reaches by its
# name: types are graphs, and unrolling one is free.
def Typ.parse.fix(+at: U32, body: P(U32)) -> P(U32):
  do P<U32>:
    +x : U32 <- Name.parse()
    +t : U32 <- P.type_new(TNil{})
    old : U32 <- P.alias(x)
    P.need(".", ".")
    P.set_alias(x, t)
    b : U32 <- body
    +typ : Typ <- P.type(b)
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
    +x : U32 <- word.Bool.if(P(U32), book, _ => Book.parse(), _ => Name.parse())
    +a : U32 <- P.alias(x)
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
        +a : U32 <- Typ.parse(p, 1n)
        sum : Bool <- P.take("|")
        rest : P(U32) = P.lazy(U32, _ => Typ.parse(p, 0n))
        two : P(U32) = Typ.parse.two(False{}, a, rest)
        Bool.pick(P(U32), sum, two, P.pure(U32, a))
    case 1n+p 1n:
      do P<U32>:
        +a : U32 <- Typ.parse(p, 2n)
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
    +at : U32 <- P.line()
    +hex : Bool <- P.find("0x", True{})
    +d : String <- P.run(Bool.pick(Nat, hex, 2n, 1n))
    P.must(Bool.not(String.is_empty(d)), at, "expected a hex digit")
    base : U32 = Bool.pick(U32, hex, 16, 10)
    Term.parse.num.at(at, String.numb(d, base, word.U64.zero()))

def Term.parse.opr(a: P(Term), b: P(Term)) -> P(Term):
  do P<Term>:
    at : U32 <- P.line()
    P.drop(1n)
    l : Term <- a
    +k : Nat <- P.which(Oper.words())
    here : U32 <- P.line()
    P.must(Nat.is_lt(k, 13n), here, "expected an operation")
    r : Term <- b
    P.need("]", "]")
    return Opr{at, Oper.at(k), l, r}

# A constant, whose tree is whole: one defined above, or of the Book.
def Term.parse.con(+at: U32, +x: U32) -> P(Term):
  do P<Term>:
    +f : Fun <- P.fun(x)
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
    +x : U32 <- Bool.pick(P(U32), book, Book.parse(), Name.parse())
    +v : U32 <- P.var(x)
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
        +a : Term <- P.lazy(Term, _ => Term.parse(p, False{}))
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
    +l : Term <- Tree.parse.arm("-:", a)
    +r : Term <- Tree.parse.arm("+:", b)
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

def Tree.parse.lam(+at: U32, tree: P(Term)) -> P(Term):
  do P<Term>:
    b : U32 <- Tree.parse.mark()
    +x : U32 <- Name.parse()
    v : U32 <- P.var(x)
    text : String <- P.text(x)
    P.must(U32.is_zero(v), at, String.append(text, " is bound twice"))
    P.need(".", ".")
    +n : U32 <- P.vars_len()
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

def File.parse.alias(at: U32, +x: U32, gas: Nat) -> P(Unit):
  do P<Unit>:
    old : U32 <- P.alias(x)
    +text : String <- P.text(x)
    P.must(U32.is_zero(old), at, String.append(text, " is defined twice"))
    +t : U32 <- Typ.parse(gas, 0n)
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
    +text : String <- P.text(x)
    why : String = String.append(text, " is defined twice")
    P.must(U32.is_zero(Fun.ret(f)), at, why)
    +a : U32 <- Typ.parse(gas, 0n)
    +to : Bool <- P.take(Sym.to())
    +r : U32 <- Bool.pick(P(U32), to, Typ.parse(gas, 0n), P.pure(U32, a))
    +arg : U32 = Bool.pick(U32, to, a, 0)
    P.set_fun(x, Fun{text, arg, r, Non{}, MAny{}, None{}, 0})
    P.need("=", "=")
    t : Term <- Tree.parse(gas)
    +t : Term <- Tree.uses(t)
    +f : Fun = Fun{text, arg, r, t, Term.shape(t), None{}, 0}
    P.set_fun(x, f)
    P.need(";", ";")
    h : Home <- P.home()
    kept : P(Unit) = P.def_new(Def{text, 0, arg, r, f})
    Bool.pick(P(Unit), Home.loose(h), P.unit(), kept)

def File.parse.one(last: U32, +gas: Nat) -> P(U32):
  do P<U32>:
    +at : U32 <- P.line()
    +x : U32 <- Name.parse()
    eq : Bool <- P.take("=")
    alias : P(U32) = P.then(File.parse.alias(at, x, gas), last)
    fun : P(U32) = P.then(File.parse.def(at, x, gas), x)
    Bool.pick(P(U32), eq, alias, fun)

def File.parse(+gas: Nat, +last: U32) -> P(U32):
  match gas:
    case 0n:
      P.deep(U32)
    case 1n+p:
      do P<U32>:
        P.skip()
        c : U32 <- P.code()
        more : P(U32) = do P<U32>:
          x : U32 <- File.parse.one(last, p)
          File.parse(p, x)
        Bool.pick(P(U32), U32.is_zero(c), P.pure(U32, last), more)

# Equality
# ========

def Typ.root.set(+t: U32, root: P(U32)) -> P(U32):
  do P<U32>:
    +r : U32 <- root
    P.set_same(t, r)
    return r

def Typ.root(+gas: Nat, +t: U32) -> P(U32):
  match gas:
    case 0n:
      P.pure(U32, t)
    case 1n+p:
      do P<U32>:
        +r : U32 <- P.same(t)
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
        +a : U32 <- Typ.root(room, a)
        +b : U32 <- Typ.root(room, b)
        +s : Typ <- P.type(a)
        +t : Typ <- P.type(b)
        oa : Bool <- P.own(a)
        ob : Bool <- P.own(b)
        k : Nat = Typ.equal.kind(U32.is_eq(a, b), s, t, oa && ob)
        l : P(Bool) = P.lazy(Bool, _ => Typ.equal(p, room, Typ.a(s), Typ.a(t)))
        r : P(Bool) = P.lazy(Bool, _ => Typ.equal(p, room, Typ.b(s), Typ.b(t)))
        Typ.equal.at(k, P.set_same(a, b), l, r)

def P.equal(a: U32, b: U32) -> P(Bool):
  do P<Bool>:
    +n : Nat <- P.room()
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
        +v : Bind <- P.use(x)
        same : Bool <- P.equal(Bind.typ(v), typ)
        text : String <- P.text(Bind.name(v))
        P.must(same, at, String.append(text, " has another type"))
    case One{at}:
      do P<Unit>:
        form : Typ <- P.type(typ)
        P.must(Typ.is_top(form), at, "$ where the type is not ⊤")
    case Inj{at, x, a}:
      do P<Unit>:
        +form : Typ <- P.type(typ)
        sign : String = Bool.pick(String, x, "+", "-")
        why : String = String.append(sign, " where the type is not a sum")
        P.must(Typ.is_sum(form), at, why)
        Term.check(a, Bool.pick(U32, x, Typ.b(form), Typ.a(form)))
    case Tup{at, a, b}:
      do P<Unit>:
        +form : Typ <- P.type(typ)
        P.must(Typ.is_and(form), at, "a pair where the type is not a pair")
        Term.check(a, Typ.a(form))
        Term.check(b, Typ.b(form))
    case Cal{at, x, a, b}:
      do P<Unit>:
        +f : Fun <- P.fun(x)
        +text : String <- P.text(x)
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
        +form : Typ <- P.type(typ)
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
        +b : Bind <- P.scope(v)
        +n : U32 <- P.body(0)
        text : String <- P.text(Bind.name(b))
        uses : String = String.append(U32.show(Bind.uses(b, n)), " times")
        why : String = String.append(text, String.append(" is used ", uses))
        P.must(Bind.fits(b, n), at, why)
        Tree.check.law(p, at, (v + 1 : U32))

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
        +form : Typ <- P.type(List.top(U32, todo, 0))
        P.must(Typ.is_and(form), at, "λ! where the type is not a pair")
        rest : List<&2, U32> = Con{Typ.b(form), List.tail(&2, U32, todo)}
        Tree.check(f, a, Con{Typ.a(form), rest}, n)
    case Mat{at, a, b}:
      do P<Unit>:
        Tree.check.some(todo, at)
        +form : Typ <- P.type(List.top(U32, todo, 0))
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

def File.check.fun(+x: U32) -> P(Unit):
  do P<Unit>:
    +f : Fun <- P.fun(x)
    +arg : U32 = Fun.arg(f)
    none : Bool = U32.is_zero(arg)
    todo : List<&2, U32> = Bool.pick(List<&2, U32>, none, Nil{}, [arg])
    tree : P(Unit) = Tree.check(x, Fun.tree(f), todo, 0)
    Bool.pick(P(Unit), Fun.is_own(f), tree, P.unit())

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
#   1  a λ that takes a value: λx., λ-x., λ+x., λ$
#   2  a λ!; 5 a λ{}, and the λ of the arm it goes to counts its own
#   1  an operation on numbers; 2 a `*` or a `*^`; 6 a `/` or a `%`
#   1  each pair and each number written
#   2  each sign written; 1 if it is put on a number
#   31  the signs put at once (a row's outermost 16, then the next 16,
#      ..) that do not fit the value's 20; and 1 each box of 20 signs
#      that is a cell
#   33  a λ{} that takes a sign off 20 that are in a cell, if its arm
#      takes them (31, and a λ!'s 2)
#   8  a call that is not its body's last
#   1  a constant's mention that is its body's last
#   0  a call that is its body's last, a `$`, an erasure, a variable
#   KEPT_WORK  each read of a kept cell: the pair that a λ! opens, the
#      number that a λ{} takes from under its sign, the box of the 20
#      signs that a λ{} goes on to (a copy or an erasure reads nothing,
#      and so a λ{} whose arm taken starts with λ-x. reads no cell, nor
#      does one whose arm is left out); a kept pair of a function's
#      shape, not handed, is read when the function is entered, whatever
#      the arm taken does with it
#
# Each of those reads, of a cell that the transaction's runs bore, is
# priced by the far rule (R.far): nothing while the cell is fresh, else
# MISS_WORK, and COLD_WORK more if its page is cold.
#
# A run that would count past the work it was given ends, "out of work";
# one whose value reaches an arm that its λ{} leaves out ends too, and
# says which. A term counts before its parts run: a pair, a sign, an
# operation and a call that is not last, each before what it is made
# of, or called on. The parts run in the order they are written, each
# whole before the next.
#
# A run numbers its cells by their birth, from the count of those born
# since its transaction's start, by its runs or by hand (vm's Val.pair: the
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

def Term.run.halt(name: String, x: Bool) -> String:
  side = Bool.pick(String, x, "+", "-")
  String.append(name, String.append(" has no arm for ", side))

def Term.run.tup(m: Mask, v: Val, w: Val) -> R(Val):
  match m:
    case MAny{}:
      do R<Val>:
        n : Nat <- R.born()
        return VTup{CBorn{n}, v, w}
    case MTup{a, b}:
      R.pure(Val, VTup{CBare{}, v, w})

def Term.signs(t: Term) -> Nat:
  match t:
    case Inj{at, x, a}:
      1n+Term.signs(a)
    case _:
      0n

def Term.core(t: Term) -> Term:
  match t:
    case Inj{at, x, a}:
      Term.core(a)
    case t:
      t

def Term.sides(t: Term, rest: List<&2, Bool>) -> List<&2, Bool>:
  match t:
    case Inj{at, x, a}:
      Term.sides(a, Con{x, rest})
    case _:
      rest

# How many signs are put at once with the j-th sign of a row, from its
# innermost: a row's signs are put 16 at a time from the outermost, so
# its innermost c0 go first; 0 if the j-th starts no such group.
def Term.row.group(+j: Nat, +c0: Nat) -> Nat:
  rest = Nat.sub(Nat.sub(j, c0), 1n)
  later = Nat.is_lt(c0, j) && Nat.is_eq(Nat.mod(rest, 16n), 0n)
  Bool.pick(Nat, Nat.is_eq(j, 1n), c0, Bool.pick(Nat, later, 16n, 0n))

# v under the sign x, which counted 1 before its row ran, and counts 1
# more unless v is a number. The sign's cell is born, if it has one: a
# box counts 1, as a pair does. `c` signs are put at once with this one
# (0: it starts no group): if they do not fit v's word, the C's helper
# counts.
def Term.run.sign(+x: Bool, +v: Val, c: Nat) -> R(Val):
  +box = Val.boxed(v)
  born = do R<Val>:
    n : Nat <- R.born()
    return VInj{CBorn{n}, x, v}
  sign = Bool.pick(R(Val), box, born, R.pure(Val, VInj{CBare{}, x, v}))
  full = Nat.is_lt(20n, Nat.add(Val.word(v), c))
  help = Bool.pick(Nat, full, HELP_WORK(), 0n)
  more = Bool.pick(Nat, Val.is_num(v), 0n, Bool.pick(Nat, box, 2n, 1n))
  do R<Val>:
    R.pay(Nat.add(help, more))
    sign

def Term.run.row(sides: List<&2, Bool>, +j: Nat, +c0: Nat, v: Val) ->
  R(Val):
  match sides:
    case Nil{}:
      R.pure(Val, v)
    case Con{x, rest}:
      do R<Val>:
        w : Val <- Term.run.sign(x, v, Term.row.group(j, c0))
        Term.run.row(rest, 1n+j, c0, w)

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
# first. `m` says which of t's written pairs the call at hand hands; l is
# t's lay, and `deep` the bytes of the frames under the function that
# runs: a call that is not last starts its own at the slots counted
# before it, 8 bytes a slot, after the stack's test (R.deep); an entry,
# an arm and a return that are far count FAR_WORK().
def Term.run(
  +gas: Nat, +t: Term, +l: Lay, +f: Frame, +deep: Nat, +last: Bool, +m: Mask
) -> R(Val):
  match gas t:
    case 0n _:
      R.fail(Val, "out of work")
    case 1n+p Non{}:
      R.pure(Val, VOne{})
    case 1n+p Var{at, x, b}:
      R.pure(Val, Frame.var(f, x))
    case 1n+p One{at}:
      R.pure(Val, VOne{})
    case 1n+p Inj{at, x, a}:
      +k = {1n+Term.signs(a) : Nat}
      c0 = Nat.sub(k, Nat.mul(16n, Nat.div(Nat.sub(k, 1n), 16n)))
      sides = Term.sides(a, {[x] : List<&2, Bool>})
      do R<Val>:
        R.pay(k)
        v : Val <- Term.run(p, Term.core(a), l, f, deep, False{}, MAny{})
        Term.run.row(sides, 1n, c0, v)
    case 1n+p Tup{at, a, b}:
      do R<Val>:
        R.pay(1n)
        v : Val <- Term.run(gas, a, Lay.a(l), f, deep, False{}, Mask.a(m))
        w : Val <- Term.run(gas, b, Lay.b(l), f, deep, False{}, Mask.b(m))
        Term.run.tup(m, v, w)
    case 1n+p Cal{at, x, a, b}:
      +g = Frame.fun(f, x)
      +c = Frame.coded(f, g, x)
      +n = Coded.lain(c)
      +hands = Fun.hands(g, a)
      back = Bool.pick(Nat, Lay.far(l), FAR_WORK(), 0n)
      lone = Bool.pick(Nat, Term.is_non(a), 1n, 0n)
      self = Bool.pick(Nat, last, lone, Nat.add(8n, back))
      slots = Nat.add(Lay.up(l), Nat.add(4n, Nat.mul(3n, Mask.pairs(hands))))
      ends = Nat.add(deep, Nat.mul(8n, slots))
      +under = Bool.pick(Nat, last, deep, Nat.add(deep, Nat.mul(8n, Lay.up(l))))
      do R<Val>:
        R.pay(Nat.add(self, Bool.pick(Nat, Lain.far(n), FAR_WORK(), 0n)))
        +v : Val <- Term.run(gas, a, Lay.a(l), f, deep, False{}, hands)
        +e : Born = Val.enter(v, Fun.shape(g))
        R.pay(Nat.mul(KEPT_WORK(), Born.cells(e)))
        R.enter(v, Fun.shape(g))
        Bool.pick(R(Unit), last, R.pure(Unit, Unit{}), R.deep(ends))
        +lays : word.Tab<Lain> = Coded.lays(c)
        todo : Val = Val.pair(Born.val(e), VOne{})
        con : R(Val) = R.lazy(Val, _ => Term.run(
          gas,
          b,
          Lain.lay(n),
          Frame.call(f, g, lays, VOne{}),
          under,
          True{},
          MAny{}
        ))
        fun : R(Val) = R.lazy(Val, _ => Term.run(
          p,
          Fun.tree(g),
          Lain.lay(n),
          Frame.call(f, g, lays, todo),
          under,
          True{},
          MAny{}
        ))
        Bool.pick(R(Val), Term.is_non(a), con, fun)
    case 1n+p Num{at, x}:
      do R<Val>:
        R.pay(1n)
        return VNum{x}
    case 1n+p Opr{at, +x, a, b}:
      do R<Val>:
        R.pay(Oper.work(x))
        v : Val <- Term.run(gas, a, Lay.a(l), f, deep, False{}, MAny{})
        w : Val <- Term.run(gas, b, Lay.b(l), f, deep, False{}, MAny{})
        return Oper.apply(x, Val.numb(v), Val.numb(w))
    case 1n+p Lam{at, x, a, b}:
      do R<Val>:
        R.pay(1n)
        Term.run(gas, a, Lay.a(l), Frame.bind(f), deep, True{}, MAny{})
    case 1n+p Uni{at, a}:
      do R<Val>:
        R.pay(1n)
        Term.run(gas, a, Lay.a(l), Frame.pop(f), deep, True{}, MAny{})
    case 1n+p Get{at, a}:
      do R<Val>:
        R.pay(2n+Val.open_work(Frame.top(f)))
        R.far(Val.cell(Frame.top(f)))
        Term.run(gas, a, Lay.a(l), Frame.open(f), deep, True{}, MAny{})
    case 1n+p Mat{at, a, b}:
      do R<Val>:
        +x : Bool = Val.x(Frame.top(f))
        +none : Bool = Term.is_non(Bool.pick(Term, x, b, a))
        +gone : Bool = none || Term.drops(Bool.pick(Term, x, b, a))
        +read : Nat =
          Nat.add(Val.peel_work(Frame.top(f)), Val.box_work(Frame.top(f)))
        +far : Nat = Bool.pick(Nat, Lay.arm(l, x), FAR_WORK(), 0n)
        R.pay(Nat.add(5n+Bool.pick(Nat, gone, 0n, read), far))
        R.far(Bool.pick(Cell, gone, CBare{}, Val.cell(Frame.top(f))))
        +g : Frame = Frame.peel(f)
        halt : R(Val) = R.fail(Val, Term.run.halt(Frame.name(f), x))
        la : R(Val) =
          R.lazy(Val, _ => Term.run(gas, a, Lay.a(l), g, deep, True{}, MAny{}))
        lb : R(Val) =
          R.lazy(Val, _ => Term.run(gas, b, Lay.b(l), g, deep, True{}, MAny{}))
        Bool.pick(R(Val), none, halt, Bool.pick(R(Val), x, lb, la))

# Library
# =======
#
# What a node asks of NanoBend: a Book that grows file by file,
# a body, a run under a count of work (Fun.call), and, above,
# values made and read by hand, and sized.

# The Book before any file: its types' first room is the body's, for a
# type a byte of the longest file and two; the type of the numbers comes
# after it.
def Book.init() -> Book:
  types = word.Tab.set(Typ, word.Tip{}, Typ.numb(), TU64{})
  Book{types, 65540, word.Tip{}, 0}

def Book.type_num(book: Book) -> U32:
  Typ.numb()

# What the load of the file `src` starts with: nothing of its own. A kept
# file's types are those from the Book's next on; the body's are the
# first room, 2^16 + 2 from 1.
def Load.open(+book: Book, src: String, +body: Bool) -> Load:
  +from = Bool.pick(U32, body, 1, Book.types_len(book))
  own = Bool.pick(U32, body, 65538, 4294967295)
  home = {Home{from, own, Book.size(book), body} : Home}
  book = Book.set_types_len(book, from)
  Load{Rest{src, 1}, book, Page.none(), Vars{word.Tip{}, 0, 0, Nil{}}, home}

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

def Load.close(+given: Book, +s: Load) -> Result<&2, &2, String, Book>:
  +book = Load.book(s)
  kt = U32.to_nat((Book.types_len(book) - Book.types_len(given) : U32))
  kd = U32.to_nat((Book.size(book) - Book.size(given) : U32))
  Book.close(kt, kd, book, given, given, Page.funs(Load.page(s)))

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

def Body.last(last: U32, +f: Fun, funs: word.Tab<Fun>) -> Maybe<&2, Def>:
  d = Def.close(Def{Fun.name(f), 0, Fun.arg(f), Fun.ret(f), f}, funs)
  Bool.pick(Maybe<&2, Def>, U32.is_zero(last), None{}, Some{d})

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
      Done{Run{v, Heat.end(h)}}

# Runs the function f (a Book's entry's code, or a body's last
# definition's) on arg, which it takes, from what its transaction has
# at hand (heat: Heat.start, or what its run before left), while the
# work left lasts: Done, with its value and what it
# leaves at hand; or Fail, if it fails: out of work, or no arm (why
# says). It first pays the pages that a hand's cells reached since the
# transaction's last run (Heat.owed), and its end marks its own paid. n
# is f's lay, `lays` its file's, and `code` what the Tx has of the Book's
# code that it reached; the stack's mark starts where a run's is first. The argument's cells have their numbers: a run's cell keeps
# its own, and who makes a value by hand numbers its cells (vm's Val.pair).
def Fun.call(
  +f: Fun,
  +n: Lain,
  lays: word.Tab<Lain>,
  code: word.Tab<Coded>,
  +arg: Val,
  +heat: Heat
) -> Result<&2, &2, String, Run>:
  +e = Val.enter(arg, Fun.shape(f))
  todo = Val.pair(Born.val(e), VOne{})
  funs = Fun.home(f, word.Tip{})
  home = {Frame{Fun.name(f), funs, lays, code, word.Tip{}, 0, todo} : Frame}
  gas = {1n+Heat.left(heat) : Nat}
  run = do R<Val>:
    R.pay(Heat.owed(heat))
    R.pay(Nat.mul(KEPT_WORK(), Born.cells(e)))
    R.enter(arg, Fun.shape(f))
    R.mark()
    R.pay(Bool.pick(Nat, Lain.far(n), FAR_WORK(), 0n))
    Term.run(gas, Fun.tree(f), Lain.lay(n), home, 0n, True{}, MAny{})
  Fun.call.end(run(heat))
