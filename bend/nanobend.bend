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

# The cell of a pair or of a sign: none; a kept one, the `at`-th cell of the
# state's file (SPEC 5, Storage); or one born in a run, the `at`-th of the
# run's cells. A sign has a cell exactly where it is over a number or over a
# full word (Val.boxed): so no reader walks a row to know.
type Cell is Data:
  CBare{}
  CKept{at: Nat}
  CBorn{at: Nat}

# A value: $, a number, a pair, or a value under a sign ("-": False). A pair and
# a sign are old (kept) or new, as the C's cells are KEPT or not: what a run or
# a hand makes is new; an old one taken apart gives old parts.
type Val is Data:
  VOne{}
  VNum{numb: word.U64}
  VTup{cell: Cell, a: Val, b: Val}
  VInj{cell: Cell, x: Bool, a: Val}

# A term, which starts at line `at` of the file. An expression: x is a Var's
# variable, an Inj's side, a Cal's function, a Num's number, an Opr's operation;
# a Var's b says that its body uses the variable again after it; a Cal of a
# constant has no argument (a is Non) and holds the constant's tree, b. Or a λ
# over the tree a: Lam (x its name, b how often a body uses it: once, never
# (λ-x.) or any number of times, 2 (λ+x.)), Uni, Get, or Mat, over its "-:" arm
# a and its "+:" arm b. Non is no term: an arm left out.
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

# A function or a constant (arg = 0), under its name's id: its name, its two
# types, its tree and its shape (Term.shape). One of another file has that
# file's functions too, which its tree's calls name, and the number of its entry
# and one (`entry`; 0: a function of this file).
type Fun is Data:
  Fun{
    name: String,
    arg: U32,
    ret: U32,
    tree: Term,
    form: Form,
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

# What a run has at hand, and its transaction's next run after it (the C's
# FUEL, its runs' cells, and the pages that keep.c's page_read saw): the work
# left; the cells born since the transaction's start, by its runs or by hand,
# which number them; how many of them are held now (Cells, below), and the
# most held at once, the peak; the cells held more than once, and by how many
# more; the work that the path at hand counted and has not paid yet (the C's
# path's count, which a call and a return pay); the stack's weight at its
# deepest in this run; the kept pages read.
type Heat is Data:
  Heat{
    left: Nat,
    cells: Nat,
    held: Nat,
    peak: Nat,
    many: Holds,
    owe: Nat,
    most: Nat,
    seen: Seen
  }

# The cells held more than once: under a cell's number, how many holders it has
# past the first. A trie of the number, CELL_BITS() bits, its lowest first.
type Holds is Data:
  HNone{}
  HHas{n: Nat}
  HNode{zero: Holds, one: Holds}

# What an erasure leaves: the cells it let go, the cells held, and those
# held more than once.
type Gone is Data:
  Gone{n: Nat, held: Nat, many: Holds}

# The signs of the row that a term starts with, at most 16, the innermost
# first, and the term under them.
type Row is Data:
  Row{signs: List<&2, Bool>, core: Term}

# The pages of the state's file that a transaction read a cell of (SPEC 6): a
# trie of the page's number, PAGE_BITS() bits, its lowest first; and how many. As the C's
# table (keep.c, page_read), it forgets them all when it holds SEEN_MOST().
type Pages is Data:
  PNone{}
  PHas{}
  PNode{zero: Pages, one: Pages}

type Seen is Data:
  Seen{pages: Pages, many: Nat}

# A read's work, and the pages seen after it.
type Toll is Data:
  Toll{work: Nat, seen: Seen}

# A kept value, and the number of the state's file's next cell after it.
type Wrote is Data:
  Wrote{val: Val, end: Nat}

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

# A variable's value, and how often a body may use it (its λ's b).
type Slot is Data:
  Slot{val: Val, mark: U32}

# What a call has at hand: its function's name, its file's functions, its
# weight (the terms of its tree: what it weighs on the stack while a call of
# it waits), its variables and their count, and the values still to take: a
# pair of the next one and of the rest ($: none is left).
type Frame is Data:
  Frame{
    name: String,
    funs: word.Tab<Fun>,
    weight: Nat,
    vars: word.Tab<Slot>,
    size: U32,
    todo: Val
  }

# A function's head (Term.head) and its weight (Term.size).
type Form is Data:
  Form{head: Nat, size: Nat}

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

# Whether n is at most m less i: i counts up to m. A count in words: a Nat
# written 65535n is that many steps deep for the checker.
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

# What a read of a kept cell costs (SPEC 6): FIRST_WORK() if it is its Tx's
# first of a cell of that page of the state's file (a disk's read), else
# KEPT_WORK(). A page is KEEP_PAGE() cells; the C forgets the pages read when
# it holds SEEN_MOST() of them.
def KEPT_WORK() -> Nat:
  260n

def FIRST_WORK() -> Nat:
  262144n

def KEEP_PAGE() -> Nat:
  256n

def SEEN_MOST() -> Nat:
  2048n

def PAGE_BITS() -> Nat:
  32n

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

# Val
# ---

# What a hand makes has no cell's number: the node's hand numbers its cells
# (vm's Val.pair), as the C's hand does.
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

# v, kept from the state's file's cell `end` on (SPEC 5, Storage): each new
# pair and each new sign's cell is written there, a cell then its first
# part's then its second's, and has its number. A bare sign stays bare (it
# is in its value's word); the walk stops at a kept cell, whose parts are.
def Val.kept.tup2(at: Nat, a: Val, w: Wrote) -> Wrote:
  match w:
    case Wrote{b, end}:
      Wrote{VTup{CKept{at}, a, b}, end}

def Val.kept.tup(at: Nat, w: Wrote, kb: Nat -> Wrote) -> Wrote:
  match w:
    case Wrote{a, end}:
      Val.kept.tup2(at, a, kb(end))

def Val.kept.inj(c: Cell, x: Bool, w: Wrote) -> Wrote:
  match w:
    case Wrote{a, end}:
      Wrote{VInj{c, x, a}, end}

def Val.kept(v: Val, end: Nat) -> Wrote:
  match v:
    case VOne{}:
      Wrote{VOne{}, end}
    case VNum{n}:
      Wrote{VNum{n}, end}
    case VTup{CKept{at}, a, b}:
      Wrote{VTup{CKept{at}, a, b}, end}
    case VTup{c, a, b}:
      +at = end
      Val.kept.tup(at, Val.kept(a, 1n+at), e => Val.kept(b, e))
    case VInj{CKept{at}, x, a}:
      Wrote{VInj{CKept{at}, x, a}, end}
    case VInj{CBare{}, x, a}:
      Val.kept.inj(CBare{}, x, Val.kept(a, end))
    case VInj{c, x, a}:
      +at = end
      Val.kept.inj(CKept{at}, x, Val.kept(a, 1n+at))

def Val.is_num(v: Val) -> Bool:
  match v:
    case VNum{n}:
      True{}
    case _:
      False{}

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
  Fun{"", 0, 0, Non{}, Form{0n, 0n}, None{}, 0}

# The head of f (Term.head): the pairs that a call hands it.
def Fun.head(f: Fun) -> Nat:
  match f:
    case Fun{name, arg, ret, tree, Form{head, size}, book, entry}:
      head

# The weight of f on the stack while a call of it waits: its tree's terms.
def Fun.size(f: Fun) -> Nat:
  match f:
    case Fun{name, arg, ret, tree, Form{head, size}, book, entry}:
      size

def Oper.is_div(o: Oper) -> Bool:
  match o:
    case ODiv{}:
      True{}
    case OMod{}:
      True{}
    case _:
      False{}

# The most signs of a row (the C's term_into).
def ROW_MOST() -> Nat:
  16n

# The terms of the tree t: a function's weight (the C's Fun size). A constant's
# mention holds the constant's tree, which is not of t.
def Term.size(t: Term) -> Nat:
  match t:
    case Non{}:
      0n
    case Inj{at, x, a}:
      1n+Term.size(a)
    case Tup{at, a, b}:
      1n+Nat.add(Term.size(a), Term.size(b))
    case Cal{at, x, a, b}:
      1n+Term.size(a)
    case Opr{at, x, a, b}:
      1n+Nat.add(Term.size(a), Term.size(b))
    case Lam{at, x, a, b}:
      1n+Term.size(a)
    case Uni{at, a}:
      1n+Term.size(a)
    case Get{at, a}:
      1n+Term.size(a)
    case Mat{at, a, b}:
      1n+Nat.add(Term.size(a), Term.size(b))
    case _:
      1n

# What a λ that takes a whole value leads to: its tree (none for another).
def Term.whole(t: Term) -> Term:
  match t:
    case Lam{at, x, a, b}:
      a
    case Uni{at, a}:
      a
    case _:
      Non{}

def Term.head.go(gas: Nat, t: Term) -> Nat:
  match gas t:
    case 1n+g Get{at, a}:
      1n+Term.head.go(g, Term.whole(a))
    case _ _:
      0n

# The head of a function whose tree is t: how many pairs its first λs take
# apart along its argument's spine: a λ!, then, while a λ that takes a whole
# value takes the first part, the λ! of the second; at most 15.
def Term.head(t: Term) -> Nat:
  Term.head.go(15n, t)

def Term.form(+t: Term) -> Form:
  Form{Term.head(t), Term.size(t)}

# How many pairs the argument a writes on its spine, up to n.
def Term.spine(n: Nat, a: Term) -> Nat:
  match n a:
    case 1n+p Tup{at, x, y}:
      1n+Term.spine(p, y)
    case _ _:
      0n

# How many pairs a call whose function's head is n hands: n if its argument
# writes them all on its spine, else none.
def Term.hands(+n: Nat, a: Term) -> Nat:
  Bool.pick(Nat, Nat.is_eq(Term.spine(n, a), n), n, 0n)

# Whether the expression t names the variable i.
def Term.has(t: Term, +i: U32) -> Bool:
  match t:
    case Var{at, x, b}:
      U32.is_eq(x, i)
    case Inj{at, x, a}:
      Term.has(a, i)
    case Tup{at, a, b}:
      Term.has(a, i) || Term.has(b, i)
    case Cal{at, x, a, b}:
      Term.has(a, i)
    case Opr{at, x, a, b}:
      Term.has(a, i) || Term.has(b, i)
    case _:
      False{}

def Term.row.go(k: Nat, t: Term, signs: List<&2, Bool>) -> Row:
  match k t:
    case 1n+p Inj{at, x, a}:
      Term.row.go(p, a, Con{x, signs})
    case _ t:
      Row{signs, t}

# The row that the expression t starts with: its outermost 16 signs at most,
# and what is under them.
def Term.row(t: Term) -> Row:
  Term.row.go(ROW_MOST(), t, Nil{})

# A pair's parts (Non: t is no pair).
def Term.a(t: Term) -> Term:
  match t:
    case Tup{at, a, b}:
      a
    case _:
      Non{}

def Term.b(t: Term) -> Term:
  match t:
    case Tup{at, a, b}:
      b
    case _:
      Non{}

def Row.signs(r: Row) -> List<&2, Bool>:
  match r:
    case Row{signs, core}:
      signs

def Row.core(r: Row) -> Term:
  match r:
    case Row{signs, core}:
      core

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

# Frame
# -----

# What a table gave under a name's id: a checked program finds one, so the
# one that is none is built only here.
def Fun.found(g: Maybe<&2, Fun>) -> Fun:
  match g:
    case Some{g}:
      g
    case None{}:
      Fun.none()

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

# Pages
# -----

def Pages.go(-A: Data, in_zero: Unit -> A, in_one: Unit -> A, odd: Bool) -> A:
  match odd:
    case True{}:
      in_one(Unit{})
    case False{}:
      in_zero(Unit{})

# Whether p has the page n, of `bits` bits.
def Pages.has(+bits: Nat, p: Pages, +n: Nat) -> Bool:
  match bits p:
    case 0n PHas{}:
      True{}
    case 1n+b PNode{zero, one}:
      +half = Nat.div(n, 2n)
      Pages.go(
        Bool,
        u => Pages.has(b, zero, half),
        u => Pages.has(b, one, half),
        Nat.is_eq(Nat.mod(n, 2n), 1n)
      )
    case _ _:
      False{}

# p with the page n, of `bits` bits.
def Pages.put(+bits: Nat, p: Pages, +n: Nat) -> Pages:
  match bits p:
    case 0n _:
      PHas{}
    case 1n+b PNode{+zero, +one}:
      +half = Nat.div(n, 2n)
      Pages.go(
        Pages,
        u => PNode{Pages.put(b, zero, half), one},
        u => PNode{zero, Pages.put(b, one, half)},
        Nat.is_eq(Nat.mod(n, 2n), 1n)
      )
    case 1n+b _:
      +half = Nat.div(n, 2n)
      Pages.go(
        Pages,
        u => PNode{Pages.put(b, PNone{}, half), PNone{}},
        u => PNode{PNone{}, Pages.put(b, PNone{}, half)},
        Nat.is_eq(Nat.mod(n, 2n), 1n)
      )

def Seen.none() -> Seen:
  Seen{PNone{}, 0n}

def Seen.read.end(pages: Pages, many: Nat, page: Nat, has: Bool) -> Toll:
  match has:
    case True{}:
      Toll{KEPT_WORK(), Seen{pages, many}}
    case False{}:
      Toll{FIRST_WORK(), Seen{Pages.put(PAGE_BITS(), pages, page), 1n+many}}

def Seen.read.go(+pages: Pages, many: Nat, +page: Nat) -> Toll:
  Seen.read.end(pages, many, page, Pages.has(PAGE_BITS(), pages, page))

# The work of a read of the kept cell `at`, and the pages seen after it.
def Seen.read(s: Seen, at: Nat) -> Toll:
  match s:
    case Seen{pages, +many}:
      +full = Nat.is_eq(many, SEEN_MOST())
      pages = Bool.pick(Pages, full, PNone{}, pages)
      many = Bool.pick(Nat, full, 0n, many)
      Seen.read.go(pages, many, Nat.div(at, KEEP_PAGE()))

def Seen.step(t: Toll, work: Nat, k: Seen -> Nat -> Toll) -> Toll:
  match t:
    case Toll{w, s}:
      k(s)(Nat.add(work, w))

# The work of the reads of the kept cells `ats`, in order, over `work`.
def Seen.reads(ats: List<&2, Nat>, s: Seen, work: Nat) -> Toll:
  match ats:
    case Nil{}:
      Toll{work, s}
    case Con{at, ats}:
      Seen.step(Seen.read(s, at), work, s => w => Seen.reads(ats, s, w))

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
      do P<Term>:
        b : Term <- Term.uses(b)
        a : Term <- Term.uses(a)
        return Opr{at, x, a, b}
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
    P.set_fun(x, Fun{text, arg, r, Non{}, Form{0n, 0n}, None{}, 0})
    P.need("=", "=")
    t : Term <- Tree.parse(gas)
    +t : Term <- Tree.uses(t)
    +f : Fun = Fun{text, arg, r, t, Term.form(t), None{}, 0}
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

# Whether types a and b are equal. Two of the file at hand are, each fixed point
# being its unrolling, unless a path down both meets two different formers: a
# pair met is one type from then on. A type of another file is equal to itself
# only; so are ⊤, ⊥ and U64. Each step that goes on has joined two types of the
# file, of which `room` is more than there are: so neither gas ends first.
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
# Calls are strict: an argument is a value before its function runs. A run
# counts its work as clang/nanobend.c does (SPEC 6, "Work"), each language
# operation by its price (W_*, below), and ends "out of work" past the work it
# was given. The C compiles each function to code whose calls and returns pay
# what their path counted since the path's last pay: here a walk of the tree
# owes each count of its path (R.owe), and a call and a body's end pay it
# (R.settle). What a run pays at once: the read of a run's cell by the rung of
# the peak (Rung.work), a cell built past the peak (W_PEAK), the cells that an
# erasure lets go (1 each), the stack's weight past the run's deepest (1 a
# unit), and a kept cell's read (Seen.read).
#
# Cells. A pair, a number under a sign and a box (a sign over a full word of
# 20: Val.row) are cells. A run's cell is held from its birth until no live
# value reaches it: a λ! that takes its pair apart, a λ{} that takes its number
# or its box's chain out, or an erasure (a λ-x., and a λ+x. that a body uses
# not at all, at the body's start) lets it go, if no other value holds it. A
# λ+x. used n times holds n. The most cells held at once (the peak) say the
# price of a read; a cell born when as many are held as the peak raises it.
#
# The head of a function (Term.head) is how many pairs its first λs take apart
# along its argument's spine: a call whose argument writes that many pairs on
# its spine hands their parts, and those pairs take no cell and no read.
#
# The parts of a term run in the order they are written, each whole before
# the next.

def W_STEP() -> Nat:
  1n

def W_MAT() -> Nat:
  2n

def W_CAL() -> Nat:
  3n

def W_ERA() -> Nat:
  4n

def W_DIV() -> Nat:
  2n

def W_PEAK() -> Nat:
  2n

# The most that the calls that wait may weigh.
def DEEP_MOST() -> Nat:
  67108864n

# The bits of a cell's number in Holds.
def CELL_BITS() -> Nat:
  32n

# The signs a value's word holds (the C's CHAIN).
def CHAIN() -> Nat:
  20n

# The work of a read of a run's cell, by the peak: up to 2^13 cells 0, to 2^16
# 2, to 2^19 5, to 2^22 36, more 53 (the C's RUNGS).
def Rung.work(+peak: Nat) -> Nat:
  r4 = Bool.pick(Nat, Nat.is_lt(4194304n, peak), 53n, 36n)
  r3 = Bool.pick(Nat, Nat.is_lt(524288n, peak), r4, 5n)
  r2 = Bool.pick(Nat, Nat.is_lt(65536n, peak), r3, 2n)
  Bool.pick(Nat, Nat.is_lt(8192n, peak), r2, 0n)

# Holds
# ----

def Holds.go(-A: Data, in_zero: Unit -> A, in_one: Unit -> A, odd: Bool) -> A:
  match odd:
    case True{}:
      in_one(Unit{})
    case False{}:
      in_zero(Unit{})

# How many holders the cell k has past the first, of `bits` bits.
def Holds.get(+bits: Nat, m: Holds, +k: Nat) -> Nat:
  match bits m:
    case 0n HHas{n}:
      n
    case 1n+b HNode{zero, one}:
      +half = Nat.div(k, 2n)
      Holds.go(
        Nat,
        u => Holds.get(b, zero, half),
        u => Holds.get(b, one, half),
        Nat.is_eq(Nat.mod(k, 2n), 1n)
      )
    case _ _:
      0n

# m with n holders past the first for the cell k, of `bits` bits.
def Holds.set(+bits: Nat, m: Holds, +k: Nat, +n: Nat) -> Holds:
  match bits m:
    case 0n _:
      HHas{n}
    case 1n+b HNode{+zero, +one}:
      +half = Nat.div(k, 2n)
      Holds.go(
        Holds,
        u => HNode{Holds.set(b, zero, half, n), one},
        u => HNode{zero, Holds.set(b, one, half, n)},
        Nat.is_eq(Nat.mod(k, 2n), 1n)
      )
    case 1n+b _:
      +half = Nat.div(k, 2n)
      Holds.go(
        Holds,
        u => HNode{Holds.set(b, HNone{}, half, n), HNone{}},
        u => HNode{HNone{}, Holds.set(b, HNone{}, half, n)},
        Nat.is_eq(Nat.mod(k, 2n), 1n)
      )

# Val, by its cells
# -----------------

# v less the signs of its word that have no cell: what holds the word's cell,
# if it has one.
def Val.core(v: Val) -> Val:
  match v:
    case VInj{CBare{}, x, a}:
      Val.core(a)
    case v:
      v

# The number of the run's cell that v's word names, if it names one.
def Val.held.at(c: Val) -> Maybe<&2, Nat>:
  match c:
    case VTup{CBorn{at}, a, b}:
      Some{at}
    case VInj{CBorn{at}, x, a}:
      Some{at}
    case _:
      None{}

def Val.held(v: Val) -> Maybe<&2, Nat>:
  Val.held.at(Val.core(v))

# Whether a value of v's type may have a cell (the C's CELLS): a pair's and a
# sum's may; $ and a number have none.
def Val.cells(v: Val) -> Bool:
  match v:
    case VTup{c, a, b}:
      True{}
    case VInj{c, x, a}:
      True{}
    case _:
      False{}

# The signs in v's word, up to the first that has a cell (with it).
def Val.row.go(k: Nat, v: Val, +n: Nat) -> Nat:
  match k v:
    case 1n+g VInj{CBare{}, x, a}:
      Val.row.go(g, a, 1n+n)
    case 1n+g VInj{c, x, a}:
      1n+n
    case _ _:
      n

def Val.row(v: Val) -> Nat:
  Val.row.go(1n+CHAIN(), v, 0n)

# m, v held once more: its word's cell has one more holder.
def Val.share.at(c: Maybe<&2, Nat>, +m: Holds) -> Holds:
  match c:
    case Some{+at}:
      Holds.set(CELL_BITS(), m, at, 1n+Holds.get(CELL_BITS(), m, at))
    case None{}:
      m

def Val.share(v: Val, m: Holds) -> Holds:
  Val.share.at(Val.held(v), m)

def Vals.share(vs: List<&2, Val>, m: Holds) -> Holds:
  match vs:
    case Nil{}:
      m
    case Con{v, rest}:
      Vals.share(rest, Val.share(v, m))

# The parts that the cell of v's word holds: a pair's two, a sign's one.
def Val.parts(v: Val) -> List<&2, Val>:
  match v:
    case VTup{c, a, b}:
      {[a, b] : List<&2, Val>}
    case VInj{c, x, a}:
      {[a] : List<&2, Val>}
    case _:
      Nil{}

# The erasure of the cell `at`, held more than once (shared) or not: held once
# less; or let go, and then `parts` (the rest of the walk) on what is left.
def Val.erase.at(+at: Nat, g: Gone, parts: Gone -> Gone) -> Gone:
  match g:
    case Gone{+n, +held, +many}:
      +more = Holds.get(CELL_BITS(), many, at)
      word.Bool.if(
        Gone,
        Nat.is_lt(0n, more),
        _ => Gone{n, held, Holds.set(CELL_BITS(), many, at, Nat.sub(more, 1n))},
        _ => parts(Gone{1n+n, Nat.sub(held, 1n), many})
      )

# The erasure of v: a walk of the cells that it holds alone, each let go; a
# cell held more than once is held once less, and the walk stops there.
def Val.erase(v: Val, g: Gone) -> Gone:
  match v:
    case VInj{CBare{}, x, a}:
      Val.erase(a, g)
    case VInj{CBorn{at}, x, a}:
      Val.erase.at(at, g, h => Val.erase(a, h))
    case VTup{CBorn{at}, a, b}:
      Val.erase.at(at, g, h => Val.erase(b, Val.erase(a, h)))
    case _:
      g

# Heat
# ----

def Heat.start(+work: Nat) -> Heat:
  Heat{work, 0n, 0n, 0n, HNone{}, 0n, 0n, Seen.none()}

def Heat.left(h: Heat) -> Nat:
  match h:
    case Heat{left, cells, held, peak, many, owe, most, seen}:
      left

def Heat.cells(h: Heat) -> Nat:
  match h:
    case Heat{left, cells, held, peak, many, owe, most, seen}:
      cells

def Heat.seen(h: Heat) -> Seen:
  match h:
    case Heat{left, cells, held, peak, many, owe, most, seen}:
      seen

def Heat.seen.put(h: Heat, seen: Seen) -> Heat:
  match h:
    case Heat{left, cells, held, peak, many, owe, most, _}:
      Heat{left, cells, held, peak, many, owe, most, seen}

# h with n cells made by hand (vm's Val.pair): they are held, as a run's.
def Heat.hand(h: Heat, +n: Nat) -> Heat:
  match h:
    case Heat{left, cells, held, +peak, many, owe, most, seen}:
      +now = Nat.add(held, n)
      top = Bool.pick(Nat, Nat.is_lt(peak, now), now, peak)
      Heat{left, Nat.add(cells, n), now, top, many, owe, most, seen}

# h with the work left set to `work`.
def Heat.left.put(h: Heat, work: Nat) -> Heat:
  match h:
    case Heat{_, cells, held, peak, many, owe, most, seen}:
      Heat{work, cells, held, peak, many, owe, most, seen}

# What a transaction's runs start with: the work left, the pages it read.
def Heat.new(work: Nat, seen: Seen) -> Heat:
  Heat{work, 0n, 0n, 0n, HNone{}, 0n, 0n, seen}

# A run's start: no path owes, and the stack has not been deep.
def Heat.run(h: Heat) -> Heat:
  match h:
    case Heat{left, cells, held, peak, many, owe, most, seen}:
      Heat{left, cells, held, peak, many, 0n, 0n, seen}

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

# x and h, unless the run ends here, why.
def Ran.unless(-A: Data, end: Bool, why: String, x: A, h: Heat) -> Ran<A>:
  match end:
    case True{}:
      End{why}
    case False{}:
      Has{x, h}

def R.pay.go(+k: Nat, h: Heat) -> Ran<Unit>:
  match h:
    case Heat{+left, cells, held, peak, many, owe, most, seen}:
      next = {Heat{Nat.sub(left, k), cells, held, peak, many, owe, most, seen} : Heat}
      Ran.unless(Unit, Nat.is_lt(left, k), "out of work", Unit{}, next)

# Counts k at once: the run ends if less work is left.
def R.pay(+k: Nat) -> R(Unit):
  +h => R.pay.go(k, h)

def R.owe.go(+k: Nat, h: Heat) -> Ran<Unit>:
  match h:
    case Heat{left, cells, held, peak, many, owe, most, seen}:
      Has{Unit{}, Heat{left, cells, held, peak, many, Nat.add(owe, k), most, seen}}

# The path at hand counts k, paid by its next call or return.
def R.owe(+k: Nat) -> R(Unit):
  +h => R.owe.go(k, h)

def R.settle.go(+k: Nat, h: Heat) -> Ran<Unit>:
  match h:
    case Heat{+left, cells, held, peak, many, owe, most, seen}:
      +all = Nat.add(owe, k)
      next = {Heat{Nat.sub(left, all), cells, held, peak, many, 0n, most, seen} : Heat}
      Ran.unless(Unit, Nat.is_lt(left, all), "out of work", Unit{}, next)

# A call or a return, which counts k: it pays what its path owes, and k.
def R.settle(+k: Nat) -> R(Unit):
  +h => R.settle.go(k, h)

def R.build.go(h: Heat) -> Ran<Nat>:
  match h:
    case Heat{+left, +cells, +held, +peak, many, owe, most, seen}:
      +grows = Nat.is_eq(held, peak)
      +cost = Bool.pick(Nat, grows, W_PEAK(), 0n)
      top = Bool.pick(Nat, grows, 1n+peak, peak)
      next = {Heat{Nat.sub(left, cost), 1n+cells, 1n+held, top, many, owe, most, seen} : Heat}
      Ran.unless(Nat, Nat.is_lt(left, cost), "out of work", cells, next)

# A cell is built: its number. Past the peak, it counts W_PEAK.
def R.build() -> R(Nat):
  +h => R.build.go(h)

def R.take.if(
  shared: Bool, at: Nat, more: Nat, parts: List<&2, Val>, held: Nat, many: Holds
) -> Gone:
  match shared:
    case True{}:
      m = Holds.set(CELL_BITS(), many, at, Nat.sub(more, 1n))
      Gone{0n, held, Vals.share(parts, m)}
    case False{}:
      Gone{0n, Nat.sub(held, 1n), many}

def R.take.end(+left: Nat, cells: Nat, peak: Nat, owe: Nat, most: Nat, seen: Seen, +cost: Nat, g: Gone) ->
  Ran<Unit>:
  match g:
    case Gone{n, held, many}:
      next = {Heat{Nat.sub(left, cost), cells, held, peak, many, owe, most, seen} : Heat}
      Ran.unless(Unit, Nat.is_lt(left, cost), "out of work", Unit{}, next)

def R.take.go(+at: Nat, parts: List<&2, Val>, h: Heat) -> Ran<Unit>:
  match h:
    case Heat{left, cells, held, +peak, +many, owe, most, seen}:
      +more = Holds.get(CELL_BITS(), many, at)
      g = R.take.if(Nat.is_lt(0n, more), at, more, parts, held, many)
      R.take.end(left, cells, peak, owe, most, seen, Rung.work(peak), g)

def R.read.end(left: Nat, cells: Nat, held: Nat, peak: Nat, many: Holds, owe: Nat, most: Nat, l: Toll) ->
  Ran<Unit>:
  match l:
    case Toll{+work, seen}:
      +left = left
      next = {Heat{Nat.sub(left, work), cells, held, peak, many, owe, most, seen} : Heat}
      Ran.unless(Unit, Nat.is_lt(left, work), "out of work", Unit{}, next)

def R.read.go(at: Nat, h: Heat) -> Ran<Unit>:
  match h:
    case Heat{left, cells, held, peak, many, owe, most, seen}:
      R.read.end(left, cells, held, peak, many, owe, most, Seen.read(seen, at))

# The read of the cell c, which holds `parts`: a kept one's by its page
# (Seen.read); a run's by the rung of the peak, and then, if it was held alone,
# it is let go, else it is held once less and its parts once more.
def R.take.cell(c: Cell, parts: List<&2, Val>) -> R(Unit):
  match c:
    case CKept{at}:
      +h => R.read.go(at, h)
    case CBorn{at}:
      +h => R.take.go(at, parts, h)
    case CBare{}:
      R.pure(Unit, Unit{})

# The read of the cell of v's word, which a λ! or a λ{} takes apart: a pair's,
# or a sign's (a number's, a box's).
def R.take(v: Val) -> R(Unit):
  match v:
    case VTup{c, a, b}:
      R.take.cell(c, {[a, b] : List<&2, Val>})
    case VInj{c, x, a}:
      R.take.cell(c, {[a] : List<&2, Val>})
    case _:
      R.pure(Unit, Unit{})

def R.share.go(v: Val, h: Heat) -> Ran<Unit>:
  match h:
    case Heat{left, cells, held, peak, many, owe, most, seen}:
      Has{Unit{}, Heat{left, cells, held, peak, Val.share(v, many), owe, most, seen}}

# v is held once more.
def R.share(v: Val) -> R(Unit):
  +h => R.share.go(v, h)

def R.erase.end(+left: Nat, cells: Nat, peak: Nat, owe: Nat, most: Nat, seen: Seen, g: Gone) ->
  Ran<Unit>:
  match g:
    case Gone{+n, held, many}:
      next = {Heat{Nat.sub(left, n), cells, held, peak, many, owe, most, seen} : Heat}
      Ran.unless(Unit, Nat.is_lt(left, n), "out of work", Unit{}, next)

def R.erase.go(v: Val, h: Heat) -> Ran<Unit>:
  match h:
    case Heat{left, cells, held, peak, many, owe, most, seen}:
      R.erase.end(left, cells, peak, owe, most, seen, Val.erase(v, Gone{0n, held, many}))

# v is erased: W_STEP each cell that it lets go.
def R.erase(v: Val) -> R(Unit):
  +h => R.erase.go(v, h)

def R.deep.end(+d: Nat, +cost: Nat, +left: Nat, +cells: Nat, +held: Nat, +peak: Nat, +many: Holds, +owe: Nat, +seen: Seen) ->
  Ran<Unit>:
  +far = Nat.is_lt(DEEP_MOST(), d)
  next = {Heat{Nat.sub(left, cost), cells, held, peak, many, owe, d, seen} : Heat}
  word.Bool.if(
    Ran<Unit>,
    far,
    _ => End{"out of stack"},
    _ => Ran.unless(Unit, Nat.is_lt(left, cost), "out of work", Unit{}, next)
  )

def R.deep.go(+d: Nat, h: Heat) -> Ran<Unit>:
  match h:
    case Heat{+left, +cells, +held, +peak, +many, +owe, +most, +seen}:
      word.Bool.if(
        Ran<Unit>,
        Nat.is_lt(most, d),
        _ => R.deep.end(d, Nat.sub(d, most), left, cells, held, peak, many, owe, seen),
        _ => Has{Unit{}, Heat{left, cells, held, peak, many, owe, most, seen}}
      )

# A call that is not its body's last: the calls that wait weigh d. Past the
# run's deepest, it counts a unit of the weight past it; past DEEP_MOST() the
# run ends, "out of stack".
def R.deep(+d: Nat) -> R(Unit):
  +h => R.deep.go(d, h)

# Frame
# -----

def Slot.val(s: Slot) -> Val:
  match s:
    case Slot{val, mark}:
      val

def Slot.mark(s: Slot) -> U32:
  match s:
    case Slot{val, mark}:
      mark

def Frame.fun(f: Frame, x: U32) -> Fun:
  match f:
    case Frame{name, funs, weight, vars, size, todo}:
      Fun.found(word.Tab.find(Fun, funs, x))

# The frame of a call of g from f, before its argument: g's name, file and
# weight, no variable. A call's continuation holds it, not the caller's frame.
def Frame.call(f: Frame, +g: Fun) -> Frame:
  match f:
    case Frame{name, funs, weight, vars, size, rest}:
      Frame{Fun.name(g), Fun.home(g, funs), Fun.size(g), word.Tip{}, 0, VOne{}}

# f, its argument v to take.
def Frame.arg(f: Frame, v: Val) -> Frame:
  match f:
    case Frame{name, funs, weight, vars, size, _}:
      Frame{name, funs, weight, vars, size, Val.pair(v, VOne{})}

def Frame.name(f: Frame) -> String:
  match f:
    case Frame{name, funs, weight, vars, size, todo}:
      name

def Frame.weight(f: Frame) -> Nat:
  match f:
    case Frame{name, funs, weight, vars, size, todo}:
      weight

def Frame.size(f: Frame) -> U32:
  match f:
    case Frame{name, funs, weight, vars, size, todo}:
      size

def Frame.slot(f: Frame, x: U32) -> Slot:
  match f:
    case Frame{name, funs, weight, vars, size, todo}:
      word.Tab.get(Slot, Slot{VOne{}, 1}, vars, x)

def Frame.top(f: Frame) -> Val:
  match f:
    case Frame{name, funs, weight, vars, size, todo}:
      Val.a(todo)

# f less the next value: a λ$ took it.
def Frame.pop(f: Frame) -> Frame:
  match f:
    case Frame{name, funs, weight, vars, size, todo}:
      Frame{name, funs, weight, vars, size, Val.b(todo)}

# f, a new variable naming the next value: a λx. of the mark b took it.
def Frame.bind(f: Frame, b: U32) -> Frame:
  match f:
    case Frame{name, funs, weight, vars, +size, +todo}:
      vars = word.Tab.set(Slot, vars, size, Slot{Val.a(todo), b})
      Frame{name, funs, weight, vars, (size + 1 : U32), Val.b(todo)}

# f, the two parts of the next value coming next: a λ! took that pair.
def Frame.open(f: Frame) -> Frame:
  match f:
    case Frame{name, funs, weight, vars, size, +todo}:
      +v = Val.a(todo)
      rest = Val.pair(Val.b(v), Val.b(todo))
      Frame{name, funs, weight, vars, size, Val.pair(Val.a(v), rest)}

# f, what is under the next value's sign coming next: a λ{} took it.
def Frame.peel(f: Frame) -> Frame:
  match f:
    case Frame{name, funs, weight, vars, size, +todo}:
      todo = Val.pair(Val.a(Val.a(todo)), Val.b(todo))
      Frame{name, funs, weight, vars, size, todo}

# Run
# ---

def Term.run.halt(name: String, x: Bool) -> String:
  side = Bool.pick(String, x, "+", "-")
  String.append(name, String.append(" has no arm for ", side))

# v under the signs, the innermost first, k signs in v's word: a sign that
# finds the word full (20) is put over a box, a cell that holds v.
def R.wrap(signs: List<&2, Bool>, +v: Val, +k: Nat) -> R(Val):
  match signs:
    case Nil{}:
      R.pure(Val, v)
    case Con{+s, +rest}:
      Bool.pick(
        R(Val),
        Nat.is_eq(k, CHAIN()),
        R.lazy(Val, _ => R.bind(Nat, Val, R.build(), n => R.wrap(rest, VInj{CBorn{n}, s, v}, 1n))),
        R.lazy(Val, _ => R.wrap(rest, VInj{CBare{}, s, v}, 1n+k))
      )

# v, a value not born with them, under the signs of a row: a number under a
# sign is in a cell.
def R.signs.num(+n: word.U64, signs: List<&2, Bool>) -> R(Val):
  match signs:
    case Con{s, rest}:
      do R<Val>:
        c : Nat <- R.build()
        R.wrap(rest, VInj{CBorn{c}, s, VNum{n}}, 1n)
    case Nil{}:
      R.pure(Val, VNum{n})

def R.signs(+v: Val, signs: List<&2, Bool>) -> R(Val):
  match v:
    case VNum{n}:
      R.signs.num(n, signs)
    case _:
      R.wrap(signs, v, Val.row(v))

# What runs a term, in a frame, under the weight of the calls that wait: an
# expression (False), or a tree (True), whose λs take the frame's values and
# whose body gives the value. Term.run gives it, one step of its gas less, to
# the steps below, which are not themselves recursive.
def Go() -> Type:
  @+t: Term -> @+f: Frame -> @+d: Nat -> @+b: Bool -> R(Val)

# The value of the pair of the values that ra and rb give: a cell, born after
# both.
def Term.run.tup(ra: R(Val), rb: R(Val)) -> R(Val):
  do R<Val>:
    v : Val <- ra
    w : Val <- rb
    R.owe(W_STEP())
    c : Nat <- R.build()
    return VTup{CBorn{c}, v, w}

# A row of signs over the term core, whose value rc gives (ra and rb: its
# parts', if it is a pair): a `$` and a pair are born with their row; any other
# value is put under it, and counts W_STEP.
def Term.run.row(signs: List<&2, Bool>, core: Term, rc: R(Val), ra: R(Val), rb: R(Val)) -> R(Val):
  match core:
    case One{at}:
      R.wrap(signs, VOne{}, 0n)
    case Tup{at, a, b}:
      do R<Val>:
        v : Val <- Term.run.tup(ra, rb)
        R.wrap(signs, v, 0n)
    case _:
      do R<Val>:
        v : Val <- rc
        R.owe(W_STEP())
        R.signs(v, signs)

def Term.run.opr(+x: Oper, ra: R(Val), rb: R(Val)) -> R(Val):
  do R<Val>:
    v : Val <- ra
    R.owe(Bool.pick(Nat, Oper.is_div(x), W_DIV(), W_STEP()))
    w : Val <- rb
    return Oper.apply(x, Val.numb(v), Val.numb(w))

# The parts of a pair that a call hands: W_STEP, and no cell.
def Term.run.hand(ra: R(Val), rb: R(Val)) -> R(Val):
  do R<Val>:
    R.owe(W_STEP())
    v : Val <- ra
    w : Val <- rb
    return VTup{CBare{}, v, w}

# A call, its argument given by ra: W_MAT if it is its body's last, which runs
# in its caller's place; else W_CAL, and the weight of the calls that wait
# rises to d. Then the function runs on the argument (k).
def Term.run.call(ra: R(Val), +last: Bool, +d: Nat, k: Val -> R(Val)) -> R(Val):
  do R<Val>:
    v : Val <- ra
    R.settle(Bool.pick(Nat, last, W_MAT(), W_CAL()))
    Bool.pick(R(Unit), last, R.pure(Unit, Unit{}), R.deep(d))
    k(v)

# A variable's value: a shared one's is held once more at each use but its
# last (b: its body uses it again), W_STEP.
def Term.run.var(s: Slot, b: Bool) -> R(Val):
  match s:
    case Slot{+val, +mark}:
      +dup = U32.is_eq(mark, 2) && b && Val.cells(val)
      Bool.pick(
        R(Val),
        dup,
        R.lazy(Val, _ => R.bind(Unit, Val, R.owe(W_STEP()), u => R.bind(Unit, Val, R.share(val), w => R.pure(Val, val)))),
        R.lazy(Val, _ => R.pure(Val, val))
      )

# A body's start: it erases the values of its λ-x.s, and of the λ+x.s that it
# does not use, of the k variables from i on: W_ERA each, and W_STEP each
# cell that one lets go.
def Body.erase(k: Nat, +i: U32, +t: Term, +f: Frame) -> R(Unit):
  match k:
    case 0n:
      R.pure(Unit, Unit{})
    case 1n+p:
      +q = p
      +s = Frame.slot(f, i)
      +mark = Slot.mark(s)
      +val = Slot.val(s)
      +once = U32.is_eq(mark, 1)
      +used = U32.is_eq(mark, 2) && Term.has(t, i)
      +drop = Bool.not(once || used) && Val.cells(val)
      Bool.pick(
        R(Unit),
        drop,
        R.lazy(Unit, _ => R.bind(Unit, Unit, R.owe(W_ERA()), u => R.bind(Unit, Unit, R.erase(val), w => Body.erase(q, (i + 1 : U32), t, f)))),
        R.lazy(Unit, _ => Body.erase(q, (i + 1 : U32), t, f))
      )

# A body t of the frame f: its erasures, then its value (tail), whose return
# pays what its path owes, unless a call that is its last runs in its place.
def Tree.body(+t: Term, +f: Frame, tail: R(Val)) -> R(Val):
  do R<Val>:
    Body.erase(U32.to_nat(Frame.size(f)), 0, t, f)
    tail

def Tree.ret(r: R(Val)) -> R(Val):
  do R<Val>:
    v : Val <- r
    R.settle(0n)
    return v

# A λ! takes the pair v apart: W_STEP, and the read of its cell.
def Tree.get(v: Val, rest: R(Val)) -> R(Val):
  do R<Val>:
    R.owe(W_STEP())
    R.take(v)
    rest

# A λ{} takes the sign off v and goes to an arm (none: the run ends): W_MAT,
# and the read of the sign's cell, if it has one.
def Tree.mat(none: Bool, name: String, +v: Val, arm: R(Val)) -> R(Val):
  Bool.pick(
    R(Val),
    none,
    R.lazy(Val, _ => R.fail(Val, Term.run.halt(name, Val.x(v)))),
    R.lazy(Val, _ => R.bind(Unit, Val, R.owe(W_MAT()), u => R.bind(Unit, Val, R.take(v), w => arm)))
  )

# Runs t in the frame f, the calls that wait weighing `deep`: in `mode` 0, t is
# a tree, whose λs take the frame's values and whose body gives the value; in
# mode 1 + n, an expression, the argument of a call that hands n pairs. Each
# step takes one of the gas, which is more than the steps the work left pays.
def Term.run(+gas: Nat, +mode: Nat, +t: Term, +f: Frame, +deep: Nat) -> R(Val):
  match gas mode t:
    case 0n _ _:
      R.fail(Val, "out of work")
    case 1n+p 0n Lam{at, x, a, b}:
      +q = p
      Term.run(q, 0n, a, Frame.bind(f, b), deep)
    case 1n+p 0n Uni{at, a}:
      +q = p
      Term.run(q, 0n, a, Frame.pop(f), deep)
    case 1n+p 0n Get{at, a}:
      +q = p
      Tree.get(Frame.top(f), Term.run(q, 0n, a, Frame.open(f), deep))
    case 1n+p 0n Mat{at, a, b}:
      +q = p
      +v = Frame.top(f)
      +arm = Bool.pick(Term, Val.x(v), b, a)
      run = R.lazy(Val, _ => Term.run(q, 0n, arm, Frame.peel(f), deep))
      Tree.mat(Term.is_non(arm), Frame.name(f), v, run)
    case 1n+p 0n Cal{at, +x, +a, +b}:
      +q = p
      +g = Frame.fun(f, x)
      +const = Term.is_non(a)
      +n = Term.hands(Fun.head(g), a)
      arg = Bool.pick(R(Val), const, R.pure(Val, VOne{}), Term.run(q, 1n+n, a, f, deep))
      +tree = Bool.pick(Term, const, b, Fun.tree(g))
      +callee = Frame.call(f, g)
      k = {v => Term.run(q, 0n, tree, Frame.arg(callee, v), deep) : Val -> R(Val)}
      Tree.body(Cal{at, x, a, b}, f, Term.run.call(arg, True{}, deep, k))
    case 1n+p 0n _:
      +q = p
      Tree.body(t, f, Tree.ret(Term.run(q, 1n, t, f, deep)))
    case 1n+p 1n+m Var{at, x, b}:
      +q = p
      Term.run.var(Frame.slot(f, x), b)
    case 1n+p 1n+m One{at}:
      +q = p
      R.pure(Val, VOne{})
    case 1n+p 1n+m Num{at, x}:
      +q = p
      R.bind(Unit, Val, R.owe(W_STEP()), u => R.pure(Val, VNum{x}))
    case 1n+p 1n+m Inj{at, x, a}:
      +q = p
      +row = Term.row(Inj{at, x, a})
      +core = Row.core(row)
      rc = Term.run(q, 1n, core, f, deep)
      ra = Term.run(q, 1n, Term.a(core), f, deep)
      rb = Term.run(q, 1n, Term.b(core), f, deep)
      Term.run.row(Row.signs(row), core, rc, ra, rb)
    case 1n+p 1n+m Tup{at, +a, +b}:
      +q = p
      +r = m
      Bool.pick(
        R(Val),
        Nat.is_eq(r, 0n),
        R.lazy(Val, _ => Term.run.tup(Term.run(q, 1n, a, f, deep), Term.run(q, 1n, b, f, deep))),
        R.lazy(Val, _ => Term.run.hand(Term.run(q, 1n, a, f, deep), Term.run(q, r, b, f, deep)))
      )
    case 1n+p 1n+m Opr{at, x, a, b}:
      +q = p
      Term.run.opr(x, Term.run(q, 1n, a, f, deep), Term.run(q, 1n, b, f, deep))
    case 1n+p 1n+m Cal{at, +x, +a, b}:
      +q = p
      +g = Frame.fun(f, x)
      +const = Term.is_non(a)
      +n = Term.hands(Fun.head(g), a)
      arg = Bool.pick(R(Val), const, R.pure(Val, VOne{}), Term.run(q, 1n+n, a, f, deep))
      +tree = Bool.pick(Term, const, b, Fun.tree(g))
      +d = Nat.add(deep, Frame.weight(f))
      +callee = Frame.call(f, g)
      k = {v => Term.run(q, 0n, tree, Frame.arg(callee, v), d) : Val -> R(Val)}
      Term.run.call(arg, False{}, d, k)
    case 1n+p 1n+m _:
      +q = p
      R.pure(Val, VOne{})

def Fun.call.end(r: Ran<Val>) -> Result<&2, &2, String, Run>:
  match r:
    case End{why}:
      Fail{why}
    case Has{v, h}:
      Done{Run{v, h}}

# Runs the function f (a Book's entry's code, or a body's last definition's) on
# arg, from what its transaction has at hand (heat), while the work left lasts:
# Done, with its value and what it leaves; or Fail (out of work, out of stack,
# or no arm). Its stack starts empty; the cells it holds stay the
# transaction's. The gas is the largest number Bend holds at once: no run walks so far.
def Fun.call(
  +f: Fun,
  arg: Val,
  +heat: Heat
) -> Result<&2, &2, String, Run>:
  funs = Fun.home(f, word.Tip{})
  home = {Frame{Fun.name(f), funs, Fun.size(f), word.Tip{}, 0, Val.pair(arg, VOne{})} : Frame}
  gas = Nat.sub(Nat.pow(2n, 47n), 1n)
  Fun.call.end(Term.run(gas, 0n, Fun.tree(f), home, 0n)(Heat.run(heat)))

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

# Loads the file `text`, a byte a char, up to its first zero byte, and keeps it:
# each of its definitions takes the Book's next number. If it fails, the Book is
# as it was.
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

# Loads the file `text` as the body, in place of the one before: the one file
# that is not kept. It takes no number of the Book; its types are the first room
# of the Book's types.
def Book.body(+book: Book, text: String) -> Result<&2, &2, String, Body>:
  +src = String.cut(text)
  load = File.load(String.length(src))
  Book.body.end(Book.types_len(book), load(Load.open(book, src, True{})))

