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
# a hand makes is new; an old one taken apart gives old parts. A run writes the
# signs of a word that have no cell as one VRow: n signs over a, the outermost
# at bits' lowest bit, as n VInj{CBare{}} would be; none leaves the run
# (Val.flat).
# A kept value's part may be far (VFar): not in memory, the state file's
# cell `at`, a value of the Book's type t; a step that must look into it
# stops the run (Need) until the cell is read.
type Val is Data:
  VOne{}
  VNum{numb: word.U64}
  VTup{cell: Cell, a: Val, b: Val}
  VInj{cell: Cell, x: Bool, a: Val}
  VRow{n: Nat, bits: U32, a: Val}
  VFar{at: Nat, t: U32}

# A term, which starts at line `at` of the file. An expression: x is a Var's
# variable, an Inj's side, a Cal's function, a Num's number, an Opr's operation;
# a Var's b says that its body uses the variable again after it; a Cal of a
# constant has no argument (a is Non) and holds the constant's tree, b. Or a λ
# over the tree a: Lam (x its name, b how often a body uses it: once, never
# (λ-x.) or any number of times, 2 (λ+x.)), Uni, Get, or Mat, over its "-:" arm
# a and its "+:" arm b; or a body's start, the body a, which erases the
# variables `drop` first (Bod: made at load); or a row of n signs over a (the
# outermost at bits' lowest bit), made at load from the Injs `inj`, which the
# checker reads (Sig). Non is no term: an arm left out.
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
  Bod{at: U32, drop: List<&2, U32>, a: Term}
  Sig{at: U32, n: Nat, bits: U32, a: Term, inj: Term}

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
  Book{types: word.Tab<Typ>, types_len: U32, defs: word.Tab<Def>, defs_len: U32, ids: Map<&2, U32>}

type Body is Data:
  Body{book: Book, last: Maybe<&2, Def>}

# What a run has at hand, and its transaction's next run after it (the C's
# FUEL, its runs' cells, and the pages that keep.c's page_read saw): the work
# left; the cells born since the transaction's start, by its runs or by hand,
# which number them; how many of them are held now (Cells, below), and the
# most held at once, the peak; the cells held more than once, and by how many
# more; the stack's weight at its deepest in this run; the kept pages read. Or a run's that ended (Cold), why.
type Heat is Data:
  Heat{
    left: Nat,
    cells: Nat,
    held: Nat,
    peak: Nat,
    many: Trie<Nat>,
    most: Nat,
    seen: Seen
  }
  Cold{why: String}

# A map from a number: none; one number alone under its place (what is left
# of its bits) and its thing; or a node, parted by the number's lowest bit. A
# number alone under a place takes one leaf there, however many bits it has.
# The cells held more than once (a Trie<Nat>): under a cell's number, how many
# holders it has past the first.
type Trie<-A: Data> is Data:
  KNone{}
  KOne{at: Nat, val: A}
  KNode{zero: Trie<A>, one: Trie<A>}

# What an erasure leaves: the cells it let go, the cells held, and those
# held more than once.
type Gone is Data:
  Gone{n: Nat, held: Nat, many: Trie<Nat>}

# The signs of the row that a term starts with, at most 16, the outermost at
# bits' lowest bit, and the term under them.
type Row is Data:
  Row{n: Nat, bits: U32, core: Term}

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
  Home{types_from: U32, types_own: U32, loose: Bool}

type Load is Data:
  Load{rest: Rest, book: Book, page: Page, vars: Vars, home: Home}

type Out<-A: Data> is Data:
  Bad{why: String}
  Got{val: A, load: Load}

# A value and the heat after it.
type Signed is Data:
  Signed{v: Val, h: Heat}

# The parts of a cell taken apart, and the heat after its read.
type Parts is Data:
  Parts{x: Val, y: Val, h: Heat}

# A run's step: a tree to walk in its frame, the calls that wait weighing d
# (Walk); an expression to run, the argument of a call that hands n pairs
# (Eval); or a value given to what waits for it (Give); each with the frame
# of its function, the work that its path owes (o: the C's path's count, which a call and a return pay)
# and the heat. Or a step s that must look into a far value, the cell `at`
# of type t, first (Need): it runs again from its start, nothing paid, with
# w back on the stack, once the cell is read (Step.fill).
type Step is Data:
  Walk{t: Term, f: Frame, d: Nat, o: Nat, h: Heat}
  Eval{t: Term, n: Nat, f: Frame, d: Nat, o: Nat, h: Heat}
  Give{v: Val, f: Frame, o: Nat, h: Heat}
  Need{at: Nat, t: U32, s: Step, w: List<&2, Wait>}

# What waits, on a run's stack, for the value of the term at hand: an
# operation, its second operand (WOpr) or the operation (WOpr2); a pair, its
# second part (WTup) or its cell (WTup2); a pair that a call hands, its second
# part (WHand) or the pair (WHand2); a row's signs over a value not born with
# them (WRow) or over a $ or a pair (WWrap); a call, its argument (WCall: the
# callee's tree and Info); a body's return (WRet); a call not last, its
# return (WBack: the caller's frame).
type Wait is Data:
  WOpr{x: Oper, b: Term, d: Nat}
  WOpr2{x: Oper, v: Val}
  WTup{b: Term, d: Nat}
  WTup2{v: Val}
  WHand{b: Term, n: Nat, d: Nat}
  WHand2{v: Val}
  WRow{n: Nat, bits: U32}
  WWrap{n: Nat, bits: U32}
  WCall{last: Bool, t: Term, g: Info, d: Nat}
  WRet{}
  WBack{f: Frame}

# How a run's round of steps ended: with no value (why), with a value and its
# heat, tired: its gas spent, at the step s with the stack ks; or stopped at
# the step s, which needs the state file's cell `at`, of type t (Miss: a plain
# value, which Fun.resume goes on from), with the gas its round had when s
# ran (s runs again) and its rounds after it (far: Fun.run's count), so
# that a run stopped and resumed has the steps of one never stopped.
type Ran is Data:
  End{why: String}
  Has{val: Val, heat: Heat}
  Tired{s: Step, ks: List<&2, Wait>}
  Miss{at: Nat, t: U32, s: Step, ks: List<&2, Wait>, gas: Nat, far: Nat}

# A slot taken out of a frame's slots, and the slots after it.
type Took is Data:
  Took{s: Slot, t: Trie<Slot>}

# A body's frame as its erasures leave it, the values they erase, what its
# path owes.
type Dropped is Data:
  Dropped{f: Frame, vs: List<&2, Val>, o: Nat}

# A variable's value, and how often a body may use it (its λ's b).
type Slot is Data:
  Slot{val: Val, mark: U32}

# A call's function: its name, its file's functions, its weight (the terms
# of its tree: what it weighs on the stack while a call of it waits).
type Info is Data:
  Info{name: String, funs: word.Tab<Fun>, weight: Nat}

# What a call has at hand: its function (Info), its variables and their
# count, and the values still to take: a pair of the next one and of the rest
# ($: none is left).
type Frame is Data:
  Frame{info: Info, vars: Trie<Slot>, size: U32, todo: Val}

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
# time: REACH_WORK, and REACH_BYTE a byte of the file's text (manager Fri
# 22:07, 23:39: REACH_WORK twice the first kept page's price, 2^18; REACH_BYTE
# the cold load's worst ns a byte over the unit, 1.5, rounded up: price2).
def REACH_WORK() -> Nat:
  262144n

def REACH_BYTE() -> Nat:
  13n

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
  3n

def FIRST_WORK() -> Nat:
  131072n

def KEEP_PAGE() -> Nat:
  256n

def SEEN_MOST() -> Nat:
  2048n

def PAGE_BITS() -> Nat:
  32n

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

# The i-th sign of bits, from the outermost; bits less all but its first i.
def Val.bit(bits: U32, i: Nat) -> Bool:
  U32.is_eq(U32.and(U32.shrn(bits, i), 1), 1)

def Val.low(bits: U32, i: Nat) -> U32:
  U32.and(bits, U32.sub(U32.shln(1, i), 1))

# m signs of bits over a (none: a).
def Val.rows(m: Nat, bits: U32, a: Val) -> Val:
  match m:
    case 0n:
      a
    case 1n+k:
      VRow{1n+k, bits, a}

# The n signs of bits over a less the outermost.
def Val.peel(n: Nat, bits: U32, a: Val) -> Val:
  match n:
    case 1n+m:
      Val.rows(m, U32.shr(bits), a)
    case 0n:
      a

# The n signs of bits over v, each its own VInj, the innermost first.
def Val.bare(n: Nat, +bits: U32, v: Val) -> Val:
  match n:
    case 0n:
      v
    case 1n+m:
      +k = m
      Val.bare(k, bits, VInj{CBare{}, Val.bit(bits, k), v})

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

def Val.kept.row(n: Nat, bits: U32, w: Wrote) -> Wrote:
  match w:
    case Wrote{a, end}:
      Wrote{Val.bare(n, bits, a), end}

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
    case VFar{at, t}:
      Wrote{VFar{at, t}, end}
    case VInj{CBare{}, x, a}:
      Val.kept.inj(CBare{}, x, Val.kept(a, end))
    case VInj{c, x, a}:
      +at = end
      Val.kept.inj(CKept{at}, x, Val.kept(a, 1n+at))
    case VRow{n, bits, a}:
      Val.kept.row(n, bits, Val.kept(a, end))

# What a value of a checked program is, where its type says so: a
# number's 64 bits (0 if it is none), a sign's side and what is under it,
# a pair's parts.
def Val.numb(v: Val) -> word.U64:
  match v:
    case VNum{n}:
      n
    case _:
      word.U64.zero()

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
    case Bod{at, drop, a}:
      at
    case Sig{at, n, bits, a, inj}:
      at

def Term.is_non(t: Term) -> Bool:
  match t:
    case Non{}:
      True{}
    case _:
      False{}

# Whether a row's core is born with the row: a $ or a pair.
def Term.is_born(t: Term) -> Bool:
  match t:
    case One{at}:
      True{}
    case Tup{at, a, b}:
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
    case Bod{at, drop, a}:
      Term.size(a)
    case Sig{at, n, bits, a, inj}:
      Term.size(inj)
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

def Term.row.go(k: Nat, t: Term, +n: Nat, +bits: U32) -> Row:
  match k t:
    case 1n+p Inj{at, x, a}:
      Term.row.go(p, a, 1n+n, U32.or(bits, U32.shln(Bool.to_u32(x), n)))
    case _ t:
      Row{n, bits, t}

# The row that the expression t starts with: its outermost 16 signs at most,
# and what is under them.
def Term.row(t: Term) -> Row:
  Term.row.go(ROW_MOST(), t, 0n, 0)

def Row.n(r: Row) -> Nat:
  match r:
    case Row{n, bits, core}:
      n

def Row.bits(r: Row) -> U32:
  match r:
    case Row{n, bits, core}:
      bits

def Row.core(r: Row) -> Term:
  match r:
    case Row{n, bits, core}:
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
    case Home{types_from, types_own, loose}:
      types_from

def Home.loose(h: Home) -> Bool:
  match h:
    case Home{types_from, types_own, loose}:
      loose

# Whether the type t is of the file at hand: another file's is not, nor
# what the Book starts with.
def Home.own(h: Home, +t: U32) -> Bool:
  match h:
    case Home{+types_from, types_own, loose}:
      in = U32.is_lt((t - types_from : U32), types_own)
      U32.is_le(types_from, t) && in

# Book
# ----

def Book.types_len(book: Book) -> U32:
  match book:
    case Book{types, types_len, defs, defs_len, ids}:
      types_len

def Book.size(book: Book) -> U32:
  match book:
    case Book{types, types_len, defs, defs_len, ids}:
      defs_len

def Book.type(book: Book, t: U32) -> Typ:
  match book:
    case Book{types, types_len, defs, defs_len, ids}:
      word.Tab.get(Typ, TNil{}, types, t)

def Book.set_type(book: Book, t: U32, typ: Typ) -> Book:
  match book:
    case Book{types, types_len, defs, defs_len, ids}:
      Book{word.Tab.set(Typ, types, t, typ), types_len, defs, defs_len, ids}

def Book.type_push(book: Book, typ: Typ) -> Book:
  match book:
    case Book{types, +types_len, defs, defs_len, ids}:
      types = word.Tab.set(Typ, types, types_len, typ)
      Book{types, (types_len + 1 : U32), defs, defs_len, ids}

def Book.def(book: Book, n: U32) -> Def:
  match book:
    case Book{types, types_len, defs, defs_len, ids}:
      word.Tab.get(Def, Def.none(), defs, n)

def Book.def_push(book: Book, d: Def) -> Book:
  match book:
    case Book{types, types_len, defs, +defs_len, ids}:
      defs = word.Tab.set(Def, defs, defs_len, d)
      Book{types, types_len, defs, (defs_len + 1 : U32), ids}

def Book.under(book: Book, given: Book) -> Bool:
  match book given:
    case Book{t, types_len, d, defs_len, i} Book{types, tl, defs, dl, j}:
      U32.is_lt(types_len, tl) || U32.is_lt(defs_len, dl)

# Whether the Book's tables have room for a file of n bytes, a type a
# byte and two, an entry a byte: no table has 2^32.
def Book.fits(book: Book, +n: U32) -> Bool:
  match book:
    case Book{types, +types_len, defs, +defs_len, ids}:
      fits = U32.is_le(types_len, (types_len + n + 2 : U32))
      fits && U32.is_le(defs_len, (defs_len + n : U32))

def Book.set_types_len(book: Book, n: U32) -> Book:
  match book:
    case Book{types, types_len, defs, defs_len, ids}:
      Book{types, n, defs, defs_len, ids}

# The index of no entry (the C's ABSENT).
def ABSENT() -> U32:
  4294967295

# The index of the entry numbered n: its file loaded (Book.load), or ABSENT.
# A Book holds the files that a Tx reaches, so an entry's number (its place
# in the chain's Book, on disk) and its index here differ.
def Book.find(book: Book, +n: word.U64) -> U32:
  match book:
    case Book{types, types_len, defs, defs_len, ids}:
      Pair.snd(Map<&2, U32>, U32, Map.get(U32, ABSENT(), ids, word.U64.show(n)))

# book with its k entries from index i on numbered from n on.
def Book.number(k: Nat, book: Book, +n: word.U64, +i: U32) -> Book:
  match k book:
    case 0n book:
      book
    case 1n+k Book{types, types_len, defs, defs_len, ids}:
      ids = Map.set(&2, U32, ids, word.U64.show(n), i)
      next = {Book{types, types_len, defs, defs_len, ids} : Book}
      Book.number(k, next, word.U64.add(n, word.U64.from_nat(1n)), (i + 1 : U32))

# s from its first new line on.
def Line.rest(s: String) -> String:
  match s:
    case SCon{Chr{10}, t}:
      SCon{Chr{10}, t}
    case SCon{c, t}:
      Line.rest(t)
    case SNil{}:
      SNil{}

def Names.emit(n: Maybe<&2, word.U64>, rest: List<&2, word.U64>) -> List<&2, word.U64>:
  match n:
    case Some{n}:
      n <> rest
    case None{}:
      rest

def Names.numb(ds: String) -> Maybe<&2, word.U64>:
  String.numb(String.reverse(ds), 10, word.U64.zero())

# The numbers that s names past where d says: in a number after "@" (Some:
# its digits so far, the last first), or not. Each byte is looked at twice at
# most: k, the steps left.
def Book.names.go(k: Nat, s: String, d: Maybe<&2, String>) -> List<&2, word.U64>:
  match k s d:
    case 0n s d:
      Nil{}
    case 1n+(+k) SCon{Chr{+c}, +t} Some{+ds}:
      word.Bool.if(
        List<&2, word.U64>,
        Code.is_digit(c),
        _ => Book.names.go(k, t, Some{SCon{Chr{c}, ds}}),
        _ => Names.emit(Names.numb(ds), Book.names.go(k, SCon{Chr{c}, t}, None{}))
      )
    case 1n+k SNil{} Some{ds}:
      Names.emit(Names.numb(ds), Nil{})
    case 1n+k SCon{Chr{47}, SCon{Chr{47}, t}} None{}:
      Book.names.go(k, Line.rest(t), None{})
    case 1n+(+k) SCon{Chr{64}, SCon{Chr{+c}, +t}} None{}:
      word.Bool.if(
        List<&2, word.U64>,
        Code.is_digit(c),
        _ => Book.names.go(k, t, Some{SCon{Chr{c}, SNil{}}}),
        _ => Book.names.go(k, SCon{Chr{c}, t}, None{})
      )
    case 1n+k SCon{c, t} None{}:
      Book.names.go(k, t, None{})
    case 1n+k SNil{} None{}:
      Nil{}

# The numbers that the text names: each "@" and digits, out of its comments
# (the C's book_names). What is past the Book's end the load refuses.
def Book.names(+s: String) -> List<&2, word.U64>:
  Book.names.go(Nat.add(2n, Nat.mul(2n, String.length(s))), s, None{})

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

def Val.show.signs(n: Nat, +bits: U32, s: String) -> String:
  match n:
    case 0n:
      s
    case 1n+m:
      +k = m
      Val.show.signs(k, bits, SCon{Bool.pick(Char, Val.bit(bits, k), '+', '-'), s})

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
    case VRow{n, bits, a}:
      Val.show.signs(n, bits, Val.show.go(a, s))
    case VFar{at, t}:
      SCon{'@', String.append(word.U64.show(word.U64.from_nat(at)), s)}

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

# The entry of the Book that has the number n, if one has: its file loaded
# before this one (Book.find).
def Book.parse.numb(n: Maybe<&2, word.U64>, +book: Book) -> Maybe<&2, U32>:
  match n:
    case None{}:
      None{}
    case Some{n}:
      +i = Book.find(book, n)
      Bool.pick(Maybe<&2, U32>, U32.is_eq(i, ABSENT()), None{}, Some{i})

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
# that a file loaded before this one defined, its file reached first
# (Book.names). It is a name of this file
# as any other, by its text, which has what the entry has: an alias, or a
# function with no tree of this file.
def Book.parse() -> P(U32):
  do P<U32>:
    +at : U32 <- P.line()
    +d : String <- P.run(1n)
    P.must(Bool.not(String.is_empty(d)), at, "expected a number of the Book")
    book : Book <- P.book()
    x : U32 <- P.name_id(SCon{'@', d})
    n : Maybe<&2, word.U64> = String.numb(d, 10, word.U64.zero())
    Book.parse.name(x, Book.parse.numb(n, book), at)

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
# The first k Injs of t over core.
def Term.reroot(k: Nat, t: Term, core: Term) -> Term:
  match k t:
    case 1n+p Inj{at, x, a}:
      Inj{at, x, Term.reroot(p, a, core)}
    case _ _:
      core

# The expression t, each row of its signs (Term.row) one Sig.
def Term.rows(+gas: Nat, t: Term) -> Term:
  match gas t:
    case 1n+g Inj{+at, +x, +a}:
      +row = Term.row(Inj{at, x, a})
      +k = Row.n(row)
      +core = Term.rows(g, Row.core(row))
      Sig{at, k, Row.bits(row), core, Term.reroot(k, Inj{at, x, a}, core)}
    case 1n+g Tup{at, a, b}:
      Tup{at, Term.rows(g, a), Term.rows(g, b)}
    case 1n+g Cal{at, x, a, b}:
      Cal{at, x, Term.rows(g, a), b}
    case 1n+g Opr{at, x, a, b}:
      Opr{at, x, Term.rows(g, a), Term.rows(g, b)}
    case _ t:
      t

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

# marks, and b after them.
def Marks.push(marks: List<&2, U32>, b: U32) -> List<&2, U32>:
  match marks:
    case Nil{}:
      Con{b, Nil{}}
    case Con{m, rest}:
      Con{m, Marks.push(rest, b)}

# The variables, of the λs' marks `marks` from the i-th on, that a body
# erases at its start (the C's, at compile): each whose λ erases it (λ-x.),
# and each λ+x. that the body does not use.
def Tree.drops(marks: List<&2, U32>, +i: U32, +used: List<&2, U32>) -> List<&2, U32>:
  match marks:
    case Nil{}:
      Nil{}
    case Con{+m, rest}:
      +drop = U32.is_eq(m, 0) || (U32.is_eq(m, 2) && Bool.not(List.has(used, i)))
      +more = Tree.drops(rest, (i + 1 : U32), used)
      Bool.pick(List<&2, U32>, drop, Con{i, more}, more)

# The tree t, its bodies' variables as Term.uses says, each body under what
# it erases at its start (Bod); marks: the marks of the λs above t.
def Tree.uses(t: Term, +marks: List<&2, U32>) -> P(Term):
  match t:
    case Non{}:
      P.pure(Term, Non{})
    case Lam{at, x, a, +b}:
      do P<Term>:
        a : Term <- Tree.uses(a, Marks.push(marks, b))
        return Lam{at, x, a, b}
    case Uni{at, a}:
      do P<Term>:
        a : Term <- Tree.uses(a, marks)
        return Uni{at, a}
    case Get{at, a}:
      do P<Term>:
        a : Term <- Tree.uses(a, marks)
        return Get{at, a}
    case Mat{at, a, b}:
      do P<Term>:
        a : Term <- Tree.uses(a, marks)
        b : Term <- Tree.uses(b, marks)
        return Mat{at, a, b}
    case t:
      do P<Term>:
        P.set_used(Nil{})
        t : Term <- Term.uses(t)
        +t : Term = Term.rows(Nat.sub(Nat.pow(2n, 47n), 1n), t)
        v : Vars <- P.vars()
        +drops : List<&2, U32> = Tree.drops(marks, 0, Vars.used(v))
        return Bool.pick(Term, List.is_empty(&2, U32, drops), t, Bod{Term.at(t), drops, t})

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
    +t : Term <- Tree.uses(t, Nil{})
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
    case Sig{at, n, bits, a, inj}:
      Term.check(inj, typ)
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
    case Bod{at, drop, a}:
      Tree.check(f, a, todo, n)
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
# owes each count of its path (a Step's o), and a call and a body's end pay
# it. What a run pays at once: the read of a run's cell by the rung of
# the peak (Rung.work), a cell built past the peak (W_PEAK), the cells that an
# erasure lets go (W_FREE each), the stack's weight past the run's deepest (1 a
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

def W_ERA() -> Nat:
  7n

def W_FREE() -> Nat:
  3n

def W_MLH() -> Nat:
  2n

def W_DIV() -> Nat:
  3n

def W_PEAK() -> Nat:
  2n

# The most that the calls that wait may weigh.
def DEEP_MOST() -> Nat:
  67108864n

# The signs a value's word holds (the C's CHAIN).
def CHAIN() -> Nat:
  20n

# What an operation counts: W_DIV a / or a %, W_MLH a *^, else W_STEP.
def Oper.work(o: Oper) -> Nat:
  match o:
    case ODiv{}:
      W_DIV()
    case OMod{}:
      W_DIV()
    case OMlh{}:
      W_MLH()
    case _:
      W_STEP()

# The work of a read of a run's cell, by the peak: up to 2^13 cells 1, to 2^16
# 3, to 2^19 6, to 2^22 43, more 56 (the C's RUNGS).
def Rung.work(+peak: Nat) -> Nat:
  r4 = Bool.pick(Nat, Nat.is_lt(4194304n, peak), 56n, 43n)
  r3 = Bool.pick(Nat, Nat.is_lt(524288n, peak), r4, 6n)
  r2 = Bool.pick(Nat, Nat.is_lt(65536n, peak), r3, 3n)
  Bool.pick(Nat, Nat.is_lt(8192n, peak), r2, 1n)

# Tries
# -----

def Trie.odd(+k: Nat) -> Bool:
  Nat.is_eq(Nat.mod(k, 2n), 1n)

def Trie.same(+a: Nat, +b: Nat) -> Bool:
  Bool.not(Bool.xor(Trie.odd(a), Trie.odd(b)))

# What t has under k (odd: k's lowest bit), or d.
def Trie.get(-A: Data, +gas: Nat, d: A, t: Trie<A>, +k: Nat, odd: Bool) -> A:
  match gas t odd:
    case 1n+g KNode{zero, one} True{}:
      +half = Nat.div(k, 2n)
      Trie.get(A, g, d, one, half, Trie.odd(half))
    case 1n+g KNode{zero, one} False{}:
      +half = Nat.div(k, 2n)
      Trie.get(A, g, d, zero, half, Trie.odd(half))
    case _ KOne{at, val} _:
      Bool.pick(A, Nat.is_eq(at, k), val, d)
    case _ _ _:
      d

# A node whose side `odd` is mine, the other side other.
def Trie.node(-A: Data, odd: Bool, mine: Trie<A>, other: Trie<A>) -> Trie<A>:
  match odd:
    case True{}:
      KNode{other, mine}
    case False{}:
      KNode{mine, other}

# The numbers a and b, not equal, under one place, with x and y (same: their
# lowest bits are equal; odd: b's): nodes down to the bit where they part.
def Trie.join(-A: Data, +gas: Nat, same: Bool, odd: Bool, +a: Nat, x: A, +b: Nat, y: A) -> Trie<A>:
  match gas same:
    case 1n+g True{}:
      +a2 = Nat.div(a, 2n)
      +b2 = Nat.div(b, 2n)
      below = Trie.join(A, g, Trie.same(a2, b2), Trie.odd(b2), a2, x, b2, y)
      Trie.node(A, odd, below, KNone{})
    case _ _:
      Trie.node(A, odd, KOne{Nat.div(b, 2n), y}, KOne{Nat.div(a, 2n), x})

# The leaf of at and x, set at k to v (same: at is k).
def Trie.leaf(-A: Data, +gas: Nat, same: Bool, +at: Nat, x: A, +k: Nat, v: A) -> Trie<A>:
  match same:
    case True{}:
      KOne{at, v}
    case False{}:
      Trie.join(A, gas, Trie.same(at, k), Trie.odd(k), at, x, k, v)

# t with v under k (odd: k's lowest bit).
def Trie.set(-A: Data, +gas: Nat, t: Trie<A>, +k: Nat, odd: Bool, v: A) -> Trie<A>:
  match gas t odd:
    case 1n+g KNode{zero, one} True{}:
      +half = Nat.div(k, 2n)
      KNode{zero, Trie.set(A, g, one, half, Trie.odd(half), v)}
    case 1n+g KNode{zero, one} False{}:
      +half = Nat.div(k, 2n)
      KNode{Trie.set(A, g, zero, half, Trie.odd(half), v), one}
    case _ KOne{+at, x} _:
      Trie.leaf(A, gas, Nat.is_eq(at, k), at, x, k, v)
    case _ _ _:
      KOne{k, v}

def TRIE_BITS() -> Nat:
  64n

# How many holders the cell k has past the first.
def Holds.get(m: Trie<Nat>, +k: Nat) -> Nat:
  Trie.get(Nat, TRIE_BITS(), 0n, m, k, Trie.odd(k))

# m with n holders past the first for the cell k.
def Holds.set(m: Trie<Nat>, +k: Nat, n: Nat) -> Trie<Nat>:
  Trie.set(Nat, TRIE_BITS(), m, k, Trie.odd(k), n)

# Val, by its cells
# -----------------

# v less the signs of its word that have no cell: what holds the word's cell,
# if it has one.
def Val.core(v: Val) -> Val:
  match v:
    case VInj{CBare{}, x, a}:
      Val.core(a)
    case VRow{n, bits, a}:
      Val.core(a)
    case v:
      v

# Whether a value of v's type may have a cell (the C's CELLS): a pair's and a
# sum's may (a far one is a cell); $ and a number have none.
def Val.cells(v: Val) -> Bool:
  match v:
    case VTup{c, a, b}:
      True{}
    case VInj{c, x, a}:
      True{}
    case VRow{n, bits, a}:
      True{}
    case VFar{at, t}:
      True{}
    case _:
      False{}

# The signs in v's word, up to the first that has a cell (with it).
def Val.row.go(k: Nat, v: Val, +n: Nat) -> Nat:
  match k v:
    case 1n+g VInj{CBare{}, x, a}:
      Val.row.go(g, a, 1n+n)
    case 1n+g VRow{m, bits, a}:
      Val.row.go(g, a, Nat.add(m, n))
    case 1n+g VInj{c, x, a}:
      1n+n
    case _ _:
      n

def Val.row(v: Val) -> Nat:
  Val.row.go(1n+CHAIN(), v, 0n)

# m, v held once more: its word's cell, if a run's, has one more holder.
def Val.share.at(c: Val, +m: Trie<Nat>) -> Trie<Nat>:
  match c:
    case VTup{CBorn{+at}, a, b}:
      Holds.set(m, at, 1n+Holds.get(m, at))
    case VInj{CBorn{+at}, x, a}:
      Holds.set(m, at, 1n+Holds.get(m, at))
    case _:
      m

def Val.share(v: Val, m: Trie<Nat>) -> Trie<Nat>:
  Val.share.at(Val.core(v), m)

# m, the cell `at` held once less if it was held more than once.
def Holds.less(alone: Bool, m: Trie<Nat>, +at: Nat, more: Nat) -> Trie<Nat>:
  match alone:
    case True{}:
      m
    case False{}:
      Holds.set(m, at, Nat.sub(more, 1n))

# The erasure of the values vs, in order: each cell of a run held alone is let
# go (n counts them) and its parts are erased next; one held more than once is
# held once less, and the walk stops there; a kept cell stops it too.
def Vals.erase(+gas: Nat, vs: List<&2, Val>, +n: Nat, +held: Nat, +m: Trie<Nat>) -> Gone:
  match gas vs:
    case 1n+g Con{VInj{CBare{}, x, a}, rest}:
      Vals.erase(g, Con{a, rest}, n, held, m)
    case 1n+g Con{VRow{k, bits, a}, rest}:
      Vals.erase(g, Con{a, rest}, n, held, m)
    case 1n+g Con{VInj{CBorn{+at}, x, a}, +rest}:
      +more = Holds.get(m, at)
      +alone = Nat.is_eq(more, 0n)
      todo = Bool.pick(List<&2, Val>, alone, Con{a, rest}, rest)
      +n2 = Bool.pick(Nat, alone, 1n+n, n)
      +held2 = Bool.pick(Nat, alone, Nat.sub(held, 1n), held)
      Vals.erase(g, todo, n2, held2, Holds.less(alone, m, at, more))
    case 1n+g Con{VTup{CBorn{+at}, a, b}, +rest}:
      +more = Holds.get(m, at)
      +alone = Nat.is_eq(more, 0n)
      todo = Bool.pick(List<&2, Val>, alone, Con{a, Con{b, rest}}, rest)
      +n2 = Bool.pick(Nat, alone, 1n+n, n)
      +held2 = Bool.pick(Nat, alone, Nat.sub(held, 1n), held)
      Vals.erase(g, todo, n2, held2, Holds.less(alone, m, at, more))
    case 1n+g Con{v, rest}:
      Vals.erase(g, rest, n, held, m)
    case _ _:
      Gone{n, held, m}

# Heat
# ----

def Heat.start(+work: Nat) -> Heat:
  Heat{work, 0n, 0n, 0n, KNone{}, 0n, Seen.none()}

def Heat.left(h: Heat) -> Nat:
  match h:
    case Heat{left, cells, held, peak, many, most, seen}:
      left
    case Cold{why}:
      0n

def Heat.cells(h: Heat) -> Nat:
  match h:
    case Heat{left, cells, held, peak, many, most, seen}:
      cells
    case Cold{why}:
      0n

def Heat.seen(h: Heat) -> Seen:
  match h:
    case Heat{left, cells, held, peak, many, most, seen}:
      seen
    case Cold{why}:
      Seen.none()

def Heat.seen.put(h: Heat, seen: Seen) -> Heat:
  match h:
    case Heat{left, cells, held, peak, many, most, _}:
      Heat{left, cells, held, peak, many, most, seen}
    case h:
      h

# h with n cells made by hand (vm's Val.pair): they are held, as a run's.
def Heat.hand(h: Heat, +n: Nat) -> Heat:
  match h:
    case Heat{left, cells, held, +peak, many, most, seen}:
      +now = Nat.add(held, n)
      top = Bool.pick(Nat, Nat.is_lt(peak, now), now, peak)
      Heat{left, Nat.add(cells, n), now, top, many, most, seen}
    case h:
      h

# h with the work left set to `work`.
def Heat.left.put(h: Heat, work: Nat) -> Heat:
  match h:
    case Heat{_, cells, held, peak, many, most, seen}:
      Heat{work, cells, held, peak, many, most, seen}
    case h:
      h

# What a transaction's runs start with: the work left, the pages it read.
def Heat.new(work: Nat, seen: Seen) -> Heat:
  Heat{work, 0n, 0n, 0n, KNone{}, 0n, seen}

# A run's start: the stack has not been deep.
def Heat.run(h: Heat) -> Heat:
  match h:
    case Heat{left, cells, held, peak, many, most, seen}:
      Heat{left, cells, held, peak, many, 0n, seen}
    case h:
      h

# The heat of a run that pays k of `left` and leaves `next`: cold, "out of
# work", if less is left.
def Heat.short(less: Bool, next: Heat) -> Heat:
  match less:
    case True{}:
      Cold{"out of work"}
    case False{}:
      next

def Heat.cut(+left: Nat, +k: Nat, next: Heat) -> Heat:
  Heat.short(Nat.is_lt(left, k), next)

# h, k of its work paid.
def Heat.pay(h: Heat, +k: Nat) -> Heat:
  match h:
    case Heat{+left, cells, held, peak, many, most, seen}:
      Heat.cut(left, k, Heat{Nat.sub(left, k), cells, held, peak, many, most, seen})
    case h:
      h

# The heat after a cell is built, numbered `cells`: past the peak, it counts
# W_PEAK.
def Heat.built(+left: Nat, cells: Nat, +held: Nat, +peak: Nat, many: Trie<Nat>, most: Nat, seen: Seen) -> Heat:
  +grows = Nat.is_eq(held, peak)
  +cost = Bool.pick(Nat, grows, W_PEAK(), 0n)
  top = Bool.pick(Nat, grows, 1n+peak, peak)
  Heat.cut(left, cost, Heat{Nat.sub(left, cost), 1n+cells, 1n+held, top, many, most, seen})

# The pair of a and b, a cell built now.
def Val.tup(a: Val, b: Val, f: Frame, o: Nat, h: Heat) -> Step:
  match h:
    case Heat{left, +cells, held, peak, many, most, seen}:
      Give{VTup{CBorn{cells}, a, b}, f, o, Heat.built(left, cells, held, peak, many, most, seen)}
    case h:
      Give{VOne{}, f, o, h}

# v, under the sign x over a box: a cell built now, which holds v's word.
def Val.box(x: Bool, v: Val, h: Heat) -> Signed:
  match h:
    case Heat{left, +cells, held, peak, many, most, seen}:
      Signed{VInj{CBorn{cells}, x, v}, Heat.built(left, cells, held, peak, many, most, seen)}
    case h:
      Signed{v, h}

def Heat.read.end(+left: Nat, cells: Nat, held: Nat, peak: Nat, many: Trie<Nat>, most: Nat, l: Toll) -> Heat:
  match l:
    case Toll{+work, seen}:
      Heat.cut(left, work, Heat{Nat.sub(left, work), cells, held, peak, many, most, seen})

# The read of a run's cell `at`, which holds x and y, by the rung of the
# peak: if it was held alone it is let go, else it is held once less and its
# parts once more.
def Heat.take.share(+x: Val, +y: Val, m: Trie<Nat>, +left: Nat, +cost: Nat, cells: Nat, held: Nat, peak: Nat, most: Nat, seen: Seen) -> Parts:
  Parts{x, y, Heat.cut(left, cost, Heat{Nat.sub(left, cost), cells, held, peak, Val.share(y, Val.share(x, m)), most, seen})}

def Heat.take.end(alone: Bool, x: Val, y: Val, +at: Nat, +more: Nat, +left: Nat, cells: Nat, +held: Nat, +peak: Nat, many: Trie<Nat>, most: Nat, seen: Seen) -> Parts:
  match alone:
    case True{}:
      +cost = Rung.work(peak)
      Parts{x, y, Heat.cut(left, cost, Heat{Nat.sub(left, cost), cells, Nat.sub(held, 1n), peak, many, most, seen})}
    case False{}:
      Heat.take.share(x, y, Holds.set(many, at, Nat.sub(more, 1n)), left, Rung.work(peak), cells, held, peak, most, seen)

def Heat.take.born(+at: Nat, x: Val, y: Val, h: Heat) -> Parts:
  match h:
    case Heat{left, cells, held, peak, +many, most, seen}:
      +more = Holds.get(many, at)
      Heat.take.end(Nat.is_eq(more, 0n), x, y, at, more, left, cells, held, peak, many, most, seen)
    case h:
      Parts{x, y, h}

def Heat.take.kept(+at: Nat, h: Heat) -> Heat:
  match h:
    case Heat{left, cells, held, peak, many, most, seen}:
      Heat.read.end(left, cells, held, peak, many, most, Seen.read(seen, at))
    case h:
      h

# A variable's use: a shared one's (dup) is held once more.
def Heat.use(dup: Bool, h: Heat, v: Val) -> Heat:
  match dup h:
    case True{} Heat{left, cells, held, peak, many, most, seen}:
      Heat{left, cells, held, peak, Val.share(v, many), most, seen}
    case _ h:
      h

def Heat.erase.end(+left: Nat, cells: Nat, peak: Nat, most: Nat, seen: Seen, g: Gone) -> Heat:
  match g:
    case Gone{n, held, many}:
      +cost = Nat.mul(n, W_FREE())
      Heat.cut(left, cost, Heat{Nat.sub(left, cost), cells, held, peak, many, most, seen})

# The values vs are erased (Vals.erase, its gas the run's): W_FREE each cell
# that they let go.
def Heat.erase(+gas: Nat, h: Heat, vs: List<&2, Val>) -> Heat:
  match h:
    case Heat{left, cells, held, peak, many, most, seen}:
      Heat.erase.end(left, cells, peak, most, seen, Vals.erase(gas, vs, 0n, held, many))
    case h:
      h

# A call that is not its body's last: the calls that wait weigh d. Past the
# run's deepest, it counts a unit of the weight past it; past DEEP_MOST() the
# run ends, "out of stack".
# The heat of a call past DEEP_MOST(): cold, "out of stack".
def Heat.far(far: Bool, next: Heat) -> Heat:
  match far:
    case True{}:
      Cold{"out of stack"}
    case False{}:
      next

def Heat.deep(h: Heat, +d: Nat) -> Heat:
  match h:
    case Heat{+left, cells, held, peak, many, +most, seen}:
      +past = Nat.is_lt(most, d)
      +cost = Nat.sub(d, most)
      next = Heat.cut(left, cost, Heat{Nat.sub(left, cost), cells, held, peak, many, Bool.pick(Nat, past, d, most), seen})
      Heat.far(past && Nat.is_lt(DEEP_MOST(), d), next)
    case h:
      h

def Term.run.halt(name: String, x: Bool) -> String:
  side = Bool.pick(String, x, "+", "-")
  String.append(name, String.append(" has no arm for ", side))

# A call, its argument given, which pays what its path owes, o, and W_MAT, its
# return with it; if it is its body's last it runs in its caller's place, else
# the weight of the calls that wait rises to d.
def Heat.call(last: Bool, h: Heat, +o: Nat, +d: Nat) -> Heat:
  match last:
    case True{}:
      Heat.pay(h, Nat.add(o, W_MAT()))
    case False{}:
      Heat.deep(Heat.pay(h, Nat.add(o, W_MAT())), d)

# Frame
# -----

def Info.fun(info: Info, x: U32) -> Fun:
  match info:
    case Info{name, funs, weight}:
      Fun.found(word.Tab.find(Fun, funs, x))

def Info.name(info: Info) -> String:
  match info:
    case Info{name, funs, weight}:
      name

def Info.weight(info: Info) -> Nat:
  match info:
    case Info{name, funs, weight}:
      weight

# What a call of g from a function of `info` has: g's name, file and weight.
def Info.call(info: Info, +g: Fun) -> Info:
  match info:
    case Info{name, funs, weight}:
      Info{Fun.name(g), Fun.home(g, funs), Fun.size(g)}

# A slot's leaf, the variable `at` (hit: the one asked): its value goes, and
# the frame keeps it only if `keep` (a shared variable that the body uses
# again).
def Slots.both(+at: Nat, +val: Val, +mark: U32) -> Took:
  Took{Slot{val, mark}, KOne{at, Slot{val, mark}}}

def Slots.keep(keep: Bool, +at: Nat, val: Val, +mark: U32) -> Took:
  match keep:
    case True{}:
      Slots.both(at, val, mark)
    case False{}:
      Took{Slot{val, mark}, KOne{at, Slot{VOne{}, mark}}}

def Slots.leaf(hit: Bool, keep: Bool, +at: Nat, val: Val, +mark: U32) -> Took:
  match hit:
    case True{}:
      Slots.keep(keep, at, val, mark)
    case False{}:
      Took{Slot{VOne{}, 1}, KOne{at, Slot{val, mark}}}

def Slots.zero(zero: Trie<Slot>, t: Took) -> Took:
  match t:
    case Took{s, one}:
      Took{s, KNode{zero, one}}

def Slots.one(one: Trie<Slot>, t: Took) -> Took:
  match t:
    case Took{s, zero}:
      Took{s, KNode{zero, one}}

# The slot of the variable k (odd: its lowest bit), out of the frame's slots
# t, and t after it.
def Slots.take(+gas: Nat, t: Trie<Slot>, +k: Nat, odd: Bool, +keep: Bool) -> Took:
  match gas t odd:
    case 1n+g KNode{zero, one} True{}:
      +half = Nat.div(k, 2n)
      Slots.zero(zero, Slots.take(g, one, half, Trie.odd(half), keep))
    case 1n+g KNode{zero, one} False{}:
      +half = Nat.div(k, 2n)
      Slots.one(one, Slots.take(g, zero, half, Trie.odd(half), keep))
    case _ KOne{+at, Slot{val, mark}} _:
      Slots.leaf(Nat.is_eq(at, k), keep, at, val, mark)
    case _ t _:
      Took{Slot{VOne{}, 1}, t}

# f less the next value: a λ$ took it.
def Frame.pop(f: Frame) -> Frame:
  match f:
    case Frame{info, vars, size, VTup{c, top, rest}}:
      Frame{info, vars, size, rest}
    case f:
      f

# f, a new variable naming the next value: a λx. of the mark b took it.
def Frame.bind(f: Frame, b: U32) -> Frame:
  match f:
    case Frame{info, vars, +size, VTup{c, top, rest}}:
      +k = U32.to_nat(size)
      vars = Trie.set(Slot, TRIE_BITS(), vars, k, Trie.odd(k), Slot{top, b})
      Frame{info, vars, (size + 1 : U32), rest}
    case f:
      f

# The read of a cell that holds the parts x and y (a sign's: y is $): a kept
# one's by its page, a run's by the rung of the peak (Heat.take.born); a bare
# one is no cell.
def Heat.took(c: Cell, x: Val, y: Val, h: Heat) -> Parts:
  match c:
    case CKept{at}:
      Parts{x, y, Heat.take.kept(at, h)}
    case CBorn{at}:
      Heat.take.born(at, x, y, h)
    case CBare{}:
      Parts{x, y, h}

# A λ! takes the pair at the frame's top apart, W_STEP, and reads its cell:
# its two parts come next.
def Get.walk(a: Term, p: Parts, info: Info, vars: Trie<Slot>, size: U32, rest: Val, d: Nat, o: Nat) -> Step:
  match p:
    case Parts{x, y, h}:
      Walk{a, Frame{info, vars, size, Val.pair(x, Val.pair(y, rest))}, d, o, h}

def Get.step(+at: U32, a: Term, f: Frame, +d: Nat, +o: Nat, h: Heat) -> Step:
  match f:
    case Frame{info, vars, size, VTup{c, VTup{cell, x, y}, rest}}:
      Get.walk(a, Heat.took(cell, x, y, h), info, vars, size, rest, d, Nat.add(o, W_STEP()))
    case Frame{info, vars, size, VTup{c, VFar{+k, +t}, rest}}:
      Need{k, t, Walk{Get{at, a}, Frame{info, vars, size, VTup{c, VFar{k, t}, rest}}, d, o, h}, Nil{}}
    case f:
      Walk{a, f, d, Nat.add(o, W_STEP()), h}

# A λ{} goes to its arm: W_MAT and the read of the sign's cell; none: the run
# ends, the function at hand having no arm for the sign's side x.
def Heat.arm(none: Bool, +info: Info, +x: Bool, c: Cell, v: Val, h: Heat) -> Parts:
  match none:
    case True{}:
      Parts{v, VOne{}, Cold{Term.run.halt(Info.name(info), x)}}
    case False{}:
      Heat.took(c, v, VOne{}, h)

def Mat.walk(arm: Term, p: Parts, info: Info, vars: Trie<Slot>, size: U32, rest: Val, d: Nat, o: Nat) -> Step:
  match p:
    case Parts{v, y, h}:
      Walk{arm, Frame{info, vars, size, Val.pair(v, rest)}, d, o, h}

# A λ{} takes the sign off the frame's top: what is under it comes next, and
# the arm of its side runs.
def Mat.step(+at: U32, a: Term, b: Term, f: Frame, +d: Nat, +o: Nat, h: Heat) -> Step:
  match f:
    case Frame{info, vars, size, VTup{c, VFar{+k, +t}, rest}}:
      Need{k, t, Walk{Mat{at, a, b}, Frame{info, vars, size, VTup{c, VFar{k, t}, rest}}, d, o, h}, Nil{}}
    case Frame{+info, vars, size, VTup{c, VInj{cell, +x, v}, rest}}:
      +arm = Bool.pick(Term, x, b, a)
      p = Heat.arm(Term.is_non(arm), info, x, cell, v, h)
      Mat.walk(arm, p, info, vars, size, rest, d, Nat.add(o, W_MAT()))
    case Frame{+info, vars, size, VTup{c, VRow{n, +bits, v}, rest}}:
      +x = Val.bit(bits, 0n)
      +arm = Bool.pick(Term, x, b, a)
      p = Heat.arm(Term.is_non(arm), info, x, CBare{}, Val.peel(n, bits, v), h)
      Mat.walk(arm, p, info, vars, size, rest, d, Nat.add(o, W_MAT()))
    case f:
      Walk{a, f, d, Nat.add(o, W_MAT()), h}

# A variable's value, out of the frame: a shared one's use but its last (b)
# holds its value once more, W_STEP.
def Var.dup(+v: Val, f: Frame, +o: Nat, h: Heat) -> Step:
  +cells = Val.cells(v)
  Give{v, f, Bool.pick(Nat, cells, Nat.add(o, W_STEP()), o), Heat.use(cells, h, v)}

def Var.give(dup: Bool, v: Val, f: Frame, o: Nat, h: Heat) -> Step:
  match dup:
    case True{}:
      Var.dup(v, f, o, h)
    case False{}:
      Give{v, f, o, h}

def Frame.var.end(+b: Bool, t: Took, info: Info, size: U32, todo: Val, o: Nat, h: Heat) -> Step:
  match t:
    case Took{Slot{val, mark}, vars}:
      Var.give(U32.is_eq(mark, 2) && b, val, Frame{info, vars, size, todo}, o, h)

def Frame.var(+x: U32, +b: Bool, f: Frame, o: Nat, h: Heat) -> Step:
  match f:
    case Frame{info, vars, size, todo}:
      +k = U32.to_nat(x)
      Frame.var.end(b, Slots.take(TRIE_BITS(), vars, k, Trie.odd(k), b), info, size, todo, o, h)

# A body's start erases the values of its variables listed at load (Bod): of
# each that may have a cell, W_ERA (owed), and W_FREE each cell that it lets
# go (Heat.erase).
def Body.drop.end(t: Took, info: Info, size: U32, todo: Val, +vs: List<&2, Val>, +o: Nat) -> Dropped:
  match t:
    case Took{Slot{+val, mark}, vars}:
      +cells = Val.cells(val)
      more = Bool.pick(List<&2, Val>, cells, Con{val, vs}, vs)
      Dropped{Frame{info, vars, size, todo}, more, Bool.pick(Nat, cells, Nat.add(o, W_ERA()), o)}

def Body.drop(+i: U32, r: Dropped) -> Dropped:
  match r:
    case Dropped{Frame{info, vars, size, todo}, vs, o}:
      +k = U32.to_nat(i)
      Body.drop.end(Slots.take(TRIE_BITS(), vars, k, Trie.odd(k), False{}), info, size, todo, vs, o)
    case r:
      r

def Body.erase(+gas: Nat, drop: List<&2, U32>, r: Dropped, a: Term, +d: Nat, h: Heat) -> Step:
  match drop r:
    case Nil{} Dropped{f, vs, o}:
      Walk{a, f, d, o, Heat.erase(gas, h, vs)}
    case Con{i, rest} r:
      Body.erase(gas, rest, Body.drop(i, r), a, d, h)

# Run
# ---

# s's value under the n signs of bits (the outermost at its lowest bit), the
# word of s's value having room for `room` more: the innermost that fit go in
# that word, bare (one VRow); the next finds the word full (20) and is put
# over a box, and starts a word of its own.
def Val.wrap(+gas: Nat, +n: Nat, +room: Nat, s: Signed, +bits: U32, f: Frame, +o: Nat) -> Step:
  match gas n room s:
    case _ 0n _ Signed{v, h}:
      Give{v, f, o, h}
    case 1n+g 1n+m 0n Signed{v, h}:
      +k = m
      Val.wrap(g, k, 19n, Val.box(Val.bit(bits, k), v, h), Val.low(bits, k), f, o)
    case 1n+g _ _ Signed{v, h}:
      +t = Nat.min(n, room)
      +rest = Nat.sub(n, t)
      row = {VRow{t, U32.shrn(bits, rest), v} : Val}
      Val.wrap(g, rest, Nat.sub(room, t), Signed{row, h}, Val.low(bits, rest), f, o)
    case _ _ _ Signed{v, h}:
      Give{v, f, o, h}

# Val.signs past a number under signs: c is v's core. A far core is read
# first (Need: the step that gives v to the row runs again); else the signs
# of v's word, to its first cell, leave the room for the row's.
def Val.signs.row(c: Val, +v: Val, +n: Nat, +bits: U32, f: Frame, +o: Nat, h: Heat) -> Step:
  match c:
    case VFar{at, t}:
      Need{at, t, Give{v, f, o, h}, Con{WRow{n, bits}, Nil{}}}
    case _:
      +k = Val.row(v)
      +room = Bool.pick(Nat, Nat.is_lt(CHAIN(), k), 64n, Nat.sub(CHAIN(), k))
      Val.wrap(64n, n, room, Signed{v, h}, bits, f, Nat.add(o, W_STEP()))

# v, a value not born with them, under the n signs of a row, W_STEP: a number
# under a sign is in a cell. A word of more than 20 signs, which no run makes,
# takes all of them bare. The signs that v's word holds are counted to its
# first cell: a far one is read first.
def Val.signs(+v: Val, +n: Nat, +bits: U32, f: Frame, +o: Nat, h: Heat) -> Step:
  match v n:
    case VNum{x} 1n+m:
      +k = m
      Val.wrap(64n, k, 19n, Val.box(Val.bit(bits, k), VNum{x}, h), Val.low(bits, k), f, Nat.add(o, W_STEP()))
    case _ _:
      Val.signs.row(Val.core(v), v, n, bits, f, o, h)

# v with each VRow as the VInjs it stands for: what a run gives.
def Val.flat(v: Val) -> Val:
  match v:
    case VTup{CBorn{at}, a, b}:
      VTup{CBorn{at}, Val.flat(a), Val.flat(b)}
    case VTup{CBare{}, a, b}:
      VTup{CBare{}, Val.flat(a), Val.flat(b)}
    case VInj{CBorn{at}, x, a}:
      VInj{CBorn{at}, x, Val.flat(a)}
    case VInj{CBare{}, x, a}:
      VInj{CBare{}, x, Val.flat(a)}
    case VRow{n, bits, a}:
      Val.bare(n, bits, Val.flat(a))
    case v:
      v

# The step of an expression t that hands n pairs: a variable's, a number's
# and a $'s value at once (Frame.var; a number W_STEP); any other is run.
def Eval.step(t: Term, n: Nat, f: Frame, d: Nat, +o: Nat, h: Heat) -> Step:
  match t:
    case Var{at, x, b}:
      Frame.var(x, b, f, o, h)
    case Num{at, x}:
      Give{VNum{x}, f, Nat.add(o, W_STEP()), h}
    case One{at}:
      Give{VOne{}, f, o, h}
    case t:
      Eval{t, n, f, d, o, h}

# What waits under a call: the caller's frame, unless the call is its body's
# last.
def Wait.back(last: Bool, f: Frame, ks: List<&2, Wait>) -> List<&2, Wait>:
  match last:
    case True{}:
      ks
    case False{}:
      Con{WBack{f}, ks}

# What waits under a step that runs again: w, then ks.
def Wait.onto(w: List<&2, Wait>, ks: List<&2, Wait>) -> List<&2, Wait>:
  match w:
    case Con{k, rest}:
      Con{k, Wait.onto(rest, ks)}
    case Nil{}:
      ks

# Runs a run's steps (Step) while its gas lasts, which is more than the steps
# its work pays: a tree to walk (Walk), an expression to run (Eval), or a value
# given to what waits for it (Wait), each with the frame of its function, the
# weight of the calls that wait (d), what its path owes (o) and the heat. Each
# step is the loop's next turn; a run's stack is the list of what waits, plain
# values, and the frame goes with the step, so that no two hold it. A step
# whose heat is cold ends the run, why.
def Term.run(+gas: Nat, s: Step, ks: List<&2, Wait>) -> Ran:
  match gas s ks:
    case 0n s ks:
      Tired{s, ks}
    case _ Walk{t, f, d, o, Cold{why}} _:
      End{why}
    case _ Eval{t, n, f, d, o, Cold{why}} _:
      End{why}
    case _ Give{v, f, o, Cold{why}} _:
      End{why}
    case _ Need{at, t, s, w} ks:
      Miss{at, t, s, Wait.onto(w, ks), 1n+gas, 0n}
    case 1n+g Walk{Lam{at, x, a, b}, f, d, o, h} ks:
      Term.run(g, Walk{a, Frame.bind(f, b), d, o, h}, ks)
    case 1n+g Walk{Uni{at, a}, f, d, o, h} ks:
      Term.run(g, Walk{a, Frame.pop(f), d, o, h}, ks)
    case 1n+g Walk{Get{at, a}, f, d, o, h} ks:
      Term.run(g, Get.step(at, a, f, d, o, h), ks)
    case 1n+g Walk{Mat{at, a, b}, f, d, o, h} ks:
      Term.run(g, Mat.step(at, a, b, f, d, o, h), ks)
    case 1n+g Walk{Bod{at, drop, a}, f, d, o, h} ks:
      +q = g
      Term.run(q, Body.erase(q, drop, Dropped{f, Nil{}, o}, a, d, h), ks)
    case 1n+g Walk{Cal{at, +x, +a, b}, Frame{+info, vars, size, todo}, +d, o, h} ks:
      +fun = Info.fun(info, x)
      tree = Bool.pick(Term, Term.is_non(a), b, Fun.tree(fun))
      wait = {WCall{True{}, tree, Info.call(info, fun), d} : Wait}
      f = {Frame{info, vars, size, todo} : Frame}
      Term.run(g, Eval.step(a, Term.hands(Fun.head(fun), a), f, d, o, h), Con{wait, ks})
    case 1n+g Walk{t, f, d, o, h} ks:
      Term.run(g, Eval.step(t, 0n, f, d, o, h), Con{WRet{}, ks})
    case 1n+g Eval{Sig{at, +k, +bits, +core, inj}, n, f, +d, o, h} ks:
      wait = Bool.pick(Wait, Term.is_born(core), WWrap{k, bits}, WRow{k, bits})
      Term.run(g, Eval.step(core, 0n, f, d, o, h), Con{wait, ks})
    case 1n+g Eval{Tup{at, a, b}, 0n, f, +d, o, h} ks:
      Term.run(g, Eval.step(a, 0n, f, d, o, h), Con{WTup{b, d}, ks})
    case 1n+g Eval{Tup{at, a, b}, 1n+r, f, +d, o, h} ks:
      Term.run(g, Eval.step(a, 0n, f, d, Nat.add(o, W_STEP()), h), Con{WHand{b, r, d}, ks})
    case 1n+g Eval{Opr{at, x, a, b}, n, f, +d, o, h} ks:
      Term.run(g, Eval.step(a, 0n, f, d, o, h), Con{WOpr{x, b, d}, ks})
    case 1n+g Eval{Cal{at, +x, +a, b}, n, Frame{+info, vars, size, todo}, +d, o, h} ks:
      +fun = Info.fun(info, x)
      tree = Bool.pick(Term, Term.is_non(a), b, Fun.tree(fun))
      wait = {WCall{False{}, tree, Info.call(info, fun), Nat.add(d, Info.weight(info))} : Wait}
      f = {Frame{info, vars, size, todo} : Frame}
      Term.run(g, Eval.step(a, Term.hands(Fun.head(fun), a), f, d, o, h), Con{wait, ks})
    case 1n+g Eval{t, n, f, d, o, h} ks:
      Term.run(g, Give{VOne{}, f, o, h}, ks)
    case 1n+g Give{v, f, o, h} Nil{}:
      Has{v, h}
    case 1n+g Give{v, f, o, h} Con{WOpr{+x, b, d}, ks}:
      +cost = Oper.work(x)
      Term.run(g, Eval.step(b, 0n, f, d, Nat.add(o, cost), h), Con{WOpr2{x, v}, ks})
    case 1n+g Give{v, f, o, h} Con{WOpr2{x, a}, ks}:
      Term.run(g, Give{Oper.apply(x, Val.numb(a), Val.numb(v)), f, o, h}, ks)
    case 1n+g Give{v, f, o, h} Con{WTup{b, d}, ks}:
      Term.run(g, Eval.step(b, 0n, f, d, o, h), Con{WTup2{v}, ks})
    case 1n+g Give{v, f, o, h} Con{WTup2{a}, ks}:
      Term.run(g, Val.tup(a, v, f, Nat.add(o, W_STEP()), h), ks)
    case 1n+g Give{v, f, o, h} Con{WHand{b, r, d}, ks}:
      Term.run(g, Eval.step(b, r, f, d, o, h), Con{WHand2{v}, ks})
    case 1n+g Give{v, f, o, h} Con{WHand2{a}, ks}:
      Term.run(g, Give{VTup{CBare{}, a, v}, f, o, h}, ks)
    case 1n+g Give{v, f, o, h} Con{WRow{n, bits}, ks}:
      Term.run(g, Val.signs(v, n, bits, f, o, h), ks)
    case 1n+g Give{v, f, o, h} Con{WWrap{n, bits}, ks}:
      Term.run(g, Val.wrap(64n, n, CHAIN(), Signed{v, h}, bits, f, o), ks)
    case 1n+g Give{v, f, o, h} Con{WCall{+last, t, info, +d}, ks}:
      callee = {Frame{info, KNone{}, 0, Val.pair(v, VOne{})} : Frame}
      Term.run(g, Walk{t, callee, d, 0n, Heat.call(last, h, o, d)}, Wait.back(last, f, ks))
    case 1n+g Give{v, f, o, h} Con{WRet{}, ks}:
      Term.run(g, Give{v, f, 0n, Heat.pay(h, o)}, ks)
    case 1n+g Give{v, f, o, h} Con{WBack{caller}, ks}:
      Term.run(g, Give{v, caller, o, h}, ks)

# x with v in place of its core: the signs of x's word stay.
def Val.fill(x: Val, v: Val) -> Val:
  match x:
    case VInj{CBare{}, s, a}:
      VInj{CBare{}, s, Val.fill(a, v)}
    case VRow{n, bits, a}:
      VRow{n, bits, Val.fill(a, v)}
    case x:
      v

# The step s that stopped at a far value, with v (that value read: one cell,
# its parts far) in its place: the frame's top for a λ! or a λ{}, the value
# given for a row's signs.
def Step.fill(s: Step, v: Val) -> Step:
  match s:
    case Walk{t, Frame{info, vars, size, VTup{c, x, rest}}, d, o, h}:
      Walk{t, Frame{info, vars, size, VTup{c, Val.fill(x, v), rest}}, d, o, h}
    case Give{x, f, o, h}:
      Give{Val.fill(x, v), f, o, h}
    case s:
      s

# How a run ended: Done, with its value and heat; else Fail with its Ran: End
# (why), or Miss (the cell it needs; Fun.resume goes on). Tired after its
# last round is End{"out of work"}.
def Fun.call.end(r: Ran) -> Result<&2, &2, Ran, Run>:
  match r:
    case Has{v, h}:
      Done{Run{Val.flat(v), h}}
    case Tired{s, ks}:
      Fail{End{"out of work"}}
    case r:
      Fail{r}

# Why a run failed, in words (a Miss: the cell it waits for; Tired: out of
# work).
def Ran.why(r: Ran) -> String:
  match r:
    case End{why}:
      why
    case Miss{at, t, s, ks, g, f}:
      String.append("wants cell ", word.U64.show(word.U64.from_nat(at)))
    case _:
      "out of work"

# The steps of a round of a run (Term.run), and the rounds after the first
# (Fun.run): each number is at most 2^32 - 1, the largest that the laws'
# checker writes; a run takes at most 2^47 steps between two reads of far
# cells, and none walks so far.
def GAS() -> Nat:
  4294967295n

def FAR() -> Nat:
  32767n

# A run's next rounds, while `far` lasts (none left: the run as it is); a
# stop for a far cell keeps the rounds left.
def Fun.run(+far: Nat, r: Ran) -> Ran:
  match far r:
    case 0n r:
      r
    case 1n+f Tired{s, ks}:
      Fun.run(f, Term.run(GAS(), s, ks))
    case 1n+f Miss{at, t, s, ks, g, _}:
      Miss{at, t, s, ks, g, 1n+f}
    case _ r:
      r

# Runs the function f (a Book's entry's code, or a body's last definition's) on
# arg, from what its transaction has at hand (heat), while the work left lasts:
# Done, with its value and what it leaves (the work left among it); or Fail
# (out of work, out of stack, or no arm). Its stack starts empty; the cells it
# holds stay the transaction's. Its rounds of gas: GAS(), FAR().
def Fun.call.go(
  +f: Fun,
  arg: Val,
  +heat: Heat
) -> Result<&2, &2, Ran, Run>:
  info = {Info{Fun.name(f), Fun.home(f, word.Tip{}), Fun.size(f)} : Info}
  home = {Frame{info, KNone{}, 0, Val.pair(arg, VOne{})} : Frame}
  first = Term.run(GAS(), Walk{Fun.tree(f), home, 0n, 0n, Heat.run(heat)}, Nil{})
  Fun.call.end(Fun.run(FAR(), first))

# Fun.call.go of f, taken apart first: a proof that opens a run of a function
# it does not know stops here.
def Fun.call(
  f: Fun,
  arg: Val,
  +heat: Heat
) -> Result<&2, &2, Ran, Run>:
  match f:
    case Fun{+name, +a, +r, +tree, +form, +book, +entry}:
      Fun.call.go(Fun{name, a, r, tree, form, book, entry}, arg, heat)

# A run that stopped at a far value (Miss) goes on from its step with v, that
# value's cell read, in its place, with the gas and rounds it had; any other
# end stays.
def Fun.resume(r: Ran, v: Val) -> Result<&2, &2, Ran, Run>:
  match r:
    case Miss{at, t, s, ks, g, f}:
      Fun.call.end(Fun.run(f, Term.run(g, Step.fill(s, v), ks)))
    case r:
      Fun.call.end(r)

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
  Book{types, 65540, word.Tip{}, 0, Map.new(&2, U32)}

def Book.type_num(book: Book) -> U32:
  Typ.numb()

# What the load of the file `src` starts with: nothing of its own. A kept
# file's types are those from the Book's next on; the body's are the
# first room, 2^16 + 2 from 1.
def Load.open(+book: Book, src: String, +body: Bool) -> Load:
  +from = Bool.pick(U32, body, 1, Book.types_len(book))
  own = Bool.pick(U32, body, 65538, 4294967295)
  home = {Home{from, own, body} : Home}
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

def Book.load.done(+i: U32, +n: word.U64, r: Result<&2, &2, String, Book>) ->
  Result<&2, &2, String, Book>:
  match r:
    case Fail{why}:
      Fail{why}
    case Done{+book}:
      k = U32.to_nat((Book.size(book) - i : U32))
      Done{Book.number(k, book, n, i)}

def Book.load.end(+given: Book, +n: word.U64, out: Out<U32>) ->
  Result<&2, &2, String, Book>:
  match out:
    case Bad{why}:
      Fail{why}
    case Got{last, s}:
      Book.load.done(Book.size(given), n, Load.close(given, s))

# Loads the file `text`, a byte a char, up to its first zero byte: its
# definitions take the Book's next indexes, and the numbers from n on (the
# file's first entry's, in the chain's Book). If it fails, the Book is as it
# was.
def Book.load(+book: Book, text: String, +n: word.U64) -> Result<&2, &2, String, Book>:
  +src = String.cut(text)
  load = File.load(String.length(src))
  Book.load.end(book, n, load(Load.open(book, src, False{})))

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

