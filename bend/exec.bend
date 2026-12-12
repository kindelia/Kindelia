# Exec
# ====
#
# The run of one transaction's body.
#
#   IO S = Done(stat : S, retr : Data)         -(stat, retr)
#        | Exec(actn : Actn, stat : S)         +(actn, stat)
#
#   main : S & Hash & U64 & U64 & Data → IO S
#          (stat, from, coin, height, argm)
#
# A main is a pure function. To act, it returns Exec: the node does the
# action and calls the same main again, with the state it left and the
# action's answer as argm. Done ends it. The body's main starts from the
# state -$ and is called by its own account; a contract's main starts from
# its stored state, and what Done leaves is stored.
#
#   Defn(code)                    adds a file's definitions to the Book;
#                                 answers the number of the first. The
#                                 code is the file's bytes, 8 a number,
#                                 the low byte first, zeros after its end;
#                                 it costs a cell of size per 2 numbers,
#                                 2 per definition.
#                                 The body that asks does not see them:
#                                 it was loaded before
#   Inst(main, init, salt, argm)  makes a contract of state init(argm), at
#                                 the address H(maker, salt); answers it.
#                                 An account there becomes the contract
#   Send(addr, coin, argm)        moves coin to addr; if a contract is
#                                 there, runs its main to its Done, and
#                                 answers what it returned
#   Hash(data)                    answers SHA3-256 of the numbers' bytes
#
# While a contract's main waits for an answer, the contract is Busy: a
# Send to it fails, so a contract never runs inside itself. A body that
# fails (no work or size left, no coin, a missing arm, a bad action) leaves
# the state as it was before it; its fee stays paid.
#
# Here a run is a value, an Exec, that each step takes and gives back, or
# fails with why. What the C hands over by a pointer (an IO, an answer)
# is the Exec's `out`, and the coin that the next call of a main carries
# is its `sent`. The mains waiting are a list, the last to wait first.
# The Book is on disk: a Tx reaches each file it needs (its body names, it
# calls into, a Defn's file names), paying for each once (Reach), and the
# driver reads a file not in memory as it reads a cell (Unread).
# The loop takes the most turns it may make (each costs WORK_CALL), as
# Bend's proof that it ends wants. A Tx's work is a Nat, and 2^32 if it
# asks for more: a block's Txs ask for 2^28 at the most.

import Base
import ./word.bend as word
import ./bytes.bend as bytes
import ./hash.bend as hash
import ./nanobend.bend as nanobend
import ./vm.bend as vm
import ./state.bend as state
import ./tx.bend as tx
import ./disk.bend as disk

# Types
# -----

# A main that runs or waits for an answer: whose it is (the sender or a
# contract), who called it, and, of a contract, its Book number, its coin and
# the state its last Exec left.
type Call is Data:
  Call{
    self: hash.Hash,
    from: hash.Hash,
    main: word.U64,
    coin: word.U64,
    stat: nanobend.Val
  }

# One body's run. What its runs have: the work left, the cells born since the
# Tx's start by runs and by hand, the cells held, the pages of the state's
# file read (nanobend's Heat).
type Exec is Data:
  Exec{
    book: vm.Vm,
    root: state.Tree,
    high: word.U64,
    heat: nanobend.Heat,
    code: Nat,
    wait: List<&2, Call>,
    main: nanobend.Fun,
    gave: nanobend.Val,
    sent: word.U64
  }

# What a valid Tx leaves; `why` is "" if its body ran. The work left is the C's
# FUEL after tx_apply: none after a body that failed, which spent all it asked
# for.
type Land is Data:
  Land{book: vm.Vm, root: state.Tree, why: String, left: Nat}

# Why a run stops before its end: it failed (Why); a walk of `key` would meet
# a part of the map not in memory, the state file's cell `at` (Want); a value
# that a step reads is not in memory, the cell `at` of the Book's type t
# (Lack); the engine's run met one (Stall: its Ran, the Exec it ran from, what
# the step does after it); a reach met a file of the Book not in memory, the
# entry n's (Unread: with the Vm it had then, whose Book holds the files the
# reach loaded before it, so the step run again loads none of them twice). The loop makes each a Hold: the cell, what goes on
# once it is read (Pause), the turns; the Tx makes that Wants (Tx.resume).
type Stop is Data:
  Why{text: String}
  Want{at: Nat, key: hash.Hash}
  Lack{at: Nat, t: U32}
  Stall{at: Nat, t: U32, ran: nanobend.Ran, e: Exec, then: Then}
  Hold{at: Nat, w: Pause, turns: Nat}
  Wants{at: Nat, k: Rest}
  Unread{n: word.U64, v: vm.Vm}

# What a step does after an engine's run: a call's end (of a step, or of the
# Tx's first call, before its loop), or an Inst's end (then the step calls the
# main that asked).
type Then is Data:
  ThenCall{}
  ThenFirst{}
  ThenInst{addr: hash.Hash, coin: word.U64, main: word.U64}

# What goes on once the cell is read: the step again from its start e, the cell
# a map's on the walk of `key` (PMap) or a value in the step's io (PVal), or
# the file of the entry n (PFile); or the engine's run, then the rest of its
# step (PRun).
type Pause is Data:
  PMap{key: hash.Hash, e: Exec}
  PVal{at: Nat, t: U32, e: Exec}
  PRun{t: U32, ran: nanobend.Ran, e: Exec, then: Then}
  PFile{n: word.U64, e: Exec}

# The cell read: a map's (a Node whose sides may be Far, or a Leaf), or a
# value of the type asked (one level, its parts VFar); or a file's text.
type Read is Data:
  ReadMap{node: state.Tree}
  ReadVal{v: nanobend.Val}
  ReadFile{r: vm.Read}

# A Tx that waits for a cell: what Tx.resume goes on with. Anew: its
# account's path met the cell, before it did anything: it is applied anew
# with the cell loaded (by its account's key). Again: its body named a file
# not in memory, the entry n's: it is applied anew with the file read.
type Rest is Data:
  Anew{net: tx.Net, book: vm.Vm, root: state.Tree, t: tx.Tx, high: word.U64, key: hash.Hash}
  Again{net: tx.Net, book: vm.Vm, held: vm.Vm, root: state.Tree, t: tx.Tx, high: word.U64, n: word.U64}
  Rest{
    book: vm.Vm,
    root: state.Tree,
    from: hash.Hash,
    user: state.Entry,
    room: Nat,
    w: Pause,
    turns: Nat
  }

# Constants
# ---------

# What the node's own steps cost: a call of a main, an action; Hash per number
# read; a Defn what reaching its file costs. Each covers its step's time on a
# state of a million accounts: a block full of any one step takes under a
# second.
def WORK_CALL() -> Nat:
  2560n

def WORK_INST() -> Nat:
  8192n

def WORK_SEND() -> Nat:
  16n

# Each node of the map that a walk of the node meets, beside its cell's read:
# taking its bit's 8 signs (the C's NODE_WORK, SPEC 6).
def WORK_NODE() -> Nat:
  512n

# A Tx's least work and room, in cells (SPEC 7, valid): its account's walk and
# its set, whatever the map is.
def LEAST_WORK() -> Nat:
  4194304n

def LEAST_ROOM() -> Nat:
  64n

def WORK_HASH() -> Nat:
  23n

# The cells that a hand makes for a main's argument.
def CALL_CELLS() -> Nat:
  7n

# Exec
# ----

def Exec.heat(e: Exec) -> nanobend.Heat:
  match e:
    case Exec{book, root, high, heat, code, wait, main, gave, sent}:
      heat

def Exec.heat.put(e: Exec, heat: nanobend.Heat) -> Exec:
  match e:
    case Exec{book, root, high, _, code, wait, main, gave, sent}:
      Exec{book, root, high, heat, code, wait, main, gave, sent}

def Exec.work(e: Exec) -> Nat:
  nanobend.Heat.left(Exec.heat(e))

def Exec.cells(e: Exec) -> Nat:
  nanobend.Heat.cells(Exec.heat(e))

def Exec.born(+e: Exec, more: Nat) -> Exec:
  Exec.heat.put(e, nanobend.Heat.hand(Exec.heat(e), more))

def Exec.left(+e: Exec, work: Nat) -> Exec:
  Exec.heat.put(e, nanobend.Heat.left.put(Exec.heat(e), work))

def Exec.pay(+e: Exec, +work: Nat) -> Result<&2, &2, Stop, Exec>:
  +left = Exec.work(e)
  Bool.pick(
    Result<&2, &2, Stop, Exec>,
    Nat.is_le(work, left),
    Done{Exec.left(e, Nat.sub(left, work))},
    Fail{Why{"out of work"}}
  )

def Exec.give(e: Exec, v: nanobend.Val) -> Exec:
  match e:
    case Exec{book, root, high, heat, code, wait, main, _, sent}:
      Exec{book, root, high, heat, code, wait, main, v, sent}

def Exec.root(e: Exec, root: state.Tree) -> Exec:
  match e:
    case Exec{book, _, high, heat, code, wait, main, gave, sent}:
      Exec{book, root, high, heat, code, wait, main, gave, sent}

# A run that met a far value stops (Halt) with what it goes on from.
def Exec.run.go(e: Exec, r: Result<&2, &2, nanobend.Ran, nanobend.Run>, then: Then) ->
  Result<&2, &2, Stop, Exec>:
  match r:
    case Fail{nanobend.Miss{+at, +t, s, ks, +mg, +mf}}:
      Fail{Stall{at, t, nanobend.Miss{at, t, s, ks, mg, mf}, e, then}}
    case Fail{ran}:
      Fail{Why{nanobend.Ran.why(ran)}}
    case Done{nanobend.Run{gave, heat}}:
      Done{Exec.give(Exec.heat.put(e, heat), gave)}

def Exec.run(+e: Exec, f: nanobend.Fun, arg: nanobend.Val, then: Then) ->
  Result<&2, &2, Stop, Exec>:
  Exec.run.go(e, nanobend.Fun.call(f, arg, Exec.heat(e)), then)

def Exec.book(e: Exec) -> nanobend.Book:
  match e:
    case Exec{book, root, high, heat, code, wait, main, gave, sent}:
      vm.Vm.book(book)

def Exec.vm(e: Exec) -> vm.Vm:
  match e:
    case Exec{book, root, high, heat, code, wait, main, gave, sent}:
      book

def Exec.vm.put(e: Exec, v: vm.Vm) -> Exec:
  match e:
    case Exec{_, root, high, heat, code, wait, main, gave, sent}:
      Exec{v, root, high, heat, code, wait, main, gave, sent}

def Exec.calls(e: Exec) -> List<&2, Call>:
  match e:
    case Exec{book, root, high, heat, code, wait, main, gave, sent}:
      wait

def Call.code(wait: List<&2, Call>, +book: nanobend.Book, main: nanobend.Fun) ->
  nanobend.Fun:
  match wait:
    case Call{self, from, n, coin, stat} <> _ <> _:
      nanobend.Def.fun(nanobend.Book.def(book, nanobend.Book.find(book, n)))
    case _:
      main

def Exec.call.code(+e: Exec) -> nanobend.Fun:
  match e:
    case Exec{book, root, high, heat, code, wait, main, gave, sent}:
      Call.code(wait, Exec.book(e), main)

# (stat, from, coin, height, argm). Its CALL_CELLS pairs are born from `at` on
# in the C's order (exec_call): the hash's 3; (height, argm), (coin, ..); (from,
# ..), (stat, ..).
def Call.arg(wait: List<&2, Call>, +at: Nat, rest: nanobend.Val) ->
  nanobend.Val:
  match wait:
    case Call{self, from, n, coin, stat} <> _:
      v = vm.Val.pair(5n+at, vm.Hash.val(from, at), rest)
      vm.Val.pair(6n+at, stat, v)
    case _:
      nanobend.VOne{}

def Exec.call.arg(e: Exec) -> nanobend.Val:
  match e:
    case Exec{book, root, high, heat, code, wait, main, gave, sent}:
      +at = nanobend.Heat.cells(heat)
      v = vm.Val.pair(3n+at, nanobend.VNum{high}, gave)
      Call.arg(wait, at, vm.Val.pair(4n+at, nanobend.VNum{sent}, v))

def Exec.call.end(e: Exec) -> Exec:
  match e:
    case Exec{book, root, high, heat, code, wait, main, gave, _}:
      Exec{book, root, high, heat, code, wait, main, gave, word.U64.zero()}

def Exec.call.go(+e: Exec, then: Then) -> Result<&2, &2, Stop, Exec>:
  arg = Exec.call.arg(e)
  Exec.run(Exec.born(e, CALL_CELLS()), Exec.call.code(e), arg, then)

def Exec.must(e: Exec, ok: Bool, why: String) -> Result<&2, &2, Stop, Exec>:
  Bool.pick(Result<&2, &2, Stop, Exec>, ok, Done{e}, Fail{Why{why}})

def Exec.why(what: String, r: Result<&2, &2, Stop, Exec>) ->
  Result<&2, &2, Stop, Exec>:
  match r:
    case Fail{Why{why}}:
      Fail{Why{what ++ why}}
    case Fail{stop}:
      Fail{stop}
    case Done{e}:
      Done{e}

# Reach
# -----

# What reaching a file of `size` bytes costs: REACH_BYTE a byte of its text,
# and REACH_WORK (nanobend.bend). The sum adds 2^18 last: Nat.add counts down
# its first number, and the laws' checker never counts 2^18 down.
def Reach.price(+size: Nat) -> Nat:
  Nat.add(Nat.mul(nanobend.REACH_BYTE(), size), nanobend.REACH_WORK())

# A reach's steps: the file of the entry n reached (Find); a file read, whose
# first entry is `from`, loaded once those it names are reached (Load); a file
# the Book holds, reached once those it names are (Mark).
type Job is Data:
  Find{n: word.U64}
  Load{from: word.U64, text: String, size: Nat, names: List<&2, word.U64>}
  Mark{from: word.U64}

# A reach going on: the Vm, the work left, the steps left.
type Reaching is Data:
  Reaching{v: vm.Vm, left: Nat, jobs: List<&2, Job>}

# A reach done: the Vm and the work left.
type Reached is Data:
  Reached{v: vm.Vm, left: Nat}

def Jobs.finds(ns: List<&2, word.U64>, rest: List<&2, Job>) -> List<&2, Job>:
  match ns:
    case Nil{}:
      rest
    case n <> ns:
      Find{n} <> Jobs.finds(ns, rest)

# Of the numbers ns, those under len (the chain's Book's length: past it the
# load refuses).
def Names.under(ns: List<&2, word.U64>, +len: word.U64) -> List<&2, word.U64>:
  match ns:
    case Nil{}:
      Nil{}
    case +n <> ns:
      +rest = Names.under(ns, len)
      Bool.pick(List<&2, word.U64>, word.U64.is_lt(n, len), n <> rest, rest)

def Reach.pay(+left: Nat, +price: Nat) -> Result<&2, &2, Stop, Nat>:
  Bool.pick(
    Result<&2, &2, Stop, Nat>,
    Nat.is_le(price, left),
    Done{Nat.sub(left, price)},
    Fail{Why{"out of work"}}
  )

def Reach.held.pay(
  v: vm.Vm, +from: word.U64, +size: Nat, names: List<&2, word.U64>, +left: Nat, jobs: List<&2, Job>
) -> Result<&2, &2, Stop, Reaching>:
  do Result<&2, &2, Stop, Reaching>:
    left : Nat <- Reach.pay(left, Reach.price(size))
    return Reaching{v, left, Jobs.finds(names, Mark{from} <> jobs)}

# A file the Book holds (h, its record): paid for and its names reached,
# unless the Tx at hand reached it.
def Reach.held(+v: vm.Vm, +left: Nat, h: vm.Held, +jobs: List<&2, Job>) ->
  Result<&2, &2, Stop, Reaching>:
  match h:
    case vm.Held{+from, +size, names}:
      word.Bool.if(
        Result<&2, &2, Stop, Reaching>,
        vm.Vm.reached(v, from),
        u => Done{Reaching{v, left, jobs}},
        u => Reach.held.pay(v, from, size, names, left, jobs)
      )

# A file the Book does not hold: the driver reads it for the Tx (Unread), then it
# is paid for, its names reached, and it is loaded.
def Reach.read(
  +v: vm.Vm, +left: Nat, +n: word.U64, jobs: List<&2, Job>, r: Maybe<&2, vm.Read>
) -> Result<&2, &2, Stop, Reaching>:
  match r:
    case None{}:
      Fail{Unread{n, v}}
    case Some{vm.Read{m, +from, text}}:
      +src = nanobend.String.cut(text)
      +size = String.length(src)
      +names = Names.under(nanobend.Book.names(src), vm.Vm.len(v))
      do Result<&2, &2, Stop, Reaching>:
        left : Nat <- Reach.pay(left, Reach.price(size))
        return Reaching{v, left, Jobs.finds(names, Load{from, src, size, names} <> jobs)}

def Reach.find(+v: vm.Vm, +left: Nat, +n: word.U64, +jobs: List<&2, Job>) ->
  Result<&2, &2, Stop, Reaching>:
  +len = vm.Vm.len(v)
  +i = nanobend.Book.find(vm.Vm.book(v), n)
  word.Bool.if(
    Result<&2, &2, Stop, Reaching>,
    word.U64.is_le(len, n),
    u => Fail{Why{"the Book has no such entry"}},
    u => word.Bool.if(
      Result<&2, &2, Stop, Reaching>,
      word.U64.is_lt(n, vm.BASE()),
      u => Done{Reaching{v, left, jobs}},
      u => word.Bool.if(
        Result<&2, &2, Stop, Reaching>,
        U32.is_eq(i, nanobend.ABSENT()),
        u => Reach.read(v, left, n, jobs, vm.Vm.read(v, n)),
        u => Reach.held(v, left, vm.Vm.held(v, i), jobs)
      )
    )
  )

def Reach.loaded(
  r: Result<&2, &2, String, nanobend.Book>, v: vm.Vm, +i: U32, +from: word.U64,
  +size: Nat, names: List<&2, word.U64>, +left: Nat, jobs: List<&2, Job>
) -> Result<&2, &2, Stop, Reaching>:
  match r:
    case Fail{why}:
      Fail{Why{why}}
    case Done{+next}:
      Done{Reaching{vm.Vm.hold(v, next, i, from, size, names), left, jobs}}

def Reach.step(s: Reaching) -> Result<&2, &2, Stop, Reaching>:
  match s:
    case Reaching{v, left, Find{n} <> jobs}:
      Reach.find(v, left, n, jobs)
    case Reaching{+v, left, Load{+from, src, size, names} <> jobs}:
      +book = vm.Vm.book(v)
      +i = nanobend.Book.size(book)
      Reach.loaded(nanobend.Book.load(book, src, from), v, i, from, size, names, left, jobs)
    case Reaching{v, left, Mark{from} <> jobs}:
      Done{Reaching{vm.Vm.reach(v, from), left, jobs}}
    case s:
      Done{s}

# A reach's steps, each paying REACH_WORK or more, or taking a step away: k,
# the work left and the steps, bounds them.
def Reach.go(k: Nat, s: Reaching) -> Result<&2, &2, Stop, Reached>:
  match k s:
    case 0n s:
      Fail{Why{"out of work"}}
    case 1n+k Reaching{v, left, Nil{}}:
      Done{Reached{v, left}}
    case 1n+k s:
      Result.bind(&2, &2, Stop, Reaching, Reached, Reach.step(s), s => Reach.go(k, s))

# The Vm with the files of the entries ns reached for the Tx at hand, and the
# work left: each file once a Tx, paid before it loads (the C's book_reach),
# with each file it names; Unread if one is not in memory.
def Reach.all(+v: vm.Vm, +left: Nat, +ns: List<&2, word.U64>) ->
  Result<&2, &2, Stop, Reached>:
  k = Nat.add(Nat.add(2n, left), List.length(&2, word.U64, ns))
  Reach.go(k, Reaching{v, left, Jobs.finds(ns, Nil{})})

def Exec.reached(e: Exec, r: Result<&2, &2, Stop, Reached>) -> Result<&2, &2, Stop, Exec>:
  match r:
    case Fail{s}:
      Fail{s}
    case Done{Reached{v, left}}:
      Done{Exec.left(Exec.vm.put(e, v), left)}

# e with the files of the entries ns reached.
def Exec.reach.all(+e: Exec, ns: List<&2, word.U64>) -> Result<&2, &2, Stop, Exec>:
  Exec.reached(e, Reach.all(Exec.vm(e), Exec.work(e), ns))

# e with the file of the entry n reached.
def Exec.reach(+e: Exec, n: word.U64) -> Result<&2, &2, Stop, Exec>:
  Exec.reach.all(e, [n])

def Exec.pay.many(+e: Exec, +price: Nat, +many: Nat) ->
  Result<&2, &2, Stop, Exec>:
  word.Bool.if(
    Result<&2, &2, Stop, Exec>,
    Nat.is_le(many, Nat.div(Exec.work(e), price)),
    u => Exec.pay(e, Nat.mul(many, price)),
    u => Fail{Why{"out of work"}}
  )

def Data.numbs(v: nanobend.Val) -> List<&2, word.U64>:
  match v:
    case nanobend.VInj{_, True{}, nanobend.VTup{_, nanobend.VNum{n}, v}}:
      n <> Data.numbs(v)
    case _:
      Nil{}

def Data.put(numbs: List<&2, word.U64>, rest: bytes.Bytes) -> bytes.Bytes:
  match numbs:
    case Nil{}:
      rest
    case n <> numbs:
      bytes.Bytes.put_u64(n, Data.put(numbs, rest))

def Data.bytes(numbs: List<&2, word.U64>, b: bytes.Bytes) -> bytes.Bytes:
  bytes.Bytes.push(b, Data.put(numbs, bytes.BNil{}))

def Bytes.text(b: bytes.Bytes) -> String:
  match b:
    case bytes.BNil{}:
      SNil{}
    case bytes.BCon{h, t}:
      SCon{Chr{word.Byte.to_u32(h)}, Bytes.text(t)}

def Hash.numbs(h: hash.Hash) -> List<&2, word.U64>:
  match h:
    case hash.Hash{a, b, c, d}:
      [a, b, c, d]

# An action's answer: its pairs are born by hand (the C's data_val), a cell a
# number.
def Exec.answer(+e: Exec, +numbs: List<&2, word.U64>) -> Exec:
  v = vm.Data.val(numbs, Exec.cells(e))
  Exec.give(Exec.born(e, List.length(&2, word.U64, numbs)), v)

# Whether all of v is in memory; else Lack at its first far part.
def Val.near(v: nanobend.Val) -> Result<&2, &2, Stop, Unit>:
  match v:
    case nanobend.VFar{at, t}:
      Fail{Lack{at, t}}
    case nanobend.VTup{c, a, b}:
      Result.bind(&2, &2, Stop, Unit, Unit, Val.near(a), u => Val.near(b))
    case nanobend.VInj{c, x, a}:
      Val.near(a)
    case nanobend.VRow{n, bits, a}:
      Val.near(a)
    case _:
      Done{Unit{}}

# The first n parts of v's pairs, and the rest; Lack at a far pair.
def Val.parts(n: Nat, v: nanobend.Val) -> Result<&2, &2, Stop, List<&2, nanobend.Val>>:
  match n v:
    case 1n+n nanobend.VTup{_, a, v}:
      do Result<&2, &2, Stop, List<&2, nanobend.Val>>:
        vs : List<&2, nanobend.Val> <- Val.parts(n, v)
        return a <> vs
    case 1n+n nanobend.VFar{at, t}:
      Fail{Lack{at, t}}
    case _ v:
      Done{[v]}

# Every VFar{at} in v replaced by `cell`, that cell read.
def Val.load(v: nanobend.Val, +at: Nat, +cell: nanobend.Val) -> nanobend.Val:
  match v:
    case nanobend.VFar{+b, t}:
      Bool.pick(nanobend.Val, Nat.is_eq(at, b), cell, nanobend.VFar{b, t})
    case nanobend.VTup{c, a, b}:
      nanobend.VTup{c, Val.load(a, at, cell), Val.load(b, at, cell)}
    case nanobend.VInj{c, x, a}:
      nanobend.VInj{c, x, Val.load(a, at, cell)}
    case nanobend.VRow{n, bits, a}:
      nanobend.VRow{n, bits, Val.load(a, at, cell)}
    case v:
      v

# v with the cells cs read in, the last read the last in.
def Cells.load(v: nanobend.Val, cs: List<&2, vm.Got>) -> nanobend.Val:
  match cs:
    case Nil{}:
      v
    case vm.Cell{+at, c} <> cs:
      Val.load(Cells.load(v, cs), at, c)
    case vm.File{r} <> cs:
      Cells.load(v, cs)

def Exec.defn.put(e: Exec, book: vm.Vm, more: Nat) -> Exec:
  match e:
    case Exec{_, root, high, heat, code, wait, main, gave, sent}:
      code = Nat.add(code, more)
      Exec{book, root, high, heat, code, wait, main, gave, sent}

# The Defn's file loaded: kept (vm.Vm.keep), its entries the chain's Book's
# next numbers from `from` on; it pays cells for the bytes that the Book's
# files keep of it (vm.Defn.cells) and answers its first number.
def Exec.defn.end(
  +e: Exec, +src: String, +from: word.U64, names: List<&2, word.U64>,
  +i: U32, r: Result<&2, &2, String, nanobend.Book>
) -> Result<&2, &2, Stop, Exec>:
  match r:
    case Fail{why}:
      Fail{Why{"Defn: " ++ why}}
    case Done{+next}:
      +k = U32.to_nat((nanobend.Book.size(next) - i : U32))
      +size = String.length(src)
      v = vm.Vm.hold(Exec.vm(e), next, i, from, size, names)
      v = vm.Vm.keep(v, size, from, k, src)
      more = vm.Defn.cells(size, k)
      Done{Exec.answer(Exec.defn.put(e, v, more), [from])}

def Exec.defn.load(+e: Exec, +src: String, +from: word.U64, names: List<&2, word.U64>) ->
  Result<&2, &2, Stop, Exec>:
  +was = Exec.book(e)
  i = nanobend.Book.size(was)
  Exec.defn.end(e, src, from, names, i, nanobend.Book.load(was, src, from))

# The file's text is its bytes before the first zero (a C string). The files
# it names are reached first, then it is loaded and kept, even with no entry.
def Exec.defn.go(+e: Exec, numbs: List<&2, word.U64>) ->
  Result<&2, &2, Stop, Exec>:
  +src = nanobend.String.cut(Bytes.text(Data.bytes(numbs, bytes.BNil{})))
  +from = vm.Vm.len(Exec.vm(e))
  +names = Names.under(nanobend.Book.names(src), from)
  do Result<&2, &2, Stop, Exec>:
    e : Exec <- Exec.reach.all(e, names)
    Exec.defn.load(e, src, from, names)

# Defn pays what reaching its file costs: REACH_WORK, then 8 times REACH_BYTE a
# number.
def Exec.defn.near(e: Exec, code: nanobend.Val) -> Result<&2, &2, Stop, Exec>:
  +numbs = Data.numbs(code)
  +many = List.length(&2, word.U64, numbs)
  each = Nat.mul(8n, nanobend.REACH_BYTE())
  do Result<&2, &2, Stop, Exec>:
    e : Exec <- Exec.pay(e, nanobend.REACH_WORK())
    e : Exec <- Exec.pay.many(e, each, many)
    Exec.defn.go(e, numbs)

def Exec.defn(e: Exec, +code: nanobend.Val) -> Result<&2, &2, Stop, Exec>:
  do Result<&2, &2, Stop, Exec>:
    u : Unit <- Val.near(code)
    Exec.defn.near(e, code)

def Exec.tree(e: Exec) -> state.Tree:
  match e:
    case Exec{book, root, high, heat, code, wait, main, gave, sent}:
      root

# What a walk that met `nodes` nodes and hashed `keys` keys counts beside
# its reads: WORK_NODE a node, and a key as Hash counts 4 numbers.
def Walk.work(nodes: Nat, keys: Nat) -> Nat:
  Nat.add(Nat.mul(nodes, WORK_NODE()), Nat.mul(keys, Nat.mul(4n, WORK_HASH())))

def Exec.walk.end(+e: Exec, more: Nat, t: nanobend.Toll) -> Result<&2, &2, Stop, Exec>:
  match t:
    case nanobend.Toll{work, seen}:
      e = Exec.heat.put(e, nanobend.Heat.seen.put(Exec.heat(e), seen))
      Exec.pay(e, Nat.add(work, more))

# e after a walk of the map that met `nodes` nodes and read the old cells
# `reads`, by their pages: paid at once from the work left, or out of work (the
# C's keep_pay: no page is read that the work left does not cover).
def Exec.walk(+e: Exec, more: Nat, reads: List<&2, Nat>) -> Result<&2, &2, Stop, Exec>:
  seen = nanobend.Heat.seen(Exec.heat(e))
  Exec.walk.end(e, more, nanobend.Seen.reads(reads, seen, 0n))

def Exec.near.if(
  key: hash.Hash, far: Maybe<&2, Nat>, go: Unit -> Result<&2, &2, Stop, Exec>
) -> Result<&2, &2, Stop, Exec>:
  match far:
    case None{}:
      go(Unit{})
    case Some{at}:
      Fail{Want{at, key}}

# The walk of addr's key, if all of it is in memory; else Want, nothing done.
def Exec.near(+e: Exec, +addr: hash.Hash, go: Unit -> Result<&2, &2, Stop, Exec>) ->
  Result<&2, &2, Stop, Exec>:
  +key = state.Hash.key(addr)
  Exec.near.if(key, state.Tree.wants(Exec.tree(e), key), go)

# e after a read of the entry at addr (the C's state_get): one walk.
def Exec.get(+e: Exec, +addr: hash.Hash) -> Result<&2, &2, Stop, Exec>:
  +root = Exec.tree(e)
  reads = state.State.get.reads(root, addr)
  Exec.near(e, addr, u => Exec.walk(e, Walk.work(state.State.get.met(root, addr), 1n), reads))

# The C's state_put: two walks, and the cells that the put's hand made.
def Exec.put(+e: Exec, +addr: hash.Hash, +entry: state.Entry) -> Result<&2, &2, Stop, Exec>:
  +root = Exec.tree(e)
  reads = state.State.set.reads(root, addr)
  more = Walk.work(state.State.set.met(root, addr), state.State.set.hashed(root, addr))
  Exec.near(e, addr, u =>
    do Result<&2, &2, Stop, Exec>:
      e : Exec <- Exec.walk(e, more, reads)
      e : Exec = Exec.born(e, state.State.set.cells(root, addr, entry))
      return Exec.root(e, state.State.set(root, addr, entry))
  )

# The contract at addr leaves a Busy (the C's send): as a put of the Busy.
def Exec.take(e: Exec, addr: hash.Hash) -> Result<&2, &2, Stop, Exec>:
  Exec.put(e, addr, state.Busy{})

def Call.self(wait: List<&2, Call>) -> hash.Hash:
  match wait:
    case Call{self, from, n, coin, stat} <> _:
      self
    case _:
      vm.Val.hash(nanobend.VOne{})

def Exec.self(e: Exec) -> hash.Hash:
  Call.self(Exec.calls(e))

def Exec.inst.fits(
  book: nanobend.Book, d: nanobend.Def, stat: Maybe<&2, U32>
) -> Bool:
  match stat:
    case None{}:
      False{}
    case Some{stat}:
      vm.Def.init(book, d, stat)

def Exec.inst.free(at: Maybe<&2, state.Entry>) -> Bool:
  match at:
    case Some{state.Cont{coin, main, stat}}:
      False{}
    case Some{state.Busy{}}:
      False{}
    case Some{state.Cold{coin, main, w}}:
      False{}
    case _:
      True{}

def Exec.inst.coin(at: Maybe<&2, state.Entry>) -> word.U64:
  match at:
    case Some{state.User{key, coin}}:
      coin
    case _:
      word.U64.zero()

def Exec.gave(e: Exec) -> nanobend.Val:
  match e:
    case Exec{book, root, high, heat, code, wait, main, gave, sent}:
      gave

def Exec.inst.end(+e: Exec, +addr: hash.Hash, coin: word.U64, main: word.U64) ->
  Result<&2, &2, Stop, Exec>:
  stat = {state.Cont{coin, main, Exec.gave(e)} : state.Entry}
  do Result<&2, &2, Stop, Exec>:
    e : Exec <- Exec.put(e, addr, stat)
    return Exec.answer(e, Hash.numbs(addr))

# What a step does after an engine's run that gave r.
def Exec.after(r: Result<&2, &2, Stop, Exec>, then: Then) -> Result<&2, &2, Stop, Exec>:
  match then:
    case ThenInst{+addr, coin, main}:
      do Result<&2, &2, Stop, Exec>:
        e : Exec <- Exec.why("Inst: ", r)
        Exec.inst.end(e, addr, coin, main)
    case _:
      do Result<&2, &2, Stop, Exec>:
        e : Exec <- r
        return Exec.call.end(e)

# The call at the head runs its main. Its main's file was reached when the call
# was made (a Send reaches the contract's main before it pushes the call; the
# Tx's first call runs the body), so a call stops for no file.
def Exec.call(+e: Exec, +then: Then) -> Result<&2, &2, Stop, Exec>:
  do Result<&2, &2, Stop, Exec>:
    e : Exec <- Exec.pay(e, WORK_CALL())
    Exec.after(Exec.call.go(e, then), then)

# The rest of a step after a run that gave r: after an Inst's, the main that
# asked is called.
def Exec.finish(r: Result<&2, &2, Stop, Exec>, +then: Then) -> Result<&2, &2, Stop, Exec>:
  match then:
    case ThenInst{addr, coin, main}:
      do Result<&2, &2, Stop, Exec>:
        e : Exec <- Exec.after(r, ThenInst{addr, coin, main})
        Exec.call(e, ThenCall{})
    case then:
      Exec.after(r, then)

# The entry n's definition, its file reached.
def Exec.def(+e: Exec, +n: word.U64) -> nanobend.Def:
  +book = Exec.book(e)
  nanobend.Book.def(book, nanobend.Book.find(book, n))

def Exec.inst.made(
  +e: Exec, +main: word.U64, +init: word.U64, salt: word.U64, argm: nanobend.Val
) -> Result<&2, &2, Stop, Exec>:
  +book = Exec.book(e)
  +d = Exec.def(e, init)
  stat = vm.Def.main(True{}, book, Exec.def(e, main))
  fits = Exec.inst.fits(book, d, stat)
  +addr = hash.Hash.with(Exec.self(e), salt)
  +at = state.State.get(Exec.tree(e), addr)
  fun = nanobend.Def.fun(d)
  +then = {ThenInst{addr, Exec.inst.coin(at), main} : Then}
  do Result<&2, &2, Stop, Exec>:
    e : Exec <- Exec.must(e, fits, "Inst: not a main and the init of its state")
    e : Exec <- Exec.get(e, addr)
    e : Exec <- Exec.must(e, Exec.inst.free(at), "Inst: the address is taken")
    Exec.after(Exec.run(e, fun, argm, then), then)

# The main's file and the init's are reached first (the C's exec_inst).
def Exec.inst.go(
  +e: Exec, +main: word.U64, +init: word.U64, salt: word.U64, argm: nanobend.Val
) -> Result<&2, &2, Stop, Exec>:
  do Result<&2, &2, Stop, Exec>:
    e : Exec <- Exec.pay(e, WORK_INST())
    e : Exec <- Exec.why("Inst: ", Exec.reach(e, main))
    e : Exec <- Exec.why("Inst: ", Exec.reach(e, init))
    Exec.inst.made(e, main, init, salt, argm)

def Exec.inst.of(e: Exec, parts: Result<&2, &2, Stop, List<&2, nanobend.Val>>) ->
  Result<&2, &2, Stop, Exec>:
  match parts:
    case Fail{s}:
      Fail{s}
    case Done{main <> init <> salt <> argm <> Nil{}}:
      main = nanobend.Val.numb(main)
      init = nanobend.Val.numb(init)
      salt = nanobend.Val.numb(salt)
      Exec.inst.go(e, main, init, salt, argm)
    case _:
      Fail{Why{"Inst: no such action"}}

# Inst: (main, init, salt, argm). An account already at the address came of
# Sends to it: the contract takes its coin.
def Exec.inst(e: Exec, v: nanobend.Val) -> Result<&2, &2, Stop, Exec>:
  Exec.inst.of(e, Val.parts(3n, v))

def Exec.wait(e: Exec, wait: List<&2, Call>) -> Exec:
  match e:
    case Exec{book, root, high, heat, code, _, main, gave, sent}:
      Exec{book, root, high, heat, code, wait, main, gave, sent}

def Exec.send.from(self: Maybe<&2, state.Entry>, +coin: word.U64) ->
  Maybe<&2, state.Entry>:
  match self:
    case Some{state.User{key, +have}}:
      Bool.pick(
        Maybe<&2, state.Entry>,
        word.U64.is_lt(have, coin),
        None{},
        Some{state.User{key, word.U64.sub(have, coin)}}
      )
    case _:
      None{}

def Exec.send.put(+e: Exec, +self: hash.Hash, left: Maybe<&2, state.Entry>) ->
  Result<&2, &2, Stop, Exec>:
  match left:
    case None{}:
      Fail{Why{"Send: not enough coin"}}
    case Some{left}:
      Exec.put(e, self, left)

def Exec.send.take.go(+e: Exec, +coin: word.U64, wait: List<&2, Call>) ->
  Result<&2, &2, Stop, Exec>:
  match wait:
    case Call{+self, from, n, _, stat} <> Nil{}:
      at = state.State.get(Exec.tree(e), self)
      do Result<&2, &2, Stop, Exec>:
        e : Exec <- Exec.get(e, self)
        Exec.send.put(e, self, Exec.send.from(at, coin))
    case Call{self, from, n, +have, stat} <> wait:
      left = word.U64.sub(have, coin)
      Bool.pick(
        Result<&2, &2, Stop, Exec>,
        word.U64.is_lt(have, coin),
        Fail{Why{"Send: not enough coin"}},
        Done{Exec.wait(e, Call{self, from, n, left, stat} <> wait)}
      )
    case _:
      Fail{Why{"Send: not enough coin"}}

# The sender: the Tx's account if its main is the only one waiting, else the
# contract whose main waits last.
def Exec.send.take(+e: Exec, coin: word.U64) -> Result<&2, &2, Stop, Exec>:
  Exec.send.take.go(e, coin, Exec.calls(e))

# The contract entered is Busy; its main waits last, and is called next with the
# coin and argm.
def Exec.send.into(e: Exec, coin: word.U64, argm: nanobend.Val, into: Call) ->
  Exec:
  match e:
    case Exec{book, root, high, heat, code, wait, main, gave, sent}:
      Exec{book, root, high, heat, code, into <> wait, main, argm, coin}

def Exec.send.in(
  e: Exec,
  +addr: hash.Hash,
  coin: word.U64,
  argm: nanobend.Val,
  into: Call
) -> Result<&2, &2, Stop, Exec>:
  do Result<&2, &2, Stop, Exec>:
    e : Exec <- Exec.take(e, addr)
    return Exec.send.into(e, coin, argm, into)

def Exec.send.cont(
  +e: Exec, +addr: hash.Hash, coin: word.U64, argm: nanobend.Val, have: word.U64,
  n: word.U64, stat: nanobend.Val
) -> Result<&2, &2, Stop, Exec>:
  into = {Call{addr, Exec.self(e), n, have, stat} : Call}
  Exec.send.in(e, addr, coin, argm, into)

# A Cold contract's state, read from its word by its main's state type (its
# main's file reached), with the cells read in for the Tx (vm.Got.Cell).
def Exec.stat(+e: Exec, +n: word.U64, w: word.U64) -> nanobend.Val:
  +book = Exec.book(e)
  t = Maybe.default(&2, U32, vm.Def.main(True{}, book, Exec.def(e, n)), 0)
  Cells.load(disk.Disk.part(book, t, w), vm.Vm.reads(Exec.vm(e)))

def Exec.send.give(
  +e: Exec,
  +addr: hash.Hash,
  +coin: word.U64,
  argm: nanobend.Val,
  to: Maybe<&2, state.Entry>
) -> Result<&2, &2, Stop, Exec>:
  match to:
    case None{}:
      do Result<&2, &2, Stop, Exec>:
        e : Exec <- Exec.put(e, addr, state.User{addr, coin})
        return Exec.answer(e, [])
    case Some{state.User{key, have}}:
      have = word.U64.add(have, coin)
      do Result<&2, &2, Stop, Exec>:
        e : Exec <- Exec.put(e, addr, state.User{key, have})
        return Exec.answer(e, [])
    case Some{state.Cont{have, +n, stat}}:
      do Result<&2, &2, Stop, Exec>:
        e : Exec <- Exec.reach(e, n)
        Exec.send.cont(e, addr, coin, argm, word.U64.add(have, coin), n, stat)
    case Some{state.Cold{have, +n, w}}:
      do Result<&2, &2, Stop, Exec>:
        +e : Exec <- Exec.reach(e, n)
        Exec.send.cont(e, addr, coin, argm, word.U64.add(have, coin), n, Exec.stat(e, n, w))
    case Some{state.Busy{}}:
      Fail{Why{"Send: the contract is waiting"}}

def Exec.send.to(
  +e: Exec, +addr: hash.Hash, coin: word.U64, argm: nanobend.Val
) -> Result<&2, &2, Stop, Exec>:
  to = state.State.get(Exec.tree(e), addr)
  do Result<&2, &2, Stop, Exec>:
    e : Exec <- Exec.get(e, addr)
    Exec.send.give(e, addr, coin, argm, to)

def Exec.send.go(
  e: Exec, +addr: hash.Hash, +coin: word.U64, argm: nanobend.Val
) -> Result<&2, &2, Stop, Exec>:
  do Result<&2, &2, Stop, Exec>:
    e : Exec <- Exec.pay(e, WORK_SEND())
    e : Exec <- Exec.send.take(e, coin)
    Exec.send.to(e, addr, coin, argm)

def Exec.send.of(e: Exec, parts: Result<&2, &2, Stop, List<&2, nanobend.Val>>) ->
  Result<&2, &2, Stop, Exec>:
  match parts:
    case Fail{s}:
      Fail{s}
    case Done{+addr <> coin <> argm <> Nil{}}:
      do Result<&2, &2, Stop, Exec>:
        u : Unit <- Val.near(addr)
        Exec.send.go(e, vm.Val.hash(addr), nanobend.Val.numb(coin), argm)
    case _:
      Fail{Why{"Send: no such action"}}

# Send: (addr, coin, argm). To a contract: its main is called next, and the
# answer comes when it is Done.
def Exec.send(e: Exec, v: nanobend.Val) -> Result<&2, &2, Stop, Exec>:
  Exec.send.of(e, Val.parts(2n, v))

def Exec.hash.near(e: Exec, data: nanobend.Val) -> Result<&2, &2, Stop, Exec>:
  +numbs = Data.numbs(data)
  many = List.length(&2, word.U64, numbs)
  h = hash.Hash.of(Data.bytes(numbs, bytes.BNil{}))
  do Result<&2, &2, Stop, Exec>:
    e : Exec <- Exec.pay.many(e, WORK_HASH(), many)
    return Exec.answer(e, Hash.numbs(h))

def Exec.hash(e: Exec, +data: nanobend.Val) -> Result<&2, &2, Stop, Exec>:
  do Result<&2, &2, Stop, Exec>:
    u : Unit <- Val.near(data)
    Exec.hash.near(e, data)

# `way`: the signs + that the action is under. What the step gave is its answer,
# or the argm of the main to call.
def Exec.actn(actn: nanobend.Val, e: Exec, way: Nat) ->
  Result<&2, &2, Stop, Exec>:
  match actn way:
    case nanobend.VInj{_, False{}, v} 0n:
      Exec.defn(e, v)
    case nanobend.VInj{_, False{}, v} 1n:
      Exec.inst(e, v)
    case nanobend.VInj{_, False{}, v} 2n:
      Exec.send(e, v)
    case nanobend.VInj{_, True{}, v} 2n:
      Exec.hash(e, v)
    case nanobend.VInj{_, True{}, v} way:
      Exec.actn(v, e, 1n+way)
    case nanobend.VFar{at, t} way:
      Fail{Lack{at, t}}
    case _ _:
      Fail{Why{"no such action"}}

# A contract whose checked return type uses the wrapper may read its frame.
# A body and an ordinary contract both use the original action dispatcher.
def Call.balance(+book: nanobend.Book, wait: List<&2, Call>) -> Maybe<&2, word.U64>:
  match wait:
    case Call{_, _, n, coin, _} <> _ <> _:
      action = vm.Def.action(book, nanobend.Book.def(book, nanobend.Book.find(book, n)))
      legacy = U32.is_eq(action, vm.Typ.actn(book))
      Bool.pick(Maybe<&2, word.U64>, legacy, None{}, Some{coin})
    case _:
      None{}

def Exec.select(balance: Maybe<&2, word.U64>, actn: nanobend.Val, e: Exec) ->
  Result<&2, &2, Stop, Exec>:
  match balance actn:
    case None{} a:
      Exec.actn(a, e, 0n)
    case Some{_} nanobend.VInj{_, False{}, a}:
      Exec.actn(a, e, 0n)
    case Some{coin} nanobend.VInj{_, True{}, _}:
      Done{Exec.answer(e, [coin])}
    case Some{_} nanobend.VFar{at, t}:
      Fail{Lack{at, t}}
    case _ _:
      Fail{Why{"no such action"}}

# The mains waiting, the last having left this state.
def Call.keep(wait: List<&2, Call>, stat: nanobend.Val) -> List<&2, Call>:
  match wait:
    case Call{self, from, n, coin, _} <> wait:
      Call{self, from, n, coin, stat} <> wait
    case Nil{}:
      Nil{}

def Exec.keep(+e: Exec, stat: nanobend.Val) -> Exec:
  Exec.wait(e, Call.keep(Exec.calls(e), stat))

def Exec.done.go(
  +e: Exec, stat: nanobend.Val, retr: nanobend.Val, wait: List<&2, Call>
) -> Result<&2, &2, Stop, Exec>:
  match wait:
    case Call{self, from, n, coin, _} <> c <> wait:
      do Result<&2, &2, Stop, Exec>:
        e : Exec <- Exec.put(e, self, state.Cont{coin, n, stat})
        Exec.call(Exec.give(Exec.wait(e, c <> wait), retr), ThenCall{})
    case _:
      Done{Exec.wait(e, Nil{})}

# Done: the body's own main ends the run; a contract's leaves its state, and the
# answer goes to the main that waited.
def Exec.done(+e: Exec, stat: nanobend.Val, retr: nanobend.Val) ->
  Result<&2, &2, Stop, Exec>:
  Exec.done.go(e, stat, retr, Exec.calls(e))

def Exec.step.exec(+e: Exec, actn: nanobend.Val, stat: nanobend.Val) ->
  Result<&2, &2, Stop, Exec>:
  balance = Call.balance(Exec.book(e), Exec.calls(e))
  do Result<&2, &2, Stop, Exec>:
    e : Exec <- Exec.select(balance, actn, Exec.keep(e, stat))
    Exec.call(e, ThenCall{})

def Exec.step.go(e: Exec, io: nanobend.Val) -> Result<&2, &2, Stop, Exec>:
  match io:
    case nanobend.VInj{_, True{}, nanobend.VTup{_, actn, stat}}:
      Exec.step.exec(e, actn, stat)
    case nanobend.VInj{_, False{}, nanobend.VTup{_, stat, retr}}:
      Exec.done(e, stat, retr)
    case nanobend.VInj{_, x, nanobend.VFar{at, t}}:
      Fail{Lack{at, t}}
    case nanobend.VFar{at, t}:
      Fail{Lack{at, t}}
    case _:
      Fail{Why{"no such IO"}}

def Exec.step(+e: Exec) -> Result<&2, &2, Stop, Exec>:
  Exec.step.go(e, Exec.gave(e))

# After a step that gave r, `left` turns left: Done if no main waits, else the
# steps after it (rest); a run that met a far value holds there.
def Exec.loop.next(
  r: Result<&2, &2, Stop, Exec>,
  rest: Exec -> Result<&2, &2, Stop, Exec>,
  left: Nat
) -> Result<&2, &2, Stop, Exec>:
  match r:
    case Fail{Stall{at, t, ran, e, then}}:
      Fail{Hold{at, PRun{t, ran, e, then}, left}}
    case Fail{why}:
      Fail{why}
    case Done{Exec{book, root, high, heat, code, Nil{}, main, gave, sent}}:
      Done{Exec{book, root, high, heat, code, Nil{}, main, gave, sent}}
    case Done{e}:
      rest(e)

# A step from `from` that met a far cell before any run holds at its start, to
# run again once the cell is read.
def Exec.loop.go(
  r: Result<&2, &2, Stop, Exec>,
  rest: Exec -> Result<&2, &2, Stop, Exec>,
  +from: Exec,
  left: Nat
) -> Result<&2, &2, Stop, Exec>:
  match r:
    case Fail{Want{at, key}}:
      Fail{Hold{at, PMap{key, from}, 1n+left}}
    case Fail{Lack{+at, t}}:
      Fail{Hold{at, PVal{at, t, from}, 1n+left}}
    case Fail{Unread{+n, v}}:
      +was = Exec.vm(from)
      Fail{Hold{disk.Disk.nat(n), PFile{n, Exec.vm.put(from, vm.Vm.window(was, v))}, 1n+left}}
    case r:
      Exec.loop.next(r, rest, left)

def Exec.loop(turns: Nat, +e: Exec) -> Result<&2, &2, Stop, Exec>:
  match turns:
    case 0n:
      Fail{Why{"out of work"}}
    case 1n+(+turns):
      Exec.loop.go(Exec.step(e), e => Exec.loop(turns, e), e, turns)

# After the Tx's first call: its loop, `turns` turns; a run that met a far value
# holds there.
def Exec.first(
  r: Result<&2, &2, Stop, Exec>,
  rest: Exec -> Result<&2, &2, Stop, Exec>,
  turns: Nat
) -> Result<&2, &2, Stop, Exec>:
  match r:
    case Fail{Stall{at, t, ran, e, then}}:
      Fail{Hold{at, PRun{t, ran, e, then}, turns}}
    case Fail{why}:
      Fail{why}
    case Done{e}:
      rest(e)

# Tx
# --

def Typ.body.go(+book: nanobend.Book, parts: List<&2, U32>) -> Bool:
  match parts:
    case a <> b <> Nil{}:
      nanobend.Typ.is_top(nanobend.Book.type(book, a))
    case _:
      False{}

# Whether S is a body's state: ⊤ | K, to start from -$.
def Typ.body(+book: nanobend.Book, stat: U32) -> Bool:
  Typ.body.go(book, vm.Typ.parts(nanobend.Book.type(book, stat), True{}))

def Tx.apply.main(+book: nanobend.Book, stat: Maybe<&2, U32>) -> Bool:
  match stat:
    case None{}:
      False{}
    case Some{stat}:
      Typ.body(book, stat)

# The state of a Tx whose body failed: after its fee alone, kept, and the Book
# as it was before the Tx (the C's vm_undo).
def Tx.apply.kept(+book: vm.Vm, why: String, g: state.Grown) -> Land:
  match g:
    case state.Grown{root, end}:
      Land{vm.Vm.tx(vm.Vm.fill.put(book, end)), root, why, 0n}

def Tx.apply.fail(
  +book: vm.Vm, root: state.Tree, from: hash.Hash, user: state.Entry, why: String
) -> Land:
  paid = state.State.set(root, from, user)
  Tx.apply.kept(book, why, state.Tree.kept(paid, vm.Vm.fill(book)))

# The body ran: its state is kept if the Tx's room pays the cells that it adds
# to the Book and those that the keep writes, 16 bytes each; else "out of size".
def Tx.apply.sized(
  +book: vm.Vm,
  root: state.Tree,
  from: hash.Hash,
  user: state.Entry,
  next: vm.Vm,
  +room: Nat,
  +code: Nat,
  work: Nat,
  g: state.Grown
) -> Land:
  match g:
    case state.Grown{tree, +end}:
      +wrote = Nat.sub(end, vm.Vm.fill(book))
      fits = Nat.is_le(code, room) && Nat.is_le(wrote, Nat.sub(room, code))
      word.Bool.if(
        Land,
        fits,
        u => Land{vm.Vm.tx(vm.Vm.fill.put(next, end)), tree, "", work},
        u => Tx.apply.fail(book, root, from, user, "out of size")
      )

def Tx.apply.end(
  +book: vm.Vm,
  root: state.Tree,
  from: hash.Hash,
  user: state.Entry,
  room: Nat,
  r: Result<&2, &2, Stop, Exec>
) -> Result<&2, &2, Stop, Land>:
  match r:
    case Fail{Why{why}}:
      Done{Tx.apply.fail(book, root, from, user, why)}
    case Fail{Hold{at, w, turns}}:
      Fail{Wants{at, Rest{book, root, from, user, room, w, turns}}}
    case Fail{Wants{at, k}}:
      Fail{Wants{at, k}}
    case Fail{_}:
      Done{Tx.apply.fail(book, root, from, user, "a read met the file outside a step")}
    case Done{Exec{
      +next,
      +tree,
      high,
      heat,
      code,
      wait,
      fun,
      gave,
      sent
    }}:
      g = state.Tree.kept(tree, vm.Vm.fill(next))
      work = nanobend.Heat.left(heat)
      Done{Tx.apply.sized(book, root, from, user, next, room, code, work, g)}

# The run of a Tx that waited, the cell read: the step again from its start,
# with the map's cell loaded (Tree.load), the io's value (Val.load), or the
# file read (vm.Vm.read.put); or the engine's run, from where it stopped
# (Fun.resume), and the rest of its step (which stops for no file: a call
# reaches none).
def Tx.resume.run(w: Pause, read: Read, +turns: Nat) -> Result<&2, &2, Stop, Exec>:
  match w read:
    case PMap{+key, +e} ReadMap{node}:
      Exec.loop(turns, Exec.root(e, state.Tree.load(Exec.tree(e), key, node)))
    case PVal{+at, t, +e} ReadVal{v}:
      Exec.loop(turns, Exec.give(e, Val.load(Exec.gave(e), at, v)))
    case PFile{n, +e} ReadFile{r}:
      Exec.loop(turns, Exec.vm.put(e, vm.Vm.read.put(Exec.vm(e), r)))
    case PRun{t, ran, e, ThenFirst{}} ReadVal{v}:
      rest = {x => Exec.loop(turns, x) : Exec -> Result<&2, &2, Stop, Exec>}
      r = Exec.finish(Exec.run.go(e, nanobend.Fun.resume(ran, v), ThenFirst{}), ThenFirst{})
      Exec.first(r, rest, turns)
    case PRun{t, ran, e, +then} ReadVal{v}:
      rest = {x => Exec.loop(turns, x) : Exec -> Result<&2, &2, Stop, Exec>}
      Exec.loop.next(Exec.finish(Exec.run.go(e, nanobend.Fun.resume(ran, v), then), then), rest, turns)
    case _ _:
      Fail{Why{"the cell read is not of the kind the Tx waits for"}}

# The state the Tx started from, with the map's cell loaded if it waited for
# one, so that what it gives is what it gives from its start on that state.
def Tx.resume.root(w: Pause, read: Read, root: state.Tree) -> state.Tree:
  match w read:
    case PMap{key, e} ReadMap{node}:
      state.Tree.load(root, key, node)
    case _ _:
      root

# The fee's put pays its walks, then the body's main is called.
def Tx.apply.run(+e: Exec, owed: Nat, +turns: Nat) -> Result<&2, &2, Stop, Exec>:
  rest = {x => Exec.loop(turns, x) : Exec -> Result<&2, &2, Stop, Exec>}
  do Result<&2, &2, Stop, Exec>:
    e : Exec <- Exec.pay(e, owed)
    Exec.first(Exec.call(e, ThenFirst{}), rest, turns)

# What the Tx left to do after its fee: `paid` is the state after its fee
# (the account `user` at `from`), whose walk owes `owed` and whose hand bore
# `born` cells, the first run's to pay by their pages; `seen`, the pages that
# the Tx read.
type Paid is Data:
  Paid{
    root: state.Tree,
    from: hash.Hash,
    user: state.Entry,
    paid: state.Tree,
    owed: Nat,
    born: Nat,
    seen: nanobend.Seen
  }

def Tx.apply.reached(
  +book: vm.Vm,
  v: vm.Vm,
  p: Paid,
  high: word.U64,
  +work: Nat,
  +room: Nat,
  body: nanobend.Body
) -> Result<&2, &2, Stop, Land>:
  match p body:
    case Paid{root, from, user, _, _, _, _} nanobend.Body{b, None{}}:
      Done{Tx.apply.fail(book, root, from, user, "body: its last definition is not a main")}
    case Paid{+root, +from, +user, paid, owed, born, seen}
      nanobend.Body{+b, Some{+last}}:
      next = vm.Vm.body(v, b)
      left = work
      main = Tx.apply.main(b, vm.Def.main(False{}, b, last))
      +zero = word.U64.zero()
      stat = nanobend.Val.sign(nanobend.VOne{}, False{})
      wait = {[Call{from, from, zero, zero, stat}] : List<&2, Call>}
      turns = Nat.add(2n, Nat.div(work, WORK_CALL()))
      fun = nanobend.Def.fun(last)
      none = vm.Data.val([], 0n)
      heat = nanobend.Heat.hand(nanobend.Heat.new(left, seen), born)
      e = {Exec{next, paid, high, heat, 0n, wait, fun, none, zero} : Exec}
      word.Bool.if(
        Result<&2, &2, Stop, Land>,
        main,
        u => Tx.apply.end(book, root, from, user, room, Tx.apply.run(e, owed, turns)),
        u => Done{Tx.apply.fail(book, root, from, user, "body: its last definition is not a main")}
      )

# The body's load: `book` the Vm before the Tx, v with the files that it names
# reached.
def Tx.apply.body(
  +book: vm.Vm,
  v: vm.Vm,
  p: Paid,
  high: word.U64,
  +work: Nat,
  room: Nat,
  body: Result<&2, &2, String, nanobend.Body>
) -> Result<&2, &2, Stop, Land>:
  match p body:
    case Paid{root, from, user, _, _, _, _} Fail{why}:
      Done{Tx.apply.fail(book, root, from, user, "body: " ++ why)}
    case p Done{nanobend.Body{+b, +last}}:
      body = {nanobend.Body{b, last} : nanobend.Body}
      Tx.apply.reached(book, v, p, high, work, room, body)

# The files that the body names are reached first, from its work: one not in
# memory, and the Tx waits for it before anything (Again).
def Tx.apply.named(
  +net: tx.Net, +book: vm.Vm, +root: state.Tree, +t: tx.Tx, +high: word.U64,
  p: Paid, room: Nat, src: String, r: Result<&2, &2, Stop, Reached>
) -> Result<&2, &2, Stop, Land>:
  match p r:
    case p Fail{Unread{+n, v}}:
      Fail{Wants{disk.Disk.nat(n), Again{net, book, vm.Vm.window(book, v), root, t, high, n}}}
    case Paid{root, from, user, _, _, _, _} Fail{Why{why}}:
      Done{Tx.apply.fail(book, root, from, user, "body: " ++ why)}
    case Paid{root, from, user, _, _, _, _} Fail{_}:
      Done{Tx.apply.fail(book, root, from, user, "body: a read met the file outside a step")}
    case p Done{Reached{+v, left}}:
      load = nanobend.Book.body(vm.Vm.book(v), src)
      Tx.apply.body(book, v, p, high, left, room, load)

# The fee's put: its walks owe their reads with the first call of a main, and
# the cells its hand bore are the first run's.
def Tx.apply.put(
  root: state.Tree,
  from: hash.Hash,
  user: state.Entry,
  paid: state.Tree,
  nodes: Nat,
  born: Nat,
  t: nanobend.Toll
) -> Paid:
  match t:
    case nanobend.Toll{work, seen}:
      owed = Nat.add(work, nodes)
      Paid{root, from, user, paid, owed, born, seen}

def Tx.apply.paid(
  +net: tx.Net,
  +book: vm.Vm,
  +run: vm.Vm,
  +root: state.Tree,
  +t: tx.Tx,
  high: word.U64,
  coin: word.U64,
  +work: Nat,
  +room: Nat,
  seen: nanobend.Seen
) -> Result<&2, &2, Stop, Land>:
  match t:
    case tx.Tx{+from, next, fees, _, size, salt, body, sign, name}:
      +user = {state.User{next, word.U64.sub(coin, fees)} : state.Entry}
      paid = state.State.set(root, from, user)
      nodes = Walk.work(state.State.set.met(root, from), state.State.set.hashed(root, from))
      born = state.State.set.cells(root, from, user)
      toll = nanobend.Seen.reads(state.State.set.reads(root, from), seen, 0n)
      p = Tx.apply.put(root, from, user, paid, nodes, born, toll)
      +src = nanobend.String.cut(Bytes.text(body))
      +names = Names.under(nanobend.Book.names(src), vm.Vm.len(book))
      r = Reach.all(run, work, names)
      Tx.apply.named(net, book, root, t, high, p, room, src, r)

# A Tx's room, in cells: what its size gives beside its bytes, 16 bytes each.
def Tx.room(+size: word.U64, +bytes: word.U64) -> Nat:
  +over = word.U64.is_lt(size, bytes)
  more = word.U64.sub(Bool.pick(word.U64, over, bytes, size), bytes)
  word.U64.size(word.U64.shrn(more, 4n))

def Tx.apply.go(
  +net: tx.Net,
  book: vm.Vm,
  run: vm.Vm,
  root: state.Tree,
  +t: tx.Tx,
  high: word.U64,
  from: Maybe<&2, state.Entry>,
  nodes: Nat,
  toll: nanobend.Toll,
  check: Bool
) -> Result<&2, &2, Stop, Land>:
  match t from toll:
    case tx.Tx{_, _, +fees, +work, +size, _, _, _, _}
      Some{state.User{key, +coin}}
      nanobend.Toll{owed, seen}:
      +bytes = word.U64.from_nat(tx.Tx.bytes(t))
      +room = Tx.room(size, bytes)
      +work = word.U64.size(work)
      +owed = Nat.add(owed, Walk.work(nodes, 1n))
      least = Nat.is_lt(work, LEAST_WORK()) || Nat.is_lt(room, LEAST_ROOM())
      +unpaid = Nat.is_lt(work, owed)
      left = Nat.sub(work, owed)
      word.Bool.if(
        Result<&2, &2, Stop, Land>,
        unpaid || word.U64.is_lt(coin, fees),
        u => Fail{Why{
          Bool.pick(String, unpaid, "the work does not pay its account's walk",
            "the account cannot pay the fee")
        }},
        u => word.Bool.if(
          Result<&2, &2, Stop, Land>,
          least,
          u => Fail{Why{"the work or the size is under a Tx's least"}},
          u => word.Bool.if(
            Result<&2, &2, Stop, Land>,
            Bool.not(check) || tx.Tx.signed(net, t, key),
            u => Tx.apply.paid(net, book, run, root, t, high, coin, left, room, seen),
            u => Fail{Why{"the signature is not of the account's key"}}
          )
        )
      )
    case _ _ _:
      Fail{Why{"the account cannot pay the fee"}}

# If the walk of its account meets a part of the map that is not in memory, the
# Tx waits for it before it does anything (Anew: applied again, the cell read).
def Tx.apply.at(
  net: tx.Net,
  book: vm.Vm,
  run: vm.Vm,
  +root: state.Tree,
  +t: tx.Tx,
  high: word.U64,
  +from: hash.Hash,
  key: hash.Hash,
  far: Maybe<&2, Nat>,
  check: Bool
) -> Result<&2, &2, Stop, Land>:
  match far:
    case Some{at}:
      Fail{Wants{at, Anew{net, book, root, t, high, key}}}
    case None{}:
      nodes = state.State.get.met(root, from)
      reads = state.State.get.reads(root, from)
      toll = nanobend.Seen.reads(reads, nanobend.Seen.none(), 0n)
      entry = state.State.get(root, from)
      Tx.apply.go(net, book, run, root, t, high, entry, nodes, toll, check)

# Fail if t is not valid there (its account cannot pay the fee, its work or
# its room is under a Tx's least, or its signature is not of the account's
# key): nothing changed, and a block that holds it is not valid. Else Done:
# the fee is paid and the key is the next, its account's walk paid from its
# work; the body's state is kept if it ran and its room pays the cells that
# the Tx writes, 16 bytes each, else the state after its fee alone (SPEC 8).
# A body that is no program fails as any other: a key signs once, so what it
# signed must be able to land.
# Tx.apply, its signature checked if `check` (a runner of the C's vectors
# checks none: the vectors carry no signature).
def Tx.apply.checked(
  net: tx.Net,
  book: vm.Vm,
  run: vm.Vm,
  +root: state.Tree,
  +t: tx.Tx,
  high: word.U64,
  check: Bool
) -> Result<&2, &2, Stop, Land>:
  match t:
    case tx.Tx{+from, next, fees, work, size, salt, body, sign, name}:
      +key = state.Hash.key(from)
      Tx.apply.at(net, book, run, root, t, high, from, key, state.Tree.wants(root, key), check)

def Tx.apply(
  net: tx.Net,
  +book: vm.Vm,
  +root: state.Tree,
  +t: tx.Tx,
  high: word.U64
) -> Result<&2, &2, Stop, Land>:
  Tx.apply.checked(net, book, book, root, t, high, True{})

# The Tx that waited for the cell `at` goes on with it read: the one form a
# driver needs (while Fail{Wants{at, k}}: read the cell at, Tx.resume(k, it)).
def Tx.resume(k: Rest, +read: Read) -> Result<&2, &2, Stop, Land>:
  match k read:
    case Anew{net, book, root, t, high, +key} ReadMap{node}:
      Tx.apply(net, book, state.Tree.load(root, key, node), t, high)
    case Anew{net, book, root, t, high, key} read:
      Fail{Why{"the cell read is not of the kind the Tx waits for"}}
    case Again{net, book, held, root, t, high, n} ReadFile{+r}:
      Tx.apply.checked(net, vm.Vm.read.put(book, r), vm.Vm.read.put(held, r), root, t, high, True{})
    case Again{net, book, held, root, t, high, n} read:
      Fail{Why{"the cell read is not of the kind the Tx waits for"}}
    case Rest{+book, root, from, user, room, +w, turns} read:
      root = Tx.resume.root(w, read, root)
      Tx.apply.end(book, root, from, user, room, Tx.resume.run(w, read, turns))

# Whether the Tx k waits for a file (not a cell).
def Rest.file(k: Rest) -> Bool:
  match k:
    case Again{net, book, held, root, t, high, n}:
      True{}
    case Rest{book, root, from, user, room, PFile{n, e}, turns}:
      True{}
    case _:
      False{}

# The cells read: the state file's cells that a step waited for, by number
# (each a map's or a value's, as Tx.resume's Rest says it is).
def Cells() -> Data:
  word.Tab<Read>

def Val.fill.read(r: Maybe<&2, Read>, +at: Nat, +t: U32, go: nanobend.Val -> nanobend.Val) -> nanobend.Val:
  match r:
    case Some{ReadVal{v}}:
      go(v)
    case _:
      nanobend.VFar{at, t}

# v with each far part whose cell was read in its place, and so on in what was
# read, `depth` reads deep at most.
def Val.fill(depth: Nat, v: nanobend.Val, +cells: word.Tab<Read>) -> nanobend.Val:
  match depth v:
    case 1n+(+d) nanobend.VFar{+at, +t}:
      Val.fill.read(word.Tab.find(Read, cells, U32.from_nat(at)), at, t, x => Val.fill(d, x, cells))
    case +depth nanobend.VTup{c, a, b}:
      nanobend.VTup{c, Val.fill(depth, a, cells), Val.fill(depth, b, cells)}
    case depth nanobend.VInj{c, x, a}:
      nanobend.VInj{c, x, Val.fill(depth, a, cells)}
    case depth nanobend.VRow{n, bits, a}:
      nanobend.VRow{n, bits, Val.fill(depth, a, cells)}
    case depth v:
      v

def Entry.fill(+depth: Nat, e: state.Entry, +cells: word.Tab<Read>) -> state.Entry:
  match e:
    case state.Cont{coin, main, stat}:
      state.Cont{coin, main, Val.fill(depth, stat, cells)}
    case e:
      e

def Tree.fill.read(r: Maybe<&2, Read>, +at: Nat, go: state.Tree -> state.Tree) -> state.Tree:
  match r:
    case Some{ReadMap{node}}:
      go(node)
    case _:
      state.Far{at}

# The state with each part on disk whose cell was read in its place, its own
# far parts so too, and each contract's state likewise, `depth` reads deep at
# most: what a driver hands the chain's step once it has read the cells that
# the step waited for.
def Tree.fill(depth: Nat, tree: state.Tree, +cells: word.Tab<Read>) -> state.Tree:
  match depth tree:
    case 1n+(+d) state.Far{+at}:
      Tree.fill.read(word.Tab.find(Read, cells, U32.from_nat(at)), at, x => Tree.fill(d, x, cells))
    case +depth state.Node{age, bit, zero, one}:
      state.Node{age, bit, Tree.fill(depth, zero, cells), Tree.fill(depth, one, cells)}
    case +depth state.Leaf{age, addr, body}:
      state.Leaf{age, addr, Entry.fill(depth, body, cells)}
    case depth tree:
      tree

# The step's wait
# ---------------

# What a step waits for: a map's cell, a value's of the type t (of the Book
# that the waiting run has: Some, or the chain's), or the file of the entry n.
type Need is Data:
  NMap{at: Nat}
  NVal{at: Nat, t: U32, book: Maybe<&2, nanobend.Book>}
  NFile{n: word.U64}

def Need.pause(+at: Nat, w: Pause) -> Need:
  match w:
    case PMap{key, e}:
      NMap{at}
    case PVal{a, t, e}:
      NVal{at, t, Some{Exec.book(e)}}
    case PRun{t, ran, e, then}:
      NVal{at, t, Some{Exec.book(e)}}
    case PFile{n, e}:
      NFile{n}

def Stop.need(s: Stop) -> Maybe<&2, Need>:
  match s:
    case Wants{at, Rest{book, root, from, user, room, w, turns}}:
      Some{Need.pause(at, w)}
    case Wants{at, Again{net, book, held, root, t, high, n}}:
      Some{NFile{n}}
    case Wants{at, k}:
      Some{NMap{at}}
    case Lack{at, t}:
      Some{NVal{at, t, None{}}}
    case Stall{at, t, ran, e, then}:
      Some{NVal{at, t, Some{Exec.book(e)}}}
    case Hold{at, w, turns}:
      Some{Need.pause(at, w)}
    case Want{at, key}:
      Some{NMap{at}}
    case Unread{n, v}:
      Some{NFile{n}}
    case Why{why}:
      None{}
