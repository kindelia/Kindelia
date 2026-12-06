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
#                                 2 per definition, 1 per type written.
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
# The loop takes the most turns it may make (each costs 2^10 work), as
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

# Types
# -----

# A main that is running or waits for an answer: whose it is (`self`, the
# sender or a contract), who called it, and, of a contract, its Book
# number, its coin, and the state its last Exec left.
type Call is Data:
  Call{
    self: hash.Hash,
    from: hash.Hash,
    main: word.U64,
    coin: word.U64,
    stat: nanobend.Val
  }

# One body's run: the Book and the state it changes, the block's height,
# what its runs have (the work left; the cells born since the Tx's start,
# by the runs and by hand: the C's BORN; the hot pages; and what the cold
# reads may still count, the C's LEFT), the cells of code it added to the
# Book, the mains waiting (the body's last), the body's own main, what the
# last step gave, the coin that the next call carries, and the nodes of
# the state's map that its actions' walks met since the last call of a
# main (the C's MET).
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
    sent: word.U64,
    met: Nat
  }

# What a valid Tx leaves: the Book, the state, why its body failed ("" if
# it ran), and the work left (the C's FUEL after tx_apply): what a body
# that ran had once its new cells were paid; none after one that failed,
# whatever the why: a Tx that failed spent all that it asked for.
type Land is Data:
  Land{book: vm.Vm, root: state.Tree, why: String, left: Nat}

# Constants
# ---------

# The work of what the node does for a body: each call of a main, and each
# action; of Hash, per number read. A Defn loads its file, so it costs what
# reaching that file costs (NanoBend's REACH_WORK, and REACH_BYTE a byte).
# Each price covers the time of its step on a state of a million accounts,
# at the pace of plain work or near it: a block full of any one step
# takes less than a second.
def WORK_CALL() -> Nat:
  1024n

def WORK_INST() -> Nat:
  8192n

def WORK_SEND() -> Nat:
  4096n

# Each node of the state's map that an action's walk meets: any address
# can be sent to, the deepest too.
def WORK_NODE() -> Nat:
  128n

def WORK_HASH() -> Nat:
  256n

# Exec
# ----

# h with other work left.
def Heat.work(h: nanobend.Heat, work: Nat) -> nanobend.Heat:
  match h:
    case nanobend.Heat{_, cells, hot, spare}:
      nanobend.Heat{work, cells, hot, spare}

# h after a hand made `more` cells: each is born as a run's is.
def Heat.born(h: nanobend.Heat, more: Nat) -> nanobend.Heat:
  match h:
    case nanobend.Heat{left, cells, hot, spare}:
      nanobend.Heat{left, Nat.add(cells, more), hot, spare}

# What the runs of e have.
def Exec.heat(e: Exec) -> nanobend.Heat:
  match e:
    case Exec{book, root, high, heat, code, wait, main, gave, sent, met}:
      heat

# e, its runs having this.
def Exec.heat.put(e: Exec, heat: nanobend.Heat) -> Exec:
  match e:
    case Exec{book, root, high, _, code, wait, main, gave, sent, met}:
      Exec{book, root, high, heat, code, wait, main, gave, sent, met}

# The work left.
def Exec.work(e: Exec) -> Nat:
  nanobend.Heat.left(Exec.heat(e))

# The cells born since the Tx's start: the number of the next.
def Exec.cells(e: Exec) -> Nat:
  nanobend.Heat.cells(Exec.heat(e))

# e after a hand made `more` cells.
def Exec.born(+e: Exec, more: Nat) -> Exec:
  Exec.heat.put(e, Heat.born(Exec.heat(e), more))

# e with other work left.
def Exec.left(+e: Exec, work: Nat) -> Exec:
  Exec.heat.put(e, Heat.work(Exec.heat(e), work))

def Exec.pay(+e: Exec, +work: Nat) -> Result<&2, &2, String, Exec>:
  +left = Exec.work(e)
  Bool.pick(
    Result<&2, &2, String, Exec>,
    Nat.is_le(work, left),
    Done{Exec.left(e, Nat.sub(left, work))},
    Fail{"out of work"}
  )

# e with what a step gave.
def Exec.give(e: Exec, v: nanobend.Val) -> Exec:
  match e:
    case Exec{book, root, high, heat, code, wait, main, _, sent, met}:
      Exec{book, root, high, heat, code, wait, main, v, sent, met}

# e with another state.
def Exec.root(e: Exec, root: state.Tree) -> Exec:
  match e:
    case Exec{book, _, high, heat, code, wait, main, gave, sent, met}:
      Exec{book, root, high, heat, code, wait, main, gave, sent, met}

def Exec.run.go(e: Exec, r: Result<&2, &2, String, nanobend.Run>) ->
  Result<&2, &2, String, Exec>:
  match r:
    case Fail{why}:
      Fail{why}
    case Done{nanobend.Run{gave, heat}}:
      Done{Exec.give(Exec.heat.put(e, heat), gave)}

# Runs f on arg, with what the Tx's runs have: its value is what the step
# gave. The cells of arg have their numbers.
def Exec.run(+e: Exec, f: nanobend.Fun, arg: nanobend.Val) ->
  Result<&2, &2, String, Exec>:
  Exec.run.go(e, nanobend.Fun.call(f, arg, Exec.heat(e)))

def Def.code(d: nanobend.Def) -> nanobend.Fun:
  nanobend.Def.fun(d)

# The Book's own, of the run.
def Exec.book(e: Exec) -> nanobend.Book:
  match e:
    case Exec{book, root, high, heat, code, wait, main, gave, sent, met}:
      vm.Vm.book(book)

# The mains waiting.
def Exec.calls(e: Exec) -> List<&2, Call>:
  match e:
    case Exec{book, root, high, heat, code, wait, main, gave, sent, met}:
      wait

# The code of the main that waits last: the body's own, if it is the only.
def Call.code(wait: List<&2, Call>, book: nanobend.Book, main: nanobend.Fun) ->
  nanobend.Fun:
  match wait:
    case Call{self, from, word.U64{n, _}, coin, stat} <> _ <> _:
      Def.code(nanobend.Book.def(book, n))
    case _:
      main

def Exec.call.code(+e: Exec) -> nanobend.Fun:
  match e:
    case Exec{book, root, high, heat, code, wait, main, gave, sent, met}:
      Call.code(wait, Exec.book(e), main)

# The cells that a hand makes for a main's argument.
def CALL_CELLS() -> Nat:
  7n

# The argument of the main that waits last: (stat, from, coin, height,
# argm), with the coin that the call carries and what the last step gave.
# Its CALL_CELLS pairs are born from `at` on, in the C's order (exec_call):
# (height, argm), (coin, ..); the 3 of the hash; (from, ..), (stat, ..).
def Call.arg(wait: List<&2, Call>, +at: Nat, rest: nanobend.Val) ->
  nanobend.Val:
  match wait:
    case Call{self, from, n, coin, stat} <> _:
      v = vm.Val.pair(5n+at, vm.Hash.val(from, 2n+at), rest)
      vm.Val.pair(6n+at, stat, v)
    case _:
      nanobend.VOne{}

def Exec.call.arg(e: Exec) -> nanobend.Val:
  match e:
    case Exec{book, root, high, heat, code, wait, main, gave, sent, met}:
      +at = nanobend.Heat.cells(heat)
      v = vm.Val.pair(at, nanobend.VNum{high}, gave)
      Call.arg(wait, at, vm.Val.pair(1n+at, nanobend.VNum{sent}, v))

# e with no coin for the next call to carry.
def Exec.call.end(e: Exec) -> Exec:
  match e:
    case Exec{book, root, high, heat, code, wait, main, gave, _, met}:
      Exec{book, root, high, heat, code, wait, main, gave, word.U64.zero(), met}

def Exec.call.go(+e: Exec) -> Result<&2, &2, String, Exec>:
  arg = Exec.call.arg(e)
  Exec.run(Exec.born(e, CALL_CELLS()), Exec.call.code(e), arg)

def Exec.code.put(
  root: state.Tree,
  high: word.U64,
  heat: nanobend.Heat,
  code: Nat,
  wait: List<&2, Call>,
  main: nanobend.Fun,
  gave: nanobend.Val,
  sent: word.U64,
  met: Nat,
  r: vm.Reach
) -> Result<&2, &2, String, Exec>:
  match r:
    case vm.Reach{book, work}:
      heat = Heat.work(heat, work)
      Done{Exec{book, root, high, heat, code, wait, main, gave, sent, met}}

def Exec.code.end(e: Exec, r: Maybe<&2, vm.Reach>) ->
  Result<&2, &2, String, Exec>:
  match e r:
    case e None{}:
      Fail{"out of work"}
    case Exec{_, root, high, heat, code, wait, main, gave, sent, met} Some{r}:
      Exec.code.put(root, high, heat, code, wait, main, gave, sent, met, r)

# The Book keeps no code: that of each file that a main or an init of
# the Tx is of, and of those it calls into, is paid for from the work
# left, each file once a Tx (vm's reach). The Tx reaches the file of the
# Book's entry n: out of work, if the work does not last.
def Exec.code(+e: Exec, n: U32) -> Result<&2, &2, String, Exec>:
  match e:
    case Exec{book, root, high, heat, code, wait, main, gave, sent, met}:
      work = nanobend.Heat.left(heat)
      Exec.code.end(e, vm.Vm.reach(book, [n], work))

# The Tx reaches the main that waits last, if it is a contract's: the
# body's own was reached when the body loaded.
def Exec.call.reach(e: Exec, wait: List<&2, Call>) ->
  Result<&2, &2, String, Exec>:
  match wait:
    case Call{self, from, word.U64{n, _}, coin, stat} <> _ <> _:
      Exec.code(e, n)
    case _:
      Done{e}

# What the next call of a main costs: its own price, and WORK_NODE for
# each node that the map's walks met since the last call.
def Exec.call.work(e: Exec) -> Nat:
  match e:
    case Exec{book, root, high, heat, code, wait, main, gave, sent, met}:
      Nat.add(WORK_CALL(), Nat.mul(met, WORK_NODE()))

# e, its walks paid for: no node met.
def Exec.call.paid(e: Exec) -> Exec:
  match e:
    case Exec{book, root, high, heat, code, wait, main, gave, sent, _}:
      Exec{book, root, high, heat, code, wait, main, gave, sent, 0n}

# Calls the main that waits last on (stat, from, coin, height, argm): its
# IO is what the step gave. With it are paid the nodes that the map's
# walks met since the last call.
def Exec.call(+e: Exec) -> Result<&2, &2, String, Exec>:
  do Result<&2, &2, String, Exec>:
    e : Exec <- Exec.pay(e, Exec.call.work(e))
    +e : Exec = Exec.call.paid(e)
    e : Exec <- Exec.call.reach(e, Exec.calls(e))
    e : Exec <- Exec.call.go(e)
    return Exec.call.end(e)

# e, if ok: else it fails with why.
def Exec.must(e: Exec, ok: Bool, why: String) -> Result<&2, &2, String, Exec>:
  Bool.pick(Result<&2, &2, String, Exec>, ok, Done{e}, Fail{why})

# r, with what it was that failed said before its why.
def Exec.why(what: String, r: Result<&2, &2, String, Exec>) ->
  Result<&2, &2, String, Exec>:
  match r:
    case Fail{why}:
      Fail{what ++ why}
    case Done{e}:
      Done{e}

# Pays `price` for each of `many` numbers: fails if work ends.
def Exec.pay.many(+e: Exec, +price: Nat, +many: Nat) ->
  Result<&2, &2, String, Exec>:
  word.Bool.if(
    Result<&2, &2, String, Exec>,
    Nat.is_le(many, Nat.div(Exec.work(e), price)),
    u => Exec.pay(e, Nat.mul(many, price)),
    u => Fail{"out of work"}
  )

# The numbers of a list.
def Data.numbs(v: nanobend.Val) -> List<&2, word.U64>:
  match v:
    case nanobend.VInj{_, True{}, nanobend.VTup{_, nanobend.VNum{n}, v}}:
      n <> Data.numbs(v)
    case _:
      Nil{}

# The numbers' bytes, 8 each, the low byte first.
def Data.bytes(numbs: List<&2, word.U64>, b: bytes.Bytes) -> bytes.Bytes:
  match numbs:
    case Nil{}:
      b
    case n <> numbs:
      Data.bytes(numbs, bytes.Bytes.push_u64(b, n))

# Bytes as a text, a char a byte.
def Bytes.text(b: bytes.Bytes) -> String:
  match b:
    case bytes.BNil{}:
      SNil{}
    case bytes.BCon{h, t}:
      SCon{Chr{word.Byte.to_u32(h)}, Bytes.text(t)}

# The four numbers of a hash.
def Hash.numbs(h: hash.Hash) -> List<&2, word.U64>:
  match h:
    case hash.Hash{a, b, c, d}:
      [a, b, c, d]

# e, the list of these numbers being what the step gave: an action's
# answer, its pairs born by hand (the C's data_val), a cell a number.
def Exec.answer(+e: Exec, +numbs: List<&2, word.U64>) -> Exec:
  v = vm.Data.val(numbs, Exec.cells(e))
  Exec.give(Exec.born(e, List.length(&2, word.U64, numbs)), v)

# The firsts of the n pairs that v starts with, then what they leave:
# fewer things if it starts with fewer pairs.
def Val.parts(n: Nat, v: nanobend.Val) -> List<&2, nanobend.Val>:
  match n v:
    case 1n+n nanobend.VTup{_, a, v}:
      a <> Val.parts(n, v)
    case _ v:
      [v]

# The number that v is: 0 if it is none.
def Val.numb(v: nanobend.Val) -> word.U64:
  match v:
    case nanobend.VNum{n}:
      n
    case _:
      word.U64.zero()

# e with a file kept, and `more` cells of code.
def Exec.defn.put(e: Exec, book: vm.Vm, more: Nat) -> Exec:
  match e:
    case Exec{_, root, high, heat, code, wait, main, gave, sent, met}:
      code = Nat.add(code, more)
      Exec{book, root, high, heat, code, wait, main, gave, sent, met}

def Exec.defn.end(
  +e: Exec, many: Nat, kept: Result<&2, &2, String, vm.Vm>
) -> Result<&2, &2, String, Exec>:
  match kept:
    case Fail{why}:
      Fail{"Defn: " ++ why}
    case Done{+book}:
      +was = Exec.book(e)
      more = vm.Defn.cells(many, was, vm.Vm.book(book))
      from = word.U64.from_u32(nanobend.Book.size(was))
      Done{Exec.answer(Exec.defn.put(e, book, more), [from])}

def Exec.defn.go(+e: Exec, numbs: List<&2, word.U64>, many: Nat) ->
  Result<&2, &2, String, Exec>:
  match e:
    case Exec{book, root, high, heat, code, wait, main, gave, sent, met}:
      text = Bytes.text(Data.bytes(numbs, bytes.BNil{}))
      Exec.defn.end(e, many, vm.Vm.keep(book, text))

# Defn: the file is loaded and kept. It pays what reaching the file
# costs: REACH_WORK, then 8 times REACH_BYTE for each number.
def Exec.defn(e: Exec, code: nanobend.Val) -> Result<&2, &2, String, Exec>:
  +numbs = Data.numbs(code)
  +many = List.length(&2, word.U64, numbs)
  each = Nat.mul(8n, nanobend.REACH_BYTE())
  do Result<&2, &2, String, Exec>:
    e : Exec <- Exec.pay(e, nanobend.REACH_WORK())
    e : Exec <- Exec.pay.many(e, each, many)
    Exec.defn.go(e, numbs, many)

# The state of the run.
def Exec.tree(e: Exec) -> state.Tree:
  match e:
    case Exec{book, root, high, heat, code, wait, main, gave, sent, met}:
      root

# e, its walks having met `more` nodes of the map.
def Exec.walk(e: Exec, more: Nat) -> Exec:
  match e:
    case Exec{book, root, high, heat, code, wait, main, gave, sent, met}:
      met = Nat.add(met, more)
      Exec{book, root, high, heat, code, wait, main, gave, sent, met}

# e after a read of the entry at addr (the C's state_get): one walk.
def Exec.get(+e: Exec, addr: hash.Hash) -> Exec:
  Exec.walk(e, state.State.get.met(Exec.tree(e), addr))

# e with `entry` put at addr (the C's state_put): two walks, and the
# cells that the put's hand made.
def Exec.put(+e: Exec, +addr: hash.Hash, +entry: state.Entry) -> Exec:
  +root = Exec.tree(e)
  e = Exec.walk(e, state.State.set.met(root, addr))
  e = Exec.born(e, state.State.set.cells(root, addr, entry))
  Exec.root(e, state.State.set(root, addr, entry))

# e with the contract at addr taken out, a Busy left (the C's state_take):
# as a put of the Busy.
def Exec.take(e: Exec, addr: hash.Hash) -> Exec:
  Exec.put(e, addr, state.Busy{})

def Call.self(wait: List<&2, Call>) -> hash.Hash:
  match wait:
    case Call{self, from, n, coin, stat} <> _:
      self
    case _:
      vm.Val.hash(nanobend.VOne{})

# Whose main waits last.
def Exec.self(e: Exec) -> hash.Hash:
  Call.self(Exec.calls(e))

# Whether d is the init of the state of the main that `stat` is of.
def Exec.inst.fits(
  book: nanobend.Book, d: nanobend.Def, stat: Maybe<&2, U32>
) -> Bool:
  match stat:
    case None{}:
      False{}
    case Some{stat}:
      vm.Def.init(book, d, stat)

# Whether no contract is at an entry, and the coin that is there.
def Exec.inst.free(at: Maybe<&2, state.Entry>) -> Bool:
  match at:
    case Some{state.Cont{coin, main, stat}}:
      False{}
    case Some{state.Busy{}}:
      False{}
    case _:
      True{}

def Exec.inst.coin(at: Maybe<&2, state.Entry>) -> word.U64:
  match at:
    case Some{state.User{key, coin}}:
      coin
    case _:
      word.U64.zero()

# What the last step gave.
def Exec.gave(e: Exec) -> nanobend.Val:
  match e:
    case Exec{book, root, high, heat, code, wait, main, gave, sent, met}:
      gave

# The contract made: its state is what the init gave.
def Exec.inst.end(+e: Exec, +addr: hash.Hash, coin: word.U64, main: word.U64) ->
  Exec:
  stat = {state.Cont{coin, main, Exec.gave(e)} : state.Entry}
  Exec.answer(Exec.put(e, addr, stat), Hash.numbs(addr))

def Exec.inst.go(
  +e: Exec, +main: word.U64, +init: word.U64, salt: word.U64, argm: nanobend.Val
) -> Result<&2, &2, String, Exec>:
  +book = Exec.book(e)
  +size = word.U64.from_u32(nanobend.Book.size(book))
  known = word.U64.is_lt(main, size) && word.U64.is_lt(init, size)
  +d = nanobend.Book.def(book, word.U64.lo(init))
  stat = vm.Def.main(True{}, book, nanobend.Book.def(book, word.U64.lo(main)))
  fits = Exec.inst.fits(book, d, stat)
  +addr = hash.Hash.with(Exec.self(e), salt)
  +at = state.State.get(Exec.tree(e), addr)
  do Result<&2, &2, String, Exec>:
    e : Exec <- Exec.pay(e, WORK_INST())
    e : Exec = Exec.get(e, addr)
    e : Exec <- Exec.must(e, known, "Inst: the Book has no such entry")
    e : Exec <- Exec.must(e, fits, "Inst: not a main and the init of its state")
    e : Exec <- Exec.must(e, Exec.inst.free(at), "Inst: the address is taken")
    e : Exec <- Exec.why("Inst: ", Exec.code(e, word.U64.lo(init)))
    e : Exec <- Exec.why("Inst: ", Exec.run(e, Def.code(d), argm))
    return Exec.inst.end(e, addr, Exec.inst.coin(at), main)

def Exec.inst.of(e: Exec, parts: List<&2, nanobend.Val>) ->
  Result<&2, &2, String, Exec>:
  match parts:
    case main <> init <> salt <> argm <> Nil{}:
      Exec.inst.go(e, Val.numb(main), Val.numb(init), Val.numb(salt), argm)
    case _:
      Fail{"Inst: no such action"}

# Inst: (main, init, salt, argm). An account at the address is of no
# wallet: it came of Sends to the address before its contract, which
# takes its coin.
def Exec.inst(e: Exec, v: nanobend.Val) -> Result<&2, &2, String, Exec>:
  Exec.inst.of(e, Val.parts(3n, v))

# e with another list of mains waiting.
def Exec.wait(e: Exec, wait: List<&2, Call>) -> Exec:
  match e:
    case Exec{book, root, high, heat, code, _, main, gave, sent, met}:
      Exec{book, root, high, heat, code, wait, main, gave, sent, met}

# The sender's entry less the coin: none if it has less.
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
  Result<&2, &2, String, Exec>:
  match left:
    case None{}:
      Fail{"Send: not enough coin"}
    case Some{left}:
      Done{Exec.put(e, self, left)}

def Exec.send.take.go(+e: Exec, +coin: word.U64, wait: List<&2, Call>) ->
  Result<&2, &2, String, Exec>:
  match wait:
    case Call{+self, from, n, _, stat} <> Nil{}:
      at = state.State.get(Exec.tree(e), self)
      Exec.send.put(Exec.get(e, self), self, Exec.send.from(at, coin))
    case Call{self, from, n, +have, stat} <> wait:
      left = word.U64.sub(have, coin)
      Bool.pick(
        Result<&2, &2, String, Exec>,
        word.U64.is_lt(have, coin),
        Fail{"Send: not enough coin"},
        Done{Exec.wait(e, Call{self, from, n, left, stat} <> wait)}
      )
    case _:
      Fail{"Send: not enough coin"}

# Takes the coin from the sender: the account of the Tx, if its main is
# the only one waiting, or else the contract whose main waits last.
def Exec.send.take(+e: Exec, coin: word.U64) -> Result<&2, &2, String, Exec>:
  Exec.send.take.go(e, coin, Exec.calls(e))

# The contract at addr is entered: it is Busy, its main waits last from
# now, with the coin it has, and is called next with the coin and argm.
def Exec.send.into(e: Exec, coin: word.U64, argm: nanobend.Val, into: Call) ->
  Exec:
  match e:
    case Exec{book, root, high, heat, code, wait, main, gave, sent, met}:
      Exec{book, root, high, heat, code, into <> wait, main, argm, coin, met}

def Exec.send.in(
  e: Exec,
  +addr: hash.Hash,
  coin: word.U64,
  argm: nanobend.Val,
  into: Call
) -> Exec:
  Exec.send.into(Exec.take(e, addr), coin, argm, into)

# Gives the coin to what is at addr: an account takes it; a contract is
# entered.
def Exec.send.give(
  +e: Exec,
  +addr: hash.Hash,
  +coin: word.U64,
  argm: nanobend.Val,
  to: Maybe<&2, state.Entry>
) -> Result<&2, &2, String, Exec>:
  match to:
    case None{}:
      e = Exec.put(e, addr, state.User{addr, coin})
      Done{Exec.answer(e, [])}
    case Some{state.User{key, have}}:
      have = word.U64.add(have, coin)
      e = Exec.put(e, addr, state.User{key, have})
      Done{Exec.answer(e, [])}
    case Some{state.Cont{have, n, stat}}:
      have = word.U64.add(have, coin)
      into = {Call{addr, Exec.self(e), n, have, stat} : Call}
      Done{Exec.send.in(e, addr, coin, argm, into)}
    case Some{state.Busy{}}:
      Fail{"Send: the contract is waiting"}

def Exec.send.to(
  +e: Exec, +addr: hash.Hash, coin: word.U64, argm: nanobend.Val
) -> Result<&2, &2, String, Exec>:
  to = state.State.get(Exec.tree(e), addr)
  Exec.send.give(Exec.get(e, addr), addr, coin, argm, to)

def Exec.send.go(
  e: Exec, +addr: hash.Hash, +coin: word.U64, argm: nanobend.Val
) -> Result<&2, &2, String, Exec>:
  do Result<&2, &2, String, Exec>:
    e : Exec <- Exec.pay(e, WORK_SEND())
    e : Exec <- Exec.send.take(e, coin)
    Exec.send.to(e, addr, coin, argm)

def Exec.send.of(e: Exec, parts: List<&2, nanobend.Val>) ->
  Result<&2, &2, String, Exec>:
  match parts:
    case addr <> coin <> argm <> Nil{}:
      Exec.send.go(e, vm.Val.hash(addr), Val.numb(coin), argm)
    case _:
      Fail{"Send: no such action"}

# Send: (addr, coin, argm). To a contract, its main is called next: its IO
# is followed, and the answer comes when it is Done.
def Exec.send(e: Exec, v: nanobend.Val) -> Result<&2, &2, String, Exec>:
  Exec.send.of(e, Val.parts(2n, v))

# Hash: the list's numbers, 8 bytes each.
def Exec.hash(e: Exec, data: nanobend.Val) -> Result<&2, &2, String, Exec>:
  +numbs = Data.numbs(data)
  many = List.length(&2, word.U64, numbs)
  h = hash.Hash.of(Data.bytes(numbs, bytes.BNil{}))
  do Result<&2, &2, String, Exec>:
    e : Exec <- Exec.pay.many(e, WORK_HASH(), many)
    return Exec.answer(e, Hash.numbs(h))

# Does the action that the last main asked for, which is under `way`
# signs + and its own: what the step gave is its answer, or the argm of
# the contract's main that is to be called.
def Exec.actn(actn: nanobend.Val, e: Exec, way: Nat) ->
  Result<&2, &2, String, Exec>:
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
    case _ _:
      Fail{"no such action"}

# A contract whose checked return type uses the wrapper may read its frame.
# A body and an ordinary contract both use the original action dispatcher.
def Call.balance(+book: nanobend.Book, wait: List<&2, Call>) -> Maybe<&2, word.U64>:
  match wait:
    case Call{_, _, word.U64{n, _}, coin, _} <> _ <> _:
      action = vm.Def.action(book, nanobend.Book.def(book, n))
      legacy = U32.is_eq(action, vm.Typ.actn(book))
      Bool.pick(Maybe<&2, word.U64>, legacy, None{}, Some{coin})
    case _:
      None{}

def Exec.select(balance: Maybe<&2, word.U64>, actn: nanobend.Val, e: Exec) ->
  Result<&2, &2, String, Exec>:
  match balance actn:
    case None{} a:
      Exec.actn(a, e, 0n)
    case Some{_} nanobend.VInj{_, False{}, a}:
      Exec.actn(a, e, 0n)
    case Some{coin} nanobend.VInj{_, True{}, _}:
      Done{Exec.answer(e, [coin])}
    case _ _:
      Fail{"no such action"}

# The mains waiting, the last having left this state.
def Call.keep(wait: List<&2, Call>, stat: nanobend.Val) -> List<&2, Call>:
  match wait:
    case Call{self, from, n, coin, _} <> wait:
      Call{self, from, n, coin, stat} <> wait
    case Nil{}:
      Nil{}

# e, the main that waits last having left this state.
def Exec.keep(+e: Exec, stat: nanobend.Val) -> Exec:
  Exec.wait(e, Call.keep(Exec.calls(e), stat))

def Exec.done.go(
  +e: Exec, stat: nanobend.Val, retr: nanobend.Val, wait: List<&2, Call>
) -> Result<&2, &2, String, Exec>:
  match wait:
    case Call{self, from, n, coin, _} <> c <> wait:
      e = Exec.put(e, self, state.Cont{coin, n, stat})
      Exec.call(Exec.give(Exec.wait(e, c <> wait), retr))
    case _:
      Done{Exec.wait(e, Nil{})}

# The main that waits last is Done: the body's own ends the run (no main
# waits); a contract's leaves its state, and the answer goes to the main
# that waited for it.
def Exec.done(+e: Exec, stat: nanobend.Val, retr: nanobend.Val) ->
  Result<&2, &2, String, Exec>:
  Exec.done.go(e, stat, retr, Exec.calls(e))

def Exec.step.exec(+e: Exec, actn: nanobend.Val, stat: nanobend.Val) ->
  Result<&2, &2, String, Exec>:
  balance = Call.balance(Exec.book(e), Exec.calls(e))
  do Result<&2, &2, String, Exec>:
    e : Exec <- Exec.select(balance, actn, Exec.keep(e, stat))
    Exec.call(e)

def Exec.step.go(e: Exec, io: nanobend.Val) -> Result<&2, &2, String, Exec>:
  match io:
    case nanobend.VInj{_, True{}, nanobend.VTup{_, actn, stat}}:
      Exec.step.exec(e, actn, stat)
    case nanobend.VInj{_, False{}, nanobend.VTup{_, stat, retr}}:
      Exec.done(e, stat, retr)
    case _:
      Fail{"no such IO"}

# Follows the IO that the last main gave: an Exec's action is done and
# the main called again; a Done is taken.
def Exec.step(+e: Exec) -> Result<&2, &2, String, Exec>:
  Exec.step.go(e, Exec.gave(e))

def Exec.loop.go(
  r: Result<&2, &2, String, Exec>, rest: Exec -> Result<&2, &2, String, Exec>
) -> Result<&2, &2, String, Exec>:
  match r:
    case Fail{why}:
      Fail{why}
    case Done{Exec{book, root, high, heat, code, Nil{}, main, gave, sent, met}}:
      Done{Exec{book, root, high, heat, code, Nil{}, main, gave, sent, met}}
    case Done{e}:
      rest(e)

# Follows the IO of the last main, and of each main that it leads to,
# until the body's own is Done, in `turns` steps at the most.
def Exec.loop(turns: Nat, e: Exec) -> Result<&2, &2, String, Exec>:
  match turns:
    case 0n:
      Fail{"out of work"}
    case 1n+turns:
      Exec.loop.go(Exec.step(e), e => Exec.loop(turns, e))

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

# Whether a body's last definition is a main of a body's state.
def Tx.apply.main(+book: nanobend.Book, stat: Maybe<&2, U32>) -> Bool:
  match stat:
    case None{}:
      False{}
    case Some{stat}:
      Typ.body(book, stat)

# Whether a state's cells are no more than a room: of no room, no.
def Tx.apply.fits(root: state.Tree, room: Maybe<&2, Nat>) -> Bool:
  match room:
    case None{}:
      False{}
    case Some{room}:
      Maybe.is_some(&2, Nat, state.Tree.left(root, room))

# What a body's run leaves, after the state `paid`: its own Book and
# state, kept, if the work left pays the state's new cells (Tree.pay) and
# they grew by no more cells than `room`; else `paid`, and why: out of
# work first. A Tx that ran spends the larger of its work and 2^8 a cold
# read of its runs (NanoBend's far rule): it leaves the lesser of the
# work left and what its cold reads left of all that it asked for.
# The work left after a state's new cells were paid, KEEP_WORK each (if
# it pays them: Tree.pay).
def Tx.apply.left(root: state.Tree, +work: Nat) -> Nat:
  +room = Nat.div(work, nanobend.KEEP_WORK())
  rest = Maybe.default(&2, Nat, state.Tree.news(root, room), room)
  Nat.sub(work, Nat.mul(nanobend.KEEP_WORK(), Nat.sub(room, rest)))

def Tx.apply.end(
  +book: vm.Vm,
  +paid: state.Tree,
  room: Nat,
  r: Result<&2, &2, String, Exec>
) -> Land:
  match r:
    case Fail{why}:
      Land{book, paid, why, 0n}
    case Done{Exec{
      +next,
      +root,
      high,
      nanobend.Heat{+work, cells, hot, spare},
      code,
      wait,
      fun,
      gave,
      sent,
      _
    }}:
      most = Nat.add(state.Tree.size(paid), room)
      pays = state.Tree.pay(root, work)
      fits = Tx.apply.fits(root, nanobend.Nat.left(most, code))
      left = Nat.min(Tx.apply.left(root, work), spare)
      word.Bool.if(
        Land,
        pays,
        u => Bool.pick(
          Land,
          fits,
          Land{next, state.Tree.kept(root), "", left},
          Land{book, paid, "out of size", 0n}
        ),
        u => Land{book, paid, "out of work", 0n}
      )

def Tx.apply.run(e: Exec, turns: Nat) -> Result<&2, &2, String, Exec>:
  do Result<&2, &2, String, Exec>:
    e : Exec <- Exec.call(e)
    Exec.loop(turns, e)

# The body's run, if the Tx reached what its code calls into and its last
# definition is a main: `left` is the work after the reach. The run
# starts with no cell born (the keep of `paid` forgot the hand's), no hot
# page, and all the Tx's work for its cold reads to count.
def Tx.apply.reached(
  +book: vm.Vm,
  +paid: state.Tree,
  +from: hash.Hash,
  high: word.U64,
  +work: Nat,
  room: Nat,
  body: nanobend.Body,
  reached: Maybe<&2, vm.Reach>
) -> Land:
  match body reached:
    case _ None{}:
      Land{book, paid, "body: out of work", 0n}
    case nanobend.Body{b, None{}} Some{r}:
      Land{book, paid, "body: its last definition is not a main", 0n}
    case nanobend.Body{+b, Some{+last}} Some{vm.Reach{next, left}}:
      main = Tx.apply.main(b, vm.Def.main(False{}, b, last))
      +zero = word.U64.zero()
      stat = nanobend.Val.sign(nanobend.VOne{}, False{})
      wait = {[Call{from, from, zero, zero, stat}] : List<&2, Call>}
      turns = Nat.add(2n, Nat.div(work, WORK_CALL()))
      fun = nanobend.Def.fun(last)
      none = vm.Data.val([], 0n)
      heat = Heat.work(nanobend.Heat.start(work), left)
      e = {Exec{next, paid, high, heat, 0n, wait, fun, none, zero, 0n} : Exec}
      word.Bool.if(
        Land,
        main,
        u => Tx.apply.end(book, paid, room, Tx.apply.run(e, turns)),
        u => Land{book, paid, "body: its last definition is not a main", 0n}
      )

# The body's run, if it loaded: no file is reached yet, and the body's
# load costs no work; then the Tx reaches the files that the body's code
# calls into, before its last definition is asked to be a main.
def Tx.apply.body(
  +book: vm.Vm,
  +paid: state.Tree,
  +from: hash.Hash,
  high: word.U64,
  +work: Nat,
  room: Nat,
  body: Result<&2, &2, String, nanobend.Body>
) -> Land:
  match book body:
    case old Fail{why}:
      Land{book, paid, "body: " ++ why, 0n}
    case vm.Vm{old, files} Done{nanobend.Body{+b, +last}}:
      next = {vm.Vm{b, vm.Files.fresh(files)} : vm.Vm}
      calls = nanobend.Body.calls(nanobend.Body{b, last})
      reached = vm.Vm.reach(next, calls, work)
      body = {nanobend.Body{b, last} : nanobend.Body}
      Tx.apply.reached(book, paid, from, high, work, room, body, reached)

# A valid Tx applied: the fee is paid and the key is the next; then the
# body runs.
def Tx.apply.paid(
  +book: vm.Vm,
  +root: state.Tree,
  +t: tx.Tx,
  high: word.U64,
  coin: word.U64
) -> Land:
  match t:
    case tx.Tx{+from, next, fees, work, size, salt, body, sign, name}:
      coin = word.U64.sub(coin, fees)
      paid = state.State.set(root, from, state.User{next, coin})
      +paid = state.Tree.kept(paid)
      bytes = word.U64.from_nat(tx.Tx.bytes(t))
      room = word.U64.size(word.U64.shrn(word.U64.sub(size, bytes), 4n))
      load = nanobend.Book.body(vm.Vm.book(book), Bytes.text(body))
      Tx.apply.body(book, paid, from, high, word.U64.size(work), room, load)

def Tx.apply.go(
  net: tx.Net,
  book: vm.Vm,
  root: state.Tree,
  +t: tx.Tx,
  kept: hash.Hash,
  high: word.U64,
  +fees: word.U64,
  size: word.U64,
  from: Maybe<&2, state.Entry>
) -> Result<&2, &2, String, Land>:
  match from:
    case Some{state.User{key, +coin}}:
      bytes = word.U64.from_nat(tx.Tx.bytes(t))
      word.Bool.if(
        Result<&2, &2, String, Land>,
        word.U64.is_lt(coin, fees),
        u => Fail{"the account cannot pay the fee"},
        u => word.Bool.if(
          Result<&2, &2, String, Land>,
          word.U64.is_lt(size, bytes),
          u => Fail{"size is less than the bytes of the transaction"},
          u => word.Bool.if(
            Result<&2, &2, String, Land>,
            tx.Tx.signed(net, t, kept, key),
            u => Done{Tx.apply.paid(book, root, t, high, coin)},
            u => Fail{"the signature is not of the account's key"}
          )
        )
      )
    case _:
      Fail{"the account cannot pay the fee"}

# Applies t to the state `root`, in a block of this height. Fail, with
# why, if t is not valid there: then nothing changed, and a block that
# holds it is not valid. A Tx is valid if its account can pay the fee,
# its size covers its bytes, and its signature is of the account's key
# (`kept`: what its giver remembers that the signature opened to).
# Else Done: the fee is paid and the key is the next; then the body runs
# on that state, and what it did stays, unless it failed, or grew the
# state (sized as a tree) and the Book by more cells than the Tx's size
# pays, 16 bytes each. `why` says how it failed (empty if it ran). A body
# that is no program, or whose last definition is no main, fails as any
# other: a key signs once, so what it signed must be able to land.
def Tx.apply(
  net: tx.Net,
  book: vm.Vm,
  +root: state.Tree,
  +t: tx.Tx,
  kept: hash.Hash,
  high: word.U64
) -> Result<&2, &2, String, Land>:
  match t:
    case tx.Tx{from, next, fees, work, size, salt, body, sign, name}:
      from = state.State.get(root, from)
      Tx.apply.go(net, book, root, t, kept, high, fees, size, from)
