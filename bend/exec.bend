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
  16n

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

def Exec.pay(+e: Exec, +work: Nat) -> Result<&2, &2, String, Exec>:
  +left = Exec.work(e)
  Bool.pick(
    Result<&2, &2, String, Exec>,
    Nat.is_le(work, left),
    Done{Exec.left(e, Nat.sub(left, work))},
    Fail{"out of work"}
  )

def Exec.give(e: Exec, v: nanobend.Val) -> Exec:
  match e:
    case Exec{book, root, high, heat, code, wait, main, _, sent}:
      Exec{book, root, high, heat, code, wait, main, v, sent}

def Exec.root(e: Exec, root: state.Tree) -> Exec:
  match e:
    case Exec{book, _, high, heat, code, wait, main, gave, sent}:
      Exec{book, root, high, heat, code, wait, main, gave, sent}

def Exec.run.go(e: Exec, r: Result<&2, &2, String, nanobend.Run>) ->
  Result<&2, &2, String, Exec>:
  match r:
    case Fail{why}:
      Fail{why}
    case Done{nanobend.Run{gave, heat}}:
      Done{Exec.give(Exec.heat.put(e, heat), gave)}

def Exec.run(+e: Exec, f: nanobend.Fun, arg: nanobend.Val) ->
  Result<&2, &2, String, Exec>:
  Exec.run.go(e, nanobend.Fun.call(f, arg, Exec.heat(e)))

def Exec.book(e: Exec) -> nanobend.Book:
  match e:
    case Exec{book, root, high, heat, code, wait, main, gave, sent}:
      vm.Vm.book(book)

def Exec.calls(e: Exec) -> List<&2, Call>:
  match e:
    case Exec{book, root, high, heat, code, wait, main, gave, sent}:
      wait

def Call.code(wait: List<&2, Call>, book: nanobend.Book, main: nanobend.Fun) ->
  nanobend.Fun:
  match wait:
    case Call{self, from, word.U64{n, _}, coin, stat} <> _ <> _:
      nanobend.Def.fun(nanobend.Book.def(book, n))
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

def Exec.call.go(+e: Exec) -> Result<&2, &2, String, Exec>:
  arg = Exec.call.arg(e)
  Exec.run(Exec.born(e, CALL_CELLS()), Exec.call.code(e), arg)

def Exec.call(+e: Exec) -> Result<&2, &2, String, Exec>:
  do Result<&2, &2, String, Exec>:
    e : Exec <- Exec.pay(e, WORK_CALL())
    e : Exec <- Exec.call.go(e)
    return Exec.call.end(e)

def Exec.must(e: Exec, ok: Bool, why: String) -> Result<&2, &2, String, Exec>:
  Bool.pick(Result<&2, &2, String, Exec>, ok, Done{e}, Fail{why})

def Exec.why(what: String, r: Result<&2, &2, String, Exec>) ->
  Result<&2, &2, String, Exec>:
  match r:
    case Fail{why}:
      Fail{what ++ why}
    case Done{e}:
      Done{e}

def Exec.pay.many(+e: Exec, +price: Nat, +many: Nat) ->
  Result<&2, &2, String, Exec>:
  word.Bool.if(
    Result<&2, &2, String, Exec>,
    Nat.is_le(many, Nat.div(Exec.work(e), price)),
    u => Exec.pay(e, Nat.mul(many, price)),
    u => Fail{"out of work"}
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

def Val.parts(n: Nat, v: nanobend.Val) -> List<&2, nanobend.Val>:
  match n v:
    case 1n+n nanobend.VTup{_, a, v}:
      a <> Val.parts(n, v)
    case _ v:
      [v]

def Exec.defn.put(e: Exec, book: vm.Vm, more: Nat) -> Exec:
  match e:
    case Exec{_, root, high, heat, code, wait, main, gave, sent}:
      code = Nat.add(code, more)
      Exec{book, root, high, heat, code, wait, main, gave, sent}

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
    case Exec{book, root, high, heat, code, wait, main, gave, sent}:
      text = Bytes.text(Data.bytes(numbs, bytes.BNil{}))
      Exec.defn.end(e, many, vm.Vm.keep(book, text))

# Defn pays what reaching its file costs: REACH_WORK, then 8 times REACH_BYTE a
# number.
def Exec.defn(e: Exec, code: nanobend.Val) -> Result<&2, &2, String, Exec>:
  +numbs = Data.numbs(code)
  +many = List.length(&2, word.U64, numbs)
  each = Nat.mul(8n, nanobend.REACH_BYTE())
  do Result<&2, &2, String, Exec>:
    e : Exec <- Exec.pay(e, nanobend.REACH_WORK())
    e : Exec <- Exec.pay.many(e, each, many)
    Exec.defn.go(e, numbs, many)

def Exec.tree(e: Exec) -> state.Tree:
  match e:
    case Exec{book, root, high, heat, code, wait, main, gave, sent}:
      root

# What a walk that met `nodes` nodes and hashed `keys` keys counts beside
# its reads: WORK_NODE a node, and a key as Hash counts 4 numbers.
def Walk.work(nodes: Nat, keys: Nat) -> Nat:
  Nat.add(Nat.mul(nodes, WORK_NODE()), Nat.mul(keys, Nat.mul(4n, WORK_HASH())))

def Exec.walk.end(+e: Exec, more: Nat, t: nanobend.Toll) -> Result<&2, &2, String, Exec>:
  match t:
    case nanobend.Toll{work, seen}:
      e = Exec.heat.put(e, nanobend.Heat.seen.put(Exec.heat(e), seen))
      Exec.pay(e, Nat.add(work, more))

# e after a walk of the map that met `nodes` nodes and read the old cells
# `reads`, by their pages: paid at once from the work left, or out of work (the
# C's keep_pay: no page is read that the work left does not cover).
def Exec.walk(+e: Exec, more: Nat, reads: List<&2, Nat>) -> Result<&2, &2, String, Exec>:
  seen = nanobend.Heat.seen(Exec.heat(e))
  Exec.walk.end(e, more, nanobend.Seen.reads(reads, seen, 0n))

# e after a read of the entry at addr (the C's state_get): one walk.
def Exec.get(+e: Exec, +addr: hash.Hash) -> Result<&2, &2, String, Exec>:
  +root = Exec.tree(e)
  reads = state.State.get.reads(root, addr)
  Exec.walk(e, Walk.work(state.State.get.met(root, addr), 1n), reads)

# The C's state_put: two walks, and the cells that the put's hand made.
def Exec.put(+e: Exec, +addr: hash.Hash, +entry: state.Entry) -> Result<&2, &2, String, Exec>:
  +root = Exec.tree(e)
  reads = state.State.set.reads(root, addr)
  more = Walk.work(state.State.set.met(root, addr), state.State.set.hashed(root, addr))
  do Result<&2, &2, String, Exec>:
    e : Exec <- Exec.walk(e, more, reads)
    e : Exec = Exec.born(e, state.State.set.cells(root, addr, entry))
    return Exec.root(e, state.State.set(root, addr, entry))

# The contract at addr leaves a Busy (the C's send): as a put of the Busy.
def Exec.take(e: Exec, addr: hash.Hash) -> Result<&2, &2, String, Exec>:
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
  Result<&2, &2, String, Exec>:
  stat = {state.Cont{coin, main, Exec.gave(e)} : state.Entry}
  do Result<&2, &2, String, Exec>:
    e : Exec <- Exec.put(e, addr, stat)
    return Exec.answer(e, Hash.numbs(addr))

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
  +key = word.U64.lo(init)
  fun = nanobend.Def.fun(d)
  do Result<&2, &2, String, Exec>:
    e : Exec <- Exec.pay(e, WORK_INST())
    e : Exec <- Exec.get(e, addr)
    e : Exec <- Exec.must(e, known, "Inst: the Book has no such entry")
    e : Exec <- Exec.must(e, fits, "Inst: not a main and the init of its state")
    e : Exec <- Exec.must(e, Exec.inst.free(at), "Inst: the address is taken")
    e : Exec <- Exec.why("Inst: ", Exec.run(e, fun, argm))
    Exec.inst.end(e, addr, Exec.inst.coin(at), main)

def Exec.inst.of(e: Exec, parts: List<&2, nanobend.Val>) ->
  Result<&2, &2, String, Exec>:
  match parts:
    case main <> init <> salt <> argm <> Nil{}:
      main = nanobend.Val.numb(main)
      init = nanobend.Val.numb(init)
      salt = nanobend.Val.numb(salt)
      Exec.inst.go(e, main, init, salt, argm)
    case _:
      Fail{"Inst: no such action"}

# Inst: (main, init, salt, argm). An account already at the address came of
# Sends to it: the contract takes its coin.
def Exec.inst(e: Exec, v: nanobend.Val) -> Result<&2, &2, String, Exec>:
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
  Result<&2, &2, String, Exec>:
  match left:
    case None{}:
      Fail{"Send: not enough coin"}
    case Some{left}:
      Exec.put(e, self, left)

def Exec.send.take.go(+e: Exec, +coin: word.U64, wait: List<&2, Call>) ->
  Result<&2, &2, String, Exec>:
  match wait:
    case Call{+self, from, n, _, stat} <> Nil{}:
      at = state.State.get(Exec.tree(e), self)
      do Result<&2, &2, String, Exec>:
        e : Exec <- Exec.get(e, self)
        Exec.send.put(e, self, Exec.send.from(at, coin))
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

# The sender: the Tx's account if its main is the only one waiting, else the
# contract whose main waits last.
def Exec.send.take(+e: Exec, coin: word.U64) -> Result<&2, &2, String, Exec>:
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
) -> Result<&2, &2, String, Exec>:
  do Result<&2, &2, String, Exec>:
    e : Exec <- Exec.take(e, addr)
    return Exec.send.into(e, coin, argm, into)

def Exec.send.give(
  +e: Exec,
  +addr: hash.Hash,
  +coin: word.U64,
  argm: nanobend.Val,
  to: Maybe<&2, state.Entry>
) -> Result<&2, &2, String, Exec>:
  match to:
    case None{}:
      do Result<&2, &2, String, Exec>:
        e : Exec <- Exec.put(e, addr, state.User{addr, coin})
        return Exec.answer(e, [])
    case Some{state.User{key, have}}:
      have = word.U64.add(have, coin)
      do Result<&2, &2, String, Exec>:
        e : Exec <- Exec.put(e, addr, state.User{key, have})
        return Exec.answer(e, [])
    case Some{state.Cont{have, n, stat}}:
      have = word.U64.add(have, coin)
      into = {Call{addr, Exec.self(e), n, have, stat} : Call}
      Exec.send.in(e, addr, coin, argm, into)
    case Some{state.Busy{}}:
      Fail{"Send: the contract is waiting"}

def Exec.send.to(
  +e: Exec, +addr: hash.Hash, coin: word.U64, argm: nanobend.Val
) -> Result<&2, &2, String, Exec>:
  to = state.State.get(Exec.tree(e), addr)
  do Result<&2, &2, String, Exec>:
    e : Exec <- Exec.get(e, addr)
    Exec.send.give(e, addr, coin, argm, to)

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
      Exec.send.go(e, vm.Val.hash(addr), nanobend.Val.numb(coin), argm)
    case _:
      Fail{"Send: no such action"}

# Send: (addr, coin, argm). To a contract: its main is called next, and the
# answer comes when it is Done.
def Exec.send(e: Exec, v: nanobend.Val) -> Result<&2, &2, String, Exec>:
  Exec.send.of(e, Val.parts(2n, v))

def Exec.hash(e: Exec, data: nanobend.Val) -> Result<&2, &2, String, Exec>:
  +numbs = Data.numbs(data)
  many = List.length(&2, word.U64, numbs)
  h = hash.Hash.of(Data.bytes(numbs, bytes.BNil{}))
  do Result<&2, &2, String, Exec>:
    e : Exec <- Exec.pay.many(e, WORK_HASH(), many)
    return Exec.answer(e, Hash.numbs(h))

# `way`: the signs + that the action is under. What the step gave is its answer,
# or the argm of the main to call.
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

def Exec.keep(+e: Exec, stat: nanobend.Val) -> Exec:
  Exec.wait(e, Call.keep(Exec.calls(e), stat))

def Exec.done.go(
  +e: Exec, stat: nanobend.Val, retr: nanobend.Val, wait: List<&2, Call>
) -> Result<&2, &2, String, Exec>:
  match wait:
    case Call{self, from, n, coin, _} <> c <> wait:
      do Result<&2, &2, String, Exec>:
        e : Exec <- Exec.put(e, self, state.Cont{coin, n, stat})
        Exec.call(Exec.give(Exec.wait(e, c <> wait), retr))
    case _:
      Done{Exec.wait(e, Nil{})}

# Done: the body's own main ends the run; a contract's leaves its state, and the
# answer goes to the main that waited.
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

def Exec.step(+e: Exec) -> Result<&2, &2, String, Exec>:
  Exec.step.go(e, Exec.gave(e))

def Exec.loop.go(
  r: Result<&2, &2, String, Exec>, rest: Exec -> Result<&2, &2, String, Exec>
) -> Result<&2, &2, String, Exec>:
  match r:
    case Fail{why}:
      Fail{why}
    case Done{Exec{book, root, high, heat, code, Nil{}, main, gave, sent}}:
      Done{Exec{book, root, high, heat, code, Nil{}, main, gave, sent}}
    case Done{e}:
      rest(e)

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
      Land{vm.Vm.fill.put(book, end), root, why, 0n}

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
        u => Land{vm.Vm.fill.put(next, end), tree, "", work},
        u => Tx.apply.fail(book, root, from, user, "out of size")
      )

def Tx.apply.end(
  +book: vm.Vm,
  root: state.Tree,
  from: hash.Hash,
  user: state.Entry,
  room: Nat,
  r: Result<&2, &2, String, Exec>
) -> Land:
  match r:
    case Fail{why}:
      Tx.apply.fail(book, root, from, user, why)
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
      Tx.apply.sized(book, root, from, user, next, room, code, work, g)

# The fee's put pays its walks, then the body's main is called.
def Tx.apply.run(+e: Exec, owed: Nat, turns: Nat) -> Result<&2, &2, String, Exec>:
  do Result<&2, &2, String, Exec>:
    e : Exec <- Exec.pay(e, owed)
    e : Exec <- Exec.call(e)
    Exec.loop(turns, e)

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
  p: Paid,
  high: word.U64,
  +work: Nat,
  +room: Nat,
  body: nanobend.Body
) -> Land:
  match p body:
    case Paid{root, from, user, _, _, _, _} nanobend.Body{b, None{}}:
      Tx.apply.fail(book, root, from, user, "body: its last definition is not a main")
    case Paid{+root, +from, +user, paid, owed, born, seen}
      nanobend.Body{+b, Some{+last}}:
      next = vm.Vm.body(book, b)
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
        Land,
        main,
        u => Tx.apply.end(book, root, from, user, room, Tx.apply.run(e, owed, turns)),
        u => Tx.apply.fail(book, root, from, user, "body: its last definition is not a main")
      )

# The body's load costs no work.
def Tx.apply.body(
  +book: vm.Vm,
  p: Paid,
  high: word.U64,
  +work: Nat,
  room: Nat,
  body: Result<&2, &2, String, nanobend.Body>
) -> Land:
  match p body:
    case Paid{root, from, user, _, _, _, _} Fail{why}:
      Tx.apply.fail(book, root, from, user, "body: " ++ why)
    case p Done{nanobend.Body{+b, +last}}:
      body = {nanobend.Body{b, last} : nanobend.Body}
      Tx.apply.reached(book, p, high, work, room, body)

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
  +book: vm.Vm,
  +root: state.Tree,
  +t: tx.Tx,
  high: word.U64,
  coin: word.U64,
  +work: Nat,
  +room: Nat,
  seen: nanobend.Seen
) -> Land:
  match t:
    case tx.Tx{+from, next, fees, _, size, salt, body, sign, name}:
      +user = {state.User{next, word.U64.sub(coin, fees)} : state.Entry}
      paid = state.State.set(root, from, user)
      nodes = Walk.work(state.State.set.met(root, from), state.State.set.hashed(root, from))
      born = state.State.set.cells(root, from, user)
      toll = nanobend.Seen.reads(state.State.set.reads(root, from), seen, 0n)
      p = Tx.apply.put(root, from, user, paid, nodes, born, toll)
      load = nanobend.Book.body(vm.Vm.book(book), Bytes.text(body))
      Tx.apply.body(book, p, high, work, room, load)

# A Tx's room, in cells: what its size gives beside its bytes, 16 bytes each.
def Tx.room(+size: word.U64, +bytes: word.U64) -> Nat:
  +over = word.U64.is_lt(size, bytes)
  more = word.U64.sub(Bool.pick(word.U64, over, bytes, size), bytes)
  word.U64.size(word.U64.shrn(more, 4n))

def Tx.apply.go(
  net: tx.Net,
  book: vm.Vm,
  root: state.Tree,
  +t: tx.Tx,
  high: word.U64,
  from: Maybe<&2, state.Entry>,
  nodes: Nat,
  toll: nanobend.Toll
) -> Result<&2, &2, String, Land>:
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
        Result<&2, &2, String, Land>,
        unpaid || word.U64.is_lt(coin, fees),
        u => Fail{
          Bool.pick(String, unpaid, "the work does not pay its account's walk",
            "the account cannot pay the fee")
        },
        u => word.Bool.if(
          Result<&2, &2, String, Land>,
          least,
          u => Fail{"the work or the size is under a Tx's least"},
          u => word.Bool.if(
            Result<&2, &2, String, Land>,
            tx.Tx.signed(net, t, key),
            u => Done{Tx.apply.paid(book, root, t, high, coin, left, room, seen)},
            u => Fail{"the signature is not of the account's key"}
          )
        )
      )
    case _ _ _:
      Fail{"the account cannot pay the fee"}

# Fail if t is not valid there (its account cannot pay the fee, its work or
# its room is under a Tx's least, or its signature is not of the account's
# key): nothing changed, and a block that holds it is not valid. Else Done:
# the fee is paid and the key is the next, its account's walk paid from its
# work; the body's state is kept if it ran and its room pays the cells that
# the Tx writes, 16 bytes each, else the state after its fee alone (SPEC 8).
# A body that is no program fails as any other: a key signs once, so what it
# signed must be able to land.
def Tx.apply(
  net: tx.Net,
  book: vm.Vm,
  +root: state.Tree,
  +t: tx.Tx,
  high: word.U64
) -> Result<&2, &2, String, Land>:
  match t:
    case tx.Tx{+from, next, fees, work, size, salt, body, sign, name}:
      nodes = state.State.get.met(root, from)
      reads = state.State.get.reads(root, from)
      toll = nanobend.Seen.reads(reads, nanobend.Seen.none(), 0n)
      entry = state.State.get(root, from)
      Tx.apply.go(net, book, root, t, high, entry, nodes, toll)
