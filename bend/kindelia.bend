# Kindelia
# ========
#
# The reference client, in Bend: one program, built from this file. USAGE
# says its commands. Each file beside this one is one type and what is
# done with it; they are read in this order, each after what it needs.
#
# Here the options are no global: as the command line set them, they are
# the first field of its Args. OFF and ON are texts, where the C's are
# places in memory. A command's words and peers are lists, as long as
# the command line. What dies in the C fails here with what it would
# say (a Result), and main dies of it. A text is a String, a char a
# byte, and what the C prints on a Bytes is given: so the action that a
# command's body does is a text made by Actn.send, Actn.inst and
# Actn.defn, which the C writes where it reads the command. The network's
# two numbers are a tx.Net, which comes first where it is needed.
#
# The wallet's effects are Base's: a TCP socket to the node, files, and
# the lines it prints (say). What the node says is read until it hangs
# up, by a count of reads that no answer reaches.
#
# The node (kindelia node) follows no other node's blocks yet (see
# node.bend). Its loop has no select: at each turn it waits on its UDP
# socket (Base's try_recv), 20 ms at the most, or not at all while it
# mines or a peer's Tx waits, takes the first Tx that waits at each peer,
# then asks each HTTP connection for what it has (http.bend); the
# miners are the loop's own slices (node.bend). mkdir is the system's
# command.

import Base
import ./word.bend as word
import ./bytes.bend as bytes
import ./hash.bend as hash
import ./sign.bend as sign
import ./nanobend.bend as nanobend
import ./state.bend as state
import ./vm.bend as vm
import ./tx.bend as tx
import ./exec.bend as exec
import ./block.bend as block
import ./chain.bend as chain
import ./net.bend as net
import ./node.bend as node
import ./http.bend as http
import ./disk.bend as disk

# Types
# -----

# An option that is OFF takes no value: given, it is ON.
type Opt is Data:
  Opt{name: String, value: Maybe<&2, String>}

type Args is Data:
  Args{
    opts: List<&2, Opt>,
    word: List<&2, String>,
    peer: List<&2, String>,
    cells: word.U64,
    work: word.U64
  }

def Laid() -> Type:
  File & chain.Chain & Nat

def Copy() -> Type:
  File & File & Bool

def Node.Web() -> Type:
  Listener & List<&1, http.Conn>

# Constants
# ---------

def USAGE() -> String:
  String.concat([
    "kindelia node [--dir DIR] [--net START:LEVEL] [--port N] [--http N]\n",
    "              [--open] [--peer HOST:PORT].. [--mine ADDR] [--threads N]\n",
    "kindelia key [FILE]                      a wallet's address on the",
    " node's\n",
    "                                         network; the file is made if",
    " new\n",
    "kindelia send TO KI                      pays KI to the address TO\n",
    "kindelia deploy FILE.nb                  adds a file to the Book, and\n",
    "                                         says its entries' numbers\n",
    "kindelia make MAIN INIT SALT [NUMBER]..  makes a contract\n",
    "kindelia call ADDR KI [NUMBER]..         pays and calls a contract\n",
    "                                         (an address is four NUMBERs)\n",
    "kindelia run FILE.nb                     a transaction with this body\n",
    "wallet commands take [--wallet FILE] [--node HOST:PORT] [--fee UNITS]\n",
    "                     [--work N] [--size BYTES]: without --size, a Tx\n",
    "                     asks for its bytes and the cells its kind needs\n"
  ])

def OFF() -> String:
  ""

def ON() -> String:
  "1"

def BODY_HEAD() -> String:
  String.concat([
    "S = ",
    nanobend.Sym.top(),
    " | ",
    nanobend.Sym.top(),
    ";\nmain : S & @0 & U64 & U64 & @1 ",
    nanobend.Sym.to(),
    " (S & @1) | (@2 & S) = ",
    nanobend.Sym.lam(),
    "! ",
    nanobend.Sym.lam(),
    "{\n  -: ",
    nanobend.Sym.lam(),
    "$ ",
    nanobend.Sym.lam(),
    "-x. +("
  ])

def BODY_TAIL() -> String:
  String.concat([
    ", +$);\n  +: ",
    nanobend.Sym.lam(),
    "$ ",
    nanobend.Sym.lam(),
    "-x. -(-$, -$);\n};\n"
  ])

def OPTS() -> List<&2, Opt>:
  [
    Opt{"--dir", Some{".chain"}},
    Opt{"--net", None{}},
    Opt{"--port", Some{"42000"}},
    Opt{"--http", Some{"8420"}},
    Opt{"--open", Some{OFF()}},
    Opt{"--peer", None{}},
    Opt{"--mine", None{}},
    Opt{"--threads", Some{"1"}},
    Opt{"--wallet", Some{"wallet.key"}},
    Opt{"--node", Some{"127.0.0.1:8420"}},
    Opt{"--fee", Some{"1000"}},
    Opt{"--work", Some{"8388608"}},
    Opt{"--size", Some{"0"}}
  ]

# Opt
# ---

def Opt.find(opts: List<&2, Opt>, +name: String) -> Maybe<&2, Opt>:
  match opts:
    case Nil{}:
      None{}
    case Opt{+n, v} <> opts:
      word.Bool.if(
        Maybe<&2, Opt>,
        String.eq(n, name),
        u => Some{Opt{n, v}},
        u => Opt.find(opts, name)
      )

def Opt.value(o: Maybe<&2, Opt>) -> Maybe<&2, String>:
  match o:
    case None{}:
      None{}
    case Some{Opt{name, value}}:
      value

def Opt.text(opts: List<&2, Opt>, name: String) -> Maybe<&2, String>:
  Opt.value(Opt.find(opts, name))

def Opt.word(opts: List<&2, Opt>, name: String) -> String:
  Maybe.default(&2, String, Opt.text(opts, name), "")

def Opt.numb(opts: List<&2, Opt>, name: String) -> word.U64:
  word.U64.numb(Opt.word(opts, name), 10)

def Opt.set(opts: List<&2, Opt>, +name: String, +value: String) ->
  List<&2, Opt>:
  match opts:
    case Nil{}:
      Nil{}
    case Opt{+n, v} <> opts:
      same = String.eq(n, name)
      v = Bool.pick(Maybe<&2, String>, same, Some{value}, v)
      Opt{n, v} <> Opt.set(opts, name, value)

# Args
# ----

def Args.opts(a: Args) -> List<&2, Opt>:
  match a:
    case Args{opts, word, peer, cells, work}:
      opts

def Args.word(a: Args) -> List<&2, String>:
  match a:
    case Args{opts, word, peer, cells, work}:
      word

def Args.peer(a: Args) -> List<&2, String>:
  match a:
    case Args{opts, word, peer, cells, work}:
      peer

def Args.cells(a: Args) -> word.U64:
  match a:
    case Args{opts, word, peer, cells, work}:
      cells

def Args.work(a: Args) -> word.U64:
  match a:
    case Args{opts, word, peer, cells, work}:
      work

def Args.at(a: Args, i: Nat) -> String:
  Maybe.default(&2, String, List.get(&2, String, Args.word(a), i), "")

def Args.ask(a: Args, cells: word.U64, work: word.U64) -> Args:
  match a:
    case Args{opts, word, peer, _, _}:
      Args{opts, word, peer, cells, work}

def Args.read.word(a: Args, w: String) -> Args:
  match a:
    case Args{opts, word, peer, cells, work}:
      Args{opts, List.append(&2, String, word, [w]), peer, cells, work}

def Args.read.set(a: Args, +name: String, +value: String) -> Args:
  match a:
    case Args{opts, word, +peer, cells, work}:
      more = List.append(&2, String, peer, [value])
      peer = Bool.pick(List<&2, String>, String.eq(name, "--peer"), more, peer)
      Args{Opt.set(opts, name, value), word, peer, cells, work}

def Args.read.end(a: Args) -> Args:
  match a:
    case Args{+opts, word, peer, cells, _}:
      Args{opts, word, peer, cells, Opt.numb(opts, "--work")}

def Args.read.opt(
  +w: String,
  +a: Args,
  rest: Maybe<&2, String> -> Args -> Result<&2, &2, String, Args>,
  o: Maybe<&2, Opt>
) -> Result<&2, &2, String, Args>:
  match o:
    case None{}:
      Fail{String.append("unknown option ", w)}
    case Some{Opt{name, value}}:
      +off = String.eq(Maybe.default(&2, String, value, "?"), OFF())
      want = Bool.pick(Maybe<&2, String>, off, None{}, Some{w})
      rest(want, Bool.pick(Args, off, Args.read.set(a, w, ON()), a))

def Args.read.one(
  +w: String,
  +a: Args,
  rest: Maybe<&2, String> -> Args -> Result<&2, &2, String, Args>,
  dash: Bool
) -> Result<&2, &2, String, Args>:
  match dash:
    case False{}:
      rest(None{}, Args.read.word(a, w))
    case True{}:
      Args.read.opt(w, a, rest, Opt.find(Args.opts(a), w))

# `want`: the option that waits for its value.
def Args.read.go(argv: List<&2, String>, want: Maybe<&2, String>, a: Args) ->
  Result<&2, &2, String, Args>:
  match argv want:
    case Nil{} None{}:
      Done{Args.read.end(a)}
    case Nil{} Some{name}:
      Done{Args.read.end(Args.read.set(a, name, ""))}
    case w <> argv Some{name}:
      Args.read.go(argv, None{}, Args.read.set(a, name, w))
    case +w <> argv None{}:
      Args.read.one(
        w,
        a,
        want => a => Args.read.go(argv, want, a),
        String.starts_with(w, "--")
      )

def Args.read(argv: List<&2, String>) -> Result<&2, &2, String, Args>:
  a = {Args{OPTS(), Nil{}, Nil{}, word.U64{64, 0}, word.U64.zero()} : Args}
  Args.read.go(argv, None{}, a)

# String
# ------

def String.after(text: String, +key: String) -> Maybe<&2, String>:
  match text:
    case SNil{}:
      Bool.pick(Maybe<&2, String>, String.is_empty(key), Some{SNil{}}, None{})
    case SCon{+c, +t}:
      +text = {SCon{c, t} : String}
      word.Bool.if(
        Maybe<&2, String>,
        String.starts_with(text, key),
        u => Some{String.drop(text, String.length(key))},
        u => String.after(t, key)
      )

def String.skip(text: String, c: U32) -> String:
  match text:
    case SNil{}:
      SNil{}
    case SCon{+h, +t}:
      Bool.pick(String, U32.is_eq(Char.to_u32(h), c), t, SCon{h, t})

# Node
# ----

# The network that --net names, START:LEVEL as they print (the main network's
# start is not set: a node runs the network it is told; the C's node_network).
def Node.network.of(+text: String, level: Maybe<&2, String>) -> IO(tx.Net):
  match level:
    case Some{+level}:
      +start = word.U64.numb(text, 10)
      +lv = word.U64.lo(word.U64.numb(level, 10))
      same = String.concat([word.U64.show(start), ":", U32.show(lv)])
      word.Bool.if(
        IO(tx.Net),
        String.eq(same, text),
        u => IO.pure(tx.Net, tx.Net{start, word.U64.from_u32(lv)}),
        u => bytes.die(tx.Net, "--net takes the network: START:LEVEL")
      )
    case None{}:
      bytes.die(tx.Net, "--net takes the network: START:LEVEL")

def Node.network.text(net: Maybe<&2, String>) -> IO(tx.Net):
  match net:
    case Some{+text}:
      Node.network.of(text, String.after(text, ":"))
    case None{}:
      bytes.die(tx.Net, "--net takes the network: START:LEVEL")

def Node.network(a: Args) -> IO(tx.Net):
  Node.network.text(Opt.text(Args.opts(a), "--net"))

# The directory of a network's files, DIR/START.LEVEL (SPEC 10), so no
# directory holds two networks' files; with room left for "/blocks".
def Node.files(+dir: String, +home: tx.Net) -> IO(String):
  match home:
    case tx.Net{start, level}:
      +files = String.concat([dir, "/", word.U64.show(start), ".", word.U64.show(level)])
      word.Bool.if(
        IO(String),
        Nat.is_lt(1016n, String.length(files)),
        u => bytes.die(String, "--dir is too long"),
        u => IO.pure(String, files)
      )

def Node.run.chain.end(c: chain.Chain, path: String, ok: Bool) ->
  IO(chain.Chain):
  match ok:
    case False{}:
      bytes.die(chain.Chain, String.append("cannot write ", path))
    case True{}:
      IO.pure(chain.Chain, c)

def Node.run.chain.cut(path: String, cut: Nat) -> IO(Bool):
  match cut:
    case 0n:
      IO.pure(Bool, True{})
    case 1n+less:
      size = Nat.show(Nat.add(1n, less))
      line = String.concat(["kindelia: ", path, ": ", size, " bytes cut\n"])
      line = bytes.Bytes.print(bytes.BNil{}, line)
      bytes.Bytes.save("/dev/stderr", "a", line)

def Node.run.chain.some(
  +n: U32, read: File & Result<&1, &1, U32 & String, List<&2, U32>>
) -> File & Maybe<&2, bytes.Bytes>:
  match read:
    case (file, Fail{why}):
      (file, None{})
    case (file, Done{+data}):
      whole = Nat.is_eq(List.length(&2, U32, data), U32.to_nat(n))
      b = {Some{bytes.Bytes.from_list(data)} : Maybe<&2, bytes.Bytes>}
      (file, Bool.pick(Maybe<&2, bytes.Bytes>, whole, b, None{}))

def Node.run.chain.read.if(file: File, +n: U32, none: Bool) ->
  IO(File & Maybe<&2, bytes.Bytes>):
  match none:
    case True{}:
      b = {Some{bytes.BNil{}} : Maybe<&2, bytes.Bytes>}
      IO.pure(File & Maybe<&2, bytes.Bytes>, (file, b))
    case False{}:
      do IO<File & Maybe<&2, bytes.Bytes>>:
        read : File & Result<&1, &1, U32 & String, List<&2, U32>> <-
          File.read_bytes(file, n)
        return Node.run.chain.some(n, read)

def Node.run.chain.read(file: File, +n: U32) ->
  IO(File & Maybe<&2, bytes.Bytes>):
  Node.run.chain.read.if(file, n, U32.is_eq(n, 0))

def Node.run.chain.many.if(file: File, n: U32, small: Bool) ->
  IO(File & Maybe<&2, bytes.Bytes>):
  match small:
    case True{}:
      Node.run.chain.read(file, n)
    case False{}:
      b = {None{} : Maybe<&2, bytes.Bytes>}
      IO.pure(File & Maybe<&2, bytes.Bytes>, (file, b))

# None if `size` is over 2^20 (no part of a record is), or more than the file
# has.
def Node.run.chain.many(file: File, size: word.U64) ->
  IO(File & Maybe<&2, bytes.Bytes>):
  match size:
    case word.U64{+lo, hi}:
      small = Bool.and(U32.is_eq(hi, 0), U32.is_lt(lo, 1048577))
      Node.run.chain.many.if(file, lo, small)

# The state on the disk
# ---------------------
#
# A pure step that meets a part of the state not in memory says so
# (Node.wait); the loop reads that cell from the state's files and does the
# step again from the node as it was, with the cell in the state and in every
# state held on the line (Chain.fill). Once a turn the cells that blocks kept
# are written (Chain.out), and after every CUT-th block the state is let go
# of (Chain.cut): memory holds what CUT blocks and the Txs between read.

def Disk.CUT() -> U32:
  16

# A step that still waits after this many reads ends the node.
def Disk.TRIES() -> Nat:
  65536n

# The directory of the blocks file `path` (DIR/blocks).
def Disk.dir(+path: String) -> String:
  String.take(path, Nat.sub(String.length(path), 7n))

def Disk.stat.type(+book: nanobend.Book, main: word.U64) -> U32:
  d = nanobend.Book.def(book, word.U64.lo(main))
  Maybe.default(&2, U32, vm.Def.main(book, d), 0)

# The cell a step waits for: a map's, or a value's of the type t.
type Need is Data:
  NMap{at: Nat}
  NVal{at: Nat, t: U32}

def Need.pause(+at: Nat, w: exec.Pause) -> Need:
  match w:
    case exec.PMap{key, e}:
      NMap{at}
    case exec.PVal{a, t, e}:
      NVal{at, t}
    case exec.PRun{t, ran, e, then}:
      NVal{at, t}

def Need.of(s: exec.Stop) -> Maybe<&2, Need>:
  match s:
    case exec.Wants{at, exec.Rest{book, root, from, user, room, w, turns}}:
      Some{Need.pause(at, w)}
    case exec.Wants{at, k}:
      Some{NMap{at}}
    case exec.Lack{at, t}:
      Some{NVal{at, t}}
    case exec.Stall{at, t, ran, e, then}:
      Some{NVal{at, t}}
    case exec.Hold{at, w, turns}:
      Some{Need.pause(at, w)}
    case exec.Want{at, key}:
      Some{NMap{at}}
    case exec.Why{why}:
      None{}

def Need.show(n: Maybe<&2, Need>) -> String:
  match n:
    case Some{NMap{at}}:
      String.append(word.U64.show(word.U64.from_nat(at)), " (map)")
    case Some{NVal{at, t}}:
      String.append(word.U64.show(word.U64.from_nat(at)), " (value)")
    case None{}:
      "none"

# A map's cell: its first cell says how many to read.
def Disk.read.map(+dir: String, +at: Nat, +book: nanobend.Book) -> IO(exec.Read):
  stat = {
    main => w => disk.Disk.part(book, Disk.stat.type(book, main), w) :
    word.U64 -> word.U64 -> nanobend.Val
  }
  do IO<exec.Read>:
    head : bytes.Bytes <- disk.Disk.read(dir, at, 1n)
    n : Nat = Pair.fst(Nat, bytes.Reader, disk.Disk.map.size()(bytes.Left{head}))
    all : bytes.Bytes <- disk.Disk.read(dir, at, n)
    t : state.Tree = Pair.fst(state.Tree, bytes.Reader, disk.Disk.map(at, stat)(bytes.Left{all}))
    return exec.ReadMap{t}

def Disk.read.val(+dir: String, +at: Nat, +t: U32, +book: nanobend.Book) ->
  IO(exec.Read):
  do IO<exec.Read>:
    cell : bytes.Bytes <- disk.Disk.read(dir, at, 1n)
    v : nanobend.Val = Pair.fst(nanobend.Val, bytes.Reader, disk.Disk.value(book, at, t)(bytes.Left{cell}))
    return exec.ReadVal{v}

def Disk.read.need.go(+dir: String, +book: nanobend.Book, need: Maybe<&2, Need>) ->
  IO(Nat & exec.Read):
  match need:
    case Some{NMap{+at}}:
      do IO<Nat & exec.Read>:
        r : exec.Read <- Disk.read.map(dir, at, book)
        return (at, r)
    case Some{NVal{+at, t}}:
      do IO<Nat & exec.Read>:
        r : exec.Read <- Disk.read.val(dir, at, t, book)
        return (at, r)
    case None{}:
      bytes.die(Nat & exec.Read, "the state's files: a step waits for nothing")

def Disk.read.need(+dir: String, +book: nanobend.Book, need: Maybe<&2, Need>) ->
  IO(Nat & exec.Read):
  Disk.read.need.go(dir, book, need)

# The node with the cell read in its state and its states held.
def Disk.put(+n: node.Node, r: Nat & exec.Read) -> node.Node:
  match r:
    case (at, read):
      cells = word.Tab.set(exec.Read, word.Tip{}, U32.from_nat(at), read)
      c = chain.Chain.fill(node.Node.get.chain(n), cells)
      node.Node.set.chain(n, c)

def Disk.step.seen(
  -A: Type, +dir: String, +n: node.Node, w: Maybe<&2, exec.Stop>, m: A,
  again: node.Node -> IO(A)
) -> IO(A):
  match w:
    case None{}:
      IO.pure(A, m)
    case Some{s}:
      book = vm.Vm.book(chain.Chain.book(node.Node.get.chain(n)))
      +need = Need.of(s)
      do IO<A>:
        IO.print_err(String.append("disk: a step waits for cell ", Need.show(need)))
        r : Nat & exec.Read <- Disk.read.need(dir, book, need)
        again(Disk.put(n, r))

def Disk.wait(n: node.Node) -> Maybe<&2, exec.Stop>:
  node.Node.get.wait(n)

def Disk.wait.fst(r: node.Node & Bool) -> Maybe<&2, exec.Stop>:
  match r:
    case (n, b):
      node.Node.get.wait(n)

def Disk.write.outs(+dir: String, outs: List<&2, disk.Out>) -> IO(Unit):
  match outs:
    case Nil{}:
      IO.pure(Unit, Unit{})
    case disk.Out{+at, cells} <> outs:
      do IO<Unit>:
        disk.Disk.write(dir, at, cells)
        Disk.write.outs(dir, outs)

def Disk.fill.all(c: chain.Chain, cells: word.Tab<exec.Read>) -> chain.Chain:
  match cells:
    case word.Tip{}:
      c
    case cells:
      chain.Chain.fill(c, cells)

def Disk.fill(c: chain.Chain, r: Nat & exec.Read) -> chain.Chain:
  match r:
    case (at, read):
      chain.Chain.fill(c, word.Tab.set(exec.Read, word.Tip{}, U32.from_nat(at), read))

# Heads
# -----
#
# At each cut the state is wholly in its files: a head says so, in DIR/head.0
# and DIR/head.1 by turns (a write cut short spoils one, never both): the
# block, its height, the root's cell (0: the empty map; else its cell + 1), the
# Book as the texts of its kept files (the oldest first), the files' next cell
# (fill), the block's work spent and since, then SHA3 of all those bytes. A
# start trusts a head only if its sum holds and the state files hold every
# cell under its fill; then it runs only the blocks after it.

type Head is Data:
  Head{
    height: word.U64,
    hash: hash.Hash,
    root: Nat,
    fill: Nat,
    spent: word.U64,
    since: U32,
    texts: List<&2, String>
  }

def Head.text(b: bytes.Bytes) -> String:
  match b:
    case bytes.BNil{}:
      SNil{}
    case bytes.BCon{h, t}:
      SCon{Char.from_u32(word.Byte.to_u32(h)), Head.text(t)}

def Head.texts.put(texts: List<&2, String>, rest: bytes.Bytes) -> bytes.Bytes:
  match texts:
    case Nil{}:
      rest
    case t <> texts:
      +b = bytes.Bytes.print.go(t)
      size = word.U64.from_nat(bytes.Bytes.size(b))
      bytes.Bytes.put_u64(size, bytes.Bytes.push(b, Head.texts.put(texts, rest)))

def Head.bytes(h: Head) -> bytes.Bytes:
  match h:
    case Head{height, hash, root, fill, spent, since, +texts}:
      rest = Head.texts.put(texts, bytes.BNil{})
      rest = bytes.Bytes.put_u64(word.U64.from_nat(List.length(&2, String, texts)), rest)
      rest = bytes.Bytes.put_u64(word.U64.from_u32(since), rest)
      rest = bytes.Bytes.put_u64(spent, rest)
      rest = bytes.Bytes.put_u64(disk.Disk.word(fill), rest)
      rest = bytes.Bytes.put_u64(disk.Disk.word(root), rest)
      rest = hash.Bytes.put_hash(hash, rest)
      +body = bytes.Bytes.put_u64(height, rest)
      bytes.Bytes.push(body, hash.Bytes.put_hash(hash.Hash.of(body), bytes.BNil{}))

def Head.texts.of(files: List<&2, vm.Kept>, acc: List<&2, String>) -> List<&2, String>:
  match files:
    case Nil{}:
      acc
    case vm.Kept{text, book} <> files:
      Head.texts.of(files, text <> acc)

def Head.files(v: vm.Vm) -> List<&2, vm.Kept>:
  match v:
    case vm.Vm{book, files, fill}:
      files

def Head.ok(ok: Bool) -> IO(Unit):
  match ok:
    case True{}:
      IO.pure(Unit, Unit{})
    case False{}:
      bytes.die(Unit, "the state's files: cannot write a head")

# The head of the chain as it stands (its state wholly written).
def Head.of(+c: chain.Chain) -> Head:
  +at = chain.Chain.at(c)
  +l = chain.Chain.link(c, at)
  +book = chain.Chain.book(c)
  +root = chain.Chain.state(c)
  +at = disk.Disk.at(root)
  cell = Bool.pick(Nat, Nat.is_eq(at, 0n), 0n, Nat.add(1n, at))
  texts = Head.texts.of(Head.files(book), Nil{})
  Head{
    chain.Link.high(l), chain.Link.hash(l), cell, vm.Vm.fill(book), chain.Link.spent(l),
    chain.Link.since(l), texts
  }

def Head.write(+dir: String, +c: chain.Chain) -> IO(Unit):
  +h = chain.Link.height(chain.Chain.link(c, chain.Chain.at(c)))
  slot = U32.show(((h / Disk.CUT() : U32) % 2 : U32))
  path = String.append(dir, String.append("/head.", slot))
  do IO<Unit>:
    ok : Bool <- bytes.Bytes.save(path, "w", Head.bytes(Head.of(c)))
    Head.ok(ok)

# A cut: the cells are written, then the head, then memory is let go of.
def Disk.cut(cut: Bool, +dir: String, +c: chain.Chain) -> IO(chain.Chain):
  match cut:
    case False{}:
      IO.pure(chain.Chain, c)
    case True{}:
      do IO<chain.Chain>:
        Head.write(dir, c)
        return chain.Chain.cut(c)

def Disk.save.chain.go(+dir: String, r: chain.Chain & List<&2, disk.Out>) -> IO(chain.Chain):
  match r:
    case (+c, +outs):
      some = Bool.not(List.is_empty(&2, disk.Out, outs))
      +h = chain.Link.height(chain.Chain.link(c, chain.Chain.at(c)))
      cut = some && U32.is_eq((h % Disk.CUT() : U32), 0)
      do IO<chain.Chain>:
        Disk.write.outs(dir, outs)
        Disk.cut(cut, dir, c)

# The cells that the line's blocks kept and that are not written yet, written;
# after every CUT-th block, the state let go of.
def Disk.save.chain(+dir: String, +c: chain.Chain) -> IO(chain.Chain):
  Disk.save.chain.go(dir, chain.Chain.out(c))

def Disk.save(+dir: String, +n: node.Node) -> IO(node.Node):
  do IO<node.Node>:
    c : chain.Chain <- Disk.save.chain(dir, node.Node.get.chain(n))
    return node.Node.set.chain(n, c)

def Need.at(n: Maybe<&2, Need>) -> Nat:
  match n:
    case Some{NMap{at}}:
      at
    case Some{NVal{at, t}}:
      at
    case None{}:
      0n

def Disk.read.known.go(
  found: Maybe<&2, exec.Read>, +at: Nat, +dir: String, +book: nanobend.Book,
  need: Maybe<&2, Need>
) -> IO(Nat & exec.Read):
  match found:
    case Some{r}:
      IO.pure(Nat & exec.Read, (at, r))
    case None{}:
      Disk.read.need(dir, book, need)

# A cell a dry run already read is not read again.
def Disk.read.known(
  +dir: String, +book: nanobend.Book, +need: Maybe<&2, Need>, +cells: word.Tab<exec.Read>
) -> IO(Nat & exec.Read):
  +at = Need.at(need)
  Disk.read.known.go(word.Tab.find(exec.Read, cells, U32.from_nat(at)), at, dir, book, need)

# Prefetch: before a message is heard, what it will read is read (a dry run:
# its blocks' Txs and rewards on the states they will be applied on, a Tx's
# account, a wallet's entry), and the cells are put in the state once
# (Chain.fill): a step then waits only where the dry run could not foresee.

def Pre.Cells() -> Data:
  word.Tab<exec.Read>

def Pre.set(cells: word.Tab<exec.Read>, r: Nat & exec.Read) -> word.Tab<exec.Read>:
  match r:
    case (at, read):
      word.Tab.set(exec.Read, cells, U32.from_nat(at), read)

def Pre.node(r: exec.Read) -> state.Tree:
  match r:
    case exec.ReadMap{node}:
      node
    case _:
      state.Void{}

# A map's cell read, loaded on key's walk and kept among the cells.
def Pre.load(+key: hash.Hash, root: state.Tree, cells: word.Tab<exec.Read>, r: Nat & exec.Read) ->
  state.Tree & word.Tab<exec.Read>:
  match r:
    case (at, +read):
      (state.Tree.load(root, key, Pre.node(read)), word.Tab.set(exec.Read, cells, U32.from_nat(at), read))

def Pre.again(
  p: state.Tree & word.Tab<exec.Read>,
  again: state.Tree -> word.Tab<exec.Read> -> IO(state.Tree & word.Tab<exec.Read>)
) -> IO(state.Tree & word.Tab<exec.Read>):
  match p:
    case (root, cells):
      again(root, cells)

def Pre.walk.at(
  w: Maybe<&2, Nat>, +dir: String, +book: nanobend.Book, +root: state.Tree,
  +key: hash.Hash, +cells: word.Tab<exec.Read>,
  again: state.Tree -> word.Tab<exec.Read> -> IO(state.Tree & word.Tab<exec.Read>)
) -> IO(state.Tree & word.Tab<exec.Read>):
  match w:
    case None{}:
      IO.pure(state.Tree & word.Tab<exec.Read>, (root, cells))
    case Some{+at}:
      do IO<state.Tree & word.Tab<exec.Read>>:
        r : Nat & exec.Read <- Disk.read.known(dir, book, Some{NMap{at}}, cells)
        Pre.again(Pre.load(key, root, cells, r), again)

# The walk to `key`'s leaf, each far cell on it read.
def Pre.walk(
  fuel: Nat, +dir: String, +book: nanobend.Book, root: state.Tree, +key: hash.Hash,
  cells: word.Tab<exec.Read>
) -> IO(state.Tree & word.Tab<exec.Read>):
  match fuel:
    case 0n:
      IO.pure(state.Tree & word.Tab<exec.Read>, (root, cells))
    case 1n+f:
      +root = root
      Pre.walk.at(
        state.Tree.wants(root, key), dir, book, root, key, cells,
        r => c => Pre.walk(f, dir, book, r, key, c)
      )

def Pre.tx.next(
  k: exec.Rest, cells: word.Tab<exec.Read>, got: Nat & exec.Read,
  again: Result<&2, &2, exec.Stop, exec.Land> -> word.Tab<exec.Read> ->
    IO(Maybe<&2, exec.Land> & word.Tab<exec.Read>)
) -> IO(Maybe<&2, exec.Land> & word.Tab<exec.Read>):
  match got:
    case (at, +read):
      again(exec.Tx.resume(k, read), word.Tab.set(exec.Read, cells, U32.from_nat(at), read))

# The most cells a Tx's run can wait for: a read costs 3 at the least (KEPT_WORK)
# and a Tx's work is at most a block's (2^25), so 2^25 / 3 of them; 2^24 bounds it.
def Pre.READS() -> Nat:
  16777216n

# A Tx's run, resumed with each cell it waits for: its land, if it lands.
def Pre.tx(
  fuel: Nat, +dir: String, +book: nanobend.Book,
  r: Result<&2, &2, exec.Stop, exec.Land>, +cells: word.Tab<exec.Read>
) -> IO(Maybe<&2, exec.Land> & word.Tab<exec.Read>):
  match fuel r:
    case 1n+f Fail{exec.Wants{+at, +k}}:
      need = Need.of(exec.Wants{at, k})
      do IO<Maybe<&2, exec.Land> & word.Tab<exec.Read>>:
        got : Nat & exec.Read <- Disk.read.known(dir, book, need, cells)
        Pre.tx.next(k, cells, got, r => c => Pre.tx(f, dir, book, r, c))
    case _ Done{land}:
      IO.pure(Maybe<&2, exec.Land> & word.Tab<exec.Read>, (Some{land}, cells))
    case _ _:
      IO.pure(Maybe<&2, exec.Land> & word.Tab<exec.Read>, (None{}, cells))

def Pre.txs.end(book: vm.Vm, r: state.Tree & word.Tab<exec.Read>) ->
  vm.Vm & state.Tree & word.Tab<exec.Read>:
  match r:
    case (root, cells):
      (book, root, cells)

def Pre.txs.next(
  got: Maybe<&2, exec.Land> & word.Tab<exec.Read>,
  again: vm.Vm -> state.Tree -> word.Tab<exec.Read> -> IO(vm.Vm & state.Tree & word.Tab<exec.Read>)
) -> IO(vm.Vm & state.Tree & word.Tab<exec.Read>):
  match got:
    case (Some{exec.Land{book, root, why, left}}, cells):
      again(book, root, cells)
    case (None{}, cells):
      IO.pure(vm.Vm & state.Tree & word.Tab<exec.Read>, (vm.Vm.init(), state.Void{}, cells))

# A block's Txs in order from (book, root), then its reward's walk.
def Pre.txs(
  txs: List<&2, tx.Tx>, +dir: String, +net: tx.Net, +high: word.U64, +mine: hash.Hash,
  +book: vm.Vm, root: state.Tree, cells: word.Tab<exec.Read>
) -> IO(vm.Vm & state.Tree & word.Tab<exec.Read>):
  match txs:
    case Nil{}:
      +b = vm.Vm.book(book)
      do IO<vm.Vm & state.Tree & word.Tab<exec.Read>>:
        r : state.Tree & word.Tab<exec.Read> <- Pre.walk(256n, dir, b, root, state.Hash.key(mine), cells)
        return Pre.txs.end(book, r)
    case t <> txs:
      +b = vm.Vm.book(book)
      r = exec.Tx.apply(net, book, root, t, high)
      do IO<vm.Vm & state.Tree & word.Tab<exec.Read>>:
        got : Maybe<&2, exec.Land> & word.Tab<exec.Read> <- Pre.tx(Pre.READS(), dir, b, r, cells)
        Pre.txs.next(got, b => r => c => Pre.txs(txs, dir, net, high, mine, b, r, c))


# The state after the last block a dry run went through: a next block on it
# starts there.
type Carry is Data:
  Carry{hash: hash.Hash, book: vm.Vm, root: state.Tree, high: word.U64}

# Where a block is applied: the Book, the state, the block's height.
type Base is Data:
  Base{book: vm.Vm, root: state.Tree, high: word.U64}

def Pre.Out() -> Type:
  Maybe<&2, Carry> & word.Tab<exec.Read>

def Pre.carried(hash: hash.Hash, r: vm.Vm & state.Tree & word.Tab<exec.Read>, +high: word.U64) ->
  Pre.Out():
  match r:
    case (book, root, cells):
      (Some{Carry{hash, book, root, high}}, cells)

def Pre.base.go(
  +dir: String, +net: tx.Net, +data: bytes.Bytes, b: block.Block,
  base: Maybe<&2, Base>, cells: word.Tab<exec.Read>
) -> IO(Pre.Out()):
  match b base:
    case block.Block{prev, time, nonc, mine, txns} Some{Base{book, root, +high}}:
      +hash = block.Head.hash(block.Block.head(data))
      do IO<Pre.Out()>:
        r : vm.Vm & state.Tree & word.Tab<exec.Read> <-
          Pre.txs(txns, dir, net, high, mine, book, root, cells)
        return Pre.carried(hash, r, high)
    case _ _:
      IO.pure(Pre.Out(), (None{}, cells))

def Pre.held(k: Maybe<&2, chain.Kept>, high: word.U64) ->
  Maybe<&2, Base>:
  match k:
    case Some{chain.Kept{root, book, out}}:
      Some{Base{book, root, high}}
    case None{}:
      None{}

def Pre.base.tree(+c: chain.Chain, +prev: hash.Hash) ->
  Maybe<&2, Base>:
  +place = chain.Chain.find(c, prev)
  +l = chain.Chain.link(c, place)
  +high = word.U64.add(chain.Link.high(l), word.U64.from_u32(1))
  +held = U32.is_ne(place, chain.NOWHERE())
  word.Bool.if(
    Maybe<&2, Base>,
    U32.is_eq(place, chain.Chain.at(c)) && held,
    u => Some{Base{chain.Chain.book(c), chain.Chain.state(c), high}},
    u => Pre.held(chain.Link.kept(l), high)
  )

# Where the block whose parent is `prev` is applied: after a dry run's last
# block, after the state, or after a state held.
def Pre.base(+c: chain.Chain, +prev: hash.Hash, carry: Maybe<&2, Carry>) ->
  Maybe<&2, Base>:
  match carry:
    case Some{Carry{+h, book, root, high}}:
      word.Bool.if(
        Maybe<&2, Base>,
        hash.Hash.same(h, prev),
        u => Some{Base{book, root, word.U64.add(high, word.U64.from_u32(1))}},
        u => Pre.base.tree(c, prev)
      )
    case None{}:
      Pre.base.tree(c, prev)

def Pre.prev(b: block.Block) -> hash.Hash:
  match b:
    case block.Block{prev, time, nonc, mine, txns}:
      prev

def Pre.block.read(
  +dir: String, +net: tx.Net, +c: chain.Chain, +data: bytes.Bytes, carry: Maybe<&2, Carry>,
  cells: word.Tab<exec.Read>, b: Maybe<&2, block.Block>
) -> IO(Pre.Out()):
  match b:
    case Some{+b}:
      Pre.base.go(dir, net, data, b, Pre.base(c, Pre.prev(b), carry), cells)
    case None{}:
      IO.pure(Pre.Out(), (carry, cells))

# A block's dry run.
def Pre.block(
  +dir: String, +net: tx.Net, +c: chain.Chain, +data: bytes.Bytes, carry: Maybe<&2, Carry>,
  cells: word.Tab<exec.Read>
) -> IO(Pre.Out()):
  Pre.block.read(dir, net, c, data, carry, cells, block.Block.read(data))

# A Tx's account, or a wallet's entry, walked.
def Pre.addr(
  +dir: String, +c: chain.Chain, addr: Maybe<&2, hash.Hash>, cells: word.Tab<exec.Read>
) -> IO(word.Tab<exec.Read>):
  match addr:
    case None{}:
      IO.pure(word.Tab<exec.Read>, cells)
    case Some{a}:
      book = vm.Vm.book(chain.Chain.book(c))
      do IO<word.Tab<exec.Read>>:
        r : state.Tree & word.Tab<exec.Read> <-
          Pre.walk(256n, dir, book, chain.Chain.state(c), state.Hash.key(a), cells)
        return Pair.snd(state.Tree, word.Tab<exec.Read>, r)

def Pre.from(t: Maybe<&2, tx.Tx>) -> Maybe<&2, hash.Hash>:
  match t:
    case Some{tx.Tx{from, next, fees, work, size, salt, body, sign, name}}:
      Some{from}
    case None{}:
      None{}

def Pre.tx.from(+data: bytes.Bytes) -> Maybe<&2, hash.Hash>:
  Pre.from(Pair.fst(Maybe<&2, tx.Tx>, bytes.Reader, tx.Tx.read()(bytes.Left{data})))

# A wallet's question: an entry ('e' ADDR) or a Tx ('t' TX).
def Pre.wallet(+data: bytes.Bytes) -> Maybe<&2, hash.Hash>:
  +op = node.Wallet.op(data)
  +q = bytes.Bytes.drop(1n, data)
  +entry = U32.is_eq(op, 101) && Nat.is_eq(bytes.Bytes.size(q), 32n)
  word.Bool.if(
    Maybe<&2, hash.Hash>,
    entry,
    u => Some{Pair.fst(hash.Hash, bytes.Reader, hash.Reader.hash()(bytes.Left{q}))},
    u => word.Bool.if(Maybe<&2, hash.Hash>, U32.is_eq(op, 116), v => Pre.tx.from(q), v => None{})
  )

def Pre.cells(r: Pre.Out()) -> word.Tab<exec.Read>:
  match r:
    case (carry, cells):
      cells

# What one message will read: a Tx's account, a wallet's entry (a block is not
# run here: the walk from the file runs it, with its own dry run).
def Pre.msg(+dir: String, +net: tx.Net, +c: chain.Chain, m: net.Came, +cells: word.Tab<exec.Read>) ->
  IO(word.Tab<exec.Read>):
  match m:
    case net.Came{kind, +data}:
      +k = Char.to_u32(kind)
      word.Bool.if(
        IO(word.Tab<exec.Read>),
        U32.is_eq(k, 116),
        v => Pre.addr(dir, c, Pre.tx.from(data), cells),
        v => word.Bool.if(
          IO(word.Tab<exec.Read>),
          U32.is_eq(k, 119),
          w => Pre.addr(dir, c, Pre.wallet(data), cells),
          w => IO.pure(word.Tab<exec.Read>, cells)
        )
      )

def Pre.msgs(msgs: List<&2, net.Came>, +dir: String, +net: tx.Net, +c: chain.Chain, cells: word.Tab<exec.Read>) ->
  IO(word.Tab<exec.Read>):
  match msgs:
    case Nil{}:
      IO.pure(word.Tab<exec.Read>, cells)
    case m <> msgs:
      do IO<word.Tab<exec.Read>>:
        cells : word.Tab<exec.Read> <- Pre.msg(dir, net, c, m, cells)
        Pre.msgs(msgs, dir, net, c, cells)

# The cells a dry run read, put in the node's state and held states.
def Pre.put(+n: node.Node, cells: word.Tab<exec.Read>) -> node.Node:
  match cells:
    case word.Tip{}:
      n
    case cells:
      node.Node.set.chain(n, chain.Chain.fill(node.Node.get.chain(n), cells))

def Pre.came.msgs(r: (net.Net & List<&2, net.Came>) & Bool) -> List<&2, net.Came>:
  match r:
    case ((nets, msgs), bad):
      msgs

# The first record that the chain does not take ends the reading.
def Node.run.chain.took(
  whole: Nat,
  +size: Nat,
  file: File,
  r: chain.Chain & chain.Took,
  rest: chain.Chain -> Nat -> File -> IO(Laid())
) -> IO(Laid()):
  match r:
    case (c, chain.Took{}):
      rest(chain.Chain.past(c, size))(Nat.add(whole, Nat.add(8n, size)))(file)
    case (c, took):
      IO.pure(Laid(), (file, c, whole))

def Node.run.chain.data(
  +home: tx.Net,
  +now: word.U64,
  c: chain.Chain,
  whole: Nat,
  p: File & Maybe<&2, bytes.Bytes>,
  rest: chain.Chain -> Nat -> File -> IO(Laid())
) -> IO(Laid()):
  match p:
    case (file, None{}):
      IO.pure(Laid(), (file, c, whole))
    case (file, Some{+data}):
      size = bytes.Bytes.size(data)
      r = chain.Chain.take(home, c, data, True{}, now, False{})
      Node.run.chain.took(whole, size, file, r, rest)

def Node.run.chain.size(
  +home: tx.Net,
  +now: word.U64,
  c: chain.Chain,
  whole: Nat,
  p: File & Maybe<&2, bytes.Bytes>,
  rest: chain.Chain -> Nat -> File -> IO(Laid())
) -> IO(Laid()):
  match p:
    case (file, None{}):
      IO.pure(Laid(), (file, c, whole))
    case (file, Some{size}):
      size = word.U64.from_bytes(bytes.Bytes.vec(8n, size))
      do IO<Laid()>:
        data : File & Maybe<&2, bytes.Bytes> <- Node.run.chain.many(file, size)
        Node.run.chain.data(home, now, c, whole, data, rest)

# The file's records (a length, then its block) are read one at a time
# and added in their order, up to the first that the file cuts short or that the
# chain does not take again. The file is never held whole.
def Node.run.chain.next(
  turns: Nat,
  +home: tx.Net,
  +now: word.U64,
  c: chain.Chain,
  whole: Nat,
  file: File
) -> IO(Laid()):
  match turns:
    case 0n:
      IO.pure(Laid(), (file, c, whole))
    case 1n+turns:
      do IO<Laid()>:
        size : File & Maybe<&2, bytes.Bytes> <- Node.run.chain.read(file, 8)
        Node.run.chain.size(
          home,
          now,
          c,
          whole,
          size,
          c => whole => file =>
            Node.run.chain.next(turns, home, now, c, whole, file)
        )

def Node.run.chain.copy.wrote(
  left: Nat,
  from: File,
  wrote: File & Result<&1, &1, U32 & String, Unit>,
  rest: Nat -> File -> File -> IO(Copy())
) -> IO(Copy()):
  match wrote:
    case (to, Fail{why}):
      IO.pure(Copy(), (from, to, False{}))
    case (to, Done{unit}):
      rest(left)(from)(to)

def Node.run.chain.copy.go(
  left: Nat,
  to: File,
  p: File & Maybe<&2, bytes.Bytes>,
  rest: Nat -> File -> File -> IO(Copy())
) -> IO(Copy()):
  match p:
    case (from, None{}):
      IO.pure(Copy(), (from, to, False{}))
    case (from, Some{b}):
      do IO<Copy()>:
        wrote : File & Result<&1, &1, U32 & String, Unit> <-
          File.write_bytes(to, bytes.Bytes.list(b))
        Node.run.chain.copy.wrote(left, from, wrote, rest)

def Node.run.chain.copy(turns: Nat, +left: Nat, from: File, to: File) ->
  IO(Copy()):
  match turns:
    case 0n:
      IO.pure(Copy(), (from, to, Nat.is_eq(left, 0n)))
    case 1n+turns:
      +n = Bool.pick(Nat, Nat.is_lt(left, 65536n), left, 65536n)
      do IO<Copy()>:
        p : File & Maybe<&2, bytes.Bytes> <-
          Node.run.chain.read(from, U32.from_nat(n))
        Node.run.chain.copy.go(
          Nat.sub(left, n),
          to,
          p,
          left => from => to => Node.run.chain.copy(turns, left, from, to)
        )

def Node.run.chain.move.end(c: Copy()) -> IO(Bool):
  match c:
    case (from, to, ok):
      do IO<Bool>:
        File.close(from)
        File.close(to)
        return ok

def Node.run.chain.move.to(
  +size: Nat, from: File, to: Result<&1, &1, U32 & String, File>
) -> IO(Bool):
  match to:
    case Fail{why}:
      do IO<Bool>:
        File.close(from)
        return False{}
    case Done{to}:
      turns = Nat.add(1n, Nat.div(size, 65536n))
      do IO<Bool>:
        c : Copy() <- Node.run.chain.copy(turns, size, from, to)
        Node.run.chain.move.end(c)

def Node.run.chain.move.from(
  size: Nat, to: String, from: Result<&1, &1, U32 & String, File>
) -> IO(Bool):
  match from:
    case Fail{why}:
      IO.pure(Bool, False{})
    case Done{from}:
      do IO<Bool>:
        file : Result<&1, &1, U32 & String, File> <- File.open(to, "w")
        Node.run.chain.move.to(size, from, file)

def Node.run.chain.move(size: Nat, from: String, to: String) -> IO(Bool):
  do IO<Bool>:
    file : Result<&1, &1, U32 & String, File> <- File.open(from, "r")
    Node.run.chain.move.from(size, to, file)

def Node.run.chain.short.back(
  path: String, +side: String, whole: Nat, ok: Bool
) -> IO(Bool):
  match ok:
    case False{}:
      IO.pure(Bool, False{})
    case True{}:
      do IO<Bool>:
        ok : Bool <- Node.run.chain.move(whole, side, path)
        said : Bool <- bytes.Bytes.save(side, "w", bytes.BNil{})
        return ok

# With `cut` the file is cut to its first `whole` bytes, where the C truncates
# it: through a copy beside it (path.cut, left empty), since no effect of Base
# shortens a file.
def Node.run.chain.short(+path: String, +whole: Nat, cut: Bool) -> IO(Bool):
  match cut:
    case False{}:
      bytes.Bytes.save(path, "a", bytes.BNil{})
    case True{}:
      +side = String.append(path, ".cut")
      do IO<Bool>:
        ok : Bool <- Node.run.chain.move(whole, path, side)
        Node.run.chain.short.back(path, side, whole, ok)

def Node.run.chain.done(
  +path: String, +full: Nat, r: chain.Chain & Nat
) -> IO(chain.Chain):
  match r:
    case (c, +whole):
      do IO<chain.Chain>:
        said : Bool <- Node.run.chain.cut(path, Nat.sub(full, whole))
        ok : Bool <- Node.run.chain.short(path, whole, Nat.is_lt(whole, full))
        Node.run.chain.end(c, path, ok)

def Node.run.dry.cells(r: vm.Vm & state.Tree & word.Tab<exec.Read>) -> word.Tab<exec.Read>:
  match r:
    case (book, root, cells):
      cells

# A block's dry run on the state that it is applied on (its Txs, then its
# reward's walk): the cells it read are put in the chain, so that the step
# meets none far but what a dry run could not foresee.
def Node.run.dry(+dir: String, +net: tx.Net, +c: chain.Chain, +place: U32, b: block.Block) ->
  IO(chain.Chain):
  match b:
    case block.Block{prev, time, nonc, mine, txns}:
      high = chain.Link.high(chain.Chain.link(c, place))
      book = chain.Chain.book(c)
      root = chain.Chain.state(c)
      do IO<chain.Chain>:
        r : vm.Vm & state.Tree & word.Tab<exec.Read> <-
          Pre.txs(txns, dir, net, high, mine, book, root, word.Tip{})
        return Disk.fill.all(c, Node.run.dry.cells(r))

def Node.run.stepped.go(
  +path: String, +c: chain.Chain, r: chain.Chain & chain.Applied,
  again: chain.Chain -> IO(chain.Chain & Bool)
) -> IO(chain.Chain & Bool):
  match r:
    case (s, chain.Went{}):
      do IO<chain.Chain & Bool>:
        s : chain.Chain <- Disk.save.chain(Disk.dir(path), s)
        return (s, True{})
    case (s, chain.Bad{}):
      IO.pure(chain.Chain & Bool, (s, False{}))
    case (s, chain.Waits{w}):
      book = vm.Vm.book(chain.Chain.book(c))
      +need = Need.of(w)
      do IO<chain.Chain & Bool>:
        IO.print_err(String.append("disk: a step waits for cell ", Need.show(need)))
        got : Nat & exec.Read <- Disk.read.need(Disk.dir(path), book, need)
        again(Disk.fill(c, got))

# A block's step: Went, its cells written (and the state let go of after
# every CUT-th block); Bad, not valid; Waits, the cell read, put in the chain,
# and the block stepped again.
def Node.run.stepped(
  tries: Nat, +path: String, +net: tx.Net, +place: U32, +b: block.Block, +c: chain.Chain
) -> IO(chain.Chain & Bool):
  match tries:
    case 0n:
      bytes.die(chain.Chain & Bool, "the state's files: a step waits for ever")
    case 1n+t:
      Node.run.stepped.go(
        path, c, chain.Chain.step(net, c, place, b),
        c => Node.run.stepped(t, path, net, place, b, c)
      )

# A block of a walk: its dry run, then its step.
def Node.run.block(+path: String, +net: tx.Net, +place: U32, +b: block.Block, c: chain.Chain) ->
  IO(chain.Chain & Bool):
  do IO<chain.Chain & Bool>:
    c : chain.Chain <- Node.run.dry(Disk.dir(path), net, c, place, b)
    Node.run.stepped(Disk.TRIES(), path, net, place, b, c)

def Node.run.walked(
  r: chain.Chain & Bool, on: chain.Chain -> IO(chain.Chain & Bool)
) -> IO(chain.Chain & Bool):
  match r:
    case (c, True{}):
      on(c)
    case (c, False{}):
      IO.pure(chain.Chain & Bool, (c, False{}))

# The blocks of a plan applied, each read from the file at `path`: False at
# one that is not valid (marked, the state before it).
def Node.run.walk(
  +path: String, +net: tx.Net, places: List<&2, U32>, +c: chain.Chain
) -> IO(chain.Chain & Bool):
  match places:
    case Nil{}:
      IO.pure(chain.Chain & Bool, (c, True{}))
    case +place <> rest:
      do IO<chain.Chain & Bool>:
        b : block.Block <- chain.Chain.read(path, c, place)
        r : chain.Chain & Bool <- Node.run.block(path, net, place, b, c)
        Node.run.walked(r, c => Node.run.walk(path, net, rest, c))

def Node.run.plan(
  +path: String, +net: tx.Net, p: chain.Chain & List<&2, U32>
) -> IO(chain.Chain & Bool):
  match p:
    case (c, places):
      Node.run.walk(path, net, places, c)

def Node.run.led(
  r: chain.Chain & Bool, again: chain.Chain -> IO(chain.Chain)
) -> IO(chain.Chain):
  match r:
    case (c, True{}):
      IO.pure(chain.Chain, c)
    case (c, False{}):
      again(c)

# The state walked to stand after the best block of the valid (Chain.plan),
# each block read from the file at `path` as it is applied (Chain.step); a
# block that is not valid makes the plan again. The turns are the tree's
# blocks and one.
def Node.run.lead(turns: Nat, +path: String, +net: tx.Net, c: chain.Chain) ->
  IO(chain.Chain):
  match turns:
    case 0n:
      IO.pure(chain.Chain, c)
    case 1n+turns:
      do IO<chain.Chain>:
        r : chain.Chain & Bool <- Node.run.plan(path, net, chain.Chain.plan(c))
        Node.run.led(r, c => Node.run.lead(turns, path, net, c))

# A start on a head
# -----------------

def Head.texts.read(n: Nat, acc: List<&2, String>) -> bytes.Read(List<&2, String>):
  match n:
    case 0n:
      r => (List.reverse(&2, String, acc), r)
    case 1n+n:
      do bytes.Read<List<&2, String>>:
        size : word.U64 <- bytes.Reader.u64
        b : bytes.Bytes <- r => bytes.Reader.take_many(r, size)
        t : List<&2, String> <- Head.texts.read(n, Head.text(b) <> acc)
        return t

def Head.body() -> bytes.Read(Maybe<&2, Head>):
  do bytes.Read<Maybe<&2, Head>>:
    height : word.U64 <- bytes.Reader.u64
    hash : hash.Hash <- hash.Reader.hash()
    root : word.U64 <- bytes.Reader.u64
    fill : word.U64 <- bytes.Reader.u64
    spent : word.U64 <- bytes.Reader.u64
    since : word.U64 <- bytes.Reader.u64
    many : word.U64 <- bytes.Reader.u64
    texts : List<&2, String> <- Head.texts.read(word.U64.to_nat(many), Nil{})
    bad : Bool <- bytes.Reader.bad
    h : Head = Head{height, hash, disk.Disk.nat(root), disk.Disk.nat(fill), spent, word.U64.lo(since), texts}
    return Bool.pick(Maybe<&2, Head>, bad, None{}, Some{h})

# A head's bytes, if its sum holds.
def Head.parse(all: Maybe<&2, bytes.Bytes>) -> Maybe<&2, Head>:
  match all:
    case None{}:
      None{}
    case Some{+all}:
      +n = bytes.Bytes.size(all)
      +body = bytes.Bytes.take(Nat.sub(n, 32n), all)
      sum = Pair.fst(hash.Hash, bytes.Reader, hash.Reader.hash()(bytes.Left{bytes.Bytes.drop(Nat.sub(n, 32n), all)}))
      good = Nat.is_le(32n, n) && hash.Hash.same(hash.Hash.of(body), sum)
      word.Bool.if(
        Maybe<&2, Head>,
        good,
        u => Pair.fst(Maybe<&2, Head>, bytes.Reader, Head.body()(bytes.Left{body})),
        u => None{}
      )

def Head.size.of(r: File & Result<&1, &1, U32 & String, U32>, +need: Nat) -> IO(Bool):
  match r:
    case (file, Done{size}):
      do IO<Bool>:
        File.close(file)
        return Nat.is_le(need, U32.to_nat(size))
    case (file, Fail{why}):
      do IO<Bool>:
        File.close(file)
        return False{}

def Head.size(f: Result<&1, &1, U32 & String, File>, +need: Nat) -> IO(Bool):
  match f:
    case Fail{why}:
      IO.pure(Bool, False{})
    case Done{file}:
      do IO<Bool>:
        r : File & Result<&1, &1, U32 & String, U32> <- File.size(file)
        Head.size.of(r, need)

def Head.holds.next(ok: Bool, last: Bool, again: Unit -> IO(Bool)) -> IO(Bool):
  match ok last:
    case False{} _:
      IO.pure(Bool, False{})
    case True{} True{}:
      IO.pure(Bool, True{})
    case True{} False{}:
      again(Unit{})

# Whether the state's files hold every cell under `fill` (each file as long as
# the cells it holds), from the file of cell `at` on.
def Head.holds(k: Nat, +dir: String, +at: Nat, +fill: Nat) -> IO(Bool):
  match k:
    case 0n:
      IO.pure(Bool, True{})
    case 1n+k:
      +last = Nat.is_le(fill, Nat.add(at, disk.Disk.room(at)))
      +need = Bool.pick(Nat, last, Nat.mul(Nat.mod(Nat.sub(fill, 1n), disk.Disk.CELLS()), 16n), Nat.mul(Nat.sub(disk.Disk.CELLS(), 1n), 16n))
      do IO<Bool>:
        f : Result<&1, &1, U32 & String, File> <- File.open(disk.Disk.path(dir, at), "r")
        ok : Bool <- Head.size(f, Nat.add(need, 16n))
        Head.holds.next(ok, last, u => Head.holds(k, dir, Nat.add(at, disk.Disk.room(at)), fill))


# A head read, trusted only if the state's files hold its cut.
def Head.trust(h: Maybe<&2, Head>, +dir: String) -> IO(Maybe<&2, Head>):
  match h:
    case None{}:
      IO.pure(Maybe<&2, Head>, None{})
    case Some{Head{height, hash, root, +fill, spent, since, texts}}:
      files = Nat.add(1n, Nat.div(fill, disk.Disk.CELLS()))
      do IO<Maybe<&2, Head>>:
        ok : Bool <- Head.holds(files, dir, 0n, fill)
        return Bool.pick(Maybe<&2, Head>, ok, Some{Head{height, hash, root, fill, spent, since, texts}}, None{})

def Head.higher(a: Maybe<&2, Head>, b: Maybe<&2, Head>) -> Maybe<&2, Head>:
  match a b:
    case Some{Head{ha, xa, ra, fa, sa, ia, ta}} Some{Head{hb, xb, rb, fb, sb, ib, tb}}:
      +ha = ha
      +hb = hb
      word.Bool.if(
        Maybe<&2, Head>,
        word.U64.is_lt(ha, hb),
        u => Some{Head{hb, xb, rb, fb, sb, ib, tb}},
        u => Some{Head{ha, xa, ra, fa, sa, ia, ta}}
      )
    case None{} b:
      b
    case a None{}:
      a

# The head a start stands on: of DIR/head.0 and head.1 the higher trusted one.
def Head.load(+dir: String) -> IO(Maybe<&2, Head>):
  do IO<Maybe<&2, Head>>:
    a : Maybe<&2, bytes.Bytes> <- bytes.Bytes.load(String.append(dir, "/head.0"))
    b : Maybe<&2, bytes.Bytes> <- bytes.Bytes.load(String.append(dir, "/head.1"))
    ha : Maybe<&2, Head> <- Head.trust(Head.parse(a), dir)
    hb : Maybe<&2, Head> <- Head.trust(Head.parse(b), dir)
    return Head.higher(ha, hb)

def Head.vm.next(r: Result<&2, &2, String, vm.Vm>, rest: vm.Vm -> Result<&2, &2, String, vm.Vm>) ->
  Result<&2, &2, String, vm.Vm>:
  match r:
    case Fail{why}:
      Fail{why}
    case Done{v}:
      rest(v)

# The Book a head keeps: its texts kept in order from an empty Book.
def Head.vm(texts: List<&2, String>, v: vm.Vm) -> Result<&2, &2, String, vm.Vm>:
  match texts:
    case Nil{}:
      Done{v}
    case t <> texts:
      Head.vm.next(vm.Vm.keep(v, t), w => Head.vm(texts, w))


# The chain set on a trusted head whose block the blocks file holds (its state
# far at the root's cell, its Book rebuilt): the walk then runs only the blocks
# after it (Chain.plan starts at the last block that keeps a state). Else, or if
# its Book does not load again, the chain as it was: the walk runs them all.
def Head.set(r: Result<&2, &2, String, vm.Vm>, +c: chain.Chain, +place: U32, h: Head) -> chain.Chain:
  match r h:
    case Done{v} Head{height, x, +root, fill, spent, since, texts}:
      tree = Bool.pick(state.Tree, Nat.is_eq(root, 0n), state.Void{}, state.Far{Nat.sub(root, 1n)})
      chain.Chain.start(c, place, tree, vm.Vm.fill.put(v, fill), spent, since)
    case Fail{why} _:
      c

def Head.install(head: Maybe<&2, Head>, +c: chain.Chain) -> chain.Chain:
  match head:
    case None{}:
      c
    case Some{Head{height, +x, root, fill, spent, since, +texts}}:
      +place = chain.Chain.find(c, x)
      empty = {vm.Vm{nanobend.Book.init(), Nil{}, vm.FILL()} : vm.Vm}
      h = {Head{height, x, root, fill, spent, since, texts} : Head}
      word.Bool.if(
        chain.Chain,
        U32.is_eq(place, chain.NOWHERE()),
        u => c,
        u => Head.set(Head.vm(texts, empty), c, place, h)
      )

def Node.run.chain.laid(home: tx.Net, +path: String, full: Nat, l: Laid()) ->
  IO(chain.Chain):
  match l:
    case (file, +c, whole):
      turns = Nat.add(1n, U32.to_nat(chain.Chain.size(c)))
      do IO<chain.Chain>:
        File.close(file)
        head : Maybe<&2, Head> <- Head.load(Disk.dir(path))
        c : chain.Chain <- Node.run.lead(turns, path, home, Head.install(head, c))
        Node.run.chain.done(path, full, {(c, whole) : chain.Chain & Nat})

def Node.run.chain.sized(
  +home: tx.Net,
  +path: String,
  now: word.U64,
  size: File & Result<&1, &1, U32 & String, U32>
) -> IO(chain.Chain):
  match size:
    case (file, Fail{why}):
      do IO<chain.Chain>:
        File.close(file)
        bytes.die(chain.Chain, String.append("cannot read ", path))
    case (file, Done{size}):
      +full = U32.to_nat(size)
      turns = Nat.add(1n, Nat.div(full, 8n))
      c = chain.Chain.init(vm.Vm.init())
      do IO<chain.Chain>:
        l : Laid() <- Node.run.chain.next(turns, home, now, c, 0n, file)
        Node.run.chain.laid(home, path, full, l)

def Node.run.chain.open(
  +home: tx.Net,
  +path: String,
  now: word.U64,
  file: Result<&1, &1, U32 & String, File>
) -> IO(chain.Chain):
  match file:
    case Fail{why}:
      c = chain.Chain.init(vm.Vm.init())
      Node.run.chain.done(path, 0n, {(c, 0n) : chain.Chain & Nat})
    case Done{file}:
      do IO<chain.Chain>:
        size : File & Result<&1, &1, U32 & String, U32> <- File.size(file)
        Node.run.chain.sized(home, path, now, size)

# The C's chain_init: the file is read a record at a time and cut, with a word,
# at its first record that the chain does not take again.
def Node.run.chain(home: tx.Net, +path: String, now: word.U64) ->
  IO(chain.Chain):
  do IO<chain.Chain>:
    file : Result<&1, &1, U32 & String, File> <- File.open(path, "r")
    Node.run.chain.open(home, path, now, file)

def Node.run.mine.of(mine: Maybe<&2, hash.Hash>) -> IO(Maybe<&2, hash.Hash>):
  match mine:
    case None{}:
      bytes.die(Maybe<&2, hash.Hash>, "--mine takes an address: 64 hex digits")
    case Some{mine}:
      IO.pure(Maybe<&2, hash.Hash>, Some{mine})

def Node.run.mine(mine: Maybe<&2, String>) -> IO(Maybe<&2, hash.Hash>):
  match mine:
    case None{}:
      IO.pure(Maybe<&2, hash.Hash>, None{})
    case Some{mine}:
      Node.run.mine.of(hash.Hash.read(mine))

# The wire (SPEC 10): the door that takes streams, and each open stream,
# read and written without waiting on any one. A stream that ends, errs or
# sends a message too big is closed, and its peer forgotten.

# More than the streams that are ever open (16 dialed, 48 taken: SPEC 10).
def STREAMS_MOST() -> Nat:
  65536n

def Wire.hears(msgs: List<&2, net.Came>, +n: node.Node, +from: net.Addr) -> node.Node:
  match msgs:
    case Nil{}:
      n
    case net.Came{kind, data} <> msgs:
      Wire.hears(msgs, node.Node.hear(n, kind, from, data), from)

def Wire.drop(+n: node.Node, addr: net.Addr) -> node.Node:
  node.Node.set.net(n, net.Net.drop(node.Node.get.net(n), addr))

# A stream that came: a peer of no place yet (its hello gives it one), said
# hello.
def Wire.met(+n: node.Node, +addr: net.Addr, fixed: Bool) -> node.Node:
  r = net.Net.peer(node.Node.get.net(n), node.Node.get.now(n), addr, fixed)
  node.Node.hello(node.Node.set.net(n, Pair.fst(net.Net, Maybe<&2, net.Peer>, r)), addr)

def Wire.came(
  +n: node.Node, +addr: net.Addr, r: (net.Net & List<&2, net.Came>) & Bool
) -> node.Node & Bool:
  match r:
    case ((nets, msgs), bad):
      (Wire.hears(msgs, node.Node.set.net(n, nets), addr), bad)

def Disk.came.seen(
  +dir: String, +n: node.Node, m: node.Node & Bool,
  again: node.Node -> IO(node.Node & Bool)
) -> IO(node.Node & Bool):
  match m:
    case (+n2, b):
      Disk.step.seen(node.Node & Bool, dir, n, node.Node.get.wait(n2), (n2, b), again)

# What came on a stream, heard, again until no step waits (Disk).
def Disk.came(
  tries: Nat, +dir: String, +n: node.Node, +addr: net.Addr, +data: bytes.Bytes
) -> IO(node.Node & Bool):
  match tries:
    case 0n:
      bytes.die(node.Node & Bool, "the state's files: a step waits for ever")
    case 1n+t:
      m = Wire.came(n, addr, net.Net.came(node.Node.get.net(n), addr, data))
      Disk.came.seen(dir, n, m, n => Disk.came(t, dir, n, addr, data))

# A message whose dry run and steps took 20 ms or more says their times (ms) on
# stderr: the two parts of a block's cost, apart.
def Disk.said(+dry: Nat, +step: Nat) -> IO(Unit):
  word.Bool.if(
    IO(Unit),
    Nat.is_le(20n, Nat.add(dry, step)),
    u => IO.print_err(String.concat(["disk: dry run ", word.U64.show(word.U64.from_nat(dry)), " ms, step ", word.U64.show(word.U64.from_nat(step)), " ms"])),
    u => IO.pure(Unit, Unit{})
  )

def Disk.said.at(t0: Nat, +t1: Nat, t2: Nat) -> IO(Unit):
  Disk.said(Nat.sub(t1, t0), Nat.sub(t2, t1))

# The dry run of what came, then its steps (Disk.came).
def Disk.came.pre(+dir: String, +n: node.Node, +addr: net.Addr, +data: bytes.Bytes) ->
  IO(node.Node & Bool):
  +c = node.Node.get.chain(n)
  msgs = Pre.came.msgs(net.Net.came(node.Node.get.net(n), addr, data))
  do IO<node.Node & Bool>:
    t0 : Nat <- IO.now()
    cells : word.Tab<exec.Read> <- Pre.msgs(msgs, dir, node.Node.get.home(n), c, word.Tip{})
    t1 : Nat <- IO.now()
    r : node.Node & Bool <- Disk.came(Disk.TRIES(), dir, Pre.put(n, cells), addr, data)
    t2 : Nat <- IO.now()
    Disk.said.at(t0, t1, t2)
    return r

# What a stream's read left: its stream kept (if it is) before `done`, and the
# node that heard it.
def Wire.Acc() -> Type:
  List<&1, net.Stream> & node.Node

def Wire.read.end(
  done: List<&1, net.Stream>, +addr: net.Addr, sock: Socket, out: List<&2, U32>, heard: node.Node & Bool
) -> IO(Wire.Acc()):
  match heard:
    case (n2, True{}):
      do IO<Wire.Acc()>:
        Socket.close(sock)
        return (done, Wire.drop(n2, addr))
    case (n2, False{}):
      IO.pure(Wire.Acc(), (net.Stream{addr, sock, out} <> done, n2))

def Wire.read(+dir: String, done: List<&1, net.Stream>, +n: node.Node, +addr: net.Addr, out: List<&2, U32>, got: http.Http.Read()) ->
  IO(Wire.Acc()):
  match got:
    case (sock, Ready{Done{Some{data}}}):
      do IO<Wire.Acc()>:
        heard : node.Node & Bool <- Disk.came.pre(dir, n, addr, bytes.Bytes.from_list(data))
        Wire.read.end(done, addr, sock, out, heard)
    case (sock, Wait{u}):
      IO.pure(Wire.Acc(), (net.Stream{addr, sock, out} <> done, n))
    case (sock, _):
      do IO<Wire.Acc()>:
        Socket.close(sock)
        return (done, Wire.drop(n, addr))

def Wire.read.acc(+dir: String, acc: Wire.Acc(), +addr: net.Addr, out: List<&2, U32>, got: http.Http.Read()) -> IO(Wire.Acc()):
  match acc:
    case (done, n):
      Wire.read(dir, done, n, addr, out, got)

def Wire.keep(r: Maybe<&1, net.Stream>, rest: List<&1, net.Stream>) -> List<&1, net.Stream>:
  match r:
    case None{}:
      rest
    case Some{s}:
      s <> rest

def Wire.done(door: Listener, +taken: U32, open: List<&1, net.Stream>, acc: Wire.Acc()) -> net.Wire & node.Node:
  match acc:
    case (done, n):
      (net.Wire{door, List.append(&1, net.Stream, List.reverse(&1, net.Stream, done), open), taken}, n)

def Wire.reads(+dir: String, gas: Nat, door: Listener, +taken: U32, open: List<&1, net.Stream>, acc: Wire.Acc()) ->
  IO(net.Wire & node.Node):
  match gas open:
    case 1n+g net.Stream{+addr, sock, out} <> open:
      do IO<net.Wire & node.Node>:
        got : http.Http.Read() <- TCP.try_recv_bytes(sock, 65536, 0)
        acc : Wire.Acc() <- Wire.read.acc(dir, acc, addr, out, got)
        Wire.reads(dir, g, door, taken, open, acc)
    case _ open:
      IO.pure(net.Wire & node.Node, Wire.done(door, taken, open, acc))

def Wire.took(
  +dir: String, +n: node.Node, open: List<&1, net.Stream>, +taken: U32, took: http.Http.Took()
) -> IO(net.Wire & node.Node):
  match took:
    case (door, Ready{Done{sock}}):
      +addr = {net.Addr{0, (taken + 1 : U32)} : net.Addr}
      +n = Wire.met(n, addr, False{})
      open = List.append(&1, net.Stream, open, {[net.Stream{addr, sock, Nil{}}] : List<&1, net.Stream>})
      Wire.reads(dir, STREAMS_MOST(), door, (taken + 1 : U32), open, (Nil{}, n))
    case (door, _):
      Wire.reads(dir, STREAMS_MOST(), door, taken, open, (Nil{}, n))

# A turn of the wire: a stream taken, if one waits (up to ms), then what came
# on each stream, heard.
def Node.run.pump(+dir: String, w: net.Wire, +n: node.Node, ms: U32) -> IO(net.Wire & node.Node):
  match w:
    case net.Wire{door, open, taken}:
      do IO<net.Wire & node.Node>:
        took : http.Http.Took() <- TCP.try_accept(door, ms)
        Wire.took(dir, n, open, taken, took)

# The pieces of a message that lie in the blocks file at `path`, read.
def Wire.file(+path: String, pieces: List<&2, net.Piece>) -> IO(bytes.Bytes):
  match pieces:
    case Nil{}:
      IO.pure(bytes.Bytes, bytes.BNil{})
    case net.Piece{at, many, tail} <> pieces:
      do IO<bytes.Bytes>:
        b : bytes.Bytes <- bytes.Bytes.read(path, word.U64.lo(at), many)
        rest : bytes.Bytes <- Wire.file(path, pieces)
        return bytes.Bytes.push(bytes.Bytes.push(b, tail), rest)

def Wire.post.at(
  path: String, same: Bool, +addr: net.Addr, sock: Socket, +out: List<&2, U32>, open: List<&1, net.Stream>, s: net.Sent,
  rest: List<&1, net.Stream> -> net.Sent -> IO(List<&1, net.Stream>)
) -> IO(List<&1, net.Stream>):
  match same s:
    case True{} net.Sent{to, data}:
      out = List.append(&2, U32, out, bytes.Bytes.list(data))
      IO.pure(List<&1, net.Stream>, net.Stream{addr, sock, out} <> open)
    case True{} net.Read{to, head, pieces}:
      do IO<List<&1, net.Stream>>:
        data : bytes.Bytes <- Wire.file(path, pieces)
        out : List<&2, U32> =
          List.append(&2, U32, out, bytes.Bytes.list(bytes.Bytes.push(head, data)))
        return net.Stream{addr, sock, out} <> open
    case True{} net.Shut{to}:
      do IO<List<&1, net.Stream>>:
        Socket.close(sock)
        return open
    case False{} s:
      do IO<List<&1, net.Stream>>:
        open : List<&1, net.Stream> <- rest(open)(s)
        return net.Stream{addr, sock, out} <> open

def Wire.to(s: net.Sent) -> net.Addr:
  match s:
    case net.Sent{to, data}:
      to
    case net.Read{to, head, pieces}:
      to
    case net.Shut{to}:
      to

def Wire.post.go(+path: String, gas: Nat, open: List<&1, net.Stream>, +s: net.Sent) -> IO(List<&1, net.Stream>):
  match gas open:
    case 1n+g net.Stream{+addr, sock, out} <> open:
      same = net.Addr.same(addr, Wire.to(s))
      Wire.post.at(path, same, addr, sock, out, open, s, o => q => Wire.post.go(path, g, o, q))
    case _ open:
      IO.pure(List<&1, net.Stream>, open)

# A message goes after what waits to go on its stream; a stream to shut is
# closed.
def Wire.post(path: String, s: net.Sent, w: net.Wire) -> IO(net.Wire):
  match w:
    case net.Wire{door, open, taken}:
      do IO<net.Wire>:
        open : List<&1, net.Stream> <-
          Wire.post.go(path, STREAMS_MOST(), open, s)
        return net.Wire{door, open, taken}

def Wire.sent(+addr: net.Addr, r: http.Http.Sent()) -> IO(Maybe<&1, net.Stream>):
  match r:
    case (sock, Ready{Done{u}}):
      IO.pure(Maybe<&1, net.Stream>, Some{net.Stream{addr, sock, Nil{}}})
    case (sock, Wait{rest}):
      IO.pure(Maybe<&1, net.Stream>, Some{net.Stream{addr, sock, rest}})
    case (sock, Ready{Fail{why}}):
      do IO<Maybe<&1, net.Stream>>:
        Socket.close(sock)
        return None{}

def Wire.send.go(open: List<&1, net.Stream>) -> IO(List<&1, net.Stream>):
  match open:
    case Nil{}:
      IO.pure(List<&1, net.Stream>, Nil{})
    case net.Stream{+addr, sock, Nil{}} <> open:
      do IO<List<&1, net.Stream>>:
        rest : List<&1, net.Stream> <- Wire.send.go(open)
        return net.Stream{addr, sock, Nil{}} <> rest
    case net.Stream{+addr, sock, out} <> open:
      do IO<List<&1, net.Stream>>:
        r : http.Http.Sent() <- TCP.try_send_bytes(sock, out, 0)
        s : Maybe<&1, net.Stream> <- Wire.sent(addr, r)
        rest : List<&1, net.Stream> <- Wire.send.go(open)
        return Wire.keep(s, rest)

# What waits to go on each stream goes, as much as the stream takes now.
def Wire.send(w: net.Wire) -> IO(net.Wire):
  match w:
    case net.Wire{door, open, taken}:
      do IO<net.Wire>:
        open : List<&1, net.Stream> <- Wire.send.go(open)
        return net.Wire{door, open, taken}

def Wire.dial.end(
  +n: node.Node, +addr: net.Addr, w: net.Wire, sock: Result<&1, &1, U32 & String, Socket>
) -> IO(net.Wire & node.Node):
  match w sock:
    case net.Wire{door, open, taken} Done{sock}:
      w = {net.Wire{door, List.append(&1, net.Stream, open, {[net.Stream{addr, sock, Nil{}}] : List<&1, net.Stream>}), taken} : net.Wire}
      IO.pure(net.Wire & node.Node, (w, Wire.met(n, addr, True{})))
    case w Fail{why}:
      IO.pure(net.Wire & node.Node, (w, n))

# The addresses given by hand, read at the start: one that is none ends the
# node.
def Node.run.given.of(+text: String, addr: Result<&2, &2, String, Maybe<&2, net.Addr>>) -> IO(net.Addr):
  match addr:
    case Done{Some{addr}}:
      IO.pure(net.Addr, addr)
    case _:
      bytes.die(net.Addr, String.append("no such peer: ", text))

def Node.run.given(peers: List<&2, String>) -> IO(List<&2, net.Addr>):
  match peers:
    case Nil{}:
      IO.pure(List<&2, net.Addr>, Nil{})
    case +text <> peers:
      do IO<List<&2, net.Addr>>:
        addr : net.Addr <- Node.run.given.of(text, net.Addr.read(text))
        rest : List<&2, net.Addr> <- Node.run.given(peers)
        return addr <> rest

# A dial of an address given by hand, beside the loop (the C dials without
# waiting): its stream, or why not, comes on its channel.
type Dial is Data:
  Dial{addr: net.Addr, chan: Chan(Result<&1, &1, U32 & String, Socket>)}

def Dials.has(ds: List<&2, Dial>, +addr: net.Addr) -> Bool:
  match ds:
    case Nil{}:
      False{}
    case Dial{at, chan} <> ds:
      net.Addr.same(at, addr) || Dials.has(ds, addr)

def Dial.took(+addr: net.Addr, sock: Socket, r: net.Wire & node.Node) -> IO(net.Wire & node.Node):
  match r:
    case (w, n):
      Wire.dial.end(n, addr, w, Done{sock})

# A dial whose answer came: its stream taken as a dialed one, or, failed,
# forgotten (the next second dials again); one still going is kept.
def Dial.came(
  +addr: net.Addr,
  chan: Chan(Result<&1, &1, U32 & String, Socket>),
  ds: List<&2, Dial>,
  r: net.Wire & node.Node,
  got: Poll<Maybe<Result<&1, &1, U32 & String, Socket>>, Unit>
) -> IO(List<&2, Dial> & (net.Wire & node.Node)):
  match got:
    case Ready{Some{Done{sock}}}:
      do IO<List<&2, Dial> & (net.Wire & node.Node)>:
        r : net.Wire & node.Node <- Dial.took(addr, sock, r)
        return (ds, r)
    case Wait{u}:
      IO.pure(List<&2, Dial> & (net.Wire & node.Node), (Dial{addr, chan} <> ds, r))
    case _:
      IO.pure(List<&2, Dial> & (net.Wire & node.Node), (ds, r))

def Dials.came(+addr: net.Addr, chan: Chan(Result<&1, &1, U32 & String, Socket>), acc: List<&2, Dial> & (net.Wire & node.Node), got: Poll<Maybe<Result<&1, &1, U32 & String, Socket>>, Unit>) -> IO(List<&2, Dial> & (net.Wire & node.Node)):
  match acc:
    case (ds, r):
      Dial.came(addr, chan, ds, r, got)

# The dials going on, each looked at without waiting.
def Dials.look(ds: List<&2, Dial>, acc: List<&2, Dial> & (net.Wire & node.Node)) -> IO(List<&2, Dial> & (net.Wire & node.Node)):
  match ds:
    case Nil{}:
      IO.pure(List<&2, Dial> & (net.Wire & node.Node), acc)
    case Dial{+addr, +chan} <> ds:
      do IO<List<&2, Dial> & (net.Wire & node.Node)>:
        got : Poll<Maybe<Result<&1, &1, U32 & String, Socket>>, Unit> <- Chan.try_recv(Result<&1, &1, U32 & String, Socket>, chan, 0)
        acc : List<&2, Dial> & (net.Wire & node.Node) <- Dials.came(addr, chan, acc, got)
        Dials.look(ds, acc)

def Dials.start.at(go: Bool, +addr: net.Addr, ds: List<&2, Dial>) -> IO(List<&2, Dial>):
  match go:
    case False{}:
      IO.pure(List<&2, Dial>, ds)
    case True{}:
      do IO<List<&2, Dial>>:
        chan : Chan(Result<&1, &1, U32 & String, Socket>) <- IO.fork(Result<&1, &1, U32 & String, Socket>, TCP.connect(net.Addr.host(addr), net.Addr.port(addr)))
        return Dial{addr, chan} <> ds

# Each address given by hand that is no peer and is not being dialed is
# dialed (SPEC 10: always), each second, as the C's node_tick does: one that
# was not up yet, or whose stream ended, is dialed again.
def Dials.start(given: List<&2, net.Addr>, +n: node.Node, ds: List<&2, Dial>) -> IO(List<&2, Dial>):
  match given:
    case Nil{}:
      IO.pure(List<&2, Dial>, ds)
    case +addr <> given:
      +ds = ds
      known = Maybe.is_some(&2, net.Peer, net.Net.find(node.Node.get.net(n), addr))
      go = Bool.not(known || Dials.has(ds, addr))
      do IO<List<&2, Dial>>:
        ds : List<&2, Dial> <- Dials.start.at(go, addr, ds)
        Dials.start(given, n, ds)

def Dials.tick.at(given: List<&2, net.Addr>, ds: List<&2, Dial>, r: net.Wire & node.Node) -> IO(List<&2, Dial> & (net.Wire & node.Node)):
  match r:
    case (w, +n):
      do IO<List<&2, Dial> & (net.Wire & node.Node)>:
        ds : List<&2, Dial> <- Dials.start(given, n, ds)
        return (ds, (w, n))

def Dials.tick.go(given: List<&2, net.Addr>, acc: List<&2, Dial> & (net.Wire & node.Node)) -> IO(List<&2, Dial> & (net.Wire & node.Node)):
  match acc:
    case (ds, r):
      Dials.tick.at(given, ds, r)

def Dials.tick(ticked: Bool, given: List<&2, net.Addr>, acc: List<&2, Dial> & (net.Wire & node.Node)) -> IO(List<&2, Dial> & (net.Wire & node.Node)):
  match ticked:
    case False{}:
      IO.pure(List<&2, Dial> & (net.Wire & node.Node), acc)
    case True{}:
      Dials.tick.go(given, acc)

# After a turn: the dials that ended are taken; if the turn's second's tick
# ran, the addresses given by hand are dialed.
def Node.run.dials(ticked: Bool, given: List<&2, net.Addr>, ds: List<&2, Dial>, r: net.Wire & node.Node) -> IO(List<&2, Dial> & (net.Wire & node.Node)):
  do IO<List<&2, Dial> & (net.Wire & node.Node)>:
    acc : List<&2, Dial> & (net.Wire & node.Node) <- Dials.look(ds, (Nil{}, r))
    Dials.tick(ticked, given, acc)

def Wire.close.go(open: List<&1, net.Stream>) -> IO(Unit):
  match open:
    case Nil{}:
      IO.pure(Unit, Unit{})
    case net.Stream{addr, sock, out} <> open:
      do IO<Unit>:
        Socket.close(sock)
        Wire.close.go(open)

# The streams closed: the node's loop ended.
def Wire.close(w: net.Wire) -> IO(Unit):
  match w:
    case net.Wire{door, open, taken}:
      Wire.close.go(open)

# The nonces a miner tries between two looks of the loop at its socket.
def Node.run.slice() -> Nat:
  256n

def Node.run.mined(+n: node.Node, found: Maybe<&2, word.U64>) -> node.Node:
  match found:
    case None{}:
      n
    case Some{nonc}:
      node.Node.mined(n, nonc)

def Node.run.mines(+n: node.Node) -> Bool:
  open = node.Job.open(node.Node.get.job(n))
  open && Maybe.is_some(&2, hash.Hash, node.Node.get.mine(n))

# A slice of mining, on 2^depth cores, from nonc on.
def Node.run.mine.go(depth: Nat, +n: node.Node, nonc: word.U64) -> node.Node:
  job = node.Node.get.job(n)
  tries = Node.run.slice()
  word.Bool.if(
    node.Node,
    Node.run.mines(n),
    u => Node.run.mined(n, node.Job.mine.fork(depth, tries, job, nonc)),
    u => n
  )

# The node's own pure steps, each done again until it does not wait (Disk).
def Disk.mine(tries: Nat, +dir: String, +depth: Nat, +n: node.Node, +nonc: word.U64) ->
  IO(node.Node):
  match tries:
    case 0n:
      bytes.die(node.Node, "the state's files: a step waits for ever")
    case 1n+t:
      +m = Node.run.mine.go(depth, n, nonc)
      Disk.step.seen(
        node.Node, dir, n, node.Node.get.wait(m), m,
        n => Disk.mine(t, dir, depth, n, nonc)
      )

def Disk.turn(tries: Nat, +dir: String, +n: node.Node) -> IO(node.Node):
  match tries:
    case 0n:
      bytes.die(node.Node, "the state's files: a step waits for ever")
    case 1n+t:
      +m = node.Node.turn(n)
      Disk.step.seen(node.Node, dir, n, node.Node.get.wait(m), m, n => Disk.turn(t, dir, n))

def Disk.tick(tries: Nat, +dir: String, +n: node.Node) -> IO(node.Node):
  match tries:
    case 0n:
      bytes.die(node.Node, "the state's files: a step waits for ever")
    case 1n+t:
      +m = node.Node.tick(n)
      Disk.step.seen(node.Node, dir, n, node.Node.get.wait(m), m, n => Disk.tick(t, dir, n))

def Node.run.dead(dead: String, alive: Bool) -> IO(Unit):
  match alive:
    case True{}:
      IO.pure(Unit, Unit{})
    case False{}:
      bytes.die(Unit, dead)

# A block that the file did not take ends the node, with the C's word.
def Node.run.acts(acts: List<&2, node.Act>, +path: String, sock: net.Wire) ->
  IO(net.Wire):
  match acts:
    case Nil{}:
      IO.pure(net.Wire, sock)
    case node.Keep{+b} <> acts:
      size = word.U64.from_nat(bytes.Bytes.size(b))
      frame = bytes.Bytes.push(bytes.Bytes.push_u64(bytes.BNil{}, size), b)
      do IO<net.Wire>:
        ok : Bool <- bytes.Bytes.save(path, "a", frame)
        Node.run.dead("the blocks file: cannot write", ok)
        Node.run.acts(acts, path, sock)
    case node.Say{line} <> acts:
      do IO<net.Wire>:
        bytes.say(line)
        Node.run.acts(acts, path, sock)
    case node.Send{s} <> acts:
      do IO<net.Wire>:
        sock : net.Wire <- Wire.post(path, s, sock)
        Node.run.acts(acts, path, sock)
    case node.Unread{s} <> acts:
      Node.run.acts(acts, path, sock)

def Node.run.flush.go(
  path: String, sock: net.Wire, n: node.Node, t: node.Todo
) -> IO(net.Wire & node.Node):
  match t:
    case node.Todo{acts, +dead}:
      n = node.Node.set.todo(n, node.Todo{Nil{}, ""})
      do IO<net.Wire & node.Node>:
        sock : net.Wire <-
          Node.run.acts(List.reverse(&2, node.Act, acts), path, sock)
        sock : net.Wire <- Wire.send(sock)
        Node.run.dead(dead, String.is_empty(dead))
        return (sock, n)

def Node.run.flush.drained(+path: String, sock: net.Wire, +n: node.Node) ->
  IO(net.Wire & node.Node):
  Node.run.flush.go(path, sock, n, node.Node.get.todo(n))

# In the C's order: a block is in the file before it is said, and said before it
# is told.
def Node.run.flush.all(+path: String, sock: net.Wire, n: node.Node) ->
  IO(net.Wire & node.Node):
  do IO<net.Wire & node.Node>:
    n : node.Node <- Disk.save(Disk.dir(path), n)
    Node.run.flush.drained(path, sock, node.Node.drain(n))

# The blocks at `places`, read from the file at `path`.
def Node.run.blocks(+path: String, +c: chain.Chain, places: List<&2, U32>) ->
  IO(List<&2, block.Block>):
  match places:
    case Nil{}:
      IO.pure(List<&2, block.Block>, Nil{})
    case +p <> places:
      do IO<List<&2, block.Block>>:
        b : block.Block <- chain.Chain.read(path, c, p)
        bs : List<&2, block.Block> <- Node.run.blocks(path, c, places)
        return b <> bs

def Node.run.said(+n: node.Node, moved: Bool) -> node.Node:
  match moved:
    case True{}:
      node.Node.best.say(n, None{})
    case False{}:
      n

# After the walk, as Node.best does after a block applied at once: if the best
# block is not `was`, it is said and told; the Txs of the blocks that left the
# line go back to the pool, each block read from the file; the pool follows.
def Node.run.settled(+path: String, +n: node.Node, +was: U32) ->
  IO(node.Node):
  +c = node.Node.get.chain(n)
  +tip = chain.Chain.tip(c)
  turns = U32.to_nat(chain.Chain.size(c))
  left = node.Node.fill.left(turns, c, was, Nil{})
  do IO<node.Node>:
    bs : List<&2, block.Block> <- Node.run.blocks(path, c, left)
    n : node.Node = Node.run.said(n, U32.is_ne(tip, was))
    return node.Node.fill.keeps(node.Node.fill.back(bs, n, 0n))

def Node.run.settle.if(+path: String, +n: node.Node, stands: Bool) ->
  IO(node.Node):
  match stands:
    case True{}:
      IO.pure(node.Node, n)
    case False{}:
      +c = node.Node.get.chain(n)
      +was = chain.Chain.at(c)
      home = node.Node.get.home(n)
      turns = Nat.add(1n, U32.to_nat(chain.Chain.size(c)))
      do IO<node.Node>:
        c : chain.Chain <- Node.run.lead(turns, path, home, c)
        Node.run.settled(path, node.Node.set.chain(n, c), was)

# A state that does not stand after the best block (a line that overtook the
# state's, or a block whose parent the state is not after) walks there once
# the blocks taken are in the file; then the node does what Node.best does.
def Node.run.settle(+path: String, +n: node.Node) -> IO(node.Node):
  Node.run.settle.if(path, n, chain.Chain.stands(node.Node.get.chain(n)))

def Node.run.flush.then(
  +path: String, flushed: net.Wire & node.Node
) -> IO(net.Wire & node.Node):
  match flushed:
    case (sock, n):
      do IO<net.Wire & node.Node>:
        n : node.Node <- Node.run.settle(path, n)
        Node.run.flush.all(path, sock, n)

# What the node left to do, then the walk of a state that does not stand after
# the best block (Node.run.settle), then what that left.
def Node.run.flush(+path: String, sock: net.Wire, n: node.Node) ->
  IO(net.Wire & node.Node):
  do IO<net.Wire & node.Node>:
    flushed : net.Wire & node.Node <- Node.run.flush.all(path, sock, n)
    Node.run.flush.then(path, flushed)

def Node.run.turn.end(
  web: Node.Web(),
  secs: word.U64,
  rest: net.Wire -> Node.Web() -> node.Node -> word.U64 -> IO(Unit),
  flushed: net.Wire & node.Node
) -> IO(Unit):
  match flushed:
    case (sock, n):
      rest(sock, web, n, secs)

def Node.run.tick(same: Bool, +dir: String, +n: node.Node) -> IO(node.Node):
  match same:
    case True{}:
      IO.pure(node.Node, n)
    case False{}:
      Disk.tick(Disk.TRIES(), dir, n)

def Node.run.turn.tick(
  +path: String,
  sock: net.Wire,
  +last: word.U64,
  rest: net.Wire -> Node.Web() -> node.Node -> word.U64 -> IO(Unit),
  served: Node.Web() & node.Node
) -> IO(Unit):
  match served:
    case (web, +n):
      +secs = node.Node.clock(n)
      same = word.U64.is_eq(secs, last)
      do IO<Unit>:
        n : node.Node <- Node.run.tick(same, Disk.dir(path), n)
        flushed : net.Wire & node.Node <- Node.run.flush(path, sock, n)
        Node.run.turn.end(web, secs, rest, flushed)

def Node.run.serve.end(
  door: Listener, now: word.U64, r: node.Node & List<&1, http.Conn>
) -> IO(Node.Web() & node.Node):
  match r:
    case (n, conns):
      do IO<Node.Web() & node.Node>:
        open : Node.Web() <- http.Http.serve.end(door, now, conns)
        return (open, n)

# The explorer's connections: each one's turn (http.bend's IO, which holds no
# node), the requests read answered by the node (Http.answers), a connection
# taken.
def Node.run.serve(path: String, web: Node.Web(), +n: node.Node) ->
  IO(Node.Web() & node.Node):
  match web:
    case (door, conns):
      +now = node.Node.get.now(n)
      do IO<Node.Web() & node.Node>:
        gots : List<&1, http.Got> <- http.Http.serve.all(conns, now)
        r : node.Node & List<&1, http.Conn> <-
          http.Http.answers(path, gots, n, Nil{})
        Node.run.serve.end(door, now, r)

def Node.run.turn.web(
  +path: String,
  web: Node.Web(),
  last: word.U64,
  rest: net.Wire -> Node.Web() -> node.Node -> word.U64 -> IO(Unit),
  pumped: net.Wire & node.Node
) -> IO(Unit):
  match pumped:
    case (sock, n):
      do IO<Unit>:
        n : node.Node <- Disk.turn(Disk.TRIES(), Disk.dir(path), n)
        served : Node.Web() & node.Node <-
          Node.run.serve(path, web, node.Node.turn(n))
        Node.run.turn.tick(path, sock, last, rest, served)

# A turn, in the C's order: a slice of mining, the packets that came, the first
# Tx that waits at each peer (while one is left the next turn does not wait on
# the socket), the HTTP connections, the second's tick, what the node left to
# do.
def Node.run.turn.pump(+dir: String, sock: net.Wire, +n: node.Node) ->
  IO(net.Wire & node.Node):
  wait = Bool.pick(U32, Node.run.mines(n) || node.Node.left(n), 0, 20)
  Node.run.pump(dir, sock, n, wait)

def Node.run.turn(
  +path: String,
  depth: Nat,
  sock: net.Wire,
  web: Node.Web(),
  n: node.Node,
  nonc: word.U64,
  last: word.U64,
  now: word.U64,
  rest: net.Wire -> Node.Web() -> node.Node -> word.U64 -> IO(Unit)
) -> IO(Unit):
  +dir = Disk.dir(path)
  do IO<Unit>:
    n : node.Node <- Disk.mine(Disk.TRIES(), dir, depth, node.Node.set.now(n, now), nonc)
    pumped : net.Wire & node.Node <- Node.run.turn.pump(dir, sock, n)
    Node.run.turn.web(path, web, last, rest, pumped)

# The node's loop: `turns` turns, which no node lives through. After each
# turn the dials are looked at, and given addresses dialed each second.
def Node.run.loop(
  turns: Nat,
  +zero: word.U64,
  +path: String,
  +depth: Nat,
  +given: List<&2, net.Addr>,
  web: Node.Web(),
  +nonc: word.U64,
  +last: word.U64,
  acc: List<&2, Dial> & (net.Wire & node.Node)
) -> IO(Unit):
  match turns:
    case 0n:
      Wire.close(Pair.fst(net.Wire, node.Node, Pair.snd(List<&2, Dial>, net.Wire & node.Node, acc)))
    case 1n+turns:
      match acc:
        case (dials, r):
          match r:
            case (sock, n):
              tried = Nat.mul(Node.run.slice(), Nat.pow(2n, depth))
              next = word.U64.add(nonc, word.Nat.u64(tried))
              do IO<Unit>:
                now : word.U64 <- bytes.Time.ms(zero)
                Node.run.turn(
                  path,
                  depth,
                  sock,
                  web,
                  n,
                  nonc,
                  last,
                  now,
                  s => w => n => +l =>
                    IO.bind(
                      List<&2, Dial> & (net.Wire & node.Node),
                      Unit,
                      Node.run.dials(Bool.not(word.U64.is_eq(l, last)), given, dials, (s, n)),
                      acc => Node.run.loop(turns, zero, path, depth, given, w, next, l, acc)
                    )
                )

def Node.run.start(
  turns: Nat,
  +a: Args,
  zero: word.U64,
  path: String,
  given: List<&2, net.Addr>,
  sock: net.Wire,
  door: Listener,
  +n: node.Node
) -> IO(U32):
  +opts = Args.opts(a)
  +home = node.Node.get.home(n)
  threads = word.U64.lo(Opt.numb(opts, "--threads"))
  level = U32.show(word.U64.lo(node.Net.level(home)))
  line = String.concat([
    "network ",
    word.U64.show(node.Net.start(home)),
    ":",
    level,
    ", ",
    word.U64.show(node.Node.height(n)),
    " blocks, TCP ",
    word.U64.show(Opt.numb(opts, "--port")),
    ", explorer http://127.0.0.1:",
    word.U64.show(Opt.numb(opts, "--http")),
    "/"
  ])
  best = chain.Chain.tip(node.Node.get.chain(n))
  nonc = {word.U64{0, word.U64.lo(node.Node.get.now(n))} : word.U64}
  n = node.Node.fill(n, best)
  depth = U32.log2(threads)
  web = {(door, Nil{}) : Node.Web()}
  last = word.U64.zero()
  do IO<U32>:
    bytes.say(line)
    Node.run.loop(turns, zero, path, depth, given, web, nonc, last, (Nil{}, (sock, n)))
    return 0

def Node.run.http(+port: U32, door: Result<&1, &1, U32 & String, Listener>) ->
  IO(Listener):
  match door:
    case Fail{why}:
      why = String.append("cannot listen on TCP port ", U32.show(port))
      bytes.die(Listener, why)
    case Done{door}:
      IO.pure(Listener, door)

def Wire.open.end(port: U32, secret: hash.Hash, door: Result<&1, &1, U32 & String, Listener>) ->
  IO(net.Wire & net.Net):
  match door:
    case Fail{why}:
      bytes.die(net.Wire & net.Net, String.append("cannot listen on TCP port ", U32.show(port)))
    case Done{door}:
      IO.pure(net.Wire & net.Net, (net.Wire{door, Nil{}, 0}, net.Net.init(secret, port)))

def Wire.open.go(+port: U32, drawn: Maybe<&2, bytes.Bytes>) -> IO(net.Wire & net.Net):
  match drawn:
    case None{}:
      bytes.die(net.Wire & net.Net, "cannot read /dev/urandom")
    case Some{drawn}:
      secret = Pair.fst(hash.Hash, bytes.Reader, hash.Reader.hash()(bytes.Left{drawn}))
      do IO<net.Wire & net.Net>:
        door : Result<&1, &1, U32 & String, Listener> <- TCP.listen("0.0.0.0", port)
        Wire.open.end(port, secret, door)

# The node's door for peers, and its secret (whose first number names it).
def Wire.open(port: U32) -> IO(net.Wire & net.Net):
  do IO<net.Wire & net.Net>:
    drawn : Maybe<&2, bytes.Bytes> <- bytes.Bytes.random(32)
    Wire.open.go(port, drawn)

def Node.run.start.with(
  turns: Nat, +a: Args, zero: word.U64, path: String, door: Listener, mine: Maybe<&2, hash.Hash>,
  given: List<&2, net.Addr>, r: net.Wire & node.Node
) -> IO(U32):
  match r:
    case (w, n):
      Node.run.start(turns, a, zero, path, given, w, door, node.Node.set.mine(n, mine))

def Node.run.open(
  turns: Nat,
  +a: Args,
  zero: word.U64,
  path: String,
  home: tx.Net,
  now: word.U64,
  +port: U32,
  c: chain.Chain,
  opened: net.Wire & net.Net
) -> IO(U32):
  match opened:
    case (sock, nets):
      +opts = Args.opts(a)
      n = node.Node.set.now(node.Node.init(home, c, nets, None{}), now)
      open = String.eq(Opt.word(opts, "--open"), ON())
      host = Bool.pick(String, open, "0.0.0.0", "127.0.0.1")
      do IO<U32>:
        given : List<&2, net.Addr> <- Node.run.given(Args.peer(a))
        door : Result<&1, &1, U32 & String, Listener> <- TCP.listen(host, port)
        door : Listener <- Node.run.http(port, door)
        mine : Maybe<&2, hash.Hash> <- Node.run.mine(Opt.text(opts, "--mine"))
        Node.run.start.with(turns, a, zero, path, door, mine, given, (sock, n))

def Node.run.port.of(port: Result<&2, &2, String, U32>) -> IO(U32):
  match port:
    case Fail{why}:
      bytes.die(U32, why)
    case Done{port}:
      IO.pure(U32, port)

def Node.run.port(opts: List<&2, Opt>, name: String) -> IO(U32):
  Node.run.port.of(net.Port.read(Opt.word(opts, name)))

# A node holds its blocks file locked (flock, as the C's node does) for its
# life: a second node of either client on the same DIR/START.LEVEL ends here,
# before it writes a byte. The file is never closed: the system drops the
# lock when the process ends, by kill -9 too.
def Node.run.lock.end(got: File & Result<&1, &1, U32 & String, Unit>) -> IO(Unit):
  match got:
    case (file, Fail{why}):
      bytes.die(Unit, "another node runs on this directory")
    case (file, Done{u}):
      IO.pure(Unit, u)

def Node.run.lock.go(+files: String, file: Result<&1, &1, U32 & String, File>) -> IO(Unit):
  match file:
    case Fail{why}:
      bytes.die(Unit, String.append(files, ": cannot open the blocks file"))
    case Done{file}:
      do IO<Unit>:
        got : File & Result<&1, &1, U32 & String, Unit> <- File.lock(file)
        Node.run.lock.end(got)

def Node.run.lock(+files: String) -> IO(Unit):
  do IO<Unit>:
    file : Result<&1, &1, U32 & String, File> <- File.open(String.append(files, "/blocks"), "a")
    Node.run.lock.go(files, file)

# The start reads --http before all else, as the C's.
def Node.run.go(turns: Nat, +a: Args) -> IO(U32):
  do IO<U32>:
    +zero : word.U64 <- bytes.Time.zero()
    +opts : List<&2, Opt> = Args.opts(a)
    +dir : String = Opt.word(opts, "--dir")
    http : U32 <- Node.run.port(opts, "--http")
    +home : tx.Net <- Node.network(a)
    +files : String <- Node.files(dir, home)
    made : Result<&1, &1, U32 & String, U32 & (String & String)> <-
      Process.run("mkdir", ["-p", files], "", 64, 1000)
    held : Unit <- Node.run.lock(files)
    +now : word.U64 <- bytes.Time.ms(zero)
    +path : String = String.append(files, "/blocks")
    secs : word.U64 = word.U64.div(now, word.U64{1000, 0})
    c : chain.Chain <- Node.run.chain(home, path, secs)
    port : U32 <- Node.run.port(opts, "--port")
    opened : net.Wire & net.Net <- Wire.open(port)
    Node.run.open(turns, a, zero, path, home, now, http, c, opened)

# The loop's turns, 2^48 less 2^32: no node lives through them.
def Node.run(a: Args) -> IO(U32):
  Node.run.go(Nat.mul(Nat.mul(65536n, 65536n), 65535n), a)

# Wallet
# ------

def Wallet.must(-A: Data, r: Result<&2, &2, String, A>) -> IO(A):
  match r:
    case Fail{why}:
      bytes.die(A, why)
    case Done{x}:
      IO.pure(A, x)

def Wallet.file.go(path: String, file: Maybe<&2, bytes.Bytes>) ->
  IO(bytes.Bytes):
  match file:
    case None{}:
      bytes.die(bytes.Bytes, String.append("cannot read ", path))
    case Some{file}:
      IO.pure(bytes.Bytes, file)

def Wallet.file(+path: String) -> IO(bytes.Bytes):
  do IO<bytes.Bytes>:
    file : Maybe<&2, bytes.Bytes> <- bytes.Bytes.load(path)
    Wallet.file.go(path, file)

# A wallet speaks to its node as a peer (SPEC 10): it dials the node's port,
# takes the node's hello (which names the network), says its own, and asks
# one question 'w' at a time; an answer is lines of `name value`.

def Wallet.frame(kind: Char, +data: bytes.Bytes) -> List<&2, U32>:
  size = U32.from_nat(bytes.Bytes.size(data))
  head = bytes.Bytes.from_vec(4n, word.U32.bytes(size))
  k = word.Byte.from_u32(Char.to_u32(kind))
  bytes.Bytes.list(bytes.BCon{k, bytes.Bytes.push(head, data)})

def Wallet.find(msgs: List<&2, net.Came>, +kind: Char) -> Maybe<&2, bytes.Bytes>:
  match msgs:
    case Nil{}:
      None{}
    case net.Came{k, data} <> msgs:
      word.Bool.if(Maybe<&2, bytes.Bytes>, Char.is_eq(k, kind), u => Some{data}, u => Wallet.find(msgs, kind))

def Wallet.cut(+got: bytes.Bytes, +kind: Char) -> Maybe<&2, bytes.Bytes>:
  r = net.Frames.cut(1n+bytes.Bytes.size(got), got, Nil{})
  Wallet.find(Pair.snd(bytes.Bytes, List<&2, net.Came>, Pair.fst(bytes.Bytes & List<&2, net.Came>, Bool, r)), kind)

def Wallet.take.more(
  got: bytes.Bytes,
  read: Socket & Result<&1, &1, U32 & String, Maybe<&1, List<&2, U32>>>,
  next: Socket -> bytes.Bytes -> IO(Socket & bytes.Bytes)
) -> IO(Socket & bytes.Bytes):
  match read:
    case (sock, Done{Some{data}}):
      next(sock)(bytes.Bytes.push(got, bytes.Bytes.from_list(data)))
    case (sock, _):
      do IO<Socket & bytes.Bytes>:
        Socket.close(sock)
        bytes.die(Socket & bytes.Bytes, "the node hung up")

def Wallet.take.step(
  found: Maybe<&2, bytes.Bytes>, sock: Socket, got: bytes.Bytes,
  next: Socket -> bytes.Bytes -> IO(Socket & bytes.Bytes)
) -> IO(Socket & bytes.Bytes):
  match found:
    case Some{data}:
      IO.pure(Socket & bytes.Bytes, (sock, data))
    case None{}:
      do IO<Socket & bytes.Bytes>:
        r : Socket & Result<&1, &1, U32 & String, Maybe<&1, List<&2, U32>>> <- TCP.recv_bytes(sock, 65536)
        Wallet.take.more(got, r, next)

# The first message of `kind` that came on the stream (others pass): its bytes.
# `got` holds what came, from the stream's start.
def Wallet.take(turns: Nat, sock: Socket, +kind: Char, +got: bytes.Bytes) ->
  IO(Socket & bytes.Bytes):
  match turns:
    case 0n:
      bytes.die(Socket & bytes.Bytes, "the node said nothing")
    case 1n+t:
      Wallet.take.step(Wallet.cut(got, kind), sock, got, s => g => Wallet.take(t, s, kind, g))

def Wallet.u64(b: bytes.Bytes, at: Nat) -> word.U64:
  word.U64.from_bytes(bytes.Bytes.vec(8n, bytes.Bytes.drop(at, b)))

# What a question is on the wire: the path of the HTTP the wallet asked of old.
def Wallet.question(path: String, post: Maybe<&2, String>) -> bytes.Bytes:
  match post:
    case Some{hex}:
      bytes.BCon{word.Byte.from_u32(116), Maybe.default(&2, bytes.Bytes, bytes.Hex.read(hex), bytes.BNil{})}
    case None{}:
      addr = String.drop(path, 7n)
      bytes.BCon{word.Byte.from_u32(101), Maybe.default(&2, bytes.Bytes, bytes.Hex.read(addr), bytes.BNil{})}

def Wallet.answer.end(w: Socket & bytes.Bytes) -> IO(String):
  match w:
    case (sock, data):
      do IO<String>:
        Socket.close(sock)
        return exec.Bytes.text(data)

def Wallet.answer.w(s: Socket & Result<&1, &1, (U32 & String) & List<&2, U32>, Unit>, +got: bytes.Bytes) -> IO(String):
  match s:
    case (sock, r):
      do IO<String>:
        w : Socket & bytes.Bytes <- Wallet.take(4096n, sock, 'w', got)
        Wallet.answer.end(w)

def Wallet.answer.with(info: Bool, text: String, sock: Socket, +got: bytes.Bytes, path: String, post: Maybe<&2, String>) ->
  IO(String):
  match info:
    case True{}:
      do IO<String>:
        Socket.close(sock)
        return text
    case False{}:
      do IO<String>:
        s : Socket & Result<&1, &1, (U32 & String) & List<&2, U32>, Unit> <-
          TCP.send_bytes(sock, Wallet.frame('w', Wallet.question(path, post)))
        Wallet.answer.w(s, got)

def Wallet.answer.go(info: Bool, text: String, s: Socket & Result<&1, &1, (U32 & String) & List<&2, U32>, Unit>,
  +got: bytes.Bytes, path: String, post: Maybe<&2, String>) -> IO(String):
  match s:
    case (sock, r):
      Wallet.answer.with(info, text, sock, got, path, post)

def Wallet.answer(info: Bool, start: word.U64, level: word.U64, w: Socket & bytes.Bytes, +got: bytes.Bytes,
  path: String, post: Maybe<&2, String>) -> IO(String):
  match w:
    case (sock, +hello):
      +start = Wallet.u64(hello, 0n)
      +level = Wallet.u64(hello, 8n)
      text = String.concat(["start ", word.U64.show(start), "\nlevel ", word.U64.show(level), "\n"])
      mine = bytes.Bytes.push_u64(bytes.Bytes.push_u64(bytes.BNil{}, start), level)
      mine = bytes.Bytes.push_u64(bytes.Bytes.push_u64(mine, word.U64.zero()), word.U64.zero())
      do IO<String>:
        s : Socket & Result<&1, &1, (U32 & String) & List<&2, U32>, Unit> <- TCP.send_bytes(sock, Wallet.frame('h', mine))
        Wallet.answer.go(info, text, s, got, path, post)

def Wallet.ask.to(node: String, +path: String, post: Maybe<&2, String>, sock: Result<&1, &1, U32 & String, Socket>) ->
  IO(String):
  match sock:
    case Fail{why}:
      bytes.die(String, String.append("no node answers at ", node))
    case Done{sock}:
      do IO<String>:
        w : Socket & bytes.Bytes <- Wallet.take(4096n, sock, 'h', bytes.BNil{})
        Wallet.answer(String.eq(path, "/info"), word.U64.zero(), word.U64.zero(), w, bytes.BNil{}, path, post)

def Wallet.ask.go(+node: String, path: String, post: Maybe<&2, String>, addr: Result<&2, &2, String, Maybe<&2, net.Addr>>) ->
  IO(String):
  match addr:
    case Done{Some{net.Addr{host, port}}}:
      host = net.Addr.host(net.Addr{host, 0})
      do IO<String>:
        sock : Result<&1, &1, U32 & String, Socket> <- TCP.connect(host, port)
        Wallet.ask.to(node, path, post, sock)
    case _:
      bytes.die(String, String.append("no such node: ", node))

# A question of the node: "/info" (the network, from its hello), "/entry/ADDR"
# ('w' 'e'), or a Tx's hex ('w' 't'). The answer's lines.
def Wallet.ask(a: Args, path: String, post: Maybe<&2, String>) -> IO(String):
  +node = Opt.word(Args.opts(a), "--node")
  Wallet.ask.go(node, path, post, net.Addr.read(node))

def Wallet.field.line(lines: List<&2, String>, +head: String) -> Maybe<&2, String>:
  match lines:
    case Nil{}:
      None{}
    case +l <> lines:
      word.Bool.if(Maybe<&2, String>, String.starts_with(l, head), u => Some{String.drop(l, String.length(head))}, u => Wallet.field.line(lines, head))

# The value of the line `name VALUE` that the node said.
def Wallet.field(said: String, name: String, nth: Nat) -> Result<&2, &2, String, Maybe<&2, String>>:
  Done{Wallet.field.line(String.split(said, '\n'), String.append(name, " "))}

def Wallet.said.go(said: String, text: Maybe<&2, String>) -> IO(String):
  match text:
    case None{}:
      bytes.die(String, String.append("the node said: ", said))
    case Some{text}:
      IO.pure(String, text)

def Wallet.said(+said: String, name: String) -> IO(String):
  do IO<String>:
    text : Maybe<&2, String> <-
      Wallet.must(Maybe<&2, String>, Wallet.field(said, name, 0n))
    Wallet.said.go(said, text)

def Wallet.read.wrote(net: tx.Net, secret: hash.Hash, path: String, ok: Bool) ->
  IO(tx.Net & hash.Hash):
  match ok:
    case False{}:
      bytes.die(tx.Net & hash.Hash, String.append("cannot make ", path))
    case True{}:
      do IO<tx.Net & hash.Hash>:
        mode : Result<&1, &1, U32 & String, U32 & (String & String)> <-
          Process.run("chmod", ["600", path], "", 64, 1000)
        return (net, secret)

def Wallet.read.make(
  net: tx.Net, +path: String, drawn: Maybe<&2, bytes.Bytes>
) -> IO(tx.Net & hash.Hash):
  match drawn:
    case None{}:
      bytes.die(tx.Net & hash.Hash, String.append("cannot make ", path))
    case Some{drawn}:
      secret = hash.Reader.hash()(bytes.Left{drawn})
      +secret = Pair.fst(hash.Hash, bytes.Reader, secret)
      line = String.append(hash.Hash.text(secret), "\n")
      line = bytes.Bytes.print(bytes.BNil{}, line)
      do IO<tx.Net & hash.Hash>:
        ok : Bool <- bytes.Bytes.save(path, "w", line)
        Wallet.read.wrote(net, secret, path, ok)

def Wallet.read.hex(net: tx.Net, path: String, secret: Maybe<&2, hash.Hash>) ->
  IO(tx.Net & hash.Hash):
  match secret:
    case None{}:
      bytes.die(tx.Net & hash.Hash, String.append(path, " is not a wallet"))
    case Some{secret}:
      IO.pure(tx.Net & hash.Hash, (net, secret))

def Wallet.read.end(net: tx.Net, +path: String, file: Maybe<&2, bytes.Bytes>) ->
  IO(tx.Net & hash.Hash):
  match file:
    case None{}:
      do IO<tx.Net & hash.Hash>:
        drawn : Maybe<&2, bytes.Bytes> <- bytes.Bytes.random(32)
        Wallet.read.make(net, path, drawn)
    case Some{file}:
      hex = exec.Bytes.text(bytes.Bytes.take(64n, file))
      Wallet.read.hex(net, path, hash.Hash.read(hex))

# A wallet's file: its secret, 64 hex digits; made of 32 bytes from the system
# if it is not there. Its secrets are of the node's network alone.
def Wallet.read(a: Args, +path: String) -> IO(tx.Net & hash.Hash):
  do IO<tx.Net & hash.Hash>:
    +info : String <- Wallet.ask(a, "/info", None{})
    start : String <- Wallet.said(info, "start")
    level : String <- Wallet.said(info, "level")
    level : word.U64 = word.U64.from_u32(word.U64.lo(word.U64.numb(level, 10)))
    file : Maybe<&2, bytes.Bytes> <- bytes.Bytes.load(path)
    Wallet.read.end(tx.Net{word.U64.numb(start, 10), level}, path, file)

# Each secret signs one Tx. The network is in it, so that one file never signs
# twice with one secret on two networks.
def Wallet.nth(net: tx.Net, wallet: hash.Hash, n: word.U64) -> hash.Hash:
  match net:
    case tx.Net{start, level}:
      b = hash.Bytes.push_hash(bytes.BNil{}, wallet)
      b = bytes.Bytes.push_u64(b, start)
      b = bytes.Bytes.push_u64(b, level)
      hash.Hash.of(bytes.Bytes.push_u64(b, n))

def Wallet.account(net: tx.Net, wallet: hash.Hash) -> hash.Hash:
  sign.Sign.key(Wallet.nth(net, wallet, word.U64.zero()))

def Wallet.size.end(+bytes: word.U64, +size: word.U64, +work: word.U64) ->
  Result<&2, &2, String, word.U64>:
  small = word.U64.is_lt(size, bytes)
  large = word.U64.is_lt(block.BLOCK_SIZE(), size)
  heavy = word.U64.is_lt(block.BLOCK_WORK(), work)
  why = String.concat([
    "no block can hold this transaction: ",
    word.U64.show(bytes),
    " bytes, size ",
    word.U64.show(size),
    ", work ",
    word.U64.show(work)
  ])
  Bool.pick(
    Result<&2, &2, String, word.U64>,
    small || large || heavy,
    Fail{why},
    Done{size}
  )

# The Tx's bytes and its cells', or --size. Fails if no block can hold the Tx:
# the wallet alone has the Tx.
def Wallet.size(+a: Args, body: String) -> Result<&2, &2, String, word.U64>:
  bytes = Nat.add(tx.TX_BYTES(), String.length(body))
  +bytes = word.U64.from_nat(bytes)
  +size = Opt.numb(Args.opts(a), "--size")
  least = word.U64.from_nat(exec.LEAST_ROOM())
  cells = word.U64.mul(word.U64{16, 0}, word.U64.add(least, Args.cells(a)))
  fits = word.U64.add(bytes, cells)
  size = Bool.pick(word.U64, word.U64.is_zero(size), fits, size)
  Wallet.size.end(bytes, size, Args.work(a))

def Wallet.send.end(said: String, +why: String, ok: Bool) -> IO(U32):
  match ok:
    case False{}:
      do IO<U32>:
        bytes.say(String.append("not sent: ", why))
        return 1
    case True{}:
      do IO<U32>:
        name : String <- Wallet.said(said, "hash")
        bytes.say(String.concat(["sent ", name, " (", why, ")"]))
        return 0

def Wallet.send.wrote(a: Args, sent: String, hex: String, ok: Bool) ->
  IO(U32):
  match ok:
    case False{}:
      why = String.concat(["cannot write ", sent, ": nothing was sent"])
      bytes.die(U32, why)
    case True{}:
      do IO<U32>:
        +said : String <- Wallet.ask(a, "/tx", Some{hex})
        ok : String <- Wallet.said(said, "ok")
        why : String <- Wallet.said(said, "why")
        Wallet.send.end(said, why, U32.is_eq(word.String.at(ok, 0n), 49))

# If the file's last line did not end, that line goes and the file is written
# whole (the C cuts it there and adds: the same bytes); else the line is added.
def Wallet.send.post(
  a: Args,
  +sent: String,
  nth: word.U64,
  +kept: Maybe<&2, String>,
  t: Maybe<&2, tx.Tx>
) -> IO(U32):
  match t:
    case None{}:
      bytes.die(U32, "no salt makes a digest to sign")
    case Some{t}:
      +hex = bytes.Hex.show(tx.Tx.push(bytes.BNil{}, t))
      line = String.concat([word.U64.show(nth), " ", hex, "\n"])
      mode = Bool.pick(String, Maybe.is_some(&2, String, kept), "w", "a")
      text = String.append(Maybe.default(&2, String, kept, ""), line)
      do IO<U32>:
        ok : Bool <-
          bytes.Bytes.save(sent, mode, bytes.Bytes.print(bytes.BNil{}, text))
        Wallet.send.wrote(a, sent, hex, ok)

def Wallet.send.sign(
  +a: Args,
  body: String,
  +net: tx.Net,
  +wallet: hash.Hash,
  addr: hash.Hash,
  +nth: word.U64,
  size: word.U64
) -> Maybe<&2, tx.Tx>:
  next = word.U64.add(nth, word.U64{1, 0})
  next = sign.Sign.key(Wallet.nth(net, wallet, next))
  fees = Opt.numb(Args.opts(a), "--fee")
  none = sign.Reader.hashes(32n)(bytes.Over{})
  none = Pair.fst(word.Vec(hash.Hash, 32n), bytes.Reader, none)
  t = {
    tx.Tx{
      addr,
      next,
      fees,
      Args.work(a),
      size,
      word.U64.zero(),
      bytes.Bytes.print(bytes.BNil{}, body),
      sign.Sign{none},
      hash.Hash.zero()
    } : tx.Tx
  }
  tx.Tx.sign(1000000000n, net, t, Wallet.nth(net, wallet, nth))

def Wallet.send.make(
  +a: Args,
  +body: String,
  sent: String,
  net: tx.Net,
  wallet: hash.Hash,
  addr: hash.Hash,
  +nth: word.U64,
  kept: Maybe<&2, String>
) -> IO(U32):
  do IO<U32>:
    size : word.U64 <- Wallet.must(word.U64, Wallet.size(a, body))
    signed : Maybe<&2, tx.Tx> =
      Wallet.send.sign(a, body, net, wallet, addr, nth, size)
    Wallet.send.post(a, sent, nth, kept, signed)

def Wallet.kept.if(a: Args, hex: String, kept: Bool) -> IO(Unit):
  match kept:
    case False{}:
      IO.pure(Unit, Unit{})
    case True{}:
      do IO<Unit>:
        said : String <- Wallet.ask(a, "/tx", Some{String.drop(hex, 1n)})
        return Unit{}

def Wallet.kept.one(a: Args, seen: word.U64, line: word.U64 & String) ->
  IO(Unit):
  match line:
    case (was, +hex):
      later = Bool.not(word.U64.is_lt(was, seen))
      kept = later && U32.is_eq(word.String.at(hex, 0n), 32)
      Wallet.kept.if(a, hex, kept)

# Each kept Tx of a secret that no block has seen is given to the node again:
# the lines "number hex" whose number is `seen` or more.
def Wallet.kept(lines: List<&2, String>, +a: Args, +seen: word.U64) ->
  IO(Unit):
  match lines:
    case Nil{}:
      IO.pure(Unit, Unit{})
    case line <> lines:
      do IO<Unit>:
        Wallet.kept.one(a, seen, word.U64.read(line, 10))
        Wallet.kept(lines, a, seen)

def Wallet.kept.con(line: String, r: List<&2, String> & Bool) ->
  List<&2, String> & Bool:
  match r:
    case (lines, cut):
      (line <> lines, cut)

def Wallet.kept.whole(lines: List<&2, String>) -> List<&2, String> & Bool:
  match lines:
    case Nil{}:
      (Nil{}, False{})
    case last <> Nil{}:
      (Nil{}, Bool.not(String.is_empty(last)))
    case line <> lines:
      Wallet.kept.con(line, Wallet.kept.whole(lines))

# A last line that does not end was cut as it was written, and is none.
def Wallet.kept.lines(old: Maybe<&2, bytes.Bytes>) -> List<&2, String> & Bool:
  match old:
    case None{}:
      (Nil{}, False{})
    case Some{old}:
      text = nanobend.String.cut(exec.Bytes.text(old))
      Wallet.kept.whole(String.split(text, '\n'))

def Lines.text(lines: List<&2, String>) -> String:
  match lines:
    case Nil{}:
      ""
    case line <> lines:
      String.concat([line, "\n", Lines.text(lines)])

def Wallet.kept.next(last: Maybe<&2, String>) -> word.U64:
  match last:
    case None{}:
      word.U64.zero()
    case Some{line}:
      word.U64.add(word.U64.numb(line, 10), word.U64{1, 0})

# The number of the secret whose key is the account's, looked for from `nth`
# down, then up. None if it comes to 2^20.
def Wallet.seen(
  turns: Nat,
  +net: tx.Net,
  +wallet: hash.Hash,
  +key: hash.Hash,
  +nth: word.U64,
  +n: word.U64
) -> Maybe<&2, word.U64>:
  match turns:
    case 0n:
      None{}
    case 1n+turns:
      mine = sign.Sign.key(Wallet.nth(net, wallet, n))
      +one = word.U64.from_u32(1)
      down = Bool.pick(
        word.U64,
        word.U64.is_zero(n),
        word.U64.add(nth, one),
        word.U64.sub(n, one)
      )
      up = word.U64.is_lt(nth, n)
      +next = Bool.pick(word.U64, up, word.U64.add(n, one), down)
      over = Bool.not(word.U64.is_lt(next, word.U64{1048576, 0}))
      word.Bool.if(
        Maybe<&2, word.U64>,
        hash.Hash.same(mine, key),
        u => Some{n},
        u => word.Bool.if(
          Maybe<&2, word.U64>,
          over,
          u => None{},
          u => Wallet.seen(turns, net, wallet, key, nth, next)
        )
      )

def Wallet.send.seen(
  +a: Args,
  body: String,
  +sent: String,
  net: tx.Net,
  wallet: hash.Hash,
  addr: hash.Hash,
  +nth: word.U64,
  +lines: List<&2, String>,
  cut: Bool,
  seen: Maybe<&2, word.U64>
) -> IO(U32):
  match seen:
    case None{}:
      why = String.append("the account's key is none of this ", "wallet's")
      bytes.die(U32, String.append(why, " first million"))
    case Some{+seen}:
      nth = Bool.pick(word.U64, word.U64.is_lt(nth, seen), seen, nth)
      text = Lines.text(lines)
      kept = {Some{text} : Maybe<&2, String>}
      kept = Bool.pick(Maybe<&2, String>, cut, kept, None{})
      do IO<U32>:
        done : Unit <- Wallet.kept(lines, a, seen)
        Wallet.send.make(a, body, sent, net, wallet, addr, nth, kept)

def Wallet.send.old(
  a: Args,
  body: String,
  sent: String,
  +net: tx.Net,
  +wallet: hash.Hash,
  addr: hash.Hash,
  +key: hash.Hash,
  old: List<&2, String> & Bool
) -> IO(U32):
  match old:
    case (+lines, cut):
      +nth = Wallet.kept.next(List.last(&2, String, lines))
      turns = Nat.add(1048577n, U32.to_nat(word.U64.lo(nth)))
      seen = Wallet.seen(turns, net, wallet, key, nth, nth)
      Wallet.send.seen(a, body, sent, net, wallet, addr, nth, lines, cut, seen)

def Wallet.send.kind(
  a: Args,
  body: String,
  path: String,
  +net: tx.Net,
  +wallet: hash.Hash,
  +addr: hash.Hash,
  +entry: String,
  account: Bool
) -> IO(U32):
  match net account:
    case net False{}:
      addr = hash.Hash.text(addr)
      why = String.concat(["the account ", addr, " has no coin yet"])
      bytes.die(U32, why)
    case tx.Net{+start, +level} True{}:
      low = U32.show(word.U64.lo(level))
      high = word.U64.show(start)
      +sent = String.concat([path, ".", high, ".", low, ".sent"])
      net = {tx.Net{start, level} : tx.Net}
      do IO<U32>:
        key : String <- Wallet.said(entry, "key")
        none : hash.Hash = hash.Hash.of(bytes.BNil{})
        key : hash.Hash =
          Maybe.default(&2, hash.Hash, hash.Hash.read(key), none)
        old : Maybe<&2, bytes.Bytes> <- bytes.Bytes.load(sent)
        Wallet.send.old(
          a, body, sent, net, wallet, addr, key, Wallet.kept.lines(old)
        )

def Wallet.send.read(
  +a: Args, body: String, path: String, read: tx.Net & hash.Hash
) -> IO(U32):
  match read:
    case (+net, +wallet):
      +addr = Wallet.account(net, wallet)
      ask = String.append("/entry/", hash.Hash.text(addr))
      do IO<U32>:
        +entry : String <- Wallet.ask(a, ask, None{})
        kind : String <- Wallet.said(entry, "kind")
        account : Bool = String.eq(kind, "account")
        Wallet.send.kind(a, body, path, net, wallet, addr, entry, account)

# A secret signs once, and no block is final: so the wallet keeps for ever, in
# FILE.START.LEVEL.sent, each Tx it signed after the number of its secret. Each
# kept Tx of a secret that no block has seen is given again, never signed anew,
# and the new Tx takes the secret after the last kept one's. Prints what became
# of it: 0 if it joined the node's pool.
def Wallet.send(+a: Args, body: String) -> IO(U32):
  +path = Opt.word(Args.opts(a), "--wallet")
  do IO<U32>:
    read : tx.Net & hash.Hash <- Wallet.read(a, path)
    Wallet.send.read(a, body, path, read)

# None to an account; a new account's where there is none; any call's to a
# contract.
def Wallet.room.of(a: Args, +kind: String) -> word.U64:
  user = word.U64.from_nat(exec.LEAST_ROOM())
  cells = Bool.pick(word.U64, String.eq(kind, "none"), user, Args.cells(a))
  Bool.pick(word.U64, String.eq(kind, "account"), word.U64.zero(), cells)

def Wallet.room(+a: Args, hex: String) -> IO(word.U64):
  do IO<word.U64>:
    entry : String <-
      Wallet.ask(a, String.append("/entry/", String.take(hex, 64n)), None{})
    kind : String <- Wallet.said(entry, "kind")
    return Wallet.room.of(a, kind)

def Wallet.units.go(text: String, +units: word.U64, +place: word.U64) ->
  word.U64:
  match text:
    case SNil{}:
      units
    case SCon{+c, t}:
      d = word.U64.from_u32((Char.to_u32(c) - 48 : U32))
      more = word.U64.add(units, word.U64.mul(d, place))
      word.Bool.if(
        word.U64,
        Char.is_digit(c),
        u => Wallet.units.go(t, more, word.U64.div(place, word.U64{10, 0})),
        u => units
      )

def Wallet.units.end(r: word.U64 & String) -> word.U64:
  match r:
    case (whole, dot):
      units = word.U64.mul(whole, block.KI())
      place = word.U64.div(block.KI(), word.U64{10, 0})
      Wallet.units.go(String.skip(dot, 46), units, place)

# A number of Ki, as "12" or "0.5", in units.
def Wallet.units(ki: String) -> word.U64:
  Wallet.units.end(word.U64.read(ki, 10))

def Wallet.addr.go(hex: String, addr: Maybe<&2, hash.Hash>) ->
  Result<&2, &2, String, String>:
  match addr:
    case None{}:
      Fail{String.append("not an address: ", hex)}
    case Some{hash.Hash{a, b, c, d}}:
      a = word.U64.show(a)
      b = word.U64.show(b)
      c = word.U64.show(c)
      d = word.U64.show(d)
      Done{String.concat(["(", a, ", ", b, ", ", c, ", ", d, ")"])}

def Wallet.addr(+hex: String) -> Result<&2, &2, String, String>:
  Wallet.addr.go(hex, hash.Hash.read(hex))

def Wallet.data.numbs.of(text: String, addr: Maybe<&2, hash.Hash>) ->
  List<&2, word.U64>:
  match addr:
    case None{}:
      [word.U64.numb(text, 0)]
    case Some{hash.Hash{a, b, c, d}}:
      [a, b, c, d]

def Wallet.data.numbs(words: List<&2, String>) -> List<&2, word.U64>:
  match words:
    case Nil{}:
      Nil{}
    case +w <> words:
      numbs = Wallet.data.numbs.of(w, hash.Hash.read(w))
      List.append(&2, word.U64, numbs, Wallet.data.numbs(words))

def Wallet.data.go(numbs: List<&2, word.U64>) -> String:
  match numbs:
    case Nil{}:
      "-$"
    case n <> numbs:
      String.concat(["+(", word.U64.show(n), ", ", Wallet.data.go(numbs), ")"])

# A word of 64 hex digits is an address: its four numbers.
def Wallet.data(a: Args, from: Nat) -> String:
  words = List.drop(&2, String, Args.word(a), from)
  Wallet.data.go(Wallet.data.numbs(words))

def Wallet.body(actn: String) -> String:
  String.concat([BODY_HEAD(), actn, BODY_TAIL()])

# Actn
# ----

# Send(addr, coin, argm): pays an address, and calls it if a contract.
def Actn.send(addr: String, coin: word.U64, argm: String) -> String:
  String.concat(["++-(", addr, ", ", word.U64.show(coin), ", ", argm, ")"])

# Inst(main, init, salt, argm): makes a contract.
def Actn.inst(main: word.U64, init: word.U64, salt: word.U64, argm: String) ->
  String:
  main = word.U64.show(main)
  init = word.U64.show(init)
  salt = word.U64.show(salt)
  String.concat(["+-(", main, ", ", init, ", ", salt, ", ", argm, ")"])

def Actn.defn.go(numbers: Nat, +file: bytes.Bytes) -> String:
  match numbers:
    case 0n:
      "-$"
    case 1n+numbers:
      n = word.U64.from_bytes(bytes.Bytes.vec(8n, file))
      rest = Actn.defn.go(numbers, bytes.Bytes.drop(8n, file))
      String.concat(["+(0x", word.U64.hex(n), ",", rest, ")"])

# Defn(code): adds a file to the Book.
def Actn.defn(numbers: Nat, file: bytes.Bytes) -> String:
  String.append("-", Actn.defn.go(numbers, file))

# Main
# ----

def Main.argv(args: List<List<&2, U32>>) -> List<&2, String>:
  match args:
    case Nil{}:
      Nil{}
    case a <> args:
      exec.Bytes.text(bytes.Bytes.from_list(a)) <> Main.argv(args)

# kindelia node
def Main.node(a: Args) -> IO(U32):
  Node.run(a)

def Main.key.end(read: tx.Net & hash.Hash) -> IO(U32):
  match read:
    case (net, wallet):
      addr = Wallet.account(net, wallet)
      do IO<U32>:
        bytes.say(hash.Hash.text(addr))
        return 0

# kindelia key [FILE]
def Main.key(+a: Args) -> IO(U32):
  path = Opt.word(Args.opts(a), "--wallet")
  path = Maybe.default(&2, String, List.head(&2, String, Args.word(a)), path)
  do IO<U32>:
    read : tx.Net & hash.Hash <- Wallet.read(a, path)
    Main.key.end(read)

# A send asks the cells that its address needs, and no more.
def Main.call.room(+a: Args, send: Bool) -> IO(word.U64):
  match send:
    case False{}:
      IO.pure(word.U64, Args.cells(a))
    case True{}:
      Wallet.room(a, Args.at(a, 0n))

# kindelia send TO KI, kindelia call ADDR KI [NUMBER]..: a send is a
# call with no number.
def Main.call(+a: Args, send: Bool) -> IO(U32):
  coin = Wallet.units(Args.at(a, 1n))
  do IO<U32>:
    addr : String <- Wallet.must(String, Wallet.addr(Args.at(a, 0n)))
    actn : String = Actn.send(addr, coin, Wallet.data(a, 2n))
    cells : word.U64 <- Main.call.room(a, send)
    Wallet.send(Args.ask(a, cells, Args.work(a)), Wallet.body(actn))

def Main.make.end(+a: Args, read: tx.Net & hash.Hash) -> IO(U32):
  match read:
    case (net, wallet):
      main = word.U64.numb(Args.at(a, 0n), 0)
      init = word.U64.numb(Args.at(a, 1n), 0)
      +salt = word.U64.numb(Args.at(a, 2n), 0)
      addr = hash.Hash.with(Wallet.account(net, wallet), salt)
      actn = Actn.inst(main, init, salt, Wallet.data(a, 3n))
      do IO<U32>:
        bytes.say(String.append("contract ", hash.Hash.text(addr)))
        Wallet.send(a, Wallet.body(actn))

# kindelia make MAIN INIT SALT [NUMBER]..
def Main.make(+a: Args) -> IO(U32):
  path = Opt.word(Args.opts(a), "--wallet")
  do IO<U32>:
    read : tx.Net & hash.Hash <- Wallet.read(a, path)
    Main.make.end(a, read)

def Main.deploy.end(
  a: Args, work: word.U64, body: String, cells: Maybe<&2, word.U64>
) -> IO(U32):
  match cells:
    case None{}:
      IO.pure(U32, 1)
    case Some{cells}:
      Wallet.send(Args.ask(a, cells, work), body)

# A deploy asks room for its numbers' cells and 256 more (the C's ASK_CELLS):
# a file that the Book refuses, or that needs more, loses its fee; nothing is
# signed for a file whose bytes alone no block can hold.
def Main.deploy.go(+a: Args, +file: bytes.Bytes) -> IO(U32):
  +numbers = Nat.div(Nat.add(bytes.Bytes.size(file), 7n), 8n)
  each = Nat.mul(8n, nanobend.REACH_BYTE())
  work = Nat.mul(2n, nanobend.REACH_WORK())
  work = Nat.add(work, Nat.mul(numbers, each))
  +work = word.Nat.u64(work)
  +asks = Args.work(a)
  +work = Bool.pick(word.U64, word.U64.is_lt(work, asks), asks, work)
  +body = Wallet.body(Actn.defn(numbers, file))
  bare = Args.ask(a, word.U64.zero(), work)
  do IO<U32>:
    size : word.U64 <- Wallet.must(word.U64, Wallet.size(bare, body))
    Main.deploy.end(a, work, body, Some{word.Nat.u64(Nat.add(256n, Nat.div(1n+numbers, 2n)))})

# kindelia deploy FILE.nb
def Main.deploy(+a: Args) -> IO(U32):
  do IO<U32>:
    file : bytes.Bytes <- Wallet.file(Args.at(a, 0n))
    Main.deploy.go(a, file)

# kindelia run FILE.nb
def Main.run(+a: Args) -> IO(U32):
  do IO<U32>:
    file : bytes.Bytes <- Wallet.file(Args.at(a, 0n))
    Wallet.send(a, nanobend.String.cut(exec.Bytes.text(file)))

def Main.usage() -> IO(U32):
  usage = bytes.Bytes.print(bytes.BNil{}, USAGE())
  do IO<U32>:
    said : Bool <- bytes.Bytes.save("/dev/stderr", "a", usage)
    return 1

def Main.code.go(verbs: List<&2, String>, +verb: String) -> Nat:
  match verbs:
    case Nil{}:
      0n
    case v <> verbs:
      word.Bool.if(
        Nat,
        String.eq(v, verb),
        u => 0n,
        u => 1n+Main.code.go(verbs, verb)
      )

# The verbs, in USAGE's order.
def Main.verbs() -> List<&2, String>:
  ["node", "key", "send", "deploy", "make", "call", "run"]

def Main.code(verb: String) -> Nat:
  Main.code.go(Main.verbs(), verb)

def Main.fits(code: Nat, size: Nat) -> Bool:
  match code:
    case 0n:
      True{}
    case 1n:
      True{}
    case 2n:
      Nat.is_eq(size, 2n)
    case 3n:
      Nat.is_eq(size, 1n)
    case 4n:
      Nat.is_ge(size, 3n)
    case 5n:
      Nat.is_ge(size, 2n)
    case 6n:
      Nat.is_eq(size, 1n)
    case _:
      False{}

def Main.verb(a: Args, code: Nat, fits: Bool) -> IO(U32):
  match code fits:
    case 0n True{}:
      Main.node(a)
    case 1n True{}:
      Main.key(a)
    case 2n True{}:
      Main.call(a, True{})
    case 3n True{}:
      Main.deploy(a)
    case 4n True{}:
      Main.make(a)
    case 5n True{}:
      Main.call(a, False{})
    case 6n True{}:
      Main.run(a)
    case _ _:
      Main.usage()

def Main.args(verb: String, a: Result<&2, &2, String, Args>) -> IO(Unit):
  match a:
    case Fail{why}:
      bytes.die(Unit, why)
    case Done{+a}:
      +code = Main.code(verb)
      size = List.length(&2, String, Args.word(a))
      do IO<Unit>:
        code : U32 <- Main.verb(a, code, Main.fits(code, size))
        IO.exit(code)

def Main.go(argv: List<&2, String>) -> IO(Unit):
  match argv:
    case prog <> verb <> rest:
      Main.args(verb, Args.read(rest))
    case _:
      Main.args("", Args.read(Nil{}))

def main() -> IO(Unit):
  do IO<Unit>:
    args : List<List<&2, U32>> <- IO.args_bytes()
    Main.go(Main.argv(args))
