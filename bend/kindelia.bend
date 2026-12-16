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
import ./state_io.bend as state_io
import ./profile.bend as profile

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

def Need.show(n: Maybe<&2, exec.Need>) -> String:
  match n:
    case Some{exec.NMap{at}}:
      String.append(word.U64.show(word.U64.from_nat(at)), " (map)")
    case Some{exec.NVal{at, t, b}}:
      String.append(word.U64.show(word.U64.from_nat(at)), " (value)")
    case Some{exec.NFile{n}}:
      String.append(word.U64.show(n), " (the Book's entry: its file)")
    case None{}:
      "none"

# A map's cell: its first cell says how many to read (a contract's state
# stays its word: state.Cold).
def Disk.read.map(+dir: String, +at: Nat) -> IO(exec.Read):
  state_io.Disk.read.map(dir, at)

def Disk.read.val(+dir: String, +at: Nat, +t: U32, +book: nanobend.Book) -> IO(exec.Read):
  state_io.Disk.read.val(dir, at, t, book)

def Disk.read.need.go(+dir: String, +book: nanobend.Book, need: Maybe<&2, exec.Need>) ->
  IO(Nat & exec.Read):
  match need:
    case Some{exec.NMap{+at}}:
      do IO<Nat & exec.Read>:
        r : exec.Read <- Disk.read.map(dir, at)
        return (at, r)
    case Some{exec.NVal{+at, t, b}}:
      do IO<Nat & exec.Read>:
        r : exec.Read <- Disk.read.val(dir, at, t, Maybe.default(&2, nanobend.Book, b, book))
        return (at, r)
    case Some{exec.NFile{+n}}:
      do IO<Nat & exec.Read>:
        f : vm.Read <- disk.Disk.read.file(dir, n)
        return (disk.Disk.nat(n), exec.ReadFile{f})
    case None{}:
      bytes.die(Nat & exec.Read, "the state's files: a step waits for nothing")

def Disk.read.need(+dir: String, +book: nanobend.Book, need: Maybe<&2, exec.Need>) ->
  IO(Nat & exec.Read):
  Disk.read.need.go(dir, book, need)

# The node with the cell read in its state and its states held.
def Disk.file.allowed(n: word.U64, kept: Maybe<&2, chain.Kept>) -> Bool:
  match kept:
    case Some{chain.Kept{root, count, text, end, outs}}:
      word.U64.is_lt(n, word.U64.add(vm.BASE(), count))
    case None{}:
      False{}

def Disk.file(+n: node.Node, f: vm.Read) -> node.Node:
  match f:
    case vm.Read{+num, from, text}:
      +c = node.Node.get.chain(n)
      +parent = chain.Chain.at(c)
      kept = chain.Held.kept(chain.Chain.held(c), parent)
      ok = profile.POST_STATE_V1() && Disk.file.allowed(num, kept)
      word.Bool.if(node.Node, ok, u => node.Node.act(n, node.DraftFile{parent, vm.Read{num, from, text}}), u => n)

def Disk.put(+n: node.Node, r: Nat & exec.Read) -> node.Node:
  match r:
    case (at, exec.ReadFile{f}):
      Disk.file(n, f)
    case (at, read):
      cells = word.Tab.set(exec.Read, word.Tip{}, U32.from_nat(at), read)
      c = chain.Chain.fill(node.Node.get.chain(n), cells)
      node.Node.set.chain(n, c)

def Disk.step.seen(
  -A: Type, +dir: String, +n: node.Node, w: Maybe<&2, exec.Need>, m: A,
  again: node.Node -> IO(A)
) -> IO(A):
  match w:
    case None{}:
      IO.pure(A, m)
    case Some{need}:
      book = vm.Vm.book(chain.Chain.book(node.Node.get.chain(n)))
      +need = {Some{need} : Maybe<&2, exec.Need>}
      do IO<A>:
        IO.print_err(String.append("disk: a step waits for cell ", Need.show(need)))
        r : Nat & exec.Read <- Disk.read.need(dir, book, need)
        again(Disk.put(n, r))

def Disk.wait(n: node.Node) -> Maybe<&2, exec.Need>:
  node.Node.get.wait(n)

def Disk.wait.fst(r: node.Node & Bool) -> Maybe<&2, exec.Need>:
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
    case disk.Texts{+at, data} <> outs:
      do IO<Unit>:
        disk.Disk.bytes.write(dir, "book", at, data)
        Disk.write.outs(dir, outs)
    case disk.Entries{+at, data} <> outs:
      do IO<Unit>:
        disk.Disk.bytes.write(dir, "index", at, data)
        Disk.write.outs(dir, outs)

# Heads
# -----
#
# At each cut the state is wholly in its files: a head says so, in DIR/head.0
# and DIR/head.1 by turns (a write cut short spoils one, never both): the
# block, its height, the root's cell (0: the empty map; else its cell + 1), the
# files' next cell (fill), the block's work spent and since, the Book's ends on
# disk (its entries kept, its texts' bytes), then SHA3 of all those bytes. A
# start trusts a head only if its sum holds and the files hold every cell under
# its fill and the Book to its ends; then it runs only the blocks after it,
# and loads no file (a Tx reaches what it needs).

type Head is Data:
  Head{
    height: word.U64,
    hash: hash.Hash,
    root: Nat,
    fill: Nat,
    spent: word.U64,
    since: U32,
    kept: word.U64,
    text: Nat
  }

def Head.bytes(h: Head) -> bytes.Bytes:
  match h:
    case Head{height, hash, root, fill, spent, since, kept, text}:
      rest = bytes.Bytes.put_u64(disk.Disk.word(text), bytes.BNil{})
      rest = bytes.Bytes.put_u64(kept, rest)
      rest = bytes.Bytes.put_u64(word.U64.from_u32(since), rest)
      rest = bytes.Bytes.put_u64(spent, rest)
      rest = bytes.Bytes.put_u64(disk.Disk.word(fill), rest)
      rest = bytes.Bytes.put_u64(disk.Disk.word(root), rest)
      rest = hash.Bytes.put_hash(hash, rest)
      +body = bytes.Bytes.put_u64(height, rest)
      bytes.Bytes.push(body, hash.Bytes.put_hash(hash.Hash.of(body), bytes.BNil{}))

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
  Head{
    chain.Link.high(l), chain.Link.hash(l), cell, vm.Vm.fill(book), chain.Link.spent(l),
    chain.Link.since(l), vm.Vm.kept(book), vm.Vm.text(book)
  }

def Head.write(+dir: String, +c: chain.Chain) -> IO(Unit):
  +h = chain.Link.height(chain.Chain.link(c, chain.Chain.at(c)))
  slot = U32.show(((h / Disk.CUT() : U32) % 2 : U32))
  path = String.append(dir, String.append("/head.", slot))
  do IO<Unit>:
    ok : Bool <- bytes.Bytes.save(path, "w", Head.bytes(Head.of(c)))
    Head.ok(ok)

# The line's file (design F, bend_tree.md): the record of the block at each
# height of the walked line, 112 bytes: its hash, the hash of its Txs, where it
# lies in the blocks file, its size, its time, its height and its line's work
# (low, then high); 2^24 records a file (DIR/line.K), so that an offset fits
# a U32. A block laid writes its record; a reorg's blocks write over theirs.
# The driver alone reads it: what the tree no longer holds (the blocks deeper
# than KEEP under its top) is read by height into the tree's `deep` (Held):
# the locator's foot at each cut, and what a question names before it is heard.
def Line.PER() -> U32:
  16777216

def Line.SIZE() -> U32:
  112

# The records an answer may need past the first named: more than a message of
# heads (256) or of the least blocks (32,544 / 120) holds.
def Line.SERVE() -> U32:
  512

def Line.path(dir: String, +h: U32) -> String:
  String.append(dir, String.append("/line.", U32.show((h / Line.PER() : U32))))

def Line.work(w: word.U128, b: bytes.Bytes) -> bytes.Bytes:
  match w:
    case word.U128{lo, hi}:
      bytes.Bytes.push_u64(bytes.Bytes.push_u64(b, lo), hi)

def Line.bytes(+l: chain.Link) -> bytes.Bytes:
  b = hash.Bytes.push_hash(bytes.BNil{}, chain.Link.hash(l))
  b = hash.Bytes.push_hash(b, chain.Link.pack(l))
  b = bytes.Bytes.push_u64(b, chain.Link.lies(l))
  b = bytes.Bytes.push_u64(b, word.U64.from_u32(chain.Link.size(l)))
  b = bytes.Bytes.push_u64(b, chain.Link.time(l))
  b = bytes.Bytes.push_u64(b, chain.Link.high(l))
  Line.work(chain.Link.work(l), b)

def Line.write.at(+h: U32, data: List<&2, U32>, file: File) -> IO(Unit):
  do IO<Unit>:
    r : File & Result<&1, &1, U32 & String, Unit> <-
      File.write_at(file, ((h % Line.PER() : U32) * Line.SIZE() : U32), data)
    disk.Disk.write.end(r)

def Line.write.made(+h: U32, data: List<&2, U32>, f: Result<&1, &1, U32 & String, File>) ->
  IO(Unit):
  match f:
    case Done{file}:
      Line.write.at(h, data, file)
    case Fail{why}:
      bytes.die(Unit, "the line's file: cannot make")

def Line.write.open(
  +path: String, +h: U32, data: List<&2, U32>, f: Result<&1, &1, U32 & String, File>
) -> IO(Unit):
  match f:
    case Done{file}:
      Line.write.at(h, data, file)
    case Fail{why}:
      do IO<Unit>:
        g : Result<&1, &1, U32 & String, File> <- File.open(path, "w")
        Line.write.made(h, data, g)

# The record of the block at `place`, laid at the height h, written.
def Line.write(+dir: String, +h: U32, +c: chain.Chain, +place: U32) -> IO(Unit):
  +path = Line.path(dir, h)
  data = bytes.Bytes.list(Line.bytes(chain.Chain.link(c, place)))
  do IO<Unit>:
    f : Result<&1, &1, U32 & String, File> <- File.open(path, "r+")
    Line.write.open(path, h, data, f)

# The `many` records from the height h, read: none if the file does not hold
# them all.
def Line.read(+dir: String, +h: U32, many: U32) -> IO(bytes.Bytes):
  at = ((h % Line.PER() : U32) * Line.SIZE() : U32)
  bytes.Bytes.read(Line.path(dir, h), at, (many * Line.SIZE() : U32))

def Line.word(b: bytes.Bytes, at: Nat) -> word.U64:
  word.U64.from_bytes(bytes.Bytes.vec(8n, bytes.Bytes.drop(at, b)))

# A record as a block of the tree: its fields by their places (Line.bytes),
# no parent in memory.
def Line.link(+b: bytes.Bytes) -> chain.Link:
  chain.Link{
    Line.word(b, 64n),
    word.U64.lo(Line.word(b, 72n)),
    Line.word(b, 80n),
    chain.Head.at(b, 32n),
    chain.Head.at(b, 0n),
    Line.word(b, 88n),
    word.U64.zero(),
    0,
    word.U128{Line.word(b, 96n), Line.word(b, 104n)},
    chain.NOWHERE(),
    False{}
  }

# The record b put in `deep` at the height h, if it is the record of that height.
def Line.put(deep: word.Tab<chain.Link>, +h: U32, +b: bytes.Bytes) -> word.Tab<chain.Link>:
  +there = Nat.is_le(U32.to_nat(Line.SIZE()), bytes.Bytes.size(b))
  +l = Line.link(b)
  at = there && word.U64.is_eq(chain.Link.high(l), word.U64.from_u32(h))
  +deep = deep
  word.Bool.if(word.Tab<chain.Link>, at, u => word.Tab.set(chain.Link, deep, h, l), u => deep)

# The k records of b, from the height h, put in `deep`.
def Line.puts(k: Nat, deep: word.Tab<chain.Link>, +h: U32, +b: bytes.Bytes) -> word.Tab<chain.Link>:
  match k:
    case 0n:
      deep
    case 1n+k:
      +size = U32.to_nat(Line.SIZE())
      deep = Line.put(deep, h, bytes.Bytes.take(size, b))
      Line.puts(k, deep, (h + 1 : U32), bytes.Bytes.drop(size, b))

def Line.get(+dir: String, +h: U32, deep: word.Tab<chain.Link>) -> IO(word.Tab<chain.Link>):
  do IO<word.Tab<chain.Link>>:
    b : bytes.Bytes <- Line.read(dir, h, 1)
    return Line.put(deep, h, b)

# The locator's foot (chain.Chain.foot), read: the tree's `deep` after a cut.
def Line.foot(hs: List<&2, U32>, +dir: String, deep: word.Tab<chain.Link>) -> IO(word.Tab<chain.Link>):
  match hs:
    case Nil{}:
      IO.pure(word.Tab<chain.Link>, deep)
    case +h <> hs:
      do IO<word.Tab<chain.Link>>:
        deep : word.Tab<chain.Link> <- Line.get(dir, h, deep)
        Line.foot(hs, dir, deep)

# The height of the lowest block that memory holds: under it, the line's file.
def Line.floor(+c: chain.Chain) -> U32:
  chain.Link.height(chain.Chain.link(c, chain.Held.low(chain.Chain.held(c))))

# The record at the height h, read if it is under the floor.
def Line.under(+dir: String, under: Bool, +h: U32, +deep: word.Tab<chain.Link>) ->
  IO(word.Tab<chain.Link>):
  word.Bool.if(
    IO(word.Tab<chain.Link>),
    under,
    u => Line.get(dir, h, deep),
    u => IO.pure(word.Tab<chain.Link>, deep)
  )

# The blocks that a question r names under the floor (ASK_MOST at most),
# read.
def Line.named(
  k: Nat, +dir: String, +floor: U32, +r: bytes.Bytes, +deep: word.Tab<chain.Link>
) -> IO(word.Tab<chain.Link>):
  match k:
    case 0n:
      IO.pure(word.Tab<chain.Link>, deep)
    case 1n+k:
      +h = word.U64.from_bytes(bytes.Bytes.vec(8n, r))
      under = word.U64.is_lt(h, word.U64.from_u32(floor))
      word.Bool.if(
        IO(word.Tab<chain.Link>),
        bytes.Bytes.has(40n, r),
        u => do IO<word.Tab<chain.Link>>:
          deep : word.Tab<chain.Link> <- Line.under(dir, under, word.U64.lo(h), deep)
          Line.named(k, dir, floor, bytes.Bytes.drop(40n, r), deep),
        u => IO.pure(word.Tab<chain.Link>, deep)
      )

# The line's records an answer from the height `from` may serve, under the
# floor and in from's file (Line.SERVE at most), read.
def Line.served(+dir: String, +floor: U32, +from: word.U64, +deep: word.Tab<chain.Link>) ->
  IO(word.Tab<chain.Link>):
  +h = word.U64.lo(from)
  +under = word.U64.is_lt(from, word.U64.from_u32(floor))
  +left = (Line.PER() - (h % Line.PER() : U32) : U32)
  +most = Bool.pick(U32, U32.is_lt(left, Line.SERVE()), left, Line.SERVE())
  +below = (floor - h : U32)
  +many = Bool.pick(U32, U32.is_lt(below, most), below, most)
  word.Bool.if(
    IO(word.Tab<chain.Link>),
    under,
    u => do IO<word.Tab<chain.Link>>:
      b : bytes.Bytes <- Line.read(dir, h, many)
      return Line.puts(U32.to_nat(many), deep, h, b),
    u => IO.pure(word.Tab<chain.Link>, deep)
  )

# The records the answer serves, on the chain with what the question named.
def Line.from(+dir: String, +floor: U32, +top: word.U64, +r: bytes.Bytes, +c: chain.Chain) ->
  IO(word.Tab<chain.Link>):
  turns = Nat.add(1n, U32.to_nat(node.ASK_MOST()))
  from = Pair.fst(word.U64, U32, node.Node.serve.from(turns, c, r, top, 0))
  Line.served(dir, floor, from, chain.Chain.deep(c))

# What a question ('g') will read of the line's file: the blocks it names,
# then those its answer serves.
def Line.asked(+dir: String, +n: node.Node, +q: bytes.Bytes, deep: word.Tab<chain.Link>) ->
  IO(word.Tab<chain.Link>):
  +c = node.Node.get.chain(n)
  +floor = Line.floor(c)
  +r = bytes.Bytes.drop(1n, q)
  +top = node.Node.height(n)
  do IO<word.Tab<chain.Link>>:
    deep : word.Tab<chain.Link> <- Line.named(U32.to_nat(node.ASK_MOST()), dir, floor, r, deep)
    Line.from(dir, floor, top, r, chain.Chain.dig(c, deep))

def Line.came.one(+kind: Char, +dir: String, +n: node.Node, +data: bytes.Bytes, +deep: word.Tab<chain.Link>) ->
  IO(word.Tab<chain.Link>):
  word.Bool.if(
    IO(word.Tab<chain.Link>),
    Char.is_eq(kind, 'g'),
    u => Line.asked(dir, n, data, deep),
    u => IO.pure(word.Tab<chain.Link>, deep)
  )

# What the messages that came will read of the line's file, on the foot that
# the last cut read (so each batch of messages lets the last one's records go).
def Line.came(msgs: List<&2, net.Came>, +dir: String, +n: node.Node, deep: word.Tab<chain.Link>) ->
  IO(word.Tab<chain.Link>):
  match msgs:
    case Nil{}:
      IO.pure(word.Tab<chain.Link>, deep)
    case net.Came{kind, data} <> msgs:
      do IO<word.Tab<chain.Link>>:
        deep : word.Tab<chain.Link> <- Line.came.one(kind, dir, n, data, deep)
        Line.came(msgs, dir, n, deep)

# The foot's height whose block is `prev` (the peer matched the locator
# there), or NOWHERE.
def Line.fork.at(hs: List<&2, U32>, +c: chain.Chain, +prev: hash.Hash) -> U32:
  match hs:
    case Nil{}:
      chain.NOWHERE()
    case +h <> hs:
      same = hash.Hash.same(chain.Link.hash(chain.Chain.on(c, h)), prev)
      Bool.pick(U32, same, h, Line.fork.at(hs, c, prev))

# The records of b from the height h raised (chain.Chain.raise), k of them; the
# tree as it was if one is not the record of its height.
def Line.raise(k: Nat, c: chain.Chain, +h: U32, +b: bytes.Bytes) -> Maybe<&2, chain.Chain>:
  match k:
    case 0n:
      Some{c}
    case 1n+k:
      +size = U32.to_nat(Line.SIZE())
      +l = Line.link(bytes.Bytes.take(size, b))
      there = Nat.is_le(size, bytes.Bytes.size(b))
      at = there && word.U64.is_eq(chain.Link.high(l), word.U64.from_u32(h))
      word.Bool.if(
        Maybe<&2, chain.Chain>,
        at,
        u => Line.raise(k, chain.Chain.raise(c, h, l), (h + 1 : U32), bytes.Bytes.drop(size, b)),
        u => None{}
      )

# The line's records from the height h to `top`, raised, Line.SERVE a read.
def Line.rise.go(k: Nat, +dir: String, +h: U32, +top: U32, r: Maybe<&2, chain.Chain>) ->
  IO(Maybe<&2, chain.Chain>):
  match k r:
    case _ None{}:
      IO.pure(Maybe<&2, chain.Chain>, None{})
    case 0n _:
      IO.pure(Maybe<&2, chain.Chain>, None{})
    case 1n+k Some{+c}:
      +left = (top - h + 1 : U32)
      +room = (Line.PER() - (h % Line.PER() : U32) : U32)
      +most = Bool.pick(U32, U32.is_lt(room, Line.SERVE()), room, Line.SERVE())
      +many = Bool.pick(U32, U32.is_lt(left, most), left, most)
      word.Bool.if(
        IO(Maybe<&2, chain.Chain>),
        U32.is_gt(h, top),
        u => IO.pure(Maybe<&2, chain.Chain>, Some{c}),
        u => do IO<Maybe<&2, chain.Chain>>:
          b : bytes.Bytes <- Line.read(dir, h, many)
          Line.rise.go(k, dir, (h + many : U32), top, Line.raise(U32.to_nat(many), c, h, b))
      )

def Line.rise.end(+c: chain.Chain, +low: U32, r: Maybe<&2, chain.Chain>) -> chain.Chain:
  match r:
    case None{}:
      c
    case Some{raised}:
      chain.Chain.raised(raised, low)

# The walked line raised from the nearest block under the height fh that holds
# its state up to fh.
def Line.rise.from(+dir: String, +c: chain.Chain, +fh: U32) -> IO(chain.Chain):
  +h0 = chain.Chain.kept.under(U32.to_nat(chain.SPAN()), c, fh)
  turns = Nat.add(3n, Nat.div(U32.to_nat((fh - h0 : U32)), U32.to_nat(Line.SERVE())))
  word.Bool.if(
    IO(chain.Chain),
    U32.is_ne(h0, chain.NOWHERE()),
    u => do IO<chain.Chain>:
      r : Maybe<&2, chain.Chain> <- Line.rise.go(turns, dir, h0, fh, Some{c})
      return Line.rise.end(c, chain.Chain.line(c, h0), r),
    u => IO.pure(chain.Chain, c)
  )

# An answer whose first block's parent `prev` the tree lacks and the foot has.
def Line.rise(+dir: String, +c: chain.Chain, +prev: hash.Hash) -> IO(chain.Chain):
  +fh = Line.fork.at(chain.Chain.foot(c), c, prev)
  lone = U32.is_eq(chain.Chain.find(c, prev), chain.NOWHERE())
  word.Bool.if(
    IO(chain.Chain),
    lone && U32.is_ne(fh, chain.NOWHERE()),
    u => Line.rise.from(dir, c, fh),
    u => IO.pure(chain.Chain, c)
  )

# The parent named by a message's first block: of an answer of heads ('d'),
# its first head's; of blocks ('a'), its first block's (after its size).
def Line.fork.of(+kind: Char, +data: bytes.Bytes) -> hash.Hash:
  at = Bool.pick(Nat, Char.is_eq(kind, 'a'), 8n, 0n)
  chain.Head.at(data, at)

def Line.fork.one(+kind: Char, +dir: String, +data: bytes.Bytes, +c: chain.Chain) -> IO(chain.Chain):
  word.Bool.if(
    IO(chain.Chain),
    Char.is_eq(kind, 'd') || Char.is_eq(kind, 'a'),
    u => Line.rise(dir, c, Line.fork.of(kind, data)),
    u => IO.pure(chain.Chain, c)
  )

# The messages that came, each answer that forks under the floor raised for.
def Line.forks(msgs: List<&2, net.Came>, +dir: String, c: chain.Chain) -> IO(chain.Chain):
  match msgs:
    case Nil{}:
      IO.pure(chain.Chain, c)
    case net.Came{kind, data} <> msgs:
      do IO<chain.Chain>:
        c : chain.Chain <- Line.fork.one(kind, dir, data, c)
        Line.forks(msgs, dir, c)

def Disk.cut.foot(+dir: String, +c: chain.Chain) -> IO(chain.Chain):
  do IO<chain.Chain>:
    deep : word.Tab<chain.Link> <- Line.foot(chain.Chain.foot(c), dir, word.Tip{})
    return chain.Chain.dig(c, deep)

# A cut: the cells are written, then the head, then memory is let go of,
# and the locator's foot is read from the line's file.
def Disk.cut(cut: Bool, +dir: String, +c: chain.Chain) -> IO(chain.Chain):
  match cut:
    case False{}:
      IO.pure(chain.Chain, c)
    case True{}:
      do IO<chain.Chain>:
        Head.write(dir, c)
        Disk.cut.foot(dir, chain.Chain.cut(c))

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

def Need.at(n: Maybe<&2, exec.Need>) -> Nat:
  match n:
    case Some{exec.NMap{at}}:
      at
    case Some{exec.NVal{at, t, b}}:
      at
    case Some{exec.NFile{n}}:
      disk.Disk.nat(n)
    case None{}:
      0n

def Disk.read.known.go(
  found: Maybe<&2, exec.Read>, +at: Nat, +dir: String, +book: nanobend.Book,
  need: Maybe<&2, exec.Need>
) -> IO(Nat & exec.Read):
  match found:
    case Some{r}:
      IO.pure(Nat & exec.Read, (at, r))
    case None{}:
      Disk.read.need(dir, book, need)

# A cell a dry run already read is not read again.
def Disk.read.known(
  +dir: String, +book: nanobend.Book, +need: Maybe<&2, exec.Need>, +cells: word.Tab<exec.Read>
) -> IO(Nat & exec.Read):
  +at = Need.at(need)
  Disk.read.known.go(word.Tab.find(exec.Read, cells, U32.from_nat(at)), at, dir, book, need)

# Prefetch: before a message is heard, what it will read is read (a Tx's
# account, a wallet's entry), and the cells are put in the state once
# (Chain.fill).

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
        r : Nat & exec.Read <- Disk.read.known(dir, book, Some{exec.NMap{at}}, cells)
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

# What one message will read: a Tx's account, a wallet's entry (a block is not
# run here: the walk from the file runs it).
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

def Run.need(r: chain.Run) -> Maybe<&2, exec.Need>:
  match r:
    case chain.InTx{at, k, net, high, mine, t, txns, d, cells}:
      w = {exec.Wants{at, k} : exec.Stop}
      exec.Stop.need(w)
    case chain.InPaid{at, mine, d}:
      Some{exec.NMap{at}}
    case chain.Ran{d}:
      None{}

# A block's run driven (chain.Run): each cell it waits for read from the
# state's files, which hold the state of the block's parent whole (that they
# do is under no law, LAWS.bend), and given to Run.go; nothing else.
def Node.run.drive(fuel: Nat, +dir: String, +book: nanobend.Book, +r: chain.Run) ->
  IO(Maybe<&2, chain.After>):
  match fuel r:
    case _ chain.Ran{d}:
      IO.pure(Maybe<&2, chain.After>, d)
    case 0n _:
      bytes.die(Maybe<&2, chain.After>, "the state's files: a block's run waits for more cells than its work can read")
    case 1n+f _:
      do IO<Maybe<&2, chain.After>>:
        got : Nat & exec.Read <- Disk.read.need(dir, book, Run.need(r))
        Node.run.drive(f, dir, book, chain.Run.go(r, Pair.snd(Nat, exec.Read, got)))

def Node.run.laid(+path: String, +h: word.U64, +place: U32, r: chain.Chain & Bool) -> IO(chain.Chain & Bool):
  match r:
    case (+c, True{}):
      do IO<chain.Chain & Bool>:
        Line.write(disk.Disk.dir(path), word.U64.lo(h), c, place)
        c : chain.Chain <- Disk.save.chain(disk.Disk.dir(path), c)
        return (c, True{})
    case (c, False{}):
      do IO<chain.Chain & Bool>:
        IO.print_err(String.append(String.append("block ", word.U64.show(h)), ": a Tx is not valid; the block is refused"))
        return (c, False{})

# A block of the walk runs once, on the state it is applied on, then is laid.
def Node.run.block(+path: String, +net: tx.Net, +place: U32, +b: block.Block, +c: chain.Chain) ->
  IO(chain.Chain & Bool):
  +book = vm.Vm.book(chain.Chain.book(c))
  +h = chain.Link.high(chain.Chain.link(c, place))
  do IO<chain.Chain & Bool>:
    d : Maybe<&2, chain.After> <- Node.run.drive(chain.Run.WAITS(), disk.Disk.dir(path), book, chain.Run.start(net, c, place, b))
    r : chain.Chain & Bool <- state_io.Disk.lay(disk.Disk.dir(path), c, place, b, h, d)
    Node.run.laid(path, h, place, r)

# A block that ran 100 ms or more says so on stderr ("walk: block H, N ms"):
# a turn's silence is one block's run.
def Node.run.timed(+h: U32, +t0: Nat, +t1: Nat) -> IO(Unit):
  +ms = Nat.sub(t1, t0)
  line = String.concat(["walk: block ", U32.show(h), ", ", word.U64.show(word.U64.from_nat(ms)), " ms"])
  word.Bool.if(IO(Unit), Nat.is_le(100n, ms), u => IO.print_err(line), u => IO.pure(Unit, Unit{}))

def Node.run.step.end(r: chain.Chain & Bool) -> chain.Chain:
  match r:
    case (c, ok):
      c

# One block of the walk to the best a turn (the C lays a block a turn so): the
# first of the plan read from the file at `path`, run and laid; the next turn
# plans again (after a block that is not valid, too). A start's blocks past its
# head and a sync's are walked so (Node.run.settle).
def Node.run.step(+path: String, +net: tx.Net, p: chain.Chain & List<&2, U32>) -> IO(chain.Chain):
  match p:
    case (c, Nil{}):
      IO.pure(chain.Chain, c)
    case (+c, +place <> rest):
      +h = chain.Link.height(chain.Chain.link(c, place))
      do IO<chain.Chain>:
        b : block.Block <- chain.Chain.read(path, c, place)
        t0 : Nat <- IO.now()
        r : chain.Chain & Bool <- Node.run.block(path, net, place, b, c)
        t1 : Nat <- IO.now()
        Node.run.timed(h, t0, t1)
        return Node.run.step.end(r)

# A start on a head
# -----------------

def Head.body() -> bytes.Read(Maybe<&2, Head>):
  do bytes.Read<Maybe<&2, Head>>:
    height : word.U64 <- bytes.Reader.u64
    hash : hash.Hash <- hash.Reader.hash()
    root : word.U64 <- bytes.Reader.u64
    fill : word.U64 <- bytes.Reader.u64
    spent : word.U64 <- bytes.Reader.u64
    since : word.U64 <- bytes.Reader.u64
    kept : word.U64 <- bytes.Reader.u64
    text : word.U64 <- bytes.Reader.u64
    bad : Bool <- bytes.Reader.bad
    h : Head = Head{height, hash, disk.Disk.nat(root), disk.Disk.nat(fill), spent, word.U64.lo(since), kept, disk.Disk.nat(text)}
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

# Whether the Book's file `name` holds n bytes (its last file is long enough).
def Head.has(+dir: String, +name: String, +n: Nat) -> IO(Bool):
  +last = Nat.sub(n, 1n)
  word.Bool.if(
    IO(Bool),
    Nat.is_eq(n, 0n),
    u => IO.pure(Bool, True{}),
    u => do IO<Bool>:
      f : Result<&1, &1, U32 & String, File> <- File.open(disk.Disk.bytes.path(dir, name, last), "r")
      Head.size(f, Nat.add(1n, Nat.mod(last, disk.Disk.BYTES())))
  )

# A head read, trusted only if the state's files hold its cut.
def Head.trust(h: Maybe<&2, Head>, +dir: String) -> IO(Maybe<&2, Head>):
  match h:
    case None{}:
      IO.pure(Maybe<&2, Head>, None{})
    case Some{Head{height, hash, root, +fill, spent, since, +kept, +text}}:
      files = Nat.add(1n, Nat.div(fill, disk.Disk.CELLS()))
      do IO<Maybe<&2, Head>>:
        ok : Bool <- Head.holds(files, dir, 0n, fill)
        a : Bool <- Head.has(dir, "book", text)
        b : Bool <- Head.has(dir, "index", Nat.mul(8n, disk.Disk.nat(kept)))
        return Bool.pick(Maybe<&2, Head>, ok && a && b, Some{Head{height, hash, root, fill, spent, since, kept, text}}, None{})

def Head.higher(a: Maybe<&2, Head>, b: Maybe<&2, Head>) -> Maybe<&2, Head>:
  match a b:
    case Some{Head{ha, xa, ra, fa, sa, ia, ka, ta}} Some{Head{hb, xb, rb, fb, sb, ib, kb, tb}}:
      +ha = ha
      +hb = hb
      word.Bool.if(
        Maybe<&2, Head>,
        word.U64.is_lt(ha, hb),
        u => Some{Head{hb, xb, rb, fb, sb, ib, kb, tb}},
        u => Some{Head{ha, xa, ra, fa, sa, ia, ka, ta}}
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

# The chain set on a trusted head whose block the blocks file holds (its state
# far at the root's cell, its Book on disk to the head's ends): the walk then
# runs only the blocks after it (Chain.plan starts at the last block that keeps
# a state). Else the chain as it was: the walk runs them all.
def Head.set(+c: chain.Chain, +place: U32, h: Head) -> chain.Chain:
  match h:
    case Head{height, x, +root, fill, spent, since, kept, text}:
      tree = Bool.pick(state.Tree, Nat.is_eq(root, 0n), state.Void{}, state.Far{Nat.sub(root, 1n)})
      chain.Chain.start(c, place, tree, vm.Vm.start(kept, text, fill), spent, since)

def Head.install(head: Maybe<&2, Head>, +c: chain.Chain) -> chain.Chain:
  match head:
    case None{}:
      c
    case Some{Head{height, +x, root, fill, spent, since, kept, text}}:
      +place = chain.Chain.find(c, x)
      h = {Head{height, x, root, fill, spent, since, kept, text} : Head}
      word.Bool.if(
        chain.Chain,
        U32.is_eq(place, chain.NOWHERE()),
        u => c,
        u => Head.set(c, place, h)
      )

def Line.made.one(+dir: String, +h: U32, +c: chain.Chain, there: Bool) -> IO(Unit):
  word.Bool.if(IO(Unit), there, u => Line.write(dir, h, c, chain.Chain.line(c, h)), u => IO.pure(Unit, Unit{}))

# The line's file written from the tree at each height from h up to `top` whose
# block the tree holds (k turns): a start writes it before the loop's walk,
# whose cuts let the lower blocks go (the walk writes the blocks it lays). A
# start that read the whole blocks file so makes the line's file anew.
def Line.made(k: Nat, +dir: String, +c: chain.Chain, +h: U32, +top: U32) -> IO(Unit):
  match k:
    case 0n:
      IO.pure(Unit, Unit{})
    case 1n+k:
      there = Bool.not(chain.Hash.zero(chain.Link.hash(chain.Chain.link(c, chain.Chain.line(c, h)))))
      word.Bool.if(
        IO(Unit),
        U32.is_gt(h, top),
        u => IO.pure(Unit, Unit{}),
        u => do IO<Unit>:
          Line.made.one(dir, h, c, there)
          Line.made(k, dir, c, (h + 1 : U32), top)
      )

# The tree on its head, the line's file written up to the head: the start
# stands there and opens the loop, which walks the blocks past the head one a
# turn, as a sync's (Node.run.settle).
def Node.run.chain.stand(+path: String, +full: Nat, +whole: Nat, +c: chain.Chain) ->
  IO(chain.Chain):
  +at = chain.Chain.at(c)
  +top = Bool.pick(U32, U32.is_eq(at, chain.NOWHERE()), 0, chain.Link.height(chain.Chain.link(c, at)))
  do IO<chain.Chain>:
    Line.made(Nat.add(2n, U32.to_nat(top)), disk.Disk.dir(path), c, 0, top)
    Node.run.chain.done(path, full, {(c, whole) : chain.Chain & Nat})

def Node.run.chain.laid(+path: String, +full: Nat, l: Laid()) ->
  IO(chain.Chain):
  match l:
    case (file, +c, whole):
      do IO<chain.Chain>:
        File.close(file)
        head : Maybe<&2, Head> <- Head.load(disk.Disk.dir(path))
        +candidate : chain.Chain = Head.install(head, c)
        c : chain.Chain <- state_io.Head.checked(path, disk.Disk.dir(path), c, candidate, profile.POST_STATE_V1(), U32.is_ne(chain.Chain.at(candidate), chain.NOWHERE()))
        Node.run.chain.stand(path, full, whole, c)

# The first `left` bytes of the file read past, a MiB a read (a start on the
# line's file takes only the blocks past the line's top); False if it is short.
def Node.run.chain.skip(turns: Nat, r: File & Maybe<&2, bytes.Bytes>, left: Nat) ->
  IO(File & Bool):
  match turns:
    case 0n:
      match r:
        case (file, None{}):
          IO.pure(File & Bool, (file, False{}))
        case (file, Some{b}):
          IO.pure(File & Bool, (file, Nat.is_eq(left, 0n)))
    case 1n+turns:
      match r:
        case (file, None{}):
          IO.pure(File & Bool, (file, False{}))
        case (file, Some{b}):
          match left:
            case 0n:
              IO.pure(File & Bool, (file, True{}))
            case 1n+less:
              +left = Nat.add(1n, less)
              +many = Bool.pick(Nat, Nat.is_lt(left, 1048576n), left, 1048576n)
              do IO<File & Bool>:
                r : File & Maybe<&2, bytes.Bytes> <- Node.run.chain.read(file, U32.from_nat(many))
                Node.run.chain.skip(turns, r, Nat.sub(left, many))

def Node.run.chain.past(
  +home: tx.Net, +path: String, +now: word.U64, +full: Nat, c: chain.Chain,
  +after: Nat, r: File & Bool
) -> IO(chain.Chain):
  match r:
    case (file, False{}):
      do IO<chain.Chain>:
        File.close(file)
        bytes.die(chain.Chain, String.append("cannot read ", path))
    case (file, True{}):
      turns = Nat.add(1n, Nat.div(Nat.sub(full, after), 8n))
      c = chain.Chain.ended(c, word.U64.from_nat(after))
      do IO<chain.Chain>:
        l : Laid() <- Node.run.chain.next(turns, home, now, c, after, file)
        Node.run.chain.laid(path, full, l)

# The file's blocks past its first `after` bytes taken by c.
def Node.run.chain.sized(
  +home: tx.Net,
  +path: String,
  now: word.U64,
  c: chain.Chain,
  +after: Nat,
  size: File & Result<&1, &1, U32 & String, U32>
) -> IO(chain.Chain):
  match size:
    case (file, Fail{why}):
      do IO<chain.Chain>:
        File.close(file)
        bytes.die(chain.Chain, String.append("cannot read ", path))
    case (file, Done{size}):
      +full = U32.to_nat(size)
      turns = Nat.add(2n, Nat.div(after, 1048576n))
      do IO<chain.Chain>:
        r : File & Bool <- Node.run.chain.skip(turns, {(file, Some{bytes.BNil{}}) : File & Maybe<&2, bytes.Bytes>}, after)
        Node.run.chain.past(home, path, now, full, c, after, r)

def Node.run.chain.open(
  +home: tx.Net,
  +path: String,
  now: word.U64,
  c: chain.Chain,
  +after: Nat,
  file: Result<&1, &1, U32 & String, File>
) -> IO(chain.Chain):
  match file:
    case Fail{why}:
      Node.run.chain.done(path, 0n, {(c, 0n) : chain.Chain & Nat})
    case Done{file}:
      do IO<chain.Chain>:
        size : File & Result<&1, &1, U32 & String, U32> <- File.size(file)
        Node.run.chain.sized(home, path, now, c, after, size)

# The C's chain_init: the file is read a record at a time from `after` and cut,
# with a word, at its first record that the chain does not take again.
def Node.run.chain.file(home: tx.Net, +path: String, now: word.U64, c: chain.Chain, +after: Nat) ->
  IO(chain.Chain):
  do IO<chain.Chain>:
    file : Result<&1, &1, U32 & String, File> <- File.open(path, "r")
    Node.run.chain.open(home, path, now, c, after, file)

# The line's records b, each pushed after the one before (k of them; r: the
# tree and the last place pushed): the tree a start stands on.
def Line.tree(k: Nat, r: chain.Chain & U32, +b: bytes.Bytes) -> chain.Chain:
  match k:
    case 0n:
      match r:
        case (c, prev):
          c
    case 1n+k:
      match r:
        case (c, prev):
          +size = U32.to_nat(Line.SIZE())
          l = chain.Link.under(Line.link(bytes.Bytes.take(size, b)), prev, word.U64.zero())
          Line.tree(k, chain.Chain.push(c, l), bytes.Bytes.drop(size, b))

def Line.count.end(r: File & Result<&1, &1, U32 & String, U32>) -> IO(U32):
  match r:
    case (file, Fail{why}):
      do IO<U32>:
        File.close(file)
        return 0
    case (file, Done{size}):
      do IO<U32>:
        File.close(file)
        return (size / Line.SIZE() : U32)

# The records the line's file holds (its first file's: 2^24 heights, two years
# of blocks).
def Line.count.of(f: Result<&1, &1, U32 & String, File>) -> IO(U32):
  match f:
    case Fail{why}:
      IO.pure(U32, 0)
    case Done{file}:
      do IO<U32>:
        r : File & Result<&1, &1, U32 & String, U32> <- File.size(file)
        Line.count.end(r)

def Line.count(+dir: String) -> IO(U32):
  do IO<U32>:
    f : Result<&1, &1, U32 & String, File> <- File.open(Line.path(dir, 0), "r")
    Line.count.of(f)

# A start that read the whole blocks file: the floor cut at once.
def Node.run.chain.whole(+dir: String, +c: chain.Chain) -> IO(chain.Chain):
  IO.pure(chain.Chain, chain.Chain.floor(c))

# The tree from the line's records lo .. top (b), if it holds the head's block.
def Node.run.chain.lined(
  +home: tx.Net, +path: String, +now: word.U64, +lo: U32, +top: U32, +x: hash.Hash, +b: bytes.Bytes
) -> IO(chain.Chain):
  +dir = disk.Disk.dir(path)
  +k = U32.to_nat((top - lo + 1 : U32))
  +c = Line.tree(k, {(chain.Chain.init(vm.Vm.init()), chain.NOWHERE()) : chain.Chain & U32}, b)
  +last = chain.Chain.link(c, (top - lo : U32))
  +after = word.U64.to_nat(word.U64.add(chain.Link.lies(last), word.U64.from_u32((chain.Link.size(last) + 8 : U32))))
  whole = Nat.is_eq(bytes.Bytes.size(b), Nat.mul(k, U32.to_nat(Line.SIZE())))
  held = whole && U32.is_ne(chain.Chain.find(c, x), chain.NOWHERE())
  word.Bool.if(
    IO(chain.Chain),
    held,
    u => Node.run.chain.file(home, path, now, c, after),
    u => do IO<chain.Chain>:
      c : chain.Chain <- Node.run.chain.file(home, path, now, chain.Chain.init(vm.Vm.init()), 0n)
      Node.run.chain.whole(dir, c)
  )

# The start (design F): on a trusted head whose block the line's file holds,
# the tree is the line's records from KEEP under its top (or the head, if
# lower) up, and the blocks the file holds past the line's top; else the whole
# blocks file is read (the C's chain_init) and the line's file made anew from
# it. Either reads the locator's foot.
def Node.run.chain.head(
  +home: tx.Net, +path: String, +now: word.U64, head: Maybe<&2, Head>, +n: U32
) -> IO(chain.Chain):
  match head:
    case Some{Head{+height, +x, root, fill, spent, since, kept, text}}:
      +dir = disk.Disk.dir(path)
      +h = word.U64.lo(height)
      +top = (n - 1 : U32)
      +under = Bool.pick(U32, U32.is_ge(top, chain.KEEP()), (top - chain.KEEP() : U32), 0)
      +lo = Bool.pick(U32, U32.is_lt(h, under), h, under)
      word.Bool.if(
        IO(chain.Chain),
        U32.is_gt(n, h) && word.U64.is_eq(height, word.U64.from_u32(h)),
        u => do IO<chain.Chain>:
          b : bytes.Bytes <- Line.read(dir, lo, (top - lo + 1 : U32))
          Node.run.chain.lined(home, path, now, lo, top, x, b),
        u => do IO<chain.Chain>:
          c : chain.Chain <- Node.run.chain.file(home, path, now, chain.Chain.init(vm.Vm.init()), 0n)
          Node.run.chain.whole(dir, c)
      )
    case None{}:
      do IO<chain.Chain>:
        c : chain.Chain <- Node.run.chain.file(home, path, now, chain.Chain.init(vm.Vm.init()), 0n)
        Node.run.chain.whole(disk.Disk.dir(path), c)

def Node.run.chain(home: tx.Net, +path: String, now: word.U64) ->
  IO(chain.Chain):
  +dir = disk.Disk.dir(path)
  do IO<chain.Chain>:
    head : Maybe<&2, Head> <- Head.load(dir)
    n : U32 <- Line.count(dir)
    c : chain.Chain <- Node.run.chain.head(home, path, now, head, n)
    Disk.cut.foot(dir, c)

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

# The one end of a stream, whatever ends it (a read or a send that failed, a
# message too big, the node's shut): its socket closed and its peer forgotten,
# so an address given by hand is dialed again the next second (the C's
# conn_shut, then net_drop of every stream shut: node.c's node_talk).
def Wire.end(+n: node.Node, addr: net.Addr, sock: Socket) -> IO(node.Node):
  do IO<node.Node>:
    Socket.close(sock)
    return Wire.drop(n, addr)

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
  +msgs = Pre.came.msgs(net.Net.came(node.Node.get.net(n), addr, data))
  do IO<node.Node & Bool>:
    t0 : Nat <- IO.now()
    cells : word.Tab<exec.Read> <- Pre.msgs(msgs, dir, node.Node.get.home(n), c, word.Tip{})
    deep : word.Tab<chain.Link> <- Line.came(msgs, dir, n, chain.Chain.foot.deep(c))
    c : chain.Chain <- Line.forks(msgs, dir, chain.Chain.dig(c, deep))
    t1 : Nat <- IO.now()
    r : node.Node & Bool <- Disk.came(Disk.TRIES(), dir, Pre.put(node.Node.set.chain(n, c), cells), addr, data)
    t2 : Nat <- IO.now()
    Disk.said.at(t0, t1, t2)
    return r

# What a stream's read left: its stream kept (if it is) before `done`, and the
# node that heard it.
def Wire.Acc() -> Type:
  List<&1, net.Stream> & node.Node

# acc with the stream s first.
def Wire.Acc.cons(s: net.Stream, acc: Wire.Acc()) -> Wire.Acc():
  match acc:
    case (open, n):
      (s <> open, n)

def Wire.take.at(
  +n: node.Node, open: List<&1, net.Stream>, +addr: net.Addr, sock: Socket, r: net.Net & Bool
) -> IO(Wire.Acc()):
  match r:
    case (nets, True{}):
      n = node.Node.hello(node.Node.set.net(n, nets), addr)
      open = List.append(&1, net.Stream, open, {[net.Stream{addr, sock, net.Out.none()}] : List<&1, net.Stream>})
      IO.pure(Wire.Acc(), (open, n))
    case (nets, False{}):
      do IO<Wire.Acc()>:
        Socket.close(sock)
        return (open, n)

# A stream taken or dialed: it takes a place (Net.peer) and is said hello, or,
# with none, it is closed at once. So a stream is open while its peer holds a
# place, and only then: this makes both, Wire.end ends both.
def Wire.take(
  +n: node.Node, open: List<&1, net.Stream>, +addr: net.Addr, sock: Socket, dialed: Bool
) -> IO(Wire.Acc()):
  r = net.Net.peer(node.Node.get.net(n), node.Node.get.now(n), addr, dialed)
  Wire.take.at(n, open, addr, sock, r)

def Wire.read.end(
  done: List<&1, net.Stream>, +addr: net.Addr, sock: Socket, out: net.Out, heard: node.Node & Bool
) -> IO(Wire.Acc()):
  match heard:
    case (n2, True{}):
      do IO<Wire.Acc()>:
        n2 : node.Node <- Wire.end(n2, addr, sock)
        return (done, n2)
    case (n2, False{}):
      IO.pure(Wire.Acc(), (net.Stream{addr, sock, out} <> done, n2))

def Wire.read(+dir: String, done: List<&1, net.Stream>, +n: node.Node, +addr: net.Addr, out: net.Out, got: http.Http.Read()) ->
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
        n : node.Node <- Wire.end(n, addr, sock)
        return (done, n)

def Wire.read.acc(+dir: String, acc: Wire.Acc(), +addr: net.Addr, out: net.Out, got: http.Http.Read()) -> IO(Wire.Acc()):
  match acc:
    case (done, n):
      Wire.read(dir, done, n, addr, out, got)

# A stream is read only while less than a block's bytes wait to go to it (the
# C's peer_heard): what it says waits in its socket meanwhile.
def Wire.hear(+dir: String, heard: Bool, +addr: net.Addr, sock: Socket, out: net.Out, acc: Wire.Acc()) -> IO(Wire.Acc()):
  match heard:
    case True{}:
      do IO<Wire.Acc()>:
        got : http.Http.Read() <- TCP.try_recv_bytes(sock, 65536, 0)
        Wire.read.acc(dir, acc, addr, out, got)
    case False{}:
      IO.pure(Wire.Acc(), Wire.Acc.cons(net.Stream{addr, sock, out}, acc))

def Wire.done(door: Listener, +taken: U32, open: List<&1, net.Stream>, acc: Wire.Acc()) -> net.Wire & node.Node:
  match acc:
    case (done, n):
      (net.Wire{door, List.append(&1, net.Stream, List.reverse(&1, net.Stream, done), open), taken}, n)

def Wire.reads(+dir: String, gas: Nat, door: Listener, +taken: U32, open: List<&1, net.Stream>, acc: Wire.Acc()) ->
  IO(net.Wire & node.Node):
  match gas open:
    case 1n+g net.Stream{+addr, sock, +out} <> open:
      heard = Nat.is_lt(net.Out.size(out), word.U64.to_nat(block.BLOCK_SIZE()))
      do IO<net.Wire & node.Node>:
        acc : Wire.Acc() <- Wire.hear(dir, heard, addr, sock, out, acc)
        Wire.reads(dir, g, door, taken, open, acc)
    case _ open:
      IO.pure(net.Wire & node.Node, Wire.done(door, taken, open, acc))

def Wire.took.read(+dir: String, door: Listener, +taken: U32, acc: Wire.Acc()) -> IO(net.Wire & node.Node):
  match acc:
    case (open, n):
      Wire.reads(dir, STREAMS_MOST(), door, taken, open, (Nil{}, n))

def Wire.took(
  +dir: String, +n: node.Node, open: List<&1, net.Stream>, +taken: U32, took: http.Http.Took()
) -> IO(net.Wire & node.Node):
  match took:
    case (door, Ready{Done{sock}}):
      +addr = {net.Addr{0, (taken + 1 : U32)} : net.Addr}
      do IO<net.Wire & node.Node>:
        acc : Wire.Acc() <- Wire.take(n, open, addr, sock, False{})
        Wire.took.read(dir, door, (taken + 1 : U32), acc)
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

# acc, its node told that the stream at addr ended (Wire.end).
def Wire.end.acc(addr: net.Addr, sock: Socket, acc: Wire.Acc()) -> IO(Wire.Acc()):
  match acc:
    case (open, n):
      do IO<Wire.Acc()>:
        n : node.Node <- Wire.end(n, addr, sock)
        return (open, n)

def Wire.out.at(
  past: Bool, skip: Bool, +addr: net.Addr, sock: Socket, +out: net.Out, +frame: bytes.Bytes,
  open: List<&1, net.Stream>, +n: node.Node
) -> IO(Wire.Acc()):
  match past:
    case True{}:
      do IO<Wire.Acc()>:
        n : node.Node <- Wire.end(n, addr, sock)
        return (open, n)
    case False{}:
      out = word.Bool.if(net.Out, skip, u => out, u => net.Out.put(out, frame))
      IO.pure(Wire.Acc(), (net.Stream{addr, sock, out} <> open, n))

# A message's frame goes after what waits on its stream (net.Out.put, the one
# way): a frame that would take what waits past OUT_MOST ends the stream
# (Wire.end; the C's net_send), and a Tx goes only to a stream with less than a
# block's bytes waiting (the C's net_tell).
def Wire.out(
  +addr: net.Addr, sock: Socket, +out: net.Out, +frame: bytes.Bytes, open: List<&1, net.Stream>, +n: node.Node
) -> IO(Wire.Acc()):
  +size = net.Out.size(out)
  past = Nat.is_lt(net.OUT_MOST(), Nat.add(size, bytes.Bytes.size(frame)))
  tx = Char.is_eq(net.Frames.kind(frame), 't')
  skip = tx && Nat.is_le(word.U64.to_nat(block.BLOCK_SIZE()), size)
  Wire.out.at(past, skip, addr, sock, out, frame, open, n)

def Wire.post.at(
  path: String, same: Bool, +addr: net.Addr, sock: Socket, +out: net.Out, open: List<&1, net.Stream>,
  +n: node.Node, s: net.Sent, rest: List<&1, net.Stream> -> node.Node -> net.Sent -> IO(Wire.Acc())
) -> IO(Wire.Acc()):
  match same s:
    case True{} net.Sent{to, data}:
      Wire.out(addr, sock, out, data, open, n)
    case True{} net.Read{to, head, pieces}:
      do IO<Wire.Acc()>:
        data : bytes.Bytes <- Wire.file(path, pieces)
        Wire.out(addr, sock, out, bytes.Bytes.push(head, data), open, n)
    case True{} net.Shut{to}:
      do IO<Wire.Acc()>:
        n : node.Node <- Wire.end(n, addr, sock)
        return (open, n)
    case False{} s:
      do IO<Wire.Acc()>:
        acc : Wire.Acc() <- rest(open)(n)(s)
        return Wire.Acc.cons(net.Stream{addr, sock, out}, acc)

def Wire.to(s: net.Sent) -> net.Addr:
  match s:
    case net.Sent{to, data}:
      to
    case net.Read{to, head, pieces}:
      to
    case net.Shut{to}:
      to

def Wire.post.go(
  +path: String, gas: Nat, open: List<&1, net.Stream>, +n: node.Node, +s: net.Sent
) -> IO(Wire.Acc()):
  match gas open:
    case 1n+g net.Stream{+addr, sock, out} <> open:
      same = net.Addr.same(addr, Wire.to(s))
      Wire.post.at(path, same, addr, sock, out, open, n, s, o => m => q => Wire.post.go(path, g, o, m, q))
    case _ open:
      IO.pure(Wire.Acc(), (open, n))

def Wire.put(door: Listener, +taken: U32, acc: Wire.Acc()) -> net.Wire & node.Node:
  match acc:
    case (open, n):
      (net.Wire{door, open, taken}, n)

# A message goes after what waits to go on its stream; a stream to shut ends
# (Wire.end).
def Wire.post(path: String, s: net.Sent, w: net.Wire, +n: node.Node) -> IO(net.Wire & node.Node):
  match w:
    case net.Wire{door, open, taken}:
      do IO<net.Wire & node.Node>:
        acc : Wire.Acc() <- Wire.post.go(path, STREAMS_MOST(), open, n, s)
        return Wire.put(door, taken, acc)

# A send's outcome, before the streams after it (acc): the stream kept, with
# what is left to go (net.Out.sent), or ended.
def Wire.sent(+addr: net.Addr, out: net.Out, r: http.Http.Sent(), acc: Wire.Acc()) -> IO(Wire.Acc()):
  match r:
    case (sock, Ready{Done{u}}):
      IO.pure(Wire.Acc(), Wire.Acc.cons(net.Stream{addr, sock, net.Out.sent(out, Nil{}, True{})}, acc))
    case (sock, Wait{rest}):
      IO.pure(Wire.Acc(), Wire.Acc.cons(net.Stream{addr, sock, net.Out.sent(out, rest, False{})}, acc))
    case (sock, Ready{Fail{why}}):
      Wire.end.acc(addr, sock, acc)

# A stream's bytes going now (net.Out.next) sent, as many as it takes.
def Wire.send.one(+addr: net.Addr, sock: Socket, out: net.Out, acc: Wire.Acc()) -> IO(Wire.Acc()):
  match out:
    case net.Out{Nil{}, many, waits, more}:
      IO.pure(Wire.Acc(), Wire.Acc.cons(net.Stream{addr, sock, net.Out{Nil{}, many, waits, more}}, acc))
    case net.Out{going, many, waits, more}:
      do IO<Wire.Acc()>:
        r : http.Http.Sent() <- TCP.try_send_bytes(sock, going, 0)
        Wire.sent(addr, net.Out{Nil{}, many, waits, more}, r, acc)

def Wire.send.go(open: List<&1, net.Stream>, +n: node.Node) -> IO(Wire.Acc()):
  match open:
    case Nil{}:
      IO.pure(Wire.Acc(), (Nil{}, n))
    case net.Stream{+addr, sock, out} <> open:
      do IO<Wire.Acc()>:
        acc : Wire.Acc() <- Wire.send.go(open, n)
        Wire.send.one(addr, sock, net.Out.next(out), acc)

# What waits to go on each stream goes, as much as the stream takes now; a
# stream that fails ends (Wire.end).
def Wire.send(w: net.Wire, +n: node.Node) -> IO(net.Wire & node.Node):
  match w:
    case net.Wire{door, open, taken}:
      do IO<net.Wire & node.Node>:
        acc : Wire.Acc() <- Wire.send.go(open, n)
        return Wire.put(door, taken, acc)

def Wire.post.all(path: String, s: net.Sent, r: net.Wire & node.Node) -> IO(net.Wire & node.Node):
  match r:
    case (w, n):
      Wire.post(path, s, w, n)

def Wire.send.all(r: net.Wire & node.Node) -> IO(net.Wire & node.Node):
  match r:
    case (w, n):
      Wire.send(w, n)

def Wire.dial.end(
  +n: node.Node, +addr: net.Addr, w: net.Wire, sock: Result<&1, &1, U32 & String, Socket>
) -> IO(net.Wire & node.Node):
  match w sock:
    case net.Wire{door, open, taken} Done{sock}:
      do IO<net.Wire & node.Node>:
        acc : Wire.Acc() <- Wire.take(n, open, addr, sock, True{})
        return Wire.put(door, taken, acc)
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
def Disk.draft(+dir: String, +n: node.Node, mine: Maybe<&2, hash.Hash>, stale: Bool) -> IO(node.Node):
  match mine stale:
    case Some{+mine} False{}:
      +c = node.Node.get.chain(n)
      +book = chain.Chain.book(c)
      do IO<node.Node>:
        root : state.Tree <- state_io.Disk.tree(vm.Vm.fill(book), chain.Chain.state(c), dir, book)
        root : state.Tree = chain.Miner.credit(root, mine, node.Node.height(n), node.Draft.fees(node.Node.get.pool(n)))
        digest : hash.Hash <- state_io.Disk.post(dir, root, book)
        return node.Node.job.build(n, mine, Some{digest})
    case _ _:
      IO.pure(node.Node, n)

def Node.run.acts(acts: List<&2, node.Act>, +path: String, r: net.Wire & node.Node) ->
  IO(net.Wire & node.Node):
  match acts r:
    case Nil{} r:
      IO.pure(net.Wire & node.Node, r)
    case node.Keep{+b} <> acts r:
      size = word.U64.from_nat(bytes.Bytes.size(b))
      frame = bytes.Bytes.push(bytes.Bytes.push_u64(bytes.BNil{}, size), b)
      do IO<net.Wire & node.Node>:
        ok : Bool <- bytes.Bytes.save(path, "a", frame)
        Node.run.dead("the blocks file: cannot write", ok)
        Node.run.acts(acts, path, r)
    case node.Say{line} <> acts r:
      do IO<net.Wire & node.Node>:
        bytes.say(line)
        Node.run.acts(acts, path, r)
    case node.Send{s} <> acts r:
      do IO<net.Wire & node.Node>:
        r : net.Wire & node.Node <- Wire.post.all(path, s, r)
        Node.run.acts(acts, path, r)
    case node.DraftPost{} <> acts r:
      match r:
        case (sock, +n):
          do IO<net.Wire & node.Node>:
            n : node.Node <- Disk.draft(disk.Disk.dir(path), n, node.Node.get.mine(n), node.Draft.stale(node.Node.get.draft(n)))
            Node.run.acts(acts, path, (sock, n))
    case node.DraftFile{p, f} <> acts r:
      Node.run.acts(acts, path, r)
    case node.Fetch{need} <> acts r:
      Node.run.acts(acts, path, r)

def Node.run.flush.go(
  path: String, sock: net.Wire, n: node.Node, t: node.Todo
) -> IO(net.Wire & node.Node):
  match t:
    case node.Todo{acts, +dead}:
      n = node.Node.set.todo(n, node.Todo{Nil{}, ""})
      do IO<net.Wire & node.Node>:
        r : net.Wire & node.Node <-
          Node.run.acts(List.reverse(&2, node.Act, acts), path, (sock, n))
        r : net.Wire & node.Node <- Wire.send.all(r)
        Node.run.dead(dead, String.is_empty(dead))
        return r

def Node.run.flush.drained(+path: String, sock: net.Wire, +n: node.Node) ->
  IO(net.Wire & node.Node):
  Node.run.flush.go(path, sock, n, node.Node.get.todo(n))

# In the C's order: a block is in the file before it is said, and said before it
# is told.
def Node.run.flush.all(+path: String, sock: net.Wire, n: node.Node) ->
  IO(net.Wire & node.Node):
  do IO<net.Wire & node.Node>:
    n : node.Node <- Disk.save(disk.Disk.dir(path), n)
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

# Refreshing the pool can suspend while packing a transaction that reads a
# persisted ancestor. Retry from the same settled state with that file.
def Disk.repack(tries: Nat, +dir: String, +n: node.Node) -> IO(node.Node):
  match tries:
    case 0n:
      bytes.die(node.Node, "the state's files: a step waits for ever")
    case 1n+t:
      +m = node.Node.fill.keeps(n)
      Disk.step.seen(node.Node, dir, n, node.Node.get.wait(m), m, n => Disk.repack(t, dir, n))

def Disk.repack.if(dir: String, +n: node.Node, enabled: Bool) -> IO(node.Node):
  match enabled:
    case True{}:
      Disk.repack(Disk.TRIES(), dir, n)
    case False{}:
      IO.pure(node.Node, node.Node.fill.keeps(n))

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
    Disk.repack.if(disk.Disk.dir(path), node.Node.fill.back(bs, n, 0n), profile.POST_STATE_V1())

def Node.run.settle.if(+path: String, +n: node.Node, stands: Bool) ->
  IO(node.Node):
  match stands:
    case True{}:
      IO.pure(node.Node, n)
    case False{}:
      +c = node.Node.get.chain(n)
      +was = chain.Chain.at(c)
      home = node.Node.get.home(n)
      do IO<node.Node>:
        c : chain.Chain <- Node.run.step(path, home, chain.Chain.plan(c))
        Node.run.settled(path, node.Node.set.chain(n, c), was)

# A state that does not stand after the best block (a line that overtook the
# state's, or a block whose parent the state is not after) walks there once
# the blocks taken are in the file, one block a turn; then the node does what
# Node.best does.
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
        n : node.Node <- Node.run.tick(same, disk.Disk.dir(path), n)
        flushed : net.Wire & node.Node <- Node.run.flush(path, sock, n)
        Node.run.turn.end(web, secs, rest, flushed)

def Node.run.serve.end(door: Listener, +now: word.U64, r: node.Node & List<&1, http.Conn>) ->
  IO(Node.Web() & node.Node):
  match r:
    case (n, conns):
      do IO<Node.Web() & node.Node>:
        conns : List<&1, http.Conn> <- http.Http.serve.sends(conns, now)
        return ((door, conns), n)

# What an explorer's request shows that the disk holds, read first, as a
# wallet's question is (Pre): an entry's walk.
# An entry's walk; the line's records that a page of blocks or a block by its
# height shows under the floor, and the one before each (its parent's time).
def Http.pre(+dir: String, +n: node.Node, +text: String) -> IO(node.Node):
  +c = node.Node.get.chain(n)
  +name = http.Http.answer.name(String.drop(text, 11n))
  entry = String.starts_with(text, "GET /entry/")
  addr = Bool.pick(Maybe<&2, hash.Hash>, entry, hash.Hash.read(name), None{})
  page = String.starts_with(text, "GET /blocks")
  one = String.starts_with(text, "GET /block/") && Char.is_digit(Chr{word.String.at(name, 0n)})
  +from = http.Http.blocks.from(n, name)
  +back = U32.from_nat(Nat.add(1n, http.HTTP_PAGE()))
  +low = Bool.pick(U32, U32.is_lt(from, back), 0, (from - back : U32))
  +at = word.U64.lo(word.U64.numb(name, 10))
  +before = Bool.pick(U32, U32.is_eq(at, 0), 0, (at - 1 : U32))
  +floor = Line.floor(c)
  start = Bool.pick(U32, page, low, Bool.pick(U32, one, before, floor))
  do IO<node.Node>:
    deep : word.Tab<chain.Link> <- Line.served(dir, floor, word.U64.from_u32(start), chain.Chain.foot.deep(c))
    cells : word.Tab<exec.Read> <- Pre.addr(dir, c, addr, word.Tip{})
    return Pre.put(node.Node.set.chain(n, chain.Chain.dig(c, deep)), cells)

def Http.pre.all(texts: List<&2, String>, +dir: String, n: node.Node) -> IO(node.Node):
  match texts:
    case Nil{}:
      IO.pure(node.Node, n)
    case text <> texts:
      do IO<node.Node>:
        n : node.Node <- Http.pre(dir, n, text)
        Http.pre.all(texts, dir, n)

# The requests read: what they show read from the disk first (Http.pre), then
# answered by the node (Http.answers).
def Node.run.serve.read(
  +path: String, door: Listener, +now: word.U64, +n: node.Node,
  r: List<&2, String> & List<&1, http.Got>
) -> IO(Node.Web() & node.Node):
  match r:
    case (texts, gots):
      do IO<Node.Web() & node.Node>:
        n : node.Node <- Http.pre.all(texts, disk.Disk.dir(path), n)
        r : node.Node & List<&1, http.Conn> <-
          http.Http.answers(path, gots, n, Nil{})
        Node.run.serve.end(door, now, r)

def Node.run.serve.open(path: String, +now: word.U64, +n: node.Node, web: Node.Web()) ->
  IO(Node.Web() & node.Node):
  match web:
    case (door, conns):
      do IO<Node.Web() & node.Node>:
        gots : List<&1, http.Got> <- http.Http.serve.all(conns, now)
        Node.run.serve.read(path, door, now, n, http.Http.asked(gots))

# The explorer's connections: one that waits taken, then each one's turn
# (http.bend's IO, which holds no node), the requests read answered by the node
# (Http.answers) and the answers sent (Http.serve.sends): a request is answered
# in the turn its connection is taken.
def Node.run.serve(path: String, web: Node.Web(), +n: node.Node) ->
  IO(Node.Web() & node.Node):
  match web:
    case (door, conns):
      +now = node.Node.get.now(n)
      do IO<Node.Web() & node.Node>:
        open : Node.Web() <- http.Http.serve.end(door, now, conns)
        Node.run.serve.open(path, now, n, open)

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
        n : node.Node <- Disk.turn(Disk.TRIES(), disk.Disk.dir(path), n)
        served : Node.Web() & node.Node <- Node.run.serve(path, web, n)
        Node.run.turn.tick(path, sock, last, rest, served)

# A turn, in the C's order: a slice of mining, the packets that came, the first
# Tx that waits at each peer (while one is left the next turn does not wait on
# the socket), the HTTP connections, the second's tick, what the node left to
# do.
def Node.run.turn.pump(+dir: String, sock: net.Wire, +n: node.Node) ->
  IO(net.Wire & node.Node):
  wait = Bool.pick(U32, Node.run.mines(n) || node.Node.left(n), 0, 20)
  Node.run.pump(dir, sock, n, wait)

# An opt-in block with a cold commitment is installed by the disk walk.
# Finish that walk before a wallet or explorer reads the new mining tip.
def Node.run.pump.settled(dir: String, r: net.Wire & node.Node) -> IO(net.Wire & node.Node):
  match r:
    case (sock, n):
      Node.run.turn.pump(dir, sock, n)

def Node.run.pump.mined(+path: String, +dir: String, sock: net.Wire, +n: node.Node, pending: Bool) ->
  IO(net.Wire & node.Node):
  match pending:
    case False{}:
      Node.run.turn.pump(dir, sock, n)
    case True{}:
      do IO<net.Wire & node.Node>:
        r : net.Wire & node.Node <- Node.run.flush(path, sock, n)
        Node.run.pump.settled(dir, r)

def Node.run.turn(
  +path: String,
  depth: Nat,
  sock: net.Wire,
  web: Node.Web(),
  +n: node.Node,
  nonc: word.U64,
  last: word.U64,
  now: word.U64,
  rest: net.Wire -> Node.Web() -> node.Node -> word.U64 -> IO(Unit)
) -> IO(Unit):
  +dir = disk.Disk.dir(path)
  # Only a newly mined block needs the extra flush before serving wallets.
  # An existing backlog stays on the ordinary one-block-per-turn walk.
  ready = profile.POST_STATE_V1() && chain.Chain.stands(node.Node.get.chain(n))
  do IO<Unit>:
    +n : node.Node <- Disk.mine(Disk.TRIES(), dir, depth, node.Node.set.now(n, now), nonc)
    pending : Bool = ready && Bool.not(chain.Chain.stands(node.Node.get.chain(n)))
    pumped : net.Wire & node.Node <- Node.run.pump.mined(path, dir, sock, n, pending)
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
