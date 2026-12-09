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

# Types
# -----

# An option: its name, and its value, the one given or else this one.
# One that is OFF takes no value: given, it is ON.
type Opt is Data:
  Opt{name: String, value: Maybe<&2, String>}

# A command's options, its words that are no option, each --peer, the
# cells that its Tx may add to the state, and the work that it asks.
type Args is Data:
  Args{
    opts: List<&2, Opt>,
    word: List<&2, String>,
    peer: List<&2, String>,
    cells: word.U64,
    work: word.U64
  }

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

# A test network's first difficulty: about one block a second for one
# core. The real network's is 2^32, and its start a constant not yet set.
def TEST_LEVEL() -> word.U64:
  word.U64{21, 0}

# A body's type line, and its last step: Done.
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

# The options, as a command line with none leaves them.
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
    Opt{"--work", Some{"4194304"}},
    Opt{"--size", Some{"0"}}
  ]

# Opt
# ---

# The option of a name: None if there is none.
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

# Whether each char of a text is a digit in a base.
def Numb.read.all(text: String, +base: U32) -> Bool:
  match text:
    case SNil{}:
      True{}
    case SCon{c, t}:
      U32.is_lt(word.Char.digit(c), base) && Numb.read.all(t, base)

def Numb.read.end(+word: String, ok: Bool, n: Maybe<&2, word.U64>) ->
  Result<&2, &2, String, word.U64>:
  match ok n:
    case True{} Some{n}:
      Done{n}
    case _ _:
      Fail{String.append("not a number: ", word)}

# The number that a word writes in decimal, or with `hex` also in hex
# after "0x", as a program writes one. Fails unless the word is all of
# one, under 2^64.
def Numb.read(+word: String, hex: Bool) -> Result<&2, &2, String, word.U64>:
  +zero = U32.is_eq(word.String.at(word, 0n), 48)
  +x = U32.is_eq(word.String.at(word, 1n), 120)
  +h = hex && zero && x
  +base = Bool.pick(U32, h, 16, 10)
  +digits = Bool.pick(String, h, String.drop(word, 2n), word)
  some = Bool.not(String.is_empty(digits))
  ok = some && Numb.read.all(digits, base)
  n = nanobend.String.numb(digits, base, word.U64.zero())
  Numb.read.end(word, ok, n)

def Opt.numb(opts: List<&2, Opt>, name: String) -> word.U64:
  text = Maybe.default(&2, String, Opt.text(opts, name), "")
  word.U64.numb(text, 10)

# The options that take a number.
def NUMBS() -> List<&2, String>:
  ["--port", "--http", "--threads", "--fee", "--work", "--size"]

# The options with this value for a name.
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

# The word i of a command: "" if it has none.
def Args.at(a: Args, i: Nat) -> String:
  Maybe.default(&2, String, List.get(&2, String, Args.word(a), i), "")

# a with the cells that its Tx may add, and the work that it asks.
def Args.ask(a: Args, cells: word.U64, work: word.U64) -> Args:
  match a:
    case Args{opts, word, peer, _, _}:
      Args{opts, word, peer, cells, work}

# a with one more word.
def Args.read.word(a: Args, w: String) -> Args:
  match a:
    case Args{opts, word, peer, cells, work}:
      Args{opts, List.append(&2, String, word, [w]), peer, cells, work}

# a with the value of an option, which is one more peer if it is --peer.
def Args.read.set(a: Args, +name: String, +value: String) -> Args:
  match a:
    case Args{opts, word, +peer, cells, work}:
      more = List.append(&2, String, peer, [value])
      peer = Bool.pick(List<&2, String>, String.eq(name, "--peer"), more, peer)
      Args{Opt.set(opts, name, value), word, peer, cells, work}

# a, once each option of `names` is read as a number, before any is used.
def Args.read.end(a: Args, names: List<&2, String>) ->
  Result<&2, &2, String, Args>:
  match a names:
    case Args{+opts, word, peer, cells, _} Nil{}:
      Done{Args{opts, word, peer, cells, Opt.numb(opts, "--work")}}
    case Args{+opts, word, peer, cells, work} +name <> names:
      text = Maybe.default(&2, String, Opt.text(opts, name), "")
      a = {Args{opts, word, peer, cells, work} : Args}
      Result.bind(
        &2, &2, String, word.U64, Args,
        Numb.read(text, False{}),
        _ => Args.read.end(a, names)
      )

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

# Reads the words of a command line after its verb: `want` is the option
# that waits for its value.
def Args.read.go(argv: List<&2, String>, want: Maybe<&2, String>, a: Args) ->
  Result<&2, &2, String, Args>:
  match argv want:
    case Nil{} None{}:
      Args.read.end(a, NUMBS())
    case Nil{} Some{name}:
      Args.read.end(Args.read.set(a, name, ""), NUMBS())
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

# The text after the first place where `key` is in it: None if nowhere.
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

# The text after a char, if it starts with it.
def String.skip(text: String, c: U32) -> String:
  match text:
    case SNil{}:
      SNil{}
    case SCon{+h, +t}:
      Bool.pick(String, U32.is_eq(Char.to_u32(h), c), t, SCon{h, t})

# A text up to its first 0, as the C reads one.
def String.cut(text: String) -> String:
  match text:
    case SNil{}:
      SNil{}
    case SCon{Chr{+n}, t}:
      word.Bool.if(
        String,
        U32.is_eq(n, 0),
        u => SNil{},
        u => SCon{Chr{n}, String.cut(t)}
      )

# Node
# ----

# The first line of a text, as fgets reads one: `room` chars at the most,
# its newline with it.
def Node.network.line(text: String, room: Nat) -> String:
  match text room:
    case SNil{} _:
      SNil{}
    case _ 0n:
      SNil{}
    case SCon{Chr{+c}, t} 1n+room:
      word.Bool.if(
        String,
        U32.is_eq(c, 10),
        u => SCon{Chr{10}, SNil{}},
        u => SCon{Chr{c}, Node.network.line(t, room)}
      )

def Node.network.of(
  dir: String, +text: String, level: Maybe<&2, String>, other: Bool
) -> IO(tx.Net):
  match level other:
    case Some{level} False{}:
      level = word.U64.lo(word.U64.numb(level, 10))
      IO.pure(tx.Net, tx.Net{word.U64.numb(text, 10), word.U64.from_u32(level)})
    case _ _:
      bytes.die(tx.Net, String.concat([dir, " is of the network ", text]))

def Node.network.end(dir: String, net: Maybe<&2, String>, +text: String) ->
  IO(tx.Net):
  match net:
    case None{}:
      Node.network.of(dir, text, String.after(text, ":"), False{})
    case Some{net}:
      other = Bool.not(String.starts_with(text, net))
      Node.network.of(dir, text, String.after(text, ":"), other)

def Node.network.new(
  dir: String, net: Maybe<&2, String>, path: String, text: String, ok: Bool
) -> IO(tx.Net):
  match ok:
    case False{}:
      bytes.die(tx.Net, String.append("cannot write ", path))
    case True{}:
      Node.network.end(dir, net, text)

def Node.network.made(
  dir: String, net: Maybe<&2, String>, +path: String, +text: String
) -> IO(tx.Net):
  line = bytes.Bytes.print(bytes.BNil{}, String.append(text, "\n"))
  do IO<tx.Net>:
    ok : Bool <- bytes.Bytes.save(path, "w", line)
    Node.network.new(dir, net, path, text, ok)

def Node.network.file(
  +net: Maybe<&2, String>,
  zero: word.U64,
  dir: String,
  +path: String,
  file: Maybe<&2, bytes.Bytes>
) -> IO(tx.Net):
  match file:
    case Some{file}:
      text = Node.network.line(exec.Bytes.text(file), 63n)
      Node.network.end(dir, net, text)
    case None{}:
      do IO<tx.Net>:
        now : word.U64 <- bytes.Time.now(zero)
        test : String =
          String.concat([word.U64.show(now), ":", word.U64.show(TEST_LEVEL())])
        text : String = Maybe.default(&2, String, net, test)
        Node.network.made(dir, net, path, text)

# The network of a directory: the one its `net` file names, or the one
# asked for, or else a new test network that starts now.
def Node.network(a: Args, zero: word.U64) -> IO(tx.Net):
  +opts = Args.opts(a)
  +dir = Maybe.default(&2, String, Opt.text(opts, "--dir"), "")
  +path = String.append(dir, "/net")
  do IO<tx.Net>:
    file : Maybe<&2, bytes.Bytes> <- bytes.Bytes.load(path)
    Node.network.file(Opt.text(opts, "--net"), zero, dir, path, file)

def Node.run.chain.end(c: chain.Chain, path: String, ok: Bool) ->
  IO(chain.Chain):
  match ok:
    case False{}:
      bytes.die(chain.Chain, String.append("cannot write ", path))
    case True{}:
      IO.pure(chain.Chain, c)

# Says, on /dev/stderr, how many bytes a start cuts off the file, if any.
def Node.run.chain.cut(path: String, cut: Nat) -> IO(Bool):
  match cut:
    case 0n:
      IO.pure(Bool, True{})
    case 1n+less:
      size = Nat.show(Nat.add(1n, less))
      line = String.concat(["kindelia: ", path, ": ", size, " bytes cut\n"])
      line = bytes.Bytes.print(bytes.BNil{}, line)
      bytes.Bytes.save("/dev/stderr", "a", line)

# A chain as its file is read: the open file, the chain of the records
# taken so far, and their bytes.
def Laid() -> Type:
  File & chain.Chain & Nat

# The two files of a copy, and whether every byte went.
def Copy() -> Type:
  File & File & Bool

# n bytes read from a file, whole: None if it gave fewer.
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

# The file's next n bytes: None if it has fewer.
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

# The file's next `size` bytes, of a size that was read: None if it is
# over 2^20 (no part of a record is), or more than the file has.
def Node.run.chain.many(file: File, size: word.U64) ->
  IO(File & Maybe<&2, bytes.Bytes>):
  match size:
    case word.U64{+lo, hi}:
      small = Bool.and(U32.is_eq(hi, 0), U32.is_lt(lo, 1048577))
      Node.run.chain.many.if(file, lo, small)

# A record that the chain takes is past, its `size` bytes after the
# length; the first that it does not take ends the reading.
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

# A block with its keys: a record whose keys do not end in the file is
# none, and ends it, as one that the chain does not take.
def Node.run.chain.keys(
  +home: tx.Net,
  +now: word.U64,
  c: chain.Chain,
  whole: Nat,
  +data: bytes.Bytes,
  p: File & Maybe<&2, bytes.Bytes>,
  rest: chain.Chain -> Nat -> File -> IO(Laid())
) -> IO(Laid()):
  match p:
    case (file, None{}):
      IO.pure(Laid(), (file, c, whole))
    case (file, Some{+keys}):
      size = Nat.add(bytes.Bytes.size(data), bytes.Bytes.size(keys))
      c = chain.Chain.lay(c, data, keys)
      r = chain.Chain.take(home, c, data, True{}, now, False{})
      Node.run.chain.took(whole, size, file, r, rest)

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
      do IO<Laid()>:
        keys : File & Maybe<&2, bytes.Bytes> <-
          Node.run.chain.many(file, chain.Block.keys(data))
        Node.run.chain.keys(home, now, c, whole, data, keys, rest)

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

# The chain with the file's records, read one at a time (a length, its
# block, its Txs' keys) and added in their order, each lying where the
# file has it, up to the first that the file cuts short or that the chain
# does not take again: `turns` records at the most. The file is never
# held whole.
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

# Copies the next `left` bytes of `from` to `to`, 65,536 at a time.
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

# Writes the first `size` bytes of the file at `from` as the file at `to`.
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

# The file at path is made, if it was not there; with `cut`, it is cut to
# its first `whole` bytes, where the C truncates it: through a copy beside
# it (path.cut, left empty), since no effect of Base shortens a file.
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

def Node.run.chain.laid(home: tx.Net, path: String, full: Nat, l: Laid()) ->
  IO(chain.Chain):
  match l:
    case (file, c, whole):
      r = chain.Chain.load.lead(home, (c, whole))
      do IO<chain.Chain>:
        File.close(file)
        Node.run.chain.done(path, full, r)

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
      Node.run.chain.done(path, 0n, chain.Chain.load.lead(home, (c, 0n)))
    case Done{file}:
      do IO<chain.Chain>:
        size : File & Result<&1, &1, U32 & String, U32> <- File.size(file)
        Node.run.chain.sized(home, path, now, size)

# The chain of a file of blocks, each after its length and before its
# Txs' keys: the C's
# chain_init. The file is read a record at a time and cut, with a word, at
# its first record that the chain does not take again.
def Node.run.chain(home: tx.Net, +path: String, now: word.U64) ->
  IO(chain.Chain):
  do IO<chain.Chain>:
    file : Result<&1, &1, U32 & String, File> <- File.open(path, "r")
    Node.run.chain.open(home, path, now, file)

def Node.run.mine.of(mine: Maybe<&2, hash.Hash>) -> IO(Maybe<&2, hash.Hash>):
  match mine:
    case None{}:
      why = String.append("--mine takes an address: ", "64 hex digits")
      bytes.die(Maybe<&2, hash.Hash>, why)
    case Some{mine}:
      IO.pure(Maybe<&2, hash.Hash>, Some{mine})

# The address that --mine says, if it is given.
def Node.run.mine(mine: Maybe<&2, String>) -> IO(Maybe<&2, hash.Hash>):
  match mine:
    case None{}:
      IO.pure(Maybe<&2, hash.Hash>, None{})
    case Some{mine}:
      Node.run.mine.of(hash.Hash.read(mine))

def Node.run.peer.put(
  n: node.Node,
  text: String,
  rest: node.Node -> IO(node.Node),
  addr: net.Addr,
  put: net.Net & Maybe<&2, net.Peer>
) -> IO(node.Node):
  match put:
    case (nets, None{}):
      bytes.die(node.Node, String.append("no place for the peer ", text))
    case (nets, Some{p}):
      n = node.Node.set.net(n, nets)
      rest(node.Node.hello(n, addr, word.U64.zero(), True{}))

def Node.run.peer(
  +n: node.Node,
  text: String,
  rest: node.Node -> IO(node.Node),
  addr: Result<&2, &2, String, Maybe<&2, net.Addr>>
) -> IO(node.Node):
  match addr:
    case Fail{why}:
      bytes.die(node.Node, why)
    case Done{None{}}:
      bytes.die(node.Node, String.append("no such peer: ", text))
    case Done{Some{+addr}}:
      nets = node.Node.get.net(n)
      put = net.Net.peer(nets, node.Node.get.now(n), addr, True{})
      Node.run.peer.put(n, text, rest, addr, put)

# Takes each --peer as a peer given by hand, and says hello to it.
def Node.run.peers(peers: List<&2, String>, n: node.Node) -> IO(node.Node):
  match peers:
    case Nil{}:
      IO.pure(node.Node, n)
    case +text <> peers:
      Node.run.peer(
        n,
        text,
        n => Node.run.peers(peers, n),
        net.Addr.read(text)
      )

# How many nonces a miner tries between two looks of the loop at its
# socket.
def Node.run.slice() -> Nat:
  256n

def Node.run.hear.go(n: node.Node, from: net.Addr, m: Char & bytes.Bytes) ->
  node.Node:
  match m:
    case (kind, data):
      node.Node.hear(n, kind, from, data)

def Node.run.hear(
  +n: node.Node, from: net.Addr, r: net.Net & Maybe<&1, Char & bytes.Bytes>
) -> node.Node:
  match r:
    case (nets, None{}):
      node.Node.set.net(n, nets)
    case (nets, Some{m}):
      Node.run.hear.go(node.Node.set.net(n, nets), from, m)

def Node.run.pump.one(
  +n: node.Node,
  took: Socket & Maybe<&1, net.Addr & bytes.Bytes>,
  rest: Socket -> node.Node -> IO(Socket & node.Node)
) -> IO(Socket & node.Node):
  match took:
    case (sock, None{}):
      IO.pure(Socket & node.Node, (sock, n))
    case (sock, Some{(+from, packet)}):
      nets = node.Node.get.net(n)
      r = net.Net.recv(nets, from, packet)
      rest(sock, Node.run.hear(n, from, r))

# Takes the packets that wait on the socket, `left` at the most, and the
# node hears the messages that they make whole: the first is waited for
# `ms`.
def Node.run.pump(left: Nat, sock: Socket, n: node.Node, ms: U32) ->
  IO(Socket & node.Node):
  match left:
    case 0n:
      IO.pure(Socket & node.Node, (sock, n))
    case 1n+left:
      IO.bind(
        Socket & Maybe<&1, net.Addr & bytes.Bytes>,
        Socket & node.Node,
        net.Net.take(sock, ms),
        took => Node.run.pump.one(
          n,
          took,
          s => n => Node.run.pump(left, s, n, 0)
        )
      )

def Node.run.mined(+n: node.Node, found: Maybe<&2, word.U64>) -> node.Node:
  match found:
    case None{}:
      n
    case Some{nonc}:
      node.Node.mined(n, nonc)

# Whether the node has a block to mine.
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

def Node.run.dead(dead: String, alive: Bool) -> IO(Unit):
  match alive:
    case True{}:
      IO.pure(Unit, Unit{})
    case False{}:
      bytes.die(Unit, dead)

# Does what a node left to its loop, the first first: writes a block to
# the chain's file, after its length and before its Txs' keys (a block
# that the file did not take
# ends the node, with the C's word); prints a line; sends a packet.
def Node.run.acts(acts: List<&2, node.Act>, +path: String, sock: Socket) ->
  IO(Socket):
  match acts:
    case Nil{}:
      IO.pure(Socket, sock)
    case node.Keep{+b, keys} <> acts:
      size = word.U64.from_nat(bytes.Bytes.size(b))
      frame = bytes.Bytes.push(bytes.Bytes.push_u64(bytes.BNil{}, size), b)
      frame = bytes.Bytes.push(frame, keys)
      do IO<Socket>:
        ok : Bool <- bytes.Bytes.save(path, "a", frame)
        Node.run.dead("the blocks file: cannot write", ok)
        Node.run.acts(acts, path, sock)
    case node.Say{line} <> acts:
      do IO<Socket>:
        bytes.say(line)
        Node.run.acts(acts, path, sock)
    case node.Send{s} <> acts:
      do IO<Socket>:
        sock : Socket <- net.Net.post([s], sock)
        Node.run.acts(acts, path, sock)

def Node.run.flush.go(path: String, sock: Socket, n: node.Node, t: node.Todo)
  -> IO(Socket & node.Node):
  match t:
    case node.Todo{acts, +dead}:
      n = node.Node.set.todo(n, node.Todo{Nil{}, ""})
      do IO<Socket & node.Node>:
        sock : Socket <-
          Node.run.acts(List.reverse(&2, node.Act, acts), path, sock)
        Node.run.dead(dead, String.is_empty(dead))
        return (sock, n)

# Does what the node left to its loop, in the order it left it, which is
# the C's (a block is in the file before it is said, and said before it is
# told), and dies if it must.
def Node.run.flush(path: String, sock: Socket, n: node.Node) ->
  IO(Socket & node.Node):
  +n = node.Node.drain(n)
  Node.run.flush.go(path, sock, n, node.Node.get.todo(n))

# The HTTP side of a node: its listener, and its connections.
def Node.Web() -> Type:
  Listener & List<&1, http.Conn>

def Node.run.turn.end(
  web: Node.Web(),
  secs: word.U64,
  rest: Socket -> Node.Web() -> node.Node -> word.U64 -> IO(Unit),
  flushed: Socket & node.Node
) -> IO(Unit):
  match flushed:
    case (sock, n):
      rest(sock, web, n, secs)

def Node.run.turn.tick(
  path: String,
  sock: Socket,
  +last: word.U64,
  rest: Socket -> Node.Web() -> node.Node -> word.U64 -> IO(Unit),
  served: Node.Web() & node.Node
) -> IO(Unit):
  match served:
    case (web, +n):
      +secs = word.U64.div(node.Node.get.now(n), word.U64{1000, 0})
      n = word.Bool.if(
        node.Node,
        word.U64.is_eq(secs, last),
        u => n,
        u => node.Node.tick(n)
      )
      IO.bind(
        Socket & node.Node,
        Unit,
        Node.run.flush(path, sock, n),
        flushed => Node.run.turn.end(web, secs, rest, flushed)
      )

def Node.run.serve(web: Node.Web(), n: node.Node) ->
  IO(Node.Web() & node.Node):
  match web:
    case (door, conns):
      http.Http.serve(door, conns, n)

def Node.run.turn.web(
  path: String,
  web: Node.Web(),
  last: word.U64,
  rest: Socket -> Node.Web() -> node.Node -> word.U64 -> IO(Unit),
  pumped: Socket & node.Node
) -> IO(Unit):
  match pumped:
    case (sock, n):
      IO.bind(
        Node.Web() & node.Node,
        Unit,
        Node.run.serve(web, node.Node.turn(n)),
        served => Node.run.turn.tick(path, sock, last, rest, served)
      )

# One turn of the loop, at the clock's `now`, in the C's order: a slice of
# mining (the C: the nonce that a miner found), the packets that came, the
# first Tx that waits at each peer (while one is left, the next turn does
# not wait on the socket), the HTTP connections, the second's tick, and
# what the node left to do.
def Node.run.turn(
  path: String,
  depth: Nat,
  sock: Socket,
  web: Node.Web(),
  n: node.Node,
  nonc: word.U64,
  last: word.U64,
  now: word.U64,
  rest: Socket -> Node.Web() -> node.Node -> word.U64 -> IO(Unit)
) -> IO(Unit):
  +n = Node.run.mine.go(depth, node.Node.set.now(n, now), nonc)
  wait = Bool.pick(U32, Node.run.mines(n) || node.Node.left(n), 0, 20)
  IO.bind(
    Socket & node.Node,
    Unit,
    Node.run.pump(256n, sock, n, wait),
    pumped => Node.run.turn.web(path, web, last, rest, pumped)
  )

# The node's loop: `turns` turns, which no node lives through.
def Node.run.loop(
  turns: Nat,
  +zero: word.U64,
  +path: String,
  +depth: Nat,
  sock: Socket,
  web: Node.Web(),
  n: node.Node,
  +nonc: word.U64,
  last: word.U64
) -> IO(Unit):
  match turns:
    case 0n:
      Socket.close(sock)
    case 1n+turns:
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
          s => w => n => l =>
            Node.run.loop(turns, zero, path, depth, s, w, n, next, l)
        )

def Node.run.start(
  +a: Args,
  zero: word.U64,
  path: String,
  sock: Socket,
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
    " blocks, UDP ",
    word.U64.show(Opt.numb(opts, "--port")),
    ", explorer http://127.0.0.1:",
    word.U64.show(Opt.numb(opts, "--http")),
    "/"
  ])
  best = chain.Chain.tip(node.Node.get.chain(n))
  nonc = {word.U64{0, word.U64.lo(node.Node.get.now(n))} : word.U64}
  turns = Nat.mul(Nat.mul(65536n, 65536n), 65535n)
  n = node.Node.fill(n, best)
  depth = U32.log2(threads)
  web = {(door, Nil{}) : Node.Web()}
  last = word.U64.zero()
  do IO<U32>:
    bytes.say(line)
    Node.run.loop(turns, zero, path, depth, sock, web, n, nonc, last)
    return 0

def Node.run.http(+port: U32, door: Result<&1, &1, U32 & String, Listener>) ->
  IO(Listener):
  match door:
    case Fail{why}:
      why = String.append("cannot listen on TCP port ", U32.show(port))
      bytes.die(Listener, why)
    case Done{door}:
      IO.pure(Listener, door)

def Node.run.open(
  +a: Args,
  zero: word.U64,
  path: String,
  home: tx.Net,
  now: word.U64,
  +port: U32,
  c: chain.Chain,
  opened: Socket & net.Net
) -> IO(U32):
  match opened:
    case (sock, nets):
      +opts = Args.opts(a)
      n = node.Node.set.now(node.Node.init(home, c, nets, None{}), now)
      open = Maybe.default(&2, String, Opt.text(opts, "--open"), "")
      host = Bool.pick(String, String.eq(open, ON()), "0.0.0.0", "127.0.0.1")
      do IO<U32>:
        n : node.Node <- Node.run.peers(Args.peer(a), n)
        door : Result<&1, &1, U32 & String, Listener> <- TCP.listen(host, port)
        door : Listener <- Node.run.http(port, door)
        mine : Maybe<&2, hash.Hash> <- Node.run.mine(Opt.text(opts, "--mine"))
        Node.run.start(a, zero, path, sock, door, node.Node.set.mine(n, mine))

# The port that an option says: none is past 65,535.
def Node.run.port.of(port: Result<&2, &2, String, U32>) -> IO(U32):
  match port:
    case Fail{why}:
      bytes.die(U32, why)
    case Done{port}:
      IO.pure(U32, port)

def Node.run.port(opts: List<&2, Opt>, name: String) -> IO(U32):
  text = Maybe.default(&2, String, Opt.text(opts, name), "")
  Node.run.port.of(net.Port.read(text))

def Node.run.now(
  +a: Args,
  zero: word.U64,
  +path: String,
  +home: tx.Net,
  +now: word.U64,
  http: U32
) -> IO(U32):
  secs = word.U64.div(now, word.U64{1000, 0})
  do IO<U32>:
    c : chain.Chain <- Node.run.chain(home, path, secs)
    port : U32 <- Node.run.port(Args.opts(a), "--port")
    opened : Socket & net.Net <- net.Net.open(port)
    Node.run.open(a, zero, path, home, now, http, c, opened)

def Node.run.home(
  +a: Args, +zero: word.U64, dir: String, http: U32, home: tx.Net
) -> IO(U32):
  do IO<U32>:
    now : word.U64 <- bytes.Time.ms(zero)
    Node.run.now(a, zero, String.append(dir, "/blocks"), home, now, http)

# The start reads --http before all else, as the C's.
def Node.run.zero(+a: Args, +zero: word.U64) -> IO(U32):
  +opts = Args.opts(a)
  +dir = Maybe.default(&2, String, Opt.text(opts, "--dir"), "")
  do IO<U32>:
    http : U32 <- Node.run.port(opts, "--http")
    made : Result<&1, &1, U32 & String, U32 & (String & String)> <-
      Process.run("mkdir", [dir], "", 64, 1000)
    home : tx.Net <- Node.network(a, zero)
    Node.run.home(a, zero, dir, http, home)

# Runs a node: forever.
def Node.run(a: Args) -> IO(U32):
  do IO<U32>:
    zero : word.U64 <- bytes.Time.zero()
    Node.run.zero(a, zero)

# Wallet
# ------

# A result, or death of what it failed of.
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

# The whole file at path.
def Wallet.file(+path: String) -> IO(bytes.Bytes):
  do IO<bytes.Bytes>:
    file : Maybe<&2, bytes.Bytes> <- bytes.Bytes.load(path)
    Wallet.file.go(path, file)

# The request that asks the node for a path, or gives it a body.
def Wallet.ask.text(path: String, post: Maybe<&2, String>) -> String:
  match post:
    case None{}:
      String.concat([
        "GET ",
        path,
        " HTTP/1.1\r\nHost: node\r\nContent-Length: 0\r\n\r\n"
      ])
    case Some{+post}:
      String.concat([
        "POST ",
        path,
        " HTTP/1.1\r\nHost: node\r\nContent-Length: ",
        Nat.show(String.length(post)),
        "\r\n\r\n",
        post
      ])

# The bytes that came, joined: `got` has the last that came first.
def Wallet.ask.join(got: List<&2, List<&2, U32>>, all: List<&2, U32>) ->
  List<&2, U32>:
  match got:
    case Nil{}:
      all
    case data <> got:
      Wallet.ask.join(got, List.append(&2, U32, data, all))

def Wallet.ask.body(body: Maybe<&2, String>) -> IO(String):
  match body:
    case None{}:
      bytes.die(String, "the node said nothing")
    case Some{body}:
      IO.pure(String, body)

# After the node hung up: the body of what it said.
def Wallet.ask.end(sock: Socket, got: List<&2, List<&2, U32>>) -> IO(String):
  said = bytes.Bytes.from_list(Wallet.ask.join(got, Nil{}))
  said = String.cut(exec.Bytes.text(said))
  do IO<String>:
    Socket.close(sock)
    Wallet.ask.body(String.after(said, "\r\n\r\n"))

def Wallet.ask.more(
  got: List<&2, List<&2, U32>>,
  next: Socket -> List<&2, List<&2, U32>> -> IO(String),
  read: Socket & Result<&1, &1, U32 & String, Maybe<&1, List<&2, U32>>>
) -> IO(String):
  match read:
    case (sock, Done{Some{data}}):
      next(sock, data <> got)
    case (sock, Done{None{}}):
      Wallet.ask.end(sock, got)
    case (sock, Fail{why}):
      Wallet.ask.end(sock, got)

# Reads what the node says until it hangs up, `turns` reads at the most.
def Wallet.ask.read(turns: Nat, sock: Socket, got: List<&2, List<&2, U32>>) ->
  IO(String):
  match turns:
    case 0n:
      Wallet.ask.end(sock, got)
    case 1n+turns:
      IO.bind(
        Socket & Result<&1, &1, U32 & String, Maybe<&1, List<&2, U32>>>,
        String,
        TCP.recv_bytes(sock, 4096),
        Wallet.ask.more(got, s => g => Wallet.ask.read(turns, s, g))
      )

def Wallet.ask.sent(
  sent: Socket & Result<&1, &1, (U32 & String) & List<&2, U32>, Unit>
) -> IO(String):
  match sent:
    case (sock, Fail{why}):
      do IO<String>:
        Socket.close(sock)
        bytes.die(String, "the node hung up")
    case (sock, Done{unit}):
      Wallet.ask.read(1048576n, sock, Nil{})

def Wallet.ask.to(
  node: String, text: String, sock: Result<&1, &1, U32 & String, Socket>
) -> IO(String):
  match sock:
    case Fail{why}:
      bytes.die(String, String.append("no node answers at ", node))
    case Done{sock}:
      data = bytes.Bytes.list(bytes.Bytes.print(bytes.BNil{}, text))
      do IO<String>:
        sent : Socket & Result<&1, &1, (U32 & String) & List<&2, U32>, Unit> <-
          TCP.send_bytes(sock, data)
        Wallet.ask.sent(sent)

def Wallet.ask.go(
  +node: String,
  text: String,
  addr: Result<&2, &2, String, Maybe<&2, net.Addr>>
) -> IO(String):
  match addr:
    case Fail{why}:
      bytes.die(String, why)
    case Done{None{}}:
      bytes.die(String, String.append("no such node: ", node))
    case Done{Some{net.Addr{host, port}}}:
      host = net.Addr.host(net.Addr{host, 0})
      do IO<String>:
        sock : Result<&1, &1, U32 & String, Socket> <- TCP.connect(host, port)
        Wallet.ask.to(node, text, sock)

# Asks the node: sends an HTTP request, and returns the answer's body.
def Wallet.ask(a: Args, path: String, post: Maybe<&2, String>) -> IO(String):
  node = Opt.text(Args.opts(a), "--node")
  +node = Maybe.default(&2, String, node, "")
  Wallet.ask.go(node, Wallet.ask.text(path, post), net.Addr.read(node))

def Wallet.field.con(c: Char, r: String & String) -> String & String:
  match r:
    case (text, rest):
      (SCon{c, text}, rest)

# A number's digits, and the text after them.
def Wallet.field.digits(at: String) -> String & String:
  match at:
    case SNil{}:
      (SNil{}, SNil{})
    case SCon{+c, +t}:
      word.Bool.if(
        String & String,
        Char.is_digit(c),
        u => Wallet.field.con(c, Wallet.field.digits(t)),
        u => (SNil{}, SCon{c, t})
      )

# A string's char at an escape: the char that it stands for, and how many
# chars after the "\" are its own.
def Wallet.field.code(+t: String) -> U32 & Nat:
  u = U32.is_eq(word.String.at(t, 0n), 117)
  hex = U32.is_lt(word.Char.digit(Chr{word.String.at(t, 1n)}), 16)
  code = word.U64.numb(String.take(String.drop(t, 1n), 4n), 16)
  code = (word.U64.lo(code) .&. 255 : U32)
  Bool.pick(U32 & Nat, u && hex, (code, 5n), (word.String.at(t, 0n), 1n))

def Wallet.field.esc(rest: Nat -> String & String, code: U32 & Nat) ->
  String & String:
  match code:
    case (code, skip):
      Wallet.field.con(Chr{code}, rest(skip))

def Wallet.field.chars.if(
  +c: Char,
  +t: String,
  rest: Nat -> String & String,
  quote: Bool,
  slash: Bool
) -> String & String:
  match quote slash:
    case True{} _:
      (SNil{}, SCon{c, t})
    case False{} False{}:
      Wallet.field.con(c, rest(0n))
    case False{} True{}:
      Wallet.field.esc(rest, Wallet.field.code(t))

# A string's chars up to its end quote, with its escapes undone, and the
# text from that quote on: the first `skip` chars are passed over.
def Wallet.field.chars(at: String, skip: Nat) -> String & String:
  match at skip:
    case SNil{} _:
      (SNil{}, SNil{})
    case SCon{c, t} 1n+skip:
      Wallet.field.chars(t, skip)
    case SCon{+c, +t} 0n:
      +n = Char.to_u32(c)
      Wallet.field.chars.if(
        c,
        t,
        skip => Wallet.field.chars(t, skip),
        U32.is_eq(n, 34),
        U32.is_eq(n, 92)
      )

def Wallet.field.text(r: String & String) -> Maybe<&2, String> & String:
  match r:
    case (text, rest):
      (Some{text}, String.skip(String.skip(rest, 34), 44))

def Wallet.field.numb(r: String & String) -> Maybe<&2, String> & String:
  match r:
    case (text, rest):
      (Some{text}, String.skip(rest, 44))

# One value, a number's digits or a string, and the text after it and its
# comma: None if `at` starts with neither.
def Wallet.field.one(+at: String) -> Maybe<&2, String> & String:
  +c = word.String.at(at, 0n)
  word.Bool.if(
    Maybe<&2, String> & String,
    Char.is_digit(Chr{c}),
    u => Wallet.field.numb(Wallet.field.digits(at)),
    u => word.Bool.if(
      Maybe<&2, String> & String,
      U32.is_eq(c, 34),
      v => Wallet.field.text(Wallet.field.chars(String.drop(at, 1n), 0n)),
      v => (None{}, at)
    )
  )

def Wallet.field.next(
  one: Maybe<&2, String> & String, rest: String -> Maybe<&2, String>
) -> Maybe<&2, String>:
  match one:
    case (None{}, at):
      None{}
    case (Some{text}, at):
      rest(at)

def Wallet.field.go(nth: Nat, at: String) -> Maybe<&2, String>:
  match nth:
    case 0n:
      Pair.fst(Maybe<&2, String>, String, Wallet.field.one(at))
    case 1n+nth:
      Wallet.field.next(Wallet.field.one(at), at => Wallet.field.go(nth, at))

def Wallet.field.end(said: String, nth: Nat, at: Maybe<&2, String>) ->
  Result<&2, &2, String, Maybe<&2, String>>:
  match at:
    case None{}:
      Fail{String.append("the node said: ", said)}
    case Some{at}:
      Done{Wallet.field.go(nth, String.skip(at, 91))}

# The `nth` value of the field `name` in the JSON that the node said (a
# field that is no list has one): a number's digits, or a string with its
# escapes undone. None past a list's end.
def Wallet.field(+said: String, name: String, nth: Nat) ->
  Result<&2, &2, String, Maybe<&2, String>>:
  key = String.concat(["\"", name, "\":"])
  Wallet.field.end(said, nth, String.after(said, key))

def Wallet.said.go(said: String, text: Maybe<&2, String>) -> IO(String):
  match text:
    case None{}:
      bytes.die(String, String.append("the node said: ", said))
    case Some{text}:
      IO.pure(String, text)

# The value of a field in what the node said, or death of its lack.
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

def Wallet.read.go(+path: String, +info: String) -> IO(tx.Net & hash.Hash):
  do IO<tx.Net & hash.Hash>:
    start : String <- Wallet.said(info, "start")
    level : String <- Wallet.said(info, "level")
    level : word.U64 = word.U64.from_u32(word.U64.lo(word.U64.numb(level, 10)))
    file : Maybe<&2, bytes.Bytes> <- bytes.Bytes.load(path)
    Wallet.read.end(tx.Net{word.U64.numb(start, 10), level}, path, file)

# The secret in a wallet's file: 64 hex digits. A file that is not there
# is made, of 32 bytes from the system. The node says which network the
# wallet is on: its secrets are of that network alone.
def Wallet.read(a: Args, path: String) -> IO(tx.Net & hash.Hash):
  do IO<tx.Net & hash.Hash>:
    info : String <- Wallet.ask(a, "/info", None{})
    Wallet.read.go(path, info)

# The n-th secret of a wallet on its network: each signs one Tx. The
# network is in it, so that one file never signs twice with one secret
# on two networks: there it is two accounts.
def Wallet.nth(net: tx.Net, wallet: hash.Hash, n: word.U64) -> hash.Hash:
  match net:
    case tx.Net{start, level}:
      b = hash.Bytes.push_hash(bytes.BNil{}, wallet)
      b = bytes.Bytes.push_u64(b, start)
      b = bytes.Bytes.push_u64(b, level)
      hash.Hash.of(bytes.Bytes.push_u64(b, n))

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

# The size that a Tx of this body asks for: its bytes and its cells', or
# --size. Fails if no block can hold the Tx: the wallet alone says so, as
# it alone has the Tx.
def Wallet.size(+a: Args, body: String) -> Result<&2, &2, String, word.U64>:
  bytes = Nat.add(tx.TX_BYTES(), String.length(body))
  +bytes = word.U64.from_nat(bytes)
  +size = Opt.numb(Args.opts(a), "--size")
  cells = word.U64.mul(word.U64{16, 0}, Args.cells(a))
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

def Wallet.send.said(+said: String) -> IO(U32):
  do IO<U32>:
    ok : String <- Wallet.said(said, "ok")
    why : String <- Wallet.said(said, "why")
    Wallet.send.end(said, why, U32.is_eq(word.String.at(ok, 0n), 49))

def Wallet.send.wrote(a: Args, sent: String, hex: String, ok: Bool) ->
  IO(U32):
  match ok:
    case False{}:
      why = String.concat(["cannot write ", sent, ": nothing was sent"])
      bytes.die(U32, why)
    case True{}:
      do IO<U32>:
        said : String <- Wallet.ask(a, "/tx", Some{hex})
        Wallet.send.said(said)

# Writes the new line of the wallet's file, then gives the Tx to the
# node. `kept` is the file's text if its last line did not end: that line
# goes, and the file is written whole (the C cuts it there and adds to
# it, the same bytes); else the line is added.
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

# A Tx of a body, signed with the wallet's secret `nth`: None if no salt
# is found.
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

def Wallet.kept.if(
  +a: Args, hex: String, rest: Unit -> IO(Unit), kept: Bool
) -> IO(Unit):
  match kept:
    case False{}:
      rest(Unit{})
    case True{}:
      do IO<Unit>:
        said : String <- Wallet.ask(a, "/tx", Some{String.drop(hex, 1n)})
        rest(Unit{})

def Wallet.kept.one(
  a: Args, seen: word.U64, rest: Unit -> IO(Unit), line: word.U64 & String
) -> IO(Unit):
  match line:
    case (was, +hex):
      later = Bool.not(word.U64.is_lt(was, seen))
      kept = later && U32.is_eq(word.String.at(hex, 0n), 32)
      Wallet.kept.if(a, hex, rest, kept)

# Gives to the node again each Tx that the wallet kept, of a secret that
# no block has seen: the lines "number hex" of its file whose number is
# `seen` or more.
def Wallet.kept(lines: List<&2, String>, +a: Args, +seen: word.U64) ->
  IO(Unit):
  match lines:
    case Nil{}:
      IO.pure(Unit, Unit{})
    case line <> lines:
      Wallet.kept.one(
        a,
        seen,
        u => Wallet.kept(lines, a, seen),
        word.U64.read(line, 10)
      )

def Wallet.kept.con(line: String, r: List<&2, String> & Bool) ->
  List<&2, String> & Bool:
  match r:
    case (lines, cut):
      (line <> lines, cut)

# The lines that end, and whether the text goes on after the last of them.
def Wallet.kept.whole(lines: List<&2, String>) -> List<&2, String> & Bool:
  match lines:
    case Nil{}:
      (Nil{}, False{})
    case last <> Nil{}:
      (Nil{}, Bool.not(String.is_empty(last)))
    case line <> lines:
      Wallet.kept.con(line, Wallet.kept.whole(lines))

# The lines of the wallet's file, and whether it has a last line that does
# not end: such a line was cut as it was written, and is none.
def Wallet.kept.lines(old: Maybe<&2, bytes.Bytes>) -> List<&2, String> & Bool:
  match old:
    case None{}:
      (Nil{}, False{})
    case Some{old}:
      text = String.cut(exec.Bytes.text(old))
      Wallet.kept.whole(String.split(text, '\n'))

# The text of lines, each with its end.
def Lines.text(lines: List<&2, String>) -> String:
  match lines:
    case Nil{}:
      ""
    case line <> lines:
      String.concat([line, "\n", Lines.text(lines)])

# The number of the secret after the last kept Tx's: 0 if none is kept.
def Wallet.kept.next(last: Maybe<&2, String>) -> word.U64:
  match last:
    case None{}:
      word.U64.zero()
    case Some{line}:
      word.U64.add(word.U64.numb(line, 10), word.U64{1, 0})

# How many signatures the chain has seen of a wallet: the number of the
# secret whose key is the account's, looked for from `nth` down, then up
# from it (n is the one tried). None if it comes to 2^20.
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
      one = word.U64.from_u32(1)
      down = Bool.pick(
        word.U64,
        word.U64.is_zero(n),
        word.U64.add(nth, word.U64.from_u32(1)),
        word.U64.sub(n, word.U64.from_u32(1))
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

def Wallet.send.entry(
  a: Args,
  body: String,
  path: String,
  net: tx.Net,
  wallet: hash.Hash,
  addr: hash.Hash,
  +entry: String
) -> IO(U32):
  do IO<U32>:
    kind : String <- Wallet.said(entry, "kind")
    account : Bool = String.eq(kind, "account")
    Wallet.send.kind(a, body, path, net, wallet, addr, entry, account)

def Wallet.send.read(
  +a: Args, body: String, path: String, read: tx.Net & hash.Hash
) -> IO(U32):
  match read:
    case (+net, +wallet):
      +addr = sign.Sign.key(Wallet.nth(net, wallet, word.U64.zero()))
      ask = String.append("/entry/", hash.Hash.text(addr))
      do IO<U32>:
        entry : String <- Wallet.ask(a, ask, None{})
        Wallet.send.entry(a, body, path, net, wallet, addr, entry)

# Signs a Tx of this body with the wallet's next secret, gives it to the
# node, and prints what became of it: 0 if it joined the node's pool. A
# secret signs once, and no block is final: so the wallet keeps for ever,
# in FILE.START.LEVEL.sent (its network's own), each Tx it signed after
# the number of its secret. The account's key on the chain says which
# secrets a block has seen: each kept Tx of a later one is given to the
# node again, never signed anew, and the new Tx takes the secret after
# the last kept one's: the key is looked for from that one down, then up.
# A last line that does not end is none: the next takes its place.
def Wallet.send(+a: Args, body: String) -> IO(U32):
  path = Opt.text(Args.opts(a), "--wallet")
  +path = Maybe.default(&2, String, path, "")
  do IO<U32>:
    read : tx.Net & hash.Hash <- Wallet.read(a, path)
    Wallet.send.read(a, body, path, read)

# The cells that a payment to an entry of this kind may add to the state:
# none to an account, a new account's where there is none, any call's to
# a contract.
def Wallet.room.of(a: Args, +kind: String) -> word.U64:
  user = word.U64.from_nat(state.SIZE_USER())
  cells = Bool.pick(word.U64, String.eq(kind, "none"), user, Args.cells(a))
  Bool.pick(word.U64, String.eq(kind, "account"), word.U64.zero(), cells)

# The cells that a payment to this address may add to the state.
def Wallet.room(+a: Args, hex: String) -> IO(word.U64):
  do IO<word.U64>:
    entry : String <-
      Wallet.ask(a, String.append("/entry/", String.take(hex, 64n)), None{})
    kind : String <- Wallet.said(entry, "kind")
    return Wallet.room.of(a, kind)

# The units of the digits after a number's dot, each worth a tenth of
# the one before, while `place` is over a unit: the units, and the text
# after those digits.
def Wallet.units.go(text: String, +units: word.U64, +place: word.U64) ->
  word.U64 & String:
  match text:
    case SNil{}:
      (units, SNil{})
    case SCon{+c, +t}:
      +next = word.U64.div(place, word.U64{10, 0})
      d = word.U64.from_u32((Char.to_u32(c) - 48 : U32))
      more = word.U64.add(units, word.U64.mul(d, next))
      on = Char.is_digit(c) && word.U64.is_lt(word.U64{1, 0}, place)
      word.Bool.if(
        word.U64 & String,
        on,
        u => Wallet.units.go(t, more, next),
        u => (units, SCon{c, t})
      )

def Wallet.units.end(+ki: String, +whole: word.U64, r: word.U64 & String) ->
  Result<&2, &2, String, word.U64>:
  match r:
    case (units, rest):
      most = word.U64.div(word.U64.not(word.U64.zero()), block.KI())
      digit = Char.is_digit(Chr{word.String.at(ki, 0n)})
      ok = digit && word.U64.is_lt(whole, most) && String.is_empty(rest)
      why = String.append("not a number of Ki: ", ki)
      Bool.pick(Result<&2, &2, String, word.U64>, ok, Done{units}, Fail{why})

def Wallet.units.dot(+ki: String, r: word.U64 & String) ->
  Result<&2, &2, String, word.U64>:
  match r:
    case (+whole, +dot):
      +point = U32.is_eq(word.String.at(dot, 0n), 46)
      skip = point && Char.is_digit(Chr{word.String.at(dot, 1n)})
      dot = Bool.pick(String, skip, String.drop(dot, 1n), dot)
      units = word.U64.mul(whole, block.KI())
      Wallet.units.end(ki, whole, Wallet.units.go(dot, units, block.KI()))

# A number of Ki, as "12" or "0.5", in units. Fails unless the text is
# all of one, with 6 decimals at most, under 2^64 units: a payment is
# signed once, so a text that reads as another number must not be sent.
def Wallet.units(+ki: String) -> Result<&2, &2, String, word.U64>:
  Wallet.units.dot(ki, word.U64.read(ki, 10))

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

# An address as a program writes it: its four numbers.
def Wallet.addr(+hex: String) -> Result<&2, &2, String, String>:
  Wallet.addr.go(hex, hash.Hash.read(hex))

def Wallet.data.numbs.of(+text: String, addr: Maybe<&2, hash.Hash>) ->
  Result<&2, &2, String, List<&2, word.U64>>:
  match addr:
    case None{}:
      Result.map(
        &2, &2, String, word.U64, List<&2, word.U64>,
        n => [n],
        Numb.read(text, True{})
      )
    case Some{hash.Hash{a, b, c, d}}:
      Done{[a, b, c, d]}

# The numbers of words: a word of 64 hex digits is an address, its four.
# Fails at the first word that is neither.
def Wallet.data.numbs(words: List<&2, String>) ->
  Result<&2, &2, String, List<&2, word.U64>>:
  match words:
    case Nil{}:
      Done{Nil{}}
    case +w <> words:
      Result.bind(
        &2, &2, String, List<&2, word.U64>, List<&2, word.U64>,
        Wallet.data.numbs.of(w, hash.Hash.read(w)),
        numbs => Result.map(
          &2, &2, String, List<&2, word.U64>, List<&2, word.U64>,
          rest => List.append(&2, word.U64, numbs, rest),
          Wallet.data.numbs(words)
        )
      )

def Wallet.data.go(numbs: List<&2, word.U64>) -> String:
  match numbs:
    case Nil{}:
      "-$"
    case n <> numbs:
      String.concat(["+(", word.U64.show(n), ", ", Wallet.data.go(numbs), ")"])

# The words from `from` on as a list of numbers. A word of 64 hex digits
# is an address: its four numbers.
def Wallet.data(a: Args, from: Nat) -> Result<&2, &2, String, String>:
  words = List.drop(&2, String, Args.word(a), from)
  Result.map(
    &2, &2, String, List<&2, word.U64>, String,
    numbs => Wallet.data.go(numbs),
    Wallet.data.numbs(words)
  )

def Wallet.check.name(
  name: Maybe<&2, String>, +from: word.U64, rest: word.U64 -> IO(Bool)
) -> IO(Bool):
  match name:
    case None{}:
      IO.pure(Bool, True{})
    case Some{name}:
      do IO<Bool>:
        bytes.say(String.concat(["@", word.U64.show(from), " ", name]))
        rest(word.U64.add(from, word.U64{1, 0}))

# Prints the names of what the node said from the i-th on, each with its
# number, `turns` of them at the most.
def Wallet.check.names(turns: Nat, +said: String, from: word.U64, +i: Nat) ->
  IO(Bool):
  match turns:
    case 0n:
      IO.pure(Bool, True{})
    case 1n+turns:
      do IO<Bool>:
        name : Maybe<&2, String> <-
          Wallet.must(Maybe<&2, String>, Wallet.field(said, "names", i))
        Wallet.check.name(
          name,
          from,
          from => Wallet.check.names(turns, said, from, 1n+i)
        )

def Wallet.check.ok(+said: String, from: word.U64, ok: Bool) -> IO(Bool):
  match ok:
    case False{}:
      do IO<Bool>:
        why : String <- Wallet.said(said, "why")
        bytes.say(String.append("refused: ", why))
        return False{}
    case True{}:
      Wallet.check.names(65536n, said, from, 0n)

def Wallet.check.go(+said: String) -> IO(Maybe<&2, word.U64>):
  do IO<Maybe<&2, word.U64>>:
    cells : String <- Wallet.said(said, "cells")
    from : String <- Wallet.said(said, "from")
    ok : String <- Wallet.said(said, "ok")
    ok : Bool = U32.is_eq(word.String.at(ok, 0n), 49)
    ok : Bool <- Wallet.check.ok(said, word.U64.numb(from, 10), ok)
    cells : word.U64 = word.U64.numb(cells, 10)
    return Bool.pick(Maybe<&2, word.U64>, ok, Some{cells}, None{})

# Asks the node which numbers the Book would give a file's definitions
# now, and prints each with its name: the cells that its Defn pays; or
# None if the Book would refuse the file (and why is printed).
def Wallet.check(a: Args, text: String) -> IO(Maybe<&2, word.U64>):
  do IO<Maybe<&2, word.U64>>:
    said : String <- Wallet.ask(a, "/check", Some{text})
    Wallet.check.go(said)

# The body that does one action, then is Done.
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

# A file's numbers, 8 bytes each, as a list: zeros after its end.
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

# A command line's words, each a text of its bytes.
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
      addr = sign.Sign.key(Wallet.nth(net, wallet, word.U64.zero()))
      do IO<U32>:
        bytes.say(hash.Hash.text(addr))
        return 0

# kindelia key [FILE]
def Main.key(+a: Args) -> IO(U32):
  path = Opt.text(Args.opts(a), "--wallet")
  path = Maybe.default(&2, String, path, "")
  path = Maybe.default(&2, String, List.head(&2, String, Args.word(a)), path)
  do IO<U32>:
    read : tx.Net & hash.Hash <- Wallet.read(a, path)
    Main.key.end(read)

# The cells that a send or a call asks: a send's are those that its
# address needs, and no more.
def Main.call.room(+a: Args, send: Bool) -> IO(word.U64):
  match send:
    case False{}:
      do IO<word.U64>:
        return Args.cells(a)
    case True{}:
      Wallet.room(a, Args.at(a, 0n))

# kindelia send TO KI, kindelia call ADDR KI [NUMBER]..: a send is a
# call with no number.
def Main.call(+a: Args, send: Bool) -> IO(U32):
  do IO<U32>:
    addr : String <- Wallet.must(String, Wallet.addr(Args.at(a, 0n)))
    coin : word.U64 <- Wallet.must(word.U64, Wallet.units(Args.at(a, 1n)))
    data : String <- Wallet.must(String, Wallet.data(a, 2n))
    actn : String = Actn.send(addr, coin, data)
    cells : word.U64 <- Main.call.room(a, send)
    Wallet.send(Args.ask(a, cells, Args.work(a)), Wallet.body(actn))

# The word i of a command, as a number that a program writes.
def Main.make.numb(a: Args, i: Nat) -> IO(word.U64):
  Wallet.must(word.U64, Numb.read(Args.at(a, i), True{}))

def Main.make.send(
  a: Args, key: hash.Hash, main: word.U64, init: word.U64, +salt: word.U64,
  data: String
) -> IO(U32):
  addr = hash.Hash.with(key, salt)
  actn = Actn.inst(main, init, salt, data)
  do IO<U32>:
    bytes.say(String.append("contract ", hash.Hash.text(addr)))
    Wallet.send(a, Wallet.body(actn))

def Main.make.end(+a: Args, read: tx.Net & hash.Hash) -> IO(U32):
  match read:
    case (net, wallet):
      key = sign.Sign.key(Wallet.nth(net, wallet, word.U64.zero()))
      do IO<U32>:
        main : word.U64 <- Main.make.numb(a, 0n)
        init : word.U64 <- Main.make.numb(a, 1n)
        salt : word.U64 <- Main.make.numb(a, 2n)
        data : String <- Wallet.must(String, Wallet.data(a, 3n))
        Main.make.send(a, key, main, init, salt, data)

# kindelia make MAIN INIT SALT [NUMBER]..
def Main.make(+a: Args) -> IO(U32):
  path = Opt.text(Args.opts(a), "--wallet")
  path = Maybe.default(&2, String, path, "")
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

# A Defn pays cells for its file's numbers, definitions and types. A key
# signs once, and a file that is refused costs its fee: so the node is
# asked first, which also says the cells, and nothing is signed if it
# would refuse; but not for a file whose bytes alone no block can hold.
def Main.deploy.go(+a: Args, +file: bytes.Bytes) -> IO(U32):
  +numbers = Nat.div(Nat.add(bytes.Bytes.size(file), 7n), 8n)
  each = Nat.mul(8n, nanobend.REACH_BYTE())
  work = Nat.mul(2n, nanobend.REACH_WORK())
  work = Nat.add(work, Nat.mul(numbers, each))
  +work = word.Nat.u64(work)
  +asks = Args.work(a)
  +work = Bool.pick(word.U64, word.U64.is_lt(work, asks), asks, work)
  +body = Wallet.body(Actn.defn(numbers, file))
  text = String.cut(exec.Bytes.text(file))
  bare = Args.ask(a, word.U64.zero(), work)
  do IO<U32>:
    size : word.U64 <- Wallet.must(word.U64, Wallet.size(bare, body))
    cells : Maybe<&2, word.U64> <- Wallet.check(a, text)
    Main.deploy.end(a, work, body, cells)

# kindelia deploy FILE.nb
def Main.deploy(+a: Args) -> IO(U32):
  do IO<U32>:
    file : bytes.Bytes <- Wallet.file(Args.at(a, 0n))
    Main.deploy.go(a, file)

# kindelia run FILE.nb
def Main.run(+a: Args) -> IO(U32):
  do IO<U32>:
    file : bytes.Bytes <- Wallet.file(Args.at(a, 0n))
    Wallet.send(a, String.cut(exec.Bytes.text(file)))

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

# The number of a verb, in USAGE's order: 7 if it is none.
def Main.code(verb: String) -> Nat:
  Main.code.go(Main.verbs(), verb)

# Whether a verb takes this many words.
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
