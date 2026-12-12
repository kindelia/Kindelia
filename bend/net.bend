# Net
# ===
#
# How nodes talk: messages over TCP, one stream a peer, each `kind 1 |
# size 4 | bytes` (SPEC 10). None of this is the chain's rule.
#
#   packet = kind 1 | name 4 | index 1 | count 1 | up to 1,017 bytes
#
# A message of `count` packets is whole when all have come; `name` tells
# one sender's messages apart. A packet lost is a message lost: what
# matters is asked again (a node says its best block every second).
#
# A question ('n', 'g') has one answer, one message ('d', 'a'), and a peer
# is asked one at a time. A message of more packets takes one of its
# peer's own 8 parts, that peer's least lately seen put out: no peer's
# packets put out another's, and they land in any order. A told block
# that is put out is fetched by the next question. A message of one
# packet takes no part; only a peer's take one.
#
#   'h' hello   start 8 | level 8 | mine 8 | yours 8 | ask 8
#   'p' tip     hash 32                    my best block
#   'n' next    hashes                     send me the heads of your line
#                                          after the first of these that
#                                          it holds
#   'd' heads   up to 256 heads
#   'g' get     hashes                     send me its blocks after that
#                                          one, or its heads if that one
#                                          is not the first
#   'a' blocks  blocks, each after its size (8)
#   'b' block   a block's bytes
#   't' tx      a transaction's bytes
#
# A packet says where it came from, and that can be a lie: a node that
# answered anyone would send its blocks to whoever a liar named. So a node
# hears only its peers, and a peer is an address that proved it reads what
# is sent to it: each node has a token for each address (a hash of the
# address under a secret of its own), says it in its hello (`mine`), and
# takes as a peer the address whose hello says it back (`yours`). A hello
# that does not is answered with a hello, never with more than it sent.
#
# Here a Net has no socket: a socket is a handle, which only an effect
# takes and gives back, and the node's loop holds it. In its place a Net
# has the packets that it was told to send (sent, the last first), and
# Net.recv is given a packet that came. The loop's side is Net.open (the
# C's net_init: the socket bound, the secret drawn), Net.post, which
# sends the packets that Net.flush hands it, and Net.take, which takes
# one packet off the socket or waits some ms for one. Base's socket has
# the system's own room: the C asks for 4 MB each way. The clock is the
# loop's too: `now` is what it read, in ms. An Addr is read from numbers
# alone ("10.0.0.1:42000"): Base looks no name up. A port is its text's
# first digits: the C's takes spaces and a sign before them. A peer is
# given as it is, not where it is: one that was changed is put back
# (Net.put, which has no twin). A message's kind is a Char. The bytes of
# a message that is still coming are zeros where nothing was written yet.
# A packet's name is written the low byte first, as the machines that run
# the C hold it.

import Base
import ./word.bend as word
import ./bytes.bend as bytes
import ./hash.bend as hash

# Types
# -----

# An IPv4 address, its four bytes as one number, the first the lowest,
# and a port.
type Addr is Data:
  Addr{host: U32, port: U32}

# A peer given by hand is never forgotten. Of its parts, the least lately seen
# goes for one more: no peer's packets put out another's. Its walk (Node): the
# heads it showed after the block of the tree at `base`, how many of them the
# tree has, its line's length, time and summed difficulty up to the last,
# whether its last answer of heads was full; and, of a line longer than a walk,
# its marks, the one the walk must end at, and what the line was proved to be
# worth (0: not yet); and the tip it told last. The blocks of its answer that
# wait to be taken, one a turn (`blocks`, each its size and bytes), and, once
# that answer came whole, the tree's size then (`tree`).
type Peer is Data:
  Peer{
    addr: Addr,
    seen: word.U64,
    fixed: Bool,
    known: Bool,
    name: word.U64,
    sought: Bool,
    waits: bytes.Bytes,
    blocks: bytes.Bytes,
    tree: Maybe<&2, U32>,
    asked: word.U64,
    came: List<&2, Chunk>,
    line: word.Tab<hash.Hash>,
    size: U32,
    took: U32,
    base: U32,
    high: word.U64,
    time: word.U64,
    work: word.U128,
    open: Bool,
    marks: word.Tab<hash.Hash>,
    full: U32,
    mark: U32,
    goal: word.U128,
    tip: hash.Hash
  }

# `seen` counts the packets put in parts. `owed`: the bytes of blocks that a
# place, or one share of the IPs past the places, may still be sent, as of
# `paid` (ms): a table of 128 counts, a place's by its number, a share's by 64
# and its own.
type Net is Data:
  Net{
    sent: List<&2, Sent>,
    port: U32,
    secret: hash.Hash,
    peers: List<&2, Peer>,
    seen: word.U64,
    owed: word.Tab<word.U64>,
    paid: word.Tab<word.U64>
  }

# What a node leaves its loop to do on the wire: a message's bytes to send to
# addr's stream, or that stream to close.
# A message's bytes that lie in the blocks file: `many` from `at`, then `tail`.
type Piece is Data:
  Piece{at: word.U64, many: U32, tail: bytes.Bytes}

# What a node sends, which its loop puts out: a message, its bytes at hand or
# read from the blocks file when it goes (Read: a frame's head, then pieces);
# or a stream to close.
type Sent is Data:
  Sent{addr: Addr, data: bytes.Bytes}
  Read{addr: Addr, head: bytes.Bytes, pieces: List<&2, Piece>}
  Shut{addr: Addr}

# A peer's stream: the address that names it (one taken: 0 and the wire's
# count of streams taken, until its hello names its port), and its socket,
# with what waits to go to it.
type Stream is Type:
  Stream{addr: Addr, sock: Socket, out: List<&2, U32>}

# The door that takes streams, the open streams, and the count of those taken.
type Wire is Type:
  Wire{door: Listener, open: List<&1, Stream>, taken: U32}

# A message that came: its kind and bytes.
type Came is Data:
  Came{kind: Char, data: bytes.Bytes}

# A read of a stream: its bytes and their count. A stream's bytes that make no
# whole message yet are its reads, the last first: a read joins them without
# copying them, and they are joined once, when a message is whole.
type Chunk is Data:
  Chunk{size: Nat, data: bytes.Bytes}

# Constants
# ---------

# A peer that said nothing for this long (ms) is not spoken to.
def QUIET() -> word.U64:
  word.U64{30000, 0}

# Net
# ---

# The most bytes of a message: a bigger one ends its stream (SPEC 10).
def MESSAGE_MOST() -> Nat:
  1048576n

# A message to addr's stream: its kind 1, its size 4 (the low byte first),
# its bytes.
def Net.send(net: Net, addr: Addr, kind: Char, +data: bytes.Bytes) -> Net:
  match net:
    case Net{sent, name, secret, peers, seen, owed, paid}:
      size = U32.from_nat(bytes.Bytes.size(data))
      head = bytes.Bytes.from_vec(4n, word.U32.bytes(size))
      k = word.Byte.from_u32(Char.to_u32(kind))
      frame = {bytes.BCon{k, bytes.Bytes.push(head, data)} : bytes.Bytes}
      Net{Sent{addr, frame} <> sent, name, secret, peers, seen, owed, paid}

# A message to addr's stream whose bytes lie in the blocks file, `size` of
# them: they are read as it goes (Read).
def Net.read(
  net: Net, addr: Addr, kind: Char, +size: Nat, pieces: List<&2, Piece>
) -> Net:
  match net:
    case Net{sent, name, secret, peers, seen, owed, paid}:
      head = bytes.Bytes.from_vec(4n, word.U32.bytes(U32.from_nat(size)))
      k = word.Byte.from_u32(Char.to_u32(kind))
      frame = {bytes.BCon{k, head} : bytes.Bytes}
      Net{Read{addr, frame, pieces} <> sent, name, secret, peers, seen, owed, paid}

# addr's stream is closed.
def Net.shut(net: Net, addr: Addr) -> Net:
  match net:
    case Net{sent, name, secret, peers, seen, owed, paid}:
      Net{Shut{addr} <> sent, name, secret, peers, seen, owed, paid}

def Frames.size(b: bytes.Bytes) -> Nat:
  U32.to_nat(word.U32.from_bytes(bytes.Bytes.vec(4n, bytes.Bytes.drop(1n, b))))

def Frames.kind(b: bytes.Bytes) -> Char:
  match b:
    case bytes.BCon{h, t}:
      Chr{word.Byte.to_u32(h)}
    case bytes.BNil{}:
      Chr{0}

# The whole messages at the front of `came`, the first first, and the bytes
# after them; `bad` if one is too big (its stream ends).
def Frames.cut(gas: Nat, +came: bytes.Bytes, +got: List<&2, Came>) ->
  (bytes.Bytes & List<&2, Came>) & Bool:
  match gas:
    case 0n:
      ((came, List.reverse(&2, Came, got)), False{})
    case 1n+g:
      +head = bytes.Bytes.has(5n, came)
      +size = Bool.pick(Nat, head, Frames.size(came), 0n)
      +big = Nat.is_ge(size, MESSAGE_MOST())
      +whole = head && Bool.not(big) && bytes.Bytes.has(Nat.add(5n, size), came)
      word.Bool.if(
        (bytes.Bytes & List<&2, Came>) & Bool,
        whole,
        u => Frames.cut(
          g,
          bytes.Bytes.drop(Nat.add(5n, size), came),
          Came{Frames.kind(came), bytes.Bytes.take(size, bytes.Bytes.drop(5n, came))} <> got
        ),
        u => ((came, List.reverse(&2, Came, got)), big)
      )

def Addr.same(x: Addr, y: Addr) -> Bool:
  match x y:
    case Addr{a, b} Addr{c, d}:
      U32.is_eq(a, c) && U32.is_eq(b, d)

def Port.read.go(text: String, +n: U32) -> U32:
  match text:
    case SNil{}:
      n
    case SCon{+c, t}:
      +m = (n * 10 + (Char.to_u32(c) - 48 : U32) : U32)
      m = Bool.pick(U32, U32.is_lt(m, 65536), m, 65536)
      word.Bool.if(U32, Char.is_digit(c), u => Port.read.go(t, m), u => n)

# No port is past 65,535. The C dies there: who calls this dies of what it
# gives.
def Port.read(+text: String) -> Result<&2, &2, String, U32>:
  +port = Port.read.go(text, 0)
  why = String.append("no such port: ", text)
  Bool.pick(
    Result<&2, &2, String, U32>, U32.is_lt(port, 65536), Done{port}, Fail{why}
  )

def Addr.read.numb(n: Maybe<&2, U32>) -> U32:
  match n:
    case None{}:
      256
    case Some{n}:
      n

def Addr.read.host(numbs: List<&2, String>) -> Maybe<&2, U32>:
  match numbs:
    case a <> b <> c <> d <> Nil{}:
      +a = Addr.read.numb(U32.read(a))
      +b = Addr.read.numb(U32.read(b))
      +c = Addr.read.numb(U32.read(c))
      +d = Addr.read.numb(U32.read(d))
      small = U32.is_lt((a .|. b .|. c .|. d : U32), 256)
      b = (b << 8n : U32)
      c = (c << 16n : U32)
      d = (d << 24n : U32)
      host = (a .|. b .|. c .|. d : U32)
      Bool.pick(Maybe<&2, U32>, small, Some{host}, None{})
    case _:
      None{}

def Addr.read.end(
  host: Maybe<&2, U32>, port: Result<&2, &2, String, U32>
) -> Result<&2, &2, String, Maybe<&2, Addr>>:
  match host port:
    case None{} _:
      Done{None{}}
    case Some{host} Fail{why}:
      Fail{why}
    case Some{host} Done{port}:
      Done{Some{Addr{host, port}}}

def Addr.read.go(parts: List<&2, String>) ->
  Result<&2, &2, String, Maybe<&2, Addr>>:
  match parts:
    case host <> port <> Nil{}:
      host = Addr.read.host(String.split(host, '.'))
      Addr.read.end(host, Port.read(port))
    case _:
      Done{None{}}

# "host:port", an IPv4 address of four numbers: None if it is none; what the C
# dies of if its port is none.
def Addr.read(text: String) -> Result<&2, &2, String, Maybe<&2, Addr>>:
  Addr.read.go(String.split(text, ':'))

def Addr.host(addr: Addr) -> String:
  match addr:
    case Addr{+host, port}:
      a = U32.show((host .&. 255 : U32))
      b = U32.show(((host >> 8n : U32) .&. 255 : U32))
      c = U32.show(((host >> 16n : U32) .&. 255 : U32))
      d = U32.show((host >> 24n : U32))
      String.join([a, b, c, d], ".")

def Net.init(secret: hash.Hash, port: U32) -> Net:
  Net{Nil{}, port, secret, Nil{}, word.U64.zero(), word.Tip{}, word.Tip{}}

# This node's name, drawn at its start (its secret's first number), and the
# port that it takes streams on.
def Net.me(net: Net) -> word.U64:
  match net:
    case Net{sent, port, secret, peers, seen, owed, paid}:
      hash.Hash.numb(secret, 0n)

def Net.port(net: Net) -> U32:
  match net:
    case Net{sent, port, secret, peers, seen, owed, paid}:
      port

def Peer.name(p: Peer) -> word.U64:
  match p:
    case Peer{_, _, _, _, name, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _}:
      name

def Peer.addr(p: Peer) -> Addr:
  match p:
    case Peer{a, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _}:
      a

def Net.find.go(peers: List<&2, Peer>, +addr: Addr) -> Maybe<&2, Peer>:
  match peers:
    case Nil{}:
      None{}
    case +p <> peers:
      word.Bool.if(
        Maybe<&2, Peer>,
        Addr.same(Peer.addr(p), addr),
        u => Some{p},
        u => Net.find.go(peers, addr)
      )

def Net.place.go(peers: List<&2, Peer>, +addr: Addr, +i: U32) ->
  Maybe<&2, U32>:
  match peers:
    case Nil{}:
      None{}
    case p <> peers:
      word.Bool.if(
        Maybe<&2, U32>,
        Addr.same(Peer.addr(p), addr),
        u => Some{i},
        u => Net.place.go(peers, addr, (i + 1 : U32))
      )

# The peer's place, from 0: where the C has it among the 64 (`p - net->peers`).
def Net.place(net: Net, addr: Addr) -> Maybe<&2, U32>:
  match net:
    case Net{sent, name, secret, peers, seen, owed, paid}:
      Net.place.go(peers, addr, 0)

def Net.find(net: Net, addr: Addr) -> Maybe<&2, Peer>:
  match net:
    case Net{sent, name, secret, peers, seen, owed, paid}:
      Net.find.go(peers, addr)

def Net.put.go(peers: List<&2, Peer>, +peer: Peer) -> List<&2, Peer>:
  match peers:
    case Nil{}:
      Nil{}
    case +p <> peers:
      same = Addr.same(Peer.addr(p), Peer.addr(peer))
      Bool.pick(Peer, same, peer, p) <> Net.put.go(peers, peer)

def Net.flush(net: Net) -> Net & List<&2, Sent>:
  match net:
    case Net{sent, name, secret, peers, seen, owed, paid}:
      (
        Net{Nil{}, name, secret, peers, seen, owed, paid},
        List.reverse(&2, Sent, sent)
      )

def Net.put(net: Net, peer: Peer) -> Net:
  match net:
    case Net{sent, name, secret, peers, seen, owed, paid}:
      Net{sent, name, secret, Net.put.go(peers, peer), seen, owed, paid}

def Peer.spoke(p: Peer, now: word.U64, hand: Bool) -> Peer:
  match p:
    case Peer{
      addr, seen, fixed, known, token, sought, waits, blocks, tree, asked, parts, line, size,
      took, base, high, time, work, open, marks, full, mark, goal, tip
    }:
      Peer{
        addr, now, fixed || hand, known, token, sought, waits, blocks, tree, asked, parts,
        line, size, took, base, high, time, work, open, marks, full, mark, goal, tip
      }

def Peer.new(addr: Addr, now: word.U64, fixed: Bool) -> Peer:
  +none = {word.U128{word.U64.zero(), word.U64.zero()} : word.U128}
  Peer{
    addr,
    now,
    fixed,
    False{},
    word.U64.zero(),
    False{},
    bytes.BNil{}, bytes.BNil{}, None{},
    word.U64.zero(),
    Nil{},
    word.Tip{},
    0,
    0,
    0,
    word.U64.zero(),
    word.U64.zero(),
    none,
    False{},
    word.Tip{},
    0,
    0,
    none,
    hash.Hash.zero()
  }

# A peer may lose its place if it was not given by hand and said nothing for
# QUIET.
def Peer.gone(p: Peer, now: word.U64) -> Bool:
  match p:
    case Peer{_, s, f, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _}:
      quiet = Bool.not(word.U64.is_lt(word.U64.sub(now, s), QUIET()))
      Bool.not(f) && quiet

def Net.peer.new.con(p: Peer, rest: Maybe<&2, List<&2, Peer>>) ->
  Maybe<&2, List<&2, Peer>>:
  match rest:
    case None{}:
      None{}
    case Some{peers}:
      Some{p <> peers}

def Net.peer.new.if(
  p: Peer,
  peers: List<&2, Peer>,
  new: Peer,
  rest: Unit -> Maybe<&2, List<&2, Peer>>,
  gone: Bool
) -> Maybe<&2, List<&2, Peer>>:
  match gone:
    case True{}:
      Some{new <> peers}
    case False{}:
      Net.peer.new.con(p, rest(Unit{}))

def Net.peer.new(
  peers: List<&2, Peer>, +now: word.U64, +new: Peer, +room: Nat
) -> Maybe<&2, List<&2, Peer>>:
  match peers room:
    case Nil{} 0n:
      None{}
    case Nil{} room:
      Some{[new]}
    case +p <> +peers room:
      Net.peer.new.if(
        p,
        peers,
        new,
        u => Net.peer.new(peers, now, new, Nat.sub(room, 1n)),
        Peer.gone(p, now)
      )

def Net.peer.end(net: Net, new: Peer, peers: Maybe<&2, List<&2, Peer>>) ->
  Net & Maybe<&2, Peer>:
  match net peers:
    case net None{}:
      (net, None{})
    case Net{sent, name, secret, _, seen, owed, paid} Some{peers}:
      (Net{sent, name, secret, peers, seen, owed, paid}, Some{new})

def Net.peer.go(
  +net: Net, +now: word.U64, addr: Addr, fixed: Bool, found: Maybe<&2, Peer>
) -> Net & Maybe<&2, Peer>:
  match net found:
    case net Some{p}:
      +p = Peer.spoke(p, now, fixed)
      (Net.put(net, p), Some{p})
    case Net{sent, name, secret, +peers, seen, owed, paid} None{}:
      +new = Peer.new(addr, now, fixed)
      Net.peer.end(net, new, Net.peer.new(peers, now, new, 64n))

# A new peer takes a free place, or that of one that may lose it; if there is
# none it is no peer: one that speaks is never put out.
def Net.peer(+net: Net, now: word.U64, +addr: Addr, fixed: Bool) ->
  Net & Maybe<&2, Peer>:
  Net.peer.go(net, now, addr, fixed, Net.find(net, addr))

# Whether a peer is spoken to: it proved its address, and spoke of late.
def Peer.live(p: Peer, now: word.U64) -> Bool:
  match p:
    case Peer{_, s, _, k, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _}:
      k && word.U64.is_lt(word.U64.sub(now, s), QUIET())

def Peer.known(p: Peer) -> Bool:
  match p:
    case Peer{_, _, _, k, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _}:
      k

# A peer given by hand is said hello to at a tick while it is not known, or was
# not heard for a third of QUIET.
def Peer.calls(p: Peer, now: word.U64) -> Bool:
  match p:
    case Peer{_, s, f, k, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _}:
      third = word.U64.div(QUIET(), word.U64{3, 0})
      late = word.U64.is_lt(third, word.U64.sub(now, s))
      f && (Bool.not(k) || late)

def Peer.proved(p: Peer) -> Peer:
  match p:
    case Peer{
      addr, seen, fixed, _, token, sought, waits, blocks, tree, asked, parts, line, size,
      took, base, high, time, work, open, marks, full, mark, goal, tip
    }:
      Peer{
        addr, seen, fixed, True{}, token, sought, waits, blocks, tree, asked, parts, line,
        size, took, base, high, time, work, open, marks, full, mark, goal, tip
      }

def Peer.token(p: Peer) -> word.U64:
  match p:
    case Peer{_, _, _, _, t, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _}:
      t

def Net.meet.go(r: Net & Maybe<&2, Peer>) -> Net:
  match r:
    case (net, None{}):
      net
    case (net, Some{p}):
      Net.put(net, Peer.proved(p))

# The peer at addr as one that proved its address: the C's net_peer and then its
# `known`, which a node sets when the peer's hello says the node's token back.
def Net.meet(net: Net, now: word.U64, addr: Addr) -> Net:
  Net.meet.go(Net.peer(net, now, addr, False{}))

def Net.tell.skip(not: Maybe<&2, Addr>, addr: Addr) -> Bool:
  match not:
    case None{}:
      False{}
    case Some{not}:
      Addr.same(not, addr)

def Net.tell.if(
  net: Net, addr: Addr, kind: Char, data: bytes.Bytes, go: Bool
) -> Net:
  match go:
    case True{}:
      Net.send(net, addr, kind, data)
    case False{}:
      net

def Net.tell.go(
  peers: List<&2, Peer>,
  net: Net,
  +now: word.U64,
  +not: Maybe<&2, Addr>,
  +kind: Char,
  +data: bytes.Bytes
) -> Net:
  match peers:
    case Nil{}:
      net
    case +p <> peers:
      +addr = Peer.addr(p)
      go = Peer.live(p, now) && Bool.not(Net.tell.skip(not, addr))
      net = Net.tell.if(net, addr, kind, data, go)
      Net.tell.go(peers, net, now, not, kind, data)

def Net.tell(
  +net: Net, now: word.U64, not: Maybe<&2, Addr>, kind: Char, data: bytes.Bytes
) -> Net:
  match net:
    case Net{sent, name, secret, peers, seen, owed, paid}:
      Net.tell.go(peers, net, now, not, kind, data)

# The socket
# ----------

def Peer.came(p: Peer) -> List<&2, Chunk>:
  match p:
    case Peer{_, _, _, _, _, _, _, _, _, _, came, _, _, _, _, _, _, _, _, _, _, _, _, _}:
      came

def Peer.came.set(p: Peer, came: List<&2, Chunk>) -> Peer:
  match p:
    case Peer{
      addr, seen, fixed, known, name, sought, waits, blocks, tree, asked, _, line, size,
      took, base, high, time, work, open, marks, full, mark, goal, tip
    }:
      Peer{
        addr, seen, fixed, known, name, sought, waits, blocks, tree, asked, came, line,
        size, took, base, high, time, work, open, marks, full, mark, goal, tip
      }

def Net.came.end(
  +net: Net, p: Peer, r: (List<&2, Chunk> & List<&2, Came>) & Bool
) -> (Net & List<&2, Came>) & Bool:
  match r:
    case ((rest, got), bad):
      ((Net.put(net, Peer.came.set(p, rest)), got), bad)

def Chunks.size(cs: List<&2, Chunk>) -> Nat:
  match cs:
    case Nil{}:
      0n
    case Chunk{size, data} <> cs:
      Nat.add(size, Chunks.size(cs))

# The reads joined, the first first.
def Chunks.flat(cs: List<&2, Chunk>, +b: bytes.Bytes) -> bytes.Bytes:
  match cs:
    case Nil{}:
      b
    case Chunk{size, data} <> cs:
      Chunks.flat(cs, bytes.Bytes.push(data, b))

# The first read (the last of the list).
def Chunks.first(cs: List<&2, Chunk>) -> bytes.Bytes:
  match cs:
    case Nil{}:
      bytes.BNil{}
    case Chunk{size, data} <> Nil{}:
      data
    case c <> cs:
      Chunks.first(cs)

def Chunks.of(+b: bytes.Bytes) -> List<&2, Chunk>:
  +size = bytes.Bytes.size(b)
  Bool.pick(List<&2, Chunk>, Nat.is_eq(size, 0n), Nil{}, [Chunk{size, b}])

def Frames.join(r: (bytes.Bytes & List<&2, Came>) & Bool) ->
  (List<&2, Chunk> & List<&2, Came>) & Bool:
  match r:
    case ((rest, got), bad):
      ((Chunks.of(rest), got), bad)

# The bytes at the front of an answer's blocks (each its size, 8 bytes, then
# its bytes) that make whole blocks.
def Units.cut(gas: Nat, +b: bytes.Bytes, +n: Nat) -> Nat:
  match gas:
    case 0n:
      n
    case 1n+g:
      +has = bytes.Bytes.has(8n, b)
      +size = Bool.pick(Nat, has, word.U64.to_nat(word.U64.from_bytes(bytes.Bytes.vec(8n, b))), 0n)
      +unit = Nat.add(8n, size)
      word.Bool.if(
        Nat,
        has && bytes.Bytes.has(unit, b),
        u => Units.cut(g, bytes.Bytes.drop(unit, b), Nat.add(n, unit)),
        u => n
      )

# An answer of blocks ('a', or 'B' for its rest) that is not whole yet gives its
# whole blocks at once ('A'), and its rest waits as a message 'B' of the bytes
# still to come: a stream holds one read and one block, never a whole answer.
def Frames.part(+cs: List<&2, Chunk>, +size: Nat, +total: Nat) ->
  (List<&2, Chunk> & List<&2, Came>) & Bool:
  +came = Chunks.flat(cs, bytes.BNil{})
  +body = bytes.Bytes.drop(5n, came)
  +k = Units.cut(1n+total, body, 0n)
  +left = U32.from_nat(Nat.sub(size, k))
  +head = {bytes.BCon{word.Byte.from_u32(66), bytes.Bytes.from_vec(4n, word.U32.bytes(left))} : bytes.Bytes}
  +rest = bytes.Bytes.push(head, bytes.Bytes.drop(k, body))
  word.Bool.if(
    (List<&2, Chunk> & List<&2, Came>) & Bool,
    Nat.is_eq(k, 0n),
    u => ((Chunks.of(came), Nil{}), False{}),
    u => ((Chunks.of(rest), [Came{'A', bytes.Bytes.take(k, body)}]), False{})
  )

# The whole messages of a stream's reads: the reads are joined and cut only once
# the first message is whole (or too big); else they wait as they are, but for
# an answer of blocks (Frames.part).
def Frames.take(+cs: List<&2, Chunk>) -> (List<&2, Chunk> & List<&2, Came>) & Bool:
  +total = Chunks.size(cs)
  +first = Chunks.first(cs)
  +known = bytes.Bytes.has(5n, first)
  +size = Bool.pick(Nat, known, Frames.size(first), 0n)
  +big = Nat.is_ge(size, MESSAGE_MOST())
  +whole = Nat.is_le(Nat.add(5n, size), total)
  +kind = Char.to_u32(Frames.kind(first))
  +blocks = U32.is_eq(kind, 97) || U32.is_eq(kind, 66)
  +waits = (Bool.not(known) && Nat.is_lt(total, 5n)) || (known && Bool.not(big) && Bool.not(whole))
  word.Bool.if(
    (List<&2, Chunk> & List<&2, Came>) & Bool,
    waits && known && blocks,
    u => Frames.part(cs, size, total),
    u => word.Bool.if(
      (List<&2, Chunk> & List<&2, Came>) & Bool,
      waits,
      u => ((cs, Nil{}), False{}),
      u =>
        +came = Chunks.flat(cs, bytes.BNil{})
        Frames.join(Frames.cut(1n+total, came, Nil{}))
    )
  )

def Net.came.go(+net: Net, +data: bytes.Bytes, p: Maybe<&2, Peer>) ->
  (Net & List<&2, Came>) & Bool:
  match p:
    case None{}:
      ((net, Nil{}), False{})
    case Some{+p}:
      +cs = {Chunk{bytes.Bytes.size(data), data} <> Peer.came(p) : List<&2, Chunk>}
      Net.came.end(net, p, Frames.take(cs))

# Bytes that came on addr's stream: the messages that they make whole, and
# `bad` if one is too big.
def Net.came(+net: Net, +addr: Addr, +data: bytes.Bytes) ->
  (Net & List<&2, Came>) & Bool:
  Net.came.go(net, data, Net.find(net, addr))

def Addr.port(a: Addr) -> U32:
  match a:
    case Addr{host, port}:
      port

def Net.drop.go(peers: List<&2, Peer>, +addr: Addr) -> List<&2, Peer>:
  match peers:
    case Nil{}:
      Nil{}
    case +p <> peers:
      +rest = Net.drop.go(peers, addr)
      Bool.pick(List<&2, Peer>, Addr.same(Peer.addr(p), addr), rest, p <> rest)

# The net less the peer at addr: its stream is gone.
def Net.drop(net: Net, +addr: Addr) -> Net:
  match net:
    case Net{sent, port, secret, peers, seen, owed, paid}:
      Net{sent, port, secret, Net.drop.go(peers, addr), seen, owed, paid}
