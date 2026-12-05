# Net
# ===
#
# How nodes talk: messages over UDP, cut in packets of 1,024 bytes at
# most, to a few peers. None of this is the chain's rule: a node may talk
# any way it likes.
#
#   packet = kind 1 | name 4 | index 1 | count 1 | up to 1,017 bytes
#
# A message of `count` packets is whole when all have come; `name` tells
# one sender's messages apart. A packet lost is a message lost: what
# matters is asked again (a node says its best block every second).
#
# A question ('n', 'g') has one answer, one message ('d', 'a'), and a peer
# is asked one at a time: its answer is put together in a part of its own,
# so nothing that comes can put it out. The others, of a peer alone, share
# 16 parts, where a new message puts out the least lately seen: a told
# block that is put out is fetched by the next question. A message of one
# packet takes no part.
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

# A message whose packets are still coming.
type Part is Data:
  Part{
    from: Addr,
    name: U32,
    count: U32,
    have: U32,
    last: Nat,
    seen: word.U64,
    data: bytes.Bytes
  }

# A peer: where it is, when it last spoke (ms), whether it was given by
# hand (such a peer is never forgotten), whether it proved its address,
# its token for this node, whether it was asked for a name that it did
# not give yet, when it was last asked for its line (ms), the
# part of its answer, and its walk (Node): the hashes of the heads
# that it showed, in their order after the block of the tree at `base`
# (NOWHERE: before the first block), how many of the first of them the
# tree has, how many blocks its line has up to the last, that one's time,
# the line's summed difficulty, and whether the peer's last answer of
# heads was full, and all taken: its line goes on after the walk; and, of
# a line longer than a walk, its marks, their count, the one that the
# walk must end at, and what the line was proved to be worth (0: not yet).
type Peer is Data:
  Peer{
    addr: Addr,
    seen: word.U64,
    fixed: Bool,
    known: Bool,
    token: word.U64,
    sought: Bool,
    asked: word.U64,
    part: Part,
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
    goal: word.U128
  }

# A packet that waits to be sent: to whom, and its bytes.
type Sent is Data:
  Sent{addr: Addr, data: bytes.Bytes}

# The peers are those that are told. `owed` is the bytes of blocks that
# a place, or after the places the addresses of one share of the IPs, may
# still be sent, as of `paid` (ms): each a table of 128 counts, a place's
# by its number, a share's by 64 and its own.
type Net is Data:
  Net{
    sent: List<&2, Sent>,
    name: U32,
    secret: hash.Hash,
    peers: List<&2, Peer>,
    parts: List<&2, Part>,
    owed: word.Tab<word.U64>,
    paid: word.Tab<word.U64>
  }

# Constants
# ---------

def PACKET() -> Nat:
  1024n

def CHUNK() -> Nat:
  1017n

# A peer that said nothing for this long (ms) is not spoken to.
def QUIET() -> word.U64:
  word.U64{30000, 0}

# Net
# ---

def Addr.same(x: Addr, y: Addr) -> Bool:
  match x y:
    case Addr{a, b} Addr{c, d}:
      U32.is_eq(a, c) && U32.is_eq(b, d)

# The number that text's first digits say, after n: 65,536 if it is past
# 65,535.
def Port.read.go(text: String, +n: U32) -> U32:
  match text:
    case SNil{}:
      n
    case SCon{+c, t}:
      +m = (n * 10 + (Char.to_u32(c) - 48 : U32) : U32)
      m = Bool.pick(U32, U32.is_lt(m, 65536), m, 65536)
      word.Bool.if(U32, Char.is_digit(c), u => Port.read.go(t, m), u => n)

# A port, read: none is past 65,535. The C dies there: who calls this
# dies of what it gives.
def Port.read(+text: String) -> Result<&2, &2, String, U32>:
  +port = Port.read.go(text, 0)
  why = String.append("no such port: ", text)
  Bool.pick(
    Result<&2, &2, String, U32>, U32.is_lt(port, 65536), Done{port}, Fail{why}
  )

# The number that a text says: 256 if it says none.
def Addr.read.numb(n: Maybe<&2, U32>) -> U32:
  match n:
    case None{}:
      256
    case Some{n}:
      n

# The address of four numbers, each under 256.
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

# Reads "host:port" (an IPv4 address: four numbers): None if it is none,
# and what the C dies of if its port is none.
def Addr.read(text: String) -> Result<&2, &2, String, Maybe<&2, Addr>>:
  Addr.read.go(String.split(text, ':'))

# An address's host, as Base's effects take it: "10.0.0.1".
def Addr.host(addr: Addr) -> String:
  match addr:
    case Addr{+host, port}:
      a = U32.show((host .&. 255 : U32))
      b = U32.show(((host >> 8n : U32) .&. 255 : U32))
      c = U32.show(((host >> 16n : U32) .&. 255 : U32))
      d = U32.show((host >> 24n : U32))
      String.join([a, b, c, d], ".")

def Part.zero() -> Part:
  from = {Addr{0, 0} : Addr}
  Part{from, 0, 0, 0, 0n, word.U64.zero(), bytes.BNil{}}

# A Net of the secret of the tokens, with no peer and no message.
def Net.init(secret: hash.Hash) -> Net:
  parts = List.replicate(Part, 16n, Part.zero())
  Net{Nil{}, 0, secret, Nil{}, parts, word.Tip{}, word.Tip{}}

# This node's token for an address.
def Net.token(net: Net, addr: Addr) -> word.U64:
  match net addr:
    case Net{sent, name, secret, peers, parts, owed, paid} Addr{host, +port}:
      host = bytes.Bytes.from_vec(4n, word.U32.bytes(host))
      high = word.Byte.from_u32((port >> 8n : U32))
      low = word.Byte.from_u32(port)
      port = {bytes.BCon{high, bytes.BCon{low, bytes.BNil{}}} : bytes.Bytes}
      seed = hash.Bytes.push_hash(bytes.BNil{}, secret)
      seed = bytes.Bytes.push(seed, bytes.Bytes.push(host, port))
      hash.Hash.numb(hash.Hash.of(seed), 0n)

def Peer.addr(p: Peer) -> Addr:
  match p:
    case Peer{a, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _}:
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

# The place of the peer at addr, from 0, or None: where the C has its
# peer among the 64 (`p - net->peers`).
def Net.place(net: Net, addr: Addr) -> Maybe<&2, U32>:
  match net:
    case Net{sent, name, secret, peers, parts, owed, paid}:
      Net.place.go(peers, addr, 0)

# The peer at addr, or None.
def Net.find(net: Net, addr: Addr) -> Maybe<&2, Peer>:
  match net:
    case Net{sent, name, secret, peers, parts, owed, paid}:
      Net.find.go(peers, addr)

def Net.put.go(peers: List<&2, Peer>, +peer: Peer) -> List<&2, Peer>:
  match peers:
    case Nil{}:
      Nil{}
    case +p <> peers:
      same = Addr.same(Peer.addr(p), Peer.addr(peer))
      Bool.pick(Peer, same, peer, p) <> Net.put.go(peers, peer)

# The packets that wait to be sent, the first told first, and the Net
# with none.
def Net.flush(net: Net) -> Net & List<&2, Sent>:
  match net:
    case Net{sent, name, secret, peers, parts, owed, paid}:
      (
        Net{Nil{}, name, secret, peers, parts, owed, paid},
        List.reverse(&2, Sent, sent)
      )

# The Net with this peer where the one of its address was.
def Net.put(net: Net, peer: Peer) -> Net:
  match net:
    case Net{sent, name, secret, peers, parts, owed, paid}:
      Net{sent, name, secret, Net.put.go(peers, peer), parts, owed, paid}

# A peer that just spoke.
def Peer.spoke(p: Peer, now: word.U64, hand: Bool) -> Peer:
  match p:
    case Peer{
      addr, seen, fixed, known, token, sought, asked, part, line, size, took,
      base, high, time, work, open, marks, full, mark, goal
    }:
      Peer{
        addr, now, fixed || hand, known, token, sought, asked, part, line, size,
        took, base, high, time, work, open, marks, full, mark, goal
      }

# A new peer, who just spoke.
def Peer.new(addr: Addr, now: word.U64, fixed: Bool) -> Peer:
  +none = {word.U128{word.U64.zero(), word.U64.zero()} : word.U128}
  Peer{
    addr,
    now,
    fixed,
    False{},
    word.U64.zero(),
    False{},
    word.U64.zero(),
    Part.zero(),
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
    none
  }

# Whether a peer may lose its place: it was not given by hand, and said
# nothing for QUIET.
def Peer.gone(p: Peer, now: word.U64) -> Bool:
  match p:
    case Peer{_, s, f, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _}:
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

# The peers with a new one: in the place of the first that may lose it,
# or else after the last, while `room` is left. None if it has no place.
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
    case Net{sent, name, secret, _, parts, owed, paid} Some{peers}:
      (Net{sent, name, secret, peers, parts, owed, paid}, Some{new})

def Net.peer.go(
  +net: Net, +now: word.U64, addr: Addr, fixed: Bool, found: Maybe<&2, Peer>
) -> Net & Maybe<&2, Peer>:
  match net found:
    case net Some{p}:
      +p = Peer.spoke(p, now, fixed)
      (Net.put(net, p), Some{p})
    case Net{sent, name, secret, +peers, parts, owed, paid} None{}:
      +new = Peer.new(addr, now, fixed)
      Net.peer.end(net, new, Net.peer.new(peers, now, new, 64n))

# The peer at addr, who just spoke. A new one takes a free place, or else
# that of a peer, not given by hand, that said nothing for QUIET; if there
# is none, it is no peer (None): one that speaks is never put out.
def Net.peer(+net: Net, now: word.U64, +addr: Addr, fixed: Bool) ->
  Net & Maybe<&2, Peer>:
  Net.peer.go(net, now, addr, fixed, Net.find(net, addr))

# The packet i of `count` of the message `name`.
def Sent.make(
  addr: Addr, kind: Char, name: U32, i: U32, count: U32, part: bytes.Bytes
) -> Sent:
  kind = word.Byte.from_u32(Char.to_u32(kind))
  i = word.Byte.from_u32(i)
  count = word.Byte.from_u32(count)
  part = {bytes.BCon{i, bytes.BCon{count, part}} : bytes.Bytes}
  name = bytes.Bytes.from_vec(4n, word.U32.bytes(name))
  Sent{addr, bytes.BCon{kind, bytes.Bytes.push(name, part)}}

# Sends the `left` packets of a message from its packet i on.
def Net.send.go(
  left: Nat,
  +addr: Addr,
  +kind: Char,
  +name: U32,
  +i: U32,
  +count: U32,
  +data: bytes.Bytes,
  sent: List<&2, Sent>
) -> List<&2, Sent>:
  match left:
    case 0n:
      sent
    case 1n+left:
      part = bytes.Bytes.take(CHUNK(), data)
      rest = bytes.Bytes.drop(CHUNK(), data)
      packet = Sent.make(addr, kind, name, i, count, part)
      next = (i + 1 : U32)
      Net.send.go(left, addr, kind, name, next, count, rest, packet <> sent)

# Sends a message to addr, in as many packets as it takes.
def Net.send(net: Net, addr: Addr, kind: Char, +data: bytes.Bytes) -> Net:
  match net:
    case Net{sent, +name, secret, peers, parts, owed, paid}:
      size = Nat.add(bytes.Bytes.size(data), Nat.sub(CHUNK(), 1n))
      +count = Nat.max(Nat.div(size, CHUNK()), 1n)
      many = U32.from_nat(count)
      sent = Net.send.go(count, addr, kind, name, 0, many, data, sent)
      Net{sent, (name + 1 : U32), secret, peers, parts, owed, paid}

# Whether a peer is spoken to: it proved its address, and spoke of late.
def Peer.live(p: Peer, now: word.U64) -> Bool:
  match p:
    case Peer{_, s, _, k, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _}:
      k && word.U64.is_lt(word.U64.sub(now, s), QUIET())

def Peer.known(p: Peer) -> Bool:
  match p:
    case Peer{_, _, _, k, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _}:
      k

# Whether a peer is said hello to at a tick: it was given by hand, and is
# not known or was not heard for a third of QUIET.
def Peer.calls(p: Peer, now: word.U64) -> Bool:
  match p:
    case Peer{_, s, f, k, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _}:
      third = word.U64.div(QUIET(), word.U64{3, 0})
      late = word.U64.is_lt(third, word.U64.sub(now, s))
      f && (Bool.not(k) || late)

def Peer.part(p: Peer) -> Part:
  match p:
    case Peer{_, _, _, _, _, _, _, part, _, _, _, _, _, _, _, _, _, _, _, _}:
      part

# p with this part of its answer.
def Peer.hold(p: Peer, part: Part) -> Peer:
  match p:
    case Peer{
      addr, seen, fixed, known, token, sought, asked, _, line, size, took, base,
      high, time, work, open, marks, full, mark, goal
    }:
      Peer{
        addr, seen, fixed, known, token, sought, asked, part, line, size, took,
        base, high, time, work, open, marks, full, mark, goal
      }

# p, having proved its address.
def Peer.proved(p: Peer) -> Peer:
  match p:
    case Peer{
      addr, seen, fixed, _, token, sought, asked, part, line, size, took, base,
      high, time, work, open, marks, full, mark, goal
    }:
      Peer{
        addr, seen, fixed, True{}, token, sought, asked, part, line, size, took,
        base, high, time, work, open, marks, full, mark, goal
      }

def Peer.token(p: Peer) -> word.U64:
  match p:
    case Peer{_, _, _, _, t, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _}:
      t

def Net.meet.go(r: Net & Maybe<&2, Peer>) -> Net:
  match r:
    case (net, None{}):
      net
    case (net, Some{p}):
      Net.put(net, Peer.proved(p))

# The Net with the peer at addr, who just spoke, as one that proved its
# address: the C's net_peer, and then its `known`, which a node sets when
# the peer's hello says the node's token back (Node). The Net as it was,
# if the peers have no place for it.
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

# Sends a message to every peer that spoke of late, but `not` (None: to
# all).
def Net.tell(
  +net: Net, now: word.U64, not: Maybe<&2, Addr>, kind: Char, data: bytes.Bytes
) -> Net:
  match net:
    case Net{sent, name, secret, peers, parts, owed, paid}:
      Net.tell.go(peers, net, now, not, kind, data)

# The byte i of b: 0 if it has none.
def Bytes.at(b: bytes.Bytes, i: Nat) -> U32:
  match b i:
    case bytes.BNil{} _:
      0
    case bytes.BCon{h, t} 0n:
      word.Byte.to_u32(h)
    case bytes.BCon{h, t} 1n+i:
      Bytes.at(t, i)

# The first n bytes of b, with zeros where it ends before.
def Bytes.fill(n: Nat, b: bytes.Bytes) -> bytes.Bytes:
  match n b:
    case 0n _:
      bytes.BNil{}
    case 1n+n bytes.BNil{}:
      bytes.BCon{word.Byte.zero(), Bytes.fill(n, bytes.BNil{})}
    case 1n+n bytes.BCon{h, t}:
      bytes.BCon{h, Bytes.fill(n, t)}

# b with data from its byte `at` on, after zeros if b ends before.
def Bytes.copy(at: Nat, b: bytes.Bytes, +data: bytes.Bytes) -> bytes.Bytes:
  match at b:
    case 0n b:
      rest = bytes.Bytes.drop(bytes.Bytes.size(data), b)
      bytes.Bytes.push(data, rest)
    case 1n+at bytes.BNil{}:
      bytes.BCon{word.Byte.zero(), Bytes.copy(at, bytes.BNil{}, data)}
    case 1n+at bytes.BCon{h, t}:
      bytes.BCon{h, Bytes.copy(at, t, data)}

# Whether a part still waits for packets of the message `name` of `from`.
def Part.same(p: Part, name: U32, from: Addr) -> Bool:
  match p:
    case Part{f, n, count, have, last, seen, data}:
      U32.is_ne(count, 0) && U32.is_eq(n, name) && Addr.same(f, from)

def Part.find.go(parts: List<&2, Part>, +name: U32, +from: Addr, +i: Nat) ->
  Maybe<&2, Nat>:
  match parts:
    case Nil{}:
      None{}
    case p <> parts:
      word.Bool.if(
        Maybe<&2, Nat>,
        Part.same(p, name, from),
        u => Some{i},
        u => Part.find.go(parts, name, from, 1n+i)
      )

def Part.seen(p: Part) -> word.U64:
  match p:
    case Part{from, name, count, have, last, seen, data}:
      seen

# The place of the part last written longest ago, the first of them: `at`
# is that place among those before i, and `least` when it was written.
def Part.old(parts: List<&2, Part>, +i: Nat, at: Nat, +least: word.U64) -> Nat:
  match parts:
    case Nil{}:
      at
    case p <> parts:
      +seen = Part.seen(p)
      +less = word.U64.is_lt(seen, least)
      at = Bool.pick(Nat, less, i, at)
      least = Bool.pick(word.U64, less, seen, least)
      Part.old(parts, 1n+i, at, least)

def Part.find.end(+parts: List<&2, Part>, found: Maybe<&2, Nat>) -> Nat:
  match found:
    case Some{at}:
      at
    case None{}:
      most = {word.U64{4294967295, 4294967295} : word.U64}
      Part.old(parts, 0n, 0n, most)

# The place of the part of the message `name` of `from`, or else of the
# part to give up for it.
def Part.find(+parts: List<&2, Part>, name: U32, from: Addr) -> Nat:
  Part.find.end(parts, Part.find.go(parts, name, from, 0n))

def Part.take.end(p: Part, count: U32, whole: Bool) ->
  Part & Maybe<&1, bytes.Bytes>:
  match p whole:
    case p False{}:
      (p, None{})
    case Part{from, name, _, have, +last, seen, +data} True{}:
      size = Nat.mul(Nat.sub(U32.to_nat(count), 1n), CHUNK())
      whole = Bytes.fill(Nat.add(size, last), data)
      (Part{from, name, 0, have, last, seen, data}, Some{whole})

def Part.take.go(
  p: Part, now: word.U64, +index: U32, +count: U32, +body: bytes.Bytes
) -> Part & Maybe<&1, bytes.Bytes>:
  match p:
    case Part{from, name, +c, have, last, seen, data}:
      +have = (have .|. (1 << U32.to_nat(index) : U32) : U32)
      data = Bytes.copy(Nat.mul(U32.to_nat(index), CHUNK()), data, body)
      ends = U32.is_eq(index, (count - 1 : U32))
      last = Bool.pick(Nat, ends, bytes.Bytes.size(body), last)
      full = ((1 << U32.to_nat(count) : U32) - 1 : U32)
      whole = U32.is_eq(c, count) && U32.is_eq(have, full)
      p = {Part{from, name, c, have, last, now, data} : Part}
      Part.take.end(p, count, whole)

# Takes a packet into a part: the part after it, and the message, if the
# packet made it whole. A part that is not of the packet's message
# (`same`) becomes its.
def Part.take(
  p: Part,
  now: word.U64,
  from: Addr,
  name: U32,
  index: U32,
  +count: U32,
  body: bytes.Bytes,
  same: Bool
) -> Part & Maybe<&1, bytes.Bytes>:
  match p same:
    case p True{}:
      Part.take.go(p, now, index, count, body)
    case Part{_, _, _, _, last, seen, data} False{}:
      p = {Part{from, name, count, 0, last, seen, data} : Part}
      Part.take.go(p, now, index, count, body)

# The Net with this part at a place of its parts.
def Net.part(net: Net, at: Nat, part: Part) -> Net:
  match net:
    case Net{sent, name, secret, peers, parts, owed, paid}:
      Net{
        sent, name, secret, peers, List.set(&2, Part, parts, at, part), owed,
        paid
      }

def Net.recv.end(
  net: Net, at: Nat, kind: Char, took: Part & Maybe<&1, bytes.Bytes>
) -> Net & Maybe<&1, Char & bytes.Bytes>:
  match took:
    case (part, None{}):
      (Net.part(net, at, part), None{})
    case (part, Some{data}):
      (Net.part(net, at, part), Some{(kind, data)})

def Net.recv.own(
  net: Net, p: Peer, kind: Char, took: Part & Maybe<&1, bytes.Bytes>
) -> Net & Maybe<&1, Char & bytes.Bytes>:
  match took:
    case (part, None{}):
      (Net.put(net, Peer.hold(p, part)), None{})
    case (part, Some{data}):
      (Net.put(net, Peer.hold(p, part)), Some{(kind, data)})

# A packet of a message of more than one, of a peer that proved its
# address: it goes to the peer's own part if the message is an answer
# ('d', 'a': `own`), else to one of the 16.
def Net.recv.part(
  net: Net,
  now: word.U64,
  +from: Addr,
  +name: U32,
  index: U32,
  count: U32,
  kind: Char,
  body: bytes.Bytes,
  +p: Peer,
  own: Bool
) -> Net & Maybe<&1, Char & bytes.Bytes>:
  match net own:
    case net True{}:
      +part = Peer.part(p)
      same = Part.same(part, name, from)
      took = Part.take(part, now, from, name, index, count, body, same)
      Net.recv.own(net, p, kind, took)
    case Net{sent, n, secret, peers, +parts, owed, paid} False{}:
      +at = Part.find(parts, name, from)
      part = List.get(&2, Part, parts, at)
      +part = Maybe.default(&2, Part, part, Part.zero())
      same = Part.same(part, name, from)
      took = Part.take(part, now, from, name, index, count, body, same)
      Net.recv.end(
        Net{sent, n, secret, peers, parts, owed, paid}, at, kind, took
      )

# A packet that is well made. One that is a message alone is that message,
# and takes no part; one of more is taken only from a peer that proved its
# address.
def Net.recv.one(
  +net: Net,
  now: word.U64,
  +from: Addr,
  name: U32,
  index: U32,
  count: U32,
  +kind: U32,
  body: bytes.Bytes,
  one: Bool,
  peer: Maybe<&2, Peer>
) -> Net & Maybe<&1, Char & bytes.Bytes>:
  match one peer:
    case True{} _:
      (net, Some{(Chr{kind}, body)})
    case False{} None{}:
      (net, None{})
    case False{} Some{+p}:
      own = U32.is_eq(kind, 100) || U32.is_eq(kind, 97)
      word.Bool.if(
        Net & Maybe<&1, Char & bytes.Bytes>,
        Peer.known(p),
        u => Net.recv.part(
          net, now, from, name, index, count, Chr{kind}, body, p, own
        ),
        u => (net, None{})
      )

def Net.recv.go(
  +net: Net,
  now: word.U64,
  +from: Addr,
  +packet: bytes.Bytes,
  name: U32,
  index: U32,
  +count: U32,
  ok: Bool
) -> Net & Maybe<&1, Char & bytes.Bytes>:
  match ok:
    case False{}:
      (net, None{})
    case True{}:
      Net.recv.one(
        net,
        now,
        from,
        name,
        index,
        count,
        Bytes.at(packet, 0n),
        bytes.Bytes.drop(7n, packet),
        U32.is_eq(count, 1),
        Net.find(net, from)
      )

# Takes one packet, which came from `from`. Returns the message that it
# made whole: its kind and its bytes; None if it made none.
def Net.recv(net: Net, now: word.U64, from: Addr, packet: bytes.Bytes) ->
  Net & Maybe<&1, Char & bytes.Bytes>:
  +packet = bytes.Bytes.take(PACKET(), packet)
  name = bytes.Bytes.vec(4n, bytes.Bytes.drop(1n, packet))
  +index = Bytes.at(packet, 5n)
  +count = Bytes.at(packet, 6n)
  whole = bytes.Bytes.has(7n, packet)
  some = U32.is_ne(count, 0) && U32.is_le(count, 32)
  last = U32.is_ge((index + 1 : U32), count)
  full = last || bytes.Bytes.has(PACKET(), packet)
  ok = whole && some && U32.is_lt(index, count) && full
  name = word.U32.from_bytes(name)
  Net.recv.go(net, now, from, packet, name, index, count, ok)

# The socket
# ----------

def Net.open.bind(
  port: U32, secret: hash.Hash, sock: Result<&1, &1, U32 & String, Socket>
) -> IO(Socket & Net):
  match sock:
    case Fail{why}:
      why = String.append("cannot listen on UDP port ", U32.show(port))
      bytes.die(Socket & Net, why)
    case Done{sock}:
      IO.pure(Socket & Net, (sock, Net.init(secret)))

def Net.open.go(+port: U32, drawn: Maybe<&2, bytes.Bytes>) -> IO(Socket & Net):
  match drawn:
    case None{}:
      bytes.die(Socket & Net, "cannot read /dev/urandom")
    case Some{drawn}:
      secret = hash.Reader.hash()(bytes.Left{drawn})
      secret = Pair.fst(hash.Hash, bytes.Reader, secret)
      do IO<Socket & Net>:
        sock : Result<&1, &1, U32 & String, Socket> <- UDP.bind("0.0.0.0", port)
        Net.open.bind(port, secret, sock)

# Opens the socket on a port, and draws the secret of the tokens.
def Net.open(port: U32) -> IO(Socket & Net):
  do IO<Socket & Net>:
    drawn : Maybe<&2, bytes.Bytes> <- bytes.Bytes.random(32)
    Net.open.go(port, drawn)

def Net.post.end(
  sent: Socket & Result<&1, &1, (U32 & String) & List<&2, U32>, Unit>
) -> Socket:
  match sent:
    case (sock, r):
      sock

# Sends packets, the first first: one that the socket does not take is
# lost, as any packet may be.
def Net.post(sent: List<&2, Sent>, sock: Socket) -> IO(Socket):
  match sent:
    case Nil{}:
      IO.pure(Socket, sock)
    case Sent{Addr{host, port}, data} <> sent:
      host = Addr.host(Addr{host, 0})
      IO.bind(
        Socket & Result<&1, &1, (U32 & String) & List<&2, U32>, Unit>,
        Socket,
        UDP.send_bytes_to(sock, host, port, bytes.Bytes.list(data)),
        r => Net.post(sent, Net.post.end(r))
      )

# What Base gives of a packet: whom it came from, and its bytes; and what
# it gives of a socket asked for one.
def Net.Came() -> Type:
  Result<&1, &1, U32 & String, String & U32 & List<&2, U32>>

def Net.Got() -> Type:
  Socket & Poll<&1, &1, Net.Came(), Unit>

def Net.take.end(got: Net.Got()) -> Socket & Maybe<&1, Addr & bytes.Bytes>:
  match got:
    case (sock, Ready{Done{(host, (port, data))}}):
      host = Addr.read.host(String.split(host, '.'))
      from = {Addr{Maybe.default(&2, U32, host, 0), port} : Addr}
      (sock, Some{(from, bytes.Bytes.from_list(data))})
    case (sock, Ready{Fail{why}}):
      (sock, None{})
    case (sock, Wait{rest}):
      (sock, None{})

# Takes one packet off the socket, or waits `ms` for one: whom it came
# from, and its bytes, a PACKET at the most; None if none came.
def Net.take(sock: Socket, ms: U32) ->
  IO(Socket & Maybe<&1, Addr & bytes.Bytes>):
  IO.bind(
    Net.Got(),
    Socket & Maybe<&1, Addr & bytes.Bytes>,
    UDP.try_recv_bytes_from(sock, 1024, ms),
    got => IO.pure(Socket & Maybe<&1, Addr & bytes.Bytes>, Net.take.end(got))
  )
