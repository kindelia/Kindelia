# Http
# ====
#
# What a node answers over HTTP: the explorer's page, the facts that the
# page shows (as JSON), and a door for a wallet's transactions. ROUTES
# says each. The node never waits for a client: a connection is read when
# it has bytes, its answer is made when its request is whole and written
# as its socket takes it, and it is closed if it is HTTP_WAIT old and
# stands still (a browser opens some that it sends nothing on).
#
# Here an answer is a text, a char a byte, which each function gives:
# the C pushes it on a Bytes that it is given. So json_close takes the
# text so far, and a route gives None where the C's gives 0; it gives
# the node too, which a wallet's Tx changes. A difficulty is written
# whole: all of it but 11 bits in a row is 0, so the C's double holds
# it. The files of the Book are walked to the first asked for: the C
# halves its way there.
#
# A connection holds its socket, a handle that only an effect takes and
# gives back: so the connections are the loop's own, a list of those that
# are open, the oldest first, 16 at the most (CONNS), and no wait is
# asked of the system for them (http_wait, select): at each of its turns
# the loop asks each socket for what it has, and gives it what it takes
# (Http.serve). A Conn has its text as it came and what is left to send
# of its answer: `open`, `size` and `sent` are those.

import Base
import ./word.bend as word
import ./bytes.bend as bytes
import ./hash.bend as hash
import ./nanobend.bend as nanobend
import ./vm.bend as vm
import ./state.bend as state
import ./tx.bend as tx
import ./exec.bend as exec
import ./block.bend as block
import ./wire.bend as wire
import ./chain.bend as chain
import ./net.bend as net
import ./node.bend as node
import ./explorer.bend as explorer
import ./disk.bend as disk

# Types
# -----

# What answers the requests that start with `line` (None: nothing found): it is
# given what follows the line, or a POST's body, and the blocks that the
# request names, read from the file (Http.wants, Http.read).
type Route is Type:
  Route{
    line: String,
    serve:
      @+n: node.Node -> @+name: String -> @+got: List<&2, chain.Near> ->
      Maybe<&2, String>
  }

# A connection whose request is still coming or whose answer (`out`) is still
# going; `since` is in ms.
type Conn is Type:
  Conn{sock: Socket, since: word.U64, text: String, out: List<&2, U32>}

# What a connection's turn left: the connection, kept; or a whole request
# read, still to be answered (Http.answers).
type Got is Type:
  Kept{conn: Conn}
  Asked{sock: Socket, since: word.U64, text: String}

# Constants
# ---------

# How old (ms) a connection may be and neither send nor take a byte.
def HTTP_WAIT() -> word.U64:
  word.U64{2000, 0}

# The most items of a list's answer: `?from=K` names the first.
def HTTP_PAGE() -> Nat:
  32n

# Json
# ----

# `"name":"text",`.
def Json.text(name: String, text: String) -> String:
  String.concat(["\"", name, "\":\"", bytes.Bytes.quote(text), "\","])

def Json.numb(name: String, n: word.U64) -> String:
  String.concat(["\"", name, "\":", word.U64.show(n), ","])

def Json.hash(name: String, h: hash.Hash) -> String:
  String.concat(["\"", name, "\":\"", hash.Hash.text(h), "\","])

# Ends an object or a list: its last comma becomes the bracket.
def Json.close(text: String, bracket: Char) -> String:
  match text:
    case SNil{}:
      SCon{bracket, SNil{}}
    case SCon{Chr{+c}, SNil{}}:
      +last = {SCon{bracket, SNil{}} : String}
      Bool.pick(String, U32.is_eq(c, 44), last, SCon{Chr{c}, last})
    case SCon{c, t}:
      SCon{c, Json.close(t, bracket)}

def Json.list(text: String) -> String:
  Json.close(String.append("[", text), ']')

def Def.name(d: nanobend.Def) -> String:
  match d:
    case nanobend.Def{name, typ, arg, ret, code}:
      name

def Json.names.go(size: Nat, +book: nanobend.Book, +from: U32) -> String:
  match size:
    case 0n:
      ""
    case 1n+size:
      name = bytes.Bytes.quote(Def.name(nanobend.Book.def(book, from)))
      rest = Json.names.go(size, book, (from + 1 : U32))
      String.concat(["\"", name, "\",", rest])

def Json.names(book: nanobend.Book, from: U32, size: U32) -> String:
  names = Json.names.go(U32.to_nat(size), book, from)
  names = Json.close(String.append("\"names\":[", names), ']')
  String.append(names, ",")

def Json.tx.high(height: Maybe<&2, U32>) -> String:
  match height:
    case None{}:
      ""
    case Some{height}:
      String.concat(["\"height\":", U32.show(height), ","])

def Json.tx.why(why: Maybe<&2, String>) -> String:
  match why:
    case None{}:
      ""
    case Some{why}:
      Json.text("why", why)

# `why` None: it has not run; `height` None: in no block.
def Json.tx(+t: tx.Tx, why: Maybe<&2, String>, height: Maybe<&2, U32>) ->
  String:
  match t:
    case tx.Tx{from, next, fees, work, size, salt, body, sign, name}:
      text = String.concat([
        "{",
        Json.hash("hash", name),
        Json.hash("from", from),
        Json.hash("next", next),
        Json.numb("fees", fees),
        Json.numb("work", work),
        Json.numb("size", size),
        Json.numb("bytes", word.U64.from_nat(tx.Tx.bytes(t))),
        Json.tx.high(height),
        Json.tx.why(why),
        Json.text("body", exec.Bytes.text(body))
      ])
      Json.close(text, '}')

def U128.limbs(x: word.U128) -> List<&2, Nat>:
  match x:
    case word.U128{word.U64{a, b}, word.U64{c, d}}:
      [U32.to_nat(d), U32.to_nat(c), U32.to_nat(b), U32.to_nat(a)]

def U128.show.con(q: Nat, r: List<&2, Nat> & Nat) -> List<&2, Nat> & Nat:
  match r:
    case (limbs, rest):
      (q <> limbs, rest)

def U128.show.div(limbs: List<&2, Nat>, rest: Nat) -> List<&2, Nat> & Nat:
  match limbs:
    case Nil{}:
      (Nil{}, rest)
    case limb <> limbs:
      +n = Nat.add(Nat.mul(rest, Nat.mul(65536n, 65536n)), limb)
      U128.show.con(Nat.div(n, 10n), U128.show.div(limbs, Nat.mod(n, 10n)))

def U128.show.zero(limbs: List<&2, Nat>) -> Bool:
  match limbs:
    case Nil{}:
      True{}
    case limb <> limbs:
      Nat.is_eq(limb, 0n) && U128.show.zero(limbs)

def U128.show.put(
  acc: String, rest: List<&2, Nat> -> String -> String, r: List<&2, Nat> & Nat
) -> String:
  match r:
    case (+limbs, digit):
      acc = {SCon{Chr{(48 + U32.from_nat(digit) : U32)}, acc} : String}
      +acc = acc
      word.Bool.if(
        String,
        U128.show.zero(limbs),
        u => acc,
        u => rest(limbs, acc)
      )

def U128.show.go(turns: Nat, limbs: List<&2, Nat>, +acc: String) -> String:
  match turns:
    case 0n:
      acc
    case 1n+turns:
      U128.show.put(
        acc,
        limbs => acc => U128.show.go(turns, limbs, acc),
        U128.show.div(limbs, 0n)
      )

def U128.show(x: word.U128) -> String:
  U128.show.go(39n, U128.limbs(x), "")

def Json.block.txns(
  txns: List<&2, tx.Tx>, why: List<&2, String>, +line: Bool
) -> String:
  match txns why:
    case Nil{} _:
      ""
    case t <> txns Nil{}:
      rest = Json.block.txns(txns, Nil{}, line)
      String.concat([Json.tx(t, None{}, None{}), ",", rest])
    case t <> txns w <> why:
      w = Bool.pick(Maybe<&2, String>, line, Some{w}, None{})
      rest = Json.block.txns(txns, why, line)
      String.concat([Json.tx(t, w, None{}), ",", rest])

def Txns.bytes(txns: List<&2, tx.Tx>) -> Nat:
  match txns:
    case Nil{}:
      0n
    case t <> txns:
      Nat.add(tx.Tx.bytes(t), Txns.bytes(txns))

def Json.block.whole(
  txns: List<&2, tx.Tx>, why: List<&2, String>, ran: Bool, whole: Bool
) -> String:
  match whole:
    case False{}:
      ""
    case True{}:
      txns = Json.block.txns(txns, why, ran)
      Json.close(String.append("\"txns\":[", txns), ']')

def Json.block.text(
  +l: chain.Link,
  +high: word.U64,
  +line: Bool,
  work: word.U128,
  whole: Bool,
  b: block.Block,
  why: List<&2, String>,
  ran: Bool
) -> String:
  match b:
    case block.Block{prev, time, nonc, mine, claim, +txns}:
      count = word.U64.from_nat(List.length(&2, tx.Tx, txns))
      size = Nat.add(wire.Block.minimum(), Txns.bytes(txns))
      bad = Bool.to_u32(chain.Link.bad(l))
      text = String.concat([
        "{",
        Json.numb("height", high),
        Json.hash("hash", chain.Link.hash(l)),
        Json.hash("prev", prev),
        Json.numb("time", time),
        Json.text("nonc", word.U64.show(nonc)),
        Json.hash("mine", mine),
        Json.numb("count", count),
        Json.numb("bytes", word.U64.from_nat(size)),
        "\"difficulty\":",
        U128.show(work),
        ",",
        Json.numb("reward", block.Block.reward(high)),
        Json.numb("bad", word.U64.from_u32(bad)),
        Json.numb("line", word.U64.from_u32(Bool.to_u32(line))),
        Json.block.whole(txns, why, line && ran, whole)
      ])
      Json.close(text, '}')

# `whole`: with its Txs, each with its result if it ran and the block is near.
# The first block of those read (they come in the order shown): none if none.
def Http.got(got: List<&2, chain.Near>) -> chain.Near:
  match got:
    case Nil{}:
      chain.Near.none()
    case g <> got:
      g

def Http.got.rest(got: List<&2, chain.Near>) -> List<&2, chain.Near>:
  match got:
    case Nil{}:
      Nil{}
    case g <> got:
      got

# The block l, its block read the first of `got`; its parent, the one before it
# on the best line if l is (memory or the line's file) or in the tree.
def Json.block(
  home: tx.Net, +c: chain.Chain, +l: chain.Link, whole: Bool, +got: List<&2, chain.Near>
) -> String:
  +place = chain.Chain.find(c, chain.Link.hash(l))
  +prev = chain.Link.prev(l)
  +best = chain.Chain.tip(c)
  +high = chain.Link.high(l)
  +h = chain.Link.height(l)
  +home = home
  first = word.U64.is_zero(high)
  under = chain.Chain.on(c, (h - 1 : U32))
  parent = Bool.pick(chain.Link, U32.is_eq(prev, chain.NOWHERE()), under, chain.Chain.link(c, prev))
  time = Bool.pick(word.U64, first, node.Net.start(home), chain.Link.time(parent))
  work = block.Diff.work(block.Diff.at(home, high, time))
  some = U32.is_ne(best, chain.NOWHERE())
  top = chain.Link.high(chain.Chain.link(c, best))
  on = hash.Hash.same(chain.Link.hash(chain.Chain.on(c, h)), chain.Link.hash(l))
  line = some && word.U64.is_le(high, top) && on
  +near = chain.Chain.near(c, h)
  +ran = U32.is_eq(chain.Near.place(near), place) && U32.is_ne(place, chain.NOWHERE())
  had = Bool.pick(chain.Near, ran, near, Http.got(got))
  full = chain.Near.block(had)
  Json.block.text(l, high, line, work, whole, full, chain.Near.why(near), ran)

# A contract's state is the first 65,535 bytes of its text: the C's text has
# 2^16 bytes of room, the last a zero.
def Json.entry.kind(e: Maybe<&2, state.Entry>) -> String:
  match e:
    case Some{state.User{key, coin}}:
      String.append("\"kind\":\"account\",", Json.hash("key", key))
    case Some{state.Cont{coin, main, +stat}}:
      String.concat([
        "\"kind\":\"contract\",",
        Json.numb("main", main),
        Json.text("stat", String.take(nanobend.Val.show(stat), 65535n))
      ])
    case Some{state.Cold{coin, main, w}}:
      String.concat(["\"kind\":\"contract\",", Json.numb("main", main), Json.numb("word", w)])
    case _:
      "\"kind\":\"none\""

def Entry.coin(e: Maybe<&2, state.Entry>) -> word.U64:
  match e:
    case Some{state.User{key, coin}}:
      coin
    case Some{state.Cont{coin, main, stat}}:
      coin
    case Some{state.Cold{coin, main, w}}:
      coin
    case _:
      word.U64.zero()

def Json.entry(addr: hash.Hash, +e: Maybe<&2, state.Entry>) -> String:
  text = String.concat([
    "{",
    Json.hash("addr", addr),
    Json.numb("coin", Entry.coin(e)),
    Json.entry.kind(e)
  ])
  Json.close(text, '}')

# Http
# ----

def Http.says(n: node.Node, text: String) -> node.Node & Maybe<&2, String>:
  (n, Some{text})

def Http.from(+name: String, none: word.U64) -> word.U64:
  asked = word.U64.numb(String.drop(name, 6n), 10)
  Bool.pick(word.U64, String.starts_with(name, "?from="), asked, none)

def Http.page(+n: node.Node, +name: String, +got: List<&2, chain.Near>) ->
  Maybe<&2, String>:
  Some{explorer.EXPLORER()}

# The best block that /info says: the one the state stands after, whose state
# /entry shows (the walk lays one block a turn, so a best block known may be
# ahead of it while the node walks).
def Http.info.best(home: tx.Net, +c: chain.Chain, +got: List<&2, chain.Near>) -> String:
  +best = chain.Chain.at(c)
  word.Bool.if(
    String,
    U32.is_eq(best, chain.NOWHERE()),
    u => "",
    u => String.append("\"best\":", Json.block(home, c, chain.Chain.link(c, best), False{}, got))
  )

def Http.info.mine(mine: Maybe<&2, hash.Hash>) -> String:
  match mine:
    case None{}:
      String.append("\"mining\":0,", Json.hash("mine", hash.Hash.zero()))
    case Some{mine}:
      String.append("\"mining\":1,", Json.hash("mine", mine))

def Http.info(+n: node.Node, +name: String, +got: List<&2, chain.Near>) ->
  Maybe<&2, String>:
  +home = node.Node.get.home(n)
  +c = node.Node.get.chain(n)
  book = nanobend.Book.size(vm.Vm.book(chain.Chain.book(c)))
  pool = List.length(&2, node.Pend, node.Node.get.pool(n))
  peers = node.Net.peers(node.Node.get.net(n))
  peers = List.length(&2, net.Peer, peers)
  clock = node.Node.clock(n)
  text = String.concat([
    "{",
    Json.numb("start", node.Net.start(home)),
    Json.numb("level", word.U64.from_u32(word.U64.lo(node.Net.level(home)))),
    Json.numb("clock", clock),
    Json.numb("blocks", word.U64.from_u32(chain.Chain.size(c))),
    Json.numb("book", word.U64.from_u32(book)),
    Json.numb("pool", word.U64.from_nat(pool)),
    Json.numb("peers", word.U64.from_nat(peers)),
    Http.info.mine(node.Node.get.mine(n)),
    Http.info.best(home, c, got)
  ])
  Some{Json.close(text, '}')}

def Http.blocks.go(
  left: Nat, +home: tx.Net, +c: chain.Chain, +from: U32, +got: List<&2, chain.Near>
) -> String:
  match left:
    case 0n:
      ""
    case 1n+left:
      +at = (from - 1 : U32)
      word.Bool.if(
        String,
        U32.is_eq(from, 0),
        u => "",
        u => String.concat([
          Json.block(home, c, chain.Chain.on(c, at), False{}, got),
          ",",
          Http.blocks.go(left, home, c, at, Http.got.rest(got))
        ])
      )

# The height after the newest block that a page of blocks shows.
def Http.blocks.from(+n: node.Node, +name: String) -> U32:
  +top = node.Node.height(n)
  from = Http.from(name, word.U64.sub(top, word.U64{1, 0}))
  +from = word.U64.add(from, word.U64{1, 0})
  word.U64.lo(Bool.pick(word.U64, word.U64.is_lt(from, top), from, top))

# The blocks that a page shows, the newest first.
def Http.blocks.links(left: Nat, +c: chain.Chain, +from: U32) ->
  List<&2, chain.Link>:
  match left:
    case 0n:
      Nil{}
    case 1n+left:
      +at = (from - 1 : U32)
      word.Bool.if(
        List<&2, chain.Link>,
        U32.is_eq(from, 0),
        u => Nil{},
        u => chain.Chain.on(c, at) <> Http.blocks.links(left, c, at)
      )

def Http.blocks(+n: node.Node, +name: String, +got: List<&2, chain.Near>) ->
  Maybe<&2, String>:
  home = node.Node.get.home(n)
  c = node.Node.get.chain(n)
  text = Http.blocks.go(HTTP_PAGE(), home, c, Http.blocks.from(n, name), got)
  Some{Json.list(text)}

# The block a name names: by its hash in the tree, or the best line's at a
# height; none if neither.
def Http.block.link(
  +n: node.Node, +name: String, hash: Maybe<&2, hash.Hash>
) -> chain.Link:
  match hash:
    case Some{hash}:
      +c = node.Node.get.chain(n)
      chain.Chain.link(c, chain.Chain.find(c, hash))
    case None{}:
      +at = word.U64.numb(name, 10)
      digit = Char.is_digit(Chr{word.String.at(name, 0n)})
      under = word.U64.is_lt(at, node.Node.height(n))
      l = chain.Chain.on(node.Node.get.chain(n), word.U64.lo(at))
      Bool.pick(chain.Link, digit && under, l, chain.Link.none())

def Http.block(+n: node.Node, +name: String, +got: List<&2, chain.Near>) ->
  Maybe<&2, String>:
  +l = Http.block.link(n, name, hash.Hash.read(name))
  home = node.Node.get.home(n)
  c = node.Node.get.chain(n)
  word.Bool.if(
    Maybe<&2, String>,
    chain.Hash.zero(chain.Link.hash(l)),
    u => None{},
    u => Some{Json.block(home, c, l, True{}, got)}
  )

def Http.tx.pool(pool: List<&2, node.Pend>, +name: hash.Hash) ->
  Maybe<&2, String>:
  match pool:
    case Nil{}:
      None{}
    case node.Pend{+t, key, used, late, told} <> pool:
      word.Bool.if(
        Maybe<&2, String>,
        hash.Hash.same(tx.Tx.hash(t), name),
        u => Some{Json.tx(t, None{}, None{})},
        u => Http.tx.pool(pool, name)
      )

def Http.tx.txns(
  txns: List<&2, tx.Tx>, why: List<&2, String>, +name: hash.Hash, +h: U32
) -> Maybe<&2, String>:
  match txns why:
    case Nil{} _:
      None{}
    case +t <> txns Nil{}:
      word.Bool.if(
        Maybe<&2, String>,
        hash.Hash.same(tx.Tx.hash(t), name),
        u => Some{Json.tx(t, None{}, Some{h})},
        u => Http.tx.txns(txns, Nil{}, name, h)
      )
    case +t <> txns +w <> why:
      word.Bool.if(
        Maybe<&2, String>,
        hash.Hash.same(tx.Tx.hash(t), name),
        u => Some{Json.tx(t, Some{w}, Some{h})},
        u => Http.tx.txns(txns, why, name, h)
      )

def Http.tx.or(found: Maybe<&2, String>, rest: Unit -> Maybe<&2, String>) ->
  Maybe<&2, String>:
  match found:
    case None{}:
      rest(Unit{})
    case Some{text}:
      Some{text}

# Only of a block that is near (the last applied at its height's place of KEEP):
# else none.
def Near.txns(+c: chain.Chain, +h: U32) -> List<&2, tx.Tx>:
  +near = chain.Chain.near(c, h)
  on = U32.is_eq(chain.Near.place(near), chain.Chain.line(c, h))
  txns = chain.Block.txns(chain.Near.block(near))
  Bool.pick(List<&2, tx.Tx>, on, txns, Nil{})

def Near.whys(c: chain.Chain, h: U32) -> List<&2, String>:
  chain.Near.why(chain.Chain.near(c, h))

def Http.tx.line(back: Nat, +c: chain.Chain, +h: U32, +name: hash.Hash) ->
  Maybe<&2, String>:
  match back:
    case 0n:
      None{}
    case 1n+back:
      +at = (h - 1 : U32)
      word.Bool.if(
        Maybe<&2, String>,
        U32.is_eq(h, 0),
        u => None{},
        u => Http.tx.or(
          Http.tx.txns(Near.txns(c, at), Near.whys(c, at), name, at),
          v => Http.tx.line(back, c, at, name)
        )
      )

def Http.tx.go(+n: node.Node, name: Maybe<&2, hash.Hash>) -> Maybe<&2, String>:
  match name:
    case None{}:
      None{}
    case Some{+name}:
      c = node.Node.get.chain(n)
      top = word.U64.lo(node.Node.height(n))
      Http.tx.or(
        Http.tx.pool(node.Node.get.pool(n), name),
        u => Http.tx.line(U32.to_nat(chain.KEEP()), c, top, name)
      )

def Http.tx(+n: node.Node, +name: String, +got: List<&2, chain.Near>) ->
  Maybe<&2, String>:
  Http.tx.go(n, hash.Hash.read(name))

def Http.txs.txns(
  rev: List<&2, tx.Tx>,
  why: List<&2, String>,
  +h: U32,
  left: Nat,
  rest: Nat -> String
) -> String:
  match rev left:
    case Nil{} left:
      rest(left)
    case _ 0n:
      ""
    case t <> +rev 1n+left:
      +why = why
      w = List.get(&2, String, why, List.length(&2, tx.Tx, rev))
      text = Json.tx(t, w, Some{h})
      String.concat([text, ",", Http.txs.txns(rev, why, h, left, rest)])

def Http.txs.go(back: Nat, +c: chain.Chain, +h: U32, +left: Nat) -> String:
  match back:
    case 0n:
      ""
    case 1n+back:
      +at = (h - 1 : U32)
      none = U32.is_eq(h, 0) || Nat.is_eq(left, 0n)
      word.Bool.if(
        String,
        none,
        u => "",
        u => Http.txs.txns(
          List.reverse(&2, tx.Tx, Near.txns(c, at)),
          Near.whys(c, at),
          at,
          left,
          left => Http.txs.go(back, c, at, left)
        )
      )

def Http.txs(+n: node.Node, +name: String, +got: List<&2, chain.Near>) ->
  Maybe<&2, String>:
  c = node.Node.get.chain(n)
  top = word.U64.lo(node.Node.height(n))
  text = Http.txs.go(U32.to_nat(chain.KEEP()), c, top, HTTP_PAGE())
  Some{Json.list(text)}

# An entry on a part of the state not in memory is not read here (the
# explorer reads no file): it says so.
def Http.entry.far(far: Maybe<&2, exec.Stop>, +root: state.Tree, +addr: hash.Hash) ->
  Maybe<&2, String>:
  match far:
    case Some{s}:
      Some{"not in memory: on the disk"}
    case None{}:
      Some{Json.entry(addr, state.State.get(root, addr))}

def Http.entry.go(+n: node.Node, addr: Maybe<&2, hash.Hash>) ->
  Maybe<&2, String>:
  match addr:
    case None{}:
      None{}
    case Some{+addr}:
      root = chain.Chain.root(node.Node.get.chain(n))
      Http.entry.far(node.Node.far(n, addr), root, addr)

def Http.entry(+n: node.Node, +name: String, +got: List<&2, chain.Near>) ->
  Maybe<&2, String>:
  Http.entry.go(n, hash.Hash.read(name))

def Json.less(text: String) -> String:
  match text:
    case SNil{}:
      SNil{}
    case SCon{c, SNil{}}:
      SNil{}
    case SCon{c, t}:
      SCon{c, Json.less(t)}

def Http.pool.go(pool: List<&2, node.Pend>) -> String:
  match pool:
    case Nil{}:
      ""
    case node.Pend{t, key, used, late, told} <> pool:
      text = Json.less(Json.tx(t, None{}, None{}))
      used = String.concat([",\"used\":", U32.show(used), "},"])
      String.concat([text, used, Http.pool.go(pool)])

def Http.pool(+n: node.Node, +name: String, +got: List<&2, chain.Near>) ->
  Maybe<&2, String>:
  from = word.U64.size(Http.from(name, word.U64.zero()))
  pool = List.drop(&2, node.Pend, node.Node.get.pool(n), from)
  text = Http.pool.go(List.take(&2, node.Pend, pool, HTTP_PAGE()))
  Some{Json.list(text)}

# A Tx's name is the hash of the bytes that came: Node.tx takes no byte more
# than a Tx.
def Http.post.hash(data: bytes.Bytes, ok: Bool) -> String:
  match ok:
    case False{}:
      ""
    case True{}:
      Json.hash("hash", hash.Hash.of(data))

def Http.post.end(+data: bytes.Bytes, r: node.Node & Bool) ->
  node.Node & Maybe<&2, String>:
  match r:
    case (+n, +ok):
      text = String.concat([
        "{",
        Json.numb("ok", word.U64.from_u32(Bool.to_u32(ok))),
        Http.post.hash(data, ok),
        Json.text("why", node.Node.get.why(n))
      ])
      Http.says(n, Json.close(text, '}'))

def Http.post.go(+n: node.Node, data: Maybe<&2, bytes.Bytes>) ->
  node.Node & Maybe<&2, String>:
  match data:
    case None{}:
      Http.post.end(bytes.BNil{}, (node.Node.set.why(n, "not hex"), False{}))
    case Some{+data}:
      Http.post.end(data, node.Node.tx(n, data, None{}))

def Http.post(+n: node.Node, +hex: String) ->
  node.Node & Maybe<&2, String>:
  Http.post.go(n, bytes.Hex.read(hex))

# The Book's files
# ----------------

# GET /book?from=N: HTTP_PAGE files of the Book at most, from the one of the
# entry N, as the C's: each reached as a Tx reaches it, from the genesis's Book
# and with no count of work (the explorer is no Tx: what it reaches, nothing
# keeps), a file not in memory read from the Book's files under `dir`. The one
# answer that reads the Book's files: Http.answers makes it, no route.

# `{"from":F,"size":S,"names":[..],"text":T},`: a file of S entries whose
# first is numbered F and is the Book's index `first`.
def Http.book.json(
  +book: nanobend.Book, +from: word.U64, +first: U32, +size: U32, text: String
) -> String:
  json = String.concat([
    "{",
    Json.numb("from", from),
    Json.numb("size", word.U64.from_u32(size)),
    Json.names(book, first, size),
    Json.text("text", text)
  ])
  String.append(Json.close(json, '}'), ",")

def Http.book.text(r: Maybe<&2, vm.Read>) -> String:
  match r:
    case None{}:
      ""
    case Some{vm.Read{n, from, text}}:
      nanobend.String.cut(text)

# v with the file of the entry `at` reached, each file that it needs read from
# the disk (one more each time), or None if the reach fails.
def Http.book.reached(
  +dir: String, +v: vm.Vm, r: Result<&2, &2, exec.Stop, exec.Reached>,
  again: vm.Vm -> IO(Maybe<&2, vm.Vm>)
) -> IO(Maybe<&2, vm.Vm>):
  match r:
    case Done{exec.Reached{w, left}}:
      IO.pure(Maybe<&2, vm.Vm>, Some{w})
    case Fail{exec.Unread{+n, w}}:
      do IO<Maybe<&2, vm.Vm>>:
        f : vm.Read <- disk.Disk.read.file(dir, n)
        again(vm.Vm.read.put(v, f))
    case Fail{_}:
      IO.pure(Maybe<&2, vm.Vm>, None{})

def Http.book.reach(+dir: String, k: Nat, +v: vm.Vm, +at: word.U64) -> IO(Maybe<&2, vm.Vm>):
  match k:
    case 0n:
      IO.pure(Maybe<&2, vm.Vm>, None{})
    case 1n+k:
      r = exec.Reach.all(v, Nat.pow(2n, 64n), [at])
      Http.book.reached(dir, v, r, v => Http.book.reach(dir, k, v, at))

# The file of the entry `at`, reached in w (the last file loaded, so its
# entries are the Book's last), then the page from the file after it (rest).
def Http.book.next(r: Maybe<&2, vm.Vm>, +at: word.U64, rest: word.U64 -> IO(String)) -> IO(String):
  match r:
    case None{}:
      IO.pure(String, "")
    case Some{+w}:
      +book = vm.Vm.book(w)
      +from = vm.Vm.first(w, nanobend.Book.find(book, at))
      +first = nanobend.Book.find(book, from)
      +size = (nanobend.Book.size(book) - first : U32)
      json = Http.book.json(book, from, first, size, Http.book.text(vm.Vm.read(w, at)))
      do IO<String>:
        more : String <- rest(word.U64.add(from, word.U64.from_u32(size)))
        return String.append(json, more)

def Http.book.genesis(+v: vm.Vm, rest: word.U64 -> IO(String)) -> IO(String):
  +base = vm.BASE()
  json = Http.book.json(vm.Vm.book(v), word.U64.zero(), 0, word.U64.lo(base), vm.GENESIS())
  do IO<String>:
    more : String <- rest(base)
    return String.append(json, more)

def Http.book.far(+dir: String, +v: vm.Vm, +at: word.U64, rest: word.U64 -> IO(String)) -> IO(String):
  do IO<String>:
    r : Maybe<&2, vm.Vm> <- Http.book.reach(dir, Nat.add(2n, word.U64.size(at)), v, at)
    Http.book.next(r, at, rest)

# The genesis's file (`gen`: the entry `at` is one of its), or another.
def Http.book.one(+dir: String, +v: vm.Vm, +at: word.U64, gen: Bool, rest: word.U64 -> IO(String)) -> IO(String):
  match gen:
    case True{}:
      Http.book.genesis(v, rest)
    case False{}:
      Http.book.far(dir, v, at, rest)

# The page's files from the one of the entry `at` on, k of them at most; v
# holds the genesis's Book alone.
def Http.book.page(+dir: String, k: Nat, +v: vm.Vm, +at: word.U64) -> IO(String):
  match k:
    case 0n:
      IO.pure(String, "")
    case 1n+k:
      word.Bool.if(
        IO(String),
        word.U64.is_le(vm.Vm.len(v), at),
        u => IO.pure(String, ""),
        u => Http.book.one(dir, v, at, word.U64.is_lt(at, vm.BASE()), a => Http.book.page(dir, k, v, a))
      )

# Each route, in the order they are tried.
def ROUTES() -> List<&1, Route>:
  [
    Route{"GET / ", Http.page},
    Route{"GET /info ", Http.info},
    Route{"GET /blocks", Http.blocks},
    Route{"GET /block/", Http.block},
    Route{"GET /tx/", Http.tx},
    Route{"GET /txs ", Http.txs},
    Route{"GET /entry/", Http.entry},
    Route{"GET /pool", Http.pool}
  ]

def Http.answer.name(text: String) -> String:
  match text:
    case SNil{}:
      SNil{}
    case SCon{Chr{+c}, t}:
      word.Bool.if(
        String,
        U32.is_eq(c, 32) || U32.is_eq(c, 13),
        u => SNil{},
        u => SCon{Chr{c}, Http.answer.name(t)}
      )

def Http.answer.body(text: String, +key: String) -> String:
  match text:
    case SNil{}:
      SNil{}
    case SCon{+c, +t}:
      +text = {SCon{c, t} : String}
      word.Bool.if(
        String,
        String.starts_with(text, key),
        u => String.drop(text, String.length(key)),
        u => Http.answer.body(t, key)
      )

def Http.answer.head(ok: Bool, page: Bool, size: Nat) -> String:
  String.concat([
    "HTTP/1.1 ",
    Bool.pick(String, ok, "200 OK", "404 Not Found"),
    "\r\nContent-Type: ",
    Bool.pick(String, page, "text/html", "application/json"),
    "; charset=utf-8\r\nContent-Length: ",
    Nat.show(size),
    "\r\nConnection: close\r\n\r\n"
  ])

def Http.answer.text(page: Bool, out: Maybe<&2, String>) -> String:
  match out:
    case None{}:
      head = Http.answer.head(False{}, page, 19n)
      String.append(head, "{\"why\":\"not found\"}")
    case Some{+out}:
      head = Http.answer.head(True{}, page, String.length(out))
      String.append(head, out)

def Http.answer.go(
  routes: List<&1, Route>, +n: node.Node, +text: String, +got: List<&2, chain.Near>
) -> String:
  match routes:
    case Nil{}:
      Http.answer.text(False{}, None{})
    case Route{+line, serve} <> routes:
      get = U32.is_eq(word.String.at(text, 0n), 71)
      name = Http.answer.name(String.drop(text, String.length(line)))
      body = nanobend.String.cut(Http.answer.body(text, "\r\n\r\n"))
      name = Bool.pick(String, get, name, body)
      page = String.eq(line, "GET / ")
      word.Bool.if(
        String,
        String.starts_with(text, line),
        u => Http.answer.text(page, serve(n, name, got)),
        u => Http.answer.go(routes, n, text, got)
      )

def Http.answer.post(r: node.Node & Maybe<&2, String>) -> node.Node & String:
  match r:
    case (n, out):
      (n, Http.answer.text(False{}, out))

# A POST's body is what comes before its first zero byte: a text, as the C's.
# The one request that gives the node a Tx (POST /tx: Node.tx, or the reason
# said); every other route reads the node and gives none back: its type cannot.
def Http.answer.pick(
  +n: node.Node, +text: String, post: Bool, +got: List<&2, chain.Near>
) -> node.Node & String:
  match post:
    case True{}:
      body = nanobend.String.cut(Http.answer.body(text, "\r\n\r\n"))
      Http.answer.post(Http.post(n, body))
    case False{}:
      (n, Http.answer.go(ROUTES(), n, text, got))

def Http.answer(+n: node.Node, +text: String, +got: List<&2, chain.Near>) ->
  node.Node & String:
  Http.answer.pick(n, text, String.starts_with(text, "POST /tx "), got)

# The blocks that a request names, which its answer shows: the best block, a
# page of blocks, or one.
def Http.wants(+n: node.Node, +text: String) -> List<&2, chain.Link>:
  +c = node.Node.get.chain(n)
  +info = String.starts_with(text, "GET /info ")
  +page = String.starts_with(text, "GET /blocks")
  +one = String.starts_with(text, "GET /block/")
  +name = Http.answer.name(String.drop(text, 11n))
  word.Bool.if(
    List<&2, chain.Link>,
    info,
    u => [chain.Chain.link(c, chain.Chain.at(c))],
    u => word.Bool.if(
      List<&2, chain.Link>,
      page,
      u => Http.blocks.links(HTTP_PAGE(), c, Http.blocks.from(n, name)),
      u => word.Bool.if(
        List<&2, chain.Link>,
        one,
        u => [Http.block.link(n, name, hash.Hash.read(name))],
        u => Nil{}
      )
    )
  )

# The blocks named, each read from the file at `path`, in their order.
def Http.read(+path: String, links: List<&2, chain.Link>) ->
  IO(List<&2, chain.Near>):
  match links:
    case Nil{}:
      IO.pure(List<&2, chain.Near>, Nil{})
    case +l <> links:
      do IO<List<&2, chain.Near>>:
        b : block.Block <- chain.Link.read(path, l)
        got : List<&2, chain.Near> <- Http.read(path, links)
        return chain.Near{chain.NOWHERE(), b, Nil{}} <> got

def Http.whole.find(text: String, +key: String, +at: Nat) -> Maybe<&2, Nat>:
  match text:
    case SNil{}:
      None{}
    case SCon{+c, +t}:
      word.Bool.if(
        Maybe<&2, Nat>,
        String.starts_with(SCon{c, t}, key),
        u => Some{at},
        u => Http.whole.find(t, key, 1n+at)
      )

def Http.whole.end(
  +text: String, +size: Nat, body: Maybe<&2, Nat>, len: Maybe<&2, Nat>
) -> Bool:
  match body len:
    case None{} _:
      False{}
    case Some{body} None{}:
      Nat.is_le(Nat.add(body, 4n), size)
    case Some{+body} Some{+len}:
      more = word.U64.numb(String.drop(text, Nat.add(len, 15n)), 10)
      more = Bool.pick(Nat, Nat.is_lt(len, body), word.U64.size(more), 0n)
      Nat.is_le(Nat.add(Nat.add(body, 4n), more), size)

# Whole: its head, and its Content-Length of body. The head is looked for before
# the first zero byte, as the C's: a request with one in its head is never
# whole.
def Http.whole(+text: String) -> Bool:
  +head = nanobend.String.cut(text)
  body = Http.whole.find(head, "\r\n\r\n", 0n)
  len = Http.whole.find(String.to_lower(head), "content-length:", 0n)
  Http.whole.end(head, String.length(text), body, len)

def Http.Came() -> Type:
  Result<&1, &1, U32 & String, Maybe<&1, List<&2, U32>>>

def Http.Read() -> Type:
  Socket & Poll<&1, &1, Http.Came(), Unit>

def Http.Went() -> Type:
  Result<&1, &1, (U32 & String) & List<&2, U32>, Unit>

def Http.Sent() -> Type:
  Socket & Poll<&1, &1, Http.Went(), List<&2, U32>>

def Http.Took() -> Type:
  Listener & Poll<&1, &1, Result<&1, &1, U32 & String, Socket>, Unit>

def Http.shut(sock: Socket) -> IO(Maybe<&1, Got>):
  do IO<Maybe<&1, Got>>:
    Socket.close(sock)
    return None{}

def Http.keep(
  sock: Socket, since: word.U64, text: String, out: List<&2, U32>
) -> IO(Maybe<&1, Got>):
  IO.pure(Maybe<&1, Got>, Some{Kept{Conn{sock, since, text, out}}})

def Http.serve.took(
  sock: Socket, since: word.U64, text: String, whole: Bool, full: Bool
) -> IO(Maybe<&1, Got>):
  match whole full:
    case True{} _:
      IO.pure(Maybe<&1, Got>, Some{Asked{sock, since, text}})
    case False{} True{}:
      Http.shut(sock)
    case False{} False{}:
      Http.keep(sock, since, text, Nil{})

def Http.serve.old(
  sock: Socket,
  since: word.U64,
  text: String,
  out: List<&2, U32>,
  old: Bool
) -> IO(Maybe<&1, Got>):
  match old:
    case True{}:
      Http.shut(sock)
    case False{}:
      Http.keep(sock, since, text, out)

# Dropped if it closed, sent too much, or sent nothing and is HTTP_WAIT old.
def Http.serve.read(
  +now: word.U64,
  +since: word.U64,
  +text: String,
  got: Http.Read()
) -> IO(Maybe<&1, Got>):
  match got:
    case (sock, Ready{Done{Some{data}}}):
      more = exec.Bytes.text(bytes.Bytes.from_list(data))
      +text = String.append(text, more)
      full = Nat.is_ge(String.length(text), 65535n)
      Http.serve.took(sock, since, text, Http.whole(text), full)
    case (sock, Ready{Done{None{}}}):
      Http.shut(sock)
    case (sock, Ready{Fail{why}}):
      Http.shut(sock)
    case (sock, Wait{unit}):
      old = word.U64.is_lt(HTTP_WAIT(), word.U64.sub(now, since))
      Http.serve.old(sock, since, text, Nil{}, old)

# Dropped if all went, or none could, or none did and it is HTTP_WAIT old.
def Http.serve.wrote(
  +now: word.U64,
  +since: word.U64,
  text: String,
  +left: Nat,
  sent: Http.Sent()
) -> IO(Maybe<&1, Got>):
  match sent:
    case (sock, Ready{Done{unit}}):
      Http.shut(sock)
    case (sock, Ready{Fail{why}}):
      Http.shut(sock)
    case (sock, Wait{+rest}):
      still = Nat.is_eq(List.length(&2, U32, rest), left)
      old = word.U64.is_lt(HTTP_WAIT(), word.U64.sub(now, since))
      Http.serve.old(sock, since, text, rest, still && old)

def Http.serve.one(+now: word.U64, c: Conn) -> IO(Maybe<&1, Got>):
  match c:
    case Conn{sock, +since, +text, Nil{}}:
      room = U32.from_nat(Nat.sub(65535n, String.length(text)))
      do IO<Maybe<&1, Got>>:
        got : Http.Read() <- TCP.try_recv_bytes(sock, room, 0)
        Http.serve.read(now, since, text, got)
    case Conn{sock, +since, text, b <> out}:
      +out = {b <> out : List<&2, U32>}
      left = List.length(&2, U32, out)
      do IO<Maybe<&1, Got>>:
        sent : Http.Sent() <- TCP.try_send_bytes(sock, out, 0)
        Http.serve.wrote(now, since, text, left, sent)

# An answer made this turn sent as far as the socket takes it now (its rest the
# next turns): a request is answered in the turn it is read.
def Http.serve.send(+now: word.U64, c: Conn) -> IO(Maybe<&1, Got>):
  match c:
    case Conn{sock, since, text, Nil{}}:
      IO.pure(Maybe<&1, Got>, Some{Kept{Conn{sock, since, text, Nil{}}}})
    case Conn{sock, +since, text, b <> out}:
      +out = {b <> out : List<&2, U32>}
      left = List.length(&2, U32, out)
      do IO<Maybe<&1, Got>>:
        sent : Http.Sent() <- TCP.try_send_bytes(sock, out, 0)
        Http.serve.wrote(now, since, text, left, sent)

def Http.serve.kept(r: Maybe<&1, Got>, rest: List<&1, Conn>) -> List<&1, Conn>:
  match r:
    case None{}:
      rest
    case Some{Kept{c}}:
      c <> rest
    case Some{Asked{sock, since, text}}:
      Conn{sock, since, text, Nil{}} <> rest

def Http.serve.sends(conns: List<&1, Conn>, +now: word.U64) -> IO(List<&1, Conn>):
  match conns:
    case Nil{}:
      IO.pure(List<&1, Conn>, Nil{})
    case c <> conns:
      do IO<List<&1, Conn>>:
        r : Maybe<&1, Got> <- Http.serve.send(now, c)
        rest : List<&1, Conn> <- Http.serve.sends(conns, now)
        return Http.serve.kept(r, rest)

def Http.serve.con(r: Maybe<&1, Got>, rest: List<&1, Got>) -> List<&1, Got>:
  match r:
    case None{}:
      rest
    case Some{g}:
      g <> rest

# Each connection's turn, the first first: what they left.
def Http.serve.all(conns: List<&1, Conn>, +now: word.U64) ->
  IO(List<&1, Got>):
  match conns:
    case Nil{}:
      IO.pure(List<&1, Got>, Nil{})
    case c <> conns:
      do IO<List<&1, Got>>:
        r : Maybe<&1, Got> <- Http.serve.one(now, c)
        rest : List<&1, Got> <- Http.serve.all(conns, now)
        return Http.serve.con(r, rest)

def Http.book(+path: String, +n: node.Node, +text: String) -> IO(String):
  name = Http.answer.name(String.drop(text, 9n))
  at = Http.from(name, word.U64.zero())
  v = vm.Vm.cut(chain.Chain.book(node.Node.get.chain(n)), vm.Vm.genesis())
  do IO<String>:
    page : String <- Http.book.page(disk.Disk.dir(path), HTTP_PAGE(), v, at)
    return Json.list(page)

def Http.answer.book(+path: String, +n: node.Node, +text: String) -> IO(node.Node & String):
  do IO<node.Node & String>:
    page : String <- Http.book(path, n, text)
    return (n, Http.answer.text(False{}, Some{page}))

# A request's answer: GET /book's (Http.book, which reads the Book's files), or
# a route's.
def Http.answer.io(+path: String, +n: node.Node, +text: String, got: List<&2, chain.Near>) ->
  IO(node.Node & String):
  word.Bool.if(
    IO(node.Node & String),
    String.starts_with(text, "GET /book"),
    u => Http.answer.book(path, n, text),
    u => IO.pure(node.Node & String, Http.answer(n, text, got))
  )

def Http.asked.put(
  text: String, g: Got, r: List<&2, String> & List<&1, Got>
) -> List<&2, String> & List<&1, Got>:
  match r:
    case (texts, gots):
      (text <> texts, g <> gots)

# The texts of the requests read (what the driver reads from the disk for
# them first), and the requests as they were.
def Http.asked(gots: List<&1, Got>) -> List<&2, String> & List<&1, Got>:
  match gots:
    case Nil{}:
      (Nil{}, Nil{})
    case Kept{c} <> gots:
      Http.asked.put("", Kept{c}, Http.asked(gots))
    case Asked{sock, since, +text} <> gots:
      Http.asked.put(text, Asked{sock, since, text}, Http.asked(gots))

def Http.answers.made(
  made: node.Node & String,
  rest: node.Node -> List<&2, U32> -> IO(node.Node & List<&1, Conn>)
) -> IO(node.Node & List<&1, Conn>):
  match made:
    case (n, out):
      rest(n, bytes.Bytes.list(bytes.Bytes.print(bytes.BNil{}, out)))

# The requests read answered, the first first, each by the node that the one
# before left (`done`: the connections so far, the last first), with the
# blocks it names read from the file at `path`: the one place where
# http.bend holds a node and gives one back.
def Http.answers(
  +path: String, gots: List<&1, Got>, +n: node.Node, done: List<&1, Conn>
) -> IO(node.Node & List<&1, Conn>):
  match gots:
    case Nil{}:
      IO.pure(node.Node & List<&1, Conn>, (n, List.reverse(&1, Conn, done)))
    case Kept{c} <> gots:
      Http.answers(path, gots, n, c <> done)
    case Asked{sock, since, +text} <> gots:
      +c = node.Node.get.chain(n)
      do IO<node.Node & List<&1, Conn>>:
        got : List<&2, chain.Near> <- Http.read(path, Http.wants(n, text))
        made : node.Node & String <- Http.answer.io(path, n, text, got)
        Http.answers.made(
          made,
          n => out =>
            Http.answers(path, gots, n, Conn{sock, since, text, out} <> done)
        )

def Http.serve.long.con(c: Conn, r: Bool & List<&1, Conn>) ->
  Bool & List<&1, Conn>:
  match r:
    case (long, conns):
      (long, c <> conns)

def Http.serve.long(conns: List<&1, Conn>, room: Nat) ->
  Bool & List<&1, Conn>:
  match conns room:
    case Nil{} _:
      (False{}, Nil{})
    case c <> conns 0n:
      (True{}, c <> conns)
    case c <> conns 1n+room:
      Http.serve.long.con(c, Http.serve.long(conns, room))

# If the connections were 16, the oldest is closed for the new one.
def Http.serve.spot(new: Conn, conns: Bool & List<&1, Conn>) ->
  IO(List<&1, Conn>):
  match conns:
    case (True{}, Conn{sock, since, text, out} <> conns):
      do IO<List<&1, Conn>>:
        Socket.close(sock)
        return List.append(&1, Conn, conns, [new])
    case (full, conns):
      IO.pure(List<&1, Conn>, List.append(&1, Conn, conns, [new]))

def Http.serve.new(conns: List<&1, Conn>, now: word.U64, took: Http.Took()) ->
  IO(Listener & List<&1, Conn>):
  match took:
    case (door, Ready{Done{sock}}):
      new = {Conn{sock, now, "", Nil{}} : Conn}
      do IO<Listener & List<&1, Conn>>:
        conns : List<&1, Conn> <-
          Http.serve.spot(new, Http.serve.long(conns, 15n))
        return (door, conns)
    case (door, Ready{Fail{why}}):
      IO.pure(Listener & List<&1, Conn>, (door, conns))
    case (door, Wait{unit}):
      IO.pure(Listener & List<&1, Conn>, (door, conns))

# A connection taken, if one waits.
def Http.serve.end(door: Listener, +now: word.U64, conns: List<&1, Conn>) ->
  IO(Listener & List<&1, Conn>):
  do IO<Listener & List<&1, Conn>>:
    took : Http.Took() <- TCP.try_accept(door, 0)
    Http.serve.new(conns, now, took)
