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
import ./chain.bend as chain
import ./net.bend as net
import ./node.bend as node
import ./explorer.bend as explorer

# Types
# -----

# What answers the requests that start with `line`: None if it finds
# nothing. It is given what follows the line, or a POST's body.
type Route is Type:
  Route{
    line: String,
    serve: @+n: node.Node -> @+name: String -> node.Node & Maybe<&2, String>
  }

# A connection whose request is still coming, or whose answer (`out`,
# empty before) is still going: what is left of it. `since` is in ms.
type Conn is Type:
  Conn{sock: Socket, since: word.U64, text: String, out: List<&2, U32>}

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

# `"name":n,`.
def Json.numb(name: String, n: word.U64) -> String:
  String.concat(["\"", name, "\":", word.U64.show(n), ","])

# `"name":"hash",`.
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

# `"names":[..],`: those of the Book's `size` entries from `from`.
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

def Json.tx.block(block: Maybe<&2, hash.Hash>) -> String:
  match block:
    case None{}:
      ""
    case Some{h}:
      Json.hash("block_hash", h)

# A Tx; `why` (None: it has not run) and `height` (None: in no block)
# say what became of it.
def Json.tx.at(
  +t: tx.Tx, why: Maybe<&2, String>, height: Maybe<&2, U32>,
  block: Maybe<&2, hash.Hash>
) -> String:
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
        Json.tx.block(block),
        Json.tx.why(why),
        Json.text("body", exec.Bytes.text(body))
      ])
      Json.close(text, '}')

def Json.tx(t: tx.Tx, why: Maybe<&2, String>, height: Maybe<&2, U32>) ->
  String:
  Json.tx.at(t, why, height, None{})

# The limbs of 32 bits of a number, the highest first.
def U128.limbs(x: word.U128) -> List<&2, Nat>:
  match x:
    case word.U128{word.U64{a, b}, word.U64{c, d}}:
      [U32.to_nat(d), U32.to_nat(c), U32.to_nat(b), U32.to_nat(a)]

def U128.show.con(q: Nat, r: List<&2, Nat> & Nat) -> List<&2, Nat> & Nat:
  match r:
    case (limbs, rest):
      (q <> limbs, rest)

# The limbs of a number by 10, and the rest: `rest` is the rest of the
# limbs before these.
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

# x in decimal.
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
    case block.Block{prev, time, nonc, mine, +txns}:
      count = word.U64.from_nat(List.length(&2, tx.Tx, txns))
      size = Nat.add(block.BLOCK_BYTES(), Txns.bytes(txns))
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

# A block; `whole`: with its Txs, each with its result if it ran and the
# block is near.
def Json.block(home: tx.Net, +c: chain.Chain, +place: U32, whole: Bool) ->
  String:
  +l = chain.Chain.link(c, place)
  +prev = chain.Link.prev(l)
  +best = chain.Chain.tip(c)
  +high = chain.Link.high(l)
  +home = home
  first = U32.is_eq(prev, chain.NOWHERE())
  time = chain.Link.time(chain.Chain.link(c, prev))
  time = Bool.pick(word.U64, first, node.Net.start(home), time)
  work = block.Diff.work(block.Diff.at(home, high, time))
  some = U32.is_ne(best, chain.NOWHERE())
  top = chain.Link.high(chain.Chain.link(c, best))
  on = U32.is_eq(chain.Chain.line(c, chain.Link.height(l)), place)
  line = some && word.U64.is_le(high, top) && on
  +near = chain.Chain.near(c, chain.Link.height(l))
  ran = U32.is_eq(chain.Near.place(near), place)
  full = chain.Chain.block(c, place)
  Json.block.text(l, high, line, work, whole, full, chain.Near.why(near), ran)

# The state of a contract is the first 65,535 bytes of its text: the C's
# text has 2^16 bytes of room, the last a zero.
def Json.entry.kind(e: Maybe<&2, state.Entry>) -> String:
  match e:
    case Some{state.User{key, coin}}:
      String.append("\"kind\":\"account\",", Json.hash("key", key))
    case Some{state.Cont{coin, main, +stat}}:
      cells = word.U64.from_nat(nanobend.Val.size(stat))
      String.concat([
        "\"kind\":\"contract\",",
        Json.numb("main", main),
        Json.numb("cells", cells),
        Json.text("stat", String.take(nanobend.Val.show(stat), 65535n))
      ])
    case _:
      "\"kind\":\"none\""

def Entry.coin(e: Maybe<&2, state.Entry>) -> word.U64:
  match e:
    case Some{state.User{key, coin}}:
      coin
    case Some{state.Cont{coin, main, stat}}:
      coin
    case _:
      word.U64.zero()

# An entry: a contract with its state.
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

# What a route says: the node as it was, and its answer.
def Http.says(n: node.Node, text: String) -> node.Node & Maybe<&2, String>:
  (n, Some{text})

# The K of a list's `?from=K`: `none` if the request has none.
def Http.from(+name: String, none: word.U64) -> word.U64:
  asked = word.U64.numb(String.drop(name, 6n), 10)
  Bool.pick(word.U64, String.starts_with(name, "?from="), asked, none)

def Http.page(+n: node.Node, +name: String) ->
  node.Node & Maybe<&2, String>:
  Http.says(n, explorer.EXPLORER())

def Http.info.best(home: tx.Net, +c: chain.Chain) -> String:
  +best = chain.Chain.tip(c)
  word.Bool.if(
    String,
    U32.is_eq(best, chain.NOWHERE()),
    u => "",
    u => String.append("\"best\":", Json.block(home, c, best, False{}))
  )

def Http.info.mine(mine: Maybe<&2, hash.Hash>) -> String:
  match mine:
    case None{}:
      String.append("\"mining\":0,", Json.hash("mine", chain.Hash.none()))
    case Some{mine}:
      String.append("\"mining\":1,", Json.hash("mine", mine))

def Http.info(+n: node.Node, +name: String) ->
  node.Node & Maybe<&2, String>:
  +home = node.Node.get.home(n)
  +c = node.Node.get.chain(n)
  book = nanobend.Book.size(vm.Vm.book(chain.Chain.book(c)))
  pool = List.length(&2, node.Pend, node.Node.get.pool(n))
  peers = node.Net.peers(node.Node.get.net(n))
  peers = List.length(&2, net.Peer, peers)
  clock = word.U64.div(node.Node.get.now(n), word.U64{1000, 0})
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
    Http.info.best(home, c)
  ])
  Http.says(n, Json.close(text, '}'))

# The best line's blocks from the height `from` down, `left` at the most.
def Http.blocks.go(left: Nat, +home: tx.Net, +c: chain.Chain, +from: U32) ->
  String:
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
          Json.block(home, c, chain.Chain.line(c, at), False{}),
          ",",
          Http.blocks.go(left, home, c, at)
        ])
      )

def Http.blocks(+n: node.Node, +name: String) ->
  node.Node & Maybe<&2, String>:
  +top = node.Node.height(n)
  from = Http.from(name, word.U64.sub(top, word.U64{1, 0}))
  +from = word.U64.add(from, word.U64{1, 0})
  from = Bool.pick(word.U64, word.U64.is_lt(from, top), from, top)
  home = node.Node.get.home(n)
  c = node.Node.get.chain(n)
  text = Http.blocks.go(HTTP_PAGE(), home, c, word.U64.lo(from))
  Http.says(n, Json.close(String.append("[", text), ']'))

def Http.block.place(
  +n: node.Node, +name: String, hash: Maybe<&2, hash.Hash>
) -> U32:
  match hash:
    case Some{hash}:
      chain.Chain.find(node.Node.get.chain(n), hash)
    case None{}:
      +at = word.U64.numb(name, 10)
      digit = Char.is_digit(Chr{word.String.at(name, 0n)})
      under = word.U64.is_lt(at, node.Node.height(n))
      place = chain.Chain.line(node.Node.get.chain(n), word.U64.lo(at))
      Bool.pick(U32, digit && under, place, chain.NOWHERE())

def Http.block(+n: node.Node, +name: String) ->
  node.Node & Maybe<&2, String>:
  +place = Http.block.place(n, name, hash.Hash.read(name))
  home = node.Node.get.home(n)
  c = node.Node.get.chain(n)
  word.Bool.if(
    node.Node & Maybe<&2, String>,
    U32.is_eq(place, chain.NOWHERE()),
    u => (n, None{}),
    u => Http.says(n, Json.block(home, c, place, True{}))
  )

# The Tx of a name in a pool.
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

# The Tx of a name among a block's.
def Http.tx.txns(
  txns: List<&2, tx.Tx>, why: List<&2, String>, +name: hash.Hash, +h: U32,
  +block: hash.Hash
) -> Maybe<&2, String>:
  match txns why:
    case Nil{} _:
      None{}
    case +t <> txns Nil{}:
      word.Bool.if(
        Maybe<&2, String>,
        hash.Hash.same(tx.Tx.hash(t), name),
        u => Some{Json.tx.at(t, None{}, Some{h}, Some{block})},
        u => Http.tx.txns(txns, Nil{}, name, h, block)
      )
    case +t <> txns +w <> why:
      word.Bool.if(
        Maybe<&2, String>,
        hash.Hash.same(tx.Tx.hash(t), name),
        u => Some{Json.tx.at(t, Some{w}, Some{h}, Some{block})},
        u => Http.tx.txns(txns, why, name, h, block)
      )

def Http.tx.or(found: Maybe<&2, String>, rest: Unit -> Maybe<&2, String>) ->
  Maybe<&2, String>:
  match found:
    case None{}:
      rest(Unit{})
    case Some{text}:
      Some{text}

# The Txs of the best line's block at a height, if it is near (the last
# applied at its height's place of KEEP): else none.
def Near.txns(+c: chain.Chain, +h: U32) -> List<&2, tx.Tx>:
  +near = chain.Chain.near(c, h)
  on = U32.is_eq(chain.Near.place(near), chain.Chain.line(c, h))
  txns = chain.Block.txns(chain.Near.block(near))
  Bool.pick(List<&2, tx.Tx>, on, txns, Nil{})

# Why each of those Txs' bodies failed.
def Near.whys(c: chain.Chain, h: U32) -> List<&2, String>:
  chain.Near.why(chain.Chain.near(c, h))

# The Tx of a name in the best line's blocks under the height h, `back`
# of them at the most.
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
        u =>
          place = chain.Chain.line(c, at)
          block = chain.Link.hash(chain.Chain.link(c, place))
          Http.tx.or(
            Http.tx.txns(Near.txns(c, at), Near.whys(c, at), name, at, block),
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

def Http.tx(+n: node.Node, +name: String) ->
  node.Node & Maybe<&2, String>:
  (n, Http.tx.go(n, hash.Hash.read(name)))

# A block's Txs, the last first, `left` at the most: their texts, before
# what `rest` gives of the Txs that are left to show.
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

def Http.txs(+n: node.Node, +name: String) ->
  node.Node & Maybe<&2, String>:
  c = node.Node.get.chain(n)
  top = word.U64.lo(node.Node.height(n))
  text = Http.txs.go(U32.to_nat(chain.KEEP()), c, top, HTTP_PAGE())
  Http.says(n, Json.close(String.append("[", text), ']'))

def Http.entry.go(+n: node.Node, addr: Maybe<&2, hash.Hash>) ->
  Maybe<&2, String>:
  match addr:
    case None{}:
      None{}
    case Some{+addr}:
      root = chain.Chain.root(node.Node.get.chain(n))
      Some{Json.entry(addr, state.State.get(root, addr))}

def Http.entry(+n: node.Node, +name: String) ->
  node.Node & Maybe<&2, String>:
  (n, Http.entry.go(n, hash.Hash.read(name)))

# A file's entries: where they start, how many (they end at `end`), their
# names, its text.
def Http.book.file(book: nanobend.Book, k: vm.Kept, end: U32) -> String:
  match k:
    case vm.Kept{text, +from, made}:
      +size = (end - from : U32)
      file = String.concat([
        "{",
        Json.numb("from", word.U64.from_u32(from)),
        Json.numb("size", word.U64.from_u32(size)),
        Json.names(book, from, size),
        Json.text("text", text)
      ])
      String.append(Json.close(file, '}'), ",")

# The files, the first kept first, from the one that holds the Book's
# entry `from` on, `left` at the most.
def Http.book.go(
  files: List<&2, vm.Kept>, +book: nanobend.Book, +from: word.U64, +left: Nat
) -> String:
  match files left:
    case Nil{} _:
      ""
    case _ 0n:
      ""
    case +k <> +files 1n+left:
      +end = vm.Files.end(files, nanobend.Book.size(book))
      word.Bool.if(
        String,
        word.U64.is_lt(from, word.U64.from_u32(end)),
        u => String.append(
          Http.book.file(book, k, end),
          Http.book.go(files, book, word.U64.zero(), left)
        ),
        u => Http.book.go(files, book, from, 1n+left)
      )

def Http.book.of(v: vm.Vm, from: word.U64) -> String:
  match v:
    case vm.Vm{book, files}:
      files = List.reverse(&2, vm.Kept, files)
      text = Http.book.go(files, book, from, HTTP_PAGE())
      Json.close(String.append("[", text), ']')

def Http.book(+n: node.Node, +name: String) ->
  node.Node & Maybe<&2, String>:
  v = chain.Chain.book(node.Node.get.chain(n))
  Http.says(n, Http.book.of(v, Http.from(name, word.U64.zero())))

# A text less its last char.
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

def Http.pool(+n: node.Node, +name: String) ->
  node.Node & Maybe<&2, String>:
  from = word.U64.size(Http.from(name, word.U64.zero()))
  pool = List.drop(&2, node.Pend, node.Node.get.pool(n), from)
  text = Http.pool.go(List.take(&2, node.Pend, pool, HTTP_PAGE()))
  Http.says(n, Json.close(String.append("[", text), ']'))

# The name of a Tx that joined: the hash of the bytes that came, for
# Node.tx takes no byte more than a Tx.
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

# A wallet's Tx: whether it joined the pool, and why not, or that it
# waits for the next block.
def Http.post(+n: node.Node, +hex: String) ->
  node.Node & Maybe<&2, String>:
  Http.post.go(n, bytes.Hex.read(hex))

def Http.check.end(
  +old: nanobend.Book, numbers: Nat, kept: Result<&2, &2, String, vm.Vm>
) -> String:
  match kept:
    case Fail{why}:
      +from = nanobend.Book.size(old)
      cells = vm.Defn.cells(numbers, old, old)
      String.concat([
        "{",
        Json.numb("ok", word.U64.zero()),
        Json.numb("from", word.U64.from_u32(from)),
        Json.numb("size", word.U64.zero()),
        Json.numb("cells", word.Nat.u64(cells)),
        Json.names(old, from, 0),
        Json.text("why", why)
      ])
    case Done{vm.Vm{+book, files}}:
      +from = nanobend.Book.size(old)
      +size = (nanobend.Book.size(book) - from : U32)
      cells = vm.Defn.cells(numbers, old, book)
      String.concat([
        "{",
        Json.numb("ok", word.U64{1, 0}),
        Json.numb("from", word.U64.from_u32(from)),
        Json.numb("size", word.U64.from_u32(size)),
        Json.numb("cells", word.Nat.u64(cells)),
        Json.names(book, from, size),
        Json.text("why", "")
      ])

# Loads a file as a Defn would, says the numbers that its definitions
# would take now and the cells of size that its Defn pays, and forgets it.
# Whether a Tx can carry the file is the wallet's to say, which has the
# Tx.
def Http.check(+n: node.Node, +text: String) ->
  node.Node & Maybe<&2, String>:
  +book = chain.Chain.book(node.Node.get.chain(n))
  numbers = Nat.div(Nat.add(String.length(text), 7n), 8n)
  kept = vm.Vm.keep(book, text)
  said = Http.check.end(vm.Vm.book(book), numbers, kept)
  Http.says(n, Json.close(said, '}'))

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
    Route{"GET /book", Http.book},
    Route{"GET /pool", Http.pool},
    Route{"POST /tx ", Http.post},
    Route{"POST /check ", Http.check}
  ]

# A text up to its first blank or return.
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

# The text after the first place where `key` is in it: all of it if
# nowhere.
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

def Http.answer.end(page: Bool, r: node.Node & Maybe<&2, String>) ->
  node.Node & String:
  match r:
    case (n, None{}):
      head = Http.answer.head(False{}, page, 19n)
      (n, String.append(head, "{\"why\":\"not found\"}"))
    case (n, Some{+out}):
      head = Http.answer.head(True{}, page, String.length(out))
      (n, String.append(head, out))

def Http.answer.go(routes: List<&1, Route>, +n: node.Node, +text: String) ->
  node.Node & String:
  match routes:
    case Nil{}:
      Http.answer.end(False{}, (n, None{}))
    case Route{+line, serve} <> routes:
      get = U32.is_eq(word.String.at(text, 0n), 71)
      name = Http.answer.name(String.drop(text, String.length(line)))
      body = nanobend.String.cut(Http.answer.body(text, "\r\n\r\n"))
      name = Bool.pick(String, get, name, body)
      page = String.eq(line, "GET / ")
      word.Bool.if(
        node.Node & String,
        String.starts_with(text, line),
        u => Http.answer.end(page, serve(n, name)),
        u => Http.answer.go(routes, n, text)
      )

# The answer of a whole request, and the node after it. A POST's body is
# what comes before its first zero byte, if it has one: a text, as the C's.
def Http.answer(n: node.Node, text: String) -> node.Node & String:
  Http.answer.go(ROUTES(), n, text)

# The place where `key` first is in a text, after `at` chars: None if
# nowhere.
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

# Whether a request is whole: its head, and its Content-Length of body.
# The head is looked for in the text before its first zero byte, as the
# C's: a request with one in its head is never whole.
def Http.whole(+text: String) -> Bool:
  +head = nanobend.String.cut(text)
  body = Http.whole.find(head, "\r\n\r\n", 0n)
  len = Http.whole.find(String.to_lower(head), "content-length:", 0n)
  Http.whole.end(head, String.length(text), body, len)

# What Base gives of a socket asked for bytes, of one given bytes, and of
# a listener asked for a connection.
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

# Closes a connection, and forgets its answer.
def Http.shut(n: node.Node, sock: Socket) -> IO(node.Node & Maybe<&1, Conn>):
  do IO<node.Node & Maybe<&1, Conn>>:
    Socket.close(sock)
    return (n, None{})

# A connection that goes on.
def Http.keep(
  n: node.Node,
  sock: Socket,
  since: word.U64,
  text: String,
  out: List<&2, U32>
) -> IO(node.Node & Maybe<&1, Conn>):
  IO.pure(node.Node & Maybe<&1, Conn>, (n, Some{Conn{sock, since, text, out}}))

def Http.serve.made(
  sock: Socket, since: word.U64, text: String, made: node.Node & String
) -> IO(node.Node & Maybe<&1, Conn>):
  match made:
    case (n, out):
      out = bytes.Bytes.list(bytes.Bytes.print(bytes.BNil{}, out))
      Http.keep(n, sock, since, text, out)

def Http.serve.took(
  +n: node.Node,
  sock: Socket,
  since: word.U64,
  +text: String,
  whole: Bool,
  full: Bool
) -> IO(node.Node & Maybe<&1, Conn>):
  match whole full:
    case True{} _:
      Http.serve.made(sock, since, text, Http.answer(n, text))
    case False{} True{}:
      Http.shut(n, sock)
    case False{} False{}:
      Http.keep(n, sock, since, text, Nil{})

def Http.serve.old(
  n: node.Node,
  sock: Socket,
  since: word.U64,
  text: String,
  out: List<&2, U32>,
  old: Bool
) -> IO(node.Node & Maybe<&1, Conn>):
  match old:
    case True{}:
      Http.shut(n, sock)
    case False{}:
      Http.keep(n, sock, since, text, out)

# After a connection was asked for bytes: with more, its answer is made
# if its request is whole now; it is dropped if it closed, sent too much,
# or sent nothing and is HTTP_WAIT old.
def Http.serve.read(
  n: node.Node,
  +now: word.U64,
  +since: word.U64,
  +text: String,
  got: Http.Read()
) -> IO(node.Node & Maybe<&1, Conn>):
  match got:
    case (sock, Ready{Done{Some{data}}}):
      more = exec.Bytes.text(bytes.Bytes.from_list(data))
      +text = String.append(text, more)
      full = Nat.is_ge(String.length(text), 65535n)
      Http.serve.took(n, sock, since, text, Http.whole(text), full)
    case (sock, Ready{Done{None{}}}):
      Http.shut(n, sock)
    case (sock, Ready{Fail{why}}):
      Http.shut(n, sock)
    case (sock, Wait{unit}):
      old = word.U64.is_lt(HTTP_WAIT(), word.U64.sub(now, since))
      Http.serve.old(n, sock, since, text, Nil{}, old)

# After a connection was given what is left of its answer: it is dropped
# if all went, or none could, or none did and it is HTTP_WAIT old.
def Http.serve.wrote(
  n: node.Node,
  +now: word.U64,
  +since: word.U64,
  text: String,
  +left: Nat,
  sent: Http.Sent()
) -> IO(node.Node & Maybe<&1, Conn>):
  match sent:
    case (sock, Ready{Done{unit}}):
      Http.shut(n, sock)
    case (sock, Ready{Fail{why}}):
      Http.shut(n, sock)
    case (sock, Wait{+rest}):
      still = Nat.is_eq(List.length(&2, U32, rest), left)
      old = word.U64.is_lt(HTTP_WAIT(), word.U64.sub(now, since))
      Http.serve.old(n, sock, since, text, rest, still && old)

# A connection's turn: it is read if its answer is not made yet, and else
# written.
def Http.serve.one(n: node.Node, +now: word.U64, c: Conn) ->
  IO(node.Node & Maybe<&1, Conn>):
  match c:
    case Conn{sock, +since, +text, Nil{}}:
      room = U32.from_nat(Nat.sub(65535n, String.length(text)))
      IO.bind(
        Http.Read(),
        node.Node & Maybe<&1, Conn>,
        TCP.try_recv_bytes(sock, room, 0),
        got => Http.serve.read(n, now, since, text, got)
      )
    case Conn{sock, +since, text, b <> out}:
      +out = {b <> out : List<&2, U32>}
      left = List.length(&2, U32, out)
      IO.bind(
        Http.Sent(),
        node.Node & Maybe<&1, Conn>,
        TCP.try_send_bytes(sock, out, 0),
        sent => Http.serve.wrote(n, now, since, text, left, sent)
      )

def Http.serve.cons(c: Conn, r: node.Node & List<&1, Conn>) ->
  node.Node & List<&1, Conn>:
  match r:
    case (n, conns):
      (n, c <> conns)

def Http.serve.con(
  r: node.Node & Maybe<&1, Conn>,
  rest: node.Node -> IO(node.Node & List<&1, Conn>)
) -> IO(node.Node & List<&1, Conn>):
  match r:
    case (n, None{}):
      rest(n)
    case (n, Some{c}):
      IO.bind(
        node.Node & List<&1, Conn>,
        node.Node & List<&1, Conn>,
        rest(n),
        r => IO.pure(node.Node & List<&1, Conn>, Http.serve.cons(c, r))
      )

# Each connection's turn: the node after them, and those that go on.
def Http.serve.all(conns: List<&1, Conn>, n: node.Node, +now: word.U64) ->
  IO(node.Node & List<&1, Conn>):
  match conns:
    case Nil{}:
      IO.pure(node.Node & List<&1, Conn>, (n, Nil{}))
    case c <> conns:
      IO.bind(
        node.Node & Maybe<&1, Conn>,
        node.Node & List<&1, Conn>,
        Http.serve.one(n, now, c),
        r => Http.serve.con(r, n => Http.serve.all(conns, n, now))
      )

def Http.serve.long.con(c: Conn, r: Bool & List<&1, Conn>) ->
  Bool & List<&1, Conn>:
  match r:
    case (long, conns):
      (long, c <> conns)

# The connections, and whether they are more than `room`.
def Http.serve.long(conns: List<&1, Conn>, room: Nat) ->
  Bool & List<&1, Conn>:
  match conns room:
    case Nil{} _:
      (False{}, Nil{})
    case c <> conns 0n:
      (True{}, c <> conns)
    case c <> conns 1n+room:
      Http.serve.long.con(c, Http.serve.long(conns, room))

# The connections with a new one, the last: if they were 16, the oldest
# is closed for it.
def Http.serve.spot(new: Conn, conns: Bool & List<&1, Conn>) ->
  IO(List<&1, Conn>):
  match conns:
    case (True{}, Conn{sock, since, text, out} <> conns):
      do IO<List<&1, Conn>>:
        Socket.close(sock)
        return List.append(&1, Conn, conns, [new])
    case (full, conns):
      IO.pure(List<&1, Conn>, List.append(&1, Conn, conns, [new]))

# After the listener was asked for a connection: a new one takes a place.
def Http.serve.new(conns: List<&1, Conn>, now: word.U64, took: Http.Took()) ->
  IO(Listener & List<&1, Conn>):
  match took:
    case (door, Ready{Done{sock}}):
      new = {Conn{sock, now, "", Nil{}} : Conn}
      IO.bind(
        List<&1, Conn>,
        Listener & List<&1, Conn>,
        Http.serve.spot(new, Http.serve.long(conns, 15n)),
        conns => IO.pure(Listener & List<&1, Conn>, (door, conns))
      )
    case (door, Ready{Fail{why}}):
      IO.pure(Listener & List<&1, Conn>, (door, conns))
    case (door, Wait{unit}):
      IO.pure(Listener & List<&1, Conn>, (door, conns))

def Http.serve.end(
  door: Listener, +now: word.U64, served: node.Node & List<&1, Conn>
) -> IO((Listener & List<&1, Conn>) & node.Node):
  match served:
    case (n, conns):
      IO.bind(
        Http.Took(),
        (Listener & List<&1, Conn>) & node.Node,
        TCP.try_accept(door, 0),
        took => IO.bind(
          Listener & List<&1, Conn>,
          (Listener & List<&1, Conn>) & node.Node,
          Http.serve.new(conns, now, took),
          open => IO.pure((Listener & List<&1, Conn>) & node.Node, (open, n))
        )
      )

# At a turn of the loop: makes the answer of each request that is whole
# now, writes of each answer what its socket takes, drops a connection
# that is answered, closed, sent too much or is HTTP_WAIT old and still,
# and takes a new one, in a free place or in that of the oldest.
def Http.serve(door: Listener, conns: List<&1, Conn>, +n: node.Node) ->
  IO((Listener & List<&1, Conn>) & node.Node):
  +now = node.Node.get.now(n)
  IO.bind(
    node.Node & List<&1, Conn>,
    (Listener & List<&1, Conn>) & node.Node,
    Http.serve.all(conns, n, now),
    served => Http.serve.end(door, now, served)
  )
