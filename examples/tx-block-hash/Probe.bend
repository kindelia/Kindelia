import Base
import ../../bend/bytes.bend as bytes
import ../../bend/block.bend as block
import ../../bend/chain.bend as chain
import ../../bend/hash.bend as hash
import ../../bend/http.bend as http
import ../../bend/node.bend as node
import ../../bend/tx.bend as tx
import ../../bend/vm.bend as vm
import ../../bend/word.bend as word

def pushed(r: chain.Chain & chain.Took) -> chain.Chain:
  match r:
    case (c, _):
      c

def push.go(c: chain.Chain, raw: Maybe<&2, bytes.Bytes>) -> chain.Chain:
  match raw:
    case None{}:
      c
    case Some{b}:
      pushed(chain.Chain.add(tx.Net{word.U64{1000, 0}, word.U64{0, 0}},
        c, b, True{}, word.U64{1100, 0}))

def push(c: chain.Chain, raw: String) -> chain.Chain:
  push.go(c, bytes.Hex.read(raw))

def show(x: Maybe<&2, String>) -> String:
  match x:
    case None{}:
      "null"
    case Some{s}:
      s

def report(+c: chain.Chain, h: U32, name: hash.Hash) -> String:
  show(http.Http.tx.line(U32.to_nat(chain.KEEP()), c, h, name))

def pending.tx(ts: List<&2, tx.Tx>, name: hash.Hash) -> String:
  match ts:
    case Nil{}:
      "null"
    case t <> _:
      show(http.Http.tx.pool(
        [node.Pend{t, hash.Hash.zero(), 0, 0, word.U64{0, 0}}], name))

def pending.block(b: Maybe<&2, block.Block>, name: hash.Hash) -> String:
  match b:
    case None{}:
      "null"
    case Some{b}:
      pending.tx(chain.Block.txns(b), name)

def pending.raw(raw: Maybe<&2, bytes.Bytes>, name: hash.Hash) -> String:
  match raw:
    case None{}:
      "null"
    case Some{b}:
      pending.block(block.Block.read(b), name)

def pending(raw: String, name: hash.Hash) -> String:
  pending.raw(bytes.Hex.read(raw), name)

def run(raw: List<&2, String>, +name: hash.Hash) -> String:
  match raw:
    case genesis <> +a1 <> b1 <> b2 <> b3 <> b4 <> b5 <> Nil{}:
      +start = push(chain.Chain.init(vm.Vm.init()), genesis)
      +a = push(start, a1)
      +b = push(push(a, b1), b2)
      +end = push(push(push(b, b3), b4), b5)
      String.concat(["[", pending(a1, name), ",", report(start, 1, name),
        ",", report(a, 2, name), ",", report(b, 3, name), ",",
        report(end, 6, name), "]"])
    case _:
      "null"
