import Base
import ../../bend/bytes.bend as bytes
import ../../bend/block.bend as block
import ../../bend/chain.bend as chain
import ../../bend/word.bend as word
import ../../bend/hash.bend as hash
import ../../bend/nanobend.bend as nb
import ../../bend/tx.bend as tx
import ../../bend/state.bend as state
import ../../bend/vm.bend as vm

def network() -> tx.Net:
  tx.Net{word.U64{1000,0}, word.U64.zero()}

def entry(e: Maybe<&2, state.Entry>) -> String:
  match e:
    case None{}:
      "0"
    case Some{state.User{_, coin}}:
      word.U64.show(coin)
    case Some{state.Cont{coin, _, nb.VInj{_, False{}, nb.VNum{n}}}}:
      String.concat([word.U64.show(coin), "/", word.U64.show(n)])
    case _:
      "unexpected"

def key(e: Maybe<&2, state.Entry>) -> String:
  match e:
    case Some{state.User{k, _}}:
      hash.Hash.text(k)
    case _:
      "unexpected"

def reason(why: List<&2, String>) -> String:
  match why:
    case +w <> _:
      Bool.pick(String, String.eq(w, ""), "ok", w)
    case Nil{}:
      "ok"

def trace(+c: chain.Chain, +h: U32, +payer: hash.Hash) -> IO(Unit):
  +root = chain.Chain.state(c)
  +e = state.State.get(root, payer)
  a = hash.Hash.with(payer, word.U64{1,0})
  b = hash.Hash.with(payer, word.U64{2,0})
  child = hash.Hash.with(payer, word.U64{3,0})
  +z = word.U64.zero()
  sink = {hash.Hash{word.U64{99,0},z,z,z} : hash.Hash}
  amount = chain.Link.spent(chain.Chain.link(c, chain.Chain.tip(c)))
  w = chain.Near.why(chain.Chain.near(c,h))
  IO.print(String.concat([U32.show(h), " ", word.U64.show(amount), " ",
    entry(e), " ", entry(state.State.get(root,a)), " ", entry(state.State.get(root,b)), " ",
    entry(state.State.get(root,child)), " ", entry(state.State.get(root,sink)), " ",
    key(e), " ", reason(w)]))

def accepted(+h: U32, +payer: hash.Hash, result: chain.Chain & chain.Took,
             rest: chain.Chain -> hash.Hash -> IO(Unit)) -> IO(Unit):
  match result:
    case (+c, chain.Took{}):
      +p = Bool.pick(hash.Hash,U32.is_eq(h,0),chain.Block.mine(chain.Near.block(chain.Chain.near(c,0))),payer)
      do IO<Unit>:
        trace(c,h,p)
        rest(c)(p)
    case _:
      bytes.die(Unit,"block rejected")

# This fixture is a linear stream with all cells retained in memory.
def laid(r: chain.Chain & Bool) -> chain.Chain & chain.Took:
  match r:
    case (c, True{}):
      (c, chain.Took{})
    case (c, False{}):
      (c, chain.Void{})

def ran(c: chain.Chain, place: U32, b: block.Block, r: chain.Run) -> chain.Chain & chain.Took:
  match r:
    case chain.Ran{d}:
      laid(chain.Chain.lay(c, place, b, d))
    case _:
      (c, chain.Void{})

def planned(plan: chain.Chain & List<&2, U32>, b: block.Block) -> chain.Chain & chain.Took:
  match plan:
    case (+c, +place <> Nil{}):
      +b = b
      ran(c, place, b, chain.Run.start(network(), c, place, b))
    case (c, _):
      (c, chain.Void{})

def run_block(r: chain.Chain & chain.Took, b: Maybe<&2, block.Block>) -> chain.Chain & chain.Took:
  match r b:
    case (c, chain.Took{}) Some{b}:
      planned(chain.Chain.plan(c), b)
    case (c, status) _:
      (c, chain.Void{})

def loaded(dat: Maybe<&2,bytes.Bytes>, +h: U32, c: chain.Chain, payer: hash.Hash, rest: chain.Chain -> hash.Hash -> IO(Unit)) -> IO(Unit):
  match dat:
    case None{}:
      IO.pure(Unit,Unit{})
    case Some{+dat}:
      r = chain.Chain.add(network(),c,dat,True{},word.U64{2000,0})
      accepted(h,payer,run_block(r, block.Block.read(dat)),rest)

def replay(turns: Nat, +h: U32, c: chain.Chain, payer: hash.Hash) -> IO(Unit):
  match turns:
    case 0n:
      IO.pure(Unit,Unit{})
    case 1n+more:
      do IO<Unit>:
        dat : Maybe<&2,bytes.Bytes> <- bytes.Bytes.load(U32.show(h) ++ ".raw")
        loaded(dat,h,c,payer,c => p => replay(more,(h+1 : U32),c,p))

def main() -> IO(Unit):
  replay(64n,0,chain.Chain.init(vm.Vm.init()),hash.Hash.zero())
