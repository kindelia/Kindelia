import Base
import ../bend/bytes.bend as bytes
import ../bend/chain.bend as chain
import ../bend/kindelia.bend as kindelia
import ../bend/tx.bend as tx

# Offline fixtures drive the same single-block disk step as the node loop.
def Settle.steps(k: Nat, +path: String, +net: tx.Net, +c: chain.Chain, ready: Bool) -> IO(chain.Chain):
  match k ready:
    case _ True{}:
      IO.pure(chain.Chain, c)
    case 0n False{}:
      bytes.die(chain.Chain, "fixture did not settle on its best valid block")
    case 1n+k False{}:
      do IO<chain.Chain>:
        +c : chain.Chain <- kindelia.Node.run.step(path, net, chain.Chain.plan(c))
        Settle.steps(k, path, net, c, chain.Chain.stands(c))

def Settle.run(+c: chain.Chain, net: tx.Net) -> IO(chain.Chain):
  Settle.steps(1n+U32.to_nat(chain.Chain.size(c)), "./blocks", net, c, chain.Chain.stands(c))
