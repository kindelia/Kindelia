import Base
import ./word.bend as word
import ./bytes.bend as bytes
import ./hash.bend as hash
import ./state.bend as state
import ./block.bend as block
import ./profile.bend as profile

def Count.offset() -> Nat:
  Bool.pick(Nat, profile.POST_STATE_V1(), 112n, 80n)

def Block.minimum() -> Nat:
  Nat.add(Count.offset(), 8n)

# The transaction decoder is shared by the two formats.
def Block.read(+data: bytes.Bytes) -> Maybe<&2, block.Block>:
  normalized = word.Bool.if(
    bytes.Bytes, profile.POST_STATE_V1(),
    u => bytes.Bytes.push(bytes.Bytes.take(80n, data), bytes.Bytes.drop(112n, data)),
    u => data
  )
  block.Block.read(normalized)

def Block.claim(data: bytes.Bytes) -> hash.Hash:
  r = {bytes.Left{bytes.Bytes.drop(80n, data)} : bytes.Reader}
  Pair.fst(hash.Hash, bytes.Reader, hash.Reader.hash()(r))

def Pack.commit(txs: hash.Hash, post: hash.Hash) -> hash.Hash:
  data = hash.Bytes.push_hash(bytes.BNil{}, txs)
  state.Commit.hash(80, 1, hash.Bytes.push_hash(data, post))

def Block.head(+data: bytes.Bytes) -> bytes.Bytes:
  word.Bool.if(bytes.Bytes, profile.POST_STATE_V1(),
    u => hash.Bytes.push_hash(bytes.Bytes.take(80n, data),
      Pack.commit(hash.Hash.of(bytes.Bytes.drop(112n, data)), Block.claim(data))),
    u => block.Block.head(data))

# A disk record contains its byte length followed by the block.
def Record.read(p: word.U64 & bytes.Reader) -> bytes.Bytes & bytes.Reader:
  match p:
    case (size, r):
      bytes.Reader.take_many(r, size)
