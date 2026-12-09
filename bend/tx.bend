# Tx
# ==
#
# A transaction: a program that an account pays to run once.
#
#   Tx = (from, next, fees, work, size, salt, body, sign, hash)
#
#   from   the account that pays, and whose key the signature opens
#   next   the key of that account's next signature: a key signs once
#   fees   what the miner gets, whatever the body does
#   work   the most interactions the body may take
#   size   the most bytes it may add: its own, and 16 per cell of state
#   salt   any number: the signer picks one that makes the digest's bytes
#          sum to 4,080, the only kind of digest that is signed
#   body   a NanoBend file, whose last definition is the main to run
#   sign   the signature of the digest: the hash of the network's two
#          numbers and all the fields before, so a Tx of one network is
#          none on another
#   hash   its name, the hash of the bytes it was read from: only a Tx
#          that was read has it, and no byte of a Tx is of it
#
# Bytes: from 32 | next 32 | fees 8 | work 8 | size 8 | salt 8 | the body's
# length 8 | body | sign 1,024. A Tx's name is the hash of those bytes.
#
# As the C, a read Tx is given the hash of the bytes that it was read
# from, which are those that it pushes (law tx_one).
#
# Here the network's two numbers are no globals: they are a Net, which
# comes first where it is needed. The search for a salt takes the most
# tries it may make, as Bend's proof that it ends wants.

import Base
import ./word.bend as word
import ./bytes.bend as bytes
import ./hash.bend as hash
import ./sign.bend as sign

# Types
# -----

# The network that this process is of: the second it started, and the
# log2 of its first difficulty.
type Net is Data:
  Net{start: word.U64, level: word.U64}

type Tx is Data:
  Tx{
    from: hash.Hash,
    next: hash.Hash,
    fees: word.U64,
    work: word.U64,
    size: word.U64,
    salt: word.U64,
    body: bytes.Bytes,
    sign: sign.Sign,
    hash: hash.Hash
  }

# Constants
# ---------

# The bytes of a Tx with an empty body.
def TX_BYTES() -> Nat:
  1128n

# Tx
# --

def Tx.bytes(tx: Tx) -> Nat:
  match tx:
    case Tx{from, next, fees, work, size, salt, body, sign, name}:
      Nat.add(TX_BYTES(), bytes.Bytes.size(body))

# Pushes the fields that are signed: all but the signature.
def Tx.push_head(b: bytes.Bytes, tx: Tx) -> bytes.Bytes:
  match tx:
    case Tx{from, next, fees, work, size, salt, +body, sign, name}:
      b = hash.Bytes.push_hash(b, from)
      b = hash.Bytes.push_hash(b, next)
      b = bytes.Bytes.push_u64(b, fees)
      b = bytes.Bytes.push_u64(b, work)
      b = bytes.Bytes.push_u64(b, size)
      b = bytes.Bytes.push_u64(b, salt)
      many = word.U64.from_nat(bytes.Bytes.size(body))
      b = bytes.Bytes.push_u64(b, many)
      bytes.Bytes.push(b, body)

def Tx.push(b: bytes.Bytes, +tx: Tx) -> bytes.Bytes:
  match tx:
    case Tx{from, next, fees, work, size, salt, body, sign.Sign{link}, name}:
      sign.Bytes.push_hashes(32n, Tx.push_head(b, tx), link)

# tx with its name: the hash of its bytes.
def Tx.named(+tx: Tx) -> Tx:
  match tx:
    case Tx{from, next, fees, work, size, salt, body, sign, _}:
      name = hash.Hash.of(Tx.push(bytes.BNil{}, tx))
      Tx{from, next, fees, work, size, salt, body, sign, name}

# The bytes left to read, which stay: none once the reading is Over.
def Reader.left(r: bytes.Reader) -> bytes.Bytes & bytes.Reader:
  match r:
    case bytes.Over{}:
      (bytes.BNil{}, bytes.Over{})
    case bytes.Left{+data}:
      (data, bytes.Left{data})

# tx with its name, read from the start of data: the hash of its bytes there.
def Tx.read.name(+tx: Tx, data: bytes.Bytes) -> Tx:
  match tx:
    case Tx{from, next, fees, work, size, salt, body, sign, _}:
      name = hash.Hash.of(bytes.Bytes.take(Tx.bytes(tx), data))
      Tx{from, next, fees, work, size, salt, body, sign, name}

def Tx.read.if(tx: Tx, data: bytes.Bytes, bad: Bool) -> Maybe<&2, Tx>:
  match bad:
    case True{}:
      None{}
    case False{}:
      Some{Tx.read.name(tx, data)}

# Reads a Tx, which has the hash of the bytes read: None if the bytes
# held none.
def Tx.read() -> bytes.Read(Maybe<&2, Tx>):
  do bytes.Read<Maybe<&2, Tx>>:
    data : bytes.Bytes <- Reader.left
    from : hash.Hash <- hash.Reader.hash()
    next : hash.Hash <- hash.Reader.hash()
    fees : word.U64 <- bytes.Reader.u64
    work : word.U64 <- bytes.Reader.u64
    size : word.U64 <- bytes.Reader.u64
    salt : word.U64 <- bytes.Reader.u64
    many : word.U64 <- bytes.Reader.u64
    body : bytes.Bytes <- r => bytes.Reader.take_many(r, many)
    link : word.Vec(hash.Hash, 32n) <- sign.Reader.hashes(32n)
    bad : Bool <- bytes.Reader.bad
    s : sign.Sign = sign.Sign{link}
    tx : Tx = Tx{from, next, fees, work, size, salt, body, s, hash.Hash.zero()}
    return Tx.read.if(tx, data, bad)

def Tx.digest(net: Net, tx: Tx) -> hash.Hash:
  match net:
    case Net{start, level}:
      b = bytes.Bytes.push_u64(bytes.BNil{}, start)
      b = bytes.Bytes.push_u64(b, level)
      hash.Hash.of(Tx.push_head(b, tx))

# A Tx's name: the C's tx.hash.
def Tx.hash(tx: Tx) -> hash.Hash:
  match tx:
    case Tx{from, next, fees, work, size, salt, body, sign, name}:
      name

# tx with the salt after its own.
def Tx.next(tx: Tx) -> Tx:
  match tx:
    case Tx{from, next, fees, work, size, salt, body, sign, name}:
      salt = word.U64.add(salt, word.U64.from_u32(1))
      Tx{from, next, fees, work, size, salt, body, sign, name}

def Tx.sign.if(
  tx: Tx,
  secret: hash.Hash,
  digest: hash.Hash,
  rest: Unit -> Maybe<&2, Tx>,
  fits: Bool
) -> Maybe<&2, Tx>:
  match tx fits:
    case Tx{from, next, fees, work, size, salt, body, _, name} True{}:
      s = sign.Sign.make(secret, digest)
      Some{Tx{from, next, fees, work, size, salt, body, s, name}}
    case _ False{}:
      rest(Unit{})

# Signs tx with a secret: finds the salt, about 1,000 tries, from the one
# it has; None if `tries` were not enough.
def Tx.sign(tries: Nat, +net: Net, +tx: Tx, +secret: hash.Hash) ->
  Maybe<&2, Tx>:
  match tries:
    case 0n:
      None{}
    case 1n+tries:
      +digest = Tx.digest(net, tx)
      fits = Nat.is_eq(sign.Hash.sum(digest), sign.SIGN_SUM())
      Tx.sign.if(
        tx,
        secret,
        digest,
        u => Tx.sign(tries, net, Tx.next(tx), secret),
        fits
      )

def Tx.signed.if(
  tx: Tx, kept: hash.Hash, +key: hash.Hash, +digest: hash.Hash, fits: Bool
) -> Bool:
  match tx fits:
    case Tx{from, next, fees, work, size, salt, body, s, name} True{}:
      word.Bool.if(
        Bool,
        hash.Hash.same(kept, key),
        u => True{},
        u => hash.Hash.same(sign.Sign.open(s, digest), key)
      )
    case _ False{}:
      False{}

# Whether tx is signed by the secret of `key`. `kept` is what its giver
# remembers that the signature opened to: if it is `key`, that saves the
# opening.
def Tx.signed(net: Net, +tx: Tx, kept: hash.Hash, key: hash.Hash) -> Bool:
  +digest = Tx.digest(net, tx)
  fits = Nat.is_eq(sign.Hash.sum(digest), sign.SIGN_SUM())
  Tx.signed.if(tx, kept, key, digest, fits)
