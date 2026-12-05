# Sign
# ====
#
# A Winternitz one-time signature over SHA3-256, 8 bits a chain, with no
# checksum: only a digest whose 32 bytes sum to 4,080 is ever signed, so
# no digest can be turned into another by hashing forward.
#
#   secret            32 bytes
#   part i            H(secret | i), i in 0 .. 31
#   top i             H^255(part i)
#   key               H(top 0 | .. | top 31)
#   sign of d         H^d[i](part i), for each byte d[i] of the digest
#   key that signed   H(H^(255 - d[i])(sign i) ..)
#
# Signing and checking cost 4,080 hashes each. A secret signs once: two
# signatures give a forger, for each chain, the lower of two digits.
#
# Here a Sign is its 32 links, by its type. A count of hashes is a Nat,
# and comes first in Hash.chain, as Bend's proof that it ends wants.

import Base
import ./word.bend as word
import ./bytes.bend as bytes
import ./hash.bend as hash

# Types
# -----

type Sign is Data:
  Sign{link: word.Vec(hash.Hash, 32n)}

# Constants
# ---------

# What the bytes of a signed digest sum to: half of 32 * 255.
def SIGN_SUM() -> Nat:
  4080n

# Sign
# ----

def Hash.sum.go(n: Nat, v: word.Vec(word.Byte, n)) -> Nat:
  match n:
    case 0n:
      0n
    case 1n+p:
      (h, t) = v
      Nat.add(word.Byte.to_nat(h), Hash.sum.go(p, t))

# The sum of a digest's 32 bytes.
def Hash.sum(digest: hash.Hash) -> Nat:
  Hash.sum.go(32n, hash.Hash.bytes(digest))

# x hashed n times.
def Hash.chain(n: Nat, x: hash.Hash) -> hash.Hash:
  match n:
    case 0n:
      x
    case 1n+p:
      x = hash.Hash.of(hash.Bytes.push_hash(bytes.BNil{}, x))
      Hash.chain(p, x)

# The secret of chain i.
def Sign.part(secret: hash.Hash, i: U32) -> hash.Hash:
  seed = hash.Bytes.push_hash(bytes.BNil{}, secret)
  last = word.Byte.from_u32(i)
  hash.Hash.of(bytes.Bytes.push(seed, bytes.BCon{last, bytes.BNil{}}))

# Pushes n hashes.
def Bytes.push_hashes(n: Nat, b: bytes.Bytes, v: word.Vec(hash.Hash, n)) ->
  bytes.Bytes:
  match n:
    case 0n:
      b
    case 1n+p:
      (h, t) = v
      Bytes.push_hashes(p, hash.Bytes.push_hash(b, h), t)

# Reads n hashes.
def Reader.hashes(n: Nat) -> bytes.Read(word.Vec(hash.Hash, n)):
  match n:
    case 0n:
      bytes.Read.pure(Unit, Unit{})
    case 1n+p:
      do bytes.Read<word.Vec(hash.Hash, 1n+p)>:
        h : hash.Hash <- hash.Reader.hash()
        t : word.Vec(hash.Hash, p) <- Reader.hashes(p)
        return (h, t)

# The tops of the n chains from chain i on.
def Sign.key.go(n: Nat, +secret: hash.Hash, +i: U32) ->
  word.Vec(hash.Hash, n):
  match n:
    case 0n:
      Unit{}
    case 1n+p:
      top = Hash.chain(255n, Sign.part(secret, i))
      (top, Sign.key.go(p, secret, (i + 1 : U32)))

# The key of a secret: what an account holds, to know its next signature.
def Sign.key(secret: hash.Hash) -> hash.Hash:
  tops = Sign.key.go(32n, secret, 0)
  hash.Hash.of(Bytes.push_hashes(32n, bytes.BNil{}, tops))

def Sign.make.go(
  n: Nat, +secret: hash.Hash, +i: U32, digest: word.Vec(word.Byte, n)
) -> word.Vec(hash.Hash, n):
  match n:
    case 0n:
      Unit{}
    case 1n+p:
      (d, digest) = digest
      link = Hash.chain(word.Byte.to_nat(d), Sign.part(secret, i))
      (link, Sign.make.go(p, secret, (i + 1 : U32), digest))

# The signature of a digest, whose bytes must sum to SIGN_SUM.
def Sign.make(secret: hash.Hash, digest: hash.Hash) -> Sign:
  Sign{Sign.make.go(32n, secret, 0, hash.Hash.bytes(digest))}

def Sign.open.go(
  n: Nat, link: word.Vec(hash.Hash, n), digest: word.Vec(word.Byte, n)
) -> word.Vec(hash.Hash, n):
  match n:
    case 0n:
      Unit{}
    case 1n+p:
      (l, link) = link
      (d, digest) = digest
      top = Hash.chain(word.Byte.to_nat(word.Byte.not(d)), l)
      (top, Sign.open.go(p, link, digest))

# The key whose secret made s for this digest, if a secret did.
def Sign.open(s: Sign, digest: hash.Hash) -> hash.Hash:
  match s:
    case Sign{link}:
      tops = Sign.open.go(32n, link, hash.Hash.bytes(digest))
      hash.Hash.of(Bytes.push_hashes(32n, bytes.BNil{}, tops))
