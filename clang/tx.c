// Tx
// ==
//
// A transaction: a program that an account pays to run once. Its fields,
// its digest and when it is valid: SPEC.md, section 7.
//
//   bytes  = from 32 | next 32 | fees 8 | work 8 | size 8 | salt 8
//          | length of body 8 | body | sign 1,024
//   digest = H(START 8 | LEVEL 8 | bytes before sign)
//   name   = H(bytes)
//
// `next` is the key of the account's next signature (a key signs once);
// `salt` is what the signer tries until the digest's bytes sum to 4,080.

// Types
// -----

// The body is not owned: it lies in the bytes that the Tx was read from,
// and `hash` is the hash of those bytes: only a Tx that was read has it.
typedef struct {
  Hash      from;
  Hash      next;
  u64       fees;
  u64       work;
  u64       size;
  u64       salt;
  const u8* body;
  u64       body_size;
  Sign      sign;
  Hash      hash;
} Tx;

// Constants
// ---------

// The bytes of a Tx with an empty body.
#define TX_BYTES 1128

// Globals
// -------

// The network that this process is of: the second it started, and the
// log2 of its first difficulty.
static u64 START;
static u32 LEVEL;

// Tx
// --

static u64 tx_bytes(const Tx* tx) {
  return TX_BYTES + tx->body_size;
}

// Pushes the fields that are signed: all but the signature.
static void tx_push_head(Bytes* b, const Tx* tx) {
  bytes_push_hash(b, tx->from);
  bytes_push_hash(b, tx->next);
  bytes_push_u64(b, tx->fees);
  bytes_push_u64(b, tx->work);
  bytes_push_u64(b, tx->size);
  bytes_push_u64(b, tx->salt);
  bytes_push_u64(b, tx->body_size);
  bytes_push(b, tx->body, tx->body_size);
}

static void tx_push(Bytes* b, const Tx* tx) {
  tx_push_head(b, tx);
  bytes_push(b, tx->sign.byte, sizeof tx->sign.byte);
}

// Reads a Tx: whether the bytes held one.
static u32 tx_read(Reader* r, Tx* tx) {
  const u8* data = r->data;
  tx->from      = reader_hash(r);
  tx->next      = reader_hash(r);
  tx->fees      = reader_u64(r);
  tx->work      = reader_u64(r);
  tx->size      = reader_u64(r);
  tx->salt      = reader_u64(r);
  tx->body_size = reader_u64(r);
  tx->body      = reader_take(r, tx->body_size);
  const u8* sign = reader_take(r, sizeof tx->sign.byte);
  if (r->bad) {
    return 0;
  }
  memcpy(tx->sign.byte, sign, sizeof tx->sign.byte);
  tx->hash = hash_of(data, r->data - data);
  return 1;
}

static Hash tx_digest(const Tx* tx) {
  Bytes b = {0};
  bytes_push_u64(&b, START);
  bytes_push_u64(&b, LEVEL);
  tx_push_head(&b, tx);
  Hash h = hash_of(b.data, b.size);
  bytes_free(&b);
  return h;
}

// Signs tx with a secret: finds the salt, about 1,000 tries.
static void tx_sign(Tx* tx, Hash secret) {
  Hash digest = tx_digest(tx);
  while (hash_sum(digest) != SIGN_SUM) {
    tx->salt++;
    digest = tx_digest(tx);
  }
  tx->sign = sign_make(secret, digest);
}

// Opens tx's signature: 1, and in *key the key of the secret that signed
// it; or 0 if its digest's bytes do not sum to SIGN_SUM, as no signed
// digest does. The one way a Tx's key is known.
static u32 tx_open(const Tx* tx, Hash* key) {
  Hash digest = tx_digest(tx);
  if (hash_sum(digest) != SIGN_SUM) {
    return 0;
  }
  *key = sign_open(&tx->sign, digest);
  return 1;
}
