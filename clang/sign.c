// Sign
// ====
//
// A Winternitz one-time signature over SHA3-256, 8 bits a chain, with no
// checksum: only a digest whose 32 bytes sum to 4,080 is ever signed, so
// no digest can be turned into another by hashing forward. SPEC.md,
// section 4.
//
//   secret            32 bytes
//   part i            H(secret | i), i in 0 .. 31
//   top i             H^255(part i)
//   key               H(top 0 | .. | top 31)
//   sign of d         H^d[i](part i), for each byte d[i] of the digest
//   key that signed   H(H^(255 - d[i])(sign i) ..)
//
// Signing and checking hash 4,080 times each along the chains. A secret
// signs once: two signatures give a forger, for each chain, the lower of
// two digits.

// Types
// -----

typedef struct {
  u8 byte[1024];
} Sign;

// Constants
// ---------

// What the bytes of a signed digest sum to: half of 32 * 255.
#define SIGN_SUM 4080

// Sign
// ----

// The sum of a digest's 32 bytes.
static u32 hash_sum(Hash digest) {
  u32 sum = 0;
  for (u32 i = 0; i < 32; i++) {
    sum += digest.byte[i];
  }
  return sum;
}

// x hashed n times.
static Hash hash_chain(Hash x, u32 n) {
  for (; n; n--) {
    x = hash_of(x.byte, 32);
  }
  return x;
}

// The secret of chain i.
static Hash sign_part(Hash secret, u32 i) {
  u8 seed[33];
  memcpy(seed, secret.byte, 32);
  seed[32] = (u8)i;
  return hash_of(seed, 33);
}

// The key of a secret: what an account holds, to know its next signature.
static Hash sign_key(Hash secret) {
  u8 tops[1024];
  for (u32 i = 0; i < 32; i++) {
    Hash top = hash_chain(sign_part(secret, i), 255);
    memcpy(tops + 32 * i, top.byte, 32);
  }
  return hash_of(tops, 1024);
}

// The signature of a digest, whose bytes must sum to SIGN_SUM.
static Sign sign_make(Hash secret, Hash digest) {
  Sign s;
  for (u32 i = 0; i < 32; i++) {
    Hash link = hash_chain(sign_part(secret, i), digest.byte[i]);
    memcpy(s.byte + 32 * i, link.byte, 32);
  }
  return s;
}

// Build with -DKINDELIA_SIGN_AVX512 to select eight public hash chains at run time.
#if defined(KINDELIA_SIGN_AVX512) && defined(__x86_64__) && (defined(__GNUC__) || defined(__clang__))
#include "sign_avx512.c"
#endif

// The key whose secret made s for this digest, if a secret did.
static Hash sign_open(const Sign* s, Hash digest) {
  u8 tops[1024];
#ifdef KINDELIA_HAS_SIGN_OPEN8
  if (__builtin_cpu_supports("avx512f")) {
    sign_open8(s->byte, digest.byte, tops);
    return hash_of(tops, sizeof tops);
  }
#endif
  for (u32 i = 0; i < 32; i++) {
    Hash link;
    memcpy(link.byte, s->byte + 32 * i, 32);
    link = hash_chain(link, 255 - digest.byte[i]);
    memcpy(tops + 32 * i, link.byte, 32);
  }
  return hash_of(tops, 1024);
}
