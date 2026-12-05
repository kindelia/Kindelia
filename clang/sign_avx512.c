// Optional AVX-512F verifier, included after hash.c by sign.c.
#define KINDELIA_HAS_SIGN_OPEN8
#include <immintrin.h>

// Eight independent states. a[x + 5*y] holds one lane from each state.
__attribute__((target("avx512f")))
static inline void keccak8_permute(__m512i a[25]) {
  for (unsigned r = 0; r < 24; ++r) {
    __m512i c[5];
    for (unsigned x = 0; x < 5; ++x) {
      __m512i t = _mm512_ternarylogic_epi64(a[x], a[x+5], a[x+10], 0x96);
      c[x] = _mm512_ternarylogic_epi64(t, a[x+15], a[x+20], 0x96);
    }
    for (unsigned x = 0; x < 5; ++x) {
      __m512i d = _mm512_xor_si512(c[(x+4)%5], _mm512_rol_epi64(c[(x+1)%5], 1));
      for (unsigned i = x; i < 25; i += 5) a[i] = _mm512_xor_si512(a[i], d);
    }

    /* Rho and pi visit all non-origin lanes in a single cycle. Literal
     * rotate counts map to vprolq immediates with both GCC and Clang. */
    __m512i t = a[1];
#define KECCAK8_MOVE(dest, rot) do {        \
      __m512i previous = a[dest];           \
      a[dest] = _mm512_rol_epi64(t, rot);   \
      t = previous;                         \
    } while (0)
    KECCAK8_MOVE(10,  1); KECCAK8_MOVE( 7,  3); KECCAK8_MOVE(11,  6);
    KECCAK8_MOVE(17, 10); KECCAK8_MOVE(18, 15); KECCAK8_MOVE( 3, 21);
    KECCAK8_MOVE( 5, 28); KECCAK8_MOVE(16, 36); KECCAK8_MOVE( 8, 45);
    KECCAK8_MOVE(21, 55); KECCAK8_MOVE(24,  2); KECCAK8_MOVE( 4, 14);
    KECCAK8_MOVE(15, 27); KECCAK8_MOVE(23, 41); KECCAK8_MOVE(19, 56);
    KECCAK8_MOVE(13,  8); KECCAK8_MOVE(12, 25); KECCAK8_MOVE( 2, 43);
    KECCAK8_MOVE(20, 62); KECCAK8_MOVE(14, 18); KECCAK8_MOVE(22, 39);
    KECCAK8_MOVE( 9, 61); KECCAK8_MOVE( 6, 20); KECCAK8_MOVE( 1, 44);
#undef KECCAK8_MOVE

    for (unsigned i = 0; i < 25; i += 5) {
      __m512i b0 = a[i], b1 = a[i+1], b2 = a[i+2], b3 = a[i+3], b4 = a[i+4];
      /* LUT 0xd2 computes X ^ (~Y & Z). */
      a[i]   = _mm512_ternarylogic_epi64(b0, b1, b2, 0xd2);
      a[i+1] = _mm512_ternarylogic_epi64(b1, b2, b3, 0xd2);
      a[i+2] = _mm512_ternarylogic_epi64(b2, b3, b4, 0xd2);
      a[i+3] = _mm512_ternarylogic_epi64(b3, b4, b0, 0xd2);
      a[i+4] = _mm512_ternarylogic_epi64(b4, b0, b1, 0xd2);
    }
    a[0] = _mm512_xor_si512(a[0], _mm512_set1_epi64((long long)KECCAK_ROUND[r]));
  }
}

// The signature and its digest are public during verification. Group chains
// with similar work so that the shorter ones leave fewer SIMD lanes idle.
__attribute__((target("avx512f")))
static void sign_open8(const uint8_t signature[1024], const uint8_t digest[32],
                       uint8_t tops[1024]) {
  uint8_t order[32];
  for (unsigned i = 0; i < 32; ++i) {
    unsigned j = i;
    while (j && digest[order[j-1]] < digest[i]) {
      order[j] = order[j-1];
      --j;
    }
    order[j] = i;
  }

  for (unsigned group = 0; group < 32; group += 8) {
    uint64_t words[4][8], lengths[8];
    for (unsigned lane = 0; lane < 8; ++lane) {
      unsigned chain = order[group + lane];
      lengths[lane] = 255u - digest[chain];
      for (unsigned word = 0; word < 4; ++word) {
        memcpy(&words[word][lane], signature + 32*chain + 8*word, 8);
      }
    }

    __m512i value[4];
    for (unsigned word = 0; word < 4; ++word) {
      value[word] = _mm512_loadu_si512(words[word]);
    }
    __m512i stop = _mm512_loadu_si512(lengths);
    for (unsigned step = 1; step <= lengths[7]; ++step) {
      // SHA3-256 of exactly 32 bytes, padded to the 136-byte rate.
      __m512i state[25] = {0};
      for (unsigned word = 0; word < 4; ++word) state[word] = value[word];
      state[4]  = _mm512_set1_epi64(0x06);
      state[16] = _mm512_set1_epi64(INT64_MIN);
      keccak8_permute(state);
      __mmask8 done = _mm512_cmpeq_epi64_mask(stop, _mm512_set1_epi64(step));
      for (unsigned word = 0; word < 4; ++word) {
        value[word] = state[word];
        // Save the endpoint once. A chain of length zero keeps its input.
        if (done) _mm512_mask_storeu_epi64(words[word], done, value[word]);
      }
    }
    for (unsigned lane = 0; lane < 8; ++lane) {
      unsigned chain = order[group + lane];
      for (unsigned word = 0; word < 4; ++word) {
        memcpy(tops + 32*chain + 8*word, &words[word][lane], 8);
      }
    }
  }
}
