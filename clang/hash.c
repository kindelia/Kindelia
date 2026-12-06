// Hash
// ====
//
// SHA3-256, the chain's one cryptographic primitive: 32 bytes that stand
// for any bytes. An address, a key, a block's and a transaction's name are
// each a Hash. To a program a Hash is four numbers, its bytes 8 by 8, and
// as a number (the proof of work's) it is those bytes, the low one first.

// Types
// -----

typedef struct {
  u8 byte[32];
} Hash;

// Constants
// ---------

static const u64 KECCAK_ROUND[24] = {
  0x0000000000000001, 0x0000000000008082, 0x800000000000808a,
  0x8000000080008000, 0x000000000000808b, 0x0000000080000001,
  0x8000000080008081, 0x8000000000008009, 0x000000000000008a,
  0x0000000000000088, 0x0000000080008009, 0x000000008000000a,
  0x000000008000808b, 0x800000000000008b, 0x8000000000008089,
  0x8000000000008003, 0x8000000000008002, 0x8000000000000080,
  0x000000000000800a, 0x800000008000000a, 0x8000000080008081,
  0x8000000000008080, 0x0000000080000001, 0x8000000080008008,
};

static const u32 KECCAK_TURN[24] = {
  1,  3,  6,  10, 15, 21, 28, 36, 45, 55, 2,  14,
  27, 41, 56, 8,  25, 43, 62, 18, 39, 61, 20, 44,
};

static const u32 KECCAK_LANE[24] = {
  10, 7,  11, 17, 18, 3, 5,  16, 8,  21, 24, 4,
  15, 23, 19, 13, 12, 2, 20, 14, 22, 9,  6,  1,
};

// Hash
// ----

static u64 keccak_roll(u64 x, u32 n) {
  return x << n | x >> (64 - n);
}

// Keccak-f[1600]: the permutation of the 25 lanes, 24 rounds of theta, rho
// and pi, chi, iota. Theta goes from the lanes to b, rho and pi turn b, and
// chi goes back. Each loop is short, rho and pi's 24 steps taken 6 at a
// time, so that clang -O2 writes it out and the lanes stay in registers.
static void keccak(u64 lane[25]) {
  u64 b[25], c[5], d[5];
  for (u32 round = 0; round < 24; round++) {
    for (u32 x = 0; x < 5; x++) {
      c[x] = lane[x] ^ lane[x + 5] ^ lane[x + 10] ^ lane[x + 15] ^ lane[x + 20];
    }
    for (u32 x = 0; x < 5; x++) {
      d[x] = c[(x + 4) % 5] ^ keccak_roll(c[(x + 1) % 5], 1);
    }
    for (u32 y = 0; y < 25; y += 5) {
      for (u32 x = 0; x < 5; x++) {
        b[y + x] = lane[y + x] ^ d[x];
      }
    }
    u64 t = b[1];
    for (u32 i = 0; i < 24; i += 6) {
      for (u32 k = i; k < i + 6; k++) {
        u32 j = KECCAK_LANE[k];
        u64 u = b[j];
        b[j] = keccak_roll(t, KECCAK_TURN[k]);
        t = u;
      }
    }
    for (u32 y = 0; y < 25; y += 5) {
      for (u32 x = 0; x < 5; x++) {
        lane[y + x] = b[y + x] ^ (~b[y + (x + 1) % 5] & b[y + (x + 2) % 5]);
      }
    }
    lane[0] ^= KECCAK_ROUND[round];
  }
}

// SHA3-256 of `size` bytes: absorbed 136 at a time, padded with 0x06 and
// 0x80, and the first 32 bytes of the state taken. The lanes are read as
// bytes, the low one first: so are they on arm64 and x86-64, the machines
// this client is built on.
static Hash hash_of(const u8* data, u64 size) {
  u64  lane[25] = {0};
  u8*  state    = (u8*)lane;
  Hash h;
  for (; size >= 136; data += 136, size -= 136) {
    for (u32 i = 0; i < 136; i++) {
      state[i] ^= data[i];
    }
    keccak(lane);
  }
  for (u32 i = 0; i < size; i++) {
    state[i] ^= data[i];
  }
  state[size] ^= 0x06;
  state[135]  ^= 0x80;
  keccak(lane);
  memcpy(h.byte, state, 32);
  return h;
}

// The hash of a hash and the number after it: 40 bytes.
static Hash hash_with(Hash h, u64 n) {
  u8 seed[40];
  memcpy(seed, h.byte, 32);
  for (u32 i = 0; i < 8; i++) {
    seed[32 + i] = (u8)(n >> 8 * i);
  }
  return hash_of(seed, 40);
}

static u32 hash_same(Hash a, Hash b) {
  return !memcmp(a.byte, b.byte, 32);
}

// The i-th of a hash's four numbers, and the hash of four numbers.
static u64 hash_numb(Hash h, u32 i) {
  u64 n = 0;
  for (u32 k = 0; k < 8; k++) {
    n |= (u64)h.byte[8 * i + k] << 8 * k;
  }
  return n;
}

static Hash hash_from(const u64 numb[4]) {
  Hash h;
  for (u32 i = 0; i < 32; i++) {
    h.byte[i] = (u8)(numb[i / 8] >> 8 * (i % 8));
  }
  return h;
}

// The i-th bit of a hash, from its first byte's low bit.
static u32 hash_bit(Hash h, u32 i) {
  return h.byte[i / 8] >> i % 8 & 1;
}

static void bytes_push_hash(Bytes* b, Hash h) {
  bytes_push(b, h.byte, 32);
}

static Hash reader_hash(Reader* r) {
  Hash h;
  memcpy(h.byte, reader_take(r, 32), 32);
  return h;
}

// A hash as 64 hex digits, in one of a few buffers that take turns: good
// for the arguments of one printf.
static const char* hash_text(Hash h) {
  static char text[8][65];
  static u32  turn;
  turn = (turn + 1) % 8;
  hex_show(h.byte, 32, text[turn]);
  return text[turn];
}

static u32 hash_read(const char* text, Hash* h) {
  return strlen(text) == 64 && hex_read(text, h->byte, 32);
}
