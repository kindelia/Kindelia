# Hash
# ====
#
# SHA3-256, the chain's one cryptographic primitive: 32 bytes that stand
# for any bytes. An address, a key, a block's and a transaction's name are
# each a Hash. To a program a Hash is four numbers, its bytes 8 by 8, and
# as a number (the proof of work's) it is those bytes, the low one first.
#
# Here a Hash is those four numbers, so hash_numb and hash_from are its
# fields and its constructor. The bytes hashed are a list (bytes.bend);
# the state is one array of 64 numbers of 32 bits: its 200 bytes are slots
# 0 to 49, four bytes a slot, the low one first, and lane i is slots 2i
# (its low half) and 2i + 1 (its high half). The C's keccak is loops over
# lane[25]; here the 50 halves are read once into the parameters of
# Keccak.rounds, a round is written out straight on them, and they are put
# back after the 24th: a read or a write of an array masks its index by a
# size read at run time, and no number has 64 bits, so the C's loops on an
# array of halves cost 3.6 times the C, and this form 1.15 (measured Dec 5
# on the array client, whose def this is). A Bend with a number of 64 bits
# replaces Keccak.keccak and what it calls, and nothing else.

import Base
import ./word.bend as word
import ./bytes.bend as bytes

# Types
# -----

type Hash is Data:
  Hash{a: word.U64, b: word.U64, c: word.U64, d: word.U64}

# Constants
# ---------

# The low and the high half of round i's constant.
def KECCAK_ROUND(i: Nat) -> U32 & U32:
  match i:
    case 0n:
      (1, 0)
    case 1n:
      (32898, 0)
    case 2n:
      (32906, 2147483648)
    case 3n:
      (2147516416, 2147483648)
    case 4n:
      (32907, 0)
    case 5n:
      (2147483649, 0)
    case 6n:
      (2147516545, 2147483648)
    case 7n:
      (32777, 2147483648)
    case 8n:
      (138, 0)
    case 9n:
      (136, 0)
    case 10n:
      (2147516425, 0)
    case 11n:
      (2147483658, 0)
    case 12n:
      (2147516555, 0)
    case 13n:
      (139, 2147483648)
    case 14n:
      (32905, 2147483648)
    case 15n:
      (32771, 2147483648)
    case 16n:
      (32770, 2147483648)
    case 17n:
      (128, 2147483648)
    case 18n:
      (32778, 0)
    case 19n:
      (2147483658, 2147483648)
    case 20n:
      (2147516545, 2147483648)
    case 21n:
      (32896, 2147483648)
    case 22n:
      (2147483649, 0)
    case _:
      (2147516424, 2147483648)

# Keccak
# ------

# The last n of the 24 rounds, k the constant of the first of them; then
# the lanes are put in the array, lane i at slots 2i and 2i + 1.
def Keccak.rounds(
  +n: Nat, k: U32 & U32, a: Array<U32>,
  +l0: U32, +l1: U32, +l2: U32, +l3: U32, +l4: U32,
  +l5: U32, +l6: U32, +l7: U32, +l8: U32, +l9: U32,
  +l10: U32, +l11: U32, +l12: U32, +l13: U32, +l14: U32,
  +l15: U32, +l16: U32, +l17: U32, +l18: U32, +l19: U32,
  +l20: U32, +l21: U32, +l22: U32, +l23: U32, +l24: U32,
  +h0: U32, +h1: U32, +h2: U32, +h3: U32, +h4: U32,
  +h5: U32, +h6: U32, +h7: U32, +h8: U32, +h9: U32,
  +h10: U32, +h11: U32, +h12: U32, +h13: U32, +h14: U32,
  +h15: U32, +h16: U32, +h17: U32, +h18: U32, +h19: U32,
  +h20: U32, +h21: U32, +h22: U32, +h23: U32, +h24: U32
) -> Array<U32>:
  match n:
    case 0n:
      a[0] <- l0
      a[1] <- h0
      a[2] <- l1
      a[3] <- h1
      a[4] <- l2
      a[5] <- h2
      a[6] <- l3
      a[7] <- h3
      a[8] <- l4
      a[9] <- h4
      a[10] <- l5
      a[11] <- h5
      a[12] <- l6
      a[13] <- h6
      a[14] <- l7
      a[15] <- h7
      a[16] <- l8
      a[17] <- h8
      a[18] <- l9
      a[19] <- h9
      a[20] <- l10
      a[21] <- h10
      a[22] <- l11
      a[23] <- h11
      a[24] <- l12
      a[25] <- h12
      a[26] <- l13
      a[27] <- h13
      a[28] <- l14
      a[29] <- h14
      a[30] <- l15
      a[31] <- h15
      a[32] <- l16
      a[33] <- h16
      a[34] <- l17
      a[35] <- h17
      a[36] <- l18
      a[37] <- h18
      a[38] <- l19
      a[39] <- h19
      a[40] <- l20
      a[41] <- h20
      a[42] <- l21
      a[43] <- h21
      a[44] <- l22
      a[45] <- h22
      a[46] <- l23
      a[47] <- h23
      a[48] <- l24
      a[49] <- h24
      a
    case 1n+p:
      (kl, kh) = k
      # Theta. c: each column's five lanes, mixed.
      +cl0 = (l0 .^. (l5 .^. (l10 .^. (l15 .^. l20))) : U32)
      +ch0 = (h0 .^. (h5 .^. (h10 .^. (h15 .^. h20))) : U32)
      +cl1 = (l1 .^. (l6 .^. (l11 .^. (l16 .^. l21))) : U32)
      +ch1 = (h1 .^. (h6 .^. (h11 .^. (h16 .^. h21))) : U32)
      +cl2 = (l2 .^. (l7 .^. (l12 .^. (l17 .^. l22))) : U32)
      +ch2 = (h2 .^. (h7 .^. (h12 .^. (h17 .^. h22))) : U32)
      +cl3 = (l3 .^. (l8 .^. (l13 .^. (l18 .^. l23))) : U32)
      +ch3 = (h3 .^. (h8 .^. (h13 .^. (h18 .^. h23))) : U32)
      +cl4 = (l4 .^. (l9 .^. (l14 .^. (l19 .^. l24))) : U32)
      +ch4 = (h4 .^. (h9 .^. (h14 .^. (h19 .^. h24))) : U32)
      # d: c of the column before, mixed with c of the column after turned by
      # one bit.
      +dl0 = (cl4 .^. ((cl1 << 1n) .|. (ch1 >> 31n)) : U32)
      +dh0 = (ch4 .^. ((ch1 << 1n) .|. (cl1 >> 31n)) : U32)
      +dl1 = (cl0 .^. ((cl2 << 1n) .|. (ch2 >> 31n)) : U32)
      +dh1 = (ch0 .^. ((ch2 << 1n) .|. (cl2 >> 31n)) : U32)
      +dl2 = (cl1 .^. ((cl3 << 1n) .|. (ch3 >> 31n)) : U32)
      +dh2 = (ch1 .^. ((ch3 << 1n) .|. (cl3 >> 31n)) : U32)
      +dl3 = (cl2 .^. ((cl4 << 1n) .|. (ch4 >> 31n)) : U32)
      +dh3 = (ch2 .^. ((ch4 << 1n) .|. (cl4 >> 31n)) : U32)
      +dl4 = (cl3 .^. ((cl0 << 1n) .|. (ch0 >> 31n)) : U32)
      +dh4 = (ch3 .^. ((ch0 << 1n) .|. (cl0 >> 31n)) : U32)
      # t: each lane mixed with the d of its column.
      +tl0 = (l0 .^. dl0 : U32)
      +th0 = (h0 .^. dh0 : U32)
      +tl1 = (l1 .^. dl1 : U32)
      +th1 = (h1 .^. dh1 : U32)
      +tl2 = (l2 .^. dl2 : U32)
      +th2 = (h2 .^. dh2 : U32)
      +tl3 = (l3 .^. dl3 : U32)
      +th3 = (h3 .^. dh3 : U32)
      +tl4 = (l4 .^. dl4 : U32)
      +th4 = (h4 .^. dh4 : U32)
      +tl5 = (l5 .^. dl0 : U32)
      +th5 = (h5 .^. dh0 : U32)
      +tl6 = (l6 .^. dl1 : U32)
      +th6 = (h6 .^. dh1 : U32)
      +tl7 = (l7 .^. dl2 : U32)
      +th7 = (h7 .^. dh2 : U32)
      +tl8 = (l8 .^. dl3 : U32)
      +th8 = (h8 .^. dh3 : U32)
      +tl9 = (l9 .^. dl4 : U32)
      +th9 = (h9 .^. dh4 : U32)
      +tl10 = (l10 .^. dl0 : U32)
      +th10 = (h10 .^. dh0 : U32)
      +tl11 = (l11 .^. dl1 : U32)
      +th11 = (h11 .^. dh1 : U32)
      +tl12 = (l12 .^. dl2 : U32)
      +th12 = (h12 .^. dh2 : U32)
      +tl13 = (l13 .^. dl3 : U32)
      +th13 = (h13 .^. dh3 : U32)
      +tl14 = (l14 .^. dl4 : U32)
      +th14 = (h14 .^. dh4 : U32)
      +tl15 = (l15 .^. dl0 : U32)
      +th15 = (h15 .^. dh0 : U32)
      +tl16 = (l16 .^. dl1 : U32)
      +th16 = (h16 .^. dh1 : U32)
      +tl17 = (l17 .^. dl2 : U32)
      +th17 = (h17 .^. dh2 : U32)
      +tl18 = (l18 .^. dl3 : U32)
      +th18 = (h18 .^. dh3 : U32)
      +tl19 = (l19 .^. dl4 : U32)
      +th19 = (h19 .^. dh4 : U32)
      +tl20 = (l20 .^. dl0 : U32)
      +th20 = (h20 .^. dh0 : U32)
      +tl21 = (l21 .^. dl1 : U32)
      +th21 = (h21 .^. dh1 : U32)
      +tl22 = (l22 .^. dl2 : U32)
      +th22 = (h22 .^. dh2 : U32)
      +tl23 = (l23 .^. dl3 : U32)
      +th23 = (h23 .^. dh3 : U32)
      +tl24 = (l24 .^. dl4 : U32)
      +th24 = (h24 .^. dh4 : U32)
      # Rho and pi. b: lane 0 as it is; each other lane is the lane of the step
      # before, turned by the step's bits (KECCAK_TURN and KECCAK_LANE of
      # clang/hash.c, the first step from lane 1).
      +bl0 = tl0
      +bh0 = th0
      +bl10 = ((tl1 << 1n) .|. (th1 >> 31n) : U32)
      +bh10 = ((th1 << 1n) .|. (tl1 >> 31n) : U32)
      +bl7 = ((tl10 << 3n) .|. (th10 >> 29n) : U32)
      +bh7 = ((th10 << 3n) .|. (tl10 >> 29n) : U32)
      +bl11 = ((tl7 << 6n) .|. (th7 >> 26n) : U32)
      +bh11 = ((th7 << 6n) .|. (tl7 >> 26n) : U32)
      +bl17 = ((tl11 << 10n) .|. (th11 >> 22n) : U32)
      +bh17 = ((th11 << 10n) .|. (tl11 >> 22n) : U32)
      +bl18 = ((tl17 << 15n) .|. (th17 >> 17n) : U32)
      +bh18 = ((th17 << 15n) .|. (tl17 >> 17n) : U32)
      +bl3 = ((tl18 << 21n) .|. (th18 >> 11n) : U32)
      +bh3 = ((th18 << 21n) .|. (tl18 >> 11n) : U32)
      +bl5 = ((tl3 << 28n) .|. (th3 >> 4n) : U32)
      +bh5 = ((th3 << 28n) .|. (tl3 >> 4n) : U32)
      +bl16 = ((th5 << 4n) .|. (tl5 >> 28n) : U32)
      +bh16 = ((tl5 << 4n) .|. (th5 >> 28n) : U32)
      +bl8 = ((th16 << 13n) .|. (tl16 >> 19n) : U32)
      +bh8 = ((tl16 << 13n) .|. (th16 >> 19n) : U32)
      +bl21 = ((th8 << 23n) .|. (tl8 >> 9n) : U32)
      +bh21 = ((tl8 << 23n) .|. (th8 >> 9n) : U32)
      +bl24 = ((tl21 << 2n) .|. (th21 >> 30n) : U32)
      +bh24 = ((th21 << 2n) .|. (tl21 >> 30n) : U32)
      +bl4 = ((tl24 << 14n) .|. (th24 >> 18n) : U32)
      +bh4 = ((th24 << 14n) .|. (tl24 >> 18n) : U32)
      +bl15 = ((tl4 << 27n) .|. (th4 >> 5n) : U32)
      +bh15 = ((th4 << 27n) .|. (tl4 >> 5n) : U32)
      +bl23 = ((th15 << 9n) .|. (tl15 >> 23n) : U32)
      +bh23 = ((tl15 << 9n) .|. (th15 >> 23n) : U32)
      +bl19 = ((th23 << 24n) .|. (tl23 >> 8n) : U32)
      +bh19 = ((tl23 << 24n) .|. (th23 >> 8n) : U32)
      +bl13 = ((tl19 << 8n) .|. (th19 >> 24n) : U32)
      +bh13 = ((th19 << 8n) .|. (tl19 >> 24n) : U32)
      +bl12 = ((tl13 << 25n) .|. (th13 >> 7n) : U32)
      +bh12 = ((th13 << 25n) .|. (tl13 >> 7n) : U32)
      +bl2 = ((th12 << 11n) .|. (tl12 >> 21n) : U32)
      +bh2 = ((tl12 << 11n) .|. (th12 >> 21n) : U32)
      +bl20 = ((th2 << 30n) .|. (tl2 >> 2n) : U32)
      +bh20 = ((tl2 << 30n) .|. (th2 >> 2n) : U32)
      +bl14 = ((tl20 << 18n) .|. (th20 >> 14n) : U32)
      +bh14 = ((th20 << 18n) .|. (tl20 >> 14n) : U32)
      +bl22 = ((th14 << 7n) .|. (tl14 >> 25n) : U32)
      +bh22 = ((tl14 << 7n) .|. (th14 >> 25n) : U32)
      +bl9 = ((th22 << 29n) .|. (tl22 >> 3n) : U32)
      +bh9 = ((tl22 << 29n) .|. (th22 >> 3n) : U32)
      +bl6 = ((tl9 << 20n) .|. (th9 >> 12n) : U32)
      +bh6 = ((th9 << 20n) .|. (tl9 >> 12n) : U32)
      +bl1 = ((th6 << 12n) .|. (tl6 >> 20n) : U32)
      +bh1 = ((tl6 << 12n) .|. (th6 >> 20n) : U32)
      # Chi: each lane mixed with the lane two ahead in its row where the lane
      # one ahead has no bit. Iota: lane 0 mixed with the round's constant.
      Keccak.rounds(
        p, KECCAK_ROUND(Nat.sub(24n, p)), a,
        (bl0 .^. (U32.not(bl1) .&. bl2) .^. kl : U32),
        (bl1 .^. (U32.not(bl2) .&. bl3) : U32),
        (bl2 .^. (U32.not(bl3) .&. bl4) : U32),
        (bl3 .^. (U32.not(bl4) .&. bl0) : U32),
        (bl4 .^. (U32.not(bl0) .&. bl1) : U32),
        (bl5 .^. (U32.not(bl6) .&. bl7) : U32),
        (bl6 .^. (U32.not(bl7) .&. bl8) : U32),
        (bl7 .^. (U32.not(bl8) .&. bl9) : U32),
        (bl8 .^. (U32.not(bl9) .&. bl5) : U32),
        (bl9 .^. (U32.not(bl5) .&. bl6) : U32),
        (bl10 .^. (U32.not(bl11) .&. bl12) : U32),
        (bl11 .^. (U32.not(bl12) .&. bl13) : U32),
        (bl12 .^. (U32.not(bl13) .&. bl14) : U32),
        (bl13 .^. (U32.not(bl14) .&. bl10) : U32),
        (bl14 .^. (U32.not(bl10) .&. bl11) : U32),
        (bl15 .^. (U32.not(bl16) .&. bl17) : U32),
        (bl16 .^. (U32.not(bl17) .&. bl18) : U32),
        (bl17 .^. (U32.not(bl18) .&. bl19) : U32),
        (bl18 .^. (U32.not(bl19) .&. bl15) : U32),
        (bl19 .^. (U32.not(bl15) .&. bl16) : U32),
        (bl20 .^. (U32.not(bl21) .&. bl22) : U32),
        (bl21 .^. (U32.not(bl22) .&. bl23) : U32),
        (bl22 .^. (U32.not(bl23) .&. bl24) : U32),
        (bl23 .^. (U32.not(bl24) .&. bl20) : U32),
        (bl24 .^. (U32.not(bl20) .&. bl21) : U32),
        (bh0 .^. (U32.not(bh1) .&. bh2) .^. kh : U32),
        (bh1 .^. (U32.not(bh2) .&. bh3) : U32),
        (bh2 .^. (U32.not(bh3) .&. bh4) : U32),
        (bh3 .^. (U32.not(bh4) .&. bh0) : U32),
        (bh4 .^. (U32.not(bh0) .&. bh1) : U32),
        (bh5 .^. (U32.not(bh6) .&. bh7) : U32),
        (bh6 .^. (U32.not(bh7) .&. bh8) : U32),
        (bh7 .^. (U32.not(bh8) .&. bh9) : U32),
        (bh8 .^. (U32.not(bh9) .&. bh5) : U32),
        (bh9 .^. (U32.not(bh5) .&. bh6) : U32),
        (bh10 .^. (U32.not(bh11) .&. bh12) : U32),
        (bh11 .^. (U32.not(bh12) .&. bh13) : U32),
        (bh12 .^. (U32.not(bh13) .&. bh14) : U32),
        (bh13 .^. (U32.not(bh14) .&. bh10) : U32),
        (bh14 .^. (U32.not(bh10) .&. bh11) : U32),
        (bh15 .^. (U32.not(bh16) .&. bh17) : U32),
        (bh16 .^. (U32.not(bh17) .&. bh18) : U32),
        (bh17 .^. (U32.not(bh18) .&. bh19) : U32),
        (bh18 .^. (U32.not(bh19) .&. bh15) : U32),
        (bh19 .^. (U32.not(bh15) .&. bh16) : U32),
        (bh20 .^. (U32.not(bh21) .&. bh22) : U32),
        (bh21 .^. (U32.not(bh22) .&. bh23) : U32),
        (bh22 .^. (U32.not(bh23) .&. bh24) : U32),
        (bh23 .^. (U32.not(bh24) .&. bh20) : U32),
        (bh24 .^. (U32.not(bh20) .&. bh21) : U32)
      )

# r is slot i read, the n before it are read next, and x1 to x49 are the 49
# after it: when all 50 are read, the m rounds.
def Keccak.load(
  m: Nat, n: Nat, +i: U32, r: Array<U32> & U32,
  x1: U32, x2: U32, x3: U32, x4: U32, x5: U32, x6: U32, x7: U32,
  x8: U32, x9: U32, x10: U32, x11: U32, x12: U32, x13: U32, x14: U32,
  x15: U32, x16: U32, x17: U32, x18: U32, x19: U32, x20: U32, x21: U32,
  x22: U32, x23: U32, x24: U32, x25: U32, x26: U32, x27: U32, x28: U32,
  x29: U32, x30: U32, x31: U32, x32: U32, x33: U32, x34: U32, x35: U32,
  x36: U32, x37: U32, x38: U32, x39: U32, x40: U32, x41: U32, x42: U32,
  x43: U32, x44: U32, x45: U32, x46: U32, x47: U32, x48: U32, x49: U32
) -> Array<U32>:
  match n:
    case 0n:
      (a, v) = r
      Keccak.rounds(
        m, KECCAK_ROUND(0n), a,
        v, x2, x4, x6, x8, x10, x12, x14, x16, x18, x20, x22, x24, x26, x28,
        x30, x32, x34, x36, x38, x40, x42, x44, x46, x48,
        x1, x3, x5, x7, x9, x11, x13, x15, x17, x19, x21, x23, x25, x27, x29,
        x31, x33, x35, x37, x39, x41, x43, x45, x47, x49
      )
    case 1n+p:
      (a, v) = r
      +j = (i - 1 : U32)
      Keccak.load(
        m, p, j, a[j], v, x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12,
        x13, x14, x15, x16, x17, x18, x19, x20, x21, x22, x23, x24, x25, x26,
        x27, x28, x29, x30, x31, x32, x33, x34, x35, x36, x37, x38, x39, x40,
        x41, x42, x43, x44, x45, x46, x47, x48
      )

# Keccak-f[1600]: the permutation of the 25 lanes.
def Keccak.keccak(a: Array<U32>) -> Array<U32>:
  Keccak.load(
    24n, 49n, 49, a[49], 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
    0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
    0, 0, 0, 0, 0, 0
  )

# Slot i mixed with v.
def Keccak.mix(r: Array<U32> & U32, i: U32, v: U32) -> Array<U32>:
  (a, w) = r
  a[i] <- U32.xor(w, v)

# The state with v mixed into its byte i: state[i] ^= v.
def Keccak.byte(a: Array<U32>, +i: U32, v: U32) -> Array<U32>:
  +s = (i >> 2n : U32)
  n = U32.to_nat((8 * (i .&. 3) : U32))
  Keccak.mix(a[s], s, (v << n : U32))

# Hash
# ----

# The hash of 32 zeros: the C's (Hash){0}.
def Hash.zero() -> Hash:
  Hash{word.U64.zero(), word.U64.zero(), word.U64.zero(), word.U64.zero()}

# The hash that the state's first 8 slots are: r is the n-th read, at slot
# i, the one before it is read next, and b to h are the 7 after it.
def Hash.lanes(
  n: Nat, +i: U32, r: Array<U32> & U32, b: U32, c: U32, d: U32, e: U32,
  f: U32, g: U32, h: U32
) -> Hash:
  match n:
    case 0n:
      (a, v) = r
      Hash{word.U64{v, b}, word.U64{c, d}, word.U64{e, f}, word.U64{g, h}}
    case 1n+p:
      (a, v) = r
      +j = (i - 1 : U32)
      Hash.lanes(p, j, a[j], v, b, c, d, e, f, g)

# The state with the last bytes of data, under four, taken in at byte i,
# and the pads 0x06 and 0x80; then what `out` makes of it.
def Hash.soak.end(
  out: Array<U32> -> Hash, data: bytes.Bytes, +i: U32, a: Array<U32>
) -> Hash:
  match data:
    case bytes.BNil{}:
      out(Keccak.byte(Keccak.byte(a, i, 6), 135, 128))
    case bytes.BCon{h, t}:
      a = Keccak.byte(a, i, word.Byte.to_u32(h))
      Hash.soak.end(out, t, (i + 1 : U32), a)

# Takes data into the state a, four bytes a slot, at slot i of a block
# that lacks `left` slots and one; then its last bytes, the pads, and
# what `out` makes of the state.
def Hash.soak(
  out: Array<U32> -> Hash, data: bytes.Bytes, +left: Nat, +i: U32,
  a: Array<U32>
) -> Hash:
  match data left:
    case bytes.BCon{b, bytes.BCon{c, bytes.BCon{d, bytes.BCon{e, t}}}} 0n:
      a = Keccak.mix(a[33], 33, bytes.Bytes.u32(b, c, d, e))
      Hash.soak(out, t, 33n, 0, Keccak.keccak(a))
    case bytes.BCon{b, bytes.BCon{c, bytes.BCon{d, bytes.BCon{e, t}}}} 1n+p:
      a = Keccak.mix(a[i], i, bytes.Bytes.u32(b, c, d, e))
      Hash.soak(out, t, p, (i + 1 : U32), a)
    case data left:
      Hash.soak.end(out, data, (4 * i : U32), a)

# The hash of a state that holds all its bytes and pads: the last
# permutation, and its first 8 slots.
def Hash.out(a: Array<U32>) -> Hash:
  a = Keccak.keccak(a)
  Hash.lanes(7n, 7, a[7], 0, 0, 0, 0, 0, 0, 0)

# SHA3-256 of data: absorbed 136 bytes at a time, padded with 0x06 and
# 0x80, and the first 32 bytes of the state taken.
def Hash.of(data: bytes.Bytes) -> Hash:
  Hash.soak(a => Hash.out(a), data, 33n, 0, [0 : U32^6n])

def Hash.again.lane(a: Array<U32>, +i: U32, x: word.U64) -> Array<U32>:
  match x:
    case word.U64{lo, hi}:
      +j = (i + 1 : U32)
      a = Keccak.mix(a[i], i, lo)
      Keccak.mix(a[j], j, hi)

# What `out` makes of the state of a hash's 32 bytes: its four numbers
# mixed into the first four lanes, with no byte between, and the pads.
def Hash.again.with(out: Array<U32> -> Hash, h: Hash) -> Hash:
  match h:
    case Hash{a, b, c, d}:
      s = Hash.again.lane([0 : U32^6n], 0, a)
      s = Hash.again.lane(s, 2, b)
      s = Hash.again.lane(s, 4, c)
      s = Hash.again.lane(s, 6, d)
      out(Keccak.byte(Keccak.byte(s, 32, 6), 135, 128))

# The hash of a hash's 32 bytes.
def Hash.again(h: Hash) -> Hash:
  Hash.again.with(a => Hash.out(a), h)

def Hash.same(x: Hash, y: Hash) -> Bool:
  match x y:
    case Hash{a, b, c, d} Hash{e, f, g, h}:
      i = word.U64.is_eq(a, e) && word.U64.is_eq(b, f)
      j = word.U64.is_eq(c, g) && word.U64.is_eq(d, h)
      i && j

# The i-th of a hash's four numbers.
def Hash.numb(h: Hash, i: Nat) -> word.U64:
  match h i:
    case Hash{a, b, c, d} 0n:
      a
    case Hash{a, b, c, d} 1n:
      b
    case Hash{a, b, c, d} 2n:
      c
    case Hash{a, b, c, d} _:
      d

# The 256 bits of a hash, from its first byte's low bit.
def Hash.word(h: Hash) -> Word(256n):
  match h:
    case Hash{a, b, c, d}:
      w = word.Word.join(64n, 64n, word.U64.word(c), word.U64.word(d))
      w = word.Word.join(64n, 128n, word.U64.word(b), w)
      word.Word.join(64n, 192n, word.U64.word(a), w)

# The i-th bit of a hash, from its first byte's low bit: False past its
# last.
def Hash.bit(h: Hash, i: Nat) -> Bool:
  word.Word.bit(256n, Hash.word(h), i)

def Bytes.push_hash(b: bytes.Bytes, h: Hash) -> bytes.Bytes:
  match h:
    case Hash{a, b4, c, d}:
      b = bytes.Bytes.push_u64(b, a)
      b = bytes.Bytes.push_u64(b, b4)
      b = bytes.Bytes.push_u64(b, c)
      bytes.Bytes.push_u64(b, d)

# The hash of a hash and the number after it: 40 bytes.
def Hash.with(h: Hash, n: word.U64) -> Hash:
  Hash.of(bytes.Bytes.push_u64(Bytes.push_hash(bytes.BNil{}, h), n))

# The 32 bytes of a hash.
def Hash.bytes(h: Hash) -> word.Vec(word.Byte, 32n):
  bytes.Bytes.vec(32n, Bytes.push_hash(bytes.BNil{}, h))

# The hash that the next 32 bytes are; if there are not as many, the
# reading is Over from then on, and the hash is 32 zeros, as the C's.
def Reader.hash() -> bytes.Read(Hash):
  do bytes.Read<Hash>:
    a : word.U64 <- bytes.Reader.u64
    b : word.U64 <- bytes.Reader.u64
    c : word.U64 <- bytes.Reader.u64
    d : word.U64 <- bytes.Reader.u64
    bad : Bool <- bytes.Reader.bad
    return Bool.pick(Hash, bad, Hash.zero(), Hash{a, b, c, d})

# A hash as 64 hex digits.
def Hash.text(h: Hash) -> String:
  bytes.Hex.show(Bytes.push_hash(bytes.BNil{}, h))

def Hash.read.if(b: bytes.Bytes, whole: Bool) -> Maybe<&2, Hash>:
  match whole:
    case True{}:
      Some{Pair.fst(Hash, bytes.Reader, Reader.hash()(bytes.Left{b}))}
    case False{}:
      None{}

def Hash.read.go(b: Maybe<&2, bytes.Bytes>) -> Maybe<&2, Hash>:
  match b:
    case None{}:
      None{}
    case Some{+b}:
      Hash.read.if(b, Nat.is_eq(bytes.Bytes.size(b), 32n))

def Hash.read(text: String) -> Maybe<&2, Hash>:
  Hash.read.go(bytes.Hex.read(text))
