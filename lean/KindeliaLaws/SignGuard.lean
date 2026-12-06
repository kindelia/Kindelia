/-
  KindeliaLaws.SignGuard
  ======================

  Formal verification of Kindelia's constant-sum Winternitz OTS antichain
  and chain-opening correctness (SPEC.md §4, bend/LAWS.bend `sign_opens`
  and `sign_guard`).

  No checksum chains are used: every signed 32-byte digest must satisfy
  `sum(d) = 4080` (= 32 * 255 / 2). Because a forger without the secret can
  only hash links forward (raising byte values `a[i] ≤ b[i]`), the antichain
  property guarantees no distinct valid digest is reachable from another.
  Scope note: `sign_opens_all_chains` proves opening up to the vector of
  per-chain tops (`signTopVec`); the final `H(tops)` key hash
  (`clang/sign.c:62-69` `sign_key`, `SPEC.md §4`, `bend/LAWS.bend:58-62`
  `sign_opens`) is unmodeled and follows by congruence.
-/

import KindeliaLaws.Basic

namespace KindeliaLaws

/-- A single digest byte, carrying its explicit `< 256` bound. -/
structure Byte where
  val : Nat
  lt  : val < 256

theorem Byte.ext {a b : Byte} (h : a.val = b.val) : a = b := by
  cases a with
  | mk av alt =>
    cases b with
    | mk bv blt =>
      cases h
      rfl

/-- Fixed-length tuple vector matching `word.Vec(A, n)` in `bend/word.bend`. -/
def Vec (α : Type) : Nat → Type
  | 0     => PUnit
  | n + 1 => α × Vec α n

/-- Fixed-length byte vector matching `word.Vec(word.Byte, n)` in `bend/LAWS.bend`. -/
abbrev ByteVec (n : Nat) : Type := Vec Byte n

/-- Pointwise order `∀ i, a[i] ≤ b[i]`, matching `Bytes.under` in `bend/LAWS.bend`. -/
def ByteVec.under : (n : Nat) → ByteVec n → ByteVec n → Prop
  | 0,     _,        _        => True
  | n + 1, (x, xs),  (y, ys)  => x.val ≤ y.val ∧ ByteVec.under n xs ys

/-- Sum of all bytes, matching `hash_sum` (`clang/sign.c`) and `Hash.sum.go`. -/
def ByteVec.sum : (n : Nat) → ByteVec n → Nat
  | 0,     _       => 0
  | n + 1, (x, xs) => x.val + ByteVec.sum n xs

/-- Kindelia's constant-sum Winternitz target: half of `32 * 255`. -/
def SIGN_SUM : Nat := 4080

/-- If `a` is pointwise `≤ b`, then `sum a ≤ sum b`. -/
theorem ByteVec.sum_le_of_under :
    (n : Nat) → (a b : ByteVec n) → ByteVec.under n a b → ByteVec.sum n a ≤ ByteVec.sum n b
  | 0,     _,       _,       _ => Nat.le_refl 0
  | n + 1, (_, xs), (_, ys), h =>
    nat_add_le_add h.1 (ByteVec.sum_le_of_under n xs ys h.2)

/-- Constant-sum antichain (`bend/LAWS.bend` `sign_guard`):
    if every byte of `a` is `≤` the corresponding byte of `b`, and both
    vectors have the same byte sum, then `a = b`. -/
theorem sign_guard_antichain :
    (n : Nat) → (a b : ByteVec n) →
    ByteVec.under n a b → ByteVec.sum n a = ByteVec.sum n b → a = b
  | 0,     PUnit.unit, PUnit.unit, _, _    => rfl
  | n + 1, (x, xs),    (y, ys),    h, hsum => by
    have hrest_le : ByteVec.sum n xs ≤ ByteVec.sum n ys :=
      ByteVec.sum_le_of_under n xs ys h.2
    have hpair : x.val = y.val ∧ ByteVec.sum n xs = ByteVec.sum n ys :=
      nat_eq_of_le_of_add_eq h.1 hrest_le hsum
    have hbyte : x = y := Byte.ext hpair.1
    have htail : xs = ys := sign_guard_antichain n xs ys h.2 hpair.2
    rw [hbyte, htail]

/-- Specialized to Kindelia's 32-byte SHA3-256 digests with sum `4080`. -/
theorem sign_guard_digest32 (a b : ByteVec 32)
    (ha : ByteVec.sum 32 a = SIGN_SUM) (hb : ByteVec.sum 32 b = SIGN_SUM)
    (hu : ByteVec.under 32 a b) : a = b :=
  sign_guard_antichain 32 a b hu (Eq.trans ha hb.symm)

/-- Iterated hash chain `H^k(x)`, matching `hash_chain` (`clang/sign.c:46`). -/
def hashChain {α : Type} (H : α → α) : Nat → α → α
  | 0,     x => x
  | k + 1, x => hashChain H k (H x)

theorem hashChain_add {α : Type} (H : α → α) :
    (m n : Nat) → (x : α) →
    hashChain H m (hashChain H n x) = hashChain H (n + m) x
  | _, 0,     x => by
    change hashChain H _ x = hashChain H (0 + _) x
    rw [Nat.zero_add]
  | m, n + 1, x => by
    change hashChain H m (hashChain H n (H x)) = hashChain H ((n + 1) + m) x
    rw [hashChain_add H m n (H x), Nat.succ_add]
    rfl

/-- Winternitz chain opening (`SPEC.md §4`, `bend/LAWS.bend` `sign_opens`):
    hashing link `H^{d}(part)` forward by `255 - d` steps recovers `top = H^{255}(part)`
    for every valid byte `d < 256`. -/
theorem sign_opens_chain {α : Type} (H : α → α) (part : α) (d : Byte) :
    hashChain H (255 - d.val) (hashChain H d.val part) = hashChain H 255 part := by
  rw [hashChain_add H (255 - d.val) d.val part]
  have hle : d.val ≤ 255 := Nat.le_of_lt_succ d.lt
  rw [nat_add_sub_cancel_of_le hle]

/-- `sign_make` across all `n` chains: `link[i] = H^{d[i]}(part[i])`. -/
def signMakeVec {α : Type} (H : α → α) :
    (n : Nat) → Vec α n → ByteVec n → Vec α n
  | 0,     _,       _       => PUnit.unit
  | n + 1, (p, ps), (d, ds) => (hashChain H d.val p, signMakeVec H n ps ds)

/-- `sign_open` across all `n` chains: `top[i] = H^{255 - d[i]}(link[i])`. -/
def signOpenVec {α : Type} (H : α → α) :
    (n : Nat) → Vec α n → ByteVec n → Vec α n
  | 0,     _,       _       => PUnit.unit
  | n + 1, (l, ls), (d, ds) => (hashChain H (255 - d.val) l, signOpenVec H n ls ds)

/-- `sign_key` tops across all `n` chains: `top[i] = H^{255}(part[i])`. -/
def signTopVec {α : Type} (H : α → α) : (n : Nat) → Vec α n → Vec α n
  | 0,     _       => PUnit.unit
  | n + 1, (p, ps) => (hashChain H 255 p, signTopVec H n ps)

/-- Full `n`-chain (and 32-chain) Winternitz opening theorem: `signOpenVec` on
    `signMakeVec` yields the exact `signTopVec` of the secret for every digest. -/
theorem sign_opens_all_chains {α : Type} (H : α → α) :
    (n : Nat) → (parts : Vec α n) → (digest : ByteVec n) →
    signOpenVec H n (signMakeVec H n parts digest) digest = signTopVec H n parts
  | 0,     PUnit.unit, PUnit.unit => rfl
  | n + 1, (p, ps),    (d, ds)    => by
    change (hashChain H (255 - d.val) (hashChain H d.val p),
            signOpenVec H n (signMakeVec H n ps ds) ds)
         = (hashChain H 255 p, signTopVec H n ps)
    rw [sign_opens_chain H p d, sign_opens_all_chains H n ps ds]

/-- Negative control: without pointwise order, two distinct 2-byte
    vectors with equal sum exist (confirming the `under` hypothesis is non-vacuous). -/
theorem sign_guard_needs_under :
    ∃ (a b : ByteVec 2), ByteVec.sum 2 a = ByteVec.sum 2 b ∧ a ≠ b := by
  let b0 : Byte := ⟨0, Nat.zero_lt_succ 255⟩
  let b1 : Byte := ⟨1, Nat.succ_lt_succ (Nat.zero_lt_succ 254)⟩
  refine ⟨(b0, (b1, PUnit.unit)), (b1, (b0, PUnit.unit)), rfl, ?_⟩
  intro h
  exact nat_zero_ne_succ (congrArg (fun v => v.1.val) h)

end KindeliaLaws
