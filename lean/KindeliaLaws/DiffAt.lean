/-
  KindeliaLaws.DiffAt
  ===================

  Formal verification of Kindelia's ASERT difficulty adjustment (`diff_at`,
  `diff_work`, SPEC.md §9, bend/block.bend:106-154, bend/LAWS.bend `diff_least`,
  clang/block.c:89-103 on `main` `034f4b09`).

  Proves over all 2^64 modular differences `ux = height - (time - start) mod 2^64`
  with zero axioms (`[]`):
  1. Unsigned-shift quotient `diffQ ux` (matching `bend/block.bend:106-112`
     `Diff.at.q` and the unsigned-shift C replacement proposed in `#332`)
     equals exact mathematical `floor(toInt64 ux / 1024)`.
  2. `diffQ ux` agrees identically with `bend/block.bend:106-112`'s `Diff.at.q`.
  3. `diffMant ux ∈ [1024, 2047]` and `diffExpo level ux` never overflows `int64_t`
     for any `level < 2^32` (matching C `u32 LEVEL` at `clang/tx.c:70`;
     `SPEC.md §2` (`SPEC.md:75`) and `bend/tx.bend:43-44` type `level` as `U64`).
  4. `1 ≤ diffWork mant expo ≤ 2^127` (`clang/block.c:97-103`,
     `bend/block.bend:129-154`, `bend/LAWS.bend` `diff_least`).
  5. Negative control: models the signed `int64_t` `diff_at` currently on `main`
     (`clang/block.c:89-94`, `034f4b09`) under two's-complement `-O2` wraparound
     of `1023 - x`, proving concrete divergence from `bend/block.bend` / `diffQ`
     at `ux = 2^63 + 1022` (`mant = 2046, work = 1` vs wrapped `mant = 3070,
     work = 2^127`).
-/

import KindeliaLaws.Basic

namespace KindeliaLaws

def U64_MOD  : Nat := 2 ^ 64
def I64_HALF : Nat := 2 ^ 63
def Q_SHIFT  : Nat := 2 ^ 54
def Q_HALF   : Nat := 2 ^ 53
def WORK_CAP : Nat := 2 ^ 127

/-- Two's complement signed `int64_t` value of an unsigned 64-bit integer `ux < 2^64`. -/
def toInt64 (ux : Nat) : Int :=
  if ux < I64_HALF then
    Int.ofNat ux
  else
    Int.ofNat ux - Int.ofNat U64_MOD

/-- Exact modular `u64` difference `height - (time - start) mod 2^64`. -/
def diffUx (start height time : Nat) : Nat :=
  let delta := (time % U64_MOD + (U64_MOD - start % U64_MOD)) % U64_MOD
  (height % U64_MOD + (U64_MOD - delta)) % U64_MOD

/-- Overflow-free unsigned-shift formula for `q = floor(x / 1024)` (proved equal
    to `bend/block.bend:106-112` `Diff.at.q` in `diff_at_matches_bend_q`, and
    matching the C replacement proposed in `#332`):
    `(int64_t)(ux >> 10) - ((ux >> 63) ? ((int64_t)1 << 54) : 0)`. -/
def diffQ (ux : Nat) : Int :=
  if ux < I64_HALF then
    Int.ofNat (ux / 1024)
  else
    Int.ofNat (ux / 1024) - Int.ofNat Q_SHIFT

/-- Exact Bend `Diff.at.q` formula (`bend/block.bend:106-112`) using unsigned
    modular `U64.sub(1023, ux)` followed by unsigned `shrn(_, 10)` and `neg`. -/
def bendDiffQ (ux : Nat) : Int :=
  if ux < I64_HALF then
    Int.ofNat (ux / 1024)
  else
    let subMod := (1023 + (U64_MOD - ux % U64_MOD)) % U64_MOD
    Int.neg (Int.ofNat (subMod / 1024))

/-- Mantissa `1024 + (ux & 1023)` (`SPEC.md §9`). -/
def diffMant (ux : Nat) : Nat :=
  1024 + ux % 1024

/-- Exponent `(int64_t)LEVEL + q - 10` (`SPEC.md §9`). -/
def diffExpo (level ux : Nat) : Int :=
  Int.ofNat level + diffQ ux - Int.ofNat 10

/-- Difficulty as a 128-bit work value, capped at `2^127` and floored at `1`
    (`clang/block.c:97-103`, `bend/block.bend:129-154`). -/
def diffWork (mant : Nat) (expo : Int) : Nat :=
  match expo with
  | Int.ofNat e =>
    if 116 < e then WORK_CAP else mant * 2 ^ e
  | Int.negSucc k =>
    let shift := k + 1
    let n := if shift < 64 then mant / 2 ^ shift else 0
    if n = 0 then 1 else n

theorem diffUx_lt_u64 (start height time : Nat) :
    diffUx start height time < U64_MOD :=
  Nat.mod_lt _ (pow2_pos 64)

theorem mul_1024_q_shift : 1024 * Q_SHIFT = U64_MOD := by
  change 2 ^ 10 * 2 ^ 54 = 2 ^ 64
  exact pow2_add 10 54

theorem mul_1024_q_half : 1024 * Q_HALF = I64_HALF := by
  change 2 ^ 10 * 2 ^ 53 = 2 ^ 63
  exact pow2_add 10 53

/-- Main Euclidean floor theorem: for EVERY `ux < 2^64`,
    `toInt64 ux = 1024 * diffQ ux + (ux % 1024)` with `0 ≤ ux % 1024 < 1024`.
    Uniqueness of Euclidean division implies `diffQ ux = floor(toInt64 ux / 1024)`
    and `ux % 1024 = toInt64 ux mod 1024` across all `2^64` inputs. -/
theorem diff_at_u64_floor_exact (ux : Nat) (_hux : ux < U64_MOD) :
    toInt64 ux = Int.ofNat 1024 * diffQ ux + Int.ofNat (ux % 1024) ∧
    ux % 1024 < 1024 := by
  have hmod_lt : ux % 1024 < 1024 := Nat.mod_lt ux (Nat.zero_lt_succ 1023)
  have hdiv_mod : 1024 * (ux / 1024) + ux % 1024 = ux := nat_div_add_mod ux 1024
  refine ⟨?_, hmod_lt⟩
  unfold toInt64 diffQ
  cases (inferInstance : Decidable (ux < I64_HALF)) with
  | isTrue hlt =>
    rw [ite_true_eq hlt, ite_true_eq hlt]
    change Int.ofNat ux = Int.ofNat (1024 * (ux / 1024) + ux % 1024)
    rw [hdiv_mod]
  | isFalse hnotlt =>
    rw [ite_false_eq hnotlt, ite_false_eq hnotlt]
    rw [int_ofNat_sub_ofNat, int_ofNat_sub_ofNat, int_ofNat_mul_subNatNat,
        int_ofNat_eq_subNatNat (ux % 1024), int_subNatNat_add]
    apply int_subNatNat_eq
    rw [Nat.add_zero, mul_1024_q_shift, hdiv_mod]

/-- Exact parity theorem: unsigned-shift `diffQ ux` equals `bend/block.bend:106-112`'s
    `Diff.at.q` for ALL `ux < 2^64`. -/
theorem diff_at_matches_bend_q (ux : Nat) (hux : ux < U64_MOD) :
    diffQ ux = bendDiffQ ux := by
  unfold diffQ bendDiffQ
  cases (inferInstance : Decidable (ux < I64_HALF)) with
  | isTrue hlt =>
    rw [ite_true_eq hlt, ite_true_eq hlt]
  | isFalse hnotlt =>
    rw [ite_false_eq hnotlt, ite_false_eq hnotlt]
    have hge : I64_HALF ≤ ux := Nat.le_of_not_lt hnotlt
    have hmod_eq : ux % U64_MOD = ux := nat_mod_eq_of_lt hux
    rw [hmod_eq]
    have hq_lt : ux / 1024 < Q_SHIFT := by
      have h : ux < Q_SHIFT * 1024 := by
        rw [Nat.mul_comm, mul_1024_q_shift]
        exact hux
      exact nat_div_lt_of_lt_mul h
    have hq_ge : Q_HALF ≤ ux / 1024 := by
      have h : Q_HALF * 1024 ≤ ux := by
        rw [Nat.mul_comm, mul_1024_q_half]
        exact hge
      have hdiv := nat_div_le_div_right (y := 1024) h
      rw [nat_mul_div_cancel Q_HALF (Nat.zero_lt_succ 1023)] at hdiv
      exact hdiv
    have hq_le : ux / 1024 ≤ Q_SHIFT := Nat.le_of_lt hq_lt
    have hr_lt : ux % 1024 < 1024 := Nat.mod_lt ux (Nat.zero_lt_succ 1023)
    have hr_le : ux % 1024 ≤ 1023 := Nat.le_of_lt_succ hr_lt
    have hdecomp :
        1023 + (U64_MOD - ux) = (Q_SHIFT - ux / 1024) * 1024 + (1023 - ux % 1024) := by
      have h1 : ux + ((Q_SHIFT - ux / 1024) * 1024 + (1023 - ux % 1024)) = 1023 + U64_MOD := by
        have hdm : ux = 1024 * (ux / 1024) + ux % 1024 := (nat_div_add_mod ux 1024).symm
        calc
          ux + ((Q_SHIFT - ux / 1024) * 1024 + (1023 - ux % 1024))
              = (1024 * (ux / 1024) + ux % 1024) + ((Q_SHIFT - ux / 1024) * 1024 + (1023 - ux % 1024)) := by
                rw [← hdm]
          _ = ((ux / 1024) * 1024 + (Q_SHIFT - ux / 1024) * 1024) + (ux % 1024 + (1023 - ux % 1024)) := by
                rw [Nat.mul_comm 1024 (ux / 1024)]
                rw [Nat.add_assoc, Nat.add_left_comm (ux % 1024) ((Q_SHIFT - ux / 1024) * 1024),
                    ← Nat.add_assoc]
          _ = ((ux / 1024 + (Q_SHIFT - ux / 1024)) * 1024) + 1023 := by
                rw [← nat_add_mul, nat_add_sub_cancel_of_le hr_le]
          _ = Q_SHIFT * 1024 + 1023 := by
                rw [nat_add_sub_cancel_of_le hq_le]
          _ = 1023 + U64_MOD := by
                rw [Nat.mul_comm, mul_1024_q_shift, Nat.add_comm]
      have hux_le : ux ≤ U64_MOD := Nat.le_of_lt hux
      have h2 : ux + (1023 + (U64_MOD - ux)) = 1023 + U64_MOD := by
        rw [Nat.add_left_comm, nat_add_sub_cancel_of_le hux_le, Nat.add_comm]
      exact nat_add_left_cancel (Eq.trans h2 h1.symm)
    have hlt_mod : 1023 + (U64_MOD - ux) < U64_MOD := by
      have hsub_le : Q_SHIFT - ux / 1024 ≤ Q_HALF := by
        have hqh : Q_HALF + Q_HALF = Q_SHIFT := by
          change 2 ^ 53 + 2 ^ 53 = 2 ^ 54
          rw [← Nat.mul_two, ← Nat.pow_succ]
        have hsum : Q_HALF + (Q_SHIFT - ux / 1024) ≤ Q_SHIFT := by
          have h := nat_add_le_add_right hq_ge (Q_SHIFT - ux / 1024)
          rw [nat_add_sub_cancel_of_le hq_le] at h
          exact h
        have hsum' : Q_HALF + (Q_SHIFT - ux / 1024) ≤ Q_HALF + Q_HALF := by
          rw [hqh]
          exact hsum
        exact nat_le_of_add_le_add_left hsum'
      have hmul_le : (Q_SHIFT - ux / 1024) * 1024 ≤ I64_HALF := by
        have h := Nat.mul_le_mul_right 1024 hsub_le
        rw [Nat.mul_comm Q_HALF 1024, mul_1024_q_half] at h
        exact h
      have hrem_le : 1023 - ux % 1024 ≤ 1023 := Nat.sub_le 1023 (ux % 1024)
      have htot_le : (Q_SHIFT - ux / 1024) * 1024 + (1023 - ux % 1024) ≤ I64_HALF + 1023 :=
        nat_add_le_add hmul_le hrem_le
      have h1023_lt : I64_HALF + 1023 < U64_MOD := by
        have hhalf : I64_HALF + I64_HALF = U64_MOD := by
          change 2 ^ 63 + 2 ^ 63 = 2 ^ 64
          rw [← Nat.mul_two, ← Nat.pow_succ]
        rw [← hhalf]
        have h1023 : 1023 < I64_HALF :=
          nat_lt_of_sub_eq_succ (k := I64_HALF - 1023 - 1) rfl
        exact Nat.add_lt_add_left h1023 I64_HALF
      rw [hdecomp]
      exact Nat.lt_of_le_of_lt htot_le h1023_lt
    rw [nat_mod_eq_of_lt hlt_mod, hdecomp]
    dsimp only
    have hrem_lt : 1023 - ux % 1024 < 1024 :=
      Nat.lt_of_le_of_lt (Nat.sub_le 1023 _) (Nat.lt_succ_self 1023)
    have hdiv :
        ((Q_SHIFT - ux / 1024) * 1024 + (1023 - ux % 1024)) / 1024 = Q_SHIFT - ux / 1024 :=
      nat_mul_add_div_eq hrem_lt
    rw [hdiv]
    change Int.ofNat (ux / 1024) - Int.ofNat Q_SHIFT = -(Int.ofNat (Q_SHIFT - ux / 1024))
    rw [int_ofNat_sub_ofNat, int_neg_ofNat_eq_subNatNat]
    apply int_subNatNat_eq
    rw [Nat.zero_add]
    exact nat_add_sub_cancel_of_le hq_le

/-- Mantissa always lies in `[1024, 2047]` (`SPEC.md §9`). -/
theorem diff_mant_bounds (ux : Nat) :
    1024 ≤ diffMant ux ∧ diffMant ux ≤ 2047 := by
  unfold diffMant
  refine ⟨Nat.le_add_right 1024 _, ?_⟩
  have h : ux % 1024 ≤ 1023 := Nat.le_of_lt_succ (Nat.mod_lt ux (Nat.zero_lt_succ 1023))
  exact nat_add_le_add_left h 1024

/-- Quotient `diffQ ux` always lies in `[-2^53, 2^53 - 1]` for all `ux < 2^64`. -/
theorem diff_q_bounds (ux : Nat) (hux : ux < U64_MOD) :
    -(Int.ofNat Q_HALF) ≤ diffQ ux ∧ diffQ ux < Int.ofNat Q_HALF := by
  unfold diffQ
  cases (inferInstance : Decidable (ux < I64_HALF)) with
  | isTrue hlt =>
    rw [ite_true_eq hlt]
    have hq_lt : ux / 1024 < Q_HALF := by
      have h : ux < Q_HALF * 1024 := by
        rw [Nat.mul_comm, mul_1024_q_half]
        exact hlt
      exact nat_div_lt_of_lt_mul h
    rw [int_neg_ofNat_eq_subNatNat, int_ofNat_eq_subNatNat (ux / 1024),
        int_ofNat_eq_subNatNat Q_HALF]
    refine ⟨int_subNatNat_le ?_, int_subNatNat_lt ?_⟩
    · rw [Nat.zero_add]
      exact Nat.zero_le _
    · rw [Nat.add_zero, Nat.add_zero]
      exact hq_lt
  | isFalse hnotlt =>
    rw [ite_false_eq hnotlt]
    have hge : I64_HALF ≤ ux := Nat.le_of_not_lt hnotlt
    have hq_ge : Q_HALF ≤ ux / 1024 := by
      have h : Q_HALF * 1024 ≤ ux := by
        rw [Nat.mul_comm, mul_1024_q_half]
        exact hge
      have hdiv := nat_div_le_div_right (y := 1024) h
      rw [nat_mul_div_cancel Q_HALF (Nat.zero_lt_succ 1023)] at hdiv
      exact hdiv
    have hq_lt : ux / 1024 < Q_SHIFT := by
      have h : ux < Q_SHIFT * 1024 := by
        rw [Nat.mul_comm, mul_1024_q_shift]
        exact hux
      exact nat_div_lt_of_lt_mul h
    have hqh : Q_HALF + Q_HALF = Q_SHIFT := by
      change 2 ^ 53 + 2 ^ 53 = 2 ^ 54
      rw [← Nat.mul_two, ← Nat.pow_succ]
    rw [int_neg_ofNat_eq_subNatNat, int_ofNat_sub_ofNat, int_ofNat_eq_subNatNat Q_HALF]
    refine ⟨int_subNatNat_le ?_, int_subNatNat_lt ?_⟩
    · rw [Nat.zero_add, ← hqh]
      exact nat_add_le_add_right hq_ge Q_HALF
    · rw [Nat.add_zero]
      exact Nat.lt_of_lt_of_le hq_lt (Nat.le_add_left Q_SHIFT Q_HALF)

/-- Exponent `(int64_t)LEVEL + q - 10` never overflows `int64_t` for any `level < 2^32`
    and any `ux < 2^64`. -/
theorem diff_expo_no_i64_overflow (level ux : Nat)
    (hlev : level < 2 ^ 32) (hux : ux < U64_MOD) :
    -(Int.ofNat I64_HALF) ≤ diffExpo level ux ∧ diffExpo level ux < Int.ofNat I64_HALF := by
  unfold diffExpo diffQ
  cases (inferInstance : Decidable (ux < I64_HALF)) with
  | isTrue hlt =>
    rw [ite_true_eq hlt]
    have hq_lt : ux / 1024 < Q_HALF := by
      have h : ux < Q_HALF * 1024 := by
        rw [Nat.mul_comm, mul_1024_q_half]
        exact hlt
      exact nat_div_lt_of_lt_mul h
    rw [int_neg_ofNat_eq_subNatNat, int_ofNat_eq_subNatNat I64_HALF]
    change Int.subNatNat 0 I64_HALF ≤ Int.ofNat (level + ux / 1024) - Int.ofNat 10
         ∧ Int.ofNat (level + ux / 1024) - Int.ofNat 10 < Int.subNatNat I64_HALF 0
    rw [int_ofNat_sub_ofNat]
    refine ⟨int_subNatNat_le ?_, int_subNatNat_lt ?_⟩
    · rw [Nat.zero_add]
      have h10 : 10 ≤ I64_HALF :=
        Nat.le_of_lt (nat_lt_of_sub_eq_succ (k := I64_HALF - 10 - 1) rfl)
      exact Nat.le_trans h10 (Nat.le_add_left I64_HALF _)
    · rw [Nat.add_zero]
      have hsum : level + ux / 1024 < 2 ^ 32 + Q_HALF :=
        Nat.add_lt_add hlev hq_lt
      have hcap : 2 ^ 32 + Q_HALF < I64_HALF :=
        nat_lt_of_sub_eq_succ (k := I64_HALF - (2 ^ 32 + Q_HALF) - 1) rfl
      exact Nat.lt_of_lt_of_le (Nat.lt_trans hsum hcap) (Nat.le_add_right I64_HALF 10)
  | isFalse hnotlt =>
    rw [ite_false_eq hnotlt]
    have hge : I64_HALF ≤ ux := Nat.le_of_not_lt hnotlt
    have hq_ge : Q_HALF ≤ ux / 1024 := by
      have h : Q_HALF * 1024 ≤ ux := by
        rw [Nat.mul_comm, mul_1024_q_half]
        exact hge
      have hdiv := nat_div_le_div_right (y := 1024) h
      rw [nat_mul_div_cancel Q_HALF (Nat.zero_lt_succ 1023)] at hdiv
      exact hdiv
    have hq_lt : ux / 1024 < Q_SHIFT := by
      have h : ux < Q_SHIFT * 1024 := by
        rw [Nat.mul_comm, mul_1024_q_shift]
        exact hux
      exact nat_div_lt_of_lt_mul h
    rw [int_neg_ofNat_eq_subNatNat, int_ofNat_eq_subNatNat I64_HALF,
        int_ofNat_eq_subNatNat level, int_ofNat_sub_ofNat,
        int_subNatNat_add, Nat.zero_add,
        int_ofNat_eq_subNatNat 10, int_subNatNat_sub, Nat.add_zero]
    refine ⟨int_subNatNat_le ?_, int_subNatNat_lt ?_⟩
    · rw [Nat.zero_add]
      have hqh : Q_HALF + Q_HALF = Q_SHIFT := by
        change 2 ^ 53 + 2 ^ 53 = 2 ^ 54
        rw [← Nat.mul_two, ← Nat.pow_succ]
      have h10 : Q_HALF + 10 ≤ I64_HALF :=
        Nat.le_of_lt (nat_lt_of_sub_eq_succ (k := I64_HALF - (Q_HALF + 10) - 1) rfl)
      have hstep : Q_SHIFT + 10 ≤ ux / 1024 + I64_HALF := by
        rw [← hqh, Nat.add_assoc]
        exact nat_add_le_add hq_ge h10
      exact Nat.le_trans hstep (nat_add_le_add_right (Nat.le_add_left (ux / 1024) level) I64_HALF)
    · rw [Nat.add_zero]
      have hsum : level + ux / 1024 < 2 ^ 32 + Q_SHIFT :=
        Nat.add_lt_add hlev hq_lt
      have hcap : 2 ^ 32 + Q_SHIFT < I64_HALF :=
        nat_lt_of_sub_eq_succ (k := I64_HALF - (2 ^ 32 + Q_SHIFT) - 1) rfl
      exact Nat.lt_of_lt_of_le (Nat.lt_trans hsum hcap) (Nat.le_add_right I64_HALF (Q_SHIFT + 10))

/-- `bend/LAWS.bend` `diff_least` + cap: for every valid mantissa `1024 ≤ mant ≤ 2047`
    and every integer `expo`, `1 ≤ diffWork mant expo ≤ 2^127`. -/
theorem diff_work_bounds (mant : Nat) (expo : Int)
    (hlo : 1024 ≤ mant) (hhi : mant ≤ 2047) :
    1 ≤ diffWork mant expo ∧ diffWork mant expo ≤ WORK_CAP := by
  cases expo with
  | ofNat e =>
    change 1 ≤ (if 116 < e then WORK_CAP else mant * 2 ^ e)
         ∧ (if 116 < e then WORK_CAP else mant * 2 ^ e) ≤ WORK_CAP
    cases (inferInstance : Decidable (116 < e)) with
    | isTrue hgt =>
      rw [ite_true_eq hgt]
      exact ⟨Nat.succ_le_of_lt (pow2_pos 127), Nat.le_refl WORK_CAP⟩
    | isFalse hnotgt =>
      rw [ite_false_eq hnotgt]
      have hele : e ≤ 116 := Nat.le_of_not_lt hnotgt
      have hpos : 0 < mant * 2 ^ e :=
        Nat.mul_pos (Nat.lt_of_lt_of_le (Nat.zero_lt_succ 1023) hlo) (pow2_pos e)
      refine ⟨Nat.succ_le_of_lt hpos, ?_⟩
      have hm_le : mant ≤ 2 ^ 11 := Nat.le_trans hhi (Nat.le_succ 2047)
      have he_le : 2 ^ e ≤ 2 ^ 116 := pow2_le_pow2 hele
      have hprod : mant * 2 ^ e ≤ 2 ^ 11 * 2 ^ 116 :=
        Nat.le_trans (Nat.mul_le_mul_right (2 ^ e) hm_le) (Nat.mul_le_mul_left (2 ^ 11) he_le)
      rw [pow2_add 11 116] at hprod
      exact hprod
  | negSucc k =>
    let n : Nat := if k + 1 < 64 then mant / 2 ^ (k + 1) else 0
    have hn_le : n ≤ mant := by
      change (if k + 1 < 64 then mant / 2 ^ (k + 1) else 0) ≤ mant
      cases (inferInstance : Decidable (k + 1 < 64)) with
      | isTrue hlt =>
        rw [ite_true_eq hlt]
        exact nat_div_le_self mant (2 ^ (k + 1))
      | isFalse hnotlt =>
        rw [ite_false_eq hnotlt]
        exact Nat.zero_le mant
    have h2047_le : 2047 ≤ WORK_CAP :=
      Nat.le_of_lt (nat_lt_of_sub_eq_succ (k := WORK_CAP - 2047 - 1) rfl)
    change 1 ≤ (if n = 0 then 1 else n) ∧ (if n = 0 then 1 else n) ≤ WORK_CAP
    cases (inferInstance : Decidable (n = 0)) with
    | isTrue hz =>
      rw [ite_true_eq hz]
      exact ⟨Nat.le_refl 1, Nat.succ_le_of_lt (pow2_pos 127)⟩
    | isFalse hnz =>
      rw [ite_false_eq hnz]
      exact ⟨Nat.pos_of_ne_zero hnz, Nat.le_trans hn_le (Nat.le_trans hhi h2047_le)⟩

/-- Direct corollary for `diff_at` (`bend/LAWS.bend` `diff_least`):
    every block has work at least `1` (the `≤ 2^127` cap is proved in `diff_work_bounds`). -/
theorem diff_work_ge_one (start level height time : Nat) :
    1 ≤ diffWork (diffMant (diffUx start height time))
                 (diffExpo level (diffUx start height time)) :=
  let ux := diffUx start height time
  let ⟨hlo, hhi⟩ := diff_mant_bounds ux
  (diff_work_bounds (diffMant ux) (diffExpo level ux) hlo hhi).1

/-- Two's-complement 64-bit signed wrapping cast `(int64_t)z` for modeling
    uninstrumented `-O2` wraparound in current `main` `clang/block.c:89-94` (`034f4b09`). -/
def i64WrapFromInt (z : Int) : Int :=
  match z with
  | Int.ofNat n   => toInt64 (n % U64_MOD)
  | Int.negSucc k =>
    let r := (k + 1) % U64_MOD
    toInt64 (if r = 0 then 0 else U64_MOD - r)

/-- Truncating-toward-zero division by `1024`, matching C `/` on `int64_t`. -/
def i64TruncDiv1024 (z : Int) : Int :=
  match z with
  | Int.ofNat n   => Int.ofNat (n / 1024)
  | Int.negSucc k => -(Int.ofNat ((k + 1) / 1024))

/-- Current `main` (`clang/block.c:89-94`, `034f4b09`) signed `diff_at` quotient
    under two's-complement `int64_t` wraparound:
    `x >= 0 ? x / 1024 : -((1023 - x) / 1024)`. -/
def oldCWrappedQ (ux : Nat) : Int :=
  let x := toInt64 ux
  if ux < I64_HALF then
    i64TruncDiv1024 x
  else
    -(i64TruncDiv1024 (i64WrapFromInt (Int.ofNat 1023 - x)))

/-- Current `main` (`clang/block.c:89-94`, `034f4b09`) signed `diff_at` mantissa
    under two's-complement `u64` wraparound:
    `(u64)(1024 + (x - q * 1024))`. -/
def oldCWrappedMant (ux : Nat) : Nat :=
  let x := toInt64 ux
  let q := oldCWrappedQ ux
  let rem := Int.ofNat 1024 + (x - q * Int.ofNat 1024)
  match rem with
  | Int.ofNat n   => n % U64_MOD
  | Int.negSucc k =>
    let r := (k + 1) % U64_MOD
    if r = 0 then 0 else U64_MOD - r

/-- Negative control: proves both the exact reference values (`bend/block.bend:106-154`
    / unsigned-shift `diffQ`) and the concrete divergence against the signed `int64_t`
    formula currently on `main` (`clang/block.c:89-94`, `034f4b09`) under two's-complement
    `-O2` wraparound at `START = 0`, `LEVEL = 21`, `height = 0`, `time = 2^63 - 1022`
    (`ux = 2^63 + 1022`). Reference `diffQ`/`diffMant`/`diffWork` give
    `q = -2^53`, `mant = 2046`, `work = 1`, whereas wrapping `1023 - x` in
    `int64_t` yields `q = 2^53 - 1`, `mant = 3070 > 2047`, and `work = 2^127`.
    This models the signed-overflow UB under `-O2` wraparound without claiming
    mainnet exploitability (blocks with `time` over 8 s ahead of a node's clock
    wait under `SPEC.md:549-550`). -/
theorem diff_at_counterexample_exact :
    let ux := I64_HALF + 1022
    let oldExpo := Int.ofNat 21 + oldCWrappedQ ux - Int.ofNat 10
    diffMant ux = 2046 ∧
    diffQ ux = -(Int.ofNat Q_HALF) ∧
    diffWork (diffMant ux) (diffExpo 21 ux) = 1 ∧
    oldCWrappedQ ux = Int.ofNat (Q_HALF - 1) ∧
    oldCWrappedMant ux = 3070 ∧
    diffWork (oldCWrappedMant ux) oldExpo = WORK_CAP ∧
    diffMant ux ≠ oldCWrappedMant ux ∧
    diffWork (diffMant ux) (diffExpo 21 ux) ≠ diffWork (oldCWrappedMant ux) oldExpo := by
  refine ⟨rfl, rfl, rfl, rfl, rfl, rfl, ?_, ?_⟩
  · intro h
    have hlt : 2046 < 3070 := nat_lt_of_sub_eq_succ (k := 1023) rfl
    change 2046 = 3070 at h
    rw [h] at hlt
    exact Nat.lt_irrefl 3070 hlt
  · intro h
    have hlt : 1 < WORK_CAP := nat_lt_of_sub_eq_succ (k := WORK_CAP - 2) rfl
    change 1 = WORK_CAP at h
    rw [h] at hlt
    exact Nat.lt_irrefl WORK_CAP hlt

end KindeliaLaws
