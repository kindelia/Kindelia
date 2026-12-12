/-
  KindeliaLaws.RewardSupply
  =========================

  Formal verification of Kindelia's block reward halving schedule and exact
  total coin supply (SPEC.md §2, §9; PAPER.md §3.8; clang/block.c:132-135;
  bend/LAWS.bend `reward_sum`).

    reward(height) = (10 * 10^6) >> (height >> 26)   (0 for era ≥ 64)
    total supply   = 1,342,176,743,129,088 units < 2^53 < 2^64
-/

import KindeliaLaws.Basic

namespace KindeliaLaws

/-- Base units per Ki (`clang/block.c:81`). -/
def KI : Nat := 1000000

/-- Initial block reward in Ki (`clang/block.c:82`). -/
def REWARD_KI : Nat := 10

/-- Initial block reward in base units (`10,000,000`). -/
def REWARD_UNITS : Nat := REWARD_KI * KI

/-- Blocks per halving era: `2^26 = 67,108,864` (`clang/block.c:83`). -/
def HALVE_SHIFT : Nat := 26
def ERA_BLOCKS : Nat := 2 ^ HALVE_SHIFT

/-- Reward per block in a given halving era (`clang/block.c:132-135`). -/
def eraReward (era : Nat) : Nat :=
  if era < 64 then REWARD_UNITS / 2 ^ era else 0

/-- Reward of block at `height` (`clang/block.c:132-135`). -/
def blockReward (height : Nat) : Nat :=
  eraReward (height / ERA_BLOCKS)

/-- Cumulative coin emitted over the first `eras` eras (`bend/LAWS.bend:213`). -/
def rewardSum : Nat → Nat
  | 0        => 0
  | era + 1  => ERA_BLOCKS * eraReward era + rewardSum era

/-- Exact total supply constant from `SPEC.md §9` (`1,342,176,743,129,088`). -/
def TOTAL_SUPPLY : Nat := 1342176743129088

/-- Every block in era `e` receives `eraReward e` (`SPEC.md §9`). -/
theorem blockReward_in_era (era offset : Nat) (hoff : offset < ERA_BLOCKS) :
    blockReward (era * ERA_BLOCKS + offset) = eraReward era := by
  unfold blockReward
  rw [nat_mul_add_div_eq hoff]

/-- From era 24 onward, block reward is identically `0` because `10^7 < 2^24`. -/
theorem reward_era_zero_ge_24 (era : Nat) (h : 24 ≤ era) : eraReward era = 0 := by
  unfold eraReward
  split
  · have hpow : 2 ^ 24 ≤ 2 ^ era := pow2_le_pow2 h
    have hlt24 : REWARD_UNITS < 2 ^ 24 :=
      nat_lt_of_sub_eq_succ (k := 2 ^ 24 - REWARD_UNITS - 1) rfl
    have hlt : REWARD_UNITS < 2 ^ era := Nat.lt_of_lt_of_le hlt24 hpow
    exact nat_div_eq_of_lt hlt
  · rfl

/-- Exact cumulative supply across the 24 non-zero halving eras. -/
theorem reward_sum_exact_24 : rewardSum 24 = TOTAL_SUPPLY := rfl

/-- Cumulative supply stops changing after era 24: `rewardSum eras = TOTAL_SUPPLY`
    for every `eras ≥ 24`. -/
theorem reward_sum_const_ge_24 (eras : Nat) (h : 24 ≤ eras) :
    rewardSum eras = TOTAL_SUPPLY := by
  induction h with
  | refl => exact reward_sum_exact_24
  | @step m hm ih =>
    change ERA_BLOCKS * eraReward m + rewardSum m = TOTAL_SUPPLY
    rw [reward_era_zero_ge_24 m hm, Nat.mul_zero, Nat.zero_add, ih]

/-- `rewardSum` is monotonically non-decreasing in `eras`. -/
theorem reward_sum_mono {a b : Nat} (h : a ≤ b) : rewardSum a ≤ rewardSum b := by
  induction h with
  | refl => exact Nat.le_refl _
  | @step m _ ih =>
    change rewardSum a ≤ ERA_BLOCKS * eraReward m + rewardSum m
    exact Nat.le_trans ih (Nat.le_add_left (rewardSum m) (ERA_BLOCKS * eraReward m))

/-- For EVERY `eras : Nat`, cumulative supply is bounded by `TOTAL_SUPPLY`. -/
theorem reward_sum_le_total (eras : Nat) : rewardSum eras ≤ TOTAL_SUPPLY := by
  cases Nat.le_total eras 24 with
  | inl hle =>
    rw [← reward_sum_exact_24]
    exact reward_sum_mono hle
  | inr hge =>
    rw [reward_sum_const_ge_24 eras hge]
    exact Nat.le_refl _

/-- Exact supply bound `< 2^53` (`SPEC.md §9`: "Total 1,342,176,743,129,088 units, under 2^53"). -/
theorem total_supply_lt_2p53 : TOTAL_SUPPLY < 2 ^ 53 :=
  nat_lt_of_sub_eq_succ (k := 2 ^ 53 - TOTAL_SUPPLY - 1) rfl

theorem reward_total_supply_lt_2p53 (eras : Nat) : rewardSum eras < 2 ^ 53 :=
  Nat.lt_of_le_of_lt (reward_sum_le_total eras) total_supply_lt_2p53

/-- Corollary (`bend/LAWS.bend` `reward_sum`): total supply never wraps `u64` (`< 2^64`). -/
theorem reward_total_supply_lt_2p64 (eras : Nat) : rewardSum eras < 2 ^ 64 :=
  Nat.lt_of_lt_of_le (reward_total_supply_lt_2p53 eras)
    (pow2_le_pow2 (by exact Nat.le_add_right 53 11))

/-- Negative control: era 23 still emits a non-zero reward (`1` unit/block). -/
theorem reward_era_23_nonzero : eraReward 23 = 1 := rfl

end KindeliaLaws
