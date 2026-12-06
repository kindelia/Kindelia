/-
  KindeliaLaws.StackBound
  =======================

  Inductive static stack-depth invariant for NanoBend execution traces
  (SPEC.md §2, §13 Gap 2; PAPER.md §5).

    SPEC.md §13 Gap 2 (`SPEC.md:854-857`):
      "A run's stack is at most 16 bytes a unit of work and 72 a byte of
       its files (measured with no call inlined, 5.33 to 15.56 a work;
       not proved), so 2^28 work ends first" (vs 2^33 = 8 GiB stack guard).

  Scope note: this module proves the inductive call-trace invariant and the
  block-level 8 GiB headroom theorem conditional on the assumed per-frame and
  per-file linear rate constants (`frameBytes ≤ 16 * stepWork`,
  `initStack ≤ 72 * fileBytes` in `CallTrace.LinearBounded`). Verifying that
  the x86-64 / arm64 code generator in `clang/nanobend.c` emits frames within
  those measured rates remains open under SPEC.md §13 Gap 2. The separate
  machine-code memory ceiling (`2^31 - 2^27` bytes, hand-counted at 156/111
  bytes of code per file byte) remains open under SPEC.md §13 Gap 26 and is
  not modeled here.
-/

import KindeliaLaws.Basic

namespace KindeliaLaws

/-- Block work ceiling (`SPEC.md §2`: `2^28`). -/
def BLOCK_WORK_MAX : Nat := 2 ^ 28

/-- Reach work charged per byte of reached file text (`SPEC.md §2`: `2^6` work/byte,
    plus `2^12` work per reached file). -/
def REACH_WORK_PER_BYTE : Nat := 2 ^ 6

/-- Multi-file block reach byte ceiling derived from `SPEC.md §2` (`SPEC.md:52, 69`):
    at `2^6` work per reached file byte against `2^28` block work, a run can reach
    at most `2^28 / 2^6 = 2^22` (`4,194,304`) file bytes (even ignoring the `2^12`/file
    fee; proved in `reach_budget_le_block_file_max`). Cf. `SPEC.md §13 Gap 26` for the
    separate open machine-code memory ceiling. -/
def BLOCK_FILE_BYTES_MAX : Nat := 2 ^ 22

/-- Stack guard size (`SPEC.md §2`: `2^33` = 8 GiB). -/
def RUN_STACK_BYTES : Nat := 2 ^ 33

/-- Maximum bytes of stack per unit of work (`SPEC.md §13 Gap 2`). -/
def STACK_PER_WORK : Nat := 16

/-- Maximum bytes of stack per byte of loaded files (`SPEC.md §13 Gap 2`). -/
def STACK_PER_FILE_BYTE : Nat := 72

/-- Inductive execution trace of stack frames and work charges. -/
inductive CallTrace where
  /-- Initial state before calls, with static/root stack `initStack` and `fileBytes`. -/
  | init (initStack fileBytes : Nat)
  /-- Entering a frame that pushes `frameBytes` and charges `stepWork`. -/
  | push (prev : CallTrace) (frameBytes stepWork : Nat)
  /-- Returning from a frame that pops `popBytes` and charges `stepWork`. -/
  | pop  (prev : CallTrace) (popBytes stepWork : Nat)

/-- Current active stack depth in bytes along a trace. -/
def CallTrace.depth : CallTrace → Nat
  | .init s _      => s
  | .push tr f _   => tr.depth + f
  | .pop  tr p _   => tr.depth - p

/-- Peak stack depth reached at any point along a trace. -/
def CallTrace.peak : CallTrace → Nat
  | .init s _      => s
  | .push tr f _   => Nat.max tr.peak (tr.depth + f)
  | .pop  tr _ _   => tr.peak

/-- Total work spent along a trace. -/
def CallTrace.work : CallTrace → Nat
  | .init _ _      => 0
  | .push tr _ w   => tr.work + w
  | .pop  tr _ w   => tr.work + w

/-- Total file bytes attached to the trace. -/
def CallTrace.fileBytes : CallTrace → Nat
  | .init _ fb     => fb
  | .push tr _ _   => tr.fileBytes
  | .pop  tr _ _   => tr.fileBytes

/-- Per-step linear frame discipline:
    - initial stack ≤ `72 * fileBytes`
    - each pushed frame satisfies `frameBytes ≤ 16 * stepWork` -/
def CallTrace.LinearBounded : CallTrace → Prop
  | .init s fb     => s ≤ STACK_PER_FILE_BYTE * fb
  | .push tr f w   => tr.LinearBounded ∧ f ≤ STACK_PER_WORK * w
  | .pop  tr _ _   => tr.LinearBounded

/-- Constructive `b ≤ Nat.max a b` with zero axioms (`[]`). -/
theorem nat_le_max_right (a b : Nat) : b ≤ Nat.max a b := by
  change b ≤ if a ≤ b then b else a
  split
  · exact Nat.le_refl b
  · rename_i hnotle
    exact Nat.le_of_lt (Nat.lt_of_not_ge hnotle)

/-- Current depth never exceeds peak depth. -/
theorem CallTrace.depth_le_peak : (tr : CallTrace) → tr.depth ≤ tr.peak
  | .init _ _    => Nat.le_refl _
  | .push tr f _ => nat_le_max_right tr.peak (tr.depth + f)
  | .pop  tr p _ => Nat.le_trans (Nat.sub_le tr.depth p) (CallTrace.depth_le_peak tr)

/-- Helper: `Nat.max a b ≤ c` from `a ≤ c` and `b ≤ c`. -/
theorem nat_max_le_of_le {a b c : Nat} (ha : a ≤ c) (hb : b ≤ c) : Nat.max a b ≤ c := by
  change (if a ≤ b then b else a) ≤ c
  split
  · exact hb
  · exact ha

/-- Inductive stack-depth invariant (`SPEC.md §13 Gap 2`):
    every linearly-bounded trace maintains
    `peak ≤ 16 * work + 72 * fileBytes`
    (and therefore `depth ≤ peak ≤ 16 * work + 72 * fileBytes` via `CallTrace.depth_le_peak`). -/
theorem nanobend_stack_linear_bound :
    (tr : CallTrace) → tr.LinearBounded →
    tr.peak ≤ STACK_PER_WORK * tr.work + STACK_PER_FILE_BYTE * tr.fileBytes
  | .init s fb, hinit => by
    change s ≤ STACK_PER_WORK * 0 + STACK_PER_FILE_BYTE * fb
    rw [Nat.mul_zero, Nat.zero_add]
    exact hinit
  | .push tr f w, ⟨htr, hfw⟩ => by
    have ih := nanobend_stack_linear_bound tr htr
    have hprev_le :
        STACK_PER_WORK * tr.work + STACK_PER_FILE_BYTE * tr.fileBytes
        ≤ STACK_PER_WORK * (tr.work + w) + STACK_PER_FILE_BYTE * tr.fileBytes := by
      rw [Nat.mul_add]
      exact nat_add_le_add_right (Nat.le_add_right _ _) _
    have hpeak_le :
        tr.peak ≤ STACK_PER_WORK * (tr.work + w) + STACK_PER_FILE_BYTE * tr.fileBytes :=
      Nat.le_trans ih hprev_le
    have hdepth_le :
        tr.depth + f ≤ STACK_PER_WORK * (tr.work + w) + STACK_PER_FILE_BYTE * tr.fileBytes := by
      have hd : tr.depth ≤ STACK_PER_WORK * tr.work + STACK_PER_FILE_BYTE * tr.fileBytes :=
        Nat.le_trans (CallTrace.depth_le_peak tr) ih
      have hsum :
          tr.depth + f
          ≤ (STACK_PER_WORK * tr.work + STACK_PER_FILE_BYTE * tr.fileBytes) + STACK_PER_WORK * w :=
        nat_add_le_add hd hfw
      have hrearr :
          (STACK_PER_WORK * tr.work + STACK_PER_FILE_BYTE * tr.fileBytes) + STACK_PER_WORK * w
          = STACK_PER_WORK * (tr.work + w) + STACK_PER_FILE_BYTE * tr.fileBytes := by
        rw [Nat.mul_add, Nat.add_assoc, Nat.add_comm (STACK_PER_FILE_BYTE * tr.fileBytes) (STACK_PER_WORK * w),
            ← Nat.add_assoc]
      rw [← hrearr]
      exact hsum
    exact nat_max_le_of_le hpeak_le hdepth_le
  | .pop tr _ w, htr => by
    have ih := nanobend_stack_linear_bound tr htr
    change tr.peak ≤ STACK_PER_WORK * (tr.work + w) + STACK_PER_FILE_BYTE * tr.fileBytes
    rw [Nat.mul_add]
    exact Nat.le_trans ih (nat_add_le_add_right (Nat.le_add_right _ _) _)

/-- Reach-budget derivation (`SPEC.md §2`): paying `2^6` work per reached file byte
    within `2^28` block work bounds total reached file bytes by `2^22` (`4,194,304`). -/
theorem reach_budget_le_block_file_max (fb : Nat)
    (hreach : REACH_WORK_PER_BYTE * fb ≤ BLOCK_WORK_MAX) :
    fb ≤ BLOCK_FILE_BYTES_MAX := by
  have hcap : REACH_WORK_PER_BYTE * BLOCK_FILE_BYTES_MAX = BLOCK_WORK_MAX := by
    change 2 ^ 6 * 2 ^ 22 = 2 ^ 28
    exact pow2_add 6 22
  have hmul : fb * REACH_WORK_PER_BYTE ≤ BLOCK_FILE_BYTES_MAX * REACH_WORK_PER_BYTE := by
    rw [Nat.mul_comm fb REACH_WORK_PER_BYTE,
        Nat.mul_comm BLOCK_FILE_BYTES_MAX REACH_WORK_PER_BYTE, hcap]
    exact hreach
  have hdiv := nat_div_le_div_right (y := REACH_WORK_PER_BYTE) hmul
  have hpos : 0 < REACH_WORK_PER_BYTE := pow2_pos 6
  rw [nat_mul_div_cancel fb hpos,
      nat_mul_div_cancel BLOCK_FILE_BYTES_MAX hpos] at hdiv
  exact hdiv

/-- Block-level headroom bound across the full multi-file reach budget:
    `16 * 2^28 + 72 * 2^22 = 4,596,957,184 < 8,589,934,592 = 2^33` (leaving
    `3,992,977,408` bytes of headroom below the 8 GiB stack guard). -/
theorem block_stack_ceiling_lt_8GiB :
    STACK_PER_WORK * BLOCK_WORK_MAX + STACK_PER_FILE_BYTE * BLOCK_FILE_BYTES_MAX < RUN_STACK_BYTES :=
  nat_lt_of_sub_eq_succ
    (k := RUN_STACK_BYTES - (STACK_PER_WORK * BLOCK_WORK_MAX + STACK_PER_FILE_BYTE * BLOCK_FILE_BYTES_MAX) - 1)
    rfl

/-- Corollary: any linearly-bounded trace within `BLOCK_WORK_MAX` (`2^28`) and the
    multi-file block reach ceiling `BLOCK_FILE_BYTES_MAX` (`2^22` bytes) strictly
    stays below the `2^33`-byte stack guard. -/
theorem nanobend_block_stack_under_8GiB (tr : CallTrace)
    (hlin : tr.LinearBounded)
    (hwork : tr.work ≤ BLOCK_WORK_MAX)
    (hfile : tr.fileBytes ≤ BLOCK_FILE_BYTES_MAX) :
    tr.peak < RUN_STACK_BYTES := by
  have h1 := nanobend_stack_linear_bound tr hlin
  have h2 : STACK_PER_WORK * tr.work ≤ STACK_PER_WORK * BLOCK_WORK_MAX :=
    Nat.mul_le_mul_left STACK_PER_WORK hwork
  have h3 : STACK_PER_FILE_BYTE * tr.fileBytes ≤ STACK_PER_FILE_BYTE * BLOCK_FILE_BYTES_MAX :=
    Nat.mul_le_mul_left STACK_PER_FILE_BYTE hfile
  have h4 := nat_add_le_add h2 h3
  exact Nat.lt_of_le_of_lt (Nat.le_trans h1 h4) block_stack_ceiling_lt_8GiB

/-- Direct reach-pricing corollary: any linearly-bounded trace whose work and
    `2^6`/byte reach cost both fit within `BLOCK_WORK_MAX` (`2^28`) strictly stays
    below the `2^33`-byte stack guard. -/
theorem nanobend_reach_budget_stack_under_8GiB (tr : CallTrace)
    (hlin : tr.LinearBounded)
    (hwork : tr.work ≤ BLOCK_WORK_MAX)
    (hreach : REACH_WORK_PER_BYTE * tr.fileBytes ≤ BLOCK_WORK_MAX) :
    tr.peak < RUN_STACK_BYTES :=
  nanobend_block_stack_under_8GiB tr hlin hwork
    (reach_budget_le_block_file_max tr.fileBytes hreach)

end KindeliaLaws
