/-
  KindeliaLaws.Basic
  ==================

  Constructive Pure-Init arithmetic helpers with zero axioms (`[]`).
  Note: the zero-axiom `Nat.div`/`Nat.mod` helpers rely on pinned Lean 4.36.0
  `Init` internals (`Nat.div.go.eq_def`, `Nat.modCore.go.eq_def`,
  `Nat.div_rec_fuel_lemma`), so `lean-toolchain` is load-bearing.
-/

namespace KindeliaLaws

/-! ### Constructive `Nat` cancellation, subtraction, and order -/

theorem nat_le_trans {a b c : Nat} (h1 : a ≤ b) (h2 : b ≤ c) : a ≤ c :=
  Nat.le_trans h1 h2

theorem nat_add_le_add_left {a b : Nat} (h : a ≤ b) (k : Nat) : k + a ≤ k + b :=
  Nat.add_le_add_left h k

theorem nat_add_le_add_right {a b : Nat} (h : a ≤ b) (k : Nat) : a + k ≤ b + k :=
  Nat.add_le_add_right h k

theorem nat_add_le_add {a b c d : Nat} (h1 : a ≤ b) (h2 : c ≤ d) : a + c ≤ b + d :=
  Nat.le_trans (Nat.add_le_add_right h1 c) (Nat.add_le_add_left h2 b)

theorem nat_add_left_cancel : {k a b : Nat} → k + a = k + b → a = b
  | 0,     _, _, h => by
    rw [Nat.zero_add, Nat.zero_add] at h
    exact h
  | k + 1, a, b, h => by
    rw [Nat.succ_add, Nat.succ_add] at h
    exact nat_add_left_cancel (Nat.succ.inj h)

theorem nat_add_right_cancel {k a b : Nat} (h : a + k = b + k) : a = b := by
  rw [Nat.add_comm a k, Nat.add_comm b k] at h
  exact nat_add_left_cancel h

theorem nat_le_of_add_le_add_left : {k a b : Nat} → k + a ≤ k + b → a ≤ b
  | 0,     _, _, h => by
    rw [Nat.zero_add, Nat.zero_add] at h
    exact h
  | k + 1, a, b, h => by
    rw [Nat.succ_add, Nat.succ_add] at h
    exact nat_le_of_add_le_add_left (Nat.le_of_succ_le_succ h)

theorem nat_le_of_add_le_add_right {k a b : Nat} (h : a + k ≤ b + k) : a ≤ b := by
  rw [Nat.add_comm a k, Nat.add_comm b k] at h
  exact nat_le_of_add_le_add_left h

theorem nat_lt_of_add_lt_add_right {k a b : Nat} (h : a + k < b + k) : a < b := by
  have hle : a + 1 + k ≤ b + k := by
    rw [Nat.add_assoc, Nat.add_comm 1 k, ← Nat.add_assoc]
    exact Nat.succ_le_of_lt h
  exact Nat.lt_of_succ_le (nat_le_of_add_le_add_right hle)

theorem nat_sub_add_cancel : {a b : Nat} → a ≤ b → b - a + a = b
  | 0,     b, _ => by
    change b - 0 + 0 = b
    rw [Nat.sub_zero, Nat.add_zero]
  | a + 1, 0, h => False.elim (Nat.not_succ_le_zero a h)
  | a + 1, b + 1, h => by
    have hle : a ≤ b := Nat.le_of_succ_le_succ h
    have hsub : (b + 1) - (a + 1) = b - a := Nat.succ_sub_succ b a
    rw [hsub, Nat.add_succ]
    exact congrArg Nat.succ (nat_sub_add_cancel hle)

theorem nat_add_sub_cancel_of_le {a b : Nat} (h : a ≤ b) : a + (b - a) = b := by
  rw [Nat.add_comm]
  exact nat_sub_add_cancel h

theorem nat_add_sub_cancel_right (a b : Nat) : (a + b) - b = a := by
  have h : (a + b) - b + b = a + b := nat_sub_add_cancel (Nat.le_add_left b a)
  exact nat_add_right_cancel h

theorem nat_sub_eq_zero_of_le : {a b : Nat} → a ≤ b → a - b = 0
  | 0,     _, _ => Nat.zero_sub _
  | a + 1, 0, h => False.elim (Nat.not_succ_le_zero a h)
  | a + 1, b + 1, h => by
    rw [Nat.succ_sub_succ]
    exact nat_sub_eq_zero_of_le (Nat.le_of_succ_le_succ h)

theorem nat_le_of_sub_eq_zero : {a b : Nat} → a - b = 0 → a ≤ b
  | 0,     b, _ => Nat.zero_le b
  | a + 1, 0, h => by
    rw [Nat.sub_zero] at h
    cases h
  | a + 1, b + 1, h => by
    rw [Nat.succ_sub_succ] at h
    exact Nat.succ_le_succ (nat_le_of_sub_eq_zero h)

/-- Kernel-reducible strict inequality witness with zero axioms (`[]`):
    if `b - a = k + 1`, then `a < b`. Reduces directly via GMP bignum `rfl`. -/
theorem nat_lt_of_sub_eq_succ : {a b k : Nat} → b - a = k + 1 → a < b
  | 0,     b, k, h => by
    rw [Nat.sub_zero] at h
    rw [h]
    exact Nat.zero_lt_succ k
  | a + 1, 0, _, h => by
    rw [Nat.zero_sub] at h
    cases h
  | a + 1, b + 1, _, h => by
    rw [Nat.succ_sub_succ] at h
    exact Nat.succ_lt_succ (nat_lt_of_sub_eq_succ h)

/-- If `a ≤ b`, `c ≤ d`, and `a + c = b + d`, then `a = b` and `c = d`. -/
theorem nat_eq_of_le_of_add_eq {a b c d : Nat}
    (hab : a ≤ b) (hcd : c ≤ d) (heq : a + c = b + d) : a = b ∧ c = d := by
  have ha : a = b := by
    cases Nat.eq_or_lt_of_le hab with
    | inl h => exact h
    | inr hlt =>
      have h1 : a + c < b + c := Nat.add_lt_add_right hlt c
      have h2 : b + c ≤ b + d := Nat.add_le_add_left hcd b
      have h3 : a + c < b + d := Nat.lt_of_lt_of_le h1 h2
      rw [heq] at h3
      exact False.elim (Nat.lt_irrefl _ h3)
  have hc : c = d := by
    rw [ha] at heq
    exact nat_add_left_cancel heq
  exact ⟨ha, hc⟩

theorem pow2_pos (k : Nat) : 0 < 2 ^ k := by
  induction k with
  | zero => exact Nat.zero_lt_succ 0
  | succ k ih =>
    change 0 < 2 ^ k * 2
    exact Nat.mul_pos ih (Nat.zero_lt_succ 1)

theorem pow2_le_pow2 {a b : Nat} (h : a ≤ b) : 2 ^ a ≤ 2 ^ b := by
  induction h with
  | refl => exact Nat.le_refl _
  | @step m _ ih =>
    have h2 : 2 ^ m ≤ 2 ^ m * 2 := Nat.le_mul_of_pos_right (2 ^ m) (Nat.zero_lt_succ 1)
    exact Nat.le_trans ih h2

theorem nat_add_mul (a b c : Nat) : (a + b) * c = a * c + b * c := by
  rw [Nat.mul_comm, Nat.mul_add, Nat.mul_comm c a, Nat.mul_comm c b]

theorem nat_mul_assoc : (a b c : Nat) → (a * b) * c = a * (b * c)
  | _, _, 0     => by
    rw [Nat.mul_zero, Nat.mul_zero, Nat.mul_zero]
  | a, b, c + 1 => by
    rw [Nat.mul_succ, Nat.mul_succ, Nat.mul_add, nat_mul_assoc a b c]

theorem pow2_add : (a b : Nat) → 2 ^ a * 2 ^ b = 2 ^ (a + b)
  | a, 0 => by
    change 2 ^ a * 1 = 2 ^ (a + 0)
    rw [Nat.mul_one, Nat.add_zero]
  | a, b + 1 => by
    change 2 ^ a * (2 ^ b * 2) = 2 ^ (a + b) * 2
    rw [← nat_mul_assoc, pow2_add a b]

/-! ### Constructive `Nat.div` and `Nat.mod` (zero axioms `[]`) -/

private theorem div_go_fuel_indep (y : Nat) (hy : 0 < y) :
    (f1 f2 x : Nat) → (h1 : x < f1) → (h2 : x < f2) →
    Nat.div.go y hy f1 x h1 = Nat.div.go y hy f2 x h2
  | 0, _, _, h1, _ => False.elim (Nat.not_lt_zero _ h1)
  | _, 0, _, _, h2 => False.elim (Nat.not_lt_zero _ h2)
  | f1 + 1, f2 + 1, x, h1, h2 => by
    rw [Nat.div.go.eq_def, Nat.div.go.eq_def]
    dsimp only
    split
    · exact congrArg (· + 1) (div_go_fuel_indep y hy f1 f2 (x - y) _ _)
    · rfl

private theorem mod_go_fuel_indep (y : Nat) (hy : 0 < y) :
    (f1 f2 x : Nat) → (h1 : x < f1) → (h2 : x < f2) →
    Nat.modCore.go y hy f1 x h1 = Nat.modCore.go y hy f2 x h2
  | 0, _, _, h1, _ => False.elim (Nat.not_lt_zero _ h1)
  | _, 0, _, _, h2 => False.elim (Nat.not_lt_zero _ h2)
  | f1 + 1, f2 + 1, x, h1, h2 => by
    rw [Nat.modCore.go.eq_def, Nat.modCore.go.eq_def]
    dsimp only
    split
    · exact mod_go_fuel_indep y hy f1 f2 (x - y) _ _
    · rfl

private theorem div_mod_go_add (y : Nat) (hy : 0 < y) :
    (fuel x : Nat) → (hf : x < fuel) →
    y * Nat.div.go y hy fuel x hf + Nat.modCore.go y hy fuel x hf = x
  | 0, _, hf => False.elim (Nat.not_lt_zero _ hf)
  | fuel + 1, x, hf => by
    rw [Nat.div.go.eq_def, Nat.modCore.go.eq_def]
    dsimp only
    split
    · rename_i hle
      have ih := div_mod_go_add y hy fuel (x - y) (Nat.div_rec_fuel_lemma hy hle hf)
      rw [Nat.mul_add, Nat.mul_one, Nat.add_assoc,
          Nat.add_comm y (Nat.modCore.go y hy fuel (x - y) _),
          ← Nat.add_assoc, ih]
      exact nat_sub_add_cancel hle
    · rw [Nat.mul_zero, Nat.zero_add]

theorem nat_modCore_eq_mod (x y : Nat) : Nat.modCore x y = x % y := by
  cases x with
  | zero =>
    unfold Nat.modCore
    change (if hy : 0 < y then Nat.modCore.go y hy 1 0 (Nat.zero_lt_succ 0) else 0) = 0
    split
    · rename_i hy
      rw [Nat.modCore.go.eq_def]
      dsimp only
      split
      · rename_i hle
        exact False.elim (Nat.not_lt_zero 0 (Nat.lt_of_lt_of_le hy hle))
      · rfl
    · rfl
  | succ n =>
    change Nat.modCore (n + 1) y = if y ≤ n + 1 then Nat.modCore (n + 1) y else n + 1
    split
    · rfl
    · rename_i hnotle
      unfold Nat.modCore
      split
      · rw [Nat.modCore.go.eq_def]
        dsimp only
        split
        · rename_i hle
          exact False.elim (hnotle hle)
        · rfl
      · rfl

theorem nat_div_zero (x : Nat) : x / 0 = 0 := by
  change Nat.div x 0 = 0
  unfold Nat.div
  split
  · rename_i h; exact False.elim (Nat.lt_irrefl 0 h)
  · rfl

theorem nat_div_add_mod (x y : Nat) : y * (x / y) + x % y = x := by
  rw [← nat_modCore_eq_mod]
  change y * Nat.div x y + Nat.modCore x y = x
  unfold Nat.div Nat.modCore
  split
  · rename_i hy
    exact div_mod_go_add y hy (x + 1) x (Nat.lt_succ_self x)
  · rw [Nat.mul_zero, Nat.zero_add]

/-- Uniqueness of Euclidean division with zero axioms (`[]`). -/
theorem nat_div_mod_unique {x y q r : Nat} (hr : r < y) (heq : y * q + r = x) :
    x / y = q ∧ x % y = r := by
  have hy : 0 < y := Nat.lt_of_le_of_lt (Nat.zero_le r) hr
  have hdm : y * (x / y) + x % y = y * q + r := Eq.trans (nat_div_add_mod x y) heq.symm
  have hmod_lt : x % y < y := Nat.mod_lt x hy
  have hq : x / y = q := by
    cases Nat.lt_trichotomy (x / y) q with
    | inl hlt =>
      have hsucc : x / y + 1 ≤ q := Nat.succ_le_of_lt hlt
      have hmul : y * (x / y + 1) ≤ y * q := Nat.mul_le_mul_left y hsucc
      have hlt1 : y * (x / y) + x % y < y * (x / y) + y := Nat.add_lt_add_left hmod_lt _
      have hmul' : y * (x / y) + y ≤ y * q := by
        rw [Nat.mul_add, Nat.mul_one] at hmul
        exact hmul
      have hlt2 : y * (x / y) + x % y < y * q + r :=
        Nat.lt_of_lt_of_le hlt1 (Nat.le_trans hmul' (Nat.le_add_right (y * q) r))
      rw [hdm] at hlt2
      exact False.elim (Nat.lt_irrefl _ hlt2)
    | inr hrest =>
      cases hrest with
      | inl heq_q => exact heq_q
      | inr hgt =>
        have hsucc : q + 1 ≤ x / y := Nat.succ_le_of_lt hgt
        have hmul : y * (q + 1) ≤ y * (x / y) := Nat.mul_le_mul_left y hsucc
        have hlt1 : y * q + r < y * q + y := Nat.add_lt_add_left hr _
        have hmul' : y * q + y ≤ y * (x / y) := by
          rw [Nat.mul_add, Nat.mul_one] at hmul
          exact hmul
        have hlt2 : y * q + r < y * (x / y) + x % y :=
          Nat.lt_of_lt_of_le hlt1 (Nat.le_trans hmul' (Nat.le_add_right (y * (x / y)) (x % y)))
        rw [← hdm] at hlt2
        exact False.elim (Nat.lt_irrefl _ hlt2)
  have hrem : x % y = r := by
    rw [hq] at hdm
    exact nat_add_left_cancel hdm
  exact ⟨hq, hrem⟩

theorem nat_div_eq_of_lt {x y : Nat} (h : x < y) : x / y = 0 :=
  (nat_div_mod_unique h (by rw [Nat.mul_zero, Nat.zero_add])).1

theorem nat_mod_eq_of_lt {x y : Nat} (h : x < y) : x % y = x :=
  (nat_div_mod_unique h (by rw [Nat.mul_zero, Nat.zero_add])).2

theorem nat_mul_add_div_eq {k m r : Nat} (hr : r < m) :
    (k * m + r) / m = k :=
  (nat_div_mod_unique hr (by rw [Nat.mul_comm])).1

theorem nat_mod_self (m : Nat) : m % m = 0 := by
  cases m with
  | zero => rfl
  | succ k =>
    exact (nat_div_mod_unique (Nat.zero_lt_succ k) (by rw [Nat.mul_one, Nat.add_zero])).2

theorem nat_div_lt_of_lt_mul {x k y : Nat} (h : x < k * y) : x / y < k := by
  cases Nat.lt_or_ge (x / y) k with
  | inl hlt => exact hlt
  | inr hge =>
    have hmul : k * y ≤ (x / y) * y := Nat.mul_le_mul_right y hge
    have hle : (x / y) * y ≤ x := by
      have h1 : y * (x / y) ≤ y * (x / y) + x % y := Nat.le_add_right _ _
      rw [nat_div_add_mod x y, Nat.mul_comm] at h1
      exact h1
    exact False.elim (Nat.lt_irrefl x (Nat.lt_of_lt_of_le h (Nat.le_trans hmul hle)))

theorem nat_div_le_div_right {a b y : Nat} (h : a ≤ b) : a / y ≤ b / y := by
  cases y with
  | zero =>
    rw [nat_div_zero a, nat_div_zero b]
    exact Nat.le_refl 0
  | succ y' =>
    have hy : 0 < y' + 1 := Nat.zero_lt_succ y'
    cases Nat.lt_or_ge (b / (y' + 1)) (a / (y' + 1)) with
    | inr hle => exact hle
    | inl hgt =>
      have hsucc : b / (y' + 1) + 1 ≤ a / (y' + 1) := Nat.succ_le_of_lt hgt
      have hmul : (y' + 1) * (b / (y' + 1)) + (y' + 1) ≤ (y' + 1) * (a / (y' + 1)) := by
        have hm := Nat.mul_le_mul_left (y' + 1) hsucc
        rw [Nat.mul_add, Nat.mul_one] at hm
        exact hm
      have hb_lt : b < (y' + 1) * (b / (y' + 1)) + (y' + 1) := by
        have h1 : (y' + 1) * (b / (y' + 1)) + b % (y' + 1) < (y' + 1) * (b / (y' + 1)) + (y' + 1) :=
          Nat.add_lt_add_left (Nat.mod_lt b hy) _
        rw [nat_div_add_mod b (y' + 1)] at h1
        exact h1
      have ha_ge : (y' + 1) * (a / (y' + 1)) ≤ a := by
        have h1 : (y' + 1) * (a / (y' + 1)) ≤ (y' + 1) * (a / (y' + 1)) + a % (y' + 1) :=
          Nat.le_add_right _ _
        rw [nat_div_add_mod a (y' + 1)] at h1
        exact h1
      have hbad : b < a := Nat.lt_of_lt_of_le hb_lt (Nat.le_trans hmul ha_ge)
      exact False.elim (Nat.lt_irrefl a (Nat.lt_of_le_of_lt h hbad))

theorem nat_mul_div_cancel (k : Nat) {m : Nat} (hm : 0 < m) : (k * m) / m = k := by
  have h := nat_mul_add_div_eq (k := k) hm
  rw [Nat.add_zero] at h
  exact h

theorem nat_div_le_self (x y : Nat) : x / y ≤ x := by
  cases y with
  | zero =>
    rw [nat_div_zero x]
    exact Nat.zero_le x
  | succ y' =>
    have h1 : x / (y' + 1) ≤ (y' + 1) * (x / (y' + 1)) :=
      Nat.le_mul_of_pos_left (x / (y' + 1)) (Nat.zero_lt_succ y')
    have h2 : (y' + 1) * (x / (y' + 1)) ≤ x := by
      have h3 : (y' + 1) * (x / (y' + 1)) ≤ (y' + 1) * (x / (y' + 1)) + x % (y' + 1) :=
        Nat.le_add_right _ _
      rw [nat_div_add_mod x (y' + 1)] at h3
      exact h3
    exact Nat.le_trans h1 h2

/-! ### Constructive `Int` difference bridge (zero axioms `[]`) -/

/-- `Int.ofNat a - Int.ofNat b` equals `Int.subNatNat a b` definitionally for `b > 0`,
    and `Int.ofNat a` for `b = 0`. -/
theorem int_ofNat_sub_ofNat (a b : Nat) :
    Int.ofNat a - Int.ofNat b = Int.subNatNat a b := by
  cases b with
  | zero =>
    change Int.ofNat (a + 0) = Int.subNatNat a 0
    unfold Int.subNatNat
    rw [Nat.zero_sub, Nat.sub_zero, Nat.add_zero]
  | succ b' => rfl

/-- Constructive equality of `Int.subNatNat a b = Int.subNatNat c d` from `a + d = c + b`. -/
theorem int_subNatNat_eq {a b c d : Nat} (h : a + d = c + b) :
    Int.subNatNat a b = Int.subNatNat c d := by
  unfold Int.subNatNat
  cases hba : b - a with
  | zero =>
    have hle1 : b ≤ a := nat_le_of_sub_eq_zero hba
    have hdc_eq : d + (a - b) = c := by
      have h1 : (a - b) + (b + d) = c + b := by
        rw [← Nat.add_assoc, nat_sub_add_cancel hle1, h]
      rw [Nat.add_comm b d, ← Nat.add_assoc, Nat.add_comm (a - b) d] at h1
      exact nat_add_right_cancel h1
    have hle2 : d ≤ c := by
      rw [← hdc_eq]
      exact Nat.le_add_right d (a - b)
    have hdc0 : d - c = 0 := nat_sub_eq_zero_of_le hle2
    rw [hdc0]
    have hsub : a - b = c - d := by
      have h2 : (c - d) + d = (a - b) + d := by
        rw [nat_sub_add_cancel hle2, Nat.add_comm (a - b) d, hdc_eq]
      exact (nat_add_right_cancel h2).symm
    exact congrArg Int.ofNat hsub
  | succ k =>
    have hlt1 : a < b := nat_lt_of_sub_eq_succ hba
    have hle1 : a ≤ b := Nat.le_of_lt hlt1
    have hcd_eq : c + (k + 1) = d := by
      have h1 : a + d = (c + (k + 1)) + a := by
        rw [Nat.add_assoc, Nat.add_comm (k + 1) a, ← hba, nat_add_sub_cancel_of_le hle1, h]
      rw [Nat.add_comm a d] at h1
      exact (nat_add_right_cancel h1).symm
    have hdc : d - c = k + 1 := by
      rw [← hcd_eq, Nat.add_comm c (k + 1)]
      exact nat_add_sub_cancel_right (k + 1) c
    rw [hdc]

theorem int_diff_eq {a b c d : Nat} (h : a + d = c + b) :
    Int.ofNat a - Int.ofNat b = Int.ofNat c - Int.ofNat d := by
  rw [int_ofNat_sub_ofNat, int_ofNat_sub_ofNat]
  exact int_subNatNat_eq h

/-- `Int.subNatNat a b` is `NonNeg` whenever `b ≤ a`. -/
theorem int_subNatNat_nonneg {a b : Nat} (h : b ≤ a) : (Int.subNatNat a b).NonNeg := by
  unfold Int.subNatNat
  rw [nat_sub_eq_zero_of_le h]
  exact Int.NonNeg.mk (a - b)

/-- Negation of `Int.subNatNat a b` swaps arguments: `-(Int.subNatNat a b) = Int.subNatNat b a`. -/
theorem int_neg_subNatNat (a b : Nat) : -(Int.subNatNat a b) = Int.subNatNat b a := by
  unfold Int.subNatNat
  cases hba : b - a with
  | zero =>
    have hle : b ≤ a := nat_le_of_sub_eq_zero hba
    cases hab : a - b with
    | zero => rfl
    | succ k => rfl
  | succ k =>
    have hlt : a < b := nat_lt_of_sub_eq_succ hba
    rw [nat_sub_eq_zero_of_le (Nat.le_of_lt hlt)]
    rfl

/-- Addition of two `Int.subNatNat` differences:
    `(a - b) + (c - d) = (a + c) - (b + d)` with ZERO axioms (`[]`). -/
theorem int_subNatNat_add (a b c d : Nat) :
    Int.subNatNat a b + Int.subNatNat c d = Int.subNatNat (a + c) (b + d) := by
  unfold Int.subNatNat
  cases hba : b - a with
  | zero =>
    have hle1 : b ≤ a := nat_le_of_sub_eq_zero hba
    cases hdc : d - c with
    | zero =>
      have hle2 : d ≤ c := nat_le_of_sub_eq_zero hdc
      have hsum : (a - b) + (c - d) + (b + d) = a + c := by
        rw [Nat.add_assoc, Nat.add_left_comm (c - d) b d, ← Nat.add_assoc,
            nat_sub_add_cancel hle1, nat_sub_add_cancel hle2]
      have hbd : b + d ≤ a + c := by
        rw [← hsum]
        exact Nat.le_add_left (b + d) _
      rw [nat_sub_eq_zero_of_le hbd]
      change Int.ofNat ((a - b) + (c - d)) = Int.ofNat ((a + c) - (b + d))
      have heq : (a - b) + (c - d) = (a + c) - (b + d) := by
        rw [← hsum]
        exact (nat_add_sub_cancel_right ((a - b) + (c - d)) (b + d)).symm
      exact congrArg Int.ofNat heq
    | succ k =>
      have hlt2 : c < d := nat_lt_of_sub_eq_succ hdc
      have hle2 : c ≤ d := Nat.le_of_lt hlt2
      change Int.subNatNat (a - b) (k + 1) =
        match (b + d) - (a + c) with
        | 0 => Int.ofNat ((a + c) - (b + d))
        | m + 1 => Int.negSucc m
      change Int.subNatNat (a - b) (k + 1) = Int.subNatNat (a + c) (b + d)
      apply int_subNatNat_eq
      -- Need: `(a - b) + (b + d) = (a + c) + (k + 1)`
      rw [← Nat.add_assoc, nat_sub_add_cancel hle1, Nat.add_assoc,
          Nat.add_comm c (k + 1), ← hdc, nat_sub_add_cancel hle2]
  | succ k =>
    have hlt1 : a < b := nat_lt_of_sub_eq_succ hba
    have hle1 : a ≤ b := Nat.le_of_lt hlt1
    cases hdc : d - c with
    | zero =>
      have hle2 : d ≤ c := nat_le_of_sub_eq_zero hdc
      change Int.subNatNat (c - d) (k + 1) = Int.subNatNat (a + c) (b + d)
      apply int_subNatNat_eq
      -- Need: `(c - d) + (b + d) = (a + c) + (k + 1)`
      rw [Nat.add_comm b d, ← Nat.add_assoc, nat_sub_add_cancel hle2, Nat.add_comm c b,
          Nat.add_comm a c, Nat.add_assoc, Nat.add_comm a (k + 1), ← hba, nat_sub_add_cancel hle1,
          Nat.add_comm b c]
    | succ m =>
      have hlt2 : c < d := nat_lt_of_sub_eq_succ hdc
      have hle2 : c ≤ d := Nat.le_of_lt hlt2
      change Int.negSucc (k + m + 1) = Int.subNatNat (a + c) (b + d)
      have hsum : (a + c) + (k + m + 2) = b + d := by
        have h1 : (a + (k + 1)) + (c + (m + 1)) = b + d := by
          rw [← hba, ← hdc, nat_add_sub_cancel_of_le hle1, nat_add_sub_cancel_of_le hle2]
        have h2 : (a + c) + (k + m + 2) = (a + (k + 1)) + (c + (m + 1)) := by
          have hk : k + m + 2 = (k + 1) + (m + 1) := by
            rw [Nat.add_assoc k 1 (m + 1), Nat.add_comm 1 (m + 1), ← Nat.add_assoc]
            rfl
          rw [hk, Nat.add_assoc a c, Nat.add_left_comm c (k + 1) (m + 1), ← Nat.add_assoc a (k + 1)]
        exact Eq.trans h2 h1
      have hsub : (b + d) - (a + c) = (k + m + 1) + 1 := by
        rw [← hsum, Nat.add_comm (a + c)]
        exact nat_add_sub_cancel_right (k + m + 2) (a + c)
      unfold Int.subNatNat
      rw [hsub]

/-- Subtraction of two `Int.subNatNat` differences:
    `(a - b) - (c - d) = (a + d) - (b + c)`. -/
theorem int_subNatNat_sub (a b c d : Nat) :
    Int.subNatNat a b - Int.subNatNat c d = Int.subNatNat (a + d) (b + c) := by
  change Int.subNatNat a b + -(Int.subNatNat c d) = Int.subNatNat (a + d) (b + c)
  rw [int_neg_subNatNat, int_subNatNat_add]

/-- Multiplication of `Int.ofNat k` by a difference:
    `Int.ofNat k * Int.subNatNat a b = Int.subNatNat (k * a) (k * b)`. -/
theorem int_ofNat_mul_subNatNat (k a b : Nat) :
    Int.ofNat k * Int.subNatNat a b = Int.subNatNat (k * a) (k * b) := by
  unfold Int.subNatNat
  cases hba : b - a with
  | zero =>
    have hle : b ≤ a := nat_le_of_sub_eq_zero hba
    have hkle : k * b ≤ k * a := Nat.mul_le_mul_left k hle
    rw [nat_sub_eq_zero_of_le hkle]
    change Int.ofNat (k * (a - b)) = Int.ofNat (k * a - k * b)
    have heq : k * (a - b) + k * b = k * a := by
      rw [← Nat.mul_add, nat_sub_add_cancel hle]
    have hsub : k * (a - b) = k * a - k * b := by
      rw [← heq]
      exact (nat_add_sub_cancel_right (k * (a - b)) (k * b)).symm
    exact congrArg Int.ofNat hsub
  | succ m =>
    have hlt : a < b := nat_lt_of_sub_eq_succ hba
    have hle : a ≤ b := Nat.le_of_lt hlt
    have heq : k * a + k * (m + 1) = k * b := by
      rw [← Nat.mul_add, ← hba, nat_add_sub_cancel_of_le hle]
    have hsub : k * b - k * a = k * (m + 1) := by
      rw [← heq, Nat.add_comm (k * a)]
      exact nat_add_sub_cancel_right (k * (m + 1)) (k * a)
    cases k with
    | zero =>
      dsimp only
      rw [Nat.zero_mul, Nat.zero_mul, Nat.zero_sub]
      change Int.negOfNat (0 * (m + 1)) = Int.ofNat 0
      rw [Nat.zero_mul]
      rfl
    | succ k' =>
      change Int.negOfNat ((k' + 1) * (m + 1)) =
        match (k' + 1) * b - (k' + 1) * a with
        | 0 => Int.ofNat ((k' + 1) * a - (k' + 1) * b)
        | r + 1 => Int.negSucc r
      rw [hsub]
      have hpos : 0 < (k' + 1) * (m + 1) :=
        Nat.mul_pos (Nat.zero_lt_succ k') (Nat.zero_lt_succ m)
      cases hval : (k' + 1) * (m + 1) with
      | zero =>
        rw [hval] at hpos
        exact False.elim (Nat.lt_irrefl 0 hpos)
      | succ r => rfl

/-- Constructive `Int.le` bridge: `a + d ≤ c + b → Int.subNatNat a b ≤ Int.subNatNat c d`. -/
theorem int_subNatNat_le {a b c d : Nat} (h : a + d ≤ c + b) :
    Int.subNatNat a b ≤ Int.subNatNat c d := by
  change (Int.subNatNat c d - Int.subNatNat a b).NonNeg
  rw [int_subNatNat_sub]
  apply int_subNatNat_nonneg
  rw [Nat.add_comm d a]
  exact h

/-- Constructive `Int.lt` bridge: `a + d < c + b → Int.subNatNat a b < Int.subNatNat c d`. -/
theorem int_subNatNat_lt {a b c d : Nat} (h : a + d < c + b) :
    Int.subNatNat a b < Int.subNatNat c d := by
  change (Int.subNatNat a b + Int.ofNat 1) ≤ Int.subNatNat c d
  have h1 : Int.ofNat 1 = Int.subNatNat 1 0 := rfl
  rw [h1, int_subNatNat_add, Nat.add_zero]
  apply int_subNatNat_le
  rw [Nat.add_assoc, Nat.add_comm 1 d, ← Nat.add_assoc]
  exact Nat.succ_le_of_lt h

theorem int_ofNat_eq_subNatNat (a : Nat) : Int.ofNat a = Int.subNatNat a 0 := by
  unfold Int.subNatNat
  rw [Nat.zero_sub, Nat.sub_zero]

theorem int_neg_ofNat_eq_subNatNat (b : Nat) : -(Int.ofNat b) = Int.subNatNat 0 b := by
  rw [int_ofNat_eq_subNatNat b, int_neg_subNatNat]

/-! ### Constructive eliminators avoiding `noConfusion_of_Nat` and `ite_eq_left` (`[]` axioms) -/

theorem opt_none_ne_some {α : Type} {x : α} (h : (none : Option α) = some x) : False :=
  Eq.rec (motive := fun o _ => match o with | none => True | some _ => False) trivial h

theorem opt_some_inj {α : Type} {a b : α} (h : some a = some b) : a = b :=
  congrArg (fun o => match o with | none => a | some v => v) h

theorem nat_zero_ne_succ {n : Nat} (h : 0 = n + 1) : False :=
  Eq.rec (motive := fun k _ => match k with | 0 => True | _ + 1 => False) trivial h

theorem ite_true_eq {α : Type} {c : Prop} [d : Decidable c] {t e : α} (h : c) :
    (if c then t else e) = t := by
  cases d with
  | isTrue _   => rfl
  | isFalse hc => exact False.elim (hc h)

theorem ite_false_eq {α : Type} {c : Prop} [d : Decidable c] {t e : α} (h : ¬c) :
    (if c then t else e) = e := by
  cases d with
  | isTrue hc => exact False.elim (h hc)
  | isFalse _ => rfl

end KindeliaLaws
