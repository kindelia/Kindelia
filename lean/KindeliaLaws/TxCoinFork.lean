/-
  KindeliaLaws.TxCoinFork
  =======================

  Formal verification of two core consensus safety invariants:
  1. Transaction coin conservation (`SPEC.md §7–§8`, `clang/exec.c:171-449`,
     `clang/state.c:198-207`, `bend/LAWS.bend` `tx_coin`):
       totalCoin(after) + tx.fees = totalCoin(before)
     across step-1 fee deduction / key rotation and step-2 body execution,
     including `Send` (self-sends, new accounts, nested contract calls with
     `Busy` re-entrancy locking, and `Done` returns), `Inst`, `Defn`/`Hash`,
     and atomic rollback on failure at any call depth.
     Scope notes: coin balances use unbounded `Nat` (whereas `bend/LAWS.bend:478-479,
     503-537` `tx_coin` operates modulo `2^64`, justified by `reward_sum < 2^64` at
     `bend/LAWS.bend:225-227` — tightened to `< 2^53` in `SPEC.md:560-561` and
     `RewardSupply`, which is not linked here), and depth-1 `stepSend` assumes
     `fromAddr` remains `Entry.account` (`USER`) across step 2 (strictly stronger
     than `clang/exec.c:240-246`, which debits `self.coin` without testing entry
     kind; reachable only if `Inst` deploys at `tx->from`, i.e., a SHA3 preimage).
  2. Single-step wrapping `u128` fork-choice work accumulation (`SPEC.md §9`,
     `§13 Gap 15`, `clang/chain.c:450`, `bend/chain.bend:1225`,
     `bend/word.bend:486-492`):
     models the actual wrapping modular sum `(a + w) % 2^128` used by both
     clients, proving exactness, monotonicity, and strict growth below `2^128`,
     safety for any valid block (`1 ≤ w ≤ 2^127`) while cumulative work is
     below `2^127`, the exact wrap-inversion biconditional
     `wrapAdd128 a w < a ↔ 2^128 ≤ a + w`, and concrete overflow witnesses.
     Scope notes: covers single-step modular addition only (`l.work > best.work`
     selection, tie-breaking, and chain-level folds are not modeled), and does
     not import `DiffAt` (`1 ≤ w ≤ 2^127` appear as explicit hypotheses).
-/

import KindeliaLaws.Basic

namespace KindeliaLaws

/-! ### Part 1: Transaction Coin Conservation (`SPEC.md §7–§8`) -/

/-- State entry (`SPEC.md §5` for `Account`/`Contract`; runtime `Busy` in
    `clang/state.c:198-207`, `bend/state.bend:10, 38-41`, `bend/LAWS.bend:480`):
    Account (key, coin), Contract (coin, main), or Busy (coin parked in frame). -/
inductive Entry where
  | account  (key : Nat) (coin : Nat)
  | contract (coin : Nat) (main : Nat)
  | busy

/-- Coin held by a single entry (`bend/LAWS.bend:480` `Entry.coin`). -/
def Entry.coin : Entry → Nat
  | .account _ c  => c
  | .contract c _ => c
  | .busy         => 0

/-- Finite ledger mapping addresses (`Nat`) to entries. -/
abbrev Ledger := List (Nat × Entry)

/-- Lookup the first entry for address `addr`. -/
def Ledger.get : Ledger → Nat → Option Entry
  | [],            _    => none
  | (a, e) :: rest, addr => if a = addr then some e else Ledger.get rest addr

/-- Update the first entry for `addr`, or insert `(addr, e)` if absent. -/
def Ledger.put : Ledger → Nat → Entry → Ledger
  | [],            addr, e => [(addr, e)]
  | (a, old) :: rest, addr, e =>
    if a = addr then (a, e) :: rest else (a, old) :: Ledger.put rest addr e

/-- Sum of coin across all ledger entries (`bend/LAWS.bend:489` `Tree.coin`). -/
def Ledger.totalCoin : Ledger → Nat
  | []            => 0
  | (_, e) :: rest => e.coin + Ledger.totalCoin rest

/-- Looking up an address right after writing it yields the written entry. -/
theorem Ledger.get_put_eq :
    (l : Ledger) → (addr : Nat) → (e : Entry) →
    Ledger.get (Ledger.put l addr e) addr = some e
  | [], addr, e => by
    unfold Ledger.put Ledger.get
    rw [ite_true_eq rfl]
  | (a, cur) :: rest, addr, e => by
    unfold Ledger.put
    cases (inferInstance : Decidable (a = addr)) with
    | isTrue heq =>
      rw [ite_true_eq heq]
      unfold Ledger.get
      rw [ite_true_eq heq]
    | isFalse hne =>
      rw [ite_false_eq hne]
      unfold Ledger.get
      rw [ite_false_eq hne]
      exact Ledger.get_put_eq rest addr e

/-- Writing at `a` leaves lookup at any distinct address `b ≠ a` unchanged. -/
theorem Ledger.get_put_ne :
    (l : Ledger) → (a b : Nat) → (e : Entry) → a ≠ b →
    Ledger.get (Ledger.put l a e) b = Ledger.get l b
  | [], a, b, e, hne => by
    unfold Ledger.put Ledger.get
    rw [ite_false_eq hne]
    rfl
  | (k, cur) :: rest, a, b, e, hne => by
    unfold Ledger.put
    cases (inferInstance : Decidable (k = a)) with
    | isTrue hka =>
      rw [ite_true_eq hka]
      have hkb : k ≠ b := fun hk => hne (Eq.trans hka.symm hk)
      unfold Ledger.get
      rw [ite_false_eq hkb, ite_false_eq hkb]
    | isFalse hka =>
      rw [ite_false_eq hka]
      unfold Ledger.get
      cases (inferInstance : Decidable (k = b)) with
      | isTrue hkb =>
        rw [ite_true_eq hkb, ite_true_eq hkb]
      | isFalse hkb =>
        rw [ite_false_eq hkb, ite_false_eq hkb]
        exact Ledger.get_put_ne rest a b e hne

/-- Updating an existing address adjusts `totalCoin` by exactly `e.coin - old.coin`. -/
theorem Ledger.totalCoin_put_some :
    (l : Ledger) → (addr : Nat) → (old e : Entry) →
    Ledger.get l addr = some old →
    Ledger.totalCoin (Ledger.put l addr e) + old.coin = Ledger.totalCoin l + e.coin
  | [], _, _, _, h => by
    cases h
  | (a, cur) :: rest, addr, old, e, h => by
    unfold Ledger.get at h
    unfold Ledger.put
    split at h
    · rename_i heq
      split
      · cases h
        change (e.coin + Ledger.totalCoin rest) + cur.coin
             = (cur.coin + Ledger.totalCoin rest) + e.coin
        rw [Nat.add_assoc, Nat.add_comm (Ledger.totalCoin rest) cur.coin, ← Nat.add_assoc,
            Nat.add_comm e.coin cur.coin, Nat.add_assoc,
            Nat.add_comm e.coin (Ledger.totalCoin rest), ← Nat.add_assoc]
      · rename_i hne
        exact False.elim (hne heq)
    · rename_i hne
      split
      · rename_i heq
        exact False.elim (hne heq)
      · have ih := Ledger.totalCoin_put_some rest addr old e h
        change (cur.coin + Ledger.totalCoin (Ledger.put rest addr e)) + old.coin
             = (cur.coin + Ledger.totalCoin rest) + e.coin
        rw [Nat.add_assoc, ih, ← Nat.add_assoc]

/-- Inserting at an absent address adds exactly `e.coin` to `totalCoin`. -/
theorem Ledger.totalCoin_put_none :
    (l : Ledger) → (addr : Nat) → (e : Entry) →
    Ledger.get l addr = none →
    Ledger.totalCoin (Ledger.put l addr e) = Ledger.totalCoin l + e.coin
  | [], _, e, _ => by
    change e.coin + 0 = 0 + e.coin
    rw [Nat.add_zero, Nat.zero_add]
  | (a, cur) :: rest, addr, e, h => by
    unfold Ledger.get at h
    unfold Ledger.put
    split at h
    · cases h
    · rename_i hne
      split
      · rename_i heq
        exact False.elim (hne heq)
      · have ih := Ledger.totalCoin_put_none rest addr e h
        change cur.coin + Ledger.totalCoin (Ledger.put rest addr e)
             = (cur.coin + Ledger.totalCoin rest) + e.coin
        rw [ih, Nat.add_assoc]

/-- Helper: debiting `amount` from an entry with `sc ≥ amount` reduces `totalCoin` by `amount`. -/
theorem totalCoin_debit (l l1 : Ledger) (sender amount sc : Nat) (old newE : Entry)
    (hle : amount ≤ sc)
    (hold : old.coin = sc)
    (hnew : newE.coin = sc - amount)
    (hget : Ledger.get l sender = some old)
    (hl1 : l1 = Ledger.put l sender newE) :
    Ledger.totalCoin l1 + amount = Ledger.totalCoin l := by
  have hput := Ledger.totalCoin_put_some l sender old newE hget
  rw [← hl1, hold, hnew] at hput
  have hsc : amount + (sc - amount) = sc := nat_add_sub_cancel_of_le hle
  have hput' : (Ledger.totalCoin l1 + amount) + (sc - amount) = Ledger.totalCoin l + (sc - amount) := by
    rw [Nat.add_assoc, hsc]
    exact hput
  exact nat_add_right_cancel hput'

/-- An active contract call frame on the execution stack (`clang/exec.c:265-273`,
    `Call` at `depth > 1`). While the frame is active, its ledger slot holds
    `Entry.busy` (coin `0`) and the contract's live coin sits in `frame.coin`. -/
structure CallFrame where
  addr : Nat
  coin : Nat
  main : Nat

/-- Total coin parked in active contract call frames. -/
def framesCoin : List CallFrame → Nat
  | []        => 0
  | f :: rest => f.coin + framesCoin rest

/-- Execution state during step 2 of a transaction (`clang/exec.c:316-348`):
    the working ledger together with active nested contract frames
    (`frames = []` corresponds to `e->depth == 1`, the transaction body). -/
structure ExecState where
  ledger : Ledger
  frames : List CallFrame

/-- Total coin across both the ledger and active contract call frames. -/
def ExecState.totalCoin (s : ExecState) : Nat :=
  Ledger.totalCoin s.ledger + framesCoin s.frames

/-- Address `a` does not appear as the contract address of any frame in `frames`. -/
def addrNotInFrames (a : Nat) : List CallFrame → Prop
  | []        => True
  | f :: rest => f.addr ≠ a ∧ addrNotInFrames a rest

/-- Stack-to-ledger `Busy` alignment invariant: every active contract frame has
    `Entry.busy` at its address in `l`, and all active frame addresses are distinct
    (enforced at runtime by `Busy` re-entrancy rejection in `clang/exec.c:274-275`). -/
def BusyAligned (l : Ledger) : List CallFrame → Prop
  | []        => True
  | f :: rest =>
    Ledger.get l f.addr = some .busy ∧ addrNotInFrames f.addr rest ∧ BusyAligned l rest

/-- Writing at any address whose current entry is not `some .busy` preserves
    `BusyAligned` across all active frames. -/
theorem busyAligned_put_of_not_busy :
    (frames : List CallFrame) → (l : Ledger) → (addr : Nat) → (e : Entry) →
    Ledger.get l addr ≠ some .busy →
    BusyAligned l frames →
    BusyAligned (Ledger.put l addr e) frames
  | [], _, _, _, _, _ => trivial
  | f :: rest, l, addr, e, hnb, ⟨hget, hnotin, hrest⟩ => by
    have hne : addr ≠ f.addr := by
      intro heq
      rw [heq] at hnb
      exact hnb hget
    refine ⟨?_, hnotin, busyAligned_put_of_not_busy rest l addr e hnb hrest⟩
    rw [Ledger.get_put_ne l addr f.addr e hne]
    exact hget

/-- Any address whose current entry is not `some .busy` cannot appear in
    a `BusyAligned` call stack. -/
theorem addrNotInFrames_of_not_busy :
    (frames : List CallFrame) → (l : Ledger) → (addr : Nat) →
    Ledger.get l addr ≠ some .busy →
    BusyAligned l frames →
    addrNotInFrames addr frames
  | [], _, _, _, _ => trivial
  | f :: rest, l, addr, hnb, ⟨hget, _, hrest⟩ => by
    have hne : f.addr ≠ addr := by
      intro heq
      rw [← heq] at hnb
      exact hnb hget
    exact ⟨hne, addrNotInFrames_of_not_busy rest l addr hnb hrest⟩

/-- Writing at an address `addr` absent from `frames` preserves `BusyAligned`. -/
theorem busyAligned_put_of_not_in :
    (frames : List CallFrame) → (l : Ledger) → (addr : Nat) → (e : Entry) →
    addrNotInFrames addr frames →
    BusyAligned l frames →
    BusyAligned (Ledger.put l addr e) frames
  | [], _, _, _, _, _ => trivial
  | f :: rest, l, addr, e, ⟨hne, hnotin_rest⟩, ⟨hget, hnotin_f, hrest⟩ => by
    have hne' : addr ≠ f.addr := fun h => hne h.symm
    refine ⟨?_, hnotin_f, busyAligned_put_of_not_in rest l addr e hnotin_rest hrest⟩
    rw [Ledger.get_put_ne l addr f.addr e hne']
    exact hget

/-- Constructive discrimination helpers avoiding `noConfusion` axioms. -/
theorem some_account_ne_busy {k c : Nat} (h : (some (.account k c) : Option Entry) = some .busy) :
    False :=
  Eq.rec (motive := fun e _ => match e with
    | .account _ _  => True
    | .contract _ _ => False
    | .busy         => False)
    trivial (opt_some_inj h)

theorem some_contract_ne_busy {c m : Nat} (h : (some (.contract c m) : Option Entry) = some .busy) :
    False :=
  Eq.rec (motive := fun e _ => match e with
    | .account _ _  => False
    | .contract _ _ => True
    | .busy         => False)
    trivial (opt_some_inj h)

/-- Recipient side of `Send` (`clang/exec.c:254-276`, `clang/state.c:198-207`):
    - `none`: creates an `Account` with `amount`
    - `account`: adds `amount`
    - `contract`: replaces the ledger slot with `Entry.busy` (`state_take`) and
      pushes a new `CallFrame` holding `rc + amount`
    - `busy`: fails (re-entrancy rejected) -/
def creditRecv (l1 : Ledger) (frames : List CallFrame) (recv amount : Nat) : Option ExecState :=
  match Ledger.get l1 recv with
  | none                   => some ⟨Ledger.put l1 recv (.account recv amount), frames⟩
  | some (.account rk rc)  => some ⟨Ledger.put l1 recv (.account rk (rc + amount)), frames⟩
  | some (.contract rc rm) =>
    some ⟨Ledger.put l1 recv .busy, ⟨recv, rc + amount, rm⟩ :: frames⟩
  | some .busy             => none

/-- Helper: crediting `amount` to `recv` increases `ExecState.totalCoin` by `amount`
    across new accounts, existing accounts, and `Busy`-locked contract calls. -/
theorem totalCoin_credit (l1 : Ledger) (frames : List CallFrame) (recv amount : Nat)
    (s' : ExecState) (h : creditRecv l1 frames recv amount = some s') :
    s'.totalCoin = Ledger.totalCoin l1 + framesCoin frames + amount := by
  unfold creditRecv at h
  cases hget : Ledger.get l1 recv with
  | none =>
    rw [hget] at h
    rw [← opt_some_inj h]
    change Ledger.totalCoin (Ledger.put l1 recv (.account recv amount)) + framesCoin frames
         = Ledger.totalCoin l1 + framesCoin frames + amount
    rw [Ledger.totalCoin_put_none l1 recv (.account recv amount) hget]
    change (Ledger.totalCoin l1 + amount) + framesCoin frames
         = (Ledger.totalCoin l1 + framesCoin frames) + amount
    rw [Nat.add_assoc, Nat.add_comm amount (framesCoin frames), ← Nat.add_assoc]
  | some ent =>
    cases ent with
    | account rk rc =>
      rw [hget] at h
      rw [← opt_some_inj h]
      have hput := Ledger.totalCoin_put_some l1 recv (.account rk rc) (.account rk (rc + amount)) hget
      change Ledger.totalCoin (Ledger.put l1 recv (.account rk (rc + amount))) + rc
           = Ledger.totalCoin l1 + (rc + amount) at hput
      have hright : Ledger.totalCoin l1 + (rc + amount) = (Ledger.totalCoin l1 + amount) + rc := by
        rw [Nat.add_comm rc amount, ← Nat.add_assoc]
      have hl : Ledger.totalCoin (Ledger.put l1 recv (.account rk (rc + amount)))
              = Ledger.totalCoin l1 + amount :=
        nat_add_right_cancel (Eq.trans hput hright)
      change Ledger.totalCoin (Ledger.put l1 recv (.account rk (rc + amount))) + framesCoin frames
           = (Ledger.totalCoin l1 + framesCoin frames) + amount
      rw [hl, Nat.add_assoc, Nat.add_comm amount (framesCoin frames), ← Nat.add_assoc]
    | contract rc rm =>
      rw [hget] at h
      rw [← opt_some_inj h]
      have hput := Ledger.totalCoin_put_some l1 recv (.contract rc rm) .busy hget
      change Ledger.totalCoin (Ledger.put l1 recv .busy) + rc = Ledger.totalCoin l1 + 0 at hput
      rw [Nat.add_zero] at hput
      change Ledger.totalCoin (Ledger.put l1 recv .busy) + ((rc + amount) + framesCoin frames)
           = (Ledger.totalCoin l1 + framesCoin frames) + amount
      rw [← Nat.add_assoc, ← Nat.add_assoc, hput,
          Nat.add_assoc, Nat.add_comm amount (framesCoin frames), ← Nat.add_assoc]
    | busy =>
      rw [hget] at h
      exact False.elim (opt_none_ne_some h)

/-- Helper: `creditRecv` preserves `BusyAligned`. -/
theorem creditRecv_preserves_busyAligned (l1 : Ledger) (frames : List CallFrame)
    (recv amount : Nat) (s' : ExecState)
    (hba : BusyAligned l1 frames)
    (h : creditRecv l1 frames recv amount = some s') :
    BusyAligned s'.ledger s'.frames := by
  unfold creditRecv at h
  cases hget : Ledger.get l1 recv with
  | none =>
    rw [hget] at h
    rw [← opt_some_inj h]
    have hnb : Ledger.get l1 recv ≠ some .busy := by
      rw [hget]; exact opt_none_ne_some
    exact busyAligned_put_of_not_busy frames l1 recv (.account recv amount) hnb hba
  | some ent =>
    cases ent with
    | account rk rc =>
      rw [hget] at h
      rw [← opt_some_inj h]
      have hnb : Ledger.get l1 recv ≠ some .busy := by
        rw [hget]; exact some_account_ne_busy
      exact busyAligned_put_of_not_busy frames l1 recv (.account rk (rc + amount)) hnb hba
    | contract rc rm =>
      rw [hget] at h
      rw [← opt_some_inj h]
      have hnb : Ledger.get l1 recv ≠ some .busy := by
        rw [hget]; exact some_contract_ne_busy
      refine ⟨Ledger.get_put_eq l1 recv .busy,
              addrNotInFrames_of_not_busy frames l1 recv hnb hba,
              busyAligned_put_of_not_busy frames l1 recv .busy hnb hba⟩
    | busy =>
      rw [hget] at h
      exact False.elim (opt_none_ne_some h)

/-- `Send` step (`SPEC.md §8`, `clang/exec.c:230-277`):
    - At `depth == 1` (`frames = []`): debits `fromAddr`'s `Account` in the ledger
      (assuming `fromAddr` stays `USER` across step 2; `clang/exec.c:240-246` debits
      `self.coin` without testing entry kind, which diverges only on a SHA3 preimage
      deploying `Inst` at `tx->from`).
    - At `depth > 1` (`frames = top :: rest`): debits `top.coin` on the call stack.
    Then credits `recv` via `creditRecv` (creating a new account, crediting an account,
    locking a contract as `Busy` and pushing its call frame, or failing if `Busy`). -/
def stepSend (fromAddr : Nat) (s : ExecState) (recv amount : Nat) : Option ExecState :=
  match s.frames with
  | [] =>
    match Ledger.get s.ledger fromAddr with
    | none => none
    | some (.account sk sc) =>
      if amount ≤ sc then
        let l1 := Ledger.put s.ledger fromAddr (.account sk (sc - amount))
        creditRecv l1 [] recv amount
      else none
    | some (.contract _ _) => none
    | some .busy           => none
  | top :: rest =>
    if amount ≤ top.coin then
      let top' : CallFrame := ⟨top.addr, top.coin - amount, top.main⟩
      creditRecv s.ledger (top' :: rest) recv amount
    else none

/-- `Send` conserves total coin (ledger + active call frames) identically (`SPEC.md §8`),
    covering self-sends, new accounts, nested contract calls with `Busy` locking,
    and re-entrancy rejection. -/
theorem stepSend_conserves_coin (fromAddr : Nat) (s s' : ExecState) (recv amount : Nat)
    (h : stepSend fromAddr s recv amount = some s') :
    s'.totalCoin = s.totalCoin := by
  unfold stepSend at h
  cases hf : s.frames with
  | nil =>
    rw [hf] at h
    cases hget : Ledger.get s.ledger fromAddr with
    | none =>
      rw [hget] at h
      exact False.elim (opt_none_ne_some h)
    | some ent =>
      cases ent with
      | account sk sc =>
        rw [hget] at h
        dsimp only at h
        cases (inferInstance : Decidable (amount ≤ sc)) with
        | isTrue hle =>
          rw [ite_true_eq hle] at h
          have hcred := totalCoin_credit
            (Ledger.put s.ledger fromAddr (.account sk (sc - amount))) [] recv amount s' h
          have hdeb := totalCoin_debit s.ledger
            (Ledger.put s.ledger fromAddr (.account sk (sc - amount)))
            fromAddr amount sc (.account sk sc) (.account sk (sc - amount))
            hle rfl rfl hget rfl
          change s'.totalCoin = Ledger.totalCoin (Ledger.put s.ledger fromAddr (.account sk (sc - amount))) + 0 + amount at hcred
          rw [Nat.add_zero] at hcred
          unfold ExecState.totalCoin
          rw [hf]
          change s'.totalCoin = Ledger.totalCoin s.ledger + 0
          rw [Nat.add_zero]
          exact Eq.trans hcred hdeb
        | isFalse hnotle =>
          rw [ite_false_eq hnotle] at h
          exact False.elim (opt_none_ne_some h)
      | contract _ _ =>
        rw [hget] at h
        exact False.elim (opt_none_ne_some h)
      | busy =>
        rw [hget] at h
        exact False.elim (opt_none_ne_some h)
  | cons top rest =>
    rw [hf] at h
    dsimp only at h
    cases (inferInstance : Decidable (amount ≤ top.coin)) with
    | isTrue hle =>
      rw [ite_true_eq hle] at h
      have hcred := totalCoin_credit s.ledger (⟨top.addr, top.coin - amount, top.main⟩ :: rest)
        recv amount s' h
      change s'.totalCoin = Ledger.totalCoin s.ledger + ((top.coin - amount) + framesCoin rest) + amount at hcred
      unfold ExecState.totalCoin
      rw [hf]
      change s'.totalCoin = Ledger.totalCoin s.ledger + (top.coin + framesCoin rest)
      rw [hcred, Nat.add_assoc, Nat.add_assoc,
          Nat.add_comm (framesCoin rest) amount, ← Nat.add_assoc (top.coin - amount) amount,
          nat_sub_add_cancel hle]
    | isFalse hnotle =>
      rw [ite_false_eq hnotle] at h
      exact False.elim (opt_none_ne_some h)

/-- `stepSend` preserves `BusyAligned`. -/
theorem stepSend_preserves_busyAligned (fromAddr : Nat) (s s' : ExecState) (recv amount : Nat)
    (hba : BusyAligned s.ledger s.frames)
    (h : stepSend fromAddr s recv amount = some s') :
    BusyAligned s'.ledger s'.frames := by
  unfold stepSend at h
  cases hf : s.frames with
  | nil =>
    rw [hf] at h
    cases hget : Ledger.get s.ledger fromAddr with
    | none =>
      rw [hget] at h
      exact False.elim (opt_none_ne_some h)
    | some ent =>
      cases ent with
      | account sk sc =>
        rw [hget] at h
        dsimp only at h
        cases (inferInstance : Decidable (amount ≤ sc)) with
        | isTrue hle =>
          rw [ite_true_eq hle] at h
          exact creditRecv_preserves_busyAligned
            (Ledger.put s.ledger fromAddr (.account sk (sc - amount))) [] recv amount s' trivial h
        | isFalse hnotle =>
          rw [ite_false_eq hnotle] at h
          exact False.elim (opt_none_ne_some h)
      | contract _ _ =>
        rw [hget] at h
        exact False.elim (opt_none_ne_some h)
      | busy =>
        rw [hget] at h
        exact False.elim (opt_none_ne_some h)
  | cons top rest =>
    rw [hf] at h hba
    dsimp only at h
    cases (inferInstance : Decidable (amount ≤ top.coin)) with
    | isTrue hle =>
      rw [ite_true_eq hle] at h
      exact creditRecv_preserves_busyAligned s.ledger
        (⟨top.addr, top.coin - amount, top.main⟩ :: rest) recv amount s' hba h
    | isFalse hnotle =>
      rw [ite_false_eq hnotle] at h
      exact False.elim (opt_none_ne_some h)

/-- Contract `Done` return (`clang/exec.c:340-342`): writes the top contract frame's
    remaining coin back into its `Busy` ledger slot and pops the call frame. -/
def stepRet (s : ExecState) : Option ExecState :=
  match s.frames with
  | [] => none
  | top :: rest =>
    match Ledger.get s.ledger top.addr with
    | none                 => none
    | some (.account _ _)  => none
    | some (.contract _ _) => none
    | some .busy =>
      some ⟨Ledger.put s.ledger top.addr (.contract top.coin top.main), rest⟩

/-- Contract `Done` return conserves total coin (ledger + active call frames). -/
theorem stepRet_conserves_coin (s s' : ExecState) (h : stepRet s = some s') :
    s'.totalCoin = s.totalCoin := by
  unfold stepRet at h
  cases hf : s.frames with
  | nil =>
    rw [hf] at h
    exact False.elim (opt_none_ne_some h)
  | cons top rest =>
    rw [hf] at h
    dsimp only at h
    cases hget : Ledger.get s.ledger top.addr with
    | none =>
      rw [hget] at h
      exact False.elim (opt_none_ne_some h)
    | some ent =>
      cases ent with
      | account _ _ =>
        rw [hget] at h
        exact False.elim (opt_none_ne_some h)
      | contract _ _ =>
        rw [hget] at h
        exact False.elim (opt_none_ne_some h)
      | busy =>
        rw [hget] at h
        rw [← opt_some_inj h]
        have hput := Ledger.totalCoin_put_some s.ledger top.addr .busy (.contract top.coin top.main) hget
        change Ledger.totalCoin (Ledger.put s.ledger top.addr (.contract top.coin top.main)) + 0
             = Ledger.totalCoin s.ledger + top.coin at hput
        rw [Nat.add_zero] at hput
        unfold ExecState.totalCoin
        rw [hf]
        change Ledger.totalCoin (Ledger.put s.ledger top.addr (.contract top.coin top.main)) + framesCoin rest
             = Ledger.totalCoin s.ledger + (top.coin + framesCoin rest)
        rw [hput, Nat.add_assoc]

/-- `stepRet` preserves `BusyAligned` (and never hits a non-`busy` slot under `BusyAligned`). -/
theorem stepRet_preserves_busyAligned (s s' : ExecState)
    (hba : BusyAligned s.ledger s.frames) (h : stepRet s = some s') :
    BusyAligned s'.ledger s'.frames := by
  unfold stepRet at h
  cases hf : s.frames with
  | nil =>
    rw [hf] at h
    exact False.elim (opt_none_ne_some h)
  | cons top rest =>
    rw [hf] at h hba
    dsimp only at h
    rcases hba with ⟨hget, hnotin, hrest⟩
    rw [hget] at h
    rw [← opt_some_inj h]
    exact busyAligned_put_of_not_in rest s.ledger top.addr (.contract top.coin top.main) hnotin hrest

/-- `Inst` (`SPEC.md §8`, `clang/exec.c:193-226`): deploys a contract at `addr`,
    preserving any coin already sent to an `Account` at `addr` (or `0` if absent);
    fails if a `Contract` or `Busy` entry is already there. -/
def stepInst (s : ExecState) (addr main : Nat) : Option ExecState :=
  match Ledger.get s.ledger addr with
  | none                 => some ⟨Ledger.put s.ledger addr (.contract 0 main), s.frames⟩
  | some (.account _ c)  => some ⟨Ledger.put s.ledger addr (.contract c main), s.frames⟩
  | some (.contract _ _) => none
  | some .busy           => none

/-- `Inst` conserves total coin identically (`SPEC.md §8`). -/
theorem stepInst_conserves_coin (s s' : ExecState) (addr main : Nat)
    (h : stepInst s addr main = some s') :
    s'.totalCoin = s.totalCoin := by
  unfold stepInst at h
  cases hget : Ledger.get s.ledger addr with
  | none =>
    rw [hget] at h
    rw [← opt_some_inj h]
    have hput := Ledger.totalCoin_put_none s.ledger addr (.contract 0 main) hget
    change Ledger.totalCoin (Ledger.put s.ledger addr (.contract 0 main)) = Ledger.totalCoin s.ledger + 0 at hput
    rw [Nat.add_zero] at hput
    unfold ExecState.totalCoin
    change Ledger.totalCoin (Ledger.put s.ledger addr (.contract 0 main)) + framesCoin s.frames
         = Ledger.totalCoin s.ledger + framesCoin s.frames
    rw [hput]
  | some ent =>
    cases ent with
    | account k c =>
      rw [hget] at h
      rw [← opt_some_inj h]
      have hput := Ledger.totalCoin_put_some s.ledger addr (.account k c) (.contract c main) hget
      have hl : Ledger.totalCoin (Ledger.put s.ledger addr (.contract c main)) = Ledger.totalCoin s.ledger :=
        nat_add_right_cancel hput
      unfold ExecState.totalCoin
      change Ledger.totalCoin (Ledger.put s.ledger addr (.contract c main)) + framesCoin s.frames
           = Ledger.totalCoin s.ledger + framesCoin s.frames
      rw [hl]
    | contract _ _ =>
      rw [hget] at h
      exact False.elim (opt_none_ne_some h)
    | busy =>
      rw [hget] at h
      exact False.elim (opt_none_ne_some h)

/-- `stepInst` preserves `BusyAligned`. -/
theorem stepInst_preserves_busyAligned (s s' : ExecState) (addr main : Nat)
    (hba : BusyAligned s.ledger s.frames) (h : stepInst s addr main = some s') :
    BusyAligned s'.ledger s'.frames := by
  unfold stepInst at h
  cases hget : Ledger.get s.ledger addr with
  | none =>
    rw [hget] at h
    rw [← opt_some_inj h]
    have hnb : Ledger.get s.ledger addr ≠ some .busy := by
      rw [hget]; exact opt_none_ne_some
    exact busyAligned_put_of_not_busy s.frames s.ledger addr (.contract 0 main) hnb hba
  | some ent =>
    cases ent with
    | account _ c =>
      rw [hget] at h
      rw [← opt_some_inj h]
      have hnb : Ledger.get s.ledger addr ≠ some .busy := by
        rw [hget]; exact some_account_ne_busy
      exact busyAligned_put_of_not_busy s.frames s.ledger addr (.contract c main) hnb hba
    | contract _ _ =>
      rw [hget] at h
      exact False.elim (opt_none_ne_some h)
    | busy =>
      rw [hget] at h
      exact False.elim (opt_none_ne_some h)

/-- Step-2 execution trace steps (`SPEC.md §8`, `clang/exec.c:171-348`):
    - `send`: `Send` action (from body at `depth == 1` or active contract at `depth > 1`)
    - `ret`: contract `main` returning `Done` (restoring `Busy` slot and popping frame)
    - `inst`: `Inst` contract deployment
    - `noop`: successful `Defn` or `Hash` (coin-neutral)
    - `fail`: `Defn`/`Hash` failure (load error / out of work), runtime error, or out of size;
      aborts step 2 and triggers atomic rollback to the post-fee `paid` ledger -/
inductive BodyStep where
  | send (recv amount : Nat)
  | ret
  | inst (addr main : Nat)
  | noop
  | fail

/-- Execute a trace of step-2 actions; returns `none` on any failure so `txApply`
    rolls back atomically to the post-fee `paid` ledger. -/
def execSteps (fromAddr : Nat) : ExecState → List BodyStep → Option ExecState
  | s, [] => some s
  | s, .send recv amt :: rest =>
    match stepSend fromAddr s recv amt with
    | some s1 => execSteps fromAddr s1 rest
    | none    => none
  | s, .ret :: rest =>
    match stepRet s with
    | some s1 => execSteps fromAddr s1 rest
    | none    => none
  | s, .inst addr main :: rest =>
    match stepInst s addr main with
    | some s1 => execSteps fromAddr s1 rest
    | none    => none
  | s, .noop :: rest =>
    execSteps fromAddr s rest
  | _, .fail :: _ =>
    none

/-- Every succeeding step-2 trace conserves total coin (ledger + active call frames). -/
theorem execSteps_conserves_coin (fromAddr : Nat) :
    (steps : List BodyStep) → (s s' : ExecState) →
    execSteps fromAddr s steps = some s' →
    s'.totalCoin = s.totalCoin
  | [], _, _, h => by
    rw [← opt_some_inj h]
  | .send recv amt :: rest, s, s', h => by
    unfold execSteps at h
    cases hs : stepSend fromAddr s recv amt with
    | none =>
      rw [hs] at h
      exact False.elim (opt_none_ne_some h)
    | some s1 =>
      rw [hs] at h
      exact Eq.trans (execSteps_conserves_coin fromAddr rest s1 s' h)
                     (stepSend_conserves_coin fromAddr s s1 recv amt hs)
  | .ret :: rest, s, s', h => by
    unfold execSteps at h
    cases hr : stepRet s with
    | none =>
      rw [hr] at h
      exact False.elim (opt_none_ne_some h)
    | some s1 =>
      rw [hr] at h
      exact Eq.trans (execSteps_conserves_coin fromAddr rest s1 s' h)
                     (stepRet_conserves_coin s s1 hr)
  | .inst addr main :: rest, s, s', h => by
    unfold execSteps at h
    cases hi : stepInst s addr main with
    | none =>
      rw [hi] at h
      exact False.elim (opt_none_ne_some h)
    | some s1 =>
      rw [hi] at h
      exact Eq.trans (execSteps_conserves_coin fromAddr rest s1 s' h)
                     (stepInst_conserves_coin s s1 addr main hi)
  | .noop :: rest, s, s', h =>
    execSteps_conserves_coin fromAddr rest s s' h
  | .fail :: _, _, _, h =>
    False.elim (opt_none_ne_some h)

/-- Every succeeding step-2 trace preserves `BusyAligned`. -/
theorem execSteps_preserves_busyAligned (fromAddr : Nat) :
    (steps : List BodyStep) → (s s' : ExecState) →
    BusyAligned s.ledger s.frames →
    execSteps fromAddr s steps = some s' →
    BusyAligned s'.ledger s'.frames
  | [], _, _, hba, h => by
    rw [← opt_some_inj h]
    exact hba
  | .send recv amt :: rest, s, s', hba, h => by
    unfold execSteps at h
    cases hs : stepSend fromAddr s recv amt with
    | none =>
      rw [hs] at h
      exact False.elim (opt_none_ne_some h)
    | some s1 =>
      rw [hs] at h
      exact execSteps_preserves_busyAligned fromAddr rest s1 s'
        (stepSend_preserves_busyAligned fromAddr s s1 recv amt hba hs) h
  | .ret :: rest, s, s', hba, h => by
    unfold execSteps at h
    cases hr : stepRet s with
    | none =>
      rw [hr] at h
      exact False.elim (opt_none_ne_some h)
    | some s1 =>
      rw [hr] at h
      exact execSteps_preserves_busyAligned fromAddr rest s1 s'
        (stepRet_preserves_busyAligned s s1 hba hr) h
  | .inst addr main :: rest, s, s', hba, h => by
    unfold execSteps at h
    cases hi : stepInst s addr main with
    | none =>
      rw [hi] at h
      exact False.elim (opt_none_ne_some h)
    | some s1 =>
      rw [hi] at h
      exact execSteps_preserves_busyAligned fromAddr rest s1 s'
        (stepInst_preserves_busyAligned s s1 addr main hba hi) h
  | .noop :: rest, s, s', hba, h =>
    execSteps_preserves_busyAligned fromAddr rest s s' hba h
  | .fail :: _, _, _, _, h =>
    False.elim (opt_none_ne_some h)

/-- Full 2-step transaction transition (`SPEC.md §7–§8`, `clang/exec.c:373-449`):
    - Step 1: verify `fromAddr` is an `Account` with `coin ≥ fees`; deduct `fees`
      and rotate `key := nextKey`.
    - Step 2: run `steps` from `⟨paid, []⟩`; commit `after` only if `bodyCommit`
      is `true` and `execSteps` finishes with `frames = []` (all contract calls
      returned `Done`, matching `e->depth == 1` in `clang/exec.c:335`); otherwise
      roll back atomically to `paid` (keeping fee deduction and key rotation). -/
def txApply (l : Ledger) (fromAddr nextKey fees : Nat)
    (steps : List BodyStep) (bodyCommit : Bool) : Option Ledger :=
  match Ledger.get l fromAddr with
  | none => none
  | some (.account _ coin) =>
    if fees ≤ coin then
      let paid := Ledger.put l fromAddr (.account nextKey (coin - fees))
      if bodyCommit then
        match execSteps fromAddr ⟨paid, []⟩ steps with
        | none                => some paid
        | some ⟨after, []⟩    => some after
        | some ⟨_, _ :: _⟩    => some paid
      else
        some paid
    else none
  | some (.contract _ _) => none
  | some .busy           => none

/-- Exact transaction coin conservation (`bend/LAWS.bend` `tx_coin`):
    for EVERY valid transaction and EVERY step-2 outcome (commit across
    self-sends, new accounts, `Inst`, nested `Busy`-locked contract calls,
    and `Defn`/`Hash`, or atomic rollback on failure at any depth),
    `totalCoin(after) + fees = totalCoin(before)`. -/
theorem tx_coin_conservation (l after : Ledger) (fromAddr nextKey fees : Nat)
    (steps : List BodyStep) (bodyCommit : Bool)
    (h : txApply l fromAddr nextKey fees steps bodyCommit = some after) :
    Ledger.totalCoin after + fees = Ledger.totalCoin l := by
  unfold txApply at h
  cases hget : Ledger.get l fromAddr with
  | none =>
    rw [hget] at h
    exact False.elim (opt_none_ne_some h)
  | some ent =>
    cases ent with
    | account oldKey coin =>
      rw [hget] at h
      dsimp only at h
      cases (inferInstance : Decidable (fees ≤ coin)) with
      | isTrue hle =>
        rw [ite_true_eq hle] at h
        let paid := Ledger.put l fromAddr (.account nextKey (coin - fees))
        have hpaid : Ledger.totalCoin paid + fees = Ledger.totalCoin l :=
          totalCoin_debit l paid fromAddr fees coin
            (.account oldKey coin) (.account nextKey (coin - fees))
            hle rfl rfl hget rfl
        cases bodyCommit with
        | true =>
          rw [ite_true_eq (c := true = true) rfl] at h
          cases hexec : execSteps fromAddr ⟨paid, []⟩ steps with
          | none =>
            rw [hexec] at h
            rw [← opt_some_inj h]
            exact hpaid
          | some res =>
            cases res with
            | mk resL resF =>
              cases resF with
              | nil =>
                rw [hexec] at h
                rw [← opt_some_inj h]
                have hcons := execSteps_conserves_coin fromAddr steps ⟨paid, []⟩ ⟨resL, []⟩ hexec
                change Ledger.totalCoin resL + 0 = Ledger.totalCoin paid + 0 at hcons
                rw [Nat.add_zero, Nat.add_zero] at hcons
                rw [hcons]
                exact hpaid
              | cons _ _ =>
                rw [hexec] at h
                rw [← opt_some_inj h]
                exact hpaid
        | false =>
          have hft : ¬(false = true) := fun hf =>
            Eq.rec (motive := fun b _ => match b with | false => True | true => False) trivial hf
          rw [ite_false_eq hft] at h
          rw [← opt_some_inj h]
          exact hpaid
      | isFalse hnotle =>
        rw [ite_false_eq hnotle] at h
        exact False.elim (opt_none_ne_some h)
    | contract _ _ =>
      rw [hget] at h
      exact False.elim (opt_none_ne_some h)
    | busy =>
      rw [hget] at h
      exact False.elim (opt_none_ne_some h)

/-- Positive control: a 2-level nested contract call (`user 1 -> contract 10 ->
    contract 20 -> Done -> Done`) executes cleanly with `frames = []`, transferring
    coin across both contracts while conserving total coin. -/
theorem nested_contract_call_witness :
    let l0 : Ledger := [(1, .account 100 500), (10, .contract 50 1), (20, .contract 25 2)]
    let steps : List BodyStep :=
      [.send 10 100, .send 20 80, .ret, .ret]
    txApply l0 1 101 10 steps true =
      some [(1, .account 101 390), (10, .contract 70 1), (20, .contract 105 2)] :=
  rfl

/-- Negative control: a re-entrant `Send` from an active contract back to itself
    hits `Entry.busy` and fails (`none`), causing `txApply` to roll back to `paid`. -/
theorem reentrant_send_to_busy_fails :
    let l0 : Ledger := [(1, .account 100 500), (10, .contract 50 1)]
    let paid : Ledger := [(1, .account 101 490), (10, .contract 50 1)]
    let steps : List BodyStep := [.send 10 100, .send 10 10, .ret]
    execSteps 1 ⟨paid, []⟩ steps = none ∧
    txApply l0 1 101 10 steps true = some paid :=
  ⟨rfl, rfl⟩

/-! ### Part 2: Wrapping `u128` Fork-Choice Work Accumulation (`SPEC.md §9, §13 Gap 15`) -/

def U128_MOD  : Nat := 2 ^ 128
def U128_HALF : Nat := 2 ^ 127
def U128_MAX  : Nat := U128_MOD - 1

/-- Single-step wrapping 128-bit cumulative chain-work addition matching both clients:
    - `clang/chain.c:450`: `l.work += diff_work(diff);`
    - `bend/chain.bend:1225`: `word.U128.add(Link.work(parent), block.Diff.work(d))`
    - `bend/word.bend:486-492`: `U128.add` wraps modulo `2^128` via
      `U128{e, U64.add(U64.add(b, d), carry)}` (`# x + y, less 2^128 if it is as much.`).
    Models single-step modular addition only (`l.work > best.work` comparison,
    tie-breaking, and chain-level folds are outside scope), and does not import
    `DiffAt` (`1 ≤ w ≤ 2^127` appear as explicit hypotheses below). -/
def wrapAdd128 (a w : Nat) : Nat :=
  (a + w) % U128_MOD

/-- Wrapping addition always stays within `u128` (`< 2^128`). -/
theorem wrapAdd128_lt_mod (a w : Nat) : wrapAdd128 a w < U128_MOD :=
  Nat.mod_lt (a + w) (pow2_pos 128)

/-- Exact below wraparound: whenever `a + w < 2^128`, `wrapAdd128 a w = a + w`. -/
theorem wrapAdd128_exact {a w : Nat} (h : a + w < U128_MOD) :
    wrapAdd128 a w = a + w :=
  nat_mod_eq_of_lt h

/-- Monotonicity below the `2^128` boundary: when neither sum wraps, a heavier
    parent and heavier block yield at least as much cumulative work. -/
theorem fork_choice_wrap_u128_mono {a1 a2 w1 w2 : Nat}
    (ha : a1 ≤ a2) (hw : w1 ≤ w2) (hno : a2 + w2 < U128_MOD) :
    wrapAdd128 a1 w1 ≤ wrapAdd128 a2 w2 := by
  have hsum : a1 + w1 ≤ a2 + w2 := nat_add_le_add ha hw
  rw [wrapAdd128_exact (Nat.lt_of_le_of_lt hsum hno), wrapAdd128_exact hno]
  exact hsum

/-- Strict growth per valid block below `2^128`: given explicit `w ≥ 1`
    (proved separately for `diffWork` by `diff_work_ge_one` in `DiffAt.lean`),
    cumulative work strictly increases while `a + w < 2^128`. -/
theorem fork_choice_wrap_u128_strict_inc {a w : Nat}
    (hw : 1 ≤ w) (hno : a + w < U128_MOD) :
    a < wrapAdd128 a w := by
  rw [wrapAdd128_exact hno]
  exact Nat.lt_of_lt_of_le (Nat.lt_succ_self a) (nat_add_le_add_left hw a)

/-- Exact single-wrap residue formula when `a < 2^128`, `w ≤ 2^128`, and `2^128 ≤ a + w`. -/
theorem wrapAdd128_wrap_eq {a w : Nat}
    (ha : a < U128_MOD) (hw : w ≤ U128_MOD) (hovf : U128_MOD ≤ a + w) :
    wrapAdd128 a w = a + w - U128_MOD := by
  have hlt_sum : a + w < U128_MOD + U128_MOD :=
    Nat.lt_of_lt_of_le (Nat.add_lt_add_right ha w) (nat_add_le_add_left hw U128_MOD)
  have hlt_rem : a + w - U128_MOD < U128_MOD := by
    have h1 : (a + w - U128_MOD) + U128_MOD < U128_MOD + U128_MOD := by
      rw [nat_sub_add_cancel hovf]
      exact hlt_sum
    exact nat_lt_of_add_lt_add_right h1
  have hdecomp : U128_MOD * 1 + (a + w - U128_MOD) = a + w := by
    rw [Nat.mul_one]
    exact nat_add_sub_cancel_of_le hovf
  exact (nat_div_mod_unique hlt_rem hdecomp).2

/-- Exact characterization of `SPEC.md §13 Gap 15` ("a sum that wrapped would turn
    the choice over"): for any chain work `a < 2^128` and any `1 ≤ w < 2^128`
    (taken as explicit hypotheses here; `diff_work_bounds` in `DiffAt.lean`
    separately proves `1 ≤ diffWork ≤ 2^127 < 2^128`), wrapping `u128` addition
    inverts fork choice (`wrapAdd128 a w < a`) if and only if the sum wraps
    (`2^128 ≤ a + w`). -/
theorem fork_choice_wrap_u128_inverts_iff {a w : Nat}
    (ha : a < U128_MOD) (hw1 : 1 ≤ w) (hw2 : w < U128_MOD) :
    wrapAdd128 a w < a ↔ U128_MOD ≤ a + w := by
  constructor
  · intro hinv
    cases Nat.lt_or_ge (a + w) U128_MOD with
    | inl hno =>
      have hgt : a < wrapAdd128 a w := fork_choice_wrap_u128_strict_inc hw1 hno
      exact False.elim (Nat.lt_irrefl a (Nat.lt_trans hgt hinv))
    | inr hovf => exact hovf
  · intro hovf
    rw [wrapAdd128_wrap_eq ha (Nat.le_of_lt hw2) hovf]
    have h1 : (a + w - U128_MOD) + U128_MOD < a + U128_MOD := by
      rw [nat_sub_add_cancel hovf]
      exact Nat.add_lt_add_left hw2 a
    exact nat_lt_of_add_lt_add_right h1

/-- Safety below `2^127` (`SPEC.md §13 Gap 15`): given explicit `1 ≤ w ≤ 2^127`
    (proved separately for `diffWork` by `diff_work_bounds` in `DiffAt.lean`),
    any chain with cumulative work `a < 2^127` cannot wrap on the next block
    and grows strictly. -/
theorem fork_choice_wrap_u128_safe_below_2p127 {a w : Nat}
    (ha : a < U128_HALF) (hw1 : 1 ≤ w) (hw2 : w ≤ U128_HALF) :
    wrapAdd128 a w = a + w ∧ a < wrapAdd128 a w := by
  have hhalf : U128_HALF + U128_HALF = U128_MOD := by
    change 2 ^ 127 + 2 ^ 127 = 2 ^ 128
    rw [← Nat.mul_two, ← Nat.pow_succ]
  have hno : a + w < U128_MOD := by
    rw [← hhalf]
    exact Nat.lt_of_lt_of_le (Nat.add_lt_add_right ha w) (nat_add_le_add_left hw2 U128_HALF)
  exact ⟨wrapAdd128_exact hno, fork_choice_wrap_u128_strict_inc hw1 hno⟩

/-- Concrete overflow witness 1: `wrapAdd128 (2^128 - 1) 1 = 0 < 2^128 - 1`. -/
theorem wrapping_u128_can_invert_fork_choice :
    wrapAdd128 U128_MAX 1 = 0 ∧ wrapAdd128 U128_MAX 1 < U128_MAX := by
  have h0 : wrapAdd128 U128_MAX 1 = 0 := by
    unfold wrapAdd128 U128_MAX
    have hpos : 0 < U128_MOD := pow2_pos 128
    rw [nat_sub_add_cancel (Nat.succ_le_of_lt hpos), nat_mod_self]
  refine ⟨h0, ?_⟩
  rw [h0]
  exact nat_lt_of_sub_eq_succ (k := U128_MAX - 1) rfl

/-- Concrete overflow witness 2 (`SPEC.md §13 Gap 15` tightness): at cumulative
    work `a = 2^127`, a single max-difficulty block (`w = 2^127`) wraps to `0 < 2^127`. -/
theorem wrapping_u128_max_block_inverts_at_2p127 :
    wrapAdd128 U128_HALF U128_HALF = 0 ∧ wrapAdd128 U128_HALF U128_HALF < U128_HALF := by
  have hhalf : U128_HALF + U128_HALF = U128_MOD := by
    change 2 ^ 127 + 2 ^ 127 = 2 ^ 128
    rw [← Nat.mul_two, ← Nat.pow_succ]
  have h0 : wrapAdd128 U128_HALF U128_HALF = 0 := by
    unfold wrapAdd128
    rw [hhalf, nat_mod_self]
  refine ⟨h0, ?_⟩
  rw [h0]
  exact pow2_pos 127

end KindeliaLaws
