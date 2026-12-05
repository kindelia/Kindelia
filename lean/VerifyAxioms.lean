/-
  VerifyAxioms
  ============

  Axiom audit for every public theorem in `KindeliaLaws` (all 119 public
  theorems across all 6 modules). Every line emitted below must report:
    `'KindeliaLaws.<name>' does not depend on any axioms`
  (see `README.md` for details).
-/

import KindeliaLaws

/-! ### Basic (50) -/
#print axioms KindeliaLaws.nat_le_trans
#print axioms KindeliaLaws.nat_add_le_add_left
#print axioms KindeliaLaws.nat_add_le_add_right
#print axioms KindeliaLaws.nat_add_le_add
#print axioms KindeliaLaws.nat_add_left_cancel
#print axioms KindeliaLaws.nat_add_right_cancel
#print axioms KindeliaLaws.nat_le_of_add_le_add_left
#print axioms KindeliaLaws.nat_le_of_add_le_add_right
#print axioms KindeliaLaws.nat_lt_of_add_lt_add_right
#print axioms KindeliaLaws.nat_sub_add_cancel
#print axioms KindeliaLaws.nat_add_sub_cancel_of_le
#print axioms KindeliaLaws.nat_add_sub_cancel_right
#print axioms KindeliaLaws.nat_sub_eq_zero_of_le
#print axioms KindeliaLaws.nat_le_of_sub_eq_zero
#print axioms KindeliaLaws.nat_lt_of_sub_eq_succ
#print axioms KindeliaLaws.nat_eq_of_le_of_add_eq
#print axioms KindeliaLaws.pow2_pos
#print axioms KindeliaLaws.pow2_le_pow2
#print axioms KindeliaLaws.nat_add_mul
#print axioms KindeliaLaws.nat_mul_assoc
#print axioms KindeliaLaws.pow2_add
#print axioms KindeliaLaws.nat_modCore_eq_mod
#print axioms KindeliaLaws.nat_div_zero
#print axioms KindeliaLaws.nat_div_add_mod
#print axioms KindeliaLaws.nat_div_mod_unique
#print axioms KindeliaLaws.nat_div_eq_of_lt
#print axioms KindeliaLaws.nat_mod_eq_of_lt
#print axioms KindeliaLaws.nat_mul_add_div_eq
#print axioms KindeliaLaws.nat_mod_self
#print axioms KindeliaLaws.nat_div_lt_of_lt_mul
#print axioms KindeliaLaws.nat_div_le_div_right
#print axioms KindeliaLaws.nat_mul_div_cancel
#print axioms KindeliaLaws.nat_div_le_self
#print axioms KindeliaLaws.int_ofNat_sub_ofNat
#print axioms KindeliaLaws.int_subNatNat_eq
#print axioms KindeliaLaws.int_diff_eq
#print axioms KindeliaLaws.int_subNatNat_nonneg
#print axioms KindeliaLaws.int_neg_subNatNat
#print axioms KindeliaLaws.int_subNatNat_add
#print axioms KindeliaLaws.int_subNatNat_sub
#print axioms KindeliaLaws.int_ofNat_mul_subNatNat
#print axioms KindeliaLaws.int_subNatNat_le
#print axioms KindeliaLaws.int_subNatNat_lt
#print axioms KindeliaLaws.int_ofNat_eq_subNatNat
#print axioms KindeliaLaws.int_neg_ofNat_eq_subNatNat
#print axioms KindeliaLaws.opt_none_ne_some
#print axioms KindeliaLaws.opt_some_inj
#print axioms KindeliaLaws.nat_zero_ne_succ
#print axioms KindeliaLaws.ite_true_eq
#print axioms KindeliaLaws.ite_false_eq

/-! ### SignGuard (8) -/
#print axioms KindeliaLaws.Byte.ext
#print axioms KindeliaLaws.ByteVec.sum_le_of_under
#print axioms KindeliaLaws.sign_guard_antichain
#print axioms KindeliaLaws.sign_guard_digest32
#print axioms KindeliaLaws.hashChain_add
#print axioms KindeliaLaws.sign_opens_chain
#print axioms KindeliaLaws.sign_opens_all_chains
#print axioms KindeliaLaws.sign_guard_needs_under

/-! ### DiffAt (11) -/
#print axioms KindeliaLaws.diffUx_lt_u64
#print axioms KindeliaLaws.mul_1024_q_shift
#print axioms KindeliaLaws.mul_1024_q_half
#print axioms KindeliaLaws.diff_at_u64_floor_exact
#print axioms KindeliaLaws.diff_at_matches_bend_q
#print axioms KindeliaLaws.diff_mant_bounds
#print axioms KindeliaLaws.diff_q_bounds
#print axioms KindeliaLaws.diff_expo_no_i64_overflow
#print axioms KindeliaLaws.diff_work_bounds
#print axioms KindeliaLaws.diff_work_ge_one
#print axioms KindeliaLaws.diff_at_counterexample_exact

/-! ### RewardSupply (10) -/
#print axioms KindeliaLaws.blockReward_in_era
#print axioms KindeliaLaws.reward_era_zero_ge_24
#print axioms KindeliaLaws.reward_sum_exact_24
#print axioms KindeliaLaws.reward_sum_const_ge_24
#print axioms KindeliaLaws.reward_sum_mono
#print axioms KindeliaLaws.reward_sum_le_total
#print axioms KindeliaLaws.total_supply_lt_2p53
#print axioms KindeliaLaws.reward_total_supply_lt_2p53
#print axioms KindeliaLaws.reward_total_supply_lt_2p64
#print axioms KindeliaLaws.reward_era_23_nonzero

/-! ### TxCoinFork (32) -/
#print axioms KindeliaLaws.Ledger.get_put_eq
#print axioms KindeliaLaws.Ledger.get_put_ne
#print axioms KindeliaLaws.Ledger.totalCoin_put_some
#print axioms KindeliaLaws.Ledger.totalCoin_put_none
#print axioms KindeliaLaws.totalCoin_debit
#print axioms KindeliaLaws.busyAligned_put_of_not_busy
#print axioms KindeliaLaws.addrNotInFrames_of_not_busy
#print axioms KindeliaLaws.busyAligned_put_of_not_in
#print axioms KindeliaLaws.some_account_ne_busy
#print axioms KindeliaLaws.some_contract_ne_busy
#print axioms KindeliaLaws.totalCoin_credit
#print axioms KindeliaLaws.creditRecv_preserves_busyAligned
#print axioms KindeliaLaws.stepSend_conserves_coin
#print axioms KindeliaLaws.stepSend_preserves_busyAligned
#print axioms KindeliaLaws.stepRet_conserves_coin
#print axioms KindeliaLaws.stepRet_preserves_busyAligned
#print axioms KindeliaLaws.stepInst_conserves_coin
#print axioms KindeliaLaws.stepInst_preserves_busyAligned
#print axioms KindeliaLaws.execSteps_conserves_coin
#print axioms KindeliaLaws.execSteps_preserves_busyAligned
#print axioms KindeliaLaws.tx_coin_conservation
#print axioms KindeliaLaws.nested_contract_call_witness
#print axioms KindeliaLaws.reentrant_send_to_busy_fails
#print axioms KindeliaLaws.wrapAdd128_lt_mod
#print axioms KindeliaLaws.wrapAdd128_exact
#print axioms KindeliaLaws.fork_choice_wrap_u128_mono
#print axioms KindeliaLaws.fork_choice_wrap_u128_strict_inc
#print axioms KindeliaLaws.wrapAdd128_wrap_eq
#print axioms KindeliaLaws.fork_choice_wrap_u128_inverts_iff
#print axioms KindeliaLaws.fork_choice_wrap_u128_safe_below_2p127
#print axioms KindeliaLaws.wrapping_u128_can_invert_fork_choice
#print axioms KindeliaLaws.wrapping_u128_max_block_inverts_at_2p127

/-! ### StackBound (8) -/
#print axioms KindeliaLaws.nat_le_max_right
#print axioms KindeliaLaws.CallTrace.depth_le_peak
#print axioms KindeliaLaws.nat_max_le_of_le
#print axioms KindeliaLaws.nanobend_stack_linear_bound
#print axioms KindeliaLaws.reach_budget_le_block_file_max
#print axioms KindeliaLaws.block_stack_ceiling_lt_8GiB
#print axioms KindeliaLaws.nanobend_block_stack_under_8GiB
#print axioms KindeliaLaws.nanobend_reach_budget_stack_under_8GiB
