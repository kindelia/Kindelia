# SPEC: should V1 commit to post-block state?

Review draft based on [`ff64423`](https://github.com/kindelia/Kindelia/commit/ff64423d2d7303c45a91d9140446209c4b3cb2ed). Not a merge request.

## Problem

Given a block it accepts, can a light client verify that contract C paid for job A without replaying the chain or trusting the peer that answers?

A valid transaction can be included even when its body fails. Two accounts can end with the same balances whether A or B was paid. An app can keep a settlement record under the job ID, but it cannot authenticate native state against a header that commits only to transactions. This matters for Ki wallets and for escrow in P2P compute, storage and data services. The decision belongs before the V1 freeze; job receipts and marketplace rules do not.

## Laws to preserve

Two proposed statements, written against the protocol semantics. The names are illustrative, not new Bend definitions:

**`block_commits_post_state`.** For any valid block, the state committed by its header is the canonical state after applying the block, including fees, key rotations and reward.

**`state_proof_agrees`.** For any valid block, if a witness opens against that block's header and proves an entry or its absence, its answer is exactly `State.get` on that block's post-state.

Bind the witness to the accepted header and rely on SHA3 binding. These laws do not imply that a client has selected a valid chain or that a peer will serve a witness.

## Smallest candidate to review

Reuse SHA3 and the existing persistent trie if practical. Keep the 112-byte head by changing the pack to `H(domain | H(count | txns) | state_root)`. An opening for one header adds 64 bytes; the full block must supply the root for pre-execution work checks and nodes must check it again after execution. This preserves header size, not wire compatibility. No change to the VM, PoW schedule or application API is proposed.

Retain the current V1 if verifiable replay outside consensus can deliver the same guarantee at viable cost. An RPC signature or checkpoint alone is a different trust model.

## Acceptance and review

Use one fixture: both branches end at the same balance; A is included in both, but in one A settles and in the other A's body fails and B settles. The client must distinguish them and reject the stale witness after changing branches. The separate Bend fixture passes ten cases in a model, not on a modified node. Before merge, check the laws against the actual C/Bend block and state models, and measure worst-case validation and rollback against the one-second block budget.

[#335](https://github.com/kindelia/Kindelia/pull/335) concerns header sync, [#310](https://github.com/kindelia/Kindelia/pull/310) candidate versus committed state, and [#329](https://github.com/kindelia/Kindelia/pull/329) inclusion versus execution results. None introduces a state commitment. No equivalent public proposal was found in the search.

Review question for Victor and Fable: is this minimum guarantee worth changing the V1 rule, or can the unchanged protocol deliver it under the same assumptions? Review that trade-off before choosing the final codec or building a client.
