# SPEC: commit V1 blocks to their post-state

**Recommendation:** V1 should let light clients authenticate a state entry
against a block they have accepted. Put this commitment in the protocol;
leave job IDs, receipt retention and settlement rules to dApps.

## Why before V1

A client can go offline after delivering a compute, storage or SQL job
and return after the recent transaction lookup window. On unmodified C
(f05b125), the same signed transaction did pay on one branch and failed
when re-included late on the replacement branch. The fee and next signing
key advanced in both runs. After 256 blocks, neither transaction was
returned by the lookup, but the two recipients' balances were 10 and 20
base units versus zero. #341 can locate the exact block while a receipt is
available; a node's response still does not authenticate the effect.

A dApp can preserve a small settlement record keyed by job ID. It cannot
independently bind that record to native state. An indexer can find the
record; an authenticated witness can verify it. Compare against verifiable
replay at equivalent trust and practical cost before freezing the format.

## Candidate

- Keep the 112-byte header. Set its pack to SHA3(P || 1 || tx_root ||
  post_state_root), where P is one ASCII byte and 1 is one byte. Keep the
  legacy SHA3 of count and transaction bytes as tx_root. The body carries
  the claimed state root immediately after the miner address and before the
  count. Empty blocks grow from 88 to 120 bytes. This is a new wire format.
- The state root is SHA3(G || 1 || map_root || book_root), with G a
  single ASCII byte. The map uses logical trie and value structure,
  not heap locations or cache flags. Bind the Book's accepted source
  sequence (start index and hash of the exact kept bytes); ignore JIT
  state. The built-in genesis Book is fixed by this protocol version.
- A validator verifies the pack, executes transactions, credits rewards
  and fees, and checks the computed root before adopting the new state.
  An opening transmits the transaction, map and Book roots (96 bytes)
  plus a bounded address-path witness. The verifier checks the opening
  under the selected header. A receipt inside a larger contract state
  also needs a selective logical-value opening and a known schema.
- The request/response API, witness retention and branch selection are
  separate. Proof of absence is against one selected state; a pruned
  receipt is not evidence that no past payment occurred.

## Laws

1. A valid block commits the canonical post-state produced by executing it.
2. An entry witness accepted under that commitment agrees with State.get
   for that address at that block.

## Implementation and merge gate

This branch contains an **opt-in C reference implementation**, not an
activation. The default C build and the Bend node retain the existing
wire format. In the candidate C build, the miner installs the claimed
root in the block, the validator rejects a mismatch before committing
the result, and the verifier checks an address witness against the
accepted header. The separate Bend implementation currently covers the
canonical map digest, not acceptance of the candidate block format.

Run `bash examples/post-state-v1/check.sh`. Set `BEND` to a Bend 2.0.40
binary to compare a C/Bend digest vector. The C replay covers delayed
lookup, fee/key behavior, a reorg, old-branch proof rejection against
the new header, a wrong claimed root, and Book rollback. Its witnesses
prove an account digest (or absence); the example does not yet prove a
specific job's selective receipt in a large contract.

Before enabling the feature: port block handling and Book folding to
the Bend node and replay identical bytes; cover multiple value shapes,
Book/deploy and restart paths; stress incremental hashing across realistic
blocks, rollback and restart; test selective settlement receipts and
specify client/witness encoding. The C candidate caches hashes of immutable kept cells and accepted Book
prefixes. Collisions are misses and cell reuse invalidates the cached result.
A cold map fold still traverses the state; that is not a production cost
bound. Reproduce the cold versus one-account update measurement by compiling
`examples/post-state-v1/scale.c` with `-DKIND_POST_STATE_V1 -O2 -I clang -pthread -lm`
(using `-lm` after the source). A local x86-64 smoke run with 100,000 synthetic
accounts took about 538 ms cold and 4.25 ms to hash one update with 12 MiB of
cache. The incremental and cleared-cache hashes agreed. This is one account
update, not a block-throughput or worst-case claim. No new VM
opcode, settlement rule, data-availability promise, or finality rule is
proposed.

A separate local smoke test produced 322 empty blocks with the candidate C
miner, then reopened the same block store without mining. The restarted
node reported the identical best block. Nonempty-block behavior is tested
by the deterministic offline replay; the restart smoke uses empty blocks.
