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

C selects the candidate with `-DKIND_POST_STATE_V1`. For Bend 2.0.40,
copy the `bend/` directory into an isolated build and copy
`examples/post-state-v1/profile.bend` over its `bend/profile.bend`
before invoking the ordinary `bend/kindelia.bend` entry point. Both
defaults use section 9 of SPEC.md. Use a separate block directory for
each build profile.

The oldest kept file is the fixed genesis. Start the Book fold with
`H('B' | 0)`. For each subsequent kept source in acceptance order, set
`book = H('B' | 1 | book | first_entry_u64le | H(source_bytes))`.
Hash the source bytes up to the first zero. A file adding no entries
does not extend the fold. Cache and reach flags have no encoding.

Run `BEND=/absolute/path/to/bend bash examples/post-state-v1/check.sh`.
The fixture builds both profiles in temporary directories. It compares
the default miner's empty block, then replays a C-generated block store
through live Bend admission. For each record the Bend miner rebuilds the
body at the same time and nonce. Every byte must match, including the
known single-bit correction for intentionally wrong claims. The traces
compare the block ID, best tip, invalid flag, end offset, trie and Book
hashes. Two fresh processes reopen the same store using the C and Bend
loaders. The last stored record has the most work and a wrong root.
The valid prefix includes a paid transaction, its later failed execution
after a reorg, two ordered deployments and a reorg dropping the second.
The check script also runs the existing C witness fixtures and Bend
type/proof checker in both profiles. The candidate laws cover the claim
comparison and atomic rejection at the install step.

Before activation, test a wider range of contract states and production
loads, measure Bend's full trie/Book folds, and specify selective receipt
openings and witness transport. The header-bound address witness verifier
is currently implemented in C. The C candidate caches hashes of immutable kept cells and accepted Book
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

The C cache also matched cold recomputation for current and retained
roots during 32,000 synthetic updates with cell reuse
(`examples/post-state-v1/cache-churn.c`).
A local Bend CLI smoke measurement (`examples/post-state-v1/Scale.bend`)
took 155 ms for 100 synthetic accounts and 1,318 ms for 1,000, including
printing the digest. This is a full fold in the Bend runner, not a native
optimized or consensus-throughput benchmark. It is sufficient reason to
keep the profile disabled by default and to require incremental Bend
hashing and multi-architecture throughput measurements before activation.

### Refresh on upstream 196ca20

With upstream's expanded heap layout, the C candidate's immutable-cell
cache now follows the runtime's full-width cell index. The cache size and
the hash encoding are unchanged. The refreshed fixture checks the exact
leaf against the current map lookup. The 11-block cross-implementation
fixture, legacy encoding, restart, 32,000-update cache churn, and
replicated-credit replay were rerun against this composition. The proof
delivery example additionally distinguishes a stale observation after
incomplete sync from an unavailable witness and a historical verified
value. It does not add a public proof endpoint.

`BEND=... bash examples/post-state-v1/check.sh` checks correctness; it
does not time sustained block admission. Run
`bend examples/post-state-v1/BookScale.bend` for a separate CLI diagnostic
with an empty tree and 0, 25, or 100 synthetic retained file records of
fixed text size. It prints the row count, elapsed milliseconds and digest,
with digest printing after the measured interval. Five sequential runs
gave median elapsed times of 7, 49 and 88 ms respectively in this
diagnostic. The records are synthetic, not deployments. These timings
are not directly comparable with the separate C map benchmark or an
end-to-end block budget. The activation gate remains a matched C/Bend
measurement on identical retained state and blocks, with the map and Book
costs isolated and new-process and subsequent admissions both measured.

### Matched live-admission diagnostic

`BEND=/path/to/bend bash examples/post-state-v1/matched.sh` generates the
blocks locally and replays the **same bytes** in the C validator and the
Bend 2.0.40 CLI. It fails on any difference in the admission traces,
including block IDs, accepted tip, rejection flag, map digest and Book
digest. The C input uses an anonymous temporary chain store. Bend uses its
in-memory live-admission path. Both validate supplied blocks without using
the precomputed signature keys in the fixture store. Time excludes input
framing, process startup, mining, trace output and the diagnostic digest
reads after admission. The trace after each measurement can affect later
cache and allocator state, as can host scheduling. These are wall-clock
medians, not pure CPU time or a production throughput test.

| Selected case | Runs | C x86-64 (GCC 14.2) | Bend 2.0.40 CLI |
| --- | ---: | ---: | ---: |
| First empty block in a fresh process | 5 | 0.29 ms | 34 ms |
| One transaction, two payments | 5 | 7.40 ms | 1,465 ms |
| Empty block in the same process (small sequence) | 5 | 0.03 ms | 9 ms |
| Eight transactions, 32 payments, 16,384 declared bytes | 3 | 102.33 ms | 11,703 ms |
| Empty block immediately after that byte-full block | 3 | 0.06 ms | 52 ms |

The byte-full block is 15,976 bytes on the fixture wire, below the work
ceiling. Its observed ranges were 63.83–104.28 ms in C and 10,862–12,426 ms
in the Bend CLI. The short fixture contains 11 blocks including controlled
reorg/invalid-claim cases; the byte-full fixture contains 39 valid blocks.
Time samples for rejected/side-branch blocks are not in the summary table.

This comparison does **not** attribute the difference to state hashing:
admission also includes block processing, signature opening and execution.
It is **not** a native Bend result; the local toolchain lacked the required
Clang for the native Bend build. Keep the profile opt-in. The remaining
performance gate is native Bend admission under matched workloads, with
signature, execution, map and Book costs separated at realistic state
sizes. No claim about hitting the one-second target follows from this
diagnostic.


### Refresh on upstream 62dbe3f

C preserves upstream's newly kept-cell retention accounting, including the
counter at allocation and the post-retention step update. The commitment
cache still invalidates each reused cell before hashing it again. Wrong
commitments still return before installing the candidate state. Bend
retains upstream's own unchanged retention policy; the commitment encoding
and the disabled-by-default activation policy are unchanged.

Reran legacy byte parity, the 11-block admission and restart fixture
(including two rejected roots), the 11- and 39-block matched traces,
32,000 cache-churn mutations, and the two credit and wallet fixtures. The
published credit fixture now pays the C pool's minimum for a 2,048-byte
reservation, rather than disabling the pool rule. It matches the Bend
replay and still detects duplicates, a replaced branch and stale proofs.
These runs are not a native Bend throughput or deep-retention equivalence
claim. The previous admission timing table is pinned to its measured base.
