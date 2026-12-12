# SPEC: commit V1 blocks to their post-state

**Recommendation:** V1 should let light clients authenticate a state entry
against a block they have accepted. Put this commitment in the protocol;
leave job IDs, receipt retention and settlement rules to dApps.
This is a decision about the V1 commitment, not a request to enable
the experimental profile. The per-snapshot Bend digest memo is not
part of this PR.

- [Protocol and wire format](#candidate)
- [Parity, rejection and restart checks](#implementation-and-merge-gate)
- [Native admission and the C retention boundary](#native-diagnostic-and-real-c-retention-boundary-upstream-2ed132b)
- [C recovery at the production cell-retention budget](#c-recovery-at-the-production-cell-retention-budget)
- [C recovery with a heavy winning branch](#c-recovery-with-a-heavy-winning-branch)
- [Validation against upstream 2cbf1d9](#validation-against-upstream-2cbf1d9)
- [Signature cost outside the commitment](#isolate-native-bend-signature-opening)
- [Cache trade-off and activation criteria](#cache-trade-off-and-review-boundary)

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

On the disk-backed state in `c5e23f6`, the trie branches on the bits
of SHA3(address), least significant bit first. The leaf still commits
the original address. For an absence opening, the query and returned
leaf must agree at every traversed bit of their hashed paths.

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
is currently implemented in C. The earlier in-memory Book implementation cached accepted Book prefixes.
The disk-backed implementation below caches immutable kept cells in C. Collisions are misses and cell reuse invalidates the cached result.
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

### Native diagnostic and real C retention boundary (upstream `2ed132b`)

The 112-byte header and committed values are unchanged. Both tests use
the experimental profile; they do not change its disabled default.

**Native Bend.** Run `BEND=/path/to/bend bash examples/post-state-v1/native.sh`
with Clang 19, or set `NATIVE_CC` to a Clang-compatible compiler command.
The harness emits C using Bend 2.0.40, compiles at `-O2`, and compares
the full 39-block trace against the C node. Separately it hashes the same
synthetic account trees with no transactions or Book work in the timed
interval: the C digest cache starts cold and the Bend tree is built
before timing. It fails on any trace or digest mismatch.

| Selected case | C x86-64 (GCC 14.2) | Bend 2.0.40 native (Clang 19.1.7 via Zig 0.14.1) |
| --- | ---: | ---: |
| Byte-full block, 8 transactions and 32 payments | 56.73 ms | 10,796 ms |
| Next empty block, same small state | 0.032 ms | 47 ms |
| Cold map digest, 100 accounts | 0.88 ms | 127 ms |
| Cold map digest, 1,000 accounts | 5.42 ms | 1,259 ms |
| Cold map digest, 10,000 accounts | 56.19 ms | 11,891 ms |

Wall-clock medians of three samples on an x86-64 Xeon Platinum 8573C
cloud host; Bend's timer is millisecond-resolution. Byte-full admission
ranged from 52.74–60.40 ms in C and 10,501–12,906 ms in native Bend.
The admission numbers include opening signatures, executing transactions
and checking the claim; subtracting the synthetic map times would not
isolate signature or execution cost. These are not a controlled CLI
versus native speed comparison, a throughput test or a bound.

**C retention.** Run `bash examples/post-state-v1/retention.sh`.
Two independently generated local branches share genesis and reward
different accounts. The active branch is 65,535 or 65,537 blocks past
genesis, bracketing the production 65,536-block state window. The test
asserts genesis still held in the first run and expired in the second,
without directly evicting an ancestor. The longer alternative then wins.
The expected tip, combined commitment and account proof agree immediately
and after a fresh restart using the same stored blocks. Across three runs
past the retention window, the winning admission took 0.73–0.87 s and
restart 2.15–3.09 s. The fixture uses empty blocks, a tiny state and
local test difficulty. The cell-budget case below covers the separate 67,108,864-cell limit.
Neither test measures public-network recovery or claims deep-retention
parity in Bend.

**Recommendation:** review the commitment rule and encoding now; do
not activate this implementation. Native compilation does not remove
the full-state traversal in Bend: the cold map digest alone exceeded
one second at 1,000 accounts in this diagnostic. Optimize reuse of
unchanged subtree and Book digests without changing the committed bytes.
Then check the optimized digest against full recomputation across updates,
rollback, and restart, and repeat native admission on larger matched
workloads before considering activation.

### C recovery at the production cell-retention budget

Run `bash examples/post-state-v1/retention-cells.sh` on x86-64 Linux
with a C compiler and Python 3. This is a separate, slow offline
diagnostic (allow roughly 15 minutes and a few GiB of RAM). It uses
ordinary signed NanoBend transactions to grow and rewrite a contract's
state. It does not override either retention threshold, force eviction,
or open sockets. The two branches share a prefix through height 128.
The challenger has only empty blocks after that point and wins by one
block. The separate height-window fixture above uses a different workload.
With the NanoBend costs at upstream `aaab388`, the fixture caps each
update at 32,768 leaves. The historical runs below used a cap of 65,536.

| C observation | Ancestor retained | Ancestor evicted |
| --- | ---: | ---: |
| Incumbent tip (fork depth) | 767 (639 blocks) | 768 (640 blocks) |
| New cells counted since the common ancestor | 67,068,249 | 67,199,360 |
| Winning-block admission, including branch switch | 9.343 ms | 10.376 ms |
| Restart after adopting the winner | 65.682 ms | 67.797 ms |
| Cold replay of the original heavy incumbent alone | 227.866 s | 230.463 s |

The cell budget is 67,108,864; neither branch reached the 65,536-block
window. The test verifies that eviction is triggered by the cell budget before the height cutoff and compares
the winning tip, post-state commitment and verified contract membership
proof against a separate replay of the challenger alone, both on
admission and after restart. The script exits on mismatch and prints
`HOLD_BOUNDARY_ALL_PASS` on success.

Each timing is one sample, compiled with GCC 14.2 at `-O2` on Linux
x86-64. The node used the proposal's runtime at `4c8c12a` with the
startup-only upstream change at `51cd87f`. The fast switch and restart
do not include reconstructing the heavy incumbent, nor estimate
recovery when a long common prefix or the winning branch is heavy.
The next case measures a heavy winning branch. A longer common prefix
and the actual Bend retention policy still need separate measurements
before activation. This is C correctness evidence, not a C/Bend retention
parity result or a network latency bound.

### C recovery with a heavy winning branch

Run `WINNER=heavy bash examples/post-state-v1/retention-cells.sh` on x86-64
Linux to opt into the extra case. It generates two synthetic branches, with
one heavy contract update per block after the common prefix at height
128. The last two challenger updates use a different contract state.
The test checks that the incumbent has discarded the common ancestor, both
branches exceed the production HOLD budget, the challenger becomes best
exactly once, and the winning tip, committed root and verified contract
proof entry match the independently generated challenger before and after
restart. The incumbent's proof entry must differ.

At GitHub's test merge `6316e2e` (upstream `a617363`, proposal `e7054bf`),
C x86-64/GCC 14.2 replayed the incumbent through height 768 from the
published fixture's block store instead of regenerating it in the same
command. The independently validated challenger
reached height 769. The two tails allocated **67,199,360**
and **67,268,779** kept cells cumulatively, respectively, against
**67,108,864** HOLD; the incumbent's oldest retained height was 147.
The winning tip `81ad2b4b0bed`, root `e958ffad49a0` and proof entry
`439040ce37f2` matched the isolated run and restart.

| Phase in this one offline run | Wall time |
| --- | ---: |
| Replaying the incumbent from its store | 301.440 s |
| Whole challenger feed, excluding final proof verification | 257.562 s |
| Feed outside the final `chain_add` call | 5.320 s |
| Final `chain_add` call, including branch switch **and replay** | 252.242 s |
| Restarting from the combined block store, before proving the recovered state | 253.336 s |

The feed outside the final call includes scanning/skipping prefix records,
lateral block admission and transaction-key opening, plus harness overhead.
It is not a signature-only measurement. The final call admits the last
block and reconstructs the winning state; it is not a pointer swap.
Peak RSS for the incumbent-to-challenger process was 1,858,920 KiB, not
the incremental memory cost of the commitment. These are single wall-clock
samples from a shared host, with no peer transport. The earlier light-winner
times do not apply. This supports correctness in the scoped C case only.
The test discards old in-memory state, not block bodies. It does not
establish Bend retention parity or production latency. The proposal
was not deployed; the profile stays disabled by default.

### Native admission on upstream `f549228`

With PR head `bc82284` integrated on `f549228`, native Bend admitted the
15,976-byte block of eight valid payments in **107.5 ms median** (99–162 ms
across ten runs after one warm-up). The measurement covers the full
`Chain.add` call on one AMD EPYC 9V74 x86-64 core, using Bend 2.0.40
and Zig 0.14.1 (Clang 19.1.7, `-O2`). The historical 32-transaction
block uses a different workload and provides no direct speedup baseline.

To reproduce the workload from the repository root with those tools on
`PATH`, select record 38 and discard the first run:

```sh
BEND=bend NATIVE_CC='zig cc' RUNS=11 bash examples/post-state-v1/native.sh |
  awk -F, '$1 == "admission" && $2 > 1 && $3 == 38'
```

All 39 admission traces matched C. In the three-block payment test, C and
Bend recovered the same tip, account root and Book root. The verified
payout proof and header matched the earlier fixture byte for byte.
The profile defaults to off. Deep retention in Bend remains unverified.

### Validation against upstream `2cbf1d9`

The C and Bend admission traces agreed on all 11 fixture blocks. Both
implementations rejected the two incorrect roots and recovered the same
tip after reading 8,397 bytes on restart. The light client accepted the
historical credit proof at its original root and rejected it at the new
tip after reorganization. With the profile off, the deterministic C
genesis record matched all 96 bytes produced by upstream.

The native x86-64 C retention test used the production limits of
67,108,864 cells (`HOLD`) and 65,536 blocks (`BACK`). The common ancestor
was at height 128. Both observations below were within the height window.

| Incumbent height | New cells since the common ancestor | Common ancestor |
| ---: | ---: | --- |
| 1,214 | 67,052,914 | Retained |
| 1,215 | 67,118,489 | Discarded |

The light winner passed on both sides of the cell limit. The heavy winner
reached height 1,216 with 67,157,822 new cells since the common ancestor.
Its independently generated tip, committed root and contract proof entry
matched the results after the branch switch and again after restart.

These results cover deep retention in C and operational parity on the
short C/Bend fixtures. General agreement on work charges remains open.
The profile stays disabled by default. Activation requires a separate
decision.

### Isolate native Bend signature opening

Run `BEND=/path/to/bend bash examples/post-state-v1/signatures.sh`
with the same compiler settings as `native.sh`. The fixture generator
writes the same signed block used in the matched admission test. The
Bend runner selects its 38th record, requires eight stored 32-byte keys,
recomputes them through `chain.Txns.keys`, and checks all bytes against
the C fixture before stopping the clock. The stored keys are a reference,
not inputs to the opening. The timed interval includes transaction
digests, opening, and result comparison; it does not execute contracts
or compute the account or Book commitments.

The eight well-formed Winternitz openings perform 32,640 SHA3-256
hashes of 32-byte chain links, plus the digest and chain-top hashing.
The three native x86-64 samples were 9,435, 9,436 and 9,940 ms
(median 9,436 ms; Bend 2.0.40, Clang 19.1.7 via Zig 0.14.1, `-O2`).
This work is not introduced by the post-state profile. See
`bend/sign.bend` and `bend/chain.bend` for the reference path.

**Interpretation:** measure state-root cost and signature-opening cost
separately. Do not subtract these runs from the admission median or
treat either result as a consensus execution bound. A faster map cache
cannot, on its own, address signature opening. No cache or SHA3 changes
are part of this diagnostic.

### Cache trade-off and review boundary

**Recommendation: review the commitment independently; do not include the
per-snapshot Bend digest memo in this PR.** The reference path stays
unchanged and the profile stays disabled. The following experiments were
local design tests, not code included in this branch.

The local x86-64/Bend 2.0.40 comparison seeded 10,000 synthetic accounts,
made 8,192 single-account updates, and kept the initial state and every
subsequent state alive. Each retained snapshot was read back, and both
programs returned the expected checksum (33,558,528). Peak RSS was
measured per process (Linux `wait4`, not the size of the digest fields).
The baseline did not compute a root at every update; this is a memory
comparison, not a throughput comparison.

| Update sequence | State tree without digests | Digests retained with all trees |
| --- | ---: | ---: |
| One address repeatedly | 18,784 KiB | 39,736 KiB |
| 8,192 distinct addresses | 18,272 KiB | 38,840 KiB |

These are single synthetic runs with no eviction at the production
window. Neither is a network run, a production-memory bound, or evidence
about the separate cell-retention limit. The prototype places immutable
memo entries in tree nodes; copying the changed path keeps each old
path's hashes alive as long as its snapshot. For a follow-up, prefer a bounded cache that
evicts independently of history retention. Runtime identities may be
used only while their lifetime and reuse rules are explicit (as in the
existing C cell-reuse check); a cache miss must lead to the same
canonical result. Test both the hot path and a branch switching to an
evicted ancestor, plus restart. Do not infer an acceptable reorg bound
from warm-path measurements.

A second diagnostic retained the ordinary history but kept a memoized
copy only of the current tip. After 8,192 distinct-address updates, the
tip digest matched canonical recomputation and the history checksum
still matched. Editing and sealing an uncached historical ancestor took
13,507 ms in the timed sealing step; sealing an edited warm child of the
current tip took 30 ms. Both roots matched cold recomputation. These are
single samples on the same 10,000-account fixture, not a live reorg, a
complete block validation or a latency bound. The process peaked at
43,344 KiB including the second tree and the cold verification/rebuild
probes; this is not comparable to retention-only peaks and does not
establish a memory win for the tip-only design.

**Review order.** First check the V1 semantics and wire format: the same
accepted header must bind the same post-execution account map and Book,
and an incorrect claim must fail before state installation. Then rerun
`examples/post-state-v1/check.sh`, `native.sh`, `signatures.sh`, and the
C `retention.sh` and `retention-cells.sh` under the commands above.
Separately test proof serving
and branch selection assumptions. Before enabling the profile, require
native C/Bend parity on relevant workloads, account and Book costs
measured separately, and memory and cold recovery measured for the
retention policy actually shipped. No timing in this PR supplies a
bound or changes the activation decision.

### Integration with the disk-backed state on c5e23f6

The base is `c5e23f6150450b664af017a378a8c41e0d24cab2`. Both profiles
retain the 112-byte header. The default profile keeps the upstream block
format. In the opt-in profile each block commits the logical account tree
and accepted Book. Use separate data directories for the profiles.

The 72-record C/Bend test crosses the 64-block C checkpoint. A separate C
receiver restarts at height 65, then processes the remaining records
through admission. The branch starting at height 64 wins at height 66.
A wrong claim on a deployment and a wrong claim on a subsequent block
both leave the previous logical state intact. A fresh C process reopens
the disk-backed state. Bend rebuilds the same tip and roots from the
length-prefixed block bytes. Local checkpoint metadata is outside the
consensus commitment. The ten upstream laws and the two candidate laws
check in both kernel profiles.

Reproduce with `BEND=/path/to/bend bash examples/post-state-v1/check.sh`,
`BEND=/path/to/bend bash examples/replicated-credit/check.sh` and
`python3 examples/replicated-credit/light.py`. For the independent kernel
verdict run `bend bend/PROOF.bend --verdict` with Lean 4.34.0 available,
also on a copy with the candidate profile described above. A selected
block authenticates the opened account state. Header selection needs a
trusted anchor and a view of competing branches. Getting the headers and
the witness still needs available data.

The older HOLD/BACK measurements above describe the allocator at their
recorded pins. The historical retention runners now select that C source
explicitly. This integration exercised short disk recovery and a fork
across a checkpoint. It did not repeat the heavy retention experiment.

### Recovery after the common ancestor leaves the C state ring

This local run used PR commit `447f1f030bece49d5a17822d2b26e7a63f50a5bf`
and upstream control `c5e23f6150450b664af017a378a8c41e0d24cab2`.
The C node retains state for 65,536 heights on the applied branch
(`HELD`). Every 64 blocks it writes a local checkpoint, alternating
between two slots. The older 67,108,864-cell budget belongs to the
allocator tested at the earlier pins.

The two branches shared blocks through height 32, then made different
payments, updated contract state and registered different Book entries.
With A at 65,568, its ring slot for height 32 had been reused. Its two
disk checkpoints, A65,536 and A65,472, both lay after the fork. When
B65,569 won, the running C node reapplied all 65,570 blocks from genesis
through the winning tip. Opening the resulting database in a new process
rebuilt the block index, recovered checkpoint B65,536 and replayed the
last 33 blocks.

| C configuration | Admit the deciding block | Replay within that admission | Reopen the winning database |
| --- | ---: | ---: | ---: |
| PR, profile enabled | 2,172 ms | 2,167 ms | 899 ms |
| PR, profile disabled (default) | 1,166 ms | 1,161 ms | 925 ms |
| Upstream control | 1,126 ms | 1,121 ms | 773 ms |

Each column reports the median of three runs per configuration in
rotating order on the same Linux x86-64 host (AMD EPYC 9V45, GCC 14.2,
`-O2`). Admission includes replay. Reopening was timed separately in a
fresh process with the OS page cache left in place. This synthetic case
had 131,106 stored block records, 36 signed transactions on the winning
chain and a 14 MiB state file. The timings apply to this workload.

The production C node reopened at B65,569. Its tip and post-state root
matched a separate run of B alone. The contract held 678 coins and
stored 29, compared with 414 and 17 on A. The compact client verified
the account balance of 145 against the independently obtained winning
header using a 416-byte witness with five proof steps. The committed
post-state root was
`2934793eede99300a42d82e5d341df6971a551c32f0269aa31f7be487da49863`.
With the profile disabled, the tip matched upstream and the reopened
`blocks`, `state` and `book` files matched upstream byte for byte.

Disk-checkpoint recovery was tested in C. Bend 2.0.40 replayed the
shorter fork from block records through height 131. In both profiles its
tip, balance and computed logical root matched the corresponding C run.

### Disk-backed Book validation at `0eaa065`

On upstream `0eaa065270532ff281eef3c4c574de7163bcce7e`, the opt-in
profile hashes the accepted source files through the selected ancestor's
Book marks, followed by the files newly accepted in the block. The C and
Bend implementations scan the persisted Book prefix to compute this
digest. The cost of that scan at production scale remains unmeasured.
The default profile uses the original block format.

Run `BEND=/path/to/bend bash examples/post-state-v1/check.sh` with Bend
2.0.40. The fixture admits 72 records and finishes at height 66. The
winning transaction pays seven units using an entry deployed before the
fork. A second definition present on the losing branch drops from the
winning Book commitment. Both clients discard the two incorrect claims
and recover the winning tip. Also run
`BEND=/path/to/bend bash examples/replicated-credit/check.sh` for the
separate header-bound account witness and full-block replay.

The kernel checks the claim-comparison and rejection laws. The file reads,
draft transaction resumption and disk restart are exercised by the
drivers. These tests do not establish general equivalence of file
resumption, availability, or canonical chain selection for a disconnected
client.
