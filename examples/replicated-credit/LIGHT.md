# Offline wallet experiment for #338

Keep the 112-byte header in the candidate. It authenticated a payment account and a job-specific marker without downloading the transaction list or running the VM. The 144-byte alternative saved 32 bytes on each first opening, and added 32 bytes to every header downloaded. This experiment supports adding an example to #338. Activation, a new header, new node endpoints and changes to fork choice need separate evidence.

## V1 review decision

Decide before the consensus format freezes whether every opted-in block must bind its canonical post-execution, post-reward account map and Book. Keep the 112-byte header and the existing fork-choice rule. Require full validators to reject a claimed root that disagrees with execution. Wallet APIs and proof delivery can evolve independently.

- **Protocol necessity:** the legacy header authenticates the transaction digest, not the result of applying those transactions. An application may publish its own authenticated data, but it cannot retroactively make every legacy block commit to native balances, signing keys, or the Book.
- **What this example tests:** given a checkpoint, advertised headers and a witness, a wallet checks the advertised work and one selected value or absence without running the VM or fetching transaction lists.
- **What it does not test:** independent validation of post-checkpoint transitions, best-chain visibility on the public network, trustless bootstrap, completeness of a payment history, or proof that a provider's computation was correct.
- **Acceptance gate before activation:** retain the C/Bend agreement and invalid-root rejections in the original fixture, measure sustained root-update cost under realistic state and workloads, and document the validity, availability and freshness assumptions exposed to wallets. This example is not an activation request.

## Reproduce

Tested on x86-64 little-endian Linux, Python 3.12.16 and GCC 14.2. Public upstream refs at measurement were main `f89f979df146494a4e1cc1b2b8ec164ebb366bae` and PR #338 `f7d0522834550b20ab013357132adb3933d545fb`. From a checkout containing this example, run `python3 examples/replicated-credit/light.py` at the repository root. On the current base the full Bend client in `check.sh` requires a compiler with `File.lock` (Bend 4). All keys and amounts are synthetic.

Two local C stores admit the full blocks. The Python client reads snapshots of two local honest peers over an in-memory transport. Each peer advertises a 32-byte tip ID. The client requests missing ancestors backwards, validates forwards and keeps verified headers and their cumulative weights across a simulated offline interval. No peer executes on behalf of this verifier during a timed query. Replies model payloads only. Request IDs, status codes, retry time, socket framing, disk I/O and network latency are excluded. Both full-body variants retain a state witness: a VM-free client cannot deduce an account from a block body alone.

## Checkpoint and selection

The wallet starts with a trusted block ID, height, timestamp and u128 accumulated work (64 bytes if serialized with u64 height and time). These local inputs are outside the transfer totals. The profile and network parameters must also be known. Genesis is height 0, time 1000 and work 8. Both candidate formats have explicit, different pins in the code. Main uses the legacy flat transaction pack and has no post-state commitment.

For each new header the client authenticates its ID using the two SHA3 stages, links the parent, checks monotone time, computes difficulty from height and parent time, and checks the little-endian hash times difficulty against the strict 256-bit bound. It defers a header over 8 seconds ahead of its simulated clock and can retry. Division for negative retarget offsets floors. The sum follows C unsigned 128-bit arithmetic and caps an individual contribution at 2^127 when the exponent exceeds 116. The fixture never overflows. The first observed candidate at equal work remains selected.

The boot sees G and A1. On return, one peer shows B4, the other A3. A1/A2/A3 contribute 8 each. B1 contributes 8 and its later timestamp lowers B2/B3/B4 to 2 each. Including genesis this gives A3 weight 32 and B4 weight 22. One header is checked at boot and six on return, since A1 is cached and both continuations descend from the trusted G. A separate equal-work case checks both observation orders.

## Payload and verification

The table records the historical fixture, including its payload sizes. The SHA3 counts and median timings predate c5e23f6. They used a warm-process client CPU-path elapsed time in microseconds over 101 repetitions on one cloud x86-64 host. The current address witness also hashes addresses before selecting trie branches. The candidate C node generated and admitted all underlying transactions and post-states. The 144-byte alternative is a counterfactual with header `prev | time | nonce | miner | tx_root | post`. The harness relinks and remines all its headers over the same logical sequence. Only the existing #338 profile underwent full node admission.

| Method | Boot sync + response | Resume sync + response | Total B, boot / resume | SHA3 calls, boot / resume | Median µs, boot / resume |
| --- | ---: | ---: | ---: | ---: | ---: |
| #338 header and compact opening | 176 + 256 | 736 + 336 | 432 / 1,072 | 7 / 19 | 18.3 / 50.2 |
| 144-byte header and opening | 208 + 224 | 928 + 304 | 432 / 1,232 | 6 / 18 | 12.5 / 36.5 |
| Full bodies during sync | 1,546 + 224 | 3,502 + 304 | 1,770 / 3,806 | 8 / 30 | 17.3 / 51.1 |
| #338 headers then whole queried body | 176 + 1,714 | 736 + 1,790 | 1,890 / 2,526 | 8 / 20 | 17.8 / 40.1 |

Each historical row verified one membership path, with one hop at boot or three on return, and hashed the account preimage. The compact opening sends tx, map and Book roots (96 bytes), an 80-byte path prefix, 40 bytes per hop and 40 bytes for balance and key. The verifier authenticates the state through both `G` and `P` commitments. With post in the header, map and Book roots suffice. With all bodies the client derives the header and tx digest from each body. Fetching only the selected whole body after syncing headers adds an explicit 8-byte length in this fixture and rederives the header for comparison. Message/datagram boundaries supply lengths in the other three modes. At 60de2c1 the three nonempty bodies measure 1,482, 1,480 and 1,477 bytes. The compact opening on return has four hops and occupies 376 bytes. Empty bodies measure 120 bytes.

With N newly fetched headers and first openings at Q distinct newly fetched blocks, moving post into the header costs 32(N − Q) extra bytes relative to #338, assuming both clients cache the per-block roots. Boot has N=Q=1. Resume has N=6 and Q=1. Additional queries at cached blocks, lookups in already-synced history and transport framing change the marginal comparison. Neither a new Merkle transaction tree nor a 32-byte header expansion is needed to open a state root.

## What a wallet can display

* At A1 the claimant has 10,000 and the expected key. At A2 the payout receives 5,904 after the claimant spends its credit and pays a fee of 4,096. At A3 the claimant account still exists, has zero balance and a rotated key. On B4 the address has an authenticated nonmembership witness.
* The payout signs a one-unit transfer to a marker address derived from a domain, job digest, result digest, voucher digest and payout address. At A3 membership opens that specific marker. For all three payments the optional application check authenticates the complete single-transaction list against the wallet's exact signed order. If the wallet does not already possess those orders, their raw sizes are 1,362, 1,360 and 1,357 bytes, outside the balance-only table. The marker alone does not identify who funded it. The signed order and the chosen single-transaction fixture supply attribution under the valid-chain assumption. Anyone who learns a digest can derive the marker. Its presence cannot certify that a computation ran or its result is correct. The marker is a synthetic payment address with no spending key used for it.
* The A1 proof still verifies for A1 after return. It fails against A3. A historical account value, inclusion of one order, and a current balance answer different questions. On general blocks a failed body may still charge fees and rotate a key. The transaction commitment is a flat hash of count and bytes, so the single-transaction trick does not provide a logarithmic inclusion proof in a multi-transaction block. A complete payment history requires a retained history/index with coverage and independent validation of the claimed effects. An address proof alone cannot supply that.
* Both peers missing the requested witness produces “unavailable” with zero proof payload. An old proof can be reported as historical, never as confirmation at the newer header. Both offline gives zero bytes and zero new checks. If each advertises its tip and returns only its tip object, missing parents prevent either extension from reaching the checkpoint: 288, 352, 1,661 or 288 bytes and zero PoW validations in table order. Cached historical facts remain available to the extent their proofs were retained.

### Resuming an intermittent wallet

The fixture now distinguishes a verified value at a named block from freshness of the wallet's chain view. A downloaded proof for the cached best block is **stale** after an offline or incomplete sync, even though the proof still verifies. A different best observed block needs a witness for that exact block. The test simulates the old service disappearing: one peer supplies an entire advertised header path, and a separate service supplies the witness. Header-only sync without that witness gives **unavailable**, never authenticated absence. Older proofs remain historical. Completing the observed paths does not establish global freshness or chain validity.

A production provider should key requests by network/profile, exact block hash and account, and distinguish unavailable/pruned from nonmembership. Discovery, retention, retries and delivery belong in clients and providers, not this consensus patch. At exactly one second per block, 112 bytes per new header is 403,200 bytes for an hour or 9,676,800 bytes for a day, before advertisements, duplicates, forks or framing. The six-header fixture is not a daily mobile bandwidth measurement.

## Trust boundary

An accepted proof authenticates one value or absence against a particular header. Descendant headers prove advertised work. They do not prove signature validity, successful execution, correct post-state transitions, data availability, or that these are the heaviest valid tips in the network. Even the full-body comparison omits execution. Resolving canonicality needs independent assurance of validity (full validation, an independently trusted block, or a sound validity proof) and evidence/assumptions about observing the best valid work, including competing branches and partitions. Reorganizations remain possible. A trusted checkpoint excludes competing histories that diverged before it. Two local honest peers and fixture genesis pins establish neither public-network freshness nor trustless bootstrap.
