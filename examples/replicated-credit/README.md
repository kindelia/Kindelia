# Redeeming a replicated credit after the issuer goes offline

Run from the repository root with Python 3, a GNU C11 compiler on a
little-endian 64-bit host, loopback networking and a Bend compiler with `File.lock` (Bend 4).
For the C node and Python light-client fixture, run
`python3 examples/replicated-credit/light.py`.

```sh
export BEND=/absolute/path/to/bend
bash examples/replicated-credit/check.sh
bash examples/post-state-v1/check.sh
```

The first command builds both candidate clients in temporary directories. It
exits nonzero if either client fails or a positive or negative control gives
an unexpected result. The second runs the existing #338 regressions in the
legacy and candidate profiles.

## Scenario

An issuer earns the genesis reward and signs a NanoBend payment order for
10,000 base units to a fixed claimant. The harness replicates only the genesis
block and signed order to another process's storage. The issuer processes
exit and their directory is removed before the replica starts serving. The
client starts in an empty directory with the mirror URL, SHA3-256 pins for
the genesis body and order, and its own synthetic wallet identity.

1. The client fetches the order by content ID over loopback HTTP, checks
   its digest and submits the same bytes. The replica's C node admits the
   signature to its pool, constructs A1 and validates it. A second
   submission must be refused. The issuer pays the pool fee of 4,096.
2. The claimant signs a second transaction paying 5,904 to the payout address.
   A2 credits the payout, charges 4,096 to the claimant and rotates its signing
   key. The claimant now has a *present* account with balance zero.
3. A second C miner builds B1, B2 and B3 from the common genesis. A1/A2
   remain selected through the tie at B2. B3 has more cumulative work.
   Both accounts are now absent. The harness checks the replica's header
   against the rival miner's B3 header.
4. The A1 opening still authenticates 10,000 under A1. Under B3, the C
   verifier rejects both the saved A1 credit and the saved A2 payout
   openings. Replaying the old header alongside its old opening fails the
   current tip-ID check. Asking the valid A1 opening to prove 101 fails.

## What the clients verify

For each inspected balance a new Bend process starts with an empty chain
and feeds the received raw block bodies to `Chain.add`. This checks
signatures, execution, post-state and fork choice without accepting saved
signature keys from the replica. It returns the digest of the selected
line’s genesis, the tip ID and the entry from `State.get`. The client
checks that genesis against its pin and compares the amount and current key, or
absence, to the expected result.

A separate C verifier receives that selected ID, the requested address,
and two objects from the replica: a header and an address opening. It
checks the header hash against the ID before calling `block_verify_state`.
For membership it also hashes the account's coin and key and checks the
result against the authenticated entry digest. For absence it requires an
authenticated empty path or a leaf with another address. The opening has
three 32-byte roots (transactions, trie and Book), a leaf flag, leaf
address and entry hash, hop count and ordered (bit, sibling) hops, then
coin and key for an included account. Integers in this fixture encoding
are eight bytes little-endian. Counts are bounded and the verifier
requires the entire opening to be consumed.

## Assumptions and limits

The replica must already have the public order, retain the blocks and be
reachable. The client knows the intended voucher and genesis pins out of
band. Any holder may relay the order, but its signature fixes the payee.
The claimant needs its own key for the later spend. All keys and clocks
are deterministic test data. The processes use separate working
directories on one host. The Python server provides synthetic application
transport over HTTP; it does not exercise native UDP discovery or add
endpoints to the node.

The Bend client selects among the branches the mirror actually supplies.
Withholding a heavier branch is outside this test. The C witness verifier
uses the resulting selected header. Full replay here is an independent
execution check, not a light-client sync cost measurement. Reorganizing
out a transaction removes its effect at B3; a later block could include
the order again if its signing key and funds still permit it. This is
native account credit and spend. It makes no exchange, order-book,
data-availability, finality or contract-substate proof claim.

For the companion wallet experiment that verifies a state opening without
replaying blocks, see [light-client evidence and V1 decision](LIGHT.md).
