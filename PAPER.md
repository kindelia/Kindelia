# Kindelia: A Minimal, Quantum-Resistant, Verifiable Decentralized Computer

Victor Taelin, December 3, 2026

## Abstract

Bitcoin gave the world neutral money with a fair launch and fixed rules.
Ethereum generalized that idea into a shared computer for smart contracts,
letting anyone deploy programs that hold value without a central operator. Ten
years on, Ethereum falls short of that promise in five fundamental ways: 60% of
its pre-Merge supply was premined, a small developer group changes its rules
every year, a full node takes over half a million lines of code, its signatures
are vulnerable to quantum computers, and its untyped VM makes formal
verification impractical while limiting global compute to a few million
operations per second.

Kindelia is a proof-of-work decentralized computer rebuilt from scratch to fix
all five flaws, designed so version 1 is its final version. It starts from an
empty ledger with no premine, no developer reward, and no upgrade mechanism.
Every cryptographic step uses a single primitive, SHA3-256, making accounts
quantum-resistant from block zero. A complete full node in C fits in < 10k
lines, roughly 57x smaller than Ethereum's. Smart contracts run in NanoBend,
the linear core of Bend, so they can be written and formally verified in the
same language that executes on-chain. Blocks arrive every second with 2^28
computation steps (roughly 160x Ethereum's raw arithmetic throughput), trading
base-layer payment volume for quantum-safe signatures and bounded chain growth.

## 1. Motivation and Principles

Ethereum proved demand for a global smart-contract platform, yet a decade in
production exposed five structural compromises in its base layer. Kindelia
rebuilds the network from scratch around five principles designed to remove
each one.

### 1.1 Decentralization

True decentralization exists only when no party holds a built-in advantage over
other peers in code, economics, or politics. Ethereum is decentralized in code
(anyone can run a node), yet compromised in both economics and politics:

- **Economics:** Genesis pre-allocated 72 million ETH across 8,893 accounts for
  founders and early buyers, roughly 60% of all ETH in circulation at The Merge
  in September 2022 [1].
- **Politics:** Core developers regularly rewrite consensus rules through hard
  forks. After the 2016 DAO exploit, they altered the chain to revert the
  stolen funds [2].

When an insider group starts with most of the coin or retains authority to
change the rules, users are still trusting an institution.

Kindelia eliminates both advantages. It has no genesis block, no premine, no
developer reward, and no governance. Every coin enters circulation through
proof of work. Version 1 is built to be the last: there is no version field in
the wire format and no upgrade path. Because consensus cannot be patched later,
it freezes only the bare minimum (byte layout, validity, execution, fork
choice, and launch constants), leaving networking, storage, and wallets free to
evolve per client.

### 1.2 Quantum Resistance

Every Ethereum account relies on elliptic-curve signatures (ECDSA), whose
discrete-logarithm assumption falls in polynomial time to Shor's algorithm [3].
Once capable quantum hardware arrives, exposed keys can be forged and drained.
Networks with governance hope to hard-fork in time; a network that never
upgrades has no second chance.

Kindelia rests its entire security on one primitive, SHA3-256 [4], for block
chaining, proof of work, addresses, contract hashing, and 32-chain Winternitz
one-time signatures [5, 6]. With no elliptic curves, pairings, or lattices, the
only known quantum speedup is Grover's search [7], leaving 128 bits of preimage
security.

The tradeoff is explicit: each signature is 1,024 bytes, and every key signs
only once (Section 3.2).

### 1.3 Simplicity

You cannot trust what you do not understand. Running an Ethereum full node
requires both an execution client and a consensus client, spanning over half a
million lines of code:

    Ethereum full node (go-ethereum + Prysm)    533,173 lines
    Kindelia full node (C reference client)       9,355 lines

Almost no user can audit half a million lines, so in practice everyone trusts
the few teams that maintain them. Complexity also hides consensus bugs and puts
machine-checked verification out of reach.

Kindelia's reference C client (virtual machine, miner, networking, wallet, and
HTTP server) is roughly 57x smaller, small enough for one engineer to read
whole. It stays that small by leaving out everything a shared computer does not
strictly need: Merkle state roots, light clients, receipts, event logs, storage
slots, nonces, transaction types, fee markets, and human-readable names.
(Ethereum's count excludes third-party libraries; Kindelia uses only the C
standard library, though its size will grow as the items in Section 5 land.)

### 1.4 Formal Verification

Smart contracts hold real money and cannot be patched after deployment. A
single bug can cause permanent loss: the 2016 DAO exploit alone drained 3.6
million ETH [2]. Tests check only the inputs someone thought to try; ruling out
entire classes of bugs requires mathematical proof.

On Ethereum, formal verification is rare because the architecture fights it.
Contracts are written in Solidity, compiled to untyped EVM bytecode with
mutable storage and reentrant calls, and proved in separate external tools
against hand-written models of the EVM. Any mismatch between the model and the
actual machine silently invalidates the proof.

Kindelia is built on Bend [8], a functional language where programs and
mathematical proofs live together:

- **Contracts:** On-chain programs run in NanoBend, the typed, linear,
  first-order executable core of Bend. Contracts can be written and formally
  verified in the same language they execute in, so proofs hold directly about
  the code that runs.
- **Protocol:** Consensus is designed to be specified by formal laws in Bend
  and proved across mirrored clients in Bend and Lean, alongside reference
  clients in C, TypeScript, Go, and other languages. The laws of the Bend
  model and their proofs can be checked as described in Section 5.

### 1.5 Speed and Its Tradeoffs

Ethereum's base layer executes 5 million gas per second (60 million gas per
12-second block [9]), at most 1.67 million integer additions per second shared
by every user on Earth. Because on-chain compute is that scarce, real
applications push their logic onto centralized servers, reintroducing the trust
a blockchain exists to remove.

Kindelia produces 1-second blocks capped at 2^28 interactions per second,
giving 12x faster blocks and roughly 160x Ethereum's raw arithmetic throughput.
Dropping Merkle state hashing and garbage collection lets a single CPU core run
a full 2^28-work arithmetic block in under 0.03 s.

                       Kindelia             Ethereum
    Block time         1 s                  12 s
    Computation / s    268M interactions    5M gas (1.67M additions)
    Payments / s       12 (<=14 encoded)    238 limit, 25 average (2026)

Ethereum figures: 60M gas per 12 s block [9], 3 gas per addition, 21,000 per
payment, and 2.17M daily transactions in 2026 [10].

This speed involves three deliberate tradeoffs:

- **Fewer base-layer payments:** 1,024-byte hash signatures and 16 KiB blocks
  cap simple transfers at 12 per second in the current text format (at most 14
  with bit encoding). Kindelia optimizes for fast, heavy on-chain computation
  rather than base-layer payment count.
- **Higher orphan rate:** At 1-second proof-of-work blocks, network simulations
  show roughly 15% orphaned blocks across global links, lowering the honest
  mining threshold from 50% to about 46%.
- **Full nodes only:** There are no light clients. Chain growth is capped at
  517 GB per year (16 KiB/s), and replaying a year of completely full blocks
  takes about 5 weeks on one CPU core.

The remainder of this paper is an overview of the language and protocol;
`SPEC.md` is the complete specification.

## 2. NanoBend

NanoBend is the contract and transaction language: the typed, linear,
first-order core of Bend.

Types:

    ⊤        unit, value $
    ⊥        empty
    A & B    right-nested pair, value (a, b)
    A | B    right-nested choice, value -a or +b
    μX. T    recursive type
    U64      64-bit unsigned integer, 0 .. 2^64 - 1

Functions eliminate their argument piece by piece, then construct a result:

    λx.                  bind value, used exactly once
    λ-x.                 bind value and erase it
    λ+x.                 bind value, shared via reference count
    λ$                   unpack unit $
    λ!                   unpack pair (a, b)
    λ{ -: ..; +: .. }    branch on choice (omitted branch halts)

Key properties:

- **Static linearity:** Copies and erasures are explicit in syntax. Memory is
  reclaimed deterministically with no garbage collector, and every copy can be
  metered.
- **First-order:** Functions are not runtime values. All code lives in the
  immutable on-chain Book and is called by index.
- **Total arithmetic:** 13 `U64` operations (`+ - * *^ / % & | ^ << >> == <`)
  wrap modulo 2^64. `*^` returns the high 64 bits of multiplication; division
  or modulo by 0 returns 0; shifts by 64 or more return 0; `==` and `<` return
  `+$` or `-$` of `⊤ | ⊤`.

For example, a list of numbers is `μX. ⊤ | U64 & X`, with empty list `-$` and
cons cell `+(n, rest)`.

## 3. Protocol Specification

`H(a, b)` denotes SHA3-256 over the concatenation of `a` and `b`. All integers
are 64-bit little-endian. Currency is measured in Ki, where `1 Ki = 10^6` base
units.

### 3.1 State and Book

    State : Hash → Account  (key : Hash, coin : U64)
                 | Contract (main : U64, coin : U64, stat : S)

    Book  : [Definition]

- **Book:** Append-only table of published types, functions, and constants,
  indexed from 0. Code references entries by index (`@12`); there are no global
  names.
- **Account:** Address is the hash of its initial public key. Created on first
  receipt of coin. `key` is the public key required for its next transaction.
- **Contract:** Address is `H(maker, salt)` (40 bytes, where `maker` is the
  transaction sender or calling contract). `main` is its Book entry index and
  `stat` is its single typed state value.

Before block 0, `State` is empty and `Book` contains three built-in types:

    @0  Hash = U64 & U64 & U64 & U64
    @1  Data = μX. ⊤ | U64 & X
    @2  Actn = Data | (U64 & U64 & U64 & Data) | (Hash & U64 & Data) | Data

### 3.2 Signatures

Accounts authenticate with 32-chain, 8-bit constant-sum Winternitz one-time
signatures [5, 6] over plain SHA3-256:

    part(i) = H(secret, byte(i))            i = 0 .. 31
    top(i)  = H^255(part(i))
    key     = H(top(0), .., top(31))
    sign(i) = H^(d(i))(part(i))             d(i) = byte i of digest

- **Verification:** Hash each `sign(i)` an additional `255 - d(i)` times and
  check that the 32 tops hash to `key` (4,080 hashes total, under 2 ms).
- **Constant-sum digest:** No checksum chains are used. Only digests whose 32
  bytes sum to 4,080 are valid [6], preventing an attacker from forging by
  advancing chains. The signer increments `tx.salt` until met (~1,000 tries).
- **One-time use:** Signing two messages with the same key drops forgery cost
  to roughly 2^49 hashes. Every valid transaction rotates the account to `next`.

### 3.3 Transactions

A transaction is a one-shot NanoBend program paid for by an account:

    Tx = (from : Hash, next : Hash, fees : U64, work : U64,
          size : U64, salt : U64, body : Code, sign : Sign)

    from    paying account address
    next    public key for the account's next transaction
    fees    fee paid to the miner
    work    maximum computation work allowed (Section 3.5)
    size    maximum byte budget allowed (Section 3.5)
    salt    nonce varied until digest bytes sum to 4,080
    body    NanoBend source file
    sign    1,024-byte signature over H(start, level, bytes before sign)

Wire layout: `from` 32, `next` 32, `fees` 8, `work` 8, `size` 8, `salt` 8,
`body_len` 8, `body`, `sign` 1,024 (minimum 1,128 bytes). Transaction ID is
`H(all bytes)`. The signed hash starts with the network's two launch
constants, `start` and `level` (`D0 = 2^level`, Section 3.7), so a transaction
signed for one network, such as a test network, is invalid on every other.

A transaction is valid iff:

1. `from` exists in `State` and holds at least `fees`.
2. `size` is at least the transaction's byte length.
3. The digest byte sum is 4,080 and `sign` matches `from.key`.

Execution proceeds in two steps:

1. Debit `fees` from `from` and set `from.key = next`.
2. Load and execute `body`. If loading or execution fails, revert all effects
   of step 2 while keeping step 1.

Because step 1 always commits on a valid signature, a broken body never traps a
one-time key. No account nonces are needed: rotating `key` prevents replay while
the wallet never gives an account the same key twice, and a stuck transaction
can be replaced by chaining a higher-fee transaction signed with `next`.

### 3.4 Execution and IO

NanoBend functions are pure. Side effects use defunctionalized IO:

    IO S = Done(stat : S, retr : Data)
         | Exec(actn : Actn, stat : S)

    main : S & Hash & U64 & U64 & Data → IO S
           (stat, from, coin, height, argm)

- `Done` ends execution, stores `stat`, and returns `retr` to the caller.
- `Exec` requests an action from the node, which runs it and re-invokes `main`
  with the saved `stat`, same `from`, `coin = 0`, and the action's result as
  `argm`.
- The node knows a `main` by its type: `Hash`, `Data` and `Actn` are the Book's
  own (`@0`, `@1`, `@2`), and `S` is one named type, or `U64`. A type written
  out twice is two types.

Four actions (`@2 Actn`):

    Actn = Defn(code : Data)
         | Inst(main : U64, init : U64, salt : U64, argm : Data)
         | Send(addr : Hash, coin : U64, argm : Data)
         | Hash(data : Data)

- **Defn** (`-code`): Appends a NanoBend file (8 bytes per `U64`, little-endian)
  to the Book. Returns the first new Book index.
- **Inst** (`+-(...)`): Deploys a contract at `H(maker, salt)` with state
  `init(argm)`. Returns its address; fails if a contract is already there.
- **Send** (`++-(...)`): Transfers `coin` to `addr`. If `addr` is a contract,
  runs its `main` to `Done` and returns `retr`. If absent, creates an account.
- **Hash** (`+++data`): Computes SHA3-256 of `data`, returning `@0 Hash`.

A transaction body must end with a `main` whose state type is `⊤ | K`, invoked
as `main(-$, from, 0, height, -$)`.

Execution guarantees:

- **No reentrancy:** A contract awaiting an `Exec` result is marked busy; any
  `Send` to a busy contract fails.
- **Atomicity:** Out-of-work, out-of-size, insufficient coin, busy contract, or
  a missing branch aborts and reverts the entire body.

Example transaction body sending 2.5 Ki to address `(a, b, c, d)`:

    S = ⊤ | ⊤;
    main : S & @0 & U64 & U64 & @1 → (S & @1) | (@2 & S) = λ! λ{
      -: λ$ λ-x. +(++-((a, b, c, d), 2500000, -$), +$);
      +: λ$ λ-x. -(-$, -$);
    };

Example contract that increments and returns a counter on every call:

    Hash = @0;
    Data = @1;
    Actn = @2;
    IO   = (U64 & Data) | (Actn & U64);

    init : Data → U64 = λ-argm. 0;

    main : U64 & Hash & U64 & U64 & Data → IO =
      λ! λ+count. λ-rest. -([count + 1], +([count + 1], -$));

### 3.5 Metering

Execution time is bounded by `work`:

    value-taking λ, branch, U64 operation  1
    constructing a pair, choice, or U64    1
    each extra use of a shared variable    1
    function call that is not a tail call  1
    tail call, erasure                     0
    each read of a cell kept in the state  2^7
    each new cell left in the state        2^8
    each state-tree node an action walks   2^7
    each call of a main                    2^10
    Hash (per U64 word)                    2^8
    Send                                   2^12
    Inst                                   2^13
    Defn (plus 2^9 per U64 word of code)   2^12

Every cell is made by a step that counts, so a run's memory is bounded by its
work, and every call that deepens the stack counts, so its stack is too.

State memory is priced as a cache miss, about 100 ns against 1 ns for a plain
step, because no CPU cache holds it. A run pays 2^7 before reading a cell that
was in the state before its transaction, the transaction pays 2^8 for each new
cell it leaves there, and each node of the state's binary tree (keyed by
address bits) that a `Send`, an `Inst`, or a returning contract call walks
costs 2^7. Copying, erasing or moving a stored value whole reads nothing and is
free; a stored pair that every arm of a function opens or erases, one at least
opening it, is read as the function is entered, whichever arm then runs.

A run's own memory is priced too. No transaction is capped below a block's
work; instead a read that misses the cache costs the work of the time it
takes. A cell is near while it is among the last 2^18 born, or on one of the
last 2^8 pages entered; any other read counts 2^8, and a transaction pays the
larger of its work and that count. A file's code is not priced so yet: calls
among functions far apart hold a node for up to 3.4 s.

Storage growth is bounded by `size`: the transaction's byte length plus 16
bytes per cell that the state grows by. The whole state is one value, and the
growth is its size after the transaction minus its size before:

- A value's size is counted as a tree: each pair is 1 cell, a `U64` inside a
  pair and `$` are 0, a `U64` directly under a choice tag is 1, and other
  choice tags are free (up to 31 per cell). Every node computes the exact
  same size regardless of internal sharing or retained history.
- A new account costs 10 cells, wherever its address falls (free via block
  reward). A new contract costs 8 cells plus its initial state. A `Defn` costs
  1 cell per 16 bytes of code, 2 per definition and 1 per type node.
- The chain keeps a file's text, never its machine code: a transaction that
  calls into a file pays for compiling it (2^12 work and 2^6 per byte, once
  per transaction), so nothing a node keeps is unpaid.
- There is no storage rent and no refunds. All fees go to the miner.

Per-block limits (summing declared transaction budgets):

    work  <=  2^28
    size  <=  2^14 bytes (16 KiB)

There is no protocol minimum fee; miners select transactions freely.

### 3.6 Blocks

    Block = (prev : Hash, time : U64, nonc : U64, mine : Hash,
             count : U64, txns : [Tx])

    Head  = (prev : Hash, time : U64, nonc : U64, mine : Hash, pack : Hash)

    pack  = H(count, txns)
    hash  = H(H(prev, time, mine, pack), nonc)

Mining hashes only 40 bytes per nonce attempt; `hash` is interpreted as a
little-endian integer. The 112-byte head proves a block's work without its
transactions: a node learns what a chain is worth from its heads, and fetches
the transactions of the heaviest one alone. A block is valid iff:

1. `prev` is a valid block, or 32 zero bytes (no genesis block; height 0
   requires `time >= start`).
2. `time >= prev.time` (blocks dated in the future wait locally until due).
3. `hash * difficulty < 2^256` (in exact integer arithmetic).
4. Summed transaction budgets satisfy `work <= 2^28` and `size <= 2^14`.
5. Every transaction is valid when applied in order.

The miner address `mine` receives the block reward plus all transaction fees
(if `mine` is a contract, its coin increases without running `main`). Blocks
carry no state root.

### 3.7 Difficulty

Block `n` targets `n` seconds after launch (`start`), following Bitcoin Cash's
ASERT schedule [11]:

    x          = height - (prev.time - start)
    q, r       = floor(x / 2^10), x - q * 2^10
    difficulty = max(1, floor(D0 * (2^10 + r) * 2^q / 2^10))

- `x` measures how many blocks the chain is ahead of schedule (with
  `prev.time = start` at height 0).
- Difficulty doubles per 1,024 blocks ahead and halves per 1,024 seconds
  behind, starting from `D0 = 2^32`.
- Reading `prev.time` rather than the block's own timestamp eliminates
  timestamp-manipulation races where miners backdate blocks for extra weight
  [12].

### 3.8 Issuance

    reward(height) = 10,000,000 >> (height >> 26)    base units

Issuance starts at 10 Ki per block, halving every 2^26 blocks (~2.13 years),
and terminates after 24 eras (~51 years) at 1,342,176,743.13 Ki total supply.

### 3.9 Fork Choice

The canonical chain is the valid chain with the highest cumulative difficulty;
ties break by first seen.

## 4. Measurements

Single-core timings measured on an Apple M4:

    SHA3-256 hash                         480 ns
    Winternitz sign / verify              1.8 ms
    Proof-of-work attempt                 487 ns (2.05M / s)
    Simple payment                        1,294 bytes, 1.9 ms
    Full 2^28-work block, arithmetic      0.01 to 0.03 s
    Full 2^28-work block, building memory 0.2 to 0.3 s
    Worst 2^28-work transaction found     3.4 s (cache misses of code; unpriced)

In a 105-second local test with 12 miners across two machines, all 12 nodes
converged on one chain and confirmed all 80 submitted payments using roughly
4 MB of memory per node.

## 5. Status

No mainnet is live. A reference C client (9,355 lines) runs local and multi-node
test networks on macOS and Linux, including node, miner, wallet, and block
explorer. Remaining work before launch:

- **Formal verification.** [LAWS.bend](bend/LAWS.bend) states the laws of
  the Bend model. [PROOF.bend](bend/PROOF.bend) supplies their proofs.
  To check them from the Kindelia repository root, use Bun 1.4.5, set
  `BEND_SRC` to a checkout of [Bend at 4537704](https://github.com/bendlang/bend/tree/453770473aacaae7334e189034713dcfd82f4562),
  and export `BENDTT` as the path to the kernel executable built from that
  checkout's `bend2/bendtt.lean` with Lean 4.34.0.

  ```sh
  bun "$BEND_SRC/bend2/main.ts" bend/PROOF.bend --verdict
  ```

  A successful kernel check prints `ALL PROOFS CHECK`. Proving the C
  implementation against the model and building the Bend-to-NanoBend
  compilation pipeline remain future work.
- **Metering:** The stack a run can use per unit of work is measured (under 16
  bytes), not proved.
- **Linear loading:** Loading code is measured linear in input size, not
  proved.
- **Wire encoding:** Code currently travels as text; type-guided bit encoding
  is designed but not yet built.
- **Execution and storage:** The node keeps state in memory rather than in a
  single memory-mapped file, so it ends when its state outgrows its memory:
  at 571 million kept cells (57 million accounts) on 16 GB, 6.5 days of full
  blocks at the soonest. On a disk (a 28 GB state, 16 GB of memory) the
  worst block measured took 120 s by reads and 12.5 to 15 min by writes.
  A run's stack is 2^33 bytes, more than a block's work opens by measure, so
  no run ends "out of stack"; but which byte a run reaches is set by the
  compiler's frames, not by the language: that bound must be proved before
  launch.
- **Calibration and audit:** Action work prices and mainnet launch constants
  are provisional. No external audit or open-Internet testnet has been run.

## References

1. Ethereum genesis allocation and post-Merge issuance:
   https://github.com/ethereum/go-ethereum and
   https://ethereum.org/roadmap/merge/issuance/
2. CoinDesk (2016). Ethereum Executes Blockchain Hard Fork to Return DAO Funds.
   https://www.coindesk.com/markets/2016/07/20/ethereum-executes-blockchain-hard-fork-to-return-dao-funds
3. P. Shor (1995). Polynomial-Time Algorithms for Prime Factorization and
   Discrete Logarithms on a Quantum Computer. https://arxiv.org/abs/quant-ph/9508027
4. NIST (2015). FIPS 202: SHA-3 Standard.
   https://csrc.nist.gov/pubs/fips/202/final
5. R. Merkle (1990). A Certified Digital Signature. CRYPTO '89.
6. A. Hülsing et al. (2022). SPHINCS+C: Compressing SPHINCS+ With (Almost) No
   Cost. https://eprint.iacr.org/2022/778
7. L. Grover (1996). A Fast Quantum Mechanical Algorithm for Database Search.
   https://arxiv.org/abs/quant-ph/9605043
8. HigherOrderCO. Bend. https://github.com/HigherOrderCO/Bend
9. The Block (2025). Ethereum raises block gas limit to 60M ahead of Fusaka.
   https://www.theblock.co/post/380687
10. Ethereum Institutional (2026). State of the Ledger.
    https://ethereuminstitutional.org/research/state-of-the-ledger
11. Bitcoin Cash Node (2020). ASERT Difficulty Adjustment Algorithm.
    https://upgradespecs.bitcoincashnode.org/2020-11-15-asert/
12. A. Yaish et al. (2023). Uncle Maker: (Time)Stamping Out The Competition in
    Ethereum. https://eprint.iacr.org/2022/1020
