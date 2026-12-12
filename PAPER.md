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
quantum-resistant from block zero. A complete full node in C is 6,461
lines, roughly 83x smaller than Ethereum's. Smart contracts run in NanoBend,
the linear core of Bend, so they can be written and formally verified in the
same language that executes on-chain. Blocks arrive every 4 seconds with 2^24
units of work (roughly 2.5x Ethereum's raw arithmetic throughput), trading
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
    Kindelia full node (C reference client)       6,461 lines

Almost no user can audit half a million lines, so in practice everyone trusts
the few teams that maintain them. Complexity also hides consensus bugs and puts
machine-checked verification out of reach.

Kindelia's reference C client (virtual machine, state on disk, miner,
networking and wallet; the optional block explorer is 859 lines more) is
roughly 83x smaller, small enough for one engineer to read whole: by rule it
stays under 64,000 tokens, comments included. It stays that small by leaving
out everything a shared computer does not strictly need: Merkle
state roots, light clients, receipts, event logs, storage slots, nonces,
transaction types, fee markets, and human-readable names.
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
  clients in C, TypeScript, Go, and other languages. (Built today: the C
  client, and a second client in Bend that follows its chain; ten laws are
  written in Bend over the Bend client, proved in part: see Section 5.)

### 1.5 Speed and Its Tradeoffs

Ethereum's base layer executes 5 million gas per second (60 million gas per
12-second block [9]), at most 1.67 million integer additions per second shared
by every user on Earth. Because on-chain compute is that scarce, real
applications push their logic onto centralized servers, reintroducing the trust
a blockchain exists to remove.

Kindelia produces 4-second blocks capped at 2^24 units of work, giving 3x
faster blocks and roughly 2.5x Ethereum's raw arithmetic throughput. With no
Merkle state hashing, the slowest full block found (programs made to be
slow, each a whole block) runs in 0.061 s on a Linux PC (Ryzen 9 7900X)
and 0.032 s on an M4, under the 0.2 s each block is allowed.

                       Kindelia             Ethereum
    Block time         4 s                  12 s
    Computation / s    4.2M units of work   5M gas (1.67M additions)
    Payments / s       0.5 (2 a block)      238 limit, 25 average (2026)

Ethereum figures: 60M gas per 12 s block [9], 3 gas per addition, 21,000 per
payment, and 2.17M daily transactions in 2026 [10].

This speed involves three deliberate tradeoffs:

- **Fewer base-layer payments:** 1,024-byte hash signatures and 16 KiB blocks
  cap simple transfers at 2 a block, 0.5 a second: a payment is 1,363 to
  1,370 bytes to a random payee and pays two accounts' walks and sets
  (2^23 work, 128 cells of room, as the wallet asks); at most 4 transactions fit a block, only while the
  state is small and the least is asked by hand; and each transaction
  asks at least its own bytes plus 1,024 of room and 2^22 work, so whatever
  the state's shape, its account's walk is paid. Kindelia optimizes for
  fast, heavy on-chain computation rather than base-layer payment count.
- **Orphan rate:** Four one-core miners in Sao Paulo, New York, Tokyo and
  London, each link delayed and lossy by its distance, left 3.56% of their
  blocks off the best chain at 4-second blocks with every block full (each
  must be fetched and run before it is built on) and 2.88% with empty ones,
  no fork deeper than one block (measured at 2^25 work a block); empty
  blocks lost 9.5% at 1 s. Withholding blocks pays only from a third of
  the work (33 %, simulated on these delays at 4.38 % stale; a tie keeps
  the first seen), as on every proof-of-work chain.
- **Full nodes only:** There are no light clients. Whatever the blocks hold,
  the chain and the state grow at most 0.16 TB a year (the most a block
  grew in a run of blocks made to grow them: 16,646 bytes, 0.131 TB a
  year). What bounds the rate is a block's work (2^24: the C client checks
  a worst block in 0.03-0.06 s; a Bend 2.0.40 build of the Bend client
  runs the worst program inside the 4 s block, 2.2 s on an M4 and 3.3 s on
  the PC, but checks a worst block past it: SPEC 13, gap 27) and the price
  of a cold page of the state (2^17 work). A new node takes blocks as fast as it runs
  them from a near peer: a year of blocks full of payments in 1.1 days (83 a
  second, one M4 core), and from a single peer as far as Tokyo in 10 days
  (blocks of 6 payments, measured at 2^25).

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
                 | Contract (coin : U64, main : U64, stat : S)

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
  check that the 32 tops hash to `key` (4,080 hashes total, about 2 ms).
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

1. Its `work` pays the walk to its account in the state, and `from` is an
   account holding at least `fees`.
2. `work >= 2^22`, and `size` is at least its byte length plus 1,024: what
   its account's walk and write may cost, whatever the state's shape.
3. The digest byte sum is 4,080 and `sign` opens to `from.key`.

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

The node runs NanoBend on one interpreter: a file is checked and compiled,
to instructions that one loop runs, when a Tx reaches it; the Book keeps
only texts and each entry's place, on the disk, and what a Tx loads is
forgotten after it. Over 24 benchmarks it is 4.4 (M4) and 4.55 (Ryzen) times
slower than the native compiler it replaced; over the 16 that both run, 2.0
(M4) and 1.3 (Ryzen) times slower than NanoBend's own fastest interpreter.
Of that gap, metering costs 5 to 8 %; the rest is its instruction format. The
compiler was dropped to keep the client small: the engine fell from
47,112 tokens (with two assemblers) to 21,324.

Execution time is bounded by `work`. A run counts on the program's text,
each step before it is taken:

    a λ!, a pair or number written, a U64 operation    1
    *^, a λ{}, a call with its return                  2
    / and %                                             3
    an erasure of a pair or choice; each cell freed     7; 3
    a use of a shared pair or choice but the last       1
    a read of a run's own cell                          1 to 56, by how
                                                        many it holds
    each call of a main                                 2,560
    a read of a kept cell                               2^17 for a page's
                                                        first, else 3

Every cell is made by a step that counts, so a run's memory is bounded by its
work, and every call that deepens the stack counts, so its stack is too. Each
action is priced before it checks anything: Send 16, Inst 2^13, Hash 23 a
number; a Tx pays 2^18 and 13 per byte for each kept file it reaches, once,
before its load (a Defn, for its own file). The prices are set in nanoseconds: a unit is 1.5 ns, and
each price is the worst time measured of what it pays for, on one M4 core or
one Ryzen 9 7900X core, the slower, over 1.5 ns, rounded up. The block's 2^24
is half the largest power of two whose worst block stays under 0.2 s on
both in the C client; a Bend 2.0.40 build of the Bend client checks such a
block in 4.8-5.0 s on the M4 and 6.0-6.3 s on the Ryzen, past the 4 s
block (SPEC 13, gap 27). The cost: payments fell from 4 to 2 a block (from 1 to 0.5
a second), and the state's growth at full payment blocks halved.

State memory is priced as a disk read: the state lives in a file of 4 KiB
pages, and a transaction pays 2^17 for each page it reads first, before the
read, so a block reads at most 2^24 / 2^17 = 128 pages it did not pay for
already. A read that the work left does not pay is not made: the
transaction ends out of work there.

Storage growth is bounded by `size`: the transaction's byte length plus 16
bytes per cell it writes in the state:

- A value's size is counted as a tree: each pair is 1 cell, a `U64` inside a
  pair and `$` are 0, a `U64` under a choice tag is 1, and choice tags are
  free up to 20 in a row. Every node computes the same size whatever it
  shares.
- The state is one binary map keyed by the hash of each address, so a path
  deep in it costs its maker about 2^d hashes. Setting an entry writes its
  leaf, its body and each node above it.
- A `Defn` costs a cell per 16 bytes of what the Book keeps of it: its
  text with its size and its 0, and 8 bytes an entry.
- There is no storage rent and no refunds. All fees go to the miner.

Per-block limits (summing declared transaction budgets):

    work  <=  2^24
    size  <=  2^14 bytes (16 KiB)

So a block holds at most 4 transactions (by work; 7 by size). There is no protocol minimum fee;
miners select transactions freely.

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
4. Summed transaction budgets satisfy `work <= 2^24` and `size <= 2^14`.
5. Every transaction is valid when applied in order.

The miner address `mine` receives the block reward plus all transaction fees
(if `mine` is a contract, its coin increases without running `main`). Blocks
carry no state root.

### 3.7 Difficulty

Block `n` targets `4n` seconds after launch (`start`), following Bitcoin
Cash's ASERT schedule [11]:

    x          = height - floor((prev.time - start) / 4)
    q, r       = floor(x / 2^10), x - q * 2^10
    difficulty = max(1, floor(D0 * (2^10 + r) * 2^q / 2^10))

- `x` measures how many blocks the chain is ahead of schedule (with
  `prev.time = start` at height 0).
- Difficulty doubles per 1,024 blocks ahead and halves per 4,096 seconds
  behind, starting from `D0 = 2^32`.
- Reading `prev.time` rather than the block's own timestamp eliminates
  timestamp-manipulation races where miners backdate blocks for extra weight
  [12].

### 3.8 Issuance

    reward(height) = 10,000,000 >> (height >> 26)    base units

Issuance starts at 10 Ki per block, halving every 2^26 blocks (~8.5 years),
and terminates after 24 eras (~204 years) at 1,342,176,743.13 Ki total supply.

### 3.9 Fork Choice

The canonical chain is the valid chain with the highest cumulative difficulty;
ties break by first seen.

### 3.10 Network

Nodes talk over TCP, one stream a peer. Each second, and when it changes, a
node says its best block's hash; a peer that lacks the block asks for it.
The node that made a block sends it at once, unasked, to each peer whose
best is its parent: one leg to its maker's peers in place of three (tip,
ask, answer), which a block relayed by any other node still takes. A block
goes to a peer only so or in an answer, so no block goes to a peer twice. A
node dials 16 peers of its own choice, at most one per network (/16), and
accepts 48; no number of incoming streams takes a place it dialed. Addresses
are numbers: no name is looked up. A peer that reads nothing holds at most a
block's bytes, one answer, the tips sent since and the blocks made on the
tip it told; 4 MiB waiting closes it.

## 4. Measurements

Single-core timings, Apple M4 unless said:

    SHA3-256 hash                         480 ns
    Winternitz sign / verify              1.8 ms / 1.8 to 2.0 ms
    Proof-of-work attempt                 487 ns (2.05M / s)
    Simple payment                        1,363 to 1,370 bytes
    Slowest full block found (2^24 work)  0.032 s (Ryzen: 0.061 s)

A new node fetching 2,000 blocks full of payments (6 a block) from one peer
over TCP took 83 blocks a second from a near peer, which is as fast as it
runs them, 20 to 26 a second from a peer as far as New York (78 ms one way,
1% of packets lost) and 8 to 11 from one as far as Tokyo (186 ms, 2%). Four
miners in four cities at 1-second blocks: 9.5% of blocks off the best chain
(Section 1.5).

## 5. Status

No mainnet is live. A reference C client (6,461 lines) runs local and multi-node
test networks on macOS and Linux, including node, miner and wallet, and an
optional block explorer. Remaining work before launch:

- **Formal verification:** Ten laws of the protocol are stated in Bend over
  the Bend client, and Bend's checker accepts the proofs of all ten, on
  macOS and Linux. Three say less than a node runs: the one on coin (coin
  is kept, or the run shows two addresses with one SHA3-256 key) speaks of
  a state never saved to disk; the two on a block's signatures speak of a
  block applied in memory, and a node runs a block once from the state on
  disk, stopping where it needs a cell not in memory. The law that ties
  that run to the ten is proved for the engine and for a contract read
  from disk before its first call; for a transaction it is stated, not
  yet proved; for a whole block it is not yet stated;
  still under no law: that the driver hands the run the cell the state's
  files hold, and that those files hold the parent's state; tested: 140
  programs and two test chains give the C client's answers. The C client
  is tested, not proved; the Lean proofs and the Bend-to-NanoBend pipeline
  are not built.
- **Bend client:** Its state is on disk as the C's is (its own files, the
  same cell numbers). A block's Txs run once: a run that needs a cell not in
  memory stops, the cell is read, and the run goes on. Every 16th block it
  lets go of the state and writes a head, and a restart stands on the last
  head. One node runs on a directory. It builds with the public Bend 2.0.40.
  Measured on earlier trees of this client built by Bend 2.0.40, not yet on
  the last: its memory grew 220 bytes a block over 60,000 blocks, its
  line's tables, bounded at 15 MB; under 12 full worst blocks in a row at
  the cap it fell behind the C (each block 8 to 17 s after it) and was back
  at the tip 64 s after the last. At 2^25 a Bend build took over 4 s on the
  Ryzen, and a run of such blocks kept it behind: hence 2^24.
- **Linear loading:** Loading code is measured linear in input size, not
  proved.
- **Wire encoding:** Code currently travels as text; type-guided bit encoding
  is designed but not yet built.
- **Storage:** The state's cells are written once, in order, to one mapped
  file on disk, and a node's memory does not grow with it. A node needs a
  disk that reads a cold 4 KiB page in 160 us or less on average, since a
  block may read 128 pages first (256 at 2^25, when this bar was set) and
  must run in 0.2 s; with 67 GB of state
  and caches emptied, the slowest of 600 such blocks took 0.035 s on a 16 GB
  M4 and 0.024 s on the Ryzen. Cells written are never freed: past 2^40 cells
  (16 TiB) a node ends.
- **Calibration and audit:** Each work price is derived by its rule from a
  measure; mainnet's start is not set. No external audit or open-Internet
  testnet has been run.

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
