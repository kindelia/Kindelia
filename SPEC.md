# Kindelia: design

The whole protocol, as the client in `clang/` runs it. A second client
written from this file alone must agree with ours byte for byte; where this
file and the C differ, one of them has a bug. `PAPER.md` is the overview.

Who chose each rule:

- **[T]** Taelin chose it.
- **[U]** The AI that built the client picked it. He has not reviewed it.
- **[M]** The same, from Dec 4 on.

A rule with no mark follows from the marked ones.

## 1. Principles [T]

1. **V1 for ever.** Once started, the protocol never changes. No versions,
   no upgrade path. Every part must be right on day one.
2. **Simplest possible.** What is not essential for the network to work is
   left out. The client must stay small enough to read: the node and its
   NanoBend interpreter (`clang/*.c` but the explorer, `explorer.c`) are
   under 64,000 ttok, for good, and unneeded complexity is cut under that.
3. **Neutral and fair.** No premine, no reward to developers, no genesis
   state. Every Ki is mined.
4. **Quantum-proof, one primitive.** H = SHA3-256 is the only cryptography.
   One-wayness gives signatures, collision resistance chains blocks, "no
   shortcut" gives proof of work.
5. **Proof of work, heaviest chain, 4 second blocks.**
6. **The VM is NanoBend with U64**, not the EVM: contracts are proved in
   the language they run in. NanoBend freezes with the chain.
7. **No Merkle trees.** A node syncs by taking every block and running it.
   A block has no roots, logs, receipts or state commitment.
8. **No names.** A Book entry is a number, an account or contract a Hash.
9. **Linear costs.** Whatever a node does for a Tx is paid by that Tx, in
   time per byte and per unit of work. Loading code is linear in its bytes.
10. **Constants for ever.** A block's limits never change: delay is set by
    distance, not hardware; replay from the first block must stay linear
    in the chain's age; a limit too small only costs fees.
11. **Frozen:** a block's bytes, the validity rule, the fork choice, the
    launch constants. **Free per client:** transport, storage, pool, wallet.
12. **A full node is a powerful machine.** The state is a matter of disk,
    not of memory.
13. **Names.** The constructors of one type share a length, and so do the
    fields of one constructor: Done, Exec; Defn, Inst, Send, Hash.

## 2. Constants

| name | value | who |
|---|---|---|
| H | SHA3-256 (FIPS 202), 32 bytes | T |
| block time | 4 s: block `n` is due `start + 4n` | M |
| block work | 2^24 | M |
| block size | 2^14 bytes | T |
| Ki | 10^6 units; every amount is a U64 of units | T |
| reward | `(10 * 10^6) >> (height >> 26)` units | T |
| signature | Winternitz, 8 bits a chain, 32 chains, digest sum 4,080 | T |
| difficulty | doubles per 2^10 blocks ahead of the clock | T |
| D0 | 2^32 = 2^level; mainnet level 32 | T |
| start | mainnet's first second: a launch-day constant, NOT SET | T |
| cell | 16 bytes of size | T |
| file | under 2^16 bytes | U |
| ports | TCP 42000 (this client's default) | U |

A network is its two numbers, `(start : U64, level : U64)`. A test network
picks its own (`--net START:LEVEL`); level 23 is one block each 4 s on one
M4 core [U].

## 3. Bytes

- A `U64` is 8 bytes, the low byte first [T]. A `Hash` is 32 bytes.
- `a | b` below joins bytes.
- To a program a Hash is four U64: its bytes 8 by 8, each low byte first.
- As a number (proof of work) a Hash is its 32 bytes, the low byte first.
- Bit `i` of a Hash is bit `i mod 8` of byte `i / 8`, from the low bit.

## 4. Signature

One-time, over H alone [T]. No checksum chains: only a digest whose 32
bytes sum to 4,080 is ever signed, so no digest is reached from another by
hashing forward [T]. The chains hash 32 bytes with plain H, with no chain
or step number: at 256 bits a forger with 2^60 links to aim at still needs
about 2^196 hashes [U].

    secret  : 32 bytes
    part i  = H(secret | byte i)            i = 0 .. 31 (33 bytes hashed)
    top i   = H^255(part i)
    key     = H(top 0 | .. | top 31)        (1,024 bytes hashed)
    sign    = link 0 | .. | link 31         link i = H^d[i](part i)
    opens to  H(H^(255 - d[0])(link 0) | .. | H^(255 - d[31])(link 31))

`d[i]` is byte `i` of the digest. A signature is 1,024 bytes. Signing and
checking cost 4,080 hashes each.

A secret signs once. Two signatures by one key leave a forgery at about
2^49 hashes (median of random pairs; one: 2^34 to 2^65).

## 5. State

    State : Hash → Entry
    Entry = Account  (key : Hash, coin : U64)
          | Contract (coin : U64, main : U64, stat : S)

- One table for both, keyed by address [T]. Nothing is ever removed.
- An account's address is the key of its first secret, made offline. It
  exists from its first receipt, with `key = address` [T]. `key` is the key
  of its next signature.
- A contract's address is `H(maker | salt)`, 40 bytes hashed: `maker` is
  the address of the main that asked for it, `salt : U64` a field of Inst
  [T: Addr = Hash for both; U: the salt]. It is known before mining and
  stable in a reorg.
- `main` is a Book number. `stat` is one NanoBend value of the main's state
  type `S` [T: one value, no storage slots].
- The Book is the list of every definition kept, numbered from 0 [T].
  Nothing in it changes or leaves. Before the first block it holds three
  types and no code [U]:

      @0  Hash = U64 & U64 & U64 & U64;
      @1  Data = μX. ⊤ | U64 & X;
      @2  Actn = Data | (U64 & U64 & U64 & Data) | (Hash & U64 & Data) | Data;

- There is no genesis block [U]: before block 0 the State is empty.

### Cells

A value lies in cells of 16 bytes, a property of the value alone:

    cells($)              = 0
    cells(n : U64)        = 0            a number in a pair
    cells((a, b))         = 1 + cells(a) + cells(b)
    cells(k signs over $) = k > 40 ? (k - 1) / 20 - 1 : 0
    cells(k signs over x) = (k - 1) / 20 + (x : U64 ? 1 : cells(x))

(`k >= 1` signs in a row, `x` no sign and no `$`, the division rounded
down.) A Hash is 3 cells; `Data` of `n` numbers is `n` cells.

### The map [M]

    Map  = ⊤ | Leaf | Node       Leaf = Hash & Body
    Node = Bits(Map & Map)       Bits(X): 8 sums of X: the node's bit
    Body = Hash & U64 | U64 & U64 & S | ⊤

An address lies at its key, H of its 32 bytes, so a deep path costs its
maker hashes: about 2^d for d nodes. A node parts the keys under it at the
first bit (section 3) where they are not all the same, its first side those
where it is 0; its 8 signs spell that bit, the highest outermost. So a set
of addresses has one map. A leaf holds its address, not its key: a walk to
an address goes by its key's bits to a leaf, the address's only if the
leaf's address is the same; a set at another address puts its leaf beside
it, at the first bit where their keys differ. A walk pays its key as Hash
pays 4 numbers, and 512 for each node it passes (its bit's 8 signs taken),
beside its cells' reads; a set pays 512 for each node it passes too. A
set of an entry writes anew its leaf (the pair and the address, 4 cells),
its body (an account's 4; a contract's 2 and what is new of its state) and
each node above it (1).

### Storage [M]

The state's cells are numbered from 0 in the order written, along the
line. A Tx writes once, after its body: the new cells (section 6) of the
state it leaves, each a cell then its first part's then its second's,
one held twice written twice. A block's reward is written after its Txs.
A page is 256 cells (n >> 8). A state of the line, taken back, takes its
number back: the cells after it are written again.

A read of a kept cell costs 2^17 if it is its Tx's first of a cell of that
page, else 3: a run's (section 6), and the node's own (the map's walks,
an entry), each paid before its page is read: one that the work left does
not pay is not read, and the Tx ends out of work there. The Tx's account's
walk is paid from its work first: a Tx whose work does not pay it is not
valid (section 7). So the pages a valid block reads first are at most its
work over 2^17, and its reward's walk.

## 6. NanoBend

The language of contracts and of Tx bodies. Its exact meaning is consensus:
which files load, what a run returns, and what it counts.

    File  ::= (Alias | Def)*
    Alias ::= Name "=" Type ";"
    Def   ::= Name ":" Type ("→" Type)? "=" Fun ";"

    Type  ::= "⊥" | "⊤" | Type "&" Type | Type "|" Type   ⊥ has no value
            | "μ" Name "." Type | Name | "(" Type ")"

    Fun   ::= "λ" Name "." Fun        names the next value, used once
            | "λ-" Name "." Fun       names it, never used: it is erased
            | "λ+" Name "." Fun       names it, used any number of times
            | "λ$" Fun                the next value is $
            | "λ!" Fun                it is (a, b): a comes next, then b
            | "λ{" Arm Arm? "}"       it is -a or +a: a comes next
            | Exp                     the body, once no value is left
    Arm   ::= ("-:" | "+:") Fun ";"   "-:" first; the last ";" may go

    Exp   ::= Name                    a variable, or else a constant
            | "$"                     : ⊤
            | "-" Exp | "+" Exp       : A | B; -x has x : A, +x has x : B
            | "(" Exp ")"             (x) is x
            | "(" Exp "," Exp ")"     : A & B; (x, y, z) is (x, (y, z))
            | Name "(" Exp ")"        a call; f(x, y) calls f on a pair
            | Dec | "0x" Hex          : U64; 2^64 or more is refused
            | "[" Exp Op Exp "]"      : U64; by "==" or "<", : ⊤ | ⊤
    Op    ::= "+" | "-" | "*^" | "*" | "/" | "%" | "&" | "|" | "^"
            | "<<" | ">>" | "==" | "<"

    Name  ::= [a-zA-Z_][a-zA-Z0-9_]*   Dec ::= [0-9]+   Hex ::= [0-9a-fA-F]+

The text is UTF-8. Between tokens come spaces (C's `isspace`) and comments
(`//` to the line's end). `&` binds tighter than `|`; both associate to the
right. In `[x Op y]` the operator follows the first operand: `[a - b]` is a
subtraction, never `a` beside `-b`; there is no precedence. A definition
is written once, `f : T = F;` [T]. Where a name of a
type, a function or a constant can stand, `@N` (decimal) names entry `N`
of the Book [T]. Every other name is local to its file [U].

A function `f : A → B` is a tree of λs: its argument is the next value,
each λ takes the next value, and what it finds inside comes next, before
the values that were left. A constant `c : A` is a body alone.

A file **loads** when all of this holds:

- **Names.** A type's name is defined above its use: an alias, a `μ`'s
  variable inside its body, `U64` (the numbers, which no file defines), or
  `@N`. `U64` is a name as any other: an alias or a `μ`'s variable may
  take it (an alias once, as any name, its first definition), and
  below that alias (inside that `μ`) it means that, not the numbers.
  No alias, function or constant is defined twice. `μX. X` is refused. A
  call `f(e)` names a function of the file, defined anywhere in it, or of
  the Book. A name alone is a variable in scope, else a constant defined
  above it (so no constant is part of itself), or of the Book. A variable
  is not bound twice on one path.
- **Shape.** A λ stands only where a value is left to take, and a body only
  where none is. `λ$` takes a `⊤`, `λ!` a pair, `λ{}` a sum, with one arm
  or both. A value that reaches an arm left out ends the run: "no arm" [T].
- **Types.** An expression is checked against its place's type: `$`
  against `⊤`, a sign against a sum, a pair against `A & B`, a number or
  an operation against `U64`, a comparison against `⊤ | ⊤`; a
  variable's type, or a call's result's, must equal it. Two types of one
  file are equal when their unrollings are (a `μ` equals its unrolling). A
  type of another file is equal to itself only; `⊤`, `⊥`, `U64` to
  themselves [T: equal by Book number; U: by structure inside a file]. So
  `⊤ | ⊤` written twice in one file is one type, and is not another file's
  `Bool`, defined as `⊤ | ⊤`: a variable or a call's result of the one is
  refused where the other is expected, while `[a == b]`, as `$`, a sign, a
  pair and a number, is checked by the shape of its place's type, so it
  stands where any sum of two `⊤` is, another file's too.
- **The law.** On each path from a function's first λ to a body, a `λx.`
  variable occurs once in the body, a `λ-x.` never, a `λ+x.` any number of
  times.

Numbers are unsigned, modulo 2^64, and total. An operation's operands are
`U64`. `&`, `|` and `^` are bit by bit. `*^` is the high 64 bits of the
128-bit product. `/` and `%` by 0 give 0. `<<` and `>>` by 64 or more give
0. `==` and `<` give `+$` if it holds, `-$` if not. Calls are strict.

### Work

A run counts its work, one count before what it counts [T]. Each language
operation has a price [M]: the worst ns measured for one of it, on one M4
core or one Ryzen 9 7900X core, the slower, over the unit, 1.5 ns (the
densest program's ns a unit, the slower machine's), rounded up (`file/kindelia/final/costs.md`).

| what | work |
|---|---|
| a `λ!`; a pair written; a number written; an operation but `*^` `/` `%` | 1 |
| a row of up to 16 signs put on a value not born with them (not `$`, not a pair written there) | 1 |
| a `λ{}`; `*^`; a call, with its return | 2 |
| `/`; `%` | 3 |
| a use of a shared (`λ+x.`) pair or sum but its last | 1 |
| an erasure of a pair or a sum (a `λ-x.`, a `λ+x.` that a body does not use); each cell it lets go | 7; 3 |
| a read of a run's cell, by the run's peak of held cells: up to 2^13; 2^16; 2^19; 2^22; more | 1; 3; 6; 43; 56 |
| a cell built past the run's peak | 2 |
| a unit of the stack's weight past the run's deepest | 1 |

- A path's counts are paid together: before its call that is not last,
  and at its return, its last call or its missing arm. A run that would
  count past its limit ends: "out of work".
- **Held.** A run's cell (a pair; a number under a sign; a row of 20 signs
  that one more sign puts in a box) is held from the step that builds it
  until no live value reaches it: a `λ!` that takes its pair apart, a
  `λ{}` that takes its number or its row out, or an erasure lets it go, if
  nothing else holds it. A body erases, at its start, the values of its
  `λ-x.` and of the `λ+x.` that it does not use; a `λ+x.` used n times
  holds n. A read is a `λ!` of a run's pair or a `λ{}` that takes a number
  or a row out of a run's cell; its price is by the most cells the run has
  held at once so far. The kept cells are priced by section 5.
- **Head.** A function's head is how many pairs its first λs take apart
  along its argument's spine: a `λ!`, then, while a λ that takes a whole
  value takes the first part, the `λ!` of the second. A call whose
  argument writes that many pairs on its spine hands their parts: those
  pairs take no cell.
- **Stack.** A function's size is the terms of its definition (each λ and
  each expression). A call that is not last weighs its caller's size until
  it returns. A run whose waiting calls would weigh over 2^26 ends: "out
  of stack".

### Files

- A file is the bytes up to its first zero byte, under 2^16 of them.
- **Kept** (Defn): each Alias and Def takes the Book's next number, in the
  file's order. The Book keeps its text on the disk. A Tx loads a kept file
  that it reaches (by its body, a main or init it calls, or a file it
  loads) once, paying 2^18 work (two cold pages) and 13 per byte of its
  text (a cold load's worst ns a byte over the unit, M4 and PC, with Books far
  past memory) first; the load is forgotten after the Tx, and a start
  loads nothing.
- **Body** (a Tx's): takes no number and is forgotten after its Tx. It
  names the Book as a kept file does. Its last definition is its main,
  which its run enters; its load costs nothing.
- A load that fails leaves the Book as it was.

## 7. Transaction

    Tx = (from : Hash, next : Hash, fees : U64, work : U64, size : U64,
          salt : U64, body : Bytes, sign : Sign)

    from   the account that pays, whose key the signature opens to
    next   the key of that account's next signature
    fees   what the miner gets, whatever the body does
    work   the most work the body may count
    size   the most bytes it may add: its own, and 16 per cell written
    salt   any number: the signer tries salts until the digest sums 4,080
    body   a NanoBend file (text)
    sign   the signature of the digest

    bytes  = from 32 | next 32 | fees 8 | work 8 | size 8 | salt 8
           | length of body 8 | body | sign 1,024
    digest = H(start 8 | level 8 | bytes before sign)
    name   = H(bytes)

An empty-bodied Tx is 1,128 bytes. The digest covers the network's two
numbers, so a Tx signed for one network is no Tx on another [M].

A Tx is **valid** after a state when [T, A3]:

1. its work pays its account's walk (section 5, Storage), and `from` is an
   account there, with `coin >= fees`;
2. `work >= 2^22` and `size >=` the Tx's bytes + 1,024: what its
   account's walk (32 first pages) and set (8 + 56 nodes) cost where
   the map is as deep as hashes made it;
3. the digest's bytes sum to 4,080, and `sign` opens to the account's key.

Then, always: `coin -= fees`, `key := next`. There is no nonce [T]: a Tx
is valid wherever its account has the key it was signed for and coin for
the fee. So no Tx lands twice only while no key is an account's key
twice: the wallet's duty, as "a secret signs once" is; the client checks
nothing on `next`. With `next` the current key, a Tx sent once lands in
every block while the coin pays its fee; back at an old key, every Tx
that key signed can land again.

Then the body runs (section 8). If it **fails**, all it did is undone; the
fee and the new key stay [T]. A body that is no program fails too: a key
signs once, so what it signed must be able to land [T]. So a deploy whose
file the Book refuses (a name taken, a text that does not parse) loses
its fee: no node is asked before [M].

No block rule floors the fee [T]: how a miner fills a block is the miner's
matter. A stuck Tx is never re-signed. A second Tx, signed by `next` with
a higher fee, is valid only after the first, so a miner takes both [T]:
as one bid, all or none, if one block holds them; failed bids fit one
more block [M].
The price: a signed Tx cannot be cancelled, and a wallet restored from its
seed, or from an older copy of its kept file, must not sign while a Tx it
signed may still land.

## 8. Run

    IO S = Done(stat : S, retr : Data)        -(stat, retr)
         | Exec(actn : Actn, stat : S)        +(actn, stat)

    main : S & Hash & U64 & U64 & Data → IO S
           (stat, from, coin, height, argm)

    Actn = Defn(code : Data)                                    -code
         | Inst(main : U64, init : U64, salt : U64, argm : Data)   +-(..)
         | Send(addr : Hash, coin : U64, argm : Data)           ++-(..)
         | Hash(data : Data)                                    +++data

    init : Data → S

A main is a pure function [T]. There are no function values, so what a
program still has to do is a constructor of its own `S` [T]. `Exec` asks
the node for one action; the node does it and calls the same main again
with `(stat, from, 0, height, answer)`. `Done` ends it. `height` is the
block's. A main gets no address of its own [T]. So a program that uses an
answer is a state machine written by hand: each λ of the monadic program
is a constructor of `S` that holds what the λ captured, and main runs the
body of each. Function values would undo this, and with them the language
stops being first-order: left out [T].

The node knows a main and an init by their types [T; U: the shape]:

- `Hash`, `Data`, `Actn` are `@0`, `@1`, `@2`;
- `S` is the same type each time it occurs: one name (an alias or `@N`),
  or `U64`, `⊤`, `⊥`. A type written out twice is two types.
- A body's `S` is `⊤ | K` for any `K` [U].

**A body's run.** The body is loaded. Its main is called with
`(-$, tx.from, 0, height, -$)`. Its IO is followed until its Done, whose
`stat` and `retr` are dropped. Every call of a main, this first one too,
costs 2,560 work, paid before it runs.

**Defn(code).** The file's bytes are the numbers, 8 each, the low byte first.
It is loaded and kept. It costs size for what the Book keeps, 16 bytes a
cell, rounded up: its size (8), its text with its 0, and 8 per entry
(`T = ⊤ | ⊤;` is 31: 2 cells); a file that adds no entry too. A Defn
whose code is written in its body carries a file of 3,600 to 4,000 bytes
at most: the code travels as numbers in the body's text, 30 bytes of the
Tx's size per 8 of file, and each cell is 16 more (measured before the
cure, when a type mark cost a cell: a file of 22 entries and 42 type marks
fit at 3,647 bytes, 314 cells, size 16,321 of 2^14). A bigger program goes as several files. Answer:
`[first]`, the number of its first entry (of a file that adds none: the
Book's length, the number that the next entry takes). The body that asked
was loaded before: it cannot name them, but may pass their numbers to Inst.

**Inst(main, init, salt, argm).** Fails unless both numbers are
Book entries, `main` a main of some `S`, and `init : Data → S`. The address
is `H(maker | salt)`; fails if a contract is there. Runs `init(argm)` on the
work left. An Inst costs 2^13 work, beside the walks and the cells it writes. The new contract has the coin of the account that was there, if
any, and takes its place; else 0. Answer: the address, 4 numbers.

Such an account is of no wallet: a contract's address is the hash of 40
bytes and a wallet's is a key, the hash of 1,024, so one being the other is
a collision of H. It came of Sends to the address (or of blocks mined to
it), which is public once its Inst waits in a pool. Were any entry there to
fail the Inst, a Send of 0 coin would kill a contract before it is made, and
coin sent ahead would be burnt [M].

**Send(addr, coin, argm).** Fails if the sender (the account of
the Tx, or the contract whose main asked) has less than `coin`. Moves it.
A Send costs 16 work, beside the walks and the cells it writes, which pay
the state's own prices [M].

- No entry at `addr`: an account is made there, `key = addr` (any 32 bytes,
  any coin, 0 too). Answer: `[]`.
- An account (the sender itself too): answer `[]`. `argm` is dropped.
- A contract: its main is called with `(its stat, sender, coin, height,
  argm)` and followed to its Done; `stat` is stored; answer: `retr`. Its
  coin holds the call's `coin` from that call on: its main may send it on
  at once. While its main waits on an Exec the contract is **busy**.
- A busy contract: fails. So no contract runs inside itself [T].

**Hash(data).** Answer: the 4 numbers of H of the
numbers' bytes, 8 each [T]. Hash costs 23 work a number [M].

An action's work is paid before the action checks anything (Inst: before
its Book entries; Send: before the coin). That only picks which failure a
body meets first (section 6): not consensus.

A body **fails** when: its file does not load; its last definition is no
main with `S = ⊤ | K`; a run ends out of work, out of stack or with no arm;
an action fails; or it is out of size:

    cells written + cells of code added > (tx.size - bytes) / 16

The Tx then writes the state after its fee alone, whatever it costs. So a Tx
pays 16 bytes per cell it writes [T: 16 bytes a cell; M: written, not
grown]. A cell written has no work price: a block's room bounds it (2^14
bytes / 16 = 1,024 cells: 0.42 ms on the PC, 0.29 ms on the M4) [M]. No Ki
is held for space and none is refunded: every fee goes to the miner [T].

## 9. Block

    Block = (prev : Hash, time : U64, nonc : U64, mine : Hash, txns : [Tx])
    Head  = (prev : Hash, time : U64, nonc : U64, mine : Hash, pack : Hash)

    block bytes = prev 32 | time 8 | nonc 8 | mine 32 | count 8 | Txs
    head bytes  = prev 32 | time 8 | nonc 8 | mine 32 | pack 32   (112)
    pack        = H(count 8 | Txs)
    hash        = H(H(prev | time | mine | pack) | nonc)

`time` is in seconds since 1970. A miner hashes the Txs once, then 40
bytes a try [T]. The head alone proves the work [T: the hash covers
H(txs)].

    height     = 0 if prev is 32 zeros, else prev.height + 1
    x          = height - floor((prev.time - start) / 4)   (signed, 64 bits)
    q, r       = floor(x / 2^10), x - q * 2^10     (floor for x < 0 too)
    difficulty = (2^10 + r) * 2^(level + q - 10)

The first block's `prev.time` is `start`. When the exponent is negative
the difficulty is rounded down, and is at least 1. Nothing else is rounded
or capped: the test below is in exact integers [T: the rule; U: the edges].
The time read is the parent's, so a block cannot choose its own
difficulty, and every block on one parent has one [T, A4]. The rule moves
2x per 1,024 blocks or 4,096 seconds.

A block is **valid** when:

1. `prev` is 32 zeros, or a valid block;
2. `time >= prev.time` (in whole seconds; the first: `time >= start`);
3. `hash * difficulty < 2^256`;
4. no byte follows its Txs; each `tx.work <= 2^24` and `tx.size <= 2^14`;
   their sums are within the same two limits;
5. each Tx is valid after the one before, in order (section 7).

The Txs' ceilings, not their use, count against the block, so limits are
checked with nothing run [T]. A block holds at most 4 Txs (each asks
at least 2^22 work) and 15,448 bytes. A block whose time is over
8 s ahead of a node's clock is not invalid: the node waits [U]. Clocks wander; there is no median.

After all its Txs, on the state they left, `mine` gains `reward(height)`
plus every `tx.fees`: also when those Txs made or changed the entry there.
If no entry is there, an account is made, `key = mine`, at no one's cost; a
contract there gains the coin and does not run [U].

    reward(height) = (10 * 10^6) >> (height >> 26)     0 from era 24 on

10 Ki a block, halved every 2^26 blocks (8.5 years), 204 years, then 0:
no floor, only fees pay miners after [T]. Total 1,342,176,743,129,088
units, under 2^53 [T].

**Fork choice** [T]. The best block is the valid one whose line has the
most summed difficulty; of two that tie, the first a node saw [U]. In the
sum, a difficulty whose exponent `level + q - 10` is over 116 counts
2^127 [U].

**Throughput.** A payment is 1,363 to 1,370 bytes to a random payee (its
four numbers in decimal); it pays two accounts'
walks and sets, so the wallet asks 2^23 work and its bytes + 128 cells:
2 a block, 0.5 a second; 4 fit only while the state is small and the
least is asked by hand. Whatever the blocks hold, the chain and the state
grow at most 2^14 bytes a block, its reward's set and a head: 0.16 TB a
year (the most measured: 16,646 bytes a block, 0.131 TB) [T: up to 1 TB
a year is acceptable]. What bounds it: a block's work (2^24: the C's
worst block under 0.2 s on the slower machine; the Bend client's is over
the 4 s block: gap 27), and a cold page of the state costs 2^17.

### Experimental post-state profile (#338)

The default build follows section 9 above. The opt-in C and Bend builds
insert a 32-byte claim after `mine`. The count starts at byte 112, and
the maximum block length is 16,504 bytes. Header size and nonce position
are unchanged. With one-byte domain and tag fields, the header pack is
`H('P' | 1 | H(count | Txs) | claim)`.

After all valid transactions and miner credit, the validator requires
`claim = H('G' | 1 | tree_hash | book_hash)`. A failed transaction body
retains the fee and key rotation specified in section 7. A mismatched
claim makes the block invalid and discards the entire provisional tree
and Book. Fork selection and restart apply the same check when executing
a branch. Each profile needs its own block store. The hash encodings and
build selection are described in the [candidate proposal](proposals/post-state-commitment.md).

## 10. Not consensus: how our nodes talk

A node holds its network's blocks file, DIR/START.LEVEL/blocks, locked for
its life, so a second node on that directory is refused before it writes a
byte: the C's node takes the lock itself; the Bend client's takes it only
when started by bend/node.sh (the binary started bare takes none).

**Streams** [M]. Nodes talk over TCP, one stream a peer. A message is
`kind 1 | size 4 | size bytes`, under 2^20 bytes; a bigger one ends the
stream.

    'h' hello   start 8 | level 8 | name 8 | port 8
    'p' tip     hash 32 | who 8       my best block (32 zeros: none), a peer
    'g' get     heads 1 | (height 8   your line after the first of these
                | hash 32) x 64 at    that it holds there: its blocks, as
                most (more end the    many as a message holds; or its
                stream)               heads, if asked or that one is not
                                      the first
    'd' heads   up to 4,096 heads (the Bend client's: 256)
    'a' blocks  blocks, each after its size (8): an answer
    'b' block   a block's bytes       a block its maker sends unasked
    't' tx      a Tx's bytes
    'w' wallet  op 1 | bytes          a wallet's question: 'e' ADDR (the
                                      entry's kind, coin, key or main),
                                      't' TX (does it join the pool; its
                                      hash; why)

Each side says hello first. One of another network, of the node itself or
of a node that is a peer already (`name`, drawn at start) ends the stream.
A tip names in `who` one peer of the sender (IP << 16 | port), in turn
each second; a new best's names none (0).
A question ('g', 'w') has one answer ('w' answers in lines of `name
value`), empty if there is nothing, and a peer is asked one at a time. Each second a node says its
tip; a peer quiet for 30 s is closed.

**Places** [M]. A node dials 16 places and accepts 48. A dialed place is
never taken. It dials each address given by hand, always, and the rest at
random from a table of told addresses (the `who` of tips), one slot a
teller's network (the IPv4 /16 of the peer that told it, whatever it
names; the slot a hash of that network under the node's secret; the newest
wins, but none while the node has a stream with the slot's address), one
dialed peer a network. So one stream holds one slot, a slot one dialed
place: an attacker of k networks holds at most k of a node's 16 dialed
places; the price: a node learns at most one address a network of its
peers, so a peer's tells of many networks do not widen the table by
themselves. An accepted stream takes a free accepted place at once; when
the 48 are taken, it takes the place of the newest accepted peer of the
networks that hold the most accepted places, if its own network holds
fewer; else it is closed. So a squatter of one network holds out nobody of
another, and no number of networks or dials puts out an older peer of a
network that holds fewer (the price: gap 28). A wallet is an accepted
stream too: closed or put out, it says "the node hung up" and ends (exit
1). All the streams the Bend client accepts are one network (gap 29); it
dials the addresses given by hand alone and tells no `who`: it learns no
address, so none can poison it, and finds no peer by itself.

**Turns** [M]. What peers say is done in turns: of each, one message or
one block of an answer, and one Tx of one; a peer's Txs wait apart, 2^20
bytes at most (more are not heard), so no flood of Txs keeps a node from a
block. A peer's message is done only while less than a block's bytes wait
to go to it, and a Tx is told to it only then: so an answer is made on a
drained stream (gap 24). So what waits to a peer that reads nothing is
under a block's bytes, one answer (under 2^20) and its tips (45 bytes each
second and at each new best); one that lets 4 MiB wait is closed, after
about 15 hours of tips (the Bend client reads nothing of it then, and
closes it once unread 30 s).

**Sync** [U]. The law: a node spends memory or disk on a block only when
work pays for it. The tree holds whole blocks alone. A block from the
network is **taken** when its parent is in the tree, its head is valid
there, its Txs read, and

1. its summed difficulty is more than the best block's; or
2. its hash is the next hash of a walk worth more than the best block.

A peer's **walk** is the proof for 2. The heads that a peer shows are
checked in their order, each against the one before (its time, its proof
of work), from a block of the tree on. What a peer sends is of its line:
a head or a block that the tree has and the walk does not hold moves the
start to it, so a walk of a line that its peer left ends [M]. Of each
head only the hash is kept, at most 2^16, with the line's
count, last time and summed difficulty. A walk is worth what its last
head sums to. A block is matched by its hash: what is taken of a line is
exactly what its heads proved.

A line may be longer than a walk. A walk that fills, of a line not yet
proved, keeps its last hash as a **mark** (2^16 marks: 2^32 heads) and
goes on from it. Once proved,
the line is walked again from its start, a walk at a time: one that ends
at the next mark is the proved line's, and its blocks are wanted; one that
fills before its mark is another line, and the proof is void.

Of a block not taken, the head joins its sender's walk: when its child
comes, the two heads are a walk worth more than the best, and both blocks
are asked for.

Each second, and at once when it changes, a node says its best block's
hash ('p'); a block itself goes only in an answer, but that the node that
makes a block sends it at once, whole ('b'), to each peer whose last tip
is its parent, before its tip. A relay never sends a block unasked: a
block relayed through a node that did not make it still takes three legs
a hop (tip, ask, answer). A node asks a peer
that names a tip it lacks, or sends a block that joins nothing it knows or
holds: with a walk that is wanted, blocks from the last block taken of it;
with a walk not worth enough, after a full answer of heads that were all
its or the tree's, heads from its last head (from its start, if it has
none); else blocks from its best block. Each question then says where
the best line stands: its last hash, three more one apart, then twice as
far each time, then 32 zeros. An answer that brings a walk to fetch, a
full message of heads or a block taken is asked on at once; else the next
tip asks. A head over 8 s ahead of the clock ends a walk there.

**Pool.** It holds only Txs that can land: each signed by the key its
account has after the pool's earlier Txs of it, fees covered, each fee
at least max(ceil(work / 2^10), size) units [M]. Full, it
gives way only to a Tx that pays more for its share of a block than the
one that pays least of those that end their account's chain, never one
of its own account [M]. Blocks
fill best-paying first, an account's Txs bid as one; one that cannot pay
keeps its account's later Txs out of that block [M]. Txs of blocks that
left the best line go back first while it has room: one with none lands
only when its sender, or a node that holds it, tells it again [M]. A Tx
that comes builds no block: a miner builds at the second's tick or at a
new best block, and no other runs a body that no block holds [M].

**Storage.** A node runs the network that `--net START:LEVEL` names (no
default: the main network's start is not set), and keeps its files in
`DIR/START.LEVEL/` (here DIR), so no directory holds two networks' files.
One node runs on a DIR: it holds `DIR/blocks` locked (flock) while it
lives, and a node started on a DIR in use ends before it writes a byte.
Blocks go to one file (`DIR/blocks`), each after its length;
each signature is opened when its block is applied [M]. The file holds, in order,
only blocks that the node took: a start, with no clock, cuts it, saying
so, at the first that is none, and rebuilds the state and the tree (two
unnamed mapped files, 196 written bytes a block): killed at any point a
node starts right, and its page tables alone grow, 0.14 bytes a block
[M]. It is mapped (2^44 bytes: 136 years of full blocks) and a block is
read where it lies [M]. The state's cells are a
file (`DIR/state`, mapped; section 5, Storage); the Book is two more:
`DIR/book`, each text after its 8-byte size and with its 0, and
`DIR/index`, 8 bytes an entry (its text's place x 2^16 + its index in
its file); a failed body's cells are forgotten [T, A2: no undo list].
A cell is never written again, so each of the line's last 2^16 blocks
holds its state as a root and the files' ends, for nothing [M]. Every 64
blocks the blocks file and the three files are synced, then a head (the block,
the root, the three ends, and SHA3 of these) into one of the state file's
first two pages, synced: a start stands on the newer good head and applies only
the blocks after it; a torn head or a file short of its ends is refused,
saying so, and the blocks are applied from the first [M]. A run's memory
stays the node's [M]: a run's cells are taken again (section 6), and a
cell past a run's peak pays for its page's first touch.

The node has one door, its peer port; a wallet speaks it ('w'). The
explorer (clang/explorer.c, built in or not) adds an HTTP door: its own
text.

**Wallet** [U]. Secret `n` is `H(wallet | start | level | n)`, 56 bytes
hashed, each number 8 [M]: its node's hello names the network, so one
wallet file is a different account on each network, and no secret of it
signs on two. It never signs twice with one secret, and no block is final:
so it keeps every Tx it signed, for ever, in a file of that network's own.
Each command gives the node again, as it is and in order, every kept Tx
whose secret the chain does not show used; a new Tx takes the secret after
the last kept one's [M]. A kept line is a Tx in hex, on the disk before
it goes, and no number: the key that its signature opens to says which
secret signed it; the new Tx takes the secret after the last line's (at
least the lines' count less one) or the chain's. A line that is no whole
Tx, or a last one that no secret of the wallet signed, stops it [M]. A command whose body is that of a kept Tx in no
block yet signs nothing: given twice it pays once [U]. A file that lost
its last lines signs again the secrets of the Txs it gave that no block
holds [M]. A Tx asks for its bytes and 128 cells (`deploy`: and its
numbers') and pays the pools' least fee, unless told. The wallet's verbs
are `key`, `send`, `deploy` and `run` (a Tx of a body written by hand: so
a contract is made, with an Inst, and called, with a Send).

**Build.** `clang -O2 -o kindelia clang/kindelia.c`, with the compilers
of gap 4: no other was tried. The tests are not in the repository.

## 11. Why, for the rules that need it

- **4 s blocks** [M; Taelin chose 1 s]: between four one-core miners in
  Sao Paulo, New York, Tokyo and London (links delayed and lossy by
  distance), empty blocks went stale 9.5% at 1 s, 4.9% at 2 s. At 4 s,
  with each block sent by its maker at once to the peers on its parent
  (section 10): 3.56% of full blocks (all their room and work, which every
  node fetches and runs before it builds on), 2.88% of empty ones, no
  change of line deeper than 1 block (three rigs, 40 min; 8.73% of full
  blocks before the maker's push; all at 2^25 work a block). Price: inclusion waits
  4 s.
- **16 KiB** [T]: 32 KiB raised forks from 17% to 22%.
- **Two meters** [T]: work bounds time, size bounds space; no rate between a
  byte and a unit of work is frozen.
- **A block carries its Txs whole** [T]: with hashes only, a node that lacks
  one Tx cannot check the block, and a miner can withhold one on purpose.
- **Commit-reveal signatures are out** [T]: an unsigned commit pays no fee
  (free spam); a reorg deeper than the wait steals the account; a second
  path in frozen code. It can be a wallet contract.
- **Signature with no checksum chains** [T]: 2 chains fewer (1,088
  bytes with them).
- **Inst takes `argm`, and `init` is a function** [T]: a constant init adds
  a definition per configured contract; a first Send that configures can
  be sent by somebody else.
- **No Ki held for space** [T]: a fixed Ki per cell freezes a price, and
  every refund rule proposed had an attack.
- **Hash is an action** [T]: the chain's own H, priced per number; only a
  price too low is dangerous, and hardware moves the safe way.
- **One Book for all** [T]: every function published is reusable; a new
  token is one Inst, not a copy of code kept for ever.
- **Contracts are pure, actions are queued through Exec** [T]: no call
  inside a run, so no reentrancy; a Tx is all or nothing, so no refunds.
  The price: a contract cannot catch another's failure.
- **A contract's state is one value, not slots** [T]: it adds no action,
  no price and no slot format to the frozen protocol, and the state is
  typed. The price: an access walks a path, where a slot is one read: a
  level of a binary trie is a cell read and, when written, 16 bytes.
- **2^24 work** [M]: half the largest power of two whose worst block stays
  under 0.2 s on both machines (2^25: under the price table the worst
  program found runs 3.34 ns a unit on the PC, so 2^25 takes 0.112 s;
  measured whole, in a mining node: 0.115 s on the PC, 0.050 s on the M4;
  2^26 took 0.255 s on the PC), halved for the Bend client, which checks
  the same block; it is past the 4 s block even so (gap 27).
  Price: payments fell from 4 to 2 a block (1 to 0.5 a second), and the
  growth of full payment blocks halved.
- **The prices** [M]: each price is the worst ns measured for what it
  pays, on one M4 core or one Ryzen 9 7900X core, the slower, over the
  unit (Work), rounded up. A price per language operation, so a
  second client counts the same work by counting operations.
- **D0 = 2^32** [T]: with D0 = 1 whoever starts first mines about 1,024
  blocks per doubling of his power in the first seconds: a hidden premine.
- **A straight line between doublings** [T]: Bitcoin Cash fits 2^x with a
  cubic and three constants for 0.01%; not simple. Worst gap 6.1%, at
  `r = 453`; exact at every `r = 0`.
- **Size is the tree's, not the allocator's** [T]: an allocator's count
  depends on who else holds a cell; nodes would disagree.
- **Defn pays size too** [U]: the Book is state.
- **A map where an entry costs the same anywhere** [U]: with a node per
  shared bit, a key sharing b bits with another's costs b cells, paid by
  the second.
- **Work pays for what a node keeps** [T: a head proves its work; U: the
  walk]: a block on an old parent, stamped late, costs that old difficulty
  once, and its children nothing. Kept whole, such junk costs 16 KiB a
  block for ever; as heads, 300 bytes a head; as hashes, 32 bytes a head, and as much again for marks.
- **The difficulty against Bitcoin Cash's aserti3-2d** [T: audit owed,
  done]: the same absolute schedule, read from the parent. Our straight
  line shifts the schedule by at most 88 s, once. Its price, theirs too: a
  network that stops loses one bit of difficulty per 1,024 s (2^32 to 1 in
  9.1 hours), then blocks come fast until the schedule is caught.
- **Tie: first seen** [U]: every block on one parent has one difficulty,
  so no stamp wins a race.
- **Verdicts hang on the run alone** [U]: when "out of memory" read the
  node's own heap, two honest nodes could disagree on one Tx.
- **The state's own types are made by hand** [U], so no program names
  them: Map, Leaf, Node, Body.
- **The pool holds only Txs that can land** [U]: it took any signed Tx,
  and 1,024 free ones filled it.
- **Streams, not packets** [M]: a lost packet lost a whole answer and a
  second (2.5 full blocks a second from New York); TCP fetched the same
  chain at 10.5 (2,000 full blocks, a link of 78 ms and 0.97% loss).
- **The first difficulty matters little** [T: audit]: at 1,000 times 2^32
  of power, 10,205 blocks come early, 0.0076% of all Ki.
- **Ki = 10^6 units, 10 Ki a block** [T]: the largest round supply whose
  every sum is exact in a JavaScript double.

## 12. Measured (one M4 core unless said; a miner ran beside)

- A key: 8,160 hashes, 3.6 ms.
- The testnet (64 nodes, one per Mac, the final client, 4 s blocks, a
  users' program sending a Tx a second; first two hours, Dec 11): 1,751
  blocks, 3.0% off the best chain, no change of line deeper than 2 blocks,
  62 nodes killed and restarted on their files, 4,133 of 4,243 Txs
  landed, 0 mismatches in 619 cross-checks between nodes.
- A joiner from nothing, one peer, TCP (its rates' home: PAPER 4; Dec
  10-11): a year of full blocks at 4 s in 1.1 days near, 4.0 from New
  York, 9.8 from Tokyo. Every peer that has blocks it lacks is asked at once, so
  the fastest sets the pace.

## 13. Gaps and open questions

What the client does not do yet, and what is not decided.

1. **Code on the wire is NanoBend text.** Why: a deploy's bytes. The
   type-guided bits (agreed in principle
   [T], linear to read) are not designed to the bit, nor built. A deploy
   takes about 2.7 bytes of Tx per byte of file.
2. **Stack.** Counted in section 6.
3. **Loader.** Why: a load slower than its bytes pay is an attack.
   Linear by measure, not proved. A file is refused for what it says,
   never for a machine's limit (gap 25).
4. **Engine.** Why: two nodes whose engines differ on one run split the
   chain. The node runs NanoBend on one interpreter (each definition
   compiled once, as its file loads, to instructions that one loop runs).
   Checked, not proved, under Apple clang and Linux clang 19 (clang
   14 builds it too): a C
   compiler's bug can split nodes. 600,000 random programs (31,740
   blocks), the C on a Mac and a PC and the Bend: 0 differ.
5. **State on disk** [M]. A node needs a disk that reads a cold 4 KB
   page, one read after another, in 160 us on average or less: a block
   reads at most 2^24 / 2^17 = 128 pages first (256 at 2^25, when this
   bar was set), and with its
   signatures must end in 0.2 s (measured: PC 58 us; M4s 83 to 144 us;
   600 blocks each of 256 cold first pages and a block of written cells,
   at 67 GB of state, caches emptied: the slowest 0.035 s on a 16 GB M4,
   0.024 s on the PC in 16 GB). Its memory does not grow with the state. Both
   files grow at most a block's 2^14 bytes, its reward's set and a head
   each 4 s: 0.16 TB a year. Cells written are never freed: past 2^40
   cells (16 TiB) the node ends, "out of memory".
6. **Prices**: section 6.
7. **Mainnet's `start` is not set.** Why: a first difficulty too low
   gives the first blocks away. D0 = 2^32 is audited by reading and
   simulation, not proved. Not audited: rival miners with delay. On 64
   Macs (626 blocks) clocks up to 2.1 s behind kept within 1 block of the
   tip and mined their share; over 8 s ahead a node's blocks wait (by
   reading, not run).
8. **Deep reorgs** [M]. A node holds the states of its line's last 2^16
   blocks, none of another line: a reorg of k blocks applies k blocks,
   and a heavier line found bad at its tip applies both lines again. A
   reorg past the reach, or past the head after a start, applies the
   line from its first block, as a start without a good head does. The
   Bend client holds its line's last 256 states, older ones thinned, and
   every 2^15th: a deeper reorg replays from the nearest.
9. **Lines longer than a walk.** Why: who out-works a network's first 18
   hours once could else hold every new node on his line. They are
   followed by marks (section 10).
   **A node whose best block is old** takes from a peer, under rule 1, a
   line that cost one block at that old difficulty and then nothing: at
   most as many blocks as seconds since its best block's time, once, up
   to 16 KiB each.
10. **Caps picked by hand** (the node's own, no consensus): 1,024
    pool Txs, and section 10's. Why: who
    fills one keeps honest Txs or peers out.
11. **The wallet's file** only grows. Why: disk, twice a Tx's bytes a
    line, 2.7 KB a payment.
12. **The C client is not proved.** Why: a rule wrong at the start is
    wrong for ever. `bend/LAWS.bend` states ten laws of the Bend client
    and `bend/PROOF.bend` proves them as stated (`bend PROOF.bend --verdict`:
    ALL PROOFS CHECK, macOS and Linux); three say less than a node runs
    (tx_coin, made_signed, made_refuses); the C client is tested against
    it. The Bend client keeps the state in its own files
    in DIR/START.LEVEL/ (state.F: the C's cell numbers, 2^27 cells a file, a
    map's cell saying what it is) and runs a block's Txs once: a run that
    meets a cell not in memory stops, the cell is read, and the run goes on
    from where it stopped. It lets go of memory every 16 blocks and then
    writes a head (head.0 and head.1 by turns, SHA3-summed): a start trusts a
    head only if its files hold every cell under it, and else runs the
    blocks from the first. The law on such a run is proved for
    the engine (engine_resume) and for a contract read from the files and
    not yet sent to (far_done); for a Tx (tx_resume) it is stated, not
    proved, and for a block not stated;
    under no law: that the driver hands the run the cell the state's files
    hold, and that those files hold the parent's state; tested (140
    programs, two chains: 0 differing). The Bend client builds
    with the public Bend 2.0.40, and its laws check with it.
13. **Parallel sync** is not built. Why: a new node replays the chain on
    one core. A body may send to computed addresses, so a run's targets
    are not known before it.
14. **Zero bytes.** Why: a fee for nothing. The bytes after a file's
    first zero byte are paid and never read.
15. **The fork choice's sum** is 128 bits. Why: a sum that wrapped would
    turn the choice over. It needs 2^127 hashes.
16. (Closed: a Tx loads, checked, each kept file it reaches; section 6, Files.)
17. **Runs.** Why: a memory fault in the C is an attack. The fuzz ran
    under the address and undefined sanitizers, Linux and macOS, on one
    seed; no landing reruns it yet.
18. **A Tx waits on its account alone.** Why: a reorg loses Txs until
    their wallets send them again. A Tx whose account is paid by a Tx
    that is not yet in a block cannot wait in a pool; after a reorg such
    Txs return only so.
19. **Stored cells lie in no order** (a contract can scramble its
    state's). Why: each read of the state may miss the cache and the
    disk, and is priced so: a page's first read costs 2^17 (section 5).
20. **Anyone can deepen the map over an address.** Why: an attack on one
    account's fees. Sends of 0 coin to addresses that share its first
    bits add up to 256 nodes. A Tx that changes its entry then pays 512
    work more a node on its walk and on its set, and those nodes' first
    page reads.
21. **A process's first heavy run.** Why: a slow node, once a start: it
    takes its memory, 0.4 GB at the first full-work Tx that builds 24 M
    cells, none at the second (lab).
22. **Work bounds time by measure alone.** OPEN. Why: a block must be
    checked in well under its 0.2 s. At the price table the worst block
    found (84 programs made to be slow, each a whole block, in a mining
    node) takes 0.061 s on the Ryzen and 0.032 s on the M4 at 2^24 (0.115 s
    and 0.050 s at 2^25); that
    none can be over is not proved.
    No cap on a Tx may cure it [T]: work must follow time, so what is
    100 times slower costs 100 times the work, a fast program pays as
    today, and a block keeps 2^24. So a read of a run's cell is priced by
    the run's peak of held cells (section 6): a shuffled walk of many
    cells misses the cache at each step, and pays for it.
23. **A teller names whom it likes.** Why: an attack on joiners: who
    hears only an attacker's nodes sees only his line. A node's 16 dialed
    places are its own pick, one a network, but a joiner's first peers
    are those given by hand. A node whose peers all died finds none.
24. **Telling and fetching.** Why: a node's bandwidth, and a slow sync.
    A Tx goes to every speaking peer but its sender, and a new best's
    tip; its block goes to each peer that asks, once, and from its maker
    at once to each peer whose last tip is its parent (that peer asked
    the maker nothing since it told that tip: it lacked nothing of its
    line). Of all a node offers a peer (a Tx, an answer) nothing is added
    while a block's bytes (16,384) wait to go to it, its kernel holds at
    most 64 KiB to send, and a peer asks again only once its answer
    came: so no block goes to a peer twice; ahead of a block its maker
    sends wait at most one fill, ahead of a new block's answer at most
    two (one ahead of its tip, one told while the peer's ask comes
    back), of: a block's bytes and one message, the kernel's 64 KiB, and
    what the path holds (its own queue and its flight). So a flood delays
    a block to a peer by at most those bytes over its link: 349,386 on a
    link that queues 64 KiB, 7.3 s at 48 KB/s, 0.35 s at 1 MB/s; a miner
    on a link under about 350 KB/s can be held a block behind by a flood
    [M: at 48 KB/s, the most ahead of a block 94,038 bytes under a burst
    of 1,024 Txs, 168,745 of 2,048, 171,039 of 8,192; with the node's
    bound on what waits removed, 3,080,371]. A peer
    behind catches up at its link's rate, a link under the chain's 4,096
    B/s cannot follow, and what waits to a peer that reads nothing is a
    block's bytes, one answer and its tips (45 bytes a second, and one
    each new best), and each block the node makes on the tip it told:
    4 MiB waiting closes it, after about 15 hours. A Tx the pool holds, given again, is
    told to nobody; each second a node tells again the one it told
    longest ago, once 30 s passed. Named costs: at worst 16,384 Tx bytes a peer a second,
    and a Tx's turn within 30 s + a second a Tx of the pool or that a
    fork gave back since (17.6 min with none) [M].
    A chain comes as fast as the joiner runs it on a near link (83 blocks
    of 6 payments a second, one M4); from one far peer, one stream's pace:
    20 to 26 over 78 ms with 0.97% loss, 8 to 11 over 186 ms with 2.05%.
25. **One Tx could end a node.** Why: an attack on every node. A load
    compiles its file to at most 16 bytes of code a term (4 words an
    instruction, one instruction a term or two), and a Tx's body has
    under 2^16 bytes: the body's room of code (2^24 bytes) holds it; what
    a Tx loads is forgotten after it [M].
26. An address is given in numbers (a.b.c.d:port): a name is not looked
    up, as a lookup waits on the network and the node has one thread [M].
27. **The Bend client is slower than the block.** OPEN [M]. A paying
    attacker who fills blocks with the slowest program found (two Txs of
    2^23) keeps a Bend node behind while he pays: a Bend 2.0.40 build
    checks each block in 4.8-5.0 s (M4) and 6.0-6.3 s (PC); the C, in
    0.03 s and 0.06 s. Cause: Bend 2.0.40 copies the program's widest
    record (184 words here) at every return. No cure in the client.
28. **A network is one party.** A newcomer whose network holds the
    most accepted places is closed: an attacker inside a /16 keeps its
    newcomers (never its older peers) out of the nodes he fills, and a
    full node of 48 networks turns over only its newest place.
29. **A Bend node's accepted streams are one network.** OPEN. Bend
    2.0.40's accept gives no address: one address that holds 48 speaking
    streams keeps every joiner out of a Bend node's accepted places
    (never its dialed ones). Cure: the address from accept, a change of
    the Bend runtime.
