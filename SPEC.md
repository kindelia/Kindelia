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
   left out. The client must stay small enough to read: the node and the
   NanoBend compiler (`clang/*.c` but the explorer's page) are at most
   96,000 ttok, for good, and unneeded complexity is cut under that.
3. **Neutral and fair.** No premine, no reward to developers, no genesis
   state. Every Ki is mined.
4. **Quantum-proof, one primitive.** H = SHA3-256 is the only cryptography.
   One-wayness gives signatures, collision resistance chains blocks, "no
   shortcut" gives proof of work.
5. **Proof of work, heaviest chain, 1 second blocks.**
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
| block time | 1 s: block `n` is due `start + n` | T |
| block work | 2^28 | T |
| block size | 2^14 bytes | T |
| Ki | 10^6 units; every amount is a U64 of units | T |
| reward | `(10 * 10^6) >> (height >> 26)` units | T |
| signature | Winternitz, 8 bits a chain, 32 chains, digest sum 4,080 | T |
| difficulty | doubles per 2^10 blocks ahead of the clock | T |
| D0 | 2^32 = 2^level; mainnet level 32 | T |
| start | mainnet's first second: a launch-day constant, NOT SET | T |
| call of a main | 2^10 work | U |
| Send | 2^12 work | U |
| Inst | 2^13 work | U |
| map node met | 2^7 work | M |
| Defn | its file's reach: 2^12 work, and 2^9 per number of code | M |
| Hash | 2^8 work per number hashed | M |
| kept read | 2^7 work per read of an old cell by a run | M |
| cold read | 2^8, against the work: a run's far cell | M |
| keep | 2^8 work per new cell that a Tx leaves in the state | M |
| reach | 2^12 work per file, 2^6 per byte of its text, once a Tx | M |
| cell | 16 bytes of size | T |
| run's stack | 2^33 bytes: a run that touches the next ends | U |
| file | under 2^16 bytes | U |
| ports | UDP 42000, HTTP 8420 (this client's defaults) | U |

A network is its two numbers, `(start : U64, level : U64)`. A test network
picks its own (`--net START:LEVEL`); level 21 is one block a second on one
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
2^49 hashes (median of 200 computed pairs; range 2^37 to 2^66).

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
  stable in a reorg. An account made there before it (by a Send) becomes
  the contract (section 8).
- `main` is a Book number. `stat` is one NanoBend value of the main's state
  type `S` [T: one value, no storage slots].
- The Book is the list of every definition kept, numbered from 0 [T].
  Nothing in it changes or leaves. Before the first block it holds three
  types and no code [U]:

      @0  Hash = U64 & U64 & U64 & U64;
      @1  Data = μX. ⊤ | U64 & X;
      @2  Actn = Data | (U64 & U64 & U64 & Data) | (Hash & U64 & Data) | Data;

- There is no genesis block [U]: before block 0 the State is empty.

### Size of the state

The state's size is a number of cells [T: size as a tree, A1]. It is a
property of the values alone, never of a node's memory or history:

    cells($)              = 0
    cells(n : U64)        = 0            a number in a pair
    cells((a, b))         = 1 + cells(a) + cells(b)
    cells(k signs over $) = k > 40 ? (k - 1) / 20 - 1 : 0
    cells(k signs over x) = (k - 1) / 20 + (x : U64 ? 1 : cells(x))

(`k >= 1` signs in a row, `x` no sign and no `$`, the division rounded
down.)

    size(State) = sum over entries of (4 + body) + 2 * (entries - 1)
    body        = 4 for an account, 2 + cells(stat) for a contract

So a new account adds 10 cells and a new contract 8 plus its state's,
wherever the address falls (the first entry ever: 2 fewer) [U]. A Hash is
3 cells; `Data` of `n` numbers is `n` cells.

### The map

The size does not see the map's shape; the count of the cells kept anew
(section 6) does, so the shape is consensus [M]:

- A node of the map parts the addresses under it at the first bit
  (section 3) where they are not all the same. So a set of addresses has
  one map, `n` entries have `n - 1` nodes, and an entry has 0 to 256
  nodes above it.
- A set of an entry writes anew: its leaf, 4 cells (the pair and the
  address's 3), whether the address was there or not; its body, 4 for
  an account (its key is written again), 2 for a contract, and what is
  new of its state; and 2 for each node above it in the map that the Tx
  leaves. So the count of a set never hangs on what the map held there.
- A node above several entries changed is written once: what counts is
  the state after the Tx against the state before its body.

## 6. NanoBend

The language of contracts and of Tx bodies. Its exact meaning is consensus:
which files load, what a run returns, and what it counts.

    File  ::= (Alias | Def)*
    Alias ::= Name "=" Type ";"
    Def   ::= Name ":" Type ("→" Type)? "=" Fun ";"

    Type  ::= "⊥" | "⊤" | Type "&" Type | Type "|" Type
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
            | "-" Exp | "+" Exp       : A | B
            | "(" Exp "," Exp ")"     : A & B; (x, y, z) is (x, (y, z))
            | Name "(" Exp ")"        a call; f(x, y) calls f on a pair
            | Dec | "0x" Hex          : U64; 2^64 or more is refused
            | "[" Exp Op Exp "]"      : U64; by "==" or "<", : ⊤ | ⊤
    Op    ::= "+" | "-" | "*^" | "*" | "/" | "%" | "&" | "|" | "^"
            | "<<" | ">>" | "==" | "<"

    Name  ::= [a-zA-Z_][a-zA-Z0-9_]*      Dec ::= [0-9]+      Hex ::= hex+

The text is UTF-8. Between tokens come spaces (C's `isspace`) and comments
(`//` to the line's end). `&` binds tighter than `|`; both associate to the
right. A definition is written once, `f : T = F;` [T]. Where a name of a
type, a function or a constant can stand, `@N` (decimal) names entry `N`
of the Book [T]. Every other name is local to its file [U].

A function `f : A → B` is a tree of λs: its argument is the next value,
each λ takes the next value, and what it finds inside comes next, before
the values that were left. A constant `c : A` is a body alone.

A file **loads** when all of this holds:

- **Names.** A type's name is defined above its use: an alias, a `μ`'s
  variable inside its body, `U64` (the numbers, which no file defines), or
  `@N`. `U64` is a name as any other: an alias or a `μ`'s variable may
  take it (an alias once, as any name: that is its first definition), and
  below that alias (inside that `μ`) it means that, not the numbers.
  No alias, function or constant is defined twice. `μX. X` is refused. A
  call `f(e)` names a function of the file, defined anywhere in it, or of
  the Book. A name alone is a variable in scope, or else a constant defined
  above it (so no constant is part of itself), or of the Book. A variable
  is not bound twice on one path.
- **Shape.** A λ stands only where a value is left to take, and a body only
  where none is. `λ$` takes a `⊤`, `λ!` a pair, `λ{}` a sum, with one arm
  or both. A value that reaches an arm left out ends the run: "no arm" [T].
- **Types.** An expression is checked against the type that its place
  expects: `$` against `⊤`, a sign against a sum, a pair against `A & B`, a
  number or an operation against `U64`, a comparison against `⊤ | ⊤`; a
  variable's type, or a call's result's, must equal it. Two types of one
  file are equal when their unrollings are (a `μ` equals its unrolling). A
  type of another file is equal to itself only; `⊤`, `⊥`, `U64` to
  themselves [T: equal by Book number; U: by structure inside a file]. So
  `⊤ | ⊤` written twice in one file is one type, and is not another file's
  `Bool`, defined as `⊤ | ⊤`: a variable or a call's result of the one is
  refused where the other is expected, while `[a == b]`, as `$`, a sign, a
  pair and a number, is checked by the shape of the type that its place
  expects, so it stands where any sum of two `⊤` is, another file's too.
- **The law.** On each path from a function's first λ to a body, a `λx.`
  variable occurs once in the body, a `λ-x.` never, a `λ+x.` any number of
  times.

Numbers are unsigned, modulo 2^64, and total. `*^` is the high 64 bits of
the 128-bit product. `/` and `%` by 0 give 0. `<<` and `>>` by 64 or more
give 0. `==` and `<` give `+$` if it holds, `-$` if not. Calls are strict.

### Work

A run counts its work one by one, each count before what it counts [T]:

| what | work |
|---|---|
| a λ that takes a value: `λx.` `λ-x.` `λ+x.` `λ$` `λ!` `λ{}` | 1 [T] |
| an operation on numbers | 1 [T] |
| each pair, each sign, each number written | 1 [T] |
| a `λ+x.` variable's uses but one, operand or not, on the path run | 1 [U] |
| a call that is not its body's last | 1 [U] |
| a call that is its body's last, a `$`, an erasure | 0 |
| each read of an old cell (below) | 2^7 [M] |

- A `λ{}` counts 1, and the λ of the arm it goes to counts its own.
- A pair or a sign in a call's argument counts, and so does a number that
  is an operation's operand.
- A call is its body's last when its value is the body's. A constant's
  mention is a call: 0 when last, 1 when not; its body's own counts are
  paid at each mention.

A run that would count past its limit ends: "out of work". Every cell is
made by something that counts, and a run takes no freed cell again [U]: a
run's cells are at most its work, of 2^4 bytes each. So a node needs
10.6 GB free for the worst run of a block's work: 2^32 bytes of cells
(the bound; 3.6 GB measured), 2^32 of stack (its bound by measure, gap
2; 2.1 GB touched at most; whether one run fills both is not measured)
and 2^31 - 2^27 of machine code (gap 26), beside its state and the older
states that it holds (gap 8).
A run that touches byte 2^33 of its stack ends: "out of stack" [U]; by
measure no run of a block's work does (gap 2). The three verdicts (no
arm, out of work, out of stack) hang on the run alone, never on the node
or its processor.

The order in which a term's parts run is not stated. A run can only give
a value or fail, so that order never changes whether it fails, only which
failure is met first: of a body that fails, the failing alone is
consensus; its text, and the work it had counted, are the node's own [M].

Kept memory counts too [M]. Every value is old or new. The state that a
body is given, every part of it, and the map before the body are old. A
pair, a number under a sign or a row of 20 signs that a run puts in a
cell is new, even when it equals an old one; taking an old pair apart
gives its two parts, old. A number alone has no cell: the cell of a
number under a sign is made when the sign is put, and is new whatever
the number was. A row of signs has its first 20 in the value itself, its
first 40 over `$`; when one more is put, 20 go in a cell, which is new
and belongs to that sign: so taking the one sign off an old row of 21
over a pair gives 20 old signs, and putting it back makes a new cell.
What the node makes for a call (the caller's address, the argument, an
answer) is new, and counts if the body leaves it in a state.

A run pays 2^7 work before each read of an old cell: a pair taken apart
(`λ!`), a number taken from under its sign, the signs of a cell that a
`λ{}` goes on to. A cell read twice pays twice; a copy or an erasure of an
old value reads nothing, and pays nothing, nor does a `λ{}` whose arm starts
with `λ-`; but a call that hands nothing reads the pairs of its function's
shape first (gap 23), erased after or not.

A run's own cells are priced by the far rule [T: the model; M: its
numbers]. A cell's read is free while the cell is fresh, one of the last
2^18 - 1 born in its Tx, or its page hot: 2^10 cells in the order of
birth, one of the last 2^8 pages that a cold read entered. Any other
read is cold: its page enters, and the read counts 2^8, not on top of
the work but against it: a Tx spends the larger of its work and 2^8 a
cold read, and the cold read that would pass what it declared ends it,
out of work.

After the body the Tx pays 2^8 work, of what the body left, for each new
cell of what it leaves, counted as the size counts cells (section 5), an
old part counting 0: for each address that the body set, what its set
writes anew (section 5, The map), a node counted once. A new cell that
two places hold counts in each: it is new for the whole of this count,
and old only after it.

A body **sets** an address at: each Send that the body's own main asks,
the Tx's account (of 0 coin too, and to itself); each Send to an account
or to no entry, the receiver (of 0 coin too); each Done of a call to a
contract, the contract (also when its state is the value it had); each
Inst, its address. A contract that sends is not set by the sending [M].

### Files

- A file is the bytes up to its first zero byte, under 2^16 of them.
- **Kept** (Defn): each Alias and Def takes the Book's next number, in the
  file's order.
- **Body** (a Tx's): takes no number and is forgotten after its Tx. It
  names the Book as a kept file does. Its last function is its main.
- A load that fails leaves the Book as it was.
- **Code is a Tx's** [M]. The Book keeps of a file its text, its entries
  and its types. A Tx **reaches** a file when its body's code names a
  function or a constant of the file (an `@N` written in a term: a type's
  `@N` reaches nothing), when a Send enters a main of the file, and when an
  Inst runs an init of it; and a file reached reaches, the same way, each
  file that its own code names, whether the run comes to them or not.
  Each file costs 2^12 work and 2^6 per byte of its text the first time a
  Tx reaches it, paid before anything of it runs, and nothing after in
  that Tx; the body's own load costs no work. With less work left, the Tx
  is out of work. The next Tx pays again.

## 7. Transaction

    Tx = (from : Hash, next : Hash, fees : U64, work : U64, size : U64,
          salt : U64, body : Bytes, sign : Sign)

    from   the account that pays, whose key the signature opens to
    next   the key of that account's next signature
    fees   what the miner gets, whatever the body does
    work   the most work the body may count
    size   the most bytes it may add: its own, and 16 per cell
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

1. `from` is an account there, with `coin >= fees`;
2. `size >= ` the Tx's bytes;
3. the digest's bytes sum to 4,080, and `sign` opens to the account's key.

Then, always: `coin -= fees`, `key := next`. There is no nonce [T]: a Tx
is valid wherever its account has the key it was signed for and coin for
the fee. So no Tx lands twice only while no key is an account's key
twice: the wallet's duty, as "a secret signs once" is; the client checks
nothing on `next`. With `next` the current key, a Tx sent once lands in
every block while the coin pays its fee; back at an old key, every Tx
that key signed can land again.

Then the body runs (section 8): what loads is `body` up to its first zero
byte (section 6), though every byte of it is the Tx's. If it **fails**, all
it did is undone; the fee and the new key stay [T]. A body that is no
program fails too: a key signs once, so what it signed must be able to
land [T].

There is no fee floor [T]: how a miner fills a block is the miner's
matter. A stuck Tx is never re-signed. A second Tx, signed by `next` with
a higher fee, is valid only after the first, so a miner takes both [T]:
as one bid, all or none, if one block holds them; failed bids fit one
more block [M].
The price: a signed Tx cannot be cancelled, and a wallet restored from its
seed must not sign while an old Tx may still land.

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
costs 2^10 work, paid before it runs.

**Defn(code).** Costs what a reach of its file costs: 2^12, then 2^9 per
number. The file's bytes are the numbers, 8 each, the low byte first. It
is loaded and kept. It costs size for what the Book keeps: 1 cell per 2
numbers, rounded up; 2 per entry; and 1 per `⊤`, `⊥`, `μ`, `&` and `|`
written in its types (`T = ⊤ | ⊤;` is 2 numbers: 1 + 2 + 3 cells). A file
that adds no entry is not kept, and pays for its numbers alone. A Defn
whose code is written in its body carries a file of 3,600 to 4,000 bytes
at most: the code travels as numbers in the body's text, 30 bytes of the
Tx's size per 8 of file, and each cell is 16 more (measured: a file of 22
entries and 42 type marks fits at 3,647 bytes, 314 cells, size 16,321 of
2^14). A bigger program goes as several files. Answer:
`[first]`, the number of its first entry (of a file that adds none: the
Book's length, the number that the next entry takes). The body that asked
was loaded before: it cannot name them, but may pass their numbers to Inst.

**Inst(main, init, salt, argm).** Costs 2^13. Fails unless both numbers are
Book entries, `main` a main of some `S`, and `init : Data → S`. The address
is `H(maker | salt)`; fails if a contract is there. Runs `init(argm)` on the
work left. The new contract has the coin of the account that was there, if
any, and takes its place; else 0. Answer: the address, 4 numbers.

Such an account is of no wallet: a contract's address is the hash of 40
bytes and a wallet's is a key, the hash of 1,024, so one being the other is
a collision of H. It came of Sends to the address (or of blocks mined to
it), which is public once its Inst waits in a pool. Were any entry there to
fail the Inst, a Send of 0 coin would kill a contract before it is made, and
coin sent ahead would be burnt [M].

**Send(addr, coin, argm).** Costs 2^12. Fails if the sender (the account of
the Tx, or the contract whose main asked) has less than `coin`. Moves it.

- No entry at `addr`: an account is made there, `key = addr` (any 32 bytes,
  any coin, 0 too). Answer: `[]`.
- An account (the sender itself too): answer `[]`. `argm` is dropped.
- A contract: its main is called with `(its stat, sender, coin, height,
  argm)` and followed to its Done; `stat` is stored; answer: `retr`. Its
  coin holds the call's `coin` from that call on: its main may send it on
  at once. While its main waits on an Exec the contract is **busy**.
- A busy contract: fails. So no contract runs inside itself [T].

**Hash(data).** Costs 2^8 per number. Answer: the 4 numbers of H of the
numbers' bytes, 8 each [T].

**The map.** A read of an entry walks the map once, a write twice. A Send
by the body's own main reads the Tx's account and writes it, then reads
the receiver and writes it (an account's coin; a contract's busy mark); a
Send by a contract reads and writes the receiver only; an Inst reads its
address and writes it; a contract's Done writes the contract. A walk meets
the nodes whose side it takes (a leaf is no node). A read, and a write's
first walk, go down to the address's leaf, or to the nearest leaf if it
has none. A write's second walk meets the same nodes if the address has a
leaf; if not, only those whose bit comes before the first bit at which
the address and that nearest leaf's differ: the node made there is not
met. Each node met costs 2^7 work, paid with the next call of a main; the
Tx's own walks (its fee) are free [M].

An action's work is paid before the action checks anything (Inst: before
its Book entries; Send: before the coin). That only picks which failure a
body meets first (section 6): not consensus.

A body **fails** when: its file does not load; its last definition is no
main with `S = ⊤ | K`; a run ends out of work, out of stack or with no arm;
an action fails; or it is out of size:

    cells(State after) + cells of code added
      > cells(State before) + (tx.size - bytes) / 16     (rounded down)

The keep's count (section 6) is paid at the body's Done, before the node
keeps that state. A Tx whose work does not last fails "out of work"; only a
state paid for is kept and sized. So out of work comes before out of size
[M]. The state after the fee, and the one after a block's reward, are the
node's own to keep: one path of the map each, counted by nothing.

"Before" is after the fee. So a Tx pays 16 bytes per cell the state grows
by, net over the whole Tx; a Tx that shrinks the state uses no less than
its own bytes [T]. No Ki is held for space and none is refunded: every fee
goes to the miner [T].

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
    x          = height - (prev.time - start)      (signed, 64 bits)
    q, r       = floor(x / 2^10), x - q * 2^10     (floor for x < 0 too)
    difficulty = (2^10 + r) * 2^(level + q - 10)

The first block's `prev.time` is `start`. When the exponent is negative
the difficulty is rounded down, and is at least 1. Nothing else is rounded
or capped: the test below is in exact integers [T: the rule; U: the edges].
The time read is the parent's, so a block cannot choose its own
difficulty, and every block on one parent has one [T, A4]. The rule moves
2x per 1,024 blocks or seconds.

A block is **valid** when:

1. `prev` is 32 zeros, or a valid block;
2. `time >= prev.time` (in whole seconds; the first: `time >= start`);
3. `hash * difficulty < 2^256`;
4. no byte follows its Txs; each `tx.work <= 2^28` and `tx.size <= 2^14`;
   their sums are within the same two limits;
5. each Tx is valid after the one before, in order (section 7).

The Txs' ceilings, not their use, count against the block, so limits are
checked with nothing run [T]. A block holds at most 14 Txs and 16,472
bytes. A block whose time is over 8 s ahead of a node's clock is not
invalid: the node waits [U]. Clocks wander; there is no median.

After all its Txs, on the state they left, `mine` gains `reward(height)`
plus every `tx.fees`: also when those Txs made or changed the entry there.
If no entry is there, an account is made, `key = mine`, at no one's cost; a
contract there gains the coin and does not run [U].

    reward(height) = (10 * 10^6) >> (height >> 26)     0 from era 24 on

10 Ki a block, halved every 2^26 blocks (2.13 years), 51 years, then 0:
no floor, only fees pay miners after [T]. Total 1,342,176,743,129,088
units, under 2^53 [T].

**Fork choice** [T]. The best block is the valid one whose line has the
most summed difficulty; of two that tie, the first a node saw [U]. In the
sum, a difficulty whose exponent `level + q - 10` is over 116 counts
2^127 [U].

The chain and the state each grow at most 2^14 bytes a second, 517 GB a
year, and so does their sum [T: up to 1 TB a year is acceptable].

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

A client may differ in all of this section and stay on the chain.

**Packets.** UDP, at most 1,024 bytes:

    packet = kind 1 | name 4 | index 1 | count 1 | up to 1,017 bytes

A message is `count <= 32` packets, each but the last full; `name` tells
one sender's messages apart. A lost packet is a lost message: what matters
is asked again.

    'h' hello   start 8 | level 8 | mine 8 | yours 8 | ask 8 | who 8
    'p' tip     hash 32               my best block
    'n' next    yours 8 | hashes      send the 256 heads after the first of
                                      these that your best line holds
    'd' heads   up to 256 heads
    'g' get     yours 8 | hashes      send the blocks after that one, as
                                      many as a message holds; or the
                                      heads, if that one is not the first
    'a' blocks  blocks, each after its size (8)
    'b' block   a block's bytes
    't' tx      a Tx's bytes

A question ('n', 'g') has one answer, one message ('d', 'a'), and a peer
is asked one at a time. A message of more packets takes one of its
peer's own 8 parts [M], its least lately seen put out: no peer's
packets put out another's, and they land in any order. A told block
that is put out is fetched by the next question.

**Peers.** A peer is an address that proved it reads what is sent to it:
`mine` is the node's token for that address (8 bytes of H(secret | ip |
port)), and a hello that says it back in `yours` makes its sender a peer.
Any other hello is answered with a hello, never with more than it sent. A
question says the token and needs no place: a peer is whom a node tells
and hears unasked. At most 64 peers; one that speaks is never put out; one
quiet for 30 s is not spoken to. One given by hand is followed with no
place. Each hello names in `who` a peer of its sender that speaks (IP,
port; 0: none). While fewer than 8 of its peers spoke within 30 s, a node
says hello each second to one of them, in turn, and then to the one that
the answer names: one name an asking, at its own pace; a lost
peer is replaced [U]. It drops its own hello (`mine` is its token for the
sender).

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

A block not taken is held (64 at most), and its head joins its sender's
walk. So a block that lost a race waits: when its child comes from the
same peer the two heads are a walk worth more than the best, and both are
taken with no question; from another peer, with one.

Each second a node says its best block's hash ('p'). A node asks a peer
that names a tip it lacks, or sends a block that joins nothing it knows or
holds: with a walk that is wanted, 'g' from the last block taken of it;
with a walk not worth enough, after a full answer of heads that were all
its or the tree's, 'n' from its last head (from its start, if it has
none); else 'g' from its best block. Each question then says where
the best line stands: its last hash, three more one apart, then twice as
far each time, then 32 zeros. An answer that brings a walk to fetch, a
full message of heads or a block taken is asked on at once; any other
question only when a second passed: a lost answer costs its peer a
second, a tip over 8 s ahead of its clock one question a second. A head
that far ahead ends a walk there; such a block is held. A
peer's place is sent at most the bytes of 16 full blocks a second, 64 at
once; so is a keyed 64th of the IPs with no place, where who asks most
starves the rest.

**Pool.** It holds only Txs that can land: each signed by the key its
account has after the pool's earlier Txs of it, fees covered. At most 1,024;
a full pool gives way to a Tx that pays more for the share of a block it
asks. A block is filled with the best-paying first. Txs of blocks that
left the best line go back first while it has room: one with none
lands only when its sender tells it again [M]. A Tx that comes builds no
block: a
miner builds its block at the second's tick or at a new best block, and
no other runs a body that no block holds [M]. A Tx that a peer says waits
at that peer, 16 blocks' bytes at most; a node takes each peer's first
between two readings of its socket, so no peer's Txs keep it from the
blocks that come [M].

**Storage.** Blocks go to one file (`DIR/blocks`), each after its length
and before its Txs' keys: what each signature opened to, so it is opened
once [M]. A kept key equal to the account's signs the Tx; else the
signature is opened again: a wrong byte costs time, never a verdict. The
file's keys are believed: a file from another hand, with a block's
work, can land an unsigned Tx on that node alone; a node's file is its
own, another's chain comes over the network. The file holds, in order,
only blocks that the node took: a start, with no clock, cuts it, saying
so, at the first that is none, and rebuilds the state and the tree (three
unnamed mapped files, 180 written bytes a block): killed at any point a
node starts right, and its page tables alone grow, 0.14 bytes a block
[M]. It is mapped (2^44 bytes: 34 years of full blocks) and a block is
read where it lies: only the line's last 256 blocks are held read, with
why each Tx's body failed (573,440 bytes) [M]. The state is a kept value
that no run writes [T, A2: no undo list]: a failed body's
cells are forgotten, and each of the last 256 blocks holds its root (gap
8), so a reorg takes an older root. A run's memory stays the node's [M]:
given back, 2^28 work of pairs cost 1.6 s of page faults on Linux x86-64
(0.3 s now).

**HTTP** (this machine only unless `--open`) serves the explorer's
page, JSON (`/info /blocks /block/X /tx/HASH /txs /entry/ADDR /book /pool`),
`POST /tx` (a Tx in hex) and `POST /check` (does this file load, and under
which numbers; whether a Tx can carry it is the wallet's to say, which has the
Tx). A list is 32 items at most, and `?from=` names the first: of `/blocks` a
height (and down), of `/book` an entry's number (its file, and on), of `/pool`
a place (from 0); the state has no list (an entry is asked by its address), so
no answer grows with the chain [M]. It never waits for a client, to read a
request or to write an answer: 16 connections, a request under 2^16 bytes, an
answer written as its socket takes it, and a connection closed once it is 2 s
old and stands still [M].

The JSON's fields. `/info`: `start level clock blocks book pool peers mining
mine best` (a block). A block: `height hash prev time nonc mine count bytes
difficulty reward bad line` (`nonc` in quotes), and `txns` in `/block/X`. A
Tx: `hash from next fees work size bytes body`; `height` when `/tx` or `/txs`
found it in a block (they look in the pool and the line's last 256
blocks); `why` when it ran in one of those (empty: its body did not fail);
`used` in `/pool`. `/entry`: `addr coin kind`, and `key` of an `account`,
`main cells stat` of a `contract`, no more of a `none`. `/book`: files, each
`from size names text`. `POST /tx` takes the Tx's bytes as hex text and
answers `ok why`, and `hash` if ok; `POST /check` takes the file's text and
answers `ok from size names why`. `stat` is the state's text: `$` the unit,
`-` or `+` before what a sign holds, `(a,b)` a pair, with no space and each
pair in its own brackets, a number in decimal; cut at 65,535 bytes. `Data`
of 1 and 2 is `+(1,+(2,-$))`.

**Wallet** [U]. Secret `n` is `H(wallet | start | level | n)`, 56 bytes
hashed, each number 8 [M]: its node's `/info` names the network, so one
wallet file is a different account on each network, and no secret of it
signs on two. It never signs twice with one secret, and no block is final:
so it keeps every Tx it signed, for ever, in a file of that network's own.
Each command gives the node again, as it is and in order, every kept Tx
whose secret the chain does not show used; a new Tx takes the secret after
the last kept one's [M]. A last line that does not end was cut as it was
written: it is no line, and the next is written in its place [M].
`deploy` asks `/check` first and signs nothing
if the file is refused: a refused file would cost its fee; a file whose
bytes alone no block can hold is not asked about. It asks for the size of
its Tx's bytes and of the cells that the file adds, no more. Commands:
README.

**Build.** `clang -O2 -o kindelia clang/kindelia.c`, with the compilers
of gap 4: no other was tried. The tests are not in the repository.

## 11. Why, for the rules that need it

- **1 s blocks** [T]: first inclusion is fast. Price: about 15% of blocks
  fork in the model, so an attacker needs 46%, not 50%.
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
  level of a binary trie is about 27 work, 2^7 for its read and, when
  written, 2^8 for its new pair.
- **2^28 work** [T]: a block of token transfers on a million accounts took
  0.27 s compiled and 0.45 s interpreted; V1 is for ever, so the limit is
  set for the compiled engine now.
- **D0 = 2^32** [T]: with D0 = 1 whoever starts first mines about 1,024
  blocks per doubling of his power in the first seconds: a hidden premine.
- **A straight line between doublings** [T]: Bitcoin Cash fits 2^x with a
  cubic and three constants for 0.01%; not simple. Worst gap 6.1%, at
  `r = 453`; exact at every `r = 0`.
- **Size is the tree's, not the allocator's** [T]: an allocator's count
  depends on who else holds a cell; nodes would disagree.
- **A copy and a non-last call count 1** [U]: without them 11 lines took 28
  bytes of stack per work; with them it is measured under 16 on
  29,524 fuzzed programs (not proved).
- **Prices of actions** [U]: each covers its step's time on a state of a
  million accounts; a block full of any one action took 0.05 to 0.27 s
  on 20,000 accounts.
- **Prices of kept memory** [M]: no cache holds a kept cell, so each touch
  is a miss: a read took up to 103 ns, a map node met 110 to 158, a number
  hashed out of a state 124, a keep onto cells let go 106 to 116 a cell.
  Plain work is 0.6 to 1 ns a count: 2^7 for the first two, 2^8 for the
  others (gap 23).
- **Defn pays size too** [U]: the Book is state.
- **A map where an entry costs the same anywhere** [U]: with a node per
  shared bit, two near addresses cost 250 cells, paid by the second.
- **Work pays for what a node keeps** [T: a head proves its work; U: the
  walk]: a block on an old parent, stamped late, costs that old difficulty
  once, and its children nothing. Kept whole, such junk costs 16 KiB a
  block for ever; as heads, 300 bytes a head (171,329 heads, 51 MB, in
  3 s); as hashes, 32 bytes a head, and as much again for marks.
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
- **Packets of 1,024 bytes** [U]: passed 13 of 13 real paths; 1,500 bytes
  passed 0 of 13.
- **A node hears only proved peers** [U]: a forged sender address made a
  node send 512 KiB to a victim for 15 bytes.
- **The first difficulty matters little** [T: audit]: at 1,000 times 2^32
  of power, 10,205 blocks come early, 0.0076% of all Ki.
- **Ki = 10^6 units, 10 Ki a block** [T]: the largest round supply whose
  every sum is exact in a JavaScript double.

## 12. Measured (one M4 core unless said; a miner ran beside)

Runs were timed before births (gap 23).

- H of 32 bytes: 480 ns. A proof-of-work try: 487 ns, 2.05 M a second.
- A payment: 1,294 bytes (166 are the body's text), 1.88 ms to check and
  run.
- A block of 2^28 work in one body: a loop that counts down 0.006 s, one
  that adds 0.023 s, a recursion 22 million deep 0.10 s, a list of cells of
  33 numbers built 0.20 s (a quiet M4); pairs made until its work ends 0.25
  s in 3.6 GB (a Ryzen 1.01 s).
- Difficulty, power x 10: one block a second again after 55 min; x 0.1:
  1 h 49 min; x 0.001: 3 h 50 min. Steady: within 0.94 to 1.07 of power.
- Against Ethereum (60 M gas per 12 s): blocks 12 times sooner; 2^28
  against 1.67 M additions a second, about 160 times; payments 12 a second
  against 238 at its limit, 20 times FEWER. The cause: the 1,024-byte
  signature and the 16 KiB block.
- A signature made, or opened: 1.8 ms each (before it is made, about
  1,000 salts are tried: not timed).
- A key: 8,160 hashes, 3.6 ms. A file's load: 340 us of fixed time.
- The testnet (64 nodes, one per Mac, links delayed by a map of cities,
  1 block/s; 7,476 blocks, Dec 5): a block is at the median node 40 ms
  after its miner, at the 9th decile 75 ms; 3.9% of blocks are off the
  best chain.

## 13. Gaps and open questions

What the client does not do yet, and what is not decided.

1. **Code on the wire is NanoBend text.** Why: 12 payments a second
   where bits would give 14. The type-guided bits (agreed in principle
   [T], linear to read) are not designed to the bit, nor built. A deploy
   takes about 2.7 bytes of Tx per byte of file.
2. **Stack.** OPEN. Why: two clients that disagree on whether a Tx
   failed split the chain. Which byte of its stack a run reaches is set
   by the compiler's frames, not by the language: a second client cannot
   match an "out of stack" from this file. So the stack is too large to
   reach [M]: 2^33 bytes, reserved and touched as used. A run's stack is
   at most 16 bytes a unit of work and 72 a byte of its files (measured
   with no call inlined, 5.33 to 15.56 a work; not proved), so 2^28 work
   ends first: a file that only recurses runs out of work with 1.6 to
   2.1 GB touched, the same bytes on both processors.
3. **Loader.** Why: a load slower than its bytes pay is an attack.
   Linear by measure, not proved. A file is refused for what it says,
   never for a machine's limit (gap 26).
4. **Engine.** Why: two nodes whose engines differ on one run split the
   chain. The node runs NanoBend compiled, in one pass, to arm64 or
   x86-64 code [T: the compiler alone]. Checked, not proved, under Apple
   clang and Linux clang 14 and 19. STANDING: the machine code calls C
   helpers, so it leans on the C compiler's calling conventions, and a C
   compiler's bug can split nodes.
5. **State on disk.** Why: a node whose state outgrows its memory ends.
   One mapped file is agreed [T], not built. The state lives in memory
   (at most 2^30 - 2^18 stored cells of 28 bytes, 30 GB; 16 GB hold 571
   million; past it the process ends, no verdict). The tree is on disk
   [M]: a year of empty blocks starts in 118 s in 10 MB; in memory,
   111 s in 5.4 GB, over the testnet's 4.
6. **Prices are first values.** Why: a price too low is a slow block,
   and one too high a fee for nothing. They come from two machines (an
   M4, a Ryzen 9 7900X).
7. **Mainnet's `start` is not set.** Why: a first difficulty too low
   gives the first blocks away. D0 = 2^32 is audited by reading and
   simulation, not proved. Not audited: rival miners with delay. On 64
   Macs (626 blocks) clocks up to 2.1 s behind kept within 1 block of the
   tip and mined their share; over 8 s ahead a node's blocks wait (by
   reading, not run).
8. **Deep reorgs.** Why: a reorg deeper than the states held is a slow
   node, and states held are memory. A node holds the state after each
   of its last 256 blocks, and thinner with age: after the block at a
   height that 2^j divides, 2^j times as far back, 2^16 blocks at most
   [M]. So a reorg `d` blocks deep replays at most `d + d / 128` blocks,
   up to 2^16 deep. Each of the 1,280 states holds what was overwritten
   since, and a block may write 2^20 cells for no size: so one is held
   only while the blocks after it spent at most 2^35 work, or if 2^15
   divides its height [M]: a reorg up to 2^15 deep replays under
   2^15 more, and the stored part stays under 3 times the largest state
   held + 2^27 cells + one block's new.
9. **Lines longer than a walk.** Why: who out-works a network's first 18
   hours once could else hold every new node on his line. They are
   followed by marks (section 10).
   **A node whose best block is old** takes from a peer, under rule 1, a
   line that cost one block at that old difficulty and then nothing: at
   most as many blocks as seconds since its best block's time, once, up
   to 16 KiB each.
10. **Caps picked by hand** (the node's own, no consensus): 64 held
    blocks, 16 HTTP connections, 1,024 pool Txs, 64 peers. Why: who
    fills one keeps honest Txs or peers out.
11. **The wallet's file** only grows. Why: disk, twice a Tx's bytes a
    line, 2.3 KB a payment.
12. **No proofs.** Why: a rule wrong at the start is wrong for ever. The
    laws in Bend, and `bend/`, are being written.
13. **Parallel sync** is not built. Why: a new node replays the chain on
    one core. A body may send to computed addresses, so a run's targets
    are not known before it.
14. **Zero bytes.** Why: a fee for nothing. The bytes after a file's
    first zero byte are paid and never read.
15. **The fork choice's sum** is 128 bits. Why: a sum that wrapped would
    turn the choice over. It needs 2^127 hashes.
16. **Code is made again for each Tx** [M]. Why: a Tx pays again for
    the code of each file it names; stored, that code would stay for
    ever, unpaid.
17. **Runs.** Why: a memory fault in the C is an attack. The fuzz ran
    under the address and undefined sanitizers, Linux and macOS, on one
    seed; no landing reruns it yet.
18. **A Tx waits on its account alone.** Why: a reorg loses Txs until
    their wallets send them again. A Tx whose account is paid by a Tx
    that is not yet in a block cannot wait in a pool; after a reorg such
    Txs return only so.
19. **Nothing bounds what a peer sends.** Why: an attack: about 500
    signed Txs a second of an account that exists hold a node's one
    loop, 1.9 ms each to verify. A bound per peer was left: it would
    stop a peer's blocks whenever Txs flow.
20. **Stored cells lie in no order** (a contract can scramble its
    state's). Why: each read of the state is a miss of the cache, and is
    priced so (section 11): the worst Tx found takes 0.21 s (computed).
21. **Anyone can deepen the map over an address.** Why: an attack on one
    account's fees. Sends of 0 coin to addresses that share its first
    bits add up to 256 nodes. A Tx that changes its entry then pays
    229,376 work more.
22. **A process's first heavy run.** Why: a slow node, once a start: it
    takes its memory, 3.6 GB at the first full-work Tx that builds 235 M
    cells, none at the second (lab).
23. **Work does not bound time.** OPEN. Why: a block must be checked in
    well under its second, and one Tx can hold a node 3.4 s: a read
    is 3 work at 0.5 ns or at 100. Seconds for one Tx of 2^28 work (M4 /
    Ryzen):

        cells read in the order made             0.17 / 0.21
        a run's cells, read cold                 0.63 / 0.96
        the same, hot (2^8 pages)                0.89 / 1.22
        code far apart, run with no call         1.9  / 2.5
        calls among functions far apart          1.7  / 3.4

    No cap on a Tx may cure them [T]: work must follow time, so what is
    100 times slower costs 100 times the work, a fast program pays as
    today, and a block keeps 2^28. So the far rule (section 6) prices a
    run's cells, whose shuffled walk took 3.2 / 3.5 s. Its cost: the 24
    benchmarks pay the same work; those with few reads of older cells
    run within 1.05x (three on the Ryzen at 1.07 to 1.11x), those that
    walk them up to 1.22x (a 6 ms one 1.32x), two dense walks 2.2x,
    under 0.7 s. A file's text is unpriced (the last two rows): a test
    at each entry cost honest code 6 to 9% [M], refused.

    The number of a cell is the language's [M], built: the cells born
    before it (a pair after its parts, a first sign after what is under
    it), none written into an opened pair's cell. A function's shape:
    the pairs of its argument, none under a sign, that an arm opens with
    `λ!` and every arm written opens or erases, itself: what is under a
    pair that an arm erases is not of it. So each arm meets each pair of
    the shape with one counted λ before its body, which pays the reads
    of a call that hands nothing and its 2 slots of stack a pair. A
    same-file call whose argument writes them all hands them, unborn;
    else all written are born. An `@N` call and a Tx's own hand nothing;
    a call that hands nothing reads the shape's pairs at entry, in the
    order written. Cost (the
    engine owner's 24 benches, arm64 / x86-64): runs take 1.16 / 1.32
    times as long (worst 2.1 / 3.2), peak memory 2.1 times; their
    answers and work the same.
24. **A teller names whom it likes.** Why: an attack on joiners: who
    hears only an attacker's nodes sees only his line. A share f of the
    speaking places captures about f of the joiners; a seed naming its
    own, all. A node whose peers all died finds none.
25. **Telling and fetching.** Why: a node's bandwidth, and a slow sync.
    A Tx, then its block, goes to every speaking peer but its sender: 2
    MB a second at 64 peers, full blocks. A waiting Tx is told
    again only when its wallet gives it again, once a second: 176 KB a
    second a peer at 128.
    A chain comes a block a round trip, a full block one answer: 12 a
    second from a peer while answers come; a year of full blocks in a
    month (computed).
26. **One Tx can end a node.** OPEN. Why: an attack on every node. The
    machine code of the files that a Tx names has 2^31 - 2^27 bytes of
    memory, and a load that passes it, or its own stack, ends the
    process, with no verdict.
    A Tx naming 226 copies of a file of 15,164 bytes did on x86-64. The
    cure [M], built: no call is inlined, for good, so a byte of file
    makes at most 156 bytes of code on arm64 and 111 on x86-64 (counted
    by hand), under the 458 that fill it at 2^28 work. That Tx is not
    rerun.
