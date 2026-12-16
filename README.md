# Kindelia

Kindelia is a P2P computer that is:
- Post-quantum (🤕)
- Tiny (83x smaller than Ethereum)
- Fast (2.5x Ethereum's computation)
- Secure (its laws are stated in Bend; not all are proved yet)

And it is actually decentralized:
- tech: boring proof-of-work
- economy: no premine, no dev rewards
- politics: no devs at all, V1 is final (!)

The use case is 100% uptime apps.
- You upload an app to it.
- Kindelia serves it to your users.
- It stays up. *Forever.*

## THIS REPO IS A WORK IN PROGRESS

Agents are building it right now. Launch expected in ~weeks.

- [ANNOUNCEMENT.](https://x.com/VictorTaelin/status/2129058793547833827)

- [PAPER.](PAPER.md)

- [SPEC.](SPEC.md)

Propose changes via PR. Chat about it in our [Discord](https://discord.bend-lang.org/).

## Usage

The current implementation is an early, AI-written testnet.

So, just ask your AI how to use it :)

Build: `clang -O2 -o kindelia clang/kindelia.c` (with `clang/explorer.c`
beside it, the node also serves a block explorer over HTTP; without it, none). The
Bend client (`bend/`) is started by `sh bend/node.sh ./kin node --net
START:LEVEL --dir DIR ...`: the script locks DIR/START.LEVEL/blocks for the
node's life, as the C's node locks it itself, so a second node of either
client on that directory is refused; the Bend binary started bare takes no
lock. It builds with the public Bend 2.0.40, and its laws check with it:
`bend bend/PROOF.bend --verdict` (they do not import kindelia.bend). Both clients keep a network's files in DIR/START.LEVEL/, so
either starts on the other's dir.
Run a node: `./kindelia node --net START:LEVEL --dir DIR --port 42000
--mine ADDRESS --peer A.B.C.D:42000` (at most 16 `--peer`s: more, and it
does not start; it holds at most 64 streams). A wallet speaks to its own node's peer
port: `./kindelia key`, `./kindelia send TO KI`, `./kindelia deploy FILE.nb`,
`./kindelia run FILE.nb`, each with `--node 127.0.0.1:42000` (the default).
The explorer, if built in: `http://127.0.0.1:8420/` (`--http N` moves it).
