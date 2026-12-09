# Kindelia

Kindelia is a P2P computer that is:
- Post-quantum (🤕)
- Tiny (100x smaller than Ethereum)
- Fast (100x more ops per second)
- Secure (client and contracts verified)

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

A node answers over HTTP: `curl 127.0.0.1:8420/info` (the routes are listed
at the top of `clang/http.c`). Would the Book take a file?
`curl --data-binary @FILE.nb 127.0.0.1:8420/check`.

On Linux, give a node its socket buffer first:
`sudo sysctl -w net.core.rmem_max=4194304`. With the system's default a
flood makes a node lose its blocks, so the node does not start.
