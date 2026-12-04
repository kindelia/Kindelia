# Kindelia

Kindelia is a proof-of-work decentralized computer, like Ethereum, rebuilt
from scratch so that version 1 is its final version. It starts from an empty
ledger with no premine and no developer reward. Its only cryptographic
primitive is SHA3-256, so accounts are quantum-resistant from block zero.
Its contracts run in NanoBend, the linear core of Bend, so they can be
written and formally verified in the same language that executes on-chain.

- [paper.md](paper.md): why Kindelia exists, and an overview of its design.

The implementation is not in this repository yet. The main network has not
started.

The earlier Kindelia, written in Rust, is kept in the branch
[legacy](https://github.com/kindelia/kindelia/tree/legacy).
