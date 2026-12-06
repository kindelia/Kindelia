# Bind a transaction lookup to the block that supplied it

A receipt here means a node's JSON response, not a cryptographic proof.
`GET /tx/HASH` adds `block_hash` when the transaction is found in a recent
block on the node's best chain. It comes from the same chain view as
`height` and `why`. Pending replies omit it, and missing replies are
unchanged. Neither the block/list endpoints nor the wire format change.

Check `/block/BLOCK_HASH`, not `/block/HEIGHT`: the block at a given height
can change between requests. `line: 1` is only the answering node's view
at the time of the check. It does not make a payment final. An absent
receipt might be older than the recent lookup window. An empty `why`
means the body succeeded, a nonempty one means it failed, and the exact
diagnostic string is not a portable error code.

```sh
python3 examples/tx-block-hash/use_receipt.py http://127.0.0.1:8000 TX_HASH
```

## Checks

From the repository root, with a native C compiler, Python 3, Bend 2 and Node.js:

```sh
bend examples/tx-block-hash/LAWS.bend --check-only
python3 examples/tx-block-hash/check.py
```

The two small Bend laws check the actual field formatter. The replay
passes the same synthetic block bytes through both implementations.
It checks pending and missing transactions, successful execution, a
reorg and failed re-inclusion of the exact same signed transaction
in a different block. The JSON fields must agree after normalizing the existing body-text encoding and ignoring the exact
diagnostic wording. The C check also matches each receipt to the corresponding
block endpoint and checks that the old block is no longer canonical.
No sockets, wallets, or live network are used by the replay.

This API change neither solves nor depends on the trustless verification
question in #338.
