#!/usr/bin/env python3
"""Example for one trusted node, not a proof or finality policy."""
import json
import re
import sys
from urllib.error import HTTPError
from urllib.request import urlopen


def inspect(read, tx_hash):
    receipt = read(f"/tx/{tx_hash}")
    if receipt is None or not receipt.get("block_hash") or "why" not in receipt:
        return "unknown"
    block_hash = receipt["block_hash"]
    block = read(f"/block/{block_hash}")
    if block is None or block.get("line") != 1:
        return "not on the node's best chain"
    if block.get("hash") != block_hash or block.get("height") != receipt["height"]:
        return "inconsistent node response"
    return "body failed" if receipt["why"] else "body succeeded (not final)"


if __name__ == "__main__":
    base, tx_hash = sys.argv[1:]
    if not re.fullmatch(r"[0-9a-fA-F]{64}", tx_hash):
        sys.exit("expected a 64-digit transaction hash")

    def read(path):
        try:
            with urlopen(base.rstrip("/") + path, timeout=5) as response:
                return json.load(response)
        except HTTPError as e:
            if e.code == 404:
                return None
            raise

    print(inspect(read, tx_hash))
