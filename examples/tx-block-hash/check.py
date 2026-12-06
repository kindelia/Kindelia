#!/usr/bin/env python3
"""Replay the same offline block bytes through the C and Bend HTTP lookup paths."""
import json
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import textwrap

from use_receipt import inspect

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
BEND = os.environ.get("BEND", "bend")


def output(*args):
    return subprocess.check_output(args, text=True)


def semantics(receipt, bend=False):
    if receipt is None:
        return None
    receipt = receipt.copy()
    if bend:
        # Bend exposes source as one character per byte; C writes UTF-8.
        receipt["body"] = receipt["body"].encode("latin-1").decode("utf-8")
    if "why" in receipt:
        receipt["why"] = bool(receipt["why"])  # Diagnostic text is not normative.
    return receipt


with tempfile.TemporaryDirectory() as temp:
    tmp = Path(temp)
    binary = tmp / "probe"
    subprocess.run([os.environ.get("CC", "cc"), "-std=gnu11", "-O2", "-pthread",
                    "-I", ROOT / "clang", HERE / "receipt_probe.c", "-o", binary], check=True)
    wire, data = [], {}
    for line in output(binary).splitlines():
        kind, _, rest = line.partition(" ")
        if kind == "wire":
            wire.append(rest)
        elif kind in {"receipt", "block"}:
            stage, payload = rest.split(" ", 1)
            data[kind, stage] = json.loads(payload)

    stages = ("pending", "missing", "A1", "B2", "B5")
    pend, missing, good, gone, failed = [data["receipt", s] for s in stages]
    assert missing is gone is None
    assert {"height", "why", "block_hash"}.isdisjoint(pend)
    assert pend["hash"] == good["hash"] == failed["hash"]
    assert good["height"] == 1 and good["why"] == ""
    assert failed["height"] == 3 and failed["why"]
    for stage, receipt in (("A1", good), ("B5", failed)):
        block = data["block", stage]
        assert block["line"] == 1 and receipt["block_hash"] == block["hash"]
        assert "block_hash" not in block["txns"][0]
    assert good["block_hash"] != failed["block_hash"]
    assert data["block", "orphan"]["line"] == 0

    tx_route = "/tx/" + good["hash"]
    block_route = "/block/" + good["block_hash"]
    assert inspect({tx_route: good, block_route: data["block", "A1"]}.get,
                   good["hash"]) == "body succeeded (not final)"
    assert inspect({tx_route: good, block_route: data["block", "orphan"]}.get,
                   good["hash"]) == "not on the node's best chain"

    shutil.copytree(ROOT / "bend", tmp / "bend")
    example = tmp / "examples" / HERE.name
    example.mkdir(parents=True)
    source = example / "Probe.bend"
    blocks = [f"String.concat({json.dumps(textwrap.wrap(b, 240))})" for b in wire]
    name = good["hash"]
    source.write_text((HERE / source.name).read_text() + f"""
def fixture(name: Maybe<&2, hash.Hash>) -> String:
  match name:
    case Some{{name}}:
      run([{", ".join(blocks)}], name)
    case None{{}}:
      "null"

def main() -> IO(Unit):
  IO.print(fixture(hash.Hash.read("{name}")))
""")
    bend_binary = tmp / "bend-probe.js"
    subprocess.run([BEND, source, "-o", bend_binary], check=True)
    bend = json.loads(output("node", bend_binary))
    if isinstance(bend, str):
        bend = json.loads(bend)
    assert isinstance(bend, list) and len(bend) == len(stages)
    for stage, observed, expected in zip(stages, bend, (pend, missing, good, gone, failed)):
        assert semantics(observed, bend=True) == semantics(expected), (stage, observed, expected)
    print("C/Bend parity: pending, missing, success, reorg, failed re-inclusion")
