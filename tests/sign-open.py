#!/usr/bin/env python3
"""Check the Winternitz opening against SHA3-256 from the Python standard library."""

import hashlib
import os
from pathlib import Path
import random
import subprocess
import tempfile

# Exercise every chain length, unordered lanes, equal lengths, and zero steps.
rng = random.Random(259121)
digests = [bytes([d]) * 32 for d in (0, 128, 255)] + [bytes([0, 255, 1, 254]) * 8]
for start in range(0, 256, 32):
    values = list(range(start, start + 32))
    rng.shuffle(values)
    digests.append(bytes(values))
inputs = bytearray()
keys = bytearray()
for digest in digests:
    signature = rng.randbytes(1024)
    inputs.extend(digest + signature)
    tops = bytearray()
    for i, d in enumerate(digest):
        link = signature[32*i:32*i+32]
        for _ in range(255 - d):
            link = hashlib.sha3_256(link).digest()
        tops.extend(link)
    keys.extend(hashlib.sha3_256(tops).digest())

probe = """
#define main node_main
#include "kindelia.c"
#undef main
int main(void) {
  Hash digest;
  Sign sig;
  while (fread(digest.byte, 1, 32, stdin) == 32) {
    if (fread(sig.byte, 1, sizeof sig.byte, stdin) != sizeof sig.byte) return 1;
    Hash key = sign_open(&sig, digest);
    if (fwrite(key.byte, 1, 32, stdout) != 32) return 1;
  }
  return ferror(stdin);
}
"""
with tempfile.TemporaryDirectory() as work:
    src = Path(work) / "probe.c"
    src.write_text(probe)
    for extra in ([], ["-DKINDELIA_SIGN_AVX512"]):
        binary = Path(work) / "probe"
        subprocess.run([os.environ.get("CC", "cc"), "-O2", "-std=gnu11", "-pthread",
                        *extra, "-I", Path(__file__).resolve().parents[1] / "clang", src, "-o", binary],
                       check=True)
        if subprocess.check_output([binary], input=inputs) != keys:
            raise SystemExit(f"Wrong recovered key with compiler flags {extra}")
print(f"{len(digests)} opened keys matched hashlib in both builds.")
