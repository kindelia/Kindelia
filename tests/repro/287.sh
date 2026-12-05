#!/usr/bin/env bash
# Repro for issue #287: HTTP lookup accepts a mistyped block height and returns a different resource.
# Local run: bash tests/repro/287.sh [clang_dir]
# Convention: exits non-zero before fix (bug reproduced), exits 0 after fix.
set -euo pipefail

REPO="$(cd "$(dirname "$0")/../.." && pwd)"
SRC="${1:-$REPO/clang}"
TMP="$(mktemp -d)"
PID=""
cleanup() {
  if [ -n "$PID" ]; then
    kill "$PID" 2>/dev/null || true
    wait "$PID" 2>/dev/null || true
  fi
  rm -rf "$TMP"
}
trap cleanup EXIT

clang -O2 -o "$TMP/kindelia" "$SRC/kindelia.c" -lm

PORT=$(python3 -c 'import socket; s=socket.socket(); s.bind(("127.0.0.1",0)); print(s.getsockname()[1]); s.close()')
UDP=$(python3 -c 'import socket; s=socket.socket(socket.AF_INET, socket.SOCK_DGRAM); s.bind(("127.0.0.1",0)); print(s.getsockname()[1]); s.close()')
NOW=$(date +%s)
ADDR="0000000000000000000000000000000000000000000000000000000000000001"

"$TMP/kindelia" node --dir "$TMP/chain" --net "$NOW:8" --port "$UDP" --http "$PORT" --mine "$ADDR" --threads 1 >"$TMP/node.log" 2>&1 &
PID=$!

# Wait until block 0 is mined and HTTP is up.
python3 - "$PORT" <<'PY'
import sys, time, socket, json

port = int(sys.argv[1])

def req(path):
    s = socket.create_connection(("127.0.0.1", port), timeout=2)
    s.sendall(f"GET {path} HTTP/1.1\r\nHost: 127.0.0.1\r\n\r\n".encode())
    data = b""
    while True:
        chunk = s.recv(4096)
        if not chunk:
            break
        data += chunk
    s.close()
    head, _, body = data.partition(b"\r\n\r\n")
    status = int(head.split(b" ")[1])
    return status, body.decode("utf-8", "replace")

deadline = time.time() + 15
while time.time() < deadline:
    try:
        st, body = req("/block/0")
        if st == 200:
            break
    except Exception:
        pass
    time.sleep(0.1)
else:
    print("FAIL: timed out waiting for block 0", file=sys.stderr)
    sys.exit(2)

cases = [
    ("/block/0",       200),
    ("/block/999999",  404),
    ("/block/0oops",   404),
    ("/block/0?x=1",   404),
    ("/blocks",        200),
    ("/blocks?from=0", 200),
    ("/blocksXYZ",     404),
    ("/blocks?from=0oops", 404),
    ("/pool",          200),
    ("/pool?from=0",   200),
    ("/poolroom",      404),
    ("/book",          200),
    ("/book?from=0",   200),
    ("/bookcase",      404),
]

failed = False
for path, want in cases:
    got, body = req(path)
    tag = "OK" if got == want else "FAIL"
    print(f"  {tag:4s} GET {path:20s} -> {got} (want {want})")
    if got != want:
        failed = True

if failed:
    sys.exit(1)
print("PASS: all HTTP height lookups and list routes enforce strict boundaries")
PY
