#!/usr/bin/env bash
# Repro for issue #301: Startup prints port 0 instead of the UDP and HTTP ports assigned by the OS.
# Local run: bash tests/repro/301.sh [clang_dir]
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

"$TMP/kindelia" node --dir "$TMP/chain" --net 1700000000:21 --port 0 --http 0 >"$TMP/node.log" 2>&1 &
PID=$!

# Wait for startup line.
for _ in $(seq 1 50); do
  if [ -s "$TMP/node.log" ]; then
    break
  fi
  sleep 0.1
done

LINE="$(head -n 1 "$TMP/node.log")"
echo "startup line: $LINE"

python3 - "$LINE" <<'PY'
import sys, re, urllib.request, json

line = sys.argv[1]
m = re.search(r"UDP (\d+), explorer http://127\.0\.0\.1:(\d+)/", line)
if not m:
    print(f"FAIL: could not parse ports from startup line: {line!r}", file=sys.stderr)
    sys.exit(1)

udp_port = int(m.group(1))
http_port = int(m.group(2))
print(f"parsed UDP={udp_port}, HTTP={http_port}")
if udp_port == 0 or http_port == 0:
    print("FAIL: startup printed port 0 instead of OS-assigned port", file=sys.stderr)
    sys.exit(1)

with urllib.request.urlopen(f"http://127.0.0.1:{http_port}/info", timeout=2) as r:
    info = json.loads(r.read().decode())
    assert info["start"] == 1700000000 and info["level"] == 21, info
print(f"PASS: OS-assigned UDP={udp_port} and reachable HTTP={http_port}")
PY
