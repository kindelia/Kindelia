#!/usr/bin/env bash
# Repro for issue #290: A failed first startup persists an invalid network and prevents a corrected retry.
# Local run: bash tests/repro/290.sh [clang_dir]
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

# 1. Invalid --net values must fail and must NOT create DIR/net.
for bad in "oops" "1700000000:" ":21" "1700000000:21oops" "abc:21"; do
  D="$TMP/bad_${bad//[^a-zA-Z0-9]/_}"
  if "$TMP/kindelia" node --dir "$D" --net "$bad" --port "$UDP" --http "$PORT" >"$TMP/out.log" 2>&1; then
    echo "FAIL: invalid --net '$bad' unexpectedly succeeded" >&2
    exit 1
  fi
  if [ -e "$D/net" ]; then
    echo "FAIL: failed startup with --net '$bad' persisted $D/net: $(cat "$D/net")" >&2
    exit 1
  fi
done

# 2. Failed first startup on DIR followed by corrected retry on the SAME DIR.
D="$TMP/retry"
if "$TMP/kindelia" node --dir "$D" --net oops --port "$UDP" --http "$PORT" >"$TMP/first.log" 2>&1; then
  echo "FAIL: --net oops unexpectedly succeeded" >&2
  exit 1
fi
if [ -e "$D/net" ]; then
  echo "FAIL: $D/net was persisted after failed startup: $(cat "$D/net")" >&2
  exit 1
fi

"$TMP/kindelia" node --dir "$D" --net 1700000000:21 --port "$UDP" --http "$PORT" >"$TMP/second.log" 2>&1 &
PID=$!

python3 - "$PORT" <<'PY'
import sys, time, urllib.request, json
port = int(sys.argv[1])
deadline = time.time() + 10
while time.time() < deadline:
    try:
        with urllib.request.urlopen(f"http://127.0.0.1:{port}/info", timeout=1) as r:
            info = json.loads(r.read().decode())
            assert info["start"] == 1700000000 and info["level"] == 21, info
            print(f"PASS: corrected retry succeeded (start={info['start']}, level={info['level']})")
            sys.exit(0)
    except Exception:
        time.sleep(0.1)
print("FAIL: corrected retry did not start HTTP server", file=sys.stderr)
sys.exit(1)
PY
