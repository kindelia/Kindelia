#!/usr/bin/env bash
# Repro for issue #282: Node startup accepts a prefix of the requested network identifier.
# Local run: bash tests/repro/282.sh [clang_dir]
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

mkdir -p "$TMP/chain"
printf '1700000000:21\n' > "$TMP/chain/net"

PORT=$(python3 -c 'import socket; s=socket.socket(); s.bind(("127.0.0.1",0)); print(s.getsockname()[1]); s.close()')
UDP=$(python3 -c 'import socket; s=socket.socket(socket.AF_INET, socket.SOCK_DGRAM); s.bind(("127.0.0.1",0)); print(s.getsockname()[1]); s.close()')

# Prefix / mismatched network identifiers must be rejected against 1700000000:21.
for wrong in "1700000000:2" "1700000000:22" "1700000000:" "" "1700000000:210"; do
  "$TMP/kindelia" node --dir "$TMP/chain" --net "$wrong" --port "$UDP" --http "$PORT" >"$TMP/err.log" 2>&1 &
  PID=$!
  # Give it up to 1s to either exit (expected) or bind HTTP (bug).
  EXITED=0
  for _ in $(seq 1 20); do
    if ! kill -0 "$PID" 2>/dev/null; then
      wait "$PID" && RC=0 || RC=$?
      PID=""
      EXITED=1
      if [ "$RC" -eq 0 ]; then
        echo "FAIL: --net '$wrong' exited 0" >&2
        exit 1
      fi
      echo "  OK   --net '$wrong' rejected (exit $RC): $(cat "$TMP/err.log")"
      break
    fi
    sleep 0.05
  done
  if [ "$EXITED" -eq 0 ]; then
    kill "$PID" 2>/dev/null || true
    wait "$PID" 2>/dev/null || true
    PID=""
    echo "FAIL: --net '$wrong' was accepted against 1700000000:21: $(cat "$TMP/err.log")" >&2
    exit 1
  fi
done

# Exact match control must succeed.
"$TMP/kindelia" node --dir "$TMP/chain" --net "1700000000:21" --port "$UDP" --http "$PORT" >"$TMP/ok.log" 2>&1 &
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
            print("PASS: exact network match accepted and all prefixes rejected")
            sys.exit(0)
    except Exception:
        time.sleep(0.1)
print("FAIL: exact match 1700000000:21 failed to start", file=sys.stderr)
sys.exit(1)
PY
