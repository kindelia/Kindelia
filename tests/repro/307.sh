#!/usr/bin/env bash
# Repro for issue #307: Node startup silently deletes a pre-existing regular file named table in --dir.
# Local run: bash tests/repro/307.sh [clang_dir]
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
printf 'precious-table-marker\n' > "$TMP/chain/table"
printf 'precious-notes-marker\n' > "$TMP/chain/notes"

PORT=$(python3 -c 'import socket; s=socket.socket(); s.bind(("127.0.0.1",0)); print(s.getsockname()[1]); s.close()')
UDP=$(python3 -c 'import socket; s=socket.socket(socket.AF_INET, socket.SOCK_DGRAM); s.bind(("127.0.0.1",0)); print(s.getsockname()[1]); s.close()')

"$TMP/kindelia" node --dir "$TMP/chain" --net 1700000000:21 --port "$UDP" --http "$PORT" >"$TMP/node.log" 2>&1 &
PID=$!

python3 - "$PORT" <<'PY'
import sys, time, urllib.request
port = int(sys.argv[1])
deadline = time.time() + 10
while time.time() < deadline:
    try:
        with urllib.request.urlopen(f"http://127.0.0.1:{port}/info", timeout=1) as r:
            if r.status == 200:
                sys.exit(0)
    except Exception:
        time.sleep(0.1)
print("FAIL: node did not become ready", file=sys.stderr)
sys.exit(2)
PY

kill "$PID" 2>/dev/null || true
wait "$PID" 2>/dev/null || true
PID=""

if [ ! -f "$TMP/chain/table" ]; then
  echo "FAIL: pre-existing $TMP/chain/table was deleted by node startup" >&2
  exit 1
fi
GOT="$(cat "$TMP/chain/table")"
if [ "$GOT" != "precious-table-marker" ]; then
  echo "FAIL: $TMP/chain/table content corrupted: got '$GOT'" >&2
  exit 1
fi
if [ "$(cat "$TMP/chain/notes")" != "precious-notes-marker" ]; then
  echo "FAIL: $TMP/chain/notes content corrupted" >&2
  exit 1
fi
# Ensure no stray temporary table files remain in --dir.
STRAY="$(find "$TMP/chain" -maxdepth 1 -name '.table*' -o -name 'table.*')"
if [ -n "$STRAY" ]; then
  echo "FAIL: stray temp table files left behind: $STRAY" >&2
  exit 1
fi
echo "PASS: pre-existing DIR/table preserved untouched and no stray temp files remain"
