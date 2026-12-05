#!/usr/bin/env bash
# Repro for issue #302: Node reports active mining even when no mining worker starts.
# Local run: bash tests/repro/302.sh [clang_dir]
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

ADDR="0000000000000000000000000000000000000000000000000000000000000001"
PORT=$(python3 -c 'import socket; s=socket.socket(); s.bind(("127.0.0.1",0)); print(s.getsockname()[1]); s.close()')
UDP=$(python3 -c 'import socket; s=socket.socket(socket.AF_INET, socket.SOCK_DGRAM); s.bind(("127.0.0.1",0)); print(s.getsockname()[1]); s.close()')

# Case 1: --mine ADDR --threads 0 must NOT report mining:1.
"$TMP/kindelia" node --dir "$TMP/c1" --net 1700000000:21 --port "$UDP" --http "$PORT" --mine "$ADDR" --threads 0 >"$TMP/c1.log" 2>&1 &
PID=$!

python3 - "$PORT" "$PID" <<'PY'
import sys, time, urllib.request, json, os, signal
port = int(sys.argv[1])
pid = int(sys.argv[2])
deadline = time.time() + 10
while time.time() < deadline:
    try:
        with urllib.request.urlopen(f"http://127.0.0.1:{port}/info", timeout=1) as r:
            info = json.loads(r.read().decode())
            print(f"case 1 (--threads 0): /info.mining={info['mining']}")
            if info["mining"] != 0:
                print("FAIL: --threads 0 reported mining=1", file=sys.stderr)
                sys.exit(1)
            sys.exit(0)
    except Exception:
        # Also allow rejecting --threads 0 with non-zero exit if node exits cleanly.
        try:
            wpid, status = os.waitpid(pid, os.WNOHANG)
            if wpid == pid:
                if os.WIFEXITED(status) and os.WEXITSTATUS(status) != 0:
                    print("case 1 (--threads 0): rejected at startup")
                    sys.exit(0)
                sys.exit(1)
        except ChildProcessError:
            pass
        time.sleep(0.1)
print("FAIL: timed out waiting for case 1", file=sys.stderr)
sys.exit(2)
PY

kill "$PID" 2>/dev/null || true
wait "$PID" 2>/dev/null || true
PID=""

# Case 2: pthread_create returns EAGAIN with --threads 1 -> must NOT report mining:1.
cat > "$TMP/fail_pthread.c" <<'EOF'
#define _GNU_SOURCE
#include <errno.h>
#include <pthread.h>
static int fail_pthread_create(pthread_t* t, const pthread_attr_t* a, void* (*fn)(void*), void* arg) {
  (void)t; (void)a; (void)fn; (void)arg;
  return EAGAIN;
}
#define pthread_create fail_pthread_create
#include "kindelia.c"
#undef pthread_create
EOF

clang -O2 -I"$SRC" -o "$TMP/kindelia-eagain" "$TMP/fail_pthread.c" -lm -lpthread

PORT2=$(python3 -c 'import socket; s=socket.socket(); s.bind(("127.0.0.1",0)); print(s.getsockname()[1]); s.close()')
UDP2=$(python3 -c 'import socket; s=socket.socket(socket.AF_INET, socket.SOCK_DGRAM); s.bind(("127.0.0.1",0)); print(s.getsockname()[1]); s.close()')

"$TMP/kindelia-eagain" node --dir "$TMP/c2" --net 1700000000:21 --port "$UDP2" --http "$PORT2" --mine "$ADDR" --threads 1 >"$TMP/c2.log" 2>&1 &
PID=$!

python3 - "$PORT2" <<'PY'
import sys, time, urllib.request, json
port = int(sys.argv[1])
deadline = time.time() + 10
while time.time() < deadline:
    try:
        with urllib.request.urlopen(f"http://127.0.0.1:{port}/info", timeout=1) as r:
            info = json.loads(r.read().decode())
            print(f"case 2 (pthread_create EAGAIN): /info.mining={info['mining']}")
            if info["mining"] != 0:
                print("FAIL: pthread_create EAGAIN reported mining=1", file=sys.stderr)
                sys.exit(1)
            sys.exit(0)
    except Exception:
        time.sleep(0.1)
print("FAIL: timed out waiting for case 2", file=sys.stderr)
sys.exit(2)
PY

kill "$PID" 2>/dev/null || true
wait "$PID" 2>/dev/null || true
PID=""

# Case 3 (control): --mine ADDR --threads 1 on normal build MUST report mining:1.
PORT3=$(python3 -c 'import socket; s=socket.socket(); s.bind(("127.0.0.1",0)); print(s.getsockname()[1]); s.close()')
UDP3=$(python3 -c 'import socket; s=socket.socket(socket.AF_INET, socket.SOCK_DGRAM); s.bind(("127.0.0.1",0)); print(s.getsockname()[1]); s.close()')

"$TMP/kindelia" node --dir "$TMP/c3" --net 1700000000:21 --port "$UDP3" --http "$PORT3" --mine "$ADDR" --threads 1 >"$TMP/c3.log" 2>&1 &
PID=$!

python3 - "$PORT3" <<'PY'
import sys, time, urllib.request, json
port = int(sys.argv[1])
deadline = time.time() + 10
while time.time() < deadline:
    try:
        with urllib.request.urlopen(f"http://127.0.0.1:{port}/info", timeout=1) as r:
            info = json.loads(r.read().decode())
            print(f"case 3 (control --threads 1): /info.mining={info['mining']}")
            if info["mining"] != 1:
                print("FAIL: normal --threads 1 did not report mining=1", file=sys.stderr)
                sys.exit(1)
            print("PASS: mining status accurately reflects started workers")
            sys.exit(0)
    except Exception:
        time.sleep(0.1)
print("FAIL: timed out waiting for case 3", file=sys.stderr)
sys.exit(2)
PY
