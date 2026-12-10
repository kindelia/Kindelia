#!/usr/bin/env bash
# Repro for issue #291: kindelia get exits successfully after receiving a truncated HTTP response.
# Local run: bash tests/repro/291.sh [clang_dir]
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

# Local HTTP fixture serving complete, partial (10/13), and empty (0/13) bodies with Content-Length: 13.
python3 - "$PORT" <<'PY' &
import sys, socket

port = int(sys.argv[1])
srv = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
srv.bind(("127.0.0.1", port))
srv.listen(16)

hdr = (
    b"HTTP/1.1 200 OK\r\n"
    b"Content-Type: application/json; charset=utf-8\r\n"
    b"Content-Length: 13\r\n"
    b"Connection: close\r\n\r\n"
)

for _ in range(10):
    conn, _ = srv.accept()
    data = conn.recv(4096)
    first = data.split(b"\r\n", 1)[0].decode("ascii", "replace")
    if " /complete " in first:
        conn.sendall(hdr + b'{"height":42}')
    elif " /partial " in first:
        conn.sendall(hdr + b'{"height":')
    elif " /empty " in first:
        conn.sendall(hdr)
    else:
        conn.sendall(b"HTTP/1.1 404 Not Found\r\nContent-Length: 0\r\nConnection: close\r\n\r\n")
    conn.close()
srv.close()
PY
PID=$!

# Wait until fixture accepts connections.
python3 - "$PORT" <<'PY'
import sys, time, socket
port = int(sys.argv[1])
for _ in range(50):
    try:
        s = socket.create_connection(("127.0.0.1", port), timeout=0.5)
        s.sendall(b"GET /ping HTTP/1.1\r\n\r\n")
        s.recv(1024)
        s.close()
        sys.exit(0)
    except Exception:
        time.sleep(0.05)
sys.exit(2)
PY

# 1. Complete 13/13 body must exit 0 and print {"height":42}.
OUT="$("$TMP/kindelia" get /complete --node "127.0.0.1:$PORT")"
if [ "$OUT" != '{"height":42}' ]; then
  echo "FAIL: complete body mismatch: got '$OUT'" >&2
  exit 1
fi
echo "  OK   /complete (13/13) -> exit 0, output='$OUT'"

# 2. Partial 10/13 body must exit non-zero.
if OUT="$("$TMP/kindelia" get /partial --node "127.0.0.1:$PORT" 2>"$TMP/err1.log")"; then
  echo "FAIL: /partial (10/13) exited 0 with output='$OUT'" >&2
  exit 1
fi
echo "  OK   /partial  (10/13) -> non-zero exit: $(cat "$TMP/err1.log")"

# 3. Empty 0/13 body must exit non-zero.
if OUT="$("$TMP/kindelia" get /empty --node "127.0.0.1:$PORT" 2>"$TMP/err2.log")"; then
  echo "FAIL: /empty (0/13) exited 0 with output='$OUT'" >&2
  exit 1
fi
echo "  OK   /empty    (0/13)  -> non-zero exit: $(cat "$TMP/err2.log")"

echo "PASS: kindelia get rejects truncated HTTP responses"
