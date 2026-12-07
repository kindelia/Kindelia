#!/usr/bin/env bash
# Opt-in slow test: no networking, no changes to the node or its defaults.
set -euo pipefail
cd -- "$(dirname -- "$0")/../.."
example=examples/post-state-v1
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
"${CC:-cc}" -std=gnu11 -O2 -pthread -DKIND_POST_STATE_V1 -I clang \
  "$example/retention-cells.c" -lm -o "$tmp/hold"
contract=$example/retention-cells.nb
mkdir "$tmp/heavy" "$tmp/alt"
"$tmp/hold" build "$tmp/heavy" "$contract" 1200 | tee "$tmp/heavy.log"
h=$(sed -n 's/^crossed height=//p' "$tmp/heavy.log")
test "$h" -gt 129
"$tmp/hold" alt "$tmp/alt" "$contract" "$((h+1))"

# Copy complete on-disk records (including their cached transaction keys).
copy_prefix() {
  python3 - "$@" <<'PY'
import struct
import sys

src, dst, last = sys.argv[1:]
with open(src, "rb") as f, open(dst, "wb") as out:
    for _ in range(int(last) + 1):
        header = f.read(8)
        size, = struct.unpack("<Q", header)
        block = f.read(size)
        assert len(block) == size and size >= 120
        tx_count, = struct.unpack_from("<Q", block, 112)
        keys = f.read(32 * tx_count)
        assert len(keys) == 32 * tx_count
        out.write(header + block + keys)
PY
}

for scenario in retained expired; do
  if [[ "$scenario" == retained ]]; then
    incumbent=$((h-1)); kept=1
  else
    incumbent=$h; kept=0
  fi
  final=$((incumbent+1))
  printf 'case=%s incumbent=%s expected_tip=%s\n' "$scenario" "$incumbent" "$final"
  mkdir "$tmp/expected" "$tmp/test"
  copy_prefix "$tmp/alt/blocks" "$tmp/expected/blocks" "$final"
  copy_prefix "$tmp/heavy/blocks" "$tmp/test/blocks" "$incumbent"
  "$tmp/hold" restart "$tmp/expected" | tee "$tmp/expected.log"
  "$tmp/hold" fork "$tmp/test" "$tmp/alt/blocks" "$incumbent" "$kept" | tee "$tmp/live.log"
  "$tmp/hold" restart "$tmp/test" | tee "$tmp/restart.log"
  for outcome in live restart; do
    diff -u <(grep '^final ' "$tmp/expected.log") <(grep '^final ' "$tmp/$outcome.log")
  done
  rm -rf -- "$tmp/expected" "$tmp/test"
done
echo HOLD_BOUNDARY_ALL_PASS
