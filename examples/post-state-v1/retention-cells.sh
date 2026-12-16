#!/usr/bin/env bash
# Opt-in slow test: no networking, no changes to the node or its defaults.
set -euo pipefail
cd -- "$(dirname -- "$0")/../.."
example=examples/post-state-v1
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
# The HOLD experiment is historical. Current checkpoint coverage is in check.sh.
pin=d706150fed3eb8e085d5100873f861fe137e5200
echo "historical retention implementation: $pin" >&2
git archive "$pin" clang | tar -x -C "$tmp"
"${CC:-cc}" -std=gnu11 -O2 -pthread -DKIND_POST_STATE_V1 -I "$tmp/clang" \
  "$example/retention-cells.c" -lm -o "$tmp/hold"
contract=$example/retention-cells.nb
winner=${WINNER:-light}
case "$winner" in light|heavy) ;; *) echo 'WINNER must be light or heavy.' >&2; exit 2 ;; esac
mkdir "$tmp/heavy" "$tmp/alt"
"$tmp/hold" build "$tmp/heavy" "$contract" 1200 | tee "$tmp/heavy.log"
h=$(sed -n 's/^crossed height=//p' "$tmp/heavy.log")
test "$h" -gt 129
if [[ "$winner" == heavy ]]; then
  # The checked-in C fixture fixes the shared prefix at height 128.
  "$tmp/hold" challenge "$tmp/alt" "$contract" "$((h+1-128))" | tee "$tmp/alt.log"
  scenarios=(expired)
else
  "$tmp/hold" alt "$tmp/alt" "$contract" "$((h+1))"
  scenarios=(retained expired)
fi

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

for scenario in "${scenarios[@]}"; do
  if [[ "$scenario" == retained ]]; then
    incumbent=$((h-1)); kept=1
  else
    incumbent=$h; kept=0
  fi
  final=$((incumbent+1))
  printf 'case=%s incumbent=%s expected_tip=%s\n' "$scenario" "$incumbent" "$final"
  mkdir "$tmp/expected" "$tmp/test"
  copy_prefix "$tmp/heavy/blocks" "$tmp/test/blocks" "$incumbent"
  if [[ "$winner" == heavy ]]; then
    # The challenger was generated, validated, and proved in an independent process.
    grep '^final ' "$tmp/alt.log" > "$tmp/expected.log"
  else
    copy_prefix "$tmp/alt/blocks" "$tmp/expected/blocks" "$final"
    "$tmp/hold" restart "$tmp/expected" | tee "$tmp/expected.log"
  fi
  "$tmp/hold" fork "$tmp/test" "$tmp/alt/blocks" "$incumbent" "$kept" | tee "$tmp/live.log"
  "$tmp/hold" restart "$tmp/test" | tee "$tmp/restart.log"
  expected=$(grep '^final ' "$tmp/expected.log")
  for outcome in live restart; do
    actual=$(grep '^final ' "$tmp/$outcome.log")
    test "$expected" = "$actual"
  done
  if [[ "$winner" == heavy ]]; then
    incumbent_entry=$(awk '/^incumbent final / {print $6}' "$tmp/live.log")
    challenger_entry=$(awk '/^final / {print $5}' "$tmp/expected.log")
    winner_cells=$(awk '/^challenger_cells / {print $2}' "$tmp/alt.log")
    budget=$(awk '/^boundary / {for (i=1; i<=NF; i++) if ($i ~ /^HOLD=/) {sub(/^HOLD=/, "", $i); print $i}}' "$tmp/live.log")
    test "$winner_cells" -gt "$budget"
    test -n "$incumbent_entry"
    test -n "$challenger_entry"
    test "$incumbent_entry" != "$challenger_entry"
  fi
  rm -rf -- "$tmp/expected" "$tmp/test"
done
if [[ "$winner" == heavy ]]; then
  echo HEAVY_WINNER_EXPIRED_PASS
else
  echo HOLD_BOUNDARY_ALL_PASS
fi
