#!/usr/bin/env bash
set -euo pipefail
cd -- "$(dirname -- "$0")/../.."
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
# The HOLD experiment is historical. Current checkpoint coverage is in check.sh.
pin=d706150fed3eb8e085d5100873f861fe137e5200
echo "historical retention implementation: $pin" >&2
git archive "$pin" clang | tar -x -C "$tmp"
"${CC:-cc}" -std=gnu11 -O2 -pthread -DKIND_POST_STATE_V1 -I "$tmp/clang" \
  examples/post-state-v1/retention.c -lm -o "$tmp/replay"
for scenario in retained expired; do
  mkdir "$tmp/$scenario-a" "$tmp/$scenario-b"
  "$tmp/replay" build "$tmp/$scenario-b" "$scenario" > "$tmp/expected"
  "$tmp/replay" "$scenario" "$tmp/$scenario-a" "$tmp/$scenario-b/blocks" | tee "$tmp/live"
  "$tmp/replay" restart "$tmp/$scenario-a" | tee "$tmp/restart"
  for mode in live restart; do
    diff -u "$tmp/expected" <(grep '^final ' "$tmp/$mode")
  done
done
