#!/usr/bin/env bash
set -euo pipefail
cd -- "$(dirname -- "$0")/../.."
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
"${CC:-cc}" -std=gnu11 -O2 -pthread -DKIND_POST_STATE_V1 -I clang \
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
