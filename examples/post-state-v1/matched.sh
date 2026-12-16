#!/usr/bin/env bash
set -euo pipefail
cd -- "$(dirname -- "$0")/../.."
: "${BEND:?Set BEND to the Bend 2.0.40 runner}"
temp=$(mktemp -d)
trap 'rm -rf "$temp"' EXIT
bend_bin=$(realpath "$(command -v "$BEND")")
repo=$PWD
p=examples/post-state-v1
mkdir -p "$temp"/{small,full,runner/$p}
cp -R bend "$temp/runner/bend"
cp "$p/profile.bend" "$temp/runner/bend/profile.bend"
cp examples/Settle.bend "$temp/runner/examples/"
cp "$p/Matched.bend" "$temp/runner/$p/"
for name in fixture matched matched-full; do
  "${CC:-cc}" -std=gnu11 -O2 -pthread -DKIND_POST_STATE_V1 -I clang "$p/$name.c" -lm -o "$temp/$name"
done
"$temp/fixture" parity "$temp/small" >"$temp/source.log"
"$temp/matched-full" "$temp/full" "$repo/$p/matched-payments.nb"
printf 'case,run,index,bytes,transactions,bad,C_ms,Bend_CLI_ms\n'
for kind in small full; do
  case $kind in
    small) n=${SMALL_RUNS:-5};;
    full) n=${FULL_RUNS:-3};;
  esac
  for ((i=1; i<=n; i++)); do
    "$temp/matched" "$temp/$kind/blocks" >"$temp/c.log"
    (cd "$temp/$kind" && "$bend_bin" "$temp/runner/$p/Matched.bend") >"$temp/bend.log"
    diff -u <(grep '^trace ' "$temp/c.log") <(grep '^trace ' "$temp/bend.log")
    paste <(awk '$1=="shape"{print $2 "," $3}' "$temp/c.log") \
          <(awk '$1=="trace"{print $4}' "$temp/c.log") \
          <(awk '$1=="ms"{print $2}' "$temp/c.log") \
          <(awk '$1=="ms"{print $2}' "$temp/bend.log") |
      awk -F '\t' -v k="$kind" -v i="$i" '{print k "," i "," NR "," $1 "," $2 "," $3 "," $4}'
  done
done
