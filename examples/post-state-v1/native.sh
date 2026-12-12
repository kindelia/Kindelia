#!/usr/bin/env bash
set -euo pipefail
cd -- "$(dirname -- "$0")/../.."
: "${BEND:?Set BEND to the Bend 2.0.40 executable}"
bend_bin=$(realpath "$(command -v "$BEND")")
repo=$PWD
p=examples/post-state-v1
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
mkdir -p "$tmp/runner/$p" "$tmp/full"
cp -R bend "$tmp/runner/bend"
cp "$p/profile.bend" "$tmp/runner/bend/profile.bend"
cp "$p/"{Matched,NativeScale}.bend "$tmp/runner/$p/"
read -r -a native_cc <<< "${NATIVE_CC:-clang}"
for case in Matched NativeScale; do
  "$bend_bin" "$tmp/runner/$p/$case.bend" -o "$tmp/$case.c"
  "${native_cc[@]}" -O2 -w "$tmp/$case.c" -o "$tmp/$case"
done
for name in matched matched-full native-scale; do
  "${CC:-cc}" -std=gnu11 -O2 -pthread -DKIND_POST_STATE_V1 -I clang "$p/$name.c" -lm -o "$tmp/$name"
done
"$tmp/matched-full" "$tmp/full" "$repo/$p/matched-payments.nb"
printf 'case,run,index,bytes,transactions,C_ms,Bend_native_ms\n'
for ((i=1; i<=${RUNS:-3}; i++)); do
  "$tmp/matched" "$tmp/full/blocks" > "$tmp/c"
  (cd "$tmp/full" && "$tmp/Matched") > "$tmp/b"
  diff -u <(grep '^trace ' "$tmp/c") <(grep '^trace ' "$tmp/b") >&2
  paste <(awk '$1=="shape"{ print $2 "," $3 }' "$tmp/c") \
        <(awk '$1=="ms"{print $2}' "$tmp/c") \
        <(awk '$1=="ms"{print $2}' "$tmp/b") |
    awk -F '\t' -v r="$i" '{ print "admission," r "," NR "," $1 "," $2 "," $3 }'
  "$tmp/native-scale" > "$tmp/c"
  "$tmp/NativeScale" > "$tmp/b"
  diff -u <(grep '^root ' "$tmp/c") <(grep '^root ' "$tmp/b") >&2
  paste <(awk '$1=="root"{print $2}' "$tmp/c") \
        <(awk '$1=="ms"{print $2}' "$tmp/c") \
        <(awk '$1=="ms"{print $2}' "$tmp/b") |
    awk -F '\t' -v r="$i" '{ print "cold_tree," r "," $1 ",,," $2 "," $3 }'
done
