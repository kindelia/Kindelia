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
cp "$p/SignatureProfile.bend" "$tmp/runner/$p/"
read -r -a native_cc <<< "${NATIVE_CC:-clang}"
"$bend_bin" "$tmp/runner/$p/SignatureProfile.bend" -o "$tmp/profile.c"
test -s "$tmp/profile.c"
"${native_cc[@]}" -O2 -w "$tmp/profile.c" -o "$tmp/profile"
"${CC:-cc}" -std=gnu11 -O2 -pthread -DKIND_POST_STATE_V1 -I clang "$p/matched-full.c" -lm -o "$tmp/matched-full"
"$tmp/matched-full" "$tmp/full" "$repo/$p/matched-payments.nb"
for ((i=1; i<=${RUNS:-3}; i++)); do
  (cd "$tmp/full" && "$tmp/profile")
done
