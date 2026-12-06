#!/usr/bin/env bash
set -euo pipefail
cd -- "$(dirname "$0")/../.."
temp=$(mktemp -d)
trap 'rm -rf "$temp"' EXIT
cc_opts=(-std=gnu11 -O2 -pthread -I clang)
"${CC:-cc}" "${cc_opts[@]}" -DKIND_POST_STATE_V1 examples/post-state-v1/fixture.c -lm -o "$temp/fixture"
"$temp/fixture" paid | grep -E '^(A1|return_paid)'
"$temp/fixture" | grep -E '^(A1|B2|B3|B5|return_failed|proof|wrong_root|book_root)'
if [[ -n "${BEND:-}" ]]; then
  "${CC:-cc}" "${cc_opts[@]}" examples/post-state-v1/vector.c -lm -o "$temp/vector"
  "$temp/vector" >"$temp/c"
  "$BEND" examples/post-state-v1/Vector.bend >"$temp/bend"
  diff -u "$temp/c" "$temp/bend"
  echo "C/Bend account tree digest and kept/new parity"
fi
