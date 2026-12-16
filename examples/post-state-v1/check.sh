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

if [[ -z "${BEND:-}" ]]; then
  echo 'Operational parity skipped (set BEND to a Bend 2.0.40 binary).'
  exit 0
fi
bend_bin=$(realpath "$(command -v "$BEND")")
repo=$PWD
example=examples/post-state-v1
mkdir -p "$temp/legacy" "$temp/candidate/$example" "$temp/db"
cp -R bend "$temp/candidate/bend"
cp "$example/profile.bend" "$temp/candidate/bend/profile.bend"
cp examples/Settle.bend "$temp/candidate/examples/"
cp "$example/Replay.bend" "$temp/candidate/$example/"
"${CC:-cc}" "${cc_opts[@]}" "$example/legacy.c" -lm -o "$temp/legacy-fixture"
"$temp/legacy-fixture" "$temp/legacy" >"$temp/legacy.c.trace"
(cd "$temp/legacy" && "$bend_bin" "$repo/$example/Replay.bend") >"$temp/legacy.bend.trace"
diff -u "$temp/legacy.c.trace" "$temp/legacy.bend.trace"

"$temp/fixture" parity "$temp/db" >"$temp/live.log"
grep '^trace ' "$temp/live.log" >"$temp/c.trace"
mkdir "$temp/receiver"
"$temp/fixture" follow "$temp/receiver" "$temp/db/blocks" >"$temp/receiver.trace"
"$temp/fixture" follow "$temp/receiver" "$temp/db/blocks" >>"$temp/receiver.trace"
diff -u "$temp/c.trace" "$temp/receiver.trace"
"$temp/fixture" restart "$temp/db" >>"$temp/c.trace"
replay=$temp/candidate/$example/Replay.bend
(cd "$temp/db" && "$bend_bin" "$replay" && "$bend_bin" "$replay" restart) >"$temp/bend.trace"
diff -u "$temp/c.trace" "$temp/bend.trace"
echo 'C/Bend legacy bytes, candidate mining, live admission and restart match.'
awk '$2 == "add" {blocks++; bad += $4} $2 == "restart" {
  printf "%d blocks, %d wrong roots; restart consumed %s bytes, best %s\n", blocks, bad, $3, $6
}' "$temp/c.trace"
"$bend_bin" bend/PROOF.bend --check-only
"$bend_bin" "$temp/candidate/bend/PROOF.bend" --check-only
