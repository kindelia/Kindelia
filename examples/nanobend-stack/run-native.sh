#!/usr/bin/env bash
set -euo pipefail

# Run on a native Linux host or VM. This cannot attest absence of emulation.
expected=${1:?usage: run-native.sh x86_64|aarch64 /path/to/upstream [upstream-ref]}
repo=${2:?path to git checkout of original Kindelia}
default=aaab3885fac667a4f2606f9607d361f1d379633d
ref=${3:-$default}
here="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"

case "$expected" in x86_64|aarch64) ;; *) exit 2 ;; esac
test "$(uname -s)" = Linux
test "$(uname -m)" = "$expected"
test "$(python3 -I -c 'import platform; print(platform.machine())')" = "$expected"

commit=$(git -C "$repo" rev-parse --verify --end-of-options "$ref^{commit}")
blob=$(git -C "$repo" rev-parse --verify "$commit:clang/nanobend.c")
printf 'commit=%s\nblob=%s\n' "$commit" "$blob"
uname -srm
cc --version
python3 --version
tmp="$(mktemp -d)"
trap 'rm -rf -- "$tmp"' EXIT
git -C "$repo" show "$commit:clang/nanobend.c" > "$tmp/nanobend.c"
if [[ "$commit" == "$default" ]]; then
  python3 -I -B "$here/check_emitter.py" "$tmp/nanobend.c"
else
  python3 -I -B "$here/check_emitter.py" "$tmp/nanobend.c" "$blob"
fi
