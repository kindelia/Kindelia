#!/usr/bin/env bash
set -euo pipefail

# Run on a native Linux host or VM. This cannot attest absence of emulation.
expected=${1:?usage: run-native.sh x86_64|aarch64 /path/to/upstream}
repo=${2:?path to git checkout of original Kindelia}
commit=f89f979df146494a4e1cc1b2b8ec164ebb366bae
here="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"

case "$expected" in x86_64|aarch64) ;; *) exit 2 ;; esac
test "$(uname -s)" = Linux
test "$(uname -m)" = "$expected"
test "$(python3 -I -c 'import platform; print(platform.machine())')" = "$expected"

echo "commit=$commit"
uname -srm
cc --version
python3 --version
tmp="$(mktemp -d)"
trap 'rm -rf -- "$tmp"' EXIT
git -C "$repo" show "$commit:clang/nanobend.c" > "$tmp/nanobend.c"
python3 -I -B "$here/check_emitter.py" "$tmp/nanobend.c"
