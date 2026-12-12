#!/bin/sh
# node.sh KIN node ARGS..: starts the Bend node KIN (built from this
# directory) with its network's blocks file, DIR/START.LEVEL/blocks (--dir
# and --net among ARGS), locked for the node's life, as the C's node locks
# it itself (flock): a second node of either client on that directory is
# refused (exit 75) before it writes a byte. The lock is the system's tool's
# on descriptor 9, which the node inherits by exec: the system drops it when
# the node ends, by kill -9 too. The Bend binary started bare takes no lock.
kin=$1; shift
dir=; net=; prev=
for a in "$@"; do
  case $prev in --dir) dir=$a ;; --net) net=$a ;; esac
  prev=$a
done
[ -n "$dir" ] && [ -n "$net" ] || { echo "node.sh: give --dir and --net" >&2; exit 64; }
files="$dir/$(printf %s "$net" | tr : .)"
mkdir -p "$files" && exec 9>>"$files/blocks" || exit 73
if [ "$(uname)" = Darwin ]; then lockf -t 0 9; else flock -n 9; fi || { echo "another node runs on this directory" >&2; exit 75; }
exec "$kin" "$@"
