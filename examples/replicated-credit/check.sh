#!/usr/bin/env bash
set -euo pipefail
cd -- "$(dirname "$0")/../.."
: "${BEND:?Set BEND to a Bend 2.0.40 executable}"
BEND=$(realpath "$(command -v "$BEND")")
export BEND
temp=$(mktemp -d)
trap 'rm -rf "$temp"' EXIT
export CREDIT_FIXTURE="$temp/credit"
export BEND_CREDIT_CLIENT="$temp/examples/replicated-credit/Client.bend"
mkdir -p "$(dirname "$BEND_CREDIT_CLIENT")"
cp -R bend "$temp/"
cp examples/post-state-v1/profile.bend "$temp/bend/profile.bend"
cp examples/Settle.bend "$temp/examples/"
cp examples/replicated-credit/Client.bend "$BEND_CREDIT_CLIENT"
"${CC:-cc}" -O2 -std=gnu11 -pthread -DKIND_POST_STATE_V1 -I clang examples/replicated-credit/credit.c -lm -o "$CREDIT_FIXTURE"
python3 "$PWD/examples/replicated-credit/run.py"
