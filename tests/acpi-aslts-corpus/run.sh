#!/usr/bin/env bash
# Builds the hosted CuBit runner and scores the pinned ASLTS corpus on
# CuBit and on acpiexec built from the same pinned ACPICA tree.
#
# Usage: run.sh UPSTREAM_TREE ACPIEXEC OUTPUT_DIRECTORY [run.py options]
set -euo pipefail

here=$(cd -- "$(dirname -- "$0")" && pwd)
: "${TMPDIR:?export TMPDIR=/home/doc/cubit-build-tmp before nix develop}"

if [[ $# -lt 3 ]]; then
    echo "Usage: $0 UPSTREAM_TREE ACPIEXEC OUTPUT_DIRECTORY [run.py options]" >&2
    exit 2
fi

upstream=$1
acpiexec=$2
output=$3
shift 3

mkdir -p -- "$output"
output=$(cd -- "$output" && pwd)

runner=$(python3 "$here/build.py" --output "$output/build")
iasl=$(python3 -c 'import json, sys; print(json.load(open(sys.argv[1]))["tools"]["iasl"]["path"])' "$here/sources.json")

exec python3 "$here/run.py" --upstream "$upstream" --acpiexec "$acpiexec" --output "$output" \
    --runner "$runner" --iasl "$iasl" "$@"
