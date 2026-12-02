#!/usr/bin/env bash
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
cd "$here/../../kernel"
alr exec -- gnatprove -P "$here/block_ring_layout.gpr" \
    -u cubit-block_ring_layout.adb --level=2 -j2 --checks-as-errors=on --report=fail
echo "block-ring-layout: proof OK"
