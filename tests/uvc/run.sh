#!/usr/bin/env bash
# Linux-hosted regression tests & GNATprove Level 2 SPARK proofs for CuBitOS
# USB Video Class (UVC 1.1 / 1.5) core library & xHCI descriptor classifier.
set -euo pipefail
here="$(cd "$(dirname "$0")" && pwd)"
root="$(cd "$here/../.." && pwd)"

prove=0
for arg in "$@"; do
   if [[ "$arg" == "--prove" ]]; then
      prove=1
   fi
done

cd "$root/kernel"
alr exec -- gprbuild -q -p -P "$here/uvc_tests.gpr"
"$here/build/main"

if [[ "$prove" == "1" ]]; then
   echo "Running GNATprove Level 2 (0 unproved VCs, 0 pragma Assume)..."
   alr exec -- gnatprove -P "$here/prove.gpr" \
      --level=2 --report=statistics --checks-as-errors=on -j2
   cat "$here/build/prove/gnatprove/gnatprove.out" | sed -n '/Summary of SPARK/,/^$/p'
fi
