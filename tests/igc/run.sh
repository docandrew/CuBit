#!/usr/bin/env bash
# Hosted tests and SPARK Level 2 proofs for igc.drv's pure-SPARK core.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
src="$here/build/source"
mkdir -p "$src"
cp "$root/userspace/services/igc/spark/igc_hw.ads" \
   "$root/userspace/services/igc/spark/igc_hw.adb" \
   "$src/"
cd "$root/kernel"
alr exec -- gprbuild -p -q -P "$here/igc_tests.gpr"
"$here/build/igc_tests"
if [[ ${1:-} == --prove ]]; then
    alr exec -- gnatprove -P "$here/igc_tests.gpr" -j2 -u igc_hw.adb
fi
