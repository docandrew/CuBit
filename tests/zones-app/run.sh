#!/usr/bin/env bash
#  Hosted tests (Zones_Model + Zones_View Layout_Healthy) and SPARK level-2 proofs.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
cd "$here/../../kernel"
alr exec -- gprbuild -p -q -P "$here/zones_model_tests.gpr"
"$here/build/main"

# Copy minimal runtime units needed for hosted UI view tests
mkdir -p "$here/build/source"
for unit in cubit.ads cubit-locale.ads cubit-locale.adb; do
    cmp -s "$root/userspace/runtime/gnat/$unit" "$here/build/source/$unit" ||
        cp "$root/userspace/runtime/gnat/$unit" "$here/build/source/"
done
make -C "$root/userspace/rust" fonts-host >/dev/null
alr exec -- gprbuild -p -q -j8 -P "$here/zones_view_tests.gpr"
"$here/build/zones_view_tests"

if [[ ${1:-} == --prove ]]; then
    alr exec -- gnatprove -P "$here/zones_model_tests.gpr" \
        -u zones_model.adb \
        --level=2 -j2 --checks-as-errors=on --report=fail
    grep -E "^(Summary|Total|Run-time|Assertions|Functional)" \
        "$here/build/gnatprove/gnatprove.out" || true
fi
