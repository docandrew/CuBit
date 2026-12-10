#!/usr/bin/env bash
#  Hosted tests and SPARK level-2 proofs for Zones_Model (CTX-002.3 Slice 1).
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
cd "$here/../../kernel"
alr exec -- gprbuild -p -q -P "$here/zones_model_tests.gpr"
"$here/build/main"
if [[ ${1:-} == --prove ]]; then
    alr exec -- gnatprove -P "$here/zones_model_tests.gpr" \
        -u zones_model.adb \
        --level=2 -j2 --checks-as-errors=on --report=fail
    grep -E "^(Summary|Total|Run-time|Assertions|Functional)" \
        "$here/build/gnatprove/gnatprove.out" || true
fi
