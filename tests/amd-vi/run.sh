#!/usr/bin/env bash
#  Hosted tests and SPARK level 2 proofs for AMD-Vi (ACPI IVRS admission and
#  AMD-Vi DTE / 4-level I/O page-table / command-buffer / event-log codecs).
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
cd "$here/../../kernel"
alr exec -- gprbuild -p -q -P "$here/amd_vi.gpr"
"$here/build/main"
if [[ ${1:-} == --prove ]]; then
    alr exec -- gnatprove -P "$here/amd_vi.gpr" \
        -u firmware_tables-ivrs.adb -u amd_vi_tables.adb \
        --level=2 -j2 --checks-as-errors=on --report=fail \
        2>&1 | tee "$here/build/proof.log"
    if grep -qE "(medium|high|error):" "$here/build/proof.log"; then
        echo "amd-vi: proof FAILED" >&2
        exit 1
    fi
    echo "amd-vi: proof OK"
fi
