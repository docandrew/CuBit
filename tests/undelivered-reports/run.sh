#!/usr/bin/env bash
#  Undelivered_Reports (S2 review LOWs, in S2b): hosted tests; --prove also
#  proves it (level 2). Run in the Nix shell; the proof under systemd-run
#  MemoryMax=24G.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
cd "$here/../../kernel"
alr exec -- gprbuild -p -q -P "$here/reports.gpr"
"$here/build/main"
if [[ ${1:-} == --prove ]]; then
    alr exec -- gnatprove -P "$here/reports.gpr" -u undelivered_reports.adb --level=2 -j2 \
        --checks-as-errors=on --report=fail
fi
