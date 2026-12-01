#!/usr/bin/env bash
#  receive-right move model (IPC revision 2, S2b): every interleaving enumerated (hosted),
#  the broken variants required to fail, and with --prove the level-2
#  proof. Run in the Nix shell; the proof under systemd-run MemoryMax=24G.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
cd "$here/../../kernel"
alr exec -- gprbuild -p -q -P "$here/model.gpr"
"$here/build/main"
if [[ ${1:-} == --prove ]]; then
    alr exec -- gnatprove -P "$here/model.gpr" -u receive_move.adb --level=2 -j2 \
        --checks-as-errors=on --report=fail
fi
