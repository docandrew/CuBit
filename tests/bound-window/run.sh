#!/usr/bin/env bash
#  The bound-notification window model (IPC revision 2, S2b): every
#  interleaving enumerated (hosted), and with --prove the level-2 proof.
#  Run in the Nix shell; the proof under systemd-run MemoryMax=24G.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
cd "$here/../../kernel"
alr exec -- gprbuild -p -q -P "$here/window.gpr"
"$here/build/main"
if [[ ${1:-} == --prove ]]; then
    alr exec -- gnatprove -P "$here/window.gpr" -u bound_window.adb --level=2 -j2 \
        --checks-as-errors=on --report=fail
fi
