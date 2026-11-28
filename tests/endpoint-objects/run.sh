#!/usr/bin/env bash
#  Endpoint_Objects (IPC revision 2, S2b): hosted tests; --prove also proves
#  it (level 2). Run in the Nix shell; the proof under systemd-run
#  MemoryMax=24G.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
cd "$here/../../kernel"
alr exec -- gprbuild -p -q -P "$here/objects.gpr"
"$here/build/main"
if [[ ${1:-} == --prove ]]; then
    alr exec -- gnatprove -P "$here/objects.gpr" -u endpoint_objects.adb --level=2 -j2 \
        --checks-as-errors=on --report=fail
fi
