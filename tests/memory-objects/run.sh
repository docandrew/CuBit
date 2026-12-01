#!/usr/bin/env bash
#  Hosted tests for Memory_Objects (IPC revision 2, S3a; S3A-DESIGN.md);
#  --prove also runs gnatprove at level 2. Run in the Nix shell; run the
#  proof under systemd-run --user --scope -p MemoryMax=24G.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
cd "$here/../../kernel"
alr exec -- gprbuild -p -q -P "$here/objects.gpr"
"${OBJECTS_OBJ:-$here/build}/main"
if [[ ${1:-} == --prove ]]; then
    alr exec -- gnatprove -P "$here/objects.gpr" -u memory_objects.adb -u test_in_place.ads -u memory_object_windows.ads \
        --level=2 -j2 --checks-as-errors=on --report=fail
    sed -n '1,30p' "${OBJECTS_OBJ:-$here/build}/gnatprove/gnatprove.out"
fi
