#!/bin/bash
# Endpoints (IPC revision 2, S2): hosted tests, or with --prove the level-2
# proof of Endpoint_Lists and Endpoints. Run inside the Nix shell; run the
# proof under systemd-run --user --scope -p MemoryMax=24G.
set -eu
here=$(cd "$(dirname "$0")" && pwd)
cd "$here/../../kernel"
if [ "${1:-}" = --prove ]; then
    alr exec -- gnatprove -P ../tests/endpoints/endpoints_tests.gpr -u endpoint_lists.adb -u endpoints.adb \
        --level=2 -j2 --checks-as-errors=on --report=fail
else
    alr exec -- gprbuild -q -p -P ../tests/endpoints/endpoints_tests.gpr
    "${ENDPOINTS_OBJ:-$here/build}/main"
fi
