#!/usr/bin/env bash
#  Rev 2b created-endpoint models (IPC cutover E1): exhaustive interleaving
#  enumeration (hosted) requiring every broken variant to fail, and with
#  --prove the SPARK Level 2 proof of both models.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
cd "$here/../../kernel"
alr exec -- gprbuild -p -q -P "$here/model.gpr"
"$here/build/main"
if [[ ${1:-} == --prove ]]; then
    alr exec -- gnatprove -P "$here/model.gpr" -u created_meet.adb saved_reply_timer.adb \
        --level=2 -j2 --checks-as-errors=on --report=fail
fi
