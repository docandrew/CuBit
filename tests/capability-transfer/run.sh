#!/usr/bin/env bash
#  Hosted tests for Capability_Transfer and Capability_Transfer.Moves
#  (IPC-013 H1: handles in messages, moved or copied, all or nothing);
#  --prove also runs gnatprove at level 2. Run in the Nix shell; run the
#  proof under systemd-run --user --scope -p MemoryMax=24G.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
cd "$here/../../kernel"
alr exec -- gprbuild -p -q -P "$here/transfer.gpr"
#  Message_Path runs at kernel geometry with contracts checked: its ghost
#  models of 32768-slot tables need a large stack.
(ulimit -s unlimited 2>/dev/null || ulimit -s 4194304; "${TRANSFER_OBJ:-$here/build}/main")
if [[ ${1:-} == --prove ]]; then
    alr exec -- gnatprove -P "$here/transfer.gpr" \
        -u capability_transfer.adb -u test_transfer.ads -u message_path.adb \
        --level=2 -j2 --checks-as-errors=on --report=fail
    cat "${TRANSFER_OBJ:-$here/build}/gnatprove/gnatprove.out" | sed -n '1,40p'
fi
