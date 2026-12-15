#!/usr/bin/env bash
# Hosted tests and SPARK level-2 proofs for shared/handoff
# (CuBit_Kernel_State_ABI & Kernel_Upgrade_State). Run in the Nix shell.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
cd "$here/../../kernel"
alr exec -- gprbuild -p -q -P "$here/kernel_handoff_tests.gpr"
"$here/build/main"
if [[ ${1:-} == --prove ]]; then
    alr exec -- gnatprove -P "$here/kernel_handoff_tests.gpr" \
      -u cubit_kernel_state_abi.adb -u kernel_identity_abi.adb \
      -u kernel_signature_abi.adb -u kernel_upgrade_state.adb \
      --level=2 -j2 --checks-as-errors=on --report=fail
fi
