#!/usr/bin/env bash
# Hosted tests and GNATprove level-2 SPARK proofs for HOTSWAP-001.3
# (Service_Handoff_ABI & FS_Handoff_ABI). Run inside nix develop.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
cd "$here/../../kernel"
alr exec -- gprbuild -p -q -P "$here/service_handoff_tests.gpr"
"$here/build/main"
if [[ ${1:-} == --prove ]]; then
    alr exec -- gnatprove -P "$here/service_handoff_tests.gpr" \
      -u service_handoff_abi.adb -u fs_handoff_abi.adb -u desktop_handoff_abi.adb \
      -u secrets_handoff_abi.adb -u net_handoff_abi.adb -u root_handoff_abi.adb \
      -u wifi_handoff_abi.adb \
      --level=2 -j4 --checks-as-errors=on --report=fail
    cat "$here/build/obj/gnatprove/gnatprove.out"
fi
echo "HOTSWAP-001.3 SERVICE HANDOFF ABI & PROOFS: PASS"
