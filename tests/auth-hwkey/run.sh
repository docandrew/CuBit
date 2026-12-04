#!/usr/bin/env bash
#  Hosted tests and SPARK proofs for PIV, PIV.CCID, Auth_TOTP, HWKey_Policy,
#  and USB CCID configuration/role decoding (Slice C). Run in the Nix dev shell.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
cd "$here/../../kernel"
alr exec -- gprbuild -p -q -P "$here/auth_hwkey_tests.gpr"
"$here/build/main"
if [[ ${1:-} == --prove ]]; then
    alr exec -- gnatprove -P "$here/auth_hwkey_tests.gpr" \
        -u auth_totp.adb -u hwkey_policy.adb -u agent_consent_policy.adb \
        -u piv.adb -u piv-ccid.adb \
        -u usb_configurations.adb -u usb_device_roles.ads \
        --level=2 -j2 --checks-as-errors=on --report=fail
    grep -E "^(Summary|Total|Run-time|Assertions|Functional)" \
        "$here/build/gnatprove/gnatprove.out" || true
fi
