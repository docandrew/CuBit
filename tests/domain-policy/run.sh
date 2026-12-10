#!/usr/bin/env bash
#  Hosted tests and SPARK level-2 proofs for Domain_Policy (DP-1, DP-2)
#  and Clipboard_Domain_Policy (CP-1). Run in the Nix dev shell.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
cd "$here/../../kernel"
alr exec -- gprbuild -p -q -P "$here/domain_policy_tests.gpr"
"$here/build/main"
if [[ ${1:-} == --prove ]]; then
    alr exec -- gnatprove -P "$here/domain_policy_tests.gpr" \
        -u ccl-service_roles.adb -u ccl-setting_codecs-trust_policy.adb \
        -u domain_policy.adb -u domain_registry.adb -u zone_config.adb \
        -u clipboard_domain_policy.adb -u desktop_seat_policy.adb \
        -u file_picker_policy.adb \
        --level=2 -j2 --checks-as-errors=on --report=fail
    grep -E "^(Summary|Total|Run-time|Assertions|Functional)" \
        "$here/build/gnatprove/gnatprove.out" || true
fi
