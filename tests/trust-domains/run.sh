#!/usr/bin/env bash
#  Hosted tests and SPARK level-2 proofs for Domain_Identities and
#  Trust_Domains (CTX-001). Run in the Nix dev shell.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
cd "$here/../../kernel"
alr exec -- gprbuild -p -q -P "$here/trust_domains_tests.gpr"
"$here/build/main"
if [[ ${1:-} == --prove ]]; then
    alr exec -- gnatprove -P "$here/trust_domains_tests.gpr" \
        -u domain_identities.adb -u trust_domains.adb \
        --level=2 -j2 --checks-as-errors=on --report=fail
    grep -E "^(Summary|Total|Run-time|Assertions|Functional)" \
        "$here/build/gnatprove/gnatprove.out" || true
fi
