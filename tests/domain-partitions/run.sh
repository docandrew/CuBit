#!/usr/bin/env bash
#  Hosted tests and SPARK level-2 proofs for Domain_Partitions,
#  Broker_Domains, and Domain_Control_ABI codecs (CTX-001).
#  Run in the Nix dev shell.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
cd "$here/../../kernel"
alr exec -- gprbuild -p -q -P "$here/domain_partitions_tests.gpr"
"$here/build/main"
if [[ ${1:-} == --prove ]]; then
    alr exec -- gnatprove -P "$here/domain_partitions_tests.gpr" \
        -u test_partitions.ads test_broker_domains.ads domain_control_abi.ads \
        --level=2 -j2 --checks-as-errors=on --report=fail
    grep -E "^(Summary|Total|Run-time|Assertions|Functional)" \
        "$here/build/gnatprove/gnatprove.out" || true
fi
