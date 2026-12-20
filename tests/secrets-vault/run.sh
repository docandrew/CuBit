#!/usr/bin/env bash
# Hosted crypto/3-tier tests and SPARK level-2 proofs for Secrets_Vault (CTX-002.2).
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
prove=0
for arg in "$@"; do
  case "$arg" in
    --prove) prove=1 ;;
    *) echo "usage: $0 [--prove]" >&2; exit 2 ;;
  esac
done

mkdir -p "$here/build"
(cd "$here/../../kernel" && alr exec -- gprbuild -q -p -P "$here/secrets_vault_tests.gpr")
"$here/build/main"

if [ "$prove" -eq 1 ]; then
  (cd "$here/../../kernel" && alr exec -- gnatprove -P "$here/secrets_vault_tests.gpr" \
    --level=2 --prover=cvc5,z3 --timeout=15 --steps=0 -j0 --checks-as-errors=on \
    --no-subprojects -u secrets_vault.ads secrets_vault.adb \
    secrets_dispatch_guard.ads secrets_dispatch_guard.adb \
    secrets_ram_shield.ads secrets_ram_shield.adb \
    secrets_identity_policy.ads secrets_identity_policy.adb \
    secrets_cbvt_codec.ads secrets_cbvt_codec.adb \
    secrets_wire_codec.ads secrets_wire_codec.adb \
    secret_egress_splice.ads secret_egress_splice.adb \
    tpm2_protocol.ads tpm2_protocol.adb \
    tpm2_session_crypto.ads tpm2_session_crypto.adb \
    tpm2_policy_authorize.ads tpm2_policy_authorize.adb \
    tpm2_policy_authorize-ecdsa.ads tpm2_policy_authorize-ecdsa.adb)
fi
