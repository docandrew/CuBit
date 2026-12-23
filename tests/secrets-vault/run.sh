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
    tls_login_loan.ads tls_login_loan.adb \
    login_loan_attestation.ads login_loan_attestation.adb \
    login_helper_auth_codec.ads login_helper_auth_codec.adb \
    imap_login_protocol.ads imap_login_protocol.adb \
    smtp_login_protocol.ads smtp_login_protocol.adb \
    http_auth_protocol.ads http_auth_protocol.adb \
    ssh_sign_protocol.ads ssh_sign_protocol.adb \
    wifi_secret_names.ads wifi_secret_names.adb \
    cubit-interface_declarations.ads cubit-interface_declarations.adb \
    tpm2_protocol.ads tpm2_protocol.adb \
    tpm2_session_crypto.ads tpm2_session_crypto.adb \
    tpm2_policy_authorize.ads tpm2_policy_authorize.adb \
    tpm2_policy_authorize-ecdsa.ads tpm2_policy_authorize-ecdsa.adb \
    piv.ads piv.adb \
    piv-mgmt_crypto.ads piv-mgmt_crypto.adb)
fi
