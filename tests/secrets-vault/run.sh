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
    --level=2 --prover=cvc5,z3 --timeout=15 --steps=0 -j0 \
    --no-subprojects -u secrets_vault.ads secrets_vault.adb)
fi
