#!/usr/bin/env bash
# Hosted unit tests and SPARK level-2 proofs for secrets.app's Secrets_Model.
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
(cd "$here/../../kernel" && alr exec -- gprbuild -q -p -P "$here/secrets_model_tests.gpr")
"$here/build/main"

if [ "$prove" -eq 1 ]; then
  (cd "$here/../../kernel" && alr exec -- gnatprove -P "$here/secrets_model_tests.gpr" \
    --level=2 --prover=cvc5,z3 --timeout=15 --steps=0 -j0 \
    --no-subprojects -u secrets_model.ads secrets_model.adb)
fi
