#!/usr/bin/env bash
# BOOT-001.7 Install_Wizard_Model hosted unit tests and GNATprove level-2 SPARK proofs.
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "$0")/../.." && pwd)"
TEST_GPR="$ROOT_DIR/tests/install-wizard/install_wizard_tests.gpr"

cd "$ROOT_DIR/kernel"

echo "=== Running BOOT-001.7 Install_Wizard_Model hosted unit tests ==="
alr exec -- gprbuild -p -q -P "$TEST_GPR"
"$ROOT_DIR/tests/install-wizard/build/test_install_wizard"

echo "=== Running GNATprove level 2 (Install_Wizard_Model) ==="
alr exec -- gnatprove -P "$TEST_GPR" \
    -u install_wizard_model.adb \
    --mode=all --level=2 --report=all --checks-as-errors=on -j4
cat "$ROOT_DIR/tests/install-wizard/build/gnatprove/gnatprove.out"

echo "BOOT-001.7 INSTALL WIZARD SPARK PROOFS & UNIT TESTS: PASS"
