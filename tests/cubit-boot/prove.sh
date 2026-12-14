#!/usr/bin/env bash
# BOOT-001.1 hosted unit tests + GNATprove level-2 SPARK proofs for
# ELF2PE.Converter and Boot_Config.
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "$0")/../.." && pwd)"
TEST_GPR="$ROOT_DIR/tests/cubit-boot/test_core.gpr"
cd "$ROOT_DIR/kernel"

echo "=== Running hosted unit tests ==="
alr exec -- gprbuild -p -q -P "$TEST_GPR"
"$ROOT_DIR/tests/cubit-boot/build/test_core"

echo "=== Running GNATprove level 2 (CCL.Scanner + all 16 SPARK boot/trust/TPM2 units) ==="
alr exec -- gnatprove -P "$TEST_GPR" \
    -u ccl-scanner.adb elf2pe-converter.adb boot_config.adb boot_decompress.adb boot_picker_logic.adb boot_policy.adb elf_loader.adb cubit_boot_info.adb cubit_boot_info-reclaim.adb cubit_trust_chains.adb cubit_gatekeeper_policy.adb boot_signature.adb boot_state.adb firmware_tables-tpm2.adb tpm2_protocol.adb tpm2_policy_authorize.adb \
    --mode=all --level=2 --timeout=15 --report=all --checks-as-errors=on -j4
cat "$ROOT_DIR/tests/cubit-boot/build/gnatprove/gnatprove.out"
echo "BOOT-001 SPARK PROOFS: PASS"
