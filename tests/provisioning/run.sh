#!/usr/bin/env bash
# BOOT-001.4 Converger provisioning tests, GNATprove level-2 SPARK proofs
# (Disk_Policy + Node_Enrollment + Provisioning_Codec), and end-to-end
# cubit-enroll CLI workflow verification.
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "$0")/../.." && pwd)"
TEST_GPR="$ROOT_DIR/tests/provisioning/provisioning_tests.gpr"
ENROLL_GPR="$ROOT_DIR/tools/cubit-enroll/cubit_enroll.gpr"
ENROLL_BIN="$ROOT_DIR/tools/cubit-enroll/build/cubit-enroll"

cd "$ROOT_DIR/kernel"

echo "=== Running BOOT-001.4 provisioning hosted unit tests ==="
alr exec -- gprbuild -p -q -P "$TEST_GPR"
"$ROOT_DIR/tests/provisioning/build/test_provisioning"

echo "=== Running GNATprove level 2 (CCL.Scanner + Disk_Policy + Node_Enrollment + Provisioning_Codec) ==="
alr exec -- gnatprove -P "$TEST_GPR" \
    -u ccl-scanner.adb disk_policy.adb node_enrollment.adb provisioning_codec.adb \
    --mode=all --level=2 --report=all --checks-as-errors=on -j4
cat "$ROOT_DIR/tests/provisioning/build/gnatprove/gnatprove.out"

echo "=== Building and testing cubit-enroll CLI (SPARKTLSCrypto Ed25519 + SHA-256) ==="
alr exec -- gprbuild -p -q -P "$ENROLL_GPR"

WORK="$(mktemp -d "${TMPDIR:-/tmp}/cubit-enroll-test.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT

"$ENROLL_BIN" keygen "$WORK/fleet"
test -s "$WORK/fleet.pub"
test -s "$WORK/fleet.key"

cat > "$WORK/policy.ccl" <<'EOF'
(disk-policy v1
  (system
    (bus nvme ufs virtio sata)
    (min-gib 32)
    (allow-removable false)
    (prefer fastest)
    (esp-mib 512)))
EOF

cat > "$WORK/ideapad-hello.ccl" <<'EOF'
(node-hello v1
  (hardware-id "a1b2c3d4e5f60718293a4b5c6d7e8f90a1b2c3d4e5f60718293a4b5c6d7e8f90")
  (tpm2-ek "deadbeef0123456789abcdef0123456789abcdef0123456789abcdefdeadbeef")
  (tpm2-quote true)
  (secure-boot true)
  (disk (number 0) (bus usb) (state blank) (removable true)  (block-bytes 512)  (blocks 67108864) (model "USB Installer") (serial "USB-01"))
  (disk (number 1) (bus ufs) (state blank) (removable false) (block-bytes 4096) (blocks 33554432) (model "WD UFS 128G")   (serial "UFS-IDEA-01")))
EOF

"$ENROLL_BIN" sas "a1b2c3d4e5f60718293a4b5c6d7e8f90a1b2c3d4e5f60718293a4b5c6d7e8f90" "$WORK/fleet.pub"
"$ENROLL_BIN" resolve "$WORK/policy.ccl" "$WORK/ideapad-hello.ccl" | tee "$WORK/resolve.out"
grep -qF 'serial="UFS-IDEA-01"' "$WORK/resolve.out"

"$ENROLL_BIN" issue-claim "$WORK/fleet.key" "$WORK/policy.ccl" "$WORK/ideapad-hello.ccl" \
    1 "https://storehouse.lan/cubit" "$WORK/claim.ccl" "$WORK/claim.sig"

# Positive verify-claim
"$ENROLL_BIN" verify-claim "$WORK/fleet.pub" "$WORK/claim.ccl" "$WORK/claim.sig" "$WORK/ideapad-hello.ccl" 0 | tee "$WORK/verify.out"
grep -qF "claim-verdict=admitted" "$WORK/verify.out"

# Negative: epoch replay refused
if "$ENROLL_BIN" verify-claim "$WORK/fleet.pub" "$WORK/claim.ccl" "$WORK/claim.sig" "$WORK/ideapad-hello.ccl" 1 >/dev/null 2>&1; then
    echo "FAIL: epoch replay was not refused!" >&2
    exit 1
fi

# Negative: 1-byte tampered claim refused
sed 's/storehouse.lan/storehouse.bad/' "$WORK/claim.ccl" > "$WORK/claim-tampered.ccl"
if "$ENROLL_BIN" verify-claim "$WORK/fleet.pub" "$WORK/claim-tampered.ccl" "$WORK/claim.sig" "$WORK/ideapad-hello.ccl" 0 >/dev/null 2>&1; then
    echo "FAIL: tampered claim was not refused!" >&2
    exit 1
fi

echo "BOOT-001.4 PROVISIONING SPARK PROOFS & CUBIT-ENROLL E2E: PASS"
