#!/usr/bin/env bash
# BOOT-001.3 live QEMU + OVMF security & rollback verification:
#   Case A: Positive SHA-256 verification of kernel + initrd passes
#   Case B: 1-byte tamper of kernel triggers SECURITY REFUSAL (blocks handoff)
#   Case C: Two-boot automatic rollback on a real writable FAT32 ESP:
#             Boot 1: tries pending gen-2 (tries 1 -> 0 persisted to STATE.CCL)
#             Boot 2: detects tries=0 -> automatically rolls back to gen-1!
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "$0")/../.." && pwd)"
WORK="$(mktemp -d "${TMPDIR:-/tmp}/cubit-boot-sec.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT

make -C "$ROOT_DIR/boot" all
EFI_BIN="$ROOT_DIR/boot/build/BOOTX64.EFI"

QEMU_SHARE="$(dirname "$(readlink -f "$(command -v qemu-system-x86_64)")")/../share/qemu"
FIRMWARE="$QEMU_SHARE/edk2-x86_64-code.fd"
ACCEL_ARGS=()
if [ -r /dev/kvm ] && [ -w /dev/kvm ]; then
    ACCEL_ARGS=(-accel kvm)
fi

run_ovmf() {
    local IMG="$1"
    local LOG="$2"
    rm -f "$LOG"
    timeout 30 qemu-system-x86_64 \
        -machine q35 "${ACCEL_ARGS[@]}" -m 512M \
        -display none -no-reboot -serial "file:$LOG" \
        -drive "if=pflash,format=raw,unit=0,readonly=on,file=$FIRMWARE" \
        -drive "file=$IMG,if=none,id=esp,format=raw" \
        -device virtio-blk-pci,drive=esp,bootindex=0 || true
}

# Deterministic synthetic payloads (non-empty) for verification & tamper tests
printf 'CuBit-Kernel-Payload-Gen1-Authentic\n' > "$WORK/kernel1.bin"
printf 'CuBit-Initrd-Payload-Gen1-Authentic\n' > "$WORK/initrd1.bin"
printf 'CuBit-Kernel-Payload-Gen2-Candidate\n' > "$WORK/kernel2.bin"
printf 'CuBit-Initrd-Payload-Gen2-Candidate\n' > "$WORK/initrd2.bin"
# 1-byte tampered copy of kernel1
printf 'CuBit-Kernel-Payload-Gen1-AuthentiX\n' > "$WORK/kernel1-tampered.bin"

K1_HASH="$(sha256sum "$WORK/kernel1.bin" | awk '{print $1}')"
I1_HASH="$(sha256sum "$WORK/initrd1.bin" | awk '{print $1}')"
K2_HASH="$(sha256sum "$WORK/kernel2.bin" | awk '{print $1}')"
I2_HASH="$(sha256sum "$WORK/initrd2.bin" | awk '{print $1}')"

make_esp() {
    local IMG="$1"
    truncate -s 64M "$IMG"
    mformat -i "$IMG" -F -v "CUBITESP" ::
    mmd -i "$IMG" ::/EFI ::/EFI/BOOT ::/EFI/CUBIT ::/BOOT ::/BOOT/GEN1 ::/BOOT/GEN2
    mcopy -i "$IMG" "$EFI_BIN" ::/EFI/BOOT/BOOTX64.EFI
    mcopy -i "$IMG" "$WORK/kernel1.bin" ::/BOOT/GEN1/KERNEL
    mcopy -i "$IMG" "$WORK/initrd1.bin" ::/BOOT/GEN1/INITRD.IMG
    mcopy -i "$IMG" "$WORK/kernel2.bin" ::/BOOT/GEN2/KERNEL
    mcopy -i "$IMG" "$WORK/initrd2.bin" ::/BOOT/GEN2/INITRD.IMG
    {
        printf '%s\n' '(cubit-boot v1'
        printf '%s\n' '  (default 1)'
        printf '%s\n' '  (timeout 0)'
        printf '%s\n' '  (mode self-test)'
        printf '%s\n' '  (require-digests true)'
        printf '%s\n' '  (generation 1'
        printf '%s\n' '    (kernel "\\BOOT\\GEN1\\KERNEL")'
        printf '%s\n' '    (initrd "\\BOOT\\GEN1\\INITRD.IMG")'
        printf '    (kernel-sha256 "%s")\n' "$K1_HASH"
        printf '    (initrd-sha256 "%s")\n' "$I1_HASH"
        printf '%s\n' '    (label "Gen 1 Stable"))'
        printf '%s\n' '  (generation 2'
        printf '%s\n' '    (kernel "\\BOOT\\GEN2\\KERNEL")'
        printf '%s\n' '    (initrd "\\BOOT\\GEN2\\INITRD.IMG")'
        printf '    (kernel-sha256 "%s")\n' "$K2_HASH"
        printf '    (initrd-sha256 "%s")\n' "$I2_HASH"
        printf '%s\n' '    (label "Gen 2 Candidate")))'
    } > "$WORK/BOOT.CCL"
    mcopy -i "$IMG" "$WORK/BOOT.CCL" ::/EFI/CUBIT/BOOT.CCL
}

echo "=== Case A: Authentic SHA-256 verification on OVMF ==="
make_esp "$WORK/esp-good.img"
run_ovmf "$WORK/esp-good.img" "$WORK/case-a.log"
tr -d '\r' < "$WORK/case-a.log"
grep -qaF "cubit-boot: kernel SHA-256 verified OK" "$WORK/case-a.log"
grep -qaF "cubit-boot: initrd SHA-256 verified OK" "$WORK/case-a.log"
grep -qaF "CUBIT-BOOT: VERIFY PASS" "$WORK/case-a.log"

echo "=== Case B: 1-byte tampered kernel refusal on OVMF ==="
cp "$WORK/esp-good.img" "$WORK/esp-tampered.img"
mcopy -o -i "$WORK/esp-tampered.img" "$WORK/kernel1-tampered.bin" ::/BOOT/GEN1/KERNEL
run_ovmf "$WORK/esp-tampered.img" "$WORK/case-b.log"
tr -d '\r' < "$WORK/case-b.log"
grep -qaF "cubit-boot: SECURITY REFUSAL: kernel SHA-256 mismatch" "$WORK/case-b.log"
if grep -qaF "CUBIT-BOOT: VERIFY PASS" "$WORK/case-b.log"; then
    echo "FAIL: tampered kernel was not blocked!" >&2
    exit 1
fi

echo "=== Case C: Two-boot automatic rollback on real writable FAT32 ESP ==="
cp "$WORK/esp-good.img" "$WORK/esp-rollback.img"
cat > "$WORK/STATE.CCL" <<'EOF'
(cubit-boot-state v1
  (current 1)
  (pending 2)
  (tries 1)
  (rolled-back-from 0))
EOF
mcopy -i "$WORK/esp-rollback.img" "$WORK/STATE.CCL" ::/EFI/CUBIT/STATE.CCL

echo "--- Rollback Boot 1 (tries gen-2, decrements tries 1 -> 0 on ESP) ---"
run_ovmf "$WORK/esp-rollback.img" "$WORK/case-c1.log"
tr -d '\r' < "$WORK/case-c1.log"
grep -qaF "cubit-boot: rollback state decision=trying-pending selected=gen-2 tries-left=0" "$WORK/case-c1.log"
grep -qaF "cubit-boot: persisted updated \\EFI\\CUBIT\\STATE.CCL" "$WORK/case-c1.log"
grep -qaF 'label="Gen 2 Candidate"' "$WORK/case-c1.log"

echo "--- Rollback Boot 2 (gen-2 never confirmed -> auto-rolls back to gen-1!) ---"
run_ovmf "$WORK/esp-rollback.img" "$WORK/case-c2.log"
tr -d '\r' < "$WORK/case-c2.log"
grep -qaF "cubit-boot: rollback state decision=rolled-back selected=gen-1 rolled-back-from=gen-2" "$WORK/case-c2.log"
grep -qaF "cubit-boot: persisted updated \\EFI\\CUBIT\\STATE.CCL" "$WORK/case-c2.log"
grep -qaF 'label="Gen 1 Stable"' "$WORK/case-c2.log"
grep -qaF "CUBIT-BOOT: VERIFY PASS" "$WORK/case-c2.log"

echo "=== Persisted STATE.CCL on ESP after rollback ==="
mtype -i "$WORK/esp-rollback.img" ::/EFI/CUBIT/STATE.CCL

echo "=== Case D: Interactive 3D-beveled GOP picker countdown + PROVISION.CCL detection ==="
cp "$WORK/esp-good.img" "$WORK/esp-picker.img"
sed 's/(timeout 0)/(timeout 1)/' "$WORK/BOOT.CCL" > "$WORK/BOOT-PICKER.CCL"
mcopy -o -i "$WORK/esp-picker.img" "$WORK/BOOT-PICKER.CCL" ::/EFI/CUBIT/BOOT.CCL
printf '(cubit-provision v1 (mode discovery))\n' > "$WORK/PROVISION.CCL"
mcopy -i "$WORK/esp-picker.img" "$WORK/PROVISION.CCL" ::/EFI/CUBIT/PROVISION.CCL
run_ovmf "$WORK/esp-picker.img" "$WORK/case-d.log"
tr -d '\r' < "$WORK/case-d.log"
grep -qaF "cubit-boot: provisioning seed detected" "$WORK/case-d.log"
grep -qaF "cubit-boot: picker chose gen-1 mode=self-test" "$WORK/case-d.log"
grep -qaF "CUBIT-BOOT: VERIFY PASS" "$WORK/case-d.log"

echo "=== Case E: Stage-1 Ed25519 BOOT.CCL signature verification & 1-byte tamper refusal ==="
(cd "$ROOT_DIR/kernel" && alr exec -- gprbuild -p -q -P "$ROOT_DIR/tests/cubit-boot/test_core.gpr")
"$ROOT_DIR/tests/cubit-boot/build/test_core" --sign-ed25519 "$WORK/BOOT.CCL" "$WORK/BOOT.PUB" "$WORK/BOOT.SIG"

cp "$WORK/esp-good.img" "$WORK/esp-ed25519-good.img"
mcopy -i "$WORK/esp-ed25519-good.img" "$WORK/BOOT.PUB" ::/EFI/CUBIT/BOOT.PUB
mcopy -i "$WORK/esp-ed25519-good.img" "$WORK/BOOT.SIG" ::/EFI/CUBIT/BOOT.SIG
run_ovmf "$WORK/esp-ed25519-good.img" "$WORK/case-e1.log"
tr -d '\r' < "$WORK/case-e1.log"
grep -qaF "cubit-boot: BOOT.CCL Ed25519 signature verified OK (SPARKTLSCrypto.Ed25519)" "$WORK/case-e1.log"
grep -qaF "CUBIT-BOOT: VERIFY PASS" "$WORK/case-e1.log"

cp "$WORK/esp-ed25519-good.img" "$WORK/esp-ed25519-bad.img"
sed 's/Gen 1 Stable/Gen 1 Tamper/' "$WORK/BOOT.CCL" > "$WORK/BOOT-TAMPER.CCL"
mcopy -o -i "$WORK/esp-ed25519-bad.img" "$WORK/BOOT-TAMPER.CCL" ::/EFI/CUBIT/BOOT.CCL
run_ovmf "$WORK/esp-ed25519-bad.img" "$WORK/case-e2.log"
tr -d '\r' < "$WORK/case-e2.log"
grep -qaF "cubit-boot: SECURITY REFUSAL: BOOT.CCL Ed25519 signature invalid" "$WORK/case-e2.log"
if grep -qaF "CUBIT-BOOT: VERIFY PASS" "$WORK/case-e2.log"; then
    echo "FAIL: tampered Ed25519 BOOT.CCL was not blocked!" >&2
    exit 1
fi

echo "=== Case F: Compressed zlib verify-then-inflate + dual SHA-256 + trailing-byte refusal ==="
python3 - "$WORK/kernel1.bin" "$WORK/kernel1.z" "$WORK/kernel1-polyglot.z" \
           "$WORK/initrd1.bin" "$WORK/initrd1.z" <<'PY'
import sys, zlib
k_raw = open(sys.argv[1], "rb").read()
k_z = zlib.compress(k_raw, 6)
open(sys.argv[2], "wb").write(k_z)
open(sys.argv[3], "wb").write(k_z + b"\xde\xad")
i_raw = open(sys.argv[4], "rb").read()
open(sys.argv[5], "wb").write(zlib.compress(i_raw, 6))
PY
KZ_HASH="$(sha256sum "$WORK/kernel1.z" | awk '{print $1}')"
KP_HASH="$(sha256sum "$WORK/kernel1-polyglot.z" | awk '{print $1}')"
IZ_HASH="$(sha256sum "$WORK/initrd1.z" | awk '{print $1}')"

cp "$WORK/esp-good.img" "$WORK/esp-zlib-ok.img"
mcopy -i "$WORK/esp-zlib-ok.img" "$WORK/kernel1.z" ::/BOOT/GEN1/KERNEL.Z
mcopy -i "$WORK/esp-zlib-ok.img" "$WORK/initrd1.z" ::/BOOT/GEN1/INITRD.Z
{
    printf '%s\n' '(cubit-boot v1'
    printf '%s\n' '  (default 1)'
    printf '%s\n' '  (timeout 0)'
    printf '%s\n' '  (mode self-test)'
    printf '%s\n' '  (require-digests true)'
    printf '%s\n' '  (generation 1'
    printf '%s\n' '    (kernel "\\BOOT\\GEN1\\KERNEL.Z")'
    printf '%s\n' '    (initrd "\\BOOT\\GEN1\\INITRD.Z")'
    printf '    (kernel-sha256 "%s")\n' "$KZ_HASH"
    printf '    (kernel-raw-sha256 "%s")\n' "$K1_HASH"
    printf '    (initrd-sha256 "%s")\n' "$IZ_HASH"
    printf '    (initrd-raw-sha256 "%s")\n' "$I1_HASH"
    printf '%s\n' '    (label "Gen 1 Compressed")))'
} > "$WORK/BOOT-ZLIB.CCL"
mcopy -o -i "$WORK/esp-zlib-ok.img" "$WORK/BOOT-ZLIB.CCL" ::/EFI/CUBIT/BOOT.CCL
run_ovmf "$WORK/esp-zlib-ok.img" "$WORK/case-f1.log"
tr -d '\r' < "$WORK/case-f1.log"
grep -qaF "cubit-boot: kernel SHA-256 verified OK" "$WORK/case-f1.log"
grep -qaF "cubit-boot: inflated kernel" "$WORK/case-f1.log"
grep -qaF "cubit-boot: kernel raw SHA-256 verified OK" "$WORK/case-f1.log"
grep -qaF "cubit-boot: inflated initrd" "$WORK/case-f1.log"
grep -qaF "cubit-boot: initrd raw SHA-256 verified OK" "$WORK/case-f1.log"
grep -qaF "CUBIT-BOOT: VERIFY PASS" "$WORK/case-f1.log"

# Negative: trailing polyglot bytes refused even when on-disk SHA-256 matches!
cp "$WORK/esp-zlib-ok.img" "$WORK/esp-zlib-poly.img"
mcopy -o -i "$WORK/esp-zlib-poly.img" "$WORK/kernel1-polyglot.z" ::/BOOT/GEN1/KERNEL.Z
sed "s/$KZ_HASH/$KP_HASH/" "$WORK/BOOT-ZLIB.CCL" > "$WORK/BOOT-POLY.CCL"
mcopy -o -i "$WORK/esp-zlib-poly.img" "$WORK/BOOT-POLY.CCL" ::/EFI/CUBIT/BOOT.CCL
run_ovmf "$WORK/esp-zlib-poly.img" "$WORK/case-f2.log"
tr -d '\r' < "$WORK/case-f2.log"
grep -qaF "cubit-boot: SECURITY REFUSAL: kernel zlib inflate failed (trailing-bytes)" "$WORK/case-f2.log"
if grep -qaF "CUBIT-BOOT: VERIFY PASS" "$WORK/case-f2.log"; then
    echo "FAIL: polyglot trailing bytes were not refused!" >&2
    exit 1
fi
echo "BOOT-001.3 SECURITY (SHA-256 + Ed25519 + SPARK Inflate_Streams), PICKER & AUTO-ROLLBACK ON OVMF: PASS"
