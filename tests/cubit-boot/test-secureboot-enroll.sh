#!/usr/bin/env bash
# Live QEMU + OVMF Secure Boot + SMM end-to-end test proving the complete user
# enrollment lifecycle:
#   Stage 1: Booting CuBit-signed BOOTX64.EFI with a non-CuBit ("Factory-only")
#            Secure Boot NVRAM -> OVMF FIRMWARE REFUSES TO EXECUTE IT.
#   Stage 2: User clears keys (UEFI Setup Mode ON) and reboots the same ESP ->
#            cubit-boot displays the 3D-beveled UEFI Secure Boot Key Setup modal
#            (screenshot captured!), user presses 'Y' -> enrolls db -> KEK -> PK
#            into real SMM NVRAM and calls UEFI.Warm_Reboot!
#   Stage 3: Reboot with the exact persisted NVRAM from Stage 2 -> OVMF verifies
#            Authenticode-signed BOOTX64.EFI against enrolled CuBit CA, boots
#            cubit-boot with SecureBoot=on SetupMode=off -> CUBIT-BOOT: VERIFY PASS!
#   Stage 4: Swap in an UNSIGNED BOOTX64.EFI with the enrolled NVRAM ->
#            OVMF FIRMWARE REFUSES TO EXECUTE IT!
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "$0")/../.." && pwd)"
SHOT_OUT="${1:-$ROOT_DIR/tests/cubit-boot/build/cubit-boot-secureboot-enroll.png}"
mkdir -p "$(dirname "$SHOT_OUT")"
WORK="$(mktemp -d "${TMPDIR:-/tmp}/cubit-sb-e2e.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT

make -C "$ROOT_DIR/boot" all
EFI_UNSIGNED="$ROOT_DIR/boot/build/BOOTX64.EFI"
SB_TOOL="$ROOT_DIR/tools/cubit_secureboot.py"

QEMU_SHARE="$(dirname "$(readlink -f "$(command -v qemu-system-x86_64)")")/../share/qemu"
SB_CODE="$QEMU_SHARE/edk2-x86_64-secure-code.fd"
SB_VARS_TMPL="$QEMU_SHARE/edk2-i386-vars.fd"
ACCEL_ARGS=()
if [ -r /dev/kvm ] && [ -w /dev/kvm ]; then
    ACCEL_ARGS=(-accel kvm)
fi

echo "=== Generating CuBit Secure Boot PKI + Factory-only PKI + Ed25519 Boot Trust Anchor ==="
python3 "$SB_TOOL" init-pki "$WORK/cubit-pki" --prefix "CuBitOS"
python3 "$SB_TOOL" init-pki "$WORK/factory-pki" --prefix "Factory-OEM-Only"
SIGN_TOOL="$ROOT_DIR/tools/sign_kernel.py"
python3 "$SIGN_TOOL" keygen --alg ed25519 --out-priv "$WORK/boot-anchor.key" --out-pub "$WORK/boot-anchor.pub"
python3 "$SIGN_TOOL" keygen --alg ed25519 --out-priv "$WORK/attacker-anchor.key" --out-pub "$WORK/attacker-anchor.pub"
python3 -c 'import pathlib; p=pathlib.Path("'"$WORK"'/boot-anchor.pub").read_bytes(); pathlib.Path("'"$WORK"'/BOOT.PUB").write_text(p.hex()+"\n")'
python3 -c 'import pathlib; p=pathlib.Path("'"$WORK"'/attacker-anchor.pub").read_bytes(); pathlib.Path("'"$WORK"'/ATTACKER.PUB").write_text(p.hex()+"\n")'

python3 "$SB_TOOL" sign-efi "$WORK/cubit-pki" "$EFI_UNSIGNED" "$WORK/BOOTX64.SIGNED.EFI" --ed25519-pub "$WORK/boot-anchor.pub"
python3 "$SB_TOOL" sign-efi "$WORK/cubit-pki" "$EFI_UNSIGNED" "$WORK/BOOTX64.UNANCHORED.EFI"
python3 "$SB_TOOL" sign-efi "$WORK/factory-pki" "$EFI_UNSIGNED" "$WORK/BOOTX64.FACTORY.EFI" --ed25519-pub "$WORK/boot-anchor.pub"

# Deterministic self-test payloads + SHA-256 pins
printf 'CuBit-SecureBoot-Kernel-Authentic\n' > "$WORK/kernel.bin"
printf 'CuBit-SecureBoot-Initrd-Authentic\n' > "$WORK/initrd.bin"
K_HASH="$(sha256sum "$WORK/kernel.bin" | awk '{print $1}')"
I_HASH="$(sha256sum "$WORK/initrd.bin" | awk '{print $1}')"

make_esp() {
    local IMG="$1"
    local EFI_SRC="$2"
    local PKI_DIR="$3"
    local INCLUDE_SIG="${4:-yes}"
    truncate -s 64M "$IMG"
    mformat -i "$IMG" -F -v "CUBITESP" ::
    mmd -i "$IMG" ::/EFI ::/EFI/BOOT ::/EFI/CUBIT ::/EFI/CUBIT/KEYS ::/BOOT
    mcopy -i "$IMG" "$EFI_SRC" ::/EFI/BOOT/BOOTX64.EFI
    mcopy -i "$IMG" "$WORK/kernel.bin" ::/BOOT/KERNEL
    mcopy -i "$IMG" "$WORK/initrd.bin" ::/BOOT/INITRD.IMG
    if [ -n "$PKI_DIR" ]; then
        mcopy -i "$IMG" "$PKI_DIR/DB.AUT" ::/EFI/CUBIT/KEYS/DB.AUT
        mcopy -i "$IMG" "$PKI_DIR/KEK.AUT" ::/EFI/CUBIT/KEYS/KEK.AUT
        mcopy -i "$IMG" "$PKI_DIR/PK.AUT" ::/EFI/CUBIT/KEYS/PK.AUT
        mcopy -i "$IMG" "$PKI_DIR/CA.FPR" ::/EFI/CUBIT/KEYS/CA.FPR
    fi
    cat > "$WORK/BOOT.CCL" <<EOF
(cubit-boot v1
  (default 1)
  (timeout 0)
  (mode self-test)
  (require-digests true)
  (generation 1
    (kernel "\\\\BOOT\\\\KERNEL")
    (initrd "\\\\BOOT\\\\INITRD.IMG")
    (kernel-sha256 "$K_HASH")
    (initrd-sha256 "$I_HASH")
    (label "CuBitOS SecureBoot Verified")))
EOF
    mcopy -i "$IMG" "$WORK/BOOT.CCL" ::/EFI/CUBIT/BOOT.CCL
    if [ "$INCLUDE_SIG" = "yes" ]; then
        python3 "$SB_TOOL" sign-manifest "$WORK/boot-anchor.key" "$WORK/BOOT.CCL" "$WORK/BOOT.SIG"
        mcopy -i "$IMG" "$WORK/BOOT.PUB" ::/EFI/CUBIT/BOOT.PUB
        mcopy -i "$IMG" "$WORK/BOOT.SIG" ::/EFI/CUBIT/BOOT.SIG
    fi
}

ppm_to_png() {
    python3 - "$1" "$2" <<'PY'
from PIL import Image
import sys
Image.open(sys.argv[1]).save(sys.argv[2])
print(f"Wrote {sys.argv[2]}")
PY
}

# Helper to enroll a PKI into an NVRAM copy interactively (returns with NVRAM enrolled)
run_enroll_boot() {
    local IMG="$1"
    local VARS="$2"
    local LOG="$3"
    local CAPTURE_PNG="${4:-}"
    local SOCK="$WORK/enroll.mon"
    local PPM="$WORK/enroll.ppm"
    rm -f "$LOG" "$SOCK" "$PPM"

    qemu-system-x86_64 \
        -machine q35,smm=on "${ACCEL_ARGS[@]}" -m 512M \
        -global driver=cfi.pflash01,property=secure,value=on \
        -display none -no-reboot -serial "file:$LOG" \
        -monitor "unix:$SOCK,server=on,wait=off" \
        -drive "if=pflash,format=raw,unit=0,readonly=on,file=$SB_CODE" \
        -drive "if=pflash,format=raw,unit=1,file=$VARS" \
        -drive "file=$IMG,if=none,id=esp,format=raw" \
        -device virtio-blk-pci,drive=esp,bootindex=0 &
    local QPID=$!

    for _ in $(seq 1 120); do
        if grep -qaF "Allow your computer to trust CuBitOS" "$LOG" 2>/dev/null; then
            break
        fi
        sleep 0.1
    done
    sleep 0.5

    python3 - "$SOCK" "$PPM" "$CAPTURE_PNG" <<'PY'
import socket, sys, time
s = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
s.connect(sys.argv[1])
time.sleep(0.1)
if sys.argv[3]:
    s.sendall(f"screendump {sys.argv[2]}\n".encode())
    time.sleep(0.3)
s.sendall(b"sendkey y\n")
s.close()
PY

    # Wait for enrollment + Warm_Reboot (which exits QEMU because of -no-reboot)
    for _ in $(seq 1 120); do
        if ! kill -0 "$QPID" 2>/dev/null; then
            break
        fi
        sleep 0.1
    done
    kill "$QPID" 2>/dev/null || true
    wait "$QPID" 2>/dev/null || true

    if [ -n "$CAPTURE_PNG" ] && [ -s "$PPM" ]; then
        ppm_to_png "$PPM" "$CAPTURE_PNG"
    fi
}

run_sb_boot() {
    local IMG="$1"
    local VARS="$2"
    local LOG="$3"
    rm -f "$LOG"
    timeout 20 qemu-system-x86_64 \
        -machine q35,smm=on "${ACCEL_ARGS[@]}" -m 512M \
        -global driver=cfi.pflash01,property=secure,value=on \
        -display none -no-reboot -serial "file:$LOG" \
        -drive "if=pflash,format=raw,unit=0,readonly=on,file=$SB_CODE" \
        -drive "if=pflash,format=raw,unit=1,file=$VARS" \
        -drive "file=$IMG,if=none,id=esp,format=raw" \
        -device virtio-blk-pci,drive=esp,bootindex=0 || true
}

# Prepare a "Factory-only" Secure Boot NVRAM (enrolled with Factory-OEM-Only PK/KEK/db)
cp "$SB_VARS_TMPL" "$WORK/vars-factory.fd"
chmod u+w "$WORK/vars-factory.fd"
make_esp "$WORK/esp-factory-seed.img" "$WORK/BOOTX64.FACTORY.EFI" "$WORK/factory-pki"
echo "=== Preparing Factory-OEM-Only Secure Boot NVRAM ==="
run_enroll_boot "$WORK/esp-factory-seed.img" "$WORK/vars-factory.fd" "$WORK/factory-seed.log"
grep -qaF "CUBIT-BOOT: SECUREBOOT ENROLLED; REBOOTING" "$WORK/factory-seed.log"

# Build the real CuBit installer/live ESP (Authenticode-signed by CuBit CA + CuBit KEYS/*.AUTH)
make_esp "$WORK/esp-cubit.img" "$WORK/BOOTX64.SIGNED.EFI" "$WORK/cubit-pki"

echo "=== Stage 1: Booting CuBit-signed ESP against Factory-only Secure Boot ON (MUST REFUSE!) ==="
run_sb_boot "$WORK/esp-cubit.img" "$WORK/vars-factory.fd" "$WORK/stage1.log"
tr -d '\r' < "$WORK/stage1.log" | tail -n 20
if grep -qaF "cubit-boot v0.4" "$WORK/stage1.log"; then
    echo "FAIL: OVMF executed CuBit-signed binary under Factory-only Secure Boot!" >&2
    exit 1
fi
grep -qaE "Access Denied|Security Violation|failed to start Boot" "$WORK/stage1.log"
echo "Stage 1 PASS: UEFI firmware refused untrusted CuBit binary while Factory Secure Boot is ON."

echo "=== Stage 2: User enters UEFI Setup Mode (cleared keys) -> Interactive Prompt 'Yes' -> Enroll & Reboot ==="
cp "$SB_VARS_TMPL" "$WORK/vars-user.fd"
chmod u+w "$WORK/vars-user.fd"
run_enroll_boot "$WORK/esp-cubit.img" "$WORK/vars-user.fd" "$WORK/stage2.log" "$SHOT_OUT"
tr -d '\r' < "$WORK/stage2.log"
grep -qaF "cubit-boot: enrolled Secure Boot db" "$WORK/stage2.log"
grep -qaF "cubit-boot: enrolled Secure Boot KEK" "$WORK/stage2.log"
grep -qaF "cubit-boot: enrolled Secure Boot PK" "$WORK/stage2.log"
grep -qaF "CUBIT-BOOT: SECUREBOOT ENROLLED; REBOOTING" "$WORK/stage2.log"
echo "Stage 2 PASS: Interactive Setup Mode prompt enrolled db -> KEK -> PK and initiated Warm_Reboot."

echo "=== Stage 3: Reboot with persisted NVRAM -> SecureBoot=on SetupMode=off -> Boots Cleanly! ==="
run_sb_boot "$WORK/esp-cubit.img" "$WORK/vars-user.fd" "$WORK/stage3.log"
tr -d '\r' < "$WORK/stage3.log"
grep -qaF "cubit-boot: SecureBoot=on SetupMode=off" "$WORK/stage3.log"
grep -qaF "cubit-boot: TrustAnchor=embedded (Ed25519 key_id=" "$WORK/stage3.log"
grep -qaF "cubit-boot: BOOT.CCL Ed25519 signature verified OK against embedded Secure Boot anchor" "$WORK/stage3.log"
grep -qaF "CUBIT-BOOT: VERIFY PASS" "$WORK/stage3.log"
echo "Stage 3 PASS: OVMF verified CuBit Authenticode signature & embedded anchor under SecureBoot=on!"

echo "=== Stage 4: Negative Check — Unsigned BOOTX64.EFI refused by firmware under enrolled Secure Boot ON ==="
make_esp "$WORK/esp-unsigned.img" "$EFI_UNSIGNED" ""
run_sb_boot "$WORK/esp-unsigned.img" "$WORK/vars-user.fd" "$WORK/stage4.log"
tr -d '\r' < "$WORK/stage4.log" | tail -n 20
if grep -qaF "cubit-boot v0.4" "$WORK/stage4.log"; then
    echo "FAIL: OVMF executed UNSIGNED BOOTX64.EFI under enrolled Secure Boot ON!" >&2
    exit 1
fi
grep -qaE "Access Denied|Security Violation|failed to start Boot" "$WORK/stage4.log"
echo "Stage 4 PASS: UEFI firmware refused unsigned BOOTX64.EFI under live CuBit Secure Boot ON!"

echo "=== Stage 5a: Negative Check — Unanchored Authenticode BOOTX64.EFI refused under SecureBoot=on ==="
make_esp "$WORK/esp-unanchored.img" "$WORK/BOOTX64.UNANCHORED.EFI" "" yes
run_sb_boot "$WORK/esp-unanchored.img" "$WORK/vars-user.fd" "$WORK/stage5a.log"
tr -d '\r' < "$WORK/stage5a.log"
grep -qaF "cubit-boot: SECURITY REFUSAL: SecureBoot=on requires an Authenticode-bound embedded trust anchor" "$WORK/stage5a.log"
if grep -qaF "CUBIT-BOOT: VERIFY PASS" "$WORK/stage5a.log"; then
    echo "FAIL: Unanchored BOOTX64.EFI was allowed under SecureBoot=on!" >&2
    exit 1
fi
echo "Stage 5a PASS: Unanchored BOOTX64.EFI refused fail-closed under SecureBoot=on!"

echo "=== Stage 5b: Negative Check — ESP BOOT.PUB key-substitution attack refused under SecureBoot=on ==="
cp "$WORK/esp-cubit.img" "$WORK/esp-keysub.img"
python3 "$SB_TOOL" sign-manifest "$WORK/attacker-anchor.key" "$WORK/BOOT.CCL" "$WORK/ATTACKER.SIG"
mcopy -o -i "$WORK/esp-keysub.img" "$WORK/ATTACKER.PUB" ::/EFI/CUBIT/BOOT.PUB
mcopy -o -i "$WORK/esp-keysub.img" "$WORK/ATTACKER.SIG" ::/EFI/CUBIT/BOOT.SIG
run_sb_boot "$WORK/esp-keysub.img" "$WORK/vars-user.fd" "$WORK/stage5b.log"
tr -d '\r' < "$WORK/stage5b.log"
grep -qaF "cubit-boot: SECURITY REFUSAL: ESP BOOT.PUB does not match embedded Authenticode-bound trust anchor" "$WORK/stage5b.log"
if grep -qaF "CUBIT-BOOT: VERIFY PASS" "$WORK/stage5b.log"; then
    echo "FAIL: ESP BOOT.PUB substitution attack was not blocked!" >&2
    exit 1
fi
echo "Stage 5b PASS: ESP BOOT.PUB key-substitution attack refused against embedded anchor!"

echo "=== Stage 5c: Negative Check — Deleted BOOT.SIG refused under SecureBoot=on ==="
make_esp "$WORK/esp-nosig.img" "$WORK/BOOTX64.SIGNED.EFI" "" no
run_sb_boot "$WORK/esp-nosig.img" "$WORK/vars-user.fd" "$WORK/stage5c.log"
tr -d '\r' < "$WORK/stage5c.log"
grep -qaF "cubit-boot: SECURITY REFUSAL: missing BOOT.PUB or BOOT.SIG" "$WORK/stage5c.log"
if grep -qaF "CUBIT-BOOT: VERIFY PASS" "$WORK/stage5c.log"; then
    echo "FAIL: Missing BOOT.SIG was allowed under SecureBoot=on!" >&2
    exit 1
fi
echo "Stage 5c PASS: Missing BOOT.SIG refused fail-closed under SecureBoot=on!"

echo "=== Stage 5d: Positive Check — Full Live OVMF SecureBoot=on -> cubit-boot -> cubit_kernel Trust Anchor Lock ==="
if [ -f "$ROOT_DIR/kernel/cubit_kernel" ]; then
    REAL_K="$ROOT_DIR/kernel/cubit_kernel"
    REAL_I="$WORK/empty-initrd.img"
    printf '' | cpio --reproducible --owner=0:0 -o -H newc > "$REAL_I" 2>/dev/null
    RK_HASH="$(sha256sum "$REAL_K" | awk '{print $1}')"
    RI_HASH="$(sha256sum "$REAL_I" | awk '{print $1}')"
    truncate -s 64M "$WORK/esp-live-kernel.img"
    mformat -i "$WORK/esp-live-kernel.img" -F -v "CUBITESP" ::
    mmd -i "$WORK/esp-live-kernel.img" ::/EFI ::/EFI/BOOT ::/EFI/CUBIT ::/BOOT
    mcopy -i "$WORK/esp-live-kernel.img" "$WORK/BOOTX64.SIGNED.EFI" ::/EFI/BOOT/BOOTX64.EFI
    mcopy -i "$WORK/esp-live-kernel.img" "$REAL_K" ::/BOOT/KERNEL
    mcopy -i "$WORK/esp-live-kernel.img" "$REAL_I" ::/BOOT/INITRD.IMG
    cat > "$WORK/BOOT-LIVE.CCL" <<EOF
(cubit-boot v1
  (default 1)
  (timeout 0)
  (mode normal)
  (fast-boot true)
  (require-digests true)
  (generation 1
    (kernel "\\\\BOOT\\\\KERNEL")
    (initrd "\\\\BOOT\\\\INITRD.IMG")
    (kernel-sha256 "$RK_HASH")
    (initrd-sha256 "$RI_HASH")
    (label "CuBitOS Live SecureBoot Kernel")))
EOF
    python3 "$SB_TOOL" sign-manifest "$WORK/boot-anchor.key" "$WORK/BOOT-LIVE.CCL" "$WORK/BOOT-LIVE.SIG"
    mcopy -i "$WORK/esp-live-kernel.img" "$WORK/BOOT-LIVE.CCL" ::/EFI/CUBIT/BOOT.CCL
    mcopy -i "$WORK/esp-live-kernel.img" "$WORK/BOOT.PUB" ::/EFI/CUBIT/BOOT.PUB
    mcopy -i "$WORK/esp-live-kernel.img" "$WORK/BOOT-LIVE.SIG" ::/EFI/CUBIT/BOOT.SIG

    timeout 15 qemu-system-x86_64 \
        -machine q35,smm=on "${ACCEL_ARGS[@]}" -cpu Broadwell,vendor=GenuineIntel -m 512M \
        -global driver=cfi.pflash01,property=secure,value=on \
        -display none -no-reboot -serial "file:$WORK/stage5d.log" \
        -drive "if=pflash,format=raw,unit=0,readonly=on,file=$SB_CODE" \
        -drive "if=pflash,format=raw,unit=1,file=$WORK/vars-user.fd" \
        -drive "file=$WORK/esp-live-kernel.img,if=none,id=esp,format=raw" \
        -device virtio-blk-pci,drive=esp,bootindex=0 || true
    tr -d '\r' < "$WORK/stage5d.log" | head -n 60 || true
    grep -qaF "cubit-boot: SecureBoot=on SetupMode=off" "$WORK/stage5d.log"
    grep -qaF "cubit-boot: BOOT.CCL Ed25519 signature verified OK against embedded Secure Boot anchor" "$WORK/stage5d.log"
    grep -qaF "cubit-boot: kernel SHA-256 verified OK" "$WORK/stage5d.log"
    grep -qaF "Boot trust anchor enrolled: Ed25519 key_id=" "$WORK/stage5d.log"
    grep -qaE "embedded=true SecureBoot=on.*\(LOCKED\)" "$WORK/stage5d.log"
    echo "Stage 5d PASS: Full unbroken UEFI SecureBoot=on -> cubit-boot -> cubit_kernel locked trust anchor verified live!"
else
    echo "Stage 5d SKIP: kernel/cubit_kernel not built yet"
fi

echo "=== Stage 6 (BOOT-001.9): BS|NV Hardware Anti-Rollback Floor (SVN=2 -> SVN=1 REFUSED!) ==="
cp "$WORK/vars-user.fd" "$WORK/vars-svn.fd"
make_esp "$WORK/esp-svn2.img" "$WORK/BOOTX64.SIGNED.EFI" ""
cat > "$WORK/BOOT-SVN2.CCL" <<EOF
(cubit-boot v1
  (default 1)
  (timeout 0)
  (mode self-test)
  (require-digests true)
  (generation 1
    (kernel "\\\\BOOT\\\\KERNEL")
    (initrd "\\\\BOOT\\\\INITRD.IMG")
    (kernel-sha256 "$K_HASH")
    (initrd-sha256 "$I_HASH")
    (security-version 2)
    (label "CuBitOS SVN=2 Security Release")))
EOF
python3 "$SB_TOOL" sign-manifest "$WORK/boot-anchor.key" "$WORK/BOOT-SVN2.CCL" "$WORK/BOOT-SVN2.SIG"
mdel -i "$WORK/esp-svn2.img" ::/EFI/CUBIT/BOOT.CCL ::/EFI/CUBIT/BOOT.SIG
mcopy -i "$WORK/esp-svn2.img" "$WORK/BOOT-SVN2.CCL" ::/EFI/CUBIT/BOOT.CCL
mcopy -i "$WORK/esp-svn2.img" "$WORK/BOOT-SVN2.SIG" ::/EFI/CUBIT/BOOT.SIG

timeout 20 qemu-system-x86_64 \
    -machine q35,smm=on "${ACCEL_ARGS[@]}" -m 512M \
    -global driver=cfi.pflash01,property=secure,value=on \
    -display none -no-reboot -serial "file:$WORK/stage6a.log" \
    -drive "if=pflash,format=raw,unit=0,readonly=on,file=$SB_CODE" \
    -drive "if=pflash,format=raw,unit=1,file=$WORK/vars-svn.fd" \
    -drive "file=$WORK/esp-svn2.img,if=none,id=esp,format=raw" \
    -device virtio-blk-pci,drive=esp,bootindex=0 || true
grep -qaF "cubit-boot: advanced hardware anti-rollback floor CuBitMinSVN=2 (BS|NV)" "$WORK/stage6a.log"
grep -qaF "CUBIT-BOOT: VERIFY PASS" "$WORK/stage6a.log"

# Now try to downgrade to a VALIDLY SIGNED SVN=1 manifest against persisted CuBitMinSVN=2!
make_esp "$WORK/esp-svn1.img" "$WORK/BOOTX64.SIGNED.EFI" ""
cat > "$WORK/BOOT-SVN1.CCL" <<EOF
(cubit-boot v1
  (default 1)
  (timeout 0)
  (mode self-test)
  (require-digests true)
  (generation 1
    (kernel "\\\\BOOT\\\\KERNEL")
    (initrd "\\\\BOOT\\\\INITRD.IMG")
    (kernel-sha256 "$K_HASH")
    (initrd-sha256 "$I_HASH")
    (security-version 1)
    (label "CuBitOS SVN=1 Older Signed Release")))
EOF
python3 "$SB_TOOL" sign-manifest "$WORK/boot-anchor.key" "$WORK/BOOT-SVN1.CCL" "$WORK/BOOT-SVN1.SIG"
mdel -i "$WORK/esp-svn1.img" ::/EFI/CUBIT/BOOT.CCL ::/EFI/CUBIT/BOOT.SIG
mcopy -i "$WORK/esp-svn1.img" "$WORK/BOOT-SVN1.CCL" ::/EFI/CUBIT/BOOT.CCL
mcopy -i "$WORK/esp-svn1.img" "$WORK/BOOT-SVN1.SIG" ::/EFI/CUBIT/BOOT.SIG

timeout 20 qemu-system-x86_64 \
    -machine q35,smm=on "${ACCEL_ARGS[@]}" -m 512M \
    -global driver=cfi.pflash01,property=secure,value=on \
    -display none -no-reboot -serial "file:$WORK/stage6b.log" \
    -drive "if=pflash,format=raw,unit=0,readonly=on,file=$SB_CODE" \
    -drive "if=pflash,format=raw,unit=1,file=$WORK/vars-svn.fd" \
    -drive "file=$WORK/esp-svn1.img,if=none,id=esp,format=raw" \
    -device virtio-blk-pci,drive=esp,bootindex=0 || true
grep -qaF "cubit-boot: hardware anti-rollback floor CuBitMinSVN=2 (BS|NV)" "$WORK/stage6b.log"
grep -qaF "cubit-boot: SECURITY REFUSAL: security-version downgrade below hardware anti-rollback floor" "$WORK/stage6b.log"
if grep -qaF "CUBIT-BOOT: VERIFY PASS" "$WORK/stage6b.log"; then
    echo "FAIL: cubit-boot accepted signed SVN=1 downgrade below CuBitMinSVN=2!" >&2
    exit 1
fi
echo "Stage 6 PASS: BS|NV CuBitMinSVN=2 persisted and blocked validly signed SVN=1 downgrade!"

echo "=== Stage 7 (BOOT-001.9): KEK-Signed UEFI dbx Revocation in User Mode ==="
cp "$WORK/vars-user.fd" "$WORK/vars-dbx.fd"
python3 "$SB_TOOL" build-dbx "$WORK/cubit-pki" "$WORK/DBX.AUT" --revoke-efi "$WORK/BOOTX64.SIGNED.EFI"

make_esp "$WORK/esp-dbx-apply.img" "$WORK/BOOTX64.SIGNED.EFI" ""
mcopy -i "$WORK/esp-dbx-apply.img" "$WORK/DBX.AUT" ::/EFI/CUBIT/KEYS/DBX.AUT
timeout 20 qemu-system-x86_64 \
    -machine q35,smm=on "${ACCEL_ARGS[@]}" -m 512M \
    -global driver=cfi.pflash01,property=secure,value=on \
    -display none -no-reboot -serial "file:$WORK/stage7a.log" \
    -drive "if=pflash,format=raw,unit=0,readonly=on,file=$SB_CODE" \
    -drive "if=pflash,format=raw,unit=1,file=$WORK/vars-dbx.fd" \
    -drive "file=$WORK/esp-dbx-apply.img,if=none,id=esp,format=raw" \
    -device virtio-blk-pci,drive=esp,bootindex=0 || true
grep -qaF "cubit-boot: applied KEK-signed UEFI dbx revocation update" "$WORK/stage7a.log"

# Next boot with the SAME revoked BOOTX64.SIGNED.EFI -> OVMF SMM MUST refuse (Access Denied)!
timeout 12 qemu-system-x86_64 \
    -machine q35,smm=on "${ACCEL_ARGS[@]}" -m 512M \
    -global driver=cfi.pflash01,property=secure,value=on \
    -display none -no-reboot -serial "file:$WORK/stage7b.log" \
    -drive "if=pflash,format=raw,unit=0,readonly=on,file=$SB_CODE" \
    -drive "if=pflash,format=raw,unit=1,file=$WORK/vars-dbx.fd" \
    -drive "file=$WORK/esp-dbx-apply.img,if=none,id=esp,format=raw" \
    -device virtio-blk-pci,drive=esp,bootindex=0 || true
if grep -qaF "cubit-boot v0.4" "$WORK/stage7b.log"; then
    echo "FAIL: OVMF booted a dbx-revoked BOOTX64.SIGNED.EFI!" >&2
    exit 1
fi
grep -qaE "Access Denied|failed to load" "$WORK/stage7b.log"

# Now swap in a fresh validly signed BOOTX64.EFI with a rotated anchor (distinct Authenticode hash) -> MUST boot!
python3 "$SIGN_TOOL" keygen --alg ed25519 --out-priv "$WORK/rot-anchor.key" --out-pub "$WORK/rot-anchor.pub"
python3 "$SB_TOOL" sign-efi "$WORK/cubit-pki" "$ROOT_DIR/boot/build/BOOTX64.EFI" \
    "$WORK/BOOTX64.ROTATED.EFI" --ed25519-pub "$WORK/rot-anchor.pub"
make_esp "$WORK/esp-dbx-rot.img" "$WORK/BOOTX64.ROTATED.EFI" "" no
python3 "$SB_TOOL" sign-manifest "$WORK/rot-anchor.key" "$WORK/BOOT.CCL" "$WORK/BOOT-ROT.SIG"
python3 -c 'import pathlib; p=pathlib.Path("'"$WORK"'/rot-anchor.pub").read_bytes(); pathlib.Path("'"$WORK"'/BOOT-ROT.PUB").write_text(p.hex()+"\n")'
mcopy -i "$WORK/esp-dbx-rot.img" "$WORK/BOOT-ROT.PUB" ::/EFI/CUBIT/BOOT.PUB
mcopy -i "$WORK/esp-dbx-rot.img" "$WORK/BOOT-ROT.SIG" ::/EFI/CUBIT/BOOT.SIG

timeout 20 qemu-system-x86_64 \
    -machine q35,smm=on "${ACCEL_ARGS[@]}" -m 512M \
    -global driver=cfi.pflash01,property=secure,value=on \
    -display none -no-reboot -serial "file:$WORK/stage7c.log" \
    -drive "if=pflash,format=raw,unit=0,readonly=on,file=$SB_CODE" \
    -drive "if=pflash,format=raw,unit=1,file=$WORK/vars-dbx.fd" \
    -drive "file=$WORK/esp-dbx-rot.img,if=none,id=esp,format=raw" \
    -device virtio-blk-pci,drive=esp,bootindex=0 || true
grep -qaF "cubit-boot: SecureBoot=on SetupMode=off" "$WORK/stage7c.log"
grep -qaF "CUBIT-BOOT: VERIFY PASS" "$WORK/stage7c.log"
echo "Stage 7 PASS: KEK-signed dbx revoked old BOOTX64.EFI (Access Denied) while rotated signed BOOTX64.EFI booted cleanly!"

echo "========================================================================"
echo "UEFI SECURE BOOT FULL CHAIN (REFUSE -> ENROLL -> ANCHORED BOOT -> ATTACK REFUSALS -> LIVE KERNEL LOCK -> SVN ANTI-ROLLBACK -> DBX REVOCATION): PASS"
echo "========================================================================"
