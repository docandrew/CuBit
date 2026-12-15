#!/usr/bin/env bash
# End-to-End Live 4-CPU KVM + OVMF SMM SecureBoot=on Full-System Rebootless
# Upgrade & Atomic Rollback Acceptance Test (ZERO kernel hot-swap probes!).
#
# Proves the ENTIRE chain in one live machine boot without rebooting:
#   1. OVMF SMM SecureBoot=on verifies Authenticode-signed BOOTX64.EFI with an
#      embedded .rodata Ed25519 trust anchor (CBANCH01..ENDANCH1).
#   2. cubit-boot verifies Ed25519 BOOT.SIG + SHA-256 of Kernel 0.1.0 & initrd
#      and hands off the locked trust anchor in CuBit_Boot_Info v2.
#   3. Kernel 0.1.0 locks the trust anchor immutably and boots live userspace
#      (devmgr, procmgr, filesystem, nvme, logstore, clock, display, lexicon,
#       snapshots.svc, upgrade-driver.app).
#   4. upgrade-driver.app (100% userspace via snapshots.svc -> procmgr):
#      - Check 1: Unsigned kernel REFUSED fail-closed by boot-locked kernel.
#      - Check 2: Live 4-CPU SMP kernel hot-swap 0.1.0 -> 0.2.0 (Ed25519
#                 verified in-kernel, i6300esb watchdog armed & disarmed,
#                 Confirm_Healthy reclaims RAM, anchor inherited & locked!).
#      - Check 3: Live userspace clock.svc replacement on top of Kernel 0.2.0.
#      - Check 4: Atomic Switch_To(0) rollback reverting BOTH clock.svc AND
#                 com.cubit-os.kernel (0.2.0 -> 0.1.0, gen=2, 15 MiB reclaimed)
#                 with ZERO reboot, ZERO panic, ZERO watchdog reset!
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "$0")/../.." && pwd)"
TEST_DIR="$ROOT_DIR/tests/full-upgrade"
SIGNING_DIR="${CUBIT_SIGNING:-/home/doc/.config/cubit/signing}"
SMP_CPUS="${SMP_CPUS:-4}"
TIMEOUT_S="${TIMEOUT_S:-75}"

WORK="$(mktemp -d "${TMPDIR:-/tmp}/cubit-full-upgrade.XXXXXX")"
SWTPM_PID=""
cleanup() {
    if [ -n "$SWTPM_PID" ]; then
        kill "$SWTPM_PID" 2>/dev/null || true
        wait "$SWTPM_PID" 2>/dev/null || true
    fi
    rm -rf "$WORK"
}
trap cleanup EXIT

SB_TOOL="$ROOT_DIR/tools/cubit_secureboot.py"
SIGN_TOOL="$ROOT_DIR/tools/sign_kernel.py"
CCL_MANIFEST="$ROOT_DIR/userspace/ccl/build/manifest/ccl-manifest"
CCL_SIGN="$ROOT_DIR/userspace/ccl/build/sign/ccl-sign"

QEMU_SHARE="$(dirname "$(readlink -f "$(command -v qemu-system-x86_64)")")/../share/qemu"
SB_CODE="$QEMU_SHARE/edk2-x86_64-secure-code.fd"
SB_VARS_TMPL="$QEMU_SHARE/edk2-i386-vars.fd"
ACCEL_ARGS=()
if [ -r /dev/kvm ] && [ -w /dev/kvm ]; then
    ACCEL_ARGS=(-accel kvm)
fi

echo "=== 1. Building cubit-boot, upgrade-driver.app, Kernel B (0.2.0) & Kernel A (0.1.0) ==="
make -C "$ROOT_DIR/boot" all >/dev/null

# Build upgrade-driver.app manifest + Ada binary + SIGN-001 signature
mkdir -p "$TEST_DIR/build/generated"
"$CCL_MANIFEST" \
    "$ROOT_DIR/userspace/ccl/catalogs/native-runtime-services.ccl" \
    "$TEST_DIR/manifest.ccl" \
    --startup-output "$TEST_DIR/build/generated/startup.ads" \
    > "$TEST_DIR/build/manifest.S"
"$CUBIT_GNAT/bin/x86_64-unknown-linux-musl-gcc" -B"$CUBIT_BINUTILS/bin/" \
    -c "$TEST_DIR/build/manifest.S" -o "$TEST_DIR/build/manifest.o"
(cd "$ROOT_DIR/kernel" && \
    GPRBUILD_LIBEXEC="$(dirname "$(alr exec -- which gprbuild)")/../libexec/gprbuild" && \
    alr exec -- gprbuild -p -q \
        --config="$ROOT_DIR/userspace/toolchain/gnat-15.cgpr" \
        -XCUBIT_GNAT="$CUBIT_GNAT" -XCUBIT_BINUTILS="$CUBIT_BINUTILS" \
        -XCUBIT_GPRBIND="$GPRBUILD_LIBEXEC/gprbind" \
        -XCUBIT_GPRLIB="$GPRBUILD_LIBEXEC/gprlib" \
        -XCUBIT_RUNTIME="$ROOT_DIR/userspace/runtime" \
        -XCUBIT_SOURCE_ROOT="$ROOT_DIR" \
        -P "$TEST_DIR/upgrade_driver.gpr")
"$CCL_SIGN" sign --signing "$SIGNING_DIR" \
    "$TEST_DIR/build/upgrade-driver.app" "$WORK/upgrade-driver.app"

# Build Kernel C (0.2.1, SVN=2), Kernel B (0.2.0, SVN=1), and Kernel A (0.1.0, SVN=1)
make -C "$ROOT_DIR/kernel" KERNEL_VERSION=0.2.1 KERNEL_SECURITY_VERSION=2 KERNEL_LOG_RECORDS=2048 cubit_kernel >/dev/null
cp "$ROOT_DIR/kernel/cubit_kernel" "$WORK/kernel_c.elf"
make -C "$ROOT_DIR/kernel" KERNEL_VERSION=0.2.0 KERNEL_SECURITY_VERSION=1 KERNEL_LOG_RECORDS=2048 cubit_kernel >/dev/null
cp "$ROOT_DIR/kernel/cubit_kernel" "$WORK/kernel_b.elf"
make -C "$ROOT_DIR/kernel" KERNEL_VERSION=0.1.0 KERNEL_SECURITY_VERSION=1 KERNEL_LOG_RECORDS=4096 cubit_kernel >/dev/null
cp "$ROOT_DIR/kernel/cubit_kernel" "$WORK/kernel_a.elf"

# Build distinct validly SIGN-001-signed clock-v2 and secrets-v2 binaries (same manifest, distinct SHA-256)
python3 - "$ROOT_DIR/tools" "$ROOT_DIR/kernel/isodir/boot/clock.svc" "$WORK/clock_v2.unsigned" <<'PY'
import pathlib, sys
sys.path.insert(0, sys.argv[1])
import image_debug
data = pathlib.Path(sys.argv[2]).read_bytes()
payload = image_debug.signed_payload(data)
if payload is None:
    payload = data
pathlib.Path(sys.argv[3]).write_bytes(payload + b"full-upgrade-v2\n")
PY
"$CCL_SIGN" sign --signing "$SIGNING_DIR" "$WORK/clock_v2.unsigned" "$WORK/clock_v2.svc"

python3 - "$ROOT_DIR/tools" "$ROOT_DIR/kernel/isodir/boot/secrets.svc" "$WORK/secrets_v2.unsigned" <<'PY'
import pathlib, sys
sys.path.insert(0, sys.argv[1])
import image_debug
data = pathlib.Path(sys.argv[2]).read_bytes()
payload = image_debug.signed_payload(data)
if payload is None:
    payload = data
pathlib.Path(sys.argv[3]).write_bytes(payload + b"secrets-handoff-v2\n")
PY
"$CCL_SIGN" sign --signing "$SIGNING_DIR" "$WORK/secrets_v2.unsigned" "$WORK/secrets_v2.svc"

echo "=== 2. Initializing UEFI Secure Boot PKI & Authenticode-bound Ed25519 Trust Anchor ==="
python3 "$SB_TOOL" init-pki "$WORK/cubit-pki" --prefix "CuBitOS"
python3 "$SIGN_TOOL" keygen --alg ed25519 --out-priv "$WORK/boot-anchor.key" --out-pub "$WORK/boot-anchor.pub"
python3 "$SIGN_TOOL" keygen --alg ed25519 --out-priv "$WORK/next-anchor.key" --out-pub "$WORK/next-anchor.pub"
python3 -c 'import pathlib; p=pathlib.Path("'"$WORK"'/boot-anchor.pub").read_bytes(); pathlib.Path("'"$WORK"'/BOOT.PUB").write_text(p.hex()+"\n")'

python3 "$SB_TOOL" sign-efi "$WORK/cubit-pki" "$ROOT_DIR/boot/build/BOOTX64.EFI" \
    "$WORK/BOOTX64.SIGNED.EFI" \
    --ed25519-pub "$WORK/boot-anchor.pub" \
    --next-ed25519-pub "$WORK/next-anchor.pub"

# Sign Kernel A & B with primary CBANCH01 anchor, and Kernel C (SVN=2) with
# secondary CBANCH02 rotation anchor (BOOT-001.13 zero-downtime key rotation)!
python3 "$SIGN_TOOL" sign --alg ed25519 --key "$WORK/boot-anchor.key" --kernel "$WORK/kernel_a.elf" --output "$WORK/kernel_a.cbsig"
python3 "$SIGN_TOOL" sign --alg ed25519 --key "$WORK/boot-anchor.key" --kernel "$WORK/kernel_b.elf" --output "$WORK/kernel_b.cbsig"
python3 "$SIGN_TOOL" sign --alg ed25519 --key "$WORK/next-anchor.key" --kernel "$WORK/kernel_c.elf" --output "$WORK/kernel_c.cbsig"

# Also prepare an UNSIGNED copy of Kernel B (16 bytes appended -> different hash, no .cbsig)
cp "$WORK/kernel_b.elf" "$WORK/kernel_bad.elf"
printf 'unsigned-tamper!' >> "$WORK/kernel_bad.elf"

KA_HASH="$(sha256sum "$WORK/kernel_a.elf" | awk '{print $1}')"
KB_HASH="$(sha256sum "$WORK/kernel_b.elf" | awk '{print $1}')"
KC_HASH="$(sha256sum "$WORK/kernel_c.elf" | awk '{print $1}')"
KBAD_HASH="$(sha256sum "$WORK/kernel_bad.elf" | awk '{print $1}')"
CLK_HASH="$(sha256sum "$WORK/clock_v2.svc" | awk '{print $1}')"
SEC_HASH="$(sha256sum "$WORK/secrets_v2.svc" | awk '{print $1}')"
INITRD_HASH="$(sha256sum "$ROOT_DIR/kernel/isodir/boot/initrd.img" | awk '{print $1}')"

echo "  Kernel A (0.1.0, SVN=1): $KA_HASH"
echo "  Kernel B (0.2.0, SVN=1): $KB_HASH"
echo "  Kernel C (0.2.1, SVN=2): $KC_HASH"
echo "  Kernel Bad (nosig):      $KBAD_HASH"
echo "  Clock v2:                $CLK_HASH"
echo "  Secrets v2:              $SEC_HASH"

echo "=== 3. Preparing Writable NVMe Disk with Storehouse Payloads & upgrade-driver.app ==="
cp "$ROOT_DIR/kernel/nvme_disk.img" "$WORK/nvme_upgrade.img"
printf '%s\n%s\n%s\n%s\n%s\n' "$KBAD_HASH" "$KB_HASH" "$CLK_HASH" "$KC_HASH" "$SEC_HASH" > "$WORK/upgrade-plan.txt"

"$CCL_SIGN" sign --signing "$SIGNING_DIR" --purpose generation-record "$TEST_DIR/init.ccl" "$WORK/init.ccl.signed"
debugfs -w "$WORK/nvme_upgrade.img" <<EOF >/dev/null 2>&1
rm init.ccl
write $WORK/init.ccl.signed init.ccl
rm upgrade-driver.app
write $WORK/upgrade-driver.app upgrade-driver.app
rm snapshots.svc
write $ROOT_DIR/kernel/isodir/boot/snapshots.svc snapshots.svc
rm desktop.svc
write $ROOT_DIR/kernel/isodir/boot/desktop.svc desktop.svc
rm secrets.svc
write $ROOT_DIR/kernel/isodir/boot/secrets.svc secrets.svc
rm tls.svc
write $ROOT_DIR/kernel/isodir/boot/tls.svc tls.svc
rm metrics.svc
write $ROOT_DIR/kernel/isodir/boot/metrics.svc metrics.svc
rm upgrade-plan.txt
write $WORK/upgrade-plan.txt upgrade-plan.txt
mkdir storehouse
mkdir storehouse/executables
mkdir storehouse/profiles
mkdir storehouse/profiles/system
write $WORK/kernel_a.elf storehouse/executables/base-kernel
write $WORK/kernel_a.cbsig storehouse/executables/base-kernel.cbsig
write $WORK/kernel_b.elf storehouse/executables/$KB_HASH
write $WORK/kernel_b.cbsig storehouse/executables/$KB_HASH.cbsig
write $WORK/kernel_c.elf storehouse/executables/$KC_HASH
write $WORK/kernel_c.cbsig storehouse/executables/$KC_HASH.cbsig
write $WORK/kernel_bad.elf storehouse/executables/$KBAD_HASH
write $WORK/clock_v2.svc storehouse/executables/$CLK_HASH
write $WORK/secrets_v2.svc storehouse/executables/$SEC_HASH
EOF
e2fsck -fy "$WORK/nvme_upgrade.img" >/dev/null 2>&1 || true

echo "=== 4. Enrolling CuBit Secure Boot CA (db -> KEK -> PK) in OVMF SMM NVRAM ==="
cp "$SB_VARS_TMPL" "$WORK/vars.fd"
chmod u+w "$WORK/vars.fd"

truncate -s 64M "$WORK/esp.img"
mformat -i "$WORK/esp.img" -F -v "CUBITESP" ::
mmd -i "$WORK/esp.img" ::/EFI ::/EFI/BOOT ::/EFI/CUBIT ::/EFI/CUBIT/KEYS ::/BOOT
mcopy -i "$WORK/esp.img" "$WORK/BOOTX64.SIGNED.EFI" ::/EFI/BOOT/BOOTX64.EFI
mcopy -i "$WORK/esp.img" "$WORK/kernel_a.elf" ::/BOOT/KERNEL
mcopy -i "$WORK/esp.img" "$ROOT_DIR/kernel/isodir/boot/initrd.img" ::/BOOT/INITRD.IMG
mcopy -i "$WORK/esp.img" "$WORK/cubit-pki/DB.AUT" ::/EFI/CUBIT/KEYS/DB.AUT
mcopy -i "$WORK/esp.img" "$WORK/cubit-pki/KEK.AUT" ::/EFI/CUBIT/KEYS/KEK.AUT
mcopy -i "$WORK/esp.img" "$WORK/cubit-pki/PK.AUT" ::/EFI/CUBIT/KEYS/PK.AUT
mcopy -i "$WORK/esp.img" "$WORK/cubit-pki/CA.FPR" ::/EFI/CUBIT/KEYS/CA.FPR

cat > "$WORK/BOOT.CCL" <<EOF
(cubit-boot v1
  (default 1)
  (timeout 0)
  (mode normal)
  (fast-boot true)
  (require-digests true)
  (generation 1
    (kernel "\\\\BOOT\\\\KERNEL")
    (initrd "\\\\BOOT\\\\INITRD.IMG")
    (kernel-sha256 "$KA_HASH")
    (initrd-sha256 "$INITRD_HASH")
    (security-version 1)
    (label "CuBitOS SecureBoot Live Upgrade")))
EOF
python3 "$SB_TOOL" sign-manifest "$WORK/boot-anchor.key" "$WORK/BOOT.CCL" "$WORK/BOOT.SIG"
mcopy -i "$WORK/esp.img" "$WORK/BOOT.CCL" ::/EFI/CUBIT/BOOT.CCL
mcopy -i "$WORK/esp.img" "$WORK/BOOT.PUB" ::/EFI/CUBIT/BOOT.PUB
mcopy -i "$WORK/esp.img" "$WORK/BOOT.SIG" ::/EFI/CUBIT/BOOT.SIG

# Interactive Setup Mode enrollment ('y' -> db/KEK/PK -> Warm_Reboot)
ENROLL_SOCK="$WORK/enroll.mon"
ENROLL_LOG="$WORK/enroll.log"
qemu-system-x86_64 \
    -machine q35,smm=on "${ACCEL_ARGS[@]}" -m 512M \
    -global driver=cfi.pflash01,property=secure,value=on \
    -display none -no-reboot -serial "file:$ENROLL_LOG" \
    -monitor "unix:$ENROLL_SOCK,server=on,wait=off" \
    -drive "if=pflash,format=raw,unit=0,readonly=on,file=$SB_CODE" \
    -drive "if=pflash,format=raw,unit=1,file=$WORK/vars.fd" \
    -drive "file=$WORK/esp.img,if=none,id=esp,format=raw" \
    -device virtio-blk-pci,drive=esp,bootindex=0 &
QPID=$!
for _ in $(seq 1 120); do
    if grep -qaF "Install CuBit Secure Boot CA" "$ENROLL_LOG" 2>/dev/null; then
        break
    fi
    sleep 0.1
done
sleep 0.3
python3 - "$ENROLL_SOCK" <<'PY'
import socket, sys, time
s = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
s.connect(sys.argv[1])
time.sleep(0.1)
s.sendall(b"sendkey y\n")
s.close()
PY
for _ in $(seq 1 120); do
    if ! kill -0 "$QPID" 2>/dev/null; then
        break
    fi
    sleep 0.1
done
kill "$QPID" 2>/dev/null || true
wait "$QPID" 2>/dev/null || true
grep -qaF "CUBIT-BOOT: SECUREBOOT ENROLLED; REBOOTING" "$ENROLL_LOG"
echo "  OVMF SMM Secure Boot CA enrolled OK."

echo "=== 5. Booting 4-CPU CuBit under SecureBoot=on + TPM2 CRB + i6300esb Watchdog (Userspace Full Upgrade E2E) ==="
TPM_SOCK="$WORK/tpm.sock"
TPM_LOG="$WORK/tpm.log"
python3 "$ROOT_DIR/tools/mock_swtpm.py" --socket "$TPM_SOCK" --log "$TPM_LOG" &
SWTPM_PID=$!
for _ in $(seq 1 50); do
    [ -S "$TPM_SOCK" ] && break
    sleep 0.1
done
SERIAL_LOG="$WORK/serial.log"
qemu-system-x86_64 \
    -machine q35,smm=on "${ACCEL_ARGS[@]}" -cpu Broadwell,vendor=GenuineIntel \
    -smp "$SMP_CPUS" -m 1536M \
    -global driver=cfi.pflash01,property=secure,value=on \
    -chardev "socket,id=chrtpm,path=$TPM_SOCK" \
    -tpmdev emulator,id=tpm0,chardev=chrtpm \
    -device tpm-crb,tpmdev=tpm0 \
    -device i6300esb -watchdog-action reset \
    -display none -no-reboot -serial "file:$SERIAL_LOG" \
    -drive "if=pflash,format=raw,unit=0,readonly=on,file=$SB_CODE" \
    -drive "if=pflash,format=raw,unit=1,file=$WORK/vars.fd" \
    -drive "file=$WORK/esp.img,if=none,id=esp,format=raw" \
    -device ide-hd,drive=esp,bootindex=0 \
    -netdev user,id=net0 \
    -device virtio-net-pci,netdev=net0 \
    -drive "file=$WORK/nvme_upgrade.img,if=none,id=nvme0,format=raw" \
    -device nvme,drive=nvme0,serial=cubit-upgrade &
QPID=$!

FOUND=0
for _ in $(seq 1 "$((TIMEOUT_S * 5))"); do
    if grep -qaF "FULL-SYSTEM REBOOTLESS UPGRADE + ROLLBACK (USERSPACE-DRIVEN): PASS" "$SERIAL_LOG" 2>/dev/null; then
        FOUND=1
        break
    fi
    if grep -qaF "full-upgrade: FAIL:" "$SERIAL_LOG" 2>/dev/null; then
        break
    fi
    if ! kill -0 "$QPID" 2>/dev/null; then
        break
    fi
    sleep 0.2
done
sleep 1
kill "$QPID" 2>/dev/null || true
wait "$QPID" 2>/dev/null || true

echo "=== Serial Output (Key Markers) ==="
tr -d '\r' < "$SERIAL_LOG" | grep -aE "cubit-boot: SecureBoot|TrustAnchor|BOOT\.CCL Ed25519|TPM2|Boot trust anchor|HOT-SWAP:|hot-swap:|FS Handoff:|procmgr:.*(init\.ccl|CAP_KERNEL_UPGRADE|hot-swap|switch|FS handoff)|snapshots:|full-upgrade:|PANIC|EXCEPTION|double fault" || true

if [ "$FOUND" -ne 1 ]; then
    echo "=== FULL SERIAL LOG TAIL (last 120 lines) ==="
    tr -d '\r' < "$SERIAL_LOG" | tail -n 120
    echo "FAIL: Full-system rebootless upgrade E2E did not pass!" >&2
    exit 1
fi

for marker in \
    "cubit-boot: SecureBoot=on SetupMode=off" \
    "cubit-boot: TrustAnchor=embedded (Ed25519 key_id=" \
    "cubit-boot: NextTrustAnchor=embedded (Ed25519 key_id=" \
    "Boot trust anchor enrolled: Ed25519 key_id=" \
    "Boot rotation trust anchor enrolled: Ed25519 key_id=" \
    "embedded=true SecureBoot=on min_svn=1 (LOCKED)" \
    "ACPI: TPM2 table accepted (method=7" \
    "TPM2: online (CRB" \
    "TPM2: PolicyPCR + PolicyAuthorize hardware self-check PASS (tampered PCR refused)" \
    "procmgr: init.ccl SIGN-001 verified OK" \
    "Check 1 PASS: unsigned kernel REFUSED fail-closed" \
    "HOT-SWAP: inherited boot trust anchor (Ed25519 key_id=" \
    "HOT-SWAP: TPM2 PCR 11 extended (updates=" \
    "Check 2 PASS: live userspace-driven kernel hot-swap 0.1.0 -> 0.2.0" \
    "Check 3 PASS: clock.svc live-replaced" \
    "Check 4 PASS: atomic multi-component rollback" \
    "hot-swap: verified candidate via CBANCH02 rotation anchor!" \
    "hot-swap: candidate kernel security-version downgrade REFUSED (svn=1 < floor=2)" \
    "Check 5 PASS: live SVN=2 floor enforced (validly signed SVN=1 downgrade REFUSED:" \
    "Check 6 PASS: live filesystem.svc SHA-384 handoff verified (" \
    "Check 7 PASS: LIVE nvme.drv hot-swap complete (" \
    "Check 8 PASS: live desktop.svc SHA-384 stateful handoff + adopt verified (" \
    "Check 9 PASS: LIVE secrets.svc encrypted-at-rest-only SHA-384 handoff & live PID replacement verified (" \
    "Check 10 PASS: live tls.svc SHA-384 FIPS policy handoff + adopt verified (" \
    "Check 11 PASS: LIVE netmgr.svc hot-swap + SHA-384 Net_Handoff_ABI verified (" \
    "Check 12 PASS: live procmgr.svc + devmgr.svc Root_Handoff_ABI SHA-384 verified (" \
    "FULL-SYSTEM REBOOTLESS UPGRADE + ROLLBACK (USERSPACE-DRIVEN): PASS"; do
    if ! grep -qaF "$marker" "$SERIAL_LOG"; then
        echo "FAIL: missing required marker: $marker" >&2
        exit 1
    fi
done

echo "=== 6. Negative Check: Unsigned init.ccl REFUSED Fail-Closed under SecureBoot=on ==="
cp "$WORK/nvme_upgrade.img" "$WORK/nvme_unsigned_init.img"
debugfs -w "$WORK/nvme_unsigned_init.img" <<EOF >/dev/null 2>&1
rm init.ccl
write $TEST_DIR/init.ccl init.ccl
EOF
NEG_LOG="$WORK/serial_neg_init.log"
qemu-system-x86_64 \
    -machine q35,smm=on "${ACCEL_ARGS[@]}" -cpu Broadwell,vendor=GenuineIntel \
    -smp 2 -m 1024M \
    -global driver=cfi.pflash01,property=secure,value=on \
    -display none -no-reboot -serial "file:$NEG_LOG" \
    -drive "if=pflash,format=raw,unit=0,readonly=on,file=$SB_CODE" \
    -drive "if=pflash,format=raw,unit=1,file=$WORK/vars.fd" \
    -drive "file=$WORK/esp.img,if=none,id=esp,format=raw" \
    -device ide-hd,drive=esp,bootindex=0 \
    -drive "file=$WORK/nvme_unsigned_init.img,if=none,id=nvme0,format=raw" \
    -device nvme,drive=nvme0,serial=cubit-upgrade &
QPID=$!
NEG_OK=0
for _ in $(seq 1 100); do
    if grep -qaF "SECURITY REFUSAL: unsigned init.ccl refused under Secure Boot" "$NEG_LOG" 2>/dev/null; then
        NEG_OK=1
        break
    fi
    if ! kill -0 "$QPID" 2>/dev/null; then
        break
    fi
    sleep 0.2
done
kill "$QPID" 2>/dev/null || true
wait "$QPID" 2>/dev/null || true
if [ "$NEG_OK" -ne 1 ]; then
    echo "FAIL: unsigned init.ccl was NOT refused fail-closed under SecureBoot=on!" >&2
    tr -d '\r' < "$NEG_LOG" | tail -n 60
    exit 1
fi
if grep -qaF "full-upgrade:" "$NEG_LOG" 2>/dev/null; then
    echo "FAIL: upgrade-driver.app ran despite unsigned init.ccl!" >&2
    exit 1
fi
echo "  Unsigned init.ccl REFUSED fail-closed under SecureBoot=on OK."

echo "========================================================================"
echo "FULL-SYSTEM REBOOTLESS UPGRADE + ATOMIC ROLLBACK UNDER LIVE SECUREBOOT=ON (-smp $SMP_CPUS): PASS"
echo "========================================================================"
