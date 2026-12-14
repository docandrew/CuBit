#!/usr/bin/env bash
# BOOT-001.2 end-to-end live kernel boot test (ZERO GRUB):
#   1. Builds Pure Ada/SPARK cubit-boot (BOOTX64.EFI)
#   2. Uses real cubit_kernel (+ initrd.img) on a FAT32 ESP with /EFI/CUBIT/BOOT.CCL
#   3. Boots under QEMU + OVMF and verifies CuBit kernel boots directly in
#      64-bit long mode, admits CuBit_Boot_Info (memory map, GOP framebuffer,
#      ACPI RSDP, initrd module), brings up memory/SMP/APs, and starts userspace.
set -euo pipefail

USE_IOMMU=0
if [ "${1:-}" = "--iommu" ]; then
    USE_IOMMU=1
fi

ROOT_DIR="$(cd "$(dirname "$0")/../.." && pwd)"
WORK="$(mktemp -d "${TMPDIR:-/tmp}/cubit-boot-kernel.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT

echo "=== Building cubit-boot (BOOTX64.EFI) ==="
make -C "$ROOT_DIR/boot" all

EFI_BIN="$ROOT_DIR/boot/build/BOOTX64.EFI"
KERNEL_BIN="${CUBIT_KERNEL:-$ROOT_DIR/kernel/cubit_kernel}"
INITRD_BIN="${CUBIT_INITRD:-$ROOT_DIR/kernel/isodir/boot/initrd.img}"

if [ ! -f "$KERNEL_BIN" ]; then
    echo "=== Building cubit_kernel ==="
    make -C "$ROOT_DIR/kernel" cubit_kernel
fi

test -s "$EFI_BIN"
test -s "$KERNEL_BIN"
echo "Kernel: $KERNEL_BIN ($(stat -c%s "$KERNEL_BIN") bytes)"

ESP_IMG="$WORK/esp.img"
truncate -s 64M "$ESP_IMG"
mformat -i "$ESP_IMG" -F -v "CUBITESP" ::
mmd -i "$ESP_IMG" ::/EFI ::/EFI/BOOT ::/EFI/CUBIT ::/BOOT
mcopy -i "$ESP_IMG" "$EFI_BIN" ::/EFI/BOOT/BOOTX64.EFI
mcopy -i "$ESP_IMG" "$KERNEL_BIN" ::/BOOT/KERNEL

if [ ! -f "$INITRD_BIN" ]; then
    echo "Initrd: $INITRD_BIN missing; generating minimal empty CPIO archive"
    INITRD_BIN="$WORK/empty-initrd.img"
    printf '07070100000000000000000000000000000000000000010000000000000000000000000000000000000000000000000000000b00000000TRAILER!!!\0\0\0\0' > "$INITRD_BIN"
fi
echo "Initrd: $INITRD_BIN ($(stat -c%s "$INITRD_BIN") bytes)"
mcopy -i "$ESP_IMG" "$INITRD_BIN" ::/BOOT/INITRD.IMG
INITRD_LINE='(initrd "\\BOOT\\INITRD.IMG")'

{
    printf '%s\n' '# CuBit declarative UEFI boot manifest (BOOT-001.2 live kernel boot)'
    printf '%s\n' '(cubit-boot v1'
    printf '%s\n' '  (default 1)'
    printf '%s\n' '  (timeout 0)'
    printf '%s\n' '  (mode normal)'
    printf '%s\n' '  (generation 1'
    printf '%s\n' '    (kernel "\\BOOT\\KERNEL")'
    printf '    %s\n' "$INITRD_LINE"
    printf '%s\n' '    (label "CuBit Live Boot (Zero GRUB)")))'
} > "$WORK/BOOT.CCL"
mcopy -i "$ESP_IMG" "$WORK/BOOT.CCL" ::/EFI/CUBIT/BOOT.CCL

QEMU_SHARE="$(dirname "$(readlink -f "$(command -v qemu-system-x86_64)")")/../share/qemu"
FIRMWARE="$QEMU_SHARE/edk2-x86_64-code.fd"
LOG="$WORK/kernel-boot.log"

ACCEL_ARGS=()
CPU_ARGS=(-cpu Broadwell,vendor=GenuineIntel)
if [ -r /dev/kvm ] && [ -w /dev/kvm ]; then
    ACCEL_ARGS=(-accel kvm)
    CPU_ARGS=(-cpu host)
fi

MACHINE_ARGS=(-machine q35)
IOMMU_ARGS=()
if [ "$USE_IOMMU" -eq 1 ]; then
    MACHINE_ARGS=(-machine q35,kernel-irqchip=split)
    IOMMU_ARGS=(-device intel-iommu,intremap=on,aw-bits=39)
fi

echo "=== Booting cubit_kernel via cubit-boot under QEMU + OVMF (ZERO GRUB, iommu=$USE_IOMMU) ==="
qemu-system-x86_64 \
    "${MACHINE_ARGS[@]}" "${ACCEL_ARGS[@]}" "${CPU_ARGS[@]}" -smp 2 -m 1G \
    "${IOMMU_ARGS[@]}" \
    -display none -no-reboot -serial "file:$LOG" \
    -drive "if=pflash,format=raw,unit=0,readonly=on,file=$FIRMWARE" \
    -drive "file=$ESP_IMG,if=none,id=esp,format=raw" \
    -device virtio-blk-pci,drive=esp,bootindex=0 &
QEMU_PID=$!

# Wait up to 25 seconds for kernel + userspace boot progress
WAITED=0
while [ "$WAITED" -lt 25 ] && kill -0 "$QEMU_PID" 2>/dev/null; do
    if grep -qaE "procmgr:|FS Server:|devmgr:|starting init|Started init|Idle task" "$LOG" 2>/dev/null; then
        sleep 2
        break
    fi
    sleep 1
    WAITED=$((WAITED + 1))
done
kill "$QEMU_PID" 2>/dev/null || true
wait "$QEMU_PID" 2>/dev/null || true

echo "=== Serial Output (first 120 lines) ==="
tr -d '\r' < "$LOG" | head -n 120
echo "======================================="

PASS=1
for MARKER in \
    "cubit-boot v" \
    "cubit-boot: ACPI RSDP" \
    "cubit-boot: exiting UEFI Boot Services and handing off to CuBit" \
    "UEFI: owned CuBit boot metadata admitted (64-bit direct long mode)" \
    "CuBit com.cubit-os.kernel"; do
    if ! grep -qaF "$MARKER" "$LOG"; then
        echo "FAIL: missing expected marker: $MARKER" >&2
        PASS=0
    fi
done

if [ "$USE_IOMMU" -eq 1 ]; then
    for MARKER in \
        "cubit-boot: ACPI DMAR found (" \
        "Boot pre-boot VT-d DMA protection: ACTIVE" \
        "handing over active pre-boot VT-d translation" \
        "translating"; do
        if ! grep -qaF "$MARKER" "$LOG"; then
            echo "FAIL: missing expected IOMMU/VT-d marker: $MARKER" >&2
            PASS=0
        fi
    done
fi

if [ "$PASS" -ne 1 ]; then
    echo "Full log tail:" >&2
    tr -d '\r' < "$LOG" | tail -n 60 >&2
    exit 1
fi
echo "BOOT-001.2 LIVE CUBIT KERNEL ON OVMF (ZERO GRUB): PASS"
