#!/usr/bin/env bash
# BOOT-001.1 end-to-end smoke test:
#   1. Builds Pure Ada/SPARK cubit-boot (BOOTX64.EFI) using CuBit's GNAT 15.3 + tools/elf2pe
#   2. Creates a GPT/FAT32 ESP image containing /EFI/BOOT/BOOTX64.EFI and /EFI/CUBIT/BOOT.CCL
#   3. Boots it in QEMU + OVMF (edk2-x86_64-code.fd) and verifies console/GOP/memory-map/CCL markers
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "$0")/../.." && pwd)"
WORK="$(mktemp -d "${TMPDIR:-/tmp}/cubit-boot-test.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT

echo "=== Building cubit-boot (BOOTX64.EFI) ==="
make -C "$ROOT_DIR/boot" all

EFI_BIN="$ROOT_DIR/boot/build/BOOTX64.EFI"
test -s "$EFI_BIN"

echo "=== Inspecting PE32+ image ==="
file "$EFI_BIN" || true

# Build a 64 MiB raw FAT32 ESP image (OVMF boots raw FAT32 volumes directly too)
ESP_IMG="$WORK/esp.img"
truncate -s 64M "$ESP_IMG"
mformat -i "$ESP_IMG" -F -v "CUBITESP" ::
mmd -i "$ESP_IMG" ::/EFI ::/EFI/BOOT ::/EFI/CUBIT
mcopy -i "$ESP_IMG" "$EFI_BIN" ::/EFI/BOOT/BOOTX64.EFI

cat > "$WORK/BOOT.CCL" <<'EOF'
# CuBit declarative UEFI boot manifest (BOOT-001.1 self-test)
(cubit-boot v1
  (default 1)
  (timeout 0)
  (mode self-test)
  (generation 1
    (kernel "\\BOOT\\KERNEL")
    (initrd "\\BOOT\\INITRD.IMG")
    (label "CuBit Generation 1")))
EOF
mcopy -i "$ESP_IMG" "$WORK/BOOT.CCL" ::/EFI/CUBIT/BOOT.CCL

QEMU_SHARE="$(dirname "$(readlink -f "$(command -v qemu-system-x86_64)")")/../share/qemu"
FIRMWARE="$QEMU_SHARE/edk2-x86_64-code.fd"
LOG="$WORK/ovmf.log"

echo "=== Booting BOOTX64.EFI under QEMU + OVMF ==="
ACCEL_ARGS=()
if [ -r /dev/kvm ] && [ -w /dev/kvm ]; then
    ACCEL_ARGS=(-accel kvm)
fi

timeout 30 qemu-system-x86_64 \
    -machine q35 "${ACCEL_ARGS[@]}" -m 512M \
    -display none -no-reboot -serial "file:$LOG" \
    -drive "if=pflash,format=raw,unit=0,readonly=on,file=$FIRMWARE" \
    -drive "file=$ESP_IMG,if=none,id=esp,format=raw" \
    -device virtio-blk-pci,drive=esp,bootindex=0 || true

echo "=== Serial Output ==="
tr -d '\r' < "$LOG"
echo "====================="

PASS=1
for MARKER in \
    "cubit-boot v" \
    "cubit-boot: memory map" \
    "cubit-boot: read \\EFI\\CUBIT\\BOOT.CCL" \
    "cubit-boot: manifest mode=self-test default=gen-1 timeout=0s generations=1" \
    "cubit-boot: selected kernel=\\BOOT\\KERNEL initrd=\\BOOT\\INITRD.IMG label=\"CuBit Generation 1\"" \
    "CUBIT-BOOT: PASS"; do
    if ! grep -qaF "$MARKER" "$LOG"; then
        echo "FAIL: missing expected marker: $MARKER" >&2
        PASS=0
    fi
done

if [ "$PASS" -ne 1 ]; then
    exit 1
fi
echo "BOOT-001.1 OVMF E2E: PASS"
