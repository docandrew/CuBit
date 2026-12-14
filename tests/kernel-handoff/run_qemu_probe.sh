#!/usr/bin/env bash
# Live 4-CPU KVM QEMU hot-swap probe (Slice 2A):
#   1. Builds Kernel B (distinct KERNEL_LOG_RECORDS=2048 -> distinct Build.HASH & binary)
#   2. Builds Kernel A (default KERNEL_LOG_RECORDS=4096)
#   3. Creates UEFI ESP with Kernel A + Kernel B as extra module "hotswap-next-kernel"
#   4. Boots 4-CPU KVM QEMU + OVMF and asserts:
#      - Kernel A stages Kernel B via shared SPARK ELF_Loader at Kernel_Phys_Delta /= 0
#      - W^X P4[508] trampoline jumps into relocated Kernel B (CUBITH01 -> adainit -> kmain)
#      - Kernel B's Build.HASH differs from Kernel A's Build.HASH
#      - Kernel B passes K2P/P2K + Mem_mgr elaboration check & SPARK Admit_Capsule_Structure
#      - Layer-1 abort-back lands cleanly in Kernel A and completes 4-CPU SMP boot!
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
TMP_DIR="$(mktemp -d /tmp/cubit-hotswap-probe.XXXXXX)"
trap 'rm -rf "$TMP_DIR"' EXIT

echo "=== Building Kernel B (KERNEL_LOG_RECORDS=2048) ==="
make -C "$ROOT_DIR/kernel" KERNEL_LOG_RECORDS=2048 cubit_kernel >/dev/null
cp "$ROOT_DIR/kernel/cubit_kernel" "$TMP_DIR/cubit_kernel_b"
SHA_B="$(sha256sum "$TMP_DIR/cubit_kernel_b" | awk '{print $1}')"

echo "=== Building Kernel A (default KERNEL_LOG_RECORDS=4096) ==="
make -C "$ROOT_DIR/kernel" KERNEL_LOG_RECORDS=4096 cubit_kernel >/dev/null
cp "$ROOT_DIR/kernel/cubit_kernel" "$TMP_DIR/cubit_kernel_a"
SHA_A="$(sha256sum "$TMP_DIR/cubit_kernel_a" | awk '{print $1}')"

echo "Kernel A ELF SHA-256: $SHA_A"
echo "Kernel B ELF SHA-256: $SHA_B"
if [ "$SHA_A" = "$SHA_B" ]; then
    echo "FAIL: expected distinct ELF binaries between Kernel A and Kernel B" >&2
    exit 1
fi

OVMF="$(python3 "$ROOT_DIR/tools/make_cubit_esp.py" --print-ovmf)"
python3 "$ROOT_DIR/tools/make_cubit_esp.py" \
    --efi "$ROOT_DIR/boot/build/BOOTX64.EFI" \
    --kernel "$TMP_DIR/cubit_kernel_a" \
    --initrd "$ROOT_DIR/kernel/isodir/boot/initrd.img" \
    --extra-module "$TMP_DIR/cubit_kernel_b" hotswap-next-kernel \
    --output "$TMP_DIR/esp.img"

echo "=== Booting 4-CPU KVM QEMU + OVMF ==="
timeout 15 qemu-system-x86_64 \
    -enable-kvm -machine q35 -cpu Broadwell,vendor=GenuineIntel \
    -smp 4 -m 512M -display none -no-reboot \
    -drive if=pflash,format=raw,unit=0,readonly=on,file="$OVMF" \
    -drive file="$TMP_DIR/esp.img",if=none,id=esp,format=raw \
    -device ahci,id=ahci -device ide-hd,drive=esp,bus=ahci.0 \
    -serial file:"$TMP_DIR/serial.log" 2>/dev/null || true

LOG="$TMP_DIR/serial.log"
grep -E "HOT-SWAP|hot-swap|Source Hash:|SMP ready|Starting scheduler" "$LOG" || true

require() {
    if ! grep -Fq "$1" "$LOG"; then
        echo "FAIL: missing expected serial line: $1" >&2
        tail -n 60 "$LOG" >&2
        exit 1
    fi
}

require "HOT-SWAP PROBE: found boot module 'hotswap-next-kernel'"
require "HOT-SWAP: entered relocated kernel (CUBITH01)!"
require "HOT-SWAP: Kernel_Log_Records=2048"
require "HOT-SWAP: Phase-A capsule ADMITTED!"
require "HOT-SWAP: relocation & Mem_mgr elaboration K2P self-check PASS!"
require "hot-swap: Layer-1 abort-back landed cleanly in old kernel!"
require "HOT-SWAP PROBE: Stage -> W^X Cutover -> Relocated Kernel B -> Layer-1 Abort-Back PASS!"
require "SMP ready logical= 3"
require "Starting scheduler on CPU 0"

echo "=== LIVE QEMU TWO-KERNEL HOT-SWAP PROBE: PASS ==="
