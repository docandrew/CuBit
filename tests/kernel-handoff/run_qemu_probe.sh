#!/usr/bin/env bash
# Live 4-CPU KVM QEMU hot-swap probes (Slice 2A + Slice 2B-1):
#   Builds two distinct kernel ELF binaries:
#     - Kernel A: default KERNEL_LOG_RECORDS=4096
#     - Kernel B: KERNEL_LOG_RECORDS=2048
#
#   Probe 1 (Slice 2A — Dry-Run + Layer-1 Abort-Back):
#     Extra boot module "hotswap-next-kernel" -> Kernel A stages Kernel B at
#     Kernel_Phys_Delta /= 0, jumps via W^X P4[508] trampoline into Kernel B,
#     Kernel B passes SPARK Admit_Capsule_Structure + K2P/P2K + Mem_mgr check,
#     triggers Layer-1 abort-back into Kernel A, and Kernel A boots 4 CPUs.
#
#   Probe 2 (Slice 2B-1 — Forward Phase-B Takeover + Full Relocated 4-CPU Boot):
#     Extra boot module "hotswap-takeover-kernel" -> Kernel A stages Kernel B at
#     Kernel_Phys_Delta /= 0, jumps via W^X P4[508] trampoline into Kernel B,
#     Kernel B commits Phase-B takeover (never returning to Kernel A!), adopts
#     SEC_PLATFORM_BOOT + persistent Kernel_Log ring, builds strict W^X kernelP4,
#     reclaims its own relocated .bss.boot_reclaim, brings up all 4 SMP CPUs via
#     the relocation-safe 0x7000 mailbox, starts userspace (devmgr/procmgr/logstore),
#     and runs CuBit OS entirely from relocated physical memory!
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

require() {
    local log="$1"
    local pattern="$2"
    if ! grep -Fq "$pattern" "$log"; then
        echo "FAIL: missing expected serial line in $log: $pattern" >&2
        tail -n 80 "$log" >&2
        exit 1
    fi
}

forbid() {
    local log="$1"
    local pattern="$2"
    if grep -Fq "$pattern" "$log"; then
        echo "FAIL: unexpected serial line in $log: $pattern" >&2
        tail -n 80 "$log" >&2
        exit 1
    fi
}

echo
echo "=== Probe 1 (Slice 2A): Dry-Run + Layer-1 Abort-Back ==="
python3 "$ROOT_DIR/tools/make_cubit_esp.py" \
    --efi "$ROOT_DIR/boot/build/BOOTX64.EFI" \
    --kernel "$TMP_DIR/cubit_kernel_a" \
    --initrd "$ROOT_DIR/kernel/isodir/boot/initrd.img" \
    --extra-module "$TMP_DIR/cubit_kernel_b" hotswap-next-kernel \
    --output "$TMP_DIR/esp-dryrun.img"

timeout 15 qemu-system-x86_64 \
    -enable-kvm -machine q35 -cpu Broadwell,vendor=GenuineIntel \
    -smp 4 -m 512M -display none -no-reboot \
    -drive if=pflash,format=raw,unit=0,readonly=on,file="$OVMF" \
    -drive file="$TMP_DIR/esp-dryrun.img",if=none,id=esp,format=raw \
    -device ahci,id=ahci -device ide-hd,drive=esp,bus=ahci.0 \
    -serial file:"$TMP_DIR/serial-dryrun.log" 2>/dev/null || true

LOG1="$TMP_DIR/serial-dryrun.log"
grep -E "HOT-SWAP|hot-swap|SMP ready|Starting scheduler" "$LOG1" || true
require "$LOG1" "HOT-SWAP PROBE: found boot module 'hotswap-next-kernel'"
require "$LOG1" "HOT-SWAP: entered relocated kernel (CUBITH01)!"
require "$LOG1" "HOT-SWAP: Kernel_Log_Records=2048"
require "$LOG1" "HOT-SWAP: Phase-A capsule ADMITTED!"
require "$LOG1" "HOT-SWAP: relocation & Mem_mgr elaboration K2P self-check PASS!"
require "$LOG1" "hot-swap: Layer-1 abort-back landed cleanly in old kernel!"
require "$LOG1" "HOT-SWAP PROBE: Stage -> W^X Cutover -> Relocated Kernel B -> Layer-1 Abort-Back PASS!"
require "$LOG1" "SMP ready logical= 3"
require "$LOG1" "Starting scheduler on CPU 0"
echo "--- Probe 1 PASS ---"

echo
echo "=== Probe 2 (Slice 2B-1): Forward Phase-B Takeover + Full Relocated 4-CPU OS Boot ==="
python3 "$ROOT_DIR/tools/make_cubit_esp.py" \
    --efi "$ROOT_DIR/boot/build/BOOTX64.EFI" \
    --kernel "$TMP_DIR/cubit_kernel_a" \
    --initrd "$ROOT_DIR/kernel/isodir/boot/initrd.img" \
    --extra-module "$TMP_DIR/cubit_kernel_b" hotswap-takeover-kernel \
    --output "$TMP_DIR/esp-takeover.img"

timeout 20 qemu-system-x86_64 \
    -enable-kvm -machine q35 -cpu Broadwell,vendor=GenuineIntel \
    -smp 4 -m 512M -display none -no-reboot \
    -drive if=pflash,format=raw,unit=0,readonly=on,file="$OVMF" \
    -drive file="$TMP_DIR/esp-takeover.img",if=none,id=esp,format=raw \
    -device ahci,id=ahci -device ide-hd,drive=esp,bus=ahci.0 \
    -serial file:"$TMP_DIR/serial-takeover.log" 2>/dev/null || true

LOG2="$TMP_DIR/serial-takeover.log"
grep -E "HOT-SWAP|hot-swap|Boot reclaim:|Modules: loaded|SMP ready|Starting scheduler|logstore|procmgr|devmgr" "$LOG2" | head -n 45 || true
require "$LOG2" "HOT-SWAP PROBE: found boot module 'hotswap-takeover-kernel' (forward Phase-B takeover)"
require "$LOG2" "HOT-SWAP: entered relocated kernel (CUBITH01)!"
require "$LOG2" "HOT-SWAP: Kernel_Log_Records=2048"
require "$LOG2" "HOT-SWAP: Phase-A capsule ADMITTED!"
require "$LOG2" "HOT-SWAP: relocation & Mem_mgr elaboration K2P self-check PASS!"
require "$LOG2" "HOT-SWAP: Phase-B early-boot takeover COMMITTED! swap_gen=1"
require "$LOG2" "HOT-SWAP: adopted persistent Kernel_Log ring (Kernel A + B lines unified)"
require "$LOG2" "Modules: loaded devmgr.svc"
require "$LOG2" "SMP ready logical= 3"
require "$LOG2" "Starting scheduler on CPU 0"
forbid "$LOG2" "Layer-1 abort-back landed cleanly in old kernel!"
forbid "$LOG2" "Last chance handler"
forbid "$LOG2" "Kernel panic"
echo "--- Probe 2 PASS ---"

echo
echo "=== ALL LIVE QEMU TWO-KERNEL HOT-SWAP PROBES: PASS ==="
