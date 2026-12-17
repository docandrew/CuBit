#!/usr/bin/env bash
# Slice-2B-2 AArch64 Live Userspace-Preserving Hot-Swap QEMU HVF Proof:
#   - Builds signed AArch64 Kernel A (0.1.0), Kernel B (0.2.0), and (when
#     CHAINED_SWAP=1) rollback Kernel C (0.1.1).
#   - Packs Ed25519 trust anchor + signed ELF(s) into a `hotswap-bundle` module
#     with the full AArch64 userspace initrd (`initrd.img`) and NVMe disk.
#   - Boots under Apple Silicon HVF (`-M virt,gic-version=3,msi=gicv2m -smp 4`),
#     lets userspace services & shell come up, executes live 24-section hot-swap
#     cutover into relocated Kernel B (0.2.0) while preserving all userspace
#     processes across kernel replacement, verifies SMP AP rendezvous (`mask=`),
#     and exercises `Confirm_Healthy` (plus Layer-2 rollback when CHAINED_SWAP=1).
#   - Set SBSA_WDT=1 to include `-device sbsa-gwdt` and verify ACPI GTDT parsing +
#     ARM SBSA Generic Watchdog Arm/Disarm.
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "$0")/../.." && pwd)"
cd "$ROOT_DIR"

CHAINED_SWAP="${CHAINED_SWAP:-0}"
SBSA_WDT="${SBSA_WDT:-0}"
TMP_DIR="$(mktemp -d /tmp/cubit_hotswap_a64_live.XXXXXX)"
trap 'rm -rf "$TMP_DIR"' EXIT

echo "=== Building AArch64 Kernel A (0.1.0), Kernel B (0.2.0), userspace initrd, and NVMe disk ==="
make -C kernel cubit-boot-aarch64
make -C kernel isodir-aarch64/boot/initrd.img nvme_disk_aarch64.img
rm -f kernel/build-aarch64/build_ads.stamp
make -C kernel cubit_kernel_aarch64 KERNEL_VERSION=0.1.0 KERNEL_SECURITY_VERSION=1
cp kernel/cubit_kernel_aarch64 "$TMP_DIR/kernel_a"

make -C kernel clean-kernel-aarch64 2>/dev/null || rm -f kernel/build-aarch64/build_ads.stamp
make -C kernel cubit_kernel_aarch64 KERNEL_VERSION=0.2.0 KERNEL_SECURITY_VERSION=2
cp kernel/cubit_kernel_aarch64 "$TMP_DIR/kernel_b"

python3 tools/sign_kernel.py keygen --alg ed25519 \
  --out-priv "$TMP_DIR/ed25519.pem" --out-pub "$TMP_DIR/ed25519.pub"
python3 tools/sign_kernel.py sign --alg ed25519 \
  --key "$TMP_DIR/ed25519.pem" --kernel "$TMP_DIR/kernel_b" --output "$TMP_DIR/kernel_b.sig"

ROLLBACK_ARGS=()
if [[ "$CHAINED_SWAP" == "1" ]]; then
  make -C kernel clean-kernel-aarch64 2>/dev/null || rm -f kernel/build-aarch64/build_ads.stamp
  make -C kernel cubit_kernel_aarch64 KERNEL_VERSION=0.1.1 KERNEL_SECURITY_VERSION=2
  cp kernel/cubit_kernel_aarch64 "$TMP_DIR/kernel_c"
  python3 tools/sign_kernel.py sign --alg ed25519 \
    --key "$TMP_DIR/ed25519.pem" --kernel "$TMP_DIR/kernel_c" --output "$TMP_DIR/kernel_c.sig"
  ROLLBACK_ARGS=("$TMP_DIR/kernel_c" "$TMP_DIR/kernel_c.sig")
fi

echo "=== Packing signed hotswap-bundle (CHAINED_SWAP=$CHAINED_SWAP, SBSA_WDT=$SBSA_WDT) ==="
python3 - "$TMP_DIR/hotswap.bundle" "$TMP_DIR/ed25519.pub" \
  "$TMP_DIR/kernel_b" "$TMP_DIR/kernel_b.sig" "${ROLLBACK_ARGS[@]}" << 'PYEOF'
import struct, sys
from pathlib import Path

out_path = Path(sys.argv[1])
items = [
    (1, Path(sys.argv[2]).read_bytes()),
    (2, Path(sys.argv[3]).read_bytes()),
    (3, Path(sys.argv[4]).read_bytes()),
]
if len(sys.argv) >= 7:
    items.append((4, Path(sys.argv[5]).read_bytes()))
    items.append((5, Path(sys.argv[6]).read_bytes()))

def align8(n):
    return (n + 7) & ~7

hdr_size = 16 + len(items) * 24
cursor = align8(hdr_size)
entries = []
blobs = bytearray(cursor)
for kind, data in items:
    entries.append((kind, cursor, len(data)))
    blobs.extend(data)
    pad = align8(len(data)) - len(data)
    blobs.extend(b"\x00" * pad)
    cursor += len(data) + pad

struct.pack_into("<QQ", blobs, 0, 0x4342_424E_444C_3031, len(items))
for i, (kind, off, length) in enumerate(entries):
    struct.pack_into("<QQQ", blobs, 16 + i * 24, kind, off, length)
out_path.write_bytes(blobs)
print(f"packed {out_path} ({len(blobs)} B, {len(items)} items)")
PYEOF

OVMF_CODE="$(python3 tools/make_cubit_esp.py --arch aarch64 --print-ovmf)"
ESP_IMG="$TMP_DIR/esp_live.img"
NVME_IMG="$TMP_DIR/nvme_live.img"
LOG="$TMP_DIR/serial_live.log"

cp kernel/nvme_disk_aarch64.img "$NVME_IMG"
python3 tools/make_cubit_esp.py \
  --arch aarch64 \
  --efi boot/build-aarch64/BOOTAA64.EFI \
  --kernel "$TMP_DIR/kernel_a" \
  --initrd kernel/isodir-aarch64/boot/initrd.img \
  --extra-module "$TMP_DIR/hotswap.bundle" hotswap-bundle \
  --output "$ESP_IMG"

UNAME_S="$(uname -s)"
if [[ "$UNAME_S" == "Darwin" ]]; then
  ACCEL_ARGS=(-accel hvf -cpu host)
else
  ACCEL_ARGS=(-accel tcg,thread=multi -cpu cortex-a72)
fi

WDT_ARGS=()
if [[ "$SBSA_WDT" == "1" ]]; then
  WDT_ARGS=(-device sbsa-gwdt)
fi

echo "=== Running QEMU AArch64 Live Hot-Swap Test (4 CPUs, SBSA_WDT=$SBSA_WDT, CHAINED_SWAP=$CHAINED_SWAP) ==="
set +e
qemu-system-aarch64 \
  -M virt,gic-version=3,msi=gicv2m \
  "${ACCEL_ARGS[@]}" \
  "${WDT_ARGS[@]}" \
  -smp 4 \
  -m 2G \
  -drive if=pflash,format=raw,unit=0,readonly=on,file="$OVMF_CODE" \
  -drive file="$ESP_IMG",if=none,id=esp,format=raw,readonly=on \
  -device virtio-blk-pci,drive=esp,bootindex=0 \
  -drive file="$NVME_IMG",if=none,id=nvme0,format=raw \
  -device nvme,serial=cubitnvme,drive=nvme0 \
  -display none \
  -serial file:"$LOG" \
  -no-reboot &
QPID=$!
TIMEOUT_SEC=50
ELAPSED=0
while kill -0 "$QPID" 2>/dev/null && (( ELAPSED < TIMEOUT_SEC )); do
  sleep 1
  ELAPSED=$((ELAPSED + 1))
  if [[ "$CHAINED_SWAP" == "1" ]]; then
    if grep -q "HOT-SWAP: Confirm_Healthy committed (gen=2" "$LOG" 2>/dev/null; then
      sleep 2
      break
    fi
  else
    if grep -q "HOT-SWAP: Confirm_Healthy committed (gen=1" "$LOG" 2>/dev/null; then
      sleep 2
      break
    fi
  fi
done
kill "$QPID" 2>/dev/null || true
wait "$QPID" 2>/dev/null || true
set -e

echo "--- Serial tail (live_swap) ---"
tail -n 45 "$LOG" || true

require() {
  if ! grep -Fq "$1" "$LOG"; then
    echo "FAIL [live_swap]: missing expected pattern: $1" >&2
    cat "$LOG" >&2 || true
    exit 1
  fi
}

require "HOT-SWAP PROBE: enrolled FIPS 186-5 Ed25519 trust anchor (fail-closed)"
require "HOT-SWAP: verified candidate ELF signature (alg=1)"
require "HOT-SWAP LIVE PROBE: userspace is up! Triggering live userspace-preserving hot-swap..."
require "HOT-SWAP: entered relocated kernel (CUBITH01)!"
require "HOT-SWAP Phase-B: adopted live 24-section kernel state (gen=1"
require "HOT-SWAP: SMP AP transition complete"
require "HOT-SWAP: entering Scheduler on CPU 0 -> resuming live userspace!"

if [[ "$SBSA_WDT" == "1" ]]; then
  require "hot-swap: armed Layer-3 SBSA-GWDT hardware watchdog"
  require "hot-swap: disarmed Layer-3 SBSA-GWDT hardware watchdog"
fi

if [[ "$CHAINED_SWAP" == "1" ]]; then
  require "HOT-SWAP ROLLBACK PROBE: staging 'hotswap-rollback-kernel' from Awaiting_Confirm"
  require "HOT-SWAP Phase-B: adopted live 24-section kernel state (gen=2"
  require "HOT-SWAP: Confirm_Healthy committed (gen=2"
else
  require "HOT-SWAP: Confirm_Healthy committed (gen=1"
fi

if grep -Eq "PANIC|Unhandled|Data Abort|Instruction Abort|Exception|EXCEPTION" "$LOG"; then
  echo "FAIL [live_swap]: unexpected panic or exception in serial log" >&2
  cat "$LOG" >&2 || true
  exit 1
fi

echo "=== AARCH64 LIVE HOT-SWAP TEST PASSED ==="
