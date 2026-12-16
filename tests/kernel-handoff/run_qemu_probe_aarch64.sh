#!/usr/bin/env bash
# Slice-2A / 2B-1 AArch64 Live Kernel Hot-Swap QEMU HVF Proof:
#   Phase 1 (Dry-run probe): boots Kernel A with `hotswap-next-kernel` module ->
#     Kernel A stages & relocates Kernel B, transitions through the W^X
#     identity-mapped TTBR0 trampoline into Kernel B (Phase-A validation), then
#     triggers Layer-1 abort-back cleanly returning to intact Kernel A.
#   Phase 2 (Early takeover): boots Kernel A with `hotswap-takeover-kernel` ->
#     Kernel A cuts over forward to relocated Kernel B (0.2.0), which validates
#     SHA-384 + K2P relocation, adopts Kernel_Log & Boot_Info, runs ACPI/GICv3/
#     4-CPU SMP + Milestone-2 self-test to completion.
# Set SBSA_WDT=1 to pass `-device sbsa-gwdt` and verify ACPI GTDT parsing +
# ARM SBSA Generic Watchdog MMIO sealing / Arm / Disarm.
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "$0")/../.." && pwd)"
cd "$ROOT_DIR"

PROBE_MODE="${1:-all}" # dry | takeover | all
SBSA_WDT="${SBSA_WDT:-0}"
TMP_DIR="$(mktemp -d /tmp/cubit_hotswap_a64_probe.XXXXXX)"
trap 'rm -rf "$TMP_DIR"' EXIT

echo "=== Building AArch64 Kernel A (0.1.0), Kernel B (0.2.0), and BOOTAA64.EFI ==="
make -C kernel cubit-boot-aarch64
rm -f kernel/build-aarch64/build_ads.stamp
make -C kernel cubit_kernel_aarch64 KERNEL_VERSION=0.1.0
cp kernel/cubit_kernel_aarch64 "$TMP_DIR/kernel_a"

rm -f kernel/build-aarch64/build_ads.stamp
make -C kernel cubit_kernel_aarch64 KERNEL_VERSION=0.2.0
cp kernel/cubit_kernel_aarch64 "$TMP_DIR/kernel_b"

OVMF_CODE="$(python3 tools/make_cubit_esp.py --arch aarch64 --print-ovmf)"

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

run_case() {
  local name="$1"
  local mod_name="$2"
  local timeout_sec="$3"
  shift 3
  local esp="$TMP_DIR/esp_${name}.img"
  local log="$TMP_DIR/serial_${name}.log"

  python3 tools/make_cubit_esp.py \
    --arch aarch64 \
    --efi boot/build-aarch64/BOOTAA64.EFI \
    --kernel "$TMP_DIR/kernel_a" \
    --extra-module "$TMP_DIR/kernel_b" "$mod_name" \
    --output "$esp"

  echo "=== Running QEMU AArch64 ($name, SBSA_WDT=$SBSA_WDT) ==="
  set +e
  qemu-system-aarch64 \
    -M virt,gic-version=3,msi=gicv2m \
    "${ACCEL_ARGS[@]}" \
    "${WDT_ARGS[@]}" \
    -smp 4 \
    -m 2G \
    -drive if=pflash,format=raw,unit=0,readonly=on,file="$OVMF_CODE" \
    -drive file="$esp",if=none,id=esp,format=raw,readonly=on \
    -device virtio-blk-pci,drive=esp,bootindex=0 \
    -display none \
    -serial file:"$log" \
    -no-reboot &
  local qpid=$!
  local elapsed=0
  while kill -0 "$qpid" 2>/dev/null && (( elapsed < timeout_sec )); do
    sleep 1
    elapsed=$((elapsed + 1))
    if grep -q "AARCH64-MILESTONE-2: PASS" "$log" 2>/dev/null; then
      sleep 1
      break
    fi
  done
  kill "$qpid" 2>/dev/null || true
  wait "$qpid" 2>/dev/null || true
  set -e

  echo "--- Serial tail ($name) ---"
  tail -n 35 "$log" || true
  for pattern in "$@"; do
    if ! grep -Fq "$pattern" "$log"; then
      echo "FAIL [$name]: missing expected line: $pattern" >&2
      cat "$log" >&2 || true
      exit 1
    fi
  done
  if [[ "$SBSA_WDT" == "1" ]]; then
    if ! grep -Fq "GTDT: SBSA watchdog" "$log"; then
      echo "FAIL [$name]: missing GTDT SBSA watchdog discovery line" >&2
      cat "$log" >&2 || true
      exit 1
    fi
  fi
  if grep -Eq "PANIC|Unhandled|Data Abort|Instruction Abort|Exception|EXCEPTION" "$log"; then
    echo "FAIL [$name]: unexpected kernel panic or exception in serial log" >&2
    cat "$log" >&2 || true
    exit 1
  fi
  echo "PASS [$name]"
}

if [[ "$PROBE_MODE" == "dry" || "$PROBE_MODE" == "all" ]]; then
  run_case "dry_run_abort_back" "hotswap-next-kernel" 30 \
    "HOT-SWAP PROBE: found boot module 'hotswap-next-kernel'" \
    "HOT-SWAP: entered relocated kernel (CUBITH01)!" \
    "HOT-SWAP Phase-A: Header_Flag_Dry_Run_Abort set -> exercising Layer-1 abort-back..." \
    "HOT-SWAP: Layer-1 abort-back returned cleanly to intact Kernel A" \
    "AARCH64-MILESTONE-2: PASS"
fi

if [[ "$PROBE_MODE" == "takeover" || "$PROBE_MODE" == "all" ]]; then
  run_case "early_takeover" "hotswap-takeover-kernel" 35 \
    "HOT-SWAP PROBE: found boot module 'hotswap-takeover-kernel'" \
    "HOT-SWAP: entered relocated kernel (CUBITH01)!" \
    "HOT-SWAP: adopted existing persistent Kernel_Log frames" \
    "AARCH64-MILESTONE-2: PASS"
fi

echo "=== ALL AARCH64 PROBES PASSED ==="
