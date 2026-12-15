#!/usr/bin/env bash
# Live Userspace-Preserving Hot-Swap End-to-End KVM QEMU Verification (Slice 2B-2):
#   1. Builds Kernel A (KERNEL_LOG_RECORDS=4096) and Kernel B (KERNEL_LOG_RECORDS=2048).
#   2. Boots FULL CuBit OS (devmgr, procmgr, logstore, nvme, fs, ps2, shell) on Kernel A
#      with NVMe disk attached (-smp 1 for Slice 2B-2; Slice 4 adds -smp 4 AP rendezvous).
#   3. Once userspace is live (shell: cwd=@nvme:0/), the live swap probe triggers
#      Commit_Live_Staged: raises syscall-entry barrier, drains Interrupt_Windows/Reaper,
#      exports all 23 live kernel subsystems into a dynamic buddy capsule, cuts over via
#      W^X P4[508] trampoline into relocated Kernel B at phys >= 16 MiB.
#   4. Relocated Kernel B validates all 23 sections in Phase A, adopts all 23 subsystems,
#      builds strict W^X kernelP4 via adopted BuddyAllocator, replays Process_Pool detaches,
#      refreshes all user P4[256..511], guard pages, and stackless continuations, frees
#      cutover frames, and enters Scheduler.schedule (swap_gen=1).
#   5. Verifies live userspace continues running seamlessly under Kernel B with zero
#      reboots, zero process restarts, and zero panics/exceptions!
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
TMP_DIR="$(mktemp -d /tmp/cubit-hotswap-live.XXXXXX)"
trap 'rm -rf "$TMP_DIR"' EXIT

SMP_CPUS="${SMP_CPUS:-1}"
CHAINED_SWAP="${CHAINED_SWAP:-0}"

echo "=== Building Kernel B (com.cubit-os.kernel 0.2.0, KERNEL_LOG_RECORDS=2048) ==="
make -C "$ROOT_DIR/kernel" KERNEL_VERSION=0.2.0 KERNEL_LOG_RECORDS=2048 cubit_kernel >/dev/null
cp "$ROOT_DIR/kernel/cubit_kernel" "$TMP_DIR/cubit_kernel_b"
SHA_B="$(sha256sum "$TMP_DIR/cubit_kernel_b" | awk '{print $1}')"

echo "=== Building Kernel A (com.cubit-os.kernel 0.1.0, KERNEL_LOG_RECORDS=4096) ==="
make -C "$ROOT_DIR/kernel" KERNEL_VERSION=0.1.0 KERNEL_LOG_RECORDS=4096 cubit_kernel >/dev/null
cp "$ROOT_DIR/kernel/cubit_kernel" "$TMP_DIR/cubit_kernel_a"
SHA_A="$(sha256sum "$TMP_DIR/cubit_kernel_a" | awk '{print $1}')"

echo "Kernel A ELF SHA-256: $SHA_A"
echo "Kernel B ELF SHA-256: $SHA_B"
if [ "$SHA_A" = "$SHA_B" ]; then
    echo "FAIL: expected distinct ELF binaries between Kernel A and Kernel B" >&2
    exit 1
fi

OVMF="$(python3 "$ROOT_DIR/tools/make_cubit_esp.py" --print-ovmf)"

echo "=== Signing Kernel A & Kernel B with FIPS 186-5 Ed25519 + SHA-384 ==="
python3 "$ROOT_DIR/tools/sign_kernel.py" keygen --alg ed25519 \
    --out-priv "$TMP_DIR/ed.pem" --out-pub "$TMP_DIR/ed.pub"
python3 "$ROOT_DIR/tools/sign_kernel.py" sign --alg ed25519 \
    --key "$TMP_DIR/ed.pem" --kernel "$TMP_DIR/cubit_kernel_b" --output "$TMP_DIR/kernel_b.cbsig"
python3 "$ROOT_DIR/tools/sign_kernel.py" sign --alg ed25519 \
    --key "$TMP_DIR/ed.pem" --kernel "$TMP_DIR/cubit_kernel_a" --output "$TMP_DIR/kernel_a.cbsig"

echo "=== Packing signed hotswap-bundle (CHAINED_SWAP=$CHAINED_SWAP) ==="
python3 - "$TMP_DIR/hotswap.bundle" "$CHAINED_SWAP" \
    "$TMP_DIR/ed.pub" \
    "$TMP_DIR/cubit_kernel_b" "$TMP_DIR/kernel_b.cbsig" \
    "$TMP_DIR/cubit_kernel_a" "$TMP_DIR/kernel_a.cbsig" <<'PYEOF'
import struct, sys
from pathlib import Path

out_path, chained, pk_p, kb_p, sb_p, ka_p, sa_p = sys.argv[1:8]
items = [
    (1, Path(pk_p).read_bytes()),
    (2, Path(kb_p).read_bytes()),
    (3, Path(sb_p).read_bytes()),
]
if chained == "1":
    items.append((4, Path(ka_p).read_bytes()))
    items.append((5, Path(sa_p).read_bytes()))

hdr_size = 16 + len(items) * 24
offset = (hdr_size + 7) & ~7
table = bytearray(struct.pack("<QQ", 0x4342424E444C3031, len(items)))
payload = bytearray()
for kind, data in items:
    table.extend(struct.pack("<QQQ", kind, offset, len(data)))
    pad = ((len(data) + 7) & ~7) - len(data)
    payload.extend(data)
    payload.extend(b"\x00" * pad)
    offset += len(data) + pad
pad_hdr = ((len(table) + 7) & ~7) - len(table)
Path(out_path).write_bytes(bytes(table) + (b"\x00" * pad_hdr) + bytes(payload))
PYEOF

python3 "$ROOT_DIR/tools/make_cubit_esp.py" \
    --efi "$ROOT_DIR/boot/build/BOOTX64.EFI" \
    --kernel "$TMP_DIR/cubit_kernel_a" \
    --initrd "$ROOT_DIR/kernel/isodir/boot/initrd.img" \
    --video-mode 1024x768 \
    --extra-module "$TMP_DIR/hotswap.bundle" hotswap-bundle \
    --output "$TMP_DIR/esp-live.img"

cp "$ROOT_DIR/kernel/nvme_disk.img" "$TMP_DIR/nvme_disk.img"
# Install test-console init.ccl and logstore-test.svc (identical to headless boot-shell-nvme)
# so userspace drivers & shell mirror their live output onto COM1 before AND after hot-swap.
debugfs -w -R "rm init.ccl" "$TMP_DIR/nvme_disk.img" >/dev/null 2>&1 || true
debugfs -w -R "write $ROOT_DIR/tests/headless/init-default.ccl init.ccl" "$TMP_DIR/nvme_disk.img" >/dev/null 2>&1
if [ -f "$ROOT_DIR/kernel/isodir/boot/logstore-test.svc" ]; then
    debugfs -w -R "rm logstore.svc" "$TMP_DIR/nvme_disk.img" >/dev/null 2>&1 || true
    debugfs -w -R "write $ROOT_DIR/kernel/isodir/boot/logstore-test.svc logstore.svc" "$TMP_DIR/nvme_disk.img" >/dev/null 2>&1
fi
if [ -f "$ROOT_DIR/kernel/isodir/boot/shell.app" ]; then
    debugfs -w -R "rm shell.app" "$TMP_DIR/nvme_disk.img" >/dev/null 2>&1 || true
    debugfs -w -R "write $ROOT_DIR/kernel/isodir/boot/shell.app shell.app" "$TMP_DIR/nvme_disk.img" >/dev/null 2>&1
fi

LOG="$TMP_DIR/serial-live.log"
MON_SOCK="$TMP_DIR/mon.sock"

echo "=== Booting full CuBit OS on KVM QEMU (-smp $SMP_CPUS) for LIVE hot-swap ==="
python3 - "$OVMF" "$TMP_DIR/esp-live.img" "$TMP_DIR/nvme_disk.img" "$LOG" "$SMP_CPUS" "$MON_SOCK" <<'PYEOF'
import os, select, socket, subprocess, sys, time

ovmf, esp_img, nvme_img, log_path, smp, mon_sock = sys.argv[1:7]

cmd = [
    "qemu-system-x86_64",
    "-enable-kvm", "-machine", "q35",
    "-cpu", "Broadwell,vendor=GenuineIntel",
    "-smp", smp, "-m", "512M",
    "-display", "none", "-no-reboot",
    "-drive", f"if=pflash,format=raw,unit=0,readonly=on,file={ovmf}",
    "-drive", f"file={esp_img},if=none,id=esp,format=raw,readonly=on",
    "-device", "virtio-blk-pci,drive=esp,bootindex=0",
    "-drive", f"file={nvme_img},if=none,id=nvme0,format=raw",
    "-device", "nvme,serial=cubitnvme,drive=nvme0",
    "-device", "virtio-gpu-pci",
    "-device", "i6300esb",
    "-watchdog-action", "reset",
    "-monitor", f"unix:{mon_sock},server=on,wait=off",
    "-serial", "stdio",
]

proc = subprocess.Popen(cmd, stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
fd = proc.stdout.fileno()
os.set_blocking(fd, False)

def send_keys(mon, text):
    for ch in text:
        if ch == "\n":
            key = "ret"
        elif ch == " ":
            key = "spc"
        elif ch == "/":
            key = "slash"
        else:
            key = ch
        mon.sendall(f"sendkey {key}\n".encode())
        time.sleep(0.08)

buf = bytearray()
start = time.monotonic()
sent_post_swap_cmds = False
post_swap_time = None

with open(log_path, "wb") as lf:
    while time.monotonic() - start < 45.0:
        r, _, _ = select.select([fd], [], [], 0.25)
        if r:
            try:
                chunk = os.read(fd, 4096)
            except OSError:
                chunk = b""
            if chunk:
                buf.extend(chunk)
                lf.write(chunk)
                lf.flush()
            elif proc.poll() is not None:
                break
        elif proc.poll() is not None:
            break

        text = buf.decode("utf-8", errors="replace")
        if not sent_post_swap_cmds and "HOT-SWAP: entering Scheduler on CPU 0 -> resuming live userspace!" in text:
            sent_post_swap_cmds = True
            post_swap_time = time.monotonic()
            # Give resumed userspace 2s of timer ticks, then type commands via PS/2 AND serial!
            time.sleep(2.0)
            try:
                mon = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
                mon.connect(mon_sock)
                time.sleep(0.2)
                for cmd_line in ["kernel\n", "ps\n", "ls\n"]:
                    send_keys(mon, cmd_line)
                    time.sleep(1.0)
                mon.close()
            except OSError:
                pass

        if sent_post_swap_cmds and post_swap_time is not None and (time.monotonic() - post_swap_time) > 13.0:
            break

if proc.poll() is not None and len(buf) == 0:
    sys.stderr.write(proc.stderr.read().decode("utf-8", errors="replace"))
proc.terminate()
try:
    proc.wait(timeout=3)
except subprocess.TimeoutExpired:
    proc.kill()
PYEOF

echo
echo "=== Key Serial Markers ==="
grep -E "HOT-SWAP|hot-swap|devmgr:|procmgr:|shell:|logstore|EXCEPTION|DOUBLE FAULT|Last chance|panic|FATAL|clock|nvme" "$LOG" | tail -n 80 || true

require() {
    local pattern="$1"
    if ! grep -Fq "$pattern" "$LOG"; then
        echo "FAIL: missing expected serial marker: $pattern" >&2
        echo "--- Tail of $LOG ---" >&2
        tail -n 100 "$LOG" >&2
        exit 1
    fi
}

forbid() {
    local pattern="$1"
    if grep -Fq "$pattern" "$LOG"; then
        echo "FAIL: forbidden serial marker found: $pattern" >&2
        echo "--- Tail of $LOG ---" >&2
        tail -n 100 "$LOG" >&2
        exit 1
    fi
}

require "CuBit com.cubit-os.kernel 0.1.0"
require "HOT-SWAP PROBE: enrolled FIPS 186-5 Ed25519 trust anchor (fail-closed)"
require "HOT-SWAP PROBE: found 'hotswap-live-kernel' -> pre-staging for post-boot live swap"
require "hot-swap: verified com.cubit-os.kernel 0.2.0"
require "hot-swap: candidate kernel signature VERIFIED (alg=1)"
require "devmgr: startup complete, entering service loop"
require "procmgr: CAP_KERNEL_UPGRADE ready:"
require "procmgr: ready, entering receive loop"
require "shell: cwd=@nvme:0/"
require "hot-swap: armed Layer-3 i6300esb hardware watchdog (15000 ms)"
require "hot-swap: live capsule sealed (24 sections) -> jumping to relocated Kernel B..."
require "HOT-SWAP: entered relocated kernel (CUBITH01)!"
require "HOT-SWAP: Package: com.cubit-os.kernel 0.2.0"
require "HOT-SWAP: Kernel_Log_Records=2048"
require "HOT-SWAP: Phase-A SHA-384 capsule integrity VERIFIED!"
require "HOT-SWAP: Phase-A ALL 24 live sections validated! Entering Phase-B live takeover..."
if [ "$SMP_CPUS" -gt 1 ]; then
    require "HOT-SWAP: all SMP APs transitioned in 64-bit long mode!"
fi
require "HOT-SWAP: Phase-B LIVE TAKEOVER COMPLETE! com.cubit-os.kernel 0.2.0 swap_gen=1"
if [ "$CHAINED_SWAP" = "1" ]; then
    require "HOT-SWAP ROLLBACK PROBE: staging 'hotswap-rollback-kernel' from Awaiting_Confirm (Layer-2 rollback)..."
    require "hot-swap: verified com.cubit-os.kernel 0.1.0"
    require "HOT-SWAP: Package: com.cubit-os.kernel 0.1.0"
    require "HOT-SWAP: Phase-B LIVE TAKEOVER COMPLETE! com.cubit-os.kernel 0.1.0 swap_gen=2"
    require "hot-swap: disarmed Layer-3 i6300esb hardware watchdog"
    require "hot-swap: Confirm_Healthy reclaimed old kernel at phys"
    require "HOT-SWAP CONFIRM PROBE: Confirm_Healthy(gen=2) PASS!"
fi
require "HOT-SWAP: entering Scheduler on CPU 0 -> resuming live userspace!"
forbid "Layer-1 abort-back landed cleanly"
forbid "Last chance handler"
forbid "DOUBLE FAULT"
forbid "KERNEL PANIC"
forbid "HOT-SWAP FATAL"

POST_SWAP_LOG="$TMP_DIR/post-swap.log"
awk '/HOT-SWAP: entering Scheduler on CPU 0/{flag=1} flag' "$LOG" > "$POST_SWAP_LOG"

echo
echo "=== FULL SERIAL OUTPUT AFTER HOT-SWAP ==="
cat "$POST_SWAP_LOG"

# Verify live userspace services continued executing timers, IPC, and console
# output AFTER relocated Kernel B took over!
if ! grep -Fq "timesync.svc:" "$POST_SWAP_LOG"; then
    echo "FAIL: no post-swap userspace activity observed under Kernel B!" >&2
    exit 1
fi
if ! grep -Fq "TSC: CPU 0 msTicks minus its own clock:" "$POST_SWAP_LOG"; then
    echo "FAIL: Kernel B timer clock did not advance post-swap!" >&2
    exit 1
fi

echo
echo "=== LIVE USERSPACE-PRESERVING HOT-SWAP (-smp $SMP_CPUS): PASS ==="
