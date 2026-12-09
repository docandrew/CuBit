#!/usr/bin/env bash
# Headless / serial-console-only (-vga none, ZERO GOP) live QEMU + OVMF test:
#   1. Boots cubit-boot with -vga none (no GOP framebuffer at all) and timeout=5.
#   2. Verifies the interactive serial/UEFI text-console picker renders over serial.
#   3. Sends 'j' (Down) + Enter over serial stdin to pick Generation 1 (Rollback)
#      instead of the default Generation 2.
#   4. Verifies Ed25519 signature + compressed SHA-256 + SPARK Inflate_Streams +
#      raw SHA-256 + headless CuBit_Boot_Info (no framebuffer) + live cubit_kernel
#      64-bit direct handoff all the way to CuBit kernel/initrd serial output!
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "$0")/../.." && pwd)"
WORK="$(mktemp -d "${TMPDIR:-/tmp}/cubit-boot-headless.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT

make -C "$ROOT_DIR/boot" all
(cd "$ROOT_DIR/kernel" && alr exec -- gprbuild -p -q -P "$ROOT_DIR/tools/cubit-enroll/cubit_enroll.gpr")
EFI_BIN="$ROOT_DIR/boot/build/BOOTX64.EFI"
ENROLL_BIN="$ROOT_DIR/tools/cubit-enroll/build/cubit-enroll"

# Locate real cubit_kernel and initrd (override via CUBIT_KERNEL / CUBIT_INITRD)
KERNEL_BIN="${CUBIT_KERNEL:-$ROOT_DIR/kernel/isodir/boot/cubit_kernel}"
if [ ! -f "$KERNEL_BIN" ] && [ -f "$ROOT_DIR/kernel/cubit_kernel" ]; then
    KERNEL_BIN="$ROOT_DIR/kernel/cubit_kernel"
fi
INITRD_BIN="${CUBIT_INITRD:-$ROOT_DIR/kernel/isodir/boot/initrd.img}"
if [ ! -f "$KERNEL_BIN" ]; then
    echo "ERROR: cubit_kernel not found (set CUBIT_KERNEL or run make -C kernel cubit_kernel)" >&2
    exit 1
fi
if [ ! -f "$INITRD_BIN" ]; then
    echo "Initrd: $INITRD_BIN missing; generating minimal empty CPIO archive"
    INITRD_BIN="$WORK/empty-initrd.img"
    printf '07070100000000000000000000000000000000000000010000000000000000000000000000000000000000000000000000000b00000000TRAILER!!!\0\0\0\0' > "$INITRD_BIN"
fi

# Zlib-compress kernel and initrd and compute dual SHA-256 digests
python3 - "$KERNEL_BIN" "$INITRD_BIN" "$WORK" <<'PY'
import hashlib, pathlib, sys, zlib
k_raw = pathlib.Path(sys.argv[1]).read_bytes()
i_raw = pathlib.Path(sys.argv[2]).read_bytes()
work = pathlib.Path(sys.argv[3])
k_z = zlib.compress(k_raw, level=6)
i_z = zlib.compress(i_raw, level=6)
(work / "KERNEL.Z").write_bytes(k_z)
(work / "INITRD.Z").write_bytes(i_z)
(work / "hashes.env").write_text(
    f"K_Z_HASH={hashlib.sha256(k_z).hexdigest()}\n"
    f"K_RAW_HASH={hashlib.sha256(k_raw).hexdigest()}\n"
    f"I_Z_HASH={hashlib.sha256(i_z).hexdigest()}\n"
    f"I_RAW_HASH={hashlib.sha256(i_raw).hexdigest()}\n"
)
PY
source "$WORK/hashes.env"

"$ENROLL_BIN" keygen "$WORK/boot"

cat > "$WORK/BOOT.CCL" <<EOF
(cubit-boot v1
  (default 2)
  (timeout 5)
  (mode normal)
  (require-digests true)
  (generation 2
    (kernel "\\\\BOOT\\\\GEN2.Z")
    (initrd "\\\\BOOT\\\\INITRD.Z")
    (kernel-sha256 "$K_Z_HASH")
    (kernel-raw-sha256 "$K_RAW_HASH")
    (initrd-sha256 "$I_Z_HASH")
    (initrd-raw-sha256 "$I_RAW_HASH")
    (label "CuBit Generation 2 (Default)"))
  (generation 1
    (kernel "\\\\BOOT\\\\KERNEL.Z")
    (initrd "\\\\BOOT\\\\INITRD.Z")
    (kernel-sha256 "$K_Z_HASH")
    (kernel-raw-sha256 "$K_RAW_HASH")
    (initrd-sha256 "$I_Z_HASH")
    (initrd-raw-sha256 "$I_RAW_HASH")
    (label "CuBit Generation 1 (Serial Picked)")))
EOF

"$ENROLL_BIN" sign-boot "$WORK/boot.key" "$WORK/BOOT.CCL" "$WORK/BOOT.SIG"

IMG="$WORK/esp-headless.img"
truncate -s 64M "$IMG"
mformat -i "$IMG" -F -v "CUBITESP" ::
mmd -i "$IMG" ::/EFI ::/EFI/BOOT ::/EFI/CUBIT ::/BOOT
mcopy -i "$IMG" "$EFI_BIN" ::/EFI/BOOT/BOOTX64.EFI
mcopy -i "$IMG" "$WORK/KERNEL.Z" ::/BOOT/KERNEL.Z
mcopy -i "$IMG" "$WORK/KERNEL.Z" ::/BOOT/GEN2.Z
mcopy -i "$IMG" "$WORK/INITRD.Z" ::/BOOT/INITRD.Z
mcopy -i "$IMG" "$WORK/BOOT.CCL" ::/EFI/CUBIT/BOOT.CCL
mcopy -i "$IMG" "$WORK/boot.pub" ::/EFI/CUBIT/BOOT.PUB
mcopy -i "$IMG" "$WORK/BOOT.SIG" ::/EFI/CUBIT/BOOT.SIG

QEMU_SHARE="$(dirname "$(readlink -f "$(command -v qemu-system-x86_64)")")/../share/qemu"
FIRMWARE="$QEMU_SHARE/edk2-x86_64-code.fd"
ACCEL_ARGS=(-cpu max)
if [ -r /dev/kvm ] && [ -w /dev/kvm ]; then
    ACCEL_ARGS=(-accel kvm -cpu host)
fi

echo "=== Booting QEMU + OVMF with -vga none (ZERO GOP, serial console only) ==="
python3 - "$FIRMWARE" "$IMG" "$WORK/serial.log" "${ACCEL_ARGS[@]}" <<'PY'
import os, pty, select, subprocess, sys, time

firmware = sys.argv[1]
img = sys.argv[2]
log_path = sys.argv[3]
accel = sys.argv[4:]

cmd = [
    "qemu-system-x86_64",
    "-machine", "q35",
    *accel,
    "-m", "1024M",
    "-vga", "none",
    "-display", "none",
    "-no-reboot",
    "-serial", "stdio",
    "-drive", f"if=pflash,format=raw,unit=0,readonly=on,file={firmware}",
    "-drive", f"file={img},if=none,id=esp,format=raw",
    "-device", "virtio-blk-pci,drive=esp,bootindex=0",
]

master_fd, slave_fd = pty.openpty()
proc = subprocess.Popen(cmd, stdin=slave_fd, stdout=slave_fd, stderr=slave_fd, close_fds=True)
os.close(slave_fd)

buf = bytearray()
sent_down = False
sent_enter = False
kernel_booted = False
deadline = time.monotonic() + 35.0

try:
    while time.monotonic() < deadline:
        r, _, _ = select.select([master_fd], [], [], 0.1)
        if r:
            try:
                chunk = os.read(master_fd, 4096)
            except OSError:
                break
            if not chunk:
                break
            buf.extend(chunk)
            text = buf.decode("utf-8", errors="replace")

            if not sent_down and "[UEFI Text]" in text and "Auto-booting in" in text:
                time.sleep(0.15)
                os.write(master_fd, b"j")
                sent_down = True
            elif sent_down and not sent_enter and "> [1] CuBit Generation 1" in text:
                time.sleep(0.15)
                os.write(master_fd, b"\r")
                sent_enter = True
            elif sent_enter and (
                "procmgr" in text
                or "devmgr" in text
                or "bootstrap:" in text
                or "init:" in text
                or "CPIO archive empty" in text
                or "No modules loaded" in text
                or "Halted." in text
            ):
                # Give kernel 1.5s more serial output then finish cleanly
                time.sleep(1.5)
                while select.select([master_fd], [], [], 0.05)[0]:
                    try:
                        more = os.read(master_fd, 4096)
                        if not more:
                            break
                        buf.extend(more)
                    except OSError:
                        break
                kernel_booted = True
                break
finally:
    proc.terminate()
    try:
        proc.wait(timeout=3)
    except subprocess.TimeoutExpired:
        proc.kill()
    os.close(master_fd)

clean = buf.decode("utf-8", errors="replace").replace("\r", "")
with open(log_path, "w") as f:
    f.write(clean)
print(clean)

if not sent_down:
    sys.exit("FAIL: serial text-console boot picker ([UEFI Text]) did not appear")
if not sent_enter:
    sys.exit("FAIL: pressing 'j' over serial did not move selection to Generation 1")
if not kernel_booted:
    sys.exit("FAIL: CuBit kernel did not emit post-handoff serial output in headless -vga none mode")
PY

grep -qaF "cubit-boot: picker chose gen-1 mode=normal" "$WORK/serial.log"
grep -qaF "cubit-boot: BOOT.CCL Ed25519 signature verified OK" "$WORK/serial.log"
grep -qaF "cubit-boot: inflated kernel" "$WORK/serial.log"
grep -qaF "cubit-boot: kernel raw SHA-256 verified OK" "$WORK/serial.log"
grep -qaF "cubit-boot: headless mode (no GOP); no framebuffer passed" "$WORK/serial.log"
grep -qaF "UEFI: owned CuBit boot metadata admitted (64-bit direct long mode)" "$WORK/serial.log"
grep -qaF "Headless UEFI boot (no GOP framebuffer)" "$WORK/serial.log"
grep -qaF "CuBitOS v0.0.1" "$WORK/serial.log"
! grep -qaF "Halted." "$WORK/serial.log"
echo "========================================================================"
echo "HEADLESS SERIAL-ONLY (-vga none) PICKER + COMPRESSED KERNEL BOOT: PASS"
echo "========================================================================"
