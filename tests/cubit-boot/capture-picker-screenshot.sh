#!/usr/bin/env bash
# Captures live QEMU + OVMF GOP framebuffer screenshots of cubit-boot's
# 3D-beveled interactive generation picker (normal + rollback notice states).
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "$0")/../.." && pwd)"
OUT_DIR="${1:-$ROOT_DIR/tests/cubit-boot/build}"
mkdir -p "$OUT_DIR"

WORK="$(mktemp -d "${TMPDIR:-/tmp}/cubit-boot-shot.XXXXXX")"
trap 'rm -rf "$WORK"' EXIT

make -C "$ROOT_DIR/boot" all
EFI_BIN="$ROOT_DIR/boot/build/BOOTX64.EFI"

QEMU_SHARE="$(dirname "$(readlink -f "$(command -v qemu-system-x86_64)")")/../share/qemu"
FIRMWARE="$QEMU_SHARE/edk2-x86_64-code.fd"
ACCEL_ARGS=()
if [ -r /dev/kvm ] && [ -w /dev/kvm ]; then
    ACCEL_ARGS=(-accel kvm)
fi

ppm_to_png() {
    python3 - "$1" "$2" <<'PY'
import struct, sys, zlib
with open(sys.argv[1], "rb") as f:
    magic = f.readline().strip()
    assert magic == b"P6", f"unexpected magic {magic}"
    line = f.readline()
    while line.startswith(b"#"):
        line = f.readline()
    w, h = map(int, line.split())
    maxv = int(f.readline().strip())
    assert maxv == 255
    rgb = f.read(w * h * 3)

raw = bytearray()
stride = w * 3
for y in range(h):
    raw.append(0)
    raw.extend(rgb[y * stride:(y + 1) * stride])

def chunk(tag, data):
    return struct.pack(">I", len(data)) + tag + data + struct.pack(">I", zlib.crc32(tag + data) & 0xffffffff)

ihdr = struct.pack(">IIBBBBB", w, h, 8, 2, 0, 0, 0)
png = b"\x89PNG\r\n\x1a\n" + chunk(b"IHDR", ihdr) + chunk(b"IDAT", zlib.compress(bytes(raw), 6)) + chunk(b"IEND", b"")
with open(sys.argv[2], "wb") as out:
    out.write(png)
print(f"Wrote {sys.argv[2]} ({w}x{h}, {len(png)} bytes)")
PY
}

capture_case() {
    local NAME="$1"
    local IMG="$2"
    local SENDKEY="${3:-}"
    local OUT_PNG="$OUT_DIR/$NAME.png"
    local LOG="$WORK/$NAME.log"
    local SOCK="$WORK/$NAME.mon"
    local PPM="$WORK/$NAME.ppm"

    rm -f "$LOG" "$SOCK" "$PPM"
    qemu-system-x86_64 \
        -machine q35 "${ACCEL_ARGS[@]}" -m 512M \
        -display none -no-reboot -serial "file:$LOG" \
        -monitor "unix:$SOCK,server=on,wait=off" \
        -drive "if=pflash,format=raw,unit=0,readonly=on,file=$FIRMWARE" \
        -drive "file=$IMG,if=none,id=esp,format=raw" \
        -device virtio-blk-pci,drive=esp,bootindex=0 &
    local QPID=$!

    # Wait until cubit-boot reaches the picker or splash
    for _ in $(seq 1 80); do
        if grep -qaF "cubit-boot: manifest mode=" "$LOG" 2>/dev/null; then
            break
        fi
        sleep 0.05
    done
    # Capture mid-countdown (picker) or mid-spin (splash)
    sleep 0.45

    python3 - "$SOCK" "$PPM" "$SENDKEY" <<'PY'
import socket, sys, time
s = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
s.connect(sys.argv[1])
time.sleep(0.1)
if sys.argv[3]:
    s.sendall(f"sendkey {sys.argv[3]}\n".encode())
    time.sleep(0.4)
s.sendall(f"screendump {sys.argv[2]}\n".encode())
time.sleep(0.3)
s.sendall(b"quit\n")
s.close()
PY
    wait "$QPID" 2>/dev/null || true
    test -s "$PPM"
    ppm_to_png "$PPM" "$OUT_PNG"
}

make_demo_esp() {
    local IMG="$1"
    local WITH_ROLLBACK="$2"
    truncate -s 64M "$IMG"
    mformat -i "$IMG" -F -v "CUBITESP" ::
    mmd -i "$IMG" ::/EFI ::/EFI/BOOT ::/EFI/CUBIT ::/BOOT
    mcopy -i "$IMG" "$EFI_BIN" ::/EFI/BOOT/BOOTX64.EFI
    {
        printf '%s\n' '(cubit-boot v1'
        printf '%s\n' '  (default 3)'
        printf '%s\n' '  (timeout 5)'
        printf '%s\n' '  (mode self-test)'
        printf '%s\n' '  (generation 3'
        printf '%s\n' '    (kernel "\\BOOT\\GEN3\\KERNEL")'
        printf '%s\n' '    (initrd "\\BOOT\\GEN3\\INITRD.IMG")'
        printf '%s\n' '    (kernel-sha256 "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855")'
        printf '%s\n' '    (label "CuBit Desktop 2026.12 (Current)"))'
        printf '%s\n' '  (generation 2'
        printf '%s\n' '    (kernel "\\BOOT\\GEN2\\KERNEL")'
        printf '%s\n' '    (initrd "\\BOOT\\GEN2\\INITRD.IMG")'
        printf '%s\n' '    (kernel-sha256 "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")'
        printf '%s\n' '    (label "CuBit Desktop 2026.11 (Previous)"))'
        printf '%s\n' '  (generation 1'
        printf '%s\n' '    (kernel "\\BOOT\\GEN1\\KERNEL")'
        printf '%s\n' '    (initrd "\\BOOT\\GEN1\\INITRD.IMG")'
        printf '%s\n' '    (label "CuBit Converger / Recovery Slot")))'
    } > "$WORK/BOOT.CCL"
    mcopy -i "$IMG" "$WORK/BOOT.CCL" ::/EFI/CUBIT/BOOT.CCL

    if [ "$WITH_ROLLBACK" = "yes" ]; then
        cat > "$WORK/STATE.CCL" <<'EOF'
(cubit-boot-state v1
  (current 3)
  (pending 4)
  (tries 0)
  (rolled-back-from 0))
EOF
        mcopy -i "$IMG" "$WORK/STATE.CCL" ::/EFI/CUBIT/STATE.CCL
    fi
}

make_splash_esp() {
    local IMG="$1"
    truncate -s 64M "$IMG"
    mformat -i "$IMG" -F -v "CUBITESP" ::
    mmd -i "$IMG" ::/EFI ::/EFI/BOOT ::/EFI/CUBIT ::/BOOT
    mcopy -i "$IMG" "$EFI_BIN" ::/EFI/BOOT/BOOTX64.EFI
    {
        printf '%s\n' '(cubit-boot v1'
        printf '%s\n' '  (default 1)'
        printf '%s\n' '  (timeout 0)'
        printf '%s\n' '  (mode normal)'
        printf '%s\n' '  (generation 1'
        printf '%s\n' '    (kernel "\\BOOT\\KERNEL.Z")'
        printf '%s\n' '    (initrd "\\BOOT\\INITRD.Z")'
        printf '%s\n' '    (label "CuBitOS Live Desktop")))'
    } > "$WORK/BOOT.CCL"
    mcopy -i "$IMG" "$WORK/BOOT.CCL" ::/EFI/CUBIT/BOOT.CCL
}

make_demo_esp "$WORK/esp-normal.img" "no"
capture_case "cubit-boot-picker" "$WORK/esp-normal.img"
capture_case "cubit-boot-picker-help" "$WORK/esp-normal.img" "h"

make_demo_esp "$WORK/esp-rollback.img" "yes"
capture_case "cubit-boot-picker-rollback" "$WORK/esp-rollback.img"

make_splash_esp "$WORK/esp-splash.img"
capture_case "cubit-boot-splash-bgrt" "$WORK/esp-splash.img"

echo "Screenshots captured in $OUT_DIR"
