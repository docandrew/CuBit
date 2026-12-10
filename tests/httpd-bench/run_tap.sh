#!/usr/bin/env bash
# Zero-SLIRP Linux TAP launcher for benchmarking httpd-bench.app beyond
# QEMU libslirp's ~60-socket hostfwd cap (128..1,024 concurrent connections).
#
# One-time host TAP setup (requires CAP_NET_ADMIN / sudo):
#   sudo ip tuntap add dev cubit-tap0 mode tap user "$USER"
#   sudo ip addr add 10.0.2.2/24 dev cubit-tap0
#   sudo ip link set cubit-tap0 up
#
# Then run (inside nix develop):
#   tests/httpd-bench/run_tap.sh [tap_name]
# And in another terminal benchmark directly against 10.0.2.15:8080:
#   wrk -t4 -c128 -d10s http://10.0.2.15:8080/health
set -euo pipefail

TAP_IF="${1:-cubit-tap0}"
ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
KERNEL_DIR="$ROOT_DIR/kernel"
TMP_DIR="$(mktemp -d "${TMPDIR:-/tmp}/cubit-tap-httpd.XXXXXX")"
trap 'rm -rf "$TMP_DIR"' EXIT

if ! ip link show "$TAP_IF" >/dev/null 2>&1; then
    echo "TAP interface '$TAP_IF' not found. Create it once with:" >&2
    echo "  sudo ip tuntap add dev $TAP_IF mode tap user $USER" >&2
    echo "  sudo ip addr add 10.0.2.2/24 dev $TAP_IF" >&2
    echo "  sudo ip link set $TAP_IF up" >&2
    exit 1
fi

DISK="$TMP_DIR/nvme.img"
cp "$KERNEL_DIR/nvme_disk.img" "$DISK"
python3 -c 'import sys; open(sys.argv[1], "wb").write((b"CuBit-HTTP-Static-Payload-4096B!" * 128)[:4096])' "$TMP_DIR/payload.bin"

debugfs -w -R "rm logstore.svc" "$DISK" >/dev/null 2>&1 || true
debugfs -w -R "write $KERNEL_DIR/isodir/boot/logstore-test.svc logstore.svc" "$DISK" >/dev/null
debugfs -w -R "rm httpd-bench.app" "$DISK" >/dev/null 2>&1 || true
debugfs -w -R "write $KERNEL_DIR/isodir/boot/httpd-bench.app httpd-bench.app" "$DISK" >/dev/null
debugfs -w -R "rm init.ccl" "$DISK" >/dev/null 2>&1 || true
debugfs -w -R "write $ROOT_DIR/tests/headless/init-httpd-bench.ccl init.ccl" "$DISK" >/dev/null
debugfs -w -R "mkdir www" "$DISK" >/dev/null 2>&1 || true
debugfs -w -R "rm www/payload.bin" "$DISK" >/dev/null 2>&1 || true
debugfs -w -R "write $TMP_DIR/payload.bin www/payload.bin" "$DISK" >/dev/null

echo "Booting CuBit httpd-bench.app on TAP '$TAP_IF' -> http://10.0.2.15:8080"
echo "Hit Ctrl+A X in QEMU console or GET http://10.0.2.15:8080/shutdown to stop."
exec qemu-system-x86_64 \
    -accel kvm -machine q35 -cpu Broadwell,vendor=GenuineIntel,+invtsc \
    -smp 4 -m 512M \
    -cdrom "$KERNEL_DIR/cubit_kernel.iso" \
    -drive "file=$DISK,if=none,id=nvme0,format=raw" \
    -device nvme,serial=cubitnvme,drive=nvme0 \
    -device virtio-net-pci,netdev=net0,addr=0x10 \
    -netdev "tap,id=net0,ifname=$TAP_IF,script=no,downscript=no" \
    -nographic -no-reboot
