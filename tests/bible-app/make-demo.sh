#!/usr/bin/env bash
# The Bible demo (APP-005): a bootable ISO and a guest disk with the full
# desktop session (the Apps menu's Reference group holds Dictionary and
# Bible; the Bible starts with the session), the cubit-bible package, the
# wallpaper and icons; and run.sh, one plain QEMU command.
#
# Run inside nix develop, after `make -C kernel world bible-assets`, under
# the shared build lock (it stages into kernel/isodir):
#   flock coordination/build.lock nix develop -c tests/bible-app/make-demo.sh [OUT_DIR]
set -euo pipefail
here="$(cd "$(dirname "$0")" && pwd)"
root="$(cd "$here/../.." && pwd)"
out="${1:-/home/doc/cubit-build-tmp/bible-demo}"
mkdir -p "$out"
cd "$root/kernel"
# What make run-desktop stages: the whole session (metrics.svc too).
make desktop-session-content bible
make nvme_disk.img
make initrd
make prepare-desktop-disk DESKTOP_INIT=../tests/headless/init-bible-demo.ccl \
  DESKTOP_SCRATCH_DISK="$out/cubit-bible-demo.img"
make cubit-boot
python3 "$root/tools/make_cubit_esp.py" \
  --efi "$root/boot/build/BOOTX64.EFI" \
  --kernel cubit_kernel \
  --initrd isodir/boot/initrd.img \
  --video-mode 1920x1080 \
  --output "$out/cubit-bible-demo-boot.img"
cat > "$out/run.sh" <<'RUN'
#!/bin/sh
# Boot the CuBit Bible demo: the desktop at 1920x1080 with the Bible open.
# Needs qemu-system-x86_64 with KVM and OVMF. Serial output goes to serial.log.
here="$(cd "$(dirname "$0")" && pwd)"
ovmf="$(dirname "$(readlink -f "$(command -v qemu-system-x86_64)")")/../share/qemu/edk2-x86_64-code.fd"
exec qemu-system-x86_64 -accel kvm -machine q35 -cpu Broadwell,vendor=GenuineIntel -smp 4 -m 4G \
  -drive "if=pflash,format=raw,unit=0,readonly=on,file=$ovmf" \
  -drive "file=$here/cubit-bible-demo-boot.img,if=none,id=esp,format=raw,readonly=on" \
  -device virtio-blk-pci,drive=esp,bootindex=0 \
  -drive file="$here/cubit-bible-demo.img",if=none,id=nvme0,format=raw \
  -device nvme,serial=cubitnvme,drive=nvme0 \
  -vga none -device virtio-vga,xres=1920,yres=1080 -device virtio-tablet-pci \
  -display gtk,zoom-to-fit=on -serial file:"$here/serial.log" -no-reboot
RUN
chmod +x "$out/run.sh"
ls -la "$out"
