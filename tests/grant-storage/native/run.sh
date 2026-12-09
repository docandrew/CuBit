#!/usr/bin/env bash
# Run under shared build lock and nix develop; never changes production staging.
set -euo pipefail
# Resolved before any cd, while a relative $0 still names this script.
gprbuild_config=${CUBIT_NATIVE_GPRBUILD_CONFIG:-$(make -s --no-print-directory -C "$(git -C "$(dirname "$0")" rev-parse --show-toplevel)/kernel" print-native-gprbuild-config)}
root=$(cd "$(dirname "$0")/../../.." && pwd)
cd "$root"
mode=${1:-lifetime}
case "$mode" in
    lifetime|capacity) ;;
    *) echo 'Expected lifetime or capacity' >&2; exit 2 ;;
esac
task_dir=$(mktemp -d "$root/tests/grant-storage/build/lifetime.XXXXXX")
mkdir -p "$task_dir/obj" "$task_dir/tmp" "$task_dir/cpio" "$task_dir/iso/boot/grub"
export TMPDIR="$task_dir/tmp"
echo "Grant lifetime evidence: $task_dir"
(
    cd kernel
    alr exec -- gprbuild $gprbuild_config -p -P ../tests/grant-storage/native/lifetime.gpr \
        -XLIFETIME_BUILD="$task_dir/obj" -XLIFETIME_MAIN="$mode.adb"
)
cp "$task_dir/obj/devmgr.svc" "$task_dir/cpio/devmgr.svc"
(
    cd "$task_dir/cpio"
    printf '%s\n' devmgr.svc | cpio -o -H newc > "$task_dir/iso/boot/initrd.img"
)
cp kernel/cubit_kernel "$task_dir/iso/boot/cubit_kernel"
sha256sum "$task_dir/iso/boot/cubit_kernel" "$task_dir/obj/devmgr.svc" > "$task_dir/input.sha256"
python3 tools/make_cubit_esp.py \
    --efi boot/build/BOOTX64.EFI \
    --kernel "$task_dir/iso/boot/cubit_kernel" \
    --initrd "$task_dir/iso/boot/initrd.img" \
    --output "$task_dir/demand.img"
python3 tests/intel-gpu/native/run-demand.py "$task_dir" "$mode"
