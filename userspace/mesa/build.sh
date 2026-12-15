#!/usr/bin/env bash
# Invoked from the repository Nix environment, holding coordination/build.lock
# (make -C kernel teapots). Build the CuBit teapot gallery against the
# verified combined Mesa (ANV) bundle the Desktop uses, stage it, and stage
# the Mesa notice bundle for the images that carry it. A CuBit ELF, not a
# Linux-hosted demonstration.
set -euo pipefail
arch=${ARCH:-${CUBIT_ARCH:-x86_64}}
if [[ ${1:-} == --arch ]]; then
    arch=${2:?arch required}; shift 2
fi
root=$(cd "$(dirname "$0")/../.." && pwd)
cd "$root"
case "$arch" in
    x86_64)
        build="$root/userspace/mesa/build"
        cache="$build/combined"
        map_file="$build/teapots.map"
        staged="$root/kernel/isodir/boot/teapots.app"
        notice_file="$build/notice-path"
        ;;
    aarch64)
        build="$root/userspace/mesa/build/aarch64"
        cache="$root/userspace/mesa/build/combined-aarch64"
        map_file="$build/teapots.map"
        staged="$root/kernel/isodir-aarch64/boot/teapots.app"
        notice_file="$build/notice-path"
        ;;
    *)
        echo "Unsupported arch: $arch" >&2; exit 2 ;;
esac
mkdir -p "$build"
python3 tools/build_teapots.py --arch "$arch" --output "$staged" --map "$map_file"
generation=$(python3 -c 'import json,sys; print(json.load(open(sys.argv[1]))["generation"])' \
    "$cache/current.json")
mesa="$cache/$generation"
# Keep each notice snapshot immutable, including when only packaging changes.
# Staging refuses existing destinations; a fresh private directory avoids stale
# upstream license files lingering after a future source-version change.
notice_parent=$(mktemp -d "$build/notices.XXXXXX")
bash userspace/mesa/stage-notices.sh "$mesa/source" "$notice_parent/mesa"
cp "$map_file" "$notice_parent/mesa/LINK-MAP.txt"
python3 userspace/mesa/link-inventory.py "$map_file" "$mesa/native" "$mesa/source" \
    > "$notice_parent/mesa/LINKED-SOURCES.json"
sha256sum "$staged" > "$notice_parent/mesa/ELF-SHA256.txt"
echo "Mesa notices staged: $notice_parent/mesa"
# Trusted image wrapper consumes this only after a successful build/stage.
printf '%s\n' "$notice_parent/mesa" > "$notice_file"
echo "Teapots staged: $staged"
