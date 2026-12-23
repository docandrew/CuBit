#!/usr/bin/env bash
# Run inside host-shell.nix. Cross-build probe, NOT a working CuBit KMD.
set -euo pipefail
arch=${CUBIT_ARCH:-x86_64}
if [[ ${1:-} == --arch ]]; then
    arch=${2:?arch required}; shift 2
fi
root=$(cd "$(dirname "$0")/../.." && pwd)
source_tree=${1:?CuBit-patched Mesa source required}
build_tree=${2:?fresh isolated build directory required}
host_tree=${3:-$root/tests/mesa-anv/build-host}
software_driver=${4:-none}
case "$arch" in
  x86_64)
    cross_file=$root/tests/mesa-anv/cubit-cross.ini
    libc_lib=$root/userspace/libc/build/sysroot/lib/libc.a
    vulkan_drivers=${CUBIT_VULKAN_DRIVERS:-intel,amd,virtio}
    ;;
  aarch64)
    cross_file=$root/tests/mesa-anv/cubit-cross-aarch64.ini
    libc_lib=$root/userspace/libc/build-aarch64/sysroot/lib/libc.a
    # Upstream anv_private.h gates memory.need_flush on SUPPORT_INTEL_INTEGRATED_GPUS
    # (x86-only), so ANV transport sources fail on AArch64 headers; use softpipe only.
    vulkan_drivers=${CUBIT_VULKAN_DRIVERS:-[]}
    ;;
  *) echo "Unsupported arch: $arch" >&2; exit 2 ;;
esac
case "$software_driver" in
  none) gallium_drivers='[]' ;;
  softpipe) gallium_drivers=softpipe ;;
  *) echo 'Expected software driver none or softpipe' >&2; exit 2 ;;
esac
host_tree=$(cd "$host_tree" && pwd)
test "$(<"$source_tree/VERSION")" = 26.3.3
test -f "$source_tree/src/intel/vulkan/anv_kmd_backend.h"
grep -q 'void intel_device_info_finalize_runtime' "$source_tree/src/intel/dev/intel_device_info.h"
grep -q 'define DETECT_OS_CUBIT 1' "$source_tree/src/util/detect_os.h"
test -f "$libc_lib"
test ! -e "$build_tree/meson-private/coredata.dat"
test -x "$host_tree/src/compiler/clc/mesa_clc"
test -x "$host_tree/src/compiler/spirv/vtn_bindgen2"
# These are build-host generators from the same pinned Mesa baseline. They
# must not become target libraries or be packaged as CuBit executables.
export PATH="$host_tree/src/compiler/clc:$host_tree/src/compiler/spirv:$PATH"
wrap_opts=(--wrap-mode=nofallback)
if [[ "$vulkan_drivers" == *virtio* ]]; then
  test -f "$source_tree/subprojects/venus-protocol-1.1.3/meson.build"
  wrap_opts=(--wrap-mode=nodownload --force-fallback-for=venus-protocol)
fi
meson setup "$build_tree" "$source_tree" \
  --cross-file "$cross_file" \
  --buildtype=release "${wrap_opts[@]}" \
  -Dplatforms=[] -Dgallium-drivers="$gallium_drivers" -Dvulkan-drivers="$vulkan_drivers" \
  -Dglx=disabled -Degl=disabled -Dgbm=disabled \
  -Dllvm=disabled -Ddraw-use-llvm=false -Dmesa-clc=system \
  -Dvalgrind=disabled -Dlibunwind=disabled -Dlmsensors=disabled \
  -Dzstd=disabled -Dzlib=disabled -Dexpat=disabled -Dshader-cache=disabled
