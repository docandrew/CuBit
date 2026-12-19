#!/usr/bin/env bash
# Build SameBoy for CuBit: the upstream core's unmodified C on the CuBit
# libc, with the frontend in Ada (docs/c-removal.md, README.md). Run in the
# Nix shell after the libc (make -C kernel libc) and the CCL manifest
# compiler.
#   [ARCH=aarch64] build.sh [OUTPUT.app]
# Also leaves the CuBit test cartridge at build/test.gb (or build-aarch64/test.gb).
set -euo pipefail
export NIX_HARDENING_ENABLE=""
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../../.." && pwd)
arch=${CUBIT_ARCH:-${ARCH:-x86_64}}
export CUBIT_ARCH="$arch"
case "$arch" in
    x86_64)
        build=$here/build
        runtime=$root/userspace/runtime/gnat
        runtime_arch=""
        libc_ada_arch=""
        gnat_env=${CUBIT_GNAT:-}
        binutils_env=${CUBIT_BINUTILS:-}
        triplet=x86_64-unknown-linux-musl
        as_flags=(--64)
        ada_arch_flags=()
        link_flags=()
        libm_args=(-lm)
        ;;
    aarch64)
        build=$here/build-aarch64
        runtime=$root/userspace/runtime/gnat
        runtime_arch=$root/userspace/runtime-aarch64/gnat
        libc_ada_arch=$root/userspace/libc/ada-aarch64
        gnat_env=${CUBIT_AARCH64_GNAT:-}
        binutils_env=${CUBIT_AARCH64_BINUTILS:-}
        triplet=aarch64-unknown-linux-musl
        as_flags=()
        ada_arch_flags=(-mno-outline-atomics)
        link_flags=(-Wl,-z,max-page-size=4096)
        libm_args=("${SAMEBOY_AARCH64_LIBM:?the Nix shell provides SAMEBOY_AARCH64_LIBM}")
        ;;
    *)
        echo "Unsupported ARCH: $arch (expected x86_64 or aarch64)" >&2
        exit 1
        ;;
esac
output=${1:-$build/sameboy.app}
mkdir -p "$(dirname "$output")"
cc=$root/userspace/libc/cubit-cc
core=${SAMEBOY_SRC:?the Nix shell provides SAMEBOY_SRC}
if [ -n "$gnat_env" ]; then
    gnat_gcc=$gnat_env/bin/${triplet}-gcc
    gnat_gcc_flags=()
    if [ -n "$binutils_env" ]; then
        gnat_gcc_flags=(-B"$binutils_env/bin/")
    fi
else
    gnat_gcc=$(dirname "$(command -v gnat)")/gcc
    gnat_gcc_flags=()
fi
as_bin=${binutils_env:+$binutils_env/bin/}as

rm -rf "$build"
mkdir -p "$build/core" "$build/ada" "$build/resources"

# The open-source boot ROMs (rgbds) and the test cartridge.
make -s -C "$core" bootroms CONF=release BIN="$build/resources" \
    OBJ="$build/resources/obj" PB12_COMPRESS="$build/resources/pb12"
rgbasm -o "$build/test-rom.o" "$here/test-cartridge.asm"
rgblink -o "$build/test.gb" "$build/test-rom.o"
rgbfix -v -p 0 -t "CUBIT TEST" "$build/test.gb"
"$gnat_gcc" "${gnat_gcc_flags[@]}" -c -Wa,-I,"$build" "$here/bootroms.S" -o "$build/bootroms.o"

# The core, without the debugger, cheats, rewind or the host clock.
pids=()
for source in "$core"/Core/*.c; do
    name=$(basename "$source" .c)
    case $name in debugger|cheat_search|cheats|rewind|sm83_disassembler|symbol_hash) continue ;; esac
    "$cc" -c -O2 -std=gnu11 -ffunction-sections -fdata-sections -w -DNDEBUG \
        -D_GNU_SOURCE -DGB_INTERNAL -DGB_DISABLE_DEBUGGER -DGB_DISABLE_CHEATS \
        -DGB_DISABLE_REWIND -DGB_DISABLE_TIMEKEEPING -DGB_VERSION='"CuBit-port"' \
        -I"$core" -I"$core/Core" "$source" -o "$build/core/$name.o" &
    pids+=($!)
done
for pid in "${pids[@]}"; do wait "$pid"; done

# The frontend and the runtime units it uses, without an Ada run-time
# library (the libc's restrictions, userspace/libc/libc-ada.adc).
if [ "$arch" = aarch64 ]; then
    ada_inc=(-I- -I"$here" -I"$runtime_arch" -I"$runtime"
             -I"$root/userspace/lib/input" -I"$libc_ada_arch" -I"$root/userspace/libc/ada"
             -I"$root/shared/capabilities" -I"$root/shared/boot" -I"$root/shared/time"
             -I"$root/shared/publications" -I"$root/shared/launch" -I"$root/shared/interrupts")
else
    ada_inc=(-I"$here" -I"$runtime" -I"$root/userspace/lib/input" -I"$root/userspace/libc/ada"
             -I"$root/shared/capabilities" -I"$root/shared/boot" -I"$root/shared/time"
             -I"$root/shared/publications" -I"$root/shared/launch" -I"$root/shared/interrupts")
fi
compile_ada() {
    (cd "$build/ada" && "$gnat_gcc" "${gnat_gcc_flags[@]}" -c -O2 -g -gnatp -gnatn -fno-pic \
        -ffunction-sections -gnat2022 -gnatec="$root/userspace/libc/libc-ada.adc" \
        "${ada_arch_flags[@]}" "${ada_inc[@]}" "$@")
}
for unit in "$here"/cubit-sameboy_*.adb; do
    compile_ada -gnatwa -gnatys "$unit"
done
compile_ada "$root/userspace/lib/input/cubit-keys.adb"
# The runtime units the platform layer needs that libc.a does not hold
# (it holds the startup table, clock and system facts units).
for unit in atomics audio futex_locks messages waits monotonic readiness channel_bells process_ids desktop_protocol desktop_messages \
    handles-kernel handles-ipc handles-memory_objects handles-notifications handles-control handles-devices; do
    unit_path="$runtime/cubit-$unit.adb"
    if [ "$arch" = aarch64 ] && [ -f "$runtime_arch/cubit-$unit.adb" ]; then
        unit_path="$runtime_arch/cubit-$unit.adb"
    fi
    compile_ada "$unit_path"
done
compile_ada "$root/shared/capabilities/domain_identities.adb"
compile_ada "$root/userspace/ports/libc-bridge/cubit-startup_state.adb"

"$root/userspace/ccl/build/manifest/ccl-manifest" \
    "$root/userspace/ccl/catalogs/native-runtime-services.ccl" "$here/manifest.ccl" \
    > "$build/manifest.S"
"$as_bin" "${as_flags[@]}" "$build/manifest.S" -o "$build/manifest.o"

CUBIT_STACK_SIZE=16777216 "$cc" "${link_flags[@]}" -o "$output" \
    "$build"/core/*.o "$build/bootroms.o" "$build"/ada/*.o \
    --manifest "$build/manifest.o" "${libm_args[@]}"
