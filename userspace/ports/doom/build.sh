#!/usr/bin/env bash
# Build DOOM for CuBit: doomgeneric's unmodified C on the CuBit libc, with
# the platform layer in Ada (docs/c-removal.md). Run in the Nix shell after
# the libc (make -C kernel libc) and the CCL manifest compiler.
#   [ARCH=aarch64] build.sh [OUTPUT.elf]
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
        ;;
    *)
        echo "Unsupported ARCH: $arch (expected x86_64 or aarch64)" >&2
        exit 1
        ;;
esac
output=${1:-$build/doom.elf}
mkdir -p "$(dirname "$output")"
cc=$root/userspace/libc/cubit-cc
doom=${DOOMGENERIC_SRC:?the Nix shell provides DOOMGENERIC_SRC}/doomgeneric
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
mkdir -p "$build/doom" "$build/ada" "$build/include"
# i_sound.c includes SDL_mixer.h with sound enabled but uses nothing from
# it: the sound module is CuBit.Doom_Sound_Module.
: > "$build/include/SDL_mixer.h"

# doomgeneric's sources, minus its other platforms' files.
sources=(dummy am_map doomdef doomstat dstrings d_event d_items d_iwad d_loop
    d_main d_mode d_net f_finale f_wipe g_game hu_lib hu_stuff info i_cdmus
    i_endoom i_joystick i_scale i_sound i_system i_timer i_input i_video memio
    m_argv m_bbox m_cheat m_config m_controls m_fixed m_menu m_misc m_random
    p_ceilng p_doors p_enemy p_floor p_inter p_lights p_map p_maputl p_mobj
    p_plats p_pspr p_saveg p_setup p_sight p_spec p_switch p_telept p_tick
    p_user r_bsp r_data r_draw r_main r_plane r_segs r_sky r_things sha1 sounds
    statdump st_lib st_stuff s_sound tables v_video wi_stuff w_checksum w_file
    w_main w_wad z_zone w_file_stdc doomgeneric)
pids=()
for name in "${sources[@]}"; do
    "$cc" -c -O2 -std=gnu11 -DNORMALUNIX -D_DEFAULT_SOURCE -DFEATURE_SOUND \
        -w -I"$doom" -I"$build/include" "$doom/$name.c" -o "$build/doom/$name.o" &
    pids+=($!)
done
for pid in "${pids[@]}"; do wait "$pid"; done

# The platform layer and the runtime units it uses, without an Ada run-time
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
for unit in "$here"/cubit-doom_*.adb; do
    compile_ada -gnatwa -gnatys "$unit"
done
compile_ada "$root/userspace/lib/input/cubit-keys.adb"
# The runtime units the platform layer needs that libc.a does not hold
# (it holds the startup table, clock and system facts units).
for unit in atomics futex_locks audio messages waits monotonic readiness channel_bells process_ids desktop_protocol desktop_messages \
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
    "$build"/doom/*.o "$build"/ada/*.o --manifest "$build/manifest.o"
