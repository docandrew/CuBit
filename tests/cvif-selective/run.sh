#!/usr/bin/env bash
# Run from a Nix development shell after make -C userspace/rust fonts-host.
set -euo pipefail
cd "$(dirname "$0")"
ulimit -s 262144
export PYTHONDONTWRITEBYTECODE=1
select_pack() { python3 ../../tools/select_stock_icons.py "$@"; }
build_app() { gprbuild -p -q -j6 -P selective.gpr -XCVIF_MODE="$1" "$2.adb"; }
select_pack --full build/full/art
build_app full playback
build_app full file_preview
build/full/playback sweep true >build/full.pixels
build/full/file_preview build/full.ppm
for app in playback file_preview; do
    select_pack --binder "build/full/obj/b__${app}.adb" "build/$app/art"
    build_app "$app" "$app"
done
build/playback/playback sweep false >build/small.pixels
build/file_preview/file_preview build/small.ppm
cmp build/full.pixels build/small.pixels
cmp build/full.ppm build/small.ppm
select_pack --binder build/full/obj/b__playback.adb --include sweep build/extra/art
build_app extra playback
build/extra/playback sweep true >build/extra.pixels
cmp build/full.pixels build/extra.pixels
python3 verify.py
