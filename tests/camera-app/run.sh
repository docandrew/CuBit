#!/usr/bin/env bash
# Linux-hosted UI Layout_Healthy audit & keyboard tests for camera.app.
set -euo pipefail
here="$(cd "$(dirname "$0")" && pwd)"
root="$(cd "$here/../.." && pwd)"
mkdir -p "$here/build/source"

for unit in cubit.ads cubit-locale.ads cubit-locale.adb; do
   cmp -s "$root/userspace/runtime/gnat/$unit" "$here/build/source/$unit" ||
      cp "$root/userspace/runtime/gnat/$unit" "$here/build/source/"
done

make -C "$root/userspace/rust" fonts-host >/dev/null
(cd "$root/kernel" && alr exec -- gprbuild -p -q -j4 -P "$here/camera_app_tests.gpr")
"$here/build/camera_app_tests"
