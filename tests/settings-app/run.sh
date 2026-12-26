#!/usr/bin/env bash
# Hosted regression suite for standalone System Settings (settings.app).
set -euo pipefail
here="$(cd "$(dirname "$0")" && pwd)"
root="$(cd "$here/../.." && pwd)"
mkdir -p "$here/build/source"

for unit in cubit.ads cubit-locale.ads cubit-locale.adb cubit-canonical_readers.ads cubit-canonical_readers.adb cubit-launch_arguments.ads cubit-launch_arguments.adb cubit-desktop_protocol.ads cubit-desktop_protocol.adb cubit-guest_clipboard_protocol.ads; do
  cmp -s "$root/userspace/runtime/gnat/$unit" "$here/build/source/$unit" ||
    cp "$root/userspace/runtime/gnat/$unit" "$here/build/source/"
done

make -C "$root/userspace/rust" fonts-host >/dev/null
(cd "$root/kernel" && alr exec -- gprbuild -p -q -j8 -P "$here/settings_app_tests.gpr")

cd "$here"
build/settings_app_tests "$@"
