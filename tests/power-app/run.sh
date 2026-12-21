#!/usr/bin/env bash
# Hosted regression + HIG Layout_Healthy audit for Power Manager (power.app).
set -euo pipefail
here="$(cd "$(dirname "$0")" && pwd)"
root="$(cd "$here/../.." && pwd)"
mkdir -p "$here/build/source"

for unit in cubit.ads cubit-cpu_power.ads cubit-power_sources.ads cubit-power_sources.adb cubit-locale.ads cubit-locale.adb; do
  cmp -s "$root/userspace/runtime/gnat/$unit" "$here/build/source/$unit" ||
    cp "$root/userspace/runtime/gnat/$unit" "$here/build/source/"
done

make -C "$root/userspace/rust" fonts-host >/dev/null
(cd "$root/kernel" && alr exec -- gprbuild -p -q -j8 -P "$here/power_app_tests.gpr")

cd "$here"
build/power_app_tests "$@"
