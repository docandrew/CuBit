#!/usr/bin/env bash
# Hosted tests, latency benchmark, CCL RPC tests, and real CuBit.UI PNG
# screenshot capture for Clock (clock.app, APP-010.1).
set -euo pipefail
here="$(cd "$(dirname "$0")" && pwd)"
root="$(cd "$here/../.." && pwd)"
shots="${CLOCK_SCREENSHOTS:-$here/build/screenshots}"
mkdir -p "$here/build/source" "$shots"

for unit in cubit.ads cubit-locale.ads cubit-locale.adb; do
  cmp -s "$root/userspace/runtime/gnat/$unit" "$here/build/source/$unit" ||
    cp "$root/userspace/runtime/gnat/$unit" "$here/build/source/"
done

make -C "$root/userspace/rust" fonts-host >/dev/null
(cd "$root/kernel" && alr exec -- gprbuild -p -q -j8 -P "$here/clock_app_tests.gpr")

rm -f "$here"/build/*.ppm
cd "$here"
build/clock_app_tests "$@"

for f in "$here"/build/*.ppm; do
  python3 -c "import sys; from PIL import Image; Image.open(sys.argv[1]).save(sys.argv[2])" \
    "$f" "$shots/$(basename "${f%.ppm}").png"
  echo "screenshot: $shots/$(basename "${f%.ppm}").png"
done
