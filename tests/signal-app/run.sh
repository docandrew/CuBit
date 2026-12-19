#!/usr/bin/env bash
# Hosted tests for CuBit Signal Messenger (signal.app, APP-010.15).
set -euo pipefail
here="$(cd "$(dirname "$0")" && pwd)"
root="$(cd "$here/../.." && pwd)"
shots="${SIGNAL_SCREENSHOTS:-$here/build/screenshots}"
mkdir -p "$here/build/source" "$shots"

for unit in cubit.ads cubit-locale.ads cubit-locale.adb \
            cubit-desktop_protocol.ads cubit-desktop_protocol.adb; do
  cmp -s "$root/userspace/runtime/gnat/$unit" "$here/build/source/$unit" ||
    cp "$root/userspace/runtime/gnat/$unit" "$here/build/source/"
done

make -C "$root/userspace/rust" fonts-host signal-host >/dev/null
(cd "$root/kernel" && alr exec -- gprbuild -p -q -j8 -P "$here/signal_tests.gpr")

rm -f "$here"/build/*.ppm
cd "$here"
build/signal_tests "$@"

for f in "$here"/build/*.ppm; do
  python3 -c "import sys; from PIL import Image; Image.open(sys.argv[1]).save(sys.argv[2])" \
    "$f" "$shots/$(basename "${f%.ppm}").png"
  echo "screenshot: $shots/$(basename "${f%.ppm}").png"
done
