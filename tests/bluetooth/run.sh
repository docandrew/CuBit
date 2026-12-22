#!/usr/bin/env bash
# Hosted regression tests & GNATprove Level 2 proofs for native CuBitOS Bluetooth:
#   - Pure SPARK protocol stack (HCI, L2CAP, SDP, AVDTP/SBC, HIDP, btrtl)
#   - xHCI USB Bluetooth descriptor & role classification (incl. Realtek 0BDA:4853)
set -euo pipefail

here="$(cd "$(dirname "$0")" && pwd)"
root="$(cd "$here/../.." && pwd)"
prove=0

for arg in "$@"; do
  case "$arg" in
    --prove) prove=1 ;;
    *) echo "usage: $0 [--prove]" >&2; exit 2 ;;
  esac
done

cd "$root/kernel"
alr exec -- gprbuild -q -p -P "$here/bluetooth_tests.gpr"
"$here/build/main"

if [ "$prove" -eq 1 ]; then
  if grep -rnE '^[[:space:]]*pragma[[:space:]]+Assume' "$root/userspace/lib/bluetooth/" \
       "$root/userspace/services/xhci/usb_configurations.ads" \
       "$root/userspace/services/xhci/usb_configurations.adb" \
       "$root/userspace/services/xhci/usb_device_roles.ads"; then
    echo "FAIL: pragma Assume found in proved Bluetooth units" >&2
    exit 1
  fi
  units=()
  for f in "$root"/userspace/lib/bluetooth/cubit-*.ad[sb]; do
    units+=(-u "$(basename "$f")")
  done
  units+=(-u usb_configurations.adb -u usb_device_roles.ads)
  alr exec -- gnatprove -P "$here/prove.gpr" --no-subprojects --mode=all --level=2 --checks-as-errors=on --report=statistics "${units[@]}"
fi
