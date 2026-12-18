#!/usr/bin/env bash
# Hosted regression tests for USB HID Power Device (UPS) support:
#   - xhci USB configuration & role classification (APC 051D:0002, FIDO, composite)
#   - USB HID Power Device Class (0x84/0x85) report descriptor parsing & decoding
#   - CuBit.Power_Sources normalization, wire round-trip, summary, Deskbar text,
#     and power.svc protection policy evaluation.
set -euo pipefail
here="$(cd "$(dirname "$0")" && pwd)"
root="$(cd "$here/../.." && pwd)"
cd "$root/kernel"
alr exec -- gprbuild -q -p -P "$here/usb_ups_tests.gpr"
"$here/build/usb_ups_tests"
