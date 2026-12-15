#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"
gprbuild -q -p -P a11y_ime.gpr
./build/a11y_ime_tests
if [[ "${1:-}" == "--prove" ]]; then
  gnatprove -P a11y_ime.gpr --level=2 --warnings=error --checks-as-errors=on \
    -u cubit-ui-accessibility.ads cubit-ui-accessibility.adb \
       cubit-desktop_protocol.ads cubit-desktop_protocol.adb \
       osk_layouts.ads
fi
