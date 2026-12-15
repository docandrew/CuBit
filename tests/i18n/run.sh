#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"
gprbuild -q -p -P i18n.gpr
./build/i18n_tests
if [[ "${1:-}" == "--prove" ]]; then
  gnatprove -P i18n.gpr --level=2 --warnings=error --checks-as-errors=on \
    -u cubit-locale.ads cubit-locale.adb \
       cubit-installer_protocol.ads cubit-installer_protocol.adb \
       install_wizard_model.ads install_wizard_model.adb \
       compositor_glyph_layout.ads
fi
