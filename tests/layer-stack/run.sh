#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"
gprbuild -q -p -P layer_stack.gpr
./build/layer_stack_tests
if [[ "${1:-}" == "--prove" ]]; then
  gnatprove -P layer_stack.gpr --level=2 --warnings=error \
    -u compositor_layer_stack.ads compositor_layer_stack.adb \
       compositor_layer_policy.ads compositor_layer_policy.adb \
       cubit-desktop_protocol.ads cubit-desktop_protocol.adb
fi
