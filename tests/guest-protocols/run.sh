#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"
gnatprove -P prove.gpr --level=2 --checks-as-errors=on
gprbuild -q -P tests.gpr
./build/guest_protocol_tests
