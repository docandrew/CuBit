#!/usr/bin/env bash
# PWR-002 CPU power profiles: hosted unit tests + SPARK level-2 proof over
# CPU_Power_Policy, Platform_Power_ABI, and CuBit.CPU_Power.
set -euo pipefail
cd "$(dirname "$0")/../../kernel"
alr exec -- gprbuild -q -p -P ../tests/cpu-power/cpu_power.gpr
../tests/cpu-power/build/cpu_power_tests
alr exec -- gnatprove -P ../tests/cpu-power/cpu_power.gpr \
  -u cpu_power_policy.adb -u platform_power_abi.ads -u cubit-cpu_power.ads \
  -u power_protection_policy.adb \
  --level=2 --timeout=60 --report=fail --checks-as-errors=on -j2
echo 'cpu power: proved'
