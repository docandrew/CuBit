#!/usr/bin/env bash
#  GNATprove Level 2 proof of Desktop_Async_Worker lock discipline across
#  Desktop_Network_Refresh and Desktop_Power_Refresh. Run inside nix develop.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
mkdir -p "$here/build/runtime_specs"
rm -f "$here/build/runtime_specs/"*.ads "$here/build/runtime_specs/"*.adb
cp "$root/userspace/runtime/gnat/"cubit*.ads "$here/build/runtime_specs/"
cp "$root/userspace/runtime/gnat/cubit-slot_rings.adb" \
   "$root/userspace/runtime/gnat/cubit-channel_rings.adb" \
   "$root/userspace/runtime/gnat/cubit-handles-services.adb" \
   "$root/userspace/runtime/gnat/cubit-settings.adb" \
   "$here/build/runtime_specs/" 2>/dev/null || true

cd "$root/kernel"
alr exec -- gnatprove -P "$here/desktop_lock_proof.gpr" -j4 \
  -u desktop_async_worker.ads \
  -u desktop_network_refresh.adb \
  -u desktop_power_refresh.adb \
  --level=2 --checks-as-errors=on --report=fail
cat "$here/build/obj/gnatprove/gnatprove.out"
echo "DESKTOP LOCK PROTOCOL SPARK PROOF: PASS"
