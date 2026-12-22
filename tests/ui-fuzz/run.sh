#!/usr/bin/env bash
#  Hosted UI-066 chaos/fuzz/lifecycle/focus/geometry + stack-usage gate.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)

gprbuild -p -q -P "$here/ui_fuzz.gpr" -j2
"$here/build/ui_fuzz"

#  UI-066.6 stack-usage gate: ensure CCL.Objects.Views.Capture + Validate_And_Index
#  stay strictly <= 8,192 bytes static stack.
gprbuild -p -q -f -P "$root/tests/ccl-objects/objects.gpr" \
  -u ccl-objects-views.adb ccl-objects.adb -cargs -fstack-usage

python3 - "$root/tests/ccl-objects" <<'PY'
import glob, os, sys

base = sys.argv[1]
su_files = glob.glob(os.path.join(base, "**", "ccl-objects-views.su"), recursive=True)
assert su_files, "ccl-objects-views.su not found"
cap_max = 0
for path in su_files:
    with open(path) as f:
        for line in f:
            parts = line.strip().split("\t")
            if len(parts) >= 2:
                sym = parts[0].split(":")[-1]
                sz = int(parts[1])
                if sym in ("CAPTURE", "VALIDATE_AND_INDEX"):
                    cap_max = max(cap_max, sz)
                    assert sz <= 8192, f"{sym} stack frame {sz} > 8192"
print(f"PASS stack-usage gate: CCL.Objects.Views max Capture/Validate_And_Index frame = {cap_max} bytes (<= 8192)")
PY
