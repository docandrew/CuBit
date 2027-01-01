#!/usr/bin/env bash
set -euo pipefail

here="$(cd "$(dirname "$0")" && pwd)"
root="$(cd "$here/../.." && pwd)"
prove=0

for arg in "$@"; do
  case "$arg" in
    --prove) prove=1 ;;
    *)
      echo "usage: $0 [--prove]" >&2
      exit 2
      ;;
  esac
done

# 1. Static hygiene checks (FOUND-001.1 / FOUND-001.4 / FOUND-001.5)
echo "[foundation] Checking zero raw hex Foundation authorityTag literals in procmgr/main.adb..."
if grep -nE '16#(5553_4241_5544_0001|4D4F_4445_4C53_0001|4341_4D45_5241_0001|4341_4D45_5241_0002|4254_4144_4D49_0001|4254_4F42_5356_0001|4254_5349_4E4B_0001|444D_4254_4341_0001|444D_5649_4445_0001|4857_564B|4D49_5845_5200_0001|8000_0000_0000_0001|8000_0000_0000_0002|4143_5049_4F42_5356|4449_534B_494E_5354|4453_4350_0000_0001|5057_524D_4752_0001|5057_5244_534B_0001|5057_5243_4F4E_0001|5057_5253_5243_0001|5057_5250_524F_0001|4D49_5845_5200_0002|5343_4252|5343_4144|4C48_544C|4C48_5343|5450_4D56|4143_5049_4445_5653|5343_504F|8000_0000_0000_0003)#' \
     "$root/userspace/services/procmgr/main.adb"; then
  echo "ERROR: raw hex Foundation authority tag literal found in procmgr/main.adb!" >&2
  exit 1
fi

echo "[foundation] Checking zero hand-rolled Call_Lending to secrets.svc in migrated callers..."
for f in \
  "$root/userspace/services/wifi/wifi_secrets_client.adb" \
  "$root/userspace/helpers/ssh-sign/main.adb"; do
  if grep -n 'Call_Lending' "$f"; then
    echo "ERROR: hand-rolled Call_Lending found in $f (use CuBit.Secrets.Client)!" >&2
    exit 1
  fi
done

if grep -nE 'Call_Lending\s*\(\s*Secrets_Endpoint|Call_Lending\s*\(\s*Secrets_EP|Call_Lending\s*\(\s*Startup\.Secrets' \
     "$root/userspace/services/bluetooth/main.adb" \
     "$root/userspace/apps/secrets/main.adb" \
     "$root/userspace/helpers/common/login_helper_session.adb"; then
  echo "ERROR: hand-rolled secrets Call_Lending found (use CuBit.Secrets.Client)!" >&2
  exit 1
fi

echo "[foundation] Checking zero pragma Assume in userspace/lib/foundation/..."
if grep -rnE '^[[:space:]]*pragma[[:space:]]+Assume' "$root/userspace/lib/foundation/"; then
  echo "ERROR: pragma Assume forbidden in CuBit.Foundation!" >&2
  exit 1
fi

echo "[foundation] Checking CuBit.Foundation.Service sleeps only through Sleep_Guard permits..."
if sed 's/--.*//' "$root/userspace/lib/foundation/cubit-foundation-service.adb" \
     | grep -nE 'RT\.(Receive_Request_Until|Wait_Activity_Until)\b'; then
  echo "ERROR: CuBit.Foundation.Service must sleep only via Authorize_Service_Sleep + Receive_Request_Armed/Wait_Activity_Armed!" >&2
  exit 1
fi

echo "[foundation] Checking zero IPC Poll_Request calls inside Before_Sleep / Prepare_Sleep callbacks..."
if python3 - "$root/userspace" <<'PY'
import pathlib, re, sys

root = pathlib.Path(sys.argv[1])
bad = []
proc_start = re.compile(r'^\s*procedure\s+((?:Before_\w*Sleep\w*)|(?:FS_Before_Sleep)|(?:Prepare_Sleep))\b', re.IGNORECASE)
poll_call = re.compile(r'\b(Poll_Request|Poll_Service_Request|Poll_Any_Ipc)\b')

for path in root.rglob('*.adb'):
    if any(part in ('build', 'obj', 'musl-src') for part in path.parts):
        continue
    text = path.read_text(errors='ignore').splitlines()
    in_proc = None
    for lineno, raw in enumerate(text, 1):
        code = raw.split('--', 1)[0]
        if in_proc is None:
            m = proc_start.match(code)
            if m:
                in_proc = m.group(1)
        else:
            if poll_call.search(code):
                bad.append(f"{path}:{lineno}: {in_proc} calls {poll_call.search(code).group(1)}")
            if re.match(rf'^\s*end\s+{re.escape(in_proc)}\s*;', code, re.IGNORECASE):
                in_proc = None

if bad:
    for line in bad:
        print("ERROR:", line, file=sys.stderr)
    sys.exit(1)
PY
then
  :
else
  echo "ERROR: Before_Sleep / Prepare_Sleep callbacks must not poll IPC (risks lost wakeups after arming doorbells)!" >&2
  exit 1
fi

echo "[foundation] Checking zero Try_Send_Drop_If_Busy calls in production services/drivers/runtime/helpers/CCL/foundation..."
for d in \
  userspace/lib/foundation \
  userspace/drivers \
  userspace/ccl \
  userspace/helpers; do
  if [ -d "$root/$d" ] && grep -rn --exclude-dir=build --exclude-dir=obj --include="*.ad[sb]" 'Try_Send_Drop_If_Busy' "$root/$d"; then
    echo "ERROR: Try_Send_Drop_If_Busy forbidden in $d!" >&2
    exit 1
  fi
done
services_hits=$(find "$root/userspace/services" \( -name build -o -name obj \) -prune -o \
  -type f \( -name '*.ads' -o -name '*.adb' \) \
  ! -path "$root/userspace/services/xhci/main.adb" \
  -exec grep -Hn 'Try_Send_Drop_If_Busy' {} + || true)
if [ -n "$services_hits" ]; then
  echo "$services_hits" >&2
  echo "ERROR: Try_Send_Drop_If_Busy forbidden in userspace/services (outside xhci/main.adb snapshot)!" >&2
  exit 1
fi
if grep -rn --exclude-dir=build --exclude-dir=obj --include="*.ad[sb]" \
     --exclude="cubit-handles-ipc.ads" --exclude="cubit-handles-ipc.adb" \
     'Try_Send_Drop_If_Busy' "$root/userspace/runtime/gnat"; then
  echo "ERROR: Try_Send_Drop_If_Busy forbidden in userspace/runtime/gnat!" >&2
  exit 1
fi
xhci_main="$root/userspace/services/xhci/main.adb"
xhci_total=$(grep -c 'Try_Send_Drop_If_Busy' "$xhci_main" || true)
xhci_diag=$(sed -n '/procedure Maybe_Print_Diagnostics/,/end Maybe_Print_Diagnostics;/p' "$xhci_main" | grep -c 'Try_Send_Drop_If_Busy' || true)
if [ "$xhci_total" -gt 1 ] || [ "$xhci_total" -ne "$xhci_diag" ]; then
  echo "ERROR: Try_Send_Drop_If_Busy in userspace/services/xhci/main.adb must be at most the single Maybe_Print_Diagnostics snapshot call!" >&2
  exit 1
fi

MIGRATED_COMPONENTS=(
  "userspace/services/bluetooth/main.adb"
  "userspace/services/camera/main.adb"
  "userspace/services/clock/main.adb"
  "userspace/services/hwkey/hwkey_main.adb"
  "userspace/services/lexicon/main.adb"
  "userspace/services/llm/main.adb"
  "userspace/services/metricsvc/main.adb"
  "userspace/services/models/main.adb"
  "userspace/services/secrets/main.adb"
  "userspace/services/snapshots/main.adb"
  "userspace/services/tls/main.adb"
  "userspace/services/usb-audio/main.adb"
  "userspace/services/igc/main.adb"
  "userspace/services/virtio-net/main.adb"
  "userspace/services/rtw89/main.adb"
  "userspace/services/netstack/netstack_service.adb"
  "userspace/services/netmgr/main.adb"
  "userspace/services/wifi/main.adb"
  "userspace/drivers/tpm/main.adb"
  "userspace/ccl/apps/ccl-remote/main.adb"
  "userspace/services/gpio/main.adb"
  "userspace/services/i2c-dw/main.adb"
  "userspace/services/ps2/main.adb"
  "userspace/services/virtio-input/main.adb"
  "userspace/services/hid-i2c/main.adb"
  "userspace/services/nvme/main.adb"
  "userspace/services/ata/main.adb"
  "userspace/services/ramdisk/main.adb"
  "userspace/services/ufs/main.adb"
  "userspace/services/xhci/main.adb"
  "userspace/services/virtio-gpu/main.adb"
  "userspace/services/radeon-gpu/main.adb"
  "userspace/services/intel-gpu/main.adb"
  "userspace/services/hda/main.adb"
  "userspace/services/mixer/main.adb"
  "userspace/apps/vst-osc/main.adb"
  "userspace/apps/vst-filter/main.adb"
  "userspace/apps/vst-fx/main.adb"
  "userspace/services/timesync/main.adb"
  "userspace/services/power/main.adb"
  "userspace/services/acpi/server/native/acpi_server_native.adb"
  "userspace/services/installer/main.adb"
  "userspace/helpers/http-auth/main.adb"
  "userspace/helpers/imap-login/main.adb"
  "userspace/helpers/smtp-login/main.adb"
  "userspace/helpers/ssh-sign/main.adb"
  "userspace/ccl/services/test-host/main.adb"
  "userspace/apps/file-picker/main.adb"
  "userspace/ccl/apps/ccl-control/main.adb"
  "userspace/ccl/apps/ccl-vm/main.adb"
  "userspace/apps/ssh/main.adb"
  "userspace/apps/converger/main.adb"
  "userspace/apps/models-fetch/main.adb"
  "userspace/apps/wget/main.adb"
  "userspace/apps/shell/main.adb"
  "userspace/apps/archives/main.adb"
  "userspace/apps/docs/main.adb"
  "userspace/apps/notes/main.adb"
  "userspace/apps/video/main.adb"
  "userspace/apps/weather/main.adb"
  "userspace/services/logstore/main.adb"
  "userspace/services/config-storage/worker_host.adb"
  "userspace/services/config/main.adb"
  "userspace/services/filesystem/main.adb"
  "userspace/services/extfs/main.adb"
  "userspace/services/fat32/main.adb"
  "userspace/services/display/main.adb"
  "userspace/services/desktop/main.adb"
  "userspace/services/devmgr/main.adb"
  "userspace/services/procmgr/main.adb"
  "userspace/services/virtio-9p/main.adb"
  "userspace/services/virtio-serial/main.adb"
  "userspace/services/guest-tools/main.adb"
  "userspace/apps/vmhost-check/main.adb"
  "userspace/apps/bcachefs-vfs-check/main.adb"
)
echo "[foundation] Checking MIGRATED_COMPONENTS (${#MIGRATED_COMPONENTS[@]}) Foundation instantiations..."

for rel in "${MIGRATED_COMPONENTS[@]}"; do
  f="$root/$rel"
  if [ ! -f "$f" ]; then
    echo "ERROR: missing migrated component entrypoint $rel" >&2
    exit 1
  fi
  if ! grep -qE '\bnew[[:space:]]+CuBit\.Foundation\.(Service|Driver|Block_Driver|Net_Driver|GPU_Driver|Input_Driver|Audio_Driver|Filesystem|App)\b' "$f"; then
    echo "ERROR: $rel does not instantiate a CuBit.Foundation.* generic!" >&2
    exit 1
  fi
  if sed 's/--.*//' "$f" | grep -nE 'CuBit\.Messages\.Receive|\breceive[[:space:]]*\(|Wait_Activity'; then
    echo "ERROR: $rel still contains raw Receive / blocking receive / Wait_Activity loop!" >&2
    exit 1
  fi
done

# 2. Build and run hosted Audit + Lifecycle unit test suite (< 1 s run)
cd "$root/kernel"
alr exec -- gprbuild -p -q -P "$here/foundation_tests.gpr"
"$here/build/main" "$root"

# 3. Optional GNATprove Level 2 proof on pure contracts & authority policy
if [ "$prove" -eq 1 ]; then
  echo "[foundation] Running GNATprove Level 2 on pure Foundation contracts & policy..."
  alr exec -- gnatprove -P "$here/prove.gpr" -j2 --level=2 --checks-as-errors=on --report=fail \
    -u \
    cubit-file_picker_codec.adb \
    cubit-foundation-authority_policy.adb \
    cubit-foundation-sleep_guard.adb \
    cubit-foundation-contracts-acpi.adb \
    cubit-foundation-contracts-config.adb \
    cubit-foundation-contracts-desktop.adb \
    cubit-foundation-contracts-display.adb \
    cubit-foundation-contracts-file_picker.adb \
    cubit-foundation-contracts-filesystem.adb \
    cubit-foundation-contracts-hwkey.adb \
    cubit-foundation-contracts-installer.adb \
    cubit-foundation-contracts-mixer.adb \
    cubit-foundation-contracts-netmgr.adb \
    cubit-foundation-contracts-power.adb \
    cubit-foundation-contracts-secrets.adb \
    cubit-foundation-contracts-tls.adb \
    cubit-foundation-contracts-volume_backend.adb
  grep -E "^(Summary|Total|Run-time|Assertions|Functional)" \
      "$here/build-prove/gnatprove/gnatprove.out" || true
fi
