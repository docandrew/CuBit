#!/usr/bin/env bash
# Cross-platform Linux host runner for CuBit Icon Studio (.cvif editor & viewer).
# Usage:
#   tools/icon-studio/run.sh [icon.cvif | applications.cvif]
#   tools/icon-studio/run.sh --test [pack.cvif]
#   tools/icon-studio/run.sh --snapshot out.ppm [pack.cvif]
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
ROOT="$(cd "$HERE/../.." && pwd)"
mkdir -p "$HERE/build/source"

for unit in cubit.ads cubit-filesystems.ads cubit-filesystems.adb cubit-directory_paths.ads \
            cubit-directory_paths.adb \
            cubit-messages.ads cubit-messages.adb cubit-process_ids.ads cubit-process_ids.adb \
            cubit-handles.ads cubit-kernel_abi.ads cubit-filesystem_queues.ads \
            cubit-submission_queues.ads cubit-submission_queues.adb cubit-slot_rings.ads \
            cubit-slot_rings.adb cubit-channel_rings.ads cubit-channel_rings.adb \
            cubit-channel_contracts.ads cubit-channel_contracts.adb cubit-protocols.ads \
            cubit-directory_pages.ads cubit-directory_pages.adb cubit-failures.ads cubit-failures.adb \
            cubit-filesystem_events.ads cubit-filesystem_events.adb cubit-volume_descriptions.ads \
            cubit-volume_descriptions.adb cubit-file_access.ads cubit-file_access.adb \
            cubit-published_clock.ads cubit-published_clock.adb cubit-kernel_calls.ads \
            cubit-kernel_calls.adb; do
  if [ -f "$ROOT/userspace/runtime/gnat/$unit" ]; then
    cmp -s "$ROOT/userspace/runtime/gnat/$unit" "$HERE/build/source/$unit" ||
      cp "$ROOT/userspace/runtime/gnat/$unit" "$HERE/build/source/"
  fi
done
for unit in clock_publication.ads clock_publication.adb clock_publication-sample.ads clock_publication-sample.adb; do
  if [ -f "$ROOT/shared/time/$unit" ]; then
    cmp -s "$ROOT/shared/time/$unit" "$HERE/build/source/$unit" ||
      cp "$ROOT/shared/time/$unit" "$HERE/build/source/"
  fi
done

(cd "$ROOT/kernel" && alr exec -- gprbuild -p -q -j8 -P "$HERE/icon_studio_host.gpr" icon_studio_linux.adb)
exec "$HERE/build/icon_studio_linux" "$@"
