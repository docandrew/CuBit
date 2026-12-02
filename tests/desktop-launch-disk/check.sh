#!/usr/bin/env bash
# The desktop VM's three app lists agree (found 2026-11-28: Debugger, SameBoy,
# Agent missing from the disk; Teapots missing from the Apps menu).
#   menu   = system.ccl's Launch_Entry programs (the Apps menu)
#   grants = Desktop's manifest (Launch "...")
#   disk   = what `make prepare-desktop-disk` copies onto the VM disk
# Checks: every menu program is granted and on the disk; every granted
# program has a menu entry, except the listed launch-only ones.
# Run inside `nix develop` from the repository root.
set -u
cd "$(dirname "$0")/../.."
# ladybird-browser.app joins the disk when LADYBIRD_STAGE is supplied.
OPTIONAL_ON_DISK="ladybird-browser.app"
# Granted but launched from elsewhere, not from the Apps menu.
LAUNCH_ONLY="boot-logs.app"
menu=$(grep -oE 'Launch_Action\.Program "[^"]+"' system.ccl | cut -d'"' -f2 | sort -u)
grants=$(grep -oE '\(Launch "[^"]+"\)' userspace/services/desktop/manifest.ccl | cut -d'"' -f2 | sort -u)
disk=$(make -s -n -C kernel prepare-desktop-disk 2>/dev/null | grep -oE 'isodir/boot/[^ ]+' | sed 's#isodir/boot/##' | sort -u)
[ -n "$menu" ] && [ -n "$grants" ] && [ -n "$disk" ] || { echo "FAIL: could not read one of the lists"; exit 2; }
fail=0
for p in $menu; do
  grep -qxF "$p" <<<"$grants" || { echo "FAIL: $p is in the Apps menu but Desktop may not launch it"; fail=1; }
  if ! grep -qxF "$p" <<<"$disk" && ! grep -qxF "$p" <<<"$(tr ' ' '\n' <<<"$OPTIONAL_ON_DISK")"; then
    echo "FAIL: $p is in the Apps menu but not on the desktop VM disk"; fail=1
  fi
done
for p in $grants; do
  grep -qxF "$p" <<<"$menu" || grep -qxF "$p" <<<"$(tr ' ' '\n' <<<"$LAUNCH_ONLY")" || { echo "FAIL: $p is granted but has no Apps menu entry"; fail=1; }
done
[ $fail = 0 ] && echo "PASS: $(wc -w <<<"$menu") menu programs granted and on the disk"
exit $fail
