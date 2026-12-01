#!/usr/bin/env bash
#  In-place rewrites only through their proved wrappers (IPC revision 2, S3a
#  slice 1 review A): Capability_Tables.Replace rewrites a live capability
#  in place, and its precondition (May_Replace) is proved only where a SPARK
#  wrapper builds the item (Memory_Objects.In_Place; S2b's receive-holder
#  re-stamp). The kernel glue is SPARK Off, so a direct call there would be
#  checked by nobody. This check fails on any call of Replace on a
#  capability table in kernel/src outside replace-callers-allowed.txt.
#
#  A call is "<anything>Tables.Replace", "<alias>.Replace" for a renaming of a
#  table instance, or an unqualified "Replace (" in a file with a use clause
#  for one (use ...Tables;).
#  Comments are skipped. capability_tables.ad[sb] itself is exempt.
#
#  replace-callers.sh          list the callers (file:line: text), exit 0
#  replace-callers.sh --check  fail on a caller not in the allowed list, or
#                              a listed file that no longer calls it (the
#                              list stays exact)
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
cd "$root"
callers=""
hits=""
for f in $(ls kernel/src/*.ad[sb] | sort); do
    case $f in kernel/src/capability_tables.ad[sb]) continue ;; esac
    code=$(sed -e 's/--.*$//' "$f")
    lines=$(grep -nE '\bTables\.Replace\b' <<<"$code" || true)
    if grep -qE '^\s*use\s+[A-Za-z_.]*Tables\s*;' <<<"$code"; then
        lines+=$'\n'$(grep -nE '(^|[^.A-Za-z_])Replace\s*\(' <<<"$code" || true)
    fi
    #  A renaming of a table instance: package X renames ...Tables; X.Replace.
    for alias in $(grep -oE '^\s*package\s+[A-Za-z_]+\s+renames\s+[A-Za-z_.]*Tables\s*;' <<<"$code" \
                   | awk '{print $2}'); do
        lines+=$'\n'$(grep -nE "\\b$alias\\.Replace\\b" <<<"$code" || true)
    done
    lines=$(sed '/^$/d' <<<"$lines" | sort -u)
    if [[ -n $lines ]]; then
        callers+="$f"$'\n'
        hits+=$(sed "s|^|$f:|" <<<"$lines")$'\n'
    fi
done
callers=$(sed '/^$/d' <<<"$callers")
if [[ ${1:-} != --check ]]; then
    printf '%s' "$hits"
    echo "replace-callers: $(wc -w <<<"$callers") files call Capability_Tables.Replace"
    exit 0
fi
allowed=$(sed -e 's/#.*$//' -e '/^\s*$/d' -e 's/\s*$//' "$here/replace-callers-allowed.txt" | sort)
fail=0
for f in $callers; do
    if ! grep -qxF "$f" <<<"$allowed"; then
        echo "replace-callers: $f calls Capability_Tables.Replace directly; build the item in a proved wrapper (Memory_Objects.In_Place)"
        grep "^$f:" <<<"$hits"
        fail=1
    fi
done
for f in $allowed; do
    if ! grep -qxF "$f" <<<"$callers"; then
        echo "replace-callers: $f is allowed but no longer calls Replace: remove it from replace-callers-allowed.txt"
        fail=1
    fi
done
if [[ $fail -eq 0 ]]; then echo "replace-callers: PASS ($(wc -w <<<"$callers") allowed callers)"; else exit 1; fi
