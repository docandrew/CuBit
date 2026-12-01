#!/usr/bin/env bash
#  Removed-ABI guard (IPC-013, IPC-012): fails when a removed system call,
#  form or binding comes back, or when the system call count grows.
#
#  * names/*.txt, one file per workstream: one identifier (matched as a
#    whole word) or "quoted string" (matched literally) per line, then
#    "# <step that removed it>". Blank lines and lines starting with # are
#    skipped.
#  * Searched: kernel/src, shared, userspace/runtime, userspace/libc,
#    userspace/lib. A line is allowed when it is a comment that says
#    "removed" (the record of the removal itself).
#  * syscall-count: the number of SyscallNumber literals in
#    kernel/src/syscall.ads may only go down; lower it here when a step
#    removes one.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
dirs=()
for d in kernel/src shared userspace/runtime userspace/libc userspace/lib; do
    [[ -d "$root/$d" ]] && dirs+=("$root/$d")
done
fail=0
for list in "$here"/names/*.txt; do
    while IFS= read -r raw || [[ -n $raw ]]; do
        line=${raw%%#*}
        line=$(sed -e 's/^[[:space:]]*//' -e 's/[[:space:]]*$//' <<<"$line")
        [[ -z $line ]] && continue
        if [[ $line == \"*\" ]]; then
            pattern=${line:1:${#line}-2}
            hits=$(grep -rnF --exclude-dir=build -- "$pattern" "${dirs[@]}" || true)
        else
            hits=$(grep -rnw --exclude-dir=build -- "$line" "${dirs[@]}" || true)
        fi
        hits=$(grep -viE '(--|//|#|/\*).*removed' <<<"$hits" || true)
        if [[ -n $hits ]]; then
            echo "removed-abi: $line ($(basename "$list")) is back:"
            sed 's/^/  /' <<<"$hits"
            fail=1
        fi
    done < "$list"
done
count=$(awk '/type SyscallNumber is \(/{f=1;next}
             f&&/\)/{sub(/\).*/,""); if ($0 ~ /SYSCALL_/) n++; f=0}
             f&&/SYSCALL_/{n++} END{print n}' "$root/kernel/src/syscall.ads")
pinned=$(tr -d '[:space:]' < "$here/syscall-count")
if (( count > pinned )); then
    echo "removed-abi: $count system calls, more than the pinned $pinned"
    fail=1
elif (( count < pinned )); then
    echo "removed-abi: $count system calls, fewer than the pinned $pinned: lower tests/removed-abi/syscall-count"
    fail=1
fi
if (( fail == 0 )); then
    echo "removed-abi: PASS ($count system calls)"
fi
exit $fail
