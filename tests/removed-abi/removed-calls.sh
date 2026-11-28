#!/usr/bin/env bash
#  Removed system calls stay removed (PLAN-V2 section 15). Every name a
#  removed call had (removed-calls.txt: its SYSCALL_ constant and aliases)
#  is searched for in kernel/, userspace/ and tests/, the library included.
#  A comment line that says the call was removed, retired or replaced is
#  history, not a use.
#
#  removed-calls.sh          list the uses (file:line: name), exit 0
#  removed-calls.sh --check  fail on a use outside removed-calls-allowed.txt,
#                            or on a listed file that no longer has one (the
#                            list only shrinks: stale copies of old sources
#                            kept as fixtures, to be refreshed by their owner)
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
cd "$root"
names=()
while read -r name number step aliases; do
    [[ -z $name || $name == \#* ]] && continue
    names+=("$name")
    for a in $aliases; do names+=("$a"); done
done < "$here/removed-calls.txt"
uses=""
for n in "${names[@]}"; do
    re="\\b${n//./\\.}\\b"
    hits=$(grep -rnE --include='*.ad[sb]' --include='*.c' --include='*.h' --include='*.rs' \
             --include='*.S' --include='*.s' --include='*.py' --include='*.sh' --include='*.ccl' \
             "$re" kernel userspace tests 2>/dev/null \
           | grep -vE '^[^:]*/(build|obj|target|alire)/' \
           | grep -v '^tests/removed-abi/' \
           | grep -viE '^[^:]+:[0-9]+:\s*(--|//|#|/?\*).*(remov|retir|replac)' || true)
    [[ -n $hits ]] && uses+="$(sed "s/\$/  [$n]/" <<<"$hits")"$'\n'
done
uses=$(sed '/^$/d' <<<"$uses" | sort -u)
files=$(cut -d: -f1 <<<"$uses" | sed '/^$/d' | sort -u)
if [[ ${1:-} != --check ]]; then
    [[ -n $uses ]] && echo "$uses"
    echo "removed-calls: $(wc -w <<<"$files") files use a removed call's name"
    exit 0
fi
allowed="$here/removed-calls-allowed.txt"
fail=0
for f in $files; do
    if ! grep -qxF "$f" "$allowed" 2>/dev/null; then
        echo "removed-calls: $f uses a removed system call:"
        grep -F "$f:" <<<"$uses" | sed 's/^/  /'
        fail=1
    fi
done
if [[ -f $allowed ]]; then
    while IFS= read -r f; do
        [[ -z $f || $f == \#* ]] && continue
        if ! grep -qxF "$f" <<<"$files"; then
            echo "removed-calls: $f no longer uses one: remove it from removed-calls-allowed.txt"
            fail=1
        fi
    done < "$allowed"
fi
(( fail == 0 )) && echo "removed-calls: PASS ($(sed '/^$/d' <<<"$files" | wc -l) stale fixture files listed)"
exit $fail
