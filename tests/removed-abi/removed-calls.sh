#!/usr/bin/env bash
#  Removed system calls stay removed (PLAN-V2 section 15). Searched in
#  kernel/, userspace/ and tests/, the library included:
#
#  * names: every name a removed call had (removed-calls.txt: its SYSCALL_
#    constant and aliases), as a whole word;
#  * numbers: a removed call's old number where a system-call number goes,
#    so a hand-rolled call is caught too: syscall (N, ...), cubit_syscallK
#    (N, ...), an assembler move of N into eax or rax or an equ, an
#    enumerator Name = N, and a constant whose name says it is a call (SYS, SYSCALL,
#    CALL, REPLY, SEND, RECV, WAIT; Ada, C #define, Rust const) and whose
#    value is N.
#
#  A comment that records the removal (removed, retired, replaced) is
#  history, not a use. Comments are recognised by language: Ada --, C and
#  Rust // and /* */, assembler ; and #, shell, Python and CCL #. A C
#  preprocessor line (#define, #if ...) is code, not a comment.
#
#  removed-calls.sh          list the uses (file:line: text  [name]), exit 0
#  removed-calls.sh --check  fail on a use outside removed-calls-allowed.txt,
#                            or on a listed file that no longer has one (the
#                            list only shrinks: stale copies of old sources
#                            kept as fixtures, to be refreshed by their owner)
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
cd "$root"
names=()
numbers=()
while read -r name number step aliases; do
    [[ -z $name || $name == \#* ]] && continue
    names+=("$name")
    numbers+=("$number")
    for a in $aliases; do names+=("$a"); done
done < "$here/removed-calls.txt"
includes=(--include='*.ad[sb]' --include='*.c' --include='*.h' --include='*.rs'
          --include='*.S' --include='*.s' --include='*.asm' --include='*.inc'
          --include='*.py' --include='*.sh' --include='*.ccl')
#  file:line:text lines, but for build output and removal-recording comments.
not_history() {
    python3 -I -c '
import re, sys
history = re.compile(r"(remov|retir|replac)", re.I)
preprocessor = re.compile(r"#\s*(define|if|ifdef|ifndef|elif|else|endif|include|undef)\b")
def comment(path, text):
    t = text.lstrip()
    if path.endswith((".ads", ".adb")):
        return t.startswith("--")
    if path.endswith((".c", ".h", ".rs")):
        return t.startswith(("//", "/*", "*"))
    if path.endswith((".asm", ".inc", ".s", ".S")):
        return t.startswith((";", "//", "/*")) or (t.startswith("#") and not preprocessor.match(t))
    return t.startswith("#")
for line in sys.stdin:
    line = line.rstrip("\n")
    m = re.match(r"([^:]+):(\d+):(.*)$", line)
    if not m:
        continue
    path, text = m.group(1), m.group(3)
    if re.search(r"/(build|obj|target|alire)/", path) or path.startswith("tests/removed-abi/"):
        continue
    if comment(path, text) and history.search(text):
        continue
    print(line)
'
}
uses=""
for n in "${names[@]}"; do
    re="\\b${n//./\\.}\\b"
    hits=$(grep -rnE "${includes[@]}" "$re" kernel userspace tests 2>/dev/null | not_history || true)
    [[ -n $hits ]] && uses+="$(sed "s/\$/  [$n]/" <<<"$hits")"$'\n'
done
call_word='[A-Za-z_0-9]*([Ss][Yy][Ss]|[Cc]all|CALL|[Rr]eply|REPLY|[Ss]end|SEND|[Rr]ecv|RECV|[Ww]ait|WAIT)[A-Za-z_0-9]*'
for n in "${numbers[@]}"; do
    re="(\\b(syscall|cubit_syscall)[0-6]? *\\( *$n *[,)])"
    re+="|(\\bmov[lq]? +\\\$$n *, *%[re]?ax\\b)|(\\bmov +[re]?ax *, *$n\\b)"
    re+="|(#define +$call_word +$n\\b)"
    re+="|(\\bconst +$call_word *: *u64 *= *$n *;)"
    re+="|(\\b$call_word *: *constant *(System_Call|Unsigned_64) *:= *$n *;)"
    re+="|(\\b$call_word *= *$n *,)"
    re+="|(\\b$call_word +equ +$n\\b)"
    hits=$(grep -rnE "${includes[@]}" "$re" kernel userspace tests 2>/dev/null | not_history || true)
    [[ -n $hits ]] && uses+="$(sed "s/\$/  [number $n]/" <<<"$hits")"$'\n'
done
uses=$(sed '/^$/d' <<<"$uses" | sort -u)
files=$(cut -d: -f1 <<<"$uses" | sed '/^$/d' | sort -u)
if [[ ${1:-} != --check ]]; then
    [[ -n $uses ]] && echo "$uses"
    echo "removed-calls: $(wc -w <<<"$files") files use a removed call's name or number"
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
