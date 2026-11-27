#!/usr/bin/env bash
#  Ratcheted bench gate (IPC-013): bench-ipc's sync and async times may not
#  get worse than the limits in bench-ipc.limits, and those limits may only
#  go down.
#
#  check.sh [--tighten] SERIAL_LOG...
#
#  * bench-ipc.limits: "HOST METRIC LIMIT" per line; # starts a comment.
#    Limits are per host (KVM numbers are not comparable across machines).
#    A host with no limits passes with a note (record one with --tighten).
#  * Metrics, from the untraced phase of each serial log:
#      sync_total_ms   BENCH: ipc sync ... total_ms=   (20000 round trips)
#      async_total_ms  BENCH: ipc async ... total_ms=  (8192 completions)
#      sync_min_ticks  TIMING: ipc-sync-round-trip ... min_ticks=
#    With several logs (runs), the gate compares the median.
#  * Ratchet: a limit higher than the committed one (git HEAD) fails, so a
#    limit can only tighten. --tighten lowers each limit to the slowest run
#    plus Margin_Percent, never raising it, and adds missing hosts.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
limits="$here/bench-ipc.limits"
tighten=
if [[ ${1:-} == --tighten ]]; then tighten=1; shift; fi
(( $# > 0 )) || { echo "usage: check.sh [--tighten] SERIAL_LOG..." >&2; exit 2; }
Margin_Percent=15
host=${CUBIT_BENCH_HOST:-$(hostname -s)}
Metrics=(sync_total_ms async_total_ms sync_min_ticks)
declare -A pattern=(
    [sync_total_ms]='BENCH: ipc sync count=[0-9]+ total_ms=[0-9]+'
    [async_total_ms]='BENCH: ipc async submitted=[0-9]+ completed=[0-9]+ total_ms=[0-9]+'
    [sync_min_ticks]='TIMING: ipc-sync-round-trip count= [0-9]+ min_ticks= [0-9]+'
)
declare -A median slowest
fail=0
for m in "${Metrics[@]}"; do
    values=()
    for log in "$@"; do
        #  The untraced phase: from its marker to the traced phase's marker.
        v=$(awk '/BENCH: phase=untraced/{f=1} /BENCH: phase=traced/{f=0} f' "$log" |
            tr -d '\r' | grep -oE "${pattern[$m]}" | head -1 | grep -oE '[0-9]+$' || true)
        if [[ -z $v ]]; then echo "bench-gate: $m missing from $log"; fail=1; continue; fi
        values+=("$v")
    done
    (( ${#values[@]} > 0 )) || continue
    sorted=($(printf '%s\n' "${values[@]}" | sort -n))
    median[$m]=${sorted[$(( (${#sorted[@]} - 1) / 2 ))]}
    slowest[$m]=${sorted[-1]}
done
(( fail == 0 )) || exit 1

limit_of() { awk -v h="$host" -v m="$1" '!/^#/ && $1==h && $2==m {print $3}' "$2"; }

#  The ratchet against the committed limits.
rel=${limits#"$(git -C "$here" rev-parse --show-toplevel 2>/dev/null)/"}
if committed=$(git -C "$here" show "HEAD:$rel" 2>/dev/null); then
    while read -r h m l; do
        [[ -z $h || $h == \#* ]] && continue
        old=$(awk -v h="$h" -v m="$m" '!/^#/ && $1==h && $2==m {print $3}' <<<"$committed")
        if [[ -n $old ]] && (( l > old )); then
            echo "bench-gate: $h $m limit $l is above the committed $old (limits only tighten)"
            fail=1
        fi
    done < "$limits"
fi

for m in "${Metrics[@]}"; do
    v=${median[$m]}
    l=$(limit_of "$m" "$limits")
    if [[ -z $l ]]; then
        echo "bench-gate: $host $m=$v (no limit for this host)"
    elif (( v > l )); then
        echo "bench-gate: $host $m=$v is above its limit $l"
        fail=1
    else
        echo "bench-gate: $host $m=$v within $l"
    fi
    if [[ -n $tighten ]]; then
        want=$(( (${slowest[$m]} * (100 + Margin_Percent) + 99) / 100 ))
        if [[ -z $l ]]; then
            echo "$host $m $want" >> "$limits"
            echo "bench-gate: recorded $host $m $want"
        elif (( want < l )); then
            sed -i -E "s/^($host $m) $l\b/\1 $want/" "$limits"
            echo "bench-gate: tightened $host $m $l -> $want"
        fi
    fi
done
(( fail == 0 )) && echo "bench-gate: PASS ($host)"
exit $fail
