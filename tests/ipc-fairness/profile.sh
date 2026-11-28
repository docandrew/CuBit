#!/usr/bin/env bash
#  The startup profile of one endpoint fairness case (headless
#  bench-fairness-CASE, IPC revision 2 S0): bench-ipc-server and the case's
#  fairness-client processes, all timing the same window.
#
#  profile.sh CASE          print the profile
#  profile.sh CASE --count  print how many clients it starts
#
#  Cases: n1, n8, n30 (that many one-thread clients) and big-small (a
#  64-thread client, label 1, against a one-thread client, label 2). A
#  startup profile lists at most 32 programs (CCL.Configurations.
#  MAX_LAUNCHES): logstore, the server and 30 clients, so 64 one-thread
#  clients do not fit in one profile.
set -euo pipefail
case_name=${1:?usage: profile.sh CASE [--count]}
#  Variants, as suffixes: -h1 (each call moves one handle, the client's
#  self endpoint, to the server and back in the reply; one-thread clients
#  only, so not big-small) and -trace (the first
#  client resets the kernel trace when the window opens and prints its
#  summary, lock wait and hold histograms included, when it closes).
handles=0
traced=0
base=$case_name
while :; do
    case $base in
        *-h1) handles=1; base=${base%-h1} ;;
        *-trace) traced=1; base=${base%-trace} ;;
        *) break ;;
    esac
done
#  Monotonic milliseconds since boot: every client has started and
#  calibrated its clock (600 ms) by then; the window is five seconds.
start=15000
window=5000
clients=()
case $base in
    n1|n8|n30)
        for ((i = 1; i <= ${base#n}; i++)); do clients+=("$i 1"); done ;;
    big-small)
        clients=("1 64" "2 1") ;;
    *)
        echo "profile.sh: unknown case $case_name" >&2; exit 2 ;;
esac
if [[ ${2:-} == --count ]]; then
    echo "${#clients[@]}"
    exit 0
fi
echo "# Endpoint fairness, case $case_name (tests/ipc-fairness/profile.sh)."
echo "(startup v1"
echo "  (start \"logstore.svc\" (test-console approve-declared))"
echo "  (start \"bench-ipc-server.app\")"
for c in "${clients[@]}"; do
    read -r label threads <<<"$c"
    t=0; [[ $traced == 1 && $label == 1 ]] && t=1
    echo "  (start \"fairness-client.app\" (trace approve-declared)"
    echo "    (arguments (Fair_Parameters label => $label threads => $threads start => $start window => $window handles => $handles traced => $t)))"
done
echo ")"
