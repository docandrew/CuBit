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
#  Each client: "label threads role handles" (role 0: call in a loop;
#  refusal-burst's 1, 2, 3: see below).
clients=()
case $base in
    n1|n8|n30)
        for ((i = 1; i <= ${base#n}; i++)); do clients+=("$i 1 0 $handles"); done ;;
    big-small)
        clients=("1 64 0 $handles" "2 1 0 $handles") ;;
    refusal-burst)
        #  S2 review: the server (no receive capacity) is paused by label 1
        #  (role 3) while 16 clients (role 1) each make one call moving a
        #  handle, which it refuses, and then label 18 (role 2) one plain
        #  call: the receive that refuses the 16 must still take it.
        clients=("1 1 3 0")
        for ((i = 2; i <= 17; i++)); do clients+=("$i 1 1 1"); done
        clients+=("18 1 2 0") ;;
    submit-order)
        #  S2 review 5: with the server paused (label 1), label 2 submits an
        #  echo, then calls: the server takes the submit first.
        clients=("1 1 3 0" "2 1 4 0") ;;
    submit-backlog)
        #  S2 review 5: with the server paused (label 1), label 2 queues 64
        #  echo submits and calls; label 3 calls later. Label 3's call
        #  waits for at most a few of label 2's echoes, not all of them.
        clients=("1 1 3 0" "2 1 5 0" "3 1 6 0") ;;
    activity-first)
        #  S2 review 6: the server gets an activity-waiting second thread,
        #  queued ahead of its receiving thread; label 1's submit must
        #  still be answered (run with one CPU: see run.sh).
        clients=("1 1 7 0") ;;
    call-under-stream)
        #  S2 review N1: one thread of label 1 streams echo submits while
        #  another calls: the call is answered within a bound, the stream
        #  still going (submits made after a call never hold it back).
        clients=("1 1 8 0") ;;
    undelivered-call)
        #  S2 review: the server receives into a page another of its
        #  threads frees; label 1's call, taken there, is answered Ended at
        #  once, not when the server next receives.
        clients=("1 1 9 0") ;;
    undelivered-handle)
        #  S2 third review: the call taken into the freed page moved a
        #  handle; the kernel closes it in the server, never strands it.
        clients=("1 1 10 0") ;;
    undelivered-send)
        #  S2 third review: a one-way send taken into the freed page has
        #  nobody to answer; the kernel counts and logs the loss.
        clients=("1 1 11 0") ;;
    undelivered-burst)
        #  S2 review LOW (in S2b): six one-way losses inside one window,
        #  then one after it. The kernel prints four lines in the window
        #  and counts the rest; the next line says two were not printed.
        clients=("1 1 12 0") ;;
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
    read -r label threads role h <<<"$c"
    t=0; [[ $traced == 1 && $label == 1 ]] && t=1
    echo "  (start \"fairness-client.app\" (trace approve-declared)"
    echo "    (arguments (Fair_Parameters label => $label threads => $threads start => $start window => $window handles => $h traced => $t role => $role)))"
done
echo ")"
