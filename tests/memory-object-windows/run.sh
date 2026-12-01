#!/usr/bin/env bash
#  The S3a concurrency window models (IPC revision 2, S3a): every
#  interleaving enumerated (hosted), each broken variant required to fail,
#  and with --prove the level-2 proof that every correct step keeps its
#  model's invariant. Run in the Nix shell; the proof under systemd-run
#  MemoryMax=24G (see the coordination README).
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
cd "$here/../../kernel"
alr exec -- gprbuild -p -q -P "$here/windows.gpr"
"$here/build/main"
if [[ ${1:-} == --prove ]]; then
    units=()
    for spec in "$here"/w[0-9]*_*.ads; do
        base=$(basename "$spec" .ads)
        [[ $base == *-broken ]] && continue
        units+=("$base.adb")
    done
    alr exec -- gnatprove -P "$here/windows.gpr" -u "${units[@]}" --level=2 -j2 \
        --checks-as-errors=on --report=fail
fi
