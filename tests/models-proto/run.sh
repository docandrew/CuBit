#!/usr/bin/env bash
#  Hosted verification, latency demo, and SPARK level-2 proofs for
#  CuBit's models.svc + SPARK GGUF + Pure-Ada Neural Engine prototype.
#  Run inside the Nix development shell.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)

gprbuild -p -q -s -P "$here/models_proto.gpr"
"$here/build/main"

if [[ ${1:-} == --prove ]]; then
    echo ""
    echo "[SPARK] Running gnatprove --level=2 on Models, Policy, Catalog, Adapter, Grammar, GGUF, GPU_Shield, Math, and Quant_Kernels..."
    gnatprove -P "$here/models_proto.gpr" \
        -u models.ads -u models-policy.adb -u models-catalog.adb -u models-adapter.adb \
        -u models-grammar.adb -u models-gguf.adb -u models-gpu_shield.adb \
        -u models-math.adb -u models-quant_kernels.adb \
        --level=2 -j8 --checks-as-errors=on --report=fail
    grep -E "^(Summary|Total|Run-time|Assertions|Functional)" \
        "$here/build/gnatprove/gnatprove.out" || true
fi
