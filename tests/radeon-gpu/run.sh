#!/usr/bin/env bash
# Hosted tests and SPARK Level 2 proofs for radeon-gpu.drv's pure-SPARK core.
# Run inside nix develop. Pass --prove to run gnatprove (level 2, 0 unproved).
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
src="$here/build/source"
mkdir -p "$src"
cp "$root/userspace/services/radeon-gpu/radeon_gpu_boot.ads" \
   "$root/userspace/services/radeon-gpu/radeon_gpu_ip_discovery.ads" \
   "$root/userspace/services/radeon-gpu/radeon_gpu_ip_discovery.adb" \
   "$root/userspace/services/radeon-gpu/radeon_gpu_dcn315_regs.ads" \
   "$root/userspace/services/radeon-gpu/radeon_gpu_dcn315_regs.adb" \
   "$root/userspace/services/radeon-gpu/radeon_gpu_dcn315_ddc.ads" \
   "$root/userspace/services/radeon-gpu/radeon_gpu_dcn315_ddc.adb" \
   "$root/userspace/services/radeon-gpu/radeon_gpu_dcn315_dmcub.ads" \
   "$root/userspace/services/radeon-gpu/radeon_gpu_dcn315_dmcub.adb" \
   "$root/userspace/services/radeon-gpu/radeon_gpu_dcn315_dsc_hdr.ads" \
   "$root/userspace/services/radeon-gpu/radeon_gpu_dcn315_dsc_hdr.adb" \
   "$root/userspace/services/radeon-gpu/radeon_gpu_dcn315_modeset.ads" \
   "$root/userspace/services/radeon-gpu/radeon_gpu_dcn315_modeset.adb" \
   "$root/userspace/services/radeon-gpu/radeon_gpu_family.ads" \
   "$root/userspace/services/radeon-gpu/radeon_gpu_family.adb" \
   "$root/userspace/services/radeon-gpu/radeon_gpu_flip_queue.ads" \
   "$root/userspace/services/radeon-gpu/radeon_gpu_flip_queue.adb" \
   "$root/userspace/services/radeon-gpu/radeon_gpu_psp_smu.ads" \
   "$root/userspace/services/radeon-gpu/radeon_gpu_psp_smu.adb" \
   "$root/userspace/services/radeon-gpu/radeon_gpu_gpuvm.ads" \
   "$root/userspace/services/radeon-gpu/radeon_gpu_gpuvm.adb" \
   "$root/userspace/services/radeon-gpu/radeon_gpu_pm4_ring.ads" \
   "$root/userspace/services/radeon-gpu/radeon_gpu_pm4_ring.adb" \
   "$root/userspace/services/radeon-gpu/radeon_gpu_render_service.ads" \
   "$root/userspace/services/radeon-gpu/radeon_gpu_render_service.adb" \
   "$root/userspace/services/radeon-gpu/radeon_gpu_sysmem_pool.ads" \
   "$root/userspace/services/radeon-gpu/radeon_gpu_sysmem_pool.adb" \
   "$root/userspace/services/desktop/desktop_pointer_scaling.ads" \
   "$root/userspace/services/desktop/desktop_pointer_scaling.adb" \
   "$root/userspace/runtime/gnat/cubit.ads" \
   "$root/userspace/lib/display/cubit-monitor_edid.ads" \
   "$root/userspace/lib/display/cubit-monitor_edid.adb" \
   "$root/userspace/lib/display/cubit-monitor_edid-catalog.ads" \
   "$root/userspace/lib/display/cubit-monitor_edid-catalog.adb" \
   "$src/"
cd "$root/kernel"
alr exec -- gprbuild -p -q -P "$here/radeon_gpu_tests.gpr"
"$here/build/radeon_gpu_tests"
if [[ ${1:-} == --prove ]]; then
    alr exec -- gnatprove -P "$here/radeon_gpu_tests.gpr" -j2 \
        -u radeon_gpu_boot.ads \
           radeon_gpu_ip_discovery.adb \
           radeon_gpu_dcn315_regs.adb \
           radeon_gpu_dcn315_ddc.adb \
           radeon_gpu_dcn315_dmcub.adb \
           radeon_gpu_dcn315_dsc_hdr.adb \
           radeon_gpu_dcn315_modeset.adb \
           radeon_gpu_family.adb \
           radeon_gpu_flip_queue.adb \
           radeon_gpu_psp_smu.adb \
           radeon_gpu_gpuvm.adb \
           radeon_gpu_pm4_ring.adb \
           radeon_gpu_render_service.adb \
           radeon_gpu_sysmem_pool.adb \
           desktop_pointer_scaling.adb
fi
