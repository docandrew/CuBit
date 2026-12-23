#!/usr/bin/env python3
"""Build CuBit models.svc with native Mesa 26.3.3 Vulkan 1.1 compute offload
(ANV + RADV + Venus) and Exclusive GPU Shielding (0x0A38).
"""
import argparse
import os
from pathlib import Path
import subprocess
import sys
from host_toolchain import alr_prefix, binutils_tool


SHADERS = [
    ("matvec_q8_0",      "matvec_q8_0.comp",   []),
    ("matvec_q8_0_sg",   "matvec_q8_0.comp",   ["-DUSE_SUBGROUP=1"]),
    ("matvec_q4_k",      "matvec_q4_k.comp",   []),
    ("matvec_q4_k_sg",   "matvec_q4_k.comp",   ["-DUSE_SUBGROUP=1"]),
    ("matvec_q6_k",      "matvec_q6_k.comp",   []),
    ("matvec_q6_k_sg",   "matvec_q6_k.comp",   ["-DUSE_SUBGROUP=1"]),
    ("matvec_misc",      "matvec_misc.comp",   []),
    ("matvec_misc_sg",   "matvec_misc.comp",   ["-DUSE_SUBGROUP=1"]),
    ("matmat_q8_0",      "matmat_q8_0.comp",   []),
    ("matmat_q4_k",      "matmat_q4_k.comp",   []),
    ("matmat_q6_k",      "matmat_q6_k.comp",   []),
    ("matmat_misc",      "matmat_misc.comp",   []),
    ("rmsnorm",          "rmsnorm.comp",       []),
    ("rmsnorm_sg",       "rmsnorm.comp",       ["-DUSE_SUBGROUP=1"]),
    ("rope_kv_store",    "rope_kv_store.comp", []),
    ("rope_kv_store_sg", "rope_kv_store.comp", ["-DUSE_SUBGROUP=1"]),
    ("gqa_attention",    "gqa_attention.comp", []),
    ("gqa_attention_sg", "gqa_attention.comp", ["-DUSE_SUBGROUP=1"]),
    ("elem_ops",         "elem_ops.comp",      []),
    ("elem_ops_sg",      "elem_ops.comp",      ["-DUSE_SUBGROUP=1"]),
    ("inkling_ops",      "inkling_ops.comp",   []),
    ("inkling_ops_sg",   "inkling_ops.comp",   ["-DUSE_SUBGROUP=1"]),
    ("inkling_attn",     "inkling_attn.comp",  []),
    ("inkling_attn_sg",  "inkling_attn.comp",  ["-DUSE_SUBGROUP=1"]),
    ("matvec_moe",       "matvec_moe.comp",    []),
    ("matvec_moe_sg",    "matvec_moe.comp",    ["-DUSE_SUBGROUP=1"]),
    ("matmat_moe",       "matmat_moe.comp",    []),
    ("matmat_moe_sg",    "matmat_moe.comp",    ["-DUSE_SUBGROUP=1"]),
    ("lds_scrub",        "lds_scrub.comp",     []),
]


def run(command, cwd, env):
    subprocess.run([str(part) for part in command], cwd=cwd, env=env, check=True)


def main():
    root = Path(__file__).resolve().parents[1]
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path,
                        default=root / 'kernel/isodir/boot/models.svc')
    parser.add_argument('--bundle', type=Path, default=None)
    args = parser.parse_args()
    if not os.environ.get('IN_NIX_SHELL'):
        parser.error('Use the pinned Nix environment')

    sys.path.insert(0, str(root / 'tools'))
    from ensure_native_mesa import c_compiler_prefix, ensure, gprbuild_config
    from verify_mesa_service_bundle import verify

    if args.bundle is not None:
        bundle = args.bundle.resolve()
        mesa = bundle.parent / 'source'
    else:
        cache = Path(os.environ.get('CUBIT_MESA_CACHE') or root / 'userspace/mesa/build/combined')
        dependency = ensure(root, cache, arch='x86_64')
        bundle, mesa = dependency / 'bundle', dependency / 'source'
    prefix, flags = verify(bundle)
    c_prefix = c_compiler_prefix(prefix)

    svc_dir = root / 'userspace/services/models'
    vk_dir = svc_dir / 'vk'
    shader_dir = vk_dir / 'shaders'
    build = svc_dir / 'build-vulkan'
    generated = build / 'generated'
    generated.mkdir(parents=True, exist_ok=True)
    env = {**os.environ, 'CUBIT_STACK_SIZE': '16777216', 'NIX_HARDENING_ENABLE': ''}

    # 1. Manifest + generated Startup binding (including Optional_Render "render").
    with (build / 'manifest.S').open('w') as assembly:
        subprocess.run([str(root / 'userspace/ccl/build/manifest/ccl-manifest'),
                        str(root / 'userspace/ccl/catalogs/native-runtime-services.ccl'),
                        str(svc_dir / 'manifest.ccl'), '--schema',
                        str(root / 'userspace/ccl/interfaces/executable-manifest.ccl'),
                        '--startup-output', str(generated / 'startup.ads')],
                       stdout=assembly, check=True, env=env)
    run([*c_prefix, '-c', build / 'manifest.S', '-o', build / 'manifest.o'], build, env)

    # 2. Compile & validate all Vulkan 1.1 GLSL 450 compute shaders -> SPIR-V headers.
    for name, filename, defines in SHADERS:
        src = shader_dir / filename
        spv = generated / f'{name}.spv'
        hdr = generated / f'{name}_spv.h'
        run(['glslangValidator', '-V', '--target-env', 'vulkan1.1', *defines, src, '-o', spv], build, env)
        run(['spirv-val', '--target-env', 'vulkan1.1', spv], build, env)
        run(['glslangValidator', '-V', '--target-env', 'vulkan1.1', *defines,
             '--vn', f'{name}_spv', src, '-o', hdr], build, env)

    # 3. Compile & bind Ada sources (preserving compute-kernel AVX2/FMA/F16C profile).
    run([*alr_prefix(), 'gprbuild', *gprbuild_config(root, 'x86_64'), '-q', '-p', '-c', '-b', '-P',
         svc_dir / 'models_vulkan.gpr', '-XCUBIT_ARCH=x86_64'], root / 'kernel', env)

    # 4. Compile Vulkan compute engine C source.
    vk_o = build / 'models_vk_compute.o'
    run([*c_prefix, '-std=c11', '-O2', '-Wall', '-Wextra', '-Werror',
         '-I' + str(mesa / 'include'),
         '-I' + str(root / 'userspace/mesa'),
         '-I' + str(root / 'userspace/c'),
         '-I' + str(vk_dir),
         '-I' + str(generated),
         '-c', vk_dir / 'models_vk_compute.c', '-o', vk_o], build, env)

    # 5. Link against verified combined Mesa bundle (ANV + RADV + Venus).
    exchange = (build / 'main.bexch').read_text()
    bound = exchange.split('[BOUND OBJECT FILES]\n', 1)[1].split('\n[', 1)[0].splitlines()
    binary = build / 'models.svc'
    run([*prefix, '--manifest', build / 'manifest.o', build / 'b__main.o', *bound,
         vk_o, *flags, '-o', binary], build, env)
    undef = subprocess.check_output([binutils_tool('nm'), '-u', str(binary)], text=True).strip()
    if undef:
        raise ValueError(f'models.svc has unresolved symbols:\n{undef}')

    out = args.output.resolve()
    out.parent.mkdir(parents=True, exist_ok=True)
    tmp = out.with_suffix('.pending')
    tmp.write_bytes(binary.read_bytes())
    os.chmod(tmp, 0o755)
    os.replace(tmp, out)
    print(f'built {out} ({out.stat().st_size} bytes)')


if __name__ == '__main__':
    main()
