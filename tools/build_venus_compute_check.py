#!/usr/bin/env python3
"""Build CuBit Mesa Venus compute smoke test (venus-compute-check.app)."""
import argparse
import os
from pathlib import Path
import subprocess
import sys
from host_toolchain import alr_prefix, binutils_tool


def run(command, cwd, env):
    subprocess.run([str(part) for part in command], cwd=cwd, env=env, check=True)


def main():
    root = Path(__file__).resolve().parents[1]
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path,
                        default=root / 'kernel/isodir/boot/venus-compute-check.app')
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

    app = root / 'userspace/apps/venus-compute-check'
    build = app / 'build'
    generated = build / 'generated'
    generated.mkdir(parents=True, exist_ok=True)
    env = {**os.environ, 'CUBIT_STACK_SIZE': '16777216', 'NIX_HARDENING_ENABLE': ''}

    # Manifest + Ada Startup binding.
    with (build / 'manifest.S').open('w') as assembly:
        subprocess.run([str(root / 'userspace/ccl/build/manifest/ccl-manifest'),
                        str(root / 'userspace/ccl/catalogs/native-runtime-services.ccl'),
                        str(app / 'manifest.ccl'), '--schema',
                        str(root / 'userspace/ccl/interfaces/executable-manifest.ccl'),
                        '--startup-output', str(generated / 'startup.ads')],
                       stdout=assembly, check=True, env=env)
    run([*c_prefix, '-c', build / 'manifest.S', '-o', build / 'manifest.o'], build, env)

    # Ada: compile and bind.
    run([*alr_prefix(), 'gprbuild', *gprbuild_config(root, 'x86_64'), '-q', '-p', '-c', '-b', '-P',
         app / 'venus_compute_check.gpr', '-XCUBIT_ARCH=x86_64'], root / 'kernel', env)

    # Compile compute shader GLSL -> SPIR-V header.
    run(['glslangValidator', '-V', '--vn', 'vec_add_spv',
         app / 'vec_add.comp', '-o', generated / 'vec_add_spv.h'], build, env)

    # Compile main.c against Mesa Vulkan headers + service-device.h.
    main_o = build / 'venus_compute.o'
    run([*c_prefix, '-std=c11', '-O2', '-Wall', '-Wextra', '-Werror',
         '-I' + str(mesa / 'include'),
         '-I' + str(root / 'userspace/mesa'),
         '-I' + str(root / 'userspace/c'),
         '-I' + str(generated),
         '-c', app / 'main.c', '-o', main_o], build, env)

    # Link against verified combined Mesa bundle (ANV + RADV + Venus).
    exchange = (build / 'main.bexch').read_text()
    bound = exchange.split('[BOUND OBJECT FILES]\n', 1)[1].split('\n[', 1)[0].splitlines()
    binary = build / 'venus-compute-check.app'
    run([*prefix, '--manifest', build / 'manifest.o', build / 'b__main.o', *bound,
         main_o, *flags, '-o', binary], build, env)
    if subprocess.check_output([binutils_tool('nm'), '-u', str(binary)], text=True).strip():
        raise ValueError('venus-compute-check.app has unresolved symbols')

    out = args.output.resolve()
    out.parent.mkdir(parents=True, exist_ok=True)
    tmp = out.with_suffix('.pending')
    tmp.write_bytes(binary.read_bytes())
    os.chmod(tmp, 0o755)
    os.replace(tmp, out)
    print(out)


if __name__ == '__main__':
    main()
