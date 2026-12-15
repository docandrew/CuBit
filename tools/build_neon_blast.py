#!/usr/bin/env python3
"""Build Neon Blast (userspace/apps/neon-blast) and stage neon-blast.app.

Called from `make -C kernel neon-blast` under build.lock, inside Nix, after
the runtime, libc and CCL manifest compiler are built. Built like Teapots
(tools/build_teapots.py): gprbuild compiles and binds the Ada units, the
GLSL shaders become SPIR-V words in a C header, the C glue is compiled with
the libc cross compiler, and the program is linked against the verified
combined Mesa bundle (ANV). A CuBit ELF, not a Linux-hosted demonstration;
linking proves nothing about GPU execution.
"""
import argparse
import os
from pathlib import Path
import subprocess
import sys
from host_toolchain import alr_prefix, binutils_tool


def run(command, cwd, env):
    command = [str(part) for part in command]
    subprocess.run(command, cwd=cwd, env=env, check=True)


def main():
    root = Path(__file__).resolve().parents[1]
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--arch', choices=('x86_64', 'aarch64'),
                        default=os.environ.get('CUBIT_ARCH', 'x86_64'))
    parser.add_argument('--output', type=Path, help='output ELF path')
    parser.add_argument('--map', type=Path, help='also write the GNU ld map (notice inventory)')
    args = parser.parse_args()
    if not os.environ.get('IN_NIX_SHELL'):
        parser.error('Use the pinned Nix environment')
    arch = args.arch
    is_aarch64 = arch == 'aarch64'
    if is_aarch64 and os.environ.get('CUBIT_AARCH64_BINUTILS'):
        os.environ['CUBIT_BINUTILS'] = os.environ['CUBIT_AARCH64_BINUTILS']
    output = args.output or (root / ('kernel/isodir-aarch64/boot/neon-blast.app'
                                    if is_aarch64 else 'kernel/isodir/boot/neon-blast.app'))
    sys.path.insert(0, str(root / 'tools'))
    from ensure_native_mesa import (
        UNAVAILABLE_MESA_SERVICE_C, c_compiler_prefix, ensure, gprbuild_config,
    )
    from verify_mesa_service_bundle import verify
    cache = Path(os.environ.get('CUBIT_MESA_CACHE') or root / (
        'userspace/mesa/build/combined-aarch64' if is_aarch64 else 'userspace/mesa/build/combined'))
    dependency = ensure(root, cache, arch=arch)
    bundle, mesa = dependency / 'bundle', dependency / 'source'
    prefix, flags = verify(bundle)
    c_prefix = c_compiler_prefix(prefix)
    app = root / 'userspace/apps/neon-blast'
    build = app / ('build-aarch64' if is_aarch64 else 'build')
    generated = build / 'generated'
    generated.mkdir(parents=True, exist_ok=True)
    # 16 MiB main stack, as Desktop: Mesa's compiler recurses deeply.
    env = {**os.environ, 'CUBIT_STACK_SIZE': '16777216', 'NIX_HARDENING_ENABLE': ''}

    # Manifest and the generated Startup binding.
    with (build / 'manifest.S').open('w') as assembly:
        subprocess.run([str(root / 'userspace/ccl/build/manifest/ccl-manifest'),
                        str(root / 'userspace/ccl/catalogs/native-runtime-services.ccl'),
                        str(app / 'manifest.ccl'), '--schema',
                        str(root / 'userspace/ccl/interfaces/executable-manifest.ccl'),
                        '--startup-output', str(generated / 'startup.ads')],
                       stdout=assembly, check=True, env=env)
    run([*c_prefix, '-c', build / 'manifest.S', '-o', build / 'manifest.o'], build, env)

    # Ada: compile and bind only; the link is below.
    run([*alr_prefix(), 'gprbuild', *gprbuild_config(root, arch), '-q', '-p', '-c', '-b', '-P',
         app / 'neon_blast.gpr', f'-XCUBIT_ARCH={arch}'], root / 'kernel', env)

    # Shaders: GLSL -> SPIR-V words in C headers, one include for them all.
    shaders = ('fullscreen.vert', 'background.frag', 'segment.vert', 'segment.frag', 'post.frag')
    includes = []
    for source in shaders:
        name = source.replace('.', '_')
        run(['glslangValidator', '-V', '--vn', name + '_spv', app / 'shaders' / source,
             '-o', generated / (name + '.h')], build, env)
        includes.append('#include "%s.h"\n' % name)
    (generated / 'neon_shaders.h').write_text(''.join(includes))

    # C glue, against the Mesa source's Vulkan headers.
    objects = []
    for source in (root / 'userspace/lib/ui/gpu_canvas_vk.c', app / 'neon_vk.c'):
        obj = build / (source.stem + '.o')
        run([*c_prefix, '-std=c11', '-O2', '-Wall', '-Wextra', '-Werror',
             '-I' + str(mesa / 'include'), '-I' + str(root / 'userspace/lib/ui'),
             '-I' + str(generated), '-c', source, '-o', obj], build, env)
        objects.append(obj)

    has_anv = any('libvulkan_intel.a' in f for f in flags)
    if has_anv:
        link_libs = flags
    else:
        stub_c = build / 'mesa_service_unavailable.c'
        stub_o = build / 'mesa_service_unavailable.o'
        stub_c.write_text(UNAVAILABLE_MESA_SERVICE_C)
        run([*c_prefix, '-std=c11', '-O2', '-Wall', '-Wextra', '-Werror', '-c', stub_c, '-o', stub_o], build, env)
        runtime_lib = root / ('userspace/runtime-aarch64/adalib/libgnat-user.a'
                              if is_aarch64 else 'userspace/runtime/adalib/libgnat-user.a')
        link_libs = [stub_o, '-Wl,--build-id=sha1', runtime_lib]

    fonts_lib = root / ('userspace/rust/build-aarch64/font-native/libcubit_fonts.a'
                        if is_aarch64 else 'userspace/rust/build/font-native/libcubit_fonts.a')
    exchange = (build / 'main.bexch').read_text()
    bound = exchange.split('[BOUND OBJECT FILES]\n', 1)[1].split('\n[', 1)[0].splitlines()
    binary = build / 'neon-blast.app'
    map_flags = ['-Wl,-Map,%s,--cref' % args.map.resolve()] if args.map else []
    run([*prefix, '--manifest', build / 'manifest.o', build / 'b__main.o', *bound, *objects,
         fonts_lib, *link_libs, *map_flags, '-o', binary], build, env)
    if subprocess.check_output([binutils_tool('nm'), '-u', str(binary)], text=True).strip():
        raise ValueError('neon-blast.app has unresolved symbols')
    output.parent.mkdir(parents=True, exist_ok=True)
    temporary = output.with_suffix('.pending')
    temporary.write_bytes(binary.read_bytes())
    os.chmod(temporary, 0o755)
    os.replace(temporary, output)
    print(output)


if __name__ == '__main__':
    main()
