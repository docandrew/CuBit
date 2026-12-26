#!/usr/bin/env python3
"""Reuse a verified combined Mesa build or build a new immutable generation.

Caller holds the project build lock and has built runtime/libc. This helper
never deletes generations, stages executables, or interprets linking as execution.
"""
import argparse
import fcntl
import hashlib
import json
import os
from pathlib import Path
import shlex
import shutil
import subprocess
import sys
import uuid


def gprbuild_config(root, arch, runtime_dir=None, source_root=None):
    """Return gprbuild --config and -X scenario flags for the target architecture."""
    if arch == 'x86_64' and os.environ.get('CUBIT_NATIVE_GPRBUILD_CONFIG'):
        return shlex.split(os.environ['CUBIT_NATIVE_GPRBUILD_CONFIG'])
    root = Path(root).resolve()
    source_root = Path(source_root).resolve() if source_root else root
    is_aarch64 = arch == 'aarch64'
    cgpr = root / ('userspace/toolchain/gnat-15-aarch64.cgpr' if is_aarch64 else 'userspace/toolchain/gnat-15.cgpr')
    runtime = Path(runtime_dir).resolve() if runtime_dir else (
        root / ('userspace/runtime-aarch64' if is_aarch64 else 'userspace/runtime'))
    gprbuild_bin = shutil.which('gprbuild')
    if not gprbuild_bin:
        raise RuntimeError('gprbuild not found in PATH')
    libexec = Path(gprbuild_bin).resolve().parent.parent / 'libexec/gprbuild'
    flags = [f'--config={cgpr}']
    if is_aarch64:
        gnat = os.environ.get('CUBIT_AARCH64_GNAT')
        binutils = os.environ.get('CUBIT_AARCH64_BINUTILS')
        if not gnat or not binutils:
            raise RuntimeError('CUBIT_AARCH64_GNAT and CUBIT_AARCH64_BINUTILS are required for aarch64')
        flags += [f'-XCUBIT_AARCH64_GNAT={gnat}', f'-XCUBIT_AARCH64_BINUTILS={binutils}']
    else:
        gnat = os.environ.get('CUBIT_GNAT')
        binutils = os.environ.get('CUBIT_BINUTILS')
        if not gnat or not binutils:
            raise RuntimeError('CUBIT_GNAT and CUBIT_BINUTILS are required for x86_64')
        flags += [f'-XCUBIT_GNAT={gnat}', f'-XCUBIT_BINUTILS={binutils}']
    flags += [
        f'-XCUBIT_GPRBIND={libexec}/gprbind',
        f'-XCUBIT_GPRLIB={libexec}/gprlib',
        f'-XCUBIT_RUNTIME={runtime}',
        f'-XCUBIT_SOURCE_ROOT={source_root}',
        f'-XCUBIT_ARCH={arch}',
    ]
    if os.environ.get('CUBIT_SPARK_CRATES'):
        flags.append(f"-XCUBIT_SPARK_CRATES={os.environ['CUBIT_SPARK_CRATES']}")
    if os.environ.get('CVIF_SRC'):
        flags.append(f"-XCVIF_SRC={os.environ['CVIF_SRC']}")
    if os.environ.get('CVIF_EMBED_DIR'):
        flags.append(f"-XCVIF_EMBED_DIR={os.environ['CVIF_EMBED_DIR']}")
    return flags


def c_compiler_prefix(prefix):
    """Validate bundle link_prefix and return its C compiler equivalent."""
    if (len(prefix) not in (3, 5) or prefix[0] != 'bash' or prefix[-1] not in ('c', 'cpp')
            or (len(prefix) == 5 and prefix[2] != '--arch')):
        raise ValueError('Unsupported native bundle compiler prefix: ' + repr(prefix))
    return [*prefix[:-1], 'c']


UNAVAILABLE_MESA_SERVICE_C = """\
#include <stdint.h>
#include <stddef.h>
int32_t cubit_mesa_service_start(uint64_t render, void **out) {
    (void)render;
    if (out) *out = NULL;
    return -3;
}
uint32_t cubit_mesa_service_device(void *owner, void *out) {
    (void)owner;
    (void)out;
    return 0;
}
int32_t cubit_mesa_service_status(void *owner) {
    (void)owner;
    return -3;
}
uint32_t cubit_mesa_service_close(void *owner) {
    (void)owner;
    return 2;
}
"""


def _verify_softpipe_only(directory, bundle):
    """Verify a softpipe-only native build (e.g. AArch64 without ANV)."""
    from host_toolchain import binutils_tool
    from native_mesa_targets import archives as select_archives
    from verify_mesa_service_bundle import verify

    directory, bundle = directory.resolve(), bundle.resolve()
    record = json.loads((directory / 'build.json').read_text())
    if record.get('status') != 'LINK_PASS':
        raise ValueError('native build is not complete')
    for name, expected in record['inputs_sha256'].items():
        with Path(name).open('rb') as stream:
            if hashlib.file_digest(stream, 'sha256').hexdigest() != expected:
                raise ValueError('changed clean-build input: ' + name)
    native, source = directory / 'native', directory / 'source'
    info = json.loads((native / 'meson-info/meson-info.json').read_text())
    if Path(info['directories']['source']).resolve() != source or Path(info['directories']['build']).resolve() != native:
        raise ValueError('mismatched source/build directories')
    options = {item['name']: item['value'] for item in json.loads(
        (native / 'meson-info/intro-buildoptions.json').read_text())}
    expected = {'vulkan-drivers': [], 'gallium-drivers': ['softpipe'],
                'llvm': 'disabled', 'default_library': 'static', 'draw-use-llvm': False}
    for key, value in expected.items():
        if options.get(key) != value:
            raise ValueError('unexpected native build option: ' + key)
    commands = json.loads((native / 'compile_commands.json').read_text())
    if sum(item['file'].endswith('/st_manager.c') for item in commands) != 1:
        raise ValueError('missing unique software frontend compile recipe')
    verify(bundle)
    inventory = json.loads((bundle / 'inputs.json').read_text())['inputs_sha256']
    targets = json.loads((native / 'meson-info/intro-targets.json').read_text())
    archives = set(select_archives(targets, native, vulkan_drivers=[]))
    selected = sorted(str(p.relative_to(native)) for p in archives)
    if sorted(record.get('selected_archives', [])) != selected:
        raise ValueError('selected archive record does not match softpipe engine policy')
    for archive in archives:
        if not archive.is_relative_to(native) or str(archive) not in inventory:
            raise ValueError('native archive missing from bundle inventory')
        with archive.open('rb') as stream:
            thin = stream.read(8) == b'!<thin>\n'
        if thin:
            for name in subprocess.check_output([binutils_tool('ar'), 't', str(archive)], text=True).splitlines():
                member = Path(name)
                member = (member if member.is_absolute() else archive.parent / member).resolve()
                if str(member) not in inventory:
                    raise ValueError('thin member missing from bundle inventory: ' + str(member))
    nm_tool = binutils_tool('nm')
    symbols = {line.split()[-1] for line in subprocess.check_output(
        [nm_tool, '--defined-only', str(bundle / 'link-check.app')], text=True).splitlines() if line.split()}
    required = {'softpipe_create_screen', 'util_make_vertex_passthrough_shader',
                'util_make_fragment_tex_shader'}
    if not required <= symbols:
        raise ValueError('link check omitted required softpipe entrypoints')
    if subprocess.check_output([nm_tool, '-u', str(bundle / 'link-check.app')], text=True).strip():
        raise ValueError('unresolved native symbols')
    return {'status': 'VERIFIED_LINK_ONLY', 'combined': True}


def ensure(root, cache, jobs=4, verify_fn=None, build_fn=None, arch=None):
    root, cache = Path(root).resolve(), Path(cache).resolve()
    arch = arch or os.environ.get('CUBIT_ARCH', 'x86_64')
    if arch not in ('x86_64', 'aarch64'):
        raise ValueError('Unsupported arch: ' + repr(arch))
    if arch == 'aarch64' and os.environ.get('CUBIT_AARCH64_BINUTILS'):
        os.environ['CUBIT_BINUTILS'] = os.environ['CUBIT_AARCH64_BINUTILS']
    if verify_fn is None:
        sys.path.insert(0, str(root / 'tools'))
        from verify_native_mesa_build import check
        def default_verify(directory, bundle, combined):
            options = {item['name']: item['value'] for item in json.loads(
                (directory / 'native/meson-info/intro-buildoptions.json').read_text())}
            if not options.get('vulkan-drivers'):
                return _verify_softpipe_only(directory, bundle)
            return check(directory, bundle, combined)
        verify_fn = default_verify
    if build_fn is None:
        def build_fn(directory):
            subprocess.run([sys.executable, str(root / 'tools/build_native_mesa.py'),
                            str(directory), '--jobs', str(jobs), '--arch', arch], cwd=root, check=True)
    cache.mkdir(parents=True, exist_ok=True)
    pointer = cache / 'current.json'
    runtime_lib = ('userspace/runtime-aarch64/adalib/libgnat-user.a'
                   if arch == 'aarch64' else 'userspace/runtime/adalib/libgnat-user.a')
    libc_lib = ('userspace/libc/build-aarch64/sysroot/lib/libc.a'
                if arch == 'aarch64' else 'userspace/libc/build/sysroot/lib/libc.a')
    def validate(directory):
        record = json.loads((directory / 'build.json').read_text())
        inputs = record['inputs_sha256']
        # A build from another checkout may verify against its own old files;
        # it must not silently become this checkout's normal dependency.
        for relative in ('tools/build_native_mesa.py', runtime_lib, libc_lib):
            if str(root / relative) not in inputs:
                raise ValueError('Mesa dependency belongs to another source/runtime root')
        result = verify_fn(directory, directory / 'bundle', True)
        if result.get('status') != 'VERIFIED_LINK_ONLY' or result.get('combined') is not True:
            raise ValueError('Combined Mesa dependency did not verify')
    with (cache / 'dependency.lock').open('a') as lock:
        fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        if pointer.exists():
            try:
                value = json.loads(pointer.read_text())
                name = value['generation']
                if value.get('version') != 1 or not isinstance(name, str) or not name.startswith('generation-') or Path(name).name != name:
                    raise ValueError('Invalid Mesa generation pointer')
                directory = cache / name
                if directory.is_symlink():
                    raise ValueError('Mesa generation must be a real directory')
                validate(directory)
                return directory
            except (ValueError, OSError, KeyError, TypeError) as error:
                print('Mesa dependency needs rebuilding: ' + str(error), file=sys.stderr)
        directory = cache / ('generation-' + uuid.uuid4().hex)
        build_fn(directory)
        validate(directory)
        temporary = cache / ('.current-' + uuid.uuid4().hex + '.json')
        try:
            temporary.write_text(json.dumps({'version': 1, 'generation': directory.name}) + '\n')
            os.replace(temporary, pointer)
        finally:
            temporary.unlink(missing_ok=True)
        return directory


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('--root', type=Path, required=True)
    p.add_argument('--cache', type=Path)
    p.add_argument('--jobs', type=int, default=4)
    p.add_argument('--arch', choices=('x86_64', 'aarch64'),
                   default=os.environ.get('CUBIT_ARCH', 'x86_64'))
    args = p.parse_args()
    if not os.environ.get('IN_NIX_SHELL') or not 1 <= args.jobs <= 64:
        p.error('Use Nix and --jobs between 1 and 64')
    cache = args.cache or (args.root / ('userspace/mesa/build/combined-aarch64'
                                       if args.arch == 'aarch64' else 'userspace/mesa/build/combined'))
    directory = ensure(args.root, cache, args.jobs, arch=args.arch)
    print(json.dumps({'build': str(directory / 'native'),
                      'source': str(directory / 'source'),
                      'bundle': str(directory / 'bundle')}))

if __name__ == '__main__':
    main()
