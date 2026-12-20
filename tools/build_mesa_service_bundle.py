#!/usr/bin/env python3
"""Build a native Mesa service link bundle; run in Nix under build.lock.

No executable is staged or run. The link-check ELF has no GPU authority.
Consumers use link-args.json after checking inputs.json hashes and retain their
own binder, manifest, assets and compositor adapters. Paths are absolute.
"""
import argparse
import hashlib
import json
import os
from pathlib import Path
import shlex
import subprocess
from host_toolchain import binutils_tool
from native_mesa_targets import archives as select_archives


def digest(path):
    with Path(path).open('rb') as stream:
        return hashlib.file_digest(stream, 'sha256').hexdigest()


def compiler_command(entry):
    args = entry.get('arguments') or shlex.split(entry['command'])
    result, skip = [], False
    for arg in args:
        if skip:
            skip = False
        elif arg in ('-o', '-MF', '-MQ', '-MT'):
            skip = True
        elif arg not in ('-MD', '-MMD', '-MP', '-c') and not arg.endswith('/anv_kmd_backend.c'):
            result.append(arg)
    return result


def archive_members(path):
    """Return resolved member paths for a thin archive (empty set for non-thin)."""
    path = Path(path).resolve()
    with path.open('rb') as stream:
        if stream.read(8) != b'!<thin>\n':
            return set()
    result = set()
    for name in subprocess.check_output([binutils_tool('ar'), 't', str(path)], text=True).splitlines():
        member = Path(name)
        result.add((member if member.is_absolute() else path.parent / member).resolve())
    return result


def track_archive(path, track):
    """A thin archive's identity includes its externally stored members."""
    path = Path(path).resolve()
    track(path)
    for member in sorted(archive_members(path)):
        track(member)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('build', type=Path)
    parser.add_argument('output', type=Path, help='new, nonexistent directory')
    parser.add_argument('--root', type=Path, default=Path(__file__).resolve().parents[1])
    parser.add_argument('--arch', choices=('x86_64', 'aarch64'),
                        default=os.environ.get('CUBIT_ARCH', 'x86_64'))
    args = parser.parse_args()
    if not os.environ.get('IN_NIX_SHELL'):
        raise SystemExit('Run inside the pinned Nix development shell')
    if args.arch == 'aarch64' and os.environ.get('CUBIT_AARCH64_BINUTILS'):
        os.environ['CUBIT_BINUTILS'] = os.environ['CUBIT_AARCH64_BINUTILS']
    root, build, out = args.root.resolve(), args.build.resolve(), args.output.resolve()
    metadata_path = build / 'meson-info/meson-info.json'
    metadata = json.loads(metadata_path.read_text())
    if Path(metadata['directories']['build']).resolve() != build:
        raise SystemExit('Configured build path does not match')
    source = Path(metadata['directories']['source']).resolve()
    if 'cubit_mesa_build_id_for_address(addr)' not in (source / 'src/util/build_id.c').read_text():
        raise SystemExit('Missing native static build-ID adaptation')
    tracked = {}

    def track(path):
        path = Path(path).resolve()
        value = digest(path)
        if str(path) in tracked and tracked[str(path)] != value:
            raise SystemExit('Input changed during inventory: ' + str(path))
        tracked[str(path)] = value
        return path

    track(metadata_path)
    targets_file = track(build / 'meson-info/intro-targets.json')
    commands_file = track(build / 'compile_commands.json')
    targets = json.loads(targets_file.read_text())
    options_file = track(build / 'meson-info/intro-buildoptions.json')
    options = {item['name']: item['value'] for item in json.loads(options_file.read_text())}
    gallium = options.get('gallium-drivers')
    vulkan_drivers = options.get('vulkan-drivers', [])
    if gallium not in ([], ['softpipe']):
        raise SystemExit('Expected ANV-only, softpipe-only, or combined ANV/softpipe configuration')
    if not set(vulkan_drivers).issubset({'intel', 'amd', 'virtio'}) or (vulkan_drivers and 'intel' not in vulkan_drivers):
        raise SystemExit('Expected Intel ANV (optionally with AMD RADV / VirtIO Venus) or no Vulkan driver configuration')
    has_vulkan = 'intel' in vulkan_drivers
    combined = gallium == ['softpipe']
    if not has_vulkan and not combined:
        raise SystemExit('Expected at least softpipe or Intel ANV driver')
    track(Path(__file__).with_name('native_mesa_targets.py'))
    libraries = sorted({Path(name).resolve() for target in targets
                        if target['type'] == 'static library' for name in target['filename']})
    aggregate = build / 'src/intel/vulkan/libvulkan_intel.a' if has_vulkan else None
    radv_aggregate = build / 'src/amd/vulkan/libvulkan_radeon.a' if 'amd' in vulkan_drivers else None
    venus_aggregate = build / 'src/virtio/vulkan/libvulkan_virtio.a' if 'virtio' in vulkan_drivers else None
    if combined or not has_vulkan:
        libraries = select_archives(targets, build, vulkan_drivers=vulkan_drivers)
    if (aggregate is not None and aggregate not in libraries) or (
            radv_aggregate is not None and radv_aggregate not in libraries) or (
            venus_aggregate is not None and venus_aggregate not in libraries) or any(
            not p.is_relative_to(build) or p.suffix != '.a' for p in libraries):
        raise SystemExit('Invalid native static archive inventory')
    has_radv = radv_aggregate is not None and radv_aggregate in libraries
    has_venus = venus_aggregate is not None and venus_aggregate in libraries
    for path in libraries:
        track_archive(path, track)
    native = root / 'userspace/mesa/anv'
    radv_native = root / 'userspace/mesa/radv'
    venus_native = root / 'userspace/mesa/venus'
    if has_vulkan:
        prepared = source / 'src/intel/vulkan'
        radv_prepared = source / 'src/amd/vulkan'
        venus_prepared = source / 'src/virtio/vulkan'
        if has_radv and radv_native.is_dir():
            for owned in sorted(radv_native.iterdir()):
                if owned.suffix in ('.c', '.h'):
                    track(owned)
                    copied = radv_prepared / owned.name
                    if copied.is_file():
                        track(copied)
                        if tracked[str(owned.resolve())] != tracked[str(copied.resolve())]:
                            raise SystemExit('Stale prepared RADV transport: ' + owned.name)
        if has_venus and venus_native.is_dir():
            for owned in sorted(venus_native.iterdir()):
                if owned.suffix in ('.c', '.h', '.ads', '.adb'):
                    track(owned)
                    copied = venus_prepared / owned.name
                    if copied.is_file() and owned.suffix in ('.c', '.h'):
                        track(copied)
                        if tracked[str(owned.resolve())] != tracked[str(copied.resolve())]:
                            raise SystemExit('Stale prepared Venus transport: ' + owned.name)
        for name in ('anv_cubit_memory.c', 'anv_cubit_memory.h', 'anv_cubit_physical.c',
                     'anv_cubit_physical.h', 'native_gpu_mapping.c', 'native_gpu_mapping.h'):
            track(prepared / name)
        for owned in sorted(native.iterdir()):
            if owned.suffix not in ('.c', '.h', '.ads', '.adb', '.ld'):
                continue
            track(owned)
            copied = prepared / owned.name
            if copied.is_file() and owned.suffix in ('.c', '.h'):
                track(copied)
                if tracked[str(owned.resolve())] != tracked[str(copied.resolve())]:
                    raise SystemExit('Stale prepared transport: ' + owned.name)
    else:
        track(native / 'native_build_id.ld')
    service = root / 'userspace/mesa'
    for name in ('service-device.c', 'service-device.h', 'device-bootstrap.h', 'launch-session.h'):
        track(service / name)
    is_aarch64 = args.arch == 'aarch64'
    runtime_dir = root / ('userspace/runtime-aarch64' if is_aarch64 else 'userspace/runtime')
    libc_build_dir = root / ('userspace/libc/build-aarch64' if is_aarch64 else 'userspace/libc/build')
    runtime = track(runtime_dir / 'adalib/libgnat-user.a')
    wrapper = track(root / 'tests/mesa-anv/native-compiler.sh')
    wrapper_prefix = ['bash', str(wrapper), '--arch', 'aarch64'] if is_aarch64 else ['bash', str(wrapper)]
    sysroot = libc_build_dir / 'sysroot/lib'
    for name in ('libc.a', 'cubit-crt1.o', 'crti.o', 'crtn.o', 'cubit.ld'):
        track(sysroot / name)
    track(libc_build_dir / 'cross-gcc')
    # Capture header state before compilation, not just headers visible after
    # a successful compile. Archive hashes establish binary identity, not that
    # these libraries were rebuilt from every current upstream source file.
    for directory, suffixes in (
        (source, ('.h',)), (build, ('.h',)),
        (runtime_dir, ('.ads', '.adb', '.ali')),
        (libc_build_dir / 'sysroot/include', ('.h',))):
        for path in sorted(directory.rglob('*')):
            if path.is_file() and path.suffix in suffixes:
                track(path)
    if has_vulkan:
        entries = [e for e in json.loads(commands_file.read_text())
                   if e['file'].endswith('/vulkan/anv_kmd_backend.c')]
        if len(entries) != 1:
            raise SystemExit('Expected one native ANV backend compiler entry')
        entry = entries[0]
    out.mkdir(parents=False, exist_ok=False)
    commands = []

    def run(command, cwd=out):
        command = list(map(str, command))
        commands.append({'command': command, 'cwd': str(cwd)})
        with (out / 'build.log').open('a') as log:
            subprocess.run(command, cwd=cwd, stdout=log, stderr=subprocess.STDOUT, check=True)

    objects = []
    if has_vulkan:
        obj = out / 'service-device.o'
        extra_inc = ['-I' + str(native)]
        if has_radv:
            extra_inc += [
                '-DCUBIT_MESA_HAS_RADV=1',
                '-I' + str(radv_native),
                '-I' + str(source / 'src/amd'),
                '-I' + str(source / 'src/amd/common'),
                '-I' + str(source / 'src/amd/vulkan'),
                '-I' + str(build / 'src/amd/common'),
                '-I' + str(build / 'src/amd/vulkan'),
            ]
        if has_venus:
            extra_inc += [
                '-DCUBIT_MESA_HAS_VENUS=1',
                '-I' + str(venus_native),
                '-I' + str(source / 'src/virtio'),
                '-I' + str(source / 'src/virtio/vulkan'),
                '-I' + str(build / 'src/virtio/vulkan'),
            ]
        run(compiler_command(entry) + extra_inc + ['-c', service / 'service-device.c', '-o', obj],
            Path(entry['directory']))
        objects.append(obj)
        for name in ('native_build_id', 'native_build_id_link'):
            obj = out / (name + '.o')
            run([*wrapper_prefix, 'c', '-c', native / (name + '.c'), '-o', obj])
            objects.append(obj)
        gnat_root = os.environ.get('CUBIT_AARCH64_GNAT' if is_aarch64 else 'CUBIT_GNAT')
        binutils_root = os.environ.get('CUBIT_AARCH64_BINUTILS' if is_aarch64 else 'CUBIT_BINUTILS')
        gnat_triplet = 'aarch64-unknown-linux-musl' if is_aarch64 else 'x86_64-unknown-linux-musl'
        ada_arch_flags = ['-mno-outline-atomics'] if is_aarch64 else ['-mno-red-zone', '-fno-pic']
        if gnat_root:
            gnat_gcc = [os.path.join(gnat_root, 'bin', f'{gnat_triplet}-gcc')]
            if binutils_root:
                gnat_gcc.append(f'-B{binutils_root}/bin/')
            for unit in ('native_gpu_calls.adb', 'native_gpu_buffers.adb', 'native_gpu_memory.adb',
                         'native_gpu_query.adb', 'native_gpu_queue.adb', 'native_gpu_timeline.adb',
                         'native_gpu_job_rules.ads'):
                run([*gnat_gcc, '-c', '-gnatA', '-gnat2022', '-gnatp', '-O2', *ada_arch_flags,
                     '--RTS=' + str(runtime_dir), '-I' + str(native), native / unit])
                objects.append(out / (Path(unit).stem + '.o'))
            if has_venus:
                run([*gnat_gcc, '-c', '-gnatA', '-gnat2022', '-gnatp', '-O2', *ada_arch_flags,
                     '--RTS=' + str(runtime_dir), '-I' + str(native), '-I' + str(venus_native),
                     venus_native / 'native_venus_ipc.adb'])
                objects.append(out / 'native_venus_ipc.o')
        else:
            for name in ('native_gpu_calls', 'native_gpu_buffers', 'native_gpu_memory', 'native_gpu_query',
                         'native_gpu_queue'):
                run(['gnatmake', '-q', '-c', '-gnatA', '-gnat2022', '-gnatp', '-O2', *ada_arch_flags,
                     '--RTS=' + str(runtime_dir), '-I' + str(native), native / (name + '.adb')])
                objects.append(out / (name + '.o'))
            # The session queue's proved logic (GPU-001 step 3), compiled with it.
            objects += [out / 'native_gpu_timeline.o', out / 'native_gpu_job_rules.o']
            if has_venus:
                run(['gnatmake', '-q', '-c', '-gnatA', '-gnat2022', '-gnatp', '-O2', *ada_arch_flags,
                     '--RTS=' + str(runtime_dir), '-I' + str(native), '-I' + str(venus_native),
                     venus_native / 'native_venus_ipc.adb'])
                objects.append(out / 'native_venus_ipc.o')
        # -gnatp, as the user runtime: it supplies no check handlers. The timeline
        # logic is proved free of run-time errors (SPARK level 2).
        # C imports these units by name and no binder elaborates them: any
        # elaboration code would never run. Refuse it.
        nm_tool = binutils_tool('nm')
        for obj in objects:
            if (obj.name.startswith('native_gpu_') or obj.name.startswith('native_venus_')) and '___elab' in subprocess.check_output(
                    [nm_tool, '--defined-only', str(obj)], text=True):
                raise SystemExit('Mesa Ada unit needs elaboration, which never runs: ' + obj.name)
        symbols = ['cubit_mesa_service_' + name for name in ('start', 'device', 'status', 'close')]
        if combined:
            symbols += ['softpipe_create_screen', 'util_make_vertex_passthrough_shader',
                        'util_make_fragment_tex_shader']
        if has_radv:
            symbols += ['radv_CreateInstance', 'radv_cubit_install_discovery',
                        'radv_cubit_winsys_create']
        if has_venus:
            symbols += ['vn_CreateInstance', 'vn_GetInstanceProcAddr',
                        'vn_cubit_install_provider']
        dispatch = ['vk_common_' + name for name in ('GetPhysicalDeviceProperties2', 'CreateFramebuffer',
                    'DestroyFramebuffer', 'CreatePipelineLayout', 'DestroyPipelineLayout',
                    'QueueSubmit', 'CmdCopyImageToBuffer')]
        radv_only_objects = []
        if has_radv:
            dispatch += ['radv_' + name for name in ('CmdCopyImageToBuffer2',
                         'CmdCopyBufferToImage2', 'CmdCopyImage2', 'CmdBlitImage2',
                         'CreateDescriptorPool', 'DestroyDescriptorPool')]
            # Both static ICD archives bundle the same libvulkan_runtime/libvulkan_wsi
            # objects, so libvulkan_radeon.a cannot simply sit next to libvulkan_intel.a
            # inside --whole-archive. Passing the non-overlapping RADV-only .o members
            # directly ensures GNU ld pulls in every weak radv_* entrypoint referenced
            # by radv_entrypoints.c (e.g. radv_CmdCopyImageToBuffer2) with zero clashes.
            radv_only_objects = sorted(archive_members(radv_aggregate) - archive_members(aggregate))
            if not radv_only_objects:
                raise SystemExit('Expected non-overlapping RADV objects in libvulkan_radeon.a')
        venus_only_objects = []
        if has_venus:
            dispatch += ['vn_' + name for name in ('CreateDevice', 'DestroyDevice',
                         'QueueSubmit', 'CmdDispatch', 'CreateComputePipelines')]
            venus_only_objects = sorted(
                archive_members(venus_aggregate) - archive_members(aggregate) - set(radv_only_objects))
            if not venus_only_objects:
                raise SystemExit('Expected non-overlapping Venus objects in libvulkan_virtio.a')
        link_args = [*map(str, objects), *map(str, radv_only_objects), *map(str, venus_only_objects),
                     *('-Wl,--undefined=' + name for name in symbols),
                     '-Wl,--build-id=sha1', '-Wl,--start-group', '-Wl,--whole-archive', str(aggregate),
                     '-Wl,--no-whole-archive', *(str(p) for p in libraries if p != aggregate),
                     str(runtime), '-Wl,--end-group']
    else:
        nm_tool = binutils_tool('nm')
        symbols = ['softpipe_create_screen', 'util_make_vertex_passthrough_shader',
                   'util_make_fragment_tex_shader']
        dispatch = []
        link_args = [*('-Wl,--undefined=' + name for name in symbols),
                     '-Wl,--build-id=sha1', '-Wl,--start-group',
                     *(str(p) for p in libraries), str(runtime), '-Wl,--end-group']
    # This main does not invoke Vulkan, synthesize replies or acquire authority.
    check_source = out / 'link-check.c'
    check_source.write_text('int main(void) { return 0; }\n')
    check_obj, elf = out / 'link-check.o', out / 'link-check.app'
    run([*wrapper_prefix, 'c', '-c', check_source, '-o', check_obj])
    run([*wrapper_prefix, 'cpp', check_obj, *link_args, '-o', elf])
    defined = {line.split()[-1] for line in subprocess.check_output(
        [nm_tool, '--defined-only', str(elf)], text=True).splitlines() if line.split()}
    missing = set(symbols + dispatch) - defined
    undefined = subprocess.check_output([nm_tool, '-u', str(elf)], text=True).strip()
    if missing or undefined:
        raise SystemExit('Incomplete final ELF: ' + repr((sorted(missing), undefined)))
    for path, expected in tracked.items():
        if digest(path) != expected:
            raise SystemExit('Input changed during build: ' + path)
    (out / 'link-args.json').write_text(json.dumps(link_args, indent=2) + '\n')
    (out / 'inputs.json').write_text(json.dumps({
        'arch': args.arch,
        'vulkan_drivers': vulkan_drivers,
        'gallium_drivers': gallium,
        'inputs_sha256': tracked, 'objects_sha256': {str(p): digest(p) for p in objects},
        'commands': commands, 'link_prefix': [*wrapper_prefix, 'cpp'],
        'required_symbols': symbols + dispatch, 'executed': False,
        'link_check_sha256': digest(elf), 'link_args_sha256': digest(out / 'link-args.json'),
        'status': 'LINK_PASS',
    }, indent=2) + '\n')
    print(out, flush=True)


if __name__ == '__main__':
    main()
