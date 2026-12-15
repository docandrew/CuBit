"""Explicit opt-in link, in Nix under build.lock. Does not stage the result.
Usage: build_mesa_desktop.py [EXISTING_MESA_BUILD] [none|init|draw|text] [--arch x86_64|aarch64]
The production gpr default remains legacy; reuse its built manifest/assets.
"""
from pathlib import Path
import argparse
import json
import os
import subprocess
from desktop_build_variant import directory
from ensure_native_mesa import ensure, gprbuild_config
from host_toolchain import alr_prefix

root = Path(__file__).resolve().parents[1]
parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument('mesa', type=Path, nargs='?', default=None)
parser.add_argument('fault', nargs='?', default='none', choices=('none', 'init', 'draw', 'text'))
parser.add_argument('--arch', choices=('x86_64', 'aarch64'),
                    default=os.environ.get('CUBIT_ARCH', 'x86_64'))
parser.add_argument('--scenario-output', action='store_true')
parser.add_argument('--output', type=Path, help='explicit output ELF path')
args = parser.parse_args()
arch = args.arch
is_aarch64 = arch == 'aarch64'
if is_aarch64 and os.environ.get('CUBIT_AARCH64_BINUTILS'):
    os.environ['CUBIT_BINUTILS'] = os.environ['CUBIT_AARCH64_BINUTILS']
if args.mesa is None:
    cache = Path(os.environ.get('CUBIT_MESA_CACHE') or root / (
        'userspace/mesa/build/combined-aarch64' if is_aarch64 else 'userspace/mesa/build/combined'))
    mesa = (ensure(root, cache, arch=arch) / 'native').resolve()
else:
    mesa = args.mesa.resolve()
fault = args.fault
scenario = {**os.environ, 'CUBIT_COMPOSITOR': 'mesa'}
build_directory = directory(scenario)
if is_aarch64:
    build_directory = 'build-aarch64-' + build_directory.removeprefix('build-')
if args.scenario_output and (fault != 'none' or os.environ.get('CUBIT_COMPOSITOR_ALLOC_TRACE') == '1'):
    raise SystemExit('fault/allocator instrumentation cannot replace a production scenario')
if not (mesa / 'compile_commands.json').is_file():
    raise SystemExit(f'Mesa build missing compile_commands.json: {mesa}')
mesa_source = Path(json.loads((mesa / 'meson-info/meson-info.json').read_text())['directories']['source']).resolve()
out = root / ('tests/compositor/build-aarch64' if is_aarch64 else 'tests/compositor/build')
out.mkdir(parents=True, exist_ok=True)
desktop = root / 'userspace/services/desktop'


def run(cmd_args, cwd=root):
    subprocess.run([str(x) for x in cmd_args], cwd=cwd, check=True,
                   env={**os.environ, 'CUBIT_STACK_SIZE': '16777216', 'NIX_HARDENING_ENABLE': ''})


flags = ([] if fault == 'none' else
         ['-DCUBIT_MESA_FAIL_TEXT_PARTIAL' if fault == 'text' else '-DCUBIT_MESA_FAIL_' + fault.upper()])
obj = out / ('softpipe-' + fault + '.o')
run(['python3', root / 'tests/mesa-software/compile-native-probe.py', mesa,
     root / 'userspace/lib/compositor/softpipe.c', obj, *flags])
shader_out = out / 'generated-shaders'
run(['python3', root / 'tests/compositor/build-vulkan-affine-shaders.py', shader_out])
cc_prefix = (['bash', str(root / 'tests/mesa-anv/native-compiler.sh'), '--arch', 'aarch64', 'c']
             if is_aarch64 else ['bash', str(root / 'tests/mesa-anv/native-compiler.sh'), 'c'])
vk_objects = []
for name in ('vulkan_context', 'vulkan_submission_native', 'vulkan_affine',
             'vulkan_backdrop', 'vulkan_checker', 'vulkan_sources', 'vulkan_device_storage',
             'vulkan_upload_buffer', 'vulkan_upload_record', 'vulkan_targets',
             'vulkan_owned_image', 'vulkan_owned_target_binding'):
    vk_obj = out / (name + '.o')
    run([*cc_prefix, '-std=c11', '-O2', '-Wall', '-Wextra', '-Werror',
         '-I' + str(mesa_source / 'include'), '-I' + str(root / 'userspace/mesa'),
         '-I' + str(shader_out), '-c', root / 'userspace/lib/compositor' / (name + '.c'), '-o', vk_obj])
    vk_objects.append(vk_obj)
trace = os.environ.get('CUBIT_COMPOSITOR_ALLOC_TRACE') == '1'
trace_args = []
if trace:
    trace_obj = out / 'allocation-trace.o'
    run(['python3', root / 'tests/mesa-software/compile-native-probe.py', mesa,
         root / 'tests/compositor/allocation-trace.c', trace_obj])
    trace_args = [trace_obj, *(f'-Wl,--wrap={name}' for name in
                  ('malloc', 'calloc', 'realloc', 'aligned_alloc', 'posix_memalign'))]
manifest_dir = desktop / ('build-aarch64' if is_aarch64 else 'build')
manifest = manifest_dir / 'manifest.o'
if not manifest.is_file() and (desktop / 'manifest.ccl').is_file():
    generated = manifest_dir / 'generated'
    generated.mkdir(parents=True, exist_ok=True)
    with (manifest_dir / 'manifest.S').open('w') as assembly:
        subprocess.run([str(root / 'userspace/ccl/build/manifest/ccl-manifest'),
                        str(root / 'userspace/ccl/catalogs/native-runtime-services.ccl'),
                        str(desktop / 'manifest.ccl'), '--schema',
                        str(root / 'userspace/ccl/interfaces/executable-manifest.ccl'),
                        '--startup-output', str(generated / 'startup.ads')],
                       stdout=assembly, check=True)
    cc_cmd = (['bash', str(root / 'tests/mesa-anv/native-compiler.sh'), '--arch', 'aarch64', 'c']
              if is_aarch64 else [str(root / 'userspace/libc/cubit-cc')])
    run([*cc_cmd, '-c', manifest_dir / 'manifest.S', '-o', manifest])
run([*alr_prefix(), 'gprbuild', *gprbuild_config(root, arch), '-p', '-c', '-b', '-P',
     desktop / 'desktop.gpr', '-XCUBIT_COMPOSITOR=mesa', f'-XCUBIT_ARCH={arch}'], root / 'kernel')
d = desktop / build_directory
bexch = (d / 'main.bexch').read_text()
objects = bexch.split('[BOUND OBJECT FILES]\n')[1].split('\n[', 1)[0].splitlines()
libs = ['src/gallium/drivers/softpipe/libsoftpipe.a', 'src/gallium/auxiliary/libgallium.a',
        'src/compiler/nir/libnir.a', 'src/compiler/libcompiler.a', 'src/util/libmesa_util.a',
        'src/util/blake3/libblake3.a', 'src/util/libmesa_util_clflush.a',
        'src/util/libmesa_util_clflushopt.a', 'src/util/libmesa_util_simd.a',
        'src/c11/impl/libmesa_util_c11.a']
selected_libs = [mesa / x for x in libs
                 if (mesa / x).is_file() or not x.startswith('src/util/libmesa_util_clflush')]
result = out / ('desktop-mesa-' + fault + ('-trace' if trace else '') + '.svc')
if args.scenario_output:
    result = d / 'desktop.svc'
if args.output:
    result = args.output.resolve()
result.parent.mkdir(parents=True, exist_ok=True)
temporary = result.with_suffix('.svc.pending')
cxx_prefix = (['bash', str(root / 'tests/mesa-anv/native-compiler.sh'), '--arch', 'aarch64', 'cpp',
               '-Wl,--build-id=sha1']
              if is_aarch64 else [root / 'userspace/libc/cubit-c++'])
fonts_lib = root / ('userspace/rust/build-aarch64/font-native/libcubit_fonts.a'
                    if is_aarch64 else 'userspace/rust/build/font-native/libcubit_fonts.a')
runtime_lib = root / ('userspace/runtime-aarch64/adalib/libgnat-user.a'
                      if is_aarch64 else 'userspace/runtime/adalib/libgnat-user.a')
run([*cxx_prefix, d / 'b__main.o', *objects, obj, *vk_objects, *trace_args,
     fonts_lib, '-Wl,--start-group',
     *selected_libs, runtime_lib, '-Wl,--end-group',
     '--manifest', manifest, '-o', temporary])
os.replace(temporary, result)
print(result)
