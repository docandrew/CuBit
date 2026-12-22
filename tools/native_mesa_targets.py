"""CuBit combined engine archives, excluding unused OS-loader/video/test targets."""
from pathlib import Path

GALLIUM = {
    'src/gallium/drivers/softpipe/libsoftpipe.a',
    'src/gallium/auxiliary/libgallium.a',
    'src/gallium/winsys/sw/null/libws_null.a',
}
SOFTPIPE_REQUIRED = GALLIUM | {
    'src/compiler/nir/libnir.a',
    'src/compiler/libcompiler.a',
    'src/util/libmesa_util.a',
    'src/util/blake3/libblake3.a',
    'src/util/libmesa_util_simd.a',
    'src/c11/impl/libmesa_util_c11.a',
}
REQUIRED = GALLIUM | {
    'src/intel/vulkan/libvulkan_intel.a',
    'src/amd/vulkan/libvulkan_radeon.a',
    'src/virtio/vulkan/libvulkan_virtio.a',
    'src/mesa/libmesa.a',
    'src/mesa/glapi/glapi/libglapi_bridge.a',
    'src/mesa/glapi/shared-glapi/libglapi.a',
}

def archives(targets, build, vulkan_drivers=('intel', 'amd', 'virtio')):
    build = Path(build).resolve()
    selected = set()
    vulkan_set = set(vulkan_drivers)
    has_vulkan = bool(vulkan_set)
    if has_vulkan:
        required = GALLIUM | {
            'src/mesa/libmesa.a',
            'src/mesa/glapi/glapi/libglapi_bridge.a',
            'src/mesa/glapi/shared-glapi/libglapi.a',
        }
        if 'intel' in vulkan_set:
            required.add('src/intel/vulkan/libvulkan_intel.a')
        if 'amd' in vulkan_set:
            required.add('src/amd/vulkan/libvulkan_radeon.a')
        if 'virtio' in vulkan_set:
            required.add('src/virtio/vulkan/libvulkan_virtio.a')
    else:
        required = SOFTPIPE_REQUIRED
    vulkan_prefixes = ('src/vulkan/', 'src/mesa/', 'src/compiler/', 'src/util/', 'src/c11/')
    if 'intel' in vulkan_set:
        vulkan_prefixes = ('src/intel/',) + vulkan_prefixes
    if 'amd' in vulkan_set:
        vulkan_prefixes = ('src/amd/',) + vulkan_prefixes
    if 'virtio' in vulkan_set:
        vulkan_prefixes = ('src/virtio/',) + vulkan_prefixes
    for target in targets:
        if target['type'] != 'static library':
            continue
        for name in target['filename']:
            path = Path(name).resolve()
            if not path.is_relative_to(build) or path.suffix != '.a':
                raise ValueError('invalid native static archive target')
            relative = path.relative_to(build).as_posix()
            if has_vulkan:
                include = relative in GALLIUM or relative.startswith(vulkan_prefixes)
            else:
                include = relative in SOFTPIPE_REQUIRED or relative.startswith(
                    'src/util/libmesa_util_clflush')
            if include:
                selected.add(path)
    missing = required - {p.relative_to(build).as_posix() for p in selected}
    if missing:
        raise ValueError('missing required combined engine archives: ' + repr(sorted(missing)))
    return sorted(selected)
