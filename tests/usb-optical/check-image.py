#!/usr/bin/env python3
"""Independently inspect the ISO primary tree and bootstrap archive membership."""
import hashlib
import json
import pathlib
import struct
import sys

image = pathlib.Path(sys.argv[1])
data = image.read_bytes()
# Optional: the realizer's debug-split records (tools/image_debug.py). Staged
# executables have no debug information, so a notice that names the hash of
# the built binary is matched through its record: the unstripped input had
# that hash and was staged as exactly these bytes (docs/image-debug-info.md).
split = {}
built_from = {}
if len(sys.argv) > 2:
    loaded = [r for r in json.loads(pathlib.Path(sys.argv[2]).read_text()) if r.get('build_id')]
    # The realizer's own records and sign_programs.py's: a signed program's
    # destination is its staged path in one and its file name in the other.
    split = {r['destination']: r for r in loaded if '/' in r['destination']}
    built_from = {r['staged_sha256']: r['input_sha256'] for r in loaded if not r.get('signed')}


# SIGN-001: a signed program ends with its envelope and a 16-byte footer,
# "CUBITSIG" | envelope length u32 | version u32 (docs/signed-binaries.md
# section 1; tools/image_debug.py's signed_payload). The records describe
# the program before it was signed.
SIGNATURE_FOOTER_MAGIC = b"CUBITSIG"
SIGNATURE_FOOTER_LENGTH = 16
ENVELOPE_LENGTH_FROM_END = 8


def unsigned(data):
    """The program as staged, before the signature was appended."""
    if len(data) < SIGNATURE_FOOTER_LENGTH or data[-SIGNATURE_FOOTER_LENGTH:-ENVELOPE_LENGTH_FROM_END] != SIGNATURE_FOOTER_MAGIC:
        return data
    envelope, = struct.unpack_from('<I', data, len(data) - ENVELOPE_LENGTH_FROM_END)
    end = len(data) - SIGNATURE_FOOTER_LENGTH - envelope
    assert end >= 0, 'signature envelope longer than the file'
    return data[:end]


def built_hash(destination, staged):
    """The hash of the binary as built (before staging stripped and signed it)."""
    digest = hashlib.sha256(unsigned(staged)).hexdigest()
    record = split.get(destination)
    if record is not None and record['staged_sha256'] == digest:
        return record['input_sha256']
    # Stripped by sign_programs.py before signing: its record, by payload.
    return built_from.get(digest, digest)

def dual32(blob, offset):
    little = struct.unpack_from('<I', blob, offset)[0]
    assert little == struct.unpack_from('>I', blob, offset + 4)[0]
    return little

def record(blob, offset):
    length = blob[offset]
    assert length >= 34 and offset + length <= len(blob)
    assert offset % 2048 + length <= 2048
    extent = dual32(blob, offset + 2)
    size = dual32(blob, offset + 10)
    assert extent * 2048 + size <= len(data)
    name_bytes = blob[offset + 32]
    assert 33 + name_bytes <= length
    name = blob[offset + 33:offset + 33 + name_bytes].decode('ascii')
    name = name.removesuffix(';1')
    return name, extent, size, length

def entries(extent, size):
    blob = data[extent * 2048:extent * 2048 + size]
    result = {}
    offset = 0
    while offset < len(blob):
        if blob[offset] == 0:
            offset = (offset // 2048 + 1) * 2048
            continue
        name, sector, length, consumed = record(blob, offset)
        assert name not in result
        result[name] = (sector, length)
        offset += consumed
    return result

def contents(entry):
    sector, size = entry
    return data[sector * 2048:sector * 2048 + size]

pvd = next(data[i * 2048:(i + 1) * 2048] for i in range(16, 48)
           if data[i * 2048:i * 2048 + 7] == b'\x01CD001\x01')
_, extent, size, _ = record(pvd, 156)
root = entries(extent, size)
apps = entries(*root['apps'])
boot = entries(*root['boot'])
# Native boot filesystem paths resolve below apps/, not the ISO root.
firmware = entries(*apps['firmware'])
intel = entries(*firmware['intel'])
licenses = entries(*root['licenses'])
assert hashlib.sha256(contents(intel['tgl_guc_70.bin'])).hexdigest() == '2f1f57a1b23d186f2592318d1e07a1365968932841ccb3e7177c516ba006e2f6'
assert hashlib.sha256(contents(licenses['Intel-GPU.txt'])).hexdigest() == '8542aeabf2761935122d693561e16766ce1bcc2b0d003204f9040b7d6d929f2e'
print('INTEL FIRMWARE AUDIT PASS: reachable firmware and original license hashes match')
if 'amdgpu' in firmware:
    amdgpu = entries(*firmware['amdgpu'])
    expected_amdgpu = {
        'psp_13_0_5_toc.bin': '2dfcc2b4d6b7f072a471da3852164560ae709bb563626997c41ef1ef17588bbe',
        'psp_13_0_5_ta.bin': '74f86b7a6a210d3d92119f3f4b2892073fb827d85c0da6ee8dbfb3efa3174503',
        'dcn_3_1_5_dmcub.bin': '231fc839e472febe194a480b29dd34ec1cb65a2d266a1b6ae1910ddddc1e0125',
        'gc_10_3_6_pfp.bin': '3b67cbd55ed7cbd6a3ae2092793337a25b667202a50f8e74faee4b2a46e46fb2',
        'gc_10_3_6_me.bin': '6e39cdb6f6656525c5aad79b34083f73f21deb0fcce0417fa92e5e51c4df6b13',
        'gc_10_3_6_ce.bin': '670b41f58a4799997ffc1ecb7b8f8365bd3d995623b445b53bcdcda39fd446fd',
        'gc_10_3_6_rlc.bin': 'acfbac75c0dcfbfe40e222640ef17eb3dc8d206d30bc3863f275f2dd1cb132a5',
        'gc_10_3_6_mec.bin': '350c480c7b6653b0b5c7b947798095aee81842fe4045df2d8c2d363cad4f441c',
        'sdma_5_2_6.bin': '3a163db00eb7e4752be8adbd61cf7dd8f08d924e59a6f798ced7dfcd89f340ed',
    }
    for fw_name, fw_sha in expected_amdgpu.items():
        assert hashlib.sha256(contents(amdgpu[fw_name])).hexdigest() == fw_sha, fw_name
    assert hashlib.sha256(contents(licenses['AMD-GPU.txt'])).hexdigest() == '4e27b14fe77c4c1b9fd023567c41dda0fee5617e63e90eeea4290b0dcf55a55c'
    print('AMD FIRMWARE AUDIT PASS: 9 Granite Ridge/Raphael blobs and license hashes match')
expected_apps = {'config.svc', 'netmgr.svc', 'netstack.svc', 'virtio-net.drv',
                 'virtio-gpu.drv', 'intel-gpu.drv', 'hda.drv', 'mixer.svc', 'procmgr.svc',
                 'logstore.svc', 'clock.svc', 'display.svc', 'desktop.svc', 'boot-logs.app',
                 'ccl-workbench.app', 'devices.app', 'files.app', 'doom.elf', 'doom1.wad',
                 'sameboy.app', 'config-inspector.app', 'config-storage.svc', 'teapots.app',
                 'ladybird-browser.app', 'ladybird-hub.app', 'ladybird-webcontent.app',
                 'ladybird-requestserver.app', 'ladybird-compositor.app',
                 'ladybird-imagedecoder.app', 'ladybird-mediaserver.app',
                 'ladybird-videodecoderserver.app', 'ladybird-audioserver.app'}
assert expected_apps <= apps.keys(), expected_apps - apps.keys()
mesa_notices = entries(*licenses['mesa'])
assert {'MESA-SOURCE.tar.gz', 'UPSTREAM-LICENSE.rst', 'SOURCE.nix',
        'CUBIT-PLATFORM.patch', 'ELF-SHA256.txt', 'LINKED-SOURCES.json',
        'LINK-MAP.txt', 'licenses'} <= mesa_notices.keys()
mesa_hash = contents(mesa_notices['ELF-SHA256.txt']).decode().split()[0]
assert built_hash('apps/teapots.app', contents(apps['teapots.app'])) == mesa_hash
assert contents(mesa_notices['MESA-SOURCE.tar.gz'])[:2] == b'\x1f\x8b'
print('MESA IMAGE AUDIT PASS: app matches recorded hash; source and notice bundle present')
cartridges = entries(*apps['sameboy'])
assert '00.gb' in cartridges
for name, entry in cartridges.items():
    if name not in ('\x00', '\x01'):
        assert name in {f'{i:02d}.gb' for i in range(16)}, name
        assert 0x150 <= entry[1] <= 8 * 1024 * 1024
archive = contents(boot['initrd.img'])
names = set()
position = 0
while True:
    assert archive[position:position + 6] == b'070701'
    size = int(archive[position + 54:position + 62], 16)
    name_size = int(archive[position + 94:position + 102], 16)
    name = archive[position + 110:position + 110 + name_size - 1].decode()
    if name == 'TRAILER!!!':
        break
    assert name not in names
    names.add(name)
    start = (position + 110 + name_size + 3) & ~3
    assert start + size <= len(archive)
    position = (start + size + 3) & ~3
# Every driver is in the image (HW-002); devices.index is the generated
# driver index devmgr binds present devices by; trust-list is the generated
# SIGN-001 trust list procmgr verifies signed binaries against.
assert names == {'devmgr.svc', 'filesystem.svc', 'extfs.svc', 'fat32.svc', 'ramdisk.drv', 'ps2.drv', 'xhci.drv',
                 'ata.drv', 'nvme.drv', 'virtio-input.drv', 'devices.index', 'trust-list',
                 'live-rw.ext2', 'init.ccl', 'system.ccl'}, names
assert not names & expected_apps
assert 'grub' not in boot, 'Legacy GRUB directory must not be present in pure UEFI images'
assert b'EFI PART' in data[:4096], 'Pure UEFI live image must have a GPT header'
assert b'CUBITESP' in data, 'Pure UEFI live image must contain an appended cubit-boot FAT32 ESP'
assert contents(apps['doom1.wad'])[:4] in (b'IWAD', b'PWAD')
print(f'IMAGE AUDIT PASS: {len(names)} bootstrap files; {len(expected_apps)} CD payload files.')
print(f'CARTRIDGE AUDIT PASS: {len(cartridges) - 2} ROMs on CD, none in initrd.')
print(f'ISO sha256: {hashlib.sha256(data).hexdigest()}')
