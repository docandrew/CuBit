#!/usr/bin/env bash
# Hosted golden WAV, FLAC, MP3, Ogg Vorbis, .m3u/.pls, ICY, resampler,
# 10-band EQ DSP, and 16-band spectrum tests for userspace/lib/audio (APP-010.10).
set -euo pipefail
here="$(cd "$(dirname "$0")" && pwd)"
root="$(cd "$here/../.." && pwd)"
mkdir -p "$here/build/source"

cp "$root/userspace/runtime/gnat/cubit.ads" "$here/build/source/cubit.ads"

python3 - "$here/build" <<'PY'
import os, struct, sys

out = sys.argv[1]

# 1. Golden 16-bit stereo WAV (44100 Hz, 1024 frames) + LIST/INFO tags
pcm = bytearray()
for i in range(1024):
    l = 1200 + (i % 100) * 10
    r = -1200 - (i % 100) * 10
    pcm += struct.pack("<hh", l, r)
fmt_chunk = b"fmt " + struct.pack("<IHHIIHH", 16, 1, 2, 44100, 44100 * 4, 4, 16)
info_body = b"INFO"
for tag, val in [(b"INAM", b"Eple\x00"), (b"IART", b"Royksopp\x00")]:
    pad = b"\x00" if len(val) % 2 else b""
    info_body += tag + struct.pack("<I", len(val)) + val + pad
list_chunk = b"LIST" + struct.pack("<I", len(info_body)) + info_body
data_chunk = b"data" + struct.pack("<I", len(pcm)) + pcm
riff = b"RIFF" + struct.pack("<I", 4 + len(fmt_chunk) + len(list_chunk) + len(data_chunk)) + b"WAVE" + fmt_chunk + list_chunk + data_chunk
open(os.path.join(out, "golden.wav"), "wb").write(riff)

# 2. Golden valid FLAC (fLaC + STREAMINFO + VORBIS_COMMENT + 192-sample VERBATIM frame)
sr, ch, bps, total = 44100, 2, 16, 192
si = bytearray(34)
struct.pack_into(">HH", si, 0, 192, 192)
packed = (sr << 44) | ((ch - 1) << 41) | ((bps - 1) << 36) | total
struct.pack_into(">Q", si, 10, packed)
# Vorbis comment block
vendor = b"CuBit-FLAC"
comments = [b"TITLE=Veridis Quo", b"ARTIST=Daft Punk", b"ALBUM=Discovery"]
vc = struct.pack("<I", len(vendor)) + vendor + struct.pack("<I", len(comments))
for c in comments:
    vc += struct.pack("<I", len(c)) + c
# Audio frame: sync 0xFFF8, BS=1 (192), SR=9 (44100), Ch=1 (stereo indep), SS=4 (16-bit), sample0=0, crc8=0
# Two VERBATIM subframes: 0_000001_0 = 0x02 followed by 192 x 16-bit big-endian signed samples
frame = bytearray([0xFF, 0xF8, 0x19, 0x18, 0x00, 0x00])
frame.append(0x02) # Ch0 VERBATIM
for i in range(192):
    frame += struct.pack(">h", 1000 + i)
frame.append(0x02) # Ch1 VERBATIM
for i in range(192):
    frame += struct.pack(">h", -1000 - i)
frame += b"\x00\x00" # CRC16 placeholder
flac = (b"fLaC"
        + bytes([0x00]) + struct.pack(">I", len(si))[1:] + si
        + bytes([0x84]) + struct.pack(">I", len(vc))[1:] + vc
        + frame)
open(os.path.join(out, "golden.flac"), "wb").write(flac)

# 3. Golden MP3 (ID3v2.3 + MPEG-1 Layer III 192 kbps 44100 Hz Stereo frames)
def id3_frame(fid, text):
    payload = b"\x03" + text.encode("utf-8")
    return fid.encode("ascii") + struct.pack(">IH", len(payload), 0) + payload
id3_body = id3_frame("TIT2", "Genesis") + id3_frame("TPE1", "Justice") + id3_frame("TALB", "Cross")
sz = len(id3_body)
syncsafe = bytes([(sz >> 21) & 0x7F, (sz >> 14) & 0x7F, (sz >> 7) & 0x7F, sz & 0x7F])
id3 = b"ID3\x03\x00\x00" + syncsafe + id3_body
# MPEG-1 Layer III sync: 0xFF 0xFB (MPEG1 L3 no CRC), 0xB0 (192kbps, 44100Hz), 0x00 (Stereo)
mp3_frames = (b"\xFF\xFB\xB0\x00" + b"\x00" * 622) * 40
open(os.path.join(out, "golden.mp3"), "wb").write(id3 + mp3_frames)

# 4. Golden Ogg Vorbis (OggS page 0 = ID header, OggS page 1 = Comment header)
def ogg_page(payload, granule=0, seq=0):
    segs = []
    rem = len(payload)
    while rem >= 255:
        segs.append(255)
        rem -= 255
    segs.append(rem)
    hdr = b"OggS" + struct.pack("<BBqIIIB", 0, 0, granule, 1, seq, 0, len(segs)) + bytes(segs)
    return hdr + payload
vorbis_id = b"\x01vorbis" + struct.pack("<IBIiiiBB", 0, 2, 48000, 0, 192000, 0, 0xB8, 1)
vc_ogg = b"\x03vorbis" + struct.pack("<I", 5) + b"CuBit" + struct.pack("<I", 2)
for c in [b"TITLE=Nightcall", b"ARTIST=Kavinsky"]:
    vc_ogg += struct.pack("<I", len(c)) + c
vc_ogg += b"\x01"
open(os.path.join(out, "golden.ogg"), "wb").write(
    ogg_page(vorbis_id, granule=0, seq=0) + ogg_page(vc_ogg, granule=48000 * 258, seq=1)
)
PY

(cd "$root/kernel" && alr exec -- gprbuild -p -q -j8 -P "$here/audio_codecs_tests.gpr")
cd "$here"
build/audio_codecs_tests
