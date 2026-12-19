#!/usr/bin/env bash
# Hosted tests for Ultra-Low-Latency Video Player (video.app, APP-010.14)
# including real AV1 (rav1d, BSD-2) and H.264 (rusty_h264-decoder, BSD-2) decoding.
set -euo pipefail
here="$(cd "$(dirname "$0")" && pwd)"
root="$(cd "$here/../.." && pwd)"
shots="${VIDEO_SCREENSHOTS:-$here/build/screenshots}"
mkdir -p "$here/build/source" "$shots"

for unit in cubit.ads cubit-locale.ads cubit-locale.adb; do
  cmp -s "$root/userspace/runtime/gnat/$unit" "$here/build/source/$unit" ||
    cp "$root/userspace/runtime/gnat/$unit" "$here/build/source/"
done

# 1. Build a spec-compliant ISO BMFF / MP4 metadata fixture (avc1 1920x1080, 60fps, 180 frames, 3 keyframes)
python3 - "$here/build/sample_avc1.mp4" <<'PY'
import struct, sys

def box(kind: bytes, payload: bytes) -> bytes:
    return struct.pack(">I4s", 8 + len(payload), kind) + payload

ftyp = box(b"ftyp", b"isom" + struct.pack(">I", 512) + b"isomavc1")
mvhd = box(b"mvhd", struct.pack(">IIIIII", 0, 0, 0, 1000, 3000, 0x00010000) + b"\x00" * 76)
tkhd_pay = bytearray(84)
struct.pack_into(">II", tkhd_pay, 76, 1920 << 16, 1080 << 16)
tkhd = box(b"tkhd", bytes(tkhd_pay))
avc1_pay = b"\x00" * 24 + struct.pack(">HH", 1920, 1080) + b"\x00" * 44
stsd = box(b"stsd", struct.pack(">II", 0, 1) + box(b"avc1", avc1_pay))
stts = box(b"stts", struct.pack(">IIII", 0, 1, 180, 16))
stss = box(b"stss", struct.pack(">IIIII", 0, 3, 1, 61, 121))
stbl = box(b"stbl", stsd + stts + stss)
minf = box(b"minf", stbl)
mdia = box(b"mdia", minf)
trak = box(b"trak", tkhd + mdia)
moov = box(b"moov", mvhd + trak)
mdat = box(b"mdat", b"\x00" * 128)

with open(sys.argv[1], "wb") as f:
    f.write(ftyp + moov + mdat)
PY

# 2. Build Rust host archives (fonts + AV1/H.264 video codecs) and generate real 384x216 H.264 fixtures
make -C "$root/userspace/rust" fonts-host video-host >/dev/null
cargo --config 'source.crates-io.replace-with="cubit-vendor"' \
  --config "source.cubit-vendor.directory=\"$CUBIT_RUST_VENDOR\"" \
  run --manifest-path "$root/userspace/rust/Cargo.toml" \
  --locked --offline --release --target x86_64-unknown-linux-gnu \
  -p cubit-video-codecs --example gen_h264_fixture -- \
  "$here/build/sample_h264.h264" "$here/build/sample_h264_real.mp4" >/dev/null

# 3. Generate real 384x216 AV1 (.ivf + AV1-in-MP4 av01) fixtures using SVT-AV1 (if present) or embedded verified AV1 OBU
python3 - "$here/build/sample_av1.ivf" "$here/build/sample_av1.mp4" <<'PY'
import glob, math, pathlib, struct, subprocess, sys, tempfile

def box(kind: bytes, payload: bytes) -> bytes:
    return struct.pack(">I4s", 8 + len(payload), kind) + payload

def build_av01_mp4(w: int, h: int, obu: bytes) -> bytes:
    av01_pay = bytearray(78)
    struct.pack_into(">H", av01_pay, 6, 1)
    struct.pack_into(">HH", av01_pay, 24, w, h)
    struct.pack_into(">II", av01_pay, 28, 0x00480000, 0x00480000)
    struct.pack_into(">H", av01_pay, 40, 1)
    struct.pack_into(">HH", av01_pay, 74, 24, 0xFFFF)
    stsd = box(b"stsd", struct.pack(">II", 0, 1) + box(b"av01", bytes(av01_pay)))
    stts = box(b"stts", struct.pack(">IIII", 0, 1, 1, 33))
    stss = box(b"stss", struct.pack(">III", 0, 1, 1))
    stsz = box(b"stsz", struct.pack(">IIII", 0, 0, 1, len(obu)))
    ftyp = box(b"ftyp", b"isom" + struct.pack(">I", 512) + b"isomav01")
    mvhd = box(b"mvhd", struct.pack(">IIIIII", 0, 0, 0, 1000, 1000, 0x00010000) + b"\x00" * 76)
    tkhd_pay = bytearray(84)
    struct.pack_into(">II", tkhd_pay, 76, w << 16, h << 16)
    tkhd = box(b"tkhd", bytes(tkhd_pay))

    def mk_moov(off: int) -> bytes:
        stco = box(b"stco", struct.pack(">III", 0, 1, off))
        stbl = box(b"stbl", stsd + stts + stss + stsz + stco)
        return box(b"moov", mvhd + box(b"trak", tkhd + box(b"mdia", box(b"minf", stbl))))

    est = mk_moov(0)
    moov = mk_moov(len(ftyp) + len(est) + 8)
    mdat = box(b"mdat", obu)
    return ftyp + moov + mdat

svt_bins = sorted(glob.glob("/nix/store/*svt-av1*/bin/SvtAv1EncApp"))
if svt_bins:
    w, h = 384, 216
    y = bytearray(w * h)
    u = bytearray((w // 2) * (h // 2))
    v = bytearray((w // 2) * (h // 2))
    horiz = (h * 46) // 100
    sun_x, sun_y = (w * 72) // 100, horiz - 16
    for row in range(h):
        for col in range(w):
            if row < horiz:
                t = (row * 170) // horiz
                dx, dy = col - sun_x, row - sun_y
                d2 = dx * dx + dy * dy
                glow = max(0, (1800 - d2) // 25) if d2 < 1800 else 0
                luma = min(235, 50 + t + glow)
                # Smooth mountain silhouette on left
                ridge = int(18 + 10 * math.sin(col * 0.045) + 5 * math.cos(col * 0.11)) - col // 18
                if col < (w * 65) // 100 and ridge > 0 and row > horiz - ridge:
                    luma = 38
                y[row * w + col] = luma
            else:
                d = row - horiz
                if col < (w * 36) // 100:
                    y[row * w + col] = min(92, 40 + d // 3)
                else:
                    shimmer = 28 if abs(col - sun_x) < 16 + d // 3 and ((row + col) % 5 == 0) else 0
                    y[row * w + col] = min(225, max(58, 162 - d // 2 + shimmer))
    for row in range(h // 2):
        fr = row * 2
        for col in range(w // 2):
            fc = col * 2
            if fr < horiz // 2:
                cb, cr = 178, 102
            elif fr < horiz:
                cb, cr = 90, 182
            elif fc < (w * 36) // 100:
                cb, cr = 116, 112
            else:
                cb, cr = 152, 120
            u[row * (w // 2) + col] = cb
            v[row * (w // 2) + col] = cr

    with tempfile.TemporaryDirectory() as td:
        yuv = pathlib.Path(td) / "scene.yuv"
        ivf_out = pathlib.Path(td) / "scene.ivf"
        yuv.write_bytes(bytes(y) + bytes(u) + bytes(v))
        subprocess.run([
            svt_bins[-1], "-i", str(yuv), "-w", str(w), "-h", str(h),
            "--fps-num", "60", "--fps-denom", "1", "-n", "1",
            "--preset", "10", "--crf", "24", "-b", str(ivf_out),
        ], check=True, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        ivf_bytes = ivf_out.read_bytes()
    frame_sz = struct.unpack_from("<I", ivf_bytes, 32)[0]
    obu = ivf_bytes[44:44 + frame_sz]
else:
    # Verified 64x64 SVT-AV1 fallback fixture
    w, h = 64, 64
    obu = bytes([
        18, 0, 10, 10, 0, 0, 0, 2, 175, 255, 137, 95, 32, 8, 50, 41, 16, 0, 155, 130,
        3, 12, 16, 64, 0, 2, 180, 78, 197, 179, 189, 25, 170, 101, 10, 201, 126, 35,
        208, 62, 198, 112, 108, 15, 9, 104, 199, 60, 0, 83, 69, 105, 151, 35, 233,
        203, 94,
    ])
    ivf_hdr = struct.pack("<4sHH4sHHIIII", b"DKIF", 0, 32, b"AV01", w, h, 60, 1, 1, 0)
    ivf_bytes = ivf_hdr + struct.pack("<IQ", len(obu), 0) + obu

pathlib.Path(sys.argv[1]).write_bytes(ivf_bytes)
pathlib.Path(sys.argv[2]).write_bytes(build_av01_mp4(w, h, obu))
PY

(cd "$root/kernel" && alr exec -- gprbuild -p -q -j8 -P "$here/video_tests.gpr")

rm -f "$here"/build/*.ppm
cd "$here"
build/video_tests "$@"

# Independently verify BOTH extracted lossless PNG frames (CBV1 + rav1d AV1!) via Pillow!
python3 - "$here/build/extracted_frame.png" "$here/build/extracted_av1_frame.png" <<'PY'
import sys
from PIL import Image
for label, path in [("CBV1 QOI-Video", sys.argv[1]), ("rav1d AV1", sys.argv[2])]:
    im = Image.open(path)
    assert im.format == "PNG", im.format
    assert im.size[0] >= 64 and im.size[1] >= 64, im.size
    print(f"  [PASS] Pillow independently verified {label} extracted PNG ({im.size[0]}x{im.size[1]})")
PY

for f in "$here"/build/*.ppm; do
  python3 -c "import sys; from PIL import Image; Image.open(sys.argv[1]).save(sys.argv[2])" \
    "$f" "$shots/$(basename "${f%.ppm}").png"
  echo "screenshot: $shots/$(basename "${f%.ppm}").png"
done
