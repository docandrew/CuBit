#!/usr/bin/env bash
# Hosted golden-image, EXIF APP1, hostile/truncated fuzz, PNG round-trip, and
# decode benchmark tests for userspace/lib/image (APP-010.6).
set -euo pipefail
here="$(cd "$(dirname "$0")" && pwd)"
root="$(cd "$here/../.." && pwd)"
mkdir -p "$here/build/source"

cp "$root/userspace/runtime/gnat/cubit.ads" "$here/build/source/cubit.ads"

python3 - "$here/build" <<'PY'
import os, sys
from PIL import Image
from PIL.TiffImagePlugin import IFDRational

out = sys.argv[1]

# 1. PNG RGBA (160x100) with opaque crimson top-left & semi-transparent teal bottom-right
im = Image.new("RGBA", (160, 100), (220, 40, 60, 255))
for y in range(50, 100):
    for x in range(80, 160):
        im.putpixel((x, y), (30, 160, 180, 128))
im.save(os.path.join(out, "golden_rgba.png"))

# 2. PNG Indexed Palette (96x64)
im.resize((96, 64)).convert("P", palette=Image.ADAPTIVE, colors=16).save(
    os.path.join(out, "golden_indexed.png")
)

# 3. PNG Grayscale (64x64)
Image.new("L", (64, 64), 0x20).save(os.path.join(out, "golden_gray.png"))

# 4. Baseline JPEG 4:2:0 (320x200) with full EXIF APP1 (IFD0 + ExifIFD)
jpg = Image.new("RGB", (320, 200), (220, 40, 60))
for y in range(100, 200):
    for x in range(160, 320):
        jpg.putpixel((x, y), (34, 120, 200))
exif = Image.Exif()
exif[0x010F] = "FUJIFILM"
exif[0x0110] = "X-T5"
exif[0x0112] = 1
exif[0x0132] = "2026:10:14 07:18:00"
# Populate ExifIFD sub-tags
sub = exif.get_ifd(0x8769)
sub[0x829A] = IFDRational(1, 250)      # ExposureTime 1/250 s
sub[0x829D] = IFDRational(56, 10)      # FNumber f/5.6
sub[0x8827] = 160                      # ISO
sub[0x9003] = "2026:10:14 07:18:00"
sub[0x920A] = IFDRational(24, 1)       # FocalLength 24 mm
sub[0xA434] = "XF 16-55mm f/2.8"
jpg.save(os.path.join(out, "golden_exif.jpg"), format="JPEG", quality=92, subsampling=2, exif=exif)

# 5. BMP 24-bit (120x80)
bmp = Image.new("RGB", (120, 80), (220, 40, 60))
bmp.save(os.path.join(out, "golden_24.bmp"), format="BMP")

# 6. PPM P6 (80x60)
with open(os.path.join(out, "golden.ppm"), "wb") as f:
    f.write(b"P6\n80 60\n255\n")
    f.write(bytes([0x28, 0x50, 0x8C]) * (80 * 60))
PY

(cd "$root/kernel" && alr exec -- gprbuild -p -q -j8 -P "$here/image_codecs_tests.gpr")
cd "$here"
build/image_codecs_tests

# Verify our Ada-encoded PNG is independently valid in Pillow!
python3 - "$here/build/roundtrip_out.png" <<'PY'
import sys
from PIL import Image
from PIL.TiffImagePlugin import IFDRational
im = Image.open(sys.argv[1])
assert im.size == (160, 100) and im.mode == "RGBA", (im.size, im.mode)
assert im.getpixel((10, 10)) == (220, 40, 60, 255)
assert im.getpixel((130, 80)) == (30, 160, 180, 128)
print("  [PASS] Pillow independently verified Ada-encoded PNG (160x100 RGBA exact)")
PY
