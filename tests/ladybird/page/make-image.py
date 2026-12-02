#!/usr/bin/env python3
"""The headless page's image (tests/ladybird/page/pages/headless.html):
   make-image.py OUT.png
A 16x16 RGBA PNG, generated here (no fixture bytes are checked in): a
diagonal colour ramp with a checkerboard of transparency, so that decoding
(ImageDecoder), scaling and alpha blending all show in the frame."""
import struct
import sys
import zlib

SIZE = 16
CHECK = 4          # checker squares, in pixels
OPAQUE = 255
TRANSLUCENT = 96
MAXIMUM = 255


def chunk(kind, data):
    body = kind + data
    return struct.pack(">I", len(data)) + body + struct.pack(">I", zlib.crc32(body) & 0xFFFFFFFF)


def main(out):
    rows = bytearray()
    for y in range(SIZE):
        rows.append(0)  # filter: none
        for x in range(SIZE):
            red = x * MAXIMUM // (SIZE - 1)
            green = y * MAXIMUM // (SIZE - 1)
            blue = MAXIMUM - (x + y) * MAXIMUM // (2 * (SIZE - 1))
            alpha = OPAQUE if (x // CHECK + y // CHECK) % 2 == 0 else TRANSLUCENT
            rows += bytes((red, green, blue, alpha))
    bit_depth, colour_type_rgba = 8, 6
    header = struct.pack(">IIBBBBB", SIZE, SIZE, bit_depth, colour_type_rgba, 0, 0, 0)
    png = b"\x89PNG\r\n\x1a\n" + chunk(b"IHDR", header) + chunk(b"IDAT", zlib.compress(bytes(rows), 9)) + chunk(b"IEND", b"")
    with open(out, "wb") as f:
        f.write(png)


if __name__ == "__main__":
    main(sys.argv[1])
