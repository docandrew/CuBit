#!/usr/bin/env python3
"""Compare a page frame from CuBit with the Linux-hosted twin's
(tests/ladybird/page, WEB-006 phase d):
    compare.py CUBIT.png TWIN.png [--diff DIFF.png]
Both are the smoke's PNG files (frontend/tests/hub_smoke.cpp: 8-bit RGBA,
written by Ladybird's PNGWriter). The pass criterion, stated here and
printed with the result:
  - the same size;
  - a pixel differs when any channel differs by more than CHANNEL_TOLERANCE
    (of 255);
  - at most DIFFERING_PIXELS_ALLOWED of the pixels differ.
Both frames come from the same sources, compiler, flags and fonts, drawn by
Skia on the CPU, so they are expected to match exactly; the tolerance only
absorbs rounding that differs between the two systems' libm, not a
different layout (one shifted glyph run already exceeds it).
--diff writes a PNG of the differing pixels (red) over the CuBit frame,
dimmed. Exit status 0 on a pass, 1 on a fail, 2 on unreadable input."""
import struct
import sys
import zlib

CHANNEL_TOLERANCE = 16
DIFFERING_PIXELS_ALLOWED = 0.001
PNG_SIGNATURE = b"\x89PNG\r\n\x1a\n"
BIT_DEPTH = 8
CHANNELS_OF_COLOUR_TYPE = {2: 3, 6: 4}   # RGB, RGBA
FILTER_NONE, FILTER_SUB, FILTER_UP, FILTER_AVERAGE, FILTER_PAETH = range(5)
DIM_SHIFT = 2


def paeth(a, b, c):
    p = a + b - c
    pa, pb, pc = abs(p - a), abs(p - b), abs(p - c)
    if pa <= pb and pa <= pc:
        return a
    return b if pb <= pc else c


def read_png(path):
    """(width, height, rows of RGBA bytes)."""
    with open(path, "rb") as f:
        data = f.read()
    if not data.startswith(PNG_SIGNATURE):
        raise ValueError(f"{path}: not a PNG")
    at = len(PNG_SIGNATURE)
    idat = bytearray()
    width = height = channels = None
    while at < len(data):
        (length,) = struct.unpack(">I", data[at:at + 4])
        kind = data[at + 4:at + 8]
        body = data[at + 8:at + 8 + length]
        at += 12 + length
        if kind == b"IHDR":
            width, height, depth, colour, _, _, interlace = struct.unpack(">IIBBBBB", body)
            if depth != BIT_DEPTH or colour not in CHANNELS_OF_COLOUR_TYPE or interlace != 0:
                raise ValueError(f"{path}: only 8-bit RGB/RGBA, not interlaced (depth {depth}, colour {colour})")
            channels = CHANNELS_OF_COLOUR_TYPE[colour]
        elif kind == b"IDAT":
            idat += body
        elif kind == b"IEND":
            break
    if width is None:
        raise ValueError(f"{path}: no IHDR")
    raw = zlib.decompress(bytes(idat))
    stride = width * channels
    rows = []
    previous = bytearray(stride)
    at = 0
    for _ in range(height):
        kind = raw[at]
        line = bytearray(raw[at + 1:at + 1 + stride])
        at += 1 + stride
        for i in range(stride):
            left = line[i - channels] if i >= channels else 0
            up = previous[i]
            corner = previous[i - channels] if i >= channels else 0
            if kind == FILTER_SUB:
                line[i] = (line[i] + left) & 0xFF
            elif kind == FILTER_UP:
                line[i] = (line[i] + up) & 0xFF
            elif kind == FILTER_AVERAGE:
                line[i] = (line[i] + ((left + up) >> 1)) & 0xFF
            elif kind == FILTER_PAETH:
                line[i] = (line[i] + paeth(left, up, corner)) & 0xFF
            elif kind != FILTER_NONE:
                raise ValueError(f"{path}: unknown filter {kind}")
        previous = line
        if channels == 3:
            rgba = bytearray()
            for i in range(0, stride, 3):
                rgba += line[i:i + 3] + b"\xff"
            line = rgba
        rows.append(bytes(line))
    return width, height, rows


def write_png(path, width, height, rows):
    def chunk(kind, body):
        return struct.pack(">I", len(body)) + kind + body + struct.pack(">I", zlib.crc32(kind + body) & 0xFFFFFFFF)
    raw = b"".join(b"\x00" + row for row in rows)
    header = struct.pack(">IIBBBBB", width, height, BIT_DEPTH, 6, 0, 0, 0)
    with open(path, "wb") as f:
        f.write(PNG_SIGNATURE + chunk(b"IHDR", header) + chunk(b"IDAT", zlib.compress(raw, 6)) + chunk(b"IEND", b""))


def main(argv):
    diff_path = None
    if "--diff" in argv:
        i = argv.index("--diff")
        diff_path = argv[i + 1]
        argv = argv[:i] + argv[i + 2:]
    if len(argv) != 2:
        print(__doc__.split("\n")[2], file=sys.stderr)
        return 2
    try:
        cubit = read_png(argv[0])
        twin = read_png(argv[1])
    except (OSError, ValueError, zlib.error) as error:
        print(f"compare: {error}", file=sys.stderr)
        return 2
    criterion = (f"criterion: same size; a pixel differs when a channel differs by more than "
                 f"{CHANNEL_TOLERANCE}/255; at most {DIFFERING_PIXELS_ALLOWED:.1%} of pixels differ")
    if cubit[:2] != twin[:2]:
        print(f"COMPARE FAIL: CuBit {cubit[0]}x{cubit[1]}, twin {twin[0]}x{twin[1]}; {criterion}")
        return 1
    width, height = cubit[:2]
    exact = differing = 0
    largest = 0
    diff_rows = []
    for cubit_row, twin_row in zip(cubit[2], twin[2]):
        diff_row = bytearray()
        for x in range(width):
            a = cubit_row[4 * x:4 * x + 4]
            b = twin_row[4 * x:4 * x + 4]
            delta = max(abs(p - q) for p, q in zip(a, b))
            largest = max(largest, delta)
            exact += delta == 0
            differs = delta > CHANNEL_TOLERANCE
            differing += differs
            if diff_path:
                diff_row += b"\xff\x00\x00\xff" if differs else bytes((a[0] >> DIM_SHIFT, a[1] >> DIM_SHIFT, a[2] >> DIM_SHIFT, 0xFF))
        diff_rows.append(bytes(diff_row))
    total = width * height
    if diff_path:
        write_png(diff_path, width, height, diff_rows)
    passed = differing <= DIFFERING_PIXELS_ALLOWED * total
    print(f"COMPARE {'PASS' if passed else 'FAIL'}: {width}x{height}, {exact} of {total} pixels identical, "
          f"{differing} differ ({differing / total:.3%}), largest channel difference {largest}; {criterion}")
    return 0 if passed else 1


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
