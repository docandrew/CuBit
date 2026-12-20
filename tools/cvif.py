#!/usr/bin/env python3
"""CVIF v1 binary encoder/decoder & pack builder (docs/cvif.md).

Matches CuBit.CVIF.Codec bit-for-bit:
  - Kind 0: single-icon .cvif file
  - Kind 1: sorted, contiguous .cvif icon/symbol pack (up to 65,535 entries / 32 MiB)
"""
from __future__ import annotations

import struct
from pathlib import Path
from typing import Iterable, Sequence

MAGIC = b"CVIF"
VERSION = 1
KIND_SINGLE_ICON = 0
KIND_ICON_PACK = 1

FLAG_TINTABLE = 1

FILE_HEADER_BYTES = 12
PACK_ENTRY_BYTES = 48
PACK_NAME_MAX = 32
ICON_HEADER_BYTES = 8
CMD_HEADER_BYTES = 14

DESIGN_UNITS = 48
UNIT_SCALE = 8

MAX_COMMANDS = 64
MAX_VERTICES = 16
MAX_PATH_SEGMENTS = 32
MAX_ICON_SEGMENTS = 128
MAX_ICON_BYTES = 8192
MAX_PACK_ICONS = 65535
MAX_PACK_BYTES = 33_554_432

OP_CODES = {
    "Shape_Polygon": 0,
    "Shape_RRect": 1,
    "Shape_Circle": 2,
    "Shape_Polyline": 3,
    "Shape_Bezier_Fill": 4,
    "Shape_Bezier_Stroke": 5,
}

AXIS_CODES = {
    "s": 0, "Solid": 0,
    "v": 1, "Vertical": 1,
    "h": 2, "Horizontal": 2,
    "d": 3, "Diagonal": 3,
}

SEG_CODES = {
    "Line_To": 0, "Seg_Line_To": 0,
    "Quad_To": 1, "Seg_Quad_To": 1,
    "Cubic_To": 2, "Seg_Cubic_To": 2,
    "Move_To": 3, "Seg_Move_To": 3,
    "Close": 4, "Seg_Close": 4,
}


def parse_rgb(color: str | int) -> tuple[int, int, int]:
    if isinstance(color, int):
        return ((color >> 16) & 0xFF, (color >> 8) & 0xFF, color & 0xFF)
    h = color.lstrip("#")
    if len(h) != 6:
        raise ValueError(f"expected 6-digit hex color, got {color!r}")
    return (int(h[0:2], 16), int(h[2:4], 16), int(h[4:6], 16))


def fix_coord(v: float | int, already_fixed: bool = False) -> int:
    iv = int(round(v)) if already_fixed else int(round(v * UNIT_SCALE))
    if iv < -128 or iv > 512:
        raise ValueError(f"CVIF coord out of range [-128, 512]: {iv} (from {v})")
    return iv


def fix_radius(v: float | int, already_fixed: bool = False) -> int:
    iv = int(round(v)) if already_fixed else int(round(v * UNIT_SCALE))
    if iv < 0 or iv > 256:
        raise ValueError(f"CVIF radius out of range [0, 256]: {iv}")
    return iv


def fix_stroke(v: float | int, already_fixed: bool = False) -> int:
    iv = int(round(v)) if already_fixed else int(round(v * UNIT_SCALE))
    if iv < 0 or iv > 128:
        raise ValueError(f"CVIF stroke/silhouette out of range [0, 128]: {iv}")
    return iv


def encode_icon_record(
    commands: Sequence[dict],
    ink: str | int = 0x18222C,
    tintable: bool = False,
    already_fixed: bool = False,
) -> bytes:
    """Encode raw CVIF v1 Icon Record (8-byte header + commands)."""
    if len(commands) > MAX_COMMANDS:
        raise ValueError(f"too many CVIF commands: {len(commands)} > {MAX_COMMANDS}")

    ir, ig, ib = parse_rgb(ink)
    flags = FLAG_TINTABLE if tintable else 0
    out = bytearray(struct.pack("<HHBBBB", DESIGN_UNITS, len(commands), ir, ig, ib, flags))
    seg_total = 0

    for cmd in commands:
        kind = cmd["kind"]
        op = OP_CODES[kind]
        c0r, c0g, c0b = parse_rgb(cmd["c0"])
        c1r, c1g, c1b = parse_rgb(cmd.get("c1", cmd["c0"]))
        axis_raw = cmd.get("axis", "Solid")
        axis = 0 if (c0r, c0g, c0b) == (c1r, c1g, c1b) else AXIS_CODES[axis_raw]
        alpha = int(cmd.get("alpha", 255))
        if not (0 <= alpha <= 255):
            raise ValueError(f"alpha out of range: {alpha}")
        sil = fix_stroke(cmd.get("silhouette", 0), already_fixed)
        sw = fix_stroke(cmd.get("width", 0), already_fixed)

        if op in (0, 3):  # Polygon / Polyline
            pts = cmd["pts"]
            min_v = 3 if op == 0 else 2
            if not (min_v <= len(pts) <= MAX_VERTICES):
                raise ValueError(f"{kind} vertex count out of range: {len(pts)}")
            out.extend(
                struct.pack(
                    "<BBBBBBBBBBBBH",
                    op, axis, alpha, sil, sw, len(pts),
                    c0r, c0g, c0b, c1r, c1g, c1b, 0,
                )
            )
            for px, py in pts:
                out.extend(struct.pack("<hh", fix_coord(px, already_fixed), fix_coord(py, already_fixed)))

        elif op == 1:  # RRect
            x = fix_coord(cmd["x"], already_fixed)
            y = fix_coord(cmd["y"], already_fixed)
            w = fix_coord(cmd["w"], already_fixed)
            h = fix_coord(cmd["h"], already_fixed)
            r = fix_radius(cmd.get("r", 0), already_fixed)
            if w < 0 or h < 0 or x + w > 512 or y + h > 512:
                raise ValueError(f"RRect out of bounds: ({x}, {y}, {w}, {h})")
            out.extend(
                struct.pack(
                    "<BBBBBBBBBBBBH",
                    op, axis, alpha, sil, sw, 0,
                    c0r, c0g, c0b, c1r, c1g, c1b, 0,
                )
            )
            out.extend(struct.pack("<hhhhH", x, y, w, h, r))

        elif op == 2:  # Circle
            cx = fix_coord(cmd["x"], already_fixed)
            cy = fix_coord(cmd["y"], already_fixed)
            r = fix_radius(cmd["r"], already_fixed)
            out.extend(
                struct.pack(
                    "<BBBBBBBBBBBBH",
                    op, axis, alpha, sil, sw, 0,
                    c0r, c0g, c0b, c1r, c1g, c1b, 0,
                )
            )
            out.extend(struct.pack("<hhH", cx, cy, r))

        elif op in (4, 5):  # Bezier_Fill / Bezier_Stroke
            segs = cmd["segs"]
            if not (1 <= len(segs) <= MAX_PATH_SEGMENTS):
                raise ValueError(f"{kind} segment count out of range: {len(segs)}")
            seg_total += len(segs)
            if seg_total > MAX_ICON_SEGMENTS:
                raise ValueError(f"total segments exceed {MAX_ICON_SEGMENTS}")
            out.extend(
                struct.pack(
                    "<BBBBBBBBBBBBH",
                    op, axis, alpha, sil, sw, len(segs),
                    c0r, c0g, c0b, c1r, c1g, c1b, 0,
                )
            )
            out.extend(
                struct.pack(
                    "<hh",
                    fix_coord(cmd["x"], already_fixed),
                    fix_coord(cmd["y"], already_fixed),
                )
            )
            for seg in segs:
                sk = SEG_CODES[seg["kind"]]
                out.append(sk)
                if sk in (0, 3):  # Line_To / Move_To
                    out.extend(struct.pack("<hh", fix_coord(seg["x"], already_fixed), fix_coord(seg["y"], already_fixed)))
                elif sk == 1:  # Quad_To
                    out.extend(
                        struct.pack(
                            "<hhhh",
                            fix_coord(seg["cx1"], already_fixed),
                            fix_coord(seg["cy1"], already_fixed),
                            fix_coord(seg["x"], already_fixed),
                            fix_coord(seg["y"], already_fixed),
                        )
                    )
                elif sk == 2:  # Cubic_To
                    out.extend(
                        struct.pack(
                            "<hhhhhh",
                            fix_coord(seg["cx1"], already_fixed),
                            fix_coord(seg["cy1"], already_fixed),
                            fix_coord(seg["cx2"], already_fixed),
                            fix_coord(seg["cy2"], already_fixed),
                            fix_coord(seg["x"], already_fixed),
                            fix_coord(seg["y"], already_fixed),
                        )
                    )
                elif sk == 4:  # Close
                    pass

    if len(out) > MAX_ICON_BYTES:
        raise ValueError(f"encoded icon exceeds {MAX_ICON_BYTES} bytes: {len(out)}")
    return bytes(out)


def encode_single_icon(
    commands: Sequence[dict],
    ink: str | int = 0x18222C,
    tintable: bool = False,
    already_fixed: bool = False,
) -> bytes:
    """Encode a complete Kind = 0 standalone .cvif file."""
    rec = encode_icon_record(commands, ink=ink, tintable=tintable, already_fixed=already_fixed)
    hdr = struct.pack("<4sBBHHH", MAGIC, VERSION, KIND_SINGLE_ICON, 0, 1, 0)
    return hdr + rec


def extract_icon_record_from_single_file(data: bytes) -> tuple[bytes, bool]:
    """Validate a Kind = 0 standalone .cvif file and return (raw_record, tintable)."""
    if len(data) < FILE_HEADER_BYTES + ICON_HEADER_BYTES:
        raise ValueError("single .cvif file too small")
    magic, ver, kind, flags, count, res = struct.unpack_from("<4sBBHHH", data, 0)
    if magic != MAGIC or ver != VERSION or kind != KIND_SINGLE_ICON:
        raise ValueError(f"invalid CVIF single-icon header: {magic!r} v{ver} kind={kind}")
    if flags != 0 or count != 1 or res != 0:
        raise ValueError(f"invalid CVIF header fields: flags={flags} count={count} res={res}")
    rec = data[FILE_HEADER_BYTES:]
    if len(rec) > MAX_ICON_BYTES:
        raise ValueError(f"icon record too large: {len(rec)}")
    icon_flags = rec[7]
    if (icon_flags & ~FLAG_TINTABLE) != 0:
        raise ValueError(f"unknown icon flags: {icon_flags:#x}")
    return rec, bool(icon_flags & FLAG_TINTABLE)


def valid_pack_name(name: str) -> bool:
    if not (1 <= len(name) <= PACK_NAME_MAX):
        return False
    return all(c in "abcdefghijklmnopqrstuvwxyz0123456789_-." for c in name)


def build_pack(entries: Iterable[tuple[str, bytes, int, bool]]) -> bytes:
    """Build a Kind = 1 sorted, contiguous .cvif icon pack.

    Each entry is (name, raw_icon_record, codepoint, tintable).
    Entries are automatically sorted strictly ascending by NUL-padded name.
    """
    items = sorted(entries, key=lambda item: item[0].encode("ascii"))
    if not (1 <= len(items) <= MAX_PACK_ICONS):
        raise ValueError(f"pack icon count out of range: {len(items)}")

    seen = set()
    for name, rec, cp, _ in items:
        if not valid_pack_name(name):
            raise ValueError(f"invalid pack icon name: {name!r}")
        if name in seen:
            raise ValueError(f"duplicate pack icon name: {name!r}")
        seen.add(name)
        if not (ICON_HEADER_BYTES <= len(rec) <= MAX_ICON_BYTES):
            raise ValueError(f"{name}: record length {len(rec)} out of bounds")
        if cp != 0 and (cp > 0x10FFFF or 0xD800 <= cp <= 0xDFFF):
            raise ValueError(f"{name}: invalid Unicode codepoint {cp:#x}")

    data_start = FILE_HEADER_BYTES + len(items) * PACK_ENTRY_BYTES
    header = struct.pack("<4sBBHHH", MAGIC, VERSION, KIND_ICON_PACK, 0, len(items), 0)
    directory = bytearray()
    payload = bytearray()
    offset = data_start

    for name, rec, cp, tintable in items:
        name_bytes = name.encode("ascii").ljust(PACK_NAME_MAX, b"\x00")
        eflags = FLAG_TINTABLE if tintable else 0
        directory.extend(struct.pack("<32sIIII", name_bytes, cp, offset, len(rec), eflags))
        payload.extend(rec)
        offset += len(rec)

    total = header + directory + payload
    if len(total) > MAX_PACK_BYTES:
        raise ValueError(f"pack exceeds {MAX_PACK_BYTES} bytes: {len(total)}")
    return bytes(total)


def pack_from_directory(cvif_dir: Path, names: Sequence[str] | None = None) -> bytes:
    """Pack standalone <name>.cvif files from cvif_dir into a Kind = 1 pack."""
    if names is None:
        files = sorted(cvif_dir.glob("*.cvif"))
        pairs = [(p.stem, p) for p in files]
    else:
        pairs = [(name, cvif_dir / f"{name}.cvif") for name in names]

    entries = []
    for name, path in pairs:
        rec, tintable = extract_icon_record_from_single_file(path.read_bytes())
        entries.append((name, rec, 0, tintable))
    return build_pack(entries)
