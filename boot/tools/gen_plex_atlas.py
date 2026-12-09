#!/usr/bin/env python3
"""Pre-bake anti-aliased 8-bit alpha glyph atlases from CuBit's IBM Plex Sans
TrueType fonts into a Pure Ada specification (boot/src/boot_plex_font.ads) for
cubit-boot — zero TrueType parser, zero Rust runtime, zero heap at boot.
"""

from __future__ import annotations

import os
import sys
from pathlib import Path
from PIL import Image, ImageDraw, ImageFont

ASCII_FIRST = 32
ASCII_LAST = 126


def bake_face(ttf_path: str, px_size: int) -> tuple[int, int, list[dict], bytearray]:
    font = ImageFont.truetype(ttf_path, px_size)
    ascent, descent = font.getmetrics()
    line_height = ascent + descent

    pool = bytearray()
    glyphs: list[dict] = []

    for code in range(ASCII_FIRST, ASCII_LAST + 1):
        ch = chr(code)
        advance = max(1, int(round(font.getlength(ch))))
        bbox = font.getbbox(ch, anchor="ls")  # (left, top, right, bottom) relative to baseline
        if bbox is None or ch == " ":
            glyphs.append(
                {
                    "offset": 0,
                    "width": 0,
                    "height": 0,
                    "bearing_x": 0,
                    "bearing_y": 0,
                    "advance": advance,
                }
            )
            continue

        left, top, right, bottom = bbox
        gw = max(0, right - left)
        gh = max(0, bottom - top)
        if gw == 0 or gh == 0:
            glyphs.append(
                {
                    "offset": 0,
                    "width": 0,
                    "height": 0,
                    "bearing_x": 0,
                    "bearing_y": 0,
                    "advance": advance,
                }
            )
            continue

        # Render glyph cleanly into an 8-bit grayscale mask
        img = Image.new("L", (gw + 4, gh + 4), 0)
        draw = ImageDraw.Draw(img)
        draw.text((2 - left, 2 - top), ch, fill=255, font=font, anchor="ls")
        cropped = img.crop((2, 2, 2 + gw, 2 + gh))
        data = cropped.tobytes()

        offset = len(pool)
        pool.extend(data)
        glyphs.append(
            {
                "offset": offset,
                "width": gw,
                "height": gh,
                "bearing_x": left,
                "bearing_y": ascent + top,  # y offset from top of line box
                "advance": advance,
            }
        )

    return line_height, ascent, glyphs, pool


def format_bytes_ada(name: str, data: bytearray) -> list[str]:
    lines = [f"   {name} : constant Alpha_Array (0 .. {len(data) - 1}) := ["]
    chunk = 16
    for i in range(0, len(data), chunk):
        part = ", ".join(str(b) for b in data[i : i + chunk])
        comma = "," if i + chunk < len(data) else ""
        lines.append(f"      {part}{comma}")
    lines.append("   ];")
    return lines


def format_glyphs_ada(name: str, glyphs: list[dict]) -> list[str]:
    lines = [f"   {name} : constant Glyph_Table := ["]
    for idx, g in enumerate(glyphs):
        code = ASCII_FIRST + idx
        comma = "," if idx + 1 < len(glyphs) else ""
        ch_desc = chr(code) if code != 92 else "backslash"
        lines.append(
            f"      {code:3d} => ({g['offset']:5d}, {g['width']:2d}, {g['height']:2d}, "
            f"{g['bearing_x']:3d}, {g['bearing_y']:3d}, {g['advance']:2d}){comma}  --  '{ch_desc}'"
        )
    lines.append("   ];")
    return lines


def main() -> None:
    sans_path = os.environ.get("IBM_PLEX_SANS_FONT")
    semibold_path = os.environ.get("IBM_PLEX_SANS_SEMIBOLD_FONT")
    if not sans_path or not semibold_path:
        sys.exit("ERROR: run inside nix develop (IBM_PLEX_SANS_FONT / IBM_PLEX_SANS_SEMIBOLD_FONT required)")

    out_path = Path(sys.argv[1]) if len(sys.argv) > 1 else Path("boot/src/boot_plex_font.ads")

    reg_lh, reg_asc, reg_glyphs, reg_pool = bake_face(sans_path, 15)
    bold_lh, bold_asc, bold_glyphs, bold_pool = bake_face(semibold_path, 17)
    sm_lh, sm_asc, sm_glyphs, sm_pool = bake_face(sans_path, 13)

    lines: list[str] = [
        "------------------------------------------------------------------------------",
        "--  CuBit UEFI Bootloader (cubit-boot)",
        "--  Auto-generated anti-aliased IBM Plex Sans glyph atlases (SIL OFL 1.1).",
        "--  Generated from CuBit's bundled IBM Plex Sans Regular & SemiBold fonts",
        "--  by boot/tools/gen_plex_atlas.py. Pure, zero-heap, alpha-blended via",
        "--  CuBit's Client_Glyph_Blend + Glyph_Gamma.",
        "------------------------------------------------------------------------------",
        "pragma Ada_2022;",
        "with Interfaces;",
        "",
        "package Boot_Plex_Font with Pure is",
        "",
        "   subtype Byte is Interfaces.Unsigned_8;",
        "   type Alpha_Array is array (Natural range <>) of Byte;",
        "",
        "   type Face_Kind is (Regular_15, SemiBold_17, Small_13);",
        "",
        "   type Glyph_Metrics is record",
        "      Offset    : Natural;",
        "      Width     : Natural;",
        "      Height    : Natural;",
        "      Bearing_X : Integer;",
        "      Bearing_Y : Integer;",
        "      Advance   : Natural;",
        "   end record;",
        "",
        f"   subtype Glyph_Code is Natural range {ASCII_FIRST} .. {ASCII_LAST};",
        "   type Glyph_Table is array (Glyph_Code) of Glyph_Metrics;",
        "",
        f"   Regular_Line_Height  : constant Natural := {reg_lh};",
        f"   Regular_Ascent       : constant Natural := {reg_asc};",
        f"   SemiBold_Line_Height : constant Natural := {bold_lh};",
        f"   SemiBold_Ascent      : constant Natural := {bold_asc};",
        f"   Small_Line_Height    : constant Natural := {sm_lh};",
        f"   Small_Ascent         : constant Natural := {sm_asc};",
        "",
        "   function Line_Height (Face : Face_Kind) return Natural is",
        "     (case Face is",
        "         when Regular_15  => Regular_Line_Height,",
        "         when SemiBold_17 => SemiBold_Line_Height,",
        "         when Small_13    => Small_Line_Height);",
        "",
    ]

    lines.extend(format_glyphs_ada("Regular_Glyphs", reg_glyphs))
    lines.append("")
    lines.extend(format_bytes_ada("Regular_Pool", reg_pool))
    lines.append("")
    lines.extend(format_glyphs_ada("SemiBold_Glyphs", bold_glyphs))
    lines.append("")
    lines.extend(format_bytes_ada("SemiBold_Pool", bold_pool))
    lines.append("")
    lines.extend(format_glyphs_ada("Small_Glyphs", sm_glyphs))
    lines.append("")
    lines.extend(format_bytes_ada("Small_Pool", sm_pool))
    lines.append("")
    lines.extend(
        [
            "   function Glyph_Index (C : Character) return Glyph_Code is",
            "     (if Character'Pos (C) in Glyph_Code then Character'Pos (C) else 63);",
            "",
            "   function Metrics (Face : Face_Kind; C : Character) return Glyph_Metrics is",
            "     (case Face is",
            "         when Regular_15  => Regular_Glyphs (Glyph_Index (C)),",
            "         when SemiBold_17 => SemiBold_Glyphs (Glyph_Index (C)),",
            "         when Small_13    => Small_Glyphs (Glyph_Index (C)));",
            "",
            "   function Coverage (Face : Face_Kind; Index : Natural) return Byte is",
            "     (case Face is",
            "         when Regular_15  => Regular_Pool (Index),",
            "         when SemiBold_17 => SemiBold_Pool (Index),",
            "         when Small_13    => Small_Pool (Index));",
            "",
            "end Boot_Plex_Font;",
            "",
        ]
    )

    out_path.write_text("\n".join(lines), encoding="ascii")
    total_bytes = len(reg_pool) + len(bold_pool) + len(sm_pool)
    print(
        f"Generated {out_path}: Regular_15 ({len(reg_pool)} B) + SemiBold_17 ({len(bold_pool)} B) "
        f"+ Small_13 ({len(sm_pool)} B) = {total_bytes:,} bytes total alpha data"
    )


if __name__ == "__main__":
    main()
