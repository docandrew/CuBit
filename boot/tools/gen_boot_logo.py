#!/usr/bin/env python3
"""Render CuBit's vector teal/lavender cube logo (assets/desktop-icons/svg/cubit.svg)
into a compact Pure Ada package (boot/src/boot_logo.ads) for cubit-boot.
Each pixel is stored as Unsigned_32: 0xAARRGGBB (straight alpha), composited
over the GOP framebuffer via CuBit's Client_Glyph_Blend.Mix.
"""

from __future__ import annotations

import subprocess
import sys
import tempfile
from pathlib import Path
from PIL import Image


def render_svg_argb(svg_path: Path, size: int) -> list[int]:
    with tempfile.NamedTemporaryFile(suffix=".png", delete=False) as tmp:
        png_path = Path(tmp.name)
    try:
        subprocess.run(
            ["rsvg-convert", "-w", str(size), "-h", str(size), str(svg_path), "-o", str(png_path)],
            check=True,
        )
        img = Image.open(png_path).convert("RGBA")
        pixels: list[int] = []
        for r, g, b, a in img.getdata():
            pixels.append((a << 24) | (r << 16) | (g << 8) | b)
        return pixels
    finally:
        png_path.unlink(missing_ok=True)


def emit_array(name: str, pixels: list[int]) -> list[str]:
    lines = [f"   {name} : constant Pixel_Array (0 .. {len(pixels) - 1}) := ["]
    chunk = 8
    for i in range(0, len(pixels), chunk):
        part = ", ".join(f"16#{p:08X}#" for p in pixels[i : i + chunk])
        comma = "," if i + chunk < len(pixels) else ""
        lines.append(f"      {part}{comma}")
    lines.append("   ];")
    return lines


def main() -> None:
    if len(sys.argv) < 3:
        sys.exit("Usage: gen_boot_logo.py <cubit.svg> <out_boot_logo.ads>")
    svg_path = Path(sys.argv[1])
    out_path = Path(sys.argv[2])

    hero_size = 72
    icon_size = 22
    hero_px = render_svg_argb(svg_path, hero_size)
    icon_px = render_svg_argb(svg_path, icon_size)

    lines: list[str] = [
        "------------------------------------------------------------------------------",
        "--  CuBit UEFI Bootloader (cubit-boot)",
        "--  Auto-generated from assets/desktop-icons/svg/cubit.svg by",
        "--  boot/tools/gen_boot_logo.py. Pure ARGB (0xAARRGGBB) logo bitmaps.",
        "------------------------------------------------------------------------------",
        "pragma Ada_2022;",
        "with Interfaces;",
        "",
        "package Boot_Logo with Pure is",
        "",
        "   subtype Pixel is Interfaces.Unsigned_32;",
        "   type Pixel_Array is array (Natural range <>) of Pixel;",
        "",
        f"   Hero_Size : constant Natural := {hero_size};",
        f"   Icon_Size : constant Natural := {icon_size};",
        "",
    ]
    lines.extend(emit_array("Hero_Pixels", hero_px))
    lines.append("")
    lines.extend(emit_array("Icon_Pixels", icon_px))
    lines.extend(["", "end Boot_Logo;", ""])

    out_path.write_text("\n".join(lines), encoding="ascii")
    print(
        f"Generated {out_path}: Hero {hero_size}x{hero_size} + Icon {icon_size}x{icon_size} "
        f"({(len(hero_px) + len(icon_px)) * 4:,} bytes)"
    )


if __name__ == "__main__":
    main()
