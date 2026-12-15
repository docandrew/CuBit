#!/usr/bin/env python3
"""Generate CuBit's calm architectural Precision Workstation wallpapers.

Produces opaque 1920x1080 RGB PNGs designed to sit quietly behind Machined
Alloy windows without high-contrast visual vibration:
  - alloy-blueprint.png    : Deep drafting slate with studio light & ghost monolith
  - anodized-obsidian.png  : Dark milled titanium with quiet teal contour planes
  - drafting-mist.png      : Daylight architectural silver-slate tonal geometry
"""
import math
from pathlib import Path
from PIL import Image, ImageDraw

OUT_DIR = Path(__file__).resolve().parent
W, H = 1920, 1080


def blend_rgb(fg, bg, alpha):
    inv = 255 - alpha
    return (
        (fg[0] * alpha + bg[0] * inv + 127) // 255,
        (fg[1] * alpha + bg[1] * inv + 127) // 255,
        (fg[2] * alpha + bg[2] * inv + 127) // 255,
    )


def make_gradient_base(top_c, bot_c, glow_c, gx_f, gy_f, glow_strength, glow_tightness):
    img = Image.new("RGB", (W, H))
    px = img.load()
    # Precompute 1D vertical lerp + gentle deterministic 2x2 Bayer dither to eliminate 8-bit banding
    bayer = ((0, 2), (3, 1))
    for y in range(H):
        t = y / (H - 1)
        br = top_c[0] + (bot_c[0] - top_c[0]) * t
        bg = top_c[1] + (bot_c[1] - top_c[1]) * t
        bb = top_c[2] + (bot_c[2] - top_c[2]) * t
        dy = (y - H * gy_f) / H
        dy2 = dy * dy
        by = bayer[y & 1]
        for x in range(W):
            dx = (x - W * gx_f) / W
            g = math.exp(-(dx * dx + dy2) * glow_tightness) * glow_strength
            d = (by[x & 1] - 1.5) * 0.35
            r = int(max(0, min(255, br + (glow_c[0] - br) * g + d)))
            gr = int(max(0, min(255, bg + (glow_c[1] - bg) * g + d)))
            b = int(max(0, min(255, bb + (glow_c[2] - bb) * g + d)))
            px[x, y] = (r, gr, b)
    return img


def draw_iso_cube(overlay_draw, cx, cy, s, top_rgba, left_rgba, right_rgba, edge_rgba):
    dx = int(round(s * 0.8660254))
    dy = int(round(s * 0.5))
    p_top = (cx, cy - s)
    p_tr = (cx + dx, cy - dy)
    p_br = (cx + dx, cy + dy)
    p_bot = (cx, cy + s)
    p_bl = (cx - dx, cy + dy)
    p_tl = (cx - dx, cy - dy)
    p_mid = (cx, cy)
    overlay_draw.polygon([p_top, p_tr, p_mid, p_tl], fill=top_rgba)
    overlay_draw.polygon([p_tl, p_mid, p_bot, p_bl], fill=left_rgba)
    overlay_draw.polygon([p_tr, p_br, p_bot, p_mid], fill=right_rgba)
    if edge_rgba[3] > 0:
        overlay_draw.line([p_top, p_tr, p_br, p_bot, p_bl, p_tl, p_top], fill=edge_rgba, width=1)
        overlay_draw.line([p_tl, p_mid, p_tr], fill=edge_rgba, width=1)
        overlay_draw.line([p_mid, p_bot], fill=edge_rgba, width=1)


def generate_alloy_blueprint():
    img = make_gradient_base(
        top_c=(45, 62, 76),
        bot_c=(24, 35, 45),
        glow_c=(74, 102, 122),
        gx_f=0.24, gy_f=0.18,
        glow_strength=0.22, glow_tightness=3.6,
    )
    overlay = Image.new("RGBA", (W, H), (0, 0, 0, 0))
    od = ImageDraw.Draw(overlay)

    # Whisper-quiet architectural drafting registration crosses every 80px
    cross_col = (110, 142, 166, 30)
    for y in range(40, H, 80):
        for x in range(40, W, 80):
            od.line([(x - 3, y), (x + 3, y)], fill=cross_col, width=1)
            od.line([(x, y - 3), (x, y + 3)], fill=cross_col, width=1)

    # Subtle architectural construction lines passing near monolith
    od.line([(0, int(H * 0.72)), (W, int(H * 0.24))], fill=(120, 165, 185, 14), width=1)
    od.line([(int(W * 0.62), 0), (int(W * 0.94), H)], fill=(120, 165, 185, 12), width=1)

    # Secondary ghost cube behind
    draw_iso_cube(
        od, int(W * 0.70), int(H * 0.44), 155,
        top_rgba=(215, 232, 240, 11),
        left_rgba=(42, 130, 152, 9),
        right_rgba=(10, 16, 22, 16),
        edge_rgba=(150, 188, 206, 22),
    )
    # Primary CuBit architectural monolith
    draw_iso_cube(
        od, int(W * 0.79), int(H * 0.57), 245,
        top_rgba=(215, 235, 245, 20),
        left_rgba=(36, 124, 146, 18),
        right_rgba=(8, 14, 20, 28),
        edge_rgba=(165, 204, 222, 38),
    )

    out = Image.alpha_composite(img.convert("RGBA"), overlay).convert("RGB")
    out.save(OUT_DIR / "alloy-blueprint.png", optimize=True)
    print("Wrote alloy-blueprint.png")


def generate_anodized_obsidian():
    img = make_gradient_base(
        top_c=(26, 35, 44),
        bot_c=(12, 17, 22),
        glow_c=(44, 66, 82),
        gx_f=0.72, gy_f=0.22,
        glow_strength=0.24, glow_tightness=3.2,
    )
    overlay = Image.new("RGBA", (W, H), (0, 0, 0, 0))
    od = ImageDraw.Draw(overlay)

    # Diagonal machined titanium light planes
    od.polygon([(0, H), (int(W * 0.56), 0), (int(W * 0.88), 0), (int(W * 0.32), H)],
               fill=(78, 120, 142, 10))
    od.polygon([(int(W * 0.45), H), (W, int(H * 0.12)), (W, H)],
               fill=(8, 12, 16, 32))
    # Precision diagonal contour hairlines
    for offset, alpha in [(0, 26), (18, 16), (36, 10)]:
        od.line([(int(W * 0.30) + offset, H), (int(W * 0.86) + offset, 0)],
                fill=(92, 176, 198, alpha), width=1)

    # Whisper-quiet dot grid every 64px
    dot_col = (90, 120, 138, 22)
    for y in range(32, H, 64):
        for x in range(32, W, 64):
            od.point((x, y), fill=dot_col)

    out = Image.alpha_composite(img.convert("RGBA"), overlay).convert("RGB")
    out.save(OUT_DIR / "anodized-obsidian.png", optimize=True)
    print("Wrote anodized-obsidian.png")


def generate_drafting_mist():
    img = make_gradient_base(
        top_c=(158, 172, 182),
        bot_c=(104, 120, 133),
        glow_c=(206, 216, 224),
        gx_f=0.28, gy_f=0.16,
        glow_strength=0.34, glow_tightness=2.8,
    )
    overlay = Image.new("RGBA", (W, H), (0, 0, 0, 0))
    od = ImageDraw.Draw(overlay)

    # Soft layered architectural mist planes
    od.polygon([(0, int(H * 0.62)), (int(W * 0.58), int(H * 0.34)), (W, int(H * 0.54)), (W, H), (0, H)],
               fill=(68, 84, 98, 26))
    od.polygon([(0, int(H * 0.78)), (int(W * 0.44), int(H * 0.56)), (W, int(H * 0.72)), (W, H), (0, H)],
               fill=(48, 62, 74, 24))

    # Subtle drafting cross grid
    cross_col = (240, 246, 250, 34)
    for y in range(40, H, 80):
        for x in range(40, W, 80):
            od.line([(x - 3, y), (x + 3, y)], fill=cross_col, width=1)
            od.line([(x, y - 3), (x, y + 3)], fill=cross_col, width=1)

    # Soft translucent monolith
    draw_iso_cube(
        od, int(W * 0.78), int(H * 0.54), 220,
        top_rgba=(255, 255, 255, 28),
        left_rgba=(34, 116, 136, 16),
        right_rgba=(32, 46, 58, 22),
        edge_rgba=(245, 250, 255, 44),
    )

    out = Image.alpha_composite(img.convert("RGBA"), overlay).convert("RGB")
    out.save(OUT_DIR / "drafting-mist.png", optimize=True)
    print("Wrote drafting-mist.png")


if __name__ == "__main__":
    generate_alloy_blueprint()
    generate_anodized_obsidian()
    generate_drafting_mist()
