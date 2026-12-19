#!/usr/bin/env python3
"""CuBit Precision Workstation desktop icons (CVIF + SVG + PNG source).

Every icon is authored once in CuBit's lightweight, script-free CVIF geometry
IR (bounded polygons <= 16 vertices, rounded rectangles, circles, polylines,
solid or 2-stop linear gradients, and a deep-slate silhouette underlay).

Design grammar:
  - Unified 2:1 CAD isometric (26.57 deg) for 3D volumetric hardware/objects
  - Clean front-elevation machined slabs (uniform bottom extrusion + top
    specular bevel) for planar instruments and glyphs
  - Silhouette underlay strictly behind fills (#18222C); internal 3D ridges
    use clean tonal facet contrast and razor top-left specular highlights
  - Harmonized with CuBit Machined Alloy Light and Dark palettes

Outputs:
  1. assets/desktop-icons/svg/<name>.svg              (plain zero-script SVG)
  2. assets/desktop-icons/png/<name>-{16..64}.png     (atlas PNG exports)
  3. userspace/lib/ui/cubit-ui-desktop_vector_icons.ads (native Ada CVIF IR)

Run from the repository root inside nix develop:
  python3 assets/desktop-icons/make.py
  python3 tools/generate_desktop_icons.py
"""
import math
from pathlib import Path
import subprocess

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
SIZES = (16, 24, 32, 48, 64)
VIEW = 48
INK = "#18222C"
UNIT_SCALE = 8  # 1/8-unit fixed-point for CVIF Ada export

# Precision Workstation Palette: (light, mid, dark, deep)
PAL = {
    "alloy":   ("#F6F8FA", "#D2DAE2", "#97A5B4", "#5B6A7A"),
    "slate":   ("#596878", "#374350", "#222B34", "#141A20"),
    "teal":    ("#7CE2EF", "#2693A8", "#18687A", "#0F4552"),
    "violet":  ("#C6B0FF", "#805CE6", "#5638B5", "#38227C"),
    "brass":   ("#FFE294", "#E2A236", "#B67617", "#7D4E0B"),
    "emerald": ("#7EE3AF", "#2EA06C", "#1D734B", "#124B31"),
    "crimson": ("#FF9B8F", "#D24B3F", "#9D2B22", "#681913"),
    "paper":   ("#FFFFFF", "#EDF2F7", "#C6D0DC", "#8B99AA"),
    "cobalt":  ("#8EC5FF", "#3A82D6", "#235BA1", "#163B6B"),
}


def iso(x, y, z, ox=24.0, oy=24.0, s=1.0):
    """Exact 2:1 CAD isometric projection (atan(0.5) = 26.57 deg)."""
    return (ox + (x - y) * 0.8944 * s, oy + (x + y) * 0.4472 * s - z * s)


def left_face(x0, y1, z0, u, v, ox=24.0, oy=24.0, s=1.0):
    return iso(x0 + u, y1, z0 + v, ox, oy, s)


def right_face(x1, y0, z0, u, v, ox=24.0, oy=24.0, s=1.0):
    return iso(x1, y0 + u, z0 + v, ox, oy, s)


def top_face(x0, y0, z1, u, v, ox=24.0, oy=24.0, s=1.0):
    return iso(x0 + u, y0 + v, z1, ox, oy, s)


def fix(val):
    return int(round(val * UNIT_SCALE))


def ada_hex(h):
    return "16#" + h.lstrip("#").upper() + "#"


class Icon:
    """CVIF Authoring Builder — records pure bounded geometric commands."""
    def __init__(self, name):
        self.name = name
        self.underlay = []
        self.layers = []
        # Unified CVIF command stream (every command carries optional Silhouette width)
        self.cvif = []

    def _add_cvif_poly(self, pts, c0, c1, gdir, alpha, sil_w):
        # Cap vertices cleanly at 16 (CVIF Max_Vertices)
        if len(pts) > 16:
            step = len(pts) / 16.0
            pts = [pts[int(k * step)] for k in range(16)]
        self.cvif.append(("Shape_Polygon", pts, 0, 0, 0, 0, 0, 0, c0, c1, gdir, alpha, sil_w))

    def poly(self, pts, c0, c1=None, grad_dir="v", alpha=255, silhouette=True, sil_w=2.4):
        c1 = c1 or c0
        if silhouette:
            self.underlay.append(("poly", pts, sil_w))
        self.layers.append(("poly", pts, c0, c1, grad_dir, alpha))
        self._add_cvif_poly(pts, c0, c1, grad_dir, alpha, sil_w if silhouette else 0.0)

    def rrect(self, x, y, w, h, r, c0, c1=None, grad_dir="v", alpha=255, silhouette=True, sil_w=2.4):
        c1 = c1 or c0
        if silhouette:
            self.underlay.append(("rrect", (x, y, w, h, r), sil_w))
        self.layers.append(("rrect", (x, y, w, h, r), c0, c1, grad_dir, alpha))
        self.cvif.append(("Shape_RRect", [], x, y, w, h, r, 0, c0, c1, grad_dir, alpha, sil_w if silhouette else 0.0))

    def circle(self, cx, cy, r, c0, c1=None, grad_dir="d", alpha=255, silhouette=True, sil_w=2.4):
        c1 = c1 or c0
        if silhouette:
            self.underlay.append(("circle", (cx, cy, r), sil_w))
        self.layers.append(("circle", (cx, cy, r), c0, c1, grad_dir, alpha))
        self.cvif.append(("Shape_Circle", [], cx, cy, 0, 0, r, 0, c0, c1, grad_dir, alpha, sil_w if silhouette else 0.0))

    def line(self, pts, color, width=1.6, alpha=255, silhouette=False, sil_w=3.8):
        if silhouette:
            self.underlay.append(("line", pts, sil_w))
        self.layers.append(("line", pts, color, width, alpha))
        if len(pts) > 16:
            step = (len(pts) - 1) / 15.0
            pts = [pts[int(round(k * step))] for k in range(16)]
        self.cvif.append(("Shape_Polyline", pts, 0, 0, 0, 0, 0, width, color, color, "s", alpha, sil_w if silhouette else 0.0))

    def iso_box(self, x0, y0, z0, dx, dy, dz, top_c, left_c, right_c, ox=24.0, oy=24.0, s=1.0,
                silhouette=True, highlight=True, sil_w=2.5):
        """Exact 2:1 CAD isometric box: silhouette underlay ONLY around outer hull."""
        P = lambda x, y, z: iso(x, y, z, ox, oy, s)
        x1, y1, z1 = x0 + dx, y0 + dy, z0 + dz
        if silhouette:
            hull = [
                P(x0, y0, z1), P(x1, y0, z1), P(x1, y0, z0),
                P(x1, y1, z0), P(x0, y1, z0), P(x0, y1, z1),
            ]
            self.underlay.append(("poly", hull, sil_w))
            self._add_cvif_poly(hull, INK, INK, "s", 0, sil_w)
        self.poly([P(x0, y1, z0), P(x1, y1, z0), P(x1, y1, z1), P(x0, y1, z1)],
                  left_c[0], left_c[1], "v", silhouette=False)
        self.poly([P(x1, y0, z0), P(x1, y1, z0), P(x1, y1, z1), P(x1, y0, z1)],
                  right_c[0], right_c[1], "v", silhouette=False)
        self.poly([P(x0, y0, z1), P(x1, y0, z1), P(x1, y1, z1), P(x0, y1, z1)],
                  top_c[0], top_c[1], "d", silhouette=False)
        if highlight:
            self.line([P(x0, y1, z1), P(x0, y0, z1), P(x1, y0, z1)], "#FFFFFF", 1.15, alpha=165)
            self.line([P(x0, y1, z1), P(x1, y1, z1), P(x1, y0, z1)], "#FFFFFF", 0.9, alpha=95)
            self.line([P(x1, y1, z1), P(x1, y1, z0)], "#101820", 0.85, alpha=70)

    def machined_slab(self, x, y, w, h, r, fam, depth=2.4):
        c = PAL[fam]
        self.rrect(x, y + depth, w, h, r, c[2], c[3], "v", silhouette=True, sil_w=2.4)
        self.rrect(x, y, w, h, r, c[0], c[1], "v", silhouette=True, sil_w=2.2)
        self.line([(x + r, y + 1.1), (x + w - r, y + 1.1)], "#FFFFFF", 1.1, alpha=170)

    def svg(self):
        defs = []
        body = []
        gid = [0]

        def make_grad(c0, c1, grad_dir, alpha):
            if c0 == c1 and alpha == 255:
                return c0
            gid[0] += 1
            g = f"g{gid[0]}"
            if grad_dir == "h":
                x1, y1, x2, y2 = 0, 0, 1, 0
            elif grad_dir == "d":
                x1, y1, x2, y2 = 0, 0, 1, 1
            else:
                x1, y1, x2, y2 = 0, 0, 0, 1
            op = f' stop-opacity="{alpha / 255.0:.3f}"' if alpha < 255 else ""
            defs.append(
                f'<linearGradient id="{g}" x1="{x1}" y1="{y1}" x2="{x2}" y2="{y2}">'
                f'<stop offset="0" stop-color="{c0}"{op}/>'
                f'<stop offset="1" stop-color="{c1}"{op}/></linearGradient>'
            )
            return f"url(#{g})"

        def pstr(pts):
            return " ".join(f"{px:.2f},{py:.2f}" for px, py in pts)

        for cmd in self.underlay:
            kind = cmd[0]
            if kind == "poly":
                _, pts, w = cmd
                body.append(
                    f'<polygon points="{pstr(pts)}" fill="{INK}" stroke="{INK}" '
                    f'stroke-width="{w:.2f}" stroke-linejoin="round"/>'
                )
            elif kind == "rrect":
                _, (x, y, bw, bh, r), w = cmd
                body.append(
                    f'<rect x="{x:.2f}" y="{y:.2f}" width="{bw:.2f}" height="{bh:.2f}" '
                    f'rx="{r:.2f}" ry="{r:.2f}" fill="{INK}" stroke="{INK}" '
                    f'stroke-width="{w:.2f}" stroke-linejoin="round"/>'
                )
            elif kind == "circle":
                _, (cx, cy, r), w = cmd
                body.append(
                    f'<circle cx="{cx:.2f}" cy="{cy:.2f}" r="{r:.2f}" fill="{INK}" '
                    f'stroke="{INK}" stroke-width="{w:.2f}"/>'
                )
            elif kind == "line":
                _, pts, w = cmd
                body.append(
                    f'<polyline points="{pstr(pts)}" fill="none" stroke="{INK}" '
                    f'stroke-width="{w:.2f}" stroke-linecap="round" stroke-linejoin="round"/>'
                )

        for cmd in self.layers:
            kind = cmd[0]
            if kind == "poly":
                _, pts, c0, c1, gdir, alpha = cmd
                fill = make_grad(c0, c1, gdir, alpha)
                body.append(f'<polygon points="{pstr(pts)}" fill="{fill}"/>')
            elif kind == "rrect":
                _, (x, y, bw, bh, r), c0, c1, gdir, alpha = cmd
                fill = make_grad(c0, c1, gdir, alpha)
                body.append(
                    f'<rect x="{x:.2f}" y="{y:.2f}" width="{bw:.2f}" height="{bh:.2f}" '
                    f'rx="{r:.2f}" ry="{r:.2f}" fill="{fill}"/>'
                )
            elif kind == "circle":
                _, (cx, cy, r), c0, c1, gdir, alpha = cmd
                fill = make_grad(c0, c1, gdir, alpha)
                body.append(f'<circle cx="{cx:.2f}" cy="{cy:.2f}" r="{r:.2f}" fill="{fill}"/>')
            elif kind == "line":
                _, pts, color, w, alpha = cmd
                op = f' stroke-opacity="{alpha / 255.0:.3f}"' if alpha < 255 else ""
                body.append(
                    f'<polyline points="{pstr(pts)}" fill="none" stroke="{color}" '
                    f'stroke-width="{w:.2f}" stroke-linecap="round" stroke-linejoin="round"{op}/>'
                )

        return (
            f'<svg xmlns="http://www.w3.org/2000/svg" width="{VIEW}" height="{VIEW}" '
            f'viewBox="0 0 {VIEW} {VIEW}">\n<defs>{"".join(defs)}</defs>\n'
            + "\n".join(body) + "\n</svg>\n"
        )


# ---------------------------------------------------------------------------
# All 38 Precision Workstation Desktop Icons
# ---------------------------------------------------------------------------
def cubit_logo():
    """The OS logo: a faceted purple cube with a teal face and bold outlines."""
    i = Icon("cubit")
    v, t = PAL["violet"], PAL["teal"]
    P = lambda x, y, z: iso(x, y, z, 24, 24)
    i.iso_box(-11, -11, -9, 22, 22, 18, (v[0], v[1]), (v[1], v[2]), (t[0], t[2]),
              ox=24, oy=24, highlight=False, sil_w=3.4)
    # Subtle teal facet sheen on the right face
    RF = lambda u, vz: right_face(11, -11, -9, u, vz, 24, 24)
    i.poly([RF(3.5, 4.5), RF(18.5, 4.5), RF(18.5, 14.0), RF(3.5, 14.0)],
           t[0], t[1], "v", alpha=95, silhouette=False)
    # Top-back machined specular highlight
    i.line([P(-9.2, 9.2, 9), P(-9.2, -9.2, 9), P(9.2, -9.2, 9)], "#F2E8FF", 1.35, alpha=210)
    # Strong crisp internal Y-seam outlines separating the three faces
    seam = "#1A1230"
    i.line([P(-11, 11, 9), P(11, 11, 9), P(11, -11, 9)], seam, 1.65)
    i.line([P(11, 11, 9), P(11, 11, -9)], seam, 1.65)
    # Crisp outer perimeter reinforcement
    hull = [P(-11, -11, 9), P(11, -11, 9), P(11, -11, -9),
            P(11, 11, -9), P(-11, 11, -9), P(-11, 11, 9), P(-11, -11, 9)]
    i.line(hull, seam, 1.55)
    return i


def workbench():
    i = Icon("workbench")
    b, s = PAL["brass"], PAL["slate"]
    i.iso_box(-12, -10, -11, 24, 20, 4.5, (b[0], b[1]), (b[1], b[2]), (b[2], b[3]), ox=24, oy=25)
    i.iso_box(-10, -8, -6.5, 20, 5, 17, (s[0], s[1]), (s[1], s[2]), (s[2], s[3]), ox=24, oy=25)
    P = lambda u, v: left_face(-10, -3, -6.5, u, v, 24, 25)
    i.poly([P(1.5, 2), P(18.5, 2), P(18.5, 15), P(1.5, 15)], "#151D26", "#0E141B", "v", silhouette=False)
    rows = [(PAL["teal"][0], 3, 11), (PAL["brass"][0], 5, 15), (PAL["emerald"][0], 5, 13), (PAL["violet"][0], 3, 16)]
    for idx, (col, a, b_end) in enumerate(rows):
        vz = 12.8 - idx * 3.0
        i.line([P(a, vz), P(b_end, vz)], col, 1.8)
    return i


def console():
    i = Icon("console")
    s, a = PAL["slate"], PAL["alloy"]
    i.iso_box(-10, -10, -9, 20, 20, 18, (a[1], a[2]), (s[2], s[3]), (s[1], s[2]), ox=24, oy=24)
    P = lambda u, v: left_face(-10, 10, -9, u, v, 24, 24)
    i.poly([P(2, 2), P(18, 2), P(18, 16), P(2, 16)], "#11171D", "#0B1015", "v", silhouette=False)
    i.line([P(4.2, 12.8), P(8.8, 9.5), P(4.2, 6.2)], PAL["emerald"][0], 2.0)
    i.line([P(10.5, 5.8), P(15.8, 5.8)], PAL["teal"][0], 2.0)
    return i


def files():
    i = Icon("files")
    b, p = PAL["brass"], PAL["paper"]
    back = [(6, 11), (18, 11), (21, 15), (42, 15), (42, 39), (6, 39)]
    i.poly(back, b[2], b[3], "v", sil_w=2.5)
    i.rrect(10, 15.5, 28, 10, 1.5, p[0], p[1], "v", silhouette=False)
    i.line([(13, 18.5), (27, 18.5)], PAL["teal"][1], 1.2, alpha=160)
    i.rrect(6, 19.5, 36, 19.5, 2.5, b[0], b[1], "v", silhouette=True, sil_w=2.0)
    i.line([(8.5, 20.8), (39.5, 20.8)], "#FFFFFF", 1.2, alpha=180)
    i.line([(8.5, 37.8), (39.5, 37.8)], b[3], 1.1, alpha=130)
    return i


def settings():
    i = Icon("settings")
    a, t = PAL["alloy"], PAL["teal"]
    cx, cy = 24.0, 23.0
    teeth = 8
    # Draw gear as base circular disc + 8 machined teeth so CVIF stays <= 16 verts per poly!
    for dy_e, col0, col1, sw in ((2.5, a[2], a[3], 2.4), (0.0, a[0], a[2], 2.1)):
        for k in range(teeth):
            ang = k * (2 * math.pi / teeth)
            ca, sa = math.cos(ang), math.sin(ang)
            tx, ty = -sa * 3.1, ca * 3.1
            r0, r1 = 11.5, 17.6
            tooth = [
                (cx + ca * r0 - tx, cy + dy_e + sa * r0 - ty),
                (cx + ca * r1 - tx * 0.78, cy + dy_e + sa * r1 - ty * 0.78),
                (cx + ca * r1 + tx * 0.78, cy + dy_e + sa * r1 + ty * 0.78),
                (cx + ca * r0 + tx, cy + dy_e + sa * r0 + ty),
            ]
            i.poly(tooth, col0, col1, "d", sil_w=sw)
        i.circle(cx, cy + dy_e, 13.4, col0, col1, "d", sil_w=sw)
    i.circle(cx, cy, 8.8, a[2], a[3], "v", silhouette=False)
    i.circle(cx, cy, 7.2, t[0], t[2], "d", silhouette=False)
    i.circle(cx, cy, 3.6, PAL["slate"][2], PAL["slate"][3], "v", silhouette=False)
    return i


def devices():
    i = Icon("devices")
    e, s, b = PAL["emerald"], PAL["slate"], PAL["brass"]
    i.iso_box(-13, -13, -5, 26, 26, 3.5, (e[0], e[1]), (e[1], e[2]), (e[2], e[3]), ox=24, oy=26)
    for u in (4, 10, 16, 22):
        i.line([left_face(-13, 13, -5, u, 0.5, 24, 26), left_face(-13, 13, -5, u, 2.8, 24, 26)], b[0], 1.6)
        i.line([right_face(13, -13, -5, u, 0.5, 24, 26), right_face(13, -13, -5, u, 2.8, 24, 26)], b[1], 1.6)
    i.iso_box(-7, -7, -1.5, 14, 14, 5.5, (s[0], s[1]), (s[1], s[2]), (s[2], s[3]), ox=24, oy=26, sil_w=1.8)
    dot = top_face(-7, -7, 4.0, 3.5, 3.5, 24, 26)
    i.circle(dot[0], dot[1], 1.7, PAL["teal"][0], PAL["teal"][1], silhouette=False)
    return i


def logs():
    i = Icon("logs")
    p = PAL["paper"]
    for z0 in (-9, -3.5, 2):
        i.iso_box(-12, -11, z0, 24, 22, 3.0, (p[0], p[1]), (p[1], p[2]), (p[2], p[3]), ox=24, oy=24, sil_w=2.0)
    cols = [PAL["crimson"][1], PAL["brass"][1], PAL["teal"][1], PAL["emerald"][1]]
    for idx, col in enumerate(cols):
        y_off = 3.5 + idx * 4.2
        i.line([top_face(-12, -11, 5.0, 3.5, y_off, 24, 24), top_face(-12, -11, 5.0, 8.0, y_off, 24, 24)], col, 2.2)
        i.line([top_face(-12, -11, 5.0, 10.5, y_off, 24, 24), top_face(-12, -11, 5.0, 20.5, y_off, 24, 24)], PAL["slate"][0], 1.4, alpha=160)
    return i


def trace():
    i = Icon("trace")
    i.machined_slab(6, 9, 36, 28, 3.5, "slate", depth=2.6)
    i.rrect(9, 12, 30, 22, 2.0, "#101820", "#0B1117", "v", silhouette=False)
    i.line([(9.5, 23), (38.5, 23)], PAL["teal"][2], 0.8, alpha=110)
    i.line([(24, 12.5), (24, 33.5)], PAL["teal"][2], 0.8, alpha=110)
    wave = [(10.5, 24), (15, 24), (18, 16.5), (22, 30), (26.5, 19.5), (30, 24), (37.5, 24)]
    i.line(wave, PAL["teal"][0], 2.1)
    i.circle(26.5, 19.5, 2.0, PAL["emerald"][0], silhouette=False)
    return i


def system():
    i = Icon("system")
    a, s, t = PAL["alloy"], PAL["slate"], PAL["teal"]
    i.iso_box(-7, -10, -12, 14, 20, 24, (a[0], a[1]), (a[1], a[2]), (s[1], s[2]), ox=24, oy=25)
    P = lambda u, v: left_face(-7, 10, -12, u, v, 24, 25)
    for vz in (19, 16, 13):
        i.line([P(2.5, vz), P(11.5, vz)], s[1], 1.4)
    led = P(4.2, 6.0)
    i.circle(led[0], led[1], 1.8, t[0], t[1], silhouette=False)
    return i


def development():
    i = Icon("development")
    b, s = PAL["brass"], PAL["slate"]
    i.iso_box(-11, -10, -9, 22, 20, 18, (b[0], b[1]), (b[1], b[2]), (b[2], b[3]), ox=24, oy=24)
    P = lambda u, v: left_face(-11, 10, -9, u, v, 24, 24)
    i.line([P(7.5, 12.5), P(3.5, 9.0), P(7.5, 5.5)], "#FFFFFF", 2.0)
    i.line([P(10.0, 5.0), P(12.2, 13.0)], s[3], 1.8, alpha=200)
    i.line([P(14.5, 12.5), P(18.5, 9.0), P(14.5, 5.5)], "#FFFFFF", 2.0)
    return i


def archive():
    i = Icon("archive")
    b, a = PAL["brass"], PAL["alloy"]
    i.iso_box(-11, -11, -9, 22, 22, 18, (b[0], b[1]), (b[1], b[2]), (b[2], b[3]), ox=24, oy=24)
    T = lambda u, v: top_face(-11, -11, 9, u, v, 24, 24)
    R = lambda u, v: right_face(11, -11, -9, u, v, 24, 24)
    i.poly([T(8.5, 0), T(13.5, 0), T(13.5, 22), T(8.5, 22)], a[0], a[2], "v", alpha=220, silhouette=False)
    i.poly([R(0, 11), R(22, 11), R(22, 15), R(0, 15)], a[1], a[3], "h", alpha=165, silhouette=False)
    return i


def agent():
    i = Icon("agent")
    v, t = PAL["violet"], PAL["teal"]
    i.iso_box(-10, -10, -9, 20, 20, 18, (v[0], v[1]), (v[1], v[2]), (v[2], v[3]), ox=24, oy=24)
    n_top = top_face(-10, -10, 9, 10, 10, 24, 24)
    n_l = left_face(-10, 10, -9, 10, 9, 24, 24)
    n_r = right_face(10, -10, -9, 10, 9, 24, 24)
    i.line([n_top, n_l], t[0], 1.2, alpha=160)
    i.line([n_top, n_r], t[0], 1.2, alpha=160)
    for nx, ny in (n_top, n_l, n_r):
        i.circle(nx, ny, 2.5, "#FFFFFF", t[0], silhouette=False)
    return i


def calculator():
    i = Icon("calculator")
    s, a, b = PAL["slate"], PAL["alloy"], PAL["brass"]
    i.machined_slab(10, 5, 28, 36, 3.0, "slate", depth=2.6)
    i.rrect(13.5, 8.5, 21, 8.5, 1.4, PAL["emerald"][0], PAL["emerald"][1], "v", silhouette=False)
    i.line([(26, 12.8), (32, 12.8)], s[3], 1.8)
    for row in range(3):
        for col in range(3):
            kx = 13.5 + col * 7.5
            ky = 20.5 + row * 6.0
            is_eq = (row == 2 and col == 2)
            col0, col1 = (b[0], b[1]) if is_eq else (a[0], a[2])
            i.rrect(kx, ky, 5.8, 4.4, 1.0, col0, col1, "v", silhouette=False)
    return i


def text():
    i = Icon("text")
    p, t, b, s = PAL["paper"], PAL["teal"], PAL["brass"], PAL["slate"]
    i.rrect(9, 7.5, 26, 34, 2.0, p[2], p[3], "v", sil_w=2.4)
    i.rrect(9, 5.5, 26, 34, 2.0, p[0], p[1], "v", sil_w=2.1)
    i.line([(13, 11.5), (30, 11.5)], t[1], 2.0)
    for ly, rw in ((17, 17), (22, 14), (27, 16), (32, 10)):
        i.line([(13, ly), (13 + rw, ly)], s[0], 1.5, alpha=170)
    pen = [(26, 36), (38.5, 23.5), (42, 27), (29.5, 39.5), (25, 40.5)]
    i.poly(pen, b[0], b[2], "d", sil_w=2.2)
    return i


def inspector():
    i = Icon("inspector")
    p, t, a, s = PAL["paper"], PAL["teal"], PAL["alloy"], PAL["slate"]
    i.rrect(7, 7, 25, 32, 2.0, p[0], p[1], "v", sil_w=2.3)
    for ly in (13, 18, 23):
        i.line([(11, ly), (26, ly)], s[0], 1.5, alpha=150)
    i.line([(32.5, 31.5), (40.5, 39.5)], s[1], 3.8, silhouette=True, sil_w=6.2)
    i.circle(27, 26, 9.2, a[0], a[2], "d", sil_w=2.3)
    i.circle(27, 26, 6.2, t[0], t[1], "d", silhouette=False)
    i.line([(23.8, 23.2), (26.5, 21.8)], "#FFFFFF", 1.3, alpha=200)
    return i


def boot():
    i = Icon("boot")
    p, e, s = PAL["paper"], PAL["emerald"], PAL["slate"]
    i.machined_slab(10, 8, 28, 33, 2.5, "alloy", depth=2.4)
    i.rrect(17, 5, 14, 6, 1.8, s[0], s[2], "v", sil_w=2.0)
    i.rrect(13.5, 12.5, 21, 25, 1.2, p[0], p[1], "v", silhouette=False)
    for ly in (17.5, 24.0, 30.5):
        i.line([(16.0, ly), (17.8, ly + 1.8), (21.2, ly - 1.8)], e[1], 1.9)
        i.line([(24.0, ly), (31.5, ly)], s[0], 1.6, alpha=170)
    return i


def clipboard():
    i = Icon("clipboard")
    p, a, s = PAL["paper"], PAL["alloy"], PAL["slate"]
    i.machined_slab(10, 8, 28, 33, 2.5, "teal", depth=2.4)
    i.rrect(17, 5, 14, 6, 1.8, a[0], a[2], "v", sil_w=2.0)
    i.rrect(13.5, 12.5, 21, 25, 1.2, p[0], p[1], "v", silhouette=False)
    i.line([(16.5, 18), (31, 18)], PAL["violet"][1], 1.7)
    i.line([(16.5, 24), (29, 24)], s[0], 1.6, alpha=165)
    i.line([(16.5, 30), (26, 30)], PAL["emerald"][1], 1.7)
    return i


def clip_text():
    i = Icon("clip-text")
    p, t, s = PAL["paper"], PAL["teal"], PAL["slate"]
    i.rrect(11, 7.5, 26, 33, 2.2, p[2], p[3], "v", sil_w=2.3)
    i.rrect(11, 5.5, 26, 33, 2.2, p[0], p[1], "v", sil_w=2.1)
    for ly, rw in ((13, 16), (19, 18), (25, 14), (31, 16)):
        i.line([(15, ly), (15 + rw, ly)], t[1] if ly == 13 else s[0], 1.8)
    return i


def clip_value():
    i = Icon("clip-value")
    b, v, t = PAL["brass"], PAL["violet"], PAL["teal"]
    tag = [(10, 12), (30, 12), (40, 24), (30, 36), (10, 36)]
    i.poly(tag, b[0], b[2], "v", sil_w=2.3)
    i.circle(33.5, 24, 2.3, INK, silhouette=False)
    i.iso_box(-5, -5, -4, 10, 10, 8, (v[0], v[1]), (v[1], v[2]), (t[0], t[2]), ox=19.5, oy=24, sil_w=1.6)
    return i


def clip_mask():
    """A secret: precision masquerade eyemask in deep anodized violet with brass trim."""
    i = Icon("clip-mask")
    b = PAL["brass"]
    # Sleek brass handle stick extending cleanly below the nose bridge
    i.line([(24.0, 27.5), (24.0, 41.0)], b[0], 1.85, silhouette=True, sil_w=3.4)
    # Sleek, wide 14-vertex domino eyemask silhouette (fits CVIF <= 16 vertex bound)
    mask = [
        (3.5, 17.5), (9.5, 13.5), (17.0, 13.5), (24.0, 16.5),
        (31.0, 13.5), (38.5, 13.5), (44.5, 17.5), (43.2, 24.5),
        (37.5, 30.2), (30.2, 30.5), (24.0, 26.2), (17.8, 30.5),
        (10.5, 30.2), (4.8, 24.5),
    ]
    i.poly(mask, "#8352EC", "#421D8F", "v", sil_w=2.8)
    # Crisp gold/brass brow trim tracing the upper cat-eye arches
    brow = [
        (6.2, 17.6), (10.8, 15.2), (17.0, 15.2), (24.0, 18.2),
        (31.0, 15.2), (37.2, 15.2), (41.8, 17.6),
    ]
    i.line(brow, "#FFD559", 1.75)
    # Wide almond eye cutouts with crisp gold rims
    def eye_poly(cx, cy, rx, ry):
        return [
            (cx - rx, cy),
            (cx - rx * 0.55, cy - ry * 0.85),
            (cx, cy - ry),
            (cx + rx * 0.55, cy - ry * 0.85),
            (cx + rx, cy),
            (cx + rx * 0.55, cy + ry * 0.85),
            (cx, cy + ry),
            (cx - rx * 0.55, cy + ry * 0.85),
        ]
    for ex in (14.6, 33.4):
        i.poly(eye_poly(ex, 22.8, 5.9, 3.6), "#FFD559", "#C88B14", "v", silhouette=False)
        i.poly(eye_poly(ex, 22.8, 4.6, 2.5), "#120824", "#090414", "v", silhouette=False)
    return i


def clip_pin():
    i = Icon("clip-pin")
    c, a = PAL["crimson"], PAL["alloy"]
    i.line([(24, 27), (24, 41)], a[1], 2.6, silhouette=True, sil_w=4.8)
    i.rrect(13, 21, 22, 6, 2.5, c[1], c[2], "v", sil_w=2.3)
    i.rrect(16.5, 9, 15, 13, 2.0, c[0], c[1], "v", sil_w=2.2)
    i.rrect(14.5, 6.5, 19, 4.5, 2.0, c[0], c[1], "v", sil_w=2.2)
    return i


def power():
    i = Icon("power")
    c = PAL["crimson"]
    i.circle(24, 25.5, 16.5, c[2], c[3], "v", sil_w=2.5)
    i.circle(24, 23.0, 16.5, c[0], c[2], "d", sil_w=2.2)
    pts = [
        (24 + 7.5 * math.cos(math.radians(-50 + k * (280 / 15.0))),
         23.5 + 7.5 * math.sin(math.radians(-50 + k * (280 / 15.0))))
        for k in range(16)
    ]
    i.line(pts, "#FFFFFF", 2.5)
    i.line([(24, 13.5), (24, 22.0)], "#FFFFFF", 2.5)
    return i


def mesa():
    i = Icon("mesa")
    s, a = PAL["slate"], PAL["alloy"]
    i.iso_box(-12, -12, -10, 24, 24, 4, (s[0], s[1]), (s[1], s[2]), (s[2], s[3]), ox=24, oy=26)
    tri = [(24, 7.5), (37, 30.5), (11, 30.5)]
    i.poly(tri, a[0], a[2], "d", sil_w=2.3)
    i.poly([(24, 11), (33.5, 28.5), (24, 28.5)], PAL["teal"][0], PAL["cobalt"][1], "v", alpha=210, silhouette=False)
    i.poly([(24, 11), (24, 28.5), (14.5, 28.5)], PAL["crimson"][0], PAL["brass"][0], "v", alpha=190, silhouette=False)
    i.poly([(24, 20), (31, 28.5), (17, 28.5)], PAL["emerald"][0], PAL["emerald"][1], "v", alpha=185, silhouette=False)
    i.line([(24, 8.5), (12, 29.8)], "#FFFFFF", 1.2, alpha=190)
    return i


def web():
    i = Icon("web")
    c, e = PAL["cobalt"], PAL["emerald"]
    i.circle(24, 24, 16.8, c[0], c[2], "d", sil_w=2.4)
    i.poly([(13, 15), (22, 12), (25, 19), (19, 26), (12, 22)], e[0], e[1], "v", alpha=230, silhouette=False)
    i.poly([(26, 22), (36, 20), (37, 30), (29, 35), (25, 29)], e[0], e[2], "v", alpha=220, silhouette=False)
    # Crisp precision latitude & longitude arcs
    i.line([(8.5, 24), (39.5, 24)], "#FFFFFF", 1.1, alpha=150)
    i.line([(12, 16.5), (36, 16.5)], "#FFFFFF", 0.9, alpha=110)
    i.line([(12, 31.5), (36, 31.5)], "#FFFFFF", 0.9, alpha=110)
    i.line([(24, 8.5), (24, 39.5)], "#FFFFFF", 1.1, alpha=150)
    return i


def media():
    i = Icon("media")
    i.machined_slab(7, 9, 34, 28, 3.5, "slate", depth=2.6)
    i.rrect(10, 12, 28, 22, 2.0, PAL["slate"][2], PAL["slate"][3], "v", silhouette=False)
    play = [(19.5, 16.5), (32.0, 23.0), (19.5, 29.5)]
    i.poly(play, PAL["teal"][0], PAL["teal"][2], "v", sil_w=1.8)
    return i


def tools():
    i = Icon("tools")
    a, t = PAL["alloy"], PAL["teal"]
    # Precision open-ended U-jaw CNC spanner (true cutout — background shows through jaws!)
    jaw = [
        (29.5, 11.5), (34.5, 6.5), (37.5, 8.5), (33.5, 12.5),
        (35.5, 14.5), (39.5, 10.5), (41.5, 13.5), (36.5, 18.5),
        (31.5, 19.5), (28.5, 16.5),
    ]
    i.line([(11, 37), (31, 17)], a[1], 5.2, silhouette=True, sil_w=7.6)
    i.poly(jaw, a[0], a[2], "d", sil_w=2.2)
    i.line([(11, 37), (30, 18)], a[0], 2.0)
    # Precision teal driver accent crossing
    i.line([(12, 12), (36, 36)], t[1], 4.2, silhouette=True, sil_w=6.6)
    i.line([(12, 12), (22, 22)], a[0], 2.4)
    return i


def games():
    i = Icon("games")
    s, t, b, a = PAL["slate"], PAL["teal"], PAL["brass"], PAL["alloy"]
    i.rrect(7, 15.5, 34, 19, 8.5, s[2], s[3], "v", sil_w=2.4)
    i.rrect(7, 13.5, 34, 19, 8.5, s[0], s[2], "v", sil_w=2.1)
    i.line([(13, 23), (20, 23)], a[0], 2.6)
    i.line([(16.5, 19.5), (16.5, 26.5)], a[0], 2.6)
    i.circle(32.5, 20.8, 2.1, t[0], t[1], silhouette=False)
    i.circle(35.5, 24.8, 2.1, b[0], b[1], silhouette=False)
    return i


def gameboy():
    i = Icon("gameboy")
    s, e, c = PAL["slate"], PAL["emerald"], PAL["crimson"]
    i.machined_slab(11, 5, 26, 36, 3.0, "alloy", depth=2.5)
    i.rrect(14, 8, 20, 14, 1.5, s[1], s[2], "v", silhouette=False)
    i.rrect(16.5, 10, 15, 10, 1.0, e[0], e[1], "v", silhouette=False)
    i.line([(15, 30.5), (21, 30.5)], s[2], 2.2)
    i.line([(18, 27.5), (18, 33.5)], s[2], 2.2)
    i.circle(28.5, 31.8, 2.0, c[1], c[2], silhouette=False)
    i.circle(32.5, 29.2, 2.0, c[1], c[2], silhouette=False)
    return i


def doom():
    i = Icon("doom")
    c, s, b = PAL["crimson"], PAL["slate"], PAL["brass"]
    helm = [(24, 6), (38, 12), (40, 28), (33, 39), (24, 42), (15, 39), (8, 28), (10, 12)]
    i.poly(helm, c[0], c[2], "v", sil_w=2.4)
    i.poly([(11, 24), (24, 30), (37, 24), (33, 37), (24, 40), (15, 37)], s[1], s[3], "v", silhouette=False)
    visor = [(13, 17.5), (24, 21.5), (35, 17.5), (33.5, 24.5), (24, 27), (14.5, 24.5)]
    i.poly(visor, b[0], b[1], "v", sil_w=1.5)
    return i


def teapots():
    i = Icon("teapots")
    a, t = PAL["alloy"], PAL["teal"]
    i.line([(33, 21), (41, 21), (41, 29), (33, 31)], a[1], 3.2, silhouette=True, sil_w=5.6)
    i.line([(14, 28), (7.5, 22), (6.5, 19)], a[1], 3.4, silhouette=True, sil_w=5.8)
    i.rrect(16, 34, 16, 4.5, 2.0, a[2], a[3], "v", sil_w=2.2)
    i.circle(24, 26.5, 10.5, a[0], a[2], "d", sil_w=2.4)
    i.rrect(16, 14.5, 16, 4.0, 2.0, a[0], a[1], "v", sil_w=2.0)
    i.circle(24, 12.5, 2.6, t[0], t[2], "d", sil_w=1.8)
    i.line([(18.5, 22), (21.5, 19.5)], "#FFFFFF", 1.8, alpha=210)
    return i


def book(name, fam, emblem_kind):
    i = Icon(name)
    c, p, b = PAL[fam], PAL["paper"], PAL["brass"]
    i.rrect(11, 35, 26, 6.5, 2.0, p[1], p[2], "v", sil_w=2.3)
    i.rrect(10, 6.5, 28, 31.5, 2.5, c[0], c[2], "d", sil_w=2.4)
    i.rrect(10, 6.5, 6.5, 31.5, 2.0, c[2], c[3], "v", silhouette=False)
    i.line([(16.8, 7.5), (16.8, 37.0)], "#FFFFFF", 1.0, alpha=125)
    cx, cy = 27.0, 21.0
    if emblem_kind == "cross":
        i.line([(cx, cy - 6.5), (cx, cy + 6.5)], b[0], 2.4)
        i.line([(cx - 4.5, cy - 2.0), (cx + 4.5, cy - 2.0)], b[0], 2.4)
    elif emblem_kind == "A":
        i.line([(cx - 4.5, cy + 5.0), (cx, cy - 5.5), (cx + 4.5, cy + 5.0)], b[0], 2.2)
        i.line([(cx - 2.6, cy + 1.5), (cx + 2.6, cy + 1.5)], b[0], 1.8)
    elif emblem_kind == "arrows":
        i.line([(cx - 4.5, cy - 2.5), (cx + 4.5, cy - 2.5)], b[0], 2.0)
        i.line([(cx + 2.0, cy - 5.0), (cx + 4.5, cy - 2.5), (cx + 2.0, cy)], b[0], 2.0)
        i.line([(cx + 4.5, cy + 3.0), (cx - 4.5, cy + 3.0)], b[0], 2.0)
        i.line([(cx - 2.0, cy + 0.5), (cx - 4.5, cy + 3.0), (cx - 2.0, cy + 5.5)], b[0], 2.0)
    return i


def dictionary():
    return book("dictionary", "crimson", "A")


def thesaurus():
    return book("thesaurus", "emerald", "arrows")


def bible():
    return book("bible", "cobalt", "cross")


def reference():
    i = Icon("reference")
    i.rrect(6, 35, 36, 5, 1.5, PAL["alloy"][1], PAL["alloy"][3], "v", sil_w=2.3)
    for x, h, fam in ((9, 25, "crimson"), (19, 28, "cobalt"), (29, 23, "teal")):
        c = PAL[fam]
        i.rrect(x, 35 - h, 9, h, 1.4, c[0], c[2], "h", sil_w=2.0)
        i.line([(x + 2, 35 - h + 4), (x + 7, 35 - h + 4)], PAL["brass"][0], 1.4)
    return i


def wifi():
    i = Icon("wifi")
    t = PAL["teal"]
    cx, cy = 24.0, 35.5
    for rad, col in ((22.0, t[1]), (15.0, t[0]), (8.5, t[0])):
        pts = [
            (cx + rad * math.cos(math.radians(a)), cy + rad * math.sin(math.radians(a)))
            for a in range(-132, -47, 10)
        ]
        i.line(pts, col, 3.6, silhouette=True, sil_w=6.0)
    i.circle(cx, cy, 3.3, t[0], t[2], "d", sil_w=2.2)
    return i


def battery():
    i = Icon("battery")
    a, e = PAL["alloy"], PAL["emerald"]
    i.rrect(38.5, 19, 4.5, 10, 1.5, a[1], a[2], "v", sil_w=2.2)
    i.machined_slab(6, 13, 33, 22, 2.8, "alloy", depth=2.0)
    i.rrect(9.5, 16.5, 22, 15, 1.4, e[0], e[2], "v", silhouette=False)
    return i


def speaker(name, muted=False):
    i = Icon(name)
    a, t, c = PAL["alloy"], PAL["teal"], PAL["crimson"]
    cone = [(9, 18), (17, 18), (27, 10), (27, 38), (17, 30), (9, 30)]
    i.poly(cone, a[0], a[2], "v", sil_w=2.4)
    i.line([(17, 18.5), (17, 29.5)], PAL["slate"][0], 1.1, alpha=140)
    if muted:
        i.line([(31.5, 18.5), (41.5, 29.5)], c[1], 3.4, silhouette=True, sil_w=5.6)
        i.line([(41.5, 18.5), (31.5, 29.5)], c[1], 3.4, silhouette=True, sil_w=5.6)
    else:
        for rad in (7.0, 12.5):
            pts = [
                (27 + rad * math.cos(math.radians(ang)), 24 + rad * math.sin(math.radians(ang)))
                for ang in range(-45, 46, 12)
            ]
            i.line(pts, t[0], 2.8, silhouette=True, sil_w=5.0)
    return i


def volume():
    return speaker("volume", False)


def volume_muted():
    return speaker("volume-muted", True)


def zones():
    """Machined multi-compartment Trust Zones security shield."""
    i = Icon("zones")
    a, s, t, c, v = PAL["alloy"], PAL["slate"], PAL["teal"], PAL["cobalt"], PAL["violet"]

    # Outer machined alloy armor shield (8-vertex architectural escutcheon)
    outer = [
        (24.0, 4.5), (40.5, 10.0), (39.5, 25.0), (33.5, 36.0),
        (24.0, 43.5), (14.5, 36.0), (8.5, 25.0), (7.5, 10.0),
    ]
    i.poly(outer, a[0], a[2], "d", sil_w=3.0)

    # Recessed dark anodized containment membrane
    inner = [
        (24.0, 8.2), (36.8, 12.6), (36.0, 24.4), (31.0, 33.4),
        (24.0, 39.2), (17.0, 33.4), (12.0, 24.4), (11.2, 12.6),
    ]
    i.poly(inner, s[1], s[3], "v", silhouette=False)

    # Three sealed compartment cells separated by dark security bulkheads
    # Top-left compartment: luminous teal (primary trusted zone)
    cell_tl = [
        (23.0, 9.8), (12.8, 13.4), (13.4, 22.8), (23.0, 22.8),
    ]
    i.poly(cell_tl, t[0], t[1], "v", silhouette=False)

    # Top-right compartment: precision cobalt (isolated work/network zone)
    cell_tr = [
        (25.0, 9.8), (35.2, 13.4), (34.6, 22.8), (25.0, 22.8),
    ]
    i.poly(cell_tr, c[0], c[1], "v", silhouette=False)

    # Bottom compartment: deep anodized teal-violet (sealed vault/sandbox zone)
    cell_bot = [
        (13.6, 24.8), (34.4, 24.8), (29.8, 32.6), (24.0, 37.3), (18.2, 32.6),
    ]
    i.poly(cell_bot, t[1], t[2], "v", silhouette=False)

    # Subtle bottom-right facet tint for 3D volumetric shield curvature
    cell_bot_r = [
        (25.0, 24.8), (34.4, 24.8), (29.8, 32.6), (24.0, 37.3), (24.0, 24.8),
    ]
    i.poly(cell_bot_r, v[1], v[2], "v", alpha=110, silhouette=False)

    # Machined center security bulkhead node (hub linking the 3 isolated cells)
    i.circle(24.0, 23.8, 3.6, s[3], s[3], silhouette=False)
    i.circle(24.0, 23.8, 2.3, a[0], a[2], "d", silhouette=False)

    # Razor top-left shield specular bevel
    i.line([(8.8, 10.6), (24.0, 5.4), (39.2, 10.6)], "#FFFFFF", 1.3, alpha=185)
    return i


def secrets():
    """CNC-machined brass and hardened steel high-security vault padlock."""
    i = Icon("secrets")
    a, b, s = PAL["alloy"], PAL["brass"], PAL["slate"]

    # Hardened brushed-steel U-shackle (semicircular arch + straight shoulders)
    shackle = [(15.2, 22.5), (15.2, 15.5)]
    for deg in range(180, -1, -20):
        rad = math.radians(deg)
        shackle.append((24.0 + 8.8 * math.cos(rad), 15.5 - 8.8 * math.sin(rad)))
    shackle.append((32.8, 22.5))
    i.line(shackle, a[1], 5.0, silhouette=True, sil_w=8.2)
    # Brushed steel specular gleam along top-left arch
    gleam = [
        (24.0 + 9.4 * math.cos(math.radians(deg)), 15.3 - 9.4 * math.sin(math.radians(deg)))
        for deg in range(165, 55, -18)
    ]
    i.line(gleam, "#FFFFFF", 1.5, alpha=205)

    # Heavy chamfered brass lock body extrusion (3D bottom depth)
    i.rrect(8.5, 22.0, 31.0, 21.0, 3.8, b[2], b[3], "v", sil_w=2.8)
    # Main CNC-machined satin brass faceplate
    i.rrect(8.5, 19.5, 31.0, 20.5, 3.8, b[0], b[1], "d", sil_w=2.6)
    # Subtle lower bevel step along bottom of faceplate
    i.rrect(10.0, 37.5, 28.0, 2.2, 1.0, b[2], b[3], "v", alpha=160, silhouette=False)

    # Machined side grip grooves (left & right precision milling)
    for gy in (25.0, 29.0, 33.0):
        i.line([(10.8, gy), (14.2, gy)], b[3], 1.3, alpha=165)
        i.line([(33.8, gy), (37.2, gy)], b[3], 1.3, alpha=165)

    # Recessed anodized keyhole escutcheon plate
    i.circle(24.0, 29.8, 6.2, s[1], s[3], "v", silhouette=False)
    i.circle(24.0, 29.8, 5.2, s[2], s[3], "v", silhouette=False)

    # Crisp keyhole bore (upper cylinder + tapered ward slot)
    i.circle(24.0, 28.2, 2.5, "#0D1218", "#0D1218", silhouette=False)
    slot = [(22.4, 29.0), (25.6, 29.0), (26.4, 34.4), (21.6, 34.4)]
    i.poly(slot, "#0D1218", "#0D1218", silhouette=False)

    # Razor top specular edge on brass housing
    i.line([(11.5, 20.6), (36.5, 20.6)], "#FFFFFF", 1.3, alpha=185)
    return i


def tasks():
    """Machined Task Manager telemetry chassis with utilization bars & live pulse."""
    i = Icon("tasks")
    s, t, e, b, c = PAL["slate"], PAL["teal"], PAL["emerald"], PAL["brass"], PAL["cobalt"]
    i.machined_slab(5.5, 6.5, 37.0, 33.5, 3.6, "alloy", depth=2.6)
    # Recessed dark telemetry viewport
    i.rrect(8.5, 9.5, 31.0, 27.5, 2.2, s[1], s[3], "v", silhouette=False)
    # Subtle horizontal grid lines
    for gy in (16.0, 22.5, 29.0):
        i.line([(10.0, gy), (38.0, gy)], s[0], 0.8, alpha=90)
    # Live ECG / CPU activity trace across upper half
    pulse = [
        (10.0, 17.5), (15.0, 17.5), (17.5, 12.2), (20.2, 20.8),
        (22.8, 14.5), (25.5, 17.5), (31.5, 17.5), (34.0, 13.5), (37.5, 17.5),
    ]
    i.line(pulse, t[0], 2.0)
    # Three vertical utilization gauges (CPU / Mem / I/O) along lower half
    i.rrect(11.0, 25.0, 6.5, 9.8, 1.2, e[0], e[2], "v", silhouette=False)
    i.rrect(20.8, 22.0, 6.5, 12.8, 1.2, c[0], c[2], "v", silhouette=False)
    i.rrect(30.5, 26.8, 6.5, 8.0, 1.2, b[0], b[2], "v", silhouette=False)
    return i


def notes():
    """Machined top-bound notebook with brass binding & checked To-Do items."""
    i = Icon("notes")
    p, b, e, s = PAL["paper"], PAL["brass"], PAL["emerald"], PAL["slate"]
    # Stacked bottom pages depth
    i.rrect(9.0, 10.0, 30.0, 33.0, 2.6, p[2], p[3], "v", sil_w=2.4)
    # Main crisp cream/paper pad
    i.rrect(9.0, 8.0, 30.0, 32.5, 2.6, p[0], p[1], "v", sil_w=2.3)
    # Warm satin brass top binding header
    i.rrect(9.0, 6.5, 30.0, 8.2, 2.4, b[0], b[2], "v", sil_w=2.2)
    i.line([(11.5, 7.6), (36.5, 7.6)], "#FFFFFF", 1.1, alpha=170)
    # Machined spiral punch holes along header
    for rx in (14.5, 21.0, 27.5, 34.0):
        i.circle(rx, 10.5, 1.6, s[2], s[3], silhouette=False)
    # Checked emerald To-Do row + two note lines
    i.rrect(12.5, 18.5, 5.2, 5.2, 1.0, e[0], e[2], "v", silhouette=False)
    i.line([(13.6, 21.2), (14.8, 22.4), (16.9, 19.7)], "#FFFFFF", 1.4)
    i.line([(20.2, 21.0), (34.5, 21.0)], s[1], 2.0)
    # Second To-Do checkbox (open) + line
    i.rrect(12.5, 26.5, 5.2, 5.2, 1.0, p[2], p[2], "v", silhouette=False)
    i.rrect(13.5, 27.5, 3.2, 3.2, 0.6, p[0], p[0], "v", silhouette=False)
    i.line([(20.2, 29.0), (32.5, 29.0)], s[0], 1.8)
    # Third line
    i.line([(13.0, 35.5), (28.0, 35.5)], p[3], 1.8)
    return i


def clock():
    """Precision workstation chronometer with alloy bezel & slate dial."""
    i = Icon("clock")
    a, s, b, c = PAL["alloy"], PAL["slate"], PAL["brass"], PAL["crimson"]
    # Subtle bottom bezel depth
    i.circle(24.0, 25.5, 18.2, a[2], a[3], "v", sil_w=2.6)
    # Brushed alloy outer case
    i.circle(24.0, 23.8, 18.2, a[0], a[2], "d", sil_w=2.6)
    # Deep anodized slate watch face
    i.circle(24.0, 23.8, 14.4, s[1], s[3], "d", silhouette=False)
    # Cardinal hour indices (12, 3, 6, 9) in satin brass
    i.line([(24.0, 11.4), (24.0, 14.2)], b[0], 2.0)
    i.line([(36.4, 23.8), (33.6, 23.8)], b[0], 2.0)
    i.line([(24.0, 36.2), (24.0, 33.4)], b[0], 2.0)
    i.line([(11.6, 23.8), (14.4, 23.8)], b[0], 2.0)
    # Crisp 10:10 hour and minute hands
    i.line([(24.0, 23.8), (17.2, 19.2)], "#FFFFFF", 2.6)
    i.line([(24.0, 23.8), (32.2, 17.6)], "#FFFFFF", 2.1)
    # Crimson sweep seconds hand + center jewel
    i.line([(24.0, 23.8), (27.8, 31.8)], c[0], 1.4)
    i.circle(24.0, 23.8, 2.2, b[0], b[2], "d", silhouette=False)
    return i


def weather():
    """Golden sun rising behind a sculpted 3D cumulus cloud."""
    i = Icon("weather")
    b, a, c = PAL["brass"], PAL["alloy"], PAL["cobalt"]
    # Radiant sun disc (upper-right)
    i.circle(31.2, 16.5, 8.6, b[0], b[2], "d", sil_w=2.4)
    # Clean sun rays (short, crisp ticks)
    for deg in (-90, -45, 0, -135, 45):
        rad = math.radians(deg)
        i.line(
            [(31.2 + 10.6 * math.cos(rad), 16.5 + 10.6 * math.sin(rad)),
             (31.2 + 13.0 * math.cos(rad), 16.5 + 13.0 * math.sin(rad))],
            b[0], 2.1, silhouette=True, sil_w=4.0,
        )
    # Sculpted 3D cloud base (lower-left foreground)
    i.circle(16.0, 27.2, 8.2, a[0], a[2], "v", sil_w=2.4)
    i.circle(25.2, 24.5, 9.4, a[0], a[1], "v", sil_w=2.4)
    i.circle(33.2, 28.6, 6.8, a[0], a[2], "v", sil_w=2.4)
    i.rrect(11.0, 26.5, 27.2, 9.4, 4.5, a[0], a[2], "v", sil_w=2.2)
    # Clean cloud interior fill to unify lobes
    i.circle(16.2, 27.2, 7.6, "#FFFFFF", a[1], "v", silhouette=False)
    i.circle(25.2, 24.5, 8.8, "#FFFFFF", a[1], "v", silhouette=False)
    i.circle(33.0, 28.6, 6.2, a[0], a[1], "v", silhouette=False)
    i.rrect(11.5, 26.8, 26.2, 8.5, 4.0, a[0], a[2], "v", silhouette=False)
    # Three crisp cobalt rain streaks beneath cloud
    for rx in (16.5, 23.5, 30.5):
        i.line([(rx, 38.2), (rx - 2.0, 42.2)], c[0], 2.4, silhouette=True, sil_w=4.4)
    return i


def calendar():
    """Machined desk calendar with crimson header, binder rings & highlighted day."""
    i = Icon("calendar")
    p, r, a, c, s = PAL["paper"], PAL["crimson"], PAL["alloy"], PAL["cobalt"], PAL["slate"]
    # Lower 3D slab depth
    i.rrect(7.0, 12.2, 34.0, 31.2, 3.2, p[2], p[3], "v", sil_w=2.5)
    # Paper body
    i.rrect(7.0, 10.0, 34.0, 31.2, 3.2, p[0], p[1], "v", sil_w=2.4)
    # Crimson header band
    i.rrect(7.0, 10.0, 34.0, 10.2, 3.0, r[0], r[2], "v", sil_w=2.2)
    i.rrect(7.0, 16.0, 34.0, 4.4, 0.5, r[1], r[2], "v", silhouette=False)
    # Twin machined alloy ring clips at top
    i.rrect(13.5, 5.5, 4.2, 8.2, 1.8, a[0], a[2], "h", sil_w=2.0)
    i.rrect(30.3, 5.5, 4.2, 8.2, 1.8, a[0], a[2], "h", sil_w=2.0)
    # 3x3 calendar day grid with cobalt 'Today' highlight
    for row in range(3):
        for col in range(3):
            gx = 11.2 + col * 9.0
            gy = 23.2 + row * 5.6
            if row == 1 and col == 1:
                i.rrect(gx - 0.8, gy - 0.6, 7.2, 4.6, 1.2, c[0], c[2], "v", silhouette=False)
            else:
                i.rrect(gx, gy, 5.6, 3.4, 0.8, s[0], s[1], "v", alpha=160, silhouette=False)
    return i


def screenshot():
    """Precision viewfinder crop brackets with central capture lens & markup accent."""
    i = Icon("screenshot")
    s, t, b, a = PAL["slate"], PAL["teal"], PAL["brass"], PAL["alloy"]
    # Recessed dark viewfinder canvas
    i.rrect(8.5, 8.5, 31.0, 31.0, 2.5, s[1], s[3], "d", sil_w=2.4)
    # Subtle rule-of-thirds reticle crosshairs
    i.line([(18.8, 10.5), (18.8, 37.5)], s[0], 0.9, alpha=110)
    i.line([(29.2, 10.5), (29.2, 37.5)], s[0], 0.9, alpha=110)
    i.line([(10.5, 18.8), (37.5, 18.8)], s[0], 0.9, alpha=110)
    i.line([(10.5, 29.2), (37.5, 29.2)], s[0], 0.9, alpha=110)
    # Central machined capture target aperture
    i.circle(24.0, 24.0, 7.6, a[0], a[2], "d", sil_w=2.0)
    i.circle(24.0, 24.0, 4.6, t[0], t[2], "d", silhouette=False)
    i.circle(22.5, 22.5, 1.4, "#FFFFFF", "#FFFFFF", alpha=220, silhouette=False)
    # Four bold bright teal crop-corner L-brackets
    corners = [
        [(6.0, 15.0), (6.0, 6.0), (15.0, 6.0)],
        [(33.0, 6.0), (42.0, 6.0), (42.0, 15.0)],
        [(6.0, 33.0), (6.0, 42.0), (15.0, 42.0)],
        [(33.0, 42.0), (42.0, 42.0), (42.0, 33.0)],
    ]
    for pts in corners:
        i.line(pts, b[0], 3.4, silhouette=True, sil_w=5.8)
    return i


def photos():
    """Machined alloy photo print framing an alpine mountain vista."""
    i = Icon("photos")
    a, c, e, t, b = PAL["alloy"], PAL["cobalt"], PAL["emerald"], PAL["teal"], PAL["brass"]
    # Rear tilted print peek for gallery depth
    rear = [(10.5, 6.5), (42.0, 10.2), (38.8, 37.5), (7.3, 33.8)]
    i.poly(rear, a[1], a[3], "v", sil_w=2.4)
    # Front crisp alloy photo frame
    i.machined_slab(6.0, 10.5, 34.0, 29.0, 2.8, "alloy", depth=2.4)
    # Sky backdrop
    i.rrect(9.0, 13.5, 28.0, 21.5, 1.4, c[0], c[2], "v", silhouette=False)
    # Golden sun in upper-left sky
    i.circle(15.2, 18.8, 3.1, b[0], b[1], "d", silhouette=False)
    # Rear alpine ridge (teal)
    i.poly([(9.0, 35.0), (19.5, 22.0), (28.5, 35.0)], t[0], t[2], "v", silhouette=False)
    # Foreground mountain peak (emerald) with snow cap
    i.poly([(17.0, 35.0), (28.2, 19.2), (37.0, 35.0)], e[0], e[2], "v", silhouette=False)
    i.poly([(24.8, 24.0), (28.2, 19.2), (31.2, 24.2), (28.2, 22.6)], "#FFFFFF", a[0], "v", silhouette=False)
    return i


def music():
    """CuBit Amp: dark machined audio deck with neon EQ bars & brass eighth-note."""
    i = Icon("music")
    s, t, e, b, v = PAL["slate"], PAL["teal"], PAL["emerald"], PAL["brass"], PAL["violet"]
    # Brushed slate WinAmp-inspired chassis
    i.machined_slab(5.5, 7.5, 37.0, 32.0, 3.6, "slate", depth=2.6)
    # Recessed black LCD display
    i.rrect(8.5, 10.5, 31.0, 15.5, 1.8, "#0F161E", "#1A2530", "v", silhouette=False)
    # Glowing equalizer spectrum bars inside LCD
    eq_bars = [
        (10.8, 7.5, e), (15.0, 11.5, t), (19.2, 9.0, t),
        (23.4, 12.2, b), (27.6, 8.2, e), (31.8, 10.4, v),
    ]
    for bx, bh, fam in eq_bars:
        i.rrect(bx, 24.2 - bh, 3.0, bh, 0.8, fam[0], fam[1], "v", silhouette=False)
    # Metallic transport bar on lower half
    i.rrect(9.0, 29.0, 16.5, 7.2, 1.6, PAL["alloy"][0], PAL["alloy"][2], "v", silhouette=False)
    # Play triangle inside transport bar
    i.poly([(15.0, 30.6), (20.2, 32.6), (15.0, 34.6)], s[2], s[3], "v", silhouette=False)
    # Gleaming brass music note emblem at bottom-right
    i.circle(32.5, 34.6, 2.8, b[0], b[2], "d", sil_w=1.8)
    i.line([(34.8, 34.0), (34.8, 27.0), (38.8, 26.0)], b[0], 2.2, silhouette=True, sil_w=4.0)
    return i


def audio_mixer():
    """Studio Recorder & Mixer: 3-channel vertical fader console + REC indicator."""
    i = Icon("audio-mixer")
    a, s, t, b, r = PAL["alloy"], PAL["slate"], PAL["teal"], PAL["brass"], PAL["crimson"]
    i.machined_slab(6.0, 6.0, 36.0, 35.0, 3.6, "alloy", depth=2.6)
    # Top dark meter strip with glowing crimson REC jewel
    i.rrect(9.0, 9.0, 30.0, 6.2, 1.6, s[1], s[3], "v", silhouette=False)
    i.circle(13.2, 12.1, 2.1, r[0], r[2], "d", silhouette=False)
    # Mini level meter bars
    i.rrect(18.0, 10.9, 12.0, 2.4, 1.0, PAL["emerald"][0], PAL["emerald"][1], "h", silhouette=False)
    i.rrect(31.0, 10.9, 5.5, 2.4, 1.0, b[0], b[1], "h", silhouette=False)
    # Three vertical fader slots + colorful 3D fader caps
    faders = [(14.0, 22.0, t), (24.0, 29.5, b), (34.0, 24.5, r)]
    for fx, cap_y, fam in faders:
        i.rrect(fx - 1.4, 18.2, 2.8, 19.5, 1.2, s[2], s[3], "v", silhouette=False)
        i.rrect(fx - 4.2, cap_y - 2.6, 8.4, 5.6, 1.4, fam[0], fam[2], "v", sil_w=1.8)
        i.line([(fx - 2.8, cap_y), (fx + 2.8, cap_y)], "#FFFFFF", 1.1, alpha=210)
    return i


def storage():
    """Isometric machined NVMe/storage chassis with layered snapshot base."""
    i = Icon("storage")
    a, s, t, e = PAL["alloy"], PAL["slate"], PAL["teal"], PAL["emerald"]
    # Lower immutable snapshot slab (emerald edge)
    i.iso_box(-9.0, -9.0, -9.5, 18.0, 18.0, 4.8, (e[0], e[1]), (e[1], e[2]), (e[2], e[3]), oy=27.5, s=1.02)
    # Upper primary machined alloy drive enclosure
    i.iso_box(-9.5, -9.5, -2.5, 19.0, 19.0, 6.2, (a[0], a[1]), (a[1], a[2]), (a[2], a[3]), oy=25.5, s=1.02)
    # Glowing teal capacity status bar on left front bezel
    bar = [
        iso(-7.2, 9.6, -1.0, 24.0, 25.5, 1.02),
        iso(2.5, 9.6, -1.0, 24.0, 25.5, 1.02),
        iso(2.5, 9.6, 1.6, 24.0, 25.5, 1.02),
        iso(-7.2, 9.6, 1.6, 24.0, 25.5, 1.02),
    ]
    i.poly(bar, t[0], t[1], "h", silhouette=False)
    # Recessed dark platter center disc on top face
    platter = [
        iso(5.2 * math.cos(math.radians(a_deg)), 5.2 * math.sin(math.radians(a_deg)), 3.9, 24.0, 25.5, 1.02)
        for a_deg in range(0, 360, 30)
    ]
    i.poly(platter, s[1], s[3], "d", silhouette=False)
    hub = [
        iso(2.0 * math.cos(math.radians(a_deg)), 2.0 * math.sin(math.radians(a_deg)), 4.0, 24.0, 25.5, 1.02)
        for a_deg in range(0, 360, 45)
    ]
    i.poly(hub, t[0], t[1], "d", silhouette=False)
    return i


def docs():
    """Crisp PDF document page with folded corner, crimson ribbon & brass seal."""
    i = Icon("docs")
    p, r, b, s = PAL["paper"], PAL["crimson"], PAL["brass"], PAL["slate"]
    # Main folded-corner document polygon
    page = [(10.0, 6.0), (29.5, 6.0), (38.0, 14.5), (38.0, 42.0), (10.0, 42.0)]
    i.poly(page, p[0], p[2], "v", sil_w=2.5)
    # Folded dog-ear corner flap
    fold = [(29.5, 6.0), (38.0, 14.5), (29.5, 14.5)]
    i.poly(fold, p[2], p[3], "d", silhouette=False)
    # Bold crimson PDF banner ribbon across left/mid page
    i.rrect(7.0, 15.5, 25.5, 9.2, 2.0, r[0], r[2], "v", sil_w=2.2)
    i.line([(10.0, 20.1), (29.0, 20.1)], "#FFFFFF", 2.2, alpha=230)
    # Clean body text lines
    for ly, lx2 in ((29.0, 33.0), (33.5, 27.5), (37.8, 24.0)):
        i.line([(13.5, ly), (lx2, ly)], s[0], 1.8, alpha=175)
    # Small brass verification seal bottom-right
    i.circle(32.5, 35.5, 4.4, b[0], b[2], "d", sil_w=2.0)
    i.circle(32.5, 35.5, 2.0, "#FFFFFF", b[0], "d", silhouette=False)
    return i


def video():
    """Machined cinema clapperboard viewport with glowing cobalt play emblem."""
    i = Icon("video")
    s, c, a, t = PAL["slate"], PAL["cobalt"], PAL["alloy"], PAL["teal"]
    # Main dark cinema chassis
    i.machined_slab(6.0, 8.0, 36.0, 32.0, 3.4, "slate", depth=2.6)
    # Top clapper bar in machined alloy with diagonal cobalt stripes
    i.rrect(6.0, 8.0, 36.0, 8.5, 2.8, a[0], a[2], "v", sil_w=2.0)
    for sx in (11.0, 20.5, 30.0):
        stripe = [(sx, 8.2), (sx + 4.8, 8.2), (sx + 1.8, 16.4), (sx - 3.0, 16.4)]
        i.poly(stripe, c[1], c[2], "v", silhouette=False)
    # Recessed widescreen viewport
    i.rrect(9.0, 19.0, 30.0, 18.2, 1.8, "#101720", "#1E2936", "d", silhouette=False)
    # Crisp glowing cobalt/teal play triangle
    play = [(19.8, 22.2), (31.2, 28.1), (19.8, 34.0)]
    i.poly(play, t[0], c[1], "d", sil_w=2.0)
    return i


def signal():
    """Deep cobalt encrypted speech bubble with precision dashed outer ring."""
    i = Icon("signal")
    c, a, t = PAL["cobalt"], PAL["alloy"], PAL["teal"]
    # Outer precision dashed security halo (6 crisp alloy arc segments)
    for start in range(-20, 340, 60):
        if 110 <= start <= 160:
            continue  # leave clean space for bubble tail
        arc = [
            (24.0 + 18.8 * math.cos(math.radians(d)), 23.0 + 18.8 * math.sin(math.radians(d)))
            for d in range(start, start + 36, 12)
        ]
        i.line(arc, a[0], 2.5, silhouette=True, sil_w=4.8)
    # Solid cobalt speech bubble body + bottom-left tail
    tail = [(11.5, 31.0), (8.2, 40.2), (19.2, 36.2)]
    i.poly(tail, c[1], c[2], "d", sil_w=2.5)
    i.circle(24.0, 23.0, 14.2, c[0], c[2], "d", sil_w=2.6)
    # Unify tail fill cleanly inside bubble
    i.poly([(13.0, 29.8), (9.8, 38.0), (19.0, 34.4)], c[1], c[2], "d", silhouette=False)
    # Crisp white/teal encrypted message bars inside bubble
    i.line([(16.5, 20.2), (31.5, 20.2)], "#FFFFFF", 2.6, alpha=235)
    i.line([(16.5, 25.8), (27.0, 25.8)], t[0], 2.6, alpha=235)
    return i


def mail():
    """Machined crisp envelope with sculpted V-flap and emerald shield seal."""
    i = Icon("mail")
    p, c, e, a = PAL["paper"], PAL["cobalt"], PAL["emerald"], PAL["alloy"]
    # Envelope 3D extrusion + body
    i.rrect(5.5, 13.0, 37.0, 25.5, 3.0, p[2], p[3], "v", sil_w=2.5)
    i.rrect(5.5, 10.8, 37.0, 25.2, 3.0, p[0], p[1], "v", sil_w=2.4)
    # Subtle lower envelope fold creases
    i.line([(7.2, 34.2), (19.5, 23.8)], p[3], 1.5, alpha=170)
    i.line([(40.8, 34.2), (28.5, 23.8)], p[3], 1.5, alpha=170)
    # Cobalt-tinted upper triangular flap
    flap = [(6.4, 11.6), (41.6, 11.6), (24.0, 26.2)]
    i.poly(flap, c[0], c[2], "v", sil_w=2.0)
    i.line([(8.0, 12.2), (40.0, 12.2)], "#FFFFFF", 1.2, alpha=185)
    # Emerald security seal at flap apex
    i.circle(24.0, 25.5, 4.4, e[0], e[2], "d", sil_w=2.0)
    i.line([(22.2, 25.6), (23.5, 27.0), (26.0, 24.0)], "#FFFFFF", 1.5)
    return i


def feeds():
    """Folded broadsheet Daily Brief newspaper with masthead & photo block."""
    i = Icon("feeds")
    p, s, c, b = PAL["paper"], PAL["slate"], PAL["cobalt"], PAL["brass"]
    # Rear folded page tab on right
    i.rrect(32.5, 12.0, 9.5, 29.0, 2.2, p[2], p[3], "h", sil_w=2.3)
    # Front broadsheet slab
    i.rrect(6.0, 7.5, 31.0, 34.0, 2.6, p[0], p[1], "v", sil_w=2.5)
    # Bold dark newspaper masthead banner
    i.rrect(9.0, 10.5, 25.0, 5.2, 1.2, s[1], s[3], "v", silhouette=False)
    i.line([(12.0, 13.1), (31.0, 13.1)], b[0], 1.6)
    # Cobalt feature photo block (left column)
    i.rrect(9.0, 18.2, 12.5, 10.5, 1.2, c[0], c[2], "d", silhouette=False)
    # Right-column headline & body copy
    for ly in (19.6, 23.0, 26.4):
        i.line([(23.8, ly), (33.6, ly)], s[1], 1.8)
    # Bottom wide article lines
    for ly, lx2 in ((32.2, 33.6), (36.2, 28.0)):
        i.line([(9.2, ly), (lx2, ly)], s[0], 1.8, alpha=180)
    return i


def osk():
    """Machined alloy on-screen keyboard slab with sculpted 3D keycaps."""
    i = Icon("osk")
    a, s, t = PAL["alloy"], PAL["slate"], PAL["teal"]
    i.machined_slab(4.5, 11.5, 39.0, 25.0, 3.2, "alloy", depth=2.6)
    # Recessed key well
    i.rrect(7.2, 14.2, 33.6, 19.6, 1.8, s[2], s[3], "v", silhouette=False)
    # Row 1: 6 crisp keycaps
    for col in range(6):
        kx = 8.6 + col * 5.2
        i.rrect(kx, 15.6, 4.2, 4.2, 0.9, a[0], a[2], "v", silhouette=False)
    # Row 2: 5 offset keycaps
    for col in range(5):
        kx = 10.6 + col * 5.4
        i.rrect(kx, 21.4, 4.4, 4.2, 0.9, a[0], a[2], "v", silhouette=False)
    # Row 3: side modifiers + luminous teal spacebar
    i.rrect(8.6, 27.2, 5.8, 4.4, 0.9, a[1], a[2], "v", silhouette=False)
    i.rrect(15.8, 27.2, 16.4, 4.4, 1.0, t[0], t[2], "v", silhouette=False)
    i.rrect(33.6, 27.2, 5.8, 4.4, 0.9, a[1], a[2], "v", silhouette=False)
    return i


def cussh():
    """Anodized dark SSH terminal slab with emerald prompt & brass lock badge."""
    i = Icon("cussh")
    s, e, b, a = PAL["slate"], PAL["emerald"], PAL["brass"], PAL["alloy"]
    i.machined_slab(5.0, 7.5, 36.0, 29.0, 3.4, "slate", depth=2.6)
    # Subtle window title bar strip
    i.rrect(7.5, 10.0, 31.0, 4.2, 1.2, s[0], s[1], "v", silhouette=False)
    # Emerald ">_" shell prompt
    i.line([(10.5, 18.8), (16.5, 22.8), (10.5, 26.8)], e[0], 2.8)
    i.line([(18.8, 26.8), (24.5, 26.8)], e[0], 2.6)
    # Docked satin-brass security padlock badge at bottom-right
    shackle = [
        (31.2, 29.0), (31.2, 25.5), (33.0, 23.8), (36.0, 23.8), (37.8, 25.5), (37.8, 29.0),
    ]
    i.line(shackle, a[0], 2.6, silhouette=True, sil_w=5.0)
    i.rrect(28.0, 28.2, 13.0, 11.8, 2.2, b[0], b[2], "d", sil_w=2.2)
    i.circle(34.5, 33.8, 1.7, s[3], s[3], silhouette=False)
    return i


def neon_blast():
    """Vaporwave arcade arena starfighter over a glowing synth-grid horizon."""
    i = Icon("neon-blast")
    s, v, r, t, b = PAL["slate"], PAL["violet"], PAL["crimson"], PAL["teal"], PAL["brass"]
    # Deep midnight arcade bezel
    i.machined_slab(5.5, 5.5, 37.0, 37.0, 4.0, "slate", depth=2.4)
    # Retro sunset glow behind horizon
    i.circle(24.0, 24.0, 11.5, r[0], v[1], "v", silhouette=False)
    # Dark lower synth-grid plane
    i.rrect(7.8, 26.8, 32.4, 13.4, 1.8, "#161128", "#231742", "v", silhouette=False)
    # Glowing teal perspective grid lines
    i.line([(8.0, 27.0), (40.0, 27.0)], t[0], 1.4)
    i.line([(8.0, 32.5), (40.0, 32.5)], v[0], 1.0, alpha=180)
    for gx in (13.0, 24.0, 35.0):
        i.line([(24.0 + (gx - 24.0) * 0.45, 27.0), (gx, 39.8)], t[0], 1.1, alpha=200)
    # Crisp angular delta starfighter in center-top
    ship = [(24.0, 10.5), (34.5, 28.5), (24.0, 24.2), (13.5, 28.5)]
    i.poly(ship, "#FFFFFF", t[0], "v", sil_w=2.2)
    i.poly([(24.0, 10.5), (34.5, 28.5), (24.0, 24.2)], v[0], v[2], "v", alpha=165, silhouette=False)
    # Laser thruster flare
    i.line([(24.0, 25.5), (24.0, 32.5)], b[0], 2.4)
    return i


BUILDERS = [
    cubit_logo, workbench, console, logs, trace, doom, devices, files,
    gameboy, settings, inspector, mesa, boot, power, system, development,
    web, games, media, tools, clipboard, clip_text, clip_value, clip_mask,
    clip_pin, text, teapots, calculator, dictionary, thesaurus, agent,
    archive, wifi, battery, volume, volume_muted, bible, reference,
    zones, secrets,
    tasks, notes, clock, weather, calendar, screenshot, photos, music,
    audio_mixer, storage, docs, video, signal, mail, feeds, osk, cussh,
    neon_blast,
]


def ada_ident(name):
    return "Icon_" + "_".join(part.capitalize() for part in name.split("-"))


def emit_cvif_ada(icons, target_path):
    """Emit compact native Ada CVIF vector icon programs (CuBit.UI.Desktop_Vector_Icons)."""
    axis_map = {"s": "Solid", "v": "Vertical", "h": "Horizontal", "d": "Diagonal"}
    lines = [
        "------------------------------------------------------------------------------",
        "--  CuBit",
        "--  Generated by assets/desktop-icons/make.py; do not edit by hand.",
        "--",
        "--  @summary",
        f"--  Native CVIF vector icon programs for all {len(icons)} Precision Workstation icons",
        "------------------------------------------------------------------------------",
        "with CuBit.UI.Vector_Icons; use CuBit.UI.Vector_Icons;",
        "",
        "package CuBit.UI.Desktop_Vector_Icons with SPARK_Mode is",
    ]
    for ic in icons:
        ident = ada_ident(ic.name)
        lines.append(f"   {ident} : constant Command_Array := [")
        for idx, cmd in enumerate(ic.cvif):
            kind, pts, x, y, w, h, r, sw, c0, c1, gdir, alpha, sil_w = cmd
            axis = "Solid" if c0 == c1 else axis_map[gdir]
            parts = [f"Kind => {kind}"]
            if pts:
                v_items = ", ".join(f"{vi + 1} => ({fix(px)}, {fix(py)})" for vi, (px, py) in enumerate(pts))
                parts.append(f"Count => {len(pts)}")
                parts.append(f"Verts => [{v_items}, others => (0, 0)]")
            else:
                parts.append(f"X => {fix(x)}, Y => {fix(y)}")
                if kind == "Shape_RRect":
                    parts.append(f"W => {fix(w)}, H => {fix(h)}, Radius => {fix(r)}")
                elif kind == "Shape_Circle":
                    parts.append(f"Radius => {fix(r)}")
            if sw > 0:
                parts.append(f"Width => {fix(sw)}")
            parts.append(f"C0 => {ada_hex(c0)}, C1 => {ada_hex(c1)}, Axis => {axis}")
            if alpha != 255:
                parts.append(f"Alpha => {alpha}")
            if sil_w > 0:
                parts.append(f"Silhouette => {fix(sil_w)}")
            parts.append("others => <>")
            comma = "," if idx + 1 < len(ic.cvif) else ""
            lines.append("     (" + ", ".join(parts) + ")" + comma)
        lines.append("   ];")
    lines.append("end CuBit.UI.Desktop_Vector_Icons;")
    target_path.write_text("\n".join(lines) + "\n")
    print(f"wrote {target_path} ({len(icons)} native CVIF vector icon programs)")


def main():
    svg_dir = HERE / "svg"
    png_dir = HERE / "png"
    svg_dir.mkdir(exist_ok=True)
    png_dir.mkdir(exist_ok=True)

    icons = [build() for build in BUILDERS]
    for icon in icons:
        svg_path = svg_dir / f"{icon.name}.svg"
        svg_path.write_text(icon.svg())
        for size in SIZES:
            out = png_dir / f"{icon.name}-{size}.png"
            subprocess.run(
                ["rsvg-convert", "-w", str(size), "-h", str(size), str(svg_path), "-o", str(out)],
                check=True,
            )

    emit_cvif_ada(icons, ROOT / "userspace/lib/ui/cubit-ui-desktop_vector_icons.ads")
    print(f"wrote {len(icons)} Precision Workstation SVGs and {len(icons) * len(SIZES)} PNGs")


if __name__ == "__main__":
    main()
