#!/usr/bin/env python3
"""CuBit Precision Workstation desktop icons (CVIF v1 generator).

Every icon is authored once in CuBit's lightweight, script-free CVIF geometry
IR (bounded polygons <= 16 vertices, rounded rectangles, circles, polylines,
Bezier paths, solid or 2-stop linear gradients, and a deep-slate silhouette
underlay).

Outputs:
  1. assets/desktop-icons/cvif/<name>.cvif            (standalone .cvif v1 files)
  2. userspace/lib/ui/cubit-ui-desktop_vector_icons.ads (native Ada CVIF IR)

Run from the repository root inside nix develop:
  python3 assets/desktop-icons/make.py
  python3 tools/generate_desktop_icons.py
"""
import math
from pathlib import Path
import sys

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
sys.path.insert(0, str(ROOT / "tools"))
import cvif  # noqa: E402
VIEW = 48
INK = "#18222C"
UNIT_SCALE = 8  # 1/8-unit fixed-point for CVIF export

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

    def bezier_fill(self, x, y, segs, c0, c1=None, grad_dir="v", alpha=255, silhouette=True, sil_w=2.4):
        c1 = c1 or c0
        self.cvif.append(("Shape_Bezier_Fill", segs, x, y, 0, 0, 0, 0, c0, c1, grad_dir, alpha, sil_w if silhouette else 0.0))

    def bezier_stroke(self, x, y, segs, color, width=1.6, alpha=255, silhouette=False, sil_w=3.2):
        self.cvif.append(("Shape_Bezier_Stroke", segs, x, y, 0, 0, 0, width, color, color, "s", alpha, sil_w if silhouette else 0.0))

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
    """Direction A: Angled 2:1 isometric brass portfolio folder with peeking sheets."""
    i = Icon("files")
    b, p, t = PAL["brass"], PAL["paper"], PAL["teal"]
    # Wide folder facing front-right on 2:1 isometric plane (tab on upper-left)
    # Rear brass backing with upper-left index tab
    back = [
        (7.5, 13.5), (17.5, 9.2), (21.5, 11.2), (34.5, 6.5),
        (34.5, 29.0), (10.5, 39.5), (7.5, 37.5),
    ]
    i.poly(back, b[2], b[3], "v", sil_w=2.6)
    # Two crisp paper + cyan-tabbed sheets fanned neatly inside the folder
    sheet1 = [(11.5, 15.8), (36.0, 8.2), (36.0, 27.5), (11.5, 37.0)]
    i.poly(sheet1, t[0], t[1], "v", sil_w=1.7)
    sheet2 = [(13.0, 18.0), (38.0, 10.5), (38.0, 29.0), (13.0, 38.2)]
    i.poly(sheet2, p[0], p[1], "v", sil_w=1.7)
    # Wide angled brass front flap leaning slightly open toward viewer-right
    front = [(10.5, 39.5), (38.2, 28.8), (41.2, 13.8), (14.2, 22.8)]
    i.poly(front, b[0], b[2], "d", sil_w=2.6)
    # Dark brass spine edge along bottom-left fold
    spine = [(7.5, 13.5), (10.5, 39.5), (7.5, 37.5)]
    i.poly(spine, b[3], b[3], "v", silhouette=False)
    # Crisp white top-rim highlight along the front flap lip
    i.line([(14.8, 23.2), (40.2, 14.6)], "#FFFFFF", 1.35, alpha=195)
    return i


def settings():
    """Direction A: Angled 3/4 isometric machined steel gear with cyan jewel hub."""
    i = Icon("settings")
    a, t, s = PAL["alloy"], PAL["teal"], PAL["slate"]
    cx, cy = 24.0, 24.0
    teeth = 8

    # 3/4 tilted ellipse mapping (facing upper-left-front like Direction A)
    def gear_pt(ang, r, dx_off=0.0, dy_off=0.0):
        ca, sa = math.cos(ang), math.sin(ang)
        # Subtle 3/4 tilt foreshortening along 30-deg axis
        u = ca * r * 0.86 - sa * r * 0.18
        v = ca * r * 0.18 + sa * r * 0.96
        return (cx + dx_off + u, cy + dy_off + v)

    # Rear machined extrusion layer (deep steel depth)
    for dx_e, dy_e, col0, col1, sw in ((2.6, 1.8, a[2], a[3], 2.5), (0.0, 0.0, a[0], a[2], 2.1)):
        for k in range(teeth):
            a0 = k * (2 * math.pi / teeth) - 0.20
            a1 = k * (2 * math.pi / teeth) - 0.13
            a2 = k * (2 * math.pi / teeth) + 0.13
            a3 = k * (2 * math.pi / teeth) + 0.20
            tooth = [
                gear_pt(a0, 11.4, dx_e, dy_e),
                gear_pt(a1, 17.6, dx_e, dy_e),
                gear_pt(a2, 17.6, dx_e, dy_e),
                gear_pt(a3, 11.4, dx_e, dy_e),
            ]
            i.poly(tooth, col0, col1, "d", sil_w=sw)
        rim = [gear_pt(k * (2 * math.pi / 16), 13.0, dx_e, dy_e) for k in range(16)]
        i.poly(rim, col0, col1, "d", sil_w=sw)

    # Recessed dark steel bearing well + glowing cyan jewel center
    well = [gear_pt(k * (2 * math.pi / 16), 8.2) for k in range(16)]
    i.poly(well, s[1], s[3], "d", silhouette=False)
    jewel = [gear_pt(k * (2 * math.pi / 16), 5.8) for k in range(16)]
    i.poly(jewel, t[0], t[2], "d", sil_w=1.3)
    core = [gear_pt(k * (2 * math.pi / 12), 2.8) for k in range(12)]
    i.poly(core, "#FFFFFF", t[0], "d", alpha=210, silhouette=False)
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
    """Direction A: Angled 2:1 isometric oscilloscope wedge with live cyan trace."""
    i = Icon("trace")
    s, a, t, e, b = PAL["slate"], PAL["alloy"], PAL["teal"], PAL["emerald"], PAL["brass"]
    i.iso_box(-12, -10, -8, 24, 20, 14, (a[0], a[2]), (s[1], s[3]), (s[2], s[3]), ox=24, oy=25)
    # Recessed dark oscilloscope screen on left-front face
    LF = lambda u, v: left_face(-12, 10, -8, u, v, 24, 25)
    i.poly([LF(2.2, 2.2), LF(21.8, 2.2), LF(21.8, 11.8), LF(2.2, 11.8)], "#0D151D", "#080D13", "v", silhouette=False)
    i.line([LF(2.5, 7.0), LF(21.5, 7.0)], t[2], 0.9, alpha=120)
    # Crisp glowing oscilloscope spike trace
    wave = [
        LF(3.2, 7.0), LF(7.0, 7.0), LF(9.6, 10.8),
        LF(12.6, 3.4), LF(15.6, 9.6), LF(18.0, 7.0), LF(20.8, 7.0),
    ]
    i.line(wave, t[0], 2.0)
    pt = LF(15.6, 9.6)
    i.circle(pt[0], pt[1], 1.7, e[0], e[1], silhouette=False)
    # Brass tuning dial on right side face
    RF = lambda u, v: right_face(12, -10, -8, u, v, 24, 25)
    knob = RF(10.0, 7.0)
    i.circle(knob[0], knob[1], 2.6, b[0], b[2], "d", sil_w=1.4)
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
    """Direction A: Brushed-alloy privacy shield with frosted violet-cyan visor band."""
    i = Icon("clip-mask")
    a, v, t = PAL["alloy"], PAL["violet"], PAL["teal"]
    # Clean Bezier-curved machined alloy shield silhouette
    shield_segs = [
        {"kind": "Line_To", "x": 38.0, "y": 10.5},
        {"kind": "Cubic_To", "cx1": 38.0, "cy1": 24.0, "cx2": 33.5, "cy2": 34.5, "x": 24.0, "y": 42.5},
        {"kind": "Cubic_To", "cx1": 14.5, "cy1": 34.5, "cx2": 10.0, "cy2": 24.0, "x": 10.0, "y": 10.5},
        {"kind": "Close"},
    ]
    i.bezier_fill(24.0, 5.5, shield_segs, a[0], a[2], "d", sil_w=2.6)
    # Right-half subtle bevel shade for 3D faceted shield ridge
    right_half = [
        {"kind": "Line_To", "x": 36.2, "y": 11.4},
        {"kind": "Cubic_To", "cx1": 36.2, "cy1": 23.6, "cx2": 32.2, "cy2": 33.2, "x": 24.0, "y": 40.2},
        {"kind": "Close"},
    ]
    i.bezier_fill(24.0, 7.2, right_half, a[1], a[3], "v", alpha=145, silhouette=False)
    # Sleek angled frosted violet-cyan privacy redaction visor wrapping across front
    visor = [
        (6.0, 17.5), (41.5, 22.8), (41.5, 30.8), (6.0, 25.5),
    ]
    i.poly(visor, v[0], t[1], "h", alpha=235, sil_w=2.4)
    # Inner glowing cyan-white optical slit highlight along top of visor
    i.line([(7.5, 19.6), (39.8, 24.4)], "#FFFFFF", 1.6, alpha=215)
    i.line([(7.5, 23.8), (39.8, 28.6)], t[0], 1.4, alpha=190)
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
    """Direction A: Translucent cyan-teal glass globe with curved Bezier meridians & brass orbit."""
    i = Icon("web")
    t, c, b = PAL["teal"], PAL["cobalt"], PAL["brass"]
    # Rear half of angled brass orbital ring (behind globe)
    i.bezier_stroke(
        7.5, 30.2,
        [{"kind": "Cubic_To", "cx1": 4.2, "cy1": 23.0, "cx2": 32.5, "cy2": 10.5, "x": 40.5, "y": 17.8}],
        b[2], width=2.8, silhouette=True, sil_w=5.0,
    )
    # Translucent teal-cobalt glass sphere
    i.circle(24.0, 24.0, 15.2, t[0], c[2], "d", sil_w=2.6)
    # Soft top-left glass specular crescent
    i.circle(19.2, 18.2, 6.8, "#FFFFFF", t[0], "d", alpha=95, silhouette=False)
    # Curved Bezier latitude & longitude meridian arcs across sphere
    i.bezier_stroke(
        24.0, 9.2,
        [{"kind": "Cubic_To", "cx1": 15.2, "cy1": 15.5, "cx2": 15.2, "cy2": 32.5, "x": 24.0, "y": 38.8}],
        "#FFFFFF", width=1.25, alpha=180,
    )
    i.bezier_stroke(
        24.0, 9.2,
        [{"kind": "Cubic_To", "cx1": 32.8, "cy1": 15.5, "cx2": 32.8, "cy2": 32.5, "x": 24.0, "y": 38.8}],
        "#FFFFFF", width=1.25, alpha=160,
    )
    i.bezier_stroke(
        9.4, 23.5,
        [{"kind": "Quad_To", "cx1": 24.0, "cy1": 28.5, "x": 38.6, "y": 23.5}],
        "#FFFFFF", width=1.25, alpha=180,
    )
    i.bezier_stroke(
        11.8, 16.5,
        [{"kind": "Quad_To", "cx1": 24.0, "cy1": 20.5, "x": 36.2, "y": 16.5}],
        "#FFFFFF", width=1.0, alpha=130,
    )
    # Front half of gleaming angled brass orbital ring sweeping in front of globe
    i.bezier_stroke(
        40.5, 17.8,
        [{"kind": "Cubic_To", "cx1": 43.8, "cy1": 25.0, "cx2": 15.5, "cy2": 37.5, "x": 7.5, "y": 30.2}],
        b[0], width=3.0, silhouette=True, sil_w=5.2,
    )
    return i


def media():
    """Direction A: Angled 3D isometric dark-slate play prism with glowing cyan triangle."""
    i = Icon("media")
    s, a, t = PAL["slate"], PAL["alloy"], PAL["teal"]
    # Bold 3D extruded isometric play-button prism (thick anodized slate body + cyan face)
    # Rear extruded depth sides
    depth_top = [(11.0, 11.0), (15.5, 8.2), (40.5, 21.5), (36.0, 24.5)]
    depth_bot = [(36.0, 24.5), (40.5, 21.5), (40.5, 25.0), (15.5, 39.2), (11.0, 36.8)]
    i.poly(depth_top, a[1], s[0], "h", sil_w=2.5)
    i.poly(depth_bot, s[2], s[3], "v", sil_w=2.5)
    # Main front luminous cyan-teal bevelled play triangle
    front = [(11.0, 11.0), (36.5, 24.0), (11.0, 36.8)]
    i.poly(front, t[0], t[2], "d", sil_w=2.6)
    # Inner bevelled highlight facet
    inner = [(14.5, 16.0), (30.5, 24.0), (14.5, 32.0)]
    i.poly(inner, "#FFFFFF", t[0], "d", alpha=95, silhouette=False)
    i.line([(12.5, 12.6), (34.5, 23.8)], "#FFFFFF", 1.4, alpha=205)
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
    """Direction A: Isometric 3/4 space-marine armored helmet with glowing amber-crimson visor."""
    i = Icon("doom")
    s, b, c = PAL["slate"], PAL["brass"], PAL["crimson"]
    olive_hi, olive_mid, olive_dk = "#8D9B84", "#5F6E59", "#3B4737"
    # Curved armored helmet dome (3/4 facing lower-right)
    dome = [
        {"kind": "Cubic_To", "cx1": 10.5, "cy1": 9.0, "cx2": 24.5, "cy2": 5.5, "x": 35.5, "y": 11.5},
        {"kind": "Cubic_To", "cx1": 40.5, "cy1": 15.0, "cx2": 41.5, "cy2": 24.0, "x": 39.2, "y": 31.5},
        {"kind": "Line_To", "x": 34.0, "y": 39.5},
        {"kind": "Line_To", "x": 23.0, "y": 41.5},
        {"kind": "Line_To", "x": 11.5, "y": 34.5},
        {"kind": "Cubic_To", "cx1": 8.0, "cy1": 28.0, "cx2": 8.0, "cy2": 18.0, "x": 11.5, "y": 13.0},
        {"kind": "Close"},
    ]
    i.bezier_fill(11.5, 13.0, dome, olive_hi, olive_dk, "d", sil_w=2.8)
    # Central armored mohawk crest ridge
    crest = [(17.5, 9.2), (24.5, 7.6), (34.5, 13.5), (30.0, 17.0), (19.0, 12.8)]
    i.poly(crest, olive_hi, olive_mid, "d", silhouette=False)
    i.line([(18.8, 10.2), (31.5, 15.2)], "#D4E0CD", 1.3, alpha=170)
    # Lower dark-slate armored jaw & respirator chin guard
    jaw = [(18.5, 29.5), (30.5, 32.0), (39.0, 28.5), (34.2, 39.2), (23.2, 41.0), (16.2, 35.8)]
    i.poly(jaw, s[0], s[3], "v", silhouette=False)
    # Respirator grille slits
    for gx in (24.5, 28.2, 31.8):
        i.line([(gx, 34.2), (gx, 38.5)], "#0E141A", 1.5)
    # Angular glowing amber-crimson combat visor
    visor = [(18.8, 20.5), (29.8, 22.8), (38.8, 19.8), (37.4, 27.6), (29.8, 30.8), (19.6, 27.4)]
    i.poly(visor, b[0], c[1], "v", sil_w=1.8)
    # Razor hot specular gleam inside visor
    i.line([(21.2, 22.4), (29.5, 24.4), (36.8, 22.0)], "#FFF6CC", 1.4, alpha=210)
    return i


def teapots():
    """Direction A: Smooth cubic-Bezier porcelain Utah teapot with teal accent band."""
    i = Icon("teapots")
    a, p, t = PAL["alloy"], PAL["paper"], PAL["teal"]
    # Curved Bezier ear handle (right)
    i.bezier_stroke(
        33.5, 19.8,
        [{"kind": "Cubic_To", "cx1": 43.2, "cy1": 18.2, "cx2": 43.5, "cy2": 32.2, "x": 32.2, "y": 32.2}],
        a[1], width=3.2, silhouette=True, sil_w=5.6,
    )
    # Curved Bezier S-spout (left)
    i.bezier_stroke(
        14.2, 29.5,
        [{"kind": "Cubic_To", "cx1": 8.0, "cy1": 28.0, "cx2": 10.2, "cy2": 19.5, "x": 6.2, "y": 17.8}],
        a[1], width=3.4, silhouette=True, sil_w=5.8,
    )
    # Subtle pedestal foot ring
    i.rrect(16.2, 34.8, 15.6, 4.4, 2.2, a[2], a[3], "v", sil_w=2.2)
    # Plump smooth cubic-Bezier porcelain teapot body
    body = [
        {"kind": "Cubic_To", "cx1": 33.5, "cy1": 16.5, "cx2": 37.8, "cy2": 22.5, "x": 35.8, "y": 30.0},
        {"kind": "Cubic_To", "cx1": 34.4, "cy1": 35.2, "cx2": 29.8, "cy2": 37.2, "x": 24.0, "y": 37.2},
        {"kind": "Cubic_To", "cx1": 18.2, "cy1": 37.2, "cx2": 13.6, "cy2": 35.2, "x": 12.2, "y": 30.0},
        {"kind": "Cubic_To", "cx1": 10.2, "cy1": 22.5, "cx2": 14.5, "cy2": 16.5, "x": 24.0, "y": 16.5},
        {"kind": "Close"},
    ]
    i.bezier_fill(24.0, 16.5, body, p[0], a[2], "d", sil_w=2.6)
    # Delicate curved teal porcelain collar stripe
    i.bezier_stroke(
        14.6, 20.6,
        [{"kind": "Quad_To", "cx1": 24.0, "cy1": 23.6, "x": 33.4, "y": 20.6}],
        t[0], width=2.3,
    )
    # Domed lid + finial knob
    lid = [
        {"kind": "Cubic_To", "cx1": 17.5, "cy1": 13.0, "cx2": 30.5, "cy2": 13.0, "x": 31.8, "y": 17.6},
        {"kind": "Quad_To", "cx1": 24.0, "cy1": 19.6, "x": 16.2, "y": 17.6},
        {"kind": "Close"},
    ]
    i.bezier_fill(16.2, 17.6, lid, p[0], a[1], "d", sil_w=2.0)
    i.circle(24.0, 12.4, 2.6, a[0], a[2], "d", sil_w=2.0)
    # Soft glossy porcelain highlight on upper-left belly
    i.bezier_stroke(
        16.2, 24.0,
        [{"kind": "Quad_To", "cx1": 15.2, "cy1": 28.5, "x": 18.2, "y": 32.0}],
        "#FFFFFF", width=2.0, alpha=215,
    )
    return i


def book(name, fam, emblem_kind):
    """Direction A: Angled 2:1 isometric leather hardcover book with cream pages & brass clasps."""
    i = Icon(name)
    c, p, b = PAL[fam], PAL["paper"], PAL["brass"]
    P = lambda x, y, z: iso(x, y, z, 24.0, 25.5)

    # Bottom leather back-cover lip + cream page block + top leather cover
    i.iso_box(-10, -13, -6.5, 20, 26, 2.2, (c[2], c[3]), (c[2], c[3]), (c[3], c[3]),
              ox=24.0, oy=25.5, highlight=False, sil_w=2.6)
    # Recessed cream page block (visible along front-left and right fore-edge)
    i.iso_box(-9.2, -12.0, -4.5, 18.4, 24.4, 6.2, (p[0], p[1]), (p[1], p[2]), (p[0], p[2]),
              ox=24.0, oy=25.5, highlight=False, sil_w=2.0)
    # Crisp page edge lines along right fore-edge
    for pz in (-2.5, -0.5, 1.5):
        i.line([P(9.2, -11.2, pz), P(9.2, 11.4, pz)], p[3], 0.8, alpha=145)
    # Rounded dark leather spine along back-left (x=-10)
    i.iso_box(-10.5, -13.0, -6.5, 3.2, 26.0, 10.2, (c[1], c[2]), (c[2], c[3]), (c[2], c[3]),
              ox=24.0, oy=25.5, highlight=False, sil_w=2.2)
    # Main upper leather front cover slab
    i.iso_box(-10.0, -13.0, 1.5, 20.4, 26.2, 2.4, (c[0], c[2]), (c[1], c[2]), (c[2], c[3]),
              ox=24.0, oy=25.5, sil_w=2.4)

    # Brass corner clasps on front-right cover corners
    for cx_b, cy_b in ((10.4, 13.2), (10.4, -13.0)):
        clasp = P(cx_b - 1.2, cy_b + (-1.2 if cy_b > 0 else 1.2), 3.9)
        i.circle(clasp[0], clasp[1], 1.7, b[0], b[2], "d", silhouette=False)

    # Projected gold/brass emblem on the top cover face (z = 4.0)
    T = lambda u, v: top_face(-10.0, -13.0, 4.0, u, v, 24.0, 25.5)
    if emblem_kind == "cross":
        i.line([T(11.0, 6.0), T(11.0, 20.0)], b[0], 2.5)
        i.line([T(6.0, 10.5), T(16.0, 10.5)], b[0], 2.5)
    elif emblem_kind == "A":
        i.line([T(6.5, 19.5), T(11.0, 6.5), T(15.5, 19.5)], b[0], 2.3)
        i.line([T(8.2, 15.0), T(13.8, 15.0)], b[0], 1.8)
    elif emblem_kind == "arrows":
        i.line([T(6.5, 10.2), T(15.5, 10.2)], b[0], 2.1)
        i.line([T(13.0, 7.8), T(15.5, 10.2), T(13.0, 12.6)], b[0], 2.0)
        i.line([T(15.5, 16.5), T(6.5, 16.5)], b[0], 2.1)
        i.line([T(9.0, 14.1), T(6.5, 16.5), T(9.0, 18.9)], b[0], 2.0)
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
    """Direction A: Faceted 3D alloy & deep cyan-teal security shield with glowing core crystal."""
    i = Icon("zones")
    a, s, t = PAL["alloy"], PAL["slate"], PAL["teal"]
    # Outer brushed-alloy Bezier shield frame
    outer = [
        {"kind": "Line_To", "x": 39.2, "y": 10.2},
        {"kind": "Cubic_To", "cx1": 39.2, "cy1": 24.8, "cx2": 34.4, "cy2": 35.5, "x": 24.0, "y": 43.2},
        {"kind": "Cubic_To", "cx1": 13.6, "cy1": 35.5, "cx2": 8.8, "cy2": 24.8, "x": 8.8, "y": 10.2},
        {"kind": "Close"},
    ]
    i.bezier_fill(24.0, 4.8, outer, a[0], a[2], "d", sil_w=2.8)
    # Recessed dark-teal inner shield cavity (left lit half + right deep facet)
    inner_l = [
        {"kind": "Line_To", "x": 12.2, "y": 12.4},
        {"kind": "Cubic_To", "cx1": 12.2, "cy1": 23.8, "cx2": 16.0, "cy2": 32.8, "x": 24.0, "y": 39.2},
        {"kind": "Close"},
    ]
    i.bezier_fill(24.0, 8.4, inner_l, t[0], t[2], "v", silhouette=False)
    inner_r = [
        {"kind": "Line_To", "x": 35.8, "y": 12.4},
        {"kind": "Cubic_To", "cx1": 35.8, "cy1": 23.8, "cx2": 32.0, "cy2": 32.8, "x": 24.0, "y": 39.2},
        {"kind": "Close"},
    ]
    i.bezier_fill(24.0, 8.4, inner_r, t[2], t[3], "v", silhouette=False)
    # Faceted glowing cyan-white core crystal emblem
    crystal_outer = [(24.0, 15.2), (31.0, 21.8), (28.4, 30.2), (24.0, 32.8), (19.6, 30.2), (17.0, 21.8)]
    i.poly(crystal_outer, "#FFFFFF", t[0], "d", sil_w=1.8)
    i.poly([(24.0, 15.2), (31.0, 21.8), (28.4, 30.2), (24.0, 32.8)], t[0], t[1], "v", alpha=165, silhouette=False)
    i.poly([(24.0, 17.8), (27.8, 22.0), (24.0, 28.8), (20.2, 22.0)], "#FFFFFF", t[0], "d", alpha=210, silhouette=False)
    # Top shield rim specular highlight
    i.line([(10.5, 10.6), (24.0, 5.8), (37.5, 10.6)], "#FFFFFF", 1.3, alpha=190)
    return i


def secrets():
    """Direction A: Isometric 3D machined brass & dark-slate vault padlock with cyan LEDs."""
    i = Icon("secrets")
    a, b, s, t = PAL["alloy"], PAL["brass"], PAL["slate"], PAL["teal"]
    P = lambda x, y, z: iso(x, y, z, 24.0, 28.0)

    # Hardened brushed-steel U-shackle rising from top isometric face
    p_l_bot = P(-5.0, 0.0, 7.5)
    p_l_top = P(-5.0, 0.0, 16.5)
    p_r_top = P(5.0, 0.0, 16.5)
    p_r_bot = P(5.0, 0.0, 7.5)
    i.bezier_stroke(
        p_l_bot[0], p_l_bot[1],
        [
            {"kind": "Line_To", "x": p_l_top[0], "y": p_l_top[1]},
            {"kind": "Cubic_To",
             "cx1": p_l_top[0], "cy1": p_l_top[1] - 8.5,
             "cx2": p_r_top[0], "cy2": p_r_top[1] - 8.5,
             "x": p_r_top[0], "y": p_r_top[1]},
            {"kind": "Line_To", "x": p_r_bot[0], "y": p_r_bot[1]},
        ],
        a[1], width=4.6, silhouette=True, sil_w=7.6,
    )
    # Brushed steel top arch highlight
    i.bezier_stroke(
        p_l_top[0] + 0.5, p_l_top[1] - 1.0,
        [{"kind": "Cubic_To",
          "cx1": p_l_top[0] + 0.5, "cy1": p_l_top[1] - 7.8,
          "cx2": p_r_top[0] - 0.5, "cy2": p_r_top[1] - 7.8,
          "x": p_r_top[0] - 0.5, "y": p_r_top[1] - 1.0}],
        "#FFFFFF", width=1.4, alpha=195,
    )

    # Isometric machined brass vault body
    i.iso_box(-10, -7, -10, 20, 14, 18, (b[0], b[1]), (b[0], b[2]), (b[1], b[3]), ox=24.0, oy=28.0)

    # Dark anodized slate middle armor band wrapping left and right faces
    LF = lambda u, v: left_face(-10, 7, -10, u, v, 24.0, 28.0)
    RF = lambda u, v: right_face(10, -7, -10, u, v, 24.0, 28.0)
    i.poly([LF(0.0, 4.0), LF(6.0, 4.0), LF(6.0, 13.0), LF(0.0, 13.0)], s[1], s[3], "v", silhouette=False)
    i.poly([RF(8.0, 4.0), RF(14.0, 4.0), RF(14.0, 13.0), RF(8.0, 13.0)], s[2], s[3], "v", silhouette=False)

    # Crisp keyhole bore on front-left brass faceplate
    kh = LF(11.5, 10.5)
    i.circle(kh[0], kh[1], 2.2, "#0E141A", "#0E141A", silhouette=False)
    i.poly([LF(10.4, 9.8), LF(12.6, 9.8), LF(13.2, 4.5), LF(9.8, 4.5)], "#0E141A", "#0E141A", silhouette=False)

    # Two glowing cyan security LEDs on right slate armor band
    for lz in (10.5, 6.8):
        led = RF(11.0, lz)
        i.circle(led[0], led[1], 1.35, t[0], t[1], silhouette=False)
    return i


def tasks():
    """Direction A: Angled isometric telemetry meter deck with 3D rising utilization bars."""
    i = Icon("tasks")
    a, s, e, t, b = PAL["alloy"], PAL["slate"], PAL["emerald"], PAL["teal"], PAL["brass"]
    # Machined alloy base plinth
    i.iso_box(-13, -11, -10, 26, 22, 4.5, (a[0], a[2]), (a[1], a[2]), (s[1], s[2]), ox=24, oy=27)
    # Recessed dark meter well on top face
    T = lambda u, v: top_face(-13, -11, -5.5, u, v, 24, 27)
    i.poly([T(2.5, 2.5), T(23.5, 2.5), T(23.5, 19.5), T(2.5, 19.5)], "#101820", "#1A2530", "d", silhouette=False)
    # Three rising 3D isometric utilization columns (CPU emerald, Mem teal, I/O brass)
    i.iso_box(-9.5, -3.5, -5.5, 5.2, 7.0, 11.5, (e[0], e[1]), (e[1], e[2]), (e[2], e[3]), ox=24, oy=27, sil_w=1.8)
    i.iso_box(-2.2, -3.5, -5.5, 5.2, 7.0, 16.5, (t[0], t[1]), (t[1], t[2]), (t[2], t[3]), ox=24, oy=27, sil_w=1.8)
    i.iso_box(5.1, -3.5, -5.5, 5.2, 7.0, 8.5, (b[0], b[1]), (b[1], b[2]), (b[2], b[3]), ox=24, oy=27, sil_w=1.8)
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
    """Direction A: Glowing golden brass sun peeking behind a smooth cubic-Bezier cloud."""
    i = Icon("weather")
    b, p, a = PAL["brass"], PAL["paper"], PAL["alloy"]
    # Warm golden sun disk peeking behind upper-right of cloud
    i.circle(31.8, 16.8, 8.8, b[0], b[2], "d", sil_w=2.5)
    i.circle(30.0, 14.8, 4.2, "#FFF6D1", b[0], "d", alpha=165, silhouette=False)
    # Single unified smooth cubic-Bezier cumulus cloud (zero lumpy circle seams!)
    cloud = [
        {"kind": "Cubic_To", "cx1": 6.2, "cy1": 35.8, "cx2": 6.2, "cy2": 23.6, "x": 13.2, "y": 23.0},
        {"kind": "Cubic_To", "cx1": 13.8, "cy1": 15.2, "cx2": 25.5, "cy2": 13.5, "x": 29.8, "y": 20.2},
        {"kind": "Cubic_To", "cx1": 37.5, "cy1": 19.5, "cx2": 42.2, "cy2": 24.8, "x": 40.5, "y": 31.2},
        {"kind": "Cubic_To", "cx1": 39.6, "cy1": 34.5, "cx2": 36.8, "cy2": 35.8, "x": 33.0, "y": 35.8},
        {"kind": "Line_To", "x": 12.0, "y": 35.8},
        {"kind": "Close"},
    ]
    i.bezier_fill(12.0, 35.8, cloud, p[0], a[2], "v", sil_w=2.6)
    # Soft white upper billow sheen
    sheen = [
        {"kind": "Cubic_To", "cx1": 16.5, "cy1": 17.2, "cx2": 24.8, "cy2": 16.8, "x": 28.0, "y": 21.2},
        {"kind": "Quad_To", "cx1": 21.5, "cy1": 20.5, "x": 15.2, "y": 23.2},
        {"kind": "Close"},
    ]
    i.bezier_fill(15.2, 23.2, sheen, "#FFFFFF", "#FFFFFF", "v", alpha=190, silhouette=False)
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
    """Direction A: Isometric brushed-alloy rangefinder camera with centered cyan optic."""
    i = Icon("screenshot")
    a, s, t = PAL["alloy"], PAL["slate"], PAL["teal"]
    # Wide isometric rangefinder camera facing front-right (y spans wide, x is body depth)
    # Lower dark leatherette body + brushed-alloy upper top deck
    i.iso_box(-6, -12, -8, 12, 24, 10.5, (s[0], s[1]), (s[2], s[3]), (s[1], s[3]), ox=23.0, oy=26.5)
    i.iso_box(-6, -12, 2.2, 12, 24, 4.8, (a[0], a[1]), (a[1], a[2]), (a[0], a[2]), ox=23.0, oy=26.5, sil_w=2.2)
    # Shutter release & dial on top-left of alloy deck
    T = lambda u, v: top_face(-6, -12, 7.0, u, v, 23.0, 26.5)
    sh = T(6.0, 19.0)
    i.circle(sh[0], sh[1], 2.1, a[0], a[2], "d", sil_w=1.5)
    dial = T(6.0, 6.0)
    i.circle(dial[0], dial[1], 2.3, a[1], a[3], "d", sil_w=1.4)
    # Small optical viewfinder window on upper-right of wide right-front face
    RF = lambda u, v: right_face(6, -12, -8, u, v, 23.0, 26.5)
    i.poly([RF(16.5, 11.2), RF(21.2, 11.2), RF(21.2, 14.0), RF(16.5, 14.0)], s[2], s[3], "v", silhouette=False)
    # Protruding isometric camera lens barrel centered on the wide front-right face
    lens_back = RF(10.5, 6.5)
    lens_front = (lens_back[0] + 3.2, lens_back[1] + 1.8)
    i.circle(lens_back[0], lens_back[1], 8.2, a[2], s[2], "d", sil_w=2.5)
    i.circle(lens_front[0], lens_front[1], 7.8, a[0], a[2], "d", sil_w=2.3)
    i.circle(lens_front[0], lens_front[1], 5.6, s[2], s[3], "d", silhouette=False)
    i.circle(lens_front[0], lens_front[1], 4.0, t[0], t[2], "d", silhouette=False)
    i.circle(lens_front[0] - 1.3, lens_front[1] - 1.3, 1.4, "#FFFFFF", "#FFFFFF", alpha=225, silhouette=False)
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
    """Direction A: Isometric brushed-slate desktop mini hi-fi amp with EQ bars & brass knob."""
    i = Icon("music")
    s, a, t, e, b = PAL["slate"], PAL["alloy"], PAL["teal"], PAL["emerald"], PAL["brass"]
    # Isometric desktop amplifier chassis
    i.iso_box(-13, -10, -7, 26, 20, 11.5, (a[1], s[0]), (s[2], s[3]), (s[1], s[2]), ox=24, oy=26)
    # Top ventilation louver slots on left half of top deck
    T = lambda u, v: top_face(-13, -10, 4.5, u, v, 24, 26)
    for idx in range(4):
        vx = 4.0 + idx * 3.0
        i.line([T(vx, 3.5), T(vx, 12.0)], s[3], 1.2, alpha=185)
    # Gleaming machined brass volume knob on top-right
    knob = T(19.5, 7.0)
    i.circle(knob[0], knob[1] + 1.2, 3.4, b[2], b[3], "v", sil_w=1.8)
    i.circle(knob[0], knob[1], 3.2, b[0], b[2], "d", sil_w=1.6)
    # Dark recessed front EQ display on right-front face (facing viewer-right)
    RF = lambda u, v: right_face(13, -10, -7, u, v, 24, 26)
    i.poly([RF(2.0, 2.0), RF(15.5, 2.0), RF(15.5, 9.2), RF(2.0, 9.2)], "#0B1117", "#141D26", "v", silhouette=False)
    # 5 glowing equalizer spectrum bars (teal / emerald / brass)
    bars = [(3.4, 5.0, e[0]), (6.0, 7.2, t[0]), (8.6, 5.8, t[0]), (11.2, 7.8, b[0]), (13.8, 4.6, e[0])]
    for bu, bh, col in bars:
        i.line([RF(bu, 2.8), RF(bu, 2.8 + bh)], col, 1.8)
    # Mini chrome jack on far-right face
    jk = RF(17.8, 5.5)
    i.circle(jk[0], jk[1], 1.4, a[0], a[2], silhouette=False)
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
    """Direction A: Sleek 3D extruded cobalt-cyan speech bubble prism with emerald dot."""
    i = Icon("signal")
    c, t, e = PAL["cobalt"], PAL["teal"], PAL["emerald"]
    # 3D extruded rear-left depth bevel (angled in isometric-right plane)
    depth_segs = [
        {"kind": "Line_To", "x": 36.2, "y": 8.0},
        {"kind": "Quad_To", "cx1": 40.2, "cy1": 6.5, "x": 40.2, "y": 11.5},
        {"kind": "Line_To", "x": 40.2, "y": 27.5},
        {"kind": "Quad_To", "cx1": 40.2, "cy1": 31.5, "x": 36.5, "y": 33.2},
        {"kind": "Line_To", "x": 20.5, "y": 38.8},
        {"kind": "Line_To", "x": 13.0, "y": 42.5},
        {"kind": "Line_To", "x": 14.5, "y": 36.5},
        {"kind": "Line_To", "x": 10.5, "y": 37.8},
        {"kind": "Quad_To", "cx1": 7.5, "cy1": 38.8, "x": 7.5, "y": 34.8},
        {"kind": "Line_To", "x": 7.5, "y": 20.2},
        {"kind": "Quad_To", "cx1": 7.5, "cy1": 16.5, "x": 11.0, "y": 15.2},
        {"kind": "Close"},
    ]
    i.bezier_fill(11.0, 15.2, depth_segs, c[2], c[3], "v", sil_w=2.6)
    # Front luminous cobalt-cyan face shifted slightly right
    front_segs = [
        {"kind": "Line_To", "x": 37.5, "y": 8.6},
        {"kind": "Quad_To", "cx1": 40.4, "cy1": 7.6, "x": 40.4, "y": 11.4},
        {"kind": "Line_To", "x": 40.4, "y": 26.8},
        {"kind": "Quad_To", "cx1": 40.4, "cy1": 30.6, "x": 37.2, "y": 31.8},
        {"kind": "Line_To", "x": 21.5, "y": 37.4},
        {"kind": "Line_To", "x": 14.5, "y": 41.2},
        {"kind": "Line_To", "x": 16.0, "y": 35.2},
        {"kind": "Line_To", "x": 13.5, "y": 36.0},
        {"kind": "Quad_To", "cx1": 10.6, "cy1": 37.0, "x": 10.6, "y": 33.4},
        {"kind": "Line_To", "x": 10.6, "y": 19.8},
        {"kind": "Quad_To", "cx1": 10.6, "cy1": 16.4, "x": 13.8, "y": 15.2},
        {"kind": "Close"},
    ]
    i.bezier_fill(13.8, 15.2, front_segs, t[0], c[1], "v", sil_w=2.0)
    # Three crisp angled white encrypted message lines
    i.line([(16.0, 21.5), (31.5, 16.2)], "#FFFFFF", 2.2, alpha=235)
    i.line([(16.0, 26.5), (34.5, 20.2)], "#FFFFFF", 2.2, alpha=220)
    i.line([(16.0, 31.5), (27.5, 27.6)], "#FFFFFF", 2.2, alpha=205)
    # Crisp emerald verified dot in upper-right corner
    i.circle(35.8, 13.4, 2.3, e[0], e[2], "d", sil_w=1.2)
    return i


def mail():
    """Direction A: Angled 2:1 isometric folded crisp envelope with glowing teal wax seal."""
    i = Icon("mail")
    p, a, t = PAL["paper"], PAL["alloy"], PAL["teal"]
    # Standing isometric envelope leaning right-forward
    # Rear open envelope flap + peeking letter
    rear = [(9.5, 19.0), (24.5, 8.2), (38.8, 14.2), (38.8, 30.8), (9.5, 38.0)]
    i.poly(rear, a[1], a[2], "v", sil_w=2.6)
    letter = [(13.5, 19.2), (34.5, 11.5), (34.5, 24.5), (13.5, 31.5)]
    i.poly(letter, "#FFFFFF", p[1], "v", sil_w=1.6)
    # Front envelope face with crisp diagonal fold creases
    front = [(9.5, 19.0), (38.8, 14.2), (38.8, 30.8), (9.5, 38.0)]
    i.poly(front, p[0], p[2], "v", sil_w=2.4)
    # Left & bottom fold facets
    i.poly([(9.5, 38.0), (24.5, 24.5), (38.8, 30.8)], p[1], a[2], "v", silhouette=False)
    i.line([(9.8, 37.5), (24.5, 24.5), (38.4, 30.6)], a[3], 1.2, alpha=160)
    # Upper triangular folded flap meeting at center
    flap = [(9.5, 19.0), (38.8, 14.2), (24.5, 25.4)]
    i.poly(flap, "#FFFFFF", p[2], "v", sil_w=1.6)
    # Faceted glowing teal prism/wax seal centered on flap tip
    seal = [(24.5, 20.5), (28.5, 23.8), (27.2, 28.6), (22.2, 29.4), (20.5, 25.0)]
    i.poly(seal, t[0], t[2], "d", sil_w=1.8)
    i.poly([(24.5, 22.4), (26.6, 24.4), (24.5, 27.2), (22.4, 24.8)], "#FFFFFF", t[0], "d", alpha=190, silhouette=False)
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
    """Direction A: Isometric dark-slate terminal cube with emerald prompt & docked brass key."""
    i = Icon("cussh")
    s, a, e, b = PAL["slate"], PAL["alloy"], PAL["emerald"], PAL["brass"]
    # Isometric terminal cube (matches console DNA, shifted slightly left for docked key)
    i.iso_box(-10, -10, -9, 19, 19, 18, (s[0], s[1]), (s[2], s[3]), (s[1], s[2]), ox=21.5, oy=24.5)
    # Recessed dark screen on front-left face with glowing emerald ">_" prompt
    LF = lambda u, v: left_face(-10, 9, -9, u, v, 21.5, 24.5)
    i.poly([LF(2.0, 3.2), LF(17.0, 3.2), LF(17.0, 15.8), LF(2.0, 15.8)], "#0D141A", "#080D12", "v", silhouette=False)
    i.line([LF(4.2, 12.6), LF(8.5, 9.6), LF(4.2, 6.6)], e[0], 2.0)
    i.line([LF(10.0, 6.4), LF(14.8, 6.4)], e[0], 1.9)
    # Tiny emerald status LED below screen
    led = LF(14.8, 1.5)
    i.circle(led[0], led[1], 1.2, e[0], e[1], silhouette=False)

    # Gleaming machined brass security key docked into the right face of the terminal cube
    RF = lambda u, v: right_face(9, -10, -9, u, v, 21.5, 24.5)
    port = RF(9.5, 8.5)
    i.circle(port[0], port[1], 2.4, "#0C1218", "#0C1218", silhouette=False)
    # Key shaft + tooth extending right-downward from keyhole
    shaft = [
        (port[0] - 0.5, port[1] - 1.4), (port[0] + 6.5, port[1] + 2.2),
        (port[0] + 5.5, port[1] + 4.8), (port[0] - 1.2, port[1] + 1.2),
    ]
    i.poly(shaft, b[0], b[2], "v", sil_w=2.0)
    # Key bow (machined brass oval ring)
    bx, by = port[0] + 9.8, port[1] + 5.0
    i.circle(bx, by, 5.4, b[0], b[2], "d", sil_w=2.4)
    i.circle(bx + 0.8, by + 0.4, 2.0, "#18222C", "#18222C", silhouette=False)
    return i


def neon_blast():
    """Direction A: Isometric synthwave delta-wing starfighter with glowing violet-cyan trail."""
    i = Icon("neon-blast")
    v, t, c, b, a = PAL["violet"], PAL["teal"], PAL["crimson"], PAL["brass"], PAL["alloy"]
    # Twin glowing synthwave laser exhaust ribbons trailing down-left
    i.poly([(14.0, 29.0), (18.5, 32.5), (10.5, 42.0), (6.0, 38.5)], c[0], v[1], "v", alpha=215, sil_w=1.8)
    i.poly([(20.0, 32.0), (24.0, 34.5), (16.5, 42.5), (12.5, 40.0)], t[0], v[0], "v", alpha=215, sil_w=1.8)
    # Sleek angled isometric delta-wing starfighter
    left_wing = [(38.5, 8.5), (19.0, 25.5), (8.0, 22.5), (24.0, 14.0)]
    right_wing = [(38.5, 8.5), (34.0, 24.0), (24.5, 38.5), (21.5, 27.5)]
    fuselage = [(38.5, 8.5), (26.5, 29.0), (17.5, 31.5), (19.0, 23.0)]
    i.poly(left_wing, v[0], v[2], "d", sil_w=2.5)
    i.poly(right_wing, v[1], v[3], "d", sil_w=2.5)
    i.poly(fuselage, a[0], a[2], "d", sil_w=2.4)
    # Glowing cyan canopy cockpit
    canopy = [(32.5, 14.2), (27.8, 21.5), (23.2, 22.8), (25.5, 17.8)]
    i.poly(canopy, t[0], t[2], "d", sil_w=1.5)
    # Hot brass nose accent + specular leading edge
    i.line([(37.2, 9.8), (11.0, 22.2)], "#FFFFFF", 1.3, alpha=190)
    i.circle(17.5, 30.8, 2.2, b[0], c[0], "d", silhouette=False)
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
        ada_cmds = [c for c in ic.cvif if c[0] not in ("Shape_Bezier_Fill", "Shape_Bezier_Stroke")]
        if not ada_cmds:
            ada_cmds = [("Shape_Circle", [], 24.0, 24.0, 0, 0, 8.0, 0, PAL["alloy"][0], PAL["alloy"][2], "d", 255, 2.0)]
        lines.append(f"   {ident} : constant Command_Array := [")
        for idx, cmd in enumerate(ada_cmds):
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
            comma = "," if idx + 1 < len(ada_cmds) else ""
            lines.append("     (" + ", ".join(parts) + ")" + comma)
        lines.append("   ];")
    lines.append("end CuBit.UI.Desktop_Vector_Icons;")
    target_path.write_text("\n".join(lines) + "\n")
    print(f"wrote {target_path} ({len(icons)} native CVIF vector icon programs)")


def icon_to_cvif_commands(ic):
    """Convert an Icon's internal command tuples into tools/cvif.py dicts."""
    cmds = []
    for cmd in ic.cvif:
        kind, pts, x, y, w, h, r, sw, c0, c1, gdir, alpha, sil_w = cmd
        d = {
            "kind": kind,
            "c0": c0,
            "c1": c1,
            "axis": gdir,
            "alpha": alpha,
            "silhouette": sil_w,
            "width": sw,
        }
        if kind in ("Shape_Bezier_Fill", "Shape_Bezier_Stroke"):
            d["x"] = x
            d["y"] = y
            d["segs"] = pts
        elif pts:
            d["pts"] = pts
        else:
            d["x"] = x
            d["y"] = y
            if kind == "Shape_RRect":
                d["w"] = w
                d["h"] = h
                d["r"] = r
            elif kind == "Shape_Circle":
                d["r"] = r
        cmds.append(d)
    return cmds


def main():
    cvif_dir = HERE / "cvif"
    cvif_dir.mkdir(exist_ok=True)

    icons = [build() for build in BUILDERS]
    total_bytes = 0
    for icon in icons:
        blob = cvif.encode_single_icon(icon_to_cvif_commands(icon), ink=INK, tintable=False)
        out = cvif_dir / f"{icon.name}.cvif"
        out.write_bytes(blob)
        total_bytes += len(blob)

    emit_cvif_ada(icons, ROOT / "userspace/lib/ui/cubit-ui-desktop_vector_icons.ads")
    print(f"wrote {len(icons)} standalone .cvif icons to {cvif_dir} ({total_bytes} bytes total)")


if __name__ == "__main__":
    main()
