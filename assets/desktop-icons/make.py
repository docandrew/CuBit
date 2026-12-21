#!/usr/bin/env python3
"""CuBit Precision Workstation desktop icons (CVIF v1 generator).

Every icon is authored once in CuBit's lightweight, script-free CVIF geometry
IR (bounded polygons <= 16 vertices, rounded rectangles, circles, polylines,
Bezier paths, solid or 2-stop linear gradients, and a deep-slate silhouette
underlay).

Outputs:
  1. assets/desktop-icons/cvif/<name>.cvif            (standalone .cvif v1 files)
  2. userspace/lib/ui/cubit-ui-desktop_vector_icons.ads (native Ada CVIF IR)
  3. assets/desktop-icons/cubit-logo.svg            (scalable marketing mark)
  4. assets/symbols/default.cvif and userspace/lib/ui/cubit-ui-symbols.ads
  5. userspace/lib/ui/cubit-ui-stock_icons.ads (generated Ada references)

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
    def __init__(self, name, *, ink=INK):
        self.ink = ink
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

    def line(self, pts, color, width=1.6, alpha=255, silhouette=False, sil_w=3.8,
             *, end_color=None, grad_dir="s"):
        if silhouette:
            self.underlay.append(("line", pts, sil_w))
        self.layers.append(("line", pts, color, width, alpha))
        if len(pts) > 16:
            step = (len(pts) - 1) / 15.0
            pts = [pts[int(round(k * step))] for k in range(16)]
        self.cvif.append(("Shape_Polyline", pts, 0, 0, 0, 0, 0, width, color, end_color or color,
                          grad_dir, alpha, sil_w if silhouette else 0.0))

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

    def svg(self, size=VIEW):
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
            return " ".join(f"{px:.3f},{py:.3f}" for px, py in pts)

        for cmd in self.underlay:
            kind = cmd[0]
            if kind == "poly":
                _, pts, w = cmd
                body.append(
                    f'<polygon points="{pstr(pts)}" fill="{self.ink}" stroke="{self.ink}" '
                    f'stroke-width="{w:.3f}" stroke-linejoin="round"/>'
                )
            elif kind == "rrect":
                _, (x, y, bw, bh, r), w = cmd
                body.append(
                    f'<rect x="{x:.3f}" y="{y:.3f}" width="{bw:.3f}" height="{bh:.3f}" '
                    f'rx="{r:.3f}" ry="{r:.3f}" fill="{self.ink}" stroke="{self.ink}" '
                    f'stroke-width="{w:.3f}" stroke-linejoin="round"/>'
                )
            elif kind == "circle":
                _, (cx, cy, r), w = cmd
                body.append(
                    f'<circle cx="{cx:.3f}" cy="{cy:.3f}" r="{r:.3f}" fill="{self.ink}" '
                    f'stroke="{self.ink}" stroke-width="{w:.3f}"/>'
                )
            elif kind == "line":
                _, pts, w = cmd
                body.append(
                    f'<polyline points="{pstr(pts)}" fill="none" stroke="{self.ink}" '
                    f'stroke-width="{w:.3f}" stroke-linecap="round" stroke-linejoin="round"/>'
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
                    f'<rect x="{x:.3f}" y="{y:.3f}" width="{bw:.3f}" height="{bh:.3f}" '
                    f'rx="{r:.3f}" ry="{r:.3f}" fill="{fill}"/>'
                )
            elif kind == "circle":
                _, (cx, cy, r), c0, c1, gdir, alpha = cmd
                fill = make_grad(c0, c1, gdir, alpha)
                body.append(f'<circle cx="{cx:.3f}" cy="{cy:.3f}" r="{r:.3f}" fill="{fill}"/>')
            elif kind == "line":
                _, pts, color, w, alpha = cmd
                op = f' stroke-opacity="{alpha / 255.0:.3f}"' if alpha < 255 else ""
                body.append(
                    f'<polyline points="{pstr(pts)}" fill="none" stroke="{color}" '
                    f'stroke-width="{w:.3f}" stroke-linecap="round" stroke-linejoin="round"{op}/>'
                )

        return (
            f'<svg xmlns="http://www.w3.org/2000/svg" width="{size}" height="{size}" '
            f'viewBox="0 0 {VIEW} {VIEW}">\n<defs>{"".join(defs)}</defs>\n'
            + "\n".join(body) + "\n</svg>\n"
        )


# ---------------------------------------------------------------------------
# All 38 Precision Workstation Desktop Icons
# ---------------------------------------------------------------------------
def cubit_cube_profile(p, r):
    """Outer contour and front junction of the CuBit cube, in clockwise order."""
    hull = [p(-r, -r, r), p(r, -r, r), p(r, -r, -r),
            p(r, r, -r), p(-r, r, -r), p(-r, r, r)]
    return hull, p(r, r, r)


def cubit_logo():
    """Official CuBit mark. The same faces and bevels drive the marketing SVG."""
    i = Icon("cubit", ink="#000000")
    p = iso_camera(24, 24)
    ink = i.ink
    border, seam = 2.625, 1.875
    r = 10.625
    hull, center = cubit_cube_profile(p, r)
    t, tr, br, b, bl, tl = hull
    # Facets meet at the front corner of the solid. The narrow highlights
    # are inset along each of the three face planes.
    i.poly([t, tr, center, tl], "#CEAFFF", "#7E4BFC", silhouette=False)
    i.poly([tl, center, b, bl], "#9D65FF", "#5425D5", silhouette=False)
    i.poly([center, tr, br, b], "#3CFFE4", "#0085AD", silhouette=False)

    # Extend the bevels to the ink so no extra hairline appears at 16 px.
    a = r - 2
    i.poly([tl, t, tr, p(a, -a, r), p(-a, -a, r), p(-a, a, r)],
           "#F8ECFF", "#DAC1FF", silhouette=False)
    i.poly([tl, center, b, p(a, r, -r), p(a, r, a), p(-r, r, a)],
           "#E5BBFF", "#986CFF", silhouette=False)
    i.poly([tr, center, b, p(r, a, -r), p(r, a, a), p(r, -r, a)],
           "#BEFFF6", "#37CEEC", silhouette=False)
    i.poly([bl, tl, p(-a, r, r), p(-a, r, -a), p(r, r, -a), b],
           "#682ADD", "#36109F", silhouette=False)
    i.poly([br, tr, p(r, -a, r), p(r, -a, -a), p(r, r, -a), b],
           "#03CAB9", "#006786", silhouette=False)

    i.line([tl, center, tr], ink, seam)
    i.line([center, b], ink, seam)
    i.line(hull + [t], ink, border)
    return i


def workbench():
    """A little programming desk with a syntax-colored editor and a red mug."""
    i = Icon("workbench")
    project = iso_camera(19.375, 14.75)

    def p(x, y, z):
        return project(0.95 * x, 0.95 * y, 0.95 * z)

    def block(x, y, z, width, depth, height, top, front, side, outline=0):
        corners = [(x, y), (x + width, y), (x + width, y + depth), (x, y + depth)]
        a, b, c, d = [p(u, v, z + height) for u, v in corners]
        f, g, h = [p(u, v, z) for u, v in corners[1:]]
        i.poly([d, c, g, h], *front, silhouette=bool(outline), sil_w=outline)
        i.poly([b, c, g, f], *side, silhouette=bool(outline), sil_w=outline)
        i.poly([a, b, c, d], *top, grad_dir="d", silhouette=bool(outline), sil_w=outline)

    # Recessed blue supports under a thick maple top.
    for x in (1.875, 23.5):
        block(x, 2, -9.25, 4.5, 14.25, 6.25, ("#344D7D",),
              ("#5C94DF", "#2351A0"), ("#294880", "#183262"), 2.5)
    block(0, 0, -3, 30.5, 19.5, 3, ("#FFF3AC", "#FFB43B"),
          ("#FFB135", "#DE691A"), ("#C7701A", "#993B14"), 2.625)
    i.line([p(0.5, 19.5, 0), p(30.5, 19.5, 0), p(30.5, 0.5, 0)], "#FFE799", 0.875)

    block(9, 4.5, 0, 10, 6, 1, ("#859DB6", "#CBDFF3"), ("#526687",), ("#344363",))
    block(12, 5, 1, 4, 2, 4, ("#B3C4D9",), ("#586E8B",), ("#31405C",))

    # Upright display. The bezel and the code share the front plane.
    def screen(x, y):
        return p(x, 7.5, 16 - y)

    block(2.5, 5, 3.25, 24.5, 2.5, 12.75, ("#ADBFD4", "#798FA9"),
          ("#465674", "#283654"), ("#4E668A", "#263045"), 2.625)
    i.poly([screen(3.625, 1), screen(25.875, 1), screen(25.875, 11.5), screen(3.625, 11.5)],
           "#0C1833", "#162744", silhouette=False)
    for y, start, end, color in [(3, 6, 13, "#4EF6E2"), (3, 16, 20, "#FF79AE"),
                                 (6.25, 9, 21.75, "#FFCE65"), (9.5, 6, 15.5, "#8DABFF")]:
        i.line([screen(start, y), screen(end, y)], color, 1.625)

    # Low keyboard with staggered key rows.
    block(4.25, 11.875, 0, 16, 5.75, 1.625, ("#475879", "#23304A"),
          ("#9AACBF",), ("#5A7291",))
    for x, y, width in [(5, 12.5, 2.5), (8.5, 12.5, 2.5), (12, 12.5, 2.5),
                        (15.5, 12.5, 4), (5, 15, 3), (9, 15, 6.5), (16.5, 15, 3)]:
        i.poly([p(x, y, 1.625), p(x + width, y, 1.625),
                p(x + width, y + 1.875, 1.625), p(x, y + 1.875, 1.625)],
               "#FFFFFF", "#D5E3FA", silhouette=False)

    def cup(x, y, z):
        return p(25.375 + x, 12.25 + y, z)

    iso_disc(i, cup, 3.625, 0, 0, ("#DA8333", "#BA4F17"), (), outline=0)
    # The loop projects to the right, clear of the cup and the desk edge.
    handle = [cup(t, -t, z) for t, z in [(1.625, 4.625), (3, 4.625), (3.75, 3.75),
                                         (3.75, 2.5), (3, 1.5), (1.625, 1.5)]]
    i.line(handle, "#AF1932", 1.875)
    i.line(handle[:4], "#FF6651", 1)
    iso_disc(i, cup, 3, 0, 5.625, ("#FFF5DF", "#FFC9AD"), ("#FF624A", "#C21334"), outline=0)
    i.line([cup(0.25, 3, 3.875), cup(0.25, 3, 1.75)], "#FF9A74", 0.75)
    iso_disc(i, cup, 2.125, 5.625, 0, ("#4F241A", "#783A24"), (), outline=0)
    return i


def console():
    """Graphite terminal cube with a recessed phosphor display."""
    i = Icon("console")
    p = iso_camera(24, 24)

    # Keep all upright edges parallel, with narrow bevels at the corners.
    half, bevel = 10.875, 1.125
    end = half - bevel
    corners = [(-end, -half), (end, -half), (half, -end), (half, end),
               (end, half), (-end, half), (-half, end), (-half, -end)]
    top = [p(x, y, half) for x, y in corners]
    base = [p(x, y, -half) for x, y in corners]
    i.poly(top[1:7] + base[6:0:-1], "#53647B", "#101B2D", sil_w=2.625)
    i.poly([top[2], top[3], base[3], base[2]], "#405674", "#1B273E", "d", silhouette=False)
    i.poly([top[4], top[5], base[5], base[4]], "#333F58", "#152438", silhouette=False)
    i.poly(top, "#9BAFC6", "#4A6079", "d", sil_w=2.625)
    i.line(top[2:6], "#B7CBE3", 0.875, alpha=190)

    def face(x, y):
        return p(x, half, -y)

    def glass(w, h, b):
        return [face(x, y) for x, y in [
            (-w+b, -h), (w-b, -h), (w, -h+b), (w, h-b),
            (w-b, h), (-w+b, h), (-w, h-b), (-w, -h+b)]]

    i.poly(glass(9.25, 9, 1), "#080F1C", "#647C9B", silhouette=False)
    i.poly(glass(8.75, 8.25, 1), "#040E20", "#063638", silhouette=False)
    i.poly([face(-8.75, -7.25), face(-7.75, -8.25), face(2.5, -8.25),
            face(-4.5, 8.25), face(-7.75, 8.25), face(-8.75, 7.25)],
           "#77B5E3", alpha=36, silhouette=False)

    prompt = [face(-5.25, -4.5), face(-0.75, 0), face(-5.25, 4.5)]
    cursor = [face(1.75, 4.5), face(6, 4.5)]
    for stroke, color in [(prompt, "#60FFAA"), (cursor, "#62F7FF")]:
        i.line(stroke, "#00FFC4", 4.75, alpha=42)
        i.line(stroke, color, 2.625)

    # A single power indicator on the side, clear of the prompt.
    i.line([p(half, 6.75, -7.5), p(half, 2.75, -7.5)], "#0A1322", 2.625)
    i.line([p(half, 6.75, -7.5), p(half, 2.75, -7.5)], "#40FDD6", 1.25)
    return i


def files():
    """An open tabbed folder with a teal divider, loose pages and a folded gusset."""
    i = Icon("files")
    project = iso_camera(17, 24)
    brass, teal = PAL["brass"], PAL["teal"]

    # Run the spine along world X so the front opens towards the lower left.
    def p(depth, along, z):
        return project(along, depth, z)

    back = [(0, 0), (31, 0), (31, 24), (30, 25), (20, 25), (17, 19), (1, 19), (0, 18)]
    i.poly([p(0, y, z) for y, z in back], "#FFCB54", "#9E460C", sil_w=2.75)
    i.line([p(0, 30, 24.25), p(0, 20.5, 24.25), p(0, 17.5, 18.25), p(0, 1.5, 18.25)],
           "#FFF0A3", 1.125)

    # Each leaf leans farther out of the folder than the one behind it.
    for foot, tip, h, light, dark in [(2, 4, 20, teal[0], teal[2]),
                                      (4, 7.5, 20.5, "#FFFFFF", "#ACBFD0"),
                                      (6, 10.5, 19.5, "#FFFFFF", "#C4D7E8")]:
        page = [p(foot, 1, 1), p(foot, 30, 1), p(tip, 30, h), p(tip, 1, h)]
        i.poly(page, light, dark, sil_w=2)
        i.line(page[1:], "#29475B", 1.125)
    i.line([p(10.5, 28, 18), p(10.5, 18, 18)], "#75AEC9", 1)

    # Two planes meet in a valley fold at the near end.
    spine = p(3.75, 30, 10.5)
    i.poly([p(0, 31, 0), p(0, 31, 14), spine, p(4, 31, 0)], "#C5791B", "#874913", sil_w=2.5)
    i.poly([p(4, 31, 0), spine, p(12.5, 31, 14.5), p(8, 31, 0)], brass[1], brass[3], sil_w=2.5)

    i.line([p(0, 31, 14), spine, p(12.5, 31, 14.5)], "#8A4B12", 1.25)
    i.line([p(12.25, 31, 14), p(4, 30, 10)], "#FFD778", 0.875)

    def cover(y, z):
        return p(8 + 6 * z / 19.5, y, z)

    rim = [(0, 0), (31, 0), (31, 18.5), (30, 19.5), (1, 19.5), (0, 18.5)]
    i.poly([cover(y, z) for y, z in rim], "#FFF18B", "#F58D12", "d", sil_w=2.75)
    i.line([cover(31, 0.75), cover(31, 18.5), cover(30, 19.5), cover(1, 19.5)],
           "#81420F", 1.5)
    i.line([cover(29.5, 18.25), cover(1.5, 18.25), cover(1, 17)], "#FFF9CC", 1.25)
    i.line([cover(29.5, 1.5), cover(1.5, 1.5)], "#BE6313", 1.25)
    i.poly([cover(26, 14), cover(16, 14), cover(16, 9.5), cover(26, 9.5)],
           "#A55C18", silhouette=False)
    i.poly([cover(26, 14.75), cover(16, 14.75), cover(16, 10.5), cover(26, 10.5)],
           "#FFFDF0", "#FFE8A6", silhouette=False)
    return i


def settings():
    """Sixteen-tooth helical steel gear lying flat, with a recessed bore."""
    i = Icon("settings")
    depth = 6.25
    project = iso_camera(24, 24 - depth / 2)

    def polar(deg, radius, z=0):
        angle = math.radians(deg)
        return project(radius * math.cos(angle), radius * math.sin(angle), z)

    # Each tooth spans two flanks and a flat crown on the horizontal plane.
    # Centre a gap on the viewing axis so no tooth is seen edge-on.
    profile = [(k * 22.5 + 11.25 + a, r) for k in range(16)
               for a, r in [(-6.75, 12.75), (-4.5, 16.125), (4.5, 16.125), (6.75, 12.75)]]
    top = [polar(a, r) for a, r in profile]

    # Sample each helix at five axial positions. The crown and root
    # turn through the same angle, but sweep different distances.
    twist = 10.5
    rails = [[polar(a + twist * t / 4, r, -depth * t / 4) for t in range(5)]
             for a, r in profile]

    # Test the projected winding halfway down each tooth. Paint distant
    # faces first, using the midpoint normal for the steel shading.
    walls = []
    for k, edge in enumerate(rails):
        j = (k + 1) % len(rails)
        other = rails[j]
        dx, dy = other[2][0] - edge[2][0], other[2][1] - edge[2][1]
        sx, sy = [edge[-1][n] + other[-1][n] - edge[0][n] - other[0][n]
                  for n in range(2)]
        if dx * sy - dy * sx < 0:
            walls.append((edge[2][1] + other[2][1], k, j, dy / math.hypot(dx, dy)))
    for _, k, j, slope in sorted(walls):
        # Separate the polished crowns from the flanks in the tooth gaps.
        if k % 4 == 3:
            colors = ("#344E69", "#182739")
        elif k % 2 == 0:
            colors = ("#617E9D", "#263D55") if slope < 0 else ("#465F7D", "#1C2F47")
        elif slope < 0:
            colors = ("#AAC6E1", "#58799A")
        else:
            colors = ("#92AECD", "#3E5C7C")
        i.poly(rails[k] + rails[j][::-1], *colors, "v", sil_w=2.625)

    # Match the vertical gradient across the separate top polygons.
    def steel(y):
        t = max(0, min(1, (y - 8.75) / 24.25))
        return "#" + "".join(f"{round(a + (b - a) * t):02X}"
                             for a, b in [(248, 150), (253, 173), (255, 199)])

    def face(points):
        heights = [y for x, y in points]
        i.poly(points, steel(min(heights)), steel(max(heights)), sil_w=2.625)

    # Pair the teeth to keep each polygon under CVIF's 16-vertex limit.
    for k in range(0, len(top), 8):
        face(top[k:k+8] + [top[(k+8) % len(top)], project(0, 0, 0)])
    face([polar(k * 22.5, 12.625) for k in range(16)])

    # A fine glint along the eight front tooth crowns.
    for k in range(-7, 22, 4):
        i.line(top[k:k+2], "#EAF6FF", .75, alpha=175)

    # The front lip of the bore hides the near edge of the recessed floor.
    for r, light, dark in [(7.5, "#8296AD", "#F7FDFF"), (6.375, "#24364C", "#7089A1")]:
        i.poly([polar(k * 22.5, r) for k in range(16)], light, dark, silhouette=False)
    recess = 2.75
    arc = math.degrees(math.acos(recess / (math.sqrt(2) * 6.375)))
    floor = [polar(mid + arc * (k / 4 - 1), 6.375, z)
             for mid, z in [(-135, -recess), (45, 0)] for k in range(8)]
    i.poly(floor, "#111C2A", "#283B51", silhouette=False)
    return i


def devices():
    """PCI expansion card with a keyed edge connector and a single vertical slot."""
    i = Icon("devices")
    project = iso_camera(8.25, 5.75)

    def p(u, v, h):
        return project(u, -v, -h)

    def face(points, depth=0):
        return [p(u, depth, h) for u, h in points]

    # The board is vertical, with its component side facing down-left.
    i.poly([p(0, 0, 0), p(0, 2.25, 0), p(32, 2.25, 0), p(32, 0, 0)],
           "#B5FFAE", "#36E299", "h", sil_w=3)
    i.poly(face([(0, 0), (32, 0), (32, 20), (27, 20), (27, 23.5),
                 (21, 23.5), (21, 20), (19, 20), (19, 23.5), (3, 23.5),
                 (3, 20), (0, 20)]), "#36DF80", "#00634F", "v", sil_w=3)
    i.line(face([(0, 0), (30, 0)]), "#AAFFB7", .75)
    for u in (3.375, 6, 8.625, 11.25, 13.875, 16.5, 21.5, 24.25):
        i.poly(face([(u, 19), (u+2, 19), (u+2, 23.5), (u, 23.5)]),
               "#FFFE95", "#FF990C", silhouette=False)

    # Etched traces and solder joints around the controller.
    for track in [[(2.25, 4), (4, 4), (7, 7), (11, 7)],
                  [(2.25, 10), (11, 10)], [(2.25, 16), (4, 16), (7, 13), (11, 13)],
                  [(19, 8), (22, 8), (25, 5)], [(19, 11), (26, 11)],
                  [(19, 14), (22, 14), (24, 16)]]:
        i.line(face(track), "#8CFFAB", .875)
    for u, h in [(2.25, 4), (2.25, 10), (2.25, 16)]:
        i.circle(*p(u, 0, h), 1.125, "#FFFFA3", "#FFB513", silhouette=False)

    for u in (11, 14, 17):
        i.line(face([(u, 1.875), (u, 18.125)]), "#DCFFF6", 1.375)
    for h in (7, 10, 13):
        i.line(face([(5.625, h), (23, h)]), "#E4FFF8", 1.5)
    chip = [(9.5, 4.5), (20.5, 4.5), (20.5, 15.5), (9.5, 15.5)]
    a, b, c, d = face(chip)
    e, f, g, k = face(chip, -1.875)
    i.poly([a, b, f, e], "#778EA8", "#415575", silhouette=False)
    i.poly([b, c, g, f], "#14203A", "#070E21", silhouette=False)
    i.poly([e, f, g, k], "#334561", "#10192D", "d", silhouette=False)
    i.circle(*p(12, -1.875, 7), 1.125, "#ECFFFF", "#80D1F9", silhouette=False)

    # Folded mounting bracket at the end of the board.
    def plate(u, v0, v1, top, bottom):
        return [p(u, v0, top), p(u, v1, top), p(u, v1, bottom), p(u, v0, bottom)]

    near, far = -2.25, 4.25
    top, bottom = -3.5, 20
    bracket = plate(32, near, far, top, bottom)
    a, b, c, d = bracket
    i.poly([p(29, near, top), p(29, far, top), b, a], "#FFFFFF", "#BDDAF3", sil_w=3)
    i.poly([p(31, near, top), a, d, p(31, near, bottom)], "#7793B1", "#3B506D", sil_w=3)
    i.poly(bracket, "#EBF7FF", "#859BB5", "d", sil_w=3)
    i.line([a, b], "#FFFFFF", .875)

    i.poly(plate(32, .125, 1.875, 2.5, 14), "#05090F", silhouette=False)
    return i


def logs():
    """Three stacked paper logs, with a dark seam between each pair."""
    i = Icon("logs")
    paper = (("#FFFFFF", "#E5F0FC"), ("#F1F8FF", "#B1C8E2"), ("#ADC6E1", "#6786AF"))

    # Preserve the original 2:1 silhouette. The exposed front edges need
    # their own ink because the CVIF silhouette pass sits behind all sheets.
    blue = (("#85CDFF", "#3793FF"), ("#4CAFFF", "#185ACD"), ("#2365D1", "#142E80"))
    aqua = (("#A1FFEF", "#28E6DE"), ("#51F5D9", "#0EB9C0"), ("#10B5C3", "#006980"))
    for z, colors in zip((-7, -1.5, 4), (blue, aqua, paper)):
        i.iso_box(-12, -11, z, 24, 22, 3, *colors, highlight=False, sil_w=3.125)
        if z > -7:
            i.line([iso(-12, 11, z), iso(12, 11, z), iso(12, -11, z)], INK, 1.5)
        i.line([iso(12, 11, z), iso(12, 11, z + 3)], "#48668B", 0.875)

    for row, (color, end) in enumerate((("#F03951", 8.5), ("#FF970D", 6),
                                        ("#008BF3", 9), ("#00AF7D", 7))):
        y = -7.25 + row * 4.75
        i.line([iso(-8.5, y, 7), iso(-4, y, 7)], color, 2.625)
        i.line([iso(-0.875, y, 7), iso(end, y, 7)], "#304764", 1.875)
    return i


def trace():
    """Portable bench oscilloscope with a phosphor trace and two tuning knobs."""
    i = Icon("trace")
    project = iso_camera(24, 24)

    def p(x, y, z):
        # Centre the 36 × 13 × 21 case with room for the outer stroke.
        return project((x - 18) * 0.95, (y - 6.5) * 0.95, (z - 10.5) * 0.95)

    # Extrude the clipped front panel back along the depth axis.
    def panel(y, x0, z0, x1, z1, r):
        return [p(x, y, z) for x, z in [
            (x0, z1 - r), (x0 + r, z1), (x1 - r, z1), (x1, z1 - r),
            (x1, z0 + r), (x1 - r, z0), (x0 + r, z0), (x0, z0 + r)]]

    back = panel(0, 0, 0, 36, 21, 2)
    front = panel(13, 0, 0, 36, 21, 2)
    for k, colors in enumerate([("#FFF2AA", "#FFD455"), ("#FFF092", "#FFBC25"),
                                ("#FFC237", "#E4750A"), ("#EC8614", "#A0390A"),
                                ("#B44912", "#752616")]):
        i.poly([back[k], back[k + 1], front[k + 1], front[k]], *colors, sil_w=3.125)
    i.poly(front, "#FFE773", "#FF9712", sil_w=3.125)
    i.line(front[:4], "#FFF7BD", 1.125)
    i.line([front[3], front[4]], "#AF4A0F", 1.125)
    for x in (7, 10, 13, 16, 19):
        i.line([p(x, 4, 21), p(x, 9, 21)], "#9B5317", 1.25)

    # Narrow seam where the wraparound metal case meets the faceplate.
    i.line([p(34, 10.5, 21), p(36, 10.5, 19), p(36, 10.5, 2), p(34, 10.5, 0)],
           "#A34815", 0.75, alpha=170)

    def face(x, z):
        return p(x, 13, z)

    # The grid and signal share the plane of the inset glass.
    bezel = panel(13, 1.5, 1.75, 27.125, 19.25, 1.875)
    i.poly(bezel, "#324663", "#11152A", silhouette=False)
    i.line(bezel + [bezel[0]], INK, 1.125)
    i.poly(panel(13, 3, 3.25, 25.625, 17.75, 1.375), "#104963", "#04152E", silhouette=False)
    for x in (8.75, 14.625, 20.5):
        i.line([face(x, 3.75), face(x, 17.25)], "#50DBD9", 0.5, alpha=85)
    for z in (7, 10.5, 14):
        i.line([face(3.5, z), face(25.125, z)], "#50DBD9", 0.5, alpha=85)
    wave = [face(x, z) for x, z in [(4.25, 10.5), (8.25, 10.5), (11.25, 16),
                                     (15.25, 5.25), (19.25, 13.5), (21.75, 10.5), (24.25, 10.5)]]
    i.line(wave, "#00FFB0", 3.375, alpha=70)
    i.line(wave, "#50FF9D", 1.875)

    for z, colors in [(14.5, ("#FFFFFF", "#9BB6CE")), (6.5, ("#FF956B", "#EF2928"))]:
        def knob(u, v, depth):
            return p(32 + u, 13 + depth, z + v)

        iso_disc(i, knob, 3.375, 0, 0, (INK, INK), None, outline=0)
        iso_disc(i, knob, 2.625, 0, 1.75, colors, ("#43516A", INK), outline=0)
        i.line([knob(0, 0, 1.75), knob(0.875, 1.5, 1.75)], INK, 0.875)
    return i


def system():
    """Silver workstation tower with a vented graphite side panel."""
    i = Icon("system")
    p = iso_camera(25.75, 27.25)

    # The folded metal cover wraps around the top of the chassis.
    def shell(y):
        return [p(x, y, z) for x, z in [(0, 23.5), (2, 25.5), (15, 25.5),
                                         (17, 23.5), (17, 1.5), (15.5, 0),
                                         (1.5, 0), (0, 1.5)]]

    back, front = shell(0), shell(21)
    for k, paint in enumerate([("#E7F2FF", "#ABC0D6"), ("#FAFEFF", "#B6CDE7"),
                               ("#AEC5E0", "#6780A1"), ("#586B80", "#263448"),
                               ("#263349", "#121C2F")]):
        i.poly([back[k], back[k + 1], front[k + 1], front[k]], *paint, sil_w=3.125)

    # A narrow seam separates the drive fascia from the graphite side panel.
    def side(y, z):
        return p(17, y, z)

    i.line([side(19.5, 23.5), side(19.5, 1.5)], INK, 1.125)
    for z in (19, 16.25, 13.5):
        i.line([side(3.5, z - 0.625), side(12, z - 0.625)], "#92A7BF", 1, alpha=115)
        i.line([side(3.5, z), side(12, z)], "#1B2739", 1.25)

    # Front panel with two dark drive slots and an amber activity light.
    def face(x, z):
        return p(x, 21, z)

    i.poly(front, "#F7FCFF", "#9DB5D1", sil_w=3.125)
    i.line(front[:4], "#FFFFFF", 0.875, alpha=185)
    i.poly([face(0, 3.5), face(17, 3.5)] + front[4:], "#4D627E", "#202E48", silhouette=False)
    for z in (21, 17):
        i.line([face(3, z), face(14, z)], INK, 2)
    i.line([face(11.75, 14.5), face(14, 14.5)], "#FF7616", 1.375)

    return i


def development():
    """Developer's toolkit with a red steel lid and a painted code symbol."""
    i = Icon("development")
    p = iso_camera(15.375, 22.375)

    # The lid and case share the same clipped corners and vertical edges.
    def rim(z):
        return [p(x, y, z) for x, y in [(0, 2), (2, 0), (32, 0), (34, 2),
                                         (34, 12), (32, 14), (2, 14), (0, 12)]]

    base, belt, lid = rim(0), rim(14.5), rim(20)
    for low, high, paints in [
            (base, belt, [("#C32530", "#740E20"), ("#EE343B", "#9D0B19"),
                          ("#FF4045", "#AF0B1D")]),
            (belt, lid, [("#E12930", "#890D18"), ("#FF5555", "#C81D20"),
                         ("#FF534B", "#D51721")])]:
        for k, colors in enumerate(paints, 3):
            i.poly([low[k], low[k + 1], high[k + 1], high[k]], *colors, sil_w=3)
        i.poly([low[6], low[7], high[7], high[6]], *paints[1], sil_w=3)
    i.poly(lid, "#FF9181", "#F52A31", sil_w=3)
    i.line(lid[4:], "#FFD5BB", 1.125)
    i.line(belt[3:], INK, 1.25)
    i.line(base[3:7], "#720E1A", 1.125)

    # Raised U-shaped grip, extruded through the depth of the lid.
    def grip(y):
        return [p(x, y, z) for x, z in [(8.5, 20), (8.5, 25.5), (10, 27), (24, 27),
                                         (25.5, 25.5), (25.5, 20), (22.5, 20), (22.5, 24),
                                         (11.5, 24), (11.5, 20)]]

    back, front = grip(5.5), grip(8.5)
    i.poly([p(8.5, 8.5, 20), p(25.5, 8.5, 20), p(29, 6, 20), p(12, 6, 20)],
           "#770013", alpha=105, silhouette=False)
    i.poly([back[2], back[3], front[3], front[2]], "#91A7BE", "#566A83", sil_w=2.5)
    for k in (1, 3, 4, 8):
        i.poly([back[k], back[k + 1], front[k + 1], front[k]], "#44556B", INK, sil_w=2.5)
    i.poly(front, "#34445A", "#111929", sil_w=2.5)

    def face(x, z):
        return p(x, 14, z)

    for x in (5, 29):
        clasp = [face(x + u, z) for u, z in [(-1.875, 17.5), (1.875, 17.5),
                                              (1.875, 12.5), (-1.875, 12.5)]]
        i.poly(clasp, "#FFFFFF", "#91A7BF", silhouette=False)
        i.line(clasp + [clasp[0]], INK, 0.875)
        i.line([face(x - 1, 16.125), face(x + 1, 16.125)], "#FFFFFF", 1.125)

    # Named associations in both Ada and CCL use the => token.
    for z in (4.875, 9.625):
        i.line([face(7.875, z), face(16.25, z)], "#FAFFFF", 2.5)
    i.line([face(20.75, 11.625), face(26.5, 7.25), face(20.75, 2.875)], "#FFE8AE", 2.5)
    return i


def archive(*, zipped=True):
    """A file carton shared by the zipped archive and plain TAR artwork."""
    i = Icon("archive" if zipped else "tar")
    p = iso_camera(24, 24)
    r = 10.625
    hull, center = cubit_cube_profile(p, r)
    t, tr, br, b, bl, tl = hull
    i.poly([tl, center, b, bl], "#FFDA7F", "#E47A1F", silhouette=False)
    i.poly([center, tr, br, b], "#E2953E", "#944116", silhouette=False)
    i.poly([t, tr, center, tl], "#563418", "#9B501C", silhouette=False)

    # File dividers stand on parallel planes. The two front walls hide
    # everything below z = max(x, y) in this orthographic projection.
    for y, x, color in [(-5.875, 4.25, "#FF5054"), (0.375, 0, "#1697F9"), (6.5, -4.25, "#00C69A")]:
        left, right = p(-9, y, r), p(9, y, r)
        i.poly([left, right, p(9, y, 9), p(y, y, y), p(-9, y, y)],
               "#FDFEFF", "#BBCDE0", silhouette=False)
        i.line([left, right], "#35435C", 1.25)
        i.line([p(-8.875, y, r - 1.125), p(8.875, y, r - 1.125)], "#FFFFFF", 1)
        if y < 6:
            i.line([p(-8.875, y, r - 2.375), p(8, y, r - 2.375)], "#879CB9", 0.875)
        tab = [p(x + u, y, r + v) for u, v in
               [(-3, 0), (-2.625, 2.625), (-2, 3.125), (2, 3.125), (2.625, 2.625), (3, 0)]]
        i.poly(tab, color, silhouette=False)
        i.line(tab, INK, 0.875)

    if not zipped:
        # A folded cardboard rim and crease replace the two open zipper rails.
        i.line([p(-r, r, r - 1.75), p(r, r, r - 1.75)], "#FFF0B1", 1.5)
        i.line([p(r, r, r - 1.75), p(r, -r, r - 1.75)], "#FFBA5F", 1.5)
        i.line([tl, center, tr], INK, 1.875)
        i.line([center, b], "#773811", 1.75)
        i.line(hull + [t], INK, 2.625)
        return i

    # Each half runs from a rear corner to the slider. The teeth project
    # down the two vertical faces, with the closed chain along the centre.
    for sign in (-1, 1):
        def rail(u, z):
            return p(u, r, z) if sign < 0 else p(r, u, z)

        i.poly([rail(-r, r), center, rail(r, r - 4.75), rail(-r, r - 4.75)],
               "#364862", "#131D32", silhouette=False)
        i.line([rail(-r, r), center], INK, 1.375)
        for u in (-7.75, -4.125, -0.5, 3.125):
            i.line([rail(u, r - 1.25), rail(u, r - 3.125)], "#F0F7FF", 1.875)
        i.poly([center, rail(7.125, r - 2.75), rail(7.125, -r), b],
               "#243049", "#101729", silhouette=False)
    i.line([(22.625, 42), (25.375, 42)], "#B2C8DB", 1.625)

    # The pull faces the viewer just below the junction of the two rails.
    slider = [(18, 23.875), (24, 26), (30, 23.875), (28, 29.625),
              (26.25, 30.875), (21.75, 30.875), (20, 29.625)]
    i.poly(slider, "#F3FBFF", "#6A819F", silhouette=False)
    i.line(slider + [slider[0]], INK, 1.375)
    tab = [(21.25, 28.125), (26.75, 28.125), (29.5, 37.875), (28.25, 39.625),
           (19.75, 39.625), (18.5, 37.875)]
    i.poly(tab, "#FFFFFF", "#A8BED9", silhouette=False)
    i.poly([tab[0], tab[1], (28.375, 34.25), (19.25, 34.875)],
           "#AEC3DC", "#FAFEFF", silhouette=False)
    i.line(tab + [tab[0]], INK, 1.5)
    i.line([(21.875, 36.625), (26.125, 36.625)], "#19283C", 2.75)
    i.line([(24, 25.5), (24, 30.125)], INK, 3.625)
    i.line([(24, 25.5), (24, 29.625)], "#D8EDFF", 1.5)
    i.line(hull + [t], INK, 2.625)
    return i


def agent():
    """A friendly diagnostic robot with a violet shell and a glass face."""
    i = Icon("agent")
    p = iso_camera(18.375, 24.5)

    # A quarter circle at each corner, projected in the XZ plane.
    def frame(y, w, h, r):
        points = []
        for cx, cz, angle in [(-w + r, h - r, 180), (w - r, h - r, 90),
                              (w - r, -h + r, 0), (-w + r, -h + r, -90)]:
            for step in range(4):
                a = math.radians(angle - 30 * step)
                points.append(p(14.5 + cx + r * math.cos(a), y, 10.75 + cz + r * math.sin(a)))
        return points

    front, back = frame(16, 14.5, 10.75, 5.25), frame(0, 14.5, 10.75, 5.25)
    i.poly(back[2:8] + front[7:1:-1], "#CFB6FF", "#8551F8", sil_w=3.125)
    i.poly(back[5:10] + front[9:4:-1], "#8051EF", "#371A8E", sil_w=3.125)
    i.poly([back[4], back[5], front[5], front[4]], "#BB94FE", "#925FFA", silhouette=False)
    i.poly([back[5], back[6], front[6], front[5]], "#9A68F5", "#7642E3", silhouette=False)
    i.poly(front, "#BA8BFF", "#6532D8", sil_w=3.125)
    i.line(front[1:6], "#ECDFFF", 1.125)
    i.line(front[7:10], "#421C99", 1.125)

    # A deep bezel around the tinted glass, with two luminous eyes.
    bezel = frame(16, 12.375, 8.375, 4.125)
    i.poly(bezel, "#273557", "#0B1025", silhouette=False)
    i.line(bezel + [bezel[0]], "#141429", 1.25)
    i.line(bezel[9:14], "#BC94FF", 0.875)
    for x in (8, 21):
        i.line([p(x, 16, 11.375), p(x, 16, 14.375)], "#42FFEB", 3.75)
        i.line([p(x, 16, 13.875), p(x, 16, 14.375)], "#CCFFFA", 2.875)
    i.line([p(x, 16, z) for x, z in [(10.5, 8), (12.25, 6.625), (15, 6.625), (16.75, 8)]],
           "#62F9EE", 1.625)

    # Project the earpiece along the side axis and the antenna vertically.
    def ear(u, v, depth):
        return p(29 + depth, 8.5 + u, 10.75 + v)

    iso_disc(i, ear, 5.75, 0, 2.5, ("#7183AC", "#192040"), ("#53648E", "#151A38"), outline=2.5)
    iso_disc(i, ear, 4.5, 2.5, 1.375, ("#E4F2FF", "#8B9FC5"), ("#ABBCE2", "#465579"), outline=0)
    iso_disc(i, ear, 2.5, 3.875, 0, ("#46FFEC", "#0089BD"), None, outline=0)

    def base(u, v, z):
        return p(14.5 + u, 7.5 + v, z)

    iso_disc(i, base, 3.5, 21.5, 1.75, ("#56627D", "#262447"), ("#2A2647", INK), outline=0)
    i.line([base(0, 0, 23), base(0, 0, 29)], INK, 2.5)
    x, y = base(0, 0, 29.5)
    i.circle(x, y, 4.625, INK, silhouette=False)
    i.circle(x, y, 3.25, "#FFF386", "#FF7C08", silhouette=False)
    i.circle(x - 1, y - 1.125, 1.25, "#FFFECC", silhouette=False)
    return i


def calculator():
    """Slim calculator with a green LCD and raised porcelain keys."""
    i = Icon("calculator")
    p = iso_camera(26, 19)

    slope = 0.4

    def deck(x, y, lift=0):
        return p(x, y, 16 - slope * y + lift)

    corners = [(1.5, 0), (21, 0), (22.5, 1.5), (22.5, 25.5),
               (21, 27), (1.5, 27), (0, 25.5), (0, 1.5)]
    # Offset the underside along the deck normal so both faces stay parallel.
    def layer(depth):
        return [p(x, y - slope * depth, 16 - slope * y - depth) for x, y in corners]

    bottom, seam, rim = layer(5), layer(3.75), layer(0)
    i.poly(bottom, "#36405A", INK, sil_w=2.75)
    for k, color in [(1, "#354064"), (2, "#445277"), (3, "#5C6E90"), (4, "#7B90B1")]:
        i.poly([bottom[k], bottom[k + 1], seam[k + 1], seam[k]], INK, sil_w=2.75)
        i.poly([seam[k], seam[k + 1], rim[k + 1], rim[k]], color, "#26324A", sil_w=2.75)
    i.poly(rim, "#899BB8", "#46546F", "v", sil_w=2.75)
    inset = [(2, 1), (20.5, 1), (21.5, 2), (21.5, 25),
             (20.5, 26), (2, 26), (1, 25), (1, 2)]
    i.poly([deck(x, y) for x, y in inset], "#455370", "#1A2239", silhouette=False)
    i.line(rim[5:] + rim[:2], "#DCEBFF", 1, alpha=185)

    # Glass inset with a reflection and a two-digit readout.
    def panel(x, y, w, h, light, dark):
        i.poly([deck(x, y), deck(x + w, y), deck(x + w, y + h), deck(x, y + h)],
               light, dark, silhouette=False)

    panel(1.75, 1.75, 19, 9, "#10192D", "#829BA5")
    panel(2.75, 2.75, 17, 6.75, "#30C995", "#B3FFCA")
    i.poly([deck(3, 3), deck(9.5, 3), deck(7, 9.25), deck(3, 9.25)],
           "#E0FFFB", alpha=90, silhouette=False)
    for path in [[(13, 4), (10, 4), (10, 8.25), (13, 8.25), (13, 6.125), (10, 6.125)],
                 [(15, 4), (18.25, 4), (16.75, 8.25)]]:
        i.line([deck(x, y) for x, y in path], "#0F493E", 1.125)

    for row in range(3):
        for col in range(3):
            x, y = 2.25 + 6.375 * col, 12.25 + 4.625 * row
            light, dark, side = "#FFFFFF", "#C3D4E8", "#75879F"
            if col == 2 and row == 2:
                light, dark, side = "#FFE978", "#FF9A17", "#B65114"
            elif col == 2:
                light, dark, side = "#9BFAF1", "#3BC0CD", "#11768E"
            key = [(x, y), (x + 4.5, y), (x + 5, y + 0.5), (x + 5, y + 2.625),
                   (x + 4.5, y + 3.125), (x + 0.5, y + 3.125), (x, y + 2.625)]
            top = [deck(u, v, 1.625) for u, v in key]
            wall = [deck(u, v) for u, v in key[2:]] + list(reversed(top[2:]))
            i.poly(wall, side, silhouette=False)
            i.poly(top, light, dark, "d", silhouette=False)
    return i


def text():
    """A portable turquoise typewriter with a page in the platen."""
    i = Icon("text")
    p = iso_camera(21.75, 21.5)

    # The keyboard slopes down from the carriage to the front lip.
    def deck(x, y, lift=0):
        return p(x, y, 11.25 - y / 3 + lift)

    corners = [(0, 1.5), (1.5, 0), (24, 0), (25.5, 1.5),
               (25.5, 21), (24, 22.5), (1.5, 22.5), (0, 21)]
    rim = [deck(x, y) for x, y in corners]
    base = [p(x, y, 0) for x, y in corners]
    i.poly(rim[2:] + base[:1:-1], "#078F98", "#064665", sil_w=3)
    i.poly([rim[5], rim[6], base[6], base[5]], "#24DCD2", "#05849C", silhouette=False)
    i.poly(rim, "#81FFED", "#09ABB6", sil_w=3)
    i.line(rim[4:], "#99FFF2", 1)
    i.line(base[3:7], INK, 1.25)

    # A sheet of paper emerging behind the carriage.
    def paper(x, z):
        return p(x, 2.5, z)

    i.poly([paper(2, 10), paper(2, 21.25), paper(23.5, 21.25), paper(23.5, 10)],
           "#FFFFFF", "#CEE3F6", sil_w=2.875)
    for z, end in [(18.375, 19.875), (15.375, 16.5)]:
        i.line([paper(5.25, z), paper(end, z)], "#405572", 1.375)

    # Dark rubber roller, bright paper guide and the right-hand feed wheel.
    i.line([p(0, 4.5, 11.25), p(25.5, 4.5, 11.25)], INK, 4.25, silhouette=True, sil_w=6.25)
    i.line([p(1.5, 5, 10.75), p(24, 5, 10.75)], "#9DB5CC", 1.25)
    i.line([p(12.75, 5, 10), p(12.75, 5, 12.75)], "#FF6643", 2.375)

    # A bent carriage-return lever with a dark grip on the far end.
    lever = [p(0, 4.5, 11.25), p(-2, 4.5, 14), p(-2, 12, 14)]
    i.line(lever, INK, 3)
    i.line(lever, "#D0E5F9", 1.25)
    i.line([p(-2, 10.75, 14), p(-2, 13, 14)], INK, 3.75)

    def wheel(u, v, depth):
        return p(25.5 + depth, 4.5 + u, 11.25 + v)

    iso_disc(i, wheel, 3.25, 0, 2.875, ("#495F76", "#0D1729"), ("#64788B", INK))
    iso_disc(i, wheel, 1.375, 2.875, 0, ("#E1EFF9", "#8299B9"), None, outline=0)

    # Recessed key bed with two staggered ranks of ivory keys and a space bar.
    i.poly([deck(2, 8), deck(23.5, 8), deck(23.5, 20.75), deck(2, 20.75)],
           "#134158", "#142538", silhouette=False)
    i.line([deck(2, 7.875), deck(23.5, 7.875)], "#B5FFF0", 1.125)
    for count, y in [(5, 10.5), (4, 14.5)]:
        for col in range(count):
            x = 12.75 + (col - (count - 1) / 2) * 4.125
            i.line([deck(x - 0.625, y, 0.375), deck(x + 0.625, y, 0.375)], "#71869F", 2.5)
            i.line([deck(x - 0.625, y, 1.25), deck(x + 0.625, y, 1.25)], "#FFFEED", 2.375)
    i.line([deck(6.5, 18.5, 0.5), deck(19, 18.5, 0.5)], "#8294A5", 2.625)
    i.line([deck(6.5, 18.5, 1.25), deck(19, 18.5, 1.25)], "#FFF3CB", 2.25)
    return i


def inspector():
    """Three raised ceramic sliders on an amber enamel panel."""
    i = Icon("inspector")
    p = iso_camera(12.25, 25.75)

    def panel(x, z, depth=0):
        return p(x, 7 + depth, z)

    # Chamfer the corners of the case, keeping both upright edges vertical.
    corners = [(0, 22.5), (1.5, 24), (32.5, 24), (34, 22.5),
               (34, 1.5), (32.5, 0), (1.5, 0), (0, 1.5)]
    front = [panel(x, z) for x, z in corners]
    back = [panel(x, z, -7) for x, z in corners]
    i.poly(back[:6] + front[5::-1], "#FFB338", "#AD3B11", sil_w=3)
    i.poly([back[1], back[2], front[2], front[1]], "#FFF09C", "#FFB431", silhouette=False)
    i.poly(front, "#FFDC51", "#FF7317", sil_w=3)
    i.line(front[:3], "#FFF3A2", 1.125)

    # A narrow lower lip catches the light inside each recessed track.
    for z, x in [(19.125, 25.75), (12.5, 10), (5.875, 19.75)]:
        i.line([panel(4.75, z - 0.75), panel(29.25, z - 0.75)], "#FFDF78", 3.25)
        i.line([panel(4.75, z), panel(29.25, z)], "#472934", 3.25)

        def knob(u, v, depth):
            return panel(x + u, z + v, depth)

        iso_disc(i, knob, 3.125, 0, 1.5, ("#FFFFFF", "#C7DAF1"), ("#95A6BB", "#47586C"), outline=0)
    return i


def boot():
    """A compact ivory computer showing a green power-on self-test check."""
    i = Icon("boot")
    p = iso_camera(19.25, 25.5)

    def face(x, z):
        return p(x, 15, z)

    def panel(y, x0, z0, x1, z1, r):
        return [p(x, y, z) for x, z in [
            (x0, z1 - r), (x0 + r, z1), (x1 - r, z1), (x1, z1 - r),
            (x1, z0 + r), (x1 - r, z0), (x0 + r, z0), (x0, z0 + r)]]

    # Recessed plinth below the two-piece moulded shell.
    i.poly([p(1, 14, 3), p(25, 14, 3), p(25, 14, 0), p(1, 14, 0)],
           "#9D917D", "#5D5556", sil_w=3)
    i.poly([p(25, 14, 3), p(25, 1, 3), p(25, 1, 0), p(25, 14, 0)],
           "#776B60", "#3E3840", sil_w=3)
    front = panel(15, 0, 2.125, 26, 23.5, 1.5)
    back = panel(0, 0, 2.125, 26, 23.5, 1.5)
    for k, colors in enumerate([("#FFF9E1", "#E8DBB9"), ("#FFFCE9", "#EADDBF"),
                                ("#E9DCBF", "#C0AE94"), ("#C5B59C", "#8C7B71"),
                                ("#8F7D70", "#655958")]):
        i.poly([back[k], back[k + 1], front[k + 1], front[k]], *colors, sil_w=3)
    i.poly(front, "#FFF6D8", "#DFCCA5", sil_w=3)
    i.line(front[:4], "#FFFDF4", 1)
    i.line([p(1.5, 12, 23.5), p(24.5, 12, 23.5)], "#C9B999", 0.75)
    i.line([p(24.5, 12, 23.5), p(26, 12, 22), p(26, 12, 3.625)], "#806F66", 0.875)
    for y in (2.75, 5, 7.25, 9.5):
        i.line([p(26, y, 18.75), p(26, y, 11.5)], "#574C4C", 1.25)

    # The phosphor check and its halo are on the same plane as the glass.
    i.poly(panel(15, 2, 7.5, 24, 21.625, 1.75), "#564F49", "#FFFAE8", silhouette=False)
    i.poly(panel(15, 2.875, 8, 23.125, 20.625, 1.5), "#103D46", "#041522", silhouette=False)
    check = [face(8, 13.75), face(11.125, 11.25), face(18.875, 18.125)]
    i.line(check, "#0CFF89", 4.75, alpha=60)
    i.line(check, "#5CFF97", 2.625)

    # Floppy slot and amber drive light.
    i.line([face(12, 5.25), face(22.5, 5.25)], INK, 1.625)
    i.line([face(3.625, 5.25), face(6.625, 5.25)], "#B24A16", 2)
    i.line([face(3.875, 5.25), face(6.375, 5.25)], "#FF941A", 1.25)
    return i


def clipboard():
    """Teal clipboard with a raised steel spring clip and three saved entries."""
    i = Icon("clipboard")
    project = iso_camera(23.5, 4.875)
    c = math.sqrt(3) / 2

    # Tilt the board 30 degrees. Height is measured normal to its surface.
    def p(x, y, h=0):
        return project(x, c * y + 0.5 * h, c * h - 0.5 * y)

    corners = [(0, 1.5), (1.5, 0), (21.5, 0), (23, 1.5),
               (23, 27), (21.5, 28.5), (1.5, 28.5), (0, 27)]
    top = [p(x, y) for x, y in corners]
    base = [p(x, y, -3.625) for x, y in corners]
    i.poly(top[2:7] + base[6:1:-1], "#147C93", "#06365D", sil_w=3.125)
    i.poly([top[5], top[6], base[6], base[5]], "#149EAD", "#086580", silhouette=False)
    i.poly(top, "#48F1DA", "#05A3B7", sil_w=3.125)
    i.line(top[4:], "#89FFF1", 0.875)

    # The lower edges of the paper stack sit proud of the board.
    sheet = [(2.5, 3), (20.5, 3), (20.5, 25.75), (2.5, 25.75)]
    i.poly([p(x, y, 0.125) for x, y in sheet], "#526F8F", "#99AEC6", silhouette=False)
    i.poly([p(x, y, 1.25) for x, y in sheet], "#FFFFFF", "#EBF3FF", silhouette=False)
    for y, end, color in [(10.625, 17.75, "#FF455E"), (16, 16, "#0089EF"), (21.375, 17.5, "#04BD84")]:
        i.poly([p(5, y - 1.5, 1.25), p(8, y - 1.5, 1.25),
                p(8, y + 1.5, 1.25), p(5, y + 1.5, 1.25)], color, silhouette=False)
        i.line([p(10.5, y, 1.25), p(end, y, 1.25)], "#344864", 1.875)

    # Steel clip with a rounded hanger and a folded lip gripping the page.
    clip = [(4, 6.25), (4, 2.25), (5.25, 1), (7.5, 1), (7.5, -1.25),
            (8.5, -3.5), (10, -4.5), (13, -4.5), (14.5, -3.5), (15.5, -1.25),
            (15.5, 1), (17.75, 1), (19, 2.25), (19, 6.25)]
    plate = [p(x, y, 3.625) for x, y in clip]
    i.line([p(4.5, 6.75, 1.25), p(18.75, 6.75, 1.25)], "#2A4561", 2.25, alpha=105)
    i.poly([plate[-1], plate[-2], p(19, 2.25, 1.25), p(19, 6.25, 1.25),
            p(4, 6.25, 1.25), plate[0]], "#849AB5", "#405670", sil_w=2.5)
    i.poly(plate, "#FFFFFF", "#829BB9", "v", sil_w=2.75)
    i.poly([p(x, y, 3.625) for x, y in [(6, 5), (7.75, 1.5), (11, 1.5), (9.25, 5)]],
           "#FFFFFF", alpha=135, silhouette=False)
    i.line(plate + plate[:1], INK, 1.25)
    i.line([p(5.25, 5.25, 3.625), p(17.75, 5.25, 3.625)], "#F9FFFF", 1.125)
    i.circle(*p(11.5, -0.75, 3.625), 1.875, INK, silhouette=False)
    return i


def clipboard_tag(name, face, side, edge, highlight):
    """Shared luggage-tag body and projection for clipboard entry types."""
    i = Icon(name)
    project = iso_camera(18.625, 6.5)
    c = math.sqrt(3) / 2

    def p(x, y, h=0):
        scale = 0.965
        return project(scale * x, scale * (c * y + h / 2), scale * (c * h - y / 2))

    corners = [(1.5, 0), (25, 0), (36, 9), (36, 13),
               (25, 22), (1.5, 22), (0, 20.5), (0, 1.5)]
    top = [p(x, y) for x, y in corners]
    base = [p(x, y, -4.25) for x, y in corners]
    i.poly(top[1:6] + base[5:0:-1], *side, sil_w=3.125)
    i.poly([top[4], top[5], base[5], base[4]], *edge, silhouette=False)
    i.poly(top, *face, "d", sil_w=3.125)
    i.line(top[2:6], highlight, 1.125)
    return i, p


def tag_eyelet(i, p, shadow):
    """Raised brass eyelet at the pointed end."""
    i.circle(*p(29.125, 11), 4, *shadow, silhouette=False)
    i.circle(*p(29.125, 11, 0.75), 3.375, "#FFF994", "#FF9814", silhouette=False)
    i.circle(*p(29.125, 11, 0.75), 1.875, INK, silhouette=False)


def clip_text():
    """Blue tag with a white slab-serif T for plain text."""
    i, p = clipboard_tag("clip-text", ("#26BFFF", "#0846CD"), ("#08519C", "#0B265B"),
                         ("#318DED", "#143DA6"), "#8EEAFF")
    letter = [(4.25, 3.625), (21.25, 3.625), (21.25, 9.25), (18, 9.25),
              (18, 7), (15, 7), (15, 15.25), (17.75, 15.25),
              (17.75, 18.375), (7.75, 18.375), (7.75, 15.25), (10.5, 15.25),
              (10.5, 7), (7.5, 7), (7.5, 9.25), (4.25, 9.25)]
    i.poly([p(x, y) for x, y in letter], "#FFFFFF", silhouette=False)
    tag_eyelet(i, p, ("#0A4B99", "#0D2262"))
    return i


def clip_value():
    """A violet type tag for results that retain their CCL value."""
    i, p = clipboard_tag("clip-value", ("#B590FF", "#6626D4"), ("#4F24AB", "#271458"),
                         ("#8042E5", "#522BA1"), "#CEACFF")
    # Echo the => on the Development toolbox.
    for y in (8.25, 13.75):
        i.line([p(4.875, y), p(12, y)], "#FFFFFF", 3.25)
    i.line([p(16.75, 5.75), p(22, 11), p(16.75, 16.25)], "#FFFFFF", 3.25)
    tag_eyelet(i, p, ("#482886", "#261352"))
    return i


def clip_mask():
    """Emerald tag with a closed padlock for paste-once secrets."""
    i, p = clipboard_tag("clip-mask", ("#16D99F", "#006C58"), ("#076B57", "#053734"),
                         ("#0FA683", "#026251"), "#79FFCB")

    # The shackle and lock plate share the tag's inclined face.
    shackle = [p(x, y) for x, y in [(8.5, 10.5), (8.5, 7), (9, 5.25),
                                    (10.5, 3.75), (12.75, 3.125), (15, 3.75),
                                    (16.5, 5.25), (17, 7), (17, 10.5)]]
    i.line(shackle, "#074D49", 4.625)
    i.line(shackle, "#F3FBFF", 2.875)
    plate = [(5.25, 10.375), (6.5, 9.125), (19, 9.125), (20.25, 10.375),
             (20.25, 17.875), (19, 19.125), (6.5, 19.125), (5.25, 17.875)]
    body = [p(x, y) for x, y in plate]
    i.line(body + body[:1], INK, 2.25)
    i.poly(body, "#FFF583", "#FFA514", "d", silhouette=False)
    i.line([p(12.75, 13.25), p(12.75, 16.375)], INK, 2)
    i.circle(*p(12.75, 13.25), 1.875, INK, silhouette=False)
    tag_eyelet(i, p, ("#075848", "#003C37"))
    return i


def clip_pin():
    """Glossy red pushpin for the trailing edge of a pinned Clipboard row."""
    i = Icon("clip-pin")
    project = iso_camera(0, 0)
    c = math.sqrt(0.5)

    # Roll the isometric camera 45 degrees about the pin's lower flange.
    def p(u, v, h):
        x, y = project(u, v, h)
        return 20.25 + (x - y) * c, 27.75 + (x + y) * c

    # A two-tone steel shaft tapering to a point.
    tip = p(0, 0, -23)
    i.poly([p(-1.375, 1.375, 0), p(-1.375, 1.375, -15), tip,
            p(1.375, -1.375, -15), p(1.375, -1.375, 0)], "#BFDAEE", "#627994", sil_w=3.125)
    i.poly([p(-1.375, 1.375, 0), p(-1.375, 1.375, -15), tip,
            p(0, 0, -15), p(0, 0, 0)], "#F3FDFF", silhouette=False)

    # The broad flange, narrow barrel and thumb pad share a common axis.
    iso_disc(i, p, 12, 0, 3.875, ("#FF8B75", "#E6122F"), ("#FB3940", "#8D0726"), outline=3.125)
    iso_disc(i, p, 7.75, 3.875, 0, ("#DB2330", "#890425"), None, outline=0)
    iso_disc(i, p, 6.625, 3.875, 12.25, ("#EE1F37", "#C31228"), ("#FF5F54", "#AD0325"), outline=3)
    i.line([p(0, 6.5, 5.5), p(0, 6.5, 15)], "#FF9482", 1.875)
    iso_disc(i, p, 9.875, 16.125, 4, ("#FF927D", "#F0092F"), ("#FC3C3E", "#A00427"), outline=3.125)

    def arc(radius, h, start, stop):
        return [p(radius * math.cos(a), radius * math.sin(a), h)
                for a in (math.radians(start + (stop - start) * j / 9) for j in range(10))]

    i.line(arc(9.875, 16.125, -40, 130), "#8F0923", 1.125)
    i.line(arc(7.5, 20.125, 128, 203), "#FFD2B7", 1.625)
    i.line(arc(10.375, 3.875, 125, 169), "#FFD0B1", 1.375)
    return i


def pushbutton(name, face_colors, wall_colors, highlight):
    """Project a raised button and its metal collar, then expose the cap for lettering."""
    i = Icon(name)
    # Orthographic view of a round switch tilted towards the viewer.
    angle = math.radians(50)
    rise, depth = math.sin(angle), math.cos(angle)

    def p(x, y, h):
        return 24 + x, 28.5 + rise * y - depth * h

    def cubic(a, b, end):
        return dict(kind="Cubic_To", cx1=a[0], cy1=a[1], cx2=b[0], cy2=b[1],
                    x=end[0], y=end[1])

    def line_to(point):
        return dict(kind="Line_To", x=point[0], y=point[1])

    def cylinder(r, low, high, face, wall, outline=0):
        k = 0.552285 * r

        def rim(x, y):
            return p(x, y, high)

        top = [cubic(rim(r, k), rim(k, r), rim(0, r)),
               cubic(rim(-k, r), rim(-r, k), rim(-r, 0)),
               cubic(rim(-r, -k), rim(-k, -r), rim(0, -r)),
               cubic(rim(k, -r), rim(r, -k), rim(r, 0)), dict(kind="Close")]
        if high > low:
            side = [line_to(p(r, 0, low)),
                    cubic(p(r, k, low), p(k, r, low), p(0, r, low)),
                    cubic(p(-k, r, low), p(-r, k, low), p(-r, 0, low)),
                    line_to(rim(-r, 0)), dict(kind="Close")]
            i.bezier_fill(*rim(r, 0), side, *wall, "h", silhouette=bool(outline), sil_w=outline)
        i.bezier_fill(*rim(r, 0), top, *face, "d", silhouette=bool(outline), sil_w=outline)

    cylinder(20.25, 0, 8.25, ("#FFFFFF", "#A2B7D2"), ("#91A9C5", "#233552"), 3.125)
    cylinder(17.875, 8.25, 8.25, (INK, "#26324A"), None)
    cylinder(16.125, 8.25, 19, face_colors, wall_colors, 2.5)

    def cap(x, y):
        return p(x, y, 19)

    i.bezier_stroke(*cap(-13.625, -2.625),
                    [cubic(cap(-12.75, -7), cap(-9, -11.25), cap(-5, -12.375))],
                    highlight, 1.5)
    return i, cap, cubic


def power():
    """Red pushbutton with an upright white power symbol."""
    i, cap, cubic = pushbutton("power", ("#FF7561", "#ED002E"), ("#E41F31", "#820523"), "#FFD3B8")
    ring = [cubic(cap(11.625, -2), cap(10.375, 10.25), cap(0, 10.25)),
            cubic(cap(-10.375, 10.25), cap(-11.625, -2), cap(-6.125, -5.75))]
    i.bezier_stroke(*cap(6.125, -5.75), ring, "#FFFFFF", 3.5)
    i.line([cap(0, -10.375), cap(0, 0.25)], "#FFFFFF", 3.5)
    return i


def mesa():
    """A head-on gear train inspired by Erik Faye-Lund's RGB Mesa3D mark."""
    i = Icon("mesa")
    cx, cy = 15.875, 32.125

    def gear(x, y, count, phase, face, rim):
        pitch = 1.35 * count
        step = 2 * math.pi / count
        # Four vertices per tooth, including the short flat crest.
        points = []
        for k in range(count):
            for f, dr in [(-0.305, -1.5), (-0.15, 1.5), (0.15, 1.5), (0.305, -1.5)]:
                a = phase + (k + f) * step
                points.append((x + (pitch + dr) * math.cos(a), y + (pitch + dr) * math.sin(a)))
        path = [dict(kind="Line_To", x=u, y=v) for u, v in points[1:]]
        i.bezier_fill(*points[0], path + [dict(kind="Close")], *face, "d", sil_w=2.875)
        i.circle(x, y, pitch * 0.49, rim, INK, "d", silhouette=False)
        i.circle(x, y, pitch * 0.39, INK, silhouette=False)

    # Place a tooth of one pinion and a gap of the other towards the drive gear.
    def pinion(degrees, offset, face, rim):
        a = math.radians(degrees)
        gear(cx + 19.625 * math.cos(a), cy + 19.625 * math.sin(a), 6, a + offset, face, rim)

    pinion(-78.75, 0, ("#55E2FF", "#0565FB"), "#113F96")
    pinion(-11.25, math.pi / 6, ("#9CFF73", "#00BB63"), "#006749")
    gear(cx, cy, 8, math.radians(-11.25), ("#FF8973", "#F41134"), "#970830")
    return i


def globe(name="globe"):
    """The globe can stand alone or sit under the Web link cursor."""
    i = Icon(name)
    cx = cy = 22.5 if name == "web" else 24
    radius = 19
    i.circle(cx, cy, radius, "#40ECFF", "#0736C9", sil_w=3.25)

    # Orthographic projection with the Atlantic just right of centre.
    tilt = math.radians(14)
    def coast(points):
        outline = []
        for lon, lat in points:
            a, b = math.radians(lon + 62), math.radians(lat)
            x = math.cos(b) * math.sin(a)
            y = math.cos(tilt) * math.sin(b) - math.sin(tilt) * math.cos(b) * math.cos(a)
            outline.append((cx + radius * x, cy - radius * y))
        path = [dict(kind="Line_To", x=x, y=y) for x, y in outline[1:]]
        i.bezier_fill(*outline[0], path + [dict(kind="Close")],
                      "#BEFF67", "#0ABE79", "d", silhouette=False)

    coast([(-155, 62), (-130, 71), (-102, 76), (-85, 71), (-76, 63),
           (-93, 61), (-83, 51), (-68, 59), (-54, 48), (-67, 44),
           (-80, 32), (-81, 25), (-88, 30), (-97, 26), (-94, 18),
           (-85, 21), (-82, 10), (-76, 8), (-87, 9), (-101, 16),
           (-112, 25), (-123, 38), (-127, 51), (-142, 58)])
    coast([(-79, 9), (-68, 12), (-52, 5), (-49, 0), (-35, -5),
           (-40, -17), (-49, -25), (-58, -38), (-65, -54), (-72, -51),
           (-72, -21), (-81, -6)])
    coast([(-60, 80), (-25, 81), (-19, 72), (-44, 59), (-53, 68)])
    coast([(-17, 15), (-9, 29), (3, 36), (20, 32), (25, 22), (27, 7),
           (20, -10), (10, -16), (9, 3), (-7, 4)])
    coast([(-10, 36), (-9, 44), (-2, 46), (6, 55), (10, 62), (23, 70),
           (33, 62), (33, 46), (22, 38), (7, 43)])

    # Shaded limb and a small reflection on the glass.
    i.bezier_fill(cx+15.25, cy-11.625, [
        dict(kind="Cubic_To", cx1=cx+26.5, cy1=cy+3.5, cx2=cx+11.25, cy2=cy+26.25,
             x=cx-8.25, y=cy+17.125),
        dict(kind="Cubic_To", cx1=cx+9.5, cy1=cy+19.375, cx2=cx+18.875, cy2=cy+1.5,
             x=cx+15.25, y=cy-11.625),
        dict(kind="Close")], "#143893", alpha=88, silhouette=False)
    i.bezier_stroke(cx-15, cy-7.125, [
        dict(kind="Cubic_To", cx1=cx-13.5, cy1=cy-10.75, cx2=cx-9.75, cy2=cy-14,
             x=cx-6, y=cy-15.25)], "#FFFFFF", 2.125, alpha=185)
    return i


def web():
    i = globe("web")
    # The link cursor stays upright in screen space. Stroke it over the globe.
    def line(x, y):
        return dict(kind="Line_To", x=x, y=y)

    def curve(cx, cy, x, y):
        return dict(kind="Quad_To", cx1=cx, cy1=cy, x=x, y=y)

    hand = [
        line(26.5, 21.25), curve(26.5, 18.75, 28.875, 18.75),
        curve(31.25, 18.75, 31.25, 21.25), line(31.25, 27.125),
        curve(33.625, 25, 35.875, 27.875), curve(38.5, 26.625, 40.125, 29.5),
        curve(44.5, 28.75, 44.5, 33), line(44.5, 35.25),
        curve(44.5, 38.25, 42.375, 41.75), line(42.375, 44.625),
        line(29.25, 44.625), line(29.25, 42.125),
        curve(27, 40.75, 25.375, 38.125), line(21.375, 32.75),
        curve(19.75, 30.375, 21.875, 29.25), curve(23.25, 28.5, 25, 30.375),
        line(26.5, 32), dict(kind="Close")]
    i.bezier_fill(26.5, 32, hand, "#FFFFFF", "#DDEBFF", sil_w=3)
    i.bezier_stroke(26.5, 32, hand, INK, 1.875)
    for x, y in [(31.25, 27), (35.875, 27.875), (40.125, 29.5)]:
        i.line([(x, y), (x, y + 3.625)], INK, 1.375)
    return i


def ladybird():
    """Flat Ladybird mark. The ribbon follows a 2:3 Lissajous curve."""
    i = Icon("ladybird")

    # Split at the gradient stops and retain the crossings in the Ada export.
    # Draw the rising lavender diagonal first and the pale upper arch last.
    def ribbon(start, end, c0, c1, axis="h"):
        points = []
        for n in range(16):
            t = math.radians(start + (end - start) * n / 15)
            points.append((24 + 21.5 * math.sin(2 * t), 24 + 17.25 * math.sin(3 * t)))
        i.line(points, c0, 2.375, end_color=c1, grad_dir=axis)

    ribbon(135, 180, "#EAE4FC", "#CDBEF5")
    ribbon(180, 225, "#CDBEF5", "#BBA3F1")
    ribbon(225, 270, "#A992EC", "#BBA3F1")
    ribbon(270, 315, "#9DA1F8", "#A992EC")
    ribbon(315, 360, "#9DA1F8", "#91ADFD")
    ribbon(360, 405, "#91ADFD", "#9FB9FF")
    ribbon(45, 60, "#ADC4FF", "#9FB9FF", "v")
    ribbon(60, 90, "#D3E0FF", "#ADC4FF")
    ribbon(90, 120, "#F9F8FF", "#D3E0FF")
    ribbon(120, 135, "#F9F8FF", "#EAE4FC", "v")
    return i


def media():
    """A curling filmstrip with a mountain sunrise and a pair of gold notes."""
    i = Icon("media")

    # Profile of the film as it unwinds. The two rails and the image follow
    # the same curve so the perforations stay parallel to both edges.
    def p(t, y):
        return 3 + 36 * t, 7.25 + 3.25 * math.cos(2 * math.pi * (t - .15)) + y

    def rail(t0, t1, y0, y1, light, dark, outline=0):
        ts = [t0 + (t1 - t0) * k / 7 for k in range(8)]
        i.poly([p(t, y0) for t in ts] + [p(t, y1) for t in reversed(ts)],
               light, dark, "h", silhouette=bool(outline), sil_w=outline)

    rail(0, 1, 0, 26.5, "#314769", "#161F34", 3)
    rail(.035, .965, 4.625, 21.875, "#50E3FF", "#1C82F5")
    for y in (1.125, 23.125):
        for k in range(7):
            u = (k + .175) / 7
            v = (k + .825) / 7
            i.poly([p(u, y), p(v, y), p(v, y + 2.25), p(u, y + 2.25)],
                   "#E9F7FF", "#A5C6E1", "v", silhouette=False)
    i.circle(11.75, 19.125, 3.25, "#FFFFB6", "#FFBC21", silhouette=False)

    def ridge(points, light, dark):
        bottom = [p(.965 - .93 * k / 7, 22) for k in range(8)]
        i.poly(points + bottom, light, dark, "v", silhouette=False)

    ridge([p(.035, 17), (9.75, 22.75), (14.5, 25), (23, 13), (30, 19),
           (34, 16), p(.965, 13)], "#5362D6", "#302565")
    i.poly([(17.5, 20.75), (23, 13), (28, 17.25), (24.5, 16.625),
            (23, 18.625), (21.75, 17.625)], "#FFFFFF", "#CBF8FF", silhouette=False)
    ridge([p(.035, 13.5), (9, 25.5), (13.5, 26), (20, 25.5),
           (28, 21), p(.965, 16)], "#91F461", "#00A276")

    # The music floats in front of the film, facing the viewer.
    beam = [(24, 20.75), (43.75, 15.375), (43.75, 35.5), (40, 35.5),
            (40, 22.125), (27.75, 25.5), (27.75, 39.5), (24, 39.5)]
    def head(x, y, r):
        pts = []
        for k in range(16):
            a = math.pi * k / 8
            pts.append((x + r * math.cos(a), y - .25 * r * math.cos(a) + .72 * r * math.sin(a)))
        return pts

    notes = [(22.25, 40), (38.25, 35.625)]
    i.line(beam + beam[:1], INK, 3.375, silhouette=True, sil_w=3.375)
    for x, y in notes:
        i.poly(head(x, y, 5.5), INK, sil_w=3.25)
        i.line(head(x, y, 5.5) + head(x, y, 5.5)[:1], INK, 3.25)
    i.poly(beam, "#FFF778", "#F7890C", "v", silhouette=False)
    i.line([(25.25, 21.875), (42.5, 17.25)], "#FFFFBF", 1.25)
    for x, y in notes:
        i.poly(head(x, y, 5.5), "#FFF64A", "#FF8314", "v", silhouette=False)
        i.line([(x - 3.125, y), (x - 1.875, y - 1.375), (x + .375, y - 2.125)], "#FFFFCC", 1.25)
    return i


def tools():
    """Fluted amber screwdriver and a forged combination wrench."""
    i = Icon("tools")
    q = math.sqrt(.5)

    # Rotate both tools in the work plane. Depth drops down the screen.
    def driver(s, t, z=0):
        return (24 + q * (s - t), 23 + q * (s + t) + z)

    def wrench(s, t, z=0):
        return (24 + q * (s + t), 24 + q * (t - s) + z)

    def plate(p, pts, light, dark, z=0, outline=0):
        i.poly([p(s, t, z) for s, t in pts], light, dark, "v",
               silhouette=bool(outline), sil_w=outline)

    # The end of the blade flares into a flat screwdriver tip.
    blade = [(-7, -2.25), (16, -2.25), (20, -3.25), (26.5, -2.375),
             (26.5, 2.375), (20, 3.25), (16, 2.25), (-7, 2.25)]
    plate(driver, blade, "#526480", "#334059", 1.375, 3)
    plate(driver, blade, "#F1FCFF", "#A3BAD1", outline=3)
    plate(driver, [(-6, -1.75), (16, -1.75), (20, -2.875), (26.5, -2),
                   (26.5, -.5), (20, -.875), (16, -.5), (-6, -.5)], "#E5F4FF", "#FFFFFF")
    plate(driver, [(17, 2), (20, .5), (26.5, -.5), (26.5, 2.25), (20, 3.125)],
          "#7791B1", "#536881")

    # A moulded grip with a graphite ferrule and recessed lengthwise flutes.
    grip = [(-25, -3), (-22, -5.75), (-11, -5.75), (-8.5, -4.5), (-6.5, -4.5),
            (-6.5, 4.5), (-8.5, 4.5), (-11, 5.75), (-22, 5.75), (-25, 3)]
    plate(driver, grip, "#A43C08", "#82300B", 1.75, 3.25)
    plate(driver, grip, "#FFDB3B", "#FF6010", outline=3.25)
    plate(driver, [(-25, 2.25), (-22, 3.75), (-11, 3.75), (-8.5, 2.375),
                   (-8.5, 4.5), (-11, 5.75), (-22, 5.75), (-25, 3)], "#FC6C05", "#BA3104")
    for t, color in [(-3.125, "#FFF6A1"), (1.375, "#CF4207")]:
        i.line([driver(-21.75, t), driver(-12.125, t)], color, 1.875)
    i.line([driver(-21.75, .625), driver(-12.125, .625)], "#FFB332", .75)
    collar = [(-9, -5.75), (-5.75, -5.75), (-5.75, 5.75), (-9, 5.75)]
    plate(driver, collar, "#524760", "#191E30", 1.25, 2.875)
    plate(driver, collar, "#53667E", "#16212F", outline=2.875)
    i.line([driver(-7.5, -4.625), driver(-7.5, -1.75)], "#C6D6EB", 1.5)

    # Box end, shank and slotted jaw of the wrench. Stroke the crossing on
    # the visible layer so the steel stays distinct from the driver below.
    shank = [(-18, -4), (-11, -3.75), (9.75, -3.75), (13, -4.5),
             (13, 4.5), (9.75, 3.75), (-11, 3.75), (-18, 4)]
    # Mirror the jaws about the shank axis. Both flats run along the bar.
    half = [(9, -3.75), (11.875, -7.125), (16, -8.75), (20.5, -8.5),
            (23.625, -6.25), (23.625, -4.625), (17.25, -4.625)]
    jaw = half + [(14.625, 0)] + [(s, -t) for s, t in reversed(half)]
    for z, light, dark in [(1.75, "#728CA6", "#3D526C"), (0, "#FFFFFF", "#AEC6DE")]:
        if z:
            for t in (-3.75, 3.75):
                i.line([wrench(-13, t, z if t > 0 else 0), wrench(11, t, z if t > 0 else 0)], INK, 3.25)
        plate(wrench, shank, light, dark, z, 3.125)
        plate(wrench, jaw, light, dark, z, 3.125)
        i.circle(*wrench(-18.875, 0, z), 6.125, light, dark, "v", sil_w=3.125)
    i.line([wrench(-12, -2.875), wrench(9.875, -2.875)], "#FFFFFF", 1.125)
    i.line([wrench(-11, 0), wrench(8.875, 0)], "#7893B1", 2.5)
    i.line([wrench(-10.875, .5), wrench(8.75, .5)], "#B7CFE5", 1.125)
    i.line([wrench(11.875, -6.25), wrench(16, -7.875), wrench(20.5, -7.5)], "#FFFFFF", 1.125)
    plate(wrench, [(17.25, -4.625), (14.625, 0), (17.25, 4.625),
                   (16.375, 5.625), (13.125, 0), (16.375, -5.625)], "#A0B7D0", "#6887AA")
    socket = [(-18.875 + 3.625 * math.cos(k * math.pi / 3),
               3.625 * math.sin(k * math.pi / 3)) for k in range(6)]
    plate(wrench, socket, INK, "#3B516C")
    return i


def iso_camera(ox, oy):
    """Orthographic view from (1, 1, 1), scaled to one unit per projected axis."""
    def project(x, y, z):
        return (ox + (x - y) * math.sqrt(3) / 2, oy + (x + y) / 2 - z)
    return project


def iso_disc(i, plane, radius, base, height, face, wall, *, outline=2.25):
    """Cylinder in the local frame plane(u, v, height), viewed along (1, 1, 1)."""
    def rim(k, z):
        a = (k - 2) * math.pi / 8
        return plane(radius * math.cos(a), radius * math.sin(a), z)

    # The visible half runs from -45 to 135 degrees on both the XY and YZ
    # planes. Eight samples per edge fit one CVIF polygon.
    if height:
        arc = [8 * k / 7 for k in range(8)]
        side = [rim(k, base) for k in arc] + [rim(k, base + height) for k in reversed(arc)]
        i.poly(side, *wall, "h", silhouette=bool(outline), sil_w=outline)
    i.poly([rim(k, base + height) for k in range(16)], *face, "d",
           silhouette=bool(outline), sil_w=outline)


def games():
    """Arcade stick with a bevelled teal case, a ball top and two raised keys."""
    i = Icon("games")
    p = iso_camera(21.5, 22)
    s = PAL["slate"]

    def deck(z, inset):
        a, b, c, d = inset, 26 - inset, 20 - inset, 1.5
        return [p(x, y, z) for x, y in [(a + d, a), (b - d, a), (b, a + d), (b, c - d),
                                         (b - d, c), (a + d, c), (a, c - d), (a, a + d)]]

    foot, base, lip, top = deck(0, 1), deck(2, 0), deck(8, 0), deck(9.5, 1)
    i.poly(foot, s[2], s[3], sil_w=3)
    for lo, hi, colors in [(foot, base, [s[2], INK, s[1]]),
                            (base, lip, ["#11516E", "#137289", "#148DA0"]),
                            (lip, top, ["#2DAAB7", "#7EEEEC", "#A2FFF2"])]:
        for k, color in zip((2, 3, 4), colors):
            i.poly([lo[k], lo[k + 1], hi[k + 1], hi[k]], color, sil_w=2.5)
    # Close the two back bevels where the top plate narrows.
    for k in (1, 5):
        i.poly([lip[k], lip[k + 1], top[k + 1], top[k]], "#35AABE", sil_w=2.5)
    i.poly(top, "#AFFFE8", "#24B6C9", "d", sil_w=2.5)
    i.line(top[4:] + top[:2], "#EBFFFF", 1.125, alpha=220)
    i.line([p(5, 20, 5), p(12, 20, 5)], "#125168", 1.75)
    i.line([p(5, 20, 5), p(8, 20, 5)], "#9AFFF1", 1.25)

    def socket(x, y):
        return lambda u, v, z: p(x + u, y + v, z)

    # Contact shadow under the stick is projected onto the top plate.
    i.poly([p(11 + 7 * math.cos(k * math.pi / 8), 10 + 6 * math.sin(k * math.pi / 8), 9.5)
            for k in range(16)], "#16537B", alpha=75, silhouette=False)
    for x, y, light, dark in [(19, 5.5, "#FFF48A", "#FF991E"), (20, 13, "#FF9384", "#E83944")]:
        key = socket(x, y)
        iso_disc(i, key, 3.75, 9.5, 0, (INK, INK), None, outline=0)
        iso_disc(i, key, 3, 9.5, 2.5, (light, dark), ("#8F3715", "#6B3030"), outline=0)
        i.line([key(-2, 0, 12), key(-1, -1.5, 12)], "#FFFFFF", 1, alpha=190)

    stick = socket(8, 11)
    iso_disc(i, stick, 6, 9.5, 1.75, (s[0], s[2]), (s[2], INK))
    iso_disc(i, stick, 4.25, 11.25, 1.5, (s[1], INK), (s[3], INK))
    i.line([stick(0, 0, 13), stick(0, 0, 21)], INK, 5.75)
    i.line([stick(0, 0, 13), stick(0, 0, 21)], "#AFC8E1", 4)
    i.line([stick(-1, 0, 13.5), stick(-1, 0, 21)], "#F4FFFF", 1.5)
    cx, cy = stick(0, 0, 21.125)
    i.circle(cx, cy, 6.75, "#FF8872", "#A20D33", "v", sil_w=2.75)
    i.circle(cx - 0.625, cy - 1.25, 5.25, "#FFB48B", "#F12638", "v", silhouette=False)
    i.line([(cx - 4, cy - 1.5), (cx - 3, cy - 3), (cx - 1, cy - 4)], "#FFF4D9", 1.5)
    return i


def gameboy():
    """Pocket handheld with a green LCD and two raised berry buttons."""
    i = Icon("gameboy")
    project = iso_camera(11.25, 6.875)

    # Stand the case on its bottom edge. Keys project toward the viewer.
    def p(x, y, z=0):
        return project(1.075 * x, z, -.935 * y)

    def panel(x, y, w, h, r, z=0):
        a, b = x+w, y+h
        return [p(u, v, z) for u, v in [
            (x+1, y), (a-1, y), (a, y+1), (a, b-r),
            (a-.125*r, b-.5*r), (a-.5*r, b-.125*r), (a-r, b),
            (x+1, b), (x, b-1), (x, y+1)]]

    # Two injection-moulded halves, with a rounded speaker corner.
    back = panel(0, 0, 21.25, 29.5, 5.5, -6.5)
    front = panel(0, 0, 21.25, 29.5, 5.5)
    i.poly(back, "#7789AD", "#475670", sil_w=3)
    for k, light, dark in [(0, "#FFFFFF", "#C6D6F0"), (1, "#CCD9EE", "#B7C7DF"),
                           (2, "#94ABCA", "#566D91"), (3, "#849BB9", "#536782")]:
        j = k + 1
        i.poly([back[k], back[j], front[j], front[k]], light, dark, sil_w=3)
    seam = panel(0, 0, 21.25, 29.5, 5.5, -3.375)
    i.line(seam[2:5], "#465675", .625, alpha=155)
    i.line([p(3.25, 0, -4.5), p(17.875, 0, -4.5)], "#566984", 1.25)
    i.poly(front, "#FFFFFF", "#B9C9E1", "d", sil_w=3)
    i.line(front[:3], "#FFFFFF", .875)
    i.line(front[2:8], "#DAE4F3", .75)

    # Dark bezel, power LED and recessed two-tone LCD.
    i.poly(panel(1.5, 2, 18.25, 13.25, 3), "#44516A", "#182440", silhouette=False)
    i.circle(*p(3, 8.25), .75, "#FFA460", "#F02745", silhouette=False)
    i.poly(panel(4.5, 3.375, 12.75, 10.5, 1), "#1A331F", "#78A137", silhouette=False)
    i.poly([p(x, y) for x, y in [(5.25, 4.25), (16.625, 4.25), (16.625, 13.25), (5.25, 13.25)]],
           "#E8FF73", "#7DC432", "v", silhouette=False)
    i.poly([p(x, y) for x, y in [(6, 4.25), (10.5, 4.25), (14.5, 13.25), (10, 13.25)]],
           "#FAFFB9", alpha=85, silhouette=False)

    # Direction pad with a single continuous raised cross.
    cross = [(-1.25,-3.875), (1.25,-3.875), (1.25,-1.25), (3.875,-1.25),
             (3.875,1.25), (1.25,1.25), (1.25,3.875), (-1.25,3.875),
             (-1.25,1.25), (-3.875,1.25), (-3.875,-1.25), (-1.25,-1.25)]
    pad = [[p(5.75+x, 20.375+y, z) for x, y in cross] for z in (0, 1.375)]
    i.poly(pad[0], INK, silhouette=False)
    for k in (0, 1, 2, 3, 5, 10):
        i.poly([pad[0][k], pad[0][k+1], pad[1][k+1], pad[1][k]],
               "#0B1426" if k % 2 else "#526079", silhouette=False)
    i.poly(pad[1], "#384762", "#101727", silhouette=False)
    i.line(pad[1][:2], "#7588A5", .625)

    for u, v in [(18.125, 18.5), (13.25, 21.5)]:
        def button(x, y, z):
            return p(u+y, v-x, z)
        iso_disc(i, button, 2.375, 0, 0, ("#8E809E", "#9B91A6"), None, outline=0)
        iso_disc(i, button, 2, 0, 1.25, ("#FF5888", "#CE0048"),
                 ("#9E093B", "#660F35"), outline=0)
        i.line([button(.5, -1.375, 1.25), button(1.375, -.75, 1.25)], "#FFC5CF", .75)

    for x in (5.5, 8.625):
        i.line([p(x, 27.5), p(x+1.5, 26.125)], "#536282", 1.125)
    for x in (15.25, 16.875, 18.5):
        i.line([p(x, 24.75), p(x+.625, 26.875)], "#6E7E9C", .8125)
    return i


def doom():
    """Praetor suit helmet, seen from above and to the wearer's left."""
    i = Icon("doom")

    def curve(a, b, c, d, x, y):
        return dict(kind="Cubic_To", cx1=a, cy1=b, cx2=c, cy2=d, x=x, y=y)

    def panel(points, light, dark=None, axis="v", alpha=255):
        i.poly(points, light, dark, axis, alpha, silhouette=False)

    # Olive shell and the lower edge of the armoured neck seal.
    shell = [curve(6, 10.5, 11.5, 4, 22, 4),
             curve(34.5, 4, 42, 12, 42, 24),
             curve(42, 31, 36, 36, 28, 40),
             curve(24, 42, 21, 44, 15, 44),
             curve(9, 44, 5, 41, 5, 35),
             curve(5, 29, 4.5, 24, 6, 18), dict(kind="Close")]
    i.bezier_fill(6, 18, shell, "#8CA344", "#263928", "d", sil_w=3.25)
    panel([(8, 35), (25, 27), (41.75, 24), (40, 30), (34, 35.75),
           (22, 42.5), (16, 44), (11, 43)], "#394450", "#0D1823")
    panel([(20, 10), (29, 6.5), (37, 10.25), (41, 17), (42, 24),
           (37, 30), (29, 32), (24, 18)], "#889C47", "#263E32", "d")
    for x, y in [(36, 13), (38, 15)]:
        i.line([(x, y), (x+1, y+2.25)], "#293A2D", 1.125)

    # The stepped metal brow continues around the visor into the temple.
    surround = [(5.5, 16), (13, 17.5), (17, 15.25), (28.5, 12.5),
                (35.5, 20.5), (33, 30), (25, 33.5), (16, 39),
                (7.5, 36), (4.75, 31), (4.75, 22)]
    i.poly(surround, "#404B56", "#101A25", sil_w=2.875)
    panel([(6, 18), (13.25, 18.75), (17, 16.5), (27.5, 14.5), (33, 21.25),
           (31, 28.5), (24, 31), (15.5, 37), (6, 34), (5, 28)],
          "#9CA7AD", "#3E4E5B")
    panel([(6, 19.5), (13.5, 20), (17, 18), (27.5, 15.5), (32, 21.5),
           (30.25, 28), (23.5, 30.25), (15, 36.25), (6, 34), (5, 27)],
          "#050C17", "#111C29")

    # Blue sky on smoke glass. Leave the upper rim in the shade of the brow.
    glass = [curve(10, 22.25, 13, 23, 17.5, 20),
             curve(19, 19, 25, 18, 26.75, 17.5),
             curve(31, 21, 31, 24, 29, 26.75),
             curve(23, 28.25, 20, 31, 15, 34.25),
             curve(6, 34, 4, 28, 7, 21), dict(kind="Close")]
    i.bezier_fill(7, 21, glass, "#2E88A9", "#050E1F", "v", silhouette=False)
    panel([(18, 20), (26.75, 17.5), (30, 22), (29, 26.75), (22, 29.5)],
          "#0A2434", "#050D17")
    panel([(7, 21), (11, 22), (12.75, 33.625), (8.25, 32), (6.125, 27)],
          "#74DFEE", "#0E3049", "v", 190)
    i.line([(8, 22), (12, 22.625), (14.75, 22.25)], "#CCFFFF", .875, alpha=205)
    i.line([(21, 20), (26, 18.625), (28, 21)], "#71AAAE", .75, alpha=155)

    # Tiered forehead shell and the raised central intake.
    crown = [curve(7, 8, 15.5, 3.5, 24, 4),
             curve(31.5, 4.5, 36, 8, 38, 12),
             curve(31, 8, 29, 14.25, 26, 14.75),
             curve(22, 15.25, 17, 16, 14, 18.5),
             curve(11, 19, 6, 18, 5.25, 16.5), dict(kind="Close")]
    i.bezier_fill(5.25, 16.5, crown, "#D3DF75", "#567333", "d", sil_w=3)
    i.bezier_stroke(6.5, 12.375, [curve(11, 15.5, 23, 11.5, 26, 9.5),
                    curve(28, 8.25, 31.5, 8, 34, 8.75)], "#40592D", .875)
    panel([(9.25, 9), (12.25, 5.875), (20, 4.125), (25, 5.5),
           (21, 8.875), (16.5, 7.5)], "#DAE89A", "#78904A")
    panel([(9.5, 9.5), (11.5, 6.75), (18, 6), (22, 8.25),
           (21, 10.5), (17, 8.625)], "#42515A", "#12212C")
    i.line([(10, 8), (12, 6.5), (18, 6), (21.5, 8)], "#D4DECD", 1.125)
    panel([(5.625, 15.125), (8.25, 15.5), (10, 14), (12, 15.625), (15, 15.75),
           (17.25, 14.5), (19, 15.5), (15.5, 17), (13.25, 19), (6, 18)],
          "#F0F5DC", "#87979D")
    i.line([(6.25, 18), (13.25, 19), (17.5, 16), (26.5, 14.5)], "#314032", 1)

    # Recessed red temple duct, slotted cheek guard and chin filter.
    i.line([(30.5, 13.25), (36, 20.25), (33.75, 28.25)], "#182531", 4)
    i.line([(31.375, 12.875), (37.125, 20), (35, 27.625)], "#DE4823", 1.375)
    i.line([(29.75, 14.375), (34.25, 20.75), (32.5, 27)], "#B4BDB3", .875)
    panel([(20, 34.625), (25, 31), (31, 29), (34, 29.5), (42, 23.875),
           (41.5, 28.25), (36, 34), (26, 39), (21, 38.25)],
          "#DCE1C4", "#6D8068", "d")
    panel([(30, 34), (41.5, 26.25), (40.5, 30), (33, 36), (25, 40)],
          "#6A794A", "#33492D", "d")
    for x, y in [(24.375, 33.5), (26.75, 32.25), (29.125, 31)]:
        i.line([(x, y), (x+1.25, y+1.75)], "#28333D", 1.125)
    i.poly([(5, 31), (10, 32), (14.5, 35), (17.25, 35.5), (22, 33.5),
            (26, 37.5), (23, 42), (16, 44), (9, 43), (5, 39), (4.5, 34)],
           "#627080", "#1A2633", "d", sil_w=3)
    panel([(5, 31), (10.25, 31.5), (15.5, 35.5), (14, 40.25), (9, 41), (5, 38)],
          "#B7C5C9", "#495765")
    panel([(6.75, 32), (10, 32), (13, 34.625), (11.75, 36), (8.25, 35)],
          "#566878", "#273543")
    i.line([(6.25, 37.375), (11.25, 39), (14, 38.5)], "#101D29", 1.25)
    i.line([(8, 40.25), (11.5, 41.25), (13.5, 41)], "#101D29", 1)
    panel([(18, 36.5), (22, 34.5), (25, 37.5), (22, 41.25), (18.5, 40.5)],
          "#192533", "#101621")
    i.line([(21, 37.25), (22.5, 36.75), (21.5, 39)], "#FFB631", 1)
    return i


def teapots():
    """The gallery's Utah teapot in turquoise glaze with a brass lid knob."""
    i = Icon("teapots")

    def c(x1, y1, x2, y2, x, y):
        return dict(kind="Cubic_To", cx1=x1, cy1=y1, cx2=x2, cy2=y2, x=x, y=y)

    def glaze(x, y, curves, light, dark=None, axis="v", rim=0, alpha=255):
        i.bezier_fill(x, y, curves + [dict(kind="Close")], light, dark, axis,
                      silhouette=bool(rim), sil_w=rim, alpha=alpha)

    def oval(x, y, a, b, light, dark=None):
        u, v = a * .5523, b * .5523
        glaze(x + a, y, [c(x + a, y + v, x + u, y + b, x, y + b),
                         c(x - u, y + b, x - a, y + v, x - a, y),
                         c(x - a, y - v, x - u, y - b, x, y - b),
                         c(x + u, y - b, x + a, y - v, x + a, y)], light, dark)

    # Based on the gallery's teapot_patches.ads viewed from above, spout
    # toward the lower left. Open up the grip and pouring lip at icon scale.
    handle = [c(41.25, 8.25, 45.25, 8.875, 42.25, 18.5),
              c(41, 22, 38.875, 25, 35, 27.25)]
    i.bezier_stroke(33.25, 15.75, handle, "#00639B", 3.25, silhouette=True, sil_w=5.875)
    i.bezier_stroke(33.25, 15.25, handle, "#16D7DA", 2.125)
    i.bezier_stroke(36, 12.75, [c(38.625, 10.625, 40.625, 10, 41.75, 10.875)],
                    "#B4FFFF", 1.125)

    body = [c(13.5, 18.625, 9.625, 25, 10, 30.25),
            c(10.5, 36.375, 17.5, 40.5, 25, 40.5),
            c(33.75, 40.5, 40.625, 35, 40, 28.875),
            c(39.625, 24.5, 36.875, 18.125, 35.375, 15.75),
            c(32, 10, 18, 10, 14.625, 15.75)]
    glaze(14.625, 15.75, body, "#69FFF0", "#005CBA", "d", rim=3.125)
    glaze(14.625, 15.75, [c(11, 23, 10.125, 29.375, 16.125, 32.375),
                          c(27.5, 38, 37.75, 30.75, 35.375, 22.75),
                          c(34, 17, 31.5, 14.5, 25, 14)],
          "#8EFFF0", "#00AEC7")
    glaze(11.25, 33.625, [c(19.25, 41, 38.375, 36.25, 39.875, 27.625),
                          c(42, 39, 19.75, 46.5, 11.25, 33.625)], "#0679B5", "#143D91")
    i.bezier_stroke(23.5, 38.75, [c(27, 39, 31.125, 38.125, 33.25, 36.5)], "#54DAFF", .875, alpha=172)
    i.bezier_stroke(17.5, 22.5, [c(16.5, 23.75, 15.875, 25.75, 16, 27.125)], "#DBFFFF", 2.25)
    i.circle(18.5, 29.75, .875, "#ABFFFF", silhouette=False)

    # The spout joins the bowl in front of its silhouette.
    spout = [c(9.25, 28.875, 10, 20.625, 6.125, 20.625),
             c(4.625, 20.625, 3.125, 21.25, 3, 22.5),
             c(8.25, 23, 4.875, 33.875, 13.625, 34.375),
             c(15.875, 34.625, 16.375, 29.75, 13.5, 27.75)]
    glaze(13.5, 27.75, spout, "#90FFF5", "#009ECA", "d", rim=3)
    glaze(4.25, 22.875, [c(9.5, 23.5, 7.5, 32.875, 15.5, 33.25),
                         c(10.125, 35.75, 8.25, 30.75, 7.25, 27.125),
                         c(6.625, 24.75, 6, 23.5, 4.25, 22.875)], "#00BFD3", "#0964AB")
    oval(6.25, 22.125, 3.125, 1.5, "#E3FFFF", "#61F7F1")
    oval(6.375, 22, 2, .875, INK, "#14507E")
    i.bezier_stroke(8.875, 24.375, [c(9.75, 26, 9.875, 28, 11.625, 29.125)], "#D4FFFC", 1.25)

    # Elliptical lid seat and the domed cap.
    oval(25, 16.875, 10.875, 5.875, "#004772", "#073C67")
    oval(25, 16.25, 10.25, 5, "#B6FFF9", "#0FADB9")
    oval(25, 16.25, 9.125, 4.25, "#007493", "#094B68")
    glaze(16.25, 16.625, [c(16.75, 13.75, 20.875, 11.875, 25, 11.875),
                           c(29.625, 11.875, 33.5, 14, 33.75, 16.625),
                           c(32.125, 20.875, 17.875, 20.875, 16.25, 16.625)],
          "#B6FFF8", "#08BBCC", "d")
    i.bezier_stroke(18.5, 16.125, [c(19.125, 15, 20.5, 14.5, 21.375, 14.25)], "#FFFFFF", 1.25)
    oval(25, 15.25, 3.625, 1.375, "#128D9F", "#0797AF")
    i.rrect(23, 9.75, 4, 5.625, 1.5, "#FFF498", "#BD560D", "h", silhouette=False)
    i.circle(25, 10.25, 3.75, "#A74F09", "#723713", "v", sil_w=2.875)
    i.circle(25, 9.625, 3.375, "#FFFF96", "#FF8A00", "v", silhouette=False)
    i.line([(23.375, 9.125), (24.125, 8.375), (25, 8.125)], "#FFFFE1", 1.125)
    return i


def bound_book(name, *, indexed):
    """Slim leather binding, shared by the two word references and the Bible."""
    if name == "thesaurus":
        back = ("#2CAAB0", "#06435C")
        edge = ("#0C928D", "#07324F")
        top = ("#6AF5DF", "#0EA4A2")
        cover = ("#10CFB3", "#005275")
        cap = ("#5CFBDD", "#068C99")
        spine = ("#003E60", "#1FC4B9")
        glint, hinge, trim = "#70FFF0", "#014661", "#69F8E0"
    elif indexed:
        back = ("#ED3446", "#751135")
        edge = ("#CF1F3B", "#7B0B2B")
        top = ("#FF8F81", "#E62744")
        cover = ("#FF6358", "#C4073A")
        cap = ("#FF907E", "#C01036")
        spine = ("#A10930", "#FF524C")
        glint, hinge, trim = "#FF9580", "#9B0E2D", "#FFA28B"
    else:
        back = ("#222530", "#070811")
        edge = ("#222431", "#05060C")
        top = ("#535664", "#10111B")
        cover = ("#393B46", "#030409")
        cap = ("#6B6E7D", "#11111A")
        spine = ("#080910", "#4D505E")
        glint, hinge, trim = "#8B91A3", "#07070E", "#727582"

    i = Icon(name)
    width, depth, height = 29, 15, 26.5

    # Use the same 45-degree azimuth as the Reference stack.
    project = iso_camera(9.25, 10.375)

    def p(u, v, y):
        return project(.84 * u, -.84 * v, -.84 * y)

    def panel(points, light, dark, axis="v", rim=0):
        i.poly([p(*pt) for pt in points], light, dark, axis,
               silhouette=bool(rim), sil_w=rim)

    def board(v, light, dark):
        panel([(0, v, 0), (width, v, 0), (width, v, height), (0, v, height)],
              light, dark, "d", 3)

    board(depth, *back)
    panel([(width, 0, 0), (width, depth, 0), (width, depth, height), (width, 0, height)],
          *edge, "h", 3)
    panel([(0, 0, 0), (width, 0, 0), (width, depth, 0), (0, depth, 0)],
          *top, "h", 3)

    board(0, *cover)
    # The leather wraps close to the paper, with a shallow radius at the hinges.
    arc = [(0, depth), (-2.375, 14.75), (-3.5, 13.375), (-4.375, 9),
           (-4.375, 3.25), (-4, .75), (-2.5, .125), (0, 0)]
    panel([(u, v, 0) for u, v in arc], *cap, "h", 3)

    # Extend the top of the page block into the binding.
    panel([(-1.625, 1.75, 0), (width, 1.75, 0), (width, depth - 2, 0),
           (-1.625, depth - 2, 0)], "#FFE2A4", "#FFFEF2", "d")
    panel([(width, 1.75, 0), (width, depth - 2, 0), (width, depth - 2, height - 1),
           (width, 1.75, height - 1)], "#FFFADE", "#DEAE77", "h")
    for v in (4, 10):
        i.line([p(-1.5, v, 0), p(width - .625, v, 0)], "#BB8851", .5, alpha=110)

    if indexed:
        # Successive index cuts recede through the book from front to back.
        for v, y in [(5.375, 5.75), (8.125, 13.25), (10.875, 20.75)]:
            panel([(width, v, y - 2.625), (width, v + 2, y - 2.25),
                   (width, v + 2, y + 1.5), (width, v, y + 2.625),
                   (width, v - 2.875, y + 2), (width, v - 3.5, y),
                   (width, v - 2.875, y - 2)], "#321D2E", "#925038")

    def binding(y0, y1, light, dark, rim=0):
        front = arc[5:]
        panel([(u, v, y0) for u, v in front] + [(u, v, y1) for u, v in reversed(front)],
              light, dark, "h", rim)

    binding(0, height, *spine, 3)
    i.line([p(-2.625, .25, 1), p(-2.625, .25, height - .75)], glint, .75)
    for y in (3.625, height - 6.375):
        binding(y, y + 2.75, "#E38A20", "#FFF895")
    i.line([p(.375, 0, .375), p(.375, 0, height - .5)], hinge, 1.125)
    i.line([p(1.375, 0, .75), p(width - .5, 0, .75)], trim, .875)

    return i, p, panel


def dictionary():
    i, _, panel = bound_book("dictionary", indexed=True)
    # Serif A, built from solid facets so the counter stays transparent.
    glyph = [
        [(4, 22), (4, 19.875), (6.25, 19.875), (12.75, 4.25),
         (15, 4.25), (9.5, 19.875), (11.75, 19.875), (11.75, 22)],
        [(13, 4.25), (16.875, 4.25), (23.25, 19.875), (25.25, 19.875),
         (25.25, 22), (16, 22), (16, 19.875), (18.25, 19.875)],
        [(10.875, 14.375), (16.875, 14.375), (17.75, 16.875), (10, 16.875)]]
    for dy, light, dark in [(1, "#9B102C", "#8A0824"), (0, "#FFFFED", "#FFE889")]:
        for shape in reversed(glyph):
            panel([(u, 0, y + dy) for u, y in shape], light, dark)
    return i


def thesaurus():
    """Gold-stamped serif T on the matching teal reference volume."""
    i, _, panel = bound_book("thesaurus", indexed=True)
    stamp = [(4, 4), (25, 4), (25, 10), (22, 10), (22, 7.5), (17, 7.5),
             (17, 19), (20, 19), (20, 22), (9, 22), (9, 19), (12, 19),
             (12, 7.5), (7, 7.5), (7, 10), (4, 10)]
    for dy, colors in [(1, ("#075260", "#002C48")), (0, ("#FFFFEC", "#FFE173"))]:
        panel([(u, 0, y+dy) for u, y in stamp], *colors)
    return i


def bible():
    """Black leather with a raised gold Latin cross."""
    i, p, panel = bound_book("bible", indexed=False)
    cross = [(12.5, 3.125), (17.25, 3.125), (17.25, 8.75), (23.75, 8.75),
             (23.75, 12.875), (17.25, 12.875), (17.25, 23.25), (12.5, 23.25),
             (12.5, 12.875), (6, 12.875), (6, 8.75), (12.5, 8.75)]
    for dy, light, dark in [(1.25, "#AC6715", "#7B3E0A"), (0, "#FFF992", "#FFAE17")]:
        panel([(u, 0, y + dy) for u, y in cross], light, dark)
    for u, y, end in [(12.875, 3.5, 16.875), (6.375, 9.125, 12.875), (17.125, 9.125, 23.375)]:
        i.line([p(u, 0, y), p(end, 0, y)], "#FFFFD8", .75)
    return i


def reference():
    """Three clothbound reference books, with gold tooling and a satin marker."""
    i = Icon("reference")
    project = iso_camera(5.5, 32.5)

    def book(x, y, z, length, width, colors):
        light, main, shade, edge = colors
        h = 6.75

        def p(u, v, w):
            return project(x + u, -y - v, z + w)

        def cover(w):
            return [p(0, 0, w), p(length, 0, w), p(length, width, w), p(0, width, w)]

        # Boards extend past the paper at the fore edge and at the foot.
        i.poly(cover(0), shade, edge, "v", sil_w=3)
        i.poly([p(length, 0, 0), p(length, width, 0), p(length, width, h),
                p(length, 0, h)], main, shade, "h", sil_w=3)
        i.poly([p(length, .5, 1.25), p(length, width - 1, 1.25),
                p(length, width - 1, h - 1.25), p(length, .5, h - 1.25)],
               "#FFFDEF", "#DBC59D", "h", silhouette=False)
        i.line([p(length, 2, 2.25), p(length, width - 1.25, 2.25)], "#9A765F", .5, alpha=120)
        i.poly(cover(h), light, main, "d", sil_w=3)

        # Sweep the rounded spine and the gilt bands along the binding.
        arc = [(0, 0), (-1.25, .625), (-1.875, 1.875), (-2, 3.375),
               (-1.875, 4.875), (-1.25, 6.125), (0, h)]

        def roll(start, end, a, b, outline=0):
            pts = [p(start, v, w) for v, w in arc] + [p(end, v, w) for v, w in reversed(arc)]
            i.poly(pts, a, b, "v", silhouette=bool(outline), sil_w=outline)

        i.poly([p(length, v, w) for v, w in arc], shade, edge, "v", silhouette=False)
        roll(0, length, main, shade, 3)
        i.poly([p(0, 0, 0), p(length, 0, 0), p(length, -1.875, 1.875),
                p(0, -1.875, 1.875)], shade, edge, "h", silhouette=False)
        i.line([p(.5, -1.375, 5.875), p(length - .5, -1.375, 5.875)], light, 1)
        for u in (3.125, length - 5):
            roll(u, u + 1.875, "#FFF6A6", "#E79322")
        if z:
            i.line([p(0, -.5, .25), p(length, -.5, .25), p(length, width, .25)],
                   INK, 1, alpha=200)
        return p

    book(0, 0, 0, 24.75, 18.5, ("#69FFDF", "#10C79C", "#007365", "#014555"))
    book(1.375, 1.375, 6.75, 24, 18.5, ("#83E8FF", "#248BFF", "#2243BE", "#101E71"))
    p = book(0, 0, 13.5, 24, 18, ("#FF9581", "#F12345", "#B11434", "#730C2C"))

    def lid(u, v):
        return p(u, v, 6.75)

    i.line([lid(0, 2), lid(24, 2)], "#A3112D", 1, alpha=180)
    frame = [lid(2.75, 4.25), lid(21.25, 4.25), lid(21.25, 15.375), lid(2.75, 15.375)]
    i.line(frame + frame[:1], "#FFD887", .875)
    ribbon = [p(24, 8, 3.75), p(24, 13, 3.75), p(25.75, 13, 3.5),
              p(25.75, 13, -4.25), p(25.75, 10.5, -1.5), p(25.75, 8, -4.25),
              p(25.75, 8, 3.5)]
    i.line(ribbon + ribbon[:1], "#70310E", 1.5)
    i.poly(ribbon, "#FFF359", "#FF910A", "v", silhouette=False)
    i.line([ribbon[0], ribbon[1]], "#FFFEAA", 1)
    return i


def wifi():
    """Three raised signal bands and a bright blue emitter."""
    i = Icon("wifi")
    for r in (28.875, 19.25, 9.625):
        def band(offset):
            return [(24 + r * math.sin(math.radians(a)),
                     37.375 + offset - r * math.cos(math.radians(a)))
                    for a in range(-36, 37, 6)]
        i.line(band(1.25), "#104491", 5.25, silhouette=True, sil_w=8)
        i.line(band(0), "#49ECFF", 5.25, silhouette=True, sil_w=8,
               end_color="#1680FB", grad_dir="v")
        i.line(band(-1.375), "#CAFBFF", .875, alpha=195)
    i.circle(24, 37.5, 3.875, "#46EEFF", "#1363E7", "v", sil_w=2.75)
    i.circle(23, 36.125, 1.125, "#E3FFFF", alpha=210, silhouette=False)
    return i


def battery():
    """A polished battery case with a recessed three-segment charge meter."""
    i = Icon("battery")
    i.rrect(37, 17.5, 6.375, 13, 2, "#EDF5FF", "#647995", sil_w=3)
    i.rrect(4.625, 12, 34.875, 25, 4, "#859DB7", "#44546F", sil_w=3)
    i.rrect(4.625, 11, 34.875, 24, 4, "#FCFFFF", "#9CAFC8", sil_w=3)
    i.line([(8.625, 12), (35.5, 12)], "#FFFFFF", 1.25)
    i.rrect(7.125, 13.625, 29.875, 19.5, 2.125, "#142130", "#3B5060", silhouette=False)
    for x in (8.625, 18, 27.375):
        i.rrect(x, 15.25, 8, 16.25, 1, "#75FF9C", "#00964F", "v", silhouette=False)
        i.rrect(x, 16, 8, 6.5, .875, "#C8FF9E", "#5BFF87", "v",
                alpha=150, silhouette=False)
        i.line([(x+1.25, 16.5), (x+6.75, 16.5)], "#E5FFCE", .875)
    return i


def speaker(name, muted=False):
    """A silver horn with a recessed driver, blue sound waves or a red cross."""
    i = Icon(name)

    def oval(x, rx, ry, light, dark, rim=0):
        def arc(a, b, c, d, u, v):
            return dict(kind="Cubic_To", cx1=x+a, cy1=24+b, cx2=x+c, cy2=24+d,
                        x=x+u, y=24+v)

        h, v = rx * .552285, ry * .552285
        path = [arc(h, -ry, rx, -v, rx, 0), arc(rx, v, h, ry, 0, ry),
                arc(-h, ry, -rx, v, -rx, 0), arc(-rx, -v, -h, -ry, 0, -ry),
                dict(kind="Close")]
        i.bezier_fill(x, 24-ry, path, light, dark, "v", silhouette=bool(rim), sil_w=rim)

    # Cylindrical back, flared bell and rolled silver lip.
    i.rrect(4.625, 16, 10, 16, 2.5, "#B9CDE6", "#435B7A", sil_w=3)
    i.line([(6.75, 18.875), (11, 18.875)], "#F3FCFF", 1.5)
    i.line([(6.75, 29.5), (11, 29.5)], "#394D6B", 1.375)
    i.poly([(11, 16), (20.5, 8.5), (20.5, 39.5), (11, 32)],
           "#EFF9FF", "#788CA9", "v", sil_w=3)
    i.poly([(11, 16), (20.5, 8.5), (20.5, 15), (11, 20)], "#FFFFFF", "#D7E8F7", silhouette=False)
    i.poly([(11, 28.25), (20.5, 33), (20.5, 39.5), (11, 32)],
           "#8CA1B9", "#51627B", silhouette=False)
    oval(20.5, 6.25, 15.5, "#F4FDFF", "#A7BDD6", 3)
    oval(20.75, 4.75, 13, "#0D1929", "#455A71")
    oval(20, 3.625, 8.5, "#0A1321", "#111F30")
    if muted:
        oval(19.5, 2.375, 5.75, "#CFDBE5", "#5F7085")
        for a, b in [(31.25, 41), (41, 31.25)]:
            i.line([(a, 18.5), (b, 29.5)], INK, 8)
        for a, b in [(31.25, 41), (41, 31.25)]:
            i.line([(a, 18.5), (b, 29.5)], "#FF6557", 5.375,
                   end_color="#E60931", grad_dir="v")
    else:
        oval(19.5, 2.375, 5.75, "#53EFFF", "#0877E6")
        for r in (11.5, 19):
            arc = [(22.25 + r * math.cos(math.radians(a)), 24 + r * math.sin(math.radians(a)))
                   for a in range(-39, 40, 6)]
            i.line(arc, "#61F0FF", 4.375, silhouette=True, sil_w=7,
                   end_color="#1379FF", grad_dir="v")
    return i


def volume():
    return speaker("volume", False)


def volume_muted():
    return speaker("volume-muted", True)


def zones():
    """A three-node zone map, each trust domain a separate CuBit cube."""
    i = Icon("zones")
    # The three silver conduits meet behind the coloured blocks.
    path = [(24, 12), (10.75, 33), (37.25, 33), (24, 12)]
    i.line(path, "#798CAB", 4.5, silhouette=True, sil_w=7.5)
    i.line([(x - .5, y - .875) for x, y in path], "#E5F2FF", 1.875)

    def node(x, y, colors):
        shine, light, mid, dark, deep = colors
        p = iso_camera(x, y)
        r = 4.75
        hull, center = cubit_cube_profile(p, r)
        a, b, c, d, e, f = hull
        i.poly(hull, deep, sil_w=3.125)
        i.poly([f, center, d, e], mid, dark, "v", silhouette=False)
        i.poly([center, b, c, d], dark, deep, "d", silhouette=False)
        i.poly([a, b, center, f], shine, light, "v", silhouette=False)
        i.line([f, center, b], shine, 1.125, alpha=216)
        i.line([center, d], light, 1, alpha=165)
        i.line([a, f], "#FFFFFF", .875, alpha=185)

    node(24, 12.5, ("#ECD8FF", "#BB8CFF", "#A875FA", "#7433E5", "#401597"))
    node(11, 34.5, ("#C4F7FF", "#44D1FF", "#2CC3FF", "#1378F3", "#123C98"))
    node(37, 34.5, ("#C4FFD5", "#43F796", "#23EA9C", "#00AD6D", "#01645C"))
    return i


def secrets():
    """A blue steel vault with a six-spoke brass handwheel."""
    i = Icon("secrets")
    project = iso_camera(6.5, 8.875)

    # u runs across the door, v into the safe, and y down from the top.
    def p(u, v, y):
        return project(u, -v, -y)

    def plate(v, inset, cut):
        a, b, c = inset, 27 - inset, 23.25 - inset
        return [p(x, v, y) for x, y in [(a + cut, a), (b - cut, a),
                (b, a + cut), (b, c - cut), (b - cut, c), (a + cut, c),
                (a, c - cut), (a, a + cut)]]

    # Chamfered case and recessed door.
    front, back = plate(0, 0, 1.5), plate(13.25, 0, 1.5)
    i.poly(back, "#7B9CCE", "#163163", sil_w=3.125)
    for k, colors in [(7, ("#92BFEF", "#7392C0")), (0, ("#D6EEFF", "#77A8ED")),
                      (1, ("#85B4E5", "#4272B6")), (2, ("#4475BD", "#163563")),
                      (3, ("#243F73", "#0C213F"))]:
        j = (k + 1) % 8
        i.poly([front[k], back[k], back[j], front[j]], *colors, "v", sil_w=3)
    i.poly(front, "#8BBAEE", "#315FA6", "d", sil_w=3)
    i.line(front[7:] + front[:3], "#E6F9FF", 1.125)
    i.line(front[3:7], "#183969", 1.25)
    door = plate(0, 2, 1.25)
    i.poly(door, "#162036", "#102344", "v", silhouette=False)
    i.poly(plate(0, 3, .75), "#466A9C", "#203963", "d", silhouette=False)
    i.line(door[3:7], "#91B3E3", .75)

    # Two polished barrel hinges mounted at the edge of the door.
    for h in (4.125, 14.625):
        a, b = p(24.875, 0, h), p(24.875, 0, h + 4.625)
        i.line([a, b], INK, 4.25)
        i.line([a, b], "#87A4C8", 2.875)
        i.line([p(24.375, 0, h), p(24.375, 0, h + 4.125)], "#EFFBFF", 1.125)

    # All the round parts are coaxial and lie parallel to the door.
    def wheel(u, v, z):
        return p(13.25 + u, -z, 10.25 + v)

    def rim(radius, z):
        return [wheel(radius * math.cos(n * math.pi / 8),
                      radius * math.sin(n * math.pi / 8), z) for n in range(16)]

    def circle(radius, z, color, width):
        points = rim(radius, z)
        i.line(points, color, width)
        i.line([points[-1], points[0]], color, width)

    # The recessed mounting plate keeps the brass spokes legible.
    iso_disc(i, wheel, 7.5, 0, 0, ("#071428", "#0C1935"), None, outline=0)
    spokes = [(math.cos(math.radians(deg)), math.sin(math.radians(deg)))
              for deg in range(-90, 270, 60)]
    for u, v in spokes:
        i.line([wheel(0, 0, 1.5), wheel(9.625 * u, 9.625 * v, 1.5)], "#101B30", 3.5)
    for u, v in spokes:
        i.line([wheel(0, 0, 2.125), wheel(9.625 * u, 9.625 * v, 2.125)], "#A6530A", 1.75)
        i.line([wheel(0, 0, 2.625), wheel(9.625 * u, 9.625 * v, 2.625)], "#FFE057", 1.375)

    circle(6.375, 2.125, "#984406", 2.25)
    circle(6.375, 2.75, "#FFB313", 1.75)
    i.line(rim(6.375, 2.875)[7:16], "#FFF189", 1.25)

    # The rounded brass tips protrude past the rim like a ship's wheel.
    for u, v in spokes:
        i.line([wheel(8.375 * u, 8.375 * v, 2.625),
                wheel(9.625 * u, 9.625 * v, 2.625)], "#FFC426", 2.375)
        i.circle(*wheel(9.625 * u, 9.625 * v, 2.875), 1.125,
                 "#FFFFB5", "#FFBA14", "v", silhouette=False)
    iso_disc(i, wheel, 2.375, 2.5, 1.125, ("#FFFFC4", "#FFB51B"),
             ("#FFAC1B", "#9C4B0B"), outline=0)
    iso_disc(i, wheel, 1, 3.625, 0, ("#F9FFFF", "#47678C"), None, outline=0)
    return i


def tasks():
    """Five utilisation columns on a ceramic processor package."""
    i = Icon("tasks")
    p = iso_camera(24, 28.875)

    def contact(side, u, v, z):
        return p(u, v, z) if side else p(v, u, z)

    # Just the two outer rear contacts are visible behind the bars.
    for side in (0, 1):
        v = 7.875
        a = contact(side, -10, v, -1.5)
        b = contact(side, -14.125, v, -1.5)
        i.line([a, b], "#FFC03A", 2.25, silhouette=True, sil_w=4.75)

    def rim(r, z):
        s = r - 1.5
        return [p(x, y, z) for x, y in [(-s, -r), (s, -r), (r, -s), (r, s),
                                         (s, r), (-s, r), (-r, s), (-r, -s)]]

    base, top = rim(11.5, -4.75), rim(11.5, 0)
    i.poly(base, INK, sil_w=3)
    for k in range(1, 6):
        shade = "#203150" if k < 4 else "#445978"
        i.poly([base[k], base[k + 1], top[k + 1], top[k]], shade, INK, sil_w=3)
    i.poly(top, "#879DBD", "#42526B", "d", sil_w=3)
    i.poly(rim(9.75, 0), "#34435C", "#0D1631", silhouette=False)
    i.line(top[2:6], "#AFC9E0", .875)

    # Fold each gold contact over the lip, then out along the board.
    for side in (0, 1):
        for v in (-7.875, -2.625, 2.625, 7.875):
            def pin(u, offset, z):
                return contact(side, u, v + offset, z)

            a, b, c, d = [(11.5, -1.5), (13.25, -1.5), (13.25, -3.875), (14.375, -3.875)]
            i.line([pin(u, 0, z) for u, z in (a, b, c, d)], "#BA6706", 2.375,
                   silhouette=True, sil_w=4.75)
            for (u, z), (w, h), colors in [(a, b, ("#FFFFAB", "#FFC62E")),
                                          (b, c, ("#FFBA0D", "#E5780B")),
                                          (c, d, ("#FFFB92", "#FFAA14"))]:
                i.poly([pin(u, -1.25, z), pin(u, 1.25, z), pin(w, 1.25, h), pin(w, -1.25, h)],
                       *colors, "v", silhouette=False)

    # Adjacent columns share a vertical edge along the chip diagonal.
    for x, height, colors in [
        (-8, 12.25, ("#C8FFBE", "#55FF8B", "#08DE86", "#00AD72", "#006456")),
        (-4, 17.5, ("#C7FFFF", "#5FFFFF", "#00F8FD", "#02ADA9", "#00657C")),
        (0, 23.25, ("#C1F7FF", "#4CDFFF", "#1EBFFF", "#1876FF", "#2333BA")),
        (4, 14, ("#F5DAFF", "#D8A5FF", "#BA78FF", "#8D3AEE", "#5016A8")),
        (8, 17.5, ("#FFFBB0", "#FFDD45", "#FFAD18", "#F66915", "#B8321E")),
    ]:
        shine, light, mid, dark, deep = colors
        r = 2
        a, b, c, d = [p(x + u, -x + v, height) for u, v in
                      [(-r, -r), (r, -r), (r, r), (-r, r)]]
        e, f, g = p(x + r, -x - r, 0), p(x + r, -x + r, 0), p(x - r, -x + r, 0)
        i.poly([b, c, f, e], dark, deep, "v", sil_w=3)
        i.poly([c, d, g, f], light, dark, "v", sil_w=3)
        i.poly([a, b, c, d], shine, mid, "v", sil_w=3)
        i.line([d, c, b], shine, .875)
    return i


def notes():
    """Top-bound notepad with a violet cover and a sharpened cedar pencil."""
    i = Icon("notes")
    project = iso_camera(25.5, 8)
    v, a = PAL["violet"], PAL["alloy"]

    # Offset each layer along the normal to the pad.
    slope = 0.25

    def page(x, y, z=0):
        return project(x, y, z - y * slope)

    corners = [(0, 0), (22, 0), (22, 25), (21, 26), (1, 26), (0, 25)]

    def layer(depth):
        return [project(x, y - slope * depth, -slope * y - depth) for x, y in corners]

    top, paper, cover = layer(0), layer(4), layer(6.25)
    i.poly(cover, v[1], v[3], sil_w=2.625)
    i.poly(paper[1:] + cover[:0:-1], v[1], v[2], sil_w=2.625)
    i.poly(top[1:] + paper[:0:-1], "#9CAAC4", "#E0E7F1", "v", sil_w=2.5)
    i.line(layer(2)[1:5], "#72859E", 0.875)
    i.line(paper[1:5], "#47307E", 0.875)
    i.poly(top, "#FFFFFF", "#FFF1C9", "d", sil_w=2.5)
    i.line([page(3.75, 5), page(3.75, 25)], "#F98B80", 1.125)
    for y, end in [(8, 13.5), (12.25, 12), (16.5, 14.5), (20.75, 11)]:
        i.line([page(6, y), page(end, y)], "#448399", 1.5)

    # Three punched holes and metal loops around the top edge.
    for x in (3, 8.5, 14):
        i.circle(*page(x, 3), 1.875, INK, silhouette=False)
        wire = [page(x, 3), page(x, 3, 2.25), page(x, 2.5, 3.75),
                page(x, 1, 4.5), page(x, -0.5, 4), page(x, -1, 2.75), page(x, -1)]
        i.line(wire, INK, 3.375, silhouette=True, sil_w=3.375)
        i.line(wire[:-1], a[1], 1.5)
        i.line(wire[2:4], "#FFFFFF", 1.25)

    # The pencil runs along the pad. Its cross section spans the X axis
    # and the page normal, placing its lowest vertex at page height.
    radius = 3.25
    angles = [math.radians(deg) for deg in (135, 75, 15, -45)]
    normal = 1 / math.sqrt(1 + slope * slope)

    # Turn the pencil slightly on the page so the eraser clears the binding.
    angle = math.radians(5)
    cosine, sine = math.cos(angle), math.sin(angle)

    def pencil(x, y, height):
        lift = (radius * math.cos(math.radians(15)) + height) * normal
        along = (y - 33.5) / normal
        u = 22.25 + x * cosine - along * sine
        v = 33.5 + (along * cosine + x * sine) * normal
        return project(u, v + slope * lift, lift - slope * v)

    # Contact shadow on the leaves, darkening towards the near edge.
    i.poly([page(15.75, 3.5), page(17.5, 1), page(22, 2), page(22, 25),
            page(21, 26), page(14.75, 26), page(13.75, 23.5)],
           "#4E3142", alpha=66, silhouette=False)

    i.poly([page(22, 2), page(22, 25), paper[2], page(22, 1, -4.25)],
           "#422346", alpha=95, silhouette=False)

    def section(y, r):
        return [pencil(r * math.cos(t), y, r * math.sin(t)) for t in angles]

    # The three visible faces share vertices all the way to the graphite.
    def facets(start, end, colors):
        for k, color in enumerate(colors):
            i.poly([start[k], start[k + 1], end[k + 1], end[k]], color, silhouette=False)

    eraser = section(3, 2.625)
    cap = section(3.5, 3)
    band = section(5.75, 3.375)
    lip = section(8.25, 3.375)
    barrel = section(8.75, radius)
    wood = section(26.5, radius)
    lead = section(29.75, 1.5)
    tip = pencil(0, 33.5, 0)
    hull = [*eraser, cap[-1], band[-1], lip[-1], wood[-1], tip,
            wood[0], lip[0], band[0], cap[0]]
    i.line(hull + [hull[0]], INK, 2.25, silhouette=True, sil_w=2.25)
    i.poly(hull, INK, silhouette=False)
    facets(eraser, cap, ["#FFE0C3", "#FF978A", "#D54F42"])
    facets(cap, band, ["#FFB8A5", "#FC6961", "#B12C45"])
    facets(band, lip, ["#FAFFFF", "#ACBFD6", "#50637E"])
    facets(lip, barrel, ["#A6BDCF", "#71889F", "#25364F"])
    facets(barrel, wood, ["#FFEB75", "#FFB21F", "#B8560E"])
    i.line([barrel[1], wood[1]], "#FFF0A2", 0.875, alpha=205)
    facets(wood, lead, ["#FFEDBD", "#EBA968", "#A75530"])
    i.poly([*lead, tip], INK, silhouette=False)
    return i


def clock():
    """Twin-bell alarm clock with a red enamel shell and brass fittings."""
    i = Icon("clock")
    p = iso_camera(22.875, 25.625)
    scale = 0.755
    tilt = math.radians(10)
    st, ct = math.sin(tilt), math.cos(tilt)

    # Align the dial with the world X axis and lean the case back slightly.
    def case(u, v, w=0):
        return p(scale * u, scale * (w * ct - v * st), scale * (v * ct + w * st))

    def cubic(a, b, end):
        return dict(kind="Cubic_To", cx1=a[0], cy1=a[1], cx2=b[0], cy2=b[1],
                    x=end[0], y=end[1])

    def disc(r, w, light, dark, outline=0):
        k = 0.552285 * r

        def pt(x, y):
            return case(x, y, w)

        path = [cubic(pt(r, k), pt(k, r), pt(0, r)),
                cubic(pt(-k, r), pt(-r, k), pt(-r, 0)),
                cubic(pt(-r, -k), pt(-k, -r), pt(0, -r)),
                cubic(pt(k, -r), pt(r, -k), pt(r, 0)), dict(kind="Close")]
        i.bezier_fill(*pt(r, 0), path, light, dark, "d", silhouette=bool(outline), sil_w=outline)

    # Splayed feet and the near bell stem sit behind the case.
    for sign in (-1, 1):
        foot = [case(sign * x, y, 3.5) for x, y in
                [(5.75, -10), (9, -9.5), (11.75, -15.625), (10.75, -16.75), (8.25, -16.75)]]
        i.poly(foot, "#FFDC69", "#C36818", "h", sil_w=2.5)
    stem = [case(6.5, 10), case(11, 18)]
    i.line(stem, INK, 4.25)
    i.line(stem, "#FFD15D", 2.125)
    i.line([case(0, 13), case(0, 19.625)], INK, 2.25)
    i.line([case(-2, 19.5), case(2, 19.5)], INK, 4.5)
    i.line([case(-2, 19.5), case(2, 19.5)], "#FFD259", 2.25)

    # Two circular end caps and their common tangents form the drum.
    radius = 15.25
    angle = math.atan2(ct - st, 1)

    def edge(t, w):
        return case(radius * math.cos(t), radius * math.sin(t), w)

    a, b = angle - math.pi / 2, angle + math.pi / 2
    disc(radius, -4.5, "#FF7258", "#871539", 2.625)
    i.poly([edge(a, -4.5), edge(b, -4.5), edge(b, 4.5), edge(a, 4.5)],
           "#FF7258", "#871539", "d", sil_w=2.625)
    disc(radius, 4.5, "#FF7651", "#D70D38", 2.625)
    i.line([edge(math.radians(t), 4.5) for t in range(-42, 63, 8)],
           "#9E1235", 0.875, alpha=190)
    disc(13.25, 4.5, "#71213A", "#FF9C79")
    disc(12.125, 4.5, "#FFFFFF", "#FFE8B7")
    i.line([edge(math.radians(t), 4.5) for t in range(65, 151, 10)],
           "#FFCDC1", 1.125)

    # Twelve indices, black hands and a single vermilion sweep hand.
    def tick(n, r):
        t = math.pi * n / 6
        return case(r * math.sin(t), r * math.cos(t), 4.5)

    for n in range(12):
        if n % 3 == 0:
            i.line([tick(n, 8.375), tick(n, 10.125)], "#24334A", 1.75)
        else:
            i.circle(*tick(n, 10.25), 0.625, "#65728A", silhouette=False)
    hub = case(0, 0, 4.5)
    i.line([case(-5.375, 3.75, 4.5), hub, case(6.125, 3.5, 4.5)], INK, 2.125)
    i.line([hub, case(3.5, -7.75, 4.5)], "#ED3443", 1.125)
    i.circle(*hub, 1.75, "#FF6947", "#CD142E", silhouette=False)

    # Project each bell axis and use its foreshortening to draw the rim.
    def draw_bell(sign):
        t = sign * math.radians(34)
        s, c = math.sin(t), math.cos(t)

        # Seat the far bell directly on the curved housing.
        u, v = (-11.75, 12.75) if sign < 0 else (12, 16)

        def bell(h):
            return case(u + h * s, v + h * c)

        x, y = bell(0)
        dx, dy = bell(1)
        length = math.hypot(dx - x, dy - y)
        nx, ny = (dx - x) / length, (dy - y) / length
        r = 6.25
        rim = math.sqrt(max(0, 1 - length * length / (1.5 * scale ** 2)))

        def dome(u, v):
            return x + r * (-ny * u + nx * v * 0.86), y + r * (nx * u + ny * v * 0.86)

        k = 0.552285
        path = [cubic(dome(-1, k), dome(-k, 1), dome(0, 1)),
                cubic(dome(k, 1), dome(1, k), dome(1, 0)),
                cubic(dome(1, -k * rim), dome(k, -rim), dome(0, -rim)),
                cubic(dome(-k, -rim), dome(-1, -k * rim), dome(-1, 0)),
                dict(kind="Close")]
        i.circle(*bell(6.75), 1.375, "#FFEE98", "#CC7219", sil_w=2)
        i.bezier_fill(*dome(-1, 0), path, "#FF8D69", "#DC1833", "d", sil_w=2.5)
        i.line([dome(1.025 * math.cos(j * math.pi / 10), -rim * math.sin(j * math.pi / 10))
                for j in range(11)], "#961738", 1.625)
        i.line([dome(-1, 0.125), dome(-0.625, 0.125 - rim * 0.75),
                dome(0, 0.125 - rim), dome(0.625, 0.125 - rim * 0.75), dome(1, 0.125)],
               "#FF7853", 0.875)
        i.line([dome(-0.6, 0.5), dome(-0.375, 0.6875), dome(-0.125, 0.75)],
               "#FFE3BD", 1.25)

    draw_bell(-1)
    draw_bell(1)
    return i


def weather():
    """Sunlit cumulus with a warm sun and cool, shaded billows."""
    i = Icon("weather")
    project = iso_camera(19, 31)

    # The sun and its rays are behind the cloud.
    sx, sy = project(1.25, -10.75, 7.5)

    def ray(angle, r):
        t = math.radians(angle)
        return sx + r * math.cos(t), sy + r * math.sin(t)

    for angle in (-137, -92, -47, -2):
        i.line([ray(angle, 13.5), ray(angle, 15.25)], "#FFBF28", 2.5,
               silhouette=True, sil_w=4.5)
    i.circle(sx, sy, 9.25, "#FFDC31", "#F26B15", "d", sil_w=2.625)
    i.circle(sx - 1, sy - 1.375, 7.5, "#FFF99B", "#FFB408", "d", silhouette=False)
    i.line([ray(a, 6.5) for a in range(-156, -99, 12)], "#FFFFDF", 1.5)

    # Spherical billows rise from an isometric footprint. In this projection
    # a world-space unit perpendicular to the view spans sqrt(3/2) units.
    billows = [(10, -6.75, 0.75, 7.25), (-8.5, 0.5, 0, 6.875),
               (-1.5, -0.75, 5.875, 8.625), (8.75, 2.25, 0.875, 7.25), (-0.75, 5.75, 0.375, 6.25)]
    cloud = [(*project(x, y, z), radius * math.sqrt(1.5)) for x, y, z, radius in billows]
    # Paint each lighting layer across the whole cloud to join adjacent lobes.
    for u, v, r in cloud:
        i.circle(u, v, r, "#AEE7FF", "#3768C1", "v", sil_w=2.625)
    for u, v, r in cloud:
        i.circle(u - r * 0.04, v - r * 0.11, r * 0.895, "#CCF1FF", "#76AFF3",
                 "v", silhouette=False)
    for u, v, r in cloud:
        i.circle(u - r * 0.07, v - r * 0.22, r * 0.77, "#FFFFFF", "#BAE4FF",
                 "v", silhouette=False)
    u, v, r = cloud[2]
    i.line([(u + r * 0.75 * math.cos(math.radians(t)),
             v - 1.125 + r * 0.75 * math.sin(math.radians(t)))
            for t in range(-155, -98, 12)], "#FFFFFF", 1.625)
    return i


def calendar():
    """A ring-bound desk calendar on a folded cobalt stand."""
    i = Icon("calendar")
    p = iso_camera(24, 11.875)

    # The page follows the front incline. Offset stacked sheets along its normal.
    slope = 0.46

    def page(x, down, lift=2):
        return p(x, down * slope + lift, lift * slope - down)

    # Fold two panels over the ridge. The rear panel ends at the desk,
    # leaving the space between the feet transparent.
    peak = p(13.5, 0, 0)
    heel = p(13.5, -10, -20.5)
    toe = page(13.5, 20.5, 0)
    inner = p(13.5, -8, -20.5)
    ridge = p(13.5, 0, -4.1)
    i.poly([p(-13.5, 0, -4.1), ridge, inner, p(-13.5, -8, -20.5)],
           "#142341", "#364D99", "v", sil_w=2.625)
    i.poly([peak, heel, inner, ridge], "#84B5FF", "#4763BB", "v", sil_w=2.625)
    i.poly([peak, ridge, p(13.5, 16.4 * slope, -20.5), toe],
           "#4265BC", "#273D85", "v", sil_w=2.625)
    i.poly([page(-13.5, 0, 0), peak, toe, page(-13.5, 20.5, 0)],
           "#6598ED", "#28489C", sil_w=2.625)

    # Visible cut edges of the paper block and the scarlet binding strip.
    def sheet(h):
        return [page(x, y, h) for x, y in [(-13, 0), (13, 0), (13, 18.75),
                                            (12, 19.5), (-12.25, 19.5), (-13, 18.75)]]

    base, top = sheet(0), sheet(2)
    i.poly(base[1:] + top[:0:-1], "#7789AB", "#D1E2F4", "v", sil_w=2.5)
    i.line([page(13, 5.75, 1), page(13, 18.75, 1), page(12, 19.5, 1)], "#61779C", 0.75)
    i.poly(top, "#FFFFFF", "#FFF1D1", "d", sil_w=2.5)
    i.poly([top[0], top[1], page(13, 5.75), page(-13, 5.75)],
           "#FF7750", "#E5193E", "d", silhouette=False)
    i.poly([top[1], base[1], page(13, 5.75, 0), page(13, 5.75)],
           "#CC2145", "#8B163E", silhouette=False)
    i.line([page(-12.5, 0.5), page(12.5, 0.5)], "#FFB184", 0.875)
    i.line([page(-13, 5.75), page(13, 5.75)], "#AE1B3B", 0.875)

    # Twin wire rings pass through the pages and over the ridge.
    for x in (-8, 8):
        wire = [page(x, 3), p(x, 4.125, 0.625), p(x, 3.375, 2.5),
                p(x, 1.875, 3.5), p(x, 0, 3.5), p(x, -1.5, 2.375), p(x, -2.25, 0)]
        i.line([page(x + 0.875, 0.75), page(x + 1.25, 2.875)], "#820F30", 2.25, alpha=120)
        i.circle(*wire[0], 2, "#7E182B", silhouette=False)
        i.line(wire, INK, 3.875, silhouette=True, sil_w=3.875)
        i.line(wire, "#B3C6DF", 1.75)
        i.line(wire[2:5], "#FFFFFF", 1.25)

    # Lift the lower corner above the next leaf.
    start, end = page(8, 19.5), page(13, 14.25)
    fold = page(10.125, 15.75, 2.875)
    i.poly([start, top[3], top[2], end], "#4C6C9C", "#C1DDF8", "d", silhouette=False)
    i.poly([start, page(9.25, 14.625), end], "#B58551", alpha=105, silhouette=False)
    i.poly([start, fold, end], "#FFF6CA", "#FFB044", "d", silhouette=False)

    # Leave the last cell clear for the upturned page corner.
    for row, count in enumerate((4, 4, 3)):
        for col in range(count):
            x, y = -10.25 + col * 5.625, 7.625 + row * 3.875
            color = "#EF2541" if (row, col) == (1, 2) else "#354E70"
            i.poly([page(x, y), page(x + 3.75, y), page(x + 3.75, y + 2.375),
                    page(x, y + 2.375)], color, silhouette=False)
    return i


def screenshot():
    """An upright monitor behind a screen-space selection and scissors."""
    i = Icon("screenshot")
    p = iso_camera(10, 29)
    v, s = PAL["violet"], PAL["slate"]

    # A low violet stand behind the upright screen.
    i.poly([p(9, 8, 0), p(23, 8, 0), p(23, 0, 0), p(23, 0, 2),
            p(23, 8, 2), p(9, 8, 2)], v[2], v[3], sil_w=2.5)
    i.poly([p(9, 8, 2), p(23, 8, 2), p(23, 0, 2), p(9, 0, 2)], v[0], v[2], sil_w=2.5)
    i.poly([p(13, 5, 2), p(19, 5, 2), p(19, 5, 12), p(13, 5, 12)], v[3], v[1], sil_w=2.5)

    def screen(x, y, depth=0):
        return p(x, 4 - depth, 26 - y)

    edge = [(1, 0), (33, 0), (34, 1), (34, 19), (33, 20), (1, 20), (0, 19), (0, 1)]
    front = [screen(x, y) for x, y in edge]
    back = [screen(x, y, 4) for x, y in edge]
    i.poly(back, v[2], v[3], sil_w=2.5)
    i.poly(back[:3] + front[2::-1], v[0], v[2], sil_w=2.5)
    i.poly([back[2], back[3], front[3], front[2]], v[2], "#271858", sil_w=2.5)
    i.line([back[0], back[1]], "#FFFFFF", 1, alpha=175)
    i.poly(front, "#8A60EA", "#3A1D85", sil_w=2.5)
    i.poly([screen(2, 2), screen(32, 2), screen(32, 18), screen(2, 18)],
           "#20BDCB", "#3826AC", "v", silhouette=False)
    i.poly([screen(2, 2), screen(14, 2), screen(8, 18), screen(2, 18)],
           "#BCFFFF", alpha=55, silhouette=False)

    # The marquee and scissors face the viewer, in the icon's own XY plane.
    # Draw the dashes across the bezel with a contrasting keyline.
    dashes = []
    for x, dx in [(4, 1), (28, -1)]:
        for y, dy in [(15, 1), (31, -1)]:
            dashes.append([(x + 2.75 * dx, y), (x, y), (x, y + 2.75 * dy)])
        dashes.append([(x, 21.75), (x, 24.25)])
    for y in (15, 31):
        for x in (11, 18):
            dashes.append([(x, y), (x + 3, y)])
    for points in dashes:
        i.line(points, INK, 3)
        i.line(points, "#FFFFFF", 1.625)

    # Set the pivot just beyond the selection, leaving room for both loops.
    pivot_x = 32
    grip_x = 41.25
    for sign in (-1, 1):
        blade = [(pivot_x - 12.75, 31 - sign * 6.5), (pivot_x - 8.75, 31 - sign * 6.25),
                 (grip_x - 1, 31 + sign * 4.5), (grip_x - 2, 31 + sign * 7),
                 (pivot_x - 9.75, 31 - sign * 3.5)]
        i.line(blade + [blade[0]], INK, 2.25)
        i.poly(blade, "#FFFFFF", "#CBDEEF", silhouette=False)
    i.circle(pivot_x, 31, 1.375, s[1], INK, silhouette=False)
    for y in (24.5, 37.5):
        i.circle(grip_x, y, 5.625, INK, silhouette=False)
        i.circle(grip_x, y, 4.5, "#FF8971", "#E2273C", silhouette=False)
        i.circle(grip_x, y, 2.25, INK, "#493749", silhouette=False)
        i.line([(grip_x - 3, y - 1.5), (grip_x - 1.5, y - 3)], "#FFD6C1", 1)
    return i


def photos():
    """Down-left camera with a silver top plate and a projecting glass lens."""
    i = Icon("photos")
    p = iso_camera(18.5, 22.5)
    a, s = PAL["alloy"], PAL["slate"]

    # The clipped corners carry through the grip and the top plate.
    def outline(z):
        return [p(x, y, z) for x, y in [(2, 0), (28, 0), (30, 2), (30, 11),
                                         (28, 13), (2, 13), (0, 11), (0, 2)]]

    foot, belt, top = outline(0), outline(13), outline(18.5)
    for low, high, colors in [(foot, belt, [("#414B69", "#1D2639"), ("#53617C", "#283246"),
                                           ("#455371", "#20273C")]),
                              (belt, top, [(a[2], a[3]), (a[1], a[2]), (a[0], a[1])])]:
        for k, pair in enumerate(colors, 2):
            i.poly([low[k], low[k + 1], high[k + 1], high[k]], *pair, sil_w=2.75)
    i.poly(top, "#EDF4FE", "#A6B9CF", "d", sil_w=2.75)
    i.line(top[4:] + top[:2], "#FFFFFF", 1.1, alpha=200)
    i.line(belt[2:6], INK, 1.125)

    # Raised viewfinder with a sloping shoulder and a dark front window.
    def finder(x, z):
        return p(x, 11.5, z)

    i.poly([p(8, 12.5, 18.5), p(21.5, 12.5, 18.5), p(22.5, 4, 18.5), p(10, 4, 18.5)],
           "#263552", alpha=110, silhouette=False)
    i.poly([finder(8, 18.5), finder(10, 23.5), finder(19, 23.5), finder(21, 18.5)],
           "#C3D3E8", "#72849C", silhouette=False)
    i.poly([finder(19, 23.5), p(19, 4, 23.5), p(21, 4, 18.5), finder(21, 18.5)],
           a[3], "#334360", silhouette=False)
    i.poly([finder(10, 23.5), p(10, 4, 23.5), p(19, 4, 23.5), finder(19, 23.5)],
           "#FFFFFF", "#E2E9F5", sil_w=2.5)
    i.line([finder(10, 23.5), finder(19, 23.5)], "#FFFFFF", 1)
    i.line([finder(11.75, 21), finder(17.25, 21)], INK, 2.5)

    def shutter(u, v, z):
        return p(25 + u, 7 + v, z)

    iso_disc(i, shutter, 3.25, 18.5, 1.875, ("#FF9A76", "#E62938"), ("#992733", INK), outline=0)
    i.line([shutter(-2, 0, 20.375), shutter(-1, -1.5, 20.375)], "#FFE7CC", 1)
    i.line([p(24, 13, 15.75), p(26, 13, 15.75)], "#136D80", 1.75)
    for x in (23.5, 26):
        i.line([p(x, 13, 3), p(x, 13, 10.25)], "#14192D", 1.25)

    # Project the barrel rings in the XZ plane, coaxial with the aperture.
    def lens(u, v, depth):
        return p(13.75 + u, depth, 9.25 + v)

    iso_disc(i, lens, 9.5, 13, 3, (s[1], INK), ("#657490", "#1A2237"))
    iso_disc(i, lens, 9, 16, 3.75, (a[0], a[2]), ("#CCD8EC", "#45506D"))
    iso_disc(i, lens, 7.75, 19.75, 1.25, ("#384762", "#101629"), (a[2], INK))
    iso_disc(i, lens, 6.375, 21, 0, ("#89FFF4", "#1085C8"), None, outline=0)
    iso_disc(i, lens, 4.25, 21, 0, ("#284384", "#111A41"), None, outline=0)
    i.line([lens(-7.75, 2.5, 19.75), lens(-6.5, 5.25, 19.75), lens(-4.25, 7, 19.75)],
           "#F6FAFF", 1.125, alpha=220)
    i.circle(*lens(-2, 1.75, 21), 1.75, "#FFFFFF", "#C4FFFF", silhouette=False)
    i.circle(*lens(1.75, -2, 21), 0.875, "#77EFEA", silhouette=False)
    return i


def music():
    """Studio headphones with a curved band and coaxial earcups."""
    i = Icon("music")
    p = iso_camera(24, 27.5)
    v, s = PAL["violet"], PAL["slate"]

    def driver(u, v, x):
        return p(x, u, v)

    # Sweep a rectangular band around a half ellipse in the XZ plane.
    def band(k, y, offset):
        angle = k * math.pi / 16
        return p(-(14.75 + offset) * math.cos(angle), y,
                 3 + (17 + offset) * math.sin(angle))

    def strip(start, stop, a, b, colors):
        # Eight evenly spaced samples per edge fit one CVIF polygon.
        steps = [start + (stop - start) * k / 7 for k in range(8)]
        points = [band(k, *a) for k in steps]
        points += [band(k, *b) for k in reversed(steps)]
        i.poly(points, *colors, sil_w=2.5)

    # At about 49 degrees the outer surface turns towards the viewer.
    # The earcups conceal both ends of the band.
    strip(0, 4.375, (-3.75, -1.5), (3.75, -1.5), (s[0], s[2]))
    strip(4.375, 15, (-3.75, 1.5), (3.75, 1.5), ("#DCC5FF", "#6E3CCE"))
    strip(0, 7, (3.75, 1.5), (3.75, -1.5), (v[1], v[3]))
    strip(7, 15, (3.75, 1.5), (3.75, -1.5), (v[1], v[3]))
    i.line([band(k, 3.75, 1.5) for k in range(2, 15)], "#E2DDFF", 1.125)
    i.line([band(k, -2, 1.5) for k in range(5, 12)], "#FFFFFF", 1.25, alpha=190)

    # The rear pad faces the camera. Its central recess is visible.
    iso_disc(i, driver, 7.75, -16.75, 4, (v[1], v[2]), (v[0], v[2]))
    iso_disc(i, driver, 8.5, -12.75, 5, (s[0], s[2]), (s[1], INK))
    iso_disc(i, driver, 5.5, -7.75, 0, (INK, s[3]), None, outline=0)

    i.line([driver(5.5, 1, -7.75), driver(5, 2.5, -7.75), driver(3, 4.5, -7.75)],
           "#94AAC4", 1, alpha=135)

    # The near cup hides the band end. The bevel steps down to a metal cap.
    iso_disc(i, driver, 8.5, 7.75, 5, (s[0], s[2]), (s[0], s[3]))
    iso_disc(i, driver, 8, 12.75, 3.75, (v[0], v[2]), (v[1], v[3]))
    iso_disc(i, driver, 6.25, 16.5, 1.25, (s[1], s[3]), (v[0], v[1]), outline=0)
    i.line([driver(7, 1, 16.5), driver(6, 3.5, 16.5), driver(4, 5.75, 16.5)],
           "#E7DCFF", 1.125, alpha=210)
    for y, size in [(-3, 1.75), (0, 3.75), (3, 2.5)]:
        i.line([driver(y, -size, 17.75), driver(y, size, 17.75)], "#68F4E4", 1.625)
    return i


def audio_mixer():
    """Three-channel mixing console with raised faders and a stereo meter."""
    i = Icon("audio-mixer")
    p = iso_camera(23, 4.125)
    slope = 0.4

    # Offset the controls along the normal to the sloping faceplate.
    def deck(x, y, h=0):
        return p(x, y + slope * h, h - y * slope)

    corners = [(1, 0), (25, 0), (26, 1), (26, 22.5),
               (25, 23.5), (1, 23.5), (0, 22.5), (0, 1)]
    rim = [deck(x, y) for x, y in corners]
    foot = [p(x, y, -14.25) for x, y in corners]
    for k, color in [(1, "#45516D"), (2, "#374469"), (3, "#677FB1"), (4, "#596D95")]:
        i.poly([rim[k], rim[k + 1], foot[k + 1], foot[k]], color, "#1A233D", sil_w=2.625)

    # Grille cut into the side of the chassis.
    for y in (4, 7.25, 10.5):
        i.line([p(26, y, -7.25), p(26, y, -11.5)], "#0E162C", 1.375)
    i.poly(rim, "#B3C5D8", "#627999", sil_w=2.625)

    def panel(x, y, w, d, light, dark):
        i.poly([deck(x, y), deck(x + w, y), deck(x + w, y + d), deck(x, y + d)],
               light, dark, "d", silhouette=False)

    panel(1.25, 0.875, 23.5, 21.5, "#FAFCFF", "#A4B6D2")
    i.line(rim[4:] + rim[:2], "#F4FFFF", 1, alpha=195)

    # Recessed display with a recording lamp and two level meters.
    panel(2.25, 1.75, 21.5, 5.25, "#10162B", "#344160")
    i.circle(*deck(5, 4.375), 1.75, "#FFAD87", "#FF133B", "d", silhouette=False)
    i.circle(*deck(4.375, 4.375), 0.625, "#FFE8B6", silhouette=False)
    for y, peak in [(3.375, 22), (5.5, 18.25)]:
        for start, end, color in [(8.5, 16, "#51FF95"), (17, peak, "#FFDC49")]:
            i.line([deck(start, y), deck(end, y)], color, 1.375)

    # Each channel has a position and three colors for its fader cap.
    channels = [(5.5, 13.375, "#76FFF3", "#02B3CC", "#0F627D"),
                (13, 19.5, "#FFEE71", "#FFA017", "#B14E12"),
                (20.5, 15.125, "#FF8E7B", "#F62746", "#99223D")]

    # Recessed slots with a bright lip and graduation marks.
    for x, position, *_ in channels:
        i.line([deck(x + 0.5, 9), deck(x + 0.5, 21)], "#FFFFFF", 2.75)
        i.line([deck(x, 9), deck(x, 21)], INK, 2.375)

        for y in (9.125, 12.125, 15.125, 18.125, 21.125):
            if abs(y - position) > 2:
                i.line([deck(x - 2.875, y), deck(x - 2.125, y)], "#63779A", 0.75)

    # Draw the raised caps and their shadows last.
    def fader(x, y, light, dark, side):
        def cap(dx, dy, h):
            return deck(x + dx, y + dy, h)

        i.poly([cap(u, v, 0) for u, v in [(-2.25, -1.625), (3.75, -1.625),
                                           (3.75, 2.5), (-2.25, 2.5)]],
               "#15223C", alpha=112, silhouette=False)
        top = [cap(u, v, 2.625) for u, v in [(-3, -2), (3, -2), (3, 2), (-3, 2)]]
        i.poly([top[1], cap(3, -2, 0), cap(3, 2, 0), top[2]], side, INK, silhouette=False)
        i.poly([top[2], cap(3, 2, 0), cap(-3, 2, 0), top[3]], dark, side, silhouette=False)
        i.poly(top, light, dark, "v", silhouette=False)
        i.line([cap(-2.75, 0, 2.625), cap(2.75, 0, 2.625)], "#FFFFFF", 1.125)

    for channel in channels:
        fader(*channel)
    return i


def storage():
    """Cutaway hard drive above a second, emerald snapshot drive."""
    i = Icon("storage")
    p = iso_camera(27, 3.875)
    corners = [(2, 0), (20, 0), (22, 2), (22, 27),
               (20, 29), (2, 29), (0, 27), (0, 2)]

    def rim(z):
        return [p(x, y, z) for x, y in corners]

    # Two metal caddies with chamfered corners and separate activity lamps.
    def drive(z, front, side, light):
        top, bottom = rim(z), rim(z - 6.25)
        i.poly(top[1:7] + bottom[6:0:-1], *side, "v", sil_w=2.625)
        i.poly([top[3], top[4], bottom[4], bottom[3]], *front, "h", silhouette=False)
        i.poly(top[4:7] + bottom[6:3:-1], *front, "v", silhouette=False)
        i.line([p(5, 29, z - 3), p(12.5, 29, z - 3)], "#19243B", 2.125)
        i.circle(*p(17.125, 29, z - 3), 1.375, light, silhouette=False)

    drive(-8.5, ("#4AE4CD", "#198E91"), ("#13778D", "#114462"), "#A7FFDC")
    drive(0, ("#EFF6FF", "#9EB1C7"), ("#8596B2", "#435576"), "#00D57E")
    i.poly(rim(0), "#FAFEFF", "#B6C9DC", "d", sil_w=2.625)
    well = [(3, 1.75), (19, 1.75), (20.25, 3), (20.25, 26), (19, 27.25),
            (3, 27.25), (1.75, 26), (1.75, 3)]
    i.poly([p(x, y, 0) for x, y in well], "#18223C", "#455572", "v", silhouette=False)

    # The platter and spindle share a vertical axis.
    def platter(u, v, h):
        return p(11 + u, 17.75 + v, h)

    radius, height = 8.875, 0.875
    iso_disc(i, platter, radius, 0, height, ("#A8FFFC", "#5189E9"), ("#749ADB", INK), outline=0)
    for angle in (25, 205):
        points = [platter(0, 0, height)]
        for t in range(angle, angle + 60, 15):
            a = math.radians(t)
            points.append(platter(radius * math.cos(a), radius * math.sin(a), height))
        i.poly(points, "#FFFFFF", alpha=165, silhouette=False)
    iso_disc(i, platter, 3, height, 0, ("#43557E", INK), None, outline=0)
    i.circle(*platter(0, 0, 1.25), 1.625, "#FFFFFF", "#ACC7E8", "d", silhouette=False)

    # Tapered actuator over the disk, hinged on a brass pivot.
    arm = [(12.5, 6.25), (17.5, 6.25), (17.25, 10), (17.25, 16.625), (15.625, 16.625)]
    i.poly([p(x, y, 1.125) for x, y in arm], "#27325B", silhouette=False)
    i.poly([p(x, y, 2.625) for x, y in arm], "#FFED8F", "#FF9422", "d", silhouette=False)
    i.circle(*p(15, 7.25, 3), 2.875, "#FFEF95", "#EC7D16", "d", silhouette=False)
    i.circle(*p(15, 7.25, 3), 1.125, INK, silhouette=False)

    for x in (5, 8):
        i.line([p(x, 4, 0), p(x, 7, 0)], "#9EBCDE", 1.125)
    return i


def docs():
    """A document with a full-width red heading and a viewer-facing magnifying glass."""
    i = Icon("docs")
    p = iso_camera(24.625, 3.875)

    # Keep the top sheet inclined and stack the leaves straight down the Z axis.
    def page(x, y, depth=0):
        return p(0.96 * x, 0.864 * y, -0.24 * y - depth)

    corners = [(0, 0), (23, 0), (23, 29), (0, 29)]
    top = [page(x, y) for x, y in corners]
    edge = [page(x, y, 4.5) for x, y in corners[1:]]
    i.poly(edge + top[:0:-1], "#4D70A9", "#A4C0E6", "v", sil_w=2.625)
    i.line([page(0.75, 29, 2.25), page(22.5, 29, 2.25)], "#59739A", 0.875)
    i.poly(top, "#FFFFFF", "#FFF2D7", "d", sil_w=2.625)

    i.poly([page(0, 2), page(23, 2), page(23, 7.875), page(0, 7.875)],
           "#FF8660", "#E71C40", "d", silhouette=False)
    i.line([page(2.5, 5), page(17.5, 5)], "#FFFFFF", 1.375)
    for y, end in [(11.875, 19.5), (17.625, 19), (23.375, 11.5)]:
        i.line([page(3.5, y), page(end, y)], "#4B678B", 1.875)

    # The glass sits in front of the page, parallel to the screen.
    center = (30.5, 28.75)

    def glass(x, y):
        return center[0] + x, center[1] + y

    grip = [glass(6, 6), glass(11.75, 11.75)]
    i.line(grip, INK, 7.5)
    i.line(grip, "#F53D4C", 4.5)
    i.line([glass(7.75, 6.25), glass(11.75, 10.25)], "#FF9B70", 1.125)
    i.circle(*center, 10.25, INK, silhouette=False)
    i.circle(*center, 8.875, "#F3FAFF", "#778DAB", "d", silhouette=False)
    i.circle(*center, 7.25, "#DCFFFF", "#40C2EF", "d", silhouette=False)
    i.line([glass(-1.375, -3.25), glass(4.75, 0.25)], "#1874AE", 2.25)
    i.line([glass(-4.375, 0.875), glass(0.875, 3.875)], "#1874AE", 2.25)
    i.line([glass(-5.625, -1.625), glass(-4.625, -3.75), glass(-2.875, -5.25)], "#FFFFFF", 1.5)
    return i


def video():
    """An open film clapperboard with a hinged striped bar."""
    i = Icon("video")
    p = iso_camera(9, 12)

    scale = 0.925

    # Keep the slate upright. The moving bar pivots about the depth axis.
    def face(x, y, depth=0):
        return p(scale * x, -scale * depth, -scale * y)

    angle = math.radians(28.5)
    c, s = math.cos(angle), math.sin(angle)

    def bar(x, y, depth=0):
        return face(x * c + y * s, y * c - x * s, depth)

    front = [face(x, y) for x, y in [(0, 0), (34, 0), (34, 17.5),
                                     (32.5, 19), (1.5, 19), (0, 17.5)]]
    i.poly([front[1], face(34, 0, 5), face(34, 17.5, 5), face(32.5, 19, 5),
            front[3], front[2]], "#4E3B97", "#221846", sil_w=2.625)
    i.poly([front[0], face(0, 0, 5), face(34, 0, 5), front[1]],
           "#BBC7DD", "#717D9D", "d", sil_w=2.625)
    i.poly(front, "#9964F8", "#4823B0", "v", sil_w=2.625)

    i.line([face(0.875, 5.25), face(0.875, 17), face(1.875, 18)], "#DCCBFF", 1.125, alpha=185)

    # The diagonal markings run in opposite directions on the two jaws.
    i.poly([face(0, 0), face(34, 0), face(34, 4.625), face(0, 4.625)],
           "#313D54", INK, silhouette=False)
    i.poly([bar(0, -5), bar(0, -5, 5), bar(34, -5, 5), bar(34, -5)],
           "#A4B6CD", "#586981", "v", sil_w=2.625)
    i.poly([bar(34, -5), bar(34, -5, 5), bar(34, 0, 5), bar(34, 0)],
           "#62728E", "#293A57", sil_w=2.625)
    i.poly([bar(0, -5), bar(34, -5), bar(34, 0), bar(0, 0)],
           "#47536C", INK, sil_w=2.625)
    for x in (6.5, 15.5, 24.5):
        i.poly([face(x + 3.25, 0), face(x + 8, 0), face(x + 4.75, 4.625), face(x, 4.625)],
               "#FFFFFF", "#C8D5E5", silhouette=False)
        i.poly([bar(x, -5), bar(x + 4.75, -5), bar(x + 8, 0), bar(x + 3.25, 0)],
               "#FFFFFF", "#DDE5F3", silhouette=False)

    i.line([face(7, 0), face(33.75, 0)], "#F4F8FF", 0.875, alpha=205)
    i.line([face(0, 4.625), face(34, 4.625)], "#263251", 1.125)

    # Metal hinge plate and rivets.
    plate = [bar(0, -5), bar(4.25, -5), face(6, 3.75), face(5, 5), face(0, 5)]
    i.line(plate + [plate[0]], INK, 1.625)
    i.poly(plate, "#EBF3FC", "#8499BA", "d", sil_w=2.5)
    i.circle(*bar(2, -2.75), 1, INK, silhouette=False)
    i.circle(*face(3.25, 2.875), 1, INK, silhouette=False)

    # Play button faces the viewer so the triangle reads at Deskbar size.
    x, y = 22.625, 32.875
    i.circle(x, y + 0.875, 9.75, INK, silhouette=False)
    i.circle(x, y + 0.875, 8.5, "#EF9E2A", "#B33B13", "v", silhouette=False)
    i.circle(x, y, 7.75, "#FFE758", "#FF7F16", "d", silhouette=False)
    i.line([(x - 5.875, y - 2), (x - 4.5, y - 4.25), (x - 2.625, y - 5.625)],
           "#FFFECD", 1.125)
    i.poly([(x - 2, y - 4.75), (x + 5.5, y), (x - 2, y + 4.75)], "#2C205B", silhouette=False)
    return i


def signal():
    """Flat Signal Desktop mark, from https://signal.org/brand/ (Signal Logo)."""
    i = Icon("signal")
    white = "#FFFFFF"
    i.circle(24, 24, 22.5, "#3B45FD", silhouette=False)

    # Signal-Logo-White_on_Ultramarine.svg uses a 1080-unit artboard.
    # Keep the geometry in circles and polygons for the Ada export as well.
    def fill(*points):
        i.poly([(24 + (x - 540) / 24, 24 + (y - 540) / 24) for x, y in points],
               white, silhouette=False)

    # Thirteen equal arcs, with three custom pieces around the tail.
    def polar(r, a):
        return (540 + r * math.cos(a), 540 + r * math.sin(a))

    half_arc = math.asin(51.499 / 337.5)
    for n in range(-8, 5):
        angle = n * math.pi / 8
        fill(*(polar(r, angle + step * half_arc)
               for r, steps in [(337.5, (-1, 0, 1)), (305.859, (1, 0, -1))]
               for step in steps))

    fill((467.4, 837.2), (459.9, 867.9), (422.6, 856.5), (387, 840.9),
         (355, 848.4), (347.8, 817.6), (391.1, 807.5), (423.9, 823))
    fill((321.1, 823.8), (328.3, 854.6), (273.4, 867.4), (247, 866.5),
         (225.9, 854.1), (213.5, 833), (212.6, 806.6), (225.4, 751.7),
         (256.2, 758.9), (243.4, 813.8), (243.8, 823.7), (248.5, 831.5),
         (256.3, 836.2), (266.2, 836.6))
    fill((262.4, 732.2), (231.6, 725), (239.1, 693), (223.5, 657.4),
         (212.1, 620.1), (242.8, 612.6), (257, 656.1), (272.5, 688.9))

    i.circle(24, 24, 274.219 / 24, white, silhouette=False)
    fill((273.2, 806.8), (301.6, 684.9), (299.8, 672.5), (410, 670),
         (407.5, 780.2), (395.1, 778.4))
    return i


def mail():
    """Airmail stack with a brass envelope and a raised wax seal."""
    i = Icon("mail")
    p = iso_camera(20.5, 18)
    a = PAL["alloy"]

    def letter(x, y, z, height, top, left, right):
        def at(u, v, h=height):
            return p(x + u, y + v, z + h)

        i.poly([at(0, 19, 0), at(27, 19, 0), at(27, 19), at(0, 19)], *left, sil_w=2.5)
        i.poly([at(27, 19, 0), at(27, 0, 0), at(27, 0), at(27, 19)], *right, sil_w=2.5)
        i.poly([at(0, 0), at(27, 0), at(27, 19), at(0, 19)], *top, "d", sil_w=2.5)
        return at

    letter(0.75, 0, 0, 3, (a[0], a[1]), (a[1], a[2]), (a[2], a[3]))
    mid = letter(0, 1, 3.5, 3.75, ("#FFFFFF", a[1]), ("#FFFFFF", "#CBDDEE"), (a[1], "#879FB7"))
    for k in range(5):
        x = 1 + 5.25 * k
        i.poly([mid(x, 19, 0), mid(x + 2.75, 19, 0), mid(x + 4.5, 19), mid(x + 1.75, 19)],
               "#DF4944" if k % 2 == 0 else "#2374C1", silhouette=False)
    i.line([mid(0, 19, 0), mid(27, 19, 0), mid(27, 0, 0)], INK, 1.125)
    i.line([mid(0, 19), mid(27, 19), mid(27, 0)], INK, 1.25)
    i.line([mid(27, 14, 2), mid(27, 5, 2)], "#75899F", 0.875)
    env = letter(0, 0, 8, 3.5, ("#FFE481", "#ED8826"),
                 ("#FFCE55", "#CC6D13"), ("#BE6818", "#823612"))
    i.poly([env(0, 0), env(0, 19), env(13.5, 10)], "#FFDA56", "#F59D1B", silhouette=False)
    i.poly([env(27, 0), env(27, 19), env(13.5, 10)], "#FFBE43", "#DD7012", silhouette=False)
    i.poly([env(0, 19), env(13.5, 8), env(27, 19)], "#FFF1A7", "#FFB12B", silhouette=False)
    i.line([env(0, 19), env(13.5, 8), env(27, 19)], "#8E400F", 1.625)
    i.line([env(1.75, 1.75), env(13.5, 13), env(25.25, 1.75)], "#762E0D", 3.25)
    i.poly([env(0, 0), env(27, 0), env(13.5, 13)], "#FFF8AE", "#FFA622", silhouette=False)
    i.line([env(0.75, 0.75), env(13.5, 12.25), env(26.25, 0.75)], "#FFF7BB", 1.125)
    i.line([env(0, 0), env(0, 19), env(27, 19)], "#FFF4A7", 1, alpha=190)

    def wax(u, v, z):
        return env(13.5 + u, 11.5 + v, 3.5 + z)

    iso_disc(i, wax, 4.5, 0, 1.875, ("#FF9263", "#E12037"), ("#BA281F", "#792133"), outline=0)
    # The seal carries a raised miniature of the CuBit cube.
    i.poly([wax(-2, 2, 2), wax(2, 2, 2), wax(2, 2, 4.5), wax(-2, 2, 4.5)],
           "#FFDE99", "#FFAA54", silhouette=False)
    i.poly([wax(2, 2, 2), wax(2, -2, 2), wax(2, -2, 4.5), wax(2, 2, 4.5)],
           "#FFBB6A", "#E87432", silhouette=False)
    i.poly([wax(-2, -2, 4.5), wax(2, -2, 4.5), wax(2, 2, 4.5), wax(-2, 2, 4.5)],
           "#FFFFFF", "#FFF8D3", silhouette=False)
    return i


def feeds():
    """Folded newspaper with a screen-facing orange RSS badge."""
    i = Icon("feeds")
    p = iso_camera(3.625, 10.125)
    w, r, h = 29.5, 4.5, 19.25

    def page(x, y, depth=0):
        return p(x, -depth, -y)

    def fold(x, t, inset=0):
        a = t * math.pi / 8
        return page(x, -(r - inset) * math.sin(a), r - (r - inset) * math.cos(a))

    # The fold joins two vertical leaves. Its open end shows the inner sheets.
    i.poly([fold(w, t) for t in range(9)] + [page(w, h, 2*r), page(w, h)],
           "#334664", "#839DBA", sil_w=2.625)
    for inset, tone in [(1.25, "#E2EEFF"), (2.75, "#A6BED4")]:
        i.line([page(w, h-0.5, inset)] + [fold(w, t, inset) for t in range(9)] +
               [page(w, h-0.5, 2*r-inset)], tone, 0.875)
    i.poly([fold(0, t) for t in range(6, -1, -1)] +
           [fold(w, t) for t in range(7)], "#B8CEE4", "#FFFFFF", "d", sil_w=2.625)
    i.poly([page(0, -0.25), page(w, -0.25), page(w, h), page(0, h)],
           "#FFFFFF", "#F8EBD0", sil_w=2.625)
    i.line([page(0, h), page(w, h), fold(w, 0), fold(w, 1), fold(w, 2)], INK, 1.125)

    # Two lines of headline type and a fine rule, all printed on the front leaf.
    for y, end, height in [(0.375, 27, 2.5), (4.25, 19.5, 1.875)]:
        i.poly([page(2, y), page(end, y), page(end, y + height), page(2, y + height)],
               "#192D46", silhouette=False)
    i.line([page(1.875, 7.5), page(25.75, 7.5)], "#E14722", 1.125)

    i.poly([page(2, 9.25), page(14, 9.25), page(14, 17.25), page(2, 17.25)],
           "#1093D5", "#83EFFF", silhouette=False)
    i.poly([page(10 + 1.5 * math.cos(a * math.pi / 5), 11.375 + 1.5 * math.sin(a * math.pi / 5))
            for a in range(10)], "#FFEE81", silhouette=False)
    i.poly([page(2, 16), page(6.25, 12), page(10.5, 17.25), page(2, 17.25)],
           "#007D91", "#034D6D", silhouette=False)
    i.poly([page(6, 17.25), page(11.25, 12.5), page(14, 15.25), page(14, 17.25)],
           "#7BD95F", "#08A496", silhouette=False)
    for y, end in [(10, 25.3125), (13.25, 24.375), (16.5, 21.5625)]:
        i.line([page(16.875, y), page(end, y)], "#455B75", 1.625)

    # Ink the complete badge rim, including the part overlapping the paper.
    i.circle(35.5, 35.5, 10.875, INK, silhouette=False)
    i.circle(35.5, 35.5, 9.5, "#FFBC21", "#EE4106", "d", silhouette=False)
    i.circle(31.625, 39.375, 1.75, "#FFFFFF", silhouette=False)
    for radius in (5.375, 9.875):
        i.line([(31.625 + radius * math.sin(k * math.pi / 16),
                 39.375 - radius * math.cos(k * math.pi / 16)) for k in range(9)],
               "#FFFFFF", 2.375)
    return i


def osk():
    """Compact mechanical keyboard with staggered porcelain keys."""
    i = Icon("osk")
    p = iso_camera(16.375, 6.5)

    # Tilt the entire keyboard about its long axis. The keys travel along
    # the normal to the deck and the base is parallel to the key faces.
    def deck(x, y, z=0):
        return p(x, 0.923 * y + 0.385 * z, 0.923 * z - 0.385 * y)

    corners = [(1.5, 0), (31.5, 0), (33, 1.5), (33, 16.5),
               (31.5, 18), (1.5, 18), (0, 16.5), (0, 1.5)]
    rim = [deck(x, y) for x, y in corners]
    sole = [deck(x, y, -4.25) for x, y in corners]
    i.poly(sole, "#353C44", "#1E242C", sil_w=2.75)
    i.poly(sole[1:7] + rim[6:0:-1], "#666F78", "#303945", sil_w=2.75)
    i.poly([rim[4], rim[5], sole[5], sole[4]], "#A6AFB8", "#646F7B", silhouette=False)
    i.poly(rim, "#DBE0E4", "#939FA9", "d", sil_w=2.75)
    inset = [(2, 1.25), (31, 1.25), (31.75, 2), (31.75, 15.75),
             (31, 16.5), (2, 16.5), (1.25, 15.75), (1.25, 2)]
    i.poly([deck(x, y) for x, y in inset], "#3D464E", "#192129", silhouette=False)

    def key(x, y, width):
        x += 0.125
        end, lip = x + width - 0.25, y + 3.5
        face = [(x + 0.5, y), (end - 0.5, y), (end, y + 0.5), (end, lip - 0.5),
                (end - 0.5, lip), (x + 0.5, lip), (x, lip - 0.5), (x, y + 0.5)]
        top = [deck(u, v, 2.125) for u, v in face]
        wall = [deck(end, y + 0.5), deck(end, lip), deck(x, lip - 0.5)]
        i.poly(wall + [top[6], top[5], top[4], top[3], top[2]],
               "#BABBB7", "#626C76", "h", silhouette=False)
        i.poly(top, "#FFFFFF", "#EAE7DA", "d", silhouette=False)

    for col in range(6):
        key(2 + col * 5, 2, 4)
    key(2, 7, 6.5)
    for col in range(3):
        key(9.5 + col * 5, 7, 4)
    key(24.5, 7, 6.5)
    key(2, 12, 4.75)
    key(7.75, 12, 17.5)
    key(26.25, 12, 4.75)

    # Return arrow on the right-hand key.
    def legend(points, color, width):
        i.line([deck(x, y, 2.125) for x, y in points], color, width)

    legend([(29.375, 7.625), (29.375, 9.125), (26.25, 9.125)], "#333F4A", 0.75)
    legend([(27.25, 8.25), (26.25, 9.125), (27.25, 10)], "#333F4A", 0.75)
    return i


def cussh():
    """Phosphor terminal with a brass key in front of the glass."""
    i = Icon("cussh")
    project = iso_camera(3.25, 10.25)

    def front(x, y, depth=0):
        return project(x, -depth, -y)

    def frame(x, y, w, h, bevel, depth=0):
        b = bevel
        return [front(x + u, y + v, depth) for u, v in (
            (b, 0), (w-b, 0), (w, b), (w, h-b),
            (w-b, h), (b, h), (0, h-b), (0, b))]

    # The deep rear shell tapers towards the vents. A broad rim surrounds the CRT.
    face = frame(0, 0, 26, 21, 1.75)
    rim = frame(0, 0, 26, 21, 1.75, 4)
    back = frame(2, 1.5, 22, 17, 1.5, 17)
    i.poly(back, "#758CA4", "#33425D", sil_w=2.75)
    i.poly(rim[7:] + rim[:4] + back[3::-1] + [back[7]],
           "#9AAFC3", "#435D7F", sil_w=2.75)
    i.poly([rim[7], rim[0], rim[1], back[1], back[0], back[7]],
           "#F6FAFD", "#A4B9CD", "d", silhouette=False)
    for x in range(6, 21, 3):
        i.line([front(x, 0.75, 10.5), front(x, 1.25, 14.75)], "#516884", 1.125)
    i.poly(face[7:] + face[:4] + rim[3::-1] + [rim[7]],
           "#B4C2D0", "#657790", sil_w=2.75)
    i.poly([face[7], face[0], face[1], rim[1], rim[0], rim[7]],
           "#FFFFF4", "#D5DFE5", silhouette=False)
    i.line(rim[0:4], "#475976", 0.875)
    i.poly(face, "#FFFFF5", "#B2C3D2", "v", sil_w=2.75)
    i.poly(frame(1.625, 1.75, 22.75, 16, 1.5), "#455975", "#FFFFFF", silhouette=False)
    i.poly(frame(2.5, 2.625, 21, 14.25, 1.25), "#081528", "#0B3940", "d", silhouette=False)
    i.poly([front(3, 4), front(4, 3), front(15, 3), front(8, 16.5), front(3, 15.5)],
           "#659FBD", alpha=42, silhouette=False)
    i.line([front(6.5, 6), front(11, 9.5), front(6.5, 13)], "#5EFFB5", 2.5)
    i.line([front(13.5, 12.75), front(19, 12.75)], "#9AFFCA", 2.25)
    i.line([front(3.75, 19.25), front(6.25, 19.25)], "#187361", 1.375)

    # Screen-facing key. Cut two teeth into the blade and bevel its leading edge.
    def key(u, v, drop=0):
        return (37 + (v-u) / math.sqrt(2), 23.75 + (u+v) / math.sqrt(2) + drop)

    blade = [(5, -2.75), (24, -2.75), (26, -0.75), (26, 2.75),
             (23, 2.75), (23, 5.5), (19.75, 5.5), (19.75, 2.75),
             (17, 2.75), (17, 5.25), (14, 5.25), (14, 2.75), (5, 2.75)]
    # Keep the key's outline visible where it crosses the terminal.
    i.line([key(u, v) for u, v in blade[:4]], INK, 2.5)
    i.line([key(u, v, 1.25) for u, v in blade[2:]], INK, 2.5)
    i.circle(*key(0, 0, 0.625), 9.875, INK, silhouette=False)
    i.poly([key(u, v, 1.25) for u, v in blade], "#B9670A", "#984617", sil_w=2.75)
    i.circle(*key(0, 0, 1.25), 8.5, "#F9A22B", "#A6470E", sil_w=2.75)
    i.poly([key(u, v) for u, v in blade], "#FFF199", "#FFAA17", "d", sil_w=2.75)
    i.line([key(9, -1.25), key(23.5, -1.25)], "#C4740F", 1.125)
    i.circle(*key(0, 0), 8.5, "#FFED76", "#FF9B11", "d", sil_w=2.75)
    i.line([key(-7 * math.cos(t), -7 * math.sin(t))
            for t in (0.625, 0.9375, 1.25, 1.5625, 1.875)], "#FFF6B2", 1.125)
    i.circle(*key(-1, 0), 3.875, "#B45C10", "#FFF298", "v", silhouette=False)
    i.circle(*key(-1, 0), 2.875, INK, silhouette=False)
    return i


def neon_blast():
    """Banked delta from Neon_Scene.Add_Ship with a cyan-to-pink dash trail."""
    i = Icon("neon-blast")
    project = iso_camera(27.375, 24.375)
    pitch, bank = math.radians(17), math.radians(-14)
    cp, sp = math.cos(pitch), math.sin(pitch)
    cb, sb = math.cos(bank), math.sin(bank)

    def ship(side, ahead, up):
        x, z = side * cb - up * sb, side * sb + up * cb
        return project(19.5 * x, 19.5 * (z * sp - ahead * cp), 19.5 * (ahead * sp + z * cp))

    nose = ship(0, 1, 0.3)
    left, right = (ship(s, -0.6, 0.2) for s in (-0.75, 0.75))
    notch = ship(0, -0.25, 0.25)
    ridge = ship(0, -0.35, 0.65)

    # The exhaust is underneath the swept trailing edge.
    def flame(points, a, b, outline=0):
        i.poly([ship(x, y, 0.19) for x, y in points], a, b, "v",
               silhouette=bool(outline), sil_w=outline)

    flame([(-0.27, -0.25), (-0.31, -1.05), (-0.15, -0.94), (0, -1.365),
           (0.16, -0.88), (0.3, -1.03), (0.26, -0.25)], "#8A4BFF", "#FF2BD6", 2.5)
    flame([(-0.18, -0.31), (-0.13, -0.77), (0, -1.1), (0.14, -0.72), (0.18, -0.3)],
          "#18F0FF", "#FFE0FF")
    flame([(-0.09, -0.28), (0, -0.78), (0.09, -0.28)], "#FFFFFF", "#AAFFFF")

    # Recessed engine collar and hot core at the base of the spine.
    def nozzle(width, begin, end, light, dark):
        i.poly([ship(x, y, z) for x, y, z in (
            (-width, begin, 0.33), (width, begin, 0.33),
            (width, end, 0.23), (width * 0.72, end, 0.12),
            (-width * 0.72, end, 0.12), (-width, end, 0.23))],
            light, dark, "v", sil_w=2.125)

    nozzle(0.245, -0.25, -0.585, "#6745C8", "#251B59")
    i.line([ship(-0.142, -0.595, 0.19), ship(0.142, -0.595, 0.19)], "#18F0FF", 1.75)

    # Give the game's wireframe a solid hull and two separate swept wings.
    base = [ship(s, -0.6, 0.025) for s in (-0.75, 0.75)]
    keel = ship(0, -0.325, 0.025)
    i.poly([left, base[0], keel, base[1], right, nose], "#352272", "#241351", sil_w=2.75)
    i.poly([nose, right, base[1]], "#5242C5", "#241351", sil_w=2.75)
    i.poly([left, ridge, notch], "#7954FF", "#4126AB", silhouette=False)
    i.poly([right, ridge, notch], "#5825CE", "#1B185B", silhouette=False)
    i.poly([nose, left, ridge], "#80FFFF", "#386CFF", "d", silhouette=False)
    i.poly([nose, ridge, right], "#3878FF", "#7038EA", "h", silhouette=False)
    i.line([left, nose, right], "#18F0FF", 1.25)
    i.line([left, ridge, right], "#252059", 1.25)

    for s in (-1, 1):
        tip = ship(s * 0.75, -0.6, 0.2)
        i.poly([tip, ship(s * 0.525, -0.12, 0.23), ship(s * 0.46, -0.5, 0.375)],
               "#FF84DC", "#F91A9F", "d", silhouette=False)
        fin = ship(s * 0.72, -0.675, 0.49)
        root = ship(s * 0.6, -0.3, 0.245)
        i.poly([tip, root, fin], "#FF88EF", "#D11482", "v", sil_w=2.25)
        i.line([fin, root], "#FF95DE", 0.875)

    # Raised central spine and split, glassy cockpit.
    port, starboard = (ship(s, -0.27, 0.5) for s in (-0.28, 0.28))
    i.poly([nose, port, notch, starboard], "#FFFFFF", "#9CBDE9", sil_w=1.875)
    i.poly([nose, ridge, starboard], "#C1DDFB", "#728AD2", "d", silhouette=False)
    brow = ship(0, 0.5, 0.54)
    crown = ship(0, -0.065, 0.665)
    port, starboard = (ship(s, -0.16, 0.55) for s in (-0.19, 0.19))
    i.poly([brow, port, ridge, starboard], "#201F54", "#103171", silhouette=False)
    i.poly([brow, port, crown], "#AEFFFF", "#00E7FF", "d", silhouette=False)
    i.poly([brow, crown, starboard], "#00C9F3", "#0059A3", "d", silhouette=False)
    i.line([port, brow, starboard, ridge, port], "#192558", 1.125)
    i.line([ship(0, 0.25, 0.605), ship(0, 0.075, 0.63)], "#D7FFFF", 1.0)
    i.line([brow, nose], "#FFFFFF", 1.125)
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
    neon_blast, ladybird,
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


def sync():
    """Two clockwise arrows with an open center and opposing tips."""
    i = Icon("sync", ink="#172841")
    for flip, light, dark in [(False, "#59CFFF", "#115FDB"), (True, "#4CE9AB", "#008352")]:
        def point(x, y):
            return (48 - x, 48 - y) if flip else (x, y)

        def curve(a, b, c, d, x, y):
            u, v = point(x, y)
            ax, ay = point(a, b)
            bx, by = point(c, d)
            return dict(kind="Cubic_To", cx1=ax, cy1=ay, cx2=bx, cy2=by, x=u, y=v)

        def line(x, y):
            u, v = point(x, y)
            return dict(kind="Line_To", x=u, y=v)

        path = [curve(7, 3, 26, -1, 37.5, 10.25), line(44, 4.5), line(44, 20.5),
                line(26.5, 20.5), line(31, 16),
                curve(25, 10.5, 14.5, 12.5, 12, 20.5), dict(kind="Close")]
        i.bezier_fill(*point(3.75, 20.5), path, light, dark, "v", sil_w=3.875)
        i.line([point(10, 14), point(14, 10.5), point(19, 8.5)], "#FFFFFF", 1.875, alpha=160)
    return i


def main():
    cvif_dir = HERE / "cvif"
    cvif_dir.mkdir(exist_ok=True)

    icons = [build() for build in BUILDERS]
    total_bytes = 0
    entries = []
    for icon in icons:
        blob = cvif.encode_single_icon(icon_to_cvif_commands(icon), ink=icon.ink, tintable=False)
        out = cvif_dir / f"{icon.name}.cvif"
        out.write_bytes(blob)
        if icon.name == "cubit":
            (HERE / "cubit-logo.svg").write_text(icon.svg(size=1024), encoding="utf-8")
        total_bytes += len(blob)
        record, tint = cvif.extract_icon_record_from_single_file(blob)
        entries.append((icon.name, record, 0, tint))

    # Share one complete CVIF catalog with Workbench and the Deskbar.
    # These additional symbols never become launchable desktop entries.
    from file_symbols import file_symbols
    from model_symbols import model_symbols
    from hardware_symbols import hardware_symbols
    from action_symbols import actions
    from toolbar_symbols import toolbar_symbols
    from instruments import symbols
    from field_symbols import field_symbols
    from site_symbols import site_symbols
    from dev_symbols import dev_symbols
    from network_symbols import network_symbols
    from facility_symbols import facility_symbols
    from aviation_symbols import aviation_symbols
    from aircraft_symbols import aircraft_symbols
    from aerospace_symbols import aerospace_symbols
    from ground_symbols import ground_symbols
    from maritime_symbols import maritime_symbols
    from rail_symbols import rail_symbols
    from city_symbols import city_symbols
    from road_symbols import road_symbols
    folder = HERE.parent / "symbols" / "cvif"
    folder.mkdir(parents=True, exist_ok=True)
    catalog = (symbols(Icon) + field_symbols(Icon, iso_camera)
               + site_symbols(Icon, iso_camera) + dev_symbols(Icon, iso_camera)
               + network_symbols(Icon, iso_camera) + facility_symbols(Icon, iso_camera)
               + aviation_symbols(Icon, iso_camera) + aircraft_symbols(Icon, iso_camera)
               + aerospace_symbols(Icon) + ground_symbols(Icon) + maritime_symbols(Icon)
               + rail_symbols(Icon) + city_symbols(Icon) + road_symbols(Icon) + [sync()] + actions(Icon) + file_symbols(Icon)
               + model_symbols(Icon) + hardware_symbols(Icon, iso_camera)
               + toolbar_symbols(Icon, files, globe))
    for icon in catalog:
        blob = cvif.encode_single_icon(icon_to_cvif_commands(icon), ink=icon.ink, tintable=False)
        (folder / f"{icon.name}.cvif").write_bytes(blob)
        record, tint = cvif.extract_icon_record_from_single_file(blob)
        entries.append((icon.name, record, 0, tint))
    # Also include standalone curated .cvif files placed directly in assets/symbols/cvif/.
    seen_names = {name for name, *_ in entries}
    for path in sorted(folder.glob("*.cvif")):
        if path.stem not in seen_names:
            record, tint = cvif.extract_icon_record_from_single_file(path.read_bytes())
            entries.append((path.stem, record, 0, tint))
            seen_names.add(path.stem)
    # Keep the Deskbar's file names intact, and give the default catalog
    # unambiguous names that fit the 12-byte taskbar wire field.
    for path in sorted((cvif_dir / "alternates").glob("*.cvif")):
        record, tint = cvif.extract_icon_record_from_single_file(path.read_bytes())
        entries.append((path.stem, record, 0, tint))
    for path in sorted((HERE.parent / "deskbar-icons" / "cvif").glob("*.cvif")):
        name = path.stem
        if name in ("volume", "volume-muted", "battery"):
            if path.read_bytes() != (cvif_dir / path.name).read_bytes():
                raise ValueError(f"Deskbar art diverged for {name}")
            continue
        if name.startswith("battery-"):
            name = name.replace("battery-", "bat-").replace("unknown", "unk").replace("-low", "-lo")
            name = name.replace("-lo-ac", "-la")
        name = {"wifi": "wifi-4", "wifi-disconnected": "wifi-off",
                "bluetooth-connected": "bt-connected", "bluetooth-off": "bt-off"}.get(name, name)
        record, tint = cvif.extract_icon_record_from_single_file(path.read_bytes())
        entries.append((name, record, 0, tint))
    for name, *_ in entries:
        if not 0 < len(name) <= 12:
            raise ValueError(f"{name}: exceeds the taskbar name field")
    pack = cvif.build_pack(entries)
    (folder.parent / "default.cvif").write_bytes(pack)
    print(f"Default pack: {len(entries)} icons, {len(pack)} bytes")
    target = ROOT / "userspace/lib/ui/cubit-ui-symbols.ads"
    target.parent.mkdir(parents=True, exist_ok=True)
    rows = [", ".join(map(str, pack[i:i + 20])) for i in range(0, len(pack), 20)]
    target.write_text(
        "--  Generated by assets/desktop-icons/make.py.\n"
        "with CuBit.CVIF.Codec;\npackage CuBit.UI.Symbols is\n"
        f"   Bytes : aliased constant CuBit.CVIF.Codec.Byte_Array := [\n     "
        + ",\n     ".join(rows) + "];\nend CuBit.UI.Symbols;\n", encoding="utf-8")

    # The codec sorts the directory by ASCII name. Read back that exact
    # directory so an Ada constant cannot drift from its binary index.
    from stock_names import emit_names
    emit_names(pack, target.parent / "cubit-ui-stock_icons.ads")

    # Keep the standard help widget independent of the full symbol catalog.
    bubble = (folder / "more-info.cvif").read_bytes()
    lines = [", ".join(map(str, bubble[i:i + 20])) for i in range(0, len(bubble), 20)]
    (target.parent / "cubit-ui-more_info_art.ads").write_text(
        "--  Generated by assets/desktop-icons/make.py.\n"
        "with CuBit.CVIF.Codec;\npackage CuBit.UI.More_Info_Art is\n"
        f"   Bytes : constant CuBit.CVIF.Codec.Byte_Array (0 .. {len(bubble) - 1}) := [\n     "
        + ",\n     ".join(lines) + "];\nend CuBit.UI.More_Info_Art;\n", encoding="utf-8")

    emit_cvif_ada(icons, ROOT / "userspace/lib/ui/cubit-ui-desktop_vector_icons.ads")
    print(f"wrote {len(icons)} standalone .cvif icons to {cvif_dir} ({total_bytes} bytes total)")


if __name__ == "__main__":
    main()
