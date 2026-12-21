"""Standalone Video Player candidates, independent of the desktop icon registry.

Run 'python3 assets/desktop-icons/video_alternates.py' inside nix develop to
regenerate only cvif/alternates/*.cvif. The active video() stays in make.py.
"""

import math
from pathlib import Path

from make import INK, Icon, cvif, icon_to_cvif_commands, iso_camera, iso_disc


def projector():
    """Twin-reel film projector with a flared lens and turquoise enamel casing."""
    i = Icon("projector")
    project = iso_camera(26.875, 27.375)

    def p(x, y, z):
        return project(x * 0.955, y * 0.955, z * 0.955)

    for y in (-9, 7.5):
        i.line([p(5, y, -4), p(5, y, -9)], INK, 4.75)

    def box(z):
        return [p(x, y, z) for x, y in [(-7, -10), (-5, -12), (5, -12), (7, -10),
                                        (7, 9), (5, 11), (-5, 11), (-7, 9)]]

    low, high = box(-6.75), box(7.25)
    for k, pair in [(2, ("#1086A6", "#173767")), (3, ("#219FBD", "#11507C")),
                    (4, ("#80FBED", "#14859F")), (5, ("#44E3D9", "#127099"))]:
        i.poly([high[k], high[k + 1], low[k + 1], low[k]], *pair, sil_w=2.625)
    i.poly(high, "#BAFFF6", "#31CAE3", "d", sil_w=2.625)
    i.line([low[3], low[4], low[5], low[6]], INK, 1.75)
    for y in (-7, -4.125, -1.25):
        i.line([p(7, y, 2.625), p(7, y, -3.375)], "#152C4A", 1.5)
    i.circle(*p(7, 4.625, -0.625), 2.375, INK, silhouette=False)
    i.circle(*p(7, 4.625, -0.625), 1.5, "#FFE775", "#FF8735", "d", silhouette=False)

    def lens(u, v, y):
        return p(u, y, v + 0.25)

    iso_disc(i, lens, 5.625, 11, 6.25, ("#8294B1", "#16233B"), ("#515D7E", INK))
    iso_disc(i, lens, 7, 17.25, 2.75, ("#FCFEFA", "#8597B2"), ("#6D819F", "#263650"))
    iso_disc(i, lens, 5.875, 20, 0, ("#172447", "#161532"), None, outline=0)
    iso_disc(i, lens, 4.5, 20, 0, ("#C9FFFE", "#4474FA"), None, outline=0)
    iso_disc(i, lens, 2.75, 20, 0, ("#3892F6", "#15235A"), None, outline=0)
    i.circle(*lens(-1, 1.375, 20), 1.25, "#FFFFFF", silhouette=False)

    def reel(y, z):
        def wheel(u, v, x):
            return p(x, y + u, z + v)

        iso_disc(i, wheel, 7.875, -0.375, 3.25, ("#DAE7FA", "#8899B6"),
                 ("#657DA7", "#273958"), outline=2.625)
        i.line([wheel(7.5 * math.cos(t * math.pi / 12), 7.5 * math.sin(t * math.pi / 12), 2.875)
                for t in range(3, 10)], "#F5FFFF", 0.875)
        for j in range(5):
            t = 2 * math.pi * j / 5 + 0.375
            u, v = 4.875 * math.cos(t), 4.875 * math.sin(t)
            i.poly([wheel(u + 2 * math.cos(a * math.pi / 4), v + 2 * math.sin(a * math.pi / 4), 2.875)
                    for a in range(8)], "#1C2539", "#455673", silhouette=False)
        i.circle(*wheel(0, 0, 2.875), 1.625, INK, silhouette=False)
        i.circle(*wheel(0, 0, 2.875), 0.875, "#F3FFFF", silhouette=False)

    reel(-8.625, 12)
    reel(8.5, 12)
    return i


def theater():
    """A miniature cinema with velvet curtains and a glowing sunset screen."""
    i = Icon("theater")
    p = iso_camera(8, 5.125)

    def stage(x, y, depth=0):
        return p(x * 0.96, -depth * 0.96, -y * 0.925)

    def plane(points, light, dark, axis="v", outline=0):
        i.poly([stage(*pt) for pt in points], light, dark, axis,
               silhouette=bool(outline), sil_w=outline)

    plane([(0, 0), (36, 0), (36, 22), (0, 22)], "#3F2040", "#15122F", "v", 2.5)
    plane([(36, 0), (36, 0, 5), (36, 22, 5), (36, 22)], "#8B2247", "#4D1842", "v", 2.5)
    plane([(0, 0), (0, 0, 5), (36, 0, 5), (36, 0)], "#FF8C75", "#A02345", "d", 2.5)
    plane([(2, 2), (34, 2), (34, 20), (2, 20)], "#3924A3", "#FF825A")
    i.circle(*stage(21, 11), 4.25, "#FFFFAD", "#FFAF35", "v", silhouette=False)
    x, y = stage(13.75, 7.5)
    i.poly([(x, y - 1.875), (x + 0.5, y - 0.5), (x + 1.75, y), (x + 0.5, y + 0.5),
            (x, y + 1.875), (x - 0.5, y + 0.5), (x - 1.75, y), (x - 0.5, y - 0.5)],
           "#FFFFE5", silhouette=False)
    for x, y, r in [(17.25, 5.875, 0.5), (11, 9.375, 0.5)]:
        i.circle(*stage(x, y), r, "#FFF9DE", silhouette=False)
    plane([(4, 14), (10, 10), (17, 15), (25, 11), (32, 15), (32, 20), (4, 20)], "#9E46A2", "#301F6A")
    plane([(4, 13), (14, 16), (22, 14), (32, 17), (32, 20), (4, 20)], "#423173", "#191A47")

    # Stage apron and matching curtains on either side of the screen.
    plane([(36, 21, -3), (36, 21), (36, 23), (36, 23, -3)], "#87204A", "#401936", "v", 2.5)
    plane([(0, 21), (36, 21), (36, 21, -3), (0, 21, -3)], "#F16F55", "#811E43", "d", 2.5)
    plane([(0, 21, -3), (36, 21, -3), (36, 23, -3), (0, 23, -3)], "#463055", "#181732", "v", 2.5)
    for sign in (1, -1):
        def curtain(pts, light, dark):
            plane([(x if sign == 1 else 36 - x, y) for x, y in pts], light, dark, "h")

        curtain([(0, 0), (11, 0), (10, 5), (7, 10), (5.25, 13), (8.5, 21), (0, 21)], "#EC173A", "#7B1437")
        curtain([(1, 1), (6, 1), (3, 13), (5, 21), (1, 21)], "#FF9465", "#EB2243")
        curtain([(0, 12.25), (5.625, 12.25), (5.625, 14), (0, 14)], "#FFF4A3", "#FFB323")
    plane([(0, 0), (36, 0), (36, 3), (31, 4.25), (26, 4.75), (22, 4.25), (18, 2.75),
           (14, 4.25), (9, 4.75), (5, 4.25), (0, 3)], "#FF775F", "#C61430")
    i.line([stage(5, 3.75), stage(9, 4.25), stage(14, 3.75), stage(18, 2.25),
            stage(22, 3.75), stage(26, 4.25), stage(31, 3.75)], "#FFCC66", 0.875)
    i.line([stage(0, 0), stage(36, 0)], "#FFA775", 1.125)
    for x in (3, 9, 15, 21, 27, 33):
        i.circle(*stage(x, 22, -3), 0.75, "#FFE583", silhouette=False)
    return i


def popcorn():
    """A striped cinema carton heaped with buttered popcorn."""
    i = Icon("popcorn")
    p = iso_camera(24, 17)

    def box(x, y, h):
        extent = 10.875 - h * 0.1375
        return p(x * extent, y * extent, -h)

    i.poly([box(-1, -1, 0), box(1, -1, 0), box(1, 1, 0), box(-1, 1, 0)],
           "#FBC572", "#DA5739", sil_w=2.5)

    def kernel(x, y, r, angle):
        lobes = [(x + r * 0.485 * math.cos(angle + j * math.tau / 3),
                  y + r * 0.485 * math.sin(angle + j * math.tau / 3),
                  r * (0.72 if j == 0 else 0.63)) for j in range(3)]
        for u, v, a in lobes:
            i.circle(u, v, a, "#FFE374", "#EC8014", "v", sil_w=2.5)
        for u, v, a in lobes[:2]:
            i.circle(u - 0.25, v - 0.625, a * 0.79, "#FFFFEE", "#FFD65E", "d", silhouette=False)

    # Layer the kernels from back to front and leave one airborne.
    for pt in [(23.75, 10, 4.875, -1.375), (31.5, 11.375, 5.125, -0.5), (15.25, 13.375, 5.125, -2),
               (9.625, 16.75, 4.25, 1.625), (37.75, 16.625, 4.5, 1.25), (24.75, 15, 5.875, 0),
               (16.5, 19, 5.25, 0.75), (31, 20.75, 5.5, -0.5), (23, 23, 4.625, 2.25)]:
        kernel(*pt)
    kernel(6.125, 5.875, 3.125, 0.375)
    for x, y in [(24.875, 14.375), (16, 19.875), (30, 20.75)]:
        i.circle(x, y, 0.875, "#EE9226", silhouette=False)

    def side(light):
        def at(x, h):
            return box(x, 1, h) if light else box(1, x, h)

        def strip(a, b, top, bottom, hi, lo, outline=0):
            i.poly([at(a, top), at(b, top), at(b, bottom), at(a, bottom)], hi, lo, "v",
                   silhouette=bool(outline), sil_w=outline)

        strip(-1, 1, 0, 20.5, "#FF5B4F" if light else "#E7223E", "#DE1936" if light else "#8B1239", 2.625)
        for x in (-0.6, 0.2):
            strip(x, x + 0.4, 0.5, 20.5, "#FFFEF1" if light else "#DDE5FA", "#FFEAC4" if light else "#A5B5D7")
        strip(-1, 1, 0, 2.25, "#FAFFFF" if light else "#E8EFFF", "#FFEAC1" if light else "#BCCCE4")

    side(light=False)
    side(light=True)
    return i


if __name__ == "__main__":
    output = Path(__file__).resolve().parent / "cvif" / "alternates"
    output.mkdir(parents=True, exist_ok=True)
    for build in (projector, theater, popcorn):
        icon = build()
        data = cvif.encode_single_icon(icon_to_cvif_commands(icon), ink=INK, tintable=False)
        (output / f"{icon.name}.cvif").write_bytes(data)
