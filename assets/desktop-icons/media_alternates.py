"""Standalone CD artwork, kept separate from the desktop Media category."""

import math

from make import HERE, INK, Icon, cvif, icon_to_cvif_commands


def cd():
    """A silver optical disc and a raised emerald play key."""
    i = Icon("cd")

    # The disc tilts about its vertical diameter. Its rim, hub and reflections
    # share the same local coordinates, with depth along the spindle.
    def project(x, y, z=0):
        return (19.25 + 13.375 * x + 10.25 * y + 1.875 * z,
                23.5 - 7.75 * x + 17.75 * y - 1.125 * z)

    def at(angle, r, z=0):
        a = math.radians(angle)
        return project(r * math.cos(a), r * math.sin(a), z)

    def disc(r, light, dark, z=0, outline=0):
        segs = []
        k = 4 * (math.sqrt(2) - 1) / 3
        for x, y in [(r, 0), (0, r), (-r, 0), (0, -r)]:
            a, b = project(x - k * y, y + k * x, z)
            c, d = project(k * x - y, x + k * y, z)
            u, v = project(-y, x, z)
            segs.append(dict(kind="Cubic_To", cx1=a, cy1=b, cx2=c, cy2=d, x=u, y=v))
        i.bezier_fill(*project(r, 0, z), segs + [dict(kind="Close")], light, dark,
                      "d", silhouette=bool(outline), sil_w=outline)

    disc(1, "#9BAECF", "#46566D", z=1, outline=3)
    disc(1, "#FFFFFF", "#95ABD2", outline=3)
    disc(.94, "#7189AC", "#F5FEFF")

    def flash(lo, hi, c0, c1):
        outer = [at(lo + (hi - lo) * n / 6, .9375) for n in range(7)]
        i.poly([project(0, 0), *outer], c0, c1, "v", silhouette=False)

    # Radial pairs of spectral reflections across the polished surface.
    for offset in (0, 180):
        for lo, hi, color in [(-36, -24, "#BA96FF"), (-24, -14, "#82C2FF"),
                              (-14, -3, "#5CF9F3"), (-3, 7, "#93FFAC"),
                              (7, 17, "#FFF384"), (17, 26, "#FF9C9F")]:
            colors = (color, "#F4F7FF") if offset == 0 else ("#F4F7FF", color)
            flash(offset + lo, offset + hi, *colors)
        flash(offset + 51, offset + 80, "#F8FFFF", "#D0E3FF")
        flash(offset + 85, offset + 99, "#FFFFFF", "#F1F6FF")
    disc(.35, "#7584A2", "#FFFFFF")
    disc(.30, "#F8FBFF", "#99AED1")
    disc(.19, INK, "#41526A")
    disc(.125, "#AEC1DE", "#F9FFFF")

    # A bevelled play key sits forward of the reflective face.
    key = [(24.875, 22.375), (43, 33.375), (24.875, 44.375)]
    back = [(x + 2.25, y - 2.125) for x, y in key]
    top = [key[0], back[0], back[1], key[1]]
    side = [key[1], back[1], back[2], key[2]]
    i.poly(back, "#0E8866", "#004E52", sil_w=3)
    i.line([key[2], key[0], back[0], back[1], key[1]], INK, 3, silhouette=True, sil_w=3)
    i.poly(top, "#44EB96", "#00AC82", "h", sil_w=3)
    i.poly(side, "#129261", "#06444C", "h", sil_w=3)
    i.poly(key, "#ACFF62", "#00AD68", "d", sil_w=3)
    i.poly([key[0], key[1], (38.875, 33.375), (26.875, 26)],
           "#F3FFC1", "#62FFA1", "h", silhouette=False)
    i.poly([key[2], key[1], (38.875, 33.375), (26.875, 40.75)],
           "#00AB62", "#017E63", "h", silhouette=False)
    return i


if __name__ == "__main__":
    output = HERE / "cvif" / "alternates"
    output.mkdir(parents=True, exist_ok=True)
    icon = cd()
    data = cvif.encode_single_icon(icon_to_cvif_commands(icon), ink=icon.ink, tintable=False)
    (output / "cd.cvif").write_bytes(data)
