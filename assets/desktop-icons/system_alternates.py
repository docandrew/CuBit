"""Standalone laptop artwork for System. Run this file inside nix develop
to regenerate cvif/alternates/laptop.cvif independently of the desktop pack.
"""

from pathlib import Path

from make import INK, Icon, cvif, icon_to_cvif_commands, iso_camera, iso_disc


def laptop():
    """Open silver notebook with a recessed keyboard and a mountain wallpaper."""
    i = Icon("laptop")
    project = iso_camera(17.75, 21.25)

    def p(x, y, z):
        return project(0.93 * x, 0.93 * y, 0.93 * z)

    # Wrap the lid around the hinge. Keep the vertical edges upright.
    def lid(y):
        return [p(x, y, z) for x, z in [(0, 0), (0, 17.75), (1.5, 19.25),
                                         (28.5, 19.25), (30, 17.75), (30, 0)]]

    front, back = lid(0), lid(-1.75)
    i.poly(back[1:] + front[:0:-1], "#DAE8FA", "#5B7391", sil_w=3)
    i.poly([back[4], back[5], front[5], front[4]], "#627B9C", "#293B56", silhouette=False)
    i.poly(front, "#344562", "#131B2D", sil_w=2.875)

    def glass(points, light, dark):
        i.poly([p(x, 0, z) for x, z in points], light, dark, silhouette=False)

    glass([(2, 2), (2, 17.25), (28, 17.25), (28, 2)], "#2975FF", "#79EDFF")

    def sun(u, v, depth):
        return p(8 + u, depth, 12.875 + v)

    iso_disc(i, sun, 2.875, 0, 0, ("#FFFFCF", "#FFCE44"), None, outline=0)
    glass([(2, 2), (2, 7), (9, 9), (13, 7), (20, 13.25), (28, 8), (28, 2)],
          "#8C96FF", "#4534A8")
    glass([(2, 2), (2, 8.75), (7, 9.375), (12, 8.5), (22, 4), (28, 3), (28, 2)],
          "#29F2D4", "#008499")
    glass([(10, 2), (17, 5), (24, 7.25), (28, 7.75), (28, 2)], "#167DA2", "#164586")

    # Two planes give the aluminium base a visible lip at small sizes.
    corners = [(0, 0), (30, 0), (30, 16.5), (28.5, 18), (1.5, 18), (0, 16.5)]
    top = [p(x, y, 0) for x, y in corners]
    bottom = [p(x, y, -1.875) for x, y in corners]
    i.poly(top[1:] + bottom[:0:-1], "#60789A", "#2A3D56", sil_w=3)
    i.poly([top[3], top[4], bottom[4], bottom[3]], "#B7CCDF", "#6480A1", silhouette=False)
    i.poly(top, "#F4FAFF", "#9EB4CE", "d", sil_w=3)
    i.line(top[2:], "#F9FFFF", 0.875)
    i.line([p(1, 0, 0), p(29, 0, 0)], INK, 1.375)

    def deck(x0, y0, x1, y1, light, dark):
        i.poly([p(x0, y0, 0), p(x1, y0, 0), p(x1, y1, 0), p(x0, y1, 0)],
               light, dark, silhouette=False)

    for y, widths in [(2, [4, 4, 4, 4, 4, 4]), (5.5, [5, 4, 4, 4, 4, 3]), (9, [4, 4, 12, 4])]:
        x = 3
        for width in widths:
            deck(x, y, x + width - 0.75, y + 2.625, "#4B5F77", "#172539")
            x += width
    deck(10.5, 12.625, 19.5, 16.625, "#7A91B0", "#657E9F")
    deck(11.125, 13.25, 18.875, 16, "#B2C6DD", "#C5D7EA")
    return i


if __name__ == "__main__":
    output = Path(__file__).resolve().parent / "cvif" / "alternates"
    output.mkdir(parents=True, exist_ok=True)
    icon = laptop()
    data = cvif.encode_single_icon(icon_to_cvif_commands(icon), ink=INK, tintable=False)
    (output / "laptop.cvif").write_bytes(data)
