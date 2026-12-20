"""Build the standalone Mail action icons and their separate CVIF v1 pack.

From the CuBit root: nix develop --no-write-lock-file -c python3 -B assets/mail-icons/make_mail_icons.py
"""
import argparse
from pathlib import Path
import sys

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / "desktop-icons"))
from make import Icon, cvif, icon_to_cvif_commands  # noqa: E402

INK = "#172841"
EDGE = 4.25  # The visible half of the silhouette is about 1 px at 22 px.


def compose():
    i = Icon("compose")
    i.rrect(4.5, 7, 32, 36.5, 4, "#92CFFF", "#3878CF", sil_w=EDGE)
    i.rrect(7, 9, 27, 31, 2, "#FFFFFF", "#E9F6FF", silhouette=False)
    for y, end in [(15, 24), (21, 18)]:
        i.line([(11, y), (end, y)], "#5483AC", 2.75)
    # A yellow pencil crossing the page with a pink eraser and graphite point.
    outline = [(13, 35.5), (15.5, 25.5), (37.25, 3.75), (40, 3.75),
               (45, 8.75), (45, 11.5), (23.25, 33.25), (13, 35.5)]
    i.line(outline, INK, 4)
    i.poly(outline[:-1], "#FFDA50", "#FFA31D", "d", silhouette=False)
    i.poly([(19.5, 29.5), (35.5, 13.5), (39.25, 17.25), (23.25, 33.25)],
           "#ED7F0D", silhouette=False)
    i.poly([(13, 35.5), (15.5, 25.5), (23.25, 33.25)], "#FFDC9C", silhouette=False)
    i.poly([(12, 36.5), (14.25, 29.75), (18.75, 34.25)], INK, silhouette=False)
    i.poly([(32.25, 8.75)] + outline[2:6] + [(40, 16.5)],
           "#FF8D99", "#F03666", silhouette=False)
    i.line([(32, 9), (39.75, 16.75)], INK, 3)
    i.line([(30.5, 11), (37.75, 18.25)], "#FFF7D9", 2)
    return i


def arrow(name, light, dark):
    """A broad curved return arrow, reflected for Forward."""
    i = Icon(name)
    double = name == "reply-all"
    head = 29 if double else 21
    tip = 14.5 if double else 3

    def p(x, y):
        return (48 - x if name == "forward" else x, y)

    def line(x, y):
        u, v = p(x, y)
        return dict(kind="Line_To", x=u, y=v)

    def curve(a, b, c, d, x, y):
        u, v = p(x, y)
        return dict(kind="Cubic_To", cx1=p(a, b)[0], cy1=b,
                    cx2=p(c, d)[0], cy2=d, x=u, y=v)

    if double:
        # The outer chevron is separated from the second head by negative space.
        i.poly([(2.5, 20), (16.5, 5.5), (16.5, 12), (9, 20),
                (16.5, 28), (16.5, 34.5)], "#CFACFF", "#7142D2", sil_w=3.75)
    path = [line(head, 5), line(head, 13.25),
            curve(40, 13.25, 46, 23, 44, 42),
            curve(39, 31, 34.5, 26.75, head, 26.75),
            line(head, 35), dict(kind="Close")]
    i.bezier_fill(*p(tip, 20), path, light, dark, "v", sil_w=EDGE)
    i.line([p(tip + 4.5, 19.75), p(head - 2.25, 10.875)], "#FFFFFF", 1.875, alpha=185)
    i.line([p(head + 1.25, 15.875), p(32, 17.125), p(36, 19.125)],
           "#FFFFFF", 1.75, alpha=125)
    return i


def archive():
    i = Icon("archive")
    i.rrect(6, 12, 36, 30.5, 3, "#FFD088", "#C96C1B", sil_w=EDGE)
    i.rrect(6, 14, 36, 6.5, 1, "#974319", silhouette=False)
    i.rrect(3.5, 6.5, 41, 10, 2, "#FFE38A", "#FFA129", sil_w=EDGE)
    i.line([(7, 9), (41, 9)], "#FFF4B2", 1.875)
    i.line([(6, 16.75), (42, 16.75)], "#65331F", 2.25)
    i.poly([(20, 21), (28, 21), (28, 28), (36, 28), (24, 39),
            (12, 28), (20, 28)], "#633316", "#462317", silhouette=False)
    return i


def delete():
    i = Icon("delete")
    i.poly([(8, 13), (40, 13), (37, 41), (34, 44), (14, 44), (11, 41)],
           "#FF6255", "#D71B3D", sil_w=EDGE)
    i.poly([(8, 14), (40, 14), (39.5, 20), (8.5, 20)], "#B41930", silhouette=False)
    for x in (17, 24, 31):
        i.line([(x, 22), (24 + (x-24)*0.8, 37)], "#FFE7DD", 3)
    i.rrect(16, 4, 16, 8, 3, "#FF8976", "#E32838", sil_w=EDGE)
    i.rrect(4.5, 10, 39, 6.5, 2.5, "#FF8776", "#EB2438", sil_w=EDGE)
    i.line([(8, 11.75), (40, 11.75)], "#FFB3A4", 1.75)
    i.line([(6.5, 16.75), (41.5, 16.75)], "#83172E", 2)
    return i


def alerts(muted=False):
    i = Icon("alerts-off" if muted else "alerts")
    clapper = ("#BDBDBD", "#777777") if muted else ("#FFC329", "#ED7111")
    cap = ("#E3E3E3", "#999999") if muted else ("#FFE887", "#F1990D")
    body = ("#E5E5E5", "#939393") if muted else ("#FFF461", "#FF9305")
    i.circle(24, 39, 5.625, *clapper, sil_w=EDGE)
    i.circle(24, 8, 4.75, *cap, sil_w=EDGE)
    # Flared dome and a separate rolled lip keep the clapper visible.
    dome = [dict(kind="Cubic_To", cx1=12, cy1=29, cx2=5, cy2=9, x=24, y=8),
            dict(kind="Cubic_To", cx1=43, cy1=9, cx2=36, cy2=29, x=42, y=33),
            dict(kind="Line_To", x=42, y=37), dict(kind="Line_To", x=6, y=37),
            dict(kind="Close")]
    i.bezier_fill(6, 33, dome, *body, "d", sil_w=EDGE)
    i.line([(15, 23), (16, 18), (18.5, 15), (21, 14)], "#FFFFFF" if muted else "#FFFBDD", 3)
    i.line([(7, 36), (41, 36)], "#636363" if muted else "#9C4608", 3.5)
    i.line([(7, 33.5), (41, 33.5)], "#BDBDBD" if muted else "#FFD728", 3)
    if muted:
        # Separate the strike from the bell outline on both light and dark buttons.
        slash = [(5, 5.5), (42.5, 43)]
        i.line(slash, "#FFFFFF", 9.25)
        i.line(slash, "#292929", 5.5)
    return i


def contacts():
    i = Icon("contacts")
    i.rrect(7, 4, 34.5, 40, 5, "#37D7CD", "#037BAB", "d", sil_w=EDGE)
    i.rrect(37, 10, 6.5, 9.5, 1.75, "#FFCF41", "#FC9121", sil_w=3.5)
    i.rrect(37, 24.5, 6.5, 9.5, 1.75, "#FF8075", "#F44359", sil_w=3.5)
    i.line([(12, 6), (12, 41)], "#08698E", 2.25)
    for y in (13, 24, 35):
        i.line([(4.5, y), (10, y)], INK, 6)
        i.line([(4.5, y), (10, y)], "#DDF5FF", 2.375)
    i.circle(25, 17, 6.25, "#FFFFFF", "#EDF7FF", silhouette=False)
    i.poly([(15, 36), (15.5, 31.5), (18, 27.5), (21, 26), (29, 26),
            (32, 27.5), (34.5, 31.5), (35, 36)], "#FFFFFF", "#CFF8FF", silhouette=False)
    return i


def sync():
    """Two clockwise arrows with an open center and opposing tips."""
    i = Icon("sync")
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
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--ada", type=Path, metavar="DIR",
                        help="also export a zero-based Ada pack constant to DIR")
    args = parser.parse_args()
    icons = [compose(), arrow("reply", "#5DBEFF", "#1251D5"),
             arrow("reply-all", "#C99AFF", "#6522CB"), arrow("forward", "#57EAAB", "#008455"),
             archive(), delete(), alerts(), alerts(muted=True), contacts(), sync()]
    output = HERE / "cvif"
    output.mkdir(exist_ok=True)
    for icon in icons:
        data = cvif.encode_single_icon(
            icon_to_cvif_commands(icon),
            ink="#343434" if icon.name == "alerts-off" else INK, tintable=False)
        (output / f"{icon.name}.cvif").write_bytes(data)
    pack = cvif.pack_from_directory(output, [i.name for i in icons])
    (HERE / "mail-toolbar.cvif").write_bytes(pack)
    if args.ada:
        args.ada.mkdir(parents=True, exist_ok=True)
        rows = [", ".join(str(byte) for byte in pack[j:j+20]) for j in range(0, len(pack), 20)]
        (args.ada / "mail_toolbar_icons.ads").write_text(
            "--  Generated by assets/mail-icons/make_mail_icons.py --ada.\n"
            "with CuBit.CVIF.Codec;\npackage Mail_Toolbar_Icons is\n"
            f"   Pack : constant CuBit.CVIF.Codec.Byte_Array (0 .. {len(pack) - 1}) := [\n     "
            + ",\n     ".join(rows) + "];\nend Mail_Toolbar_Icons;\n"
        )


if __name__ == "__main__":
    main()
