"""Shared action symbols, including the original full-color Mail artwork."""

INK = "#172841"
EDGE = 4.25


def compose(Icon):
    i = Icon("compose", ink=INK)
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


def arrow(Icon, name, light, dark):
    """A broad curved return arrow, reflected for Forward."""
    i = Icon(name, ink=INK)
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


def archive(Icon):
    i = Icon("mail-archive", ink=INK)
    i.rrect(6, 12, 36, 30.5, 3, "#FFD088", "#C96C1B", sil_w=EDGE)
    i.rrect(6, 14, 36, 6.5, 1, "#974319", silhouette=False)
    i.rrect(3.5, 6.5, 41, 10, 2, "#FFE38A", "#FFA129", sil_w=EDGE)
    i.line([(7, 9), (41, 9)], "#FFF4B2", 1.875)
    i.line([(6, 16.75), (42, 16.75)], "#65331F", 2.25)
    i.poly([(20, 21), (28, 21), (28, 28), (36, 28), (24, 39),
            (12, 28), (20, 28)], "#633316", "#462317", silhouette=False)
    return i


def delete(Icon):
    i = Icon("delete", ink=INK)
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


def alerts(Icon, muted=False):
    i = Icon("alerts-off" if muted else "alerts", ink="#343434" if muted else INK)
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


def contacts(Icon):
    i = Icon("contacts", ink=INK)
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


def actions(Icon):
    star = [(24, 5), (29, 17), (42, 18), (32, 27), (35, 41),
            (24, 33), (13, 41), (16, 27), (6, 18), (19, 17)]
    off = Icon("star-off", ink=INK)
    off.poly(star, "#E9EEF4", "#B8C4D4", sil_w=4)
    on = Icon("star-on", ink=INK)
    on.poly(star, "#FFE95C", "#F59E0B", sil_w=4)
    on.line([(24, 11), (27, 18)], "#FFFBE0", 2)
    todo = Icon("todo", ink=INK)
    todo.rrect(7, 7, 34, 34, 6, "#4ADE80", "#15803D", sil_w=4)
    todo.line([(14, 24), (21, 32), (34, 16)], "#FFFFFF", 5)
    calendar = Icon("add-calendar", ink=INK)
    calendar.rrect(7, 10, 34, 32, 4, "#FFFFFF", "#E2ECF5", sil_w=4)
    calendar.rrect(7, 10, 34, 10, 3, "#FF6B6B", "#DC2626", silhouette=False)
    for x in (14, 30):
        calendar.rrect(x, 5, 4, 8, 2, "#64748B", sil_w=2)
    for y, height in [(25, 6), (33, 5)]:
        for x in (13, 26):
            ink = "#3B82F6" if (x, y) == (13, 25) else "#94A3B8"
            calendar.rrect(x, y, 7, height, 1, ink, silhouette=False)
    shield = Icon("quarantine", ink=INK)
    shield.poly([(24, 5), (40, 11), (39, 28), (33, 37), (24, 43),
                 (15, 37), (9, 28), (8, 11)], "#FF6B5A", "#C81E1E", sil_w=4)
    shield.line([(24, 14), (24, 26)], "#FFFFFF", 5)
    shield.circle(24, 33, 3, "#FFFFFF", silhouette=False)
    return [compose(Icon), arrow(Icon, "reply", "#5DBEFF", "#1251D5"),
            arrow(Icon, "reply-all", "#C99AFF", "#6522CB"),
            arrow(Icon, "forward", "#57EAAB", "#008455"), archive(Icon),
            delete(Icon), alerts(Icon), alerts(Icon, True), contacts(Icon),
            off, on, todo, calendar, shield]
