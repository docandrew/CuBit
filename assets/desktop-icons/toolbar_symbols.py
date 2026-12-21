"""Color toolbar actions. Keep the outline and important gaps legible at 16 px."""
from math import cos, sin, pi, sqrt

from action_symbols import INK

EDGE = 4
BLUE = ("#62DEFF", "#1762E7")
TEAL = ("#66FFDA", "#009B77")
GOLD = ("#FFED79", "#FF920D")
RED = ("#FF8A79", "#DA103F")
VIOLET = ("#D1A5FF", "#713ADB")
SILVER = ("#F7FCFF", "#839BB9")
WHITE = "#FFFFFF"


def facet(i, points, *colors):
    i.poly(points, *colors, silhouette=False)


def stroke(i, points, color, width, edge=3.5):
    i.line(points, INK, width + edge)
    i.line(points, color, width)


def arc(x, y, radius, start, end, count=13):
    return [(x + radius * cos(a), y + radius * sin(a))
            for a in ((start + (end-start)*k/(count-1))*pi/180 for k in range(count))]


def transport(Icon, action):
    i = Icon("media-" + action, ink=INK)

    def key(x, w, colors, bottom):
        i.rrect(x, 6, w, 36, 2.5, *colors, sil_w=EDGE)
        i.rrect(x, 5, w, 33.5, 2.5, *colors, silhouette=False)
        i.line([(x+1.75, 37.75), (x+w-1.75, 37.75)], bottom, 2)
        i.line([(x+2, 13), (x+2, 7.5), (x+w-2, 7.5)], WHITE, 1.75, alpha=190)

    if action == "play":
        i.poly([(8, 5), (11, 5), (43, 22), (43, 26), (11, 43), (8, 43)],
               "#0CA266", "#00644D", sil_w=EDGE)
        facet(i, [(8, 5), (11, 5), (43, 22), (10, 39.5), (8, 39.5)],
              "#8CFF9E", "#07BF70")
        i.line([(10.5, 19), (10.5, 7.75), (29.5, 18)], "#EAFFDC", 2)
    elif action == "pause":
        for x in (7, 29):
            key(x, 12, GOLD, "#E1800B")
    elif action == "stop":
        i.rrect(6, 6, 36, 36, 5, "#7896B9", "#405474", sil_w=EDGE)
        i.rrect(6, 6, 36, 32.5, 5, "#ECF5FF", "#8DACC9", silhouette=False)
        i.line([(9, 21), (9, 11), (11, 9), (35, 9)], WHITE, 2.25)
    elif action == "record":
        i.circle(24, 24, 19.5, "#FF7360", "#A30436", sil_w=EDGE)
        i.circle(24, 22.25, 17.5, "#FF9B80", "#F30032", silhouette=False)
        i.line(arc(24, 23, 14, 198, 262), "#FFF1DC", 3)
    else:
        def p(x, y):
            return (x if action == "next" else 48-x, y)

        for x in (4, 18.5):
            i.poly([p(x, 7), p(x+18, 22), p(x+18, 26), p(x, 41)],
                   "#1F8DDD", "#163A9E", sil_w=EDGE)
            facet(i, [p(x, 7), p(x+18, 22), p(x, 37)], *BLUE)
            i.line([p(x+2, 18), p(x+2, 11.5), p(x+8, 16.5)], "#D8FBFF", 1.75)
        key(38 if action == "next" else 4, 6, BLUE, "#1647B3")
    return i


def save(Icon):
    i = Icon("save", ink=INK)
    i.poly([(5, 4), (35, 4), (44, 13), (44, 42), (42, 44), (6, 44),
            (4, 42), (4, 5)], "#56C7FF", "#1651B9", "d", sil_w=EDGE)
    facet(i, [(4, 39), (6, 41), (42, 41), (44, 39), (44, 42), (42, 44),
              (6, 44), (4, 42)], "#123883")
    i.rrect(11, 4, 23, 16, 1.5, INK, silhouette=False)
    i.rrect(13, 4, 19, 14, 1, *SILVER, "h", silhouette=False)
    i.rrect(24, 5, 5, 11, .75, INK, silhouette=False)
    i.rrect(10, 23, 28, 20, 2.5, INK, silhouette=False)
    i.rrect(12, 25, 24, 17, 1.25, WHITE, "#DEEEFF", silhouette=False)
    i.rrect(12, 25, 24, 4, .75, "#FF7651", "#F32A40", silhouette=False)
    for y in (33, 37):
        i.line([(16, y), (31, y)], "#7897B8", 1.625)
    i.line([(6.25, 7), (6.25, 23)], "#B7F7FF", 1.75)
    return i


def search(Icon):
    i = Icon("search", ink=INK)
    stroke(i, [(28, 28), (40.5, 40.5)], "#E77A05", 9, 4.5)
    i.line([(30, 29), (41.5, 40.5)], "#FFBD21", 6.5)
    i.line([(32, 29.5), (42, 39.5)], "#FFE99A", 2)
    stroke(i, [(28, 33), (33, 28)], "#DAE7F2", 2.75, 3)
    i.circle(18.75, 18.75, 15.5, *SILVER, sil_w=EDGE)
    i.circle(18.75, 18.75, 13.25, "#2C577F", INK, silhouette=False)
    i.circle(18.75, 18.75, 11.25, "#9FFFFC", "#198BEC", silhouette=False)
    i.line(arc(19, 19, 8, 192, 262), WHITE, 2.75)
    i.line(arc(19, 18, 8, 26, 84), "#7DFFFF", 1.5)
    return i


def trash(Icon):
    i = Icon("trash", ink=INK)
    i.poly([(7, 13), (41, 13), (37, 40), (34, 44), (14, 44), (11, 40)],
           "#F3FAFF", "#7A9DBF", "h", sil_w=EDGE)
    facet(i, [(7, 14), (41, 14), (40, 21), (8, 21)], "#475F7C")
    for x in (16, 24, 32):
        end = 24 + (x-24)*.78
        i.line([(x+1, 24), (end+1, 38)], "#F2FBFF", 3)
        i.line([(x, 23), (end, 37)], "#405B77", 3)
    stroke(i, [(17, 11), (17, 5), (31, 5), (31, 11)], "#FF6851", 4)
    i.rrect(4, 10, 40, 7.75, 2.5, *RED, sil_w=EDGE)
    i.line([(7, 12), (40, 12)], "#FFCFAC", 1.75)
    i.line([(6, 17.75), (42, 17.75)], "#892035", 1.75)
    return i


def sweep(Icon):
    """A covered broom head sweeping loose blocks away."""
    i = Icon("sweep", ink=INK)
    for x, y, s in [(4, 21, 4), (12, 14, 3), (36, 37, 6), (40, 29, 3.5)]:
        i.rrect(x, y, s, s, 1, *BLUE, sil_w=2.5)
    stroke(i, [(23, 26), (41, 6)], "#9F471D", 6, 4)
    i.line([(22, 25), (40, 5)], "#FFB659", 3)
    i.poly([(18, 22), (30, 30), (27, 43), (16, 43), (8, 40), (3, 35),
            (11, 31)], *GOLD, sil_w=EDGE)
    for a, b in [((18, 31), (11, 38)), ((22, 33), (18, 41)), ((26, 33), (24, 41))]:
        i.line([a, b], "#CB6116", 2)
    head = [(14, 25), (19, 18), (23, 18), (33, 26), (33, 30), (29, 35)]
    i.line(head+[head[0]], INK, 3.75)
    facet(i, head, *TEAL)
    i.line([(18, 24), (20, 21), (23, 21)], "#BEFFF2", 1.5)
    return i


def prune(Icon):
    """Open hedge shears. The blade bevels face each other across the cut."""
    i = Icon("prune", ink=INK)

    def blade(sign):
        def p(x, y):
            return (24 + sign*x, y)

        i.poly([p(-4, 26), p(11.5, 3), p(12.25, 8), p(9.5, 15), p(3, 25)],
               "#9FBFDE", "#536D91", "v", sil_w=3.75)
        facet(i, [p(-4, 26), p(11.5, 3), p(-.75, 25)], WHITE, "#BDE8FF")
        stroke(i, [p(0, 23), p(-8, 33)], "#7896AE", 4.5, 4)
        stroke(i, [p(-6.75, 31.5), p(-16, 41)], "#007957", 8, 4)
        i.line([p(-6.5, 30.75), p(-16.25, 40.5)], "#4BD453", 6)
        i.line([p(-7, 29.75), p(-16.5, 39.25)], "#D5FF8D", 1.875)
        i.line([p(-10.25, 30), p(-5.25, 35)], INK, 5.5)
        i.line([p(-10.25, 30), p(-5.25, 35)], "#FFB92B", 2.75)

    blade(-1)
    blade(1)
    i.circle(24, 23.5, 5.25, INK, silhouette=False)
    i.circle(24, 23.5, 3.5, *GOLD, silhouette=False)
    i.line([(23, 24.5), (25, 22.5)], "#824A1B", 1.5)
    return i


def favorites(Icon):
    mark = Icon("bookmark", ink=INK)
    mark.poly([(9, 6), (11, 4), (37, 4), (39, 6), (39, 44), (24, 33),
               (9, 44)], "#FF807E", "#CF0644", "d", sil_w=EDGE)
    facet(mark, [(24, 4), (37, 4), (39, 6), (39, 44), (24, 33)], "#FF4455", "#AF003C")
    mark.line([(12, 34), (12, 7), (35, 7)], "#FFD2B8", 1.75)
    star = Icon("star", ink=INK)
    pts = [(24 + r*sin(k*pi/5), 25 - r*cos(k*pi/5))
           for k in range(10) for r in [22 if k%2 == 0 else 10.5]]
    star.poly(pts, *GOLD, sil_w=4.25)
    for k, color in enumerate(("#FFA415", "#FFF18C", "#EE8112", "#FFDD38", "#F0870B",
                               "#FFCD28", "#F99C15", "#FFFAB0", "#FFCC26", "#FFF9AC")):
        facet(star, [(24, 25), pts[k], pts[(k+1)%10]], color)
    pin = Icon("pin", ink=INK)
    pin.poly([(4, 44), (17.5, 24), (24, 30.5)], *SILVER, sil_w=EDGE)
    pin.poly([(6, 20), (13, 17), (20, 17), (29, 8), (40, 19), (31, 28),
              (31, 35), (28, 42)], *RED, "d", sil_w=EDGE)
    facet(pin, [(20, 17), (26, 23), (36, 13), (29, 8)], "#FF907B", "#FF3545")
    pin.line([(10, 20), (28, 38)], "#FFB592", 2)
    stroke(pin, [(25, 7), (41, 23)], "#ED2040", 7, 4)
    pin.line([(24.5, 5), (42, 22.5)], "#FFB282", 2.75)
    return [mark, star, pin]


def navigate(Icon, name):
    i = Icon(name, ink=INK)

    def p(x, y):
        if name == "arrow-up":
            return (y, x)
        return (48-x, y) if name == "arrow-fwd" else (x, y)

    pts = [p(x, y) for x, y in [(3, 24), (23, 5), (23, 16), (43, 16),
                                 (43, 32), (23, 32), (23, 43)]]
    i.poly(pts, *BLUE, sil_w=EDGE)
    facet(i, [p(3, 24), p(43, 24)] + pts[4:], "#268AF6", "#194DC2")
    i.line([p(9, 22), p(20.5, 11)], "#E0FFFF", 2.25)
    i.line([p(25, 19), p(40, 19)], "#DCFFFF", 2.25)
    return i


def redo(Icon):
    i = Icon("redo", ink=INK)
    path = [dict(kind="Cubic_To", cx1=1, cy1=22, cx2=11, cy2=13, x=27, y=13)]
    path += [dict(kind="Line_To", x=x, y=y)
             for x, y in [(27, 4), (45, 19), (27, 34), (27, 25)]]
    path += [dict(kind="Cubic_To", cx1=17, cy1=25, cx2=10, cy2=30, x=9, y=42),
             dict(kind="Close")]
    i.bezier_fill(4, 42, path, *TEAL, sil_w=EDGE)
    i.line([(9, 27), (12, 22), (17, 18), (23, 16), (30, 16), (30, 11)],
           "#DFFFF8", 2)
    return i


def create(Icon, files):
    folder = files()
    folder.name = "folder-new"
    page = Icon("new-file", ink=INK)
    page.poly([(7, 4), (28, 4), (39, 15), (39, 44), (7, 44)], WHITE,
              "#B9DBFA", sil_w=EDGE)
    page.line([(27, 5), (27, 16), (38, 16)], INK, 3)
    facet(page, [(28, 4), (39, 15), (28, 15)], *BLUE)
    for y, end in [(13, 21), (20, 25), (27, 18)]:
        page.line([(13, y), (end, y)], "#4F7CAF", 2)
    for i in (folder, page):
        pts = [(30, 22), (37, 22), (37, 30), (45, 30), (45, 37), (37, 37),
               (37, 45), (30, 45), (30, 37), (22, 37), (22, 30), (30, 30)]
        i.line(pts+[pts[0]], INK, 4)
        facet(i, pts, "#90FF88", "#04AA59")
        i.line([(24, 31.5), (31.5, 31.5), (31.5, 24)], "#DAFFCA", 1.5)
    eject = Icon("eject", ink=INK)
    eject.poly([(3, 27), (24, 5), (45, 27)], *BLUE, sil_w=EDGE)
    eject.line([(10, 24), (24, 9.5), (29, 14.5)], "#DAFAFF", 2)
    eject.rrect(4, 34, 40, 8.5, 2, *BLUE, sil_w=EDGE)
    eject.line([(7, 36), (41, 36)], "#B6F8FF", 1.5)
    return [folder, page, eject]


def pane(Icon, split):
    i = Icon("split-pane" if split else "sidebar", ink=INK)
    i.rrect(3.5, 6, 41, 36, 4, "#F5FDFF", "#C8DCEC", sil_w=EDGE)
    i.rrect(3.5, 6, 41, 7, 2, "#799ABC", "#344E73", silhouette=False)
    for x in (8, 13, 18):
        i.circle(x, 9.5, 1.375, WHITE, silhouette=False)
    if split:
        for x in (6, 27):
            i.rrect(x, 15, 15, 24.5, 1.5, *BLUE, silhouette=False)
            i.line([(x+2, 35), (x+2, 17), (x+12, 17)], "#D3FBFF", 1.5)
        i.line([(24, 13), (24, 42)], INK, 3)
        i.line([(24, 23), (24, 31)], "#F2FBFF", 1.25)
    else:
        i.rrect(4, 13, 14, 28.5, 1.5, *VIOLET, silhouette=False)
        i.line([(18, 13), (18, 41)], INK, 2.5)
        for y in (19, 26, 33):
            i.line([(8, y), (13, y)], WHITE, 2)
        for y, x in [(19, 39), (25, 36), (31, 32)]:
            i.line([(24, y), (x, y)], "#6E8DAD", 2.25)
    return i


def microphone(Icon):
    i = Icon("microphone", ink=INK)
    stroke(i, [(24, 33), (24, 42)], "#97B4DC", 4)
    stroke(i, [(14, 43), (34, 43)], "#B8D5EB", 4)
    u = arc(24, 19, 16, 180, 0)
    stroke(i, u, "#91BCE4", 3.5)
    i.rrect(14.25, 3, 19.5, 26, 9.625, "#6BF8FF", "#006CE8", "d", sil_w=EDGE)
    for y in (11, 16, 21):
        for x in (15, 28):
            i.line([(x, y), (x+5, y)], "#113456", 2.25)
    i.line([(18, 8), (21, 6), (24, 5.5)], WHITE, 1.75)
    return i


def headphones(Icon):
    i = Icon("headphones", ink=INK)
    band = [(6, 31)] + arc(24, 24.5, 18, 180, 360) + [(42, 31)]
    stroke(i, band, "#38557A", 6, 4)
    i.line(arc(24, 24.5, 19, 184, 356), "#C1DFF7", 2)
    for x, pad in ((3, 11), (34, 29)):
        i.rrect(x, 25, 11, 15, 4, "#88FFFF", "#0081BE", "d", sil_w=EDGE)
        i.rrect(pad-1, 20, 10, 24, 4, INK, silhouette=False)
        i.rrect(pad+1, 22, 6, 20, 2, "#8FAACE", "#293958", "h", silhouette=False)
        i.line([(x+3, 28), (x+3, 33)], "#DCFFFF", 1.75)
    return i


def podcast(Icon):
    i = Icon("podcast", ink=INK)
    for r in (19, 11.5):
        for start, end in ((121, 239), (-59, 59)):
            stroke(i, arc(24, 21, r, start, end), "#AD71FF", 4, 3)
    i.circle(24, 21, 5.5, "#FFD8FB", "#B63BEE", sil_w=3.5)
    i.poly([(18, 34), (20, 30.5), (28, 30.5), (30, 34), (27.5, 44),
            (20.5, 44)], *VIOLET, sil_w=3.5)
    return i


def send(Icon):
    i = Icon("send", ink=INK)
    i.poly([(3, 20), (45, 4), (34, 44), (23, 34), (15, 41), (15, 27)],
           "#A6FAFF", "#288EEA", "d", sil_w=EDGE)
    facet(i, [(15, 27), (45, 4), (23, 34), (15, 41)], "#2164BC", "#123978")
    facet(i, [(19, 30), (45, 4), (34, 44)], "#B6F9FF", "#119CEE")
    i.line([(9, 20), (33, 11)], WHITE, 2)
    i.line([(20, 30), (32, 18)], "#DEF7FF", 1.75)
    return i


def attach(Icon):
    i = Icon("attach", ink=INK)
    # Bend a wire in its local frame, keeping a constant gap between runs.
    def p(u, v):
        return 27 + .9*(u+v)/sqrt(2), 24 + .9*(v-u)/sqrt(2)

    path = []
    for u, v, r in [(-10, 0, 4.5), (11, -4.5, -9), (-10, 0, 13.5)]:
        x, y = p(u, v-r)
        path.append(dict(kind="Line_To", x=x, y=y))
        for a, b, c in [((u-.552*r, v-r), (u-r, v-.552*r), (u-r, v)),
                        ((u-r, v+.552*r), (u-.552*r, v+r), (u, v+r))]:
            ax, ay = p(*a)
            bx, by = p(*b)
            x, y = p(*c)
            path.append(dict(kind="Cubic_To", cx1=ax, cy1=ay, cx2=bx, cy2=by, x=x, y=y))
    x, y = p(5, 13.5)
    path.append(dict(kind="Line_To", x=x, y=y))
    for width, color in [(6.25, INK), (3.75, "#5BB8FC")]:
        i.bezier_stroke(*p(10, -4.5), path, color, width)
    return i


def qr_code(Icon):
    """A pictogram, deliberately not a scannable payload."""
    i = Icon("qr-code", ink=INK)
    i.rrect(4, 4, 40, 40, 3, WHITE, "#E5F5FF", sil_w=EDGE)
    for x, y in ((7, 7), (26, 7), (7, 26)):
        for inset, color in ((0, INK), (3, WHITE), (5, INK)):
            i.rrect(x+inset, y+inset, 15-2*inset, 15-2*inset, .5,
                    color, silhouette=False)
    for x, y, w, h in [(26, 26, 5, 9), (31, 31, 5, 4), (36, 26, 5, 5),
                       (36, 35, 5, 6), (26, 38, 6, 3)]:
        i.rrect(x, y, w, h, .25, "#1750AF", silhouette=False)
    return i


def rotate(Icon, clockwise):
    i = Icon("rotate-cw" if clockwise else "rotate-ccw", ink=INK)

    def p(x, y):
        return (x if clockwise else 48-x, y)

    # End the arc at a horizontal shoulder so the tip points straight down.
    ring = [p(*a) for a in arc(22, 24, 14.75, 78, 342, 16)]
    stroke(i, ring, "#5F47C7", 8.5, 4)
    i.line(ring, "#BEA0FF", 6, end_color="#7849E7", grad_dir="v")
    arrow = [p(24, 17), p(45, 17), p(34.5, 30.5)]
    i.poly(arrow, "#CAA4FF", "#7942EA", sil_w=EDGE)
    i.line([p(24.5, 17), p(29.25, 17)], INK, 3)
    i.line([p(40.5, 17), p(44.5, 17)], INK, 3)
    i.line([p(*a) for a in arc(22, 24, 15.75, 188, 270)], "#F2DDFF", 2)
    return i


def markup(Icon):
    crop = Icon("crop", ink=INK)
    stroke(crop, [(6.5, 13), (35, 13), (35, 41.5)], "#458DEB", 6, 4)
    crop.line([(6.5, 11.5), (36, 11.5), (36, 41.5)], "#ACECFF", 2)
    stroke(crop, [(13, 6.5), (13, 35), (41.5, 35)], "#FFB320", 6, 4)
    crop.line([(11.75, 6.5), (11.75, 36), (41.5, 36)], "#FFF398", 2)
    arrow = Icon("annot-arrow", ink=INK)
    arrow.poly([(4, 39), (25, 18), (15, 13), (45, 3), (35, 33),
                (30, 23), (9, 44)], *RED, sil_w=EDGE)
    facet(arrow, [(6.5, 41.5), (45, 3), (35, 33), (30, 23), (9, 44)],
          "#FF4335", "#C40942")
    arrow.line([(23, 13), (39, 7.5)], "#FFDDB0", 2)
    redact = Icon("redact", ink=INK)
    redact.rrect(7, 4, 34, 40, 3, WHITE, "#BCD9EF", sil_w=EDGE)
    for y, end in ((10, 27), (22, 34), (38, 25)):
        redact.line([(12, y), (end, y)], "#577795", 2.5)
    for x, y, w in ((3, 13, 30), (13, 26, 32)):
        redact.rrect(x, y, w, 8, 1, "#0A1427", silhouette=False)
        redact.rrect(x, y, 4, 8, .5, *RED, silhouette=False)
    return [crop, arrow, redact]


def stopwatch(Icon):
    i = Icon("stopwatch", ink=INK)
    stroke(i, [(24, 6), (24, 12)], "#748FAE", 6)
    stroke(i, [(19, 5), (29, 5)], "#FF613E", 4)
    stroke(i, [(36, 14), (40, 10)], "#C2D5EC", 6)
    i.circle(24, 26.5, 18.25, *SILVER, sil_w=EDGE)
    i.circle(24, 26.5, 15.75, INK, silhouette=False)
    i.circle(24, 26.5, 14, WHITE, "#D7EAFF", silhouette=False)
    facet(i, [(24, 26.5)] + arc(24, 26.5, 14, -90, -38), "#FFD25C", "#FF7832")
    for k in range(8):
        a = k*pi/4
        i.line([(24 + r*cos(a), 26.5 + r*sin(a)) for r in (11.25, 13)], INK, 1.75)
    i.line([(21, 29), (33, 19)], INK, 3.25)
    i.circle(24, 26.5, 3, "#FF8442", "#F41C39", silhouette=False)
    return i


def map_pin(Icon):
    i = Icon("map-pin", ink=INK)
    path = [dict(kind="Cubic_To", cx1=18, cy1=37, cx2=7, cy2=28, x=7, y=19),
            dict(kind="Cubic_To", cx1=7, cy1=-2.5, cx2=41, cy2=-2.5, x=41, y=19),
            dict(kind="Cubic_To", cx1=41, cy1=28, cx2=30, cy2=37, x=24, y=45),
            dict(kind="Close")]
    i.bezier_fill(24, 45, path, *RED, "d", sil_w=EDGE)
    i.circle(24, 19, 9, INK, silhouette=False)
    i.circle(24, 19, 6.75, WHITE, "#D2EDFF", silhouette=False)
    i.line(arc(24, 20, 13.75, 195, 264), "#FFE2BE", 2.25)
    return i


def gpu(Icon):
    """Face-on graphics board with one oversized fan for small toolbars."""
    i = Icon("gpu", ink=INK)
    # PCIe edge connector and its key.
    for x, width in [(10, 7), (20, 17)]:
        i.rrect(x, 32, width, 9, 1, *GOLD, sil_w=3.5)
        for k in range(x+2, x+width, 3):
            i.line([(k, 36), (k, 40)], "#A95408", 1)
    i.rrect(7, 9.5, 38, 26, 3, "#64EDB1", "#008564", "d", sil_w=3.75)
    facet(i, [(10, 13), (25, 13), (34, 28), (44.5, 28), (44.5, 33),
              (42, 35), (10, 35)], "#364562", "#111C33")
    for y in (16, 21):
        i.line([(35, y), (42, y)], "#A6FF96", 2.5)
    i.line([(34, 30.5), (42, 30.5)], "#4DE5C2", 2.25)
    # A silver bracket curls out above the shroud.
    stroke(i, [(5.5, 6), (9, 6), (9, 39)], "#B2C8DD", 4.25, 3.5)
    i.line([(5.5, 5.5), (8, 5.5), (8, 32)], WHITE, 1.375)
    i.circle(22.75, 22, 12.75, "#B0FA6A", "#00BC83", sil_w=3)
    i.circle(22.75, 22, 11.25, "#273757", "#07132A", silhouette=False)
    for k in range(6):
        a = k*pi/3
        facet(i, [(22.75+r*cos(a+t), 22+r*sin(a+t)) for r, t in
                  [(2.5, 0), (7, .1), (10, .45), (10, 1), (7.5, 1.04), (3, .58)]],
              WHITE, "#92B7DF")
    i.circle(22.75, 22, 4, INK, silhouette=False)
    i.circle(22.75, 22, 2.75, "#B0FF8B", "#09DAA1", silhouette=False)
    return i


def funnel(Icon):
    i = Icon("filter", ink=INK)
    i.poly([(4, 9), (44, 9), (44, 14), (29, 29), (29, 39), (19, 45),
            (19, 29), (4, 14)], "#42EED4", "#007392", "h", sil_w=EDGE)
    facet(i, [(4, 14), (44, 14), (41, 17), (7, 17)], "#09718B")
    i.rrect(3.5, 5, 41, 9, 2.5, "#82FFE0", "#06B69B", sil_w=EDGE)
    i.line([(7, 7.5), (41, 7.5)], "#E3FFF8", 2)
    i.line([(5, 14), (43, 14)], INK, 2)
    i.line([(13, 19), (22, 28), (22, 39)], "#A0FFE7", 2)
    return i


def toolbar_symbols(Icon, files, globe):
    return ([transport(Icon, a) for a in ("play", "pause", "stop", "prev", "next", "record")]
            + [save(Icon), search(Icon), trash(Icon), sweep(Icon), prune(Icon)] + favorites(Icon)
            + [navigate(Icon, a) for a in ("arrow-back", "arrow-fwd", "arrow-up")]
            + [redo(Icon)] + create(Icon, files)
            + [pane(Icon, True), microphone(Icon), headphones(Icon), podcast(Icon),
               send(Icon), attach(Icon), qr_code(Icon), rotate(Icon, False), rotate(Icon, True)]
            + markup(Icon) + [globe(), stopwatch(Icon), map_pin(Icon), gpu(Icon),
                              pane(Icon, False), funnel(Icon)])
