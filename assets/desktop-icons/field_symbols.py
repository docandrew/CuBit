"""Real-world status symbols for the shared CuBit CVIF catalog.

All artwork is authored at 48 design units. The base outline is drawn by
CVIF's silhouette pass. Internal seams are explicit where parts meet.
"""
from math import cos, radians, sin
from instruments import INK, WHITE, STEEL, BLUE, GOLD, RED, TEAL, DARK, GREEN

PURPLE = ("#C8ABFF", "#6433D2")
ORANGE = ("#FFBC50", "#F46112")
ICE = ("#F6FFFF", "#ABD8EF")
SILVER = ("#C5D6E6", "#536A88")
BLACK = (INK,)
PAPER = (WHITE,)


def arc(x, y, rx, ry, start, end, steps=14):
    angles = (radians(start + (end - start) * k / steps) for k in range(steps + 1))
    return [(x + rx * cos(t), y + ry * sin(t)) for t in angles]


class Sheet:
    def __init__(self, icon):
        self.icon = icon
        self.icons = []

    def new(self, name):
        self.art = self.icon(name)
        self.icons.append(self.art)

    def rect(self, x, y, w, h, r, colors, edge=0):
        self.art.rrect(x, y, w, h, r, *colors, silhouette=bool(edge), sil_w=edge)

    def disc(self, x, y, r, colors, edge=0):
        self.art.circle(x, y, r, *colors, silhouette=bool(edge), sil_w=edge)

    def oval(self, x, y, w, h, colors, edge=0):
        self.poly(arc(x, y, w, h, 0, 360, 16)[:-1], colors, edge)

    def poly(self, points, colors, edge=0):
        self.art.poly(points, *colors, silhouette=bool(edge), sil_w=edge)

    def line(self, points, color, width=3, edge=0):
        self.art.line(points, color, width, silhouette=bool(edge), sil_w=edge)

    def curve(self, start, segments, colors, edge=0):
        path = [dict(kind="Cubic_To", cx1=a, cy1=b, cx2=c, cy2=d, x=x, y=y)
                for a, b, c, d, x, y in segments]
        self.art.bezier_fill(*start, path, *colors, silhouette=bool(edge), sil_w=edge)

    def case(self, p, w, d, h, front, top=STEEL, side=SILVER):
        """Draw the top and two visible faces of an upright enclosure."""
        a, b, c, e = [p(x, y, h) for x, y in ((-w, 0), (w, 0), (w, -d), (-w, -d))]
        self.poly([a, b, c, e], top, 3.5)
        self.poly([b, c, p(w, -d, 0), p(w, 0, 0)], side, 3.5)
        self.poly([a, b, p(w, 0, 0), p(-w, 0, 0)], front, 3.5)

    def cylinder(self, x, y, r, h, colors, lid, rim=3.25):
        """Vertical cylinder with a curved lower rim and a separate cap."""
        self.poly([(x-r, y), (x+r, y)] + arc(x, y+h, r, r*.575, 0, 180, 10),
                  colors, rim)
        self.oval(x, y, r, r*.575, lid, rim)

    def band(self, x, y, r, h, colors):
        self.poly(arc(x, y, r, r*.575, 180, 0, 7) +
                  arc(x, y+h, r, r*.575, 0, 180, 7), colors)

    def chassis(self, width, depth, height, lid, side=SILVER, face=DARK, center=24):
        """Expose the same projection to ports, labels and markings on the case."""
        p = self.camera(24, center + height/2)
        w, d = width/2, depth/2
        a, b, c, e = [p(x, y, height) for x, y in ((-w, d), (w, d), (w, -d), (-w, -d))]
        self.poly([b, c, p(w, -d, 0), p(w, d, 0)], side, 3.5)
        self.poly([a, b, p(w, d, 0), p(-w, d, 0)], face, 3.5)
        self.poly([a, b, c, e], lid, 3.5)
        self.line([a, b, c], INK, 1.65)
        self.line([b, p(w, d, 0)], INK, 1.65)
        return p

    def power_mark(self, x, y, scale):
        pts = [(x+scale*u, y+scale*v) for u, v in
               ((0, -12), (8, -12), (2, -2), (9, -2), (-5, 13), (-2, 3), (-9, 3))]
        self.line(pts+[pts[0]], INK, 3)
        self.poly(pts, GOLD)

    def clock(self, x, y, r, face=ICE):
        self.disc(x, y, r, face, 3.5)
        self.line([(x, y - .62*r), (x, y), (x + .47*r, y + .25*r)], INK, 2.8)

    def alert(self, x, y):
        self.disc(x, y, 11.5, RED, 3.5)
        self.rect(x - 1.75, y - 7.5, 3.5, 9.5, 1.5, PAPER)
        self.disc(x, y + 6, 1.9, PAPER)

    def lightning(self, x, y, scale):
        self.poly([(x + dx * scale, y + dy * scale) for dx, dy in
                   [(0, -12), (8, -12), (2, -2), (9, -2), (-5, 13), (-2, 3), (-9, 3)]],
                  GOLD, 2.8)

    def automation(self):
        self.new("conveyor")
        for x in (9, 33):
            self.rect(x, 32, 6, 11, 1, STEEL, 3)
        self.rect(3, 22, 42, 14, 7, DARK, 3.5)
        for x in (10, 24, 38):
            self.disc(x, 29, 4.25, STEEL)
            self.disc(x, 29, 1.65, BLACK)
        self.rect(12, 5, 24, 17, 2, GOLD, 3.5)
        self.rect(21, 5, 6, 8, .5, ("#FFFFDC", "#EAB871"))
        self.line([(10, 22), (38, 22)], INK, 2.25)

        self.new("robot-arm")
        self.rect(5, 36, 24, 7, 2, SILVER, 3.5)
        self.line([(17, 34), (10, 17), (30, 9)], INK, 13)
        self.line([(17, 34), (10, 17), (30, 9)], "#FFA51A", 9)
        self.line([(13, 13), (27, 7.5)], "#FFF4A2", 2)
        self.line([(30, 9), (37, 21)], INK, 9)
        self.line([(30, 9), (37, 21)], "#FFB724", 5)
        for x, y, r in [(17, 33, 6.5), (10, 17, 6), (30, 9, 5)]:
            self.disc(x, y, r, DARK, 2.5)
            self.disc(x, y, r * .53, STEEL)
        self.line([(33, 34), (30, 28), (37, 22), (44, 28), (41, 34)], INK, 5.5)
        self.line([(33, 34), (30, 28), (37, 22), (44, 28), (41, 34)], "#BED1DE", 2.25)

        self.new("plc")
        self.rect(3, 6, 42, 36, 3, STEEL, 3.5)
        for y in (8, 33):
            self.rect(5, y, 38, 7, 1, DARK)
            for x in range(9, 41, 6):
                self.disc(x, y + 3.5, 1.65, GOLD)
        self.rect(5, 16, 18, 16, 1, BLUE)
        self.rect(8, 19, 12, 7, 1, DARK)
        self.disc(11, 22.5, 1.8, GREEN)
        for x in (27, 33, 39):
            self.rect(x, 17, 3, 14, 1, DARK)
            self.rect(x, 18, 3, 5, 1, GREEN if x != 33 else GOLD)

        self.new("actuator")
        self.rect(4, 20, 40, 8, 3, STEEL, 3.5)
        self.rect(5, 13, 24, 22, 2, BLUE, 3.5)
        for x in (5, 24):
            self.rect(x, 11, 5, 26, 1, STEEL, 3.25)
        self.line([(11, 18), (22, 18)], "#A7F7FF", 2.5)
        self.rect(39, 15, 5, 18, 1, GOLD, 3.25)
        self.line([(13, 6), (33, 6)], "#53DAF9", 2.75, 5)
        self.poly([(30, 1.75), (39, 6), (30, 10.25)], BLUE, 2.5)

        self.new("e-stop")
        self.oval(24, 33, 20, 10, GOLD, 3.75)
        self.rect(14, 19, 20, 15, 4, DARK, 2)
        self.oval(24, 31, 10, 4.5, DARK)
        self.rect(7, 12, 34, 14, 6, ("#FF3E31", "#930D23"), 3.5)
        self.oval(24, 14, 17, 9, RED, 3.5)
        self.line(arc(24, 14, 16, 8.5, 8, 172), "#880B22", 2)
        self.line(arc(24, 14, 12, 5.5, 200, 282), "#FFE0C9", 2.5)

        self.new("stack-light")
        self.rect(21, 30, 6, 12, 1, STEEL, 3)
        self.rect(12, 40, 24, 5, 2, SILVER, 3.25)
        self.rect(13, 3, 22, 32, 5, DARK, 3.5)
        for y, c in [(5, RED), (15, GOLD), (25, GREEN)]:
            self.rect(15, y, 18, 8, 2, c)
            self.line([(18, y + 2.25), (22, y + 2.25)], WHITE, 1.5)
        for x in (5, 43):
            self.line([(x, 6), (9 if x == 5 else 39, 10)],
                      "#FF6157", 3, 5.25)

    def environment(self):
        self.new("air-quality")
        self.curve((7, 36), [(2, 12, 30, 15, 38, 4), (43, 31, 27, 46, 7, 36)], GREEN, 3.5)
        self.line([(4, 42), (29, 20)], "#13583D", 3.5)
        self.line([(18, 29), (18, 22)], "#13583D", 2.25)
        for x, y, r in [(8, 10, 4), (18, 6, 2.5), (40, 34, 3.75)]:
            self.disc(x, y, r, BLUE, 2.75)

        self.new("wind")
        for y, x, r, side, c in [(15, 23, 5.5, -1, "#65EAFF"),
                                  (24, 36, 6.5, -1, "#309EFC"),
                                  (33, 27, 5.5, 1, "#24CBB7")]:
            pts = [(4 if y == 24 else 9, y)] + arc(x, y + side*r, r, r, -side*90, side*161)
            self.line(pts, c, 4, 7)

        self.new("radiation")
        self.disc(24, 24, 20.5, GOLD, 3.75)
        for angle in (60, 180, 300):
            self.poly(arc(24, 24, 17, 17, angle, angle + 60, 8) +
                      arc(24, 24, 7, 7, angle + 60, angle, 5), BLACK)
        self.disc(24, 24, 4.5, BLACK)

        self.new("leak")
        self.rect(3, 8, 42, 13, 3, STEEL, 3.5)
        for x in (6, 36):
            self.rect(x, 5, 6, 19, 2, BLUE, 3)
        self.line([(22, 8), (26, 13), (21, 16), (24, 21)], INK, 3)
        self.curve((24, 23), [(22, 28, 16, 32, 16, 36), (16, 46, 32, 46, 32, 36),
                              (32, 32, 26, 28, 24, 23)], BLUE, 3.5)
        self.line([(20, 35), (20, 37), (22, 39)], WHITE, 2)

        self.new("smoke")
        # Ceiling detector with a red indicator and two rising plumes.
        self.rect(5, 4, 38, 10, 4, STEEL, 3.5)
        self.poly([(8, 12), (40, 12), (34, 20), (14, 20)], SILVER, 3.5)
        self.line([(9, 12), (39, 12)], INK, 2)
        self.rect(19, 14, 10, 4, 2, RED)
        for x in (11, 17, 23, 29, 35):
            self.line([(x, 7), (x, 9)], INK, 2)
        for x in (17, 31):
            self.curve((x + 3, 23), [(x - 3, 30, x + 12, 31, x + 1, 43),
                                     (x + 3, 36, x - 13, 32, x + 3, 23)],
                       ICE, 3)

        self.new("co2")
        self.rect(3, 10, 42, 28, 7, TEAL, 3.75)
        self.rect(6, 13, 36, 22, 5, DARK)
        self.line([(16, 18), (12, 18), (10, 20), (10, 27), (12, 29), (16, 29)], WHITE, 2.75)
        self.rect(19, 16.5, 10, 14, 4.5, PAPER)
        self.rect(21.75, 19.25, 4.5, 8.5, 2, DARK)
        self.line([(32, 24), (34, 22), (37, 23), (37, 26), (32, 31), (38, 31)], "#87FFDD", 2.25)

    def biometrics(self, camera):
        # Both views use the same whorl. Draw the ridges once per view
        # without individual dark outlines so the gaps survive at 24 px.
        def print_mark(plane, color, width):
            def ridge(start, *segments):
                path = []
                for a, b, c, d, x, y in segments:
                    ax, ay = plane(a, b)
                    bx, by = plane(c, d)
                    u, v = plane(x, y)
                    path.append(dict(kind="Cubic_To", cx1=ax, cy1=ay, cx2=bx, cy2=by, x=u, y=v))
                self.art.bezier_stroke(*plane(*start), path, color, width)

            ridge((11, 8), (19, 2.5, 31, 3, 38, 9))
            ridge((5, 24), (5.5, 15.5, 13.5, 9.5, 24, 9.5), (34.5, 9.5, 42, 16, 42.5, 25))
            ridge((5, 32), (11, 26, 8, 20, 17, 16), (26, 12, 38, 17, 37, 27),
                  (37, 30, 39, 32, 41, 33))
            ridge((9, 37), (15, 32, 12, 20, 24, 20), (34, 20, 34, 33, 26, 33),
                  (21, 33, 20, 25, 25, 25))
            ridge((17.5, 30), (18, 37, 28, 42, 36, 35))
            ridge((15, 38), (20, 45, 29, 45, 35, 41))

        self.new("fingerprint")
        self.rect(3, 2, 42, 44, 19, ("#0B548E", "#0B213D"), 2.5)
        print_mark(lambda x, y: (24 + (x-24)*.865, 24 + (y-24)*.865), "#4CFFF6", 2.35)

        self.new("fp-reader")
        project = camera(22.75, 22.625)

        def p(x, y, z=0):
            # Local tangent and normal of a 36-degree inclined scan surface.
            return project(x, .809*y + .588*z, -.588*y + .809*z)

        def plate(w, h, r, z):
            return [p(x, y, z) for x, y in [
                (-w+r, -h), (w-r, -h), (w-r*.25, -h+r*.25), (w, -h+r),
                (w, h-r), (w-r*.25, h-r*.25), (w-r, h), (-w+r, h),
                (-w+r*.25, h-r*.25), (-w, h-r), (-w, -h+r), (-w+r*.25, -h+r*.25)]]

        top = plate(12.5, 13.5, 3, 0)
        base = plate(12.5, 13.5, 3, -5.5)
        self.poly(base, ("#586A88", "#273755"), 3.5)
        self.poly(top[2:9] + base[2:9][::-1], ("#8294AA", "#364762"), 3.25)
        self.poly(top, ("#F6FCFF", "#92AECF"), 3.25)
        self.poly(plate(10.5, 11.5, 2, 0), ("#14375B", "#062034"))
        print_mark(lambda x, y: p((x-24)*.44, (y-24)*.48), "#65FFDB", 1.5)
        self.line([p(12.5, 3, -2.625), p(12.5, 8, -2.625)], "#82FF69", 2)

    def security(self):
        self.new("cctv")
        # A fixed wall joint and a barrel pitched down towards the viewer.
        self.line([(26, 23), (31, 36), (41, 36)], INK, 8.5)
        self.line([(26, 23), (31, 36), (41, 36)], "#94ACC6", 4.25)
        self.rect(39, 28, 5.5, 15.5, 2, STEEL, 3.25)
        self.disc(26, 26, 5.25, DARK, 2.5)
        self.disc(26, 26, 2.25, STEEL)

        # Project the front and back rims onto the same sloping optical axis.
        def project(u, v):
            return (13 + .925*u + .375*v, 25.5 - .375*u + .925*v)

        def rim(u, rx, ry, start=0, end=360, steps=16):
            return [project(u + x, y) for x, y in arc(0, 0, rx, ry, start, end, steps)]

        self.poly(rim(0, 7, 9.5, 90, 270, 7) + rim(24, 7, 9.5, -90, 90, 7),
                  STEEL, 3.5)
        self.poly(rim(0, 7, 9.5)[:-1], DARK, 3.5)
        self.poly(rim(0, 4.5, 6.25)[:-1], BLUE)
        self.disc(*project(-1.5, -2.5), 1.625, PAPER)
        lip = rim(-1.25, 7.625, 6.25, 180, 360, 8)
        lip = [(x - 1.375, y - 3.5) for x, y in lip]
        self.poly(lip + [project(31, -4), project(30, -8), project(27, -11),
                         project(23, -12), project(-3, -12), project(-7, -10)],
                  ICE, 3.5)
        self.line(lip + [project(30, -4)], INK, 1.875)
        self.line([project(6, -10), project(23, -10)], WHITE, 1.5)
        self.disc(*project(21, 2.5), 2.5, RED)

        self.new("intrusion")
        self.rect(6, 5, 29, 38, 2, STEEL, 3.5)
        self.rect(10, 9, 21, 34, 1, DARK)
        self.poly([(10, 9), (24, 14), (24, 38), (10, 43)], BLUE, 2.5)
        self.disc(20, 27, 2, GOLD)
        self.alert(34, 31)

        self.new("access-card")
        self.rect(3, 8, 42, 32, 4, BLUE, 3.75)
        self.rect(6, 11, 36, 26, 2, ICE)
        self.rect(6, 13, 36, 6, 0, DARK)
        self.rect(10, 23, 11, 10, 2, GOLD, 2.5)
        self.line([(11, 28), (20, 28)], "#AA660C", 1.5)
        for r in (4, 9):
            self.line(arc(27, 28, r, r, -45, 45), "#065DA0", 2.5)

        self.new("firewall")
        self.rect(4, 16, 40, 27, 2, DARK, 3.5)
        for k in range(3):
            for x, w in ([(5, 11), (18, 12), (32, 11)] if k != 1 else
                         [(5, 6), (13, 10), (25, 10), (37, 6)]):
                self.rect(x, 17 + k*9, w, 7, .5, RED)
        self.curve((21, 3), [(30, 8, 27, 13, 32, 14), (34, 12, 34, 9, 34, 9),
                             (46, 35, 5, 35, 15, 13), (20, 22, 25, 10, 21, 3)],
                   ORANGE, 3.5)
        self.curve((25, 15), [(22, 20, 18, 25, 25, 27), (31, 26, 29, 20, 25, 15)], GOLD)

        self.new("door-open")
        self.rect(6, 5, 33, 38, 1.5, STEEL, 3.5)
        self.rect(10, 9, 25, 34, 0, DARK)
        self.poly([(10, 9), (26, 14), (26, 38), (10, 43)], TEAL, 2.75)
        self.disc(21, 26, 2.5, GOLD)
        self.poly([(29, 20), (37, 20), (37, 15), (46, 24), (37, 33), (37, 28), (29, 28)],
                  GREEN, 3.25)

    def power(self):
        self.new("solar")
        for a in range(0, 360, 45):
            c, s = cos(radians(a)), sin(radians(a))
            self.line([(13 + c*9, 13 + s*9), (13 + c*11, 13 + s*11)], "#FFAC17", 2.5, 4)
        self.disc(13, 13, 6.75, GOLD, 3)
        self.rect(21, 32, 7, 10, 1, SILVER, 3)
        self.rect(11, 40, 27, 4, 1, STEEL, 3)
        self.poly([(10, 16), (39, 16), (45, 35), (4, 35)], ("#3CC1FF", "#1B3CAC"), 3.75)
        for x, end in [(19.5, 17.5), (29.5, 31.5)]:
            self.line([(x, 16.5), (end, 34.5)], "#DDF6FF", 1.75)
        self.line([(8, 25), (41, 25)], "#DDF6FF", 1.75)

        self.new("generator")
        self.rect(6, 35, 8, 7, 1.5, DARK, 2.5)
        self.rect(34, 35, 8, 7, 1.5, DARK, 2.5)
        self.rect(3, 9, 42, 29, 5, GOLD, 3.5)
        self.rect(7, 15, 34, 19, 2, DARK)
        self.rect(16, 6, 12, 4, 1, SILVER, 2.75)
        self.disc(17, 24.5, 8, STEEL)
        self.disc(17, 24.5, 5, DARK)
        self.disc(17, 24.5, 2, STEEL)
        self.lightning(33, 24, .6)

        self.new("ups")
        self.rect(9, 3, 30, 42, 4, SILVER, 3.5)
        self.rect(12, 5, 24, 37, 3, DARK)
        self.rect(15, 9, 17, 9, 1, ICE)
        self.rect(32, 11, 2, 5, .5, ICE)
        self.rect(17, 11, 10, 5, .5, GREEN)
        self.lightning(24, 30, .76)

        self.new("transformer")
        self.rect(5, 4, 38, 40, 4, SILVER, 3.5)
        self.rect(9, 8, 30, 32, 2, DARK)
        self.rect(18, 13, 12, 22, 1, DARK)
        for x in (3, 30):
            self.rect(x, 10, 15, 28, 3, ("#994019", "#772D14"), 3.25)
            for y in (11, 18, 25, 32):
                self.rect(x, y, 15, 5, 2, ("#FFE399", "#EE6819"))
        self.lightning(24, 23, .57)

        self.new("ev-charger")
        self.line([(24, 26), (31, 26), (31, 35), (34, 39), (39, 39),
                   (42, 35), (42, 17)], INK, 6.5)
        self.line([(24, 26), (31, 26), (31, 35), (34, 39), (39, 39),
                   (42, 35), (42, 17)], "#829AB9", 3)
        for x in (36, 42):
            self.rect(x - 1.25, 7, 2.5, 7, .75, STEEL, 2.5)
        self.rect(33, 12, 12, 10, 3, GREEN, 3)
        self.rect(6, 4, 22, 38, 4, TEAL, 3.5)
        self.rect(9, 8, 16, 9, 1.5, DARK)
        self.line([(12, 12.5), (19, 12.5)], "#91FF98", 3)
        self.lightning(17, 28, .69)
        self.rect(3, 39, 28, 5, 1, SILVER, 3)

        self.new("turbine")
        self.poly([(22.5, 21), (26, 21), (28, 43), (20, 43)], STEEL, 3)
        self.rect(14, 41, 20, 4, 1.5, GREEN, 2.5)
        for a in (-90, 30, 150):
            c, s = cos(radians(a)), sin(radians(a))
            self.poly([(24 + u*c - v*s, 22 + u*s + v*c)
                       for u, v in [(2, -1), (9, -4.5), (20, -1), (20, 1), (9, 2), (2, 1)]],
                      ICE, 3.25)
        self.disc(24, 22, 5, BLUE, 3)

    def enterprise(self):
        self.new("vm")
        self.rect(20, 32, 8, 10, 1, SILVER, 3)
        self.rect(11, 40, 26, 4, 1, STEEL, 3)
        self.rect(3, 5, 42, 30, 3, STEEL, 3.5)
        self.rect(6, 8, 36, 24, 1, DARK)
        self.art.iso_box(-6, -6, 0, 12, 12, 10, ("#E2F8FF", "#73D5FF"),
                         BLUE, PURPLE, oy=25, sil_w=2.5)

        self.new("container")
        self.poly([(3, 15), (31, 6), (45, 12), (45, 34), (16, 43), (3, 37)], BLUE, 3.5)
        self.poly([(3, 15), (31, 6), (45, 12), (16, 21)], ICE)
        self.poly([(3, 15), (16, 21), (16, 43), (3, 37)], ("#468EDC", "#134790"))
        self.line([(3, 15), (16, 21), (45, 12)], INK, 1.75)
        self.line([(16, 21), (16, 43)], INK, 1.75)
        for x in (21, 27, 33, 39):
            y = 24 - (x - 16)*9/29
            self.line([(x, y), (x, y + 15)], "#185B9B", 2.5)
            self.line([(x - 1, y), (x - 1, y + 15)], "#8CE5FF", 1.25)
        for x in (7, 12):
            y = 20 + (x - 7)*.46
            self.line([(x, y), (x, y + 15)], "#B3EAF8", 1.75)

        self.new("cluster")
        self.line([(24, 14), (24, 23), (12, 32), (36, 32), (24, 23)], INK, 5)
        for x, y, color in [(24, 16, PURPLE), (13, 38, BLUE), (35, 38, TEAL)]:
            self.art.iso_box(-5.25, -5.25, 0, 10.5, 10.5, 9, ICE, color, SILVER,
                             ox=x, oy=y, sil_w=3.25)

        self.new("maintenance")
        # Reflective work-zone barricade with two amber lamps.
        for x in (11, 37):
            self.rect(x - 2.75, 12, 5.5, 29, 1, STEEL, 3.25)
            self.rect(x - 6.5, 38, 13, 4.5, 1.5, SILVER, 3.25)
            self.disc(x, 10, 5.25, GOLD, 3.25)
            self.disc(x - 1.5, 8.5, 1.5, PAPER)
        self.rect(3, 16, 42, 15, 2.25, (WHITE, "#D5E3F2"), 3.75)
        for x in (4, 17, 30):
            self.poly([(x, 30.5), (x + 7, 16.5), (x + 14, 16.5), (x + 7, 30.5)],
                      ("#FF9A21", "#F03B0D"))
        self.line([(5, 17), (43, 17)], "#FFF1BF", 1)

        self.new("scheduled")
        self.rect(4, 7, 35, 33, 4, ICE, 3.5)
        self.rect(4, 7, 35, 11, 3, RED)
        self.line([(5, 18), (38, 18)], INK, 1.75)
        for x in (12, 31):
            self.rect(x - 1.75, 3, 3.5, 9, 1, STEEL, 2.75)
        for x in (9, 17, 25):
            for y in (22, 30):
                self.rect(x, y, 5, 5, 1, SILVER)
        self.clock(33, 32, 12, GOLD)

        self.new("failover")
        self.line([(12, 16), (12, 8), (34, 8), (34, 13)], INK, 7)
        self.line([(12, 16), (12, 8), (34, 8), (34, 13)], "#33B9FF", 3.75)
        self.poly([(27, 12), (41, 12), (34, 20)], BLUE, 2.75)
        for x, y, status in [(4, 16, RED), (27, 22, GREEN)]:
            self.rect(x, y, 17, 42-y, 2.5, SILVER, 3.5)
            self.rect(x + 2, y + 2, 13, 40-y, 1, DARK)
            self.line([(x+5, y+6), (x+12, y+6)], "#B7CDDD", 2)
            self.disc(x+8.5, 34.5, 4.25, status)

    def person(self, x, y, scale, coat):
        # Keep the head and shoulders separate at small raster sizes.
        def point(u, v):
            return x + u*scale, y + v*scale

        self.curve(point(-16, 17), [point(-16, 8) + point(-10, 4) + point(-6, 4),
                                    point(-2, 8) + point(2, 8) + point(6, 4),
                                    point(10, 4) + point(16, 8) + point(16, 17),
                                    point(13, 22) + point(-13, 22) + point(-16, 17)],
                   coat, 3.25)
        self.disc(*point(0, -6), 8.75*scale, ICE, 3.25)
        self.line([point(-5, -8), point(-3, -11), point(0, -12)], WHITE, 2*scale)

    def people(self):
        self.new("operator")
        self.person(24, 23, 1, BLUE)
        self.line(arc(24, 18, 14, 14, 180, 360), INK, 5.75)
        self.line(arc(24, 18, 14, 14, 180, 360), "#A3C0D9", 2.25)
        for x in (7, 35):
            self.rect(x, 14, 6, 12, 2.5, GOLD, 3.25)
        self.line([(38, 24), (37, 29), (28, 32)], INK, 3.5)
        self.rect(22, 30, 9, 5, 2, DARK, 2.75)

        self.new("away")
        self.person(19, 21, .94, SILVER)
        self.clock(34, 33, 11.75, GOLD)

        self.new("shift-change")
        self.person(13, 15, .61, BLUE)
        self.person(35, 31, .61, TEAL)
        for flip in (False, True):
            def point(x, y):
                return (48 - x, 48 - y) if flip else (x, y)

            self.poly([point(x, y) for x, y in
                       [(22, 7), (33, 7), (33, 3), (43, 10), (33, 17), (33, 13), (22, 13)]],
                      GOLD, 3)

        self.new("staff-alert")
        self.person(19, 21, .94, ORANGE)
        self.alert(34, 33)

        self.new("team")
        self.person(12, 17, .56, TEAL)
        self.person(36, 17, .56, PURPLE)
        self.person(24, 28, .8, BLUE)

        self.new("visitor")
        self.line([(14, 4), (23, 18), (25, 18), (34, 4)], INK, 7)
        self.line([(14, 4), (23, 18), (25, 18), (34, 4)], "#8871EC", 4)
        self.rect(7, 14, 34, 30, 4, PURPLE, 3.5)
        self.rect(10, 20, 28, 21, 2, ICE)
        self.rect(19, 12, 10, 6, 2, STEEL, 2.75)
        self.disc(18, 27, 3.75, DARK)
        self.rect(12, 31.5, 12, 6.5, 3, BLUE)
        for y, x in [(26, 35), (31, 33), (36, 35)]:
            self.line([(27, y), (x, y)], "#56617D", 2)


def field_symbols(icon, iso_camera):
    sheet = Sheet(icon)
    sheet.automation()
    sheet.environment()
    sheet.security()
    sheet.biometrics(iso_camera)
    sheet.power()
    sheet.enterprise()
    sheet.people()
    return sheet.icons
