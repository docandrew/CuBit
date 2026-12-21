"""Development tools, services, builds and software trust in the CVIF catalog."""

from math import cos, radians, sin
from field_symbols import Sheet, arc, ORANGE, ICE, SILVER, BLACK, PAPER, PURPLE
from instruments import BLUE, GREEN, GOLD, RED, TEAL, STEEL, DARK, WHITE, INK

MINT = "#63FFE4"
SKY = "#5AD9FF"
SUN = "#FFCD37"
LIME = "#97FC5F"


class DeveloperSymbols(Sheet):
    def node(self, x, y, colors, r=5.5):
        self.disc(x, y, r, BLACK, 2)
        self.disc(x, y, r-1.25, colors)
        if r >= 5:
            self.disc(x-1, y-1.5, 1.15, PAPER)

    def check(self, x, y, s=1, ink=WHITE):
        self.line([(x-6*s, y), (x-2*s, y+4*s), (x+6*s, y-5*s)], ink, 3.25*s)

    def gear(self, x, y, r, color):
        for a in (0, 45, 90, 135):
            u, v = cos(radians(a))*r*.87, sin(radians(a))*r*.87
            self.line([(x-u, y-v), (x+u, y+v)], color, .34*r, .34*r+2.5)
        self.disc(x, y, r*.78, (color,), 2.5)
        self.disc(x, y, r*.4, BLACK)
        self.disc(x, y, r*.24, STEEL)

    def page(self, colors=ICE):
        self.poly([(8, 4), (29, 4), (40, 15), (40, 44), (8, 44)], colors, 3.5)
        self.poly([(28, 4), (40, 16), (28, 16)], DARK)
        self.poly([(30, 5), (39, 14), (30, 14)], PAPER)

    def folder(self, colors=GOLD):
        self.poly([(4, 40), (4, 8), (19, 8), (24, 13), (41, 13), (41, 40)], ORANGE, 3.5)
        self.rect(7, 15, 31, 19, 1.5, PAPER)
        self.poly([(4, 40), (8, 19), (45, 19), (41, 40)], colors, 3.25)
        self.line([(8, 18), (44, 18)], INK, 1.75)

    def git(self):
        self.new("git-repo")
        self.folder()
        self.line([(16, 35), (16, 24), (16, 31), (27, 31), (33, 25)], INK, 3)
        for x, y in ((16, 35), (16, 24), (33, 25)):
            self.node(x, y, RED, 3.75)

        self.new("branch")
        self.line([(13, 39), (13, 9)], "#408AF3", 5, 8)
        self.line([(13, 29), (25, 27), (35, 17), (35, 10)], "#0DD399", 5, 8)
        for x, y, color in ((13, 39, BLUE), (13, 9, BLUE), (35, 10, TEAL)):
            self.node(x, y, color, 7)

        self.new("commit")
        self.line([(5, 24), (43, 24)], "#5B7D9D", 6, 9)
        self.disc(24, 24, 14, ORANGE, 3.5)
        self.disc(24, 24, 9, BLACK)
        self.disc(24, 24, 7, ICE)

        self.new("merge")
        self.line([(10, 38), (10, 30), (24, 21), (38, 30), (38, 38)], INK, 8)
        self.line([(24, 21), (24, 10)], INK, 8)
        self.line([(10, 38), (10, 30), (24, 21)], "#448EF4", 5)
        self.line([(38, 38), (38, 30), (24, 21)], "#B27BF8", 5)
        self.line([(24, 21), (24, 10)], "#18D98F", 5)
        for x, y, color in ((10, 38, BLUE), (38, 38, PURPLE), (24, 10, GREEN)):
            self.node(x, y, color, 7)

        self.new("pull-request")
        self.line([(11, 10), (11, 38)], "#0DC276", 5, 8)
        self.line([(37, 38), (37, 16), (33, 11), (24, 11)], "#87A2BE", 5, 8)
        self.poly([(20, 11), (29, 3), (29, 19)], GOLD, 3)
        self.node(11, 10, GREEN, 6)
        self.node(11, 38, GREEN, 6)
        self.node(37, 38, STEEL, 6)

        self.new("tag")
        self.poly([(5, 6), (23, 6), (44, 27), (27, 44), (5, 22)], TEAL, 3.5)
        self.disc(14, 15, 5, BLACK)
        self.disc(14, 15, 2.75, ICE)
        self.line([(20, 29), (29, 20)], WHITE, 3.25)
        self.line([(26, 33), (33, 26)], WHITE, 2.5)

    def storage(self, camera):
        self.new("file-store")
        for y in (26, 16):
            self.rect(4, y, 39, 13, 2.5, SILVER, 3.5)
            self.rect(7, y+3, 32, 7, 1.5, DARK)
            self.disc(11, y+6.5, 2, GREEN)
        self.poly([(16, 32), (16, 8), (26, 8), (30, 12), (42, 12), (42, 32)], ORANGE, 3)
        self.poly([(16, 32), (19, 17), (45, 17), (42, 32)], GOLD, 3)
        self.line([(19, 17), (44, 17)], INK, 1.75)

        self.new("object-store")
        self.poly([(6, 16), (42, 16), (37, 40), (31, 43), (17, 43), (11, 40)], BLUE, 3.5)
        self.oval(24, 16, 18, 7, DARK, 3)
        self.case(camera(19, 20), 6.5, 12, 8, ORANGE, GOLD, ("#D66117", "#923923"))
        self.line(arc(24, 16, 18, 7, 0, 180), "#B6FBFF", 3.5, 5.5)
        self.line(arc(24, 22, 13, 12, 5, 175), INK, 4)
        self.line(arc(24, 22, 13, 12, 5, 175), "#CFDFEC", 1.75)

        self.new("block-store")
        p = camera(24, 35.5)
        for z in (0, 8, 16):
            a, b, c, d = [p(x, y, z+6) for x, y in ((-10, 10), (10, 10), (10, -10), (-10, -10))]
            self.poly([a, b, p(10, 10, z), p(-10, 10, z)], BLUE, 3)
            self.poly([b, c, p(10, -10, z), p(10, 10, z)], DARK, 3)
            self.poly([a, b, c, d], ICE, 3)
            self.line([a, b, c], INK, 1.5)
        for i in (-3.33, 3.33):
            self.line([p(-10, i, 22), p(10, i, 22)], "#397BA4", 1.6)
            self.line([p(i, -10, 22), p(i, 10, 22)], "#397BA4", 1.6)

        self.new("nas")
        p = camera(19, 36)
        self.case(p, 15, 11, 19, SILVER, STEEL, DARK)
        for x in (-9, 0, 9):
            self.line([p(x, 0, 14.5), p(x, 0, 4.5)], INK, 6)
            self.line([p(x, 0, 14.5), p(x, 0, 9)], "#728BA5", 3.25)
            self.disc(*p(x, 0, 5), 1.45, GREEN)

        self.new("snapshot")
        for x, y, color in ((4, 5, PURPLE), (9, 10, BLUE), (14, 15, TEAL)):
            self.rect(x, y, 30, 27, 2.5, color, 3.25)
            self.line([(x, y+24), (x, y), (x+28, y)], INK, 2)
        self.clock(29, 28.5, 10.25)

        self.new("cache")
        self.cylinder(21, 13, 16, 21, BLUE, ICE)
        for y in (17, 24):
            self.band(21, y, 16, 2, DARK)
        self.oval(21, 13, 6, 3.25, DARK)
        self.lightning(33, 29, 1.16)

    def globe(self, x, y, r):
        self.disc(x, y, r, BLUE, 3.25)
        for a in (0, 180):
            self.line(arc(x, y, r*.44, r*.89, a, a+180, 8), WHITE, 1.75)
        self.line([(x-r*.86, y), (x+r*.86, y)], WHITE, 2)

    def mail(self, x, y):
        self.rect(x-13, y-9, 26, 18, 2, ICE, 3)
        self.line([(x-12, y-7), (x, y+2), (x+12, y-7)], "#225892", 2.5)

    def rack_servers(self, camera):
        def rack(name, led):
            self.new(name)
            p = camera(16, 35)
            self.case(p, 13, 11, 20, DARK, STEEL, SILVER)
            for z in (15, 9, 3):
                self.line([p(-10, 0, z), p(9, 0, z)], "#7E96AD", 4)
                self.line([p(-5, 0, z), p(6, 0, z)], INK, 2.5)
                self.disc(*p(-10, 0, z), 1.7, (led,))

        rack("rack-web", SKY)
        self.globe(32, 31, 12.5)

        rack("rack-db", MINT)
        self.cylinder(33, 22, 11, 16, TEAL, ICE)
        for y in (26, 32):
            self.band(33, y, 11, 1.75, DARK)

        rack("rack-app", SUN)
        self.gear(32, 31, 12, SUN)

        rack("rack-mail", SKY)
        self.mail(31, 33)

        rack("rack-dns", LIME)
        self.line([(32, 21), (32, 30), (23, 30), (23, 39), (23, 30), (41, 30),
                   (41, 39)], INK, 6)
        self.line([(32, 21), (32, 30), (23, 30), (23, 39), (23, 30), (41, 30),
                   (41, 39)], "#DCEBF8", 2.5)
        for x, y in ((32, 21), (23, 39), (41, 39)):
            self.rect(x-4, y-4, 8, 8, 1.25, GREEN, 3)

        rack("rack-proxy", MINT)
        self.poly([(18, 21), (34, 21), (34, 16), (45, 24), (34, 32),
                   (34, 27), (18, 27)], TEAL, 3)
        self.poly([(44, 34), (28, 34), (28, 29), (17, 37), (28, 45),
                   (28, 40), (44, 40)], GOLD, 3)

        rack("rack-lb", MINT)
        for y, color, glow in ((19, TEAL, MINT), (39, GOLD, SUN), (29, BLUE, SKY)):
            path = [(24, 29), (28, 29), (32, y), (38, y)]
            self.line(path, INK, 5.75)
            self.line(path, glow, 3.1)
            head = [(37, y-4), (44.5, y), (37, y+4)]
            self.line(head + [head[0]], INK, 2.6)
            self.poly(head, color)
        self.node(22, 29, PURPLE, 5)

    def server_slot(self, x, y, w, glow):
        self.rect(x, y, w, 9, 2, DARK, 3.25)
        self.line([(x+3, y+4.5), (x+w-10, y+4.5)], "#8AABCA", 2.5)
        self.disc(x+w-5, y+4.5, 1.9, (glow,))

    def servers(self, camera):
        self.new("web-server")
        self.poly([(5, 34), (11, 26), (37, 26), (43, 34)], SILVER, 3)
        self.disc(24, 19, 15.5, BLUE, 3.5)
        for start in (0, 180):
            self.line(arc(24, 19, 7, 15, start, start+180, 10), WHITE, 1.8)
        for y in (13, 24):
            self.line([(11, y), (24, y+1), (37, y)], WHITE, 2)
        self.server_slot(5, 34, 38, LIME)

        self.new("db-server")
        self.cylinder(24, 12, 16.5, 22, TEAL, ICE)
        self.oval(24, 12, 13.5, 7.5, ("#98FFEA", "#25CEAB"))
        for y in (12, 20, 28):
            self.band(24, y, 16.5, 2.25, DARK)
            self.disc(13, y+11, 1.5, (LIME,))
            self.line([(19, y+12.75), (26, y+13)], "#075669", 2.25)

        self.new("app-server")
        p = camera(15.5, 37)
        self.case(p, 9, 11, 22, DARK, STEEL, SILVER)
        for h in (17, 11, 5):
            self.line([p(-6, 0, h), p(6, 0, h)], "#829BB5", 3.5)
            self.disc(*p(-5, 0, h), 1.45, (LIME,))
        self.disc(31, 28, 11.5, BLACK)
        self.gear(31, 28, 13, SUN)

        self.new("mail-server")
        self.poly([(4, 31), (10, 17), (38, 17), (44, 31), (44, 40), (4, 40)], BLUE, 3.25)
        self.rect(8, 5, 32, 24, 2, ICE, 3.25)
        self.line([(9, 6), (24, 17), (39, 6)], "#255787", 2.6)
        self.line([(9, 25), (19, 16)], "#7099BD", 1.75)
        self.line([(39, 25), (29, 16)], "#7099BD", 1.75)
        self.poly([(4, 26), (15, 26), (18, 30), (30, 30), (33, 26), (44, 26), (44, 38), (4, 38)], BLUE, 3.5)
        self.line([(5, 26), (15, 26), (18, 30), (30, 30), (33, 26), (43, 26)], INK, 2)
        self.server_slot(4, 34, 40, SKY)

        self.new("dns-server")
        self.line([(24, 17), (24, 25), (12, 25), (12, 34), (12, 25), (36, 25), (36, 34)], INK, 6)
        self.line([(24, 17), (24, 25), (12, 25), (12, 34), (12, 25), (36, 25), (36, 34)], "#92AAC2", 2.75)
        self.globe(24, 12, 9.5)
        for x in (3, 27):
            self.rect(x, 31, 18, 12, 2, STEEL, 3.25)
            self.rect(x+1, 34, 16, 8, 1.5, DARK)
            self.line([(x+4, 38), (x+8, 38)], "#91B1D5", 2.25)
            self.disc(x+13, 38, 1.7, (LIME,))

        self.new("proxy")
        self.server_slot(11, 19.5, 26, LIME)
        self.poly([(4, 22), (4, 15), (8, 10), (14, 8), (30, 8), (30, 3), (44, 12), (30, 21),
                   (30, 16), (14, 16), (10, 18), (8, 22)], TEAL, 3)
        self.poly([(44, 26), (44, 33), (40, 38), (34, 40), (18, 40), (18, 45), (4, 36), (18, 27),
                   (18, 32), (34, 32), (38, 30), (40, 26)], GOLD, 3)

    def tls_label(self):
        """Outline TLS on the lock at design size, independent of system fonts."""
        def p(x, y):
            return 11.75 + (x-24)*.403, 38.125 + (y-24)*.445

        self.poly([p(x, y) for x, y in [(3, 12), (17, 12), (17, 17), (12.5, 17),
                                        (12.5, 36), (7.5, 36), (7.5, 17), (3, 17)]], BLACK)
        self.poly([p(x, y) for x, y in [(19, 12), (24, 12), (24, 31),
                                        (30, 31), (30, 36), (19, 36)]], BLACK)
        # The S has square ends and open counters so it reads at button size.
        strokes = [
            (38.5, 12), (34.25, 12, 31.25, 14.5, 31.25, 19),
            (31.25, 23.5, 33.5, 25, 37.5, 26.25),
            (39.5, 26.875, 40.25, 27.5, 40.25, 29),
            (40.25, 30.5, 39.5, 31.25, 37.25, 31.25),
            (32, 31.25), (32, 36), (37.25, 36),
            (42.25, 36, 45, 33.625, 45, 29),
            (45, 24.25, 42.75, 22.75, 38.875, 21.5),
            (36.875, 20.875, 36.125, 20.375, 36.125, 19),
            (36.125, 17.5, 37, 16.75, 38.5, 16.75), (44.25, 16.75), (44.25, 12),
        ]
        segments = []
        for stroke in strokes:
            x, y = p(*stroke[-2:])
            if len(stroke) == 2:
                segments.append(dict(kind="Line_To", x=x, y=y))
            else:
                a, b = p(*stroke[:2])
                c, d = p(*stroke[2:4])
                segments.append(dict(kind="Cubic_To", cx1=a, cy1=b, cx2=c, cy2=d, x=x, y=y))
        self.art.bezier_fill(*p(44.25, 12), segments, INK, silhouette=False, sil_w=0)

    def traffic(self):
        self.new("tls-term")
        self.rect(22, 4, 4, 40, .5, ("#ADB3BB",), 3)
        shackle = [(6.25, 32), *arc(11.75, 17, 5.5, 6.5, 180, 360, 10), (17.25, 32)]
        self.line(shackle, INK, 6.25)
        self.line(shackle, "#DDEBF5", 3)
        self.rect(.5, 29.75, 22.5, 16.75, 4, BLACK)
        self.rect(2, 31.25, 19.5, 13.75, 2.5, GOLD, 3)
        self.tls_label()
        for x, colors in ((2, ("#99FF65", "#04B755")), (26, ("#FFC156", "#FA5B08"))):
            elbow = x + 11.75
            points = [(x, 20.5), (elbow, 20.5), (elbow, 16.5), (x+20, 24),
                      (elbow, 31.5), (elbow, 27.5), (x, 27.5)]
            self.line(points + [points[0]], INK, 3)
            self.poly(points, colors)

        # A single ingress splits into three candidate routes.
        self.new("load-balance")
        self.line([(11, 24), (17, 24), (23, 9), (34, 9)], MINT, 4.5, 7.5)
        self.line([(11, 24), (17, 24), (23, 39), (34, 39)], SUN, 4.5, 7.5)
        self.line([(11, 24), (34, 24)], SKY, 4.5, 7.5)
        for y, color in ((9, TEAL), (24, BLUE), (39, GOLD)):
            self.poly([(33, y-6), (44, y), (33, y+6)], color, 3)
        self.node(10, 24, PURPLE, 7)

    def key(self, x, y, scale, color=GOLD):
        def p(a, b):
            return x+a*scale, y+b*scale

        self.poly([p(a, b) for a, b in ((-3, 1), (-17, 15), (-17, 21), (-10, 21),
                                       (-10, 17), (-5, 17), (-5, 13), (4, 5))], color, 3)
        self.disc(x, y, 9*scale, color, 3)
        self.disc(*p(2, -2), 3.5*scale, BLACK)

    def shield(self, x, y, s, colors):
        def p(u, v):
            return x+u*s, y+v*s

        self.curve(p(0, -14), [p(5, -10)+p(10, -10)+p(13, -10),
                                p(13, 3)+p(12, 9)+p(0, 15),
                                p(-12, 9)+p(-13, 3)+p(-13, -10),
                                p(-10, -10)+p(-5, -10)+p(0, -14)], colors, 3.25)

    def lock(self, x, y, color):
        self.line([(x-6, y), *arc(x, y-7, 6, 7, 180, 360, 8), (x+6, y)], INK, 6.75)
        self.line([(x-6, y), *arc(x, y-7, 6, 7, 180, 360, 8), (x+6, y)], "#DCEBF8", 3)
        self.rect(x-10, y-3, 20, 15, 3, color, 3)
        self.disc(x, y+3, 2.75, BLACK)
        self.line([(x, y+3), (x, y+8)], INK, 2.5)

    def identity(self):
        self.new("ssh")
        self.rect(4, 6, 38, 31, 4, DARK, 3.5)
        self.rect(5, 7, 36, 5.5, 2, SILVER)
        self.line([(10, 17), (16, 22), (10, 27)], MINT, 3.25)
        self.line([(18, 28), (23, 28)], WHITE, 2.75)
        self.key(36, 24, .94)

        self.new("authn")
        self.person(19, 22, 1, BLUE)
        self.disc(33, 32, 11.5, GREEN, 3.25)
        self.check(33, 32, 1.08)

        self.new("authz")
        self.shield(22, 23, 1.36, PURPLE)
        self.key(34, 21, 1.1)

        self.new("mfa")
        self.rect(6, 4, 24, 40, 4, DARK, 3)
        self.rect(9, 9, 18, 28, 1, BLUE)
        self.disc(18, 40, 1.65, PAPER)
        for x in (13, 18, 23):
            self.disc(x, 16, 1.65, PAPER)
        self.lock(34, 31, GOLD)

        self.new("token")
        self.rect(16, 4, 16, 13, 1, STEEL, 3.5)
        for x in (19, 26):
            self.rect(x, 7, 3, 5, .5, BLACK)
        self.rect(10, 14, 28, 30, 6, DARK, 3.5)
        self.disc(24, 26, 8, GOLD)
        self.disc(24, 26, 5.5, BLACK)
        self.disc(24, 26, 3.5, GOLD)
        self.rect(19, 38, 10, 3, 1.5, ICE)

        self.new("policy")
        self.page()
        for y in (13, 24, 35):
            if y == 24:
                for s in (-1, 1):
                    self.line([(14, y-3*s), (20, y+3*s)], "#D8143A", 2.75)
            else:
                self.check(17, y, .66, "#00905D")
            self.line([(24, y), (25 if y == 13 else 35, y)], INK, 2.75)

    def observability(self):
        self.new("metrics")
        self.rect(4, 6, 40, 35, 4, DARK, 3.5)
        for x, h, color in ((9, 11, BLUE), (17, 20, TEAL), (25, 15, GOLD), (33, 26, RED)):
            self.rect(x, 37-h, 6, h, 1, color)

        self.new("log-stream")
        self.rect(4, 6, 35, 35, 3, DARK, 3.5)
        for y, length, color in ((12, 15, MINT), (19, 11, SUN), (26, 16, SKY), (33, 9, LIME)):
            self.disc(10, y, 1.75, (color,))
            self.line([(16, y), (16+length, y)], WHITE, 2.25)
        self.poly([(31, 21), (39, 21), (39, 32), (45, 32), (35, 44),
                   (25, 32), (31, 32)], TEAL, 3)

        self.new("spans")
        self.line([(8, 9), (8, 29), (16, 29), (16, 39), (27, 39)], "#809CB7", 3, 5)
        self.line([(8, 19), (15, 19)], "#809CB7", 3, 5)
        for x, y, w, color in ((4, 6, 40, BLUE), (14, 16, 17, TEAL),
                               (14, 26, 28, PURPLE), (25, 36, 14, GOLD)):
            self.rect(x, y, w, 6, 2, color, 3)

        self.new("latency")
        self.rect(18, 3, 12, 7, 2, SILVER, 3)
        self.line([(35, 15), (40, 10)], INK, 6)
        self.disc(24, 26, 18, ICE, 3.5)
        self.line(arc(24, 26, 13.5, 13.5, 270, 355, 8), "#FF672B", 4.25)
        for point in arc(24, 26, 13, 13, 90, 225, 3):
            self.disc(*point, 1.65, DARK)
        self.line([(24, 26), (32, 18)], INK, 3)
        self.disc(24, 26, 3.5, RED)

        self.new("throughput")
        for y, x, color in ((11, 5, TEAL), (24, 13, BLUE), (37, 8, PURPLE)):
            self.poly([(x, y-3), (34, y-3), (34, y-7), (44, y), (34, y+7),
                       (34, y+3), (x, y+3)], color, 3)

        self.new("uptime")
        self.clock(21, 25, 17, STEEL)
        self.line(arc(21, 25, 13, 13, 120, 265, 10), "#008967", 3)
        self.poly([(29, 41), (29, 23), (23, 23), (34, 10), (45, 23),
                   (39, 23), (39, 41)], GREEN, 3)

    def cube(self, camera, x, y, r, front=BLUE, top=ICE, side=DARK):
        # Place the projected center at (x, y), with all three axes equally scaled.
        self.case(camera(x-.866*r, y+1.5*r), r, 2*r, 2*r, front, top, side)

    def brackets(self, x, y, s, ink):
        for sign in (-1, 1):
            self.line([(x+sign*s*6, y-s*6), (x+sign*s*12, y), (x+sign*s*6, y+s*6)],
                      ink, 3.25*s)
        self.line([(x+2*s, y-9*s), (x-2*s, y+9*s)], ink, 2.75*s)

    def pipeline(self, camera):
        self.new("pipeline")
        self.line([(8, 10), (32, 10), (39, 17), (39, 24), (12, 24), (8, 28),
                   (8, 34), (12, 38), (32, 38)], "#8DA8C4", 4.5, 7.5)
        for x, y, color in ((9, 10, GREEN), (32, 10, BLUE), (22, 24, PURPLE)):
            self.node(x, y, color, 6)
        self.poly([(30, 30), (44, 38), (30, 45)], GOLD, 3)

        self.new("runner")
        self.rect(5, 7, 38, 31, 4, SILVER, 3.5)
        self.rect(8, 10, 32, 22, 2, DARK)
        self.poly([(19, 13), (32, 21), (19, 29)], GREEN)
        self.line([(13, 42), (35, 42)], "#8CA4B8", 3, 6)
        self.disc(37, 35, 1.6, GREEN)

        self.new("source")
        self.page()
        self.brackets(24, 27, 1, "#175B92")

        self.new("compile")
        self.poly([(4, 5), (44, 5), (44, 11), (29, 26), (29, 32), (19, 32),
                   (19, 26), (4, 11)], BLUE, 3.5)
        self.line([(6, 8), (42, 8)], "#B3F4FF", 2)
        self.brackets(24, 15, .7, WHITE)
        self.cube(camera, 24, 36.5, 3.75, ORANGE, GOLD, ("#B04927",))

        self.new("object-file")
        self.page()
        self.cube(camera, 24, 28, 6.75, ORANGE, GOLD, ("#C25726", "#843827"))

        self.new("build")
        self.cube(camera, 19, 29, 8, BLUE, ICE, ("#3E79B7", "#163765"))
        self.line([(36, 11), (16, 34)], INK, 8.25)
        self.line([(36, 11), (16, 34)], "#FCA025", 4.75)
        self.poly([(19, 8), (24, 3), (34, 5), (44, 14), (37, 22), (29, 14),
                   (28, 10)], STEEL, 3.25)
        self.line([(36, 19), (41, 14)], "#576F89", 2.75)

    def linking(self, camera):
        self.new("dependencies")
        self.line([(24, 13), (24, 24), (9, 24), (9, 34), (9, 24), (39, 24),
                   (39, 34)], "#87ABC9", 4, 7)
        self.line([(24, 24), (24, 34)], "#87ABC9", 4, 7)
        self.cube(camera, 24, 12, 4.8, PURPLE, ("#E7DBFF",), ("#6125A8",))
        for x in (9, 24, 39):
            self.cube(camera, x, 37, 3.7)

        self.new("static-lib")
        for x, color in ((5, BLUE), (18, TEAL), (31, PURPLE)):
            self.rect(x, 6, 11, 36, 2, color, 3)
            for y in (11, 34):
                self.line([(x+1.5, y), (x+9.5, y)], WHITE, 2.25)
            self.rect(x+3, 17, 5, 11, 1, DARK)
        self.line([(4, 42), (44, 42)], "#55718C", 2.5, 5)

        self.new("shared-lib")
        self.rect(6, 6, 24, 36, 3, PURPLE, 3.25)
        self.rect(10, 6, 3, 36, 0, ("#522895",))
        self.rect(15, 11, 12, 5, 1, ICE)
        self.line([(38, 12), (21, 26), (38, 38)], INK, 6.25)
        self.line([(38, 12), (21, 26), (38, 38)], WHITE, 3)
        for x, y in ((38, 12), (21, 26), (38, 38)):
            self.node(x, y, TEAL, 6)

        self.new("link")
        for x, y, color in ((16, 32, "#2198EB"), (32, 16, "#FFB01F")):
            def p(u, v):
                return x+.707*(u+v), y+.707*(v-u)

            loop = [p(u, v) for u, v in
                    arc(4.5, 0, 7.5, 7.5, -90, 90, 6) + arc(-4.5, 0, 7.5, 7.5, 90, 270, 6)]
            self.line(loop+[loop[0]], INK, 8)
            self.line(loop+[loop[0]], color, 4.5)
        self.line([(18, 30), (30, 18)], INK, 7)
        self.line([(18, 30), (30, 18)], "#DAEEFF", 3.5)

        self.new("executable")
        self.page(DARK)
        self.poly([(17, 16), (34, 26), (17, 37)], GREEN, 2.5)

        self.new("package")
        self.cube(camera, 24, 24, 10, ("#FEC568", "#C0672C"), GOLD, ("#D18743", "#8A4025"))
        p = camera(24, 34)
        self.poly([p(-10, -2, 20), p(-10, 2, 20), p(10, 2, 20), p(10, -2, 20)], ICE)
        self.poly([p(10, -2, 20), p(10, 2, 20), p(10, 2, 12), p(10, -2, 12)], STEEL)
        self.poly([p(-6, 10, 15), p(4, 10, 15), p(4, 10, 8), p(-6, 10, 8)], PAPER)
        self.line([p(-4, 10, 12), p(2, 10, 12)], INK, 1.75)

    def lens(self, x, y, r, color=BLUE):
        self.line([(x+r*.65, y+r*.65), (x+r*1.7, y+r*1.7)], INK, 8)
        self.line([(x+r*.65, y+r*.65), (x+r*1.7, y+r*1.7)], "#6392BA", 4.5)
        self.disc(x, y, r+1.5, BLACK)
        self.disc(x, y, r, color)

    def analysis(self):
        self.new("lint")
        self.page()
        for y, w in ((11, 10), (17, 16), (23, 8), (35, 6)):
            self.line([(13, y), (13+w, y)], "#45657E", 2.5)
        self.line([(12, 29), (15, 26), (18, 29), (21, 26), (24, 29)], "#D61242", 2.5)
        self.lens(28, 28, 9)
        self.line([(28, 23), (28, 28)], WHITE, 3)
        self.disc(28, 33, 1.65, PAPER)

        self.new("unit-test")
        self.poly([(16, 5), (32, 5), (31, 19), (44, 39), (41, 43), (7, 43),
                   (4, 39), (17, 19)], ICE, 3.5)
        self.rect(13, 4, 22, 5, 2, STEEL, 3)
        self.poly([(16, 25), (32, 25), (41, 40), (7, 40)], TEAL)
        for x, y, r in ((22, 17, 2.75), (28, 22, 1.65), (16, 35, 1.75), (30, 31, 2.5)):
            self.disc(x, y, r, BLUE if y < 25 else PAPER)

        self.new("coverage")
        self.disc(24, 24, 19.5, DARK, 3)
        for start, end, color in ((-87, 85, GREEN), (92, 177, TEAL), (184, 263, SILVER)):
            self.poly([(24, 24)]+arc(24, 24, 18.5, 18.5, start, end, 13), color)
        self.disc(24, 24, 10.25, DARK)
        self.check(24, 24)

        self.new("debug")
        for s in (-1, 1):
            for y, dy in ((20, -5), (27, 0), (34, 5)):
                self.line([(24+s*9, y), (24+s*15, y), (24+s*19, y+dy)], INK, 3.5)
            self.line([(24+s*3, 11), (24+s*8, 5)], INK, 3.5)
        self.disc(24, 14, 8.5, DARK, 3)
        self.rect(12, 16, 24, 27, 11.5, RED, 3)
        self.line([(24, 18), (24, 42)], INK, 2.5)
        for x in (18, 30):
            for y in (24, 33):
                self.disc(x, y, 2.25, BLACK)

        self.new("gnatprove")
        self.shield(24, 23, 1.43, ("#60DAFF", "#2846CF"))
        # A proof turnstile followed by the conclusion mark.
        self.line([(14, 14), (14, 30)], WHITE, 3.25)
        self.line([(14, 22), (20, 22)], WHITE, 3.25)
        self.line([(25.5, 23), (29, 27), (36, 17)], LIME, 3.75)

        self.new("proof-goal")
        for r, color in ((19.5, RED), (15, PAPER), (10.5, RED), (6, PAPER), (2.75, RED)):
            self.disc(23, 25, r, color, 3.25 if r > 19 else 0)
        self.line([(23, 25), (40, 8)], INK, 5)
        self.line([(23, 25), (40, 8)], "#6BEBFF", 2.5)
        self.poly([(34, 14), (34, 9), (40, 3), (40, 9), (45, 9), (39, 15)], BLUE, 2.5)

    def seal(self, x, y, color):
        for s in (-1, 1):
            self.poly([(x, y+3), (x+s*7, y+3), (x+s*10, y+14),
                       (x+s*5, y+12), (x+s*2, y+16)], RED, 2.5)
        self.disc(x, y, 9, color, 3)
        self.disc(x, y, 5.75, ("#AD4B12",))
        self.disc(x, y, 4, GOLD)

    def pki(self):
        self.new("ca")
        self.poly([(4, 15), (24, 4), (44, 15), (44, 18), (4, 18)], BLUE, 3.25)
        for x in (8, 18, 28, 38):
            self.rect(x-2, 18, 5, 20, .75, STEEL, 2.5)
        self.rect(4, 37, 40, 6, 1.5, SILVER, 3)
        self.key(32, 24, .95)

        def document(name):
            self.new(name)
            self.rect(5, 6, 38, 30, 2.5, GOLD, 3.5)
            self.rect(8, 9, 32, 24, 1, ICE)
            self.line([(13, 14), (35, 14)], INK, 3)
            for y in (21, 27):
                self.line([(13, y), (19, y)], "#4F799F", 2.5)

        document("certificate")
        self.seal(32, 28, GOLD)

        self.new("cert-chain")
        self.line([(11, 15), (11, 24), (22, 24), (22, 37), (32, 37)], INK, 6)
        self.line([(11, 15), (11, 24), (22, 24), (22, 37), (32, 37)], "#8CA3BD", 3)
        for x, y, color in ((4, 4, GOLD), (16, 17, BLUE), (27, 30, TEAL)):
            self.rect(x, y, 17, 13, 1.5, color, 3)
            self.line([(x+3, y+4), (x+13, y+4)], WHITE, 2)
            self.disc(x+12, y+10, 3.25, RED, 1.75)

        self.new("public-key")
        self.globe(19, 20, 15)
        self.key(34, 21, 1.07)

        self.new("private-key")
        self.lock(17, 21, PURPLE)
        self.key(34, 21, 1.07)

        document("revoke")
        self.disc(32, 32, 12, RED, 3.25)
        self.line([(26, 32), (38, 32)], WHITE, 4.25)

    def hash_mark(self, x, y, r, color):
        for s in (-1, 1):
            self.line([(x+s*r*.37+r*.18, y-r), (x+s*r*.37-r*.18, y+r)], color, r*.29)
            self.line([(x-r, y+s*r*.37), (x+r, y+s*r*.37)], color, r*.29)

    def release(self, camera):
        self.new("checksum")
        self.page()
        self.hash_mark(24, 27, 10.5, "#205B94")

        self.new("sign")
        self.line([(5, 39), (13, 26), (10, 42), (20, 35), (18, 41), (33, 39)], "#346CE1", 3, 4.75)
        self.poly([(17, 32), (21, 19), (30, 10), (39, 19), (30, 28)], GOLD, 3.25)
        self.line([(18, 31), (24, 25)], INK, 2.25)
        self.disc(25, 24, 2.5, BLACK)
        self.poly([(24, 15), (35, 4), (40, 5), (44, 10), (33, 24)], DARK, 3.25)
        self.line([(26, 14), (34, 21)], SUN, 3.25)
        self.line([(30, 12), (36, 6)], "#87BBDD", 2)

        self.new("signature")
        self.page()
        for y, w in ((11, 10), (17, 10), (23, 15)):
            self.line([(13, y), (13+w, y)], "#4E7190", 2.5)
        self.line([(12, 36), (18, 28), (16, 38), (23, 33), (23, 37), (27, 35)], "#195CD3", 2)
        self.seal(34, 28, GOLD)

        self.new("integrity")
        self.shield(23, 23, 1.38, TEAL)
        self.hash_mark(20, 21, 9, WHITE)
        self.disc(34, 34, 10.25, DARK, 3)
        self.check(34, 34, .95, LIME)

        self.new("publish")
        self.cube(camera, 24, 30, 7.25, ORANGE, GOLD, ("#9B461F",))
        self.poly([(18, 29), (18, 16), (10, 16), (24, 3), (38, 16), (30, 16),
                   (30, 29)], GREEN, 3.25)
        for x in (5, 43):
            self.line([(x, 24), (x, 34)], SKY, 3, 5)

        self.new("rollback")
        self.line(arc(23, 25, 17, 17, -110, 135), INK, 9)
        self.line(arc(23, 25, 17, 17, -110, 135), "#FFAB25", 5.75)
        self.poly([(5, 11), (19, 3), (19, 20)], GOLD, 3.25)
        self.cube(camera, 23, 26, 4.8)


def dev_symbols(icon, camera):
    sheet = DeveloperSymbols(icon)
    sheet.git()
    sheet.storage(camera)
    sheet.rack_servers(camera)
    sheet.servers(camera)
    sheet.traffic()
    sheet.identity()
    sheet.observability()
    sheet.pipeline(camera)
    sheet.linking(camera)
    sheet.analysis()
    sheet.pki()
    sheet.release(camera)
    return sheet.icons
