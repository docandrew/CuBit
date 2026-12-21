"""Power and facility equipment for the shared CuBit icon catalog."""

from math import cos, radians, sin
from field_symbols import Sheet, ICE, SILVER, BLACK, PAPER, ORANGE, arc
from instruments import DARK, BLUE, STEEL, GOLD, GREEN, RED, TEAL, INK, WHITE

SKY = "#54D8FF"
MINT = "#63FFE4"
LIME = "#9CFF60"


class Facilities(Sheet):
    def electrical(self):
        self.new("utility-grid")
        for x, y in ((11, 11), (37, 11), (6, 21), (42, 21)):
            self.line([(x, y), (x, y+6)], INK, 4.75)
            self.line([(x, y+1), (x, y+5)], MINT, 2.5)
        for sign in (-1, 1):
            self.line([(24+12*sign, 43), (24+6*sign, 23), (24+3*sign, 10),
                       (24, 4)], INK, 5)
            self.line([(24+12*sign, 43), (24+6*sign, 23), (24+3*sign, 10),
                       (24, 4)], "#859FBA", 2.1)
        self.line([(13, 41), (30, 24), (18, 13), (30, 13),
                   (18, 24), (35, 41)], "#354E68", 2.8)
        for y, w in ((11, 15), (21, 20)):
            self.line([(24-w, y), (24+w, y)], "#93B6D4", 2.75, 5.75)
        for x in (12, 36):
            self.line([(x-3, 43), (x+3, 43)], INK, 3.5)
        self.power_mark(25, 31, .84)

        self.new("power-meter")
        self.rect(13, 4, 22, 40, 3, SILVER, 3.25)
        self.disc(24, 24, 19, STEEL, 3.5)
        self.disc(24, 24, 16, DARK)
        self.disc(24, 24, 13.75, ICE)
        self.rect(12, 15, 24, 14, 2, BLACK)
        self.rect(13.5, 16.5, 21, 11, 1, GREEN)
        self.line([(21.5, 25.5), (21.5, 19), (16.5, 23.5), (23, 23.5)], INK, 1.75)
        self.line([(26, 19), (31, 19), (31, 22), (26, 23), (26, 25.5), (31, 25.5)], INK, 1.75)
        self.line([(19, 32.5), (25, 32.5)], INK, 2.5)
        self.disc(29.5, 32.5, 1.85, RED)

        self.new("switchgear")
        p = self.chassis(30, 12, 19.5, ICE, SILVER, STEEL)

        def f(x, z):
            return p(x, 6, z)

        self.line([f(0, 0), f(0, 19.5)], INK, 1.8)
        for x in (-7.5, 7.5):
            self.poly([f(x+u, z) for u, z in ((-5.5, 11), (5.5, 11), (5.5, 17.5), (-5.5, 17.5))], DARK)
            for u, c in ((-2.5, LIME), (2.5, "#FF563C")):
                self.disc(*f(x+u, 14.25), 1.45, (c,))
            self.line([f(x+4, 4), f(x+4, 8)], INK, 1.7)
            for z in (4, 7):
                self.line([f(x-5, z), f(x+.5, z)], "#4A627C", 1.6)
        self.power_mark(37, 26, .85)

        self.new("ats")
        self.rect(6, 6, 36, 36, 5, STEEL, 3.5)
        self.rect(9, 9, 30, 30, 3, DARK)
        self.line([(14, 5), (14, 15), (24, 31), (24, 43)], INK, 7)
        self.line([(14, 4), (14, 15), (24, 31)], SKY, 3.5)
        self.line([(34, 5), (34, 15)], INK, 7)
        self.line([(34, 5), (34, 15)], "#FFAD27", 3.5)
        self.line([(24, 31), (24, 43)], MINT, 3.5)
        for x, y, colors in ((14, 15, BLUE), (34, 15, GOLD), (24, 31, TEAL)):
            self.disc(x, y, 6.5, BLACK)
            self.disc(x, y, 4.75, colors)
            self.disc(x-1, y-1, 1.5, PAPER)

        self.new("panelboard")
        # The front faces down-left like the switchgear. Leave space on the
        # left for the hinged door, which rotates about the vertical axis.
        p = self.camera(28.75, 37.375)
        self.case(p, 11.25, 7.5, 24.5, DARK, ICE, SILVER)
        self.line([p(-11.25, 0, 24.5), p(11.25, 0, 24.5),
                   p(11.25, -7.5, 24.5)], INK, 1.65)
        self.line([p(11.25, 0, 24.5), p(11.25, 0, 0)], INK, 1.65)

        def plate(x, z, width, height, color):
            self.poly([p(x+u, 0, z+v) for u, v in
                       ((0, 0), (width, 0), (width, height), (0, height))], color)

        plate(-8.75, 18, 17.5, 4, RED)
        for z in (2.25, 7.5, 12.75):
            for x in (-8.75, 1):
                plate(x, z, 7.75, 3.5, ICE)
                plate(x if x < 0 else x+4.75, z, 3, 3.5, BLUE)

        def door(u, z):
            # Direction cosines for the leaf opened through 82 degrees.
            return p(-11.25 + .13917*u, .99027*u, z)

        self.poly([door(0, 0), door(22, 0), door(22, 24.5), door(0, 24.5)], STEEL, 3.25)
        self.line([door(0, 0), door(0, 24.5)], INK, 1.75)
        self.line([door(17.5, 9.5), door(17.5, 15.5)], INK, 2.25)

        self.new("breaker")
        p = self.chassis(16, 19, 23, PAPER, SILVER, STEEL)

        def face(x, z):
            return p(x, 9.5, z)

        for z in (3.25, 19.75):
            self.disc(*face(0, z), 2.5, DARK)
            self.line([face(-1.25, z-1.25), face(1.25, z+1.25)], WHITE, 1.1)
        self.poly([face(x, z) for x, z in ((-7, 6.75), (7, 6.75), (7, 16.5), (-7, 16.5))], DARK)
        self.line([face(-4, 14), face(4, 14)], LIME, 1.75)
        self.poly([p(x, y, 12) for x, y in ((-5.5, 9.5), (5.5, 9.5),
                                              (5.5, 15), (-5.5, 15))], GOLD, 2.5)
        self.poly([p(x, 15, z) for x, z in ((-5.5, 8), (5.5, 8),
                                             (5.5, 12), (-5.5, 12))], ORANGE, 2.75)
        for y in (-5, -1, 3):
            self.line([p(8, y, 5), p(8, y, 17)], "#4C6683", 1.75)
        self.oval(*p(0, 0, 23), 4, 2.25, DARK)

    def rotor(self, plane, r, colors):
        """Rotor and shroud projected on the same plane as the enclosure."""
        def disc(radius, fill):
            self.poly([plane(x, y) for x, y in arc(0, 0, radius, radius, 0, 360, 16)[:-1]], fill)

        disc(r, BLACK)
        for angle in (0, 90, 180, 270):
            a = radians(angle)

            def blade(x, y):
                return plane(r*(x*cos(a)-y*sin(a)), r*(x*sin(a)+y*cos(a)))

            self.curve(blade(0, 0), [blade(-.74, -.1)+blade(-.74, -.7)+blade(-.1, -.82),
                                     blade(.38, -.87)+blade(.08, -.52)+blade(0, 0)], colors)
        disc(r*.24, PAPER)

    def pipe(self, path, color, width=3.5):
        self.line(path, INK, width+3)
        self.line(path, color, width)

    def flake(self, x, y, r):
        paths = []
        for angle in range(30, 390, 60):
            a = radians(angle)
            def p(u, v):
                return x+r*(u*cos(a)-v*sin(a)), y+r*(u*sin(a)+v*cos(a))

            paths.append([(x, y), p(1, 0)])
            paths.append([p(.68, -.2), p(.86, 0), p(.68, .2)])
        for color, width in ((INK, 4.2), (SKY, 2.1)):
            for path in paths:
                self.line(path, color, width)

    def plant(self):
        self.new("chiller")
        p = self.chassis(30, 16, 13, ICE, SILVER, DARK)
        for x in (-7.25, 7.25):
            self.rotor(lambda u, v: p(x+u, v, 13), 6.7, BLUE)
            for z in (3, 6.5, 10):
                self.line([p(x-5, 8, z), p(x+5, 8, z)], "#8DAAC3", 1.85)
        for y, color in ((-3, "#FF6947"), (3, SKY)):
            self.line([p(15, y, 4), p(15, y, 8)], INK, 5)
            self.line([p(15, y, 4), p(15, y, 8)], color, 2.5)

        self.new("cool-tower")
        self.rect(9, 32, 30, 10, 1.5, DARK, 3)
        for x in (13, 20, 27, 34):
            self.rect(x, 34, 2.5, 6, 1, BLUE)
        self.curve((12, 10), [(15, 19, 13, 26, 6, 34),
                               (12, 38, 36, 38, 42, 34),
                               (35, 26, 33, 19, 36, 10)], STEEL, 3.5)
        self.curve((15, 11), [(17, 21, 16, 26, 11, 34),
                               (16, 35, 18, 35, 20, 35),
                               (21, 24, 20, 19, 20, 11)], ICE)
        self.oval(24, 10, 12, 5.75, ICE, 3.25)
        self.oval(24, 10, 9, 3.5, DARK)
        self.line([(7, 42), (41, 42)], INK, 5)
        self.line([(7, 42), (41, 42)], SKY, 2.5)

        self.new("heat-exch")
        p = self.chassis(20, 17, 22, ICE, SILVER, BLUE)
        for y in (-7, -3.5, 0, 3.5, 7):
            self.line([p(10, y, 1), p(10, y, 21)], "#344D66", 1.75)
            self.line([p(-9, y, 22), p(10, y, 22)], "#6E8AA4", 1.35)
        for x in (-5.25, 5.25):
            for z in (5.5, 16.5):
                self.disc(*p(x, 8.5, z), 4, BLACK)
                self.disc(*p(x, 8.5, z), 2.75, ORANGE if x < 0 else (SKY,))
                self.disc(*p(x, 8.5, z), 1.35, BLACK)

        self.new("boiler")
        self.pipe([(16, 11), (16, 5), (32, 5)], "#AFC4DD", 4)
        self.rect(8, 10, 32, 33, 6, STEEL, 3.5)
        self.rect(11, 13, 26, 27, 4, DARK)
        self.curve((23, 15), [(26, 23, 12, 23, 16, 33),
                               (20, 42, 37, 37, 32, 24),
                               (32, 27, 30, 28, 29, 28),
                               (30, 22, 26, 17, 23, 15)], RED)
        self.curve((24, 25), [(24, 28, 17, 31, 21, 36),
                               (26, 40, 32, 34, 24, 25)], GOLD)

        self.new("cdu")
        p = self.chassis(22, 14, 22, STEEL, SILVER, DARK)
        self.poly([p(x, 7, z) for x, z in ((-8, 13), (8, 13), (8, 19), (-8, 19))], BLACK)
        self.line([p(-5, 7, 16), p(1, 7, 16)], MINT, 2.75)
        self.disc(*p(5, 7, 16), 1.25, (LIME,))
        for x, color in ((-5, BLUE), (5, RED)):
            self.disc(*p(x, 7, 7), 4.25, BLACK)
            self.disc(*p(x, 7, 7), 3, color)
            self.disc(*p(x, 7, 7), 1.5, BLACK)
        self.curve((36, 13.5), [(34, 20, 26.5, 25, 26.5, 32),
                                 (26.5, 44.5, 45.5, 44.5, 45.5, 32),
                                 (45.5, 25, 38, 20, 36, 13.5)], BLACK)
        self.curve((36, 17.5), [(34, 22, 28.5, 26, 28.5, 32),
                                 (28.5, 42, 43.5, 42, 43.5, 32),
                                 (43.5, 26, 38, 22, 36, 17.5)], BLUE)
        self.line([(32, 32), (33, 35)], WHITE, 1.75)

        self.new("cold-plate")
        p = self.chassis(23, 22, 5, ("#FFCD8A", "#DF702A"), ("#DF7634", "#974629"),
                         ("#D17731", "#80422A"), 30)
        for x in (-8, 8):
            self.disc(*p(x, 8, 5), 1.5, DARK)
        for x, color in ((-6, SKY), (6, "#FF6546")):
            self.oval(*p(x, -2, 5), 5, 3, BLACK)
            self.oval(*p(x, -2, 5.75), 4, 2.25, STEEL)
            self.pipe([p(x, -2, 6), p(x, -2, 16), p(x, -6, 19), p(x, -11, 19)], color, 4.5)

    def air(self):
        for name in ("crac", "crah"):
            self.new(name)
            p = self.chassis(22, 14, 22, ICE, SILVER, STEEL)
            self.poly([p(x, 7, z) for x, z in ((-9, 2), (9, 2), (9, 12), (-9, 12))], DARK)
            for z in (4, 7, 10):
                self.line([p(-7, 7, z), p(7, 7, z)], "#8AAAC3", 1.5)
            self.line([p(-7, 7, 17), p(1, 7, 17)], INK, 4.5)
            self.line([p(-7, 7, 17), p(-2, 7, 17)], MINT, 2.25)
            self.rotor(lambda u, v: p(u, v, 22), 6, STEEL)
            if name == "crac":
                self.flake(34, 29, 10.5)
            else:
                self.pipe([(42, 20), (29, 20), (29, 26), (42, 26),
                           (42, 32), (29, 32), (29, 38), (42, 38)], SKY, 3.5)

        self.new("in-row")
        p = self.chassis(14, 15, 26, STEEL, SILVER, DARK)
        for z in (7, 19):
            self.rotor(lambda u, v: p(u, 7.5, z-v), 6.4, TEAL)
        for z in (4, 8, 12, 16, 20):
            self.line([p(7, -4, z), p(7, 4, z)], "#324C66", 1.75)

        self.new("air-handler")
        p = self.chassis(32, 14, 15.5, ICE, SILVER, STEEL)
        self.line([p(-1, 7, 0), p(-1, 7, 15.5)], INK, 1.75)
        self.line([p(-1, 7, 15.5), p(-1, -7, 15.5)], "#617E97", 1.65)
        self.rotor(lambda u, v: p(7+u, 7, 7.75-v), 6.8, BLUE)
        for x in (-13, -9, -5):
            self.line([p(x, 7, 3), p(x, 7, 12.5)], INK, 2.65)
        for z in (4, 8, 12):
            self.line([p(16, -4, z), p(16, 4, z)], "#354957", 1.75)

        self.new("damper")
        p = self.chassis(26, 11, 20, STEEL, SILVER, DARK)
        for z in (3.5, 10, 16.5):
            pts = [p(x, y, z+h) for x, y, h in ((-11, 5.5, 1), (11, 5.5, 1),
                                               (11, 10, -1), (-11, 10, -1))]
            self.line(pts+[pts[0]], INK, 2.25)
            self.poly(pts, ICE)
        self.line([p(13, 0, 10), (39, 25), (39, 16)], INK, 5)
        self.rect(35, 11, 9, 12, 2, ORANGE, 3)
        self.disc(39.5, 17, 2.25, DARK)

        self.new("air-filter")
        p = self.chassis(25, 5, 25, ICE, SILVER, BLUE)
        self.poly([p(x, 2.5, z) for x, z in ((-10, 2.5), (10, 2.5), (10, 22.5), (-10, 22.5))], DARK)
        for x in (-8, -4, 0, 4, 8):
            self.poly([p(x+u, 2.5, z) for u,z in ((-1.5, 3), (1.5, 3), (1.5, 22), (-1.5, 22))], ICE)
        for x, y, r in ((36, 30, 2.25), (41, 24, 1.8), (39, 37, 2.75)):
            self.disc(x, y, r+1.25, BLACK)
            self.disc(x, y, r, GOLD)

    def sun(self, x, y, r):
        for angle in range(0, 360, 45):
            a = radians(angle)
            path = [(x+f*r*cos(a), y+f*r*sin(a)) for f in (1.4, 1.85)]
            self.line(path, INK, 4 if r > 4 else 2.75)
            self.line(path, "#FFB123", 2.25 if r > 4 else 1.5)
        self.disc(x, y, r+1, BLACK)
        self.disc(x, y, r, GOLD)

    def building_controls(self):
        self.new("thermostat")
        self.disc(24, 24, 20, STEEL, 3.5)
        self.disc(24, 24, 17.25, DARK)
        for start, end, color in ((138, 235, SKY), (245, 292, MINT), (302, 402, "#FF7654")):
            self.line(arc(24, 24, 14.5, 14.5, start, end, 10), color, 2.75)
        self.line([(15, 21), (17, 19), (20, 19), (22, 21), (22, 23),
                   (15, 29), (15, 31), (22, 31)], WHITE, 2.5)
        self.line([(26, 22), (29, 19), (29, 31)], WHITE, 2.5)
        self.disc(34, 19, 2, PAPER)
        self.disc(34, 19, .9, BLACK)

        self.new("occupancy")
        self.rect(9, 4, 30, 7, 3.5, STEEL, 3.25)
        self.curve((15, 10), [(15, 21, 33, 21, 33, 10)], BLUE, 3)
        self.line([(12, 10), (36, 10)], INK, 2)
        self.person_icon()
        for x, start in ((24, 120), (24, 17)):
            for r in (15, 21):
                self.line(arc(x, 11.5, r, r, start, start+43, 7), MINT, 2.75, 5.25)

        self.new("daylight")
        self.sun(14.75, 14.75, 5.85)
        self.cylinder(29, 32, 14.5, 4, DARK, STEEL)
        self.curve((18, 32), [(18, 14, 40, 14, 40, 32), (35, 37, 23, 37, 18, 32)], BLUE, 3.25)
        self.line([(22, 29), (23, 26), (25, 24)], WHITE, 2.25)
        self.line([(15, 32), (20, 36), (29, 38), (38, 36), (43, 32)], INK, 1.75)

        self.new("dimmer")
        self.rect(8, 4, 32, 40, 4, STEEL, 3.5)
        self.rect(11, 6, 26, 35, 3, ICE)
        self.line([(31, 11), (31, 36)], INK, 5.5)
        self.line([(31, 25), (31, 36)], "#FFB329", 3)
        self.rect(24.5, 20, 13, 7, 1.75, DARK, 2.5)
        self.line([(27, 23), (35, 23)], WHITE, 1.5)
        self.sun(18, 15, 3.8)
        self.disc(18, 34, 3.5, BLACK)
        self.disc(18, 34, 2.5, GOLD)

        self.new("blinds")
        self.rect(5, 7, 33, 35, 2, DARK, 3.5)
        self.rect(8, 10, 27, 29, 1, BLUE)
        self.line([(21, 27), (21, 39)], WHITE, 2.25)
        for y in (12, 18, 24):
            self.poly([(7, y), (36, y), (33, y+4.75), (4, y+4.75)], ICE, 2.75)
            self.line([(5, y+4.75), (33, y+4.75)], INK, 1.5)
        self.line([(42, 9), (42, 33)], INK, 2.75)
        self.rect(39.25, 31, 5.5, 7, 2, GOLD, 2.5)
        self.rect(3, 5, 41, 7, 2, STEEL, 3)

        self.new("bms-ctrl")
        p = self.chassis(28, 14, 18, ICE, SILVER, DARK)
        for y, color in ((-4, TEAL), (4, TEAL)):
            self.poly([p(x, y+u, 18) for x, u in ((-13, -3), (13, -3), (13, 3), (-13, 3))], color)
            for x in (-10, -5, 0, 5, 10):
                self.oval(*p(x, y, 18), 1.5, 1, BLACK)
        self.poly([p(x, 7, z) for x, z in ((-11, 7), (3, 7), (3, 15), (-11, 15))], BLUE)
        self.line([p(-9, 7, 10), p(-5, 7, 13), p(-1, 7, 10)], WHITE, 1.6)
        for z, c in ((13, LIME), (8, "#FFBA19")):
            self.disc(*p(9, 7, z), 1.6, (c,))
        for y in (-3, 0, 3):
            self.line([p(14, y, 4), p(14, y, 13)], "#435674", 1.5)

    def person_icon(self):
        self.rect(16, 35, 16, 9, 4, TEAL, 3)
        self.disc(24, 28, 5, ICE, 3)

    def thermometer(self, x, y, s):
        self.rect(x-7*s, y-30*s, 14*s, 32*s, 7*s, STEEL, 3.75*s)
        self.disc(x, y, 10*s, STEEL, 3.75*s)
        self.rect(x-3*s, y-21*s, 6*s, 22*s, 3*s, RED)
        self.disc(x, y, 6.75*s, RED)
        self.disc(x-2*s, y-2*s, 2*s, PAPER)

    def temperature_sensors(self):
        self.new("remote-temp")
        self.thermometer(14, 34, 1)
        for r in (13, 21):
            path = arc(22, 19, r, r, -40, 40, 12)
            self.line(path, "#2ACDFB", 3.75, 6.25)
        self.disc(27.25, 19, 2.25, BLUE, 2.25)

        self.new("temp-probe")
        self.art.bezier_stroke(17, 15, [
            dict(kind="Cubic_To", cx1=17, cy1=2, cx2=39, cy2=1, x=39, y=15),
            dict(kind="Line_To", x=39, y=22)], INK, 4.25)
        self.rect(4, 10, 23, 32, 4, DARK, 3.25)
        self.rect(6, 12, 19, 27, 3, BLUE)
        self.rect(9, 14, 13, 23, 5, BLACK)
        self.thermometer(15.5, 31, .5)
        self.rect(36, 21, 6, 22, 3, STEEL, 3.5)
        self.rect(34, 16, 10, 9, 2, GOLD, 3)
        self.line([(36, 25), (42, 25)], INK, 2)
        self.line([(38, 28), (38, 39)], WHITE, 1.4)


def facility_symbols(icon, camera):
    sheet = Facilities(icon)
    sheet.camera = camera
    sheet.electrical()
    sheet.plant()
    sheet.air()
    sheet.building_controls()
    sheet.temperature_sensors()
    return sheet.icons
