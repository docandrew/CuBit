"""Physical security, fire protection and hazardous material symbols for CuBit."""

from math import cos, radians, sin
from field_symbols import Sheet, arc, ORANGE, ICE, SILVER, BLACK, PAPER, PURPLE
from instruments import BLUE, GREEN, GOLD, RED, TEAL, STEEL, DARK, WHITE, INK


class SiteSymbols(Sheet):
    def access(self, camera):
        self.new("prox-reader")
        p = camera(21, 38)
        self.case(p, 11.5, 6, 26.5, DARK, SILVER, ("#617692", "#283951"))
        self.line([p(-8, 0, 23), p(8, 0, 23)], "#90FF67", 3)
        self.disc(*p(-6, 0, 11), 1.55, PAPER)
        for r in (5, 9.5, 14):
            self.line([p(x, 0, z) for x, z in arc(-6, 11, r, r*.78, -51, 51, 8)],
                      WHITE, 2.1)

        self.new("iris-scan")
        for x, dx in ((5, 9), (43, -9)):
            for y, dy in ((6, 6), (42, -6)):
                self.line([(x+dx, y), (x, y), (x, y+dy)], "#14DCBA", 3.5, 6)
        self.curve((3, 24), [(13, 8, 35, 8, 45, 24), (35, 40, 13, 40, 3, 24)], ICE, 3.5)
        self.disc(24, 24, 11.75, BLACK)
        self.disc(24, 24, 10.25, BLUE)
        for x, y in arc(24, 24, 8.5, 8.5, 0, 330, 11):
            self.line([(x, y), (24+(x-24)*.72, 24+(y-24)*.72)], "#66FFF4", 1.45)
        self.disc(24, 24, 5.75, BLACK)
        self.disc(20, 20, 2.65, PAPER)

        self.new("pin-pad")
        self.rect(8, 4, 32, 40, 5, SILVER, 3.5)
        self.rect(10, 5, 28, 37, 4, DARK)
        self.rect(13, 8, 22, 7, 1.5, GREEN)
        for x in (17, 24, 31):
            self.disc(x, 11.5, 1.4, BLACK)
        for y in (18, 24, 30, 36):
            for x in (13, 21, 29):
                color = RED if x == 13 else GREEN if x == 29 else STEEL
                self.rect(x, y, 6, 4.25, 1, ICE if y < 36 else color)

        self.new("key-fob")
        self.curve((15, 11), [(19, 4, 30, 5, 33, 12), (36, 19, 40, 24, 40, 30),
                              (40, 49, 8, 49, 8, 30), (8, 24, 12, 17, 15, 11)], BLUE, 3.5)
        self.disc(24, 29, 11.5, ("#1153AE", "#082E6F"))
        self.disc(24, 29, 9, BLUE)
        self.disc(24, 13, 4, BLACK)
        self.line(arc(24, 9.5, 5.5, 5.25, 90, 382), INK, 5)
        self.line(arc(24, 9.5, 5.5, 5.25, 90, 382), "#DCEAF8", 2.5)
        for r in (4, 8):
            self.line(arc(19, 29, r, r, -44, 44, 7), WHITE, 2.3)

        self.new("maglock")
        for y, h in ((20, 10), (31, 4)):
            p = camera(20, y+6)
            self.case(p, 16, 6, h, SILVER if h > 5 else STEEL, STEEL, DARK)
            for x in (-12, 12):
                self.disc(*p(x, 0, h/2), 1.45, BLACK)
            if h > 5:
                self.line([p(-8, 0, 5), p(8, 0, 5)], INK, 5)
                self.line([p(-8, 0, 5), p(2, 0, 5)], "#84FC73", 2.5)

        self.new("turnstile")
        p = camera(28, 38)
        self.case(p, 8, 10, 23, SILVER, STEEL, DARK)
        self.case(camera(27, 19), 9.5, 10, 7, BLUE, ICE, DARK)
        self.line([(24, 9), (31, 13)], INK, 5)
        self.line([(24, 9), (31, 13)], "#7DFF66", 2.5)
        for end in ((5, 16), (12, 41), (42, 29)):
            self.line([(24, 24), end], INK, 6.5)
            self.line([(24, 24), end], "#CFDFEE", 3)
        self.disc(24, 24, 6, BLACK)
        self.disc(24, 24, 4, STEEL)

    def perimeter(self):
        self.new("motion")
        self.rect(4, 5, 26, 37, 7, STEEL, 3.5)
        self.rect(6, 6, 21, 33, 6, ICE)
        self.rect(12, 10, 10, 4, 2, RED)
        self.curve((7, 19), [(9, 16, 25, 16, 27, 19), (27, 33, 24, 37, 17, 37),
                             (10, 37, 7, 33, 7, 19)], DARK)
        self.curve((9, 20), [(13, 18, 22, 18, 25, 20), (25, 32, 22, 35, 17, 35),
                             (12, 35, 9, 32, 9, 20)], ("#FCFFFF", "#52BCF4"))
        for x in (13, 21):
            self.line([(x, 20), (x, 26), (x+(17-x)*.6, 34)], "#78A8C7", 1.5)
        self.line([(9, 26), (17, 27), (25, 26)], WHITE, 1.8)
        for r in (11, 18):
            self.line(arc(26, 25, r, r, -42, 42, 10), "#FFA422", 3.25, 5.5)

        self.new("beam")
        for x in (4, 34):
            self.rect(x, 6, 10, 36, 3, DARK, 3.5)
            self.rect(x+1, 7, 8, 5, 2, STEEL)
            self.rect(x+1, 36, 8, 5, 2, SILVER)
        for y in (18, 30):
            self.line([(10, y), (38, y)], "#FA1848", 4, 6)
            self.line([(10, y), (38, y)], "#FFC9A6", 1.25)
            for x in (10, 38):
                self.disc(x, y, 3.5, RED)
                self.disc(x, y, 1.65, PAPER)

        self.new("bollards")
        for x, y in ((34, 9), (14, 20.5)):
            self.cylinder(x, y+18, 9, 2, DARK, SILVER)
            self.cylinder(x, y, 6.75, 18, GOLD, ("#FFFDB2", "#FFD640"))
            self.band(x, y, 6.75, 1.25, ORANGE)
            self.band(x, y+4, 6.75, 5.5, DARK)
            self.line([(x-4, y+3), (x-4, y+18)], "#FFFCAA", 1.4)

        self.new("fence")
        for y in (12, 36):
            self.line([(6, y), (42, y)], "#839AB9", 3, 5.5)
        for sign in (-1, 1):
            for start in range(-18, 43, 12):
                a, b = max(start, 6), min(start+24, 42)
                if a < b:
                    y = 12 if sign > 0 else 36
                    self.line([(a, y+sign*(a-start)), (b, y+sign*(b-start))],
                              "#4A85AC", 2, 3)
        for x in (6, 42):
            self.rect(x-2.75, 6, 5.5, 36, 1.75, STEEL, 3.25)
            self.disc(x, 7, 3.5, BLUE, 2.5)

        self.new("boom-gate")
        self.rect(5, 21, 13, 21, 2, GOLD, 3.5)
        self.rect(3, 39, 17, 5, 1, DARK, 3)
        self.poly([(8, 21), (40, 4), (44, 11), (12, 28)], ICE, 3.5)
        for x, y in ((16, 16.75), (27, 10.875), (38, 5)):
            self.poly([(x-4, y+2.125), (x+1, y-.5), (x+3, y+7.625), (x-2, y+10.25)], RED)
        self.disc(11, 24, 7, BLACK)
        self.disc(11, 24, 4.5, STEEL)

        self.new("gate")
        for x, direction in ((6, 1), (42, -1)):
            end = x+15*direction
            self.poly([(x, 15), (end, 9), (end, 36), (x, 36)], BLUE, 3.5)
            for dx in (6, 11):
                u = x+dx*direction
                self.line([(u, 18-dx*.4), (u, 32)], "#154374", 2.75)
            self.rect(x-3, 7, 6, 34, 1.5, SILVER, 3)
            self.disc(x, 7, 3.5, GOLD, 2.5)

    def detection(self, camera):
        self.new("door-contact")
        for x, y, w, h in ((12, 39, 8, 29), (32, 36, 5, 22)):
            p = camera(x, y)
            self.case(p, w, 7, h, STEEL, PAPER, SILVER)
            for z in (4, h-4):
                self.disc(*p(0, 0, z), 1.5, BLACK)
            self.line([p(-w, 0, h/2), p(w, 0, h/2), p(w, -7, h/2)], "#0BA68A", 3.5)

        self.new("glass-break")
        self.rect(6, 5, 36, 38, 3, SILVER, 3.5)
        self.rect(9, 8, 30, 32, 1.5, BLUE)
        self.poly([(9, 25), (25, 8), (31, 8), (9, 31)], ICE)
        for path in (((19, 13), (20, 8)), ((14, 22), (9, 17)), ((32, 20), (39, 12)),
                     ((30, 32), (36, 34), (38, 40)), ((16, 31), (17, 35), (12, 40))):
            self.line([(23, 25), *path], INK, 2.5)
        self.poly([(23, 17), (25, 23), (32, 23), (26, 27), (27, 33), (22, 28),
                   (16, 30), (20, 24), (17, 20), (22, 22)], PAPER)

        self.new("intercom")
        self.rect(6, 4, 29, 40, 4, SILVER, 3.5)
        self.rect(7, 5, 25, 37, 3, STEEL)
        for y in (11, 16, 21):
            self.line([(13, y), (26, y)], INK, 2.8)
        self.disc(19.5, 32, 6.5, BLACK)
        self.disc(19.5, 32, 4.5, GREEN)
        for r in (8, 14):
            self.line(arc(30, 16, r, r, -46, 46, 8), "#28C4FC", 3, 5.25)

        self.new("duress")
        self.rect(6, 9, 36, 34, 5, DARK, 3.5)
        self.rect(7, 9, 34, 30, 4, STEEL)
        self.disc(24, 25, 14, BLACK)
        self.disc(24, 25, 12, ("#B01A25", "#780A2D"))
        self.alert(24, 22)
        for x, u in ((12, 8), (24, 24), (36, 40)):
            self.line([(x, 7), (u, 3)], "#FF6040", 3.25, 5)

        self.new("key-safe")
        self.case(camera(20, 36), 15, 8, 21, DARK)
        self.poly([(9, 8), (31, 21), (31, 40), (9, 27)], BLUE)
        self.disc(20, 21, 5, BLACK)
        self.poly([(18, 22), (22, 23), (24, 32), (16, 28)], BLACK)
        self.line([(35, 24), (35, 33)], WHITE, 2)

        self.new("guard")
        self.person(24, 23, 1.02, BLUE)
        self.poly([(17, 28), (24, 31), (31, 28), (24, 42)], PAPER)
        self.poly([(21, 31), (27, 31), (25, 34), (26, 38), (24, 42),
                   (22, 38), (23, 34)], DARK)
        self.poly([(13, 15), (8, 10), (24, 3), (40, 10), (35, 15)], DARK, 3.25)
        self.oval(24, 15, 11, 3, BLACK)
        self.line([(14, 13), (34, 13)], "#FFCE38", 2)
        self.poly([(20, 8), (24, 7), (28, 8), (27, 12), (24, 14), (21, 12)], GOLD)
        self.disc(32, 34, 2.65, GOLD)

    def drop(self, x, y, r, color=BLUE):
        self.curve((x, y-r*1.8),
                   [(x+r*.3, y-r, x+r, y-r*.5, x+r, y),
                    (x+r, y+r*1.4, x-r, y+r*1.4, x-r, y),
                    (x-r, y-r*.5, x-r*.3, y-r, x, y-r*1.8)], color, 2.5)

    def tank(self, x, y, w, h, color, stripe=None):
        self.rect(x-w/2, y, w, h, w*.42, color, 3.5)
        self.rect(x-w/2, y+h-4, w, 5, 1.5, DARK, 2.5)
        if stripe:
            self.rect(x-w/2, y+h*.36, w, h*.28, 0, stripe)
        self.line([(x-w*.26, y+5), (x-w*.26, y+h-7)], "#F0FAFE", 1.65)

    def suppression(self):
        self.new("sprinkler")
        self.rect(16, 4, 16, 9, 2, SILVER, 3.25)
        self.rect(9, 10, 30, 5, 2, GOLD, 3.5)
        self.line([(12, 15), (16, 24), (24, 28), (32, 24), (36, 15)], INK, 6)
        self.line([(12, 15), (16, 24), (24, 28), (32, 24), (36, 15)], "#FFBE36", 3)
        self.rect(21, 15, 6, 12, 3, RED, 2.5)
        self.rect(13, 26, 22, 4, 1.5, STEEL, 3)
        for x, y in ((7, 35), (18, 41), (30, 41), (41, 35)):
            self.drop(x, y, 3.2)

        self.new("water-mist")
        self.poly([(4, 9), (10, 4), (21, 15), (15, 21)], SILVER, 3.5)
        self.poly([(9, 23), (23, 9), (27, 13), (13, 27)], BLUE, 3.5)
        for start, end in (((15, 30), (14, 36)), ((21, 26), (25, 33)),
                           ((26, 21), (33, 25)), ((30, 15), (36, 14))):
            self.line([start, end], "#50DDFF", 3, 5.5)
        for x, y, r in ((11, 42, 1.75), (20, 39, 2), (29, 41, 2.4), (32, 32, 2.2),
                        (39, 21, 2), (42, 12, 1.75), (42, 29, 2.4), (39, 39, 1.8)):
            self.disc(x, y, r, BLUE, 2.5)

        self.new("foam")
        self.line([(8, 14), (14, 14), (21, 21)], INK, 12)
        self.line([(8, 14), (14, 14), (21, 21)], "#0FB79F", 8)
        self.poly([(12, 21), (21, 12), (29, 19), (19, 29)], STEEL, 3.25)
        self.line([(19, 29), (29, 19)], INK, 3.5)
        for x, y, r in ((37, 11, 4), (31, 25, 5), (13, 37, 6), (35, 35, 9),
                        (24, 36, 8), (25, 29, 5)):
            self.disc(x, y, r, ("#FFFFFF", "#79E5D8"), 3)
            self.disc(x-r*.32, y-r*.32, r*.26, PAPER)

        self.new("dry-powder")
        self.rect(6, 5, 15, 6, 2, GOLD, 3)
        self.line([(13, 9), (13, 17)], INK, 6)
        self.line([(16, 12), (27, 12), (30, 18)], INK, 4.5)
        self.poly([(24, 19), (32, 14), (38, 20), (26, 26)], SILVER, 3)
        self.tank(13, 15, 17, 27, GOLD, DARK)
        for x, y, r in ((31, 29, 2.25), (38, 26, 2.25), (27, 36, 2.5),
                        (35, 35, 2.5), (42, 32, 2), (31, 42, 2), (41, 41, 2.5)):
            self.disc(x, y, r, GOLD, 2.5)

        self.new("co2-system")
        self.line([(7, 8), (20, 8), (14, 8), (14, 16)], INK, 5.5)
        self.line([(15, 12), (27, 12), (30, 17)], INK, 4.5)
        self.tank(14, 14, 18, 28, RED, BLACK)
        self.poly([(26, 16), (33, 13), (44, 29), (26, 35)], DARK, 3.5)
        self.line([(29, 18), (30, 28)], "#8AA0BF", 2.5)
        self.line([(27, 34), (43, 29)], "#89E5FF", 3, 5.5)
        for x in (29, 35, 41):
            self.line([(x, 39-(x-29)*.3), (x+1, 42-(x-29)*.3)], "#89E5FF", 2.5, 4)

        self.new("clean-agent")
        self.line([(13, 15), (13, 8), (35, 8), (35, 15)], INK, 7)
        self.line([(13, 15), (13, 8), (35, 8), (35, 15)], "#92B6C8", 3.5)
        for x in (13, 35):
            self.tank(x, 14, 16, 28, STEEL, TEAL)
            self.rect(x-5, 12, 10, 4, 1, DARK, 2)
        self.disc(24, 8, 6, BLACK)
        self.disc(24, 8, 4.25, ICE)
        self.line([(23, 9), (26, 6)], "#D30D35", 2.25)

    def flame(self, x, y, scale):
        def at(a, b):
            return x+a*scale, y+b*scale

        self.curve(at(-1, -15), [at(0, -7)+at(-10, -6)+at(-8, 0),
                                  at(-10, -1)+at(-11, -3)+at(-11, -5),
                                  at(-18, 13)+at(-3, 16)+at(1, 15),
                                  at(11, 14)+at(16, 6)+at(10, -6),
                                  at(10, -2)+at(8, -1)+at(7, -1),
                                  at(7, -7)+at(4, -12)+at(-1, -15)], RED, 2.5)
        self.curve(at(1, -3), [at(1, 2)+at(-8, 6)+at(-4, 12),
                               at(4, 18)+at(11, 8)+at(1, -3)], GOLD)

    def response(self):
        self.new("extinguisher")
        self.line([(23, 12), (14, 12), (8, 17), (8, 27)], INK, 4.5)
        self.poly([(5, 24), (11, 24), (12, 34), (4, 34)], DARK, 3)
        self.line([(26, 15), (26, 7), (39, 5)], INK, 5)
        self.line([(28, 10), (39, 13)], INK, 4)
        self.tank(26, 14, 20, 28, RED)
        self.rect(22, 23, 10, 12, 1.5, ICE)
        self.line([(25, 27), (29, 27)], "#DA2948", 2.25)
        self.disc(21, 10, 5, BLACK)
        self.disc(21, 10, 3.25, PAPER)
        self.line([(21, 10), (22, 8)], INK, 1.5)

        self.new("hydrant")
        self.rect(14, 12, 20, 29, 2, RED, 3.5)
        self.rect(20, 3, 8, 7, 2, SILVER, 3)
        self.curve((11, 15), [(13, 3, 35, 3, 37, 15)], RED, 3)
        for y in (14, 38):
            self.rect(10, y, 28, 5, 2, ("#FF7654", "#BA0624"), 3)
            self.line([(12, y), (36, y)], "#83112C", 1.75)
        for x in (5, 35):
            self.rect(x, 22, 8, 12, 2, RED, 3.5)
            self.line([(x+4, 23), (x+4, 32)], "#FFAA6A", 1.75)
        self.disc(24, 28, 8.25, ("#8F182B",))
        self.disc(24, 28, 6.25, RED)
        self.poly(arc(24, 28, 4, 4, 0, 300, 5), STEEL)

        self.new("fire-hose")
        self.disc(21, 21, 17, RED, 3.5)
        self.disc(21, 21, 13.5, BLACK)
        self.disc(21, 21, 10.5, RED)
        self.disc(21, 21, 7.5, BLACK)
        self.disc(21, 21, 4.5, STEEL)
        self.line([(5.5, 21), (7, 29), (12, 36), (20, 40), (37, 40), (41, 36), (41, 26)],
                  INK, 7.5)
        self.line([(5.5, 21), (7, 29), (12, 36), (20, 40), (37, 40), (41, 36), (41, 26)],
                  "#FF3342", 4)
        self.rect(37, 18, 8, 12, 1.5, GOLD, 3)
        self.rect(38.5, 11, 5, 8, 1, SILVER, 3)

        self.new("pull-station")
        self.rect(7, 4, 34, 40, 3.5, RED, 3.5)
        self.rect(11, 8, 26, 23, 1.5, ("#86142A", "#CF1736"))
        self.poly([(21, 10), (27, 10), (27, 16), (32, 16), (24, 24),
                   (16, 16), (21, 16)], PAPER)
        self.rect(10, 27, 28, 9, 2, BLACK)
        self.rect(11, 26, 26, 6, 1.5, STEEL)
        self.line([(14, 39), (34, 39)], "#FFAC8C", 1.75)

        self.new("fire-alarm")
        self.rect(12, 22, 23, 21, 3, SILVER, 3.5)
        self.line([(32, 38), (42, 28)], INK, 5)
        self.disc(41, 28, 4.25, STEEL, 3)
        self.disc(21, 21, 17.5, RED, 3.5)
        self.line(arc(21, 21, 13.5, 13.5, 198, 272, 8), "#FFD2AF", 2.75)
        self.line(arc(21, 21, 14, 14, 14, 99, 8), "#A71029", 2.25)
        self.disc(21, 21, 5, BLACK)
        self.disc(21, 21, 3.25, STEEL)

        self.new("fire-door")
        self.rect(5, 4, 29, 39, 1.5, SILVER, 3.5)
        self.rect(8, 7, 23, 36, 1, DARK)
        self.rect(11, 10, 17, 12, 1.5, ICE)
        self.rect(11, 26, 16, 4, 1, STEEL)
        self.flame(33, 30, .94)

    def hazards(self):
        self.new("hazmat")
        self.cylinder(24, 12, 15, 23, ORANGE, GOLD)
        self.band(24, 12, 15, 2, DARK)
        self.band(24, 33, 15, 2.5, DARK)
        self.oval(29, 10, 3.25, 1.9, DARK)
        self.oval(29, 10, 1.5, .8, STEEL)
        self.poly([(24, 19), (36, 38), (12, 38)], BLACK)
        self.poly([(24, 23), (32, 36), (16, 36)], GOLD)
        self.line([(24, 28), (24, 31)], INK, 2.5)
        self.disc(24, 34, 1.25, BLACK)

        self.new("biohazard")
        self.disc(24, 24, 21, GOLD, 3.5)
        self.disc(24, 25, 10, BLACK)
        self.disc(24, 25, 7.5, ("#FFCD36",))
        for angle in (0, 120, 240):
            c, s = cos(radians(angle)), sin(radians(angle))

            def rotate(u, v):
                return 24+c*u-s*v, 25+s*u+c*v

            for sign in (-1, 1):
                outer = arc(0, -8.5, 9.25, 9.25, -84, 88, 7)
                inner = arc(0, -11, 6.5, 6.5, 88, -81, 7)
                self.poly([rotate(sign*u, v) for u, v in outer+inner], BLACK)
        self.disc(24, 25, 4, BLACK)
        self.disc(24, 25, 1.75, ("#FFCD36",))

        self.new("toxic")
        for a, b in (((9, 28), (39, 41)), ((9, 41), (39, 28))):
            self.line([a, b], WHITE, 4.5, 7.5)
            for x, y in (a, b):
                for dy in (-2, 2):
                    self.disc(x, y+dy, 2.5, ICE, 2.5)
        self.rect(17, 19, 14, 11, 2, ICE, 3)
        self.oval(24, 15, 14, 11.5, ICE, 3.5)
        for x in (18, 30):
            self.disc(x, 16, 4, BLACK)
        self.poly([(24, 19), (27, 24), (21, 24)], BLACK)
        for x in (21.5, 26.5):
            self.line([(x, 27), (x, 30)], INK, 2)

        self.new("corrosive")
        self.curve((9, 4), [(3, 1, 0, 13, 6, 16), (11, 18, 23, 23, 28, 25),
                            (30, 21, 31, 18, 33, 14), (26, 11, 14, 6, 9, 4)], ICE, 3.5)
        self.poly([(6, 11), (22, 15), (30, 16), (27, 22), (7, 14)], PURPLE)
        self.line([(27, 26), (34, 12)], "#CFE6F7", 3.5, 6)
        self.drop(35, 28, 3.75, PURPLE)
        self.poly([(6, 36), (28, 36), (32, 40), (37, 40), (40, 36), (43, 36),
                   (43, 44), (6, 44)], SILVER, 3.25)
        self.line([(24, 31), (27, 33)], "#9D42E1", 2.5, 4.25)
        self.line([(41, 32), (44, 29)], "#9D42E1", 2.5, 4.25)

        self.new("flammable")
        self.poly([(24, 3), (45, 24), (24, 45), (3, 24)], RED, 3)
        self.poly([(24, 8), (40, 24), (24, 40), (8, 24)], PAPER)
        self.flame(24, 24, .7)

        self.new("gas-cylinder")
        self.rect(17, 3, 14, 13, 3.5, DARK, 3)
        self.rect(20, 5, 8, 6, 2, ICE)
        self.line([(24, 8), (24, 15)], INK, 2.5)
        self.tank(24, 12, 23, 31, STEEL, BLUE)
        self.rect(17, 11, 14, 4, 1.5, BLUE, 2.5)
        self.poly([(24, 20), (31, 27), (24, 34), (17, 27)], PAPER)
        self.line([(21, 29), (27, 25)], INK, 3.25)

    def protection(self):
        self.new("hazmat-suit")
        self.curve((5, 41), [(5, 31, 11, 30, 13, 28), (5, 17, 11, 4, 24, 4),
                             (37, 4, 43, 17, 35, 28), (37, 30, 43, 31, 43, 41),
                             (35, 45, 13, 45, 5, 41)], GOLD, 3.5)
        self.line([(24, 29), (24, 43)], INK, 2.75)
        self.rect(12, 11, 24, 18, 7, BLACK)
        self.rect(14, 13, 20, 13, 5, ("#3196BD", "#112840"))
        self.line([(18, 20), (22, 16)], "#A4F3FF", 2.5)
        for x in (16, 32):
            self.disc(x, 28, 5.25, BLACK)
            self.disc(x, 28, 3.5, SILVER)
        self.disc(24, 26, 4, DARK)
        self.line([(31, 37), (37, 37)], WHITE, 2.5)

        self.new("respirator")
        self.line([(11, 28), (8, 12), (16, 5), (32, 5), (40, 12), (37, 28)], INK, 5)
        self.line([(11, 28), (8, 12), (16, 5), (32, 5), (40, 12), (37, 28)], "#94B3CD", 2)
        self.curve((24, 11), [(31, 11, 31, 21, 38, 24), (38, 33, 33, 43, 24, 43),
                              (15, 43, 10, 33, 10, 24), (17, 21, 17, 11, 24, 11)], TEAL, 3.5)
        for x in (11, 37):
            self.disc(x, 29, 8, DARK, 3)
            self.disc(x, 29, 6.25, PURPLE)
            for y in (27, 31):
                self.line([(x-2.75, y), (x+2.75, y)], INK, 1.75)
        self.disc(24, 35, 5.5, BLACK)
        self.disc(24, 35, 3.25, STEEL)

        self.new("first-aid")
        self.rect(15, 5, 18, 11, 3, DARK, 3)
        self.rect(19, 8, 10, 6, 1, ICE)
        self.rect(4, 13, 40, 29, 4, GREEN, 3.5)
        self.rect(5, 15, 38, 4, 1.5, ("#B3FF97", "#6DEC82"))
        for x in (9, 34):
            self.rect(x, 12, 5, 9, 1, STEEL, 2.5)
        self.rect(20.5, 18, 7, 19, 1, PAPER)
        self.rect(14.5, 24, 19, 7, 1, PAPER)

        self.new("eyewash")
        self.curve((8, 13), [(16, 1, 32, 1, 40, 13), (32, 25, 16, 25, 8, 13)], PAPER, 3.25)
        self.disc(24, 13, 7, TEAL)
        self.disc(24, 13, 4, BLACK)
        self.disc(22, 11, 1.75, PAPER)
        for x, sign in ((10, 1), (38, -1)):
            self.line([(x, 32), (x, 27), (x+3*sign, 24), (x+7*sign, 26)],
                      "#42CBFF", 3, 5.25)
        self.rect(20, 36, 8, 8, 1, STEEL, 3.25)
        self.curve((4, 32), [(6, 44, 42, 44, 44, 32)], GREEN, 3.25)
        self.rect(4, 31, 40, 4, 1.5, TEAL, 2.5)

        self.new("decon-shower")
        self.line([(8, 42), (8, 10), (13, 5), (25, 5), (29, 9), (29, 14)], INK, 8)
        self.line([(8, 42), (8, 10), (13, 5), (25, 5), (29, 9), (29, 14)], "#54D78B", 4.5)
        self.poly([(17, 20), (24, 12), (34, 12), (41, 20)], GREEN, 3.5)
        self.line([(17, 20), (41, 20)], "#B6F9DE", 2.5, 4.5)
        for x in (19, 29, 39):
            self.line([(x, 26), (x+(x-29)*.25, 32)], "#46CAFF", 3, 5)
            self.drop(x+(x-29)*.25, 40, 2.6)

        self.new("spill-kit")
        self.rect(7, 36, 8, 8, 3, DARK, 3)
        self.poly([(6, 11), (35, 11), (31, 40), (10, 40)], GOLD, 3.5)
        self.rect(4, 6, 33, 8, 2, ORANGE, 3.5)
        self.line([(6, 13), (35, 13)], INK, 2.5)
        self.drop(20, 26, 5.5, DARK)
        self.line([(14, 35), (26, 35)], INK, 2.5)
        self.oval(36, 40, 9, 4, TEAL, 3)
        self.drop(39, 30, 3.75, TEAL)


def site_symbols(icon, camera):
    sheet = SiteSymbols(icon)
    sheet.access(camera)
    sheet.perimeter()
    sheet.detection(camera)
    sheet.suppression()
    sheet.response()
    sheet.hazards()
    sheet.protection()
    return sheet.icons
