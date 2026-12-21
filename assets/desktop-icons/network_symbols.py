"""Network infrastructure for CuBit diagrams, inventories and controls."""

from field_symbols import Sheet, arc, BLACK, PAPER, ICE, SILVER, PURPLE, ORANGE
from instruments import BLUE, DARK, GOLD, GREEN, INK, RED, STEEL, TEAL, WHITE

MINT = "#63FFE4"
SKY = "#54D8FF"
LIME = "#9CFF60"
AMBER = "#FFCC44"
VIOLET = "#B889FF"


class NetworkSymbols(Sheet):
    def count(self, number, p, w, d, h):
        # Screen printing on the right-hand panel leaves status badges free.
        paths = {
            "1": [[(0, 2), (2.5, 0), (2.5, 10)], [(0, 10), (5, 10)]],
            "2": [[(0, 1), (1, 0), (4, 0), (5, 1), (5, 4),
                   (0, 7), (0, 10), (5, 10)]],
            "4": [[(4, 10), (4, 0), (0, 6.5), (5.5, 6.5)]],
            "6": [[(5, 0), (2, 0), (0, 2), (0, 9), (1, 10), (4, 10),
                   (5, 9), (5, 6), (4, 5), (0, 5)]],
            "8": [[(1, 5), (0, 4), (0, 1), (1, 0), (4, 0), (5, 1), (5, 4),
                   (4, 5), (1, 5), (0, 6), (0, 9), (1, 10), (4, 10), (5, 9),
                   (5, 6), (4, 5)]],
        }
        digits = str(number)
        scale = min(1.44, (2*d-4)/(8*len(digits)-3))
        origin = (8*len(digits)-3)*.5
        for i, digit in enumerate(digits):
            for path in paths[digit]:
                self.line([p(w, (origin-i*8-u)*scale, h/2+(5-v)*(h-4.5)/10)
                           for u, v in path], WHITE, 1.7)

    def switches(self):
        for count, width, rows in ((0, 29, 1), (4, 25, 1), (8, 30, 1),
                                   (12, 29, 2), (16, 30, 2), (24, 31, 2)):
            self.new(f"switch-{count}" if count else "switch")
            cols = (count or 6)//rows
            d, w = (46-width)/2, width/2
            h = 15 if rows == 2 else 12
            p = self.chassis(width, 2*d, h, ("#69F6FE", "#1266CA"),
                             ("#315B90", "#123668") if count else SILVER)
            if not count:
                for i in (-.45, 0, .45):
                    self.line([p(w, i*d, 3), p(w, i*d, h-3)], "#375572", 1.5)
            # The faceplate is continuous underneath the individual jack cutouts.
            self.poly([p(x, d, z) for x, z in ((1-w, 1.5), (w-1, 1.5),
                                                 (w-1, h-3), (1-w, h-3))], STEEL)
            pitch = (width-2.5)/cols
            for col in range(cols):
                x = (col-(cols-1)/2)*pitch
                half = pitch*.38
                for row in range(rows):
                    lo = 2.25+row*4.5
                    hi = lo+(3.5 if rows == 2 else 5)
                    self.poly([p(u, d, z) for u, z in
                               ((x-half, lo), (x+half, lo), (x+half, hi), (x-half, hi))], BLACK)
                self.disc(*p(x, d, h-1.7), min(.97, pitch*.34), (AMBER if col%4 == 3 else LIME,))
            # Two opposing transfer arrows printed on the upper surface.
            for sign in (-1, 1):
                pts = [(-7, 1), (2, 1), (2, .15), (7, 2.4), (2, 4.65), (2, 3.75), (-7, 3.75)]
                self.poly([p(sign*x, sign*y, h) for x, y in pts], PAPER)
            if count:
                self.count(count, p, w, d, h)

    def jack(self, x, y, width, height, color):
        self.rect(x, y, width, height, 2, color, 3.25)
        self.rect(x+2, y+2, width-4, height-5, 1.25, BLACK)
        self.rect(x+width*.31, y+height-4, width*.38, 3, .5, BLACK)
        for i in range(4):
            u = x+width*(.26+.16*i)
            self.line([(u, y+3), (u, y+height*.43)], AMBER, width*.08)

    def ports(self):
        self.new("poe-switch")
        p = self.chassis(30, 16, 12, ("#BAFF9F", "#10A487"))
        for x in (-11, -4, 3, 10):
            self.poly([p(x+u, 8, z) for u, z in ((-2.6, 2), (2.6, 2), (2.6, 8), (-2.6, 8))], STEEL)
            self.line([p(x-1.2, 8, 5), p(x+1.2, 8, 5)], INK, 2.9)
            self.disc(*p(x, 8, 10), .95, (LIME,))
        self.power_mark(34, 20, 1.12)

        self.new("sfp")
        p = self.chassis(14, 31, 11, STEEL, SILVER)
        self.poly([p(x, y, 11) for x, y in ((-7, -8), (7, -8), (7, -15.5), (-7, -15.5))], TEAL)
        for x in (-4, -1, 2, 5):
            self.line([p(x, -14.5, 11), p(x, -11, 11)], AMBER, 1.9)
        self.poly([p(x, y, 11) for x, y in ((-7, 10), (7, 10), (7, 14), (-7, 14))], BLUE)
        for x in (-3.25, 3.25):
            self.line([p(x, 15.5, 3), p(x, 15.5, 8)], SKY, 3)
        for y in (-5, 0, 5):
            self.line([p(7, y, 3), p(7, y, 8)], "#435672", 2)

        self.new("fiber-link")
        for color, y in ((BLUE, 10), (TEAL, 29)):
            self.line([(6, y+5), (13, y+5)], AMBER, 5, 8)
            self.rect(12, y-1, 18, 12, 2, color, 3.25)
            self.rect(24, y-2, 6, 14, 1, DARK, 2.5)
            self.rect(30, y+2, 8, 6, 1, ICE, 2.75)
            for dy in (-5, 5):
                self.line([(41, y+5+dy), (44, y+5+dy*1.375)], "#FF9435", 2.5, 4.5)

        self.new("vlan")
        self.rect(4, 6, 40, 36, 5, DARK, 3.25)
        for y, color in ((10, TEAL), (27, PURPLE)):
            self.rect(7, y, 34, 11, 2, color)
            for x in (10, 20, 30):
                self.rect(x, y+2, 8, 7, 1, BLACK)
                self.line([(x+2, y+4), (x+6, y+4)], WHITE, 1.3)

        self.new("trunk")
        self.rect(6, 11, 36, 26, 11, DARK, 3.5)
        for y, c in ((16, MINT), (24, SKY), (32, VIOLET)):
            self.line([(4, y), (44, y)], c, 4.5, 7)
        for x in (9, 33):
            self.rect(x, 9, 6, 30, 2.5, STEEL, 3)

        self.new("lag")
        for x in (4, 32):
            self.rect(x, 5, 12, 38, 3, SILVER, 3.25)
            for y in (13, 24, 35):
                self.rect(x+2, y-4, 8, 8, 1, DARK)
        for y in (13, 24, 35):
            self.line([(10, y), (38, y)], SKY, 3.75, 6)
        self.rect(21, 9, 6, 30, 2, GOLD, 3)

    def racks(self):
        self.new("patch-panel")
        p = self.chassis(36, 10, 10, STEEL, SILVER, DARK, 19)
        jacks = [-14, -10, -6, -2, 3, 7, 11, 15]
        for x in jacks:
            self.line([p(x, 5, 3), p(x, 5, 7)], "#C3D6EA", 2.9)
            self.line([p(x, 5, 4), p(x, 5, 6)], INK, 1.8)
        for left, right, low, color in ((-14, 3, 36, SKY), (-6, 11, 42, AMBER)):
            a, b = p(left, 5, 5), p(right, 5, 5)
            path = [a, (a[0], low-5), *arc((a[0]+b[0])/2, low-5,
                                            (b[0]-a[0])/2, 5, 180, 0, 7), b]
            self.line(path, INK, 5.5)
            self.line(path, color, 3)

        self.new("fiber-panel")
        p = self.chassis(34, 12, 13, ICE, SILVER)
        for x, color in zip((-13, -6.5, 0, 6.5, 13), (BLUE, BLUE, TEAL, TEAL, GOLD)):
            self.poly([p(x+u, 5.5, z) for u, z in ((-2.75, 2), (2.75, 2),
                                                    (2.75, 11), (-2.75, 11))], color)
            for z in (4.5, 8.5):
                self.disc(*p(x, 5.5, z), 1.45, BLACK)
                self.disc(*p(x, 5.5, z), .7, PAPER)
        self.line([p(-8, 0, 13), p(8, 0, 13)], "#49799C", 2.25)

        for loaded in (False, True):
            self.new("server-rack" if loaded else "rack-empty")
            p = self.chassis(21, 13, 24, STEEL, SILVER, DARK)
            def front(x, z):
                return p(x, 6.5, z)

            self.poly([front(-9, 1), front(9, 1), front(9, 23), front(-9, 23)], BLACK)
            for x in (-8, 8):
                self.line([front(x, 2), front(x, 22)], "#70859E", 1.6)
            for z in (4, 9.25, 14.5, 19.75):
                if loaded:
                    self.poly([front(x, z+u) for x, u in ((-8, -2), (8, -2),
                                                           (8, 2), (-8, 2))], STEEL)
                    self.line([front(-2, z), front(6, z)], INK, 1.75)
                    self.disc(*front(-5.5, z), 1.3, (LIME if z < 15 else SKY,))
                else:
                    for x in (-8, 8):
                        self.disc(*front(x, z), .8, PAPER)
            for y in (-3, 0, 3):
                self.line([p(10.5, y, 4), p(10.5, y, 19)], "#43567A", 1.6)

        self.new("rack-pdu")
        self.rect(16, 3, 16, 42, 2, SILVER, 3)
        self.rect(11, 7, 26, 34, 3, DARK, 3.25)
        self.rect(14, 10, 20, 6, 1, RED)
        self.line([(24, 11), (24, 14)], WHITE, 1.75)
        for x in (15, 26):
            for y in (19, 30):
                self.rect(x, y, 8, 8, 1.5, ICE)
                for i in (2, 6):
                    self.line([(x+i, y+2), (x+i, y+5)], INK, 1.6)

        self.new("rack-ups")
        p = self.chassis(31, 15, 15, STEEL, DARK)
        self.poly([p(x, 7.5, z) for x, z in ((-13, 4), (0, 4), (0, 11), (-13, 11))], GREEN)
        for x in (-9, -5):
            self.line([p(x, 7.5, 5), p(x, 7.5, 10)], INK, 1.35)
        self.power_mark(33, 23, 1.15)

        self.new("office-ups")
        p = self.chassis(16, 21, 23, SILVER, ("#4B6078", "#17243E"), DARK)

        def front(x, z):
            return p(x, 10.5, z)

        self.poly([front(-6, 20.5), front(6, 20.5), front(6, 13), front(-6, 13)], BLACK)
        self.poly([front(-5, 19.5), front(5, 19.5), front(5, 14), front(-5, 14)], GREEN)
        for x in (-1.5, 1.5):
            self.line([front(x, 15), front(x, 18.5)], "#12654D", 1.25)
        self.disc(*front(0, 10), 2.5, BLACK)
        self.disc(*front(0, 10), 1.5, (SKY,))
        for z in (3, 5.5):
            self.line([front(-5, z), front(5, z)], "#7A96AF", 1.2)
        # A bolt printed directly on the side panel.
        bolt = [p(8, -u, 11.5+v) for u, v in
                ((0, 9), (6, 9), (1, 1), (6, 1), (-4, -9), (-1, -2), (-6, -2))]
        self.line(bolt+[bolt[0]], INK, 2.25)
        self.poly(bolt, GOLD)

    def globe(self, x, y, r, colors=BLUE):
        self.disc(x, y, r, colors, 3.25)
        for a in (0, 180):
            self.line(arc(x, y, r*.45, r*.9, a, a+180, 9), WHITE, 1.65)
        self.line([(x-r*.86, y), (x+r*.86, y)], WHITE, 1.8)

    def routing(self):
        self.new("core-router")
        self.cylinder(24, 17, 20, 13, ("#3169A4", "#102748"), BLUE)
        self.band(24, 17, 20, 1.75, DARK)
        for x, y in ((10, 32), (15, 34), (20, 35)):
            self.disc(x, y, 1.5, (LIME,))
        self.line([(28, 36), (37, 33)], "#8BA9CA", 2)
        for u in (1, -1):
            for v in (1, -1):
                pts = [(2, .2), (9, 4.1), (9, 2), (14, 7.5),
                       (5, 7.5), (7, 6), (.25, 2)]
                self.poly([(24+x*u, 17+y*v) for x, y in pts], PAPER)

        self.new("edge-router")
        p = self.chassis(32, 14, 11, STEEL, SILVER, DARK, 28)
        for x in (-12, -6, 0, 6, 12):
            self.line([p(x, 7, 3), p(x, 7, 7.5)], "#7093B2", 3.5)
            self.disc(*p(x, 7, 7.5), 1.25, (MINT,))
        self.globe(32, 16, 12.5)
        arrow = [(4, 14), (14, 14), (14, 9), (24, 17), (14, 25), (14, 20), (4, 20)]
        self.line(arrow+[arrow[0]], INK, 3)
        self.poly(arrow, GOLD)

        self.new("gateway")
        # Smooth elliptical rims keep the portal round at large diagram sizes.
        def rim(x, rx, ry, colors, edge=0):
            a, b = .5523*rx, .5523*ry
            self.curve((x, 24-ry), [
                (x+a, 24-ry, x+rx, 24-b, x+rx, 24),
                (x+rx, 24+b, x+a, 24+ry, x, 24+ry),
                (x-a, 24+ry, x-rx, 24+b, x-rx, 24),
                (x-rx, 24-b, x-a, 24-ry, x, 24-ry)], colors, edge)

        self.rect(3, 19, 17, 10, 2, GOLD, 3.25)
        rim(20, 12.75, 20, ("#3D89DE", "#183566"), 3.5)
        rim(24, 12.75, 20, BLUE, 3.5)
        rim(24, 8.75, 15.5, ("#081A36", "#134878"))
        self.line(arc(24, 24, 10.75, 18, 202, 267, 8), "#AFFBFF", 1.75)
        arrow = [(20, 19), (32, 19), (32, 12), (45, 24), (32, 36),
                 (32, 29), (20, 29), (18.5, 26), (18.5, 22)]
        self.line(arrow+[arrow[0]], INK, 3.25)
        self.poly(arrow, GOLD)

        self.new("bridge")
        # Suspension cables sag between the towers and anchor outside them.
        cable = [(4.5, 27), (7.5, 20), (11, 10), (15, 16), (19, 19),
                 (24, 20.5), (29, 19), (33, 16), (37, 10), (40.5, 20), (43.5, 27)]
        self.line(cable, INK, 5.5)
        self.line(cable, "#FF6839", 2.75)
        for x, y in ((17, 18), (24, 21), (31, 18)):
            self.line([(x, y), (x, 29)], INK, 2.25)
        for x in (11, 37):
            self.rect(x-2.5, 6, 5, 32, 1, RED, 3.25)
            self.line([(x-1, 9), (x-1, 26)], "#FFA067", 1.5)
            self.rect(x-5, 35, 10, 5, 1, SILVER, 3)
        self.rect(3.5, 27, 41, 5.5, 1, ("#FF9962", "#DB2832"), 3)
        self.line([(4, 27), (44, 27)], INK, 2)
        wave = [(5, 42), (11, 39.5), (17, 42), (24, 39.5),
                (31, 42), (37, 39.5), (43, 42)]
        self.line(wave, INK, 5)
        self.line(wave, SKY, 2.5)

        self.new("bgp")
        self.globe(13, 14, 10.25, TEAL)
        self.globe(35, 14, 10.25, PURPLE)
        self.rect(3, 22, 42, 21, 4, DARK, 3)
        # Outlined letterforms on the face of the protocol symbol.
        for path in ([(8, 39), (8, 26), (14, 26), (16, 28), (16, 30),
                      (14, 32), (8, 32), (14, 32), (16, 34), (16, 37), (14, 39), (8, 39)],
                     [(28, 27), (26, 26), (23, 26), (21, 28), (21, 37),
                      (23, 39), (28, 39), (28, 33), (25, 33)],
                     [(33, 39), (33, 26), (39, 26), (41, 28), (41, 32), (39, 34), (33, 34)]):
            self.line(path, WHITE, 2.6)

        self.new("bgp-peer")
        self.globe(13, 14, 10, TEAL)
        self.globe(35, 34, 10, PURPLE)
        for sign, color in ((1, GOLD), (-1, BLUE)):
            pts = [(27, 9), (36, 9), (42, 15), (42, 18), (45, 18),
                   (39, 24), (32, 18), (36, 18), (36, 16), (34, 14), (27, 14)]
            self.poly([(24+sign*(x-24), 24+sign*(y-24)) for x, y in pts], color, 2.5)

    def waves(self, x, y, scale, color=SKY):
        for r in (9*scale, 16*scale):
            path = arc(x, y, r, r, 221, 319, 10)
            self.line(path, INK, 3.5*scale+2.5)
            self.line(path, color, 3.5*scale)
        self.disc(x, y, 2.75*scale+1.25, BLACK)
        self.disc(x, y, 2.75*scale, (color,))

    def puck(self, x, y, r, color):
        self.cylinder(x, y, r, r*.35, SILVER, ICE, 3)
        self.oval(x, y, r*.68, r*.385, DARK)
        self.oval(x, y, r*.57, r*.31, (color,))
        self.oval(x, y, r*.41, r*.22, PAPER)

    def wireless(self):
        self.new("wifi-ap")
        self.puck(24, 27.5, 18.5, SKY)
        self.waves(24, 20, .96)

        self.new("mesh-ap")
        self.cylinder(24, 13, 15, 21, STEEL, PAPER)
        self.band(24, 28, 15, 3.25, TEAL)
        self.oval(24, 13, 10, 5.75, ICE)
        self.line([(17, 14), (25, 9), (31, 15), (17, 14)], "#126B82", 2)
        for x, y in ((17, 14), (25, 9), (31, 15)):
            self.disc(x, y, 3, BLACK)
            self.disc(x, y, 1.875, TEAL)
        self.disc(24, 29, 2.75, BLACK)
        self.disc(24, 29, 1.65, (LIME,))

        self.new("wifi-mesh")
        path = [(24, 12), (10, 35), (38, 35), (24, 12)]
        self.line(path, INK, 6.5)
        self.line(path, MINT, 3.5)
        for x, y in path[:3]:
            self.cylinder(x, y-3, 7.25, 6, SILVER, PAPER, 3)
            self.oval(x, y-3, 4.5, 2.75, TEAL)

        self.new("outdoor-ap")
        self.line([(12, 5), (12, 43)], INK, 8.5)
        self.line([(12, 5), (12, 43)], "#8DABC5", 5)
        for y in (16, 31):
            self.line([(8, y), (22, y)], "#7A90A8", 3.5, 6)
        self.rect(18, 8, 13, 31, 4, ICE, 3.5)
        self.disc(24.5, 33, 1.8, TEAL)
        for r in (8, 15):
            self.line(arc(29, 23, r, r, -45, 45, 8), SKY, 3, 5.5)

        self.new("wifi-bridge")
        for sign in (-1, 1):
            self.line([(24+sign*13, 26), (24+sign*13, 40)], INK, 6)
            self.line([(24+sign*18, 40), (24+sign*8, 40)], "#9CB5D1", 4, 7)
            self.oval(24+sign*17, 18, 4, 12, ICE, 3.25)
            self.line([(24+sign*14, 18), (24+sign*9, 18)], "#2674A4", 3.5, 6.5)
            for r in (6, 11):
                a = 0 if sign < 0 else 180
                self.line(arc(24+sign*13.5, 18, r, r, a-39, a+39, 8), SKY, 2.4, 4.5)

        self.new("wlan-ctrl")
        p = self.chassis(31, 14, 10, STEEL, SILVER, DARK, 28)
        for x in (-11, -5.5, 0, 5.5, 11):
            self.disc(*p(x, 7, 5), 1.45, (LIME,))
        self.waves(24, 22, 1.1, MINT)

    def monitoring(self):
        self.new("span-port")
        self.jack(4, 5, 22, 19, STEEL)
        self.jack(23, 26, 21, 17, BLUE)
        for path in ([(30, 11), (36, 11), (36, 20)], [(11, 28), (11, 36), (18, 36)]):
            self.line(path, INK, 6.5)
            self.line(path, SKY, 3.5)
        self.poly([(30, 17), (42, 17), (36, 24)], BLUE, 2.5)
        self.poly([(15, 30), (22, 36), (15, 42)], BLUE, 2.5)

        self.new("net-tap")
        self.line([(6, 16), (42, 16)], SKY, 5.5, 8)
        self.line([(24, 21), (24, 37)], AMBER, 5, 8)
        self.rect(14, 7, 20, 18, 4, DARK, 3.25)
        self.line([(18, 14), (30, 14)], SKY, 3)
        self.line([(24, 14), (24, 20)], AMBER, 3)
        self.jack(15, 31, 18, 13, GOLD)

        self.new("snmp-monitor")
        self.rect(4, 5, 40, 28, 3, SILVER, 3.25)
        self.rect(6, 7, 36, 23, 2, DARK)
        self.line([(9, 21), (15, 21), (19, 12), (24, 26), (29, 16),
                   (33, 21), (39, 21)], MINT, 2.75)
        self.line([(24, 33), (24, 40), (8, 40), (40, 40)], INK, 4)
        for x in (9, 24, 39):
            self.rect(x-3.5, 37, 7, 7, 1.25, BLUE, 2.5)

        self.new("snmp-trap")
        self.disc(20, 37, 6, GOLD, 3)
        self.disc(20, 10, 4, ORANGE, 3)
        self.curve((5, 35), [(4, 32, 9, 31, 9, 25), (9, 5, 31, 5, 31, 25),
                             (31, 31, 36, 32, 35, 35)], GOLD, 3.25)
        self.rect(5, 33, 30, 4, 1.75, ORANGE, 2.75)
        self.line([(14, 25), (15, 20), (18, 17)], WHITE, 2.5)
        self.alert(33, 15)

        self.new("netflow")
        for y, left, w, color in ((11, 4, 18, TEAL), (24, 10, 20, BLUE),
                                  (37, 4, 23, PURPLE)):
            self.rect(left, y-3.5, w, 7, 2, color, 3)
            self.line([(left+5, y-2), (left+5, y+2)], WHITE, 1.6)
            self.poly([(w+left+3, y-2), (36, y-2), (36, y-6), (44, y),
                       (36, y+6), (36, y+2), (w+left+3, y+2)], color, 2.75)

        self.new("packet")
        self.rect(3, 12, 42, 24, 3, DARK, 3.5)
        self.rect(5, 14, 9, 20, 1.25, GOLD)
        self.rect(16, 14, 21, 20, 1, BLUE)
        self.rect(39, 14, 4, 20, 1, TEAL)
        for y in (19, 24, 29):
            self.line([(20, y), (32, y)], WHITE, 1.85)


def network_symbols(icon, camera):
    sheet = NetworkSymbols(icon)
    sheet.camera = camera
    sheet.switches()
    sheet.ports()
    sheet.racks()
    sheet.routing()
    sheet.wireless()
    sheet.monitoring()
    return sheet.icons
