"""Isometric A320-200 and ARINC interface symbols for CuBit."""

from math import cos, radians, sin

from field_symbols import Sheet, ICE, BLACK, PAPER
from instruments import BLUE, STEEL, DARK, INK, WHITE

# Centerline lettering for the fixed ARINC identification plates.
GLYPHS = {
    '1': [[(0, 2), (3, 0), (3, 10)], [(0, 10), (6, 10)]],
    '2': [[(0, 2), (1.5, 0), (4.5, 0), (6, 1.5), (6, 3.5), (0, 9), (0, 10), (6, 10)]],
    '4': [[(5, 10), (5, 0), (0, 6), (0, 7), (6.5, 7)]],
    '5': [[(6, 0), (0, 0), (0, 4.5), (4.5, 4.5), (6, 6), (6, 8.5), (4.5, 10), (0, 10)]],
    '6': [[(5.5, 0), (3, 0), (0, 3), (0, 8.5), (1.5, 10), (4.5, 10), (6, 8.5), (6, 6), (4.5, 4.5), (0, 4.5)]],
    '7': [[(0, 0), (6, 0), (1.5, 10)]],
    '8': [[(1.5, 5), (0, 3.5), (0, 1.5), (1.5, 0), (4.5, 0), (6, 1.5), (6, 3.5), (4.5, 5), (1.5, 5), (0, 6.5), (0, 8.5), (1.5, 10), (4.5, 10), (6, 8.5), (6, 6.5), (4.5, 5)]],
    '9': [[(6, 5.5), (1.5, 5.5), (0, 4), (0, 1.5), (1.5, 0), (4.5, 0), (6, 1.5), (6, 7), (3, 10), (.5, 10)]],
    'A': [[(-.5, 10), (2.75, 0), (3.25, 0), (6.5, 10)], [(1, 6.5), (5, 6.5)]],
}


class Aviation(Sheet):
    def a320(self, solo=False):
        """A320-200, gear up. Positive y runs towards the nose.
        The airframe uses metres about mid-length. Thicken small details
        for the icon grid, preserving the same orthographic view throughout.
        """
        s  =  1.085 if solo else .888
        origin  =  (22.1, 27.2) if solo else (22.4, 18.1)
        camera  =  self.camera(*origin)

        def p(x, y, z):
            return camera(x*s, y*s, z*s)

        def panel(vertices, colors, edge=2.35, seam=0):
            pts = [p(*v) for v in vertices]
            if seam:
                self.line(pts+[pts[0]], INK, seam*s)
            self.poly(pts, colors, edge*s)

        def nacelle(side):
            # Intake and fan are concentric circles in the XZ plane.
            x = side*6.24

            def rim(y, r, start=0, end=360, n=16):
                angles = [radians(start+(end-start)*i/n) for i in range(n+1)]
                return [p(x+r*cos(t), y, -2.2+r*sin(t)) for t in angles]
            # Taper the aft fairing into a shorter metallic exhaust section.
            aft = rim(3.4, 1.8, -45, 135, 7)+rim(1.05, 1.29, 135, -45, 7)
            self.poly(aft, ('#B4DBF4', '#354866'), 2.1*s)
            body = rim(6.35, 2.18, -45, 135, 7)+rim(2.61, 2.02, 135, -45, 7)
            self.poly(body, ('#48DBFF', '#0753C3'), 2.35*s)
            self.line([p(x+.86, 5.65, -.55), p(x+.86, 3.18, -.66)], '#89F5FF', .65*s)
            self.poly(rim(6.35, 2.18)[:-1], ICE, 2.35*s)
            self.poly(rim(6.35, 1.57)[:-1], (INK, '#3C5471'))
            self.disc(*p(x, 6.35, -2.2), .51*s, STEEL)

        def main_wing(side):
            def w(a, b, c):
                return (side*a, b, c)
            plan = [w(1.4, 5.35, -.95), w(17.05, -2.75, .77),
                  w(17.05, -4.48, .86), w(6.3, -2.9, -.42), w(1.4, -2.82, -.95)]
            panel(plan, ('#EBF9FF', '#75A9D4'), 2.25, 1.5)
            panel([w(1.4, 5.35, -.95), w(17.05, -2.75, .77), w(17.05, -3.24, .81),
                   w(1.4, 3.9, -.84)], ('#FEFFFF', '#D9F0FF'), 0)
            self.line([p(*w(6.5, -1.82, -.4)), p(*w(15.35, -3.55, .69))], '#5388B7', .64*s)
            panel([w(17.05, -2.72, .77), w(17.05, -4.25, 2.1), w(17.05, -4.63, 2.1),
                   w(17.05, -4.55, .18), w(17.05, -3.83, .08)], BLUE, 2.1)

        def tailplane(side):
            panel([(side*.8, -12.8, .7), (side*6.25, -16.82, 1.85),
                   (side*6.25, -18.15, 1.88), (side*.8, -16.85, .76)],
                  ('#ECFDFF', '#89AFD4'), 2.05, 1.4)

        nacelle(-1)
        main_wing(-1)
        tailplane(-1)

        # Axial profile of the projected round fuselage. Each cubic
        # is given in longitudinal station and apparent cross-section.
        def q(t, h):
            a, b = p(0, t, 0)
            return a+.5*h*s, b+.866025404*h*s

        def skin(start, curves, colors, edge=0):
            self.curve(q(*start), [(*q(a, b), *q(c, d), *q(e, f)) for a, b, c, d, e, f in curves], colors, edge*s)

        skin((-18.785, -.85), [
            (-17, -1.65, -12, -2.55, -8, -2.55),
            (-2, -2.55, 8, -2.55, 13.25, -2.55),
            (16, -2.55, 18.8, -1.15, 18.8, .55),
            (18.8, 1.95, 16.2, 2.55, 13, 2.55),
            (8, 2.55, -3, 2.55, -8, 2.55),
            (-13, 2.55, -18, .42, -18.785, -.85)], ('#267DD1', '#0452AA'), 2.65)
        skin((-18.785, -.85), [
            (-17, -1.65, -12, -2.55, -8, -2.55),
            (-2, -2.55, 8, -2.55, 13.25, -2.55),
            (16, -2.55, 18.8, -1.15, 18.8, .55),
            (18.8, 1.8, 15, 1.42, 12, 1.42),
            (6, 1.42, -3, 1.42, -9, 1.42),
            (-13, 1.42, -17.1, .17, -18.785, -.85)], ('#FFFFFF', '#C2E5F9'))
        self.line([q(-9, -1.77), q(13, -1.77)], WHITE, .91*s)
        self.poly([q(a, b) for a, b in [(17.44, -1.17), (17, -1.57), (15.83, -1.43), (15.12, -.58),
                   (13.91, -.46), (14, 1.04), (15.94, 1.06), (17.1, .04)]], DARK)
        self.line([q(15.36, -.86), q(16.04, .93)], '#A6EDFF', .43*s)
        for t in (12.15, 10.15, 8.15, 6.15, 4.15, 2.15, .15, -1.85, -3.85, -5.85, -7.85, -9.85):
            self.disc(*q(t, .06), .49*s, BLACK)
        tailplane(1)
        panel([(0, -10.65, 2.1), (0, -16.45, 7.45), (0, -18.76, 7.45),
               (0, -17.34, .84), (0, -14.2, .87)], ('#38D9FF', '#0757C9'), 2.45, 1.45)
        panel([(0, -13.8, 2.2), (0, -17.88, 6.09), (0, -17.58, 4.2), (0, -15.4, 2.17)], PAPER, 0)
        nacelle(1)
        main_wing(1)

    def arinc(self, digits, part=''):
        self.new('arinc-'+digits+('p'+part.lower() if part else ''))
        self.a320()
        self.rect(3.75, 29.5, 40.5, 14.25, 3.5, DARK, 3.5)
        if not part:
            for i, c in enumerate(digits):
                x  =  24 + (i-1)*11.4*.945
                for pts in GLYPHS[c]:
                    self.line([(x+(u-3)*.945, 36.625+(v-5)*.945) for u, v in pts],
                              WHITE, 2.25*.945)
            return
        # Condense the engraved number horizontally to keep the full cap height.
        pitch = 7.05 if part == '7A' else 8.35
        start = 24-((2+len(part))*pitch+5.25)/2
        for i, c in enumerate(digits+part):
            x = start+i*pitch+(5.25 if i >= 3 else 0)
            for pts in GLYPHS[c]:
                self.line([(x+(u-3)*.68, 32.125+v*.9) for u, v in pts], WHITE, 2)
        center = start+2.5*pitch+2.625
        self.line([(center-1, 36.625), (center+1, 36.625)], WHITE, 1.75)



def aviation_symbols(icon, camera):
    sheet  =  Aviation(icon)
    sheet.camera = camera
    sheet.new('a320')
    sheet.a320(solo=True)
    sheet.arinc('429')
    sheet.arinc('664', '7')
    sheet.arinc('664', '7A')
    sheet.arinc('717')
    sheet.arinc('818')
    sheet.arinc('825')
    return sheet.icons
