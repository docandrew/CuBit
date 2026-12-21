"""Physical devices for the stock CVIF catalog, in 48-unit isometric space."""
from math import cos, pi, sin
from field_symbols import Sheet, BLACK
from instruments import INK, WHITE, GOLD, DARK, STEEL

SHELL = ("#FFFFFF", "#BCCEE3")
EDGE = ("#8CA6C1", "#445874")
GRAPHITE = ("#39495E", "#0D182C")
JADE = ("#37EC95", "#00845A")


class Hardware(Sheet):
    def cpu(self):
        self.new("cpu")
        p = self.camera(24, 24.65)
        # Each lead bends down outside the ceramic carrier. The carrier
        # masks the inner legs when drawn over them.
        for side in (-1, 1):
            for t in (-8, -4, 0, 4, 8):
                for swap in (False, True):
                    def leg(r, z):
                        return p(t, r*side, z) if swap else p(r*side, t, z)
                    pts = [leg(10, 1), leg(16, 1), leg(16, -3.4)]
                    self.art.line(pts, "#FFF693", 2.25, end_color="#FF940B", grad_dir="v",
                                  silhouette=True, sil_w=4.1)

        def layer(r, z, h, top, left, right):
            a, b, c, d = [p(x, y, z) for x, y in ((-r, -r), (r, -r), (r, r), (-r, r))]
            e, f, g = [(x, y+h) for x, y in (b, c, d)]
            self.poly([d, c, f, g], left, 2.9)
            self.poly([c, b, e, f], right, 2.9)
            self.poly([a, b, c, d], top, 2.9)
            self.line([d, c, b], INK, 1)
            self.line([c, f], INK, .85)

        layer(11.8, 5.6, 6.4, ("#587198", "#293B5D"), DARK, ("#263858", "#10182A"))
        # Cobalt substrate, gold orientation marker and chamfered nickel cap.
        layer(10.35, 6.8, 1.5, ("#59DFFF", "#0C50B6"), ("#1872CB",), ("#103475",))
        self.poly([p(9.5, 9.5, 6.9), p(6.3, 9.5, 6.9), p(9.5, 6.3, 6.9)], GOLD)
        layer(7.45, 9.2, 2.4, SHELL, ("#D9EBFF", "#839FBF"), EDGE)
        self.poly([p(x, y, 9.2) for x, y in
                   ((-7.45, -7.45), (7.45, -7.45), (7.45, -4.5), (-7.45, 3.2))], ("#FFFFFF", "#E0F2FF"))
        self.line([p(-7, 7, 9.2), p(7, 7, 9.2)], WHITE, .75)

    def dimm(self):
        self.new("memory-dimm")
        p = self.camera(4.8, 6.35)

        def panel(vertices, depth=0):
            return [p(u, -depth, -v) for u, v in vertices]

        # Keyed bottom edge, side latch cut-outs, and visible PCB laminate.
        shape = [(0, 0), (42, 0), (42, 6), (40.7, 6), (40.7, 8), (42, 8),
                 (42, 17), (24.5, 17), (24.5, 13.2), (21.5, 13.2), (21.5, 17),
                 (0, 17), (0, 8), (1.3, 8), (1.3, 6), (0, 6)]
        self.poly([p(0, 0, 0), p(0, -2.75, 0), p(42, -2.75, 0), p(42, 0, 0)],
                  ("#CAFFB6", "#2AE09D"), 3.2)
        self.poly([p(42, 0, 0), p(42, -2.75, 0), p(42, -2.75, -17), p(42, 0, -17)],
                  ("#087751", "#043C3B"), 3.2)
        self.poly(panel(shape), JADE, 3.2)
        self.line(panel([(0, 0), (42, 0), (42, 17)]), "#075F55", .8)
        for left, right, n in [(1, 21.3, 8), (24.8, 41, 7)]:
            step = (right-left)/n
            for k in range(n):
                a, b = left + k*step, left + (k+1)*step - .45
                self.poly(panel([(a, 13.1), (b, 13.1), (b, 17), (a, 17)]), GOLD)
        for x in (3.3, 12.6, 21.9, 31.2):
            for u in (x+2, x+5.4):
                self.line(panel([(u, 9), (u, 11.7), (u-1.3, 13)]), "#87F8AE", .75)
            # Extrude the memory packages out of the board.
            a, b, c, d = panel([(x, 2), (x+7.2, 2), (x+7.2, 11), (x, 11)], -1.65)
            e, f, g = panel([(x, 2), (x+7.2, 2), (x+7.2, 11)])
            self.poly([a, e, f, b], ("#869DB2", "#415777"))
            self.poly([b, f, g, c], BLACK)
            self.poly([a, b, c, d], GRAPHITE)
            self.line([a, b], "#A5C3D8", .55)
        self.line(panel([(1, 1), (40, 1)]), "#9EFFBE", .65)

    def gpu(self):
        self.new("gpu-card")
        p = self.camera(4.85, 9.25)

        def front(pts, d=0):
            return [p(u, -d, -h) for u, h in pts]

        # Copper fingers extend below the shroud on the rear board.
        for a, b in ((-.25, 6.5), (8.5, 23.75)):
            self.poly(front([(a, 15), (b, 15), (b, 26.9), (a, 26.9)], 6), GOLD, 2.65)
            for k in range(int(a+2), int(b), 2):
                self.line(front([(k, 16), (k, 26.9)], 6), "#964A0A", .65)
        self.poly(front([(0, 0), (36, 0), (36, 17), (0, 17)], 9), JADE, 3)
        self.poly([p(0, 0, 0), p(0, -8, 0), p(36, -8, 0), p(36, 0, 0)],
                  ("#FFB885", "#FF4C39"), 3.1)
        self.poly([p(36, 0, 0), p(36, -8, 0), p(36, -8, -17), p(36, 0, -17)],
                  ("#B70B36", "#620D37"), 3.1)
        self.poly(front([(0, 0), (36, 0), (36, 17), (0, 17)]), ("#FE5240", "#BC0532"), 3.1)
        self.poly([p(4, -1, 0), p(6, -6.5, 0), p(30, -6.5, 0), p(28, -1, 0)], GRAPHITE)
        for x in range(7, 28, 3):
            self.line([p(x, -1.8, 0), p(x+1.5, -5.7, 0)], "#7F8CA0", 1)
        self.line(front([(0, 0), (36, 0), (36, 17)]), "#701430", .9)
        for k in (4, 7, 10, 13):
            self.line([p(36, -1.5, -k), p(36, -6.5, -k)], INK, 1.45)
        # A pair of axial fans in the same vertical plane as the red shroud.
        for x in (9.75, 26.4):
            def radial(r, a):
                return p(x+r*cos(a), 0, -(8.5+r*sin(a)))
            for r, col in [(8.15, ("#A81332", "#FF7767")), (7.45, ("#080F22", "#20253D"))]:
                self.poly([radial(r, j*pi/8) for j in range(16)], col)
            for j in range(6):
                a = j*pi/3
                self.poly([radial(r, a+t) for r, t in
                           ((1.4, 0), (4.7, .13), (6.45, .42), (6.5, 1.03),
                            (4.3, 1.01), (2, .56))], ("#E4EEFF", "#687F9F"))
            for r, col in [(2.7, BLACK), (1.85, ("#FFDB94", "#FF4637"))]:
                self.poly([radial(r, k*pi/5) for k in range(10)], col)
        self.line(front([(0, -1.5), (0, 20)]), "#D6E7F5", 2.15, 4.5)
        self.line([p(0, 0, 1.5), p(0, -9, 1.5)], WHITE, 2.15, 4.4)

    def usb_plug(self):
        self.new("usb-plug")
        p = self.camera(3.35, 26.35)
        # USB-A plug. The shell, strain relief, stamped holes and trident
        # share one projection, with the opening facing down-left.
        def box(a, b, near, far, top, bottom, lid, nose, side, edge=3):
            A, B, C, D = [p(x, -y, top) for x, y in ((a, near), (b, near), (b, far), (a, far))]
            E, F, G = [p(x, -y, bottom) for x, y in ((a, near), (b, near), (b, far))]
            self.poly([A, B, F, E], nose, edge)
            self.poly([B, C, G, F], side, edge)
            self.poly([A, B, C, D], lid, edge)
            self.line([A, B, C], INK, 1)
            self.line([B, F], INK, .9)

        self.line([p(8, -28, -3), p(8, -34, -3), p(7, -38, -1.4)], "#445877", 5, 7.9)
        self.line([p(7, -28, -1.7), p(7, -34, -1.7), p(6, -38, -.1)], "#8396AA", 1.1)
        box(3.5, 12.5, 26, 32, .4, -6.2, STEEL, DARK, EDGE)
        for v in (28, 30):
            self.line([p(4, -v, .4), p(12.5, -v, .4), p(12.5, -v, -5.8)], INK, .9)
        box(-2, 18, 11, 28, 2.65, -8.2, ("#62E6FF", "#057AEB"),
            ("#2289EE", "#183F94"), ("#116DCD", "#092E85"), 3.35)
        self.line([p(18, -13, -5.6), p(18, -26, -5.6)], "#54C9FF", 1.15)

        def cap(x, v):
            return p(x, -v, 2.7)

        # Trident cut into the lid, pointed toward the connector.
        self.line([cap(8, 25), cap(8, 15)], WHITE, 1.65)
        self.line([cap(8, 23), cap(3.8, 20), cap(3.8, 18)], WHITE, 1.5)
        self.line([cap(8, 21), cap(12.2, 18.8), cap(12.2, 16.8)], WHITE, 1.5)
        self.poly([cap(5.7, 16), cap(8, 12.8), cap(10.3, 16)], (WHITE,))
        for x, v, r in ((8, 24, 1.95), (3.8, 17.9, 1.5)):
            self.poly([cap(x+r*cos(t*pi/6), v+r*sin(t*pi/6)) for t in range(12)], (WHITE,))
        self.poly([cap(x, v) for x, v in ((10.9, 15.6), (13.6, 15.6), (13.6, 18.3), (10.9, 18.3))], (WHITE,))
        box(0, 16, 0, 11, 0, -6.8, SHELL, GRAPHITE, EDGE, 3.1)
        self.poly([p(x, 0, z) for x, z in ((1, -1), (15, -1), (15, -5.8), (1, -5.8))], BLACK)
        self.poly([p(x, 0, z) for x, z in ((1.3, -3.3), (14.7, -3.3), (14.7, -5.55), (1.3, -5.55))],
                  ("#42CBFF", "#156BE4"))
        self.line([p(0, 0, -6.8), p(16, 0, -6.8)], "#BED6EF", 1)
        for x in (2.8, 9.75):
            self.poly([p(u, -v, 0) for u, v in ((x, 4), (x+3.55, 4), (x+3.55, 7.6), (x, 7.6))],
                      GRAPHITE)

    def usb_port(self):
        self.new("usb-port")
        p = self.camera(3.6, 14.35)
        width, depth, height = 29, 18, 15.8

        def front(points):
            return [p(u, 0, -v) for u, v in points]

        def lid(points):
            return [p(u, -v, 0) for u, v in points]

        def end(points):
            return [p(width, -u, -v) for u, v in points]

        # Folded stainless shield, with two spring retainers punched
        # into the lid and a recessed latch on the visible side wall.
        self.poly(end([(0, 0), (depth, 0), (depth, height), (0, height)]),
                  ("#A6BCD3", "#4C6588"), 3.25)
        self.poly(lid([(0, 0), (width, 0), (width, depth), (0, depth)]),
                  ("#FFFFFF", "#AFC3DF"), 3.25)
        self.poly(lid([(0, 0), (width, 0), (width, 2.2), (0, 2.2)]), (WHITE,))
        for x in (5.4, 17.6):
            self.poly(lid([(x, 4), (x+6, 4), (x+6, 14.4), (x, 14.4)]), GRAPHITE)
            self.poly(lid([(x+.85, 6.6), (x+5.15, 6.6), (x+5.15, 14.5), (x+.85, 14.5)]),
                      ("#E0EAF7", "#839AB9"))
            self.line(lid([(x+1.2, 6.6), (x+4.8, 6.6)]), WHITE, .85)
        self.poly(end([(4.2, 5), (14, 5), (14, 10.7), (4.2, 10.7)]), GRAPHITE)
        self.poly(end([(6.1, 6), (14.25, 6), (14.25, 9.75), (6.1, 9.75)]), EDGE)
        self.line(end([(2, 1), (16.7, 1)]), "#D7ECFF", .8)

        # Leave the opening dark around a separate blue insulator.
        # The lower edge and left wall show the depth of the receptacle.
        self.poly(front([(0, 0), (width, 0), (width, height), (0, height)]),
                  ("#F7FCFF", "#9FB7D1"), 3.2)
        self.line(front([(0, 0), (width, 0), (width, height)]), "#415878", 1)
        self.line(end([(0, 0), (depth, 0)]), INK, 1)
        self.poly(front([(1.7, 1.8), (27.3, 1.8), (27.3, 14), (1.7, 14)]),
                  ("#030A19", "#14223B"))
        self.poly(front([(1.7, 1.8), (5.1, 1.8), (5.1, 10.5), (1.7, 14)]), ("#364765", "#172942"))
        self.poly(front([(1.7, 14), (5.1, 10.5), (27.3, 10.5), (27.3, 14)]),
                  ("#233450", "#52698A"))
        self.poly(front([(4.1, 3.45), (26.3, 3.45), (26.3, 7.75), (4.1, 7.75)]),
                  ("#28CEFF", "#0964E8"))
        self.poly(front([(4.1, 7.75), (26.3, 7.75), (27.2, 6.85), (27.2, 8.6),
                         (6.2, 8.6)]), ("#06399F",))
        self.line(front([(4.3, 3.6), (26, 3.6)]), "#72EDFF", .75)
        for x in (6.7, 11.5, 16.3, 21.1):
            self.poly(front([(x, 11.9), (x+2.15, 11.9), (x+4.5, 9.55), (x+2.35, 9.55)]), GOLD)
        self.line(front([(1.25, 14.7), (27.7, 14.7)]), "#F0FAFF", .8)

    def mouse(self):
        self.new("mouse")
        # The lower hull and upper shell have different profiles. The
        # split between the buttons follows the crown down to the nose.
        self.curve((3.6, 27), [
            (4, 20, 17, 11, 26, 8), (37, 5, 45, 13, 44.4, 24),
            (44.1, 31, 38.3, 34.6, 28, 40.4), (19, 45.4, 10, 42.8, 5.2, 36.3),
            (3.7, 34, 3.1, 30, 3.6, 27)], GRAPHITE, 3.35)
        self.curve((4.1, 28), [
            (4, 23, 15, 12, 26, 8), (37, 4.5, 45.5, 15.5, 44, 23.3),
            (43.5, 28.5, 38, 32, 29, 37.6), (19, 43.8, 8, 39, 4.1, 32.1),
            (3.5, 31, 3.8, 29, 4.1, 28)], ("#667D99", "#27384B"))
        self.curve((3.6, 27.8), [
            (4.2, 21.5, 14.8, 12.2, 22, 8.3), (31, 3.4, 41.4, 8.7, 43.7, 16.2),
            (46.2, 24.6, 39, 29.1, 28, 35.7), (20.2, 40.3, 10.7, 37.6, 5.5, 32.6),
            (4.2, 31.4, 3.5, 29.6, 3.6, 27.8)], ("#FCFFFF", "#829AB5"), 2.9)
        self.curve((4.1, 26.4), [
            (5, 21.5, 15, 12, 22, 8.3), (30, 3.5, 38.4, 8.1, 40.3, 14.5),
            (42, 21.5, 34, 26.3, 24.5, 31.4), (15.4, 36, 4.4, 31.6, 4.1, 26.4)],
            ("#FFFFFF", "#CCD8E5"))

        def seam(start, segments, color, width):
            path = [dict(kind="Cubic_To", cx1=a, cy1=b, cx2=c, cy2=d, x=x, y=y)
                    for a, b, c, d, x, y in segments]
            self.art.bezier_stroke(*start, path, color, width)

        seam((11.3, 16.75), [(20.2, 14, 32.4, 22.4, 30.1, 34.35)], "#354C65", 1.45)
        seam((12, 36.5), [(10.8, 31.6, 14.3, 27.2, 23.7, 19.2)], INK, 1.65)
        seam((14.7, 27.4), [(16.3, 25.3, 18.3, 23.6, 20.8, 21.7)], "#182533", 6)
        seam((14.7, 26.4), [(16, 23.8, 18.6, 21.5, 20.5, 21.5)], "#0274CE", 3.95)
        seam((14.4, 25.9), [(15.8, 23.5, 17.9, 21.9, 19.6, 21.1)], "#64EBFF", 1.55)
        for x, y in ((15.7, 24), (17.6, 22.2)):
            self.line([(x, y), (x+1.9, y+1.45)], "#114B85", .72)
        seam((15, 39.6), [(19.3, 41.2, 24, 40.1, 28.25, 37.45)], "#51D4FF", 1.1)


    def deck(self, ox, oy):
        # Same keyboard tilt as osk, with height along the deck normal.
        p = self.camera(ox, oy)

        def project(x, y, z=0):
            return p(x, .923*y + .385*z, .923*z - .385*y)
        return project

    @staticmethod
    def corners(x, y, w, h, r):
        return [(x+r, y), (x+w-r, y), (x+w, y+r), (x+w, y+h-r),
                (x+w-r, y+h), (x+r, y+h), (x, y+h-r), (x, y+r)]

    def slab(self, p, x, y, w, d, z, height, lid, front, side, r=1, edge=3):
        corners = self.corners(x, y, w, d, r)
        top = [p(u, v, z) for u, v in corners]
        base = [p(u, v, z-height) for u, v in corners]
        self.poly(base, side, edge)
        self.poly(base[1:7] + top[6:0:-1], side, edge)
        self.poly([top[4], top[5], base[5], base[4]], front)
        self.poly(top, lid, edge)
        return top

    def ring(self, plane, x, y, radius, colors, edge=0):
        self.poly([plane(x+radius*cos(j*pi/8), y+radius*sin(j*pi/8))
                   for j in range(16)], colors, edge)

    def touchpad(self):
        self.new("touchpad")
        p = self.deck(20, 5.25)
        rim = self.slab(p, 0, 0, 29, 22.75, 0, 3, SHELL, EDGE, GRAPHITE, 2, 3.25)
        self.line(rim[2:7], "#3C536C", .95)
        for inset, col in ((1.2, GRAPHITE), (2.25, ("#DAF8FF", "#75B5EE"))):
            self.poly([p(x, y) for x, y in self.corners(
                inset, inset, 29-2*inset, 22.75-2*inset, 1)], col)
        self.poly([p(x, y) for x, y in [(2.25, 3.25), (3.25, 2.25), (23, 2.25),
                                         (7, 16), (2.25, 16)]], ("#F3FFFF", "#AFE0FF"))
        self.poly([p(x, y) for x, y in self.corners(1.2, 15.8, 26.6, 5.75, .75)], GRAPHITE)
        for x in (2.1, 15.1):
            self.poly([p(u, v) for u, v in self.corners(x, 16.85, 11.8, 3.8, .5)], STEEL)
            self.line([p(x+.55, 17.1), p(x+11.25, 17.1)], WHITE, .85)

    def trackball(self):
        self.new("trackball")
        # Low, sculpted palm rest with two paddles cupping the socket.
        self.curve((3.5, 22), [
            (4, 12, 21, 5, 32, 8), (41, 10, 46, 18, 44.25, 27),
            (43, 32.5, 34, 39, 26, 42.5), (19, 46, 7, 41, 4, 33),
            (3, 30, 3, 25, 3.5, 22)], GRAPHITE, 3.15)
        self.curve((3.6, 22), [
            (4, 12, 21, 5, 32, 8), (41, 10, 46, 18, 44, 24),
            (42, 30, 33, 36, 25, 39.3), (18, 42.5, 7, 37, 4, 30),
            (3, 27, 3, 25, 3.6, 22)], ("#99AFCA", "#364E67"))
        self.curve((4, 20), [
            (7, 11, 23, 5, 33, 8.5), (43, 12, 47.25, 21, 41.75, 26.5),
            (36, 33, 25, 38.25, 20, 38.25), (10, 38.25, 1, 27.75, 4, 20)],
            ("#FFFFFF", "#B6CAE0"), 2.8)
        self.line([(6, 16), (15, 22), (23, 25), (34, 33)], INK, 1.45)
        self.line([(11.5, 35.6), (21, 26)], INK, 1.6)
        self.oval(24.5, 22, 16.1, 11.2, ("#35435B", "#516D91"))
        self.oval(24.5, 21.75, 14.8, 10.25, ("#020917", "#112544"))
        self.oval(24.5, 22, 13.4, 8.75, ("#041228", "#1EBEFF"))
        self.disc(24.5, 16.75, 12.85, ("#30DFFF", "#092FAD"), 3.1)
        self.curve((12.2, 20), [
            (9.7, 9.5, 21, .6, 30.75, 5.8), (40, 12, 33, 21.5, 27, 23),
            (19, 25, 13.3, 24.25, 12.2, 20)], ("#78F6FF", "#0863F0"))
        self.curve((16, 12.7), [
            (17, 9.1, 20.1, 7.1, 23, 7), (26, 7, 25.6, 9.7, 23, 10.25),
            (20, 11.2, 19.4, 14, 17.6, 14.25), (16.5, 14.5, 15.8, 13.8, 16, 12.7)],
            (WHITE,))
        self.disc(16.25, 17, 1.05, ("#B0F4FF",))
        self.curve((23, 27.5), [(29, 27, 34, 23, 35.5, 17.5),
                                (35.5, 24, 29.25, 29.25, 23, 27.5)], ("#5AE7FF",))

    def trackpoint(self):
        self.new("trackpoint")
        p = self.deck(22.25, 25.9)
        # The three adjacent keycaps locate the stick without a full keyboard.
        glyphs = {
            "G": [[(2.1, -2.7), (1, -3.2), (-1.4, -3.2), (-2.5, -2),
                   (-2.5, 2), (-1.4, 3), (2.2, 3), (2.2, .25), (.25, .25)]],
            "H": [[(x, -3), (x, 3)] for x in (-2.25, 2.25)] + [[(-2.25, 0), (2.25, 0)]],
            "B": [[(-2, -3), (1.2, -3), (2.3, -2.1), (2.3, -.8), (1, 0), (-2, 0),
                   (1, 0), (2.4, 1), (2.4, 2.1), (1.4, 3), (-2, 3), (-2, -3)]],
        }
        for x, y, key in ((-7.4, -6.6, "G"), (7.4, -6.6, "H"), (0, 8.6, "B")):
            top = self.slab(p, x-6.5, y-6.25, 13, 12.5, 4.4, 5.4,
                            ("#68788E", "#2B374D"), GRAPHITE, ("#131D30",), 1.45, 3.05)
            self.line(top[7:] + top[:2], "#A9BDCC", .75)
            self.line(top[2:7], "#121F32", .85)
            for path in glyphs[key]:
                self.line([p(x*1.12+u, y*1.16+v, 4.4) for u, v in path], WHITE, 1.4)
        self.oval(22, 25.75, 7.1, 5.25, ("#0A0E1A",))
        self.curve((14.55, 21.2), [
            (15, 15, 26.5, 14.9, 27.4, 20.5), (27.75, 22, 28.5, 24, 28.4, 25.2),
            (28, 31.5, 16.75, 30.75, 16, 26), (15.5, 24, 14.75, 22.6, 14.55, 21.2)],
            ("#FD202C", "#970421"), 2.5)
        self.oval(20.95, 21.1, 6.5, 5.2, ("#FF8472", "#FA091C"))
        for row in range(-2, 3):
            for col in range(-2, 3):
                dx, dy = 2.15*col + 1.1*(row % 2), 1.75*row
                if dx*dx + 1.5*dy*dy < 24:
                    self.disc(21+dx, 21+dy, .68, ("#A70011", "#FF7962"))

    @staticmethod
    def fan_view(ox, oy):
        # A shallower elevation keeps the vertical impeller open to view.
        def project(x, y, z):
            return ox+.906*x-.423*y, oy+.158*x+.339*y-.927*z
        return project

    def rotor(self, p, size, depth, rgb=False):
        def face(x, y):
            return p(x, 0, -y)

        def polar(r, a):
            return face(size*(.5+r*cos(a)), size*(.5+r*sin(a)))

        outline = self.corners(0, 0, size, size, size*.075)
        front = [face(x, y) for x, y in outline]
        back = [p(x, -depth, -y) for x, y in outline]
        self.poly(back, GRAPHITE, 3)
        self.poly(back[7:]+back[:5]+front[4::-1]+front[7:], EDGE, 3)
        self.poly([front[2], back[2], back[3], front[3]], DARK)
        self.line([front[1], back[1]], "#CFE6F9", .85)
        self.poly(front, GRAPHITE if rgb else STEEL, 3.15)
        self.line(front[7:]+front[:4], "#18283B", 1)
        self.line([front[5], front[4], front[3]], "#829AB6", .8)
        for x in (.09, .91):
            for y in (.09, .91):
                self.ring(face, size*x, size*y, .049*size, EDGE if rgb else SHELL)
                self.ring(face, size*x, size*y, .031*size, BLACK)
        self.ring(face, size/2, size/2, .459*size, ("#060D1A", "#24314A"))
        spectrum = ["#FC2B66", "#FF9018", "#FAF941", "#48EF6E",
                    "#0BF8FC", "#347EFF", "#9139FF", "#FF42DA"]
        if rgb:
            for j, color in enumerate(spectrum):
                a = j*pi/4 - .35
                self.poly([polar(r, a+t) for r, angles in
                           ((.451, [0, .205, .41, .615, .81]), (.383, [.81, .615, .41, .205, 0]))
                           for t in angles], (color, spectrum[(j+1) % 8]))
        # The blade tip and trailing edge share the same circular sweep.
        for j in range(7):
            a = j*2*pi/7
            k = .85 if rgb else 1
            col = ("#F8F6FF", spectrum[(j+1) % 8]) if rgb else ("#7DEAFF", "#0061C9")
            def tip(r, t):
                return polar(k*r, a+t)
            self.curve(tip(.09, 0), [
                tip(.26, -.26) + tip(.395, .02) + tip(.409, .14),
                tip(.438, .34) + tip(.42, .81) + tip(.378, .73),
                tip(.26, .42) + tip(.18, .4) + tip(.105, .65)], col)
            self.line([tip(.19, -.07), tip(.28, -.045), tip(.36, .055)], "#DBFBFF", .65)
        for r, col in ((.159, BLACK), (.126, STEEL), (.078, GRAPHITE)):
            self.ring(face, size/2, size/2, size*r, col)

    def fans(self):
        for rgb in (False, True):
            self.new("rgb-fan" if rgb else "case-fan")
            self.rotor(self.fan_view(5.65, 6.15), 36, 9.5, rgb)

        self.new("cpu-cooler")
        p = self.fan_view(6.15, 11.7)
        copper = ("#FFD784", "#E9540C")
        self.slab(p, 5, -19, 18, 15, -28, 5, STEEL, EDGE, DARK)
        for x in (7, 14, 21):
            self.art.line([p(x, -18, -21), p(x, -18, -28), p(x, -8, -32), p(x, -3, -32), p(x, -2, -31), p(x, -2, -25)],
                          "#FFCF64", 3, end_color="#E84D0B", grad_dir="v", silhouette=True, sil_w=5)
        # Fin stack and the exposed heat-pipe ends on the top plate.
        self.slab(p, 0, -25, 28, 20, 0, 25, SHELL, DARK, GRAPHITE, 1.1)
        for i in range(1, 13):
            h = -i*2
            self.line([p(28, -5, h), p(28, -24, h)], "#AEC5DE", 1)
        for x in (5, 14, 23):
            for y in (-20, -11):
                u, v = p(x, y, 0)
                self.oval(u, v, 1.9, .95, copper, 1.5)
        self.rotor(p, 28, 5.75)

    def rgb_control(self):
        self.new("rgb-control")
        p = self.deck(27.5, 4.2)
        rim = self.slab(p, 0, 0, 18.75, 31.5, 0, 4, GRAPHITE, EDGE, DARK, 2, 3.35)
        self.line(rim[2:7], "#92A9CA", .9)
        self.line(rim[7:]+rim[:2], "#D6E8F7", .9)
        # Twelve color sectors around the remote's white selector.
        wheel = ["#FF222D", "#FF6A1C", "#FFAE14", "#FEFE2C", "#B2FF18", "#15F969",
                 "#24FFE0", "#13CFFF", "#2F60FF", "#8939FF", "#F332DC", "#FF1463"]
        for j, color in enumerate(wheel):
            a = j*pi/6 - pi/2
            self.poly([p(9.375+r*cos(a+t), 10+r*sin(a+t))
                       for r, t in ((7.3, 0), (7.3, .27), (7.3, .55), (3.5, .55),
                                    (3.5, .27), (3.5, 0))], (color,))
        self.ring(p, 9.375, 10, 2.6, SHELL)
        for y, cols in ((20.65, ("#FF394F", "#50FF7A", "#29B2FF")), (26.4, (WHITE, WHITE, WHITE))):
            for x, col in zip((4.1, 9.375, 14.65), cols):
                self.ring(p, x, y+.65, 2.27, ("#0A1021",))
                self.ring(p, x, y, 2.05, SHELL if col == WHITE else (col,))
        self.line([p(3.1, 26.4), p(5.1, 26.4)], INK, .8)
        self.line([p(13.65, 26.4), p(15.65, 26.4)], INK, .8)
        self.line([p(14.65, 25.4), p(14.65, 27.4)], INK, .8)

    def motherboard(self):
        self.new("motherboard")
        p = self.deck(23.35, 6.2)
        rim = self.slab(p, 0, 0, 24.5, 26, 0, 2.25, ("#35EDB0", "#068768"),
                        ("#016858",), ("#003B45",), .85)
        self.line(rim[2:7], "#003F4C", .9)
        for x in (1.6, 22.9):
            for y in (1.55, 24.45):
                self.ring(p, x, y, 1, GOLD)
                self.ring(p, x, y, .5, BLACK)
        for x in (7, 9, 11, 13):
            self.line([p(x, 11), p(x, 14), p(x-2, 16), p(x-2, 22)], "#8FEAA0", .55)

        # Rear I/O, socket, two DIMM channels, two PCIe slots and chipset.
        for y, depth in ((2.75, 5.5), (9, 4.75), (14.5, 4.5)):
            self.slab(p, .55, y, 4, depth, 4.75, 4.75, SHELL, EDGE, DARK, .45, 1.3)
        for x, y, w, d, h, top in (
                (6, 3.25, 10.4, 10, 1.6, GRAPHITE), (7.15, 4.4, 8.1, 7.7, 2.7, GOLD),
                (7.85, 5.1, 6.7, 6.3, 3.45, SHELL), (18, 2.8, 1.65, 14.5, 2.6, ("#63DFFF",)),
                (21, 2.8, 1.65, 14.5, 2.6, ("#217BFF",)), (16.6, 19, 5.4, 4.6, 1.7, GRAPHITE),
                (4, 17.7, 11, 1.9, 2, SHELL), (4, 21.45, 11, 1.9, 2, SHELL)):
            self.slab(p, x, y, w, d, h, h, top, DARK, GRAPHITE, .3, .95)
        for y in (18.65, 22.4):
            self.line([p(5, y, 2), p(14, y, 2)], "#4D688A", .65)

    def cdrom(self):
        self.new("cdrom")
        p = self.camera(27.1, 8.25)
        self.slab(p, 0, 0, 21.5, 16, 0, 10.25, SHELL, GRAPHITE, EDGE, 1)
        self.line([p(0, 16, 0), p(21.5, 16, 0), p(21.5, 0, 0)], INK, 1)
        for u in (3, 5, 7):
            self.line([p(u, 3, 0), p(u, 9, 0)], "#869AB5", 1.05)
        self.line([p(21.5, 3, -5), p(21.5, 13, -5)], "#536785", 1.3)
        self.line([p(2, 16, -4), p(19.5, 16, -4)], "#080E19", 4.8)
        self.slab(p, 1.25, 15.75, 19, 14.75, -3.65, 2.5, DARK, EDGE, GRAPHITE, 1.25, 2.5)
        self.line([p(3, 30.5, -3.7), p(18, 30.5, -3.7)], "#A9BFD5", .8)
        self.line([p(15, 30.5, -5), p(17, 30.5, -5)], "#69FD8B", 1)
        # A partly ejected optical disc, with two diffracted bands.
        def disc(x, y):
            return p(x, y, -3)
        self.ring(disc, 10.75, 23, 9, BLACK)
        self.ring(disc, 10.75, 23, 8.45, ("#D8FAFF", "#978AFB"))
        for i in range(2):
            for j, color in enumerate(("#74E6FF", "#8BFFCB", "#FFF597", "#FFABB1", "#FB92FF")):
                a = i*pi+j*.205-.54
                self.poly([disc(10.75+r*cos(a+t), 23+r*sin(a+t))
                           for r, t in ((1, 0), (8.4, 0), (8.4, .22), (1, .22))], (color,))
        for r, col in ((3.25, (WHITE,)), (2.6, EDGE), (1.7, BLACK)):
            self.ring(disc, 10.75, 23, r, col)

    def disk_cloner(self):
        self.new("disk-cloner")
        camera = self.camera(22, 9.5)

        def p(x, y, z):
            return camera(.90*x, .90*y, .79*z)

        self.slab(p, 0, 0, 25.5, 21, -8.5, 10, DARK, GRAPHITE, ("#354867", "#101A2C"), 2)
        self.slab(p, 0, 0, 25.5, 21, -7.5, 2, STEEL, SHELL, EDGE, 2)
        # Twin bays. Each cartridge masks the lower part of its neighbor.
        for y, h, c in ((2, 10, ("#18D7FF", "#134BE1")), (10.2, 6.5, ("#FFC343", "#FA5F09"))):
            self.poly([p(x, v, -7.5) for x, v in self.corners(1.25, y-.8, 23, 7.6, .75)], BLACK)
            self.slab(p, 2.75, y, 20, 5.45, h, h+7.5, SHELL, c, DARK, .65, 2.55)
            self.line([p(3.4, y+5.45, h), p(22, y+5.45, h)], INK, .9)
            self.poly([p(x, y+5.45, h-z) for x, z in self.corners(5.75, 2, 14, 8, .55)], SHELL)
            for z, w in ((4.25, 9.5), (6.5, 6)):
                self.line([p(8, y+5.45, h-z), p(8+w, y+5.45, h-z)], "#4F6888", 1)
        for i in range(4):
            x = 4.2 + i*3.05
            self.line([p(x, 21, -12.8), p(x, 21, -15)], "#59FF8F" if i < 3 else "#5D7B9B", 1.7)
        self.line([p(18, 21, -13.7), p(21, 21, -13.7)], "#24C5FF", 2.8)
        self.line([p(25.5, 5, -13.8), p(25.5, 15, -13.8)], WHITE, 1.7)
        self.line([p(25.5, 12, -11), p(25.5, 15, -13.8), p(25.5, 12, -16.6)], WHITE, 1.7)

    def nvme(self):
        self.new("nvme")
        p = self.deck(33.5, 4.5)
        self.slab(p, 0, 0, 12.25, 38, 0, 1.7, JADE,
                  ("#125B4C",), ("#064441",), .7)
        # Gold fingers split around the M key at the connector end.
        for a, b, count in ((.1, 8.45, 7), (9.75, 12.15, 2)):
            for k in range(count):
                x = a+k*(b-a)/count
                self.poly([p(x, 33.65), p(x+.95, 33.65), p(x+.95, 38), p(x, 38)], GOLD)
        self.line([p(9.1, 35), p(9.1, 38)], INK, 1.15)
        self.ring(p, 6.1, 1.85, 1.8, GOLD)
        self.ring(p, 6.1, 1.85, .98, BLACK)
        for x in (1.2, 3.65, 8.6, 11):
            self.line([p(x, 31.8), p(x, 28), p(6, 21)], "#AEF3AC", .65)
        for y, length in ((5, 8.25), (14.5, 8.25), (24.35, 6.45)):
            lid = self.slab(p, 1.6, y, 9, length, 1.65, 1.65,
                            GRAPHITE if y < 24 else STEEL, DARK, BLACK, .55, 1.15)
            self.line(lid[:2], "#8BA2BC" if y < 24 else WHITE, .7)
        for y in (6.5, 9, 16, 18.5, 26):
            self.line([p(11.45, y), p(11.45, y+1)], "#FDF2B2", .85)

    def drive_plane(self, oy):
        # Both drives rest horizontally, with the connector edge toward us.
        project = self.camera(27.3, oy)

        def p(x, y, z=0):
            return project(x, y, z)
        return p

    def ssd(self):
        self.new("ssd")
        p = self.drive_plane(9.5)
        self.slab(p, 0, 0, 20.5, 28.5, 0, 4.6, GRAPHITE, DARK, EDGE, 1.5, 3.35)
        self.line([p(20.5, 27, 0), p(20.5, 1.5, 0)], "#A2B2CA", .9)
        for a, w in ((2.5, 9), (13.5, 4.8)):
            self.line([p(a, 28.5, -2.3), p(a+w, 28.5, -2.3)], "#09131D", 2.8)
            self.line([p(a, 28.5, -2.3), p(a+w, 28.5, -2.3)], "#FFBE30", 1.35)
        self.poly([p(x, y) for x, y in self.corners(1.6, 5, 17.3, 18.5, 1.25)],
                  ("#23D8FF", "#0345BF"))
        self.poly([p(1.6, 19), p(18.9, 9.25), p(18.9, 6.25),
                   p(17.65, 5), p(2.85, 5), p(1.6, 6.25)], ("#47EBFF", "#0F90F4"))
        for x in (2.5, 18):
            for y in (2.7, 25.8):
                self.ring(p, x, y, .85, STEEL)
        for x in (3.75, 8.55):
            self.line([p(x+3.05, 11.4), p(x, 11.4), p(x, 14.25), p(x+3.05, 14.25),
                       p(x+3.05, 17.1), p(x, 17.1)], WHITE, 1.35)
        self.line([p(x, y) for x, y in ((13.5, 17.1), (13.5, 11.4), (15.6, 11.4),
                                        (17, 12.8), (17, 15.7), (15.6, 17.1), (13.5, 17.1))],
                  WHITE, 1.35)

    def hdd(self):
        self.new("hdd")
        p = self.drive_plane(8.8)
        self.slab(p, 0, 0, 20.8, 28.25, 0, 6, STEEL, GRAPHITE, DARK, 1.55, 3.15)
        self.poly([p(x, y) for x, y in self.corners(1, 1, 18.8, 26.25, 1.8)], GRAPHITE)
        for r, col in ((9.2, BLACK), (8.65, ("#FFFFFF", "#80ACDD")),
                       (7.75, ("#ABDCF4", "#F3FCFF")), (6.85, STEEL)):
            self.ring(p, 10.4, 10.5, r, col)
        for a in (.1, .1+pi):
            self.poly([p(10.4+r*cos(a+t), 10.5+r*sin(a+t))
                       for r, t in ((1, 0), (8.5, 0), (8.5, .48), (1, .48))], (WHITE,))
        for r, col in ((3.45, GRAPHITE), (2.6, SHELL), (1.25, DARK)):
            self.ring(p, 10.4, 10.5, r, col)
        self.ring(p, 5.5, 22.4, 3.75, ("#FFBB42", "#EA4E07"))
        self.ring(p, 5.5, 22.4, 2.2, GRAPHITE)
        # Tapered actuator and pivot above the platter.
        self.line([p(14.5, 22), p(15.7, 18), p(13, 13.65)], INK, 4.65)
        self.poly([p(x, y) for x, y in [(12, 22.5), (14.1, 17.8), (12.35, 12.5),
                                        (17.55, 17.25), (17, 23)]], SHELL)
        for r, col in ((3.65, BLACK), (2.85, STEEL), (1.35, DARK)):
            self.ring(p, 14.35, 22.6, r, col)
        self.line([p(2.5, 28.25, -3), p(12, 28.25, -3)], "#0A101C", 3)
        self.line([p(3, 28.25, -3), p(11.5, 28.25, -3)], "#F9AE35", 1.4)
        self.line([p(16, 28.25, -3), p(17.5, 28.25, -3)], "#70FF96", 1.55)

    def kvm(self):
        self.new("kvm")
        p = self.camera(18.65, 5.8)
        rim = self.slab(p, 0, 0, 30.5, 18, 0, 12.25, ("#647FA3", "#25324C"),
                        GRAPHITE, DARK, 1.1, 3.35)
        self.line(rim[2:7], "#0C1C30", 1)
        self.line([p(1.25, 17.25, 0), p(29.2, 17.25, 0)], "#96AEC6", .7)
        for points in ([(4.25, 4), (4.25, 11)], [(9, 4), (4.25, 7.5), (9, 11)],
                       [(11.75, 4), (14.5, 11), (17.25, 4)],
                       [(20, 11), (20, 4), (23.25, 8.25), (26.5, 4), (26.5, 11)]):
            self.line([p(x, y, 0) for x, y in points], WHITE, 1.65)

        # Two D-sub sockets, active input lamp and a side selector.
        for x in (8, 22.5):
            def port(u, v):
                return p(x+u, 18, -v)
            for w, a, b, col in ((6.5, 2.4, 10, SHELL), (5.65, 3.2, 9.15, BLACK),
                                  (4.95, 3.95, 8.4, ("#38DCFF", "#075BEF"))):
                self.poly([port(u, v) for u, v in
                           [(-w+.7, a), (w-.7, a), (w, a+.9), (w-1.1, b),
                            (1.1-w, b), (-w, a+.9)]], col)
            for row in (0, 1):
                for k in range(4-row):
                    self.disc(*port(2.1*(k-1.5+.5*row), 5.25+row*1.85), .49, BLACK)
            self.line([p(x-1.75, 14.4, 0), p(x+1.75, 14.4, 0)], INK, 2.7)
            self.line([p(x-1.75, 14.4, 0), p(x+1.75, 14.4, 0)],
                      "#66FF61" if x == 8 else "#8B9DB4", 1.5)
        for x, r, col in ((30.5, 4.3, BLACK), (31.5, 3.4, ("#FF7523", "#A9320F")),
                          (32.4, 3.1, GOLD)):
            self.ring(lambda u, v: p(x, u, -v), 9, 6.2, r, col)

    def video_connectors(self):
        # Plugs and receptacles share the same mating profile. A lower
        # camera keeps the contacts visible on these very shallow faces.
        for kind in ("hdmi", "dp", "dvi", "vga", "usb-c"):
            self.video_connector(kind, plug=True)
            self.video_connector(kind, plug=False)

    def video_connector(self, kind, plug):
        self.new(kind + ("-plug" if plug else "-port"))
        screws = kind in ("dvi", "vga")
        blue = ("#53BFFF", "#1243C7")
        accent = {"hdmi": ("#FF8242", "#DB1C24"), "dp": ("#5CFFF1", "#0D928C"),
                  "usb-c": ("#D88CFF", "#6225D9"), "dvi": SHELL, "vga": blue}[kind]
        ox, oy = ((13.75, 32.75) if screws else (14.25, 32.75)) if plug else (18.5, 28.25)

        def p(x, y, z=0):
            return ox+.8*x-.64*y, oy+.4*x+.5*y-.89*z

        def face(x, y):
            return p(x, 0, -y)

        def profile(w, h):
            if kind == "usb-c":
                return [(s*(w-h)+h*cos(a), h*sin(a)) for s in (1, -1)
                        for a in [(j/7-.5)*pi+(0 if s == 1 else pi) for j in range(8)]]
            if screws:
                return [(-w+1, -h), (w-1, -h), (w, -h+1.25), (w-1.55, h-1),
                        (w-2.65, h), (-w+2.65, h), (1.55-w, h-1), (-w, 1.25-h)]
            if kind == "dp":
                return [(-w, -h), (w, -h), (w, h-5.5), (w-5.5, h), (-w, h)]
            return [(-w, -h), (w, -h), (w, h-3.75), (w-3.75, h),
                    (-w+3.75, h), (-w, h-3.75)]

        if plug:
            width = 29 if screws else 26
            height = 17 if screws else 15
            self.line([p(0, -24), p(0, -38), p(-3, -44)], "#273D55", 6.25, 9.5)
            self.line([p(-1, -26, 1.5), p(-1, -38, 1.5), p(-4, -44, 1.5)], "#7188A3", 1.35)
            self.slab(p, -5, -33, 10, 10, 4.8, 9.6, EDGE, GRAPHITE, DARK, 1, 2.7)
            for d in (28, 30.5):
                self.line([p(-4, -d, 4.8), p(5, -d, 4.8), p(5, -d, -4)], INK, 1.25)
            z = height/2

            def thumb_screw(side):
                x = side*13.2
                self.line([p(x, -17), p(x, -4)], "#E6EAF1", 2.25, 3.5)
                self.line([p(x, -27), p(x, -18)], "#34435B", 4.5, 6.2)
                for d in (20, 23, 26):
                    self.line([p(x, -d, 1.9), p(x+1.9, -d, -.6)], "#809BBB", .8)

            if screws:
                thumb_screw(-1)
            rim = self.slab(p, -width/2, -25, width, 16, z, height,
                            accent if screws else ("#617696", "#22314A"),
                            EDGE if screws else GRAPHITE, blue if kind == "vga" else DARK, 1.6)
            self.line(rim[2:7], INK, 1)
            if screws:
                thumb_screw(1)
                for d in (13, 16, 19, 22):
                    self.line([p(-8, -d, z), p(8, -d, z)], "#0D319A" if kind == "vga" else "#95AAC7", 1.05)
            else:
                self.art.line([p(-13, -13, z), p(13, -13, z), p(13, -13, -z)],
                              accent[0], 3, end_color=accent[1], grad_dir="v")
                if kind == "dp":
                    self.slab(p, -6.5, -22.75, 13, 7, z+1.5, 1.5, STEEL, GRAPHITE, EDGE, .65, 1)
                    for d in (17.5, 19.3, 21.1):
                        self.line([p(-4, -d, z+1.5), p(4, -d, z+1.5)], "#455C7B", .7)
                elif kind == "usb-c":
                    # A small display pictogram identifies the video cable.
                    self.line([p(x, -d, z) for x, d in
                               [(-5, 23), (5, 23), (5, 17.5), (-5, 17.5), (-5, 23)]], WHITE, 1.05)
                    self.line([p(-2, -16, z), p(2, -16, z)], WHITE, 1)
                else:
                    self.line([p(x, -d, z) for x, d in
                               [(-6, 22.5), (6, 22.5), (6, 19.5), (3.5, 17),
                                (-3.5, 17), (-6, 19.5), (-6, 22.5)]], WHITE, 1.25)
            w, h = (10.6, 6.35) if screws else (11.55, 5.25)
            # Metal plug shell, including the return beneath the chamfer.
            shape = profile(w, h)
            front = [face(x, y) for x, y in shape]
            back = [p(x, -9, -y) for x, y in shape]
            metal = GOLD if kind == "hdmi" else SHELL
            # Keep fine joins between the rounded USB-C shell panels filled.
            if kind == "usb-c":
                self.poly([front[i] for i in (10, 11, 12, 13, 14, 15, 0, 1, 2)] +
                          [back[i] for i in (2, 1, 0, 15, 14, 13, 12)], STEEL)
            for i in range(len(shape)):
                j = (i+1) % len(shape)
                a, b = front[i], front[j]
                if (b[0]-a[0])*.5 + (b[1]-a[1])*.64 > 0:
                    self.poly([a, b, back[j], back[i]], metal if b[0] > a[0] else EDGE, 1.9)
            self.poly(front, metal, 2.65)
            if screws:
                self.line(front + [front[0]], "#53647A", .85)
        else:
            width = 36 if screws else 32
            z = 9 if screws else 8.5
            rim = self.slab(p, -width/2, -17, width, 17, z, 2*z, SHELL, STEEL, EDGE, 1.1)
            self.line(rim[2:7], "#374D67", 1)
            for x in (-9, 4):
                self.poly([p(x+a, -b, z) for a, b in [(0, 5), (5, 5), (5, 13), (0, 13)]], GRAPHITE)
                self.poly([p(x+a, -b, z) for a, b in [(.7, 7.2), (4.3, 7.2), (4.3, 13), (.7, 13)]], STEEL)
            for d in (5.5, 10, 14.5):
                self.line([p(width/2, -d, 3.9), p(width/2, -d, -3.9)], "#394D67", 1.4)
            if screws:
                for x in (-14.6, 14.6):
                    self.ring(face, x, 0, 2.6, SHELL)
                    self.ring(face, x, 0, 1.65, GRAPHITE)
            w, h = (11.15, 6.8) if screws else (14.3, 6.4)
            self.poly([face(x, y) for x, y in profile(w, h)], BLACK)

        self.poly([face(x, y) for x, y in profile(w-1.15, h-1.15)],
                  accent if screws else ("#060E20", "#283953"))
        if screws:
            dvi = kind == "dvi"
            for row in range(3):
                for col in range(8 if dvi else 5):
                    x = -4.7+col*1.65 if dvi else (col-2)*3.05+(row % 2)*1.4-.5
                    y = (row-1)*2.85
                    if plug:
                        self.art.line([face(x, y), p(x, 1.65, -y)], "#FFED84", 1.15,
                                      end_color="#D47D00", grad_dir="v")
                    else:
                        self.disc(*face(x, y), .66 if dvi else .88, BLACK)
            if dvi:
                self.line([face(-8.15, 0), face(-6.55, 0)], "#D88B0F" if plug else INK, 1.25)
        else:
            tongue = w-(4 if kind == "usb-c" else 3.3)
            self.line([face(-tongue, 0), face(tongue, 0)], accent[1], 3.25)
            self.line([face(-tongue, -.85), face(tongue, -.85)], accent[0], 1.35)
            for i in range(9):
                x = (i-4)*tongue/4.65
                self.line([face(x, -.6), face(x, .8)], "#FFE068", .75)


def hardware_symbols(Icon, camera):
    sheet = Hardware(Icon)
    sheet.camera = camera
    sheet.cpu()
    sheet.dimm()
    sheet.gpu()
    sheet.usb_plug()
    sheet.usb_port()
    sheet.mouse()
    sheet.touchpad()
    sheet.trackball()
    sheet.trackpoint()
    sheet.fans()
    sheet.rgb_control()
    sheet.motherboard()
    sheet.cdrom()
    sheet.disk_cloner()
    sheet.nvme()
    sheet.ssd()
    sheet.hdd()
    sheet.kvm()
    sheet.video_connectors()
    return sheet.icons
