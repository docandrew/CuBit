"""Models library, task and execution symbols for the CuBit CVIF catalog.

All solid parts share a (1, 1, 1) orthographic camera. Screen-facing
badges and small status lights keep their silhouettes at toolbar sizes.
"""
from math import cos, pi, sin, sqrt
from field_symbols import Sheet, arc, ICE, PURPLE, SILVER, PAPER, BLACK
from instruments import BLUE, GREEN, GOLD, RED, TEAL, STEEL, DARK, WHITE, INK

K = sqrt(3) / 2
# Lid, lit face and shaded face. The same palette also drives face inlays.
OCEAN = (("#A2F5FF", "#2FBDFF"), ("#349BFF", "#1D52C5"), ("#2964B6", "#143478"))
VIOLET = (("#EDC7FF", "#AC7AFF"), ("#A066FC", "#6332D0"), ("#672BC9", "#301579"))
JADE = (("#95FFEB", "#26D6BA"), ("#21CEB4", "#008783"), ("#068E89", "#074658"))
AMBER = (("#FFF8B9", "#FFC23E"), ("#FFB930", "#EF6E12"), ("#D97A12", "#932F12"))
RUBY = (("#FFBAA4", "#FF7466"), ("#FF6554", "#E31440"), ("#B51048", "#621B46"))
CHROME = (("#FFFFFF", "#DBEEFF"), ("#F2FBFF", "#A7C5DE"), ("#90B0CC", "#415F88"))
GRAPHITE = (("#7189AB", "#354C72"), ("#4C6288", "#1B2A49"), ("#263958", "#101A31"))
BOARD = (("#70EAA3", "#17BB81"), ("#16B77C", "#016D63"), ("#077956", "#045044"))


def floor(x, y):
    """Local coordinates on a horizontal surface centered at (x, y)."""
    return lambda u, v: (x + K*(u-v), y + (u+v)/2)


def face(x, y):
    """Local coordinates on a vertical face. Positive v points down."""
    return lambda u, v: (x + K*u, y + u/2 + v)


def corners(p, x, y, w, h):
    return [p(x, y), p(x+w, y), p(x+w, y+h), p(x, y+h)]


class Models(Sheet):
    def slab(self, x, y, w, d, h, metal, rim=3):
        """A solid slab located by its lid center."""
        p = floor(x, y)
        a, b, c, e = corners(p, -w/2, -d/2, w, d)
        down = lambda q: (q[0], q[1]+h)
        self.poly([e, c, down(c), down(e)], metal[1], rim)
        self.poly([c, b, down(b), down(c)], metal[2], rim)
        self.poly([a, b, c, e], metal[0], rim)
        self.line([e, c, b], INK, 1.25)
        self.line([c, down(c)], INK, 1.1)
        return p

    def panel(self, x, y, w, h, d, metal, rim=3.25):
        p = face(x, y)
        a, b, c, e = corners(p, -w/2, -h/2, w, h)
        back = lambda q: (q[0]+K*d, q[1]-d/2)
        self.poly([a, back(a), back(b), b], metal[0], rim)
        self.poly([b, back(b), back(c), c], metal[2], rim)
        self.poly([a, b, c, e], metal[1], rim)
        self.line([a, b, c], INK, 1.2)
        return p

    def ball(self, x, y, r, color):
        self.disc(x, y, r+.9, BLACK, 1.25)
        self.disc(x, y, r, color)
        self.disc(x-r*.27, y-r*.37, r*.29, PAPER)

    def ai_mark(self, x, y, r):
        """Provider-neutral AI mark in the CuBit cube silhouette."""
        def point(u, v):
            return x + u*r, y + v*r

        def stroke(vertices, color, width):
            self.line([point(*pt) for pt in vertices], color, width*r)

        outline = [(0, -1), (.89, -.5), (.89, .5), (0, 1), (-.89, .5), (-.89, -.5)]
        stroke(outline + [outline[0]], INK, .18)
        self.poly([point(*pt) for pt in outline], ("#874FFC", "#3922AB"))
        stroke([(-.8, -.46), (0, -.91), (.8, -.46)], "#D1ACFF", .082)
        # Draw the lettering as paths so the mark is independent of UI fonts.
        stroke([(-.59, .35), (-.35, -.35), (-.21, -.35), (.035, .35)], WHITE, .158)
        stroke([(-.47, .115), (-.07, .115)], WHITE, .14)
        for v in (-.338, .338):
            stroke([(.285, v), (.6, v)], WHITE, .145)
        stroke([(.44, -.34), (.44, .34)], WHITE, .155)

    def spark(self, x, y, r, color=GOLD, edge=2):
        pts = [(x, y-r), (x+.27*r, y-.25*r), (x+.9*r, y), (x+.27*r, y+.25*r),
               (x, y+r), (x-.27*r, y+.25*r), (x-.9*r, y), (x-.27*r, y-.25*r)]
        if edge:
            self.line(pts+[pts[0]], INK, edge, edge+1)
        self.poly(pts, color)

    def shield(self, x, y, r, color, lock=False):
        pts = [(x+r*u, y+r*v) for u, v in
               [(0, -1), (.85, -.67), (.8, .14), (.55, .64), (0, 1),
                (-.55, .64), (-.8, .14), (-.85, -.67)]]
        self.line(pts+[pts[0]], INK, 3, 4)
        self.poly(pts, color)
        self.poly(pts[:5], ("#0585C8", "#153BAC") if lock else ("#09B799", "#006655"))
        self.line([(x-r*.68, y-r*.56), (x, y-r*.83), (x+r*.68, y-r*.56)], WHITE, 1)
        if lock:
            self.disc(x, y-r*.21, r*.26, PAPER)
            self.poly([(x-r*.1, y-r*.16), (x+r*.1, y-r*.16), (x+r*.2, y+r*.42),
                       (x-r*.2, y+r*.42)], PAPER)
        else:
            self.line([(x-.48*r, y), (x-.14*r, y+.33*r), (x+.5*r, y-.32*r)], WHITE, 3)

    def library(self):
        self.new("neural-net")
        self.slab(24, 30.5, 22, 22, 3.5, GRAPHITE)
        # Three staggered ranks of neurons above the socket.
        ranks = [[(9, 28), (21, 35), (33, 40)], [(10, 15), (24, 22), (38, 30)],
                 [(18, 6), (30, 12), (41, 18)]]
        edges = [(a, b) for left, right in zip(ranks, ranks[1:])
                 for i, a in enumerate(left) for j, b in enumerate(right) if abs(i-j) <= 1]
        for a, b in edges:
            self.line([a, b], "#1E3469", 3.6, 4.35)
        for a, b in edges:
            self.line([a, b], "#77E8FF", 1.5)
        for rank, colors in zip(reversed(ranks), (GOLD, PURPLE, BLUE)):
            for x, y in rank:
                self.ball(x, y, 3.55, colors)

        self.new("llm-dense")
        for n, metal in enumerate((OCEAN, VIOLET, VIOLET)):
            y = 30 - 8.4*n
            p = self.slab(24, y, 22, 22, 4.8, metal)
            self.line([(6.8, y+3.3), (22, y+12.1)], "#ECC7FF", 1.25)
            for x in (28, 32, 36):
                self.disc(x, y+13.5-(x-24)/1.732, .9, ("#77FFFF",))
        self.poly(corners(p, -8.5, -8.5, 17, 17), ("#5A2CAD", "#301474"))
        self.poly([p(u, v) for u, v in [(-6, -6), (6, -6), (6, -2.5), (2, -2.5),
                  (2, 6), (-2, 6), (-2, -2.5), (-6, -2.5)]], PAPER)

        self.new("llm-moe")
        for x, y in [(11, 23), (24, 35), (37, 23)]:
            pts = [(24, 13), (x, y-6), (x, y)]
            self.line(pts, INK, 5.5, 6)
            self.line(pts, "#66E6FF", 2.8)
        for x, y, metal in [(11, 23, JADE), (37, 23, AMBER), (24, 35, VIOLET)]:
            p = self.slab(x, y, 10, 10, 4.5, metal)
            self.poly(corners(p, -2.55, -2.55, 5.1, 5.1), PAPER)
        self.slab(24, 9, 13, 13, 5, OCEAN)
        self.oval(24, 9, 5, 2.9, DARK)
        self.oval(24, 8.35, 3.5, 2, PAPER)

        self.new("classifier")
        for x, y, metal in [(13, 31, OCEAN), (33, 35.5, AMBER)]:
            p = self.slab(x, y, 13, 10, 4, metal)
            self.poly(corners(p, -4.5, -3.1, 9, 6.2), DARK)
        self.ball(14, 26.5, 3.35, BLUE)
        self.ball(31, 31, 3.35, GOLD)
        self.poly([(6, 12), (42, 12), (28, 25), (28, 29), (20, 28), (20, 25)],
                  ("#A19AFF", "#4F32BE"), 3.2)
        self.oval(24, 12, 18, 9.2, PURPLE, 3.3)
        self.oval(24, 12, 15.5, 6.8, ("#342062", "#6355C0"))
        self.ball(17, 11, 3.4, GOLD)
        self.ball(29, 9.5, 3.35, BLUE)
        self.ball(24, 16.5, 3.55, GREEN)

        self.new("model-file")
        p = self.panel(19.5, 25, 33, 22, 7, GRAPHITE)
        self.poly(corners(p, -11, -10.5, 22, 11), ICE)
        self.poly(corners(p, -6, -10.5, 9, 8), DARK)
        self.poly(corners(p, -13, 3, 26, 8), VIOLET[0])
        for u in [-10, -5, 0]:
            self.line([p(u, 6), p(u, 9.5)], "#472678", 1.7)
        self.disc(34.5, 34, 10.75, BLACK, 2)
        self.disc(34.5, 34, 9.2, GREEN)
        self.line([(29, 34), (33, 38), (40, 30)], WHITE, 3.45)

        self.new("cloud-ai")
        # A foreshortened bank of clouds, with a cyan underside.
        for dx, dy, colors in [(2.7, -1.55, OCEAN[1]), (0, 0, ICE)]:
            self.curve((10+dx, 35+dy), [
                (0+dx, 33+dy, 0+dx, 19+dy, 10+dx, 18+dy),
                (11+dx, 2+dy, 32+dx, 2+dy, 33+dx, 20+dy),
                (45+dx, 20+dy, 45+dx, 37+dy, 34+dx, 39+dy),
                (26+dx, 41+dy, 18+dx, 37+dy, 10+dx, 35+dy)], colors, 3)
        self.ai_mark(23, 24, 13)

    def envelope(self, metal):
        p = self.panel(21, 25, 36, 20, 5, metal)
        self.poly(corners(p, -16.8, -8.8, 33.6, 17.6), ICE)
        self.line([p(-16, 8), p(0, -2), p(16, 8)], "#648DBB", 1.25)
        flap = [p(-17, -9), p(0, 2.5), p(17, -9)]
        self.line(flap, "#335174", 2.4)
        self.poly(flap, ("#FFFFFF", "#E5F4FF"))

    def tasks(self):
        self.new("spam-filter")
        self.envelope(JADE)
        self.shield(33, 32, 12, JADE[1])

        self.new("mail-urgent")
        self.envelope(RUBY)
        for y in (18, 28):
            pts = [(23, y+8), (33.5, y), (44, y+8), (44, y+15), (33.5, y+7), (23, y+15)]
            self.line(pts + [pts[0]], INK, 3, 4)
            self.poly(pts, RED)
            self.line([(24, y+9), (33.5, y+1.6), (43, y+9)], "#FFC189", 1.45)

        self.new("summarize")
        p = self.panel(15, 23.5, 23, 27, 3, CHROME)
        self.poly(corners(p, -10.8, -12.6, 21.6, 25), PAPER)
        for k in range(6):
            self.line([p(-7, -8.5+3.5*k), p(7 if k % 3 != 2 else 2, -8.5+3.5*k)],
                      "#5481B5", 1.9)
        p = self.panel(30.5, 31, 23, 17, 3, OCEAN)
        for k in (-5, 0, 5):
            self.disc(*p(-7, k), 1.35, ("#FFEF89",))
            self.line([p(-3, k), p(7 if k != 5 else 4, k)], WHITE, 2)
        pts = [(28, 6), (34, 6), (40, 12), (40, 15), (44, 15),
               (37, 23), (29, 15), (33.5, 15), (33.5, 12), (28, 12)]
        self.line(pts+[pts[0]], INK, 2.85, 3.5)
        self.poly(pts, GOLD)

        self.new("chat-ai")
        p = face(19, 25)
        pts = [(-17, -8), (-15, -10), (15, -10), (17, -8), (17, 8),
               (15, 10), (-4, 10), (-13, 19), (-12, 10), (-15, 10), (-17, 8)]
        front = [p(u, v) for u, v in pts]
        back = [(x+K*7, y-3.5) for x, y in front]
        self.poly(back, OCEAN[2], 3.25)
        self.poly(front[:4]+back[:4][::-1], OCEAN[0], 3)
        self.poly([front[3], back[3], back[4], back[5], front[5], front[4]], OCEAN[2], 3)
        self.line(front+[front[0]], INK, 2.5, 3.6)
        self.poly(front, OCEAN[1])
        for u in (-10.5, -3.8, 2.9):
            self.disc(*p(u, -.5), 2.05, PAPER)
        self.ai_mark(34, 32, 11.7)

        self.new("embed-vec")
        # An orthographic wireframe volume. Tint only its three rear faces.
        p = floor(24, 33.5)
        a, b, c, d = corners(p, -11, -11, 22, 22)
        top = lambda q: (q[0], q[1]-19)
        self.poly([top(a), top(b), b, a], ("#8FA2EE", "#4761AE"), 3.6)
        self.poly([d, top(d), top(a), a], ("#5774C5", "#293979"), 3.6)
        self.poly([a, b, c, d], ("#344B87", "#1C2E51"), 3.6)
        self.line([d, a, b], "#95CAFC", 1.2)
        self.line([a, top(a)], "#95CAFC", 1.2)
        for x, y, color in [(11, 25, GOLD), (19, 29, GOLD), (18, 20, GOLD),
                            (28, 17, TEAL), (36, 20, TEAL), (32, 26, TEAL)]:
            self.ball(x, y, 3.12, color)
        for points in ([top(d), top(c), top(b)], [top(c), c], [d, c, b]):
            self.line(points, "#243B60", 3)
            self.line(points, "#A8F1FF", 1.45)

        self.new("vision-ai")
        p = self.panel(20, 25, 35, 21, 4, CHROME)
        self.poly(corners(p, -15.5, -8.6, 31, 17.2), BLUE)
        self.disc(*p(-9, -3.75), 2.85, GOLD)
        self.poly([p(-15.5, 8.6), p(-6, -.5), p(-2, 4), p(5, -4.5),
                   p(15.5, 5), p(15.5, 8.6)], GREEN)
        self.disc(32.5, 32, 12, BLACK, 2.5)
        self.disc(32.5, 32, 10.5, STEEL)
        self.disc(32.5, 32, 8.65, BLACK)
        self.disc(32.5, 32, 7.3, ("#214AA5", "#00DDFF"))
        self.disc(32.5, 32, 4.8, ("#12234C", "#5D35A4"))
        self.disc(30, 29, 2.2, PAPER)
        self.disc(36, 34, 1, ("#70FFFF",))

        self.new("speech-ai")
        self.slab(24, 31, 22, 22, 3.2, GRAPHITE)
        self.oval(24, 31, 7.5, 4, BLACK)
        self.oval(24, 30, 6.3, 3, STEEL)
        self.rect(22, 21, 4, 10, 1.3, SILVER, 2.25)
        cradle = arc(24, 18, 11.5, 10, 0, 180, 10)
        self.line([(35.5, 13)] + cradle + [(12.5, 13)], INK, 5)
        self.line([(35.5, 13)] + cradle + [(12.5, 13)], "#D1F8FF", 2.8)
        self.rect(16.7, 3, 14.6, 20.5, 7.3, RUBY[1], 3.25)
        for y in (9, 13, 17):
            self.line([(18, y), (21, y)], "#691D4B", 1.9)
            self.line([(27, y), (30, y)], "#691D4B", 1.9)
        self.line([(23.75, 6), (23.75, 15)], "#FFD4A6", 1.8)
        for x, h in ((5, 3), (9, 6), (39, 6), (43, 3)):
            self.line([(x, 17-h), (x, 17+h)], "#5CF4FE", 2.2, 4)

    def fan(self, p, u):
        def ring(r, colors):
            self.poly([p(u+r*cos(a*pi/8), r*sin(a*pi/8)) for a in range(16)], colors)
        ring(7.3, BLACK)
        ring(6.55, SILVER)
        ring(5.5, BLACK)
        for n in range(5):
            a = n*2*pi/5
            self.poly([p(u+r*cos(a+b), r*sin(a+b))
                       for r, b in [(1.1, 0), (4.95, .29), (5.1, .98), (3.5, 1.04)]], STEEL)
        ring(2.2, DARK)
        ring(1.55, TEAL)

    def gpu(self):
        p = face(21, 25.5)
        # Gold fingers emerge under the cooler. The slot plate stands proud.
        self.poly(corners(p, -12, 7, 21, 5), GOLD, 2.5)
        for u in range(-10, 9, 3):
            self.line([p(u, 8), p(u, 12)], "#9A5625", .95)
        self.panel(21, 25.5, 33, 16.5, 8, BOARD)
        self.poly(corners(p, -16, -7.6, 32, 15.2), GRAPHITE[1])
        self.fan(p, -8)
        self.fan(p, 8)
        self.line([p(-18, -10), p(-18, 10)], "#B9D1E9", 2.3, 4)
        self.line([p(-18, -10), p(-11, -17)], WHITE, 1.85, 3.6)
        self.line([p(-14, -9.5), p(11, -9.5)], "#AEFF7C", 1.3)
        self.poly([p(11, -9), p(14, -9), p(19, -14), p(16, -14)], GRAPHITE[1])

    def execution(self):
        self.new("gpu-compute")
        self.gpu()

        self.new("cpu-engine")
        p = floor(24, 23)
        for u in (-8, -4, 0, 4, 8):
            for side in (-1, 1):
                for a, b in [(p(u, side*10), p(u, side*15)), (p(side*10, u), p(side*15, u))]:
                    self.line([a, b, (b[0], b[1]+3.3)], "#FFBD35", 2.1, 3.7)
        self.slab(24, 19, 21, 21, 6, GRAPHITE)
        p = self.slab(24, 15.5, 15, 15, 3, OCEAN, 2)
        self.poly(corners(p, -6.6, -6.6, 13.2, 13.2), ("#102D80", "#087DE3"))
        for u, col in [(-4, PAPER), (0, ("#49FFFF",)), (4, ("#B7FF96",))]:
            self.poly(corners(p, u-1.25, -5, 2.5, 10), col)

        self.new("gpu-shield")
        self.gpu()
        self.shield(32, 30, 14, BLUE, True)

        self.new("zeroize")
        p = self.panel(21, 29, 35, 12, 3.5, VIOLET)
        self.poly(corners(p, -17, 3.5, 34, 2.5), GOLD)
        for k in range(-15, 16, 3):
            self.line([p(k, 4), p(k, 6)], "#8D4F3B", .8)
        for k in (-15, -8.5, -2):
            self.poly(corners(p, k, -4.5, 5, 7), GRAPHITE[1])
        # Tilted rubber block, with its sleeve lifted off the contact edge.
        self.poly([(18, 22), (25, 12), (34, 17), (27, 27)], RED, 3.4)
        self.poly([(27, 27), (34, 17), (41, 13), (34, 23)], RUBY[2], 3.4)
        self.poly([(23, 15), (30, 5), (39, 10), (32, 20)], ICE, 3.4)
        self.poly([(30, 5), (36, 2.5), (45, 7.5), (39, 10)], PAPER, 3)
        self.poly([(32, 20), (39, 10), (45, 7.5), (38, 17.5)], SILVER, 3.3)
        self.line([(23, 15), (32, 20), (38, 17.5)], INK, 1.3)
        self.spark(13, 11, 7.5, GOLD)
        self.spark(37, 32, 6.7, GOLD)

        self.new("ai-tasks")
        for x, y in [(11, 13), (37, 13), (11, 34), (37, 34)]:
            self.line([(x, y), (24, 24)], "#60C7FF", 3.6, 6.3)
        for x, y, metal in [(11, 10, OCEAN), (37, 10, VIOLET),
                            (11, 34, AMBER), (37, 34, JADE)]:
            p = self.slab(x, y, 10, 10, 4, metal)
            self.poly(corners(p, -2.65, -2.65, 5.3, 5.3), metal[1])
        self.disc(24, 24, 8.3, BLACK, 1.8)
        self.disc(24, 24, 7, DARK)
        self.ai_mark(24, 24, 10)


def model_symbols(Icon):
    sheet = Models(Icon)
    sheet.library()
    sheet.tasks()
    sheet.execution()
    sheet.new("ai")
    sheet.ai_mark(24, 24, 21.4)
    return sheet.icons
