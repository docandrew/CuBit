"""Isometric fighters and transport aircraft for OV-1 views."""

from math import sin, cos, radians
from field_symbols import Sheet, ICE, BLACK, PAPER
from instruments import BLUE, STEEL, GOLD, DARK, INK, WHITE

ALLOY = ('#F3FCFF', '#92B6CF')
SLATE = ('#7D97AC', '#334C68')
CARBON = ('#3C505F', '#182337')
GLASS = ('#2E6A89', '#102433')
SEA = ('#4FFAFF', '#0562B4')
EMBER = ('#FF865D', '#DD2036')

class Aircraft(Sheet):
    def frame(self, key, cx, cy, scale=1):
        self.new(key)
        self.s = scale
        projection = self.camera(cx, cy)
        self.p = lambda x, y, z: projection(x*scale, y*scale, z*scale)

    def panel(self, vertices, fill, edge=2.45, seam=1.6):
        pts = [self.p(*pt) for pt in vertices]
        if seam:
            self.line(pts+[pts[0]], INK, seam*self.s)
        self.poly(pts, fill, edge*self.s)

    def q(self, t, h):
        x, y = self.p(0, t, 0)
        return x+.5*h*self.s, y+.8660254*h*self.s

    def profile(self, points, fill, edge=0, seam=0):
        pts = [self.q(*pt) for pt in points]
        if seam:
            self.line(pts+[pts[0]], INK, seam*self.s)
        self.poly(pts, fill, edge*self.s)

    def skin(self, start, curves, colors, edge=0):
        q = self.q
        self.curve(q(*start), [(*q(a,b), *q(c,d), *q(e,f)) for a,b,c,d,e,f in curves], colors, edge*self.s)

    def canopy(self, t, length, height, color):
        def k(a,b):
            return self.q(t+a*length, -.85+b*height)
        def shell(scale, fill):
            def c(a,b):
                return k(.5+(a-.5)*scale,b*scale)
            self.curve(c(0,0),[(*c(.17,-1.05),*c(.74,-1.5),*c(1,0)),
                               (*c(.82,.99),*c(.17,.66),*c(0,0))],fill)
        shell(1.1,BLACK)
        shell(.86,color)
        self.line([k(.34,-.51),k(.5,-.64),k(.62,-.62)],WHITE,.63*self.s)

    def fighters(self):
        # A narrow, single-fin fighter with a swept trapezoidal wing.
        self.frame('fighter-4', 24.7, 26.5)
        P, p = self.panel, self.p
        def wing(s):
            P([(s*1.25,6,0),(s*14.1,-1.4,.25),(s*14.1,-5.3,.25),
               (s*1.1,-6.4,0)], ALLOY)
            P([(s*11.6,-.15,.2),(s*14.1,-1.4,.25),(s*14.1,-5.3,.25),
               (s*11.6,-5.5,.2)], EMBER,0,0)
            self.line([p(s*13.9,-.85,.25),p(s*13.9,-5.65,.25)],INK,1.1)
            self.line([p(s*4,-4.6,0),p(s*10.8,-4.6,.2)],'#517498',.78)
        def tail(s):
            P([(s*1.35,-8,.28),(s*6.8,-12.75,.35),(s*6.8,-16.1,.35),
               (s*1.35,-15,.28)],('#BDD8EC','#6D92B5'))
        wing(-1)
        tail(-1)
        self.profile([(-17.4,-1.65),(-13,-1.9),(-13,1.9),(-17.4,1.65)],CARBON,2.25)
        self.line([self.q(-16.5,-1.25),self.q(-16.5,1.25)],'#7C9FB7',.9)
        self.profile([(22.8,.35),(14,-1.62),(7,-2.86),(-4,-3.0),(-14,-2.22),
                      (-15,-1.9),(-15,1.9),(-9,2.35),(4,3.35),(10.8,2.65),(15.5,1.8)],SLATE,2.55)
        self.profile([(22.8,.35),(14,-1.62),(7,-2.86),(-4,-3.0),(-14,-2.22),
                      (-15,-1.9),(-13,.3),(2,1),(11,1.86),(16,1.46)],('#FFFFFF','#B7D7EB'))
        self.profile([(22.8,.35),(16,-1.17),(15.6,1.45)],SLATE)
        self.profile([(12.4,1.24),(10.8,3),(6.7,2.95),(8.6,1.66)],CARBON,1.5)
        wing(1)
        tail(1)
        self.profile([(-10,-1.6),(5.3,-2.12),(6.6,.21),(-11,.15)],ALLOY)
        self.line([self.q(-9,-1.45),self.q(4,-1.45)],WHITE,.75)
        self.canopy(4.1,10.4,2.72,SEA)
        self.line([self.q(7.15,-2.76),self.q(7.58,.16)],INK,.82)
        P([(0,-4.45,1.15),(0,-11.7,9.5),(0,-15.7,9.5),(0,-14,1.4),(0,-11,.75)],ALLOY)
        P([(0,-8.3,5.55),(0,-11.7,9.5),(0,-15.7,9.5),(0,-15.35,7.7)],EMBER,0,0)
        P([(0,-11.2,3.2),(0,-13.72,6.2),(0,-13.45,3.2)],SLATE,0,0)

        # Broader blended body, clipped diamond wings and two canted fins.
        self.frame('fighter-5', 23, 26, .985)
        def fin(s):
            P([(s*2.9,-5.7,1.38),(s*5.35,-11.7,9.0),(s*5.7,-15.9,8.9),
               (s*3.2,-12.9,1.85)],('#A7BFD5','#3D5279'),2.35,1.9)
            P([(s*5.35,-11.7,9.0),(s*5.7,-15.9,8.9),
               (s*5.24,-15.6,7.45),(s*4.85,-10.48,7.5)],GOLD,0,0)
        def stabilizer(s):
            P([(s*2,-7,.1),(s*8.7,-13,.5),(s*7.85,-16.2,.3),
               (s*3,-14.3,.2)],SLATE)
        def delta(s):
            P([(s*1.4,9,.5),(s*16.8,-3.35,.1),(s*16.35,-6.55,.1),
               (s*5.6,-9,.2),(s*1.25,-7,.4)],('#A0B9D5','#405575'))
            P([(s*1.4,9,.5),(s*16.8,-3.35,.1),(s*15.15,-3.55,.15),
               (s*4.1,4.65,.95)],('#D9EFFB','#7B9DBC'),0,0)
            P([(s*4.3,1.3,.45),(s*16.35,-6.55,.1),(s*5.6,-9,.2)],('#556F93','#304360'),0,0)
            self.line([self.p(s*8.5,-6.8,.2),self.p(s*14.2,-5.43,.1)],'#92B1CA',.66)
        stabilizer(-1)
        delta(-1)
        for side in (-1,1):
            self.profile([(-16.6,side*1.2),(-16.6,side*3.75),(-12,side*4),(-10,side*.8)],CARBON,2)
        self.profile([(21.65,.4),(12,-2.6),(6.5,-4.88),(-8,-4.3),(-14.9,-3.5),
                     (-13,0),(-14.9,3.5),(-8,4.3),(6.5,4.88),(12,2.6)],('#6D8BA8','#263957'),2.55)
        fin(-1)
        self.profile([(21.65,.4),(12,-2.6),(6.5,-4.88),(-8,-4.3),
                      (-12,-2.1),(6.9,-.65)],('#C0D6E7','#607DA2'))
        self.profile([(21.65,.4),(13.7,-2.1),(5,-2.9),(-11,-2.5),(-13,0),
                      (-6.2,2.9),(9.5,2.95)],('#93B4CE','#445D81'))
        self.profile([(21.65,.4),(12.8,-.45),(9.45,2.95)],('#728DAB','#324966'))
        delta(1)
        stabilizer(1)
        self.profile([(11.9,2.13),(6.2,4.66),(2.25,4.65),(6.45,1.34)],CARBON)
        self.profile([(6.85,1.44),(-5.95,.6),(-12.4,3.2),(2.21,4.75)],SLATE)
        self.profile([(-4,-.66),(-13,0),(-5,1.2),(4,1.04)],('#ABC7D9','#6C89AC'))
        self.canopy(3.9,10.1,2.87,GOLD)
        fin(1)

    def airlift(self):
        self.hercules()
        self.frame('str-airlift', 22.8, 28.4, .964)
        p, P = self.p, self.panel
        upper, lower = (ALLOY, SLATE)
        tip = BLUE
        def engine(x, y, z):
            def rim(t,r,a=0,b=360,steps=16):
                angles = [radians(a+(b-a)*i/steps) for i in range(steps+1)]
                return [p(x+r*cos(k),t,z+r*sin(k)) for k in angles]
            radius = 2.03
            body = rim(y,radius,-45,135,7) + rim(y-4.3,radius*.84,135,-45,7)
            self.poly(body,SLATE,2.1)
            self.poly(rim(y,radius)[:-1], STEEL,2.05)
            self.poly(rim(y,radius*.75)[:-1], CARBON)
            self.disc(*p(x,y+.2,z),.48,ICE)
            self.line([p(x+.9,y-.7,z+1.22),p(x+.9,y-3.15,z+1.11)],'#A8D6ED',.68)
        def wing(s):
            def w(x,y,z):
                return (s*x,y,z)
            P([w(.75,5.6,2.95),w(17.95,-3.74,1.12),w(17.95,-6.45,1.12),
               w(7,-4.8,2.25),w(.75,-4.9,2.95)],upper,2.45,1.65)
            P([w(1.5,5.25,2.85),w(17.95,-3.74,1.12),
               w(17.95,-4.5,1.12),w(1.5,3.63,2.85)],PAPER,0,0)
            P([w(17.95,-3.74,1.12),w(18.35,-5.55,3.58),
               w(18.35,-6.5,3.58),w(17.95,-6.45,1.12)],BLUE,1.85,.85)
            self.line([p(*w(6,-3.33,2.31)),p(*w(16.37,-5.49,1.26))],'#537BA8',.65)
        def engines(s):
            engine(s*12.7,3.64,-.45)
            engine(s*6.52,6.65,-.04)
        def tail(s):
            z=8.6
            P([(s*.1,-12.46,z),(s*6.95,-16.15,z+.3),
               (s*6.95,-18.34,z+.3),(s*.1,-16.95,z)],upper,2.2,1.4)

        engines(-1)
        wing(-1)
        # Rounded flight deck, deep cargo bay and upswept rear ramp.
        top=[(-15.5,-2.39,-11,-3.5,-7.45,-3.5),
             (-2,-3.5,9,-3.5,12.45,-3.5),
             (16.3,-3.5,16.8,-2.25,18.55,-1.4),
             (21.9,.5,19.34,3.6,14.2,3.62)]
        self.skin((-17.9,-1.14),top+[(7,3.7,-2,3.7,-6,3.7),
                   (-10.3,3.7,-15.7,.5,-17.9,-1.14)],lower,2.7)
        self.skin((-17.9,-1.14),top[:3]+[(20.25,-.49,20.6,.56,19.4,1.53),
                  (17.82,1.92,15,1.4,11,1.43),(2,1.43,-2,1.43,-7.1,1.43),
                  (-12,1.43,-16,-.15,-17.9,-1.14)],upper)
        self.profile([(18.63,-1.32),(17.12,-2.09),(15.35,-2.09),(13.78,-.79),
                      (13.8,.17),(16.75,.24),(17.93,-.53)],CARBON)
        self.line([self.q(16.43,-1.95),self.q(16.09,.2)],'#B8E6EE',.58)
        self.line([self.q(10.87,-1.45),self.q(10.87,.85)],INK,.98)
        self.line([self.q(7.2,-2.87),self.q(12.9,-2.87)],WHITE,.76)
        self.profile([(5.7,1.67),(3.45,3.59),(-6.62,3.47),(-8.2,2.18),(-5,1.4)],lower,1.7)
        P([(0,-6.9,2.4),(0,-12.23,9.2),(0,-16.75,9.2),(0,-16.37,1.28),
           (0,-13,1.1)],SLATE,2.35,1.75)
        P([(0,-9.35,5.52),(0,-10.4,6.84),(0,-16.63,6.84),(0,-16.55,5.52)],tip,0,0)
        tail(-1)
        tail(1)
        engines(1)
        wing(1)



    def hercules(self):
        """Short-body Hercules with four-blade propellers and a high wing.
        Station dimensions are in metres. The propellers, windows and seams
        have extra thickness so they survive the smallest raster sizes.
        """
        self.frame('tac-airlift',23.5,27.65,1.024)
        p, q, P = self.p, self.q, self.panel
        sage = ('#C4D6A6','#73936F')
        forest = ('#73916D','#334D43')
        shadow = ('#496057','#1F3636')
        def wing(s):
            def w(a,b,c):
                return (s*a,b,c)
            plan=[w(.24,4.15,2.53),w(6.2,4.15,2.53),w(19.95,1.38,2.82),
                  w(20.05,-.68,2.82),w(6.2,-1.69,2.53),w(.24,-1.69,2.53)]
            if s==1:
                plan[0],plan[-1]=w(-1.9,4.15,2.53),w(-1.9,-1.69,2.53)
                self.line([p(*v) for v in plan],INK,1.08)
                P(plan,sage,2.15,0)
            else:
                P(plan,sage,2.15,1.36)
            P([w(-1.9 if s==1 else .35,4.15,2.53),w(6.2,4.15,2.53),w(19.95,1.38,2.82),
               w(19.95,.95,2.82),w(6.2,3.51,2.53),w(-1.9 if s==1 else .35,3.51,2.53)],forest,0,0)
            P([w(8.45,3.05,2.59),w(12.65,2.25,2.65),w(13.96,1.33,2.72),
               w(16.88,1.54,2.75),w(15.72,.35,2.75),w(11.51,-1.3,2.65),
               w(9.4,-1.48,2.62),w(10.1,.8,2.63)],('#98AE86','#607E62'),0,0)
            self.line([p(*w(2.6,-.52,2.55)),p(*w(6.2,-.52,2.55)),
                       p(*w(18.98,-.19,2.81))],'#394F46',.38)
            P([w(18.85,1.6,2.81),w(19.95,1.38,2.82),w(20.05,-.68,2.82),
               w(18.95,-.75,2.81)],forest,0,0)

        def engine(x,y,phase):
            z=1.16
            def rim(t,r,a,b):
                return [p(x+r*cos(radians(a+(b-a)*i/7)),t,
                          z+r*sin(radians(a+(b-a)*i/7))) for i in range(8)]
            self.poly(rim(y,1.19,-45,135)+rim(y-4.55,1.0,135,-45),forest,1.68)
            self.line([p(x+.42,y-.21,z+1.06),p(x+.42,y-3.58,z+1.05)],'#C3D9A6',.56)
            self.poly(rim(y,1.19,-45,135)+rim(y,1.19,135,315),shadow,1.53)
            # Project all four paddles into the same XZ rotor disk.
            def blade(a,l,r):
                u,v=cos(radians(a)),sin(radians(a))
                return p(x+l*u-r*v,y+.46,z+l*v+r*u)
            tips=[]
            rotor=[]
            for i in range(4):
                a=phase+90*i
                rotor.extend(blade(a,l,r) for l,r in ((.24,-.28),(2.86,-.43),(2.87,.31),(.24,.29)))
                tips.append([blade(a,l,r) for l,r in ((2.26,-.37),(2.86,-.42),(2.86,.31),(2.26,.3))])
            self.poly(rotor,BLACK,.39)
            start=tips[0][0]
            path=[]
            for i,pts in enumerate(tips):
                if i:
                    path.append(dict(kind='Move_To',x=pts[0][0],y=pts[0][1]))
                path.extend(dict(kind='Line_To',x=u,y=v) for u,v in pts[1:])
                path.append(dict(kind='Close'))
            self.art.bezier_fill(*start,path,'#FFE572',silhouette=False)
            self.disc(*p(x,y+.78,z),.72,('#FFFFFF','#7998AA'))

        def tail(s):
            P([(s*.35,-9.68,1.31),(s*7.91,-12.43,1.52),(s*7.99,-14.12,1.52),
               (s*.35,-13.94,1.31)],sage,2,1.38)
            self.line([p(s*1.2,-13.21,1.34),p(s*7.54,-13.54,1.5)],'#4C6556',.45)

        wing(-1)
        engine(-11.36,5.95,22)
        engine(-5.58,7.12,-9)
        tail(-1)
        # Upswept cargo ramp, flat upper deck, short stepped nose.
        top=[(-12.2,-2.14,-7.9,-2.84,-4.91,-2.84),
             (-1.21,-2.84,7.25,-2.84,9.14,-2.81),
             (11.28,-2.74,11.98,-1.79,12.71,-.88),
             (13.79,-.75,14.98,-.05,14.98,.94)]
        self.skin((-14.77,-1.13),top+[(14.98,2.43,12.13,3.02,9.24,3.02),
                  (4,3.02,-1.53,3.02,-4.19,3.02),(-7.11,3.02,-12.6,-.52,-14.77,-1.13)],shadow,2.24)
        self.skin((-14.77,-1.13),top+[(14.98,1.89,12.7,1.76,9.23,1.82),
                  (4,1.82,-2.98,1.82,-5.15,1.77),(-8.14,1.48,-11.34,-.45,-14.77,-1.13)],sage)
        self.skin((12.71,-.88),[(13.96,-.78,14.98,.03,14.98,.94),
                   (14.98,1.74,14.03,2.28,12.53,2.65),(13.1,1.72,13.06,.11,12.71,-.88)],CARBON)
        # Stepped windshield with separate eyebrow and lower quarter windows.
        self.profile([(12.61,-.93),(11.63,-2.06),(10.28,-2.18),(9.54,-1.7),
                      (9.51,-.22),(11.27,.01),(12.25,-.15)],GLASS)
        self.line([q(11.5,-2.07),q(11.11,.02)],'#D7E9CA',.37)
        self.line([q(10.14,-1.83),q(10.21,-.1)],'#D7E9CA',.3)
        self.profile([(12.45,.35),(11.46,.54),(11.83,1.43),(12.49,1.23)],GLASS)
        self.line([q(7.17,1.73),q(7.2,-.46),q(7.55,-.78),q(8.43,-.78),q(8.65,-.56),q(8.65,1.73),q(7.17,1.73)],'#344C44',.33)
        self.disc(*q(6.23,.22),.46,BLACK)

        self.skin((5.3,2.1),[(4.52,.9,-1.6,.89,-4.48,1.38),
                  (-6,1.72,-6.8,2.22,-6.42,2.45),
                  (-5.46,3.47,3.6,3.58,4.77,2.88),(5.24,2.72,5.52,2.42,5.3,2.1)],forest,1.29)
        self.line([q(3.76,1.72),q(-3.27,1.64)],'#A6B48F',.45)
        self.line([q(8.42,-2.34),q(4.11,-2.34)],'#DDE9C0',.56)
        self.profile([(-5.35,-1.73),(-7.63,-1.52),(-8.47,-.36),(-8.11,.86),(-5.62,1.56),
                      (-4.12,.76),(-2.75,-.63)],('#93AC82','#4D7456'))
        self.line([q(-5.42,.86),q(-5.48,-.97),q(-6.51,-1.34),q(-7.67,-1.13),q(-7.58,.9)],'#3D5945',.27)
        self.disc(*q(-6.62,-.31),.41,BLACK)
        tail(1)
        P([(0,-5.15,2.25),(0,-8.64,3.53),(0,-11.64,8.63),(0,-14.74,8.63),
           (0,-13.92,1.43),(0,-9.46,1.65)],forest,2.18,1.1)
        P([(0,-8.64,3.53),(0,-11.64,8.63),(0,-13.33,8.63),
           (0,-12.8,2.3),(0,-6.15,2.52)],sage,0,0)
        P([(0,-11.05,7.6),(0,-11.64,8.63),(0,-14.74,8.63),(0,-14.6,7.6)],GOLD,0,0)
        self.line([p(0,-11.02,5.79),p(0,-12.79,5.79)],INK,.54)
        wing(1)
        self.line([p(-4,-.63,2.53),p(4,-.63,2.53)],'#476445',.42)
        self.line([p(-1.75,3.21,2.53),p(1.75,3.21,2.53),p(1.75,-.61,2.53),
                   p(-1.75,-.61,2.53),p(-1.75,3.21,2.53)],'#8BA37F',.29)
        engine(5.58,7.12,19)
        engine(11.36,5.95,-15)


def aircraft_symbols(icon, camera):
    sheet = Aircraft(icon)
    sheet.camera = camera
    sheet.fighters()
    sheet.airlift()
    return sheet.icons
