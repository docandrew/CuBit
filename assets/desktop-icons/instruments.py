"""Small instrument and enterprise symbols for CuBit's native CVIF catalog."""
from math import sin, cos, radians

INK = "#18222C"
WHITE = "#FAFFFF"
STEEL = ("#F4FBFF", "#8399B4")
BLUE = ("#58E6FF", "#1263D7")
GOLD = ("#FFF478", "#FF970D")
RED = ("#FF7866", "#D30D35")
TEAL = ("#63FFE4", "#009680")
DARK = ("#455873", "#152440")
GREEN = ("#AEFF6D", "#08A753")


def symbols(Icon):
    icons = []

    def new(name):
        nonlocal i
        i = Icon(name)
        icons.append(i)

    def rect(x, y, w, h, r, c, edge=0):
        i.rrect(x, y, w, h, r, *c, silhouette=bool(edge), sil_w=edge)

    def disc(x, y, radius, c, edge=0):
        i.circle(x, y, radius, *c, silhouette=bool(edge), sil_w=edge)

    def stroke(points, color, w=3, edge=0):
        i.line(points, color, w, silhouette=bool(edge), sil_w=edge)

    def arc(x, y, rx, ry, a=0, b=360, n=15):
        return [(x + rx*cos(radians(a+(b-a)*k/n)), y + ry*sin(radians(a+(b-a)*k/n)))
                for k in range(n+1)]

    def oval(x, y, rx, ry, c, edge=0):
        i.poly(arc(x, y, rx, ry, n=16)[:-1], *c, silhouette=bool(edge), sil_w=edge)

    def barrel(x, y, w, h, color, lid):
        # Rolled metal sides, common projected axis for both rims.
        r = w*.16
        i.poly(arc(x,y,w/2,r,180,360,7)+arc(x,y+h,w/2,r,0,180,7),
               *color, "h", sil_w=3.5)
        oval(x,y,w/2,r,lid)
        stroke(arc(x,y,w/2,r,8,172),INK,1.5)

    def curve(x, y, segments, *colors, **style):
        i.bezier_fill(x, y, [dict(kind="Cubic_To", cx1=a, cy1=b, cx2=c, cy2=d, x=u, y=v)
                             for a,b,c,d,u,v in segments], *colors, **style)

    def bolt():
        i.poly([(25,4),(38,4),(27,19),(39,19),(15,44),(21,27),(10,27)],
               *GOLD, sil_w=3.5)
        stroke([(26,7),(17,21)],WHITE,2)

    i = None
    new("warning")
    tri = [(22,5),(26,5),(45,39),(43,42),(5,42),(3,39)]
    i.poly(tri,*GOLD,sil_w=3.75)
    stroke([(8,37),(24,9),(31,22)],"#FFFAC2",2.25)
    rect(21.5,16,5,14,2.5,(INK,))
    disc(24,35,2.75,(INK,))

    new("alarm")
    rect(11,10,26,30,12,RED,4)
    rect(16,16,5,14,2.5,("#FFF2D5","#FF8362"))
    rect(7,32,34,10,3,STEEL,4)
    stroke([(10,33),(38,33)],INK,2.5)
    for x,y,X,Y in [(24,3,24,5),(6,8,10,12),(42,8,38,12),(3,23,6,23),(42,23,45,23)]:
        stroke([(x,y),(X,Y)],"#FFB11F",3.5,5.5)

    for name, color in [("stop",RED),("ready",GREEN),("info",BLUE),("fault",RED)]:
        new(name)
        if name=="stop":
            i.poly(arc(24,24,22,22,22.5,382.5,8)[:-1],*color,sil_w=3.4)
            rect(14,14,20,20,3,(WHITE,))
        else:
            disc(24,24,20,color,3.8)
            stroke(arc(24,24,17,17,210,295),WHITE,1.5)
            if name=="ready":
                stroke([(12,24),(21,33),(36,16)],WHITE,5.5)
            elif name=="fault":
                for a in [15,33]:
                    stroke([(a,15),(48-a,33)],WHITE,5)
            else:
                disc(24,14,3.25,(WHITE,))
                rect(21,20,6,16,2,(WHITE,))
                stroke([(18,35),(30,35)],WHITE,3.5)

    # Contextual help sits next to short labels, often at just 16 logical px.
    # A single contour keeps the speech tail seamless with the blue face.
    new("more-info")
    curve(12, 3.5, [
        (12, 3.5, 36, 3.5, 36, 3.5),
        (42, 3.5, 45, 7, 45, 12.5),
        (45, 12.5, 45, 28.5, 45, 28.5),
        (45, 34, 42, 37.5, 36, 37.5),
        (36, 37.5, 23, 37.5, 23, 37.5),
        (23, 37.5, 13, 44.5, 13, 44.5),
        (12, 45.25, 11.25, 44.75, 11.5, 43.5),
        (11.5, 43.5, 12.5, 37.5, 12.5, 37.5),
        (6, 37.5, 3, 34, 3, 28.5),
        (3, 28.5, 3, 12.5, 3, 12.5),
        (3, 7, 6, 3.5, 12, 3.5)],
        "#20C7FF", "#004ABA", sil_w=3.75)
    rect(4.5, 4.5, 39, 30.75, 8, ("#78EEFF", "#2072F0"))
    rect(5, 6, 38, 29, 7, ("#11AFFF", "#0053CE"))
    disc(24, 12.25, 3.5, (WHITE,))
    rect(21, 18, 6.5, 13.5, 1.25, (WHITE,))
    rect(17.5, 18, 9.5, 3.75, 1.5, (WHITE,))
    rect(17, 28, 14, 4, 1.5, (WHITE,))

    new("help")
    # Four white straps wrap around a red float. Leave its centre open so
    # that both light and dark panels show through. Each band is an arc
    # pair connected by radial edges, with a slight overlap at the joins.
    def sector(inner, outer, start, end, colors, edge=0):
        a, b = radians(start), radians(end)
        k = 4 * sin((b-a)/4) / (3 * cos((b-a)/4))

        def p(r, t, offset=0):
            return (24 + r * (cos(t) - offset*sin(t)),
                    24 + r * (sin(t) + offset*cos(t)))

        curve(*p(outer, a), [
            (*p(outer, a, k), *p(outer, b, -k), *p(outer, b)),
            (*p(outer, b), *p(inner, b), *p(inner, b)),
            (*p(inner, b, -k), *p(inner, a, k), *p(inner, a))],
            *colors, silhouette=bool(edge), sil_w=edge)

    for angle in range(0, 360, 90):
        sector(9.75, 20.75, angle-46, angle+46, ("#FF412F", "#B40B28"), 3.75)
    for angle in range(0, 360, 90):
        sector(10.75, 20, angle-36, angle+36, ("#FF8052", "#EA1226"))
        sector(9.75, 20.75, angle+27, angle+63, ("#FFFFFF", "#86AAC6"))
        sector(11, 19.75, angle+27, angle+63, ("#FFFFFF", "#DAEDFA"))
        stroke(arc(24, 24, 18, 18, angle-19, angle+17, 6), "#FFB699", 1.5)

    new("question")
    disc(24, 24, 20.5, ("#AD74FF", "#4F16A7"), 3.75)
    disc(24, 22.75, 19, ("#E4CAFF", "#9869FF"))
    disc(24, 24, 18.5, ("#9C5DFF", "#5C20CB"))
    # Keep the gap below the hook open even after rasterizing at 16 px.
    hook = [(16.5, 12.5, 20, 10.75, 24, 10.75),
            (29, 10.75, 32, 13.5, 32, 17.25),
            (32, 23, 24, 22.75, 24, 27.25)]
    i.bezier_stroke(16.5, 16.75, [
        dict(kind="Cubic_To", cx1=a, cy1=b, cx2=c, cy2=d, x=u, y=v)
        for a, b, c, d, u, v in hook], WHITE, 5.75)
    disc(24, 35.25, 3.25, (WHITE,))

    new("temperature")
    rect(13,4,14,32,7,STEEL,3.75)
    disc(20,34,10,STEEL,3.75)
    rect(17,13,6,22,3,RED)
    disc(20,34,6.75,RED)
    disc(18,32,2,(WHITE,))
    for y in range(7,29,7):
        stroke([(32,y),(39 if y%2 else 36,y)],INK,3)

    new("humidity")
    curve(24,3,[(21,11,8,20,8,29),(8,49,40,49,40,29),(40,20,27,11,24,3)],
                  *BLUE,sil_w=3.8)
    stroke([(15,25),(13.75,29),(14.5,33),(17,36)],WHITE,3.75)

    new("pressure")
    rect(18,35,12,10,2,GOLD,3.5)
    disc(24,22,18.5,STEEL,3.75)
    disc(24,22,15.5,(INK,))
    disc(24,22,13.5,(WHITE,"#CCEEFB"))
    for a,b,c in [(155,214,"#00AE95"),(224,273,"#ECAC0E"),(283,382,"#EB2247")]:
        stroke(arc(24,22,10.5,10.5,a,b),c,3.5)
    stroke([(20,26),(31,14)],INK,2.8)
    disc(24,22,3,DARK)

    new("level")
    rect(10,4,28,40,6,STEEL,3.5)
    rect(14,8,20,32,3,DARK)
    rect(14,19,20,21,3,BLUE)
    stroke([(15,19),(33,19)],WHITE,2.25)
    for y in (13,24,31,37):
        stroke([(15,y),(20,y)],WHITE,1.75)

    new("flow")
    rect(6,12,36,24,2,STEEL,3.5)
    for x in [3,38]:
        rect(x,8,7,32,2,BLUE,3.25)
    i.poly([(12,20),(23,20),(23,15),(36,24),(23,33),(23,28),(12,28)],*DARK,silhouette=False)

    new("sensor")
    rect(20,21,8,20,3,STEEL,3)
    rect(12,38,24,6,2,DARK,3)
    for a in (0,180):
        for r in (12,20):
            stroke(arc(24,20,r,r,a-46,a+46), "#18ACEE",3.75,6.25)
    disc(24,20,6.5,GREEN,3.75)
    disc(22,18,2,(WHITE,))

    new("voltage")
    bolt()

    new("valve")
    rect(21,11,6,19,2,STEEL,3)
    rect(10,5,28,8,4,RED,3.5)
    rect(5,25,38,12,2,STEEL,3.5)
    for x in (4,38):
        rect(x,20,6,22,1.5,STEEL,3.5)
    disc(24,30,10,BLUE,3.5)
    disc(24,30,4.75,STEEL,2)

    new("fan")
    rect(4,4,40,40,7,STEEL,3.5)
    disc(24,24,17.5,DARK)
    for a in range(0,360,90):
        def rot(x,y):
            t=radians(a)
            return (24+x*cos(t)-y*sin(t),24+x*sin(t)+y*cos(t))
        curve(*rot(0,0),[rot(-15,-3)+rot(-14,-14)+rot(-2,-15),
                                  rot(7,-16)+rot(0,-10)+rot(0,0)],*BLUE,silhouette=False)
    disc(24,24,5,STEEL,2.5)

    new("motor")
    rect(8,36,28,6,2,DARK,3.5)
    rect(30,20,15,9,2,STEEL,3)
    rect(4,10,32,28,7,BLUE,3.5)
    rect(11,5,14,7,2,GOLD,3)
    oval(32,24,6,14,STEEL,3)
    oval(32,24,3.5,8,DARK)
    for y in (16,23,30):
        stroke([(8,y),(23,y)],"#174474",3)

    new("pump")
    rect(7,34,32,8,2,DARK,3)
    rect(19,8,23,10,2,BLUE,3.5)
    rect(36,4,7,18,2,STEEL,3)
    disc(21,25,16,BLUE,3.5)
    disc(21,25,10,STEEL,3)
    disc(21,25,6,DARK)

    new("factory")
    rect(33,4,9,34,2,RED,3.5)
    rect(33,10,9,5,0,(WHITE,))
    i.poly([(4,24),(17,14),(17,24),(30,14),(30,24),(44,24),(44,42),(4,42)],
           *STEEL,sil_w=3.75)
    for x in (8,21,34):
        rect(x,29,7,8,1,BLUE,2)

    for name in ("graph","pulse","trend","spectrum","terminal","signal-loss"):
        new(name)
        rect(3,6,42,36,5,STEEL,3.5)
        rect(6,9,36,30,3,DARK)
        if name=="graph":
            for x,y,c in [(10,25,BLUE),(20,19,GREEN),(30,12,GOLD)]:
                rect(x,y,8,35-y,1,c)
        elif name=="pulse":
            stroke([(8,25),(15,25),(20,14),(26,33),(31,21),(34,25),(40,25)],"#4DFFD8",3.25)
        elif name=="trend":
            stroke([(10,32),(19,22),(25,27),(37,14)],"#92FF66",3.5)
            stroke([(28,14),(37,14),(37,23)],"#92FF66",3.5)
        elif name=="spectrum":
            for k,h in enumerate([8,17,24,11,19,7]):
                rect(9+k*5.25,24-h/2,3.5,h,1.5,("#56FFDE","#248CFF"))
        elif name=="terminal":
            stroke([(12,16),(20,23),(12,30)],"#76FF91",3.5)
            stroke([(24,30),(34,30)],WHITE,3)
        else:
            stroke([(11,24),(17,24),(21,18),(28,29),(32,24),(37,24)],"#B7CAEB",3)
            stroke([(11,38),(37,10)],"#FF3547",4.5,7.75)

    new("database")
    for y in [29,19,9]:
        barrel(24,y,34,10,("#128DDB","#103594"),("#BBFAFF","#34C6FA"))
        stroke([(12,y+6),(12,y+9)],WHITE,2.5)

    new("server")
    for y in [4,18,32]:
        rect(5,y,38,12,3,STEEL,3.5)
        rect(9,y+3,17,6,2,DARK)
        disc(36,y+6,3,GREEN,1.75)

    new("network")
    stroke([(24,12),(24,25)],INK,4)
    stroke([(11,35),(11,24),(37,24),(37,35)],INK,4)
    for x,y,c in [(24,10,BLUE),(11,36,TEAL),(37,36,GOLD)]:
        rect(x-8,y-6,16,12,2,c,3.5)
        stroke([(x-4,y-3),(x+4,y-3)],WHITE,1.5)

    new("secure")
    curve(24,3,[(29,6,37,9,42,9),(42,26,40,36,24,45),
                        (8,36,6,26,6,9),(11,9,19,6,24,3)],*BLUE,sil_w=3.8)
    stroke([(14,23),(22,31),(35,15)],WHITE,5)

    new("lock")
    stroke(arc(24,17,10,12,180,360), "#A6C5DA",6,9)
    for x in (14,34):
        stroke([(x,17),(x,24)],"#A6C5DA",6,9)
    rect(7,18,34,25,5,GOLD,3.75)
    disc(24,28,4,(INK,))
    rect(22,28,4,10,2,(INK,))

    new("key")
    stroke([(18,30),(40,8)],"#FFB31C",7.5,11)
    for x in (32,39):
        stroke([(x,48-x),(x+5,53-x)],"#FFB31C",5.5,9)
    disc(15,33,11,GOLD,3.5)
    disc(15,33,5,DARK)
    stroke([(21,24),(39,6)],"#FFFDAA",2.5)

    new("box")
    i.iso_box(-11,-11,0,22,22,20,("#FFEEA2","#FFD266"),("#FFCA61","#E68721"),
              ("#DA912B","#99411D"),oy=34,sil_w=3.5)
    i.poly([(12,9),(17,6.5),(36.5,16.5),(36.5,25),(31.5,27.5),(31.5,19)],
           "#FFFEDE","#FFF0BF",silhouette=False)

    new("forklift")
    rect(3,23,26,14,3,GOLD,3.5)
    stroke([(8,23),(10,10),(20,10),(24,23)],INK,3.5)
    stroke([(31,6),(31,34),(44,34)],INK,4)
    rect(35,17,10,13,1,("#F7D186","#AD6328"),2.5)
    for x in (10,25):
        disc(x,37,6,DARK,2.5)
        disc(x,37,2.75,STEEL)

    new("hardhat")
    rect(7,10,34,30,15,GOLD,3.5)
    rect(19,6,10,26,4,GOLD,3.5)
    stroke([(14,18),(16,28)],"#AA5312",2.5)
    stroke([(34,18),(32,28)],"#AA5312",2.5)
    rect(3,29,42,10,5,GOLD,3.75)
    stroke([(9,32),(38,32)],"#FFFDD1",1.75)

    new("fire")
    curve(19,3,[(32,8,27,17,33,20),(36,17,36,14,36,14),
                        (61,53,-5,56,9,22),(15,12,14,17,14,20),
                        (21,15,22,11,19,3)],"#FFAF22","#DF0D26",sil_w=3.75)
    curve(24,21,[(24,28,15,30,18,38),(22,47,42,39,24,21)],
                  "#FFFFBE","#FFBA16",silhouette=False)

    new("cooling")
    for a in range(0,360,60):
        def p(x,y):
            t=radians(a)
            return (24+x*cos(t)-y*sin(t),24+x*sin(t)+y*cos(t))
        stroke([p(0,0),p(20,0)],"#56E6FF",3.75,6.375)
        stroke([p(13,-5),p(17,0),p(13,5)],"#56E6FF",3,5.625)
    disc(24,24,4,(WHITE,))

    new("timer")
    rect(19,3,10,7,2,STEEL,3)
    stroke([(35,14),(39,10)],"#ED3847",5,8)
    disc(24,26,18,STEEL,3.5)
    disc(24,26,14,DARK)
    i.poly([(24,26)]+arc(24,26,12,12,-90,42,10),*GOLD,silhouette=False)
    stroke([(24,26),(33,34)],WHITE,2.5)
    disc(24,26,2.5,(WHITE,))

    new("radio")
    rect(9,6,30,37,5,DARK,3.5)
    rect(13,10,22,11,2,GREEN)
    for x in [16,23,30]:
        for y in (27,34):
            rect(x-2,y,4,3,1,STEEL)
    stroke([(33,6),(33,2)],INK,4)

    new("plug")
    for x in [17,31]:
        rect(x-3,4,6,17,2,STEEL,3.5)
    stroke([(24,29),(24,44)],INK,6)
    rect(10,17,28,20,9,TEAL,3.5)
    rect(7,15,34,7,2,TEAL,3.5)
    stroke([(9,22),(39,22)],INK,2)
    stroke([(16,26),(19,30)],WHITE,2.25)

    new("light")
    rect(17,30,14,14,4,STEEL,3.5)
    for y in (36,40):
        stroke([(17,y),(31,y-1)],INK,2)
    curve(17,32,[(17,28,9,25,9,17),(9,-1,39,-1,39,17),
                         (39,25,31,28,31,32),(31,34,17,34,17,32)],*GOLD,sil_w=3.5)
    stroke([(21,32),(18,19),(24,23),(30,19),(27,32)],"#A45907",2.125)
    stroke([(14,16),(16,11),(21,8)],WHITE,2.5)

    # Connectivity. The two halves pull apart on the same diagonal axis.
    # Shape, spacing and the interruption marks carry state without colour.
    for connected in (True, False):
        new("online" if connected else "offline")
        gap = 1 if connected else 7

        def connector(u, v):
            return (24 + (u + v) * .7071, 24 + (v - u) * .7071)

        for sign in (-1, 1):
            def end(u, v):
                return connector(sign * u, sign * v)

            stroke([end(gap + 6, 0), end(25, 0)], INK, 8)
            stroke([end(gap + 6, 0), end(25, 0)], "#97AEC5", 4)
            shell = [end(gap + u, v) for u, v in
                     [(0, -9), (7, -9), (11, -5), (11, 5), (7, 9), (0, 9)]]
            i.poly(shell, *(GREEN if connected else STEEL), sil_w=3.5)
            stroke([end(gap + 4, -6), end(gap + 7, -4)], WHITE, 2)
            stroke([end(gap, -10), end(gap, 10)], INK, 4)
            stroke([end(gap, -9), end(gap, 9)], "#106F61" if connected else "#647D97", 2)
        if connected:
            stroke([connector(0, -10), connector(0, 10)], INK, 2.5)
            for a, b in [((7, 17), (3, 16)), ((12, 11), (8, 7)), ((18, 7), (17, 3))]:
                stroke([a, b], "#5BDC66", 3, 5)
        else:
            for v in (-4, 4):
                stroke([connector(-6, v), connector(-1, v)], "#FFC656", 3, 5)
            for sign in (-1, 1):
                stroke([connector(0, 13 * sign), connector(0, 22 * sign)],
                       "#F33448", 4, 6.5)

    new("reconnect")
    stroke(arc(24, 24, 17, 17, 38, 331), INK, 9)
    i.line(arc(24, 24, 17, 17, 38, 331), "#FFED6E", 5.75,
           end_color="#FF9018", grad_dir="v")
    i.poly([(32, 18), (45, 12), (43, 27)], *GOLD, sil_w=3.5)
    for x in (20, 28):
        rect(x - 1.5, 15, 3, 9, 1, STEEL, 2.5)
    rect(17, 21, 14, 10, 4, BLUE, 3)
    stroke([(24, 31), (24, 35)], INK, 4)

    new("ethernet")
    rect(20, 27, 8, 18, 3, BLUE, 3.5)
    rect(11, 4, 26, 26, 3, STEEL, 3.5)
    rect(13, 6, 22, 13, 1, DARK)
    for x in (15, 20, 25, 30):
        rect(x, 6, 3, 10, 1, GOLD)
    rect(9, 21, 30, 12, 3, BLUE, 3.5)
    stroke([(10, 21), (38, 21)], INK, 2)
    rect(17, 32, 14, 6, 2, BLUE, 2.5)
    stroke([(15, 26), (33, 26)], "#C6F8FF", 2.25)

    new("router")
    for x in (9, 39):
        rect(x - 2, 5, 4, 24, 2, STEEL, 3.5)
    for r in (6, 12):
        stroke(arc(24, 21, r, r, 222, 318), "#20C5FA", 2.75, 4.75)
    disc(24, 21, 2.5, BLUE, 2)
    i.poly([(4, 30), (10, 25), (38, 25), (44, 30), (44, 39), (4, 39)],
           *STEEL, sil_w=3.5)
    rect(4, 30, 40, 11, 3, DARK, 3.5)
    for x in (10, 17, 24):
        disc(x, 35.5, 2.125, GREEN)
    rect(32, 34, 7, 3, 1, BLUE)

    new("vpn")
    curve(24, 3, [(29, 6, 37, 9, 42, 9), (42, 26, 40, 36, 24, 45),
                  (8, 36, 6, 26, 6, 9), (11, 9, 19, 6, 24, 3)],
          "#BEA6FF", "#4B29BC", sil_w=3.8)
    stroke([(9, 12), (17, 10), (24, 6.5)], "#EDDEFF", 1.75)
    stroke([(18, 22)] + arc(24, 18, 6, 6, 180, 360, 10) + [(30, 22)], INK, 6)
    stroke([(18, 22)] + arc(24, 18, 6, 6, 180, 360, 10) + [(30, 22)], WHITE, 3)
    rect(14, 20, 20, 13, 3, GOLD, 3)
    disc(24, 25.5, 2.5, (INK,))
    stroke([(24, 26), (24, 30)], INK, 2.5)

    # Keep the tray and its LEDs identical as the transfer state changes.
    for name in ("download", "upload", "stalled"):
        new(name)
        rect(4, 33, 40, 10, 3, STEEL, 3.5)
        rect(8, 36, 18, 4, 2, DARK)
        disc(38, 38, 2.25, RED if name == "stalled" else GREEN, 1.5)
        if name == "stalled":
            for x in (11, 27):
                rect(x, 5, 10, 23, 2, RED, 3.75)
                stroke([(x + 3, 9), (x + 3, 19)], "#FFD4BD", 1.875)
        else:
            down = name == "download"
            def arrow(x, y):
                return (x, y if down else 34 - y)
            i.poly([arrow(x, y) for x, y in
                    [(18, 4), (30, 4), (30, 16), (40, 16), (24, 30), (8, 16), (18, 16)]],
                   *(BLUE if down else GREEN), sil_w=3.75)
            stroke([arrow(21, 7), arrow(21, 18)], WHITE, 2)

    new("queued")
    i.poly([(10, 8), (38, 8), (37, 15), (28, 24), (37, 33),
            (38, 40), (10, 40), (11, 33), (20, 24), (11, 15)],
           "#F5FFFF", "#88C9ED", sil_w=3.75)
    i.poly([(14, 14), (34, 14), (24, 24)], *GOLD, silhouette=False)
    stroke([(24, 22), (24, 33)], "#F3A214", 2.5)
    i.poly([(12, 38), (24, 29), (36, 38)], *GOLD, silhouette=False)
    for y in (4, 38):
        rect(7, y, 34, 6, 2, BLUE, 3.5)

    new("backup")
    for y in (26, 17, 8):
        barrel(19, y, 30, 9, ("#88A5C5", "#385176"), STEEL)
        stroke([(9, y + 5), (9, y + 8)], WHITE, 2.5)
    disc(32, 31, 13, GREEN, 3.5)
    stroke(arc(32, 31, 7.5, 7.5, -45, 205), WHITE, 3.25)
    i.poly([(21.5, 26), (30.5, 28), (28, 19.75)], WHITE, silhouette=False)

    return icons
