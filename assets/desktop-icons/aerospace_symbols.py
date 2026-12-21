"""OV-1 air, space and ground symbols with shared CVIF and GLB geometry.

The models use a Z-up coordinate system with the nose along positive Y.
The camera projects onto a 48-unit square. The optional GLB export uses
the same orthographic view and converts the meshes to glTF's Y-up axes.
"""
from pathlib import Path
from math import sin, cos, radians, sqrt, pi
from itertools import chain
import json
import struct

from field_symbols import Sheet, ICE, BLACK, PAPER, SILVER, ORANGE
from instruments import BLUE, STEEL, GOLD, RED, DARK, INK, WHITE

ALLOY = ('#F1FDFF', '#99B8CE')
SLATE = ('#7294B0', '#33465F')
CARBON = ('#495D76', '#142235')
GLASS = ('#38A8D6', '#0B233D')
SEA = ('#53F6FF', '#035ABB')
EMBER = ('#FF7F38', '#EA252B')
JADE = ('#42FED3', '#02898A')


def add(*items):
    return tuple(map(sum, zip(*items)))


def mul(a, k):
    return tuple(f*k for f in a)


def diff(a, b):
    return add(a, mul(b, -1))


def dot(u, v):
    return sum(x*y for x, y in zip(u, v))


def unit(v):
    return mul(v, 1/sqrt(dot(v, v)))


def cross(a, b):
    x, y, z = a
    i, j, k = b
    return (y*k-z*j, z*i-x*k, x*j-y*i)
X, Y, Z = (1, 0, 0), (0, 1, 0), (0, 0, 1)


def basis(n):
    n = unit(n)
    u = unit(cross(n, Z if abs(n[2])<.96 else Y))
    return u, cross(n, u)


def circle(c, n, r, k=24, b=None):
    u, v = b or basis(n)
    return [add(c, mul(u, r*cos(2*pi*i/k)), mul(v, r*sin(2*pi*i/k))) for i in range(k)]


def hull(points):
    def half(pts):
        stack = []
        for v in pts:
            while len(stack)>1:
                a, b = stack[-2:]
                if (b[0]-a[0])*(v[1]-a[1])-(b[1]-a[1])*(v[0]-a[0])>1e-6:
                    break
                stack.pop()
            stack.append(v)
        return stack[:-1]
    q = sorted(set(points))
    return half(q)+half(reversed(q))


def simplify(pts, n=16):
    pts = pts.copy()
    while len(pts)>n:
        def cost(i):
            a, b, c = pts[i-1], pts[i], pts[(i+1)%len(pts)]
            return abs((b[0]-a[0])*(c[1]-a[1])-(b[1]-a[1])*(c[0]-a[0]))
        pts.pop(min(range(len(pts)), key=cost))
    return pts

class Model:
    def __init__(self, key, az=45, el=35.2644, span=41):
        self.key=key
        self.parts=[]
        self.layers=[]
        self.span=span
        self.az=az
        self.el=el
        a, e = radians(az), radians(el)
        self.right=(cos(a), -sin(a), 0)
        self.down=(sin(a)*sin(e), cos(a)*sin(e), -cos(e))
        self.eye=(sin(a)*cos(e), cos(a)*cos(e), sin(e))

    def ellipse(self, c, n, r, col, edge=0, seam=0):
        self.layers.append(('ellipse', circle(c, n, r, 4), col, edge, seam))

    def mesh(self, name, faces, col):
        self.parts.append((name, faces, col))

    def paint(self, pts, col, edge=0, seam=0, convex=False):
        self.layers.append(('hull' if convex else 'poly', pts, col, edge, seam))

    def face(self, name, pts, col, edge=0, seam=0):
        self.mesh(name, [pts], col)
        self.paint(pts, col, edge, seam)

    def loft(self, name, rings, col, edge=2, seam=0, draw=True):
        k = len(rings[0])
        faces = [rings[0][::-1], rings[-1]]
        for a, b in zip(rings, rings[1:]):
            faces.extend([a[j-1], a[j], b[j], b[j-1]] for j in range(k))
        self.mesh(name, faces, col)
        if draw:
            self.paint(list(chain.from_iterable(rings)), col, edge, seam, True)

    def tube(self, name, a, b, r, col, edge=1.9, cap=None, seam=0, tip=None, k=24, draw=True):
        v = unit(diff(b, a))
        rings = [circle(a, v, r, k), circle(b, v, tip if tip is not None else r, k)]
        self.loft(name, rings, col, edge, seam, draw)
        if cap and draw:
            self.face(name+' cap', circle(add(b, mul(v, .015)), v, tip or r, 16), cap)

    def bar(self, name, a, b, r, col, edge=1.85, seam=0):
        self.tube(name, a, b, r, col, edge, seam=seam, k=10)

    def rod(self, name, pts, width, color, edge=0):
        for a, b in zip(pts, pts[1:]):
            self.tube(name, a, b, width/2, (color, ), 0, k=10, draw=False)
        self.layers.append(('line', pts, color, edge, width))

    def ball(self, name, c, r, col, edge=1.9, seam=0):
        if isinstance(r, (float, int)):
            r = (r, r, r)
        rings = []
        for j in range(-6, 7):
            angle = j*1.559/6
            rings.append([add(c, (r[0]*cos(angle)*cos(i*pi/10), r[1]*cos(angle)*sin(i*pi/10),
                                 r[2]*sin(angle))) for i in range(20)])
        self.loft(name, rings, col, edge, seam)

    def plate(self, name, pts, extrude, face, wall=SLATE, edge=2, seam=0):
        bottom = [add(v, extrude) for v in pts]
        self.loft(name, [bottom, pts], wall, edge, seam)
        self.face(name+' surface', pts, face)

    def box(self, name, c, u, v, w, cols, edge=2.2, seam=.9):
        def at(x, y, z):
            return add(c, mul(u, x), mul(v, y), mul(w, z))
        corners = [at(i, j, k) for i in (-1, 1) for j in (-1, 1) for k in (-1, 1)]
        self.paint(corners, BLACK, edge, 0, True)
        for j, ax in enumerate((u, v, w)):
            for s in (-1, 1):
                f = []
                for a, b in [(-1, -1), (1, -1), (1, 1), (-1, 1)]:
                    params = [a, b]
                    params.insert(j, s)
                    f.append(at(*params))
                self.mesh(name, [f], cols[j])
                if dot(ax, self.eye)*s>0:
                    self.paint(f, cols[j], 0, seam)

    def project(self, v):
        return (dot(v, self.right), dot(v, self.down))

    def render(self, sheet):
        sheet.new(self.key)
        xy = [self.project(pt) for _, pts, *_ in self.layers for pt in pts]
        lo = tuple(min(x) for x in zip(*xy))
        hi = tuple(max(x) for x in zip(*xy))
        center = mul(add(lo, hi), .5)
        s = self.span/max(diff(hi, lo))
        self.origin=center
        self.scale=s
        for mode, pts, col, edge, seam in self.layers:
            path = [add((24, 24), mul(diff(self.project(v), center), s)) for v in pts]
            if mode=='ellipse':
                mid = mul(add(path[0], path[2]), .5)
                curves = []
                for j, a in enumerate(path):
                    b = path[(j+1)%4]
                    u = add(a, mul(diff(b, mid), .55228475))
                    v = add(b, mul(diff(a, mid), .55228475))
                    curves.append((*u, *v, *b))
                if seam:
                    sheet.line([add(mid, mul(diff(path[0], mid), cos(t*pi/7)),
                                    mul(diff(path[1], mid), sin(t*pi/7))) for t in range(15)], INK, seam*s)
                sheet.curve(path[0], curves, col, edge*s)
                continue
            if mode=='line':
                sheet.line(path, col, seam*s, edge*s)
                continue
            if mode=='hull':
                path = hull(path)
            if len(path)<3:
                continue
            path = simplify(path, 15 if seam else 16)
            if seam:
                sheet.line(path+[path[0]], INK, seam*s)
            sheet.poly(path, col, edge*s)

    def triangles(self):
        # In glTF coordinates X is right, Y is up, Z is forward.
        for name, faces, col in self.parts:
            center = mul(add(*[q for f in faces for q in f]), 1/sum(map(len, faces)))
            for f in faces:
                for k in range(2, len(f)):
                    a, b, c = f[0], f[k-1], f[k]
                    n = cross(diff(b, a), diff(c, a))
                    if dot(n, n)<1e-15:
                        continue
                    n = unit(n)
                    if (len(faces)>1 and dot(n, diff(a, center))<0) or (len(faces)==1 and dot(n, self.eye)<0):
                        b, c = c, b
                        n = mul(n, -1)
                    yield name, col, (a, b, c), n

    def save(self, directory):
        geom = {}
        for name, col, tri, n in self.triangles():
            stream = geom.setdefault((name, col), [])
            for v in reversed(tri):
                stream.append((v[0], v[2], v[1], n[0], n[2], n[1]))
        data = bytearray()
        doc = dict(asset=dict(version='2.0', generator='CuBit OV-1'), scene=0, scenes=[dict(nodes=[0])],
                 nodes = [dict(name=self.key, children=[])], meshes=[], materials=[], buffers=[], bufferViews=[], accessors=[])
        mats = {}
        for (name, col), stream in geom.items():
            if col not in mats:
                mats[col]=len(mats)
                rgb = [sum((int(v[i:i+2], 16)/255)**2.2 for v in col)/len(col) for i in (1, 3, 5)]
                doc['materials'].append(dict(name=col[0], doubleSided=True, pbrMetallicRoughness=dict(
                    baseColorFactor = rgb+[1], metallicFactor=.12, roughnessFactor=.58)))
            start = len(data)
            for vertex in stream:
                data.extend(struct.pack('<6f', *vertex))
            view = len(doc['bufferViews'])
            doc['bufferViews'].append(dict(buffer=0, byteOffset=start, byteStride=24, byteLength=len(data)-start, target=34962))
            acc = len(doc['accessors'])
            coords = list(zip(*stream))[:3]
            doc['accessors'].append(dict(bufferView=view, componentType=5126, count=len(stream), type='VEC3',
                                         min = list(map(min, coords)), max=list(map(max, coords))))
            doc['accessors'].append(dict(bufferView=view, componentType=5126, count=len(stream), type='VEC3', byteOffset=12))
            mesh = len(doc['meshes'])
            doc['meshes'].append(dict(name=name, primitives=[dict(attributes=dict(POSITION=acc, NORMAL=acc+1), material=mats[col])]))
            doc['nodes'][0]['children'].append(len(doc['nodes']))
            doc['nodes'].append(dict(name=name, mesh=mesh))
        def gl(v):
            return [v[0], v[2], v[1], 0]
        target = add(mul(self.right, self.origin[0]), mul(self.down, self.origin[1]))
        matrix = gl(self.right)+gl(mul(self.down, -1))+gl(self.eye)+gl(add(target, mul(self.eye, 125)))
        matrix[-1]=1
        doc['scenes'][0]['nodes'].append(len(doc['nodes']))
        doc['nodes'].append(dict(camera=0, name='CuBit isometric camera', matrix=matrix))
        doc['cameras']=[dict(type='orthographic', orthographic=dict(xmag=24/self.scale, ymag=24/self.scale, znear=.1, zfar=300))]
        doc['buffers']=[dict(byteLength=len(data))]
        header = json.dumps(doc, separators=(',', ':')).encode()
        header+=b' '*(-len(header)%4)
        (directory / (self.key + '.glb')).write_bytes(struct.pack('<4sIIII', b'glTF', 2, 28+len(header)+len(data), len(header), 0x4E4F534A)+header+
                                          struct.pack('<II', len(data), 0x004E4942)+data)


def reflector(m, c, n, r, depth, focus, mini=False):
    n = unit(n)
    u, v = basis(n)
    def at(t, x, y):
        return add(c, mul(n, t), mul(u, x), mul(v, y))
    def ring(t, f):
        return circle(at(t, 0, 0), n, r*f, 32)
    # Revolve the parabolic section about the feed axis.
    rings = [ring(-.68, .19)]+[ring(depth*(i/8)**2-.48, i/8) for i in range(2, 9)]
    m.loft('Reflector back', rings, SLATE, 2.0, 1.25)
    m.loft('Silver lip', [ring(depth-.48, 1), ring(depth, 1)], STEEL, 1.68)
    m.parts[-1]=('Silver lip', m.parts[-1][1][2:], STEEL)
    m.parts[-2]=('Reflector back', m.parts[-2][1][:1]+m.parts[-2][1][2:], SLATE)
    m.loft('Parabolic bowl', [ring(depth*(i/10)**2, i/10) for i in range(10, 0, -1)], ALLOY, 0, draw=False)
    name, faces, col = m.parts[-1]
    m.parts[-1]=(name, faces[1:], col)
    m.ellipse(at(depth, 0, 0), n, r, PAPER, 1.87)
    m.ellipse(at(depth, 0, 0), n, r*.875, ('#6182A7', '#E9FBFF'))
    if not mini:
        m.ellipse(at(depth-.28, 0, 0), n, r*.71, ('#8FB4CE', '#F9FFFF'))
        for deg in (-85, 35, 155):
            a = radians(deg)
            m.rod('Feed support', [at(depth-.22, r*.978*cos(a), r*.978*sin(a)), at(focus, 0, 0)], .83, INK)
    else:
        m.rod('Feed support', [at(-.17, 0, 0), at(focus, 0, 0)], 1.18, INK)
    m.tube('Receiver', at(focus-.54, 0, 0), at(focus+1.44, 0, 0), 1.31 if mini else 1.81, ORANGE, 1.65, GOLD, 1.24)


def station():
    m = Model('ground-stn', 42)
    # Turntable, yoke and inclined azimuth/elevation reflector.
    m.tube('Base flange', (0, 0, 0), (0, 0, 2.55), 10.85, SLATE, 2.1, ALLOY)
    m.tube('Turntable', (0, 0, 2.65), (0, 0, 5.15), 8.36, CARBON, 0, SILVER, 1)
    m.tube('Azimuth collar', (0, 0, 4.14), (0, 0, 5.42), 8.32, ORANGE, 0, SILVER)
    for s in (-1, 1):
        x = s*4.6
        m.plate('Elevation fork', [(x, -4.6, 5.22), (x, 4.6, 5.22), (x, 2.28, 17.12),
                  (x, -2.89, 17.12)], (-1.7*s, 0, 0), ALLOY, SLATE, 2, 1.4)
    m.tube('Elevation axle', (-5.2, 0, 15), (5.4, 0, 15), 2.65, SLATE, 1.7, DARK)
    m.tube('Bearing cap', (5.41, 0, 15), (5.87, 0, 15), 1.25, BLUE, 0, ICE)
    n = unit((-.4, .55, .89))
    m.tube('Dish mount', (0, 0, 15), add((0, 0, 15), mul(n, 4.7)), 3.24, STEEL, 1.4)
    reflector(m, add((0, 0, 15), mul(n, 5.11)), n, 15.35, 5.45, 18.3)
    return m


def satellite():
    m = Model('satellite', 48)
    m.tube('Solar wing boom', (-15.21, 0, 0), (15.21, 0, 0), 1.63, SLATE, 2.25)
    # Keep both wings coplanar and tip the cell surfaces towards the camera.
    for s in (-1, 1):
        def a(x, v, h=0):
            return (x*s, v*.86+h*.51, -v*.51+h*.86)
        def panel(lo, hi, w, h):
            return [a(lo, -w, h), a(hi, -w, h), a(hi, w, h), a(lo, w, h)]
        m.plate('Array frame', panel(14.64, 31.79, 6.3, .44), (0, -.48, -.82), ICE, SLATE, 2.95, 1.6)
        m.face('Photovoltaic cells', panel(15.29, 31.15, 5.71, .49), ('#468DFF', '#192596'))
        for x in (20.57, 25.86):
            m.rod('Cell gap', [a(x, -5.7, .57), a(x, 5.7, .57)], .52, '#6BD5FF')
        m.rod('Power rail', [a(15.29, 0, .57), a(31.15, 0, .57)], .61, '#A1E2FF')
    m.tube('Aft bell', (0, -6, 0), (0, -11, 0), 2.03, SLATE, 2.35, STEEL, tip=4.3)
    m.tube('Service module', (0, -8, 0), (0, 6, 0), 7.35, ('#FFC329', '#CC5A05'), 2.7, GOLD, 1.3, k=10)
    def ring(y, r):
        return [(r*cos(i*pi/4+pi/8), y, r*sin(i*pi/4+pi/8)) for i in range(8)]
    back, front = ring(-6.5, 7.78), ring(5.52, 7.78)
    m.tube('Rear band', (0, -7, 0), (0, -5.9, 0), 7.88, SLATE, 1.7, STEEL, k=12)
    m.loft('Foil insulation', [back, front], GOLD, 2)
    for i, col in [(3, ORANGE), (2, ('#FFFFA4', '#FFC334')), (1, GOLD), (0, ('#FFB02A', '#F47713'))]:
        m.paint([back[i], front[i], front[i-1], back[i-1]], col)
    t = 4.49
    m.tube('Retention band', (0, t, 0), (0, t+1.25, 0), 7.89, SLATE, 1.3, GOLD, k=12)
    m.tube('Instrument collar', (0, 5.75, 0), (0, 8.05, 0), 4.26, DARK, 1.8, SLATE)
    m.tube('Antenna base', (0, -2, 6.87), (0, -2, 8.41), 2.67, SLATE, 1.33, ALLOY)
    m.rod('Antenna', [(0, -2, 8.31), (0, -2, 13.33)], 1.31, INK)
    m.ball('Antenna cap', (0, -2, 13.33), 1.35, EMBER, 1.49)
    reflector(m, (0, 7.57, 0), Y, 6.35, 2.5, 7.44, True)
    return m


def radar():
    m = Model('radar', 43)
    m.box('Concrete footing', (0, 0, 1), (9.25, 0, 0), (0, 8.1, 0), (0, 0, 1.42), (SLATE, SILVER, ALLOY), 2.35)
    m.box('Bolt plate', (0, 0, 3.04), (6.78, 0, 0), (0, 6.78, 0), (0, 0, .64), (CARBON, SLATE, DARK), 1.3)
    for j in (0, 1):
        for s in (-1, 1):
            m.rod('Cross brace', [(s*5.2, 5.2, 4.22) if j else (5.2, s*5.2, 4.22),
                                 (-s*3.4, 3.4, 14) if j else (3.4, -s*3.4, 14)], .89, '#556B85', 1.92)
    for x in (-1, 1):
        for y in (-1, 1):
            m.rod('Truss leg', [(x*5.4, y*5.4, 3.8), (x*3.27, y*3.27, 14.5)], 2.21, '#FF7528', 3.45)
    m.box('Swivel plate', (0, 0, 13.64), (4.74, 0, 0), (0, 4.74, 0), (0, 0, .75), (SLATE, SILVER, STEEL), 1.56)
    m.tube('Rotation bearing', (0, 0, 13.6), (0, 0, 16.39), 6.18, SLATE, 2.05, DARK)
    m.box('Drive housing', (0, 0, 17.64), (3.55, 0, 0), (0, 3.12, 0), (0, 0, 2.58), (DARK, SLATE, STEEL), 1.7)
    # Back-canted planar array on a rotating head.
    u = X
    v = unit((0, -.27, 1))
    n = unit((0, 1, .27))
    c = (0, 0, 24.34)
    def a(x, z, t):
        return add(c, mul(u, x), mul(v, z), mul(n, t))
    m.box('Antenna casing', c, mul(u, 18.4), mul(n, 2.46), mul(v, 5.35), (SLATE, CARBON, STEEL), 2.42, 1.35)
    m.face('Array panel', [a(x, z, 2.51) for x, z in [(-17, -4.15), (17, -4.15), (17, 4.15), (-17, 4.15)]],
           ('#6FFAA5', '#018081'))
    for x in range(-12, 13, 4):
        m.rod('Array division', [a(x, -4.15, 2.57), a(x, 4.15, 2.57)], .51, '#0B4F51')
    m.rod('Feed rail', [a(-17, 0, 2.58), a(17, 0, 2.58)], .55, '#0B4F51')
    for x in (-16.54, 16.54):
        m.rod('End mast', [a(x, 5.11, 0), a(x, 8.48, 0)], 1.06, INK)
        m.ball('Obstruction light', a(x, 8.54, 0), 1.16, RED, 1.15)
    for x in (-9, -3, 3, 9):
        m.rod('Cooling rib', [a(x, 5.45, -1.37), a(x, 5.45, 1.28)], .62, '#59778F')
    return m


def aircraft_skin(m, name, stations, col, edge=2.3):
    # Each elliptical station has longitudinal position, half beam, height and centre.
    def point(i, a):
        y, w, h, z = stations[i]
        return (w*cos(radians(a)), y, z+h*sin(radians(a)))
    m.loft(name, [[point(i, a*15) for a in range(24)] for i in range(len(stations))], col, edge)
    return point


def helicopter():
    m = Model('helicopter', 56, span=41.3)
    # Conventional skid gear and paired cross-tubes below the cabin.
    for x in (-5.1, 5.1):
        m.rod('Skid shoe', [(x, -6.2, -7.24), (x, 8, -7.24), (x, 10, -6.74), (x, 11, -5.91)], 1.04, INK)
        for y in (-3.95, 6.25):
            m.rod('Skid leg', [(x, y, -7.24), (.59*x, y, -2.23)], 1.13, INK)
    m.rod('Mast', [(0, .55, 5.34), (0, .55, 14.25)], 1.57, '#4D647C', 2.88)
    # Tapered boom, stabilizer, swept fin and shrouded tail rotor.
    aircraft_skin(m, 'Tail boom', [(-23, 1.09, 1.1, 4.8), (-17.8, 1.61, 1.5, 3.64),
                  (-4.15, 2.83, 2.65, 1.24)], EMBER, 2)
    m.plate('Horizontal stabilizer', [(-5.25, -17.8, 3.95), (5.25, -17.8, 3.95),
             (5.1, -15.47, 3.89), (-5.1, -15.47, 3.89)], (0, 0, -.58), ALLOY, SLATE, 1.6, .88)
    m.plate('Tail fin', [(.8, -18.54, 3.45), (.8, -23.63, 12.12), (.8, -26.5, 12.14),
             (.8, -24.9, 1.95), (.8, -22.6, 1.5)], (-1.6, 0, 0), EMBER, ('#95212B', '#E5381A'), 2.12)
    m.face('Tail flash', [(.87, -22.15, 9.59), (.82, -23.06, 11.14), (.82, -26.29, 11.14), (.82, -26.08, 9.59)], PAPER)
    hub = (1.4, -22.76, 5.54)
    m.tube('Tail rotor duct', (-1.38, -22.76, 5.54), hub, 3.69, EMBER, 2, ICE)
    m.face('Tail fan', circle(add(hub, (.08, 0, 0)), X, 2.79, 16), CARBON)
    for a in (12, 102):
        u = mul((0, cos(radians(a)), sin(radians(a))), 2.26)
        m.rod('Fan blade', [add(hub, (.19, 0, 0), u), add(hub, (.19, 0, 0), mul(u, -1))], .69, '#CCD8E1')
    m.ball('Tail spinner', add(hub, (.31, 0, 0)), .86, GOLD, 0)
    for y in (-13.1, ):
        z = 3.64-(y+17.8)*.176
        m.tube('Visibility band', (0, y, z), (0, y+1.01, z-.18), 1.6+(y+17.8)*.103, ICE, 0)
    # A lofted teardrop cabin. Windshield and door glass follow its sections.
    body = [(-9, 1.5, 1.55, 2), (-6.55, 3.55, 3.52, 1.16), (-3.8, 4.66, 4.7, .62),
          (1.65, 5.1, 5.16, .45), (5.85, 5.06, 5.02, .26), (8.7, 4.67, 4.38, -.23),
          (11.5, 3.34, 3.09, -1.1), (12.72, 1.87, 1.86, -1.54), (13.11, .42, .64, -1.75)]
    q = aircraft_skin(m, 'Cabin', body, EMBER, 2.45)
    def outer(i, a, depth=.18):
        _, w, h, z = body[i]
        return add(q(i, a), (depth*cos(radians(a)), 0, depth*sin(radians(a))))
    def patch(name, i, j, a, b, colors):
        rows = [[outer(k, a+(b-a)*t/16, .29 if name=="Curved windshield" else .14) for t in range(17)] for k in range(i, j+1)]
        for l, r in zip(rows, rows[1:]):
            m.mesh(name, [[l[u], l[u+1], r[u+1], r[u]] for u in range(16)], colors)
        m.paint(list(chain.from_iterable(rows)), colors, 0, 0, True)
    patch('White lower fairing', 1, 7, -62, -18, ALLOY)
    patch('Windshield seal', 4, 7, -11, 150, BLACK)
    patch('Curved windshield', 4, 7, -4, 143, GLASS)
    m.rod('Windshield centre post', [outer(i, 86, .39) for i in range(4, 8)], .65, INK)
    m.rod('Pilot post', [outer(i, 33, .39) for i in range(4, 8)], .58, INK)
    m.rod('Windshield reflection', [outer(5, 103, .45), outer(5, 76, .45), outer(5, 56, .45)], .55, '#93F6FF')
    for i, j in ((2, 3), (3, 4)):
        # The frame sits slightly proud of each door.
        def pane(k, l, a, h):
            return add(mul(outer(k, a, h), .95), mul(outer(l, a, h), .05))
        for top, bottom, height, material in ((50, -9, .13, BLACK), (45, -4, .27, GLASS)):
            rows = [[pane(k, l, bottom+(top-bottom)*u/6, height) for u in range(7)] for k, l in ((i, j), (j, i))]
            m.mesh('Cabin windows', [[rows[0][k], rows[0][k+1], rows[1][k+1], rows[1][k]] for k in range(6)], material)
        m.paint(rows[0]+rows[1][::-1], GLASS, 0, 1.06)
    m.rod('Cabin door handle', [outer(3, -13), outer(2, -13)], .48, '#60272D')
    aircraft_skin(m, 'Engine fairing', [(-6.9, 1.44, 1.08, 4.69), (-4.1, 2.79, 2.13, 5.46),
                  (1.65, 2.86, 2.07, 5.7), (4.21, 1.71, 1.08, 4.92)], ORANGE, 1.61)
    m.tube('Exhaust', (1.72, -3.88, 5.43), (1.8, -7.14, 5.62), 1.13, SLATE, 1.48)
    for y in (-2.2, -1, .2):
        m.rod('Intake slot', [(2.38, y, 6.52), (2.85, y, 5.56)], .56, INK)
    m.tube('Rotor bearing', (0, .55, 7.68), (0, .55, 9.61), 1.78, STEEL, 1.47)
    for t in range(4):
        a = radians(56+41+90*t)
        def blade(r, v):
            return (r*cos(a)-v*sin(a), .55+r*sin(a)+v*cos(a), 14.33)
        m.plate('Main rotor blade', [blade(.45, -.48), blade(14.78, -1.11), blade(16.81, -1.44),
                    blade(16.83, .19), blade(4.25, .83), blade(.45, .48)], (0, 0, -.2), SLATE, CARBON, 1.26)
        m.face('Rotor tip', [blade(14.82, -1.1), blade(16.81, -1.44), blade(16.83, .19), blade(14.82, .3)], GOLD)
        name, faces, col = m.parts[-1]
        m.parts[-1]=(name, [[add(t, (0, 0, .042)) for t in f] for f in faces], col)
    m.tube('Main rotor hub', (0, .55, 13.99), (0, .55, 15.45), 1.71, DARK, 1.66, STEEL)
    return m


def quad():
    m = Model('quadcopter', 21, span=41)
    def motor(x, y, t):
        m.tube('Motor housing', (x, y, -1.25), (x, y, 3.21), 2.64, SLATE, 1.96, DARK)
        m.tube('Motor jacket', (x, y, -.12), (x, y, 1.54), 2.72, ORANGE, 0)
        m.tube('Rotor shaft', (x, y, 3.12), (x, y, 4.45), 1.08, BLACK, 1.51)
        a = radians(t)
        def b(l, w, z=4.45):
            return (x+l*cos(a)-w*sin(a), y+l*sin(a)+w*cos(a), z)
        m.plate('Two-blade propeller', [b(-8.2, .1), b(-6.52, -1.28), b(-5, -1.21), b(-1.06, -.6),
                   b(1.42, -.67), b(6.21, -1.07), b(8.2, -.1), b(6.52, 1.28), b(5, 1.21), b(1.06, .6),
                   b(-1.42, .67), b(-6.21, 1.07)], (0, 0, -.23), CARBON, BLACK, 1.38)
        m.tube('Propeller nut', (x, y, 4.32), (x, y, 5.22), 1.15, ALLOY, 1.16, PAPER)
    def arm(x, y):
        c = (x*.22, y*.19, .4)
        end = (x, y, .4)
        m.bar('Arm spar', c, end, 1.56, DARK, 1.97)
        m.bar('Arm shell', add(c, (0, 0, .88)), add(end, (0, 0, .88)), 1.11, ALLOY, .66)
    for x, y, a in [(-13.5, -14.1, 8), (13.5, -14.1, -46)]:
        arm(x, y)
        motor(x, y, a)
    for x in (-4.87, 4.87):
        m.rod('Landing legs', [(x*.72, -3, -1.24), (x, -4, -6.59), (x, 5.72, -6.59), (x*.76, 3, -1.41)], 1.15, INK)
    m.ball('Drone housing', (0, 0, 0), (6.94, 8.15, 3.89), CARBON, 2.27)
    for x in (-13.5, 13.5):
        arm(x, 14.1)
    m.ball('Upper shell', (0, -.44, 1.54), (6.75, 8.14, 3.62), ALLOY, 1.85, 1.52)
    m.ball('Top hatch', (0, -.68, 4.69), (3.7, 4.75, .91), PAPER, 0)
    for x in (-.84, .84):
        m.rod('Navigation strips', [(x, -2.55, 5.5), (x, 1.55, 5.51)], .81, '#FF631D')
    m.tube('Gimbal mount', (0, 5.13, -.72), (0, 5.13, -4.45), 2.15, SLATE, 2.01)
    m.box('Gimbal camera', (0, 6.28, -4.65), (3.32, 0, 0), (0, 2.55, 0), (0, 0, 2.55), (SLATE, CARBON, STEEL), 2.31)
    m.tube('Lens', (0, 8.86, -4.4), (0, 10.85, -4.4), 2.75, CARBON, 1.82, SEA, 1)
    m.face('Lens glass', circle((0, 10.9, -4.4), Y, 1.73, 16), GLASS)
    m.ball('Lens reflection', (-.68, 10.92, -3.84), .56, PAPER, 0)
    motor(-13.5, 14.1, -40)
    motor(13.5, 14.1, 10)
    return m


def uav():
    m = Model('fixed-uav', 47, span=41.2)
    # High-aspect wing, upswept V-tail and a rear pusher.
    def wing(s):
        def w(x, y):
            return (s*x, y, .12+.046*x)
        m.plate('Wing', [w(1.02, 3.17), w(21.9, 1.63), w(22.2, -.24), w(1.02, -2.65)],
                 (0, 0, -.54), ALLOY, SLATE, 2.32, .83)
        m.face('Wingtip', [w(18.42, 1.86), w(21.9, 1.63), w(22.2, -.24), w(18.42, -.64)], JADE)
        m.rod('Aileron seam', [w(6.36, -1.21), w(17.98, -.18)], .38, '#547E96')
        m.face('Wing flash', [w(15.92, 2.07), w(16.87, 2.0), w(16.87, -.81), w(15.92, -.91)], SLATE)
        for z in (-2, -1):
            name, faces, col = m.parts[z]
            if name in ('Wingtip', 'Wing flash'):
                m.parts[z]=(name, [[add(t, (0, 0, .036)) for t in f] for f in faces], col)
    def tail(s):
        def v(x, y):
            return (s*x, y, .46+.4*x)
        m.plate('V tail', [v(.35, -6.89), v(7.18, -10.02), v(7.46, -13.16), v(.35, -11.4)],
                (0, 0, -.52), ALLOY, SLATE, 2.1, 1.31)
        m.face('Rudder stripe', [v(5.55, -9.34), v(7.18, -10.02), v(6.76, -12.74), v(5.72, -13.34)], JADE)
        name, faces, col = m.parts[-1]
        m.parts[-1]=(name, [[add(t, (0, 0, .042)) for t in f] for f in faces], col)
    m.tube('Propeller hub', (0, -11, .3), (0, -18.55, .3), 1.43, DARK, 1.94, tip=.74)
    for a in (85, 205, 325):
        u, v = cos(radians(a)), sin(radians(a))
        m.rod('Pusher blade', [(0, -17.88, .35), (u*5.6, -17.88, .35+v*5.6)], .97, INK)
        m.rod('Propeller paint', [(u*4.55, -17.88, .35+v*4.55), (u*5.5, -17.88, .35+v*5.5)], .63, '#FF9A26')
    tail(-1)
    wing(-1)
    m.ball('Sensor turret', (0, 10.87, -3.18), (2.18, 2.47, 2.39), SLATE, 2.19)
    m.tube('Optical port', (0, 12.19, -3.74), (0, 13.42, -3.95), 1.39, BLACK, 1.26, SEA)
    stations = [(-14.77, .65, .75, .38), (-10.3, 1.39, 1.13, .74), (-6.12, 1.91, 1.74, .65),
              (1.3, 2.24, 2.28, .3), (6.36, 2.64, 2.73, .26), (9, 2.89, 3.08, .42), (11.86, 2.92, 3.12, .51),
              (13.85, 2.5, 2.45, .52), (15.38, 1.54, 1.65, .08), (15.99, .5, .69, -.11)]
    q = aircraft_skin(m, 'Airframe', stations, ALLOY, 2.39)
    m.layers[-1]=('hull', m.layers[-1][1], SLATE, 2.39, 0)
    shell = []
    for i in range(len(stations)):
        shell.extend(q(i, a) for a in (-13, 10, 40, 80, 120, 160, 186))
    m.paint(shell, ICE, 0, 0, True)
    m.rod('Radome joint', [q(5, a) for a in (138, 105, 65, 24, -13)], .59, '#5B809A')
    m.rod('Crown', [q(6, 95), q(7, 94), q(8, 89)], .78, WHITE)
    m.rod('Aircraft stripe', [q(4, a) for a in (127, 99, 72, 48, 23, -3, -14)], 1.23, '#00AD9C')
    m.tube('Intake fairing', (0, -7.57, 1.66), (0, -4.85, 1.92), 1.11, SLATE, 1.15, CARBON, tip=.97)
    tail(1)
    wing(1)
    return m


def aerospace_symbols(icon, model_directory=None):
    """Build the six catalog symbols, optionally exporting their 3D models."""
    sheet = Sheet(icon)
    if model_directory is not None:
        folder = Path(model_directory)
        folder.mkdir(parents=True, exist_ok=True)
    for factory in (helicopter, uav, quad, satellite, radar, station):
        model = factory()
        model.render(sheet)
        if model_directory is not None:
            model.save(folder)
    return sheet.icons
