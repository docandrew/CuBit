"""Modular isometric ground tiles for CuBit OV-1 diagrams."""
from pathlib import Path
from math import sqrt, sin, cos, pi
import json
from field_symbols import Sheet
from aerospace_symbols import Model

# All 14 pieces use the same centre, never a fit to the visible bounding box.
# World east projects down-right and north projects up-right.
AXIS={'n':(0,-1),'e':(1,0),'s':(0,1),'w':(-1,0)}
SCALE=19.5*sqrt(2)/32
EDGE=16.41
INK=('#182635',)
BED=('#52637A',)
CURB=('#BBD0DC',)
LIGHT=('#ECF7FF',)
BLACKTOP=('#38465B',)
YELLOW=('#FFBE27',)
MEDIAN=('#72B840',)
MARK=('#F5FDFF',)
TYPES=('ns','ew','ne','se','sw','nw','x')

class Tile(Model):
    def __init__(self,key):
        super().__init__(key,az=45,el=35.2644)
        self.origin=(0,0)
        self.scale=SCALE

    def render(self,sheet):
        sheet.new(self.key)
        for mode,pts,color,edge,seam in self.layers:
            assert mode=='poly' and len(pts)<=16
            path=[tuple(24+self.scale*f for f in self.project(p)) for p in pts]
            sheet.poly(path,color,0)


def route(a,b):
    ax,ay=AXIS[a]
    bx,by=AXIS[b]
    turn=ax*bx+ay*by==0
    def point(t,u,z):
        # t=0 and t=1 are the midpoints of adjoining lot edges.
        if not turn:
            v=16-t*32
            return ax*v-ay*u,ay*v+ax*u,z
        angle=max(0,min(1,t))*pi/2
        r=16+u
        x=16-r*sin(angle)+max(0,-t)*32
        y=16-r*cos(angle)+max(0,t-1)*32
        return ax*x+bx*y,ay*x+by*y,z
    return point,turn


def ribbon(m,point,turn,name,low,high,paint,z=0,begin=None,end=None):
    a=-(EDGE-16)/32 if begin is None else begin
    b=1+(EDGE-16)/32 if end is None else end
    n=1 if not turn else max(2,round((b-a)*14))
    def line(u):
        return [point(a+(b-a)*i/n,u,z) for i in range(n+1)]
    l,r=line(low),line(high)
    m.mesh(name,[[l[i],r[i],r[i+1],l[i+1]] for i in range(n)],paint)
    for i in range(0,n,7):
        j=min(i+7,n)
        m.paint(l[i:j+1]+r[i:j+1][::-1],paint)


def surface(m,direction,wide):
    pos,bend=route(*direction)
    road=12.05 if wide else 7.42
    extent=14.28 if wide else 10.38
    def band(name,lo,hi,col,z=0,a=None,b=None):
        ribbon(m,pos,bend,name,lo,hi,col,z,a,b)
    band('Pavement',-road,road,BLACKTOP)
    for sign in (-1,1):
        def strip(name,a,b,c,z):
            band(name,min(sign*a,sign*b),max(sign*a,sign*b),c,z)
        strip('Outer lip',extent-.89,extent,INK,.05)
        strip('Concrete shoulder',road-.12,extent-.84,CURB,.06)
        strip('Curb highlight',road-.02,road+.57,LIGHT,.1)
        strip('Gutter',road-.59,road+.04,INK,.13)
        if wide:
            strip('Fog line',road-1.67,road-1,MARK,.16)
    if wide:
        band('Divider',-1.89,1.89,YELLOW,.17)
        band('Verge',-1.23,1.23,MEDIAN,.21)
    for u in ((-6.12,6.12) if wide else (0,)):
        length=(16+u)*pi/2 if bend else 32
        n=max(2,round(length/7.7))
        w=.43 if wide else .66
        for j in range(n):
            band('Passing line',u-w,u+w,MARK if wide else YELLOW,.19,(j+.21)/n,(j+.79)/n)
    return m


def junction(m,wide):
    road=12.05 if wide else 7.42
    extent=14.28 if wide else 10.38
    # Use the same profiles right up to all four open edges.
    def patch(name,points,color,z):
        m.face(name,[(x,y,z) for x,y in points],color)
    def square(name,r,color,z):
        patch(name,[(-r,-r),(r,-r),(r,r),(-r,r)],color,z)
    square('Paved junction',road+.11,BLACKTOP,0)
    for direction,(vx,vy) in AXIS.items():
        def box(name,u,v,a,b,c,z):
            patch(name,[(vx*i-vy*j,vy*i+vx*j) for i,j in ((u,a),(u,b),(v,b),(v,a))],c,z)
        box('Approach',road-.18,EDGE,-road,road,BLACKTOP,0)
        # L-shaped kerb: two short sidewalks meet at a chamfered corner.
        def corner(name,outer,inner,t,col,z):
            pairs=[(EDGE,outer),(outer,outer),(outer,EDGE),(inner,EDGE),(inner,inner+t),(inner+t,inner),(EDGE,inner)]
            points=[(vx*u-vy*v,vy*u+vx*v) for u,v in pairs]
            patch(name,points,col,z)
            m.parts.pop()
            m.mesh(name,[[(*points[j],z) for j in indices] for indices in ((0,1,5,6),(1,2,3,4),(1,4,5))],col)
        corner('Kerb',extent,road-.59,2.11,INK,.05)
        corner('Walk',extent-.89,road,1.85,CURB,.09)
        if wide:
            box('Median end',13.69,EDGE,-1.89,1.89,YELLOW,.15)
            box('Island',14.37,EDGE,-1.21,1.21,MEDIAN,.19)
            for v in (-6.12,6.12):
                box('Lane line',14.45,EDGE,v-.43,v+.43,MARK,.2)
            for s in (-1,1):
                box('Fog line',12.54,EDGE,s*10.71-.33,s*10.71+.33,MARK,.21)
            box('Stop bar',12.11,12.98,1.74,10.06,MARK,.22)
        else:
            for v in (-5.02,-2.51,0,2.51,5.02):
                box('Crosswalk',8.62,11.7,v-.69,v+.69,MARK,.2)
            box('Center line',13.07,EDGE,-.66,.66,YELLOW,.16)
    return m


def road_models():
    result=[]
    for wide in (False,True):
        for key in TYPES:
            m=Tile(('hwy-' if wide else 'road-')+key)
            result.append(junction(m,wide) if key=='x' else surface(m,key,wide))
    return result


def road_symbols(icon, model_directory=None):
    """Build both widths and optionally export the models and snap coordinates."""
    sheet = Sheet(icon)
    models = road_models()
    if model_directory is not None:
        folder = Path(model_directory)
        folder.mkdir(parents=True, exist_ok=True)
    for model in models:
        model.render(sheet)
        if model_directory is not None:
            model.save(folder)
    if model_directory is not None:
        tiles = {}
        for model in models:
            kind, key = model.key.split('-')
            tiles[model.key] = dict(ports=list('nesw' if key == 'x' else key), kind=kind)
        steps = dict(n=[19.5, -11.25], e=[19.5, 11.25],
                     s=[-19.5, 11.25], w=[-19.5, -11.25])
        info = dict(viewBox=[48, 48], anchor=[24, 24], step=steps, tiles=tiles)
        (folder / "roads.json").write_text(json.dumps(info, indent=2))
    return sheet.icons
