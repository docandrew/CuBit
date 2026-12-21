"""Isometric vessels, ports and offshore infrastructure for the CuBit catalog."""

from math import cos, sin, radians
from pathlib import Path

from field_symbols import Sheet, BLACK, PAPER, ORANGE, ICE
from instruments import BLUE, STEEL, GOLD, RED, INK, WHITE, TEAL
from aerospace_symbols import Model as BaseModel, X, Y, Z, ALLOY, SLATE, CARBON, SEA, EMBER
from aerospace_symbols import add, mul
from ground_symbols import block, deck, front, side, ellipse
from ground_symbols import Metal, Snow, Navy, Aqua, Azure, Flame, Orange, Yellow, WINDOW


class Model(BaseModel):
    # Share a single top surface between the mesh and the vector artwork.
    def plate(self,name,pts,extrude,face,wall=SLATE,edge=2,seam=0):
        super().plate(name,pts,extrude,face,wall,edge,seam)
        del self.parts[-2][1][1]

Marine=('#2271B9','#092554')
HullRed=('#FF4D39','#9C112D')
Warm=('#FFFBDE','#F1B67A')
SteelBlue=('#95B2C9','#476782')
Deep=('#253D59','#101928')
Gunmetal=(SteelBlue,ALLOY,('#DAE8F6','#91ABC2'))
Lemon=('#FFF975','#FFAA13')
Honey=('#FFB315','#F36008')
Mint=('#44E7C7','#008487')


def hull(m, length, beam, height, paint, lid, bottom=HullRed, boot=.24, x=0, y=0,
         bluff=False, fine=False, edge=2.55, rim=1.05):
    # Stations run transom to stem. The bottom narrows towards the keel.
    plan=[(-1,.69),(-.935,.91),(-.80,1),(.34,1),(.59,.92),(.77,.74),(.93,.39),(1,0)]
    if bluff:
        plan=[(-1,.52),(-.92,.83),(-.74,1),(.52,1),(.73,.926),(.89,.704),(.975,.36),(1,0)]
    if fine:
        plan=[(-1,.76),(-.89,.97),(-.56,1),(.17,.968),(.46,.78),(.71,.51),(.92,.17),(1,0)]
    def section(t):
        def point(u,w):
            return (x+beam*.5*w*(.775+.225*t),y+length*.5*u*(.897+.103*t),height*t)
        return [point(u,-w) for u,w in plan]+[point(u,w) for u,w in plan[-2::-1]]
    keel,chine,deckline=section(0),section(boot),section(1)
    m.loft('Waterline',[keel,chine],bottom,edge)
    m.loft('Topsides',[chine,deckline],paint,edge)
    del m.parts[-1][1][1]
    # Give the port bow its own lighter facet.
    m.paint(chine[5:8]+deckline[7:4:-1],(paint[0],))
    m.face('Weather deck',deckline,lid,0,rim)
    return deckline


def cabin(m,x,y,z,w,l,h,palette=Snow,trim=PAPER,panes=3):
    block(m,'Wheelhouse',(x,y,z+h*.5),w,l,h,palette,2.09,0)
    a=z+h*.55
    front(m,'Bridge windscreen',x,y+l*.5+.035,a,w*.925,h*.61,WINDOW)
    side(m,'Bridge glazing',x+w*.5+.035,y,a,l*.915,h*.61,WINDOW)
    for i in range(1,panes):
        front(m,'Mullion',x+w*.925*(i/panes-.5),y+l*.5+.09,a,.52,h*.64,ALLOY)
    if l>5:
        side(m,'Pillar',x+w*.5+.09,y,a,.62,h*.63,STEEL)
    m.plate('Brow',[(x+i*(w/2+.44),y+j*(l/2+.43),z+h+.46) for i,j in [(-1,-1),(-1,1),(1,1),(1,-1)]],(0,0,-.61),trim,SLATE,1.81)


def exhaust(m,x,y,z,r,h,col=RED):
    m.tube('Funnel',(x,y,z),(x,y,z+h),r,col,1.66)
    m.tube('Funnel cap',(x,y,z+h*.76),(x,y,z+h+.2),r+.12,CARBON,1.7,BLACK)


def mast(m,x,y,z,h,beam=5.3):
    m.rod('Signal mast',[(x,y,z),(x,y,z+h)],1.08,INK,1.97)
    m.rod('Radar scanner',[(x+u*beam/2,y,z+h*.72) for u in (-1,1)],1.14,WHITE,2.76)
    m.ball('Beacon',(x,y,z+h),.94,RED,1.48)


def usv():
    m=Model('usv',39,span=40.65)
    for x in [-8.4,8.4]:
        hull(m,37,6.5,5.83,Honey,Lemon,Deep,.32,x=x,fine=True,edge=2.37,rim=.84)
        # Broad reflective band and dark bow cap on each float.
        deck(m,'Safety band',x,8.38,5.86,4.68,2.2,PAPER)
        m.face('Bow cap',[(x-1.59,13.15,5.88),(x,18.56,5.88),(x+1.59,13.15,5.88)],CARBON)
        for y in [-9,4]:
            block(m,'Crossbeam seat',(x,y,6.12),4.65,2.4,.85,Navy,0,0)
    for y in [-9,4]:
        block(m,'Crossbeam',(0,y,6.59),17.5,2.23,1.77,Metal,1.84,0)
    m.plate('Instrument raft',[(-5.58,-14.8,8.72),(-5.58,3.3,8.72),(-3.7,7.64,8.72),
             (3.7,7.64,8.72),(5.58,3.3,8.72),(5.58,-14.8,8.72)],(0,0,-2.65),PAPER,SteelBlue,2.06,.85)
    deck(m,'Solar array',0,-9.08,8.84,9.43,9.75,Marine)
    for y in (-10.55,-7.4):
        deck(m,'Busbar',0,y,8.94,9.47,.36,ICE)
    deck(m,'Busbar',0,-9.08,8.95,.4,9.78,ICE)
    m.tube('Mast foot',(0,-.42,8.8),(0,-.42,11),3.21,Marine,1.62,BLUE)
    m.tube('Sensor mast',(0,-.42,10.55),(0,-.42,18.2),1.52,ALLOY,1.7,tip=1.12)
    m.rod('Telemetry antenna',[(-2.88,-1,17.9),(-2.88,-1,29.31)],.84,INK,1.4)
    m.rod('AIS antenna',[(2.82,-2.18,18),(2.82,-2.18,27.29)],.74,INK,1.31)
    m.tube('Sensor head',(0,-.42,16.33),(0,-.42,20.8),4.2,CARBON,2.06,ICE)
    m.tube('Camera barrel',(0,2.8,18.23),(0,4.84,18.23),2.47,Deep,1.57,SEA)
    ellipse(m,'Optics',(0,4.93,18.23),Y,1.09,Marine)
    ellipse(m,'Lens glint',(-.63,5.01,19),Y,.61,PAPER)
    m.ball('Status lamp',(3.65,.81,18.26),.82,TEAL,0)
    m.tube('Communications dome',(0,-.42,20.71),(0,-.42,21.82),2.11,STEEL,1.14,PAPER)
    return m


def merchant_bridge(m,y,z):
    block(m,'Accommodation',(0,y,z+3.22),11.5,6.1,6.44,Snow,2.27,0)
    for h in (1.7,4.25):
        side(m,'Cabins',5.84,y,z+h,4.55,1.05,Marine)
    exhaust(m,1.82,y-3.57,z+3,2.42,10.74)
    cabin(m,0,y+.48,z+6.37,14.1,6.8,4.92)
    mast(m,-1.74,y+.22,z+11.54,6.41)


def freight(m,x,y,z,w,l,h,palette,ribs=0):
    block(m,'Container',(x,y,z+h/2),w,l,h,palette,1.73,0)
    # Each exposed face has its own outline. Omit the inner backing polygon.
    m.layers.pop(-4)
    for j in range(-3,0):
        mode,pts,col,_,seam=m.layers[j]
        m.layers[j]=(mode,pts,col,1.73,seam)
    # Two visible folded edges separate even like-coloured boxes.
    m.rod('Fold',[(x+w/2,y-l/2,z+h),(x+w/2,y+l/2,z+h),(x-w/2,y+l/2,z+h)],.65,INK)
    for i in range(ribs):
        side(m,'Rib',x+w/2+.03,y+l*((i+1)/(ribs+1)-.5),z+h*.49,.48,h*.78,(palette[0][-1],))


def containership():
    m=Model('box-ship',52,span=41.1)
    hull(m,56,17.5,8.8,Marine,SteelBlue,boot=.285,edge=3.01)
    merchant_bridge(m,-19,8.81)
    for j,y in enumerate([-9.72,.8,11.3]):
        for i,x in enumerate([-3.65,3.65]):
            h=[[9.9,7.82],[8.34,10.42],[6.54,5.98]][j][i]
            c=[[Yellow,Flame],[Aqua,Azure],[Flame,Yellow]][j][i]
            freight(m,x,y,8.9,6.96,10.05,h,c,2 if i else 0)
            if i and j!=2:
                side(m,'Tier joint',7.23,y,8.92+h/2,10,.73,BLACK)
    m.tube('Windlass',(0,21,8.87),(0,21,10.25),2.22,CARBON,0,ALLOY)
    ellipse(m,'Hawsepipe',(7.42,16.64,6.52),X,1.13,BLACK)
    return m


def tanker():
    m=Model('oil-tanker',54,span=41)
    hull(m,57,17.5,8.46,('#0F8D89','#004254'),('#FF9C6A','#D63421'),HullRed,.35,bluff=True,edge=3.22)
    merchant_bridge(m,-19.84,8.46)
    for y in (-9.04,.62,10.21,19.4):
        for x in (-4.81,4.81):
            m.tube('Tank hatch',(x,y,8.52),(x,y,9.96),2.43,('#AC3018','#661624'),0,Warm)
    for x in [-1.23,1.23]:
        m.rod('Transfer pipe',[(x,-14,8.81),(x,-14,10.46),(x,20.97,10.46),(x,20.97,8.87)],1.53,'#FFF289',2.25)
    m.rod('Loading manifold',[(-8,4.84,9.2),(-8,4.84,11.73),(8,4.84,11.73),(8,4.84,9.2)],1.83,WHITE,2.62)
    m.rod('Forward post',[(0,24.34,8.62),(0,24.34,14.04)],1.03,INK,1.8)
    m.rod('Yardarm',[(-2.82,24.34,13.36),(2.82,24.34,13.36)],.83,INK,1.74)
    return m


def tug():
    m=Model('tugboat',48,span=40.78)
    outline=hull(m,33,19.8,7,('#EE3924','#B11132'),('#A1B7BE','#55687A'),Deep,.29,bluff=True)
    m.rod('Rub rail',outline[4:15],1.37,INK,1.98)
    m.tube('Tow bollard',(0,-12,7.1),(0,-12,10.12),1.75,CARBON,1.62,STEEL)
    exhaust(m,0,-6.5,7.1,3.13,12.85,Orange[0])
    m.tube('Funnel band',(0,-6.5,15.23),(0,-6.5,16.44),3.19,PAPER,0)
    block(m,'House',(0,2.55,9.6),11.67,11,5.27,Yellow,1.91,0)
    side(m,'Door',5.91,2.37,9.51,3.34,4.8,Flame[0])
    cabin(m,0,2.52,12.14,12.79,9.51,6.46,Snow,Lemon)
    mast(m,-.3,1.66,18.97,7.24)
    for x,y,n in [(9.58,-8.09,X),(9.9,.35,X),(9.64,8.1,X),(0,16.76,Y)]:
        m.rod('Lanyard',[(x,y,7.23),(x,y,4.9)],.96,INK,0)
        m.tube('Tyre fender',add((x,y,4.12),mul(n,-.65)),add((x,y,4.12),mul(n,1.18)),3.28,Deep,1.76,CARBON)
        ellipse(m,'Tyre opening',add((x,y,4.12),mul(n,1.22)),n,1.44,BLACK)
        ellipse(m,'Hull inside',add((x,y,4.12),mul(n,1.24)),n,.93,HullRed)
    front(m,'Fore hatch',0,8.13,9.4,4.66,2.56,Deep)
    for x in [-3,3]:
        m.tube('Bitt',(x,12.07,7.11),(x,12.07,8.65),1.03,CARBON,1.38,STEEL)
    return m


def ferry():
    m=Model('ferry',52,span=41.1)
    hull(m,46,17.8,6.36,('#42B7FE','#1158B7'),ICE,Marine,.31,bluff=True,edge=2.77)
    # Passenger decks have a rounded wraparound bow.
    for level in (0,1):
        a=7.96-1.11*level
        b=17.41-3.1*level
        z=6.41+level*4.81
        def plan(scale,ht):
            return [(x*a*scale,y*b*scale,z+ht) for x,y in
                    [(-1,-1),(-1,.71),(-.83,.89),(-.5,.986),(0,1.02),(.5,.986),(.83,.89),(1,.71),(1,-1)]]
        m.plate('Passenger deck',plan(1,4.19),(0,0,-4.21),ICE,ALLOY,1.89)
        m.loft('Saloon glass',[plan(1.012,1.12),plan(1.012,3.87)],WINDOW,0)
        for t in [-.79,-.47,-.15,.17,.49]:
            side(m,'Window divider',a*1.021,t*b,z+2.41,.84,2.95,ICE)
        for t in (-.47,0,.47):
            front(m,'Window divider',a*t,b*(1.037-.07*abs(t)),z+2.41,.61,2.93,PAPER)
        m.plate('Promenade',plan(1.06,4.82),(0,0,-.87),PAPER,('#51DDD1','#00899E'),1.734)
    exhaust(m,0,-9.25,16.1,3.18,6.23,BLUE)
    cabin(m,0,5.4,16.09,12.27,6.2,4.11,Snow,ICE,3)
    mast(m,-.3,5.11,20.36,5.31)
    for y in (-11.48,-2.43):
        m.ball('Rescue boat',(7.39,y,11.37),(1.47,3.79,1.43),ORANGE,1.15)
    return m


def jet(m,x,y,z,a=0):
    # Folded fin, swept wing and a contrasting canopy on the flight deck.
    def q(u,v,h=0):
        return (x+u*cos(a)-v*sin(a),y+u*sin(a)+v*cos(a),z+h)
    profile=[(0,5.31),(.81,2.52),(.92,.75),(3.91,-1.83),(3.82,-2.68),
             (.86,-1.75),(1.78,-3.79),(0,-3.06),(-1.78,-3.79),(-.86,-1.75),
             (-3.82,-2.68),(-3.91,-1.83),(-.92,.75),(-.81,2.52)]
    m.plate('Deck aircraft',[q(1.07*u,1.06*v) for u,v in profile],(0,0,-.84),ICE,SLATE,.91)
    m.rod('Canopy',[q(0,.84,.3),q(0,2.18,.3)],.92,'#143555')
    m.face('Tail fin',[q(0,-3.56),q(0,-3.12,1.97),q(0,-1.14)],ALLOY)


def carrier():
    m=Model('carrier',52,span=41.3)
    hull(m,56,17.3,7.74,SteelBlue,SLATE,Deep,.3,edge=2.85)
    pts=[(-10.51,-28.55),(-10.51,-19),(-14.56,-11),(-14.56,7),(-9,12.1),(-9,25.85),
         (-6.54,30.36),(7.65,30.36),(9.25,25.12),(9.25,7),(12.54,4.11),(12.54,-18.12),
         (9.46,-21.5),(9.46,-28.55)]
    m.plate('Flight deck',[(x,y,10.05) for x,y in pts],(0,0,-2.51),('#668199','#314257'),('#BBD1E0','#587187'),2.87,1.02)
    def stripe(x1,y1,x2,y2,col=WHITE,w=.82):
        m.rod('Flight markings',[(x1,y1,10.16),(x2,y2,10.16)],w,col)
    for x in (-8.6,1.56):
        stripe(x,-28,x-3.8,5.35)
    for y in range(-26,6,6):
        x=-3.51-(y+28)*.114
        stripe(x,y,x-.35,y+3.34,'#FFD241',.94)
    for x in (-5.31,4.7):
        stripe(x,7.06,x,29.42,WHITE,.89)
    stripe(.14,7.14,.14,28.8,'#FFD43A',.98)
    for y in (25.21,27.72):
        stripe(-4.92,y,-.4,y,WHITE,.85)
        stripe(.89,y,4.44,y,WHITE,.85)
    jet(m,4.88,-22.31,11,.23)
    jet(m,-4.69,-21.41,11,.14)
    jet(m,-7.64,.74,11,.17)
    block(m,'Island',(8.73,-2,13.01),5.55,10.21,6.12,Gunmetal,2.12,0)
    cabin(m,8.69,-1.35,15.73,6.98,8.7,3.54,Gunmetal,ALLOY,2)
    m.ball('Radome',(8.62,-4.21,20.8),2.09,ICE,1.66)
    mast(m,8.44,.11,19.69,11.31,6.46)
    return m


def taper(m,name,x,y,z,w,l,h,ratio,pal=Gunmetal,shift=0):
    def ring(k,dy,t):
        return [(x+i*w*k*.5,y+dy+j*l*k*.5,z+t*h) for i,j in [(-1,-1),(1,-1),(1,1),(-1,1)]]
    b,t=ring(1,0,0),ring(ratio,shift,1)
    m.loft(name,[b,t],pal[0],2.14)
    m.face(name+' front',[b[2],b[3],t[3],t[2]],pal[1])
    m.face(name+' top',t,pal[2])
    return m


def destroyer():
    m=Model('destroyer',52,span=41.29)
    hull(m,57,13.9,6.55,('#92ACC4','#445972'),('#92A9BC','#647A94'),CARBON,.23,fine=True,edge=3.04)
    ellipse(m,'Landing circle',(0,-21,6.6),Z,5.41,PAPER)
    ellipse(m,'Landing area',(0,-21,6.66),Z,4.62,SLATE)
    for x in (-1.97,1.97):
        deck(m,'H',x,-21,6.71,.86,5,PAPER)
    deck(m,'H',0,-21,6.72,4,.86,PAPER)
    taper(m,'Hangar',0,-10.28,6.55,12.34,11.03,5.12,.85)
    taper(m,'Funnel',0,-8.54,11.63,6.65,6.2,5.45,.74,Metal,-1.8)
    deck(m,'Exhaust',0,-10.36,17.12,4.3,3.97,Deep)
    side(m,'Grille',5.89,-11.06,9.36,5.11,2.02,Deep)
    taper(m,'Forward house',0,2.28,6.55,12.7,14.12,6.96,.73,Gunmetal,-.61)
    cabin(m,0,4.03,13.44,10.82,6.61,3.92,Gunmetal,ALLOY)
    taper(m,'Integrated mast',0,-.06,14.32,5.81,5.68,9.56,.39,Metal,-1.38)
    m.ball('Radome',(0,-1.44,24.2),2.32,ICE,1.73)
    m.rod('Yardarm',[(-5.7,-.72,20.5),(5.7,-.72,20.5)],1.32,INK,2.21)
    for x in (-5.48,5.48):
        m.rod('Whip',[(x,-.72,20.5),(x,-.72,24.38)],.79,INK,1.49)
    m.ball('Sensor',(3.19,3.77,18.81),1.56,PAPER,1.22)
    for y in (11.12,13.22):
        deck(m,'Foredeck hatch',0,y,6.64,6.94,1.22,Deep)
    m.tube('Turret base',(0,17.77,6.6),(0,17.77,7.63),3.03,CARBON,1.55)
    taper(m,'Turret',0,17.77,7.61,5.35,5.52,3.37,.56,Gunmetal,-.54)
    m.rod('Barrel',[(0,19.1,9.26),(0,26.64,11.46)],1.24,INK,1.72)
    return m


def submarine():
    m=Model('submarine',53,span=41)
    # Revolved, rounded bow with a long parallel midbody and a tapered tail.
    stations=[(-26,1.09),(-22,2.2),(-18,3.76),(-11,5.18),(-3,5.71),
              (12,5.71),(16.3,5.56),(19,5.11),(21.4,4.12),(23.04,2.72),(23.93,1.42),(24.22,.12)]
    def p(i,ang):
        y,r=stations[i]
        return r*cos(radians(ang)),y,6+r*sin(radians(ang))
    for s in (-1,1):
        m.plate('Stern plane',[(0,-23,6),(s*9.33,-24.35,6),(s*9.33,-21.49,6),(0,-17,6)],(0,0,-1.19),SLATE,Deep,2.15)
    m.plate('Rudder',[(.66,-23.91,5),(.66,-24.27,13.8),(.66,-21.67,13.81),(.66,-17.31,5)],(-1.32,0,0),CARBON,SLATE,2.08)
    m.tube('Shroud',(0,-28.55,6),(0,-25.39,6),3.12,SLATE,2.11,CARBON)
    m.loft('Pressure hull',[[p(i,j*15) for j in range(24)] for i in range(len(stations))],Deep,2.95)
    def strip(a,b,c):
        pts=[p(i,a) for i in range(len(stations))]+[p(i,b) for i in reversed(range(len(stations)))]
        m.paint(pts,c)
    strip(7,141,('#58718D','#1A2B42'))
    strip(43,114,('#839FB4','#314965'))
    m.rod('Specular stripe',[p(i,95) for i in range(2,10)],.98,'#B0D3E8')
    m.rod('Bow joint',[p(7,a) for a in range(132,-37,-14)],.77,INK)
    m.rod('Waterline',[p(i,-6) for i in range(1,11)],.62,'#617891')
    sail=[(-1.75,-1.49,18.58),(-1.57,6.96,18.58),(0,8.17,18.58),
          (1.57,6.96,18.58),(1.75,-1.49,18.58),(0,-3.61,18.58)]
    m.plate('Sail',sail,(0,0,-7.66),SLATE,CARBON,2.43)
    for s in (-1,1):
        m.plate('Fairwater plane',[(s,1,14.66),(s*8.28,.24,14.66),(s*8.28,2.89,14.66),(s,5.23,14.66)],(0,0,-1),SteelBlue,Deep,1.82)
    side(m,'Bridge glazing',1.69,4.51,16.99,3.34,1.17,SEA)
    m.rod('Periscope',[(0,4.23,18.62),(0,4.23,24.46),(0,6.84,24.46)],1.38,'#889FB1',3.31)
    m.rod('Mast',[(0,.18,18.61),(0,.18,23.1)],.99,INK,2.22)
    m.ball('Beacon',(0,.18,23.16),.93,RED,1.34)
    return m


def patrol():
    m=Model('patrol-boat',52,span=41.2)
    hull(m,42,13.74,6.21,ALLOY,('#DEE8ED','#A5BBCB'),Marine,.29,fine=True,edge=2.52)
    # A diagonal safety flash wraps up from the waterline.
    for y,w,c in [(3.46,3.37,RED),(.57,1.09,Marine)]:
        m.face('Hull flash',[(6.87,y-w/2,1.83),(6.87,y+w/2,1.83),(6.72,y+3.1+w/2,6.22),(6.72,y+3.1-w/2,6.22)],c)
    m.plate('Aft deck',[(-5.52,-19,6.48),(-5.52,-11.93,6.48),(5.52,-11.93,6.48),(5.52,-19,6.48)],(0,0,-.33),Marine,SLATE,1)
    for x in (-3.56,3.56):
        m.ball('Rescue float',(x,-15.52,7.73),(1.49,2.98,1.33),ORANGE,1.08)
    taper(m,'Cabin',0,-2.29,6.21,11.61,17.67,4.55,.83,Snow,-1.04)
    side(m,'Hatch',5.57,-5.64,8.62,3.78,3.35,Marine)
    cabin(m,0,-2.26,10.73,10.67,10.5,4.81,Snow,PAPER)
    mast(m,-.82,-2.91,15.86,9.13,7.52)
    for x,c in [(-3.33,RED),(3.33,BLUE)]:
        m.tube('Light',(x,1.11,15.91),(x,1.11,17.33),1.38,c,1.11)
    m.tube('Foredeck post',(0,12.7,6.29),(0,12.7,7.44),1.75,CARBON,1.25,STEEL)
    return m


def lighthouse():
    m=Model('lighthouse',43,span=40)
    foundation=[(-12,-3),(-8,-8),(1,-9.9),(8,-7.2),(11,-1),(10,4.8),(5.6,9.85),(-5.4,10.55),(-10,6.8)]
    m.plate('Stone footing',[(x,y,3.84) for x,y in foundation],(0,0,-3.6),STEEL,SLATE,2.6)
    m.tube('Skirt',(0,0,3.84),(0,0,5.3),9.54,CARBON,1.97,ALLOY,tip=9.12)
    def r(z):return 8.62-(z-5)*.123
    for a,b,c in [(5.18,12.22,ICE),(12.22,18.44,HullRed),(18.44,24.41,ICE),(24.41,29.88,HullRed)]:
        m.tube('Masonry',(0,0,a),(0,0,b),r(a),c,2.39,tip=r(b))
    front(m,'Door',0,8.62,8.14,3.94,5.76,Deep)
    ellipse(m,'Arch',(0,8.41,10.74),Y,1.96,Deep)
    ellipse(m,'Handle',(1.08,8.74,8.35),Y,.38,GOLD)
    for z in (15.74,22,27.48):
        side(m,'Slit',r(z)+.08,0,z,1.9,3.06,Deep)
    m.tube('Corbel',(0,0,29.26),(0,0,31.75),5.81,Deep,2.03,tip=8.75)
    m.tube('Gallery',(0,0,31.75),(0,0,33.04),8.75,SLATE,2.36,ALLOY)
    m.tube('Glazed lantern',(0,0,33.1),(0,0,40.29),5.32,('#FFFFBE','#FFA20F'),1.71)
    for a in (-7,43,93,143):
        x,y=5.34*cos(radians(a)),5.34*sin(radians(a))
        m.rod('Astragal',[(x,y,33.1),(x,y,40.32)],.86,INK)
    m.rod('Lantern reflection',[(1.22,5.1,34.8),(1.22,5.1,38.76)],1.19,WHITE)
    m.tube('Eaves',(0,0,40.13),(0,0,41.36),6.9,CARBON,2.33)
    m.tube('Copper roof',(0,0,41.31),(0,0,46.73),6.82,RED,2.47,tip=.86)
    m.ball('Finial',(0,0,47.08),1.31,GOLD,1.98)
    for a in range(-15,156,34):
        x,y=8.19*cos(radians(a)),8.19*sin(radians(a))
        m.rod('Stanchion',[(x,y,32.89),(x,y,35.31)],.72,INK,1)
    m.rod('Railing',[(8.19*cos(radians(a)),8.19*sin(radians(a)),35.31) for a in range(-30,151,15)],.87,INK,1.25)
    return m


def buoy():
    m=Model('nav-buoy',45,span=40.38)
    green=('#33EF9C','#007753')
    dark=('#16A87D','#00494C')
    m.tube('Ballast',(0,0,0),(0,0,3.04),9.7,Deep,2.34,tip=12.35)
    m.tube('Float',(0,0,3),(0,0,9.12),12.35,green,2.52,TEAL)
    m.tube('Reflector',(0,0,5.59),(0,0,7.37),12.39,PAPER,0)
    m.tube('Upper float',(0,0,7.35),(0,0,9.12),12.4,green,0,TEAL)
    ellipse(m,'Deck',(0,0,9.19),Z,10.66,dark)
    m.tube('Base',(0,0,9.23),(0,0,11.48),8.12,green,1.85,('#ADFFD5','#27D6A9'))
    def pole(i,t):
        a=radians(90*i)
        return ((6.6-t*2.9)*cos(a),(6.6-t*2.9)*sin(a),11.31+t*14.55)
    for i in (2,3,0,1):
        m.rod('Truss',[pole(i,0),pole(i,1)],1.55,'#00BA78',3.45)
    for i in (-1,0,1):
        m.rod('Brace',[pole(i,0),pole(i+1,.5),pole(i,1)],1.2,'#087E6B',2.48)
    m.tube('Daymark',(0,0,24.49),(0,0,29.44),5.31,green,2.21)
    m.tube('Band',(0,0,25.44),(0,0,26.87),5.34,PAPER,0)
    m.tube('Daymark crown',(0,0,26.85),(0,0,29.44),5.35,green,0,TEAL)
    m.tube('Beacon base',(0,0,29.47),(0,0,30.86),3.75,CARBON,1.78)
    m.ball('Light',(0,0,32.42),(2.73,2.73,3.58),('#F8FF7D','#42F924'),1.93)
    m.rod('Glint',[(.31,2.67,32.28),(.32,2.34,33.83)],.91,WHITE)
    for angle in (0,45,90,135,180):
        u=cos(radians(angle)); v=sin(radians(angle))
        m.rod('Beacon flash',[(t*u*.707,-t*u*.707,33.25+t*v) for t in (5.91,8.38)],1.4,'#83F34A',2.97)
    return m


def platform():
    m=Model('offshore-rig',48,span=40.18)
    for x,y in [(-11,-9),(-11,9),(11,-9),(11,9)]:
        m.tube('Pile',(x,y,0),(x,y,16.55),2.26,Honey,2.28)
        m.tube('Foot',(x,y,0),(x,y,3.82),2.47,Deep,1.92)
    for a,b in [((-11,9),(11,9)),((11,9),(11,-9))]:
        for z,h in [(3.06,14.32),(14.32,3.06)]:
            m.rod('Brace',[(*a,z),(*b,h)],1.55,'#F29816',2.98)
    block(m,'Lower deck',(0,0,15.52),29.64,25.61,3.68,Navy,2.16,0)
    block(m,'Working deck',(0,0,18.1),31.4,26.7,2.17,Yellow,2.33,0)
    block(m,'Quarters',(-8.47,6.64,23.19),11,10.34,8.04,Snow,1.95,0)
    for h in (21.44,24.67):
        front(m,'Windows',-8.47,11.88,h,9.03,1.61,Marine)
        side(m,'Windows',-2.89,6.57,h,8.76,1.61,Marine)
    m.tube('Helideck',(-10.5,8.24,27.22),(-10.5,8.24,28.42),8.53,Deep,2.15,Mint,k=8)
    for x in (-13.22,-7.78):
        deck(m,'H',x,8.24,28.5,1.55,8.21,PAPER)
    deck(m,'H',-10.5,8.24,28.51,5.73,1.65,PAPER)
    def leg(i,j,t):
        return (2.6+i*(6.22-4.28*t),-3.27+j*(6.22-4.28*t),19.18+t*24.22)
    for i,j in [(-1,-1),(-1,1),(1,-1),(1,1)]:
        m.rod('Derrick',[leg(i,j,0),leg(i,j,1)],1.49,'#F74320',3.28)
    for i,j in [(-1,1),(1,-1)]:
        m.rod('Lattice',[leg(i,j,0),leg(1,1,.25),leg(i,j,.5),leg(1,1,.75),leg(i,j,1)],1.08,'#FF8026',2.27)
    for h in (.34,.68,1):
        w=13.5-8.24*h
        x,y,z=leg(0,0,h)
        m.plate('Landing',[(x+i*w/2,y+j*w/2,z) for i,j in [(-1,-1),(-1,1),(1,1),(1,-1)]],(0,0,-1.42),('#FFB772','#F33321'),HullRed,1.98)
    m.ball('Beacon',(2.6,-3.27,44.27),1.1,RED,1.86)
    for y in (4.71,9.48):
        m.tube('Separator',(2.5,y,21.36),(12,y,21.36),1.96,STEEL,1.61,ALLOY)
    m.rod('Flare boom',[(12.4,-9.65,19.24),(22.43,-11.41,32.16)],1.84,'#E59A0C',3.56)
    m.ball('Flare',(22.43,-11.41,34.01),(1.73,1.73,3.56),EMBER,1.51)
    m.ball('Core',(22.87,-10.57,33.35),(1.14,1.1,2.18),GOLD,.42)
    return m


def terminal():
    m=Model('port',45,span=40.85)
    block(m,'Quay',(0,-3.25,2.6),36,23.72,5.2,Metal,2.51,0)
    m.plate('Water',[(-18,8.53,1.34),(18,8.53,1.34),(18,18.72,1.34),(-18,18.72,1.34)],(0,0,-1.23),('#65F9F6','#0399D0'),Marine,1.94)
    for x in (-14,-5.16,5.16,14):
        front(m,'Fender',x,8.72,3.17,2.09,3.58,Deep)
    m.rod('Ripple',[(-8,14.11,1.46),(-1.17,14.11,1.46)],.79,WHITE)
    m.rod('Ripple',[(8.54,16.34,1.46),(14.28,16.34,1.46)],.82,WHITE)
    for x,y,h,col in [(-11.62,-9.89,6.24,Aqua),(-11.62,-2.78,6.2,Flame),(1.17,-9.65,7.64,Yellow)]:
        freight(m,x,y,5.23,10.16,6.55,h,col)
    # Quayside gantry with a cantilever projecting out over the berth.
    for x in (-3.7,12.81):
        for y in (-6.21,5.37):
            m.rod('Leg',[(x,y,5.3),(x,y*.45,25.21)],2.33,'#1565B3',4.52)
        m.rod('Portal sill',[(x,-6.21,5.92),(x,5.37,5.92)],2.37,'#3CBFF6',4.58)
    block(m,'Gantry',(4.55,0,25.45),19.29,7.71,3.43,Azure,2.07,0)
    m.rod('Support',[(4.55,-5.83,26.63),(4.55,0,37.15),(4.55,5.46,26.63)],1.94,'#2879C9',3.71)
    m.rod('Stays',[(4.55,-14.95,27.51),(4.55,0,37.15),(4.55,20.53,27.57)],.87,INK,1.78)
    block(m,'Trolley beam',(4.55,2.8,27.23),4.24,37.64,2.57,Yellow,2.16,0)
    for x in (-.74,9.84):
        m.rod('Cable',[(4.55,14.54,25.91),(x,14.54,20.04)],.85,INK,1.26)
    block(m,'Spreader',(4.55,14.54,19.88),13.22,3.81,1.67,Navy,1.75,0)
    freight(m,4.55,14.54,12.55,14.68,7.24,6.44,Flame,2)
    for x in (-.5,1.93,4.36,6.79,9.22):
        front(m,'Rib',x,18.24,15.68,.59,5.04,('#A8251B',))
    return m


def maritime_symbols(icon, model_directory=None):
    """Build the maritime icons, optionally exporting their GLB models."""
    sheet = Sheet(icon)
    if model_directory is not None:
        folder = Path(model_directory)
        folder.mkdir(parents=True, exist_ok=True)
    for factory in (
        containership, tanker, tug, ferry,
        carrier, destroyer, submarine, patrol,
        lighthouse, platform, buoy, terminal, usv,
    ):
        model = factory()
        model.render(sheet)
        if model_directory is not None:
            model.save(folder)
    return sheet.icons
