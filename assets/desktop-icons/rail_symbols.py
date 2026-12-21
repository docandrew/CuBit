"""Isometric rail and intermodal icons for the CuBit catalog."""

from math import cos, sin, radians, pi, sqrt
from pathlib import Path

from field_symbols import Sheet, BLACK, PAPER, ORANGE, ICE
from instruments import BLUE, STEEL, GOLD, RED, INK, WHITE, TEAL
from aerospace_symbols import X, Y, Z, ALLOY, SLATE, CARBON, GLASS, SEA, EMBER, add, circle
from ground_symbols import block, deck, front, side, ellipse
from ground_symbols import Metal, Snow, Navy, Aqua, Azure, Flame, Orange, Yellow, WINDOW
from maritime_symbols import Model, Marine, HullRed, SteelBlue, Deep, Gunmetal, Lemon, Honey, Mint, freight


Iron=('#50647B','#192639')
Chrome=('#FAFFFF','#8DA4BB')
Wood=('#C98E5B','#784024')
Brick=(('#A8442B','#70242E'),('#EC734B','#A72822'),('#FF9660','#D14D24'))
Indigo=(('#3355A5','#152960'),Marine,('#52ABF7','#296ACE'))


def slab(m,name,x,y,z,w,l,h,top,wall=Iron,edge=2.15,seam=0):
    m.plate(name,[(x+i*w/2,y+j*l/2,z) for i,j in [(-1,-1),(-1,1),(1,1),(1,-1)]],
            (0,0,-h),top,wall,edge,seam)


def machine(m,name,x,y,z,w,l,h,palette,edge=2.2):
    if palette in (Navy,Metal):
        slab(m,name,x,y,z+h,w,l,h,palette[2],palette[0],edge)
    else:
        block(m,name,(x,y,z+h/2),w,l,h,palette,edge,0)


def frame(m,length=42,width=15,spacing=13,r=2.88,paint=Iron,low=False):
    # Render only the exposed wheel faces. The flanges are inboard of the frame.
    ax=width/2-1.04
    for y in (-spacing,spacing):
        for s in (-1,1):
            for t in (-1,1):
                v=y+t*3.58
                m.tube('Steel wheel',(s*(ax-1.74),v,r),(s*ax,v,r),r,Deep,1.96,draw=False)
                m.tube('Axle cap',(s*ax,v,r),(s*(ax+.32),v,r),r*.52,Chrome,0,draw=False)
                if s==1:
                    ellipse(m,'Wheel',(ax+.015,v,r),X,r,Deep,2.45)
                elif y>0 and t>0:
                    m.paint(circle((-ax,v,r),X,r,16),Deep,2.12)
        for s in (-1,1):
            m.tube('Side frame',(s*(ax+.12),y-3.58,r+.86),(s*(ax+.12),y+3.58,r+.86),1.33,Iron,0,draw=False)
        side(m,'Truck',ax+.19,y,r+.75,8.64,2.36,Iron)
        for v in (y-3.58,y+3.58):
            ellipse(m,'Bearing', (ax+.35,v,r),X,.5*r,STEEL)
    slab(m,'Underframe',0,0,6.88,width,length,2.41,SLATE,paint,2.43)
    if not low:
        machine(m,'Pilot',0,length/2-.49,1.9,width-.83,1.66,3.16,Navy,1.94)
    machine(m,'Coupler',0,length/2+1.02,2.81,4.33,2.93,2.12,Metal,1.87)


def diesel():
    m=Model('diesel-loco',49,span=40.86)
    frame(m,43,15.7,13.52)
    machine(m,'Fuel tank',0,0,1.93,12.43,12.6,2.76,Navy,1.43)
    side(m,'Reflector',7.9,0,6.24,42.74,1.04,RED)
    machine(m,'Long hood',0,-7.69,6.93,11.69,26.18,12.05,Yellow)
    side(m,'Speed stripe',5.92,-7.59,10.14,26.13,1.72,Flame[0])
    side(m,'Intake',5.92,-11.21,15.49,16.14,4.62,Deep)
    for y in (-16.63,-13.77,-10.91,-8.05,-5.19):
        side(m,'Louvre',5.98,y,15.5,.83,4.52,SteelBlue)
    slab(m,'Radiator hood',0,-7.8,19.82,12.25,26.04,1.47,SLATE,Deep,1.93)
    for y in (-15.72,-7.56):
        m.tube('Fan',(0,y,19.89),(0,y,20.55),3.59,Deep,1.45,CARBON)
        ellipse(m,'Fan hub',(0,y,20.64),Z,1.36,SteelBlue)
    machine(m,'Exhaust',0,.19,19.79,5.42,3.33,2.11,Navy,1.8)
    machine(m,'Cab',0,9.4,6.96,15.29,9.73,14.76,Yellow,2.45)
    side(m,'Cab stripe',7.71,9.41,10.16,9.61,1.72,Flame[0])
    side(m,'Side glass',7.72,9.69,17.84,7.43,5.34,WINDOW,.8)
    front(m,'Windscreen',0,14.32,17.86,13.97,5.85,WINDOW,1.26)
    front(m,'Divider',0,14.44,17.87,1.21,5.91,Lemon)
    m.rod('Reflection',[(-5.69,14.41,19.51),(-2.1,14.41,19.51)],.65,'#76DEFF')
    slab(m,'Cab roof',0,9.53,22.34,16.17,10.93,1.21,SteelBlue,Deep,2.24)
    machine(m,'Short hood',0,17.41,6.96,9.35,6.65,6.42,Yellow,1.78)
    front(m,'Headlight panel',0,20.82,10.9,7.62,3.03,Deep)
    for x in (-1.81,1.81):
        ellipse(m,'Headlight',(x,20.91,10.98),Y,1.03,PAPER)
    for x in (-6.91,6.91):
        m.rod('Grab rail',[(x,15,11.6),(x,20.83,11.6),(x,20.83,7)],.73,'#FFF7BF',1.85)
    return m


def electric():
    m=Model('elec-loco',49,span=41.08)
    frame(m,41.8,15.76,13)
    # Mirrored cabs with raked ends and bevels above the eaves.
    profile=[(-20.84,6.85),(-20.84,13.24),(-17.49,20.18),(17.49,20.18),(20.84,13.24),(20.84,6.85)]
    m.plate('Body',[(7.64,y,z) for y,z in profile],(-15.28,0,0),Flame[0],RED,2.6)
    slab(m,'Equipment deck',0,0,21.13,14.66,34.58,1.13,SteelBlue,Deep,1.83)
    side(m,'Livery',7.72,0,10.61,41.42,2.12,PAPER)
    front(m,'Livery',0,20.9,10.61,15.2,2.12,PAPER)
    for s in (-1,1):
        m.face('Side window',[(7.73,s*y,z) for y,z in [(11.42,13.43),(19.79,13.43),(17.27,18.9),(11.42,18.9)]],WINDOW,0,.86)
        side(m,'Access seam',7.75,10.27*s,14.14,.63,10.98,HullRed)
        front(m,'Lamp surround',s*5.02,20.99,10.19,3.79,2.76,Deep)
        ellipse(m,'Lamp',(s*5.02,21.05,10.18),Y,1.03,Lemon)
    m.face('Windscreen',[(x,y,z) for x,y,z in [(-6.93,20.87,13.54),(6.93,20.87,13.54),(6.93,18.15,19.16),(-6.93,18.15,19.16)]],GLASS,0,1.3)
    m.rod('Pillar',[(0,20.96,13.46),(0,18.26,19.26)],.92,INK)
    m.rod('Sky glint',[(-5.69,18.76,18.31),(-2,18.76,18.31)],.77,'#80E4FF')
    side(m,'Intakes',7.76,0,16.73,17.83,4.17,Deep)
    for h in (15.88,17.48):
        side(m,'Grille',7.8,0,h,17.7,.52,SteelBlue)
    slab(m,'Roof vent',0,11.2,22.37,10.81,7.76,1.28,ALLOY,SLATE,1.63)
    for y in (9.3,11.31,13.32):
        deck(m,'Louvres',0,y,22.49,8.18,.83,SLATE)
    for y in (-13.64,2.38):
        m.tube('Insulator',(0,y,21.11),(0,y,22.83),1.65,ORANGE,1.4,GOLD)
    m.rod('Base',[(0,-13.72,22.89),(0,2.76,22.89)],1.36,INK,2.11)
    m.rod('Pantograph',[(0,-5.69,22.95),(0,-14.41,27.23),(0,-5.69,32.16),(0,3.04,27.23),(0,-5.69,22.95)],1.07,'#FFB01B',3.22)
    m.rod('Contact strip',[(-6,-5.69,31.01),(-4.82,-5.69,32.4),(4.82,-5.69,32.4),(6,-5.69,31.01)],1.42,INK,2.23)
    return m


def express():
    m=Model('express',54,span=41)
    # Successive rounded cross-sections form a continuous taper to the nose.
    sections=[(-24,8.1,18.94),(-19,8.1,18.94),(-12,8.1,18.94),(-4,8.1,18.94),
        (2.9,8.06,18.89),(6.7,7.9,18.53),(10.91,7.55,17.14),(14.1,7.26,14.65),
        (17.46,6.83,11.46),(21.36,5.93,9.42),(24.77,4.53,8.25),(26.48,2.79,7.3),(27.22,.24,6.45)]
    def p(i,t):
        y,r,h=sections[i]
        # A superellipse gives the carriage a flatter roof and vertical sides.
        def root(v): return (1 if v>0 else -1)*abs(v)**.56
        return r*root(cos(radians(t))),y,2.94+(.5+.5*root(sin(radians(t))))*(h-2.94)
    for y in (-16,9):
        for off in (-3.14,3.14):
            m.tube('Wheel',(4.33,y+off,2.6),(6.51,y+off,2.6),2.6,Deep,1.94,SLATE)
            m.tube('Wheel',(-4.33,y+off,2.6),(-6.51,y+off,2.6),2.6,Deep,0,draw=False)
    for y in (-16,9):
        for off in (-3.14,3.14):
            ellipse(m,'Journal',(6.57,y+off,2.58),X,1.21,Deep)
    # Each panel occupies a strip of the same curved shell.
    def patch(name,rows,c,paint=True,edge=0):
        m.mesh(name,[[a[j],a[j+1],b[j+1],b[j]] for a,b in zip(rows,rows[1:]) for j in range(len(a)-1)],c)
        if paint:
            m.paint(rows[0][:-1]+[row[-1] for row in rows[:-1]]+rows[-1][:0:-1]+[row[0] for row in rows[:0:-1]],c,0,edge)
    def rows(indices,a,b,n=5):
        return [[p(i,a+(b-a)*j/n) for j in range(n+1)] for i in indices]
    m.paint([p(i,t) for i in range(13) for t in range(0,360,10)],SLATE,2.7,0,True)
    m.paint([p(i,t) for i in range(13) for t in range(-12,165,8)],PAPER,0,0,True)
    patch('Skirt',rows(range(13),-182,-24,20),SLATE,False)
    patch('Underbody',rows(range(13),-59,-21),SLATE)
    patch('Blue ribbon',rows(range(13),-24,-7,3),Marine)
    patch('Waist stripe',rows(range(13),-8,-3,2),SEA)
    patch('White side',rows(range(13),-4,30,7),ICE)
    patch('Roof',rows(range(13),30,178,19),PAPER,False)
    m.mesh('End wall',[[p(i,a) for a in range(0,360,10)] for i in (0,12)],ICE)
    for y in (-20.56,-15.62,-10.68,-5.74,-.8):
        side(m,'Window',8.12,y,13.51,3.69,3.86,WINDOW,.44)
    patch('Driver window',[[add(p(i,t),(.17,0,.03)) for t in (4,9,16,24)] for i in (4,5,6)],WINDOW,True,.8)
    def crown(i,t):
        x,y,z=p(i,t)
        return x*1.012,y+.074,z+.18
    patch('Windshield',[[crown(i,t+(180-2*t)*j/10) for j in range(11)]
          for i,t in [(5,64),(6,37),(7,38),(8,59)]],WINDOW,True,1.21)
    m.rod('Reflection',[crown(6,t) for t in (117,91,68)],.91,'#6DDFFF')
    for s in (-1,1):
        def lens(i,t):
            x,y,z=crown(i,t)
            return s*x,y,z+.05
        patch('Lamp bezel',[[lens(i,t) for t in (23,41,64)] for i in (8,9,10)],Marine)
        m.rod('LED',[lens(9,46),lens(10,39)],.56,WHITE)
    return m


def boxcar():
    m=Model('boxcar',51,span=40.91)
    frame(m,43,15.68,13.45,low=True)
    machine(m,'Box',0,0,6.87,15.37,40.21,15.45,Brick,2.45)
    for y in (-18.88,-15.06,-11.24,-7.42,7.42,11.24,15.06,18.88):
        side(m,'Post',7.78,y,14.54,1.13,14.86,('#EF764A','#91241E'))
    for z in (9.5,12.74,15.98,19.22):
        front(m,'Pressed rib',0,20.19,z,13.41,1.15,('#8D251E','#C14625'))
    slab(m,'Roof',0,0,23.34,16.11,41.05,1.33,('#FF9566','#D64024'),HullRed,2.31)
    for y in range(-17,18,5):
        deck(m,'Standing seam',0,y,23.41,15.64,.74,('#BC4022',))
    side(m,'Sliding door',7.91,0,14.37,12.58,13.62,Flame[0],1.32)
    for h in (10.68,14.33,17.98):
        side(m,'Door panel',8.03,0,h,11.01,.83,HullRed)
    m.rod('Runner',[(8.12,-6.89,21.62),(8.12,18.55,21.62)],.94,INK)
    side(m,'Latch',8.24,4.47,13.94,1.35,4.55,ALLOY)
    side(m,'Data stencil',8.1,-14.82,16.41,5.17,3.54,ICE)
    return m


def tankcar():
    m=Model('tank-car',50,span=41)
    frame(m,45.14,15.88,14.55,paint=Honey,low=True)
    for y in (-13.62,13.62):
        slab(m,'Saddle',0,y,11.63,12.7,3.47,4.72,SLATE,Deep,1.3)
    stations=[(-21.3,.21),(-20.94,3.41),(-19.99,5.61),(-18.5,7.04),(-16.72,7.63),
              (16.72,7.63),(18.5,7.04),(19.99,5.61),(20.94,3.41),(21.3,.21)]
    def at(i,a):
        y,r=stations[i]
        return r*cos(radians(a)),y,15.36+r*sin(radians(a))
    m.loft('Tank',[[at(i,j*15) for j in range(24)] for i in range(len(stations))],('#627789','#101B30'),2.37)
    m.paint([at(i,a) for i in (3,4,5,6) for a in (26,72,139)],('#86A4BA','#455F78'),0,0,True)
    m.rod('Highlight',[at(i,105) for i in (3,4,5,6)],.76,'#ADD3E6')
    ellipse(m,'Dished end',(0,20.08,15.36),Y,5.94,Iron)
    for y in (-13.72,13.72):
        m.rod('Safety band',[(7.75*cos(radians(t)),y,15.36+7.75*sin(radians(t))) for t in range(-31,149,13)],1.63,'#FFBD29')
    m.tube('Dome',(0,0,22.48),(0,0,25.17),3.4,Iron,1.95,STEEL)
    slab(m,'Catwalk',5.16,0,22.76,3.74,10.04,.95,SLATE,Iron,1.34)
    for y in (-4.88,4.88):
        m.rod('Guardrail',[(5.85,y,22.87),(5.85,y,26.03),(-2.88,y,26.03),(-2.88,y,22.81)],.67,INK,1.45)
    m.rod('Guardrail',[(5.85,-4.88,26.03),(5.85,4.88,26.03)],.69,INK,1.82)
    for y in (-2.09,2.09):
        m.rod('Ladder',[(7.78,y,7.38),(7.78,y,21.69),(6.93,y,22.93)],.8,'#E2F3FF',1.42)
    for z in (9.54,12.39,15.24,18.09,20.94):
        side(m,'Rung',7.88,0,z,4.24,.61,Chrome)
    m.face('Placard',[(7.72,y,z) for y,z in [(-11.6,15),(-8.54,18.06),(-5.48,15),(-8.54,11.94)]],ORANGE,0,1.06)
    return m


def stackcar():
    m=Model('double-stack',51,span=41.15)
    frame(m,46.66,15.6,15.76,paint=Honey,low=True)
    for z,col in ((6.89,Aqua),(17.27,Azure)):
        freight(m,0,0,z,14.08,40.02,10.29,col,8)
        for x in (-3.08,3.08):
            front(m,'Lock bar',x,20.08,z+4.99,.75,9.96,Chrome)
        front(m,'Door joint',0,20.12,z+4.99,.68,10.24,Deep)
        side(m,'Owner plate',7.15,-13.54,z+6.74,6.67,3.39,PAPER)
        for x in (-6.31,6.31):
            front(m,'Twistlock',x,20.16,z+9.46,1.35,1.56,GOLD)
    for y in (-14,-8,-2,4,10,16):
        deck(m,'Pressed ridge',0,y,27.63,13.12,.8,BLUE)
    side(m,'Well sill',7.95,0,6.7,41.56,2.81,Honey)
    return m


def track(m,x,y,z,length,gauge=6,count=7,sleeper=Wood):
    # The rail heads and tie ends remain separate in the small rendering.
    for i in range(count):
        v=y+length*(.5-(i+.5)/count)
        slab(m,'Sleeper',x,v,z+.89,gauge*1.88,length/(count*1.93),.89,sleeper,Iron,1.31)
    for s in (-1,1):
        slab(m,'Rail',x+s*gauge/2,y,z+1.99,.98,length,1.11,Chrome,Deep,1.87)


def gable(m,x,y,z,w,l,h,c,wall,trim=1.29):
    for s in (-1,1):
        m.plate('Roof slope',[(x,y-l/2,z+h),(x,y+l/2,z+h),(x+s*w/2,y+l/2,z),
                              (x+s*w/2,y-l/2,z)],(0,0,-trim),c[s==1],wall,2.28)
    return m


def station():
    m=Model('rail-station',43,span=40.65)
    slab(m,'Platform',-3.42,0,2.66,27.53,34.18,2.66,ALLOY,SLATE,2.37)
    deck(m,'Platform edge',8.25,0,2.76,1.42,33.7,GOLD)
    track(m,15.41,0,.06,35.74,5.18,6)
    machine(m,'Depot',-5.1,-1.26,2.67,19.41,26.33,14.67,Brick)
    for y in (-10.51,-3.82,2.87,9.01):
        side(m,'Platform door',4.71,y,7.99,4.17,10.64,ICE)
        side(m,'Glass panel',4.76,y,8.09,3.19,9.57,WINDOW)
    slab(m,'Platform awning',6.47,-1.21,13.45,6.85,29.64,1.19,Mint,('#036A63',),1.91)
    for y in (-14.46,11.88):
        m.face('Gable',[(-14.8,y,17.28),(4.6,y,17.28),(-5.1,y,28.4)],Brick[1])
    gable(m,-5.1,-1.26,16.76,22.52,29.34,12.65,(TEAL,('#40C6B2','#057371')),Deep)
    for y in (-11.65,-6.11,-.57,4.97,10.51):
        m.rod('Standing seam',[(-5.09,y,29.47),(6.17,y,16.91)],.53,'#005E62')
    m.rod('Ridge',[(-5.1,-15.98,29.45),(-5.1,13.48,29.45)],1.21,'#A2FFDC',2.01)
    front(m,'Entrance',-5.1,12.02,7.65,10.52,10.12,Deep)
    for x in (-7.47,-2.77):
        front(m,'Glass door',x,12.1,7.18,4.05,8.41,GLASS)
    front(m,'Lintel',-5.1,12.27,12.55,12.61,1.46,ICE)
    m.tube('Clock',(-5.1,12.04,19.24),(-5.1,13.71,19.24),5.28,Deep,2.31,GOLD)
    ellipse(m,'Dial',(-5.1,13.82,19.24),Y,4.38,PAPER)
    m.rod('Hands',[(-7.62,13.91,20.67),(-5.1,13.91,19.24),(-5.1,13.91,22.46)],1.02,INK)
    for x in (-13.47,3.36):
        front(m,'Corner trim',x,12.16,9.33,1.28,13.24,('#FFD093',))
    return m


def yard():
    m=Model('box-yard',49,span=40.7)
    slab(m,'Apron',0,0,2.37,36,36.21,2.37,SLATE,CARBON,2.44)
    for x in (-11,0,11):
        deck(m,'Lane',x,0,2.47,.71,35.03,Lemon)
    def stack(x,y,z,palette):
        freight(m,x,y,z,9.65,15.64,7.86,palette,0 if x<0 and y<0 else 3)
        for q in (-2.38,2.38):
            front(m,'Lock bar',x+q,y+7.91,z+3.88,.59,7.38,SteelBlue)
    stack(-11,-8.74,2.49,Flame)
    stack(-11,-8.74,10.42,Yellow)
    stack(0,-8.74,2.49,Indigo)
    stack(0,-8.74,10.42,Aqua)
    stack(-11,8.56,2.49,Azure)
    stack(0,8.56,2.49,Flame)
    stack(11,-8.74,2.49,Orange)
    return m


def terminal():
    m=Model('rail-depot',43,span=40.92)
    slab(m,'Loading dock',-5.5,-.77,4.02,27.1,32.35,4.02,ALLOY,SLATE,2.36)
    track(m,13.48,.22,.01,36.12,5.11,5)
    machine(m,'Transfer shed',-5.54,-5.39,4.09,25.69,21.08,16.21,Gunmetal)
    for y in (-12.37,-5.43,1.52):
        side(m,'Rail bay',7.38,y,10.11,5.67,11.41,Deep)
        side(m,'Rail door',7.45,y,12.04,5.13,7.32,BLUE)
    front(m,'Loading bay',-5.5,5.26,10.61,20.16,13.03,Deep)
    front(m,'Roller shutter',-5.5,5.37,15.89,19.22,2.08,SteelBlue)
    for x in (-17,6.04):
        front(m,'Bollard',x,5.44,8.02,1.55,7.79,ORANGE)
    slab(m,'Brow',-5.54,5,18.39,24.05,5.77,1.08,Lemon,Honey)
    for y in (-11.19,-.01):
        pts=[(-19.52,y-5.71,19.94),(-19.52,y+5.68,25.04),(8.51,y+5.68,25.04),(8.51,y-5.71,19.94)]
        m.face('Clerestory',[(a,y+5.67,h) for a,h in [(-18.37,20.24),(-18.37,24.72),(7.25,24.72),(7.25,20.24)]],WINDOW)
        m.face('Side gable',[(7.32,y-5.63,20.16),(7.32,y+5.68,24.8),(7.32,y+5.68,20.16)],SteelBlue)
        m.plate('Sawtooth roof',pts,(0,0,-.75),Azure[2],Marine,2.34)
        for x in (-10.04,-.77):
            front(m,'Mullion',x,y+5.73,22.31,.87,4.04,ICE)
    for x,y,z in [(-11,9,4.07),(-1.46,10.35,4.07),(-10.13,8.44,10.79)]:
        machine(m,'Crate',x,y,z,7.88,6.71,6.69,Yellow,1.21)
        front(m,'Strap',x,y+3.4,z+3.38,1.12,6.66,Marine)
        deck(m,'Strap',x,y,z+6.76,1.12,6.77,Marine)
    return m


def bridge():
    m=Model('rail-bridge',50,span=40.82)
    for y in (-17.54,17.54):
        machine(m,'Pier',0,y,0,14.26,5.61,9.04,Gunmetal,2.18)
        slab(m,'Pier head',0,y,10.36,18.32,7.24,2.54,ALLOY,SLATE,1.83)
        side(m,'Bearing',7.26,y,4.18,2.27,7.09,SLATE)
    slab(m,'Deck',0,0,13.77,17.66,46.03,3.65,Iron,HullRed,2.57)
    for x in (-8.24,8.24):
        m.rod('Bottom chord',[(x,-22.92,13.97),(x,22.92,13.97)],1.58,'#F65137',2.86)
        m.rod('Top chord',[(x,-22.92,14.04),(x,-13.73,26.82),(x,13.73,26.82),(x,22.92,14.04)],2.06,'#ED3F2D',3.99)
        m.rod('Web',[(x,y,14.09 if i%2 else 26.82) for i,y in enumerate((-13.73,-6.87,0,6.87,13.73))],1.61,'#FF7950',3.38)
        for y in (-13.73,13.73):
            m.rod('Upright',[(x,y,14),(x,y,26.82)],1.57,'#E44229',3.33)
        if x<0:
            track(m,0,0,13.79,45.94,7.71,8)
            for y in (-13.7,0,13.7):
                m.rod('Overhead strut',[(-8.24,y,26.83),(8.24,y,26.83)],1.57,'#DD392A',3.04)
    return m


def tunnel():
    m=Model('rail-tunnel',40,span=40.62)
    # Extrude a portal through the entire embankment, leaving the track open.
    def ring(y,r,z=9.65):
        return [(-r,y,0)]+[(r*cos(pi*i/12),y,z+r*sin(pi*i/12)) for i in range(12,-1,-1)]+[(r,y,0)]
    def arch(name,back,face,r0,r1,wall,lid,ink=2.38):
        a,b,c,e=ring(back,r0),ring(face,r0),ring(face,r1),ring(back,r1)
        def strip(p,q):
            return [[p[i],p[i+1],q[i+1],q[i]] for i in range(len(p)-1)]
        m.mesh('Tunnel interior',strip(a,b),Deep)
        m.mesh(name,strip(c,e)+strip(e,a),wall)
        m.mesh(name+' face',strip(b,c),lid)
        m.paint(c+e,wall,ink,0,True)
        m.paint(c,lid,0,1.01)
        m.paint(b,Deep,0,.94)
    arch('Rock cutting',-15.83,4.34,9.51,17.9,('#84BB50','#295D3B'),('#89C840','#357848'))
    m.rod('Grass ridge',[(17.92,3.82,10.31),(16.11,3.82,17.42),(12.55,3.82,22.42),(7.01,3.82,26.29),(0,3.82,27.63)],1.06,'#B9EF72')
    arch('Stone lining',4.38,8.37,9.51,14.65,SLATE,ALLOY)
    m.mesh('Shadow',[ring(-15.81,9.56)],Deep)
    m.mesh('Tunnel floor',[[(-9.52,-15.83,0),(9.52,-15.83,0),(9.52,8.37,0),(-9.52,8.37,0)]],Deep)
    for x in (-4.435,4.435):
        m.tube('Interior rail',(x,-15.83,1.35),(x,-1.95,1.35),.52,Iron,0,draw=False)
    # Masonry joints follow the radius of the arch.
    for a in range(0,181,30):
        m.rod('Joint',[(r*cos(radians(a)),8.52,9.65+r*sin(radians(a))) for r in (9.71,14.52)],.69,'#536F84')
    for x in (-12.12,12.12):
        front(m,'Joint',x,8.51,5.42,4.99,.72,SLATE)
        slab(m,'Footing',x,6.68,2.99,6.23,5.47,2.97,SteelBlue,SLATE,1.14)
    front(m,'Keystone',0,8.58,22.53,4.12,5.03,STEEL,.74)
    track(m,0,10.76,.01,25.42,8.87,6)
    return m


def turnout():
    m=Model('rail-switch',28,span=40.45)
    # A right-hand turnout, seen from the toe. Route through the points
    # onto the curve, with guard rails at the frog.
    def dx(y):
        return .0186*max(0,11-y)**2
    for y in range(-19,22,5):
        w=dx(y)
        slab(m,'Tie',min(w/2,5.7),y,1.21,15.1+min(w,11.4),2.49,1.18,Wood,('#593A30',),1.55)
        if w>11.4:
            slab(m,'Tie end',(w+11.4)/2+7.55,y,1.21,w-11.4,2.49,1.18,Wood,('#593A30',),1.22)
    for x in (-4.3,4.3):
        slab(m,'Straight stock rail',x,0,2.87,1.37,44.12,1.63,ALLOY,Deep,2.11)
    for x in (-4.3,4.3):
        pts=[(x+dx(y),y,2.41) for y in range(11,-23,-3)]
        m.rod('Diverging rail',pts,1.47,'#D5E9F7',3.96)
    m.rod('Check rail',[(-1.77,-14,2.4),(-2.48,-13,2.4),(-2.48,-6,2.4),(-1.77,-5,2.4)],.83,INK,1.78)
    m.rod('Point blade',[(4.37,11.26,3.13),(5.67,2.94,3.13),(9.72,-5.73,3.13)],1.27,'#FFB320',2.96)
    m.rod('Throw rod',[(4.42,10.38,2.88),(12.23,10.38,2.88)],1.52,INK,2.18)
    machine(m,'Switch stand',12.49,10.38,0,5.73,5.68,4.59,Yellow,2.18)
    m.rod('Target pole',[(12.49,10.38,4.57),(12.49,10.38,12.18)],1.29,INK,2.25)
    m.tube('Target',(12.49,9.4,11.61),(12.49,11.16,11.61),3.91,HullRed,2.03,RED)
    front(m,'Target stripe',12.49,11.2,11.61,6.51,1.46,PAPER)
    return m


def signal():
    m=Model('rail-signal',34,span=39.95)
    machine(m,'Foundation',0,0,0,15.29,10.12,3.11,Gunmetal,2.32)
    slab(m,'Base plate',0,0,4.46,9.25,7.86,1.37,Iron,Deep,1.75)
    m.tube('Post',(0,0,4.42),(0,0,19.52),2.02,SteelBlue,2.15)
    for z in [6.2,13.8]:
        m.tube('Collar',(0,0,z),(0,0,z+1.54),2.36,Deep,1.44)
    for y in (-6.5,-1.28):
        m.rod('Ladder',[(6.48,y,2.81),(6.48,y,17.87)],.79,'#97ACC5',1.98)
    for z in [6,9.22,12.44,15.66]:
        m.rod('Rung',[(6.51,-6.5,z),(6.51,-1.28,z)],.82,INK,1.24)
    slab(m,'Platform',1,-3.17,18.04,19.14,9.48,1.44,SLATE,Iron,2.08)
    outline=[(7.24*cos(i*pi/7),3,40.13+7.24*sin(i*pi/7)) for i in range(8)]
    outline+=[(7.24*cos(i*pi/7),3,23.45+7.24*sin(i*pi/7)) for i in range(7,15)]
    m.plate('Backboard',outline,(0,-6.08,0),Deep,SLATE,2.64)
    for z,glass,glint in [(22.83,('#FF7662','#EB0827'),'#FFFFBC'),(31.94,('#A3682B','#573329'),'#D79C56'),(41.08,('#098376','#033D43'),'#22AD94')]:
        m.tube('Lens surround',(0,3.01,z),(0,4.62,z),4.14,Iron,1.17,BLACK)
        ellipse(m,'Lens',(0,4.76,z),Y,3.32,glass)
        ellipse(m,'Reflection',(-.86,4.91,z+1.16),Y,.94,(glint,))
        top=[(4.64*cos(i*pi/9),6.6,z+.88+4.02*sin(i*pi/9)) for i in range(10)]
        aft=[(x,3.08,h) for x,y,h in top]
        m.mesh('Hood',[[a,b,d,c] for a,b,c,d in zip(top,top[1:],aft,aft[1:])],Iron)
        m.paint(aft[:8]+top[7::-1],Iron,1.23)
        m.rod('Hood edge',top,.59,'#7495AA',1.24)
    return m


def crossing():
    m=Model('rail-xing',32,span=40.5)
    machine(m,'Foot',-11,0,0,12.54,10.43,3.18,Gunmetal)
    m.tube('Post',(-11,-1.79,3.2),(-11,-1.79,34.31),1.55,Chrome,2.36)
    m.tube('Crossbuck clamp',(-11,-1.81,34.3),(-11,0,34.3),1.59,SLATE,0,draw=False)
    m.tube('Bracket clamp',(-11,-1.81,22.38),(-11,1.37,22.38),1.59,SLATE,0,draw=False)
    for s in (-1,1):
        m.box('Crossbuck',(-11,s*.53,34.31),(9.31,0,5.73*s),(0,.49,0),(-.96*s,0,1.61),Snow,2.09,0)
    m.rod('Light bracket',[(-19.23,1.32,22.38),(-2.73,1.32,22.38)],1.38,INK,2.53)
    for x,c in [(-16.56,RED),(-5.29,('#DB242A','#7A0D1C'))]:
        m.tube('Flasher',(x,1.4,22.42),(x,4.12,22.42),5.12,Iron,2.44,Deep)
        ellipse(m,'Lens',(x,4.26,22.43),Y,3.91,c)
        ellipse(m,'Glint',(x-.87,4.41,23.82),Y,1.04,('#FFAB88',))
    machine(m,'Gate motor',-11,1,3.12,8.5,7.09,10.02,Yellow,2.26)
    # Boom points across the lane, just above horizontal.
    def loc(x,y=5.26,z=0):
        return (x,y,10.58+.245*(x+11)+z)
    m.box('Barrier',loc(4.82),(20.62,0,5.05),(0,1.21,0),(0,0,2.04),Snow,2.36,0)
    for x in (-5.21,3.39,11.99,20.59):
        m.face('Red stripe',[loc(x+i,6.51,j) for i,j in [(-2.67,-2.04),(1.07,-2.04),(2.67,2.04),(-1.07,2.04)]],HullRed)
        m.face('Stripe top',[loc(x+i,y,2.06) for i,y in [(-1.07,4),(2.67,4),(2.67,6.5),(-1.07,6.5)]],RED)
    m.tube('Pivot',(-11,6.48,10.6),(-11,7.74,10.6),2.31,SLATE,1.51,Deep)
    return m


def maintenance():
    m=Model('track-repair',48,span=41.15)
    frame(m,37.21,15.17,10.43,paint=Honey)
    cab_start=len(m.layers)
    machine(m,'Cab',0,10.77,6.93,14.55,13.76,13.96,Orange,2.21)
    front(m,'Glass',0,17.72,15.61,13.06,7.05,WINDOW,1.25)
    front(m,'Mullion',0,17.84,15.61,.91,7.06,Deep)
    side(m,'Window',7.35,10.79,15.61,11.65,7.05,GLASS,1.14)
    side(m,'Mullion',7.42,8.57,15.58,.8,7.14,Deep)
    front(m,'Buffer strip',0,17.73,9.44,14.51,2.89,Deep)
    for x in (-5.42,5.42):
        ellipse(m,'Headlight',(x,17.86,9.48),Y,.98,PAPER)
    for x in (-2.5,.35,3.2):
        m.face('Hazard stripe',[(x+i,17.81,h) for i,h in [(-1.68,8.01),(-.25,8.01),(1.43,10.85),(0,10.85)]],GOLD)
    slab(m,'Roof',0,10.76,21.91,15.7,14.63,1.22,ORANGE,HullRed,1.97)
    m.tube('Beacon mount',(0,11.11,21.93),(0,11.11,22.84),2.68,Deep,1.33)
    m.tube('Beacon',(0,11.11,22.82),(0,11.11,25.45),2.06,EMBER,1.81,GOLD)
    cab_end=len(m.layers)
    machine(m,'Tool chest',0,-3.06,6.88,13.51,10.53,4.32,Orange,1.89)
    side(m,'Drawer',6.85,-3.17,9.45,7.53,1.41,Deep)
    m.tube('Slew ring',(0,-12.75,6.92),(0,-12.75,9.35),5.56,Iron,1.85,STEEL)
    machine(m,'Boom base',0,-12.75,9.36,6.05,6.14,5.55,Yellow,1.67)
    def arm(y,z,v,h,w,col):
        vec=(0,(v-y)*.5,(h-z)*.5)
        n=sqrt(vec[1]**2+vec[2]**2)
        m.box('Hydraulic arm',(0,(y+v)*.5,(z+h)*.5),(2.06,0,0),vec,(0,-vec[2]*w/n,vec[1]*w/n),col,2.03,0)
    arm(-12.77,13.76,-4.91,25.82,2.06,Yellow)
    arm(-4.91,25.82,-20.6,22.21,1.77,Orange)
    for y,z in [(-12.77,13.76),(-4.91,25.82)]:
        ellipse(m,'Pivot',(2.21,y,z),X,1.46,Iron)
    m.rod('Cable',[(0,-20.71,21.77),(0,-20.71,14.21)],1,INK,1.88)
    m.rod('Hook',[(0,-20.71,14.21),(0,-22.32,12.94),(0,-23.68,13.57),(0,-23.68,14.86)],1.11,'#FAAD13',2.83)
    m.layers[cab_start:]=m.layers[cab_end:]+m.layers[cab_start:cab_end]
    return m


def rail_symbols(icon, model_directory=None):
    """Build the rail icons, optionally exporting their GLB models."""
    sheet = Sheet(icon)
    if model_directory is not None:
        folder = Path(model_directory)
        folder.mkdir(parents=True, exist_ok=True)
    for factory in (
        diesel, electric, express,
        boxcar, tankcar, stackcar,
        station, yard, terminal,
        bridge, tunnel, turnout,
        crossing, signal, maintenance,
    ):
        model = factory()
        model.render(sheet)
        if model_directory is not None:
            model.save(folder)
    return sheet.icons
