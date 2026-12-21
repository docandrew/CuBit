"""Isometric city buildings, public services and utilities for the CuBit catalog."""

from math import cos, sin, radians, pi
from pathlib import Path
import json

from field_symbols import Sheet, BLACK, PAPER, ORANGE, ICE
from instruments import BLUE, STEEL, GOLD, RED, INK, WHITE, TEAL
from aerospace_symbols import X, Y, Z, ALLOY, SLATE, GLASS, SEA, circle, reflector
from ground_symbols import deck, front, side, ellipse
from ground_symbols import Metal, Snow, Navy, Aqua, Azure, Orange, Yellow, WINDOW
from maritime_symbols import Model, Marine, HullRed, SteelBlue, Deep, Gunmetal, Honey, Mint
from rail_symbols import slab, machine, gable, Brick, Indigo, Iron, Wood


Lawn=('#B9F454','#57B832')
Leaf=('#A0F64A','#148843')
Pine=('#33DD92','#006449')
Stone=(('#CCB796','#93796B'),('#FFF8E3','#F9CF90'),('#FFFFE9','#FFF1BE'))
Sand=(('#ECA34F','#B45924'),('#FFEC92','#FFA72C'),('#FFF5C5','#FFCC74'))
Villa=(('#F4D48E','#CD854C'),('#FFFFF2','#FFECB6'),PAPER)
Violet=(('#6C56B0','#3C286D'),('#C0A7FA','#7650CB'),('#ECD8FF','#AA88F8'))
Grape=('#7949CE','#372469')
Sun=('#FFFFA2','#FFA319')
Rim=('#A9C9DD','#678199')


def city_model(key, span):
    # A single camera for every lot. Both ground axes have 30-degree slopes.
    return Model(key, az=45, el=35.2644, span=span)


def plinth(m,w,l,garden=False,h=2.12,x=0,y=0):
    m.footprint=(x,y,w,l,h)
    slab(m,'Site',x,y,h,w,l,h,Lawn if garden else ALLOY,('#498436','#286136') if garden else SLATE,2.44)


def tree(m,x,y,z,r,paint=Leaf):
    m.tube('Trunk',(x,y,z),(x,y,z+r*1.72),.245*r,Wood,1.58)
    m.ball('Crown',(x,y,z+r*2.16),(r,r,r*1.25),paint,2.03)
    m.ball('Leaf cluster',(x-r*.31,y+r*.31,z+r*2.46),(.61*r,.56*r,.68*r),('#BBF858','#56B92F') if paint==Leaf else ('#62EB9D','#13AB6E'),0)


def doors(m,x,y,z,w,h):
    front(m,'Entry',x,y,z+h*.5,w,h,WINDOW,.86)
    front(m,'Door stile',x,y+.07,z+h*.5,.66,h,ALLOY)
    front(m,'Push bar',x,y+.1,z+h*.43,w*.94,.53,ICE)


def ledge(m,x,y,z,w,l,h=1.4):
    slab(m,'Cornice',x,y,z,w,l,h,PAPER,Rim,1.83)


def clock(m,x,y,z,r):
    m.tube('Clock rim',(x,y,z),(x,y+.78,z),r,Deep,1.68,GOLD)
    ellipse(m,'Dial',(x,y+.83,z),Y,.84*r,PAPER)
    m.rod('Hands',[(x-.49*r,y+.94,z+.24*r),(x,y+.94,z),(x,y+.94,z+.64*r)],.91,INK)


def entry_steps(m,x,y,z,w):
    for j in range(3):
        slab(m,'Step',x,y+1.61*j,z*(3-j)/3,w+j*1.06,2.01,z*(3-j)/3,ICE,SLATE,1.21)


def house():
    m=city_model('house',span=40.71)
    plinth(m,34,32,True)
    deck(m,'Walk',-1.88,12.38,2.22,6.55,7.24,ICE)
    machine(m,'Cottage',-1.88,-1.9,2.14,23.14,22.21,15.38,Villa)
    for y in (-12.98,9.29):
        m.face('Gable',[(-13.5,y,17.43),(9.75,y,17.43),(-1.88,y,29.26)],Villa[1])
    for x in (-9.46,5.78):
        front(m,'Frame',x,9.34,11.36,5.31,7.36,PAPER,.74)
        front(m,'Glass',x,9.42,11.36,4.06,6.21,GLASS)
        front(m,'Sash',x,9.47,11.67,4.11,.61,ICE)
        front(m,'Sill',x,9.51,7.68,5.91,.85,Marine)
    front(m,'Door',-1.88,9.41,7.63,6.16,10.96,Marine,.92)
    front(m,'Fanlight',-1.88,9.48,10.55,3.88,2.7,SEA)
    ellipse(m,'Knob',(-.01,9.63,6.91),Y,.56,GOLD)
    slab(m,'Step',-1.88,10.39,3.13,7.22,2.85,1.02,ALLOY,SLATE,1.07)
    slab(m,'Porch roof',-1.88,10.67,14.38,8.9,4.31,1.16,RED,HullRed,1.11)
    ellipse(m,'Attic frame',(-1.88,9.39,20.52),Y,2.98,ICE,0,.88)
    ellipse(m,'Attic glass',(-1.88,9.45,20.52),Y,2.2,WINDOW)
    for y in (-7.24,2.76):
        side(m,'Frame',9.77,y,11,5.67,7.26,ICE)
        side(m,'Glass',9.81,y,11,4.46,6.05,WINDOW)
        side(m,'Sash',9.9,y,11,.56,6.15,ICE)
    gable(m,-1.88,-1.94,16.6,27.78,25.84,13.77,(('#FF9B54','#EC2F23'),('#FF7041','#BE1121')),HullRed,1.34)
    m.rod('Bargeboard',[(-15.73,11.02,16.73),(-1.88,11.02,30.39),(11.97,11.02,16.73)],1.24,WHITE,2.03)
    machine(m,'Chimney',4.15,-7.45,23.73,4.68,4.69,7.61,Brick,1.89)
    ledge(m,4.15,-7.45,32.15,5.48,5.48)
    deck(m,'Flue',4.15,-7.45,32.21,3.34,3.21,Iron)
    tree(m,12.64,6.13,2.16,4.57)
    for x in [-12.13,-8.67,5.73]:
        m.ball('Hedge',(x,11.24,3.65),(2.59,2.11,2.13),Leaf,1.47)
    return m


def apartment():
    m=city_model('apartments',span=40.84)
    plinth(m,30,25)
    machine(m,'Main block',-1.56,-1.87,2.13,22.42,17.12,32.09,Sand)
    side(m,'Service core',9.74,-5.41,18.19,7.89,31.84,Brick[0])
    for z in (6.34,14.42,22.5,30.58):
        side(m,'Recess',9.81,-5.6,z,3.94,4.77,WINDOW)
        side(m,'Window',9.82,2.34,z,4.13,4.79,GLASS)
        front(m,'Flat',-8.09,6.77,z,5.51,4.87,WINDOW)
        front(m,'Divider',-8.09,6.88,z,.63,4.96,ICE)
        front(m,'Sill',-8.09,6.94,z-2.48,6.19,.71,PAPER)
    for z in (10.45,18.53,26.61):
        front(m,'Sliding glass',2.54,6.79,z+3.22,9.15,6.54,GLASS)
        front(m,'Door stile',2.54,6.9,z+3.22,.68,6.47,PAPER)
        slab(m,'Balcony',2.52,8.73,z+.52,11.49,4.43,1.02,PAPER,SteelBlue,1.59)
        front(m,'Glass balustrade',2.51,10.98,z+1.78,11.43,2.52,Marine)
        side(m,'Glass return',8.31,8.83,z+1.78,4.36,2.52,WINDOW)
        m.rod('Handrail',[(-3.22,11,z+3.06),(8.26,11,z+3.06),(8.26,6.71,z+3.06)],.64,WHITE)
    doors(m,2.46,6.79,2.22,7.63,7.44)
    ledge(m,-1.56,-1.87,35.11,23.95,18.55,1.55)
    deck(m,'Roof',-1.56,-1.87,35.21,21.19,15.84,SteelBlue)
    machine(m,'Penthouse',-5.39,-4.1,35.18,9.17,7.51,3.61,Snow,1.5)
    tree(m,12.38,5.06,2.22,3.55,Pine)
    return m


def office():
    m=city_model('office-tower',span=40.65)
    plinth(m,30,26)
    def glass(x,y,z,w,l,h,floors):
        machine(m,'Curtain wall',x,y,z,w,l,h,(('#1165C0','#122D73'),('#5CE9FF','#0066BD'),ICE),2.52)
        a=x+w/2+.06
        b=y+l/2+.06
        m.face('Sky reflection',[(x-w*.47,b,z+h*.9),(x+w*.11,b,z+h*.9),(x-w*.46,b,z+h*.32)],('#C0F7FF','#4AC8FF'))
        m.face('Sky reflection',[(a,y-l*.43,z+h*.85),(a,y+l*.43,z+h*.58),(a,y+l*.43,z+h*.34),(a,y-l*.43,z+h*.63)],('#419FFF','#0559AE'))
        for i in range(1,floors):
            t=z+h*i/floors
            front(m,'Spandrel',x,b+.06,t,w,.78,Deep)
            side(m,'Spandrel',a+.06,y,t,l,.78,Deep)
        for i in (-.47,-.14,.16,.47):
            front(m,'Mullion',x+w*i,b+.12,z+h/2,.65,h,ALLOY)
        for i in (-.45,0,.45):
            side(m,'Mullion',a+.12,y+l*i,z+h/2,.64,h,SteelBlue)
        ledge(m,x,y,z+h+.4,w+.73,l+.73,1.09)
    glass(-4.45,-2,2.23,16.5,16.6,39.34,7)
    machine(m,'Crown',-4.45,-2,42.03,10.94,10.85,4.26,Gunmetal,2.13)
    m.rod('Spire',[(-3.45,-1.62,46.2),(-3.45,-1.62,55.4)],1.34,INK,1.77)
    m.ball('Aircraft beacon',(-3.45,-1.62,55.4),1.21,RED,1.86)
    glass(7.54,.15,2.23,10.12,19.73,20.42,4)
    slab(m,'Canopy',-2.24,8.09,8.76,10.66,4.35,1.38,ICE,Marine,1.53)
    return m


def shop():
    m=city_model('storefront',span=40.56)
    plinth(m,36.84,29.02)
    machine(m,'Shop',0,-3.34,2.18,31.6,19.52,21.11,Aqua)
    side(m,'Skirting',15.87,-3.34,4.08,19.42,3.84,('#00646A',))
    for y in (-8.15,1.13):
        side(m,'Side frame',15.89,y,12.68,6.81,9.67,ICE)
        side(m,'Side glass',15.96,y,12.68,5.59,8.57,WINDOW)
        side(m,'Side rail',16.08,y,14.56,5.5,.65,ALLOY)
    ledge(m,0,-3.32,24.22,32.93,20.65,1.69)
    deck(m,'Flat roof',0,-3.31,24.3,29.73,17.4,SteelBlue)
    slab(m,'Roof ventilator',-7.67,-6.34,26.12,9.17,6.45,1.84,STEEL,SLATE,1.64)
    for x in (-10.08,-7.79,-5.5):
        deck(m,'Grille',x,-6.34,26.21,1.05,4.22,Deep)
    front(m,'Display surround',-5.67,6.56,9.3,16.93,11.54,PAPER)
    front(m,'Shop window',-5.67,6.66,9.31,15.43,10.24,GLASS)
    front(m,'Shelf',-5.68,6.78,6.23,15.56,.63,ALLOY)
    for x,h,c in [(-11.2,3.51,GOLD),(-7.68,2.57,RED),(-4.21,4.43,TEAL),(-.98,3.12,ORANGE)]:
        front(m,'Merchandise',x,6.84,6.57+h/2,2.72,h,c)
    front(m,'Door frame',9.08,6.59,8.61,8.59,12.74,ICE)
    front(m,'Door',9.08,6.68,8.52,7.25,12.12,Marine)
    front(m,'Glazing',9.08,6.75,10.37,5.61,7.47,GLASS)
    front(m,'Handle',11.27,6.83,7.11,.56,2.48,GOLD)
    # Alternating canvas strips follow the same quarter cylinder.
    for j in range(9):
        a=-16.65+j*3.7
        b=a+3.7
        def arc(x):
            return [(x,6.42+6.57*sin(t*pi/12),14.69+6.51*cos(t*pi/12)) for t in range(7)]
        p,q=arc(a),arc(b)
        color=('#FF775A','#DC1432') if j%2==0 else ICE
        m.mesh('Awning',[[p[i],p[i+1],q[i+1],q[i]] for i in range(6)],color)
        m.paint(p+q[::-1],color,1.69)
        pts=[(a,13,14.71),(b,13,14.71)]+[(a+1.85+1.85*cos(k*pi/8),13,13.91-1.78*sin(k*pi/8)) for k in range(9)]
        m.face('Valance',pts,HullRed if j%2==0 else ALLOY,1.83)
    for x in (-13.51,13.58):
        m.tube('Planter',(x,10.56,2.13),(x,10.56,5.21),1.69,Brick[1],1.12,tip=2.23)
        m.ball('Topiary',(x,10.56,6.64),2.58,Leaf,1.46)
    return m


def hotel():
    m=city_model('hotel',span=40.72)
    plinth(m,32,26)
    machine(m,'Guest wing',0,-3,2.11,27.68,17.23,30.55,Violet,2.46)
    for z in (7.05,14.14,21.23,28.32):
        for y in (-7.55,1.31):
            side(m,'Room',13.91,y,z,4.71,4.45,WINDOW)
        for x in (-9.49,9.49):
            front(m,'Room',x,5.72,z,4.93,4.45,('#FFF38A','#FFAF3B') if z>20 else WINDOW)
    slab(m,'Cornice',0,-3,33.71,28.72,18.24,1.82,('#EDE8FF','#A78CDC'),Grape,2.19)
    machine(m,'Penthouse',0,-2.65,33.65,18.33,12.64,4.72,Violet,1.67)
    slab(m,'Crown',0,-2.65,39.39,18.75,13.23,1.46,('#FFF3BE','#FFCF5B'),Honey,1.55)
    machine(m,'Entry tower',0,4.81,2.16,11.83,8.95,39.34,Stone,2.18)
    front(m,'Sign',0,9.37,29.24,9.61,20.39,Grape)
    for x in (-2.53,2.53):
        front(m,'H stem',x,9.46,30.01,1.78,10.62,PAPER)
    front(m,'H bar',0,9.52,30,5.14,1.83,PAPER)
    for x in (-2.86,0,2.86):
        ellipse(m,'Marquee lamp',(x,9.49,22.08),Y,.89,GOLD)
    for x in (-5.03,5.03):
        front(m,'Reed',x,9.49,21.43,.84,38.41,Honey)
    slab(m,'Cap',0,4.82,42.72,12.64,9.73,1.47,Sun,Honey,1.68)
    doors(m,0,9.44,2.23,8.25,9.12)
    for x in (-6.97,6.97):
        m.tube('Pillar',(x,12,2.13),(x,12,11.52),.71,Honey,1.51)
    slab(m,'Marquee',0,9.88,12.98,17.07,8.18,2.02,RED,HullRed,1.85)
    front(m,'Trim',0,14.03,11.86,16.89,.63,GOLD)
    return m


def park():
    m=city_model('park',span=40.69)
    plinth(m,35,35,True)
    # A paved forecourt joins a curved footpath to the pond.
    m.face('Path',[(-11,-17.44,2.18),(-5,-17.44,2.18),(-4,-6,2.18),(0,-1,2.18),
                   (4,2,2.18),(9,7,2.18),(10,17.47,2.18),(3.83,17.47,2.18),(3,9.64,2.18),
                   (-.5,6.2,2.18),(-6,2.3,2.18),(-10,-4,2.18)],('#FFECB0','#EFBD70'))
    tree(m,-10.2,-8.42,2.16,7.14)
    tree(m,.45,-12.11,2.16,5.04,Pine)
    tree(m,10.29,-5.83,2.13,6.73,Leaf)
    for y in (5.12,12.07):
        slab(m,'Leg',12.11,y,4.41,4.1,.91,2.34,SLATE,Deep,1.04)
    slab(m,'Seat',12.11,8.59,5.42,4.43,10.89,1.06,ORANGE,Wood,1.3)
    machine(m,'Bench back',14.12,8.58,5.17,.92,10.84,3.1,Orange,1.58)
    for x,y in [(-14.88,-.38),(-11.41,-1.83),(-3.83,-5.31)]:
        m.ball('Bush',(x,y,3.59),(2.68,2.5,2.3),Pine,1.24)
    m.tube('Fountain',(-7.43,8.12,2.16),(-7.43,8.12,4.01),6.85,SteelBlue,1.59,ICE)
    ellipse(m,'Pool',(-7.43,8.12,4.14),Z,5.87,SEA)
    m.tube('Fountain pedestal',(-7.43,8.12,4.15),(-7.43,8.12,7.47),.96,ALLOY,1.24)
    m.tube('Bowl',(-7.43,8.12,7.37),(-7.43,8.12,8.82),1.1,STEEL,1.18,BLUE,tip=3.42)
    m.rod('Jet',[(-7.43,8.12,8.96),(-7.43,8.12,13.28)],1.17,'#5DE8FF',1.87)
    for s in (-1,1):
        m.rod('Spray',[(-7.43,8.12,10.2),(-7.43+s*1.79,8.12,11.81),(-7.43+s*3.11,8.12,11.09)],.84,'#5DEAFF',1.5)
    return m


def hospital():
    m=city_model('hospital',span=40.86)
    plinth(m,34.48,29.81)
    machine(m,'Ward block',-2,-4.97,2.16,24.66,17.62,29.93,Snow,2.42)
    for h in (6.76,13.41,20.06,26.71):
        front(m,'Ward glass',-2,3.97,h,22.36,3.79,Marine)
        side(m,'Ward glass',10.43,-4.9,h,15.13,3.79,WINDOW)
    for x in (-8.03,-2,4.03):
        front(m,'Mullion',x,4.04,17.25,.91,25.31,PAPER)
    for y in (-8.36,-1.67):
        side(m,'Mullion',10.49,y,17.47,.81,25.63,ALLOY)
    ledge(m,-2,-4.97,33.08,26,19.08,1.62)
    m.tube('Helipad',(-2,-4.97,33.13),(-2,-4.97,34.53),9.08,SLATE,1.73,Mint)
    ellipse(m,'Ring',(-2,-4.97,34.61),Z,7.62,PAPER)
    ellipse(m,'Landing area',(-2,-4.97,34.67),Z,6.83,('#007F7E',))
    for x in (-4.58,.58):
        deck(m,'Helipad H',x,-4.97,34.75,1.61,8.03,PAPER)
    deck(m,'Helipad bar',-2,-4.97,34.79,5.19,1.67,PAPER)
    machine(m,'Emergency wing',7.13,6.12,2.13,17.37,11.73,14.24,Snow,2.03)
    ledge(m,7.13,6.12,16.91,18.12,12.19)
    for h in (6.39,12.07):
        side(m,'Windows',15.89,6.14,h,9.57,3.56,GLASS)
        front(m,'Windows',7.2,12.04,h,14.73,3.56,Marine)
    machine(m,'Entrance',-5.69,7.48,2.16,15.57,9.82,24.43,Snow,1.93)
    front(m,'Medical cross',-5.69,12.52,18.89,4.1,11.81,('#00AB91',))
    front(m,'Medical cross',-5.69,12.58,18.89,11.81,4.12,('#00AB91',))
    doors(m,-5.69,12.54,2.21,10.52,7.86)
    slab(m,'Canopy',-5.69,13.04,11.2,16.72,5.46,1.46,TEAL,('#008B7E',),1.46)
    return m


def firehouse():
    m=city_model('fire-stn',span=40.55)
    plinth(m,38.73,29.96)
    machine(m,'Apparatus hall',-3.86,-1.19,2.13,28.82,21.31,19.65,Brick,2.26)
    for x in (-10.51,2.87):
        front(m,'Stone surround',x,9.54,9.45,12.04,14.51,Stone[1])
        front(m,'Engine bay',x,9.61,8.92,10.59,13.42,('#FF4B30','#CF0017'),1.13)
        for h in (4.63,7.33,12.87):
            front(m,'Slat',x,9.73,h,10.31,.51,('#A6111D',))
        front(m,'High windows',x,9.76,10.11,8.91,2.96,Deep)
        for a in (-1.54,1.54):
            front(m,'Glazing bars',x+a,9.83,10.11,.58,3.01,Brick[1])
        m.ball('Alarm',(x,9.75,18.71),1.33,RED,1.52)
    ledge(m,-3.86,-1.19,22.79,29.98,22.58,1.81)
    deck(m,'Roof',-3.86,-1.19,22.86,27.09,20.08,Iron)
    slab(m,'Skylight',-6.11,-1.93,24.16,14.27,5.91,1.35,BLUE,SteelBlue,1.33)
    for x in (-8.42,-3.86):
        deck(m,'Skylight bar',x,-1.93,24.25,.71,5.93,STEEL)
    machine(m,'Hose tower',12.41,-5.56,2.18,10.97,12.72,31.28,Brick,2.19)
    for h in (8.18,16.5,25.22):
        side(m,'Tower window',17.98,-5.56,h,5.51,4.77,Deep)
        side(m,'Lintel',18.09,-5.56,h+2.54,6.65,.82,PAPER)
        front(m,'Tower window',12.41,.92,h,4.24,5.06,Deep)
    ledge(m,12.41,-5.56,34.81,12.42,14.06,1.64)
    m.loft('Hip roof',[[(12.41+x,-5.56+y,34.83) for x,y in [(-6.21,-7.03),(-6.21,7.03),(6.21,7.03),(6.21,-7.03)]],
                       [(12.41+x,-5.56+y,40.32) for x,y in [(-.79,-1.06),(-.79,1.06),(.79,1.06),(.79,-1.06)]]],RED,1.97)
    m.face('Hip facet',[(6.2,1.47,34.88),(18.62,1.47,34.88),(13.2,-4.5,40.34),(11.62,-4.5,40.34)],('#FF9056','#FF4229'))
    m.tube('Hydrant',(14.69,9.55,2.15),(14.69,9.55,8.14),1.64,RED,1.69)
    m.tube('Outlet',(12.34,9.55,6.01),(17.04,9.55,6.01),.99,HullRed,1.83,STEEL)
    m.ball('Cap',(14.69,9.55,8.24),(2.04,2.04,1.41),RED,1.91)
    return m


def police():
    m=city_model('police-stn',span=40.54)
    plinth(m,36.92,26.34)
    machine(m,'Station',0,-3.19,2.13,33.38,17.06,18.61,Snow,2.62)
    for z in (7.36,15.42):
        front(m,'Glass',0,5.41,z,31.42,4.81,Marine)
        side(m,'Glass',16.77,-3.19,z,15.53,4.81,WINDOW)
        side(m,'Pillar',16.82,-3.14,z,1.13,4.93,SteelBlue)
    for x in (-12.66,12.66):
        front(m,'Pier',x,5.46,12.12,1.16,16.32,ICE)
    slab(m,'Parapet',0,-3.19,22.23,34.72,18.13,2.03,Azure[0],Marine,2.37)
    deck(m,'Roof',0,-3.19,22.31,31.95,15.32,SLATE)
    m.rod('Radio mast',[(10.53,-6.08,22.31),(10.53,-6.08,34.16)],.94,INK,1.91)
    m.rod('Antenna',[(7.03,-6.08,31.11),(13.98,-6.08,31.11)],.82,INK,1.63)
    machine(m,'Entrance',0,4.05,2.2,17.82,10.83,27.16,Indigo,2.29)
    ledge(m,0,4.05,29.96,18.8,11.71)
    doors(m,0,9.56,2.28,10.98,8.15)
    slab(m,'Canopy',0,9.36,11.3,18.85,6.42,1.4,BLUE,Marine,1.91)
    shield=[(-7.42,25.89),(0,28.14),(7.42,25.89),(6.69,19.22),(4.26,15.88),(0,13.44),(-4.26,15.88),(-6.69,19.22)]
    m.plate('Shield',[(x,10.23,z) for x,z in shield],(0,-.64,0),GOLD,Honey,1.56,.91)
    m.face('Enamel',[(x*.78,10.34,21+(z-21)*.78) for x,z in shield],Marine)
    star=[((4.68 if i%2==0 else 2.28)*sin(i*pi/5),10.44,21.34+(4.68 if i%2==0 else 2.28)*cos(i*pi/5)) for i in range(10)]
    for i in range(10):
        m.mesh('Star',[[(0,10.44,21.34),star[i],star[(i+1)%10]]],Sun)
    m.paint(star,Sun)
    for x in (-13.39,13.39):
        m.tube('Beacon foot',(x,4.1,22.3),(x,4.1,23.1),1.91,Deep,1.21)
        m.ball('Blue light',(x,4.1,23.72),(1.62,1.62,2.01),BLUE,1.57)
    return m


def cityhall():
    m=city_model('city-hall',span=40.86)
    plinth(m,36,23,False,3.91,0,-2.46)
    entry_steps(m,0,9.68,3.91,29.65)
    machine(m,'Chambers',0,-5.08,3.89,32.19,16.23,14.3,Stone,2.54)
    front(m,'Gallery',0,3.14,11.01,28.91,13.94,('#567C9F','#23364F'))
    for y in (-9.71,-5.12,-.54):
        side(m,'Arched opening',16.17,y,10.32,2.94,8.66,Deep)
        ellipse(m,'Arch',(16.21,y,14.65),X,1.47,Deep)
    for x in (-12.67,-4.22,4.22,12.67):
        m.tube('Base',(x,7.12,3.91),(x,7.12,5.37),2.54,ALLOY,1.12)
        m.tube('Column',(x,7.12,5.32),(x,7.12,17.49),1.81,('#FFFFF4','#EFC685'),1.29,tip=1.52)
        m.tube('Capital',(x,7.12,16.92),(x,7.12,18.37),2.31,ICE,1.02)
    ledge(m,0,-1.44,19.66,34.62,23.07,1.67)
    portico=len(m.layers)
    slab(m,'Entablature',0,8.41,21.31,34.94,4.29,1.95,('#FFF3CF',),('#BB946D',),1.48)
    m.plate('Pediment',[(-17.44,10.64,21.23),(0,10.64,29.04),(17.44,10.64,21.23)],(0,-5.14,0),('#FFFDF0','#EFBE7F'),('#BF986A',),2.02)
    m.face('Recess',[(-11.26,10.76,22.52),(0,10.76,27.32),(11.26,10.76,22.52)],('#AC8157',))
    ellipse(m,'Seal',(0,10.84,24.22),Y,1.76,GOLD)
    # A shallow copper dome rests on a raised drum behind the portico.
    base=len(m.layers)
    m.tube('Drum',(0,-4.12,19.65),(0,-4.12,26.61),9.58,Stone[1],2.16)
    for a in (-12,20,52,84,116):
        x,y=9.61*cos(radians(a)),9.61*sin(radians(a))-4.12
        m.rod('Clerestory',[(x,y,22.24),(x,y,25.47)],1.38,'#3F6184')
    m.tube('Dome rim',(0,-4.12,26.34),(0,-4.12,27.83),10.52,('#008177',),2.26)
    rings=[circle((0,-4.12,27.81+10.45*sin(t*pi/18)),Z,9.88*cos(t*pi/18),32) for t in range(10)]
    m.loft('Dome',rings,('#71FFE4','#008577'),2.41)
    for a in (13,56,99):
        m.rod('Dome rib',[(9.92*cos(t*pi/18)*cos(radians(a)),-4.12+9.92*cos(t*pi/18)*sin(radians(a)),27.81+10.49*sin(t*pi/18)) for t in range(9)],.61,'#008073')
    m.tube('Lantern',(0,-4.12,37.71),(0,-4.12,41.01),1.91,Stone[1],1.61)
    m.ball('Gilded finial',(0,-4.12,41.33),1.84,GOLD,1.96)
    m.layers[portico:]=m.layers[base:]+m.layers[portico:base]
    return m


def school():
    m=city_model('school',span=40.71)
    plinth(m,40.88,24.32,True)
    deck(m,'Walk',0,8.07,2.21,10.51,8.09,ALLOY)
    machine(m,'Classrooms',0,-3.04,2.15,38.21,15.57,14.84,Brick)
    for z in (6.86,13.22):
        for s in (-1,1):
            front(m,'Trim',12.87*s,4.85,z,9.55,4.64,ICE)
            front(m,'Windows',12.87*s,4.91,z,8.51,3.63,Marine)
            for x in (11.43,14.32):
                front(m,'Mullion',x*s,4.99,z,.66,3.87,ICE)
        side(m,'Window',19.17,-3.04,z,12.34,4.18,WINDOW)
        side(m,'Divider',19.22,-3.04,z,.73,4.42,PAPER)
    slab(m,'Fascia',0,-3,17.94,39.45,16.54,1.36,PAPER,ALLOY,1.84)
    m.loft('Hipped roof',[[(-19.61,-11.11,17.97),(19.61,-11.11,17.97),(19.61,5.11,17.97),(-19.61,5.11,17.97)],
                          [(-13.7,-3.45,22.64),(13.7,-3.45,22.64),(13.7,-2.55,22.64),(-13.7,-2.55,22.64)]],SLATE,2.23)
    m.face('Roof plane',[(-19.68,5.13,18.04),(19.68,5.13,18.04),(13.7,-2.55,22.67),(-13.7,-2.55,22.67)],SteelBlue)
    m.rod('Flagpole',[(0,-4.67,22.56),(0,-4.67,39.67)],.91,INK,2.08)
    m.face('Pennant',[(0,-4.62,39.28),(0,-4.62,33.46),(10.46,-4.62,36.73)],RED,2.17)
    machine(m,'Entry',0,3.59,2.17,14.71,11.41,19.94,Sand,2.14)
    m.face('Gable',[(-7.38,9.39,22.05),(7.38,9.39,22.05),(0,9.39,30.16)],Sand[1])
    gable(m,0,3.61,21.42,17.97,13.18,9.22,(SteelBlue,Marine),Deep)
    m.rod('Eaves',[(-8.94,10.24,21.39),(0,10.24,30.69),(8.94,10.24,21.39)],1.26,WHITE,1.98)
    clock(m,0,9.53,20.22,4.73)
    doors(m,0,9.43,2.2,8.66,9.43)
    ledge(m,0,9.76,12.46,12.21,3.95)
    for x in (-16.68,16.68):
        tree(m,x,8.16,2.21,3.14)
    return m


def command():
    m=city_model('eoc',span=40.6)
    plinth(m,37,30)
    machine(m,'Operations floor',0,-1.72,2.15,33.68,23.61,12.65,Metal,2.36)
    front(m,'Glazing',0,10.19,9.38,31.59,4.51,WINDOW)
    side(m,'Glazing',16.94,-1.72,9.38,22.27,4.51,Marine)
    for x in (-11.31,-5.54,.23,6,11.78):
        front(m,'Mullion',x,10.25,9.37,.68,4.6,SteelBlue)
    for y in (-8.62,-3,2.62):
        side(m,'Mullion',17.01,y,9.37,.69,4.6,SteelBlue)
    slab(m,'Safety stripe',0,-1.71,14.55,34.12,23.91,1.94,ORANGE,Honey,1.22)
    slab(m,'Roof slab',0,-1.71,16.21,35.36,25.1,1.68,SLATE,Deep,2.43)
    machine(m,'Security vestibule',2.19,10.11,2.16,12.22,7.16,8.77,Navy)
    doors(m,2.19,13.81,2.23,7.86,7.01)
    slab(m,'Entry canopy',2.19,11.24,11.61,13.97,7.37,1.55,Sun,Honey,1.57)
    for x in (-14.35,9.79):
        m.tube('Warning lamp',(x,8.22,16.25),(x,8.22,17.06),1.71,Deep,1.19)
        m.ball('Lens',(x,8.22,17.71),1.42,RED,1.33)
    for a in (-1,1):
        m.rod('Radio tower',[(10.47+a*3.8,-6.81,16.25),(10.47+a*.91,-6.81,35.95)],1.01,INK,2.22)
    m.rod('Lattice',[(6.67,-6.81,16.33),(13.55,-6.81,21.09),(8.21,-6.81,26.51),(11.99,-6.81,31.18),(9.56,-6.81,35.95)],1.01,INK)
    for t in (31.18,35.88):
        m.rod('Aerial',[(5.22,-6.81,t),(15.74,-6.81,t)],1.16,'#F59027',2.67)
    m.rod('Whip',[(10.47,-6.81,35.9),(10.47,-6.81,40.42)],.97,INK,1.86)
    m.ball('Beacon',(10.47,-6.81,40.53),1.32,RED,1.7)
    m.tube('Dish mount',(-5.63,-1.56,16.23),(-5.63,-1.56,22.26),4.09,Deep,1.81,STEEL,tip=2.55)
    reflector(m,(-5.63,-1.56,22.46),(-.36,.51,.88),10.52,3.44,11.55,True)
    return m


def watertower():
    m=city_model('water-tower',span=40.51)
    m.footprint=(0,0,22.86,22.86,0)
    steel='#83A7C4'
    def p(x,y,z):
        return (x*(8.98-z*.074),y*(8.98-z*.074),z)
    m.tube('Riser',(0,0,0),(0,0,26),1.84,Marine,2.05)
    for a,b in [(-1,-1),(-1,1),(1,-1),(1,1)]:
        m.tube('Concrete shoe',p(a,b,0),p(a,b,2.43),2.45,SLATE,1.97,STEEL)
        m.rod('Leg',[p(a,b,2),p(a,b,24.61)],1.69,steel,3.86)
    for a,b in [(1,-1),(-1,1)]:
        for j in (0,1):
            lo,hi=(3.08,19.7) if j==0 else (19.7,3.08)
            m.rod('Brace',[p(a,b,lo),p(1,1,hi)],.95,'#416784',1.96)
        m.rod('Girt',[p(a,b,12.24),p(1,1,12.24)],.99,steel,2.25)
    m.tube('Hopper',(0,0,19.53),(0,0,25.33),3.65,Marine,2.43,tip=13.19)
    m.tube('Tank',(0,0,25.22),(0,0,39.02),13.22,('#46D5FF','#1055C7'),2.47)
    m.tube('Band',(0,0,25.52),(0,0,27.47),13.3,ICE,0)
    m.tube('Upper drum',(0,0,27.43),(0,0,39.04),13.34,('#65E2FF','#0C66DC'),0)
    a=radians(m.az)
    def drop(u,h):
        t=a+u/13.48
        return (13.48*sin(t),13.48*cos(t),h)
    m.face('Water drop',[drop(u,32.94+z) for u,z in [(0,5.08),(3.22,.19),(3.64,-1.32),(3.21,-2.88),(1.79,-4.06),(0,-4.43),(-1.79,-4.06),(-3.21,-2.88),(-3.64,-1.32),(-3.22,.19)]],PAPER)
    m.tube('Eaves',(0,0,38.79),(0,0,40.23),14.13,Marine,2.43)
    m.tube('Roof',(0,0,40.14),(0,0,45.73),14.07,('#E1FCFF','#4CA9EB'),2.17,tip=1.36)
    m.tube('Vent',(0,0,45.49),(0,0,47.37),1.81,Iron,1.89,ICE)
    return m


def treatment():
    m=city_model('water-plant',span=40.84)
    plinth(m,40.67,34.74)
    machine(m,'Pump hall',-9.36,-9.03,2.14,19.34,13.76,10.64,Snow,2.14)
    front(m,'Windows',-9.36,-2.08,9.25,17.46,3.98,Marine)
    for x in (-13.37,-7.39):
        front(m,'Pillar',x,-2.01,9.29,.86,4.13,PAPER)
    slab(m,'Roof',-9.36,-9.03,13.71,20.21,14.46,1.57,TEAL,('#006060',),2.36)
    for x in (-14.36,-7.11):
        m.tube('Vent',(x,-9.43,13.76),(x,-9.43,15.77),2.43,Iron,1.66,STEEL)
    for y in (-11.81,-5.56):
        m.rod('Pipe',[(.39,y,9.05),(6.37,y,9.05),(6.37,y,3.21),(17.94,y,3.21)],1.97,'#1497C5',3.24)
    def basin(x,y,r,theta):
        m.tube('Clarifier',(x,y,2.15),(x,y,6.39),r,SteelBlue,2.13,ICE)
        ellipse(m,'Water',(x,y,6.47),Z,r-.98,('#5BFAFF','#0081CD'))
        ellipse(m,'Baffle',(x,y,6.55),Z,r*.58,('#0BA7C7',))
        ellipse(m,'Water',(x,y,6.61),Z,r*.49,SEA)
        dx,dy=cos(theta)*r,sin(theta)*r
        m.rod('Sweeper',[(x-dx,y-dy,6.82),(x+dx,y+dy,6.82)],1.17,WHITE,1.73)
        m.tube('Gearbox',(x,y,6.69),(x,y,8.32),1.66,Iron,1.24,GOLD)
    basin(12.51,-9.34,6.83,.44)
    basin(-9.8,7.56,9.24,-.4)
    basin(9.53,7.56,9.24,1.28)
    return m


def substation():
    m=city_model('substation',span=40.57)
    plinth(m,37.41,29.56)
    for x in (-15.24,15.24):
        for q in (-1,1):
            m.rod('Upright',[(x+q*2.52,-10.86,2.18),(x+q*1.25,-10.86,29.34)],1.24,'#758EAA',2.81)
        m.rod('Lattice',[(x+(-1)**j*(2.46-.24*j),-10.86,3.04+j*5.18) for j in range(6)],.92,INK,1.62)
    slab(m,'Gantry',0,-10.86,30.33,36.77,3.43,2.66,ALLOY,Iron,2.36)
    for x in (-9.51,0,9.51):
        m.tube('Suspension insulator',(x,-10.86,22.16),(x,-10.86,27.71),1.17,Deep,1.85)
        for z in (23.23,25.45):
            m.tube('Skirt',(x,-10.86,z),(x,-10.86,z+.91),1.83,TEAL,1.25)
        m.rod('Jumper',[(x,-10.86,22.22),(x,-5.63,18.41),(x,1.29,23.14)],.81,INK,1.67)
    machine(m,'Transformer',0,1.89,2.19,26.25,15.72,12.44,Gunmetal,2.51)
    for x in (-11.09,-8.92,-6.75,6.75,8.92,11.09):
        front(m,'Radiator',x,9.84,8.18,1.13,10.74,Iron)
    for y in (-4.08,-1.51,1.06,3.63,6.2,8.77):
        side(m,'Radiator',13.26,y,8.18,1.17,10.74,Iron)
    ledge(m,0,1.89,15.49,27.56,16.93,1.34)
    for x in (-9.51,0,9.51):
        m.tube('Bushing',(x,1.29,15.56),(x,1.29,23.21),1.27,Deep,1.63,Honey)
        for z in (16.52,18.75,20.98):
            m.tube('Fin',(x,1.29,z),(x,1.29,z+.97),2.16,Marine,1.14)
    front(m,'Caution plate',0,9.88,8.4,10.29,10.18,GOLD,.94)
    bolt=[(x,10.01,8.41+z) for x,z in [(.61,4.23),(-3.1,-.72),(-.55,-.72),(-1.44,-4.19),(3.31,1.04),(.61,1.04)]]
    m.mesh('Bolt',[[bolt[i] for i in group] for group in ((0,1,2,5),(5,2,3,4))],BLACK)
    m.paint(bolt,BLACK)
    return m


def plant():
    m=city_model('power-plant',span=40.61)
    plinth(m,37.48,31.46)
    # The cooling tower follows a curved radius profile, including the throat.
    x,y=-6.75,-3.37
    stations=[(2.23,11.66),(5.54,10.32),(10.04,8.73),(15.14,7.51),(20.72,6.91),(25.13,7.19),(30.19,8.24)]
    rings=[circle((x,y,h),Z,r,32) for h,r in stations]
    m.loft('Cooling tower',rings,STEEL,2.61,draw=False)
    def p(j,a):
        h,r=stations[j]
        t=radians(a)
        return (x+r*cos(t),y+r*sin(t),h)
    m.paint([p(i,135) for i in range(7)]+[p(6,-45)]+[p(i,-45) for i in range(5,-1,-1)]
            +[p(0,a) for a in (0,47,92)],('#F8F9EE','#6A829A'),2.37)
    m.paint([p(i,115) for i in range(7)]+[p(i,75) for i in range(6,-1,-1)],('#FFFFF5','#A3B6C4'))
    m.tube('Upper lip',(x,y,29.54),(x,y,31.08),8.59,SLATE,1.97,ALLOY)
    ellipse(m,'Throat',(x,y,31.21),Z,6.87,Deep)
    for dx,dy,h,r in [(0,0,33.64,2.74),(-2.07,-1.14,37.14,3.48),(1.22,-3.32,39.16,4.37),(-2.43,-6.12,41.24,4.14)]:
        m.ball('Steam',(x+dx,y+dy,h),(r*1.29,r,r*.94),ICE,1.64)
    for h,t,r,c in [(2.21,15.43,3.19,RED),(15.43,21.16,2.76,ICE),(21.16,26.89,2.58,RED),(26.89,32.62,2.4,ICE),(32.62,37.24,2.22,RED)]:
        m.tube('Flue',(10,-9.05,h),(10,-9.05,t),r,c,1.87,tip=r-(.43 if h==2.21 else .18))
    ellipse(m,'Stack interior',(10,-9.05,37.32),Z,1.53,Deep)
    machine(m,'Turbine hall',7.03,5.22,2.21,19.72,16.05,13.98,Indigo,2.45)
    for z in (6.54,12.14):
        side(m,'Window',16.97,5.21,z,13.81,3.22,GLASS)
        for yy in (.89,5.17,9.45):
            side(m,'Pier',17.02,yy,z,.71,3.31,ALLOY)
    slab(m,'Roof',7.04,5.22,16.79,20.79,17.23,1.28,STEEL,Iron,1.91)
    bolt=[(7+x,13.38,9.17+h) for x,h in [(1.04,6.39),(-5.08,-.88),(-.84,-.88),(-2.25,-6.26),(5.34,1.38),(.69,1.38)]]
    m.mesh('Power mark',[[bolt[i] for i in group] for group in ((0,1,2,5),(5,2,3,4))],GOLD)
    m.paint(bolt,GOLD,0,.93)
    return m


def datacenter():
    m=city_model('data-center',span=40.78)
    plinth(m,36,29.52)
    machine(m,'Data hall',0,-1.36,2.17,32.56,23.24,19.47,Navy,2.32)
    for y in (-9.36,-2.28,4.84):
        side(m,'Intake',16.37,y,11.81,5.11,14.42,Deep)
        for h in (6.51,9.98,13.45,16.92):
            side(m,'Louvre',16.44,y,h,4.93,.92,SteelBlue)
    for x in (-10.39,0,10.39):
        front(m,'Server bay',x,10.37,11.83,9.11,16.48,('#101F36','#051123'),1.16)
        for z in (6.31,9.93,13.55,17.17):
            front(m,'Chassis',x,10.45,z,7.93,2.64,Iron)
            front(m,'Indicator',x-2.11,10.53,z,1.93,1.13,('#49FFD3',) if z!=17.17 else ('#6CCBFF',))
    slab(m,'Blue trim',0,-1.36,21.83,33.33,23.94,1.34,BLUE,('#009AD6',),1.47)
    slab(m,'Roof',0,-1.36,23.21,34.36,24.68,1.38,SLATE,Deep,2.29)
    slab(m,'Chiller bank',0,-2.23,26.72,28.86,14.65,3.54,ICE,SteelBlue,1.78)
    for x in (-7.04,7.04):
        m.tube('Exhaust',(x,-2.23,26.79),(x,-2.23,27.61),5.61,Iron,1.53,Deep)
        ellipse(m,'Fan',(x,-2.23,27.72),Z,3.82,SLATE)
        ellipse(m,'Fan hub',(x,-2.23,27.83),Z,1.67,ICE)
    return m


def recycling():
    m=city_model('recycling',span=40.71)
    plinth(m,36,31.42)
    machine(m,'Sorting floor',0,-3.41,2.17,32.32,20.72,17.17,Aqua,2.29)
    for y in (-13.76,7.02):
        m.face('Gable',[(-16.17,y,19.26),(16.17,y,19.26),(0,y,29.44)],Aqua[1])
    gable(m,0,-3.44,18.74,35.09,22.94,11.53,(Mint,('#83E85B','#198354')),('#00634E',))
    m.rod('Rake',[(-17.51,8.07,18.78),(0,8.07,30.32),(17.51,8.07,18.78)],1.06,WHITE,1.89)
    for y in (-10.76,-5.62,-.48,4.66):
        m.rod('Roof seam',[(0,y,30.34),(17.51,y,18.79)],.56,'#16794E')
    for y in (-8.18,1.34):
        side(m,'Bay',16.22,y,9.14,7.85,13.65,Deep)
        side(m,'Door',16.31,y,12.82,7.09,5.34,SLATE)
    # Three chasing arrows on a circular fascia.
    m.tube('Sign',(0,7.13,15.68),(0,8.24,15.68),10.13,('#007556',),1.76,PAPER)
    for j in range(3):
        a=-j*2*pi/3
        def arrow(x,z):
            return (x*cos(a)-z*sin(a),8.36,15.68+x*sin(a)+z*cos(a))
        def radial(r,t):
            return arrow(r*cos(radians(t)),r*sin(radians(t)))
        outer=[radial(7.31,t) for t in (170,152,134,116,98)]
        inner=[radial(4.34,t) for t in (170,152,134,116,98)]
        head=[radial(8.94,98),radial(6.43,62),radial(2.52,98)]
        m.mesh('Recycling arrow',[[outer[k],outer[k+1],inner[k+1],inner[k]] for k in range(4)]+[head],('#008350',))
        m.paint(outer+head+inner[::-1],('#12A260','#006E4B'))
    for x,pal in [(-11.16,Azure),(0,Yellow),(11.16,Aqua)]:
        machine(m,'Bin',x,11.09,2.2,8.85,6.11,6.57,pal,1.67)
        slab(m,'Lid',x,11.09,9.28,9.53,6.72,1.12,pal[2],Deep,1.36)
        deck(m,'Slot',x,11.09,9.35,5.47,1.73,Deep)
    return m


def city_symbols(icon, model_directory=None):
    """Build the city icons and optionally export their GLBs and grid anchors."""
    sheet = Sheet(icon)
    lots = {}
    if model_directory is not None:
        folder = Path(model_directory)
        folder.mkdir(parents=True, exist_ok=True)
    for factory in (
        house, apartment, office, shop, hotel, park,
        hospital, firehouse, police, cityhall, school, command,
        watertower, treatment, substation, plant, datacenter, recycling,
    ):
        model = factory()
        model.render(sheet)
        if model_directory is not None:
            model.save(folder)
            lots[model.key] = lot_geometry(model)
    if model_directory is not None:
        (folder / "lots.json").write_text(json.dumps(lots, indent=2))
    return sheet.icons


def lot_geometry(model):
    """Return the base centre and footprint in fractions of the icon square."""
    def project(x, y):
        q = model.project((x, y, 0))
        return [round(.5 + (q[j] - model.origin[j]) * model.scale / 48, 7)
                for j in range(2)]

    x, y, width, length, _ = model.footprint
    corners = [project(x + i*width/2, y + j*length/2)
               for i, j in [(-1, -1), (1, -1), (1, 1), (-1, 1)]]
    return dict(anchor=project(x, y), corners=corners)
