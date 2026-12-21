"""Isometric airfield, transport, logistics and emergency response symbols."""

from math import cos, sin, radians, pi
from pathlib import Path

from field_symbols import Sheet, BLACK, PAPER, SILVER, ORANGE, ICE
from instruments import BLUE, STEEL, GOLD, RED, DARK, INK, WHITE, TEAL
from aerospace_symbols import Model, X, Y, Z, ALLOY, SLATE, CARBON, GLASS, JADE
from aerospace_symbols import add, mul, basis, circle, unit


# Side, front and top faces. The view looks down the positive X and Y axes.
Metal=(SLATE,SILVER,ALLOY)
Snow=(('#C6E1F1','#7F9CB4'),ALLOY,PAPER)
Navy=(('#314862','#1D2941'),SLATE,('#91ADC1','#4E677E'))
Aqua=(('#17BCA3','#006260'),JADE,('#ADFFDF','#24D7BC'))
Azure=(('#298BE9','#12378B'),BLUE,('#8EF2FF','#3996FC'))
Flame=(('#F54229','#A61928'),RED,('#FFB383','#F13529'))
Orange=(('#FF9022','#C9440E'),ORANGE,('#FFDF69','#FF8620'))
Yellow=(('#F9AD1A','#CE6505'),GOLD,('#FFF9AE','#FFD326'))
Olive=(('#789F68','#344F40'),('#9FB978','#587443'),('#D3E3A1','#89AD6A'))
WINDOW=('#2782B0','#0B2745')
TYRE=('#303F51','#101721')


def block(m,name,c,w,l,h,palette,edge=2.3,seam=1.06):
    m.box(name,c,(w/2,0,0),(0,l/2,0),(0,0,h/2),palette,edge,seam)


def rect(m,name,c,u,v,fill,edge=0,seam=0):
    m.face(name,[add(c,mul(u,i),mul(v,j)) for i,j in [(-1,-1),(1,-1),(1,1),(-1,1)]],fill,edge,seam)


def deck(m,name,x,y,z,w,l,fill):
    rect(m,name,(x,y,z),(w/2,0,0),(0,l/2,0),fill)


def front(m,name,x,y,z,w,h,fill,seam=0):
    rect(m,name,(x,y,z),(w/2,0,0),(0,0,h/2),fill,0,seam)


def side(m,name,x,y,z,w,h,fill,seam=0):
    rect(m,name,(x,y,z),(0,w/2,0),(0,0,h/2),fill,0,seam)


def ellipse(m,name,c,n,r,fill,edge=0,seam=0):
    m.mesh(name,[circle(c,n,r,32)],fill)
    m.ellipse(c,n,r,fill,edge,seam)


def frustum(m,name,z,h,bx,by,tx,ty,colors,edge=2.15,seam=1):
    def at(i,j,k):
        return (i*(tx if k else bx)/2,j*(ty if k else by)/2,z+h*k)
    b=[at(i,j,0) for i,j in [(-1,-1),(1,-1),(1,1),(-1,1)]]
    t=[at(i,j,1) for i,j in [(-1,-1),(1,-1),(1,1),(-1,1)]]
    m.loft(name,[b,t],colors[0],edge,draw=False)
    m.paint(b+t,BLACK,edge,0,True)
    for k,col in ((1,colors[0]),(2,colors[1])):
        f=[b[k],b[k+1],t[k+1],t[k]]
        m.paint(f,col,0,seam)
        m.parts[-1][1][k+3]=f
    # Give the glTF surfaces the same separate material assignments.
    _,faces,_=m.parts.pop()
    m.mesh(name,[faces[0],faces[2],faces[3]],colors[0])
    m.mesh(name,[faces[4]],colors[0])
    m.mesh(name,[faces[5]],colors[1])
    m.face(name+' lid',t,colors[2],0,seam)


def tower():
    m=Model('atc-tower',43)
    block(m,'Foundation',(0,0,1.3),16,16,2.6,Metal,2.6)
    frustum(m,'Lift shaft',2.6,19,12.4,12.4,8.7,8.7,Snow,2.5)
    for sign in (-1,1):
        m.rod('Concrete rib',[(4*sign,6.25,3),(3*sign,4.46,21)],1.03,'#7895AC')
    for z in (6,10.2,14.4,18.6):
        front(m,'Stairwell',0,6.3-(z-3)*.099,z,4.25,1.64,GLASS)
    frustum(m,'Red gallery',21.6,3.8,10.2,10.2,18.7,18.7,Flame,2.3)
    block(m,'Catwalk',(0,0,26.25),21,21,1.72,Navy,2.2,.6)
    frustum(m,'Control room',27.1,7.4,15.3,15.3,20.75,20.75,
            (('#238AC8','#0E365F'),('#6BF9FC','#1477B4'),ALLOY),2.5)
    for a in (-.95,-.33,.33,.95):
        for i in range(2):
            low=(7.72*a,7.73) if i else (7.73,7.72*a)
            high=(10.4*a,10.48) if i else (10.48,10.4*a)
            m.rod('Mullion',[(*low,27.1),(*high,34.52)],.86,INK)
    block(m,'Roof rim',(0,0,35.33),22.7,22.7,1.75,Metal,2.35,.84)
    m.tube('Equipment base',(0,0,36),(0,0,37.6),3.88,SLATE,1.3,STEEL)
    m.rod('Aerial',[(0,0,37.52),(0,0,44.9)],1.3,INK)
    m.ball('Beacon',(0,0,44.9),1.85,RED,1.85)
    m.rod('Whip',[(5.8,-4.81,36.27),(5.8,-4.81,42.55)],.86,INK)
    return m


def hangar():
    m=Model('hangar')
    block(m,'Apron',(0,2,.84),31.2,27,1.68,Metal)
    # Extruded segmental arch with a deep portal and corrugated roof.
    def arch(y,r=14.55,z=10.7,ht=10.4):
        return [(r*cos(i*pi/14),y,z+ht*sin(i*pi/14)) for i in range(15)]
    def end(y):
        return [(-14.55,y,1.65),(14.55,y,1.65)]+arch(y)
    m.loft('Barrel roof',[end(-11.4),end(11.4)],Azure[0],2.52)
    m.face('Gable',end(11.43),ALLOY,0,1.58)
    for y in (-8,-3,2,7):
        m.rod('Roof rib',[(14.65,y,2.44)]+arch(y,14.65,10.72,10.42)[:11],.55,'#82CCFC')
    m.rod('Portal trim',arch(11.55),1.57,'#3066AD')
    side(m,'Wall skirt',14.64,0,3.01,22.72,1.55,SLATE)
    front(m,'Hangar opening',0,11.55,8.0,24.6,12.6,CARBON,1.22)
    for s in (-1,1):
        front(m,'Sliding leaf',s*9.75,11.65,8,4.87,12.15,SILVER)
        front(m,'Glazing',s*9.75,11.73,10.26,3.9,2,GLASS)
    for x in (-5,5):
        deck(m,'Guide line',x,13.49,1.72,.88,3.87,GOLD)
    # A light aircraft noses out of the open bay.
    for s in (-1,1):
        m.rod('Landing gear',[(s*1.5,14.6,6.4),(s*2.6,14.78,3.01)],.75,INK)
        m.ball('Wheel',(s*2.6,14.78,2.98),1.02,BLACK,.46)
    m.plate('Wing',[(-7.83,12.25,6.57),(7.83,12.25,6.57),(7.83,14.18,6.51),
                   (0,15.41,6.45),(-7.83,14.18,6.51)],(0,0,-.35),PAPER,SILVER,1.27,.7)
    m.ball('Airframe',(0,14.67,6.67),(2.03,3.91,1.94),ICE,1.54)
    m.ball('Cockpit',(0,14.21,8.17),(1.65,1.88,1.17),GLASS,1.01)
    m.ball('Spinner',(0,18.37,6.57),.86,GOLD,1.12)
    return m


def runway():
    m=Model('runway',42)
    block(m,'Grass verge',(0,0,.69),22,43,1.38,(('#297458','#126556'),TEAL,('#B8EA77','#47AD58')),2.28)
    block(m,'Runway',(0,0,1.66),17,42.25,.63,(SLATE,SLATE,('#516579','#263444')),1.2,.41)
    for s in (-1,1):
        deck(m,'White edge',7.65*s,0,2.04,.68,40,PAPER)
        for x in (1.61,3.65,5.69):
            deck(m,'Threshold',x*s,16.55*s,2.04,1.14,5.9,PAPER)
            deck(m,'Threshold',x*s,-16.55*s,2.04,1.14,5.9,PAPER)
        for y in (-9,9):
            deck(m,'Aiming point',4.6*s,y,2.04,2.1,4.61,PAPER)
        for y in (-16,-7,2,11,19):
            m.ball('Edge light',(9.5*s,y,1.85),.73,GOLD,.76)
    for y in (-10,-5,0,5,10):
        deck(m,'Centreline',0,y,2.05,.92,2.81,PAPER)
    return m


def helipad():
    m=Model('helipad')
    m.tube('Concrete drum',(0,0,0),(0,0,4.86),19.75,SLATE,2.42)
    m.ellipse((0,0,.02),Z,19.75,SLATE,2.27)
    ellipse(m,'Outer band',(0,0,4.9),Z,19.75,STEEL,1.9,1.27)
    ellipse(m,'Landing surface',(0,0,4.96),Z,17.86,('#36C69B','#056F68'))
    ellipse(m,'Circle',(0,0,5.03),Z,15.56,GOLD)
    ellipse(m,'Green field',(0,0,5.09),Z,13.85,('#27AF89','#00665E'))
    for s in (-1,1):
        deck(m,'H upright',5.44*s,0,5.16,4.08,18.7,PAPER)
    deck(m,'H crossbar',0,0,5.16,7.12,3.9,PAPER)
    for x,y in [(18.24,0),(-18.24,0),(0,18.24),(0,-18.24)]:
        m.tube('Perimeter lamp',(x,y,4.94),(x,y,6.17),1.22,ORANGE,1.34,GOLD)
    return m


def truck_base(name,front_y,rear_y,axles,width=15,r=3.54,az=46):
    m=Model(name,az,span=41.3)
    m.hw=width/2
    m.r=r
    m.axles=axles
    m.front=front_y
    m.rear=rear_y
    for y in axles:
        m.paint(circle((-m.hw+.31,y,r),X,r,16),TYRE,1.87)
    m.box('Chassis',(0,(front_y+rear_y)/2,r+.8),(m.hw-1,0,0),(0,(front_y-rear_y)/2,0),(0,0,1.28),
          (CARBON,CARBON,CARBON),1.8,0)
    return m


def wheels(m):
    # Keep every axle on the same track. Both sides of the truck get the
    # same wells. Only the near side needs extra detail in the icon.
    r=m.r
    rear_x,rear_paint={
        'cargo-truck':(7.745,Olive[0]), 'semi-trailer':(7.825,SLATE),
        'fuel-tanker':(7.825,Orange[0]), 'utility-4x4':(6.96,Yellow[0]),
        'rescue-4x4':(6.96,Orange[0]), 'ambulance':(7.875,Snow[0]),
        'fire-engine':(7.85,Flame[0]), 'mobile-cmd':(7.425,Azure[0]),
    }[m.key]
    x=max(rear_x,m.hw)+.09
    lip=x+.42
    groups=[]
    for y in m.axles:
        if not groups or y-groups[-1][-1]>2.5*r:
            groups.append([])
        groups[-1].append(y)

    for group in groups:
        lo,hi=group[0],group[-1]
        front_well=hi==m.axles[-1]
        paint=m.cab_paint if front_well else rear_paint
        sidewall=m.hw if front_well else rear_x
        def arch(offset):
            # Continuous eyebrow across adjacent axles.
            a=[radians(i) for i in (0,24,46,67,90)]
            left=[(lo-r*(1.085+offset)*cos(t),r*(.99+(.865+offset)*sin(t))) for t in a]
            right=[(hi+r*(1.085+offset)*cos(t),r*(.99+(.865+offset)*sin(t))) for t in a[::-1]]
            return left+right[1 if lo==hi else 0:]
        inner,outer=arch(0),arch(.155)
        for s in (-1,1):
            def strip(name,at,first,bt,second,material):
                m.mesh(name,[[(s*at,*first[i]),(s*at,*first[i+1]),
                              (s*bt,*second[i+1]),(s*bt,*second[i])]
                             for i in range(len(first)-1)],material)
            strip('Fender return',sidewall-.14,outer,lip,outer,paint)
            strip('Body lip',lip,outer,lip,inner,paint)
            strip('Well shadow',lip,inner,sidewall-.92,inner,BLACK)
            m.mesh('Arch liner',[[(s*(x-.04),y,h) for y,h in inner]],BLACK)
        for y in group:
            # A recessed tyre with its crown covered by the upper sill.
            section=[(y+r*cos(radians(t)),r+r*sin(radians(t))) for t in range(132,409,12)]
            for s in (-1,1):
                m.loft('Tyre',[[(s*plane,t,z) for t,z in section] for plane in (x-2.24,x)],
                       TYRE,draw=False)
                m.mesh('Wheel rim',[circle((s*(x+.05),y,r),X,r*.579)],STEEL)
                m.mesh('Wheel hub',[circle((s*(x+.1),y,r),X,r*.269)],SLATE)
            tread=[(x-1.62,y+r*cos(radians(a)),r+r*sin(radians(a))) for a in range(-90,1,15)]
            m.paint([(x,t,z) for t,z in section]+tread,TYRE,1.85,0,True)
            m.ellipse((x+.05,y,r),X,r*.579,STEEL)
            m.ellipse((x+.1,y,r),X,r*.269,SLATE)
        m.layers.append(('line',[(lip,y,z) for y,z in inner],INK,0,1.12))
        m.layers.append(('line',[(lip,y,z) for y,z in outer],paint[0],0,.69))
    return m


def cab(m,back,palette,high=16.8,bonnet=0,split=False):
    m.cab_paint=palette[0]
    h=m.hw
    f=m.front
    z=m.r+1.34
    c=f-bonnet
    slope=2.46 if bonnet else 1.61
    shoulder=high-6.31
    profile=[(back,z),(f,z),(f,shoulder-.4),(c,shoulder),(c-slope,high),(back,high)]
    def ring(x):
        return [(x,y,a) for y,a in profile]
    m.loft('Cab frame',[ring(-h),ring(h)],palette[0],2.64)
    if bonnet:
        # Follow the re-entrant step at the windshield instead of bridging it.
        m.layers.pop()
        m.paint([(-h,back,z),(h,back,z),(h,back,high),(-h,back,high),
                 (-h,c-slope,high),(-h,c,shoulder),(-h,f,shoulder-.4),
                 (-h,f,z),(h,f,z)],palette[0],2.64)
    m.paint(ring(h),palette[0],2.64 if bonnet else 0,1.42)
    m.paint([(-h,f,z),(h,f,z),(h,f,shoulder-.4),(-h,f,shoulder-.4)],palette[1],2.5)
    m.mesh('Nose paint',[[(-h,f+.026,z),(h,f+.026,z),(h,f+.026,shoulder-.4),(-h,f+.026,shoulder-.4)]],palette[1])
    if bonnet:
        rect(m,'Hood',(0,(c+f)/2,shoulder-.16),(h,0,0),(0,bonnet/2,-.2),palette[2],0,1.13)
    def wind(x,t):
        return (x,c-slope*t+.05,shoulder+6.31*t)
    m.paint([wind(-h,0),wind(h,0),wind(h,1),wind(-h,1)],palette[1],1.76)
    m.face('Windshield',[wind(-h+.94,.07),wind(h-.94,.07),wind(h-.94,.91),wind(-h+.94,.91)],WINDOW,0,1.12)
    m.rod('Glass highlight',[wind(-h+1.51,.78),wind(-h+4.82,.78)],.59,'#83DDF5')
    if split:
        m.rod('Glass divider',[wind(0,.07),wind(0,.91)],.79,INK)
    pts=[(h+.06,c-.91,shoulder+.54),(h+.06,c-slope-.74,high-.65),
         (h+.06,back+.88,high-.65),(h+.06,back+.88,shoulder+.54)]
    m.face('Driver window',pts,GLASS,0,1.08)
    if c-back>11:
        m.rod('Door post',[(h+.1,back+5.23,shoulder+.54),(h+.1,back+5.23,high-.64)],.84,INK)
    side(m,'Door handle',h+.07,back+2.08,shoulder-.94,1.78,.54,BLACK)
    deck(m,'Roof',0,(back+c-slope)/2,high+.05,h*2,c-slope-back,palette[2])
    front(m,'Grille',0,f+.12,shoulder-2.74,6.42,2.93,CARBON)
    front(m,'Grille bar',0,f+.16,shoulder-2.7,5.25,.57,SILVER)
    for s in (-1,1):
        front(m,'Headlamp',s*(h-2.01),f+.14,shoulder-2.57,2.68,1.93,('#FFFDE5','#FFCE5A'),.55)
    m.bar('Bumper',(-h,f+.16,z+.07),(h,f+.16,z+.07),.91,SILVER,1.35,.76)


def lightbar(m,y,z):
    m.bar('Lightbar rail',(-5.63,y,z+.69),(5.63,y,z+.69),1.13,CARBON,1.34)
    for s,col in [(-1,BLUE),(1,RED)]:
        m.bar('Strobe',(s*.3,y,z+1.21),(s*5.66,y,z+1.21),1.19,col,1.16)
        m.rod('Lens glint',[(s*1.51,y,z+2.33),(s*4.47,y,z+2.33)],.5,WHITE)


def cargo_truck():
    m=truck_base('cargo-truck',16.4,-17.4,[-12.65,-5.11,11.65],r=3.44)
    h=m.hw
    # Three-axle cargo carrier with a bowed canvas tilt.
    block(m,'Bed',(0,-6.7,7.47),15.49,21.4,4.6,Olive,2.35,.83)
    def hoop(y):
        return [(-7.55,y,9.4),(7.55,y,9.4),(7.55,y,15.38),(5.56,y,17.5),
                (0,y,18.11),(-5.56,y,17.5),(-7.55,y,15.38)]
    m.loft('Canvas',[hoop(-17.23),hoop(3.79)],Olive[0],2.36)
    m.paint(hoop(3.79),Olive[1],0,1.05)
    for a,b,col in [(2,3,Olive[1]),(3,4,Olive[2]),(4,5,Olive[2]),(5,6,Olive[1])]:
        m.paint([hoop(y)[i] for i,y in [(a,-17.23),(a,3.79),(b,3.79),(b,-17.23)]],col)
    for y in (-14.11,-7.12,-.13):
        m.rod('Canvas strap',hoop(y)[1:7],.8,'#365444')
    side(m,'Rail',7.84,-6.7,9.34,21.14,.83,BLACK)
    cab(m,4.5,Olive,16.52,3.5,True)
    return wheels(m)


def semi():
    m=truck_base('semi-trailer',23.16,-24.4,[-20.55,-13.83,5.6,18.92],width=14.8,r=3.09,az=47)
    block(m,'Trailer',(0,-8.87,13.69),15.65,31.16,15.31,Snow,2.77,1.18)
    for y in (-23.44,5.62):
        side(m,'Trailer trim',7.91,y,13.72,1.06,14.88,SLATE)
    side(m,'Reflector strip',7.95,-8.96,7.8,28.4,1.34,RED)
    for y in (-19.5,-9.31,1.5):
        side(m,'Reflector',8,y,7.8,3,1.34,PAPER)
    cab(m,9.04,Flame,17.66,4.16)
    m.tube('Exhaust',(7.01,8.03,6.82),(7.01,8.03,20.02),.86,STEEL,1.4,DARK)
    m.bar('Step',(7.42,8.85,5.93),(7.42,14.8,5.93),1.27,STEEL,1.4)
    return wheels(m)


def tanker():
    m=truck_base('fuel-tanker',17.42,-18.7,[-14.85,-7.2,12.85])
    # Cylindrical tank with a pair of saddles, a walkway and filler caps.
    block(m,'Tanker bed',(0,-7.24,6.08),15.65,22.91,2,Orange,1.96,.58)
    m.tube('Tank',(0,-18.13,12.96),(0,3.86,12.96),7.24,('#F0FEFF','#7C97AD'),2.43,ALLOY)
    for y in (-15.21,-.55):
        m.tube('Tank band',(0,y,12.96),(0,y+1.55,12.96),7.32,ORANGE,0,draw=False)
        def rim(t):
            return [(7.3*cos(a),t,12.96+7.3*sin(a)) for a in (radians(-45+i*180/7) for i in range(8))]
        m.paint(rim(y)+rim(y+1.55)[::-1],ORANGE)
    m.rod('Walkway',[(2.4,-17.49,19.94),(2.4,2.98,19.94)],.81,'#596F83')
    for y in (-11.88,-4.16):
        m.tube('Filler',(0,y,20.09),(0,y,21.28),1.9,SLATE,1.21,STEEL)
    cab(m,5.37,Orange,16.74)
    return wheels(m)


def utility(rescue=False):
    m=truck_base('rescue-4x4' if rescue else 'utility-4x4',13.85,-13.62,[-8.1,8.76],
                 width=13.92,r=3.9,az=43)
    m.span=39.9 if rescue else 40.5
    palette=Orange if rescue else Yellow
    if rescue:
        cab(m,-13.62,palette,16.89,6.36,True)
        side(m,'Rear divider',7.06,-3.92,13.75,1.08,5.14,BLACK)
        side(m,'Reflective belt',7.05,-3.1,9.34,20.53,1.3,PAPER)
        for y in (-3.72,-1.32,1.08):
            m.face('Safety chevron',[(7.12,y,7.4),(7.12,y+1.35,7.4),(7.12,y+2.33,10.27),(7.12,y+.98,10.27)],GOLD)
        block(m,'Recovery rack',(0,-7.01,17.63),12.1,10.52,1.45,Navy,1.54,.52)
        for x in (-4.2,-1.4,1.4,4.2):
            m.rod('Rack slat',[(x,-11.61,18.52),(x,-2.61,18.52)],.71,'#CADDEA')
        lightbar(m,2.57,17.21)
        m.bar('Front winch',(-2.79,14.55,6.56),(2.79,14.55,6.56),.81,CARBON,1.12)
    else:
        block(m,'Pickup bed',(0,-8.92,7.32),13.91,9.4,5.09,palette,2.21,.68)
        deck(m,'Bed liner',0,-8.92,9.93,11.47,7.35,CARBON)
        for y in (-10.71,-8.78,-6.85):
            deck(m,'Liner rib',0,y,10.01,9.25,.49,SLATE)
        m.rod('Roll bar',[(-5.11,-5.61,9.7),(-5.11,-5.61,14.2),(5.11,-5.61,14.2),(5.11,-5.61,9.7)],1.3,INK)
        cab(m,-4.22,palette,16.14,5.9)
    return wheels(m)


def ambulance():
    m=truck_base('ambulance',15.83,-15.6,[-9.86,10.93],width=14.44,r=3.34)
    block(m,'Treatment module',(0,-5.66,12.24),15.75,19.95,15.37,Snow,2.43,1.26)
    side(m,'Medical stripe',7.95,-5.66,8.21,19.89,1.94,ORANGE)
    side(m,'Medical cross',7.99,-5.66,14.23,8.25,2.99,('#009878',))
    side(m,'Medical cross',8,-5.66,14.23,2.99,8.25,('#009878',))
    for x,y in ((8.45,3.13),(3.13,8.45)):
        deck(m,'Roof cross',0,-5.66,19.99,x,y,('#00A989',))
    for y in (-14.28,2.96):
        side(m,'Corner light',7.97,y,18.03,1.52,1.52,RED)
    cab(m,4.71,Snow,15.55,3.78)
    side(m,'Door stripe',7.33,9.45,7.81,9.11,1.48,ORANGE)
    lightbar(m,6.85,15.65)
    return wheels(m)


def fire_engine():
    m=truck_base('fire-engine',17.44,-17.79,[-11.89,12.14],r=3.64)
    block(m,'Apparatus body',(0,-5.95,10.61),15.7,23.72,11.3,Flame,2.65,0)
    for y in (-13.24,-5.98,1.31):
        side(m,'Equipment locker',7.93,y,11.99,6.35,6.71,STEEL,1.06)
        side(m,'Latch',7.99,y,10.29,2.7,.82,BLACK)
    m.bar('Hose bed',(-4.63,-16.14,17.63),(-4.63,5,17.63),1.38,GOLD,1.63)
    cab(m,6.25,Flame,17.27,split=True)
    lightbar(m,11.24,17.36)
    for x in (-.95,5.45):
        m.bar('Ladder beam',(x,-17.31,18.68),(x,6.22,18.68),.8,ALLOY,1.65,0)
    for y in (-14.9,-10.38,-5.86,-1.34,3.18):
        m.rod('Rung',[(-.95,y,18.73),(5.45,y,18.73)],1.15,'#EDF6FF',2.17)
    return wheels(m)


def command():
    m=truck_base('mobile-cmd',16.61,-16.32,[-11.44,11.7],width=14,r=3.23)
    block(m,'Command body',(0,-5.64,11.29),14.85,21.21,13.71,Azure,2.41)
    side(m,'Belt stripe',7.52,-5.64,8.34,21.11,1.51,ICE)
    for y in (-12.23,-6.03,.14):
        side(m,'Office window',7.52,y,13.78,4.94,3.83,WINDOW,1.13)
    cab(m,5.54,Azure,15.51)
    lightbar(m,9.06,15.58)
    m.tube('Antenna base',(0,-5.49,18.12),(0,-5.49,21.24),3.35,DARK,1.88)
    n=unit((-.46,.46,.83))
    u,v=basis(n)
    pivot=(0,-5.49,21.32)
    def at(t,x=0,y=0):
        return add(pivot,mul(n,t),mul(u,x),mul(v,y))
    m.loft('Roof dish',[circle(at(0),n,1.8),circle(at(1.6),n,4.78),circle(at(3.36),n,6.85)],SLATE,2.19,1.12)
    m.ellipse(at(3.36),n,6.85,PAPER,1.65)
    m.ellipse(at(3.36),n,5.46,SILVER)
    m.rod('Feed',[at(0),at(9)],1.06,INK)
    m.ball('Feed tip',at(9),1.33,GOLD,1.32)
    m.rod('Whip',[(5,-14,18.18),(5,-14,27.5)],.78,INK)
    return wheels(m)


def warehouse():
    m=Model('warehouse')
    block(m,'Loading dock',(0,.87,1.32),29.55,27.5,2.64,Metal,2.21,.91)
    block(m,'Walls',(0,-1.21,9.14),27,23.1,13.7,Snow,2.26,1.12)
    # Pitched gable roof, with the ridge parallel to the loading aisles.
    m.loft('Gable',[[(-13.51,y,15.87),(0,y,22.63),(13.51,y,15.87)] for y in (-12.76,10.38)],
           ALLOY,1.57)
    for s in (-1,1):
        m.plate('Roof sheet',[(0,-13.8,23),(s*14.9,-13.8,15.68),
                (s*14.9,11.35,15.68),(0,11.35,23)],(0,0,-1.1),Flame[2] if s<0 else RED,Flame[0],2.18,1.02)
        for y in (-9.7,-3.9,1.91,7.7):
            m.rod('Standing seam',[(s*.48,y,22.91),(s*14.55,y,15.98)],.49,'#B9282E')
    for x in (-6.21,6.21):
        front(m,'Bay frame',x,10.44,7.45,10.45,9.68,CARBON,.86)
        front(m,'Roll-up door',x,10.5,8.32,8.65,6.32,SILVER)
        for z in (7.23,9.17):
            front(m,'Slats',x,10.57,z,8.58,.38,SLATE)
        for dx in (-4.88,4.88):
            m.tube('Bollard',(x+dx,11.24,2.69),(x+dx,11.24,6.26),.61,GOLD,.87)
    for y in (-9.16,-3.86,1.44,6.74):
        side(m,'Clerestory',13.56,y,11.13,3.91,3.48,GLASS,.83)
    block(m,'Waiting pallet',(7.03,13.43,4.95),5.72,4.56,4.61,Yellow,1.52,.87)
    deck(m,'Tape',7.03,13.43,7.31,1.2,4.55,('#FFF6CF',))
    front(m,'Tape',7.03,15.76,4.96,1.2,4.59,('#FFF6CF',))
    return m


def freight():
    m=Model('freight-box',47)
    block(m,'Intermodal container',(0,0,8.85),16.85,32,17.7,Aqua,2.66,1.24)
    for y in range(-13,14,3):
        side(m,'Corrugated wall',8.49,y,8.85,1.06,14.66,('#087570','#005457'))
        side(m,'Pressed rib',8.52,y+.61,8.85,.38,14.66,('#62DDC7',))
    for y in range(-13,14,4):
        deck(m,'Roof panel',0,y,17.77,13.8,1.17,('#39BEA2',))
    for s in (-1,1):
        front(m,'Cargo door',s*3.94,16.09,8.78,7.66,15.92,('#42D4B9','#00746E'),1.08)
        for z in (4.17,8.85,13.52):
            front(m,'Pressed panel',s*3.94,16.17,z,6.25,2.63,('#03756C',))
        for dx in (-1.99,1.99):
            x=s*3.91+dx
            m.rod('Locking bar',[(x,16.43,1.26),(x,16.43,16.36)],.77,'#D5EAF3',1.42)
        front(m,'Handle',s*3.95,16.99,6.27,4.21,.82,BLACK)
        for y in (-15.16,15.16):
            deck(m,'Corner casting',s*7.45,y,17.82,1.79,1.69,GOLD)
    return m


def pallet():
    m=Model('pallet')
    for x in (-10.2,0,10.2):
        block(m,'Stringer',(x,0,1.61),3.55,22.37,3.22,Orange,1.83,0)
    block(m,'Deck',(0,0,4.02),25.15,22.5,1.71,Yellow,1.82,.8)
    # One strapped load with visible carton seams on all three faces.
    kraft=(('#F9AC51','#B76528'),('#FFD589','#E99941'),('#FFE7AD','#F5BC67'))
    block(m,'Cartons',(0,0,12.37),22.62,20.65,15.07,kraft,2.2,1.26)
    for x in (-3.77,3.77):
        front(m,'Carton seam',x,10.41,12.37,.52,15.01,('#995224',))
        deck(m,'Carton seam',x,0,19.94,.47,20.62,('#B07032',))
    side(m,'Seam',11.37,0,12.37,.55,15.02,('#955325',))
    deck(m,'Seam',0,0,19.98,22.56,.51,('#B07032',))
    front(m,'Layer',0,10.43,12.44,22.56,.62,('#9B5827',))
    side(m,'Layer',11.4,0,12.44,20.62,.62,('#884727',))
    for x in (-7.39,7.39):
        front(m,'Banding',x,10.48,12.37,1.59,15.04,('#006C79',))
        deck(m,'Banding',x,0,20.06,1.59,20.7,('#008F98',))
    side(m,'Shipping label',11.46,5.12,16.36,6.51,4.82,PAPER)
    for y in (3.22,4.42,5.91,6.94):
        side(m,'Label mark',11.51,y,16.31,.43,2.86,BLACK)
    return m


def crane():
    m=Model('cargo-crane',57,span=40.65)
    block(m,'Wharf pedestal',(0,-4,1.45),12.4,12.4,2.9,Metal,2.46)
    m.tube('Turntable',(0,-4,2.95),(0,-4,5.61),5.54,SLATE,2.12,STEEL)
    block(m,'Tower',(0,-4,15.31),6.17,6.55,20.51,Yellow,2.26,.68)
    side(m,'Open girder',3.16,-4,15.4,4.19,17.72,CARBON)
    m.rod('Crossbeam',[(3.23,-4+(-1)**i*2.12,6.89+4.24*i) for i in range(5)],1.02,'#FFB729')
    m.plate('Counterweight',[(-4,-16,29),(4,-16,29),(4,-10,29),(-4,-10,29)],(0,0,-7),STEEL,SLATE,2)
    m.rod('Tower head',[(0,-7,29),(0,-4,39),(0,-1,29)],1.52,'#FFAE1C',2.96)
    m.rod('Stay cable',[(0,-14.6,28.7),(0,-4,39),(0,20.68,29)],.96,INK)
    block(m,'Jib',(0,4.05,27.89),4.34,40.2,3.32,Yellow,2.44,1.04)
    side(m,'Boom recess',2.24,4.04,27.78,37.21,1.7,('#BA5709',))
    block(m,'Cabin',(0,2.06,22.42),8.64,6.82,7.52,Orange,1.88,.7)
    front(m,'Glass',0,5.54,23.19,7.27,4.3,GLASS,.78)
    side(m,'Glass',4.38,2.09,23.19,5.4,4.3,GLASS,.78)
    for y in (17.65,22.14):
        m.rod('Hoist cable',[(0,y,26.51),(0,y,16.32)],.79,INK)
    block(m,'Spreader',(0,19.9,15.95),7,7.42,1.46,Navy,1.36,0)
    block(m,'Freight',(0,19.9,11.29),9.14,12.48,7.96,Azure,2.23,.95)
    for y in (15.62,17.78,19.92,22.06,24.22):
        side(m,'Rib',4.63,y,11.28,.69,5.94,('#164995',))
    return m

def ground_symbols(icon, model_directory=None):
    """Build the ground operations icons, optionally exporting their GLB models."""
    sheet = Sheet(icon)
    if model_directory is not None:
        folder = Path(model_directory)
        folder.mkdir(parents=True, exist_ok=True)
    for factory in (
        tower, hangar, runway, helipad,
        cargo_truck, semi, tanker, utility,
        warehouse, freight, pallet, crane,
        ambulance, fire_engine, lambda: utility(rescue=True), command,
    ):
        model = factory()
        model.render(sheet)
        if model_directory is not None:
            model.save(folder)
    return sheet.icons
