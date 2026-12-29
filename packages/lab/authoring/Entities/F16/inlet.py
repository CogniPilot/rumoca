"""Loft a continuous rounded chin inlet, fairing and swept inner duct."""
from math import cos, pi, sin

from airframe_mesh import blend_sections, material, mesh, panel, rod
from gear_bays import MAINS, NOSE


def curve(a, b, c, d, steps):
    for i in range(steps):
        t = i/steps
        s = 1-t
        yield tuple(s**3*p+3*s*s*t*q+3*s*t*t*r+t**3*u for p,q,r,u in zip(a,b,c,d))


def ring(width, top, bottom):
    height = top-bottom
    return width, top-.34*height, width*.49, bottom+.105*height, top, bottom


def frame(section, fairing):
    width, corner, inner, sill, top, keel = section
    shoulder = (width,corner)
    rim = (inner,sill)
    # A broad, almost flat splitter over a rounded lower lip.
    dip = .020*max(0,min(1,(-top-.22)/.24))
    # The outer shoulder becomes tangent to the fuselage under the wing
    # roots. Only the projecting lip has a distinct flat upper shelf.
    knuckle = (.929*width,top-.032)
    points = [*curve((0,top-dip),(.81*width,top-dip),(.845*width,top+.014),knuckle,9),
              *curve(knuckle,(.982*width,top-.066),(width,corner+.08),shoulder,7)]
    radius = curve((0,top),(.91*width,top),(width,top-.08),shoulder,16)
    for (y,z),(v,w) in zip(points,radius,strict=True):
        yield y+(v-y)*fairing,z+(w-z)*fairing
    # Continue the skin across the apertures. These exact samples become
    # the moving doors, so the closed panels have the same compound curve.
    tangent = min(.59*(corner-sill),.32*(width-inner)*2*(sill-keel)/inner)
    yield from curve(shoulder,(width,corner+.50*(sill-corner)),
                     (inner+.32*(width-inner),sill+tangent),rim,10)
    yield from curve(rim,(.68*inner,keel),(.35*inner,keel),(0,keel),6)
    yield (0,keel)


def skin_sections():
    shell = [(-2.40,*ring(.37,-.40,-.805)),(-1.71,*ring(.75,-.31,-.99)),
             (-1.11,*ring(.883,-.10,-1.088))]
    for x,inner,sill,width,corner in MAINS:
        shell.append((x,width,corner,inner,sill,-.012,sill-.024))
    for (x,inner,sill),(width,corner,top) in zip(
            NOSE, [(.969,-.789,-.024),(.956,-.762,-.033),(.777,-.702,-.36),(.762,-.702,-.422)],strict=True):
        shell.append((x,width,corner,inner,sill,top,sill-.026))
    shell.extend([(3.436,*ring(.759,-.423,-1.168)), (3.65,*ring(.754,-.426,-1.166)),
                  (3.92,*ring(.753,-.432,-1.159))])
    for x,*section in blend_sections(shell,9):
        main = MAINS[0][0] <= x <= MAINS[-1][0]
        nose = NOSE[0][0] <= x <= NOSE[-1][0]
        yield x,section,0,main,nose


def duct_sections(fan):
    # Round the leading edge back onto the liner with a tangent half-circle.
    for i in range(1,11):
        a = i*pi/10
        inset = .018*(1-cos(a))
        yield 3.92+.025*sin(a),ring(.753-inset,-.432-inset,-1.159+inset),1,False,False
    # The upper wall rises inside the fuselage. Leave space below the
    # throat for the folded tire and steering carriage.
    x,_,z = fan
    duct = [(0,.717,-.468,-1.123),(.15,.711,-.468,-1.099),(.37,.691,-.468,-1.009),
            (.63,.645,-.463,-.877),(.91,.59,-.424,-.771),(1.24,.527,-.286,-.724),
            (1.70,.409,-.131,-.705),(2.22,.324,z+.309,z-.309),
            (3.92-x+.063,.307,z+.307,z-.307)]
    for distance,width,top,bottom in list(blend_sections(duct,6))[1:]:
        yield 3.92-distance,ring(width,top,bottom),2,False,False


def liner(mesh_data, vertices):
    """Fade lacquered ivory into the recessed compressor shadow."""
    ivory = material("Intake ivory",(.76,.715,.60),.035,.235)
    mesh_data.materials.append(ivory)
    fade = mesh_data.color_attributes.new(name="Duct shade", type="FLOAT_COLOR",domain="POINT")
    for i,(x,y,z) in enumerate(vertices):
        s = max(0,min(1,(x-1.545)/2.385))
        shade = .022+.79*s**3*min(1,.74-(z+.78)*.58)
        fade.data[i].color = (*([shade]*3),1)
    mesh_data.color_attributes.active_color = fade
    return ivory


def intake(body, skin, edge, dark, fan):
    points, faces, zones = [], [], []
    last_main = last_nose = False
    fore, mains = [], []
    for x,section,zone,main,nose in [*skin_sections(),*duct_sections(fan)]:
        fairing = min(1,max(0,(3.23-x)/.66))*min(1,max(0,x+1.55)) if zone==0 else 0
        half = list(frame(section,fairing))
        if main:
            mains.append([(x,y,z) for y,z in half[16:27]])
        if nose:
            fore.append([(x,y,z) for y,z in half[26:]]+
                        [(x,-y,z) for y,z in half[-2:25:-1]])
        if zone == 2 and x < 2.94:
            t = min(1,(2.94-x)/1.24)
            t = t*t*(3-2*t)
            for i,(y,z) in enumerate(half):
                a = pi*i/(len(half)-1)
                half[i] = ((1-t)*y+t*section[0]*sin(a),(1-t)*z+t*(fan[2]+.307*cos(a)))
        steps = 2*(len(half)-1)
        start = len(points)
        for sign, arc in ((-1,half),(1,half[-2:0:-1])):
            for y,z in arc:
                # Sweep the lower rim aft into the keel without bending the
                # belly down in profile. Blend out before the nose well.
                amount = min(1,max(0,(x-3.30)/.62))
                rake = .158*min(1,max(0,(-.51-z)/.64))
                points.append((x-rake*amount,sign*y,z))
        if start:
            for i in range(steps):
                segment = min(i,steps-1-i)
                if main and last_main and 16 <= segment < 26:
                    continue
                if nose and last_nose and segment >= 26:
                    continue
                a,b = start+i,start+(i+1)%steps
                faces.append((a-steps,b-steps,b,a))
                zones.append(zone)
        last_main,last_nose = main,nose
    throat = zones.index(2)
    offset = min(faces[throat])
    shell = mesh("Chin inlet",points[:offset+steps],faces[:throat],skin,body,
                 smooth=True,mapping="cylinder")
    shell.data.materials.append(edge)
    for face,zone in zip(shell.data.polygons,zones[:throat],strict=True):
        face.material_index = zone
    faces.append(tuple(range(len(points)-steps,len(points))))
    surface = mesh("Intake duct",points[offset:],
                   [tuple(i-offset for i in f) for f in faces[throat:]],dark,body,smooth=True)
    liner(surface.data,points[offset:])
    for poly in surface.data.polygons:
        poly.material_index = 1
    rod("Inlet splitter",(3.735,0,-1.131),(3.875,0,-.484),.007,edge,body,12)
    # Bridge the boundary-layer slot with a single tapered center pylon.
    panel("Splitter fence",[(3.859,0,-.441),(3.774,0,-.383),(3.35,0,-.388),
          (3.35,0,-.434),(3.55,0,-.436),(3.859,0,-.452)],.028,skin,body,(0,1,0))
    panel("Splitter plate",[(3.847,-.373,-.411),(3.915,0,-.422),(3.847,.373,-.411),
          (3.57,.477,-.386),(3.335,.45,-.374),(3.335,-.45,-.374),(3.57,-.477,-.386)],
          .018,skin,body,(0,0,1))
    for sign in (-1,1):
        panel("Diverter brace",[(3.55,sign*.405,-.436),(3.55,sign*.405,-.257),
            (3.27,sign*.405,-.262),(3.27,sign*.405,-.423)],.016,skin,body,(0,sign,0))
    return fore,mains
