"""Separate forward hood and fixed rear light, in forward-left-up metres."""
from math import atan2, cos, pi, sin

from mathutils import Vector

from airframe_mesh import material, mesh, rod, section_strip
from gear_bays import run


def ease(t):
    t = min(1,max(0,t))
    return t*t*(3-2*t)


def glazing_foot(x):
    return .106-.074*ease((x-3.43)/1.268)


def canopy_row(section, moving):
    x, half, z, height = section
    foot = glazing_foot(x) if moving else min(.065,height*.53)
    for i in range(57):
        theta = pi*i/56
        y = half*cos(theta)
        crown = max(0,height-foot)
        rounding = ease((x-4.38)/.30) if moving else 0
        bulge = .073*(1-ease((x-3.27)/1.14)) if moving else .073
        yield (x+.018*sin(theta)**2*rounding,y*(1+bulge*sin(theta)),z+foot+crown*sin(theta))


def glazing(name, sections, finish, parent, moving):
    rows = [list(canopy_row(s,moving)) for s in sections]
    count = len(rows[0])
    faces = [(i,i+1,i+count+1,i+count) for j in range(len(rows)-1)
             for i in range(j*count,(j+1)*count-1)]
    mesh(name,[p for row in rows for p in row],faces,finish,parent,smooth=True)


def bow(name, section, profile, finish, parent, moving):
    _,_,z,_ = section
    rows = []
    for x,y,w in canopy_row(section,moving):
        arm = Vector((0,y,w-z)).normalized()
        p = Vector((x,y,w))
        rows.append([p+arm*size+Vector((dx,0,0)) for dx,size in profile])
    section_strip(name,rows,finish,parent)


def lip(sections, parent, paint, rubber, alloy, shoulder):
    """Blend a rolled metal skirt into the hull along the entire perimeter."""
    x,half,z,_ = sections[-1]
    path = [(x,y,z) for x,y,z,_ in sections]
    path += [(x+.018*(1-u*u),half*u,shoulder(x+.018*(1-u*u),half*u))
             for u in (i/12 for i in range(11,-12,-1))]
    path += [(x,-y,z) for x,y,z,_ in reversed(sections)]
    rails,seals,edging = [],[],[]
    last = None
    for i,(x,y,z) in enumerate(path):
        a,b = path[max(0,i-1)],path[min(i+1,len(path)-1)]
        angle = atan2(b[1]-a[1],b[0]-a[0])
        nx,ny = -sin(angle),cos(angle)
        cheek = ease((x-sections[0][0]-.038)/.068)
        spread = ease((x-1.55)/.51)
        fore = ease((x-3.48)/1.218)
        height = glazing_foot(x)
        width = .013+spread*(.045+.065*fore)
        def point(offset,rise):
            if offset<0:
                offset *= .32+.68*cheek
            return (x+nx*offset,y+ny*offset,z+rise)
        def surface(offset):
            return spread*(shoulder(x+nx*offset,y+ny*offset)-z)
        def skirt(t):
            # A cubic return gives a tangent foot and a steep glazing channel.
            offset = .006+(width-.006)*(1-.20*t-.80*t*t)
            return offset,surface(offset)+.004+(height-.006)*t*t
        edge = surface(width)
        rails.append([point(-.046,.004), *[point(*skirt(j/8)) for j in range(9)],
                      point(-.009,height+.003),point(-.047,height*.81)])
        seals.append([point(*uv) for uv in [
            (-.037,height*.84),(.007,height-.009),(.011,height-.004),
            (.005,height+.009),(-.014,height+.011),(-.035,height-.002)]])
        edging.append([point(*uv) for uv in [
            (-.043,-.002),(.002,-.002),(width+.002,edge-.003),
            (width+.004,edge+.002),(width-.002,edge+.005),(-.043,.008)]])
        if 1.74<x<4.61 and (last is None or (Vector(last)-Vector((x,y,z))).length>.049):
            last = x,y,z
            for t in (.30,.86):
                d,h = skirt(t)
                rod("Hood fastener",point(d-.004,h-.003),point(d+.001,h+.001),.0032,alloy,parent,10)
                rod("Inner latch stud",point(-.05,height*t),point(-.045,height*t),.0036,alloy,parent,10)
    section_strip("Moving hood rail",rails,paint,parent)
    section_strip("Moving glazing channel",seals,rubber,parent)
    section_strip("Sill gasket",edging,rubber,parent)


def compression_seal(fixed, hood, rubber, hull):
    """Close the step between the recessed quarter light and the outer lifting bow."""
    rows = []
    for inner,outer in zip(canopy_row(fixed,False),canopy_row(hood,True),strict=True):
        # The outer lip laps underneath the hood in the closed position. Its
        # forward face stays behind the axis of the rotating arch.
        foot = min(1,max(0,(.974-outer[2])/.17))
        gap = .0255+.067*foot
        end = 1.0-gap/(Vector(inner)-Vector(outer)).yz.length
        def point(t,dx):
            v = Vector(inner).lerp(Vector(outer),t*end)
            v.x = outer[0]+dx
            return v
        rows.append([point(-.13,-.051),point(.05,-.061),point(.83,-.046),
                     point(1,-.032),point(1,-.020),point(.06,-.025)])
    section_strip("Fixed compression seal",rows,rubber,hull)


def aft_light(rear, hood, hull, glass, paint, rubber, alloy):
    # The stationary glazing and its narrow retaining bow sit inside the
    # radius swept by the rear return of the lifting canopy.
    x,y,z,h = rear[-1]
    rear = [s for s in rear if s[0]<x-.077]+[(x-.074,y-.052,z+.014,h-.071),
                                             (x-.043,y-.040,z+.009,h-.057)]
    compression_seal(rear[-1],hood,rubber,hull)
    glazing("Fixed aft transparency",rear,glass,hull,False)
    bow("Aft seal",rear[0],[(-.016,.005),(.017,.01),(.018,-.024),(-.016,-.019)],
        rubber,hull,False)
    bow("Fixed bow",rear[-1],[(-.028,-.021),(-.028,.001),(-.022,.008),(.015,.008),
        (.022,.002),(.022,-.024)],rubber,hull,False)
    for side in (1,-1):
        rows,gaskets = [],[]
        for station,width,sill,rise in rear:
            def point(d,height):
                return (station,side*(width+d),sill+height*min(1,rise/.119))
            rows.append([point(*uv) for uv in [(-.043,0),(.008,0),(.013,.058),(-.026,.073)]])
            gaskets.append([point(*uv) for uv in [(-.029,.052),(.013,.051),(.013,.068),
                            (.005,.08),(-.023,.078)]])
            rod("Quarter light fastener",point(.007,.035),point(.015,.035),.0036,alloy,hull,8)
        section_strip("Fixed light frame",rows,paint,hull)
        section_strip("Fixed glazing channel",gaskets,rubber,hull)


def quarter_return(sections, rear, hull, paint, rubber, shoulder):
    """Continue the fixed quarter light down to the curved shoulder behind the pivot."""
    for side in (1,-1):
        skin,seal = [],[]
        for (x,y,z,_),(_,width,seat,_) in zip(sections,rear):
            span = ease((x-1.04)/.29)
            # Recess the top under the fixed frame. The moving cheek passes
            # outboard of this lip as the pilot opens the canopy.
            def point(t,drop=0):
                out = y+.011*span
                transverse = out + (width+.007-out)*t
                base = shoulder(x,out)+.003
                height = base+(seat+.016-base)*t*t
                return x-.003*span,side*transverse,height+drop
            skin.append([point(0,-.007), *[point(j/8) for j in range(9)],
                         (x,side*(width-.024),seat+.005), (x,side*(width-.022),z-.012)])
            seal.append([point(0,-.006),point(0,.001),point(.12,.002),point(.12,-.006)])
        section_strip("Quarter light apron",skin,paint,hull)
        section_strip("Quarter light seal",seal,rubber,hull)


def signature(sections, hinge, shoulder):
    """Continuous brush strokes for the crew name Cogni on both moving rails."""
    ink = material("Black signwriting enamel",(.011,.013,.015),.03,.43)
    strokes = [
        [(.60,.53),(.77,.77),(.72,.87),(.56,.85),(.29,.66),(.11,.37),(.06,.14),
         (.14,.035),(.33,.054),(.67,.272),(.83,.391),(.92,.445),(1.015,.414),
         (.992,.245),(.88,.105),(.742,.065),(.677,.15),(.737,.335),(.86,.427),
         (.985,.375),(1.146,.364),(1.326,.439),(1.411,.37),(1.30,.16),
         (1.173,.074),(1.097,.120),(1.137,.284),(1.249,.413),(1.384,.440)],
        [(1.467,.438),(1.277,-.09),(1.14,-.28),(.987,-.303),(.952,-.225),
         (1.044,-.118),(1.344,.017),(1.539,.194),(1.703,.435),(1.55,.084),
         (1.78,.327),(1.971,.426),(1.899,.214),(1.902,.076),(2.07,.184),
         (2.253,.422),(2.14,.133),(2.184,.078),(2.46,.244)],
        [(2.30,.565),(2.326,.623)],
    ]
    def rail(x):
        for a,b in zip(sections, sections[1:]):
            if a[0] <= x <= b[0]:
                t = (x-a[0])/(b[0]-a[0])
                return (a[i]+t*(b[i]-a[i]) for i in (1,2))
        raise ValueError("Inscription outside canopy")
    for side in (1,-1):
        for path in strokes:
            path = [Vector(p) for p in [path[0],*path,path[-1]]]
            vertices, faces = [], []
            for a,b,c,d in zip(path,path[1:],path[2:],path[3:]):
                for j in range(9):
                    t=j/9
                    v1,v2,v3=c-a,2*a-5*b+4*c-d,3*(b-c)+d-a
                    u,v = b+.5*t*(v1+t*(v2+t*v3))
                    dx,dy = (v1+2*t*v2+3*t*t*v3).normalized()
                    weight = .0011+max(0,-dy)*.00145
                    for k in (-weight,weight):
                        x=2.695-side*((u-1.23)*.104-dy*k)
                        width,z=rail(x)
                        t = .607+v*.344+dx*k/.196
                        bulge = .006+.052*(1-.2*t-.8*t*t)
                        vertices.append((x,side*(width+bulge+.0018),shoulder(x,width+bulge)+.006+.100*t*t))
                    n=len(vertices)-4
                    if n>=0:
                        faces.append((n,n+2,n+3,n+1) if side>0 else (n,n+1,n+3,n+2))
            mesh("Cogni",vertices,faces,ink,hinge,True)


def hinge_pockets(sections, hinge, hull, rubber, alloy, paint):
    """Seat each short crank behind the arch, inside a stepped fixed cheek."""
    for side in (1,-1):
        rows, liners = [], []
        for x,y,z,h in sections:
            def edge(out,up):
                return (x,side*(y+out),z+up)
            rows.append([edge(.006,-.052),edge(.013,-.009),edge(-.020,-.006),
                         edge(-.05,.085),edge(-.066,.076),edge(-.061,-.040)])
            liners.append([edge(-.049,0),edge(-.030,-.005),edge(.006,-.004),edge(.002,-.020)])
        section_strip("Recessed hinge cheek",rows,paint,hull,False)
        section_strip("Pocket liner",liners,rubber,hull,False)
        x,y,z,_=sections[0]
        def pin(radius,inner,outer,mat,parent):
            rod("Canopy hinge pin",(x,side*(y+inner),z),(x,side*(y+outer),z),radius,mat,parent,24)
        pin(.035,-.091,-.049,rubber,hull)
        pin(.024,-.046,-.023,paint,hinge)
        pin(.013,-.096,-.020,alloy,hull)
        pin(.007,-.020,-.019,rubber,hull)
        rod("Lift clevis",(x+.036,side*(y-.152),z+.03),
            (x+.268,side*(y-.155),z+.067),.018,alloy,hinge,16)


def canopy(hull, hinge, glass, rubber, paint, alloy, sections, pivot, shoulder):
    joint = next(i for i,s in enumerate(sections) if abs(s[0]-pivot[0])<1e-6)
    split = next(i for i,s in enumerate(sections) if abs(s[0]-1.72)<1e-6)
    hood = sections[split:]
    rail = sections[joint:]
    rear = []
    for x,y,z,h in sections[:split+1]:
        tuck = min(1,max(0,(x-pivot[0]+.215)/.195))
        rear.append((x,y-.077*tuck,z+.064*tuck,h-.055*tuck))
    aft_light(rear,hood[0],hull,glass,paint,rubber,alloy)
    quarter_return(sections[:joint+1],rear,hull,paint,rubber,shoulder)
    hinge_pockets(sections[joint:split+1],hinge,hull,rubber,alloy,paint)
    signature(rail,hinge,shoulder)
    glazing("Bubble canopy",hood,glass,hinge,True)
    lip(rail,hinge,paint,rubber,alloy,shoulder)
    bow("Hood bow",hood[0],[(-.032,-.006),(-.036,.008),(-.03,.016),
        (.014,.016),(.018,.009),(.018,-.01)],paint,hinge,True)
    bow("Hood inner trim",hood[0],[(-.031,-.006),(.016,-.008),(.032,.009),
        (.04,.003),(.038,-.017),(-.032,-.018)],rubber,hinge,True)
    for side in (1,-1):
        for x,y,z,h in hood[3:-6:6]:
            rod("Hood latch",(x,side*(y-.024),z+.031),(x,side*(y-.024),z-.014),.008,alloy,hinge)
        for x,y,z,h in (hood[6],min(hood,key=lambda s:abs(s[0]-3.83))):
            run("Canopy grab loop",[(x+dx,side*(y+dy),z+.048+dz) for dx,dy,dz in
                [(-.066,-.015,0),(-.053,-.085,0),(.044,-.085,-.009),(.057,-.022,-.011)]],
                .008,rubber,hinge)


def check_travel(hull, hinge, stop):
    """Intersect the actual triangulated parts throughout the travel, before batching."""
    from mathutils import Matrix
    from mathutils.bvhtree import BVHTree

    def triangles(root, transform, names):
        vertices, triangles, parts = [], [], []
        for part in root.children:
            if not part.name.startswith(names):
                continue
            shape = part.data
            shape.calc_loop_triangles()
            start = len(vertices)
            vertices.extend(transform @ v.co for v in shape.vertices)
            for tri in shape.loop_triangles:
                triangles.append(tuple(start+k for k in tri.vertices))
                parts.append(part.name)
        return BVHTree.FromPolygons(vertices,triangles,all_triangles=True),parts

    fixed,names = triangles(hull[0],Matrix.Identity(4),("Fixed bow","Fixed aft transparency","Fixed compression seal",
        "Fixed light frame","Fixed glazing channel","Aft seal","Seat headrest",
        "Quarter light apron","Quarter light seal"))
    collisions = {}
    for i in range(101):
        transform = Matrix.Translation(hinge[1]) @ Matrix.Rotation(stop*i/100,4,"X")
        hood,parts = triangles(hinge[0],transform,("Hood bow","Hood inner trim","Bubble canopy",
            "Moving hood rail","Moving glazing channel","Sill gasket","Lift clevis"))
        for a,b in fixed.overlap(hood):
            collisions.setdefault((names[a],parts[b]),set()).add(i)
    for (name,part),values in collisions.items():
        print(f"{name} intersects {part} at {min(values)}..{max(values)}%")
    if collisions:
        raise ValueError("Canopy travel check failed")
    print("Canopy clear at all 101 positions")
