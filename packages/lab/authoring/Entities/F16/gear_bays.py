"""Gear doors and wells for the F-16 exterior."""
from mathutils import Vector

from airframe_mesh import material, mesh, rod

# Longitudinal station, inner edge and outer edge (half-breadth, height).
# The moving doors, fixed liners and belly skin all meet on these edges.
MAINS = [
    (-.684, .467, -1.092, .974, -.896),
    (-.505, .244, -1.166, 1.065, -.850),
    (1.223, .244, -1.166, 1.065, -.850),
    (1.420, .377, -1.113, .970, -.889),
]
NOSE = [
    (1.599, .241, -1.148), (1.721, .325, -1.149),
    (3.135, .325, -1.141), (3.290, .259, -1.141),
]


def outline(rows, cols):
    last = (rows-1)*cols
    return [*range(0,last,cols),*range(last,last+cols-1),
            *range(last+cols-1,cols-1,-cols),*range(cols-1,0,-1)]


def seal_edge(outer, i, rows, cols):
    """Inset the paint 4 mm across the adjacent loft cell, following its curvature."""
    row,col = divmod(i,cols)
    dr = cols if row == 0 else -cols if row == rows-1 else 0
    dc = 1 if col == 0 else -1 if col == cols-1 else 0
    a,b,c,d = outer[i],outer[i+dr],outer[i+dc],outer[i+dr+dc]
    u = min(.35,.004/(b-a).length) if dr else 0
    v = min(.35,.004/(c-a).length) if dc else 0
    return a.lerp(b,u).lerp(c.lerp(d,u),v)


def door(name, grid, finish, interior, seal, parent):
    """Form both faces and the edge rebate from the uninterrupted inlet loft."""
    rows,cols = len(grid),len(grid[0])
    order = outline(rows,cols)
    outer = [Vector(p) for row in grid for p in row]
    inside = []
    for row in grid:
        for i,p in enumerate(row):
            across = Vector(row[min(i+1,cols-1)])-Vector(row[max(i-1,0)])
            normal = across.cross(Vector((1,0,0))).normalized()
            inside.append(Vector(p)+normal*.022)
    n = len(outer)
    skin = [(a,a+cols,a+cols+1,a+1) for j in range(rows-1)
            for a in range(j*cols,(j+1)*cols-1)]
    # The seal and paint share edges. An overlay would cut through the curved loft.
    inset = {i:2*n+k for k,i in enumerate(order)}
    seam = [seal_edge(outer,i,rows,cols) for i in order]
    edges = list(zip(order,order[1:]+order[:1]))
    faces = [tuple(inset.get(i,i) for i in f) for f in skin]
    outside = len(faces)
    faces += [tuple(n+i for i in reversed(f)) for f in skin]
    faces += [(b,a,n+a,n+b) for a,b in edges]
    joint = len(faces)
    faces += [(a,b,inset[b],inset[a]) for a,b in edges]
    shell = mesh(name,outer+inside+seam,faces,finish,parent,smooth=True,mapping="cylinder")
    shell.data.materials.append(interior)
    shell.data.materials.append(seal)
    for face in list(shell.data.polygons)[outside:]:
        face.material_index = 2 if face.index >= joint else 1
        if 2*outside <= face.index < joint:
            face.use_smooth = False
    border = [outer[i] for i in order]
    for j in (2,rows//2,rows-3):
        run(name+" pressed rib",inside[j*cols+1:(j+1)*cols-1],.012,interior,parent)
    for i in (1,cols-2):
        run(name+" longitudinal rib",inside[cols+i:-cols:cols],.010,interior,parent)
    return border


def roof(x):
    return -.725-.153*max(0,min(1,(x-2.89)/.40))


def wheel_well(name, lip, ceiling, lining, parent):
    rows = [lip]
    if ceiling is not None:
        for z,factor in ((-.475,.959),(-.34,.903),(-.24,.838)):
            rows.append([(x,y if abs(y)<.85 else y*factor,z) for x,y,_ in lip])
    cover = [(x,y if abs(y)<.85 else .75*y,ceiling if ceiling is not None else roof(x))
             for x,y,_ in lip]
    rows.append(cover)
    count = len(lip)
    faces = []
    for j in range(len(rows)-1):
        for i in range(count):
            a,b = j*count+i,j*count+(i+1)%count
            faces.append((a,a+count,b+count,b))
    mesh(name+" inner shell",[p for row in rows for p in row],faces,lining,parent)
    # Keep the nose well roof below the ascending intake duct.
    mid = sum(map(Vector,cover),Vector())/count
    mesh(name+" roof",cover+[mid],[(i,(i+1)%count,count) for i in range(count)],lining,parent)


def make_bays(body,links,skin,white,steel,fore,mains):
    lining = material("Wheel-well primer",(.37,.38,.34),.16,.54)
    seal = material("Door edge seal",(.123,.133,.141),.15,.60)
    nose = door("Nose door",fore,skin,white,seal,links["NoseGearDoor"])
    wheel_well("Nose wheel well",nose,None,lining,body)
    for side,label in ((1,"Left"),(-1,"Right")):
        grid = [[(x,y*side,z) for x,y,z in row[::side]] for row in mains]
        points = door(label+" main door",grid,skin,white,seal,links["MainGearDoor"+label])
        wheel_well(label+" main wheel well",points,-.10,lining,body)
        for x in (-.74,-.16,.46,1.18):
            rod(label+" wheel bay crossmember",(x,.42*side,-.13),(x,.871*side,-.13),
                .023,white,body)

def run(name, points, radius, finish, parent, steps=10):
    for start, end in zip(points, points[1:]):
        rod(name, start, end, radius, finish, parent, steps)


def pivot(name, center, radius, span, finish, metal, parent, axis=(0,1,0)):
    axis = Vector(axis).normalized()
    for tag, offset, r, mat in ((" bearing",span,radius,finish),
                                (" pin",span+.009,.61*radius,metal),
                                (" nut",span+.015,.36*radius,finish)):
        rod(name+tag,Vector(center)-offset*axis,Vector(center)+offset*axis,
            r,mat,parent,6 if tag==" nut" else 18)


def cylinder(name, mount, head, radius, enamel, metal, gasket, parent):
    a, b = Vector(mount), Vector(head)
    rod(name+" steel rod",a,b,.61*radius,metal,parent)
    for tag,x,y,r,mat in [(" barrel",0,.68,1,enamel),(" clamp",.07,.11,1.13,metal),
                           (" band",.598,.63,1.12,metal),(" seal",.673,.693,.97,gasket),
                           (" end",.91,1,.86,enamel)]:
        rod(name+tag,a.lerp(b,x),a.lerp(b,y),radius*r,mat,parent)


def carriage(body, arm, origin, stroke, nose, enamel, steel, dark):
    # The compression carriage slides on the guides above the trunnion.
    z = Vector((0,0,1))
    axis = Vector((0,1,0)) if nose else Vector((.339 if origin.y>0 else -.339,.982,-.093)).normalized()
    for side in (-1,1):
        base = origin+axis*(side*(.162 if nose else .109))
        length = .058 if nose else stroke+.145
        sleeve = .048 if nose else .132
        rod("Slide rail",base-.028*z,base+length*z,.027,steel,body)
        rod("Shock sleeve",base+.016*z,base+sleeve*z,.042,enamel,arm)
        rod("Sleeve wiper",base+(sleeve-.013)*z,base+(sleeve+.003)*z,.043,dark,arm)
        rod("Strut mount",base+(length-.007)*z,
            Vector((base.x,base.y,roof(base.x)-.036 if nose else -.097)),.034 if nose else .052,enamel,body)
    pivot("Folding trunnion",origin,.067,.156,enamel,steel,arm,axis)


def front_leg(rig, links, enamel, steel, dark, rubber):
    arm = links["NoseGear"]
    wheel = links["NoseWheel"]
    top, hub = Vector(rig["NoseGear"]), Vector(rig["NoseWheel"])
    crown = hub+Vector((0,0,.332))
    # The fork and polished piston share steering and travel. The upper
    # bearing stays below the duct even at full compression.
    upper = Vector((hub.x,0,top.z-.132))
    sleeve = Vector((hub.x,0,-1.345))
    rod("Nose gear head",top,upper,.065,enamel,arm)
    rod("Steering sleeve",upper,sleeve,.068,enamel,arm)
    rod("Steering wiper",sleeve,sleeve+Vector((0,0,-.014)),.065,rubber,arm)
    rod("Nose oleo",crown,crown+Vector((0,0,.36)),.042,steel,wheel,32)
    rod("Nose brace pin",Vector((hub.x,0,-1.309)),rig["NoseRam"],.037,enamel,arm)
    pivot("Drag link lug",rig["NoseRam"],.046,.039,enamel,steel,arm)
    pivot("Fork crown",crown,.056,.076,enamel,steel,wheel,(0,0,1))
    pivot("Nose axle",hub,.044,.126,enamel,steel,wheel)
    for side in (-1,1):
        heel = hub+Vector((0,side*.113,0))
        bend = heel+Vector((.036,0,.248))
        run("Trailing fork",[heel,bend,crown+Vector((0,side*.039,0))],.029,enamel,wheel,14)
        lug = top.lerp(crown,.49)+Vector((0,.044*side,0))
        rod("Nose brace",top+Vector((0,side*.12,0)),lug,.022,enamel,arm)
        pivot("Steering lug",lug,.034,.023,enamel,steel,arm)
    elbow = sleeve+Vector((.082,.063,.093))
    run("Steering linkage",[upper,elbow,sleeve],.021,enamel,arm)
    pivot("Steering swivel",elbow,.031,.048,enamel,steel,arm)
    run("Steering hose",[top,upper+Vector((.09,.087,.03)),elbow+Vector((0,.052,0)),
        sleeve+Vector((0,.053,.084))],.011,rubber,arm)
    for t in (.04,.40,.57,.91):
        a=upper.lerp(sleeve,t)
        rod("Nose clamp",a,a+Vector((0,0,-.016)),.071,dark,arm)


def main_leg(rig, links, sign, name, enamel, steel, dark, rubber):
    arm = links["MainGear"+name]
    upper = Vector(rig["MainGear"+name])
    hub = Vector(rig["MainWheel"+name])
    inward = Vector((0,-sign,0))
    foot = hub+inward*.165
    pivot(name+" axle",hub+inward*.099,.071,.091,enamel,steel,arm)
    pivot(name+" lower clevis",foot,.084,.041,enamel,steel,arm)
    cylinder(name+" shock strut",upper,foot,.077,enamel,steel,dark,arm)
    joint = upper.lerp(foot,.62)
    anchor = Vector(rig["MainRam"+name])
    rod(name+" drag link lug",upper.lerp(foot,.76),anchor,.048,enamel,arm)
    pivot(name+" cylinder joint",joint,.051,.095,enamel,steel,arm)
    elbow=upper.lerp(foot,.82)+Vector((-.113,0,.031))
    for offset in (-.033,.033):
        run(name+" torque link",[p+offset*inward for p in (joint,elbow,foot)],.018,enamel,arm)
    pivot(name+" scissors joint",elbow,.032,.063,enamel,steel,arm)
    run(name+" brake line",[upper, upper.lerp(foot,.26)+.084*inward,
        joint+.083*inward,elbow+.071*inward,foot+.04*inward,foot],.012,rubber,arm)
    for t in (.155,.244,.354,.432):
        rod("Line tie",upper.lerp(foot,t),upper.lerp(foot,t+.012),.082,steel,arm)


def drag_brace(tag, end, body, links, rig, enamel, steel, rubber):
    """Pin the barrel and piston to the two moving frames published by Exterior."""
    base, tip = tag+"Brace"+end, tag+"Ram"+end
    a, b = Vector(rig[base]), Vector(rig[tip])
    axis = (b-a).normalized()
    sideways = Vector((0,1,0)) if not end else Vector((1,0,0))
    across = axis.cross(sideways).normalized()
    up = axis.cross(across)
    top, rod_end = links[base], links[tip]
    mount = Vector((a.x,a.y,roof(a.x) if not end else -.119))
    rod("Bay brace bracket",mount,a,.048,enamel,body)
    pivot("Upper clevis",a,.061,.061,enamel,steel,top,up)
    pivot("Lower clevis",b,.046,.052,enamel,steel,rod_end,up)
    for i,j,r,coat in ((.022,.674,.048,enamel),(.04,.114,.055,steel),
                       (.179,.213,.052,rubber),(.53,.571,.057,enamel),
                       (.625,.672,.054,steel),(.672,.683,.047,rubber)):
        rod("Drag strut",a+axis*i,a+axis*j,r,coat,top)
    rod("Exposed piston",b,b-.681*axis,.032,steel,rod_end,24)
    for sign in (1,-1):
        rail = up*sign*.033
        run("Slotted radius rod",[b,b-axis*.095+rail,b-axis*.371+rail,b-axis*.428],
            .016,enamel,rod_end)
    for t in (.093,.202,.30,.381):
        p = b-axis*t
        rod("Cross tie",p-up*.04,p+up*.04,.015,enamel,rod_end)
    run("Hydraulic line",[a+.05*up,a+.11*axis+.059*across,a+.502*axis+.062*across,
        a+.59*axis+.065*across,a+.61*axis+.039*across],.009,rubber,top)
    for t in (.124,.257,.488):
        p = a+t*axis
        rod("Hydraulic line clip",p+.042*across,p+.074*across,.014,steel,top)


def undercarriage(body, links, rig, strokes, enamel, steel, dark, rubber):
    for name, stroke in zip(("NoseGear","MainGearLeft","MainGearRight"),strokes,strict=True):
        carriage(body,links[name],Vector(rig[name]),stroke,name=="NoseGear",enamel,steel,dark)
    front_leg(rig,links,enamel,steel,dark,rubber)
    drag_brace("Nose","",body,links,rig,enamel,steel,rubber)
    for sign,name in ((1,"Left"),(-1,"Right")):
        main_leg(rig,links,sign,name,enamel,steel,dark,rubber)
        drag_brace("Main",name,body,links,rig,enamel,steel,rubber)
