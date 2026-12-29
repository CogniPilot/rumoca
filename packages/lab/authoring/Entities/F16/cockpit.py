"""Original cockpit geometry with mechanically linked flight instruments."""
from collections import defaultdict
from math import cos, hypot, pi, sin
from mathutils import Matrix, Vector

import bpy

from airframe_mesh import MATERIALS, gltf_axes, material, mesh, panel, rod, section_strip


def cabin_material(name, surface, scale, metallic=0, relief=.68):
    finish = material(name, (.1,.12,.14), metallic)
    finish["textured"] = True
    finish["texture_metres"] = scale
    nodes = finish.node_tree.nodes
    shader = nodes.get("Principled BSDF")
    normal = nodes.new("ShaderNodeNormalMap")
    normal.inputs["Strength"].default_value = relief
    for suffix, color, slot in [
        (".jpg","sRGB",shader.inputs["Base Color"]),
        ("-normal.png","Non-Color",normal.inputs["Color"]),
        ("-roughness.png","Non-Color",shader.inputs["Roughness"]),
    ]:
        tex = nodes.new("ShaderNodeTexImage")
        tex.image = bpy.data.images.load(str(MATERIALS / ("cabin-"+surface+suffix)), check_existing=True)
        tex.image.colorspace_settings.name = color
        finish.node_tree.links.new(tex.outputs["Color"], slot)
    finish.node_tree.links.new(normal.outputs["Normal"], shader.inputs["Normal"])
    return finish


def conduit(name, points, radius, finish, parent, n=10):
    for a,b in zip(points,points[1:]):
        rod(name,a,b,radius,finish,parent,n)


def sling(name, path, width, fabric, parent):
    """Extrude the webbing normal to the strap, including the near vertical parts."""
    rows = []
    for i, (x, y, z) in enumerate(path):
        x0, _, z0 = path[max(0, i-1)]
        x1, _, z1 = path[min(i+1, len(path)-1)]
        factor = .004 / hypot(x1-x0, z1-z0)
        dx, dz = (z0-z1)*factor, (x1-x0)*factor
        rows.append([(x+lift*dx, y+side*width/2, z+lift*dz)
                     for side, lift in [(-1,0),(-1,1),(1,1),(1,0)]])
    section_strip(name,rows,fabric,parent,False)


def harness_slide(parent, center, slope, finish):
    """One continuously bent wire frame following the slope of the local belt."""
    x, y, z = center
    rows = []
    scale = 1 / hypot(1, slope)
    for j, (sy, sz) in enumerate([(1,1),(-1,1),(-1,-1),(1,-1)]):
        for k in range(5):
            angle = (j + k/4)*pi/2
            ring = []
            for i in range(10):
                theta = i*pi/5
                radius = .008+.0045*cos(theta)
                axial = .0045*sin(theta)
                transverse = .027*sy+radius*cos(angle)
                height = .009*sz+radius*sin(angle)
                ring.append((x+scale*(axial-slope*height), y+transverse,
                             z+scale*(height+slope*axial)))
            rows.append(ring)
    faces = []
    for j in range(len(rows)):
        a, b = j*10, ((j+1)%len(rows))*10
        for k in range(10):
            m = (k+1)%10
            faces.append((a+k,b+k,b+m,a+m))
    mesh("Harness adjuster",[p for row in rows for p in row],faces,finish,parent,True)


def box(name, center, dimensions, finish, parent, *, radius=0.012):
    x, y, z = center
    a, b, c = [v / 2 for v in dimensions]
    corner = min(radius, 0.85 * b, 0.85 * c)
    bevel = min(corner * 0.45, a * 0.35)
    points = []
    for layer, inset in ((-a, bevel), (-a + bevel, 0), (a - bevel, 0), (a, bevel)):
        for m, n, quadrant in ((1, 1, 0), (-1, 1, 1), (-1, -1, 2), (1, -1, 3)):
            for i in range(4):
                angle = (quadrant + i / 3) * pi / 2
                points.append((x + layer, y + m * (b - corner) + cos(angle) * (corner - inset),
                               z + n * (c - corner) + sin(angle) * (corner - inset)))
    ring = len(points) // 4
    faces = [tuple(reversed(range(ring))), tuple(range(3 * ring, 4 * ring))]
    for row in range(3):
        for i in range(ring):
            first, next_point = row * ring + i, row * ring + (i + 1) % ring
            faces.append((first, next_point, next_point + ring, first + ring))
    return mesh(name, points, faces, finish, parent)


def dial_point(origin, radius, angle, offset=0):
    x, y, z = origin
    return (x - offset, y - radius * sin(angle), z + radius * cos(angle))


def label(caption, location, size, finish, parent):
    root, origin = parent
    font = bpy.data.curves.new(caption, "FONT")
    font.body = caption
    font.size = size
    font.align_x = "CENTER"
    font.align_y = "CENTER"
    font.materials.append(finish)
    obj = bpy.data.objects.new(caption, font)
    bpy.context.collection.objects.link(obj)
    obj.parent = root
    obj.location = gltf_axes(location) - origin
    obj.rotation_euler.x = pi / 2
    bpy.ops.object.select_all(action="DESELECT")
    obj.select_set(True)
    bpy.context.view_layer.objects.active = obj
    bpy.ops.object.convert(target="MESH")
    return obj


def oxygen_stencil(hull, finish):
    axis = gltf_axes((-.117, 0, .218)).normalized()
    normal = (gltf_axes((0, 1, 0)) + gltf_axes((.218, 0, .117)).normalized() * .65).normalized()
    across = normal.cross(axis)
    lettering = label("OXYGEN", (1.817-.117*.48, .256, .56+.218*.48), .020, finish, hull)
    lettering.rotation_euler = (0, 0, 0)
    for point in lettering.data.vertices:
        x, y, _ = point.co
        angle = y/.033
        point.co = axis*x + .03345*(cos(angle)*normal + sin(angle)*across)


def seat(hull, frame, cushion, trim, belts):
    shell = cabin_material("Seat frame enamel","enamel",.28,.34)
    oxygen = material("Bottle green enamel",(.066,.426,.036),.12,.265)
    yellow = material("Emergency handle yellow",(.97,.59,.035),.1,.5)
    strap = material("Khaki lap webbing",(.329,.343,.278),roughness=.85)
    box("Seat pedestal",(1.956,0,.338),(.495,.49,.18),frame,hull,radius=.049)
    box("Seat pan",(2.116,0,.409),(.856,.484,.078),shell,hull,radius=.032)
    box("Seat cushion",(2.122,0,.466),(.733,.386,.111),cushion,hull,radius=.048)
    back = [(1.86,-.208,.435),(1.563,-.174,.978),(1.563,.174,.978),(1.86,.208,.435)]
    panel("Reclined seat shell",back,.077,frame,hull,(1,0,0))
    # Stop the upholstery below the shell lip. The two top faces formerly
    # shared a plane directly under the shoulder straps.
    rows = []
    for z, half, depth in [(.469,.173,.058),(.51,.181,.075),(.912,.152,.075),
                           (.932,.148,.070),(.946,.143,.055),(.954,.139,.038)]:
        x = 1.86 - .297*(z-.435)/.543
        rows.append([(x+dx,y,z) for dx,y in [(.028,-half), (depth-.009,-half),
            (depth,-half+.011), (depth,half-.011), (depth-.009,half), (.028,half)]])
    section_strip("Reclined seat pad",rows,cushion,hull,False)
    box("Seat headrest",(1.577,0,1.011),(.125,.243,.170),cushion,hull,radius=.051)
    box("Seat headrest backing",(1.489,0,1.007),(.079,.273,.193),shell,hull,radius=.031)
    for side in (-1,1):
        def point(x,y,z):
            return (x,side*y,z)
        def line(name, a,b,r,finish):
            rod(name,point(*a),point(*b),r,finish,hull,12)
        edge = [point(x,y,z) for x,y,z in
                [(1.801,.231,.393),(1.453,.17,1.056),(1.485,.17,1.083),(1.88,.231,.424)]]
        panel("Seat guide",edge,.039,shell,hull,(0,1,0))
        box("Contoured thigh support",point(2.493,.159,.491),(.255,.151,.132),cushion,hull,radius=.054)
        line("Seat guide rail",(1.85,.241,.402),(1.516,.166,1.035),.015,trim)
        line("Bolster piping",(1.89,.183,.513),(1.649,.163,.938),.024,cushion)
        box("Seat side bolster",point(2.154,.195,.491),(.695,.075,.123),cushion,hull,radius=.031)
        line("Shoulder harness roller",(1.602,.093,.975),(1.602,.157,.975),.019,trim)
        sling("Shoulder harness",[point(x,y,z) for x,y,z in [
            (1.567,.131,.951),(1.58,.131,.989),(1.602,.131,.997),(1.626,.13,.994),
            (1.653,.126,.981),(1.671,.115,.963),(1.681,.110,.93),(1.706,.108,.885),
            (1.762,.097,.783),(1.845,.081,.631),(1.898,.056,.543),(1.927,.049,.53),
            (1.981,.04,.528)]],.054,belts,hull)
        sling("Lap restraint",[point(x,y,z) for x,y,z in [
            (1.904,.239,.463),(1.939,.213,.562),(1.963,.181,.57),(2.018,.105,.537),
            (2.057,.041,.53),(2.103,.035,.526)]],.064,strap,hull)
        harness_slide(hull,point(1.72,.108,.89),.547,shell)
        harness_slide(hull,point(1.906,.057,.558),1.20,shell)
        box("Lap buckle",point(2.061,.042,.544),(.059,.067,.017),trim,hull,radius=.006)
        box("Buckle release",point(2.061,.042,.556),(.033,.034,.008),shell,hull,radius=.003)
        conduit("Seat electrical loom",[point(x,y,z) for x,y,z in [
            (1.291,.344,.716),(1.376,.315,.842),(1.428,.237,.863),(1.516,.212,.836),
            (1.608,.226,.726),(1.741,.277,.489)]],.013,frame,hull)
    # Oxygen bottle and clamps alongside the left guide.
    for low,high,r,finish in [(0,1,.033,oxygen),(.14,.24,.036,shell),(.72,.8,.036,shell),(.98,1.09,.017,trim)]:
        rod("Seat oxygen cylinder",(1.817-low*.117,.256,.56+low*.218),
            (1.817-high*.117,.256,.56+high*.218),r,finish,hull,20)
    oxygen_stencil(hull, material("Bottle ink", (.82,.83,.78), roughness=.56))
    for side in (-1,1):
        rod("Ejection grip bracket",(2.472,side*.063,.418),(2.524,side*.063,.515),.012,trim,hull)
    grip = [(2.540+.046*sin(i*pi/14),.077*cos(i*pi/14),.535+.017*sin(i*pi/14)) for i in range(29)]
    for i,(a,b) in enumerate(zip(grip,grip[1:])):
        rod("Seat safety loop",a,b,.011,yellow,hull,14)
    box("Handle placard",(2.495,0,.531),(.027,.103,.012),frame,hull,radius=.003)
    pull = label("PULL",(2.495,0,.5375),.017,yellow,hull)
    pull.rotation_euler = (0,0,pi/2)


def console_body(hull, side, housing, edge):
    sections = [(1.536,.302,.537,.485),(1.85,.291,.541,.493),
                (2.42,.289,.54,.493),(2.89,.304,.503,.493),(3.17,.32,.477,.521)]
    rows = [[(x,side*y,z) for y,z in [(inner,.293),(inner,top-.026),(inner+.018,top),
             (outer-.014,top),(outer,top-.013),(outer,.293)]] for x,inner,outer,top in sections]
    section_strip("Console pedestal",rows,housing,hull,False)
    for i in (2,3):
        conduit("Console rolled rim",[row[i] for row in rows],.005,edge,hull)
    for i in range(5):
        x = 1.708+.288*i
        rod("Console seam",(x,side*.307,.49),(x,side*.307,.311),.003,edge,hull,8)


def cockpit_console(hull, links, side, frame, trim, key, accent):
    console_body(hull,side,frame,trim)
    x,y = (2.26,.425) if side>0 else (2.54,-.419)
    box("Control pedestal",(x,y,.506),(.208,.166,.035),frame,hull,radius=.01)
    for k in range(6):
        z = .52+.008*k
        rod("Control gaiter",(x,y,z),(x,y,z+.009),.055-.004*k,trim,hull,20)
    grip = links["ThrottleLever" if side>0 else "Sidestick"]
    rod("Grip pivot",(x,y,.556),(x,y,.608),.034,frame,grip,20)
    if side>0:
        rod("Throttle base",(x,y,.589),(x+.038,y,.655),.036,frame,grip)
        rod("Throttle cylinder",(x+.041,y-.082,.645),(x+.041,y+.072,.645),.043,key,grip,24)
        box("Throttle grip",(x+.016,y,.656),(.088,.143,.08),frame,grip,radius=.027)
        rod("Throttle detent",(x+.016,y-.065,.65),(x+.016,y-.091,.65),.018,trim,grip)
    else:
        conduit("Sidestick stem",[(x,y,.58),(x-.024,y,.66),(x-.014,y,.7)],.028,frame,grip,20)
        box("Sidestick grip",(x-.016,y,.705),(.084,.079,.071),frame,grip,radius=.021)
        for i,(dx,dy,r,finish) in enumerate([(-.025,-.02,.011,accent),(.012,.009,.019,key),(-.023,.012,.009,trim)]):
            rod("Grip switch collar",(x-.018+dx,y+dy,.731),(x-.018+dx,y+dy,.742),r+.002,trim,grip)
            rod(f"DeckKey{73+i:03d}",(x-.018+dx,y+dy,.741),(x-.018+dx,y+dy,.753),r,finish,grip)
        rod("DeckKey076",(x+.015,y,.696),(x+.037,y,.66),.014,accent,grip)
        conduit("Grip wiring",[(x+.086,y,.515),(x+.103,-.489,.537),
                (2.661,-.515,.515),(2.883,-.509,.502)],.011,frame,hull)
    # The printed legend under each control doubles as the touch surface.
    x,y = (2.62,.427) if side>0 else (1.888,-.427)
    length = .38 if side>0 else .266
    box("Switch mounting plate",(x,y,.501),(length+.01,.163,.022),frame,hull,radius=.006)
    points = [(x+u*length*.5,y+v*.078,.513) for u,v in [(-1,-1),(1,-1),(1,1),(-1,1)]]
    display_surface("ConsoleLeft" if side>0 else "ConsoleRight",points,
                    [(1,0),(1,1),(0,1),(0,0)],key,hull)
    for i in range(4):
        px = x+(i-1.5)*length*.25
        py = y-side*.039
        code=(68 if side>0 else 72)-i
        rod("Selector socket",(px,py,.512),(px,py,.518),.023,trim,hull,20)
        rod("Selector nut",(px,py,.518),(px,py,.524),.017,frame,hull,6)
        if code in (70,72):
            rod(f"DeckKey{code:03d}",(px,py,.524),(px,py,.544),.016,key,hull,16)
            box("Dimmer index",(px+.009,py,.544),(.012,.002,.001),trim,hull)
        else:
            rod(f"DeckKey{code:03d}",(px,py,.524),(px+.008,py,.552),.007,key,hull,12)
        for offset in (-.066,.066):
            rod("Panel screw",(px+length*.10,y+offset,.511),(px+length*.10,y+offset,.515),.003,trim,hull,8)


def glareshield(hull, housing, lip):
    # Capped sections meet the front wall of the cockpit and wrap the instrument backs.
    # The windshield converges in both plan and elevation. Leave room
    # for the recessed track below the glass and the seal at its nose.
    sections = [(3.13,.483,.307,1.044),(3.285,.453,.32,1.032),
                (3.47,.418,.35,.945),(3.665,.365,.354,.812),
                (3.882,.290,.357,.625),(4.036,.211,.36,.505),
                (4.175,.108,.352,.424),(4.228,.038,.344,.38)]
    def arch(x,half,low,high):
        shoulder = [(1,0),(1,.53),(.985,.68),(.949,.79),(.896,.858),
                    (.816,.921),(.717,.96),(.60,.985),(.47,.997),(.32,1)]
        profile = [(-y,z) for y,z in shoulder]+list(reversed(shoulder))
        return [(x,half*y,low+(high-low)*z) for y,z in profile]
    rows = [arch(*s) for s in sections]
    # Lift just the lower corners under the displays. The outer arch still
    # meets the same brow, quarter panels and forward fuselage.
    for row in rows:
        x = row[0][0]
        for j in (0,-1):
            _,y,z = row[j]
            row[j]=(x,y,min(row[1][2]-.012,.622,max(z,.617-.63*max(0,x-3.31))))
    section_strip("Instrument cowl",rows,housing,hull,False)
    brow = [(3.015+.053*abs(y/.483),y*1.026,z) for _,y,z in rows[0][2:-2]]
    rim = [(x-.009,y*.991,z-.022) for x,y,z in brow]
    for i,(a,b) in enumerate(zip(brow,brow[1:])):
        start,end = rows[1][i+2:i+4]
        section_strip("Glareshield return",[[p,q,(q[0],q[1],q[2]-.018),r]
            for p,q,r in [(a,start,rim[i]),(b,end,rim[i+1])]],housing,hull,False)
    conduit("Glareshield rolled edge",brow,.008,lip,hull)
    box("HUD projection housing",(3.159,0,1.042),(.394,.392,.051),housing,hull,radius=.019)
    optic = material("Projector lens",(.066,.127,.103),.42,.135)
    for z,h,r,finish in [(1.063,.011,.142,lip),(1.071,.005,.13,optic)]:
        rod("HUD projector",(3.14,0,z),(3.14,0,z+h),r,finish,hull,48)
    for side in (-1,1):
        y = side*.185
        rod("Projection saddle",(3.184,y,1.061),(3.358,y,1.059),.019,lip,hull,20)
        for x in (3.211,3.33):
            rod("Saddle collar",(x,y,1.061),(x+.017,y,1.061),.021,housing,hull,16)
        conduit("Projector cable",[(3.264,y,1.06),(3.342,y*.82,1.085),
            (3.401,y*.66,1.048),(3.455,y*.61,.987)],.008,lip,hull)
        panel("HUD base gusset",[(2.964,y,1.032),(2.943,y,1.157),
            (3.091,y,1.064),(3.133,y,1.019)],.025,lip,hull,(0,1,0))


def footwells(hull, wall, bezel, trim):
    """Separate anti-skid pans below the MFDs, around the instrument pedestal."""
    rubber = material("Non-skid pedal rubber",(.016,.019,.021),roughness=.92)
    metal = material("Worn stirrup aluminium",(.32,.34,.35),.72,.34)
    box("Seat platform",(1.876,0,.26),(1.347,1,.094),wall,hull)
    box("Forward pressure bulkhead",(3.535,0,.315),(.055,.85,.66),rubber,hull,radius=.022)
    box("Pedestal return",(3.265,0,.312),(.296,.306,.632),wall,hull,radius=.018)
    box("Pedestal lower cover",(3.116,0,.189),(.037,.269,.295),bezel,hull,radius=.018)
    for side in (-1,1):
        def pt(x,y,z):
            return x,side*y,z
        box("Heel pan",pt(3,.218,-.010),(1.07,.445,.054),bezel,hull,radius=.013)
        box("Inboard console wall",pt(2.86,.396,.16),(.81,.181,.28),wall,hull,radius=.024)
        box("Outer knee bolster",pt(3.245,.393,.443),(.261,.108,.36),wall,hull,radius=.042)
        box("Upper pedal shroud",pt(3.229,.248,.625),(.24,.255,.03),bezel,hull,radius=.012)
        box("Recessed rubber foot mat",pt(3.02,.204,.022),(.668,.203,.018),rubber,hull,radius=.008)
        for j in range(8):
            box("Heel runner",pt(3.02,.133+.02*j,.032),(.65,.008,.004),trim,hull,radius=.002)
        conduit("Pedal wiring",[pt(3.15,.352,.52),pt(3.31,.348,.493),
                pt(3.42,.343,.244),pt(3.424,.296,.078)],.009,rubber,hull)
        for y in (.174,.28):
            rod("Rudder pedal yoke",pt(3.397,y,.538),pt(3.248,y,.182),.014,trim,hull)
            rod("Pedal pin",pt(3.248,y-.012,.182),pt(3.248,y+.012,.182),.02,metal,hull,12)
        # A sloping toe plate and transverse treads, visible through the opening.
        profile=[(3.201,.119),(3.195,.11),(3.218,.104),(3.305,.321),(3.28,.327)]
        panel("Toe brake plate",[pt(x,.227,z) for x,z in profile],.116,metal,hull,(0,1,0))
        for i in range(7):
            x,z=3.196+.0118*i,.128+.029*i
            rod("Toe brake tread",pt(x,.169,z),pt(x,.285,z),.009,rubber,hull,8)
        rod("Heel stop",pt(3.184,.166,.112),pt(3.184,.288,.112),.014,trim,hull,14)
        for z in (.085,.287):
            rod("Cover fastener",pt(3.094,.114,z),pt(3.1,.114,z),.005,metal,hull,8)
    for j in range(5):
        box("Pedestal ventilation",(3.096,0,.172+j*.019),(.005,.154,.008),rubber,hull,radius=.002)


def deck(hull, links, dark, wall, cushion, bezel, trim, key, accent, belts):
    footwells(hull, wall, bezel, trim)
    box("Rear equipment shelf", (1.36,0,.661), (.42,.87,.067), wall, hull, radius=.016)
    for side in (-1,1):
        box("Seat rail housing", (1.30,side*.171,.786), (.24,.12,.212), wall, hull, radius=.014)
        box("Rear equipment panel", (1.38,side*.324,.734), (.32,.163,.104), bezel, hull, radius=.018)
        for j in range(6):
            box("Cooling slot", (1.29+j*.033,side*.324,.789), (.014,.104,.006), dark, hull)
        rod("Canopy actuator", (1.25,side*.39,.703), (1.54,side*.393,.617), .023, trim, hull, 12)
    seat(hull, wall, cushion, trim, belts)
    for side in (-1, 1):
        cockpit_console(hull, links, side, wall, bezel, key, accent)
    glareshield(hull, wall, bezel)
    for y in (-.111,.111):
        box("Lower instrument stack",(3.102,y,.478),(.105,.067,.22),wall,hull,radius=.013)


def hud_combiner(hull, frame, glass):
    def point(y, z):
        return (2.98 - (z - 1.035) * 0.26, y, z)

    # Two polished bevels and a darker laminated edge surround the clear aperture.
    def corner(t):
        return ((1-t)**2*.234 + 2*t*(1-t)*.236 + t*t*.222,
                (1-t)**2*1.315 + 2*t*(1-t)*1.327 + t*t*1.332)

    right = [corner(i/8) for i in range(9)]
    crown = [(y, 1.372-.040*(y/.222)**2) for y in (.222*i/32 for i in range(-31,32))]
    outline = [(-.202,1.035), *[(-y,z) for y,z in right], *crown,
               *reversed(right), (.202,1.035)]
    corners = [point(y,z) for y,z in outline]
    rim = material("Optical laminate edge", (.025,.136,.12),.21,.105, alpha=.66)
    facet = material("Polished combiner bevel",(.36,.68,.60),.32,.071,alpha=.48)
    layers = [(-.005,.992),(-.0036,1),(.0036,1),(.005,.992)]
    shell = []
    for depth, scale in layers:
        for y,z in outline:
            x,sy,sz = point(y*scale,1.2+(z-1.2)*scale)
            shell.append((x+depth,sy,sz))
    count = len(outline)
    faces = [tuple(range(count)),tuple(reversed(range(3*count,4*count)))]
    for i in range(3):
        for j in range(count):
            a,b = i*count+j, i*count+(j+1)%count
            faces.append((b,a,a+count,b+count))
    combiner = mesh("HUD combiner glass",shell,faces,glass,hull)
    combiner.data.materials.append(facet)
    combiner.data.materials.append(rim)
    for i,face in enumerate(combiner.data.polygons):
        if i>=2:
            face.material_index = 2 if (i-2)//count == 1 else 1
    display = [(x-.001,y,z) for x,y,z in shell[:count]]
    display_surface("HUDDisplay", display, [(0.5 - y / 0.47, (z - 1.035) / 0.35) for _, y, z in display], glass, hull)
    rod("HUD combiner base", corners[-1], corners[0], 0.011, frame, hull, 12)
    for side in (-1, 1):
        panel("Tapered HUD combiner support", [point(side * y, z) for y, z in
              [(0.201, 1.028), (0.223, 1.029), (0.245, 1.308), (0.227, 1.323)]],
              0.025, frame, hull, (1, 0, 0))
        box("HUD frame mount", (2.995, side * 0.212, 1.037), (0.052, 0.055, 0.029),
            frame, hull, radius=0.011)


def display_surface(name, points, coordinates, glass, hull):
    screen = mesh(name, points, [tuple(range(len(points)))], glass, hull)
    uv = screen.data.uv_layers.new(name="Display")
    for loop in screen.data.loops:
        uv.data[loop.index].uv = coordinates[loop.vertex_index]


def ring(name, p, radius, width, finish, hull):
    vertex = [dial_point(p, r, 2 * pi * i / 36, 0.029)
              for r in (radius - width, radius) for i in range(36)]
    faces = [(i, i + 36, (i + 1) % 36 + 36, (i + 1) % 36) for i in range(36)]
    mesh(name, vertex, faces, finish, hull)


def gauge(hull, animated, point, radius, name, tick_labels, bezel, face, scale, pointer):
    x, y, z = point
    box(name+" mounting plate",(x+.037,y,z),(.073,2.21*radius,2.21*radius),bezel,hull,radius=.011)
    rod(name + " instrument face", (x - 0.021, y, z), (x + 0.027, y, z), radius, face, hull, 40)
    ring(name + " bezel", point, radius * 1.06, radius * 0.15, bezel, hull)
    for i in range(len(tick_labels)):
        a = (i / (len(tick_labels) - 1) * 2 - 1) * 0.75 * pi
        first = dial_point(point, radius * 0.90, a, 0.030)
        end = dial_point(point, radius * 0.78, a, 0.030)
        rod(name + " mark", first, end, 0.0017, scale, hull, 6)
        if i % 2 == 0:
            label(tick_labels[i], dial_point(point, radius * 0.64, a, 0.034), radius * 0.20, scale, hull)
    label(name, (x - 0.033, y, z - radius * 0.36), radius * 0.18, scale, hull)
    rod(name + " needle", (x - 0.037, y, z - radius * 0.13),
        (x - 0.037, y, z + radius * 0.780), radius * 0.022, pointer, animated, 10)
    rod(name + " hub", (x - 0.041, y, z), (x - 0.033, y, z), radius * 0.089, bezel, animated, 16)


def sphere_band(name, center, r, upper, finish, parent):
    x, y, z = center
    steps, segments = 28, 8
    lower, higher = (0, pi / 2) if upper else (-pi / 2, 0)
    vertices = [(x+r*cos(a)*cos(b), y+r*cos(a)*sin(b), z+r*sin(a))
                for a in [lower+(higher-lower)*i/segments for i in range(segments+1)]
                for b in [2*pi*j/steps for j in range(steps)]]
    faces = [(i*steps+j, i*steps+(j+1)%steps, (i+1)*steps+(j+1)%steps, (i+1)*steps+j)
             for i in range(segments) for j in range(steps)]
    mesh(name, vertices, faces, finish, parent, smooth=True)


def attitude(hull, animated, point, bezel, marks, sky, earth, tilt):
    x, y, z = point
    r = .075
    for upper, finish in [(True, sky), (False, earth)]:
        sphere_band("Attitude sky" if upper else "Attitude ground",point,r,upper,finish,animated)
    for degrees in (-30,-20,-10,0,10,20,30):
        a = degrees*pi/180
        span = .94 if degrees==0 else .26 if abs(degrees)==10 else .16
        arc = []
        for i in range(-10,11):
            b = span*i/10
            arc.append((x-r*cos(a)*cos(b),y+r*cos(a)*sin(b),z+r*sin(a)))
        conduit("Pitch line",arc,.00112,marks,animated,6)

    # Align the complete gauge barrel, recessed window and index with the sightline.
    def casing(depth,right,up):
        return (x-depth*cos(tilt)+up*sin(tilt),y-right,z+depth*sin(tilt)+up*cos(tilt))
    profile = [(-.009,.081),(.071,.081),(.088,.073),(.09,.067),
               (.085,.061),(.053,.061),(-.009,.078)]
    rows = [[casing(depth,radius*sin(a),radius*cos(a)) for depth,radius in profile]
            for a in (i*pi/32 for i in range(65))]
    section_strip("Attitude indicator casing",rows,bezel,hull)
    box("Attitude instrument pedestal",(3.133,0,.586),(.038,.177,.169),bezel,hull,radius=.023)
    # Keep the front of the sphere clear of the dark recess behind it.
    rim = material("Attitude datum",(.97,.54,.04),emission=.44)
    for side in (-1,1):
        conduit("Attitude reference",[casing(.081,side*d,h) for d,h in [
            (.063,0),(.025,0),(.012,-.009),(.005,0),(0,0)]],.0018,rim,hull)
        for i in (10,20,30,45,60):
            a = side*i*pi/180
            rod("Bank scale",casing(.091,.068*sin(a),.068*cos(a)),
                casing(.091,.073*sin(a),.073*cos(a)),.0015,marks,hull,6)
    panel("Bank index",[casing(.091,y,z) for y,z in [(-.007,.075),(.007,.075),(0,.061)]],
          .002,marks,hull,(1,0,0))


def compass(hull, animated, point, bezel, face, scale, pointer):
    x, y, z = point
    r = 0.067
    box("Heading instrument pedestal",(x+.039,y,z),(.078,.162,.149),bezel,hull,radius=.016)
    rod("Heading card", (x - 0.021, y, z), (x + 0.018, y, z), r, face, animated, 36)
    ring("Heading bezel", point, r * 1.07, r * 0.14, bezel, hull)
    for i in range(36):
        a = i * pi / 18
        rod("Heading mark", dial_point(point, r * 0.88, a, 0.024),
            dial_point(point, r * (0.73 if i % 3 == 0 else 0.81), a, 0.024), 0.0014, scale, animated, 6)
    for i, text in enumerate("NESW"):
        label(text, dial_point(point, 0.038, i * pi / 2, 0.026), 0.017, scale, animated)
    rod("True heading index", (x-0.032, y, z+r*0.63), (x-0.032, y, z+r*1.06), 0.0026, pointer, hull, 8)


def batch_static_cockpit(children):
    # The three display surfaces retain their mesh names and original UVs.
    isolated = {"ConsoleLeft", "ConsoleRight", "DataDisplay", "HUD combiner glass", "HUDDisplay", "LeftDisplay", "RightDisplay", "LeftDisplayPage", "RightDisplayPage", "Seat headrest",
                "Seat headrest backing", "Reclined seat shell", "Reclined seat pad"}
    groups = defaultdict(list)
    for child in children:
        if child.type == "MESH" and child.name not in isolated and not child.name.startswith("Deck") and len(child.data.materials) == 1:
            groups[child.data.materials[0]].append(child)
    for finish, parts in groups.items():
        if len(parts) < 2:
            continue
        bpy.ops.object.select_all(action="DESELECT")
        for part in parts:
            part.select_set(True)
        bpy.context.view_layer.objects.active = parts[0]
        bpy.ops.object.join()
        parts[0].name = "Cockpit " + finish.name


# Preserve the instrument drawings in one local frame. Transform the seat,
# eye and instruments together, including the centres of articulated controls.
def cockpit(hull, links, pivots, attitude_tilt):
    scale = .90
    origin = Vector((.82, 0, .112))
    local = {key: (Vector(pivot)-origin)/scale for key,pivot in pivots.items()}
    mounts = {key: (link[0], gltf_axes(local[key])) for key,link in links.items()}
    before = set(bpy.data.objects)
    instruments(hull, mounts, local, attitude_tilt)
    size = Matrix.Scale(scale, 4)
    placement = Matrix.Translation(gltf_axes(origin)) @ size
    for part in set(bpy.data.objects)-before:
        if part.type != "MESH":
            continue
        frame = placement if part.parent == hull[0] else size
        part.data.transform(frame @ part.matrix_basis)
        part.matrix_basis = Matrix.Identity(4)
        if "tape_origin" in part:
            pivot = placement @ gltf_axes(part["tape_origin"])
            part.data.transform(Matrix.Translation(-pivot))
            part.location = pivot
            del part["tape_origin"]


def instruments(hull, links, pivots, attitude_tilt):
    from avionics import console_bank, integrated_panel, multifunction_display, pedestal
    existing = set(hull[0].children)
    dark = cabin_material("Non-glare graphite cockpit paint","graphite",.39,.09)
    wall = cabin_material("Graphite avionics housings","graphite",.32,.18)
    cushion = cabin_material("Seat upholstery","fleece",.245,relief=1.05)
    bezel = material("Instrument bezel", (0.053, 0.059, 0.068), 0.15, roughness=0.58)
    trim = material("Machined control panel trim", (0.14, 0.145, 0.158), 0.35, roughness=0.48)
    belts = cabin_material("Seat harness webbing","webbing",.143)
    accent = material("Guarded control cap", (0.44, 0.080, 0.052), roughness=0.48)
    key = material("Molded cockpit switches", (0.135, 0.143, 0.152), roughness=0.67)
    face = material("Instrument dial", (0.016, 0.024, 0.023), emission=0.2)
    scale = material("Instrument phosphorescent paint", (0.71, 0.76, 0.58), emission=0.48)
    pointer = material("Instrument pointer", (0.92, 0.60, 0.23), emission=0.65)
    sky = material("Attitude indicator sky", (0.082, 0.21, 0.39), emission=0.24)
    earth = material("Attitude indicator ground", (0.27, 0.115, 0.056), emission=0.24)
    deck(hull, links, dark, wall, cushion, bezel, trim, key, accent, belts)
    hud_combiner(hull, bezel, material("HUD optical glass", (0.09, 0.24, 0.18), roughness=0.10, alpha=0.085))
    display_glass = material("Avionics screen glass", (0.011, 0.021, 0.022), roughness=0.31)
    cap = cabin_material("Pad printed soft touch caps","graphite",.024,.03)
    ivory = material("Electroluminescent legends",(.78,.85,.79),roughness=.51,emission=.55)
    amber = material("Yellow anodized guard",(.91,.54,.045),.33,roughness=.43)
    for side in (-1,1):
        console_bank(hull, side, dark, trim, key, ivory, amber)
    integrated_panel(hull, dark, key, ivory, trim, display_glass)
    pedestal(hull, links, dark, cap, scale, trim, display_glass, pointer)
    multifunction_display(hull, "LeftDisplay", 0.294, dark, display_glass, key, bezel, ivory)
    multifunction_display(hull, "RightDisplay", -0.294, dark, display_glass, key, bezel, ivory)
    for name, title, labels, radius in [
        ("AirspeedNeedle", "TAS KT", [str(i) for i in range(0, 801, 100)], 0.061),
        ("AltitudeNeedle", "MSL ×1000 FT", [str(i) for i in range(0, 51, 5)], 0.061),
        ("PowerNeedle", "PWR %", [str(i) for i in range(0, 101, 10)], 0.034),
    ]:
        gauge(hull, links[name], pivots[name], radius, title, labels, bezel, face, scale, pointer)
    attitude(hull, links["AttitudeSphere"], pivots["AttitudeSphere"], bezel, scale, sky, earth, attitude_tilt)
    compass(hull, links["HeadingRose"], pivots["HeadingRose"], bezel, face, scale, pointer)
    from cassette import cassette
    cassette(hull)
    batch_static_cockpit([part for part in hull[0].children if part not in existing])
