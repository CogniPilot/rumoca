"""Variable-area exhaust with a stationary hinge ring and recessed burner."""
from math import cos, pi, sin

from airframe_mesh import node, loft, material, mesh, rod


def duct(name, profile, finish, parent, flutes=0):
    # Increasing axial stations face into the duct. A radial step down faces aft.
    n = 96
    vertices = []
    for x, r in profile:
        for i in range(n):
            angle = i * 2*pi/n
            radius = r + flutes*cos(32*angle)
            vertices.append((x,radius*cos(angle),-.11+radius*sin(angle)))
    faces = []
    for row in range(len(profile)-1):
        for i in range(n):
            a, b = row*n+i, row*n+(i+1)%n
            faces.append((a,a+n,b+n,b))
    return mesh(name,vertices,faces,finish,parent,smooth=True)


def burner(parent,steel,dark):
    ceramic = material("Nozzle ceramic liner", (.80,.765,.707), .035,.63)
    soot = material("Carbon-stained duct", (.049,.037,.029),.26,.74)
    hot = material("Burner light", (.047,.022,.012), .12,.61)
    duct("Ceramic liner",[(-6.875,.45),(-6.804,.437),(-6.76,.44),
          (-6.48,.442),(-6.4,.433),(-6.12,.433)],ceramic,parent,.003)
    duct("Duct sleeve",[(-6.14,.435),(-6.06,.427),(-5.68,.427),(-5.45,.418)],soot,parent,.004)
    for i in range(8):
        x = -6.82+.142*i
        r = .439 - .0021*i
        duct("Liner ribs",[(x,r+.009),(x+.009,r-.006),(x+.017,r-.006),
             (x+.032,r+.009)],soot if i in (0,5,7) else ceramic,parent)
    # A lit annulus behind the radial hardware leaves the centre cone visible.
    duct("Nozzle interior",[(-5.48,.43),(-5.44,.29),(-5.49,.102)],hot,parent)
    loft("Exhaust cone",[(-5.94,.032,.032,-.11),(-5.875,.067,.067,-.11),
         (-5.74,.096,.096,-.11),(-5.48,.124,.124,-.11)],soot,parent)
    for i in range(8):
        a = 2*pi*i/8
        def point(x,r,t):
            return x, r*cos(t), -.11+r*sin(t)
        rod("Duct stay",point(-5.81,.119,a),point(-5.78,.429,a),.008,dark,parent,8)
    for i, (x,r) in enumerate([(-5.83,.124),(-5.8,.24),(-5.8,.355),(-5.78,.415)]):
        profile = [(x-.014*cos(j*pi/4),r+.011*sin(j*pi/4)) for j in range(9)]
        duct("Burner ring",profile,steel if i in (0,2) else dark,parent)
    return ceramic


COUNT = 15
PITCH = 2*pi/COUNT
HINGE = -6.81


def tile_point(angle, axial, radius):
    return HINGE-axial, radius*cos(angle), -.11+radius*sin(angle)


def feather(index, parent, metal, ceramic, stop):
    # Each cover and seal pivots around its own tangent to the stationary collar.
    seal = index%2 == 1
    angle = PITCH*index/2
    pivot = node(f"NozzleLeaf_{index:02d}", tile_point(angle,0,.534))
    pivot[0].parent = parent[0]
    # Local glTF axes after export. All leaves share a single Modelica readout.
    pivot[0]["rumocaHinge"] = {"signal": "nozzleOpening", "angle": stop,
                                "axis": [-sin(angle), -cos(angle), 0.]}
    vertices, colors, faces = [], [], []
    liner = []

    def surface(profile, edges):
        # Follow a section out to the exit lip and return along its inner liner.
        start, count = len(vertices), len(edges)
        for row, (s,r,span,shade) in enumerate(profile):
            for i,(u,lift) in enumerate(edges):
                edge = abs(u)
                fold = lift if row < (7 if seal else 14) else -lift*.35
                inset = .022*max(0, (edge-.67)/.33) if s>.505 and not seal else 0
                radius = r+fold-.045*(max(0,s)/.56)**1.4
                # A seal must still overlap both feathers at full dilation.
                # Its free end fans out under their scalloped tips.
                overlap = .24*min(1,max(0,(s-.30)/.20)) if seal else 0
                theta = angle+u*(span+overlap)*PITCH
                vertices.append(tile_point(theta,s-inset,radius))
                tint = .93+.045*cos(index*5.6)
                inside = row >= (8 if seal else 15)
                if inside:
                    shade_value = .58+.42*shade
                elif seal:
                    shade_value = shade*((.34 if row<8 else .92)+.07*cos(42*u))
                else:
                    shade_value = shade*(.72 if edge>.94 else 1)*(.86+.12*cos(5*s))
                colors.append((shade_value*tint,shade_value*.96,shade_value*(.91+.06*cos(s*16)),1))
                if row and i:
                    a = start+(row-1)*count+i-1
                    if inside:
                        liner.append(len(faces))
                    faces.append((a,a+count,a+count+1,a+1))
        if len(profile) == 4:
            return
        # Close the sides along the thickness, keeping the pressed sheet hollow.
        for i in (0,count-1):
            contour = tuple(start+j*count+i for j in range(len(profile)))
            faces.append(contour if i else contour[::-1])

    if seal:
        # Sliding, dark oxidised strips underneath the scallops of both covers.
        layers = [(0,.519,.21,.4),(.088,.51,.21,.34),(.45,.404,.21,.25),
                  (.509,.386,.22,.45),(.521,.382,.25,.33),(.539,.378,.25,.57),
                  (.547,.374,.25,.23),(.551,.361,.25,.43),(.532,.355,.25,.88),
                  (.496,.358,.25,.91),(.28,.385,.24,.85),(.052,.429,.22,.9),
                  (0,.429,.22,.91)]
        edges = [(i/6,.0023*cos(pi*i)) for i in range(-6,7)]
    else:
        layers = [(-.012,.536,.471,.50),(.006,.545,.473,.71),(.027,.545,.476,.91),
                  (.053,.54,.48,.96),(.182,.512,.481,1),(.407,.453,.479,.93),
                  (.476,.43,.479,.81),(.478,.428,.439,.74),(.491,.424,.37,.79),
                  (.51,.419,.351,.89),(.54,.407,.36,.64),(.552,.398,.37,.7),
                  (.557,.39,.36,.52),(.56,.376,.37,.87),(.551,.368,.39,.55),
                  (.534,.367,.40,.98),(.517,.37,.406,.89),(.50,.372,.407,.53),
                  (.48,.374,.41,.56),(.47,.375,.409,.95),(.39,.383,.41,1),
                  (.374,.385,.41,.87),(.37,.385,.41,.53),(.355,.386,.41,.92),
                  (.27,.396,.42,.93),(.26,.397,.42,.61),(.25,.398,.42,.80),
                  (.18,.408,.42,.94),(.14,.414,.42,.53),(.124,.414,.42,.57),
                  (.115,.416,.42,.94),(.044,.432,.42,.81),(-.012,.441,.42,.65)]
        edges = [(-1,-.011),(-.989,-.004),(-.94,0),(-.82,.001),(-.48,.002),
                 (-.25,.004),(0,.006),(.25,.004),(.48,.002),(.82,.001),
                 (.94,0),(.989,-.004),(1,-.011)]
    surface(layers, edges)
    if not seal:
        # Recessed ends, raised lugs and a worn pivot plate at the root.
        for left in (-.26,.26):
            for base, radius, slope, size in [(.041,.541,.175,.049),(.415,.451,.33,.049)]:
                plate = [(base+a*size,radius+lift-slope*a*size,.042,shade)
                         for a,lift,shade in [(0,.001,.37),(.09,.006,.68),
                         (.84,.006,.58),(1,.001,.28)]]
                surface(plate,[(left/.042+u,0) for u in (-1,1)])
    shell = mesh("Sliding seal" if seal else "Nozzle feather",vertices,faces,metal,pivot,True)
    shell.data.materials.append(ceramic)
    for face in liner:
        shell.data.polygons[face].material_index = 1
    color = shell.data.color_attributes.new(name="Heat tint",type="FLOAT_COLOR",domain="POINT")
    for v,rgba in zip(color.data,colors,strict=True):
        v.color = rgba


def nozzle(parent, steel, dark, stop):
    ceramic = burner(parent,steel,dark)
    metal = material("Heat-tinted titanium", (.245,.232,.218), .91,.28)
    duct("Nozzle hinge", [(-6.58,.551),(-6.67,.567),(-6.786,.558),(-6.79,.541),
          (-6.79,.457),(-6.759,.437)],metal,parent)
    duct("Collar groove",[(-6.712,.565),(-6.735,.564)],dark,parent)
    duct("Hinge bead",[(-6.765,.56),(-6.772,.563),(-6.789,.562),(-6.796,.552)],steel,parent)
    for i in range(2*COUNT):
        feather(i,parent,metal,ceramic,stop)
        angle = PITCH*i/2
        rod("Hinge pin",tile_point(angle,-.043,.555),tile_point(angle,-.043,.566),.006,steel,parent,8)


def blade_row(parent, name, count, finish, radius, sign, swept):
    """Cambered foils at rest, same moving hub and streaks at high shaft speed."""
    vertices, faces, colors = [], [], []
    pitch = 2*pi/count
    for i in range(count):
        a = pitch*i
        start = len(vertices)
        for span in [0, .18, .5, .82, 1]:
            r = radius*(.248+.752*span)
            skew = sign*(.45*span-.86*span*span)*pitch
            for chord in (0, .12, .48, .88, 1):
                sweep = 1 if swept else .83-.19*span
                t = a + skew + sweep*(chord-.5)*pitch
                depth = .012*span + (.052-.031*span)*(.5-chord)
                if swept:
                    depth = .010*span+.0035*sin(chord*pi)
                else:
                    depth += sin(pi*chord)*.009
                vertices.append((sign*depth,r*cos(t),r*sin(t)))
                if swept:
                    # A shutter smears each leading edge into the blade behind it.
                    # Keep the darker passages between blades and hub reflections.
                    edge = cos(2*pi*(chord-.16))
                    shade = (.38+.16*edge+.073*cos(a*3)+.045*cos(a*4+span*3)
                             +.026*sin(a*7+span*6))*(.66+.46*span)
                else:
                    shade = .26+.26*(1-chord)+.19*span+.15*cos(a*3)
                    if chord <= .12:
                        shade += .35
                colors.append((.89*shade,.94*shade,shade,1))
        for j in range(4):
            for k in range(4):
                b = start+j*5+k
                face = b,b+5,b+6,b+1
                faces.append(face if sign>0 else face[::-1])
    # Rows are built around their own link pivots, in unrotated FLU.
    result = mesh(name,vertices,faces,finish,(parent[0],parent[1]*0),smooth=True)
    color = result.data.color_attributes.new(name="Blade tint",type="FLOAT_COLOR",domain="POINT")
    for vertex,tint in zip(color.data,colors,strict=True):
        vertex.color = tint
    result.data.color_attributes.active_color = color
    if swept:
        result.scale = (.00001,)*3


def rotors(links):
    alloy = material("Fan titanium", (.46,.47,.50),.33,.39)
    rim = material("Fan casing",(.086,.09,.098),.27,.56)
    mark = material("Spinner stripe",(.84,.80,.69),.15,.47)
    for name,n,r,sign in [("Fan",22,.305,1),("Turbine",32,.428,-1)]:
        for swept in [False,True]:
            suffix = "_Swept" if swept else "_Sharp"
            blade_row(links[name],name+suffix,n,alloy,r,sign,swept)
    fan = links["Fan"][0],links["Fan"][1]*0
    loft("Intake spinner",[(-.041,.086,.086,0),(.024,.087,.087,0),
         (.068,.079,.079,0),(.109,.055,.055,0),
         (.131,.024,.024,0),(.135,.008,.008,0)],rim,fan)
    # Short witness stripe makes shaft rotation legible during start and coast.
    for j in range(13):
        def stripe(k):
            t = k/13
            r = .015+.044*t
            a = -3.3*t
            return .139-.043*t*t, r*cos(a),r*sin(a)
        rod("Spinner mark",stripe(j),stripe(j+1),.004,mark,fan,8)
    for i in range(8):
        a = 2*pi*i/8
        rod("Spinner fastener",(.024,.084*cos(a),.084*sin(a)),
            (.033,.088*cos(a),.088*sin(a)),.003,alloy,fan,8)
