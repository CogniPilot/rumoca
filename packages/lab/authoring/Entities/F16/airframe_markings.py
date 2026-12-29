"""Flush projected stencils on the forward fuselage and the vertical tail."""
from math import cos, sin, pi

from airframe_mesh import material, mesh, rod, section_strip


def tail_code(tail, ink):
    """Draw squared military lettering with a common eight-unit cap height."""
    def polygon(name, origin, spacing, points):
        x,z,w,h = origin
        tail.polygon(name,x,z,[((a+spacing)*w,b*h) for a,b in points],ink,.003)

    def stroke(name, origin, offset, outer, inner):
        for i in range(len(outer)-1):
            polygon(name,origin,offset,[outer[i],outer[i+1],inner[i+1],inner[i]])

    # Five strokes to a cap height. The I is the straight block I with the
    # same weight as the uprights of the N.
    code = -5.848,1.896,.071,.064
    upright = [(0,0),(1.58,0),(1.58,8),(0,8)]
    polygon("Tail code I",code,-4.57,upright)
    polygon("Tail code N",code,-1.76,upright)
    polygon("Tail code N",code,2.99,upright)
    polygon("Tail code N",code,-1.76,[(0,8),(1.64,8),(6.33,0),(4.69,0)])

    serial = -5.471,1.415,.045,.043
    outer = [(0,1.46),(0,6.54),(1.46,8),(4.54,8),(6,6.54),
             (6,1.46),(4.54,0),(1.46,0),(0,1.46)]
    inner = [(1.45,2.03),(1.45,5.97),(2.03,6.55),(3.97,6.55),(4.55,5.97),
             (4.55,2.03),(3.97,1.45),(2.03,1.45),(1.45,2.03)]
    stroke("Number zero",serial,-9.32,outer,inner)
    polygon("Number one",serial,-2.12,[(0,6.58),(1.5,8),(3,8),(3,6.58)])
    polygon("Number one",serial,-.62,[(0,0),(1.5,0),(1.5,6.58),(0,6.58)])
    stroke("Number six",serial,2.08,outer[:5],inner[:5])
    stroke("Number six",serial,2.08,[(0,1.46),(0,3.7),(1.46,5.14),(4.54,5.14),
           (6,3.7),*outer[5:]],[(1.45,2.03),(1.45,3.14),(2.03,3.69),(3.97,3.69),
           (4.55,3.14),*inner[5:]])
    tail.text("RS",serial[0]+tail.side*.554,1.686,.195,.138,ink,.003)
    tail.text("SIM",serial[0]+tail.side*.554,1.494,.2,.114,ink,.003)


def rounded(w,h,r):
    corners = [(w-r,h-r),(-w+r,h-r),(-w+r,-h+r),(w-r,-h+r)]
    return [(u+r*cos(a),v+r*sin(a)) for i,(u,v) in enumerate(corners)
            for a in ((i+j/4)*pi/2 for j in range(5))]


def forward_markings(nose, ink, muted, chalk):
    side = nose.side
    def shaft(w,h):
        nose.plaque("Rescue shaft",3.976,.282,w,h,ink)
    def head(w,h,finish,lift):
        nose.polygon("Rescue point",3.743,.282,
                     [(0,-h),(side*w,0),(0,h)],finish,lift)
    shaft(.486,.108)
    head(.179,.089,ink,.0045)
    nose.plaque("Rescue inset",3.968,.282,.456,.085,muted,.0055)
    head(.154,.071,muted,.0055)
    nose.text("RESCUE",3.973,.282,.358,.053,ink,.007)
    nose.polygon("Canopy release hatch",3.431,.282,rounded(.077,.082,.022),ink)
    nose.polygon("Canopy release door",3.431,.282,rounded(.071,.076,.018),muted,.006)
    for r,lift,mat in [(.034,.008,ink),(.026,.010,chalk),(.019,.012,muted)]:
        nose.polygon("Release button",3.433,.279,rounded(r,r,r),mat,lift)
    for i,(line,width) in enumerate([("1. PUSH BUTTON TO OPEN DOOR",.65),
                                     ("2. PULL RING OUT 6 FEET TO",.596),
                                     ("JETTISON CANOPY",.407)]):
        nose.text(line,3.018+side*(width-.65)*.425,.365-i*.037,width*.85,.022,ink,.004)
    for w,h,lift,mat in [(.156,.135,.003,ink),(.144,.124,.005,muted),
                         (.117,.102,.007,ink),(.108,.092,.009,muted)]:
        nose.polygon("Seat warning",1.987,.429,[(-w,h*.64),(w,h*.64),(0,-h*1.14)],mat,lift)
    nose.text("DANGER",1.987,.547,.157,.027,ink,.011)
    nose.text("EJECTION",1.987,.449,.124,.021,ink,.011)
    nose.text("SEAT",1.987,.414,.066,.023,ink,.011)
    nose.text("016",4.789,.008,.267,.135,ink,.003)
    nose.text("STATIC",4.792,.109,.12,.021,ink,.003)
    nose.polygon("Probe base",4.722,.213,rounded(.131,.037,.025),ink)
    nose.polygon("Probe foundation",4.722,.213,rounded(.127,.033,.021),muted,.006)
    point = nose.bvh.ray_cast((-4*side,4.735,.214),(side,0,0))[0]
    y = -point.x
    # The mounting boss slopes out of the skin. The stem runs parallel to X.
    rod("Probe boss",(4.681,y-.022*side,.213),(4.722,y+.048*side,.213),.026,muted,nose.body,24)
    rod("Air data sleeve",(4.708,y+.048*side,.213),(4.797,y+.048*side,.213),.017,muted,nose.body,24)
    rod("Air data tip",(4.798,y+.048*side,.213),(4.955,y+.048*side,.213),.008,ink,nose.body,16)


def port_recess(nose, ink, mount):
    """Form a tapered raised blister with an oblique, rolled aperture."""
    black = material("Port shadow",(.007,.008,.009),.06,.65)
    metal = material("Port blast shield",(.154,.154,.148),.58,.385)
    lip = material("Scuffed blast shield",(.292,.292,.263),.65,.34)
    mx,my,mz = mount
    def shell(x,z,lift):
        hit = nose.bvh.ray_cast((-4,x,z),(1,0,0))[0]
        return x,-hit.x+lift,z
    def ring(x,w,h,lift):
        for i in range(64):
            t = pi*i/32
            yield shell(mx+x+w*cos(t),mz+h*sin(t),lift)
    def throat(x,y,w,d,h):
        # The lip runs obliquely across the cheek. Round it back into the
        # circular inner wall around the mount, leaving the tip recessed.
        for i in range(64):
            t = pi*i/32
            yield mx+x+w*cos(t),my+y-d*cos(t),mz+h*sin(t)
    rows = [
        ring(-.135,.460,.120,.003),ring(-.110,.418,.115,.009),
        ring(-.063,.302,.101,.027),
        throat(-.029,.003,.209,.064,.087),
        throat(-.014,.012,.150,.064,.071),
        throat(-.014,.011,.143,.064,.064),
        throat(-.016,.005,.140,.064,.061),
        throat(-.036,-.006,.124,.062,.057),
        throat(-.112,-.014,.041,.054,.051),
        throat(-.166,0,0,.050,.050)]
    floor = list(ring(-.02,.183,.074,.005))
    mesh("Port well",[shell(mx-.02,mz,.005),*floor],
         [(0,i+1,(i+1)%64+1) for i in range(64)],black,nose.body)
    vertices = [p for section in rows for p in section]
    faces = []
    for j in range(len(rows)-1):
        for i in range(64):
            a,b=j*64+i,j*64+(i+1)%64
            faces.append((a,a+64,b+64,b))
    faces.append(tuple(range(len(vertices)-64,len(vertices))))
    guard = mesh("Recessed port fairing",vertices,faces,metal,nose.body,True)
    guard.data.materials.append(lip)
    guard.data.materials.append(black)
    for face in guard.data.polygons:
        face.material_index = 2 if face.index>=6*64 else int(4*64<=face.index<6*64)
    for x in (.752,.635):
        for width, height, mat, lift in ((.046,.081,metal,.004),(.034,.07,black,.006)):
            nose.polygon("Curved extractor",x,.432,
                         [(u-.27*v,v) for u,v in rounded(width,height,.025)],mat,lift)
    nose.text("CAUTION",1.043,.583,.179,.022,ink,.005)
    for i in range(14):
        a=i*pi/7
        x,z=mx-.135+.438*cos(a),mz+.115*sin(a)
        rod("Shield fastener",shell(x,z,.005),shell(x,z,.013),.0043,ink,nose.body,8)
