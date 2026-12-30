"""Swept skin surfaces and fixed panel details for the F-16 exterior."""
from bisect import bisect_right
from math import cos, pi, sin, sqrt

import bmesh
import bpy
from mathutils.bvhtree import BVHTree

from airframe_mesh import blend_sections, material, mesh, panel, rod, section_strip


def foil(name, stations, finish, parent, side=1, vertical=False, joint=None):
    """Build a closed foil from span, leading edge, trailing edge, height and thickness."""
    steps = 24
    profile = [(1 - cos(pi * i / steps)) / 2 for i in range(steps + 1)]
    lower = profile[::-1] if joint == "wing" else profile[-2::-1] if joint == "rear" else profile[:0:-1]
    profile = [(t, 1) for t in profile] + [(t, -1) for t in lower]
    count = len(profile)
    spans = list(blend_sections(stations, subdivisions=3))
    points = []
    for width, leading, trailing, centre, thickness in spans:
        for chord, surface in profile:
            forward = leading + chord * (trailing - leading)
            # Thin rounded leading edge and a tapered, nearly sharp trailing edge.
            section = 5 * (0.2969 * sqrt(chord) - 0.1260 * chord - 0.3516 * chord**2
                           + 0.2843 * chord**3 - 0.1015 * chord**4)
            if joint == "wing":
                section = max(section, .26 if chord < .5 else .23)
            elif joint == "front":
                section = max(section, .36 * chord)
            elif joint == "rear":
                section = max(section, .36 * (1 - chord))
            if joint=="wing" and forward>1.12:
                # The strake blends into the cheek as a narrow leading edge.
                fade = min(1,(forward-1.12)/3.54)
                camber = centre-.137*fade
                section *= (1-.62*fade)*min(1,sqrt(chord)*5+.028)
            else:
                camber = centre
            z = camber + surface * thickness * section
            points.append((forward, z, side * width) if vertical else (forward, side * width, z))
    faces = [tuple(range(count)), tuple(range(len(points) - count, len(points)))]
    for station in range(len(spans) - 1):
        root = station * count
        for offset in range(count):
            i = root + offset
            j = root + (offset + 1) % count
            faces.append((i, j, j + count, i + count))
    surface = mesh(name, points, faces, finish, parent, smooth=True)
    normals = bmesh.new()
    try:
        normals.from_mesh(surface.data)
        bmesh.ops.recalc_face_normals(normals, faces=list(normals.faces))
        normals.to_mesh(surface.data)
    finally:
        normals.free()
    return surface



def wingtip(side, label, body, paint, alloy, dark, lens):
    """Empty rail with an inset outboard channel and a rounded leading cover."""
    def p(x, width, z):
        return (x, side * width, .104 + .015 * (x + 2.6) + z)

    def ring(x, inner, outer, upper, lower):
        # Rounded rectangle with flat lands for the cover and its two lips.
        radius = min(.018, .45 * (outer - inner), .45 * (upper - lower))
        corners = [(outer-radius,upper-radius), (inner+radius,upper-radius),
                   (inner+radius,lower+radius), (outer-radius,lower+radius)]
        return [p(x, y+radius*cos(a), z+radius*sin(a))
                for i,(y,z) in enumerate(corners)
                for a in ((i+j/4)*pi/2 for j in range(5))]

    stations = [(-1.633,4.889,4.904,.001,-.006), (-1.646,4.867,4.916,.017,-.021),
                (-1.691,4.849,4.939,.035,-.039), (-1.765,4.842,4.970,.048,-.048),
                (-1.885,4.840,4.979,.055,-.055), (-2.026,4.838,4.958,.058,-.058),
                (-3.785,4.838,4.958,.058,-.058), (-3.91,4.843,4.957,.053,-.053),
                (-3.992,4.854,4.945,.041,-.041), (-4.041,4.87,4.906,.029,-.029)]
    base = section_strip("Tip rail "+label, [ring(*s) for s in stations], paint, body)
    parts = (base, body[1])
    for face in (1, -1):
        def flange(x, w, z, r):
            return ring(x, w, 4.983, z*face+r, z*face-r)
        lip = [flange(-1.88,4.968,.043,.008), flange(-2.04,4.936,.046,.012),
               flange(-3.77,4.936,.046,.012), flange(-3.929,4.953,.04,.009)]
        section_strip("Rail flange", lip, paint, parts)
        rod("Slide edge",p(-2.01,4.978,.034*face),p(-3.838,4.978,.034*face),.003,alloy,parts,8)
    section_strip("Channel lining", [ring(x,4.952,4.959,.036,-.036) for x in (-2.018,-3.869)],
                  dark, parts, smooth=False)
    for x in (-2.175,-2.85,-3.578):
        section_strip("Recessed shoe", [ring(a,4.957,4.972,.019,-.019) for a in (x,x-.084)],
                      alloy, parts, smooth=False)
    for x in (-1.86,-2.37,-2.989,-3.665,-3.831):
        rod("Captive fastener", p(x,4.906,.049),p(x,4.906,.060),.007,alloy,parts,8)
    for x in (-2.08,-2.21,-2.336,-2.50,-2.79,-2.98,-3.18,-3.38,-3.58,-3.77):
        rod("Channel rivet",p(x,4.957,.013),p(x,4.963,.013),.0035,alloy,parts,6)
    # A small lens above the forward cover, with a separate dark gasket.
    rod("Lamp bezel",p(-2.06,4.913,.051),p(-2.06,4.913,.065),.036,dark,parts,24)
    rings = [[p(-2.06+r*cos(t),4.913+r*sin(t),z)
              for t in (i*pi/12 for i in range(24))]
             for r,z in ((.031,.065),(.029,.074),(.024,.079),(.014,.082),(.004,.083))]
    section_strip("Navigation lens "+label, rings, lens, parts)
    rod("Static wick mount",p(-3.69,4.53,.019),p(-3.83,4.53,.019),.012,paint,parts,10)
    rod("Discharger",p(-3.826,4.53,.019),p(-4.036,4.53,.019),.004,dark,parts,8)
    return base


def wing(side, name, finish, body, links):
    # Cut one wing section at both Rig axes. A small overlap at the joints
    # keeps the hinge barrels covered through the full deflection range.
    def profile(width):
        center = .18 - .022 * (width - 1.15)
        leading = .22 - .82 * (width - 1.41)
        front = leading - .75
        rear = -2.88 - .17 * (width - 1.15)
        return center, leading, front, rear, .235 - .041 * (width - 1.15)

    fixed = [(.57, 4.7, -4.85, .20, .45), (.83, 3.61, -4.84, .195, .38),
             (1.03, 1.84, -4.72, .19, .30), (1.15, 1.13, -4.62, .18, .26)]
    for span in (1.16, 1.32, 1.41, 1.42, 1.56, 2.25, 3.1, 3.71, 3.72, 4.32, 4.86):
        z, leading, front, rear, thickness = profile(span)
        nose = {1.16: 1.09, 1.32: .46, 1.41: .22}.get(span, front + .045)
        aft = rear - .055 if span <= 3.71 else -3.78
        fixed.append((span, nose, aft, z, thickness))
    # The strake and inner wing stay with the fuselage during a separation.
    # Split on the same station so the closed panels share a perimeter.
    split = next(i for i, row in enumerate(fixed) if row[0] == 1.42)
    stub = foil("Wing glove " + name, fixed[:split+1], finish, body, side, joint="wing")
    wing = foil("Blended wing " + name, fixed[split:], finish, body, side, joint="wing")
    rib = material("Exposed wing rib", (.062,.058,.052), .45, .66)
    for part, cap in ((stub,1), (wing,0)):
        part.data.materials.append(rib)
        part.data.polygons[cap].material_index = 1
        part.data.polygons[cap].use_smooth = False
    forward, aft = [], []
    for span in (1.41, 2.25, 3.1, 3.71, 4.32, 4.86):
        z, leading, front, _, thickness = profile(span)
        forward.append((span, leading, front - .045, z, thickness * .64))
    for span in (1.154, 1.6, 2.25, 3.1, 3.716):
        z, _, _, rear, thickness = profile(span)
        aft.append((span, rear + .045, -3.78, z, thickness * .64))
    foil("Leading edge flap " + name, forward, finish, links["LeadingEdge" + name], side, joint="front")
    foil("Flaperon " + name, aft, finish, links["Flaperon" + name], side, joint="rear")
    stabilator = links["Stabilator" + name]
    foil("Stabilator " + name, [
        (1.121, -4.667, -7.18, .065, .173), (1.25,-4.77,-7.208,.033,.164),
        (2.79,-6.105,-7.241,-.347,.086), (2.983,-6.305,-7.07,-.395,.060),
        (3.014,-6.345,-6.995,-.403,.047)
    ], finish, stabilator, side)
    for span,x,z in ((2.696,-7.19,-.325),(2.893,-7.104,-.372),(2.981,-7.043,-.395)):
        rod("Tail discharger",(x,side*span,z),(x-.157,side*span,z),.004,finish,stabilator,8)


def tail(finish, body, links, pivot, axis):
    # One straight swept hinge line for the fixed fin and the rudder.
    def hinge(z):
        return pivot[0]+(z-pivot[2])*axis[0]/axis[2]
    stations = [(1.12,-4.12,-6.90,.24),(1.37,-4.39,-7.01,.23),
                (2.24,-5.33,-7.41,.19),(3.21,-6.38,-7.80,.135),
                (3.53,-6.72,-7.93,.115)]
    foil("Swept fixed fin",[(z,leading,hinge(z),0,thick) for z,leading,_,thick in stations],
         finish,body,vertical=True)
    foil("Rudder skin",[(z,hinge(z)-.013,trailing,0,thick*.60) for z,_,trailing,thick in stations],
         finish,links["Rudder"],vertical=True)
    panel("Vertical tail cap",[(-6.67,0,3.51),(-7.93,0,3.51),(-7.92,0,3.64),
                               (-6.74,0,3.64)],.068,finish,body,(0,1,0))
    for side in (-1,1):
        rod("Fin static wick",(-7.87,side*.03,3.59),(-8.04,side*.03,3.59),.006,finish,body,8)


def service_panels(stations, finish, parent):
    surface = list(blend_sections(stations))
    offsets = [station[0] for station in surface]

    def skin(x, angle):
        index = min(len(surface) - 2, bisect_right(offsets, x) - 1)
        left, right = surface[index:index + 2]
        t = (x - left[0]) / (right[0] - left[0])
        width, height, centre = [a + t * (b - a) for a, b in zip(left[1:], right[1:], strict=True)]
        return x, (width + 0.0025) * cos(angle), centre + (height + 0.0025) * sin(angle)

    points, faces = [], []
    for side in (1, -1):
        for xmin, xmax, low, high in [(-4.35, -3.68, 0.39, 0.67),
                                     (-5.58, -4.99, -0.31, -0.12)]:
            outline = [(xmin, low), (xmax, low), (xmax, high), (xmin, high)]
            for start, end in zip(outline, outline[1:] + outline[:1], strict=True):
                longitudinal = start[1] == end[1]
                first = len(points)
                for index in range(7):
                    t = index / 6
                    x, angle = (a + t * (b - a) for a, b in zip(start, end, strict=True))
                    angle = angle if side == 1 else pi - angle
                    for edge in (-1, 1):
                        points.append(skin(x + (0 if longitudinal else edge * 0.003),
                                           angle + (edge * 0.004 if longitudinal else 0)))
                faces.extend((i, i+1, i+3, i+2) for i in range(first, first + 12, 2))
    mesh("Flush service panel seams", points, faces, finish, parent)

class Stencils:
    """Project two-dimensional artwork onto a named side of the airframe."""

    def __init__(self, name, side, body):
        self.side, self.body = side, body
        self.tag = " port" if side > 0 else " starboard"
        surface = bpy.data.objects[name].data
        self.bvh = BVHTree.FromPolygons([v.co for v in surface.vertices],
                                       [face.vertices[:] for face in surface.polygons])

    def draw(self, name, x, z, points, triangles, finish, lift=.004):
        projected, faces, indices = [], [], {}

        def project(point):
            if point in indices:
                return indices[point]
            u, v = point
            station = x - self.side*u
            p = self.bvh.ray_cast((-4*self.side,station,z+v),(self.side,0,0))[0]
            if p is None:
                raise ValueError(f"{name} clear of skin at {station}, {z+v}")
            indices[point] = len(projected)
            projected.append((station, -p.x+self.side*lift, z+v))
            return len(projected)-1

        def triangle(a, b, c):
            # Keep long strokes flush even across tightly curved skin.
            edges = [(a,b,c),(b,c,a),(c,a,b)]
            def length(edge):
                p,q,_ = edge
                return (p[0]-q[0])**2+(p[1]-q[1])**2
            a,b,c = longest = max(edges,key=length)
            if length(longest) > .065**2:
                m = ((a[0]+b[0])*.5, (a[1]+b[1])*.5)
                triangle(a,m,c)
                triangle(m,b,c)
                return
            if (b[0]-a[0])*(c[1]-a[1]) < (c[0]-a[0])*(b[1]-a[1]):
                b,c = c,b
            faces.append((project(a),project(b),project(c)))

        for a,b,c in triangles:
            triangle(points[a],points[b],points[c])
        return mesh(name+self.tag, projected, faces, finish, self.body, smooth=True)

    def polygon(self, name, x, z, points, finish, lift=.004):
        return self.draw(name,x,z,points,[(0,i,i+1) for i in range(1,len(points)-1)],finish,lift)

    def plaque(self, name, x, z, width, height, finish, lift=.004):
        u,v = width*.5,height*.5
        return self.polygon(name,x,z,[(-u,-v),(u,-v),(u,v),(-u,v)],finish,lift)

    def text(self, caption, x, z, width, height, finish, lift=.008):
        font = bpy.data.curves.new("Stencil", "FONT")
        font.body = caption
        font.resolution_u = 4
        font.space_character = 1.06
        label = bpy.data.objects.new("Stencil", font)
        bpy.context.collection.objects.link(label)
        glyphs = label.to_mesh()
        glyphs.calc_loop_triangles()
        points = [(p.co.x,p.co.y) for p in glyphs.vertices]
        faces = [face.vertices[:] for face in glyphs.loop_triangles]
        label.to_mesh_clear()
        bpy.data.objects.remove(label,do_unlink=True)
        bpy.data.curves.remove(font)
        u,v = zip(*points)
        sx,sy = width/(max(u)-min(u)),height/(max(v)-min(v))
        points = [((a-min(u))*sx-width*.5,(b-min(v))*sy-height*.5) for a,b in points]
        return self.draw(caption,x,z,points,faces,finish,lift)


def livery(body, mount):
    """Original two-tone training finish with a fictional aircraft identifier."""
    from airframe_markings import forward_markings, port_recess, tail_code
    chalk = material("Light gray stencil ink", (.61,.63,.62), .03, .59)
    muted = material("Low visibility markings", (.37,.405,.43), .04, .6)
    ink = material("Graphite stencil ink", (.046,.054,.063), .04, .62)
    gold = material("Ochre safety stripe", (.72,.40,.043), .09, .5)
    red = material("Vermilion service markings", (.52,.066,.03), .04, .54)
    identifier = material("Gunship gray fin stencil",(.051,.063,.075),.03,.64)
    for side in (1,-1):
        tail = Stencils("Swept fixed fin",side,(bpy.data.objects["Swept fixed fin"],body[1]))
        tail_code(tail,identifier)
        cap = Stencils("Vertical tail cap",side,(bpy.data.objects["Vertical tail cap"],body[1]))
        cap.plaque("Tail band", -7.331, 3.57, 1.175, .107, ink)
        cap.plaque("Gold piping", -7.331, 3.533, 1.175, .018, gold, .007)
        cap.text("INDIANA", -7.331, 3.581, .462, .064, chalk, .009)
        for i in range(9):
            for k in (-1,1):
                cap.plaque("Check", -7.331+k*(.292+i*.034), 3.581+(.017 if i%2 else -.017),
                           .034,.034,chalk,.009)
        nose = Stencils("Fuselage",side,body)
        forward_markings(nose,ink,muted,chalk)
        if side==1:
            port_recess(nose,ink,mount)
        duct = Stencils("Chin inlet",side,body)
        duct.plaque("Intake hazard",2.538,-.757,.493,.087,red)
        duct.text("DANGER",2.538,-.757,.391,.057,chalk)
        duct.plaque("Intake marker",2.89,-.756,.024,.237,red)
