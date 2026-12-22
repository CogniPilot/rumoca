"""Build the metric, forward-left-up RDD2 display mesh with Blender in background mode."""
import math
import sys
from pathlib import Path

import bpy
import numpy as np
from mathutils import Vector

bpy.ops.wm.read_factory_settings(use_empty=True)
scene = bpy.context.scene
output = Path(sys.argv[sys.argv.index("--") + 1]).resolve()


def material(name, color, metal, roughness):
    mat = bpy.data.materials.new(name)
    mat.use_nodes = True
    shader = mat.node_tree.nodes.get("Principled BSDF")
    shader.inputs["Base Color"].default_value = (*color, 1)
    shader.inputs["Metallic"].default_value = metal
    shader.inputs["Roughness"].default_value = roughness
    return mat


carbon = material("Clear-coated carbon twill", (.036, .035, .034), .46, .29)
# A two-over, two-under twill. The crossing tows catch light in alternating directions.
y, x = np.indices((256, 256))
warp, weft = (x+y)//4, (x-y)//4
over = (warp-weft) % 4 < 2
phase = np.where(over, x+y, x-y)
value = .13 + .12*np.cos(phase*math.pi/4)**2 + .08*over + .055*np.cos(phase*math.pi)
rgba = np.stack((value, value*.98, value*.96, np.ones_like(value)), axis=-1)
weave = bpy.data.images.new("Carbon tow weave", width=256, height=256)
weave.pixels.foreach_set(rgba.astype(np.float32).ravel())
weave.pack()
tex = carbon.node_tree.nodes.new("ShaderNodeTexImage")
tex.image = weave
carbon.node_tree.links.new(tex.outputs["Color"], carbon.node_tree.nodes["Principled BSDF"].inputs["Base Color"])

alloy = material("Anodized black", (.016,.019,.023), .73,.32)
red = material("Anodized motor red", (.57,.009,.018), .68,.24)
steel = material("Machined fasteners", (.54,.58,.60), .88,.24)
copper = material("Copper windings", (.43,.13,.029), .72,.31)
rubber = material("Rubber sleeves", (.018,.017,.02), .02,.81)
white = material("Controller enclosure", (.76,.77,.75), .05,.39)
nylon = material("Pearl nylon blades", (.75,.75,.82), .08,.31)
gold = material("Connector contacts", (.71,.43,.075), .65,.29)


def finish(obj, name, mat, bevel=0):
    obj.name = name
    obj.data.materials.append(mat)
    if bevel:
        mod = obj.modifiers.new("Edge radii", "BEVEL")
        mod.width, mod.segments = bevel, 3
        bpy.ops.object.modifier_apply(modifier=mod.name)
        mod = obj.modifiers.new("Face normals", "WEIGHTED_NORMAL")
        bpy.ops.object.modifier_apply(modifier=mod.name)
    return obj


def box(name, pos, dims, mat, bevel=.001):
    bpy.ops.mesh.primitive_cube_add(size=1, location=pos)
    obj = bpy.context.object
    obj.scale = dims
    bpy.ops.object.transform_apply(location=False, rotation=False, scale=True)
    return finish(obj, name, mat, bevel)


def tube(name, a, b, radius, mat, sides=24):
    a, b = Vector(a), Vector(b)
    bpy.ops.mesh.primitive_cylinder_add(vertices=sides, radius=radius, depth=(b-a).length, location=(a+b)/2)
    obj = bpy.context.object
    obj.rotation_euler = (b-a).to_track_quat('Z','Y').to_euler()
    for face in obj.data.polygons:
        face.use_smooth = len(face.vertices) == 4
    return finish(obj, name, mat)


def drum(name,x,y,z,r,h,mat):
    return tube(name,(x,y,z-h/2),(x,y,z+h/2),r,mat,32)


def wire(points, mat, radius):
    curve = bpy.data.curves.new("Cable", "CURVE")
    curve.dimensions, curve.resolution_u = "3D", 10
    curve.bevel_depth, curve.bevel_resolution = radius, 2
    spline = curve.splines.new("BEZIER")
    spline.bezier_points.add(len(points)-1)
    for point, pos in zip(spline.bezier_points, points):
        point.co = pos
        point.handle_left_type = point.handle_right_type = "AUTO"
    obj = bpy.data.objects.new("Cable",curve)
    scene.collection.objects.link(obj)
    obj.data.materials.append(mat)
    bpy.context.view_layer.objects.active = obj
    obj.select_set(True)
    bpy.ops.object.convert(target="MESH")


def plate(z):
    corners = [(.074,.031),(.054,.058),(-.054,.058),(-.074,.031),
               (-.074,-.031),(-.054,-.058),(.054,-.058),(.074,-.031)]
    verts = [(x,y,z+dz) for dz in (-.0016,.0016) for x,y in corners]
    sides = [(i,(i+1)%8,8+(i+1)%8,8+i) for i in range(8)]
    mesh = bpy.data.meshes.new("Octagonal plate")
    mesh.from_pydata(verts, [], [tuple(reversed(range(8))),tuple(range(8,16)),*sides])
    uv = mesh.uv_layers.new()
    for loop in mesh.loops:
        vx,vy,_ = verts[loop.vertex_index]
        uv.data[loop.index].uv = (vx*14,vy*14)
    obj = bpy.data.objects.new("Carbon plate",mesh)
    scene.collection.objects.link(obj)
    obj.data.materials.append(carbon)
    for side in (-1,1):
        for i in range(4):
            cutter = box("Slot", ((i-1.5)*.021,.044*side,z), (.014,.003,.012),alloy)
            bpy.context.view_layer.objects.active = obj
            mod = obj.modifiers.new("Vent", "BOOLEAN")
            mod.object, mod.operation = cutter, "DIFFERENCE"
            bpy.ops.object.modifier_apply(modifier=mod.name)
            bpy.data.objects.remove(cutter,do_unlink=True)


def blade(name, pos, hand):
    # Elliptical airfoil sections with decreasing pitch, swept tips and mirrored handedness.
    sections = [(.005,.004,0,24),(.018,.006,0,23),(.044,.013,.002,20),
                (.069,.014,.004,15),(.103,.009,.007,11),(.123,.005,.009,8),(.125,.001,.010,7)]
    vertices, faces = [], []
    for sign in (-1,1):
        start = len(vertices)
        for r,chord,sweep,pitch in sections:
            for j in range(12):
                angle = 2*math.pi*j/12
                offset = chord*math.cos(angle)
                vertices.append((sign*r, sign*hand*(sweep+offset),
                                 offset*math.sin(math.radians(pitch))+.0011*math.sin(angle)))
        for k in range(len(sections)-1):
            for j in range(12):
                i = start+k*12+j
                n = start+k*12+(j+1)%12
                face = (i,n,n+12,i+12)
                faces.append(face if hand==sign else face[::-1])
        faces.append(tuple(start+(len(sections)-1)*12+j for j in range(12)))
    mesh=bpy.data.meshes.new(name)
    mesh.from_pydata(vertices,[],faces)
    obj=bpy.data.objects.new(name,mesh)
    scene.collection.objects.link(obj)
    obj.location=pos
    mesh.materials.append(nylon)
    for poly in mesh.polygons:
        poly.use_smooth=True
    # Outward normals for both mirrored blades.
    import bmesh
    bm=bmesh.new()
    bm.from_mesh(mesh)
    bmesh.ops.recalc_face_normals(bm,faces=bm.faces)
    bm.to_mesh(mesh)
    bm.free()
    return obj


plate(-.051)
plate(-.023)
for sx in (-1,1):
    for sy in (-1,1):
        x,y = .053*sx,.042*sy
        drum("Standoff",x,y,-.037,.0035,.027,alloy)
        drum("Cap screw",x,y,-.0205,.003,.002,steel)
        tube("Landing strut",(sx*.052,sy*.049,-.052),(sx*.074,sy*.099,-.157),.0065,carbon)
        drum("Isolation mount",sx*.032,sy*.022,-.016,.004,.011,rubber)
for sy in (-1,1):
    y=.099*sy
    tube("Skid tube",(-.118,y,-.158),(.118,y,-.158),.0055,carbon)
    for sx in (-1,1):
        tube("Grip",(.036*sx,y,-.158),(.116*sx,y,-.158),.008,rubber)
        for i in range(5):
            x=(.039+.018*i)*sx
            tube("Grip band",(x-.0009,y,-.158),(x+.0009,y,-.158),.0081,red)

box("Vibration tray",(.004,0,-.010),(.086,.058,.003),alloy)
box("Flight controller",(.008,.005,-.001),(.080,.043,.017),white,.003)
box("Receiver",(-.008,-.037,-.013),(.045,.018,.015),alloy,.0025)
for i in range(6):
    box("Header",(-.017+.010*i,.011,.008),(.006,.011,.002),gold,.0005)
for i in range(4):
    y=.010*i-.01
    wire([(.043,y,0),(.055,y,.003),(.060,y,-.012),(.041,y,-.030)],red if i%2 else rubber,.0012)
tube("GNSS stalk",(-.054,.021,-.022),(-.054,.021,.071),.0026,alloy)
drum("GNSS patch antenna",-.054,.021,.073,.022,.009,alloy)
wire([(-.055,.021,.069),(-.063,.021,.044),(-.059,.022,-.019),(-.027,.017,-.006)],rubber,.0015)
tube("Radio whip",(-.052,-.039,-.021),(-.052,-.039,.055),.0027,rubber)
rotors = []
for i,(sx,sy) in enumerate([(1,-1),(-1,-1),(-1,1),(1,1)]):
    x,y = sx*.25/math.sqrt(2),sy*.25/math.sqrt(2)
    tube("Carbon boom",(sx*.035,sy*.035,-.039),(x,y,-.035),.009,carbon)
    box("Motor mount",(x,y,-.039),(.037,.038,.0035),carbon)
    drum("Stator base",x,y,-.031,.014,.009,red)
    drum("Outrunner bell",x,y,-.019,.014,.019,alloy)
    drum("Motor crown",x,y,-.009,.014,.003,red)
    for j in range(8):
        a=j*math.pi/4
        drum("Winding",x+.009*math.cos(a),y+.009*math.sin(a),-.0067,.0024,.002,copper)
    drum("Prop boss",x,y,-.002,.007,.006,white)
    drum("Lock nut",x,y,.003,.004,.006,steel)
    prop=blade("RDD2_Prop_"+str(i),(x,y,0),(-1)**i)
    prop.rotation_euler.z=(.25,.85,-.43,.61)[i]
    rotors.append(prop)

# Bake the fixed fittings into one mesh, retaining the four independently driven pivots.
bpy.ops.object.select_all(action='DESELECT')
fixed = [obj for obj in scene.objects if obj not in rotors]
for obj in fixed:
    obj.select_set(True)
bpy.context.view_layer.objects.active=fixed[0]
bpy.ops.object.join()
bpy.context.object.name="RDD2 airframe"
bpy.ops.export_scene.gltf(filepath=str(output),export_format='GLB',export_yup=True)
