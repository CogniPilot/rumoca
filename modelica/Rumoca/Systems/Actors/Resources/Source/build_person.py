"""Generate the ten centred person meshes in Actors.bodyPose link order."""
from pathlib import Path
import bpy
import math

bpy.ops.wm.read_factory_settings(use_empty=True)
destination = Path(__file__).resolve().parents[1] / "Visualization/Person.glb"


def cloth(name, rgb):
    mat = bpy.data.materials.new(name)
    mat.use_nodes = True
    surface = mat.node_tree.nodes["Principled BSDF"]
    surface.inputs["Base Color"].default_value = (*rgb, 1)
    surface.inputs["Roughness"].default_value = .82
    return mat


coat = cloth("Ochre canvas", (.52, .24, .052))
trim = cloth("Dark binding", (.054, .075, .082))
pants = cloth("Slate trousers", (.042, .089, .123))
boot = cloth("Boot leather", (.054, .035, .026))
skin = cloth("Skin", (.51, .30, .18))
hair = cloth("Hair", (.049, .029, .022))
cap = cloth("Navy knit", (.025, .071, .111))


def oval(at, radii, mat):
    bpy.ops.mesh.primitive_uv_sphere_add(segments=16, ring_count=12, location=at)
    obj = bpy.context.object
    obj.scale = radii
    bpy.ops.object.transform_apply(location=True, rotation=False, scale=True)
    obj.data.materials.append(mat)
    for face in obj.data.polygons:
        face.use_smooth = True
    return obj


def link(index, pieces):
    bpy.ops.object.select_all(action='DESELECT')
    for obj in pieces:
        obj.select_set(True)
    bpy.context.view_layer.objects.active=pieces[0]
    bpy.ops.object.join()
    bpy.context.object.name=f"Link{index:02}"


link(1,[oval((0,0,-.02),(.14,.211,.319),coat),
        oval((-.008,0,-.24),(.132,.166,.103),pants),
        oval((0,0,.25),(.105,.119,.053),trim)])
link(2,[oval((0,0,-.015),(.097,.083,.12),skin),oval((.087,0,-.009),(.023,.019,.026),skin),
        oval((.078,.044,.011),(.010,.011,.005),hair),oval((.078,-.044,.011),(.010,.011,.005),hair),
        oval((-.05,0,.006),(.061,.085,.097),hair),oval((-.008,0,.063),(.104,.093,.076),cap)])
for k in (3,7):
    link(k,[oval((0,0,0),(.092,.082,.225),pants)])
    link(k+1,[oval((0,0,.012),(.068,.063,.212),pants),
              oval((.038,0,-.176),(.123,.061,.05),boot)])
    link(k+2,[oval((0,0,0),(.070,.068,.158),coat)])
    link(k+3,[oval((0,0,.028),(.056,.054,.137),coat),oval((0,0,-.110),(.045,.041,.074),skin)])

bpy.ops.export_scene.gltf(filepath=str(destination),export_format='GLB',export_yup=True)
