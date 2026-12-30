"""Build the two cloth strip meshes in the open Hobie 16 Blender source."""

from pathlib import Path
import sys

import bpy
from mathutils import Vector


def add_yarns(side, face, rgb):
    name = f"{side} yarns"
    root = bpy.data.objects["Hobie 16"]
    points = []
    faces = []
    for sail in ("main", "jib"):
        for pad in (face, face + 2):
            suffix = f".{pad:03d}" if pad else ""
            dot = bpy.data.objects[f"Round {sail} telltale sail tape{suffix}"]
            normal = dot.matrix_world.to_3x3() @ Vector((0, -1, 0))
            direction = Vector((-.235, 0, -.036))
            direction = (direction - normal.dot(direction) * normal).normalized()
            lateral = direction.cross(normal).normalized()
            start = dot.matrix_world.translation + .0015 * normal
            base = len(points)
            # Left/right pairs at each station in Rig.tapePaths order.
            for j, width in enumerate((.00264, .0055, .0055)):
                centre = start + (.1175 * j) * direction
                points += [centre - width * lateral, centre + width * lateral]
            for i in (base, base + 2):
                faces += [(i, i + 1, i + 2), (i + 1, i + 3, i + 2)]
    obj = bpy.data.objects.get(name)
    mesh = bpy.data.meshes.new(name)
    mesh.from_pydata(points, [], faces)
    mesh.update()
    if obj is None:
        obj = bpy.data.objects.new(name, mesh)
        root.users_collection[0].objects.link(obj)
        obj.parent = root
        obj.matrix_parent_inverse = root.matrix_world.inverted()
    else:
        old = obj.data
        obj.data = mesh
        if not old.users:
            bpy.data.meshes.remove(old)
        mesh.name = name
    material = bpy.data.materials.get(name) or bpy.data.materials.new(name)
    material.diffuse_color = (*rgb, 1.)
    material.roughness = .88
    if not material.use_nodes:
        material.use_nodes = True
    shader = next(node for node in material.node_tree.nodes if node.type == "BSDF_PRINCIPLED")
    shader.inputs["Base Color"].default_value = material.diffuse_color
    shader.inputs["Roughness"].default_value = material.roughness
    material.use_backface_culling = False
    mesh.materials.append(material)
    for polygon in mesh.polygons:
        polygon.use_smooth = True


bpy.context.view_layer.update()
add_yarns("Port", 0, (.578, .048, .058))
add_yarns("Starboard", 1, (.105, .479, .171))
bpy.context.view_layer.update()
bpy.context.preferences.filepaths.save_version = 0
bpy.ops.wm.save_as_mainfile(filepath=str(Path(sys.argv[-1]).resolve()))
