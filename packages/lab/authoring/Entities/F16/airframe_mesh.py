"""Geometry and physically based materials in the F-16 body frame."""
from math import atan2, copysign, cos, pi, sin
from pathlib import Path

import bmesh
import bpy
from mathutils import Vector

MATERIALS = Path(bpy.app.tempdir) / "rumoca-f16-materials"


def material(name, rgb, metallic=0.0, roughness=0.55, alpha=1.0, emission=0.0):
    mat = bpy.data.materials.new(name)
    mat.diffuse_color = (*rgb, alpha)
    mat.use_nodes = True
    shader = mat.node_tree.nodes.get("Principled BSDF")
    shader.inputs["Base Color"].default_value = mat.diffuse_color
    shader.inputs["Metallic"].default_value = metallic
    shader.inputs["Roughness"].default_value = roughness
    shader.inputs["Alpha"].default_value = alpha
    if alpha < 1:
        mat.surface_render_method = "BLENDED"
    if emission:
        shader.inputs["Emission Color"].default_value = (*rgb, 1)
        shader.inputs["Emission Strength"].default_value = emission
    return mat


def gltf_axes(point):
    # The glTF exporter then maps Blender Z to glTF Y and Blender Y to glTF -Z.
    return Vector((-point[1], point[0], point[2]))


def node(name, origin):
    obj = bpy.data.objects.new(name, None)
    bpy.context.collection.objects.link(obj)
    obj.location = gltf_axes(origin)
    return obj, gltf_axes(origin)


def mesh(name, vertices, faces, finish, parent, smooth=False, mapping="plane"):
    obj, origin = parent
    shape = bpy.data.meshes.new(name)
    shape.from_pydata([gltf_axes(v) - origin for v in vertices], [], faces)
    shape.update()
    shape.materials.append(finish)
    for face in shape.polygons:
        face.use_smooth = smooth
    if finish.get("textured"):
        if scale := finish.get("texture_metres"):
            uv = shape.uv_layers.new(name="Cabin finish")
            for face in shape.polygons:
                # Drop the dominant face normal in the Blender frame.
                i = max(range(3), key=lambda j:abs(face.normal[j]))
                for loop in face.loop_indices:
                    point = gltf_axes(vertices[shape.loops[loop].vertex_index])
                    uv.data[loop].uv = (point[(i+1)%3]/scale, point[(i+2)%3]/scale)
        else:
            assign_uv(shape, vertices, mapping)
    child = bpy.data.objects.new(name, shape)
    bpy.context.collection.objects.link(child)
    child.parent = obj
    return child


def panel(name, points, thickness, finish, parent, direction=(0, 0, 1)):
    offset = Vector(direction) * (0.5 * thickness)
    vertices = [Vector(p) + side * offset for side in (-1, 1) for p in points]
    count = len(points)
    if (Vector(points[1]) - Vector(points[0])).cross(
        Vector(points[2]) - Vector(points[0])
    ).dot(Vector(direction)) < 0:
        vertices = vertices[:count][::-1] + vertices[count:][::-1]
    faces = [tuple(reversed(range(count))), tuple(range(count, 2 * count))]
    faces.extend((i, (i + 1) % count, (i + 1) % count + count, i + count) for i in range(count))
    return mesh(name, vertices, faces, finish, parent)


def cockpit_row(section, steps, window):
    x, width, height, z = section
    edge = steps//7
    angle = atan2((window[2]-z)/height,window[1]/width)
    angles = [angle*i/edge for i in range(edge)]
    angles += [angle+(pi-2*angle)*(i-edge)/(steps//2-2*edge)
               for i in range(edge,steps//2-edge+1)]
    angles += [pi-a for a in reversed(angles[:edge])]
    return [(x,width*cos(a),z+height*sin(a)) for a in angles]


def loft(name, sections, finish, parent, *, steps=56, opening=None, cap_front=True,
         cap_back=True, lower=None, section_exponent=1.0, underside_cut=None, belly_lift=None):
    angles = [i * 2 * pi / steps for i in range(steps)]
    shape = [(copysign(abs(cos(a))**section_exponent, cos(a)),
              copysign(abs(sin(a))**section_exponent, sin(a))) for a in angles]
    vertices = [
        (x, width * y, z + height * h + (belly_lift(x)*h*h if belly_lift and h < 0 else 0))
        for x, width, height, z in sections for y, h in shape
    ]
    if opening:
        for j,section in enumerate(sections):
            if section[0] in opening:
                vertices[j*steps:j*steps+steps//2+1] = cockpit_row(section, steps, opening[section[0]])
    faces = [tuple(reversed(range(steps)))] if cap_back else []
    underside_faces = []
    for row in range(len(sections) - 1):
        for i in range(steps):
            if opening and sections[row][0] in opening and sections[row+1][0] in opening:
                if steps//7 <= i < steps//2 - steps//7:
                    continue
            a = row * steps + i
            b = row * steps + (i + 1) % steps
            if underside_cut:
                corners = (vertices[a],vertices[b],vertices[a+steps],vertices[b+steps])
                if underside_cut(*(sum(axis)/4 for axis in zip(*corners))):
                    continue
            if lower and sin((i + 0.5) * 2 * pi / steps) < -0.25:
                underside_faces.append(len(faces))
            faces.append((a, b, b + steps, a + steps))
    if cap_front:
        faces.append(tuple(range(len(vertices) - steps, len(vertices))))
    shell = mesh(name, vertices, faces, finish, parent, smooth=True, mapping="cylinder")
    if lower:
        shell.data.materials.append(lower)
        for index in underside_faces:
            shell.data.polygons[index].material_index = 1
    return shell


def blend_sections(sections, subdivisions=5):
    """Interpolate station curves with monotone cubic Hermite tangents."""
    def tangent(before, after):
        return 2 * before * after / (before + after) if before * after > 0 else 0

    values = list(zip(*sections))
    offsets = values[0]
    widths = [b - a for a, b in zip(offsets, offsets[1:])]
    slopes = [[(b - a) / width for a, b, width in zip(series, series[1:], widths)]
              for series in values[1:]]
    tangents = [[rate[0], *[tangent(a, b) for a, b in zip(rate, rate[1:])], rate[-1]] for rate in slopes]
    for index, width in enumerate(widths):
        for step in range(subdivisions):
            r = step / subdivisions
            a, b, c, d = 2*r**3 - 3*r*r + 1, r**3 - 2*r*r + r, -2*r**3 + 3*r*r, r**3 - r*r
            yield (offsets[index] + r * width, *[
                a * series[index] + b * width * derivative[index]
                + c * series[index + 1] + d * width * derivative[index + 1]
                for series, derivative in zip(values[1:], tangents, strict=True)])
    yield sections[-1]


def shaped_loft(name, stations, finish, parent, **options):
    return loft(name, list(blend_sections(stations)), finish, parent, **options)


def section_strip(name, rows, finish, parent, smooth=True):
    """Join consistently ordered rings into a capped sweep."""
    size = len(rows[0])
    total = size*len(rows)
    faces = [tuple(reversed(range(size))),tuple(range(total-size,total))]
    for j in range(len(rows)-1):
        for k in range(size):
            a,b = j*size+k,j*size+(k+1)%size
            faces.append((a,b,b+size,a+size))
    surface = mesh(name,[v for ring in rows for v in ring],faces,finish,parent,smooth=smooth)
    bm = bmesh.new()
    try:
        bm.from_mesh(surface.data)
        bmesh.ops.recalc_face_normals(bm,faces=list(bm.faces))
        bm.to_mesh(surface.data)
    finally:
        bm.free()
    return surface


def rod(name, start, end, radius, finish, parent, steps=20):
    axis = (Vector(end) - Vector(start)).normalized()
    first = axis.orthogonal().normalized() * radius
    second = axis.cross(first)
    vertices = [
        Vector(point) + cos(i * 2 * pi / steps) * first + sin(i * 2 * pi / steps) * second
        for point in (start, end) for i in range(steps)
    ]
    faces = [tuple(reversed(range(steps))), tuple(range(steps, 2 * steps))]
    faces.extend((i, (i + 1) % steps, (i + 1) % steps + steps, i + steps) for i in range(steps))
    return mesh(name, vertices, faces, finish, parent, smooth=True)


def coat(name, variant):
    finish = material(name, (0.26, 0.27, 0.29), metallic=.08 if variant != "radome" else 0, roughness=0.61)
    finish["textured"] = True
    nodes = finish.node_tree.nodes
    links = finish.node_tree.links
    shader = nodes.get("Principled BSDF")
    normal = nodes.new("ShaderNodeNormalMap")
    normal.inputs["Strength"].default_value = 0.55
    for image_name, target, color in [
        (f"painted-aluminum-{variant}.jpg", shader.inputs["Base Color"], "sRGB"),
        ("painted-aluminum-normal.png", normal.inputs["Color"], "Non-Color"),
        ("painted-aluminum-roughness.png", shader.inputs["Roughness"], "Non-Color"),
    ]:
        node = nodes.new("ShaderNodeTexImage")
        node.image = bpy.data.images.load(str(MATERIALS / image_name), check_existing=True)
        node.image.colorspace_settings.name = color
        links.new(node.outputs["Color"], target)
    links.new(normal.outputs["Normal"], shader.inputs["Normal"])
    return finish


def assign_uv(shape, coordinates, mapping):
    uv = shape.uv_layers.new(name="Airframe skin")
    for face in shape.polygons:
        ray = face.normal
        angles = [atan2(coordinates[i][2], coordinates[i][1]) for i in face.vertices]
        wrap = max(angles) - min(angles) > pi
        for loop, angle in zip(face.loop_indices, angles, strict=True):
            x, y, z = coordinates[shape.loops[loop].vertex_index]
            if mapping == "cylinder":
                v = (angle + (2 * pi if angle < 0 and wrap else 0)) / (pi * 0.8)
            else:
                v = (y if abs(ray.z) > 0.64 else z) / 1.3
            u = y / 1.65 if mapping == "plane" and abs(ray.y) > 0.8 else x / 1.65
            uv.data[loop].uv = (u, v)
