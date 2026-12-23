"""Reusable residential shells and near-view window components."""

from functools import cache
from hashlib import blake2s
import io
import json
import math
import struct

import numpy as np
from PIL import Image
from shapely import orient_polygons

from gltf import Scene

HOUSE_STYLES = ("House siding", "House brick")
WINDOW = "Quaternius masonry window"


def variation(identifier, seed):
    value = blake2s(f"{seed}:{identifier}".encode(), digest_size=4).digest()
    return int.from_bytes(value, "little")


@cache
def house(style, type_, detail):
    scene = Scene()
    corners = [(-.5, 1, .5), (.5, 1, .5), (.5, 1, -.5), (-.5, 1, -.5)]
    for index, left in enumerate(corners):
        right = corners[(index + 1) % 4]
        scene.quad(style, [(left[0], 0, left[2]), (right[0], 0, right[2]), right, left],
                   [(index * .25, 1.15), (index * .25 + .75, 1.15),
                    (index * .25 + .75, -.12), (index * .25, -.12)])
    if type_ == 0:
        scene.quad("Dark roof", corners)
    else:
        length = .5 if type_ == 1 else .30
        height = 1.34 if type_ == 1 else 1.23
        left, right = (-length, height, 0), (length, height, 0)
        a, b, c, d = corners
        scene.quad("Dark roof", [a, b, right, left])
        scene.quad("Dark roof", [c, d, left, right])
        cap = style if type_ == 1 else "Dark roof"
        scene.triangle(cap, [d, a, left], [(0, 1), (.4, 1), (.2, .9)])
        scene.triangle(cap, [b, c, right], [(0, 1), (.4, 1), (.2, .9)])
    if detail:
        scene.box("Trim", 0, -.5, .05, .3, .024, .08)
        scene.box("House door", 0, -.51, .13, .115, .018, .34)
    return scene


def residential_prototypes(detail):
    return {house_name(style, type_): house(style, type_, detail)
            for style in HOUSE_STYLES for type_ in range(3)}


def house_name(style, type_):
    return f"{style} {('Flat', 'Gable', 'Hip')[type_]}"


def place_house(scene, footprint, box, base, height, style, variant):
    east, north, _, half_width, half_depth, _, yaw = box
    if footprint.interiors or footprint.area < .96 * 4 * half_width * half_depth:
        return False
    if half_width < half_depth:
        half_width, half_depth = half_depth, half_width
        yaw += math.pi / 2
    yaw += math.pi * (variant % 2)
    type_ = (variant >> 1) % 3
    scene.add_instance(house_name(style, type_), (east, base, -north),
                       (0, math.sin(yaw / 2), 0, math.cos(yaw / 2)),
                       (2 * half_width, height, 2 * half_depth))
    return True


def place_windows(scene, outline, floor, variant):
    ring = orient_polygons(outline).exterior.coords
    a, b = max(zip(ring, list(ring)[1:]), key=lambda pair: math.dist(*pair))
    length = math.dist(a, b)
    if length < 6:
        return
    cos_yaw, sin_yaw = ((b[0] - a[0]) / length, (b[1] - a[1]) / length)
    yaw = math.atan2(sin_yaw, cos_yaw)
    count = min(5, max(1, int(length / 4)))
    for index in range(count):
        t = (index + .5) / count
        offset = .14
        x = a[0] + t * (b[0] - a[0]) + sin_yaw * offset
        z = -(a[1] + t * (b[1] - a[1])) + cos_yaw * offset
        scene.add_instance(WINDOW, (x, floor, z), (0, math.sin(yaw / 2), 0, math.cos(yaw / 2)),
                           (.80 + (variant % 4) * .075, .88, 1))


def load_city_window(city_glb, destination):
    """Reuse the public City kit module and extract its shared material maps."""
    data = city_glb.read_bytes()
    size = struct.unpack_from("<I", data, 12)[0]
    gltf = json.loads(data[20:20 + size])
    binary = memoryview(data)[28 + size:]

    def view(index):
        spec = gltf["bufferViews"][index]
        start = spec.get("byteOffset", 0)
        return binary[start:start + spec["byteLength"]]

    def accessor(index):
        spec = gltf["accessors"][index]
        count = {"SCALAR": 1, "VEC2": 2, "VEC3": 3}[spec["type"]]
        dtype = {5123: "<u2", 5125: "<u4", 5126: "<f4"}[spec["componentType"]]
        stride = gltf["bufferViews"][spec["bufferView"]].get("byteStride")
        values = np.ndarray((spec["count"], count), dtype, view(spec["bufferView"]),
                            spec.get("byteOffset", 0), strides=(stride, np.dtype(dtype).itemsize) if stride else None)
        return values[:, 0] if count == 1 else values

    def texture(name, texture_index, role):
        spec = gltf["textures"][texture_index]
        image = spec["extensions"]["EXT_texture_webp"]["source"] if "extensions" in spec else spec["source"]
        output = f"indy-city-{name}-{role}.png"
        with Image.open(io.BytesIO(view(gltf["images"][image]["bufferView"]))) as source:
            source.convert("RGB").save(destination / output)
        return output

    node = next(node for node in gltf["nodes"] if node.get("name") == "Corner building side window")
    scene, materials = Scene(), {}
    for primitive in gltf["meshes"][node["mesh"]]["primitives"]:
        material = gltf["materials"][primitive["material"]]
        pbr = material["pbrMetallicRoughness"]
        name = material["name"]
        key = "trim" if name == "MI_Trim_MetalConcrete" else "room"
        maps = {"color": texture(key, pbr["baseColorTexture"]["index"], "color"),
                "roughness": pbr.get("roughnessFactor", .55)}
        if "normalTexture" in material:
            maps["normal"] = texture(key, material["normalTexture"]["index"], "normal")
            maps["normalScale"] = 1
        materials[name] = maps
        positions, normals, uv = [accessor(primitive["attributes"][slot])
                                  for slot in ("POSITION", "NORMAL", "TEXCOORD_0")]
        indices = accessor(primitive["indices"])
        scene.triangles[name].extend(zip(positions[indices], normals[indices], uv[indices]))
    return scene, materials
