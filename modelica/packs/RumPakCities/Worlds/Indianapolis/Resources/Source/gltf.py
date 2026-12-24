"""Small offline GLB writer for batched city geometry."""

from collections import defaultdict
from functools import cache
import io
import json
import struct

import numpy as np
from PIL import Image, ImageDraw


class Scene:
    def __init__(self):
        self.triangles = defaultdict(list)
        self.instances = defaultdict(list)

    def add_instance(self, model, position, rotation, scale):
        self.instances[model].append((position, rotation, scale))

    def triangle(self, material, vertex, uv=None):
        normal = np.cross(np.subtract(vertex[1], vertex[0]), np.subtract(vertex[2], vertex[0]))
        length = np.linalg.norm(normal)
        if length > 1e-7:
            self.triangles[material].extend(zip(vertex, [normal / length] * 3, uv or [(0, 0)] * 3))

    def quad(self, material, vertex, uv=None):
        uv = uv or [(0, 0), (1, 0), (1, 1), (0, 1)]
        for indices in ((0, 1, 2), (0, 2, 3)):
            self.triangle(material, [vertex[i] for i in indices], [uv[i] for i in indices])

    def box(self, material, east, north, floor, width, length, height):
        a, b, c, d = [(east+x*width/2, floor, -north-y*length/2)
                      for x,y in [(-1,-1),(1,-1),(1,1),(-1,1)]]
        top = [(x,y+height,z) for x,y,z in (a,b,c,d)]
        for i, p in enumerate((a,b,c,d)):
            j = (i+1)%4
            self.quad(material, [p, (a,b,c,d)[j], top[j], top[i]])
        self.quad(material, top)


def label_texture(label):
    image = Image.new("RGB", (280,52), (19,64,78))
    draw = ImageDraw.Draw(image)
    draw.rectangle((1,1,278,50), outline=(161,195,194), width=2)
    draw.text((140,25), label, fill="white", anchor="mm", font_size=26)
    return image


@cache
def directory():
    colors = {
        "Grass": (112,130,105), "Ground": (143,135,122), "Water": (71,113,123),
        "Asphalt": (78,81,84), "Walks": (166,160,148), "Paint": (225,221,194),
        "Centerline": (237,192,76), "Concrete": (151,144,133), "Stone": (182,173,152),
        "Roof": (83,82,78), "Dark roof": (63,67,66), "Copper": (95,120,110),
        "Canopy": (42,101,106), "Fuel": (215,215,202), "Trim": (234,222,199),
        "House door": (52,56,57), "House brick": (158,107,91), "House siding": (174,178,158), "Loft": (153,116,100),
        "Glass tower": (111,134,147), "Office": (167,160,140), "Warehouse": (153,146,129),
        "Tree bark": (89,72,54), "Leaves": (94,125,67), "Retail": (135,116,96),
    }
    return colors, {"Fountain Fuel": label_texture("FOUNTAIN FUEL")}


def linear(value):
    fraction = value / 255
    return fraction/12.92 if fraction <= .04045 else ((fraction+.055)/1.055)**2.4


def write(scene, output, detail, shared_materials, prototypes, tile_textures=None):
    pack = dict(asset={"version":"2.0"}, scene=0, scenes=[{"nodes":[0]}], nodes=[{"mesh":0}],
                meshes=[{"primitives":[]}], materials=[], textures=[], images=[], bufferViews=[], accessors=[])
    content = bytearray()
    colors, textures = directory()
    embedded = {**textures, **(tile_textures or {})}
    ground = {"Grass", "Ground", "Bates aerial", "Paint", "Centerline", "Water", "Asphalt", "Walks"}

    def view(data):
        padding = -len(content) % 4
        content.extend(bytes(padding))
        pack["bufferViews"].append({"buffer":0,"byteOffset":len(content),"byteLength":len(data)})
        content.extend(data)
        return len(pack["bufferViews"])-1

    def accessor(rows, bounds=False):
        array = np.array(rows,dtype="<f4")
        entry = {"bufferView":view(array.tobytes()),"componentType":5126,"count":len(array),
                 "type":"VEC"+str(array.shape[1])}
        if bounds:
            entry.update(min=array.min(0).tolist(),max=array.max(0).tolist())
        pack["accessors"].append(entry)
        return len(pack["accessors"])-1

    def index_buffer(indices, count):
        component, dtype = (5123,"<u2") if count<=65536 else (5125,"<u4")
        pack["accessors"].append({"bufferView":view(np.asarray(indices,dtype=dtype).tobytes()),
                                  "componentType":component,"count":len(indices),"type":"SCALAR"})
        return len(pack["accessors"])-1

    def texture(image):
        pack["images"].append(image)
        pack["textures"].append({"source": len(pack["images"]) - 1})
        return {"index": len(pack["textures"]) - 1}

    material_ids = {}

    def material_id(name):
        if name in material_ids:
            return material_ids[name]
        rgb = colors.get(name, (255,255,255))
        pbr = {"baseColorFactor": [*map(linear,rgb),1], "roughnessFactor": .89, "metallicFactor": 0}
        material = {"name": name, "pbrMetallicRoughness": pbr, "doubleSided": True,
                    "extras": {"castsShadow": detail and name not in ground, "receivesShadow": True}}
        if name in embedded:
            image = io.BytesIO()
            embedded[name].save(image, format="PNG")
            pbr.update(baseColorFactor=[1,1,1,1],
                       baseColorTexture=texture({"bufferView": view(image.getvalue()), "mimeType": "image/png"}))
        elif name in shared_materials and (detail or name in {"Water", "Grass"}):
            maps = shared_materials[name]
            if "color" in maps:
                pbr.update(baseColorFactor=[1,1,1,1], baseColorTexture=texture({"uri": maps["color"]}))
            if "roughness" in maps:
                pbr["roughnessFactor"] = maps["roughness"]
            if "normal" in maps:
                material["normalTexture"] = {**texture({"uri": maps["normal"]}), "scale": maps["normalScale"]}
            if "arm" in maps:
                arm = texture({"uri": maps["arm"]})
                pbr["roughnessFactor"] = 1
                pbr["metallicRoughnessTexture"] = arm
                material["occlusionTexture"] = {**arm, "strength": .65}
            if "alphaCutoff" in maps:
                material.update(alphaMode="MASK", alphaCutoff=maps["alphaCutoff"])
        material_ids[name] = len(pack["materials"])
        pack["materials"].append(material)
        return material_ids[name]

    def primitive(name, rows):
        pos,norm,uv = zip(*rows)
        packed = np.column_stack((pos,norm,uv)).astype("<f4")
        unique, indices = np.unique(packed,axis=0,return_inverse=True)
        attributes = {"POSITION": accessor(unique[:, :3], True), "NORMAL": accessor(unique[:, 3:6]),
                      "TEXCOORD_0": accessor(unique[:, 6:])}
        if name == "Grass":
            east, _, south = unique[:, :3].T
            # The broad vegetation pattern is continuous across tile edges and detail levels.
            field = np.sin(east * .029 + south * .007) * np.sin(south * .047 - east * .008)
            shade = .86 + field * .13
            attributes["COLOR_0"] = accessor(np.column_stack((shade * .98, shade, shade * .92)))
        return {"material": material_id(name), "indices": index_buffer(indices, len(unique)),
                "attributes": attributes}

    pack["meshes"][0]["primitives"] = [primitive(name, rows) for name, rows in scene.triangles.items()]
    if scene.instances:
        pack["extensionsUsed"] = ["EXT_mesh_gpu_instancing"]
    for name, rows in scene.instances.items():
        mesh = len(pack["meshes"])
        pack["meshes"].append({"name": name, "primitives": [
            primitive(material, triangles) for material, triangles in prototypes[name].triangles.items()
        ]})
        attributes = {semantic: accessor(values) for semantic, values in
                      zip(("TRANSLATION", "ROTATION", "SCALE"), zip(*rows))}
        pack["scenes"][0]["nodes"].append(len(pack["nodes"]))
        pack["nodes"].append({"mesh": mesh, "name": name,
                              "extensions": {"EXT_mesh_gpu_instancing": {"attributes": attributes}}})
    pack["buffers"] = [{"byteLength":len(content)}]
    encoded = json.dumps(pack,separators=(",",":")).encode()
    encoded += b" " * (-len(encoded)%4)
    content.extend(bytes(-len(content)%4))
    output.write_bytes(struct.pack("<4sII", b"glTF", 2, 28+len(encoded)+len(content)) +
                       struct.pack("<I4s",len(encoded),b"JSON")+encoded+
                       struct.pack("<I4s",len(content),b"BIN\0")+content)
