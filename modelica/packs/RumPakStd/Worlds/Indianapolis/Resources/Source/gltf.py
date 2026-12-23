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


def wall_texture(base, business):
    image = Image.new("RGB", (128,128), base)
    draw = ImageDraw.Draw(image)
    mortar = tuple(round(v*.79) for v in base)
    for y in range(0,128,8):
        draw.line((0,y,128,y), fill=mortar)
        for x in range(-16 if y%16 else 0,128,32):
            draw.line((x,y,x,y+8), fill=mortar)
    for x in (11, 73):
        draw.rectangle((x,19,x+44,111), fill=(171,164,152))
        draw.rectangle((x+4,23,x+40,106), fill=(44,64,78) if business else (42,56,60))
        draw.rectangle((x+6,26,x+14,83), fill=(67,88,102))
        draw.line((x+22,23,x+22,106), fill=(160,158,145), width=2)
        draw.line((x+4,59,x+40,59), fill=(148,152,145), width=2)
    return image


def label_texture(label):
    image = Image.new("RGB", (280,52), (19,64,78))
    draw = ImageDraw.Draw(image)
    draw.rectangle((1,1,278,50), outline=(161,195,194), width=2)
    draw.text((140,25), label, fill="white", anchor="mm", font_size=26)
    return image


def asphalt_texture():
    random = np.random.default_rng(5164)
    gray = 69 + random.normal(0, 4.7, (128,128))
    return Image.fromarray(np.stack([gray*.94,gray*.97,gray], axis=-1).clip(0,255).astype(np.uint8))


def grass_texture():
    random = np.random.default_rng(577)
    base = np.array([112., 130., 105.])
    grain = random.normal(0, 4, (128, 128, 1))
    return Image.fromarray((base + grain).clip(0, 255).astype(np.uint8))


@cache
def directory():
    colors = {
        "Grass": (112,130,105), "Ground": (143,135,122), "Water": (71,113,123),
        "Asphalt": (78,81,84), "Walks": (166,160,148), "Paint": (225,221,194),
        "Centerline": (237,192,76), "Concrete": (151,144,133), "Stone": (182,173,152),
        "Roof": (83,82,78), "Dark roof": (63,67,66), "Copper": (95,120,110),
        "Canopy": (42,101,106), "Fuel": (215,215,202), "Trim": (234,222,199),
        "House brick": (158,107,91), "House siding": (174,178,158), "Loft": (153,116,100),
        "Glass tower": (111,134,147), "Office": (167,160,140), "Warehouse": (153,146,129),
        "Tree bark": (89,72,54), "Leaves": (94,125,67), "Leaves in shade": (71,99,61),
    }
    textured = {}
    for name in ("House brick","House siding","Loft","Glass tower","Office"):
        textured[name] = wall_texture(colors[name], name in ("Glass tower","Office"))
    textured["Grass"] = grass_texture()
    textured["Asphalt"] = asphalt_texture()
    textured["Fountain Fuel"] = label_texture("FOUNTAIN FUEL")
    return colors, textured


def linear(value):
    fraction = value / 255
    return fraction/12.92 if fraction <= .04045 else ((fraction+.055)/1.055)**2.4


def write(scene, output, detail, tile_textures=None):
    pack = dict(asset={"version":"2.0"}, scene=0, scenes=[{"nodes":[0]}], nodes=[{"mesh":0}],
                meshes=[{"primitives":[]}], materials=[], textures=[], images=[], bufferViews=[], accessors=[])
    content = bytearray()
    colors, textures = directory()
    tile_textures = tile_textures or {}
    textures = {**textures, **tile_textures}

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

    for name, rows in scene.triangles.items():
        rgb = colors.get(name, (255,255,255))
        pbr = {"baseColorFactor":[*map(linear,rgb),1],"roughnessFactor":.89,"metallicFactor":0}
        if name in textures and (detail or name == "Fountain Fuel" or name in tile_textures):
            image = io.BytesIO()
            textures[name].save(image, format="PNG")
            pack["images"].append({"bufferView":view(image.getvalue()),"mimeType":"image/png"})
            pack["textures"].append({"source":len(pack["images"])-1})
            pbr.update(baseColorFactor=[1,1,1,1],baseColorTexture={"index":len(pack["textures"])-1})
        pack["materials"].append({"name":name,"pbrMetallicRoughness":pbr,"doubleSided":True})
        pos,norm,uv = zip(*rows)
        packed = np.column_stack((pos,norm,uv)).astype("<f4")
        unique, indices = np.unique(packed,axis=0,return_inverse=True)
        pack["meshes"][0]["primitives"].append({
            "material":len(pack["materials"])-1,"indices":index_buffer(indices,len(unique)),"attributes":{
                "POSITION":accessor(unique[:,:3],True),"NORMAL":accessor(unique[:,3:6]),
                "TEXCOORD_0":accessor(unique[:,6:])}})
    pack["buffers"] = [{"byteLength":len(content)}]
    encoded = json.dumps(pack,separators=(",",":")).encode()
    encoded += b" " * (-len(encoded)%4)
    content.extend(bytes(-len(content)%4))
    output.write_bytes(struct.pack("<4sII", b"glTF", 2, 28+len(encoded)+len(content)) +
                       struct.pack("<I4s",len(encoded),b"JSON")+encoded+
                       struct.pack("<I4s",len(content),b"BIN\0")+content)
