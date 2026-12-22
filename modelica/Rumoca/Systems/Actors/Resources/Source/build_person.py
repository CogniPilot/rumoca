"""Build skinned people from the extracted Quaternius Standard packs (numpy, scipy, Pillow)."""
import argparse
import io
import json
from pathlib import Path
import struct

import numpy as np
from PIL import Image
from scipy.spatial.transform import Rotation


DTYPES = {5121: "u1", 5123: "<u2", 5125: "<u4", 5126: "<f4"}
SIZES = {"SCALAR": 1, "VEC2": 2, "VEC3": 3, "VEC4": 4}


class Asset:
    def __init__(self, path):
        if path.suffix == ".glb":
            raw = path.read_bytes()
            size = struct.unpack_from("<I", raw, 12)[0]
            self.doc = json.loads(raw[20:20 + size])
            self.data = bytearray(raw[28 + size:])
        else:
            self.doc = json.loads(path.read_text())
            self.data = bytearray((path.parent / self.doc["buffers"][0]["uri"]).read_bytes())
        self.nodes = self.doc["nodes"]
        self.names = {node["name"]: i for i, node in enumerate(self.nodes)}
        self.parent = {child: i for i, node in enumerate(self.nodes) for child in node.get("children", [])}

    def world_rotation(self, i):
        if i is None:
            return Rotation.identity()
        return self.world_rotation(self.parent.get(i)) * Rotation.from_quat(
            self.nodes[i].get("rotation", [0, 0, 0, 1]))

    def array(self, i):
        accessor = self.doc["accessors"][i]
        view = self.doc["bufferViews"][accessor["bufferView"]]
        offset = view.get("byteOffset", 0) + accessor.get("byteOffset", 0)
        dtype = np.dtype(DTYPES[accessor["componentType"]])
        count, width = accessor["count"], SIZES[accessor["type"]]
        return np.ndarray((count, width), dtype, self.data, offset,
                          strides=(view.get("byteStride", width*dtype.itemsize), dtype.itemsize)).copy()

    def view(self, data):
        self.data.extend(bytes(-len(self.data) % 4))
        views = self.doc["bufferViews"]
        views.append(dict(buffer=0, byteOffset=len(self.data), byteLength=len(data)))
        self.data.extend(data)
        return len(views) - 1

    def accessor(self, values, kind, component=5126):
        values = np.array(values, dtype=DTYPES[component]).reshape(-1, SIZES[kind])
        entry = dict(bufferView=self.view(values.tobytes()), componentType=component,
                     type=kind, count=len(values))
        if kind == "SCALAR":
            entry.update(min=values.min(axis=0).tolist(), max=values.max(axis=0).tolist())
        self.doc["accessors"].append(entry)
        return len(self.doc["accessors"]) - 1

    def save(self, path):
        self.doc["buffers"] = [dict(byteLength=len(self.data))]
        meta = json.dumps(self.doc, separators=(",", ":")).encode()
        meta += b" " * (-len(meta) % 4)
        self.data.extend(bytes(-len(self.data) % 4))
        path.write_bytes(struct.pack("<4sIIII", b"glTF", 2, 28+len(meta)+len(self.data),
                                     len(meta), 0x4E4F534A) +
                         meta + struct.pack("<I4s", len(self.data), b"BIN\0") + self.data)


def embed_textures(asset, directory):
    for image in asset.doc["images"]:
        name = image.pop("uri")
        path = directory / name
        if not path.exists():
            path = directory / name.replace("_png.png", ".png")
        with Image.open(path) as source:
            source.thumbnail((512, 512), Image.Resampling.LANCZOS)
            payload = io.BytesIO()
            source.save(payload, format="PNG")
        image.update(bufferView=asset.view(payload.getvalue()), mimeType="image/png")


def dress(asset):
    body = asset.doc["meshes"][-1]
    primitive, = body["primitives"]
    # The exports include authoring masks in COLOR_n. They are not display colors.
    for mesh in asset.doc["meshes"]:
        for part in mesh["primitives"]:
            part["attributes"] = {k: v for k, v in part["attributes"].items() if not k.startswith("COLOR_")}
    indices = asset.array(primitive["indices"]).reshape(-1, 3)
    positions = asset.array(primitive["attributes"]["POSITION"])
    points = positions[indices].mean(axis=1) / positions[:, 1].max()
    x, y = abs(points[:, 0]), points[:, 1]
    groups = np.zeros(len(points), dtype=int)
    groups[(y < .857) & (x < .369)] = 1
    groups[(y < .54) & (x < .20)] = 2
    groups[y < .115] = 3
    palette = [("Marine knit", [.042,.17,.195]), ("Canvas trousers", [.071,.105,.14]),
               ("Deck boots", [.062,.039,.024])]
    slots = [primitive["material"]]
    for name, rgb in palette:
        slots.append(len(asset.doc["materials"]))
        asset.doc["materials"].append(dict(name=name, pbrMetallicRoughness=dict(
            baseColorFactor=[*rgb, 1], metallicFactor=0, roughnessFactor=.87)))
    body["primitives"] = [dict(primitive, indices=asset.accessor(indices[groups == i], "SCALAR", 5123),
                               material=slot) for i, slot in enumerate(slots)]


def attach_hair(actor, path):
    hair = Asset(path)
    part = hair.doc["meshes"][0]["primitives"][0]
    material = next(i for i, m in enumerate(actor.doc["materials"]) if m["name"].startswith("MI_Hair"))
    attrs = {k: actor.accessor(hair.array(a), hair.doc["accessors"][a]["type"])
             for k, a in part["attributes"].items() if k in ("POSITION", "NORMAL", "TEXCOORD_0")}
    points = hair.array(part["attributes"]["POSITION"])
    actor.doc["accessors"][attrs["POSITION"]].update(min=points.min(axis=0).tolist(), max=points.max(axis=0).tolist())
    mesh = dict(attributes=attrs, indices=actor.accessor(hair.array(part["indices"]), "SCALAR", 5123),
                material=material)
    head = actor.names["Head"]
    basis = actor.world_rotation(head)
    origin = np.zeros(3)
    i = head
    while i is not None:
        origin += actor.world_rotation(actor.parent.get(i)).apply(actor.nodes[i].get("translation", [0, 0, 0]))
        i = actor.parent.get(i)
    node = dict(hair.nodes[0])
    node.update(mesh=len(actor.doc["meshes"]), rotation=(basis.inv() * Rotation.from_quat(
        node.get("rotation", [0, 0, 0, 1]))).as_quat().tolist(),
        translation=basis.inv().apply(np.array(node.get("translation", [0, 0, 0])) - origin).tolist())
    actor.nodes[head].setdefault("children", []).append(len(actor.nodes))
    actor.nodes.append(node)
    actor.doc["meshes"].append(dict(name=node["name"], primitives=[mesh]))


def empty_handed_walk(actor, tracks):
    # Library 2's walking cycle carries a load. Free the arms for an ordinary pedestrian,
    # timing their counter-swing to the actual hip keys of the licensed walking cycle.
    rotations = {j: values for j, path, _, values in tracks if path == "rotation"}
    for side, sign in [("l", 1), ("r", -1)]:
        thigh, upper, lower = (actor.names[name + "_" + side] for name in ("thigh", "upperarm", "lowerarm"))
        parent = actor.world_rotation(actor.parent[thigh])
        leg = parent * Rotation.from_quat(rotations[thigh]) * actor.world_rotation(thigh).inv()
        swing = .8 * leg.apply([0, -1, 0])[:, 2]
        hang = Rotation.from_euler("z", -sign * 76, degrees=True)
        arm = Rotation.from_euler("x", swing[:, None]) * hang * actor.world_rotation(upper)
        forearm = Rotation.from_euler("x", (swing - .28)[:, None]) * hang * actor.world_rotation(lower)
        rotations[upper][:] = (actor.world_rotation(actor.parent[upper]).inv() * arm).as_quat()
        rotations[lower][:] = (arm.inv() * forearm).as_quat()
    return tracks


def retarget(source, target, clip):
    tracks = []
    for channel in clip["channels"]:
        i, path = channel["target"]["node"], channel["target"]["path"]
        name = source.nodes[i]["name"]
        if path != "rotation" and (path != "translation" or name != "pelvis"):
            continue
        j = target.names[name]
        sampler = clip["samplers"][channel["sampler"]]
        times, values = (source.array(sampler[key]) for key in ("input", "output"))
        if path == "rotation":
            left = target.world_rotation(target.parent.get(j)).inv() * source.world_rotation(source.parent.get(i))
            right = source.world_rotation(i).inv() * target.world_rotation(j)
            values = (left * Rotation.from_quat(values) * right).as_quat()
        else:
            old = np.array(source.nodes[i]["translation"])
            new = np.array(target.nodes[j]["translation"])
            values = new + (values-old) * new[2]/old[2]
        tracks.append((j, path, times, values))
    return tracks


def rider_pose(target, idle, hike):
    # The model faces +Z in glTF. The riding origin is the seat cushion.
    angles = {"thigh": -84, "calf": -8-57*hike, "foot": -8-38*hike}
    posed = {}
    for joint, degrees in angles.items():
        for side in ("l", "r"):
            i = target.names[f"{joint}_{side}"]
            posed[i] = Rotation.from_euler("x", degrees, degrees=True) * target.world_rotation(i)
    for i, path, _, values in idle:
        value = values[0]
        parent = target.parent.get(i)
        if path == "translation":
            value = [0, 0, .12]
        elif i in posed:
            value = (posed.get(parent, target.world_rotation(parent)).inv() * posed[i]).as_quat()
        elif target.nodes[i]["name"] == "pelvis":
            value = target.nodes[i]["rotation"]
        elif target.nodes[i]["name"] == "spine_01":
            basis = target.world_rotation(parent)
            lean = Rotation.from_euler("x", -8-44*hike, degrees=True)
            value = (basis.inv()*lean*basis*Rotation.from_quat(value)).as_quat()
        yield i, path, [[0]], [value]


def write_clip(target, name, tracks):
    clip = dict(name=name, channels=[], samplers=[])
    clocks = {}
    for i, path, times, values in tracks:
        key = np.asarray(times, dtype="<f4").tobytes()
        if key not in clocks:
            clocks[key] = target.accessor(times, "SCALAR")
        output = target.accessor(values, "VEC4" if path == "rotation" else "VEC3")
        clip["channels"].append(dict(sampler=len(clip["samplers"]), target=dict(node=i, path=path)))
        clip["samplers"].append(dict(input=clocks[key], output=output, interpolation="LINEAR"))
    target.doc.setdefault("animations", []).append(clip)


def build(source, path, hairstyle, out):
    actor = Asset(path)
    embed_textures(actor, path.parent)
    dress(actor)
    body = actor.doc["meshes"][-1]["primitives"][0]
    height = actor.array(body["attributes"]["POSITION"])[:, 1].max()
    actor.doc["scenes"][0]["extras"] = {"stature": float(height)}
    clips = {a["name"]: a for a in source.doc["animations"]}
    idle = retarget(source, actor, clips["Idle_FoldArms_Loop"])
    write_clip(actor, "Idle_FoldArms_Loop", idle)
    write_clip(actor, "Walk", empty_handed_walk(actor, retarget(source, actor, clips["Walk_Carry_Loop"])))
    for name, hike in [("Sit", 0), ("Hike", 1)]:
        write_clip(actor, name, rider_pose(actor, idle, hike))
    attach_hair(actor, hairstyle)
    actor.save(out)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("packs", type=Path)
    args = parser.parse_args()
    source = Asset(next(args.packs.rglob("UAL2_Standard.glb")))
    output = Path(__file__).resolve().parents[1] / "Visualization"
    for variant in ("Male", "Female"):
        path = next(args.packs.rglob(f"Superhero_{variant}_FullBody.gltf"))
        style = "Hair_SimpleParted" if variant == "Male" else "Hair_Buns"
        hair = next(p for p in args.packs.rglob(style + ".gltf") if "Origin at 0" in p.parts)
        build(source, path, hair, output / f"Person{variant}.glb")
