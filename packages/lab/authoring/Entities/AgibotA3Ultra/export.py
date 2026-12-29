"""Publish one standing mesh per A3 walking link, omitting training-only LODs."""

import json
from pathlib import Path
import struct
import sys


def export(output):
    entity = Path(__file__).resolve().parents[5] / "modelica/packs/RumPakStd/Entities/AgibotA3Ultra"
    links = json.loads((entity / "model.json").read_text())["visualization"]["links"]
    data = (entity / "Resources/Visualization/A3Training.glb").read_bytes()
    magic, version, size, length, kind = struct.unpack_from("<4sIII4s", data)
    if (magic, version, size, kind) != (b"glTF", 2, len(data), b"JSON"):
        raise ValueError("Expected the binary A3 training rig")
    doc = json.loads(data[20:20 + length])
    # The training model stores whole detail levels contiguously, finest first.
    count = len(links)
    doc["scenes"] = [{"nodes": list(range(count))}]
    doc["nodes"] = doc["nodes"][:count]
    doc["meshes"] = doc["meshes"][:count]
    for i, (name, node) in enumerate(zip(links, doc["nodes"], strict=True)):
        if node["name"] != name or node["mesh"] != i:
            raise ValueError(f"Unexpected training link for {name}")
    accessors = set()
    for mesh in doc["meshes"]:
        for primitive in mesh["primitives"]:
            accessors.add(primitive["indices"])
            accessors.update(primitive["attributes"].values())
    views = {doc["accessors"][i]["bufferView"] for i in accessors}
    if views != set(range(len(views))) or accessors != set(range(len(accessors))):
        raise ValueError("A3 training meshes must have contiguous buffers")
    doc["accessors"] = doc["accessors"][:len(accessors)]
    doc["bufferViews"] = doc["bufferViews"][:len(views)]
    end = max(v.get("byteOffset", 0) + v["byteLength"] for v in doc["bufferViews"])
    size = (end + 3) & ~3
    doc["buffers"][0]["byteLength"] = size
    payload = json.dumps(doc, separators=(",", ":")).encode()
    payload += b" " * (-len(payload) % 4)
    binary = data[28 + length:28 + length + size]
    if len(binary) != size:
        raise ValueError("Incomplete A3 training mesh")
    header = struct.pack("<4sIII4s", magic, version, 28 + len(payload) + size, len(payload), kind)
    output.write_bytes(header + payload + struct.pack("<I4s", size, b"BIN\0") + binary)
    return {output: links}


EXPORTED_SCENES = export(Path(sys.argv[sys.argv.index("--output") + 1]))
