"""Export the Standard Pack's editable Blender scenes without saving over them."""

import json
from pathlib import Path
import runpy
import struct
import sys
import tempfile

import bpy


COPYRIGHT = {"RDD2": "CogniPilot | Apache-2.0"}


def export(source, output, roots, recipe):
    if source.suffix == ".blend":
        bpy.ops.wm.open_mainfile(filepath=str(source), load_ui=False, use_scripts=False)
        if recipe:
            runpy.run_path(str(recipe))["export"](output)
        else:
            bpy.ops.export_scene.gltf(
                filepath=str(output),
                export_format="GLB",
                export_copyright=COPYRIGHT.get(source.stem, ""),
            )
        return {output: roots.split(",")}
    # Scripted scenes declare all products, including the rig's Modelica link names.
    bpy.ops.wm.read_factory_settings(use_empty=True)
    previous = sys.argv
    try:
        sys.argv = [str(source), "--", "--output", str(output)]
        return runpy.run_path(str(source))["EXPORTED_SCENES"]
    finally:
        sys.argv = previous


def verify(path, roots):
    data = path.read_bytes()
    magic, version, size, length, kind = struct.unpack_from("<4sIII4s", data)
    if (magic, version, size, kind) != (b"glTF", 2, len(data), b"JSON"):
        raise ValueError(f"Invalid binary glTF at {path}")
    doc = json.loads(data[20:20 + length])
    scene = doc["scenes"][doc.get("scene", 0)]
    names = [doc["nodes"][node]["name"] for node in scene["nodes"]]
    if sorted(names) != sorted(roots) or not doc.get("meshes"):
        raise ValueError(f"Unexpected roots in {path.name}: {names}")


# Keep the previous valid scene available if export or validation fails.
sys.dont_write_bytecode = True
args = iter(sys.argv[sys.argv.index("--") + 1:])
for src, dest, roots, recipe in zip(args, args, args, args, strict=True):
    path = Path(dest)
    path.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=path.parent) as scratch:
        scenes = export(Path(src), Path(scratch) / path.name, roots, recipe)
        for staged, names in scenes.items():
            verify(staged, names)
        for staged in scenes:
            staged.replace(path.parent / staged.name)
