"""Build PurdueAirport.glb and the catalog preview with Blender."""
from pathlib import Path
import argparse
import sys

import bpy
from mathutils import Vector

ROOT = Path(__file__).resolve().parent
sys.path.insert(0, str(ROOT / "Source"))

from mesh import Ground
from regional_mesh import region
from runways import make_runways
from scenery import make_buildings, make_ground, make_trees


def bake(images, output):
    bpy.ops.object.select_all(action="SELECT")
    bpy.ops.object.delete(use_global=False)
    ground = Ground()
    roots = []
    for batch in [*make_ground(ground, images), *make_runways(ground),
                  *make_buildings(ground), *make_trees(ground)]:
        batch.export()
        if batch.vertices:
            roots.append(batch.name)
    output.parent.mkdir(parents=True, exist_ok=True)
    bpy.ops.export_scene.gltf(filepath=str(output),
                              export_format="GLB", export_yup=True, export_image_format="JPEG",
                              export_jpeg_quality=82)
    return roots


def preview(path, camera, target, lens, size):
    scene = bpy.context.scene
    scene.render.engine = "CYCLES"
    scene.cycles.samples = 16
    scene.cycles.use_denoising = True
    scene.render.resolution_x, scene.render.resolution_y = size
    scene.render.resolution_percentage = 100
    scene.world.use_nodes = True
    background = scene.world.node_tree.nodes.get("Background")
    background.inputs["Color"].default_value = (0.47, 0.58, 0.71, 1)
    background.inputs["Strength"].default_value = 0.55
    bpy.ops.object.light_add(type="SUN", location=(-30, 15, 30))
    sun = bpy.context.object
    sun.rotation_euler = Vector((0.45, 0.38, -1)).to_track_quat("-Z", "Y").to_euler()
    sun.data.energy = 2.15
    sun.data.angle = 0.052
    bpy.ops.object.camera_add(location=camera)
    scene.camera = bpy.context.object
    scene.camera.rotation_euler = (Vector(target) - Vector(camera)).to_track_quat("-Z", "Y").to_euler()
    scene.camera.data.lens = lens
    scene.camera.data.clip_end = 17500
    scene.render.image_settings.file_format = "PNG"
    scene.render.filepath = str(path)
    bpy.ops.render.render(write_still=True)
    bpy.data.objects.remove(scene.camera, do_unlink=True)
    bpy.data.objects.remove(sun, do_unlink=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--images", type=Path, default=ROOT / "Source")
    parser.add_argument("--output", type=Path, default=ROOT / "Visualization/PurdueAirport.glb")
    parser.add_argument("--preview", action="store_true")
    parser.add_argument("--apron-preview", type=Path)
    parser.add_argument("--regional-tiles", action="store_true")
    args = parser.parse_args(sys.argv[sys.argv.index("--") + 1:] if "--" in sys.argv else [])
    roots = bake(args.images, args.output)
    if args.preview:
        preview(args.output.with_name("preview.png"), (1350, -920, 640),
                (25, 60, 0), 38, (960, 600))
    if args.apron_preview:
        preview(args.apron_preview, (755, -275, 215), (456, 287, -5), 46, (1100, 660))
    if args.regional_tiles:
        bpy.ops.object.select_all(action="SELECT")
        bpy.ops.object.delete(use_global=False)
        region(args.output.parent, Ground())
    return {args.output: roots}


EXPORTED_SCENES = main()
