"""Batch the editable fittings for glTF without saving changes to the Blender scene."""

import sys
from collections import defaultdict
from hashlib import sha256
from pathlib import Path

import bpy


def export(output):
    resources = Path(__file__).resolve().parents[5] / 'modelica/packs/RumPakStd/Entities/SeaRaySundancer320/Resources'
    source = resources / 'Source/Sundancer320.blend'
    if Path(bpy.data.filepath).resolve() != source or bpy.data.is_dirty:
        raise RuntimeError('Open the saved Sundancer320.blend before exporting.')
    if not output.is_absolute() or output.suffix.lower() != '.glb':
        raise RuntimeError('The export destination must be an absolute GLB file path.')
    output.parent.mkdir(parents=True, exist_ok=True)

    bpy.context.scene['sundancerSource'] = sha256(source.read_bytes()).hexdigest()
    assemblies = defaultdict(list)
    for obj in bpy.context.scene.objects:
        if obj.type == 'MESH':
            assemblies[obj['assembly']].append(obj)

    for name, parts in assemblies.items():
        bpy.ops.object.select_all(action='DESELECT')
        for part in parts:
            part.select_set(True)
        bpy.context.view_layer.objects.active = parts[0]
        if len(parts) > 1:
            bpy.ops.object.join()
        merged = bpy.context.view_layer.objects.active
        if merged.parent:
            merged.name = name + '_controls'
        else:
            # The damage shader and waterline use absolute hull-local coordinates.
            bpy.ops.object.transform_apply(location=True, rotation=True, scale=True)
            merged.name = name

    result = bpy.ops.export_scene.gltf(
        filepath=str(output), export_format='GLB', export_animations=False, export_extras=True,
        export_apply=True, export_vertex_color='MATERIAL', export_image_format='AUTO', export_yup=True,
    )
    if 'FINISHED' not in result:
        raise RuntimeError(f'Could not export {output}.')


if __name__ == "__main__":
    args = sys.argv[sys.argv.index('--') + 1:] if '--' in sys.argv else []
    if len(args) != 1:
        raise RuntimeError('Pass -- /absolute/path/to/sundancer-320.glb after the export script.')
    export(Path(args[0]))
