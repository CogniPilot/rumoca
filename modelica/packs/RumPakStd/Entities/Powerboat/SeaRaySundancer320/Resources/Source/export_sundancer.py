"""Batch the editable fittings for glTF without saving changes to the Blender scene."""

from collections import defaultdict
from hashlib import sha256
from pathlib import Path

import bpy

source = Path(__file__).with_name('Sundancer320.blend').resolve()
if Path(bpy.data.filepath).resolve() != source or bpy.data.is_dirty:
    raise RuntimeError('Open the saved Sundancer320.blend before exporting.')
output = source.parents[8] / 'packages/sim/viewer/assets/sundancer-320.glb'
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

bpy.ops.export_scene.gltf(
    filepath=str(output), export_format='GLB', export_animations=False, export_extras=True,
    export_apply=True, export_vertex_color='MATERIAL', export_image_format='AUTO', export_yup=True,
)
