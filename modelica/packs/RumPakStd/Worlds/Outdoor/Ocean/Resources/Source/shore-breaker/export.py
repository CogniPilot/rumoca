"""Sample the animated control strip before subdivision for the ocean viewer."""
import json
import sys
from pathlib import Path

import bpy


scene = bpy.context.scene
sheet = scene.objects["Shore break"]
sheet.modifiers["Smooth profile"].show_viewport = False
samples = []
for frame in range(scene.frame_start, scene.frame_end + 1, 2):
    scene.frame_set(frame)
    strip = sheet.evaluated_get(bpy.context.evaluated_depsgraph_get())
    row = [[round(v.co.x, 4), round(v.co.z, 4)] for v in strip.data.vertices[:17]]
    samples.append(json.dumps(row, separators=(",", ":")))

Path(sys.argv[-1]).write_text(
    "// Generated from modelica/packs/RumPakStd/Worlds/Outdoor/Ocean/Resources/Source/shore-breaker/ShoreBreak.blend\n"
    "export const motion=[\n  " + ",\n  ".join(samples) + "\n];\n"
)
