"""Compare the Modelica wave projection with the original control strip."""
import json
import sys
from pathlib import Path

import bpy


scene = bpy.context.scene
sheet = scene.objects["Shore break"]
sheet.modifiers["Smooth profile"].show_viewport = False
samples = json.loads(Path(sys.argv[-1]).read_text())["controls"]
frames = range(scene.frame_start, scene.frame_end + 1, 2)
largest = 0.0
for frame, row in zip(frames, samples, strict=True):
    scene.frame_set(frame)
    strip = sheet.evaluated_get(bpy.context.evaluated_depsgraph_get())
    for vertex, (inland, height) in zip(strip.data.vertices[:17], row, strict=True):
        error = max(abs(inland - vertex.co.x), abs(height - vertex.co.z))
        if not error <= 1e-5:
            raise ValueError(f"Frame {frame}, point {vertex.index} deviates by {error} m")
        largest = max(largest, error)
print(f"Verified {len(samples)} wave poses, maximum deviation {largest:.3g} m")
