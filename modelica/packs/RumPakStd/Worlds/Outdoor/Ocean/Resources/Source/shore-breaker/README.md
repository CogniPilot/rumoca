# Shore break animation

Open `ShoreBreak.blend` and scrub frames 1–65. The shape keys of **Shore break**
describe one spill from the rising face through the overhang, impact and wash.
The first 17 control points run across the wave. Local X points inland, Y runs
along the crest and Z points up. Keep the control order and flat end poses.

To regenerate the viewer samples from the repository root, run

```sh
src=modelica/packs/RumPakStd/Worlds/Outdoor/Ocean/Resources/Source/shore-breaker
blender -b "$src/ShoreBreak.blend" --python-exit-code 1 --python "$src/export.py" -- "$PWD/packages/sim/viewer/shore-motion.mjs"
```

The exporter samples every other frame before subdivision. The viewer places
the strip on the depth contour and uses the Modelica swell phase for timing.
The fold is visual. The simulation continues to use the single-valued water
surface for buoyancy.
