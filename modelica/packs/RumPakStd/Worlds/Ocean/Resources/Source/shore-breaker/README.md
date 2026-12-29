# Shore break animation

`RumPakStd.Worlds.Ocean.ShoreBreaker` defines the control poses and interpolation
for a spill from the rising face through the overhang, impact and wash.
`cargo lab-codegen` samples the model into the viewer's build directory.
The viewer places the strip on the depth contour and uses the Modelica swell
phase for timing. Buoyancy uses the single-valued water surface.

Open `ShoreBreak.blend` and scrub frames 1–65 to inspect the reference animation.
The first 17 control points of **Shore break** run across the wave.
Local X points inland, Y runs along the crest and Z points up.
Keep the control order and flat end poses when editing the model.

From the repository root, compare the generated strip to every other frame
of the reference before subdivision, within 0.01 mm.

```sh
cargo lab-codegen
src=modelica/packs/RumPakStd/Worlds/Ocean/Resources/Source/shore-breaker
blender -b "$src/ShoreBreak.blend" --python-exit-code 1 --python "$src/verify.py" -- "$PWD/packages/lab/viewer/generated/shore-motion.json"
```
