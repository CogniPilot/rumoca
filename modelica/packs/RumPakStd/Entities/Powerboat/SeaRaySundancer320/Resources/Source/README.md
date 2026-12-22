# Sea Ray Sundancer 320

Edit **Sundancer320.blend** for the visible boat. It contains the 2027 sterndrive arrangement with a full windshield, a sliding port walk-through, the cockpit seating layout and the forward dinette set for daytime use. The references are the 2027 Sundancer 320 brochure, pages 5–6 for the hardtop and glazing, 7–8 for cockpit and helm details, 10 for cabin finishes and 14 for the seating plan.

The Blender scene uses metres with +X forward, +Y port and +Z up. It retains the Ocean Web helm pivots. The PBR maps are packed in the scene. The Finish vertex colors include material tint and contact shading. Preserve the assembly custom property when adding parts. The exporter joins the parts by assembly for the viewer. It keeps the control pivots and the PortWiper and StarboardWiper mounts.

From the repository root, export with Blender 5.1.

```sh
source_dir=modelica/packs/RumPakStd/Entities/Powerboat/SeaRaySundancer320/Resources/Source
blender -b "$source_dir/Sundancer320.blend" --python-exit-code 1 --python "$source_dir/export_sundancer.py"
node --test packages/sim/test/ocean-graphics.test.mjs
```

Commit the scene together with its generated output at `packages/sim/viewer/assets/sundancer-320.glb`. The GLB contains the runtime geometry and textures. The viewer animates the controls, sliding glass, wipers, instruments, lift and running gear. Modelica still owns the physical hull and boat dynamics. Panel1 through Panel6 correspond to the six damage zones. The cockpit floor stays clear for the hoist. SearchlightPivot sets the lamp position on the fixed forward roof surround.

The older cockpit and split glazing under `../Reference/Legacy` preserve historical CAD drawings and provenance only. The exporter does not read them.
