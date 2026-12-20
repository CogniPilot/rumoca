# AGIBOT A3 Ultra

`Plant` exposes continuous floating-base and independent joint states. `System`
adds terrain contact and moving-link poses through the world interface. An
external controller supplies the effort commands. In an ocean scene, place the
system on a terrain surface such as a dock.

## Prepare the local model

Use the official A3 Ultra P1.0 description from commit
`4a7d69bd5d09a1d4f92e3954dcd60bfbb98d2a77`. AGIBOT uses the filename
`a3_ultra_t3d0.xml` in the P1.0 directory. The generator reads the model's
rigid-body properties, floating base, affine finger couplings, keyframe and sole
spheres. It needs Python 3 and NumPy. [AGIBOT model source](https://github.com/AgibotTech/A3-A3U-robot-model/tree/4a7d69bd5d09a1d4f92e3954dcd60bfbb98d2a77/a3_ultra_p1d0)

```bash
python3 modelica/Rumoca/Systems/Humanoid/AgibotA3Ultra/import_mjcf.py \
  /path/to/a3_ultra_t3d0.xml /path/to/AgibotA3UltraP1.mo \
  --visual-manifest /path/to/visuals.json

rumoca compile /path/to/AgibotA3UltraP1.mo \
  --model AgibotA3UltraP1.Plant \
  --source-root modelica --source-root /path/to/ModelicaStandardLibrary \
  --emit solve-json -o /path/to/a3-ultra-solve.json
```

Use `AgibotA3UltraP1.System` as the robot component in a scenario with an
`inner` world that provides a terrain field. Use `AgibotA3UltraP1.Dock`
as a standalone flat-surface scenario with a configurable ENU spawn point.
Link poses follow the moving-body order in the imported
MJCF. The first six effort channels are world-linear and body-angular root
efforts. The remaining channels follow MJCF traversal order with dependent
finger joints omitted.

## Ocean preview

The imported geometry can drive `PosePreview` for a kinematic inspection of
the meshes. The `Dock` system adds floating-base dynamics and sole contact.
Export `linkPose` to CSV with `rumoca sim`, then run
`node packages/sim/export-multibody-trace.mjs VISUALS CSV PREVIEW_DATA LABEL`.
The scene manifest binds each mesh to a Modelica link row. The trace uses the
same ENU positions and scalar-first quaternions as `RenderedPort`. Both files
are renderer-independent. The browser's Three.js adapter uses the same rig
construction for AgiBot and MicroDuck.

With the pinned Ocean inputs on disk, run
`node packages/sim/serve-ocean-preview.mjs SIM_INPUTS PREVIEW_DATA` and open
the URL printed by the server. Place the vendor checkout at `PREVIEW_DATA/vendor`.
Add `agibotWristCameras=1` to the URL to show the vendor's optional hand-camera meshes.

Pass `--agibot-runner EXECUTABLE` to enable **AgiBot A3 Ultra** in the local
spawn picker. Select **Island boardwalk**, then press W or S to play a forward
or backward walking command and A or D to turn. V switches between the body
orbit and stereo-camera FPV. Home respawns the robot. Walking uses the
optional local runtime in solo play.

The preview server passes `PREVIEW_DATA/sonic-policy` as the executable's
only argument. Each input line contains one of `idle`, `forward`, `backward`,
`left`, `right`, or `reset`, followed when available by 27 world-support
planes expressed in the plant frame. Each plane contains its unit normal
and signed offset in meters. The first 26 planes correspond to sole sphere
centers. The last plane is sampled under the pelvis. The executable writes
one `@`-prefixed JSON line per input. It reports the time, motion and fall
state, the 64 ordered link positions and row-major rotations, and the
26 sole sphere centers that the browser uses to sample the next surface.

## Assets

The Rumoca code is Apache-2.0. AGIBOT's official URDF, MJCF, meshes and USD
assets use Mulan PSL v2, which the Apache Software Foundation lists in
Category A for inclusion in ASF projects. Keep the upstream license and
notices with the assets and derived geometry. The optional visual manifest
maps mesh instances to the plant's one-based rendered link rows. [URDF and MJCF license](https://github.com/AgibotTech/A3-A3U-robot-model/blob/4a7d69bd5d09a1d4f92e3954dcd60bfbb98d2a77/LICENSE.txt) · [USD asset license](https://github.com/AgibotTech/A3_Ultra_usd/blob/main/LICENSE) · [ASF licensing policy](https://apache.org/legal/resolved.html#category-a)
