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
python3 modelica/packs/RumPakStd/Entities/Humanoid/AgibotA3Ultra/import_mjcf.py \
  /path/to/a3_ultra_t3d0.xml /path/to/AgibotA3UltraP1.mo \
  --visual-manifest /path/to/visuals.json

node modelica/packs/assemble-library.mjs /tmp/rumoca-library --builtin
rumoca compile /path/to/AgibotA3UltraP1.mo \
  --model AgibotA3UltraP1.Plant \
  --source-root /tmp/rumoca-library --source-root /path/to/ModelicaStandardLibrary \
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
orbit and stereo-camera FPV. Use Ocean's Respawn control to recover a fallen
robot. The local runner releases the actuators when it detects a fall and keeps
stepping the plant. The shared physics view shows the moving bodies, hinge axes
and the same 26 sole spheres used by the walking plant.

The preview server passes `PREVIEW_DATA/sonic-policy` as the executable's
only argument. Each input line contains one of `idle`, `forward`, `backward`,
`left`, `right`, or `reset`, followed when available by the world-support
planes expressed in the plant frame. Each plane contains its unit normal
and signed offset in meters. The first 26 planes correspond to the sole sphere
centers. The next plane is sampled under the pelvis, followed by optional
planes under the pelvis, torso, head, elbows and knees for body collisions.
The runner evaluates these links against their vendor collision meshes.
Each response is one `@`-prefixed JSON line containing the time, motion, fall
state, 64 ordered link positions and row-major rotations, the 26 sole sphere
centers and optional body positions for the next terrain sample.

`packages/sim/agibot-preview-runner.cpp` uses the SONIC ONNX Runtime CPU
adapter, observation builder, action decoder and motion reference from the
released source. Its rigid-body equations and contact solve come from Rumoca.
Export a model named `AgibotPolicyPlant` extending `AgibotA3UltraP1.Plant`
with `contactCapacity=26` to Solve JSON and `cuda-ode`. Run
`node packages/sim/prepare-agibot-preview-runner.mjs SOLVE_JSON GENERATED_DIRECTORY`
to produce the layout header and the host translation unit. Compile `host.cpp`
and the runner with a C++20 compiler, the SONIC sources and headers, Eigen and
ONNX Runtime. Place the 089 A3-fast ONNX as `sonic-policy/a3-fast.onnx` and
the reference clips `stand`, `remote_forward_short`, `remote_backward_short`,
`remote_turn_left_45` and `remote_turn_right_45` as CSVs in the same directory.

## SONIC 089 physics reference

The preview drives the imported A3 Ultra P1 model with the released
SONIC 089 A3-fast checkpoint. AgiBot trained that checkpoint in Isaac Lab
using `a3_089_rigid_foot.urdf`, 29 policy joints, a 5 ms physics step and
a 20 ms policy step. The training scene uses static and dynamic friction,
compliant terrain, rigid foot capsules and boxes, randomized contact
material, a 0–2 step actuator delay, and nominal reflected ankle inertia
with a configuration-dependent velocity bias. [089 training configuration](https://github.com/AgibotTech/sonic_for_a3/blob/0311d712e3d6febbafd58dcb8b09417e4b2a3bb1/checkpoints/089_step136000/config.yaml)

AgiBot also releases a closed-loop MuJoCo simulation of the 089 model for
checking policy transfer. The Ocean preview uses the P1 sole spheres and
the same regularized unilateral solver as MicroDuck. It solves normal and
tangential reactions together on the reduced inertia. [089 MuJoCo model](https://github.com/AgibotTech/sonic_for_a3/blob/0311d712e3d6febbafd58dcb8b09417e4b2a3bb1/gear_sonic/data/assets/robot_description/mjcf/a3_089_rigid_foot_loop.xml)

## Assets

The Rumoca code is Apache-2.0. AGIBOT's official URDF, MJCF, meshes and USD
assets use Mulan PSL v2, which the Apache Software Foundation lists in
Category A for inclusion in ASF projects. Keep the upstream license and
notices with the assets and derived geometry. The optional visual manifest
maps mesh instances to the plant's one-based rendered link rows. [URDF and MJCF license](https://github.com/AgibotTech/A3-A3U-robot-model/blob/4a7d69bd5d09a1d4f92e3954dcd60bfbb98d2a77/LICENSE.txt) · [USD asset license](https://github.com/AgibotTech/A3_Ultra_usd/blob/main/LICENSE) · [ASF licensing policy](https://apache.org/legal/resolved.html#category-a)

The servo audio uses qubodup's CC0 “(defect) motor loop,” converted to mono
with a loop crossfade. The pitch and volume of the four limb voices follow
relative joint motion. [Original recording and license](https://opengameart.org/content/defect-motor-loop)
