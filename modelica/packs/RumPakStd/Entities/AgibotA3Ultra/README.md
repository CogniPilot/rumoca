# AGIBOT A3 Ultra

`Plant` exposes continuous floating-base and independent joint states. `System`
adds terrain contact and moving-link poses through the world interface. An
external controller supplies the effort commands. In an ocean scene, place the
system on a terrain surface such as a dock.

## Walk in Lab

The catalog opens `Walk` on both hosts. Move with W/S, steer with A/D and
hold left Shift to walk faster. A gamepad uses the left stick and A. This
kinematic session follows the terrain and slides along obstacles. Walking
distance drives joint animation and footstep sounds. The pack build extracts
the 16 highest-detail links of `A3Training.glb` into `A3Walking.glb`.
The full effort-controlled P1 model remains available for dynamics studies.

## Prepare the local model

Use the official A3 Ultra P1.0 description from commit
`4a7d69bd5d09a1d4f92e3954dcd60bfbb98d2a77`. AGIBOT uses the filename
`a3_ultra_t3d0.xml` in the P1.0 directory. The generator reads the model's
rigid-body properties, floating base, affine finger couplings, keyframe and sole
spheres. The [Rust importer](../../../../../crates/rumoca-import-mjcf/README.md) also
works with other floating-base hinge trees. [AGIBOT model source](https://github.com/AgibotTech/A3-A3U-robot-model/tree/4a7d69bd5d09a1d4f92e3954dcd60bfbb98d2a77/a3_ultra_p1d0)

```bash
cargo run --locked --manifest-path crates/rumoca-import-mjcf/Cargo.toml -- \
  /path/to/a3_ultra_t3d0.xml /path/to/AgibotA3UltraP1.mo \
  --profile modelica/packs/RumPakStd/Entities/AgibotA3Ultra/mjcf.json \
  --visual-manifest /path/to/visuals.json

node infra/modelica_models/assemble-library.mjs /tmp/rumoca-library --builtin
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

## Hand contact frames

The P1 profile also exports both palm boxes, four thumb boxes and 18
cylinders represented by inscribed capsules. These 24 shapes reference
moving links in the same order as the imported tree. They omit wrist
flanges, mesh collisions and hand self-contact. A cylinder and its
inscribed capsule differ at the rim.

[Moving Company](../../Worlds/MovingCompany/Resources/README.md) uses the
frames to transfer carton forces and torques through coupled finger
joints to the floating base. The velocity task still uses its usual
contact set.

## Ocean preview

The imported geometry can drive `PosePreview` for a kinematic inspection of
the meshes. The `Dock` system adds floating-base dynamics and sole contact.
Export `linkPose` to CSV with `rumoca sim`, then run
`node packages/lab/export-multibody-trace.mjs VISUALS CSV PREVIEW_DATA LABEL`.
The scene manifest binds each mesh to a Modelica link row. The trace uses the
same ENU positions and scalar-first quaternions as `RenderedPort`. Both files
are renderer-independent. The browser's Three.js adapter uses the same rig
construction for AgiBot and MicroDuck.

With the pinned Ocean inputs on disk, run
`node packages/lab/serve-ocean-preview.mjs SIM_INPUTS PREVIEW_DATA` and open
the URL printed by the server. Place the vendor checkout at `PREVIEW_DATA/vendor`.
Add `agibotWristCameras=1` to the URL to show the vendor's optional hand-camera meshes.

**AgiBot A3 Ultra** in the local spawn picker opens on the island boardwalk.
Without a policy runner, it plays the Modelica pose trace. A compatible
`--agibot-runner` can attach a live simulation to the preview server. W and S
request walking and A and D request turns. V cycles the orbit and stereo camera
views declared by the entity. The physics view reads body frames, hinge axes,
collision geometry, and spatial inertia from the scene manifest.

## Sensors and training

`InstrumentedSystem` publishes the vendor-mounted pelvis and torso IMUs,
joint encoder angles and velocities, and the imported camera and LiDAR poses.
The optical mounts include the head stereo housing and three surround fisheyes,
the D457 chest camera, D415 waist camera, optional D405 wrist cameras, torso
fisheye housing and neck MID-360. The IMUs include offset acceleration and
gravity. The optical outputs are housing poses. The AgiBot SDK stores calibrated
optical intrinsics and extrinsics on the robot for image and point-cloud producers.
[AgiBot sensor data](https://open.agibot.com/docs/en/aimdk/a3-ultra/v3_3/dev_guide/07-06-sensor_data)

`training-profile.json` declares the flat-ground velocity environment for the
sim training system. `VelocityTask` defines the observation, joint targets and
reward for forward, lateral and yaw-rate commands. The local preview runs each
lane with its own Modelica plant state and sends rollouts to the shared
`Rumoca.ReinforcementLearning.HostedPPO` update model. The preview starts from
scratch and uses a 20 ms plant tick with four 5 ms substeps. The SONIC walking
checkpoint is a separate motion-tracking policy.

`Sonic.PolicyStep` connects the observation history, motion-reference encoding,
089 encoder, finite scalar quantizer, decoder, and joint position targets in
Modelica. A caller sets the A3-fast checkpoint tensors and action scales as
parameters before initialization. At each policy tick the caller supplies
the new observations and feeds back `nextHistory` and `action`. The kinematics
component supplies the link transforms for terrain sampling.

## SONIC 089 physics reference

The physics reference is the released SONIC 089 A3-fast checkpoint.
AgiBot trained that checkpoint in Isaac Lab
using `a3_089_rigid_foot.urdf`, 29 policy joints, a 5 ms physics step and
a 20 ms policy step. The training scene uses static and dynamic friction,
compliant terrain, rigid foot capsules and boxes, randomized contact
material, a 0–2 step actuator delay, and nominal reflected ankle inertia
with a configuration-dependent velocity bias. [089 training configuration](https://github.com/AgibotTech/sonic_for_a3/blob/0311d712e3d6febbafd58dcb8b09417e4b2a3bb1/checkpoints/089_step136000/config.yaml)

`SonicActuators` supplies the released drive gains, limits, the shared
command delay and the nominal ankle model. The ankle uses the vendor HAL
Jacobian tables and the previous step's acceleration. The diagonal rotor
inertia belongs in the plant's mass matrix. The ankle correction is a
separate feedforward torque. In fixed-step mode, the plant solves damping
and bounded position drive torque with the contact and joint-stop forces
before advancing the state. [Vendor ankle implementation](https://github.com/AgibotTech/sonic_for_a3/blob/0311d712e3d6febbafd58dcb8b09417e4b2a3bb1/gear_sonic/envs/manager_env/a3_dynamic_articulation.py)

The model importer maps the vendor hinge ranges into independent joint
coordinates, including the coupled finger ranges. The default terrain model
uses the vendor P1 sole spheres and a regularized unilateral solver shared
with MicroDuck. The 089 training description supplies a separate set of
65 colliders, including 11 capsules and six boxes per sole. The Ocean walking
runner samples terrain under each collider and resolves the selected witnesses
through the plant's unilateral solver. The same collider table supplies the
collision-shape overlay.
[089 training URDF](https://github.com/AgibotTech/sonic_for_a3/blob/0311d712e3d6febbafd58dcb8b09417e4b2a3bb1/gear_sonic/data/assets/robot_description/urdf/a3/a3_089_rigid_foot.urdf)

For training, supply the prepared `Sonic089CollisionGeometry.mo` record
from the 089 benchmark assets alongside `AgibotA3UltraP1.mo`. The record
binds `rig.selfColliders` in the coupled-contact plant. Preserve collider
order when supplying terrain samples for the world-space probe centers.

The collider importer and the training assets are external. To verify both
records against the [pinned inputs](../../../../../examples/benchmarks/agibot_speed/SHA256SUMS),
run from the repository root with `AGIBOT_BENCHMARK_ASSETS` set to the
prepared asset directory.

```sh
grep -E '  (AgibotA3UltraP1|Sonic089CollisionGeometry)\.mo$' examples/benchmarks/agibot_speed/SHA256SUMS |
  (cd "$AGIBOT_BENCHMARK_ASSETS" && sha256sum --check -)
```

Use the released closed-loop MuJoCo simulation as a policy-transfer reference.
[089 MuJoCo model](https://github.com/AgibotTech/sonic_for_a3/blob/0311d712e3d6febbafd58dcb8b09417e4b2a3bb1/gear_sonic/data/assets/robot_description/mjcf/a3_089_rigid_foot_loop.xml)

## Flat-ground velocity training

Instantiate `VelocityTrainingPlant` with the imported P1 rig and the generated
`Sonic089CollisionGeometry` record. The scene queries those hulls against the
ground through `Simulation.Robotics.SurfaceContactQuery`. The coupled plant
uses the resulting contacts alongside the imported self-collision pairs and
joint limits. `VelocityTask` provides the observation, joint targets, and
reward for tracking forward speed, lateral speed, and yaw rate.

The rollout executor commits `nextPosition` and `nextVelocity` together after
each 5 ms step. Initialize each episode at `resetPosition` with zero velocity.
The policy can hold its action over several physics steps.

## Assets

The Rumoca code is Apache-2.0. AGIBOT's official URDF, MJCF, meshes and USD
assets use Mulan PSL v2, which the Apache Software Foundation lists in
Category A for inclusion in ASF projects. Keep the upstream license and
notices with the assets and derived geometry. The optional visual manifest
maps mesh instances to the plant's one-based rendered link rows. [URDF and MJCF license](https://github.com/AgibotTech/A3-A3U-robot-model/blob/4a7d69bd5d09a1d4f92e3954dcd60bfbb98d2a77/LICENSE.txt) · [USD asset license](https://github.com/AgibotTech/A3_Ultra_usd/blob/main/LICENSE) · [ASF licensing policy](https://apache.org/legal/resolved.html#category-a)

The servo audio uses qubodup's CC0 “(defect) motor loop,” converted to mono
with a loop crossfade. The pitch and volume of the four limb voices follow
relative joint motion. [Original recording and license](https://opengameart.org/content/defect-motor-loop)
