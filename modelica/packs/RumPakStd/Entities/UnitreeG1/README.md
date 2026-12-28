# Unitree G1 training model

`Data.mo` contains the fixed parameters of the [G1 training fixture][fixture]
in NablaEngine revision `ac6f419878f4da47dfe6859a8316b5a409fbd656`.
The source was `fixtures/mjlab/g1_train.mjb`, SHA-256
`757b0997d992073b645732a1daaeab92587f00e29691b93aa76094a3f02ef379`.
The Rust importer reads this MuJoCo 3.17.0 binary directly. To regenerate
the tables into a fresh file and compare them with the committed Modelica,
set `MJB` to the path of the pinned fixture and run from the repository root

```bash
dest=$(mktemp -d)
cargo run --locked -p rumoca-import-mjcf -- "$MJB" "$dest/Data.mo" \
  --training-data --within RumPakStd.Entities.UnitreeG1
RUMOCA_G1_MJB="$MJB" cargo test --locked -p rumoca-import-mjcf \
  --test mjb -- --include-ignored --nocapture
```

The test checks the fixture digest, dimensions and 4,961 scalar values.
Only the rotated inertia entries allow an absolute difference of up to
`1e-16`. Retain the source comments and license notices when updating data.
The Modelica data are self-contained. The [catalog preview](Resources/README.md)
uses the same starting pose.

## Place the G1 in a world

Use `RumPakStd.Entities.UnitreeG1.System` as the platform of a
`Rumoca.Simulation.Robotics.Scenario`. The system samples a horizontal
terrain patch under the pelvis and collects capsule endpoints and self
contacts at the start of each 5 ms step. Its `ArticulatedPlant` consumes
the shared ECS surface-contact inputs plus the other body, both tangents
and material for each active row. The same `Constrained.systemAtPose`
assembles the joint, mass and contact rows for training. The 30 link
transforms on the Rendered component follow the G1 body order.

```modelica
model G1OnFloor
  extends Rumoca.Simulation.Robotics.Scenario(
    redeclare model PlatformType = RumPakStd.Entities.UnitreeG1.System,
    world(g=9.81), system(footFriction=1));
end G1OnFloor;
```

Set the spawn elevation to the floor height to start in the authored
home pose. The comparison uses gravity 9.81 m/s². The
`RumPakStd.Tests.UnitreeG1Tests.SceneStep` regression checks the ECS
step on an elevated floor against the sliding-sole reference below.

## Run ten steps

From the repository root, set `MSL_ROOT` to the directory containing
Modelica Standard Library 4.1.0. Use the Rumoca CLI built from this checkout.

```sh
rumoca sim modelica/Rumoca/package.mo \
  --source-root modelica --source-root modelica/packs --source-root "$MSL_ROOT" \
  --model RumPakStd.Entities.UnitreeG1.Plant --solver rk-like \
  --t-end 0.05 --dt 0.005 -o g1.csv
```

The plant starts at `home` with its 29 position targets held fixed.
Inspect `position[3]` for pelvis height, `contacts` for the number of
loaded points, and `gap` for minimum clearance before the last step.
The plant applies compliant normal forces and regularized sliding friction.
It stores joint travel limits as data without enforcing stop constraints.
The short test checks contact activation. A standing or walking controller
would need to supply time-varying targets.

## Constrained training step

The [GPU comparison with NablaEngine](../../../../../examples/benchmarks/robot-comparisons.md#g1-forward-replay)
uses [Constrained.advance](Constrained.mo). Each world supplies its own
torso centre-of-mass displacement in local metres and sliding friction
for the fourteen foot-floor pairs. The centre moves at fixed mass and
central inertia. The solver assembles the active joint limits and
pyramidal contact rows. It carries the previous Newton acceleration as
a warm start across all four steps of the 20 ms control interval.
Implicit joint damping determines the acceleration used to advance
the velocity. Keep both accelerations when diagnosing differences.

The Modelica tests include a sliding two-foot contact case. The GPU
diagnostic also checks each individual step from a captured reference
state. The compliant `Plant` example above uses a separate contact law.

## Coordinates and inertia

Body 1 is the free pelvis. The world is represented by parent 0. Hinge
`j` connects body `j+1` to its parent, at the child's origin. The left and
right legs occupy hinges 1–6 and 7–12, the waist 13–15 and the arms 16–22
and 23–29. `offset` is in parent coordinates, `mount` rotates the unactuated
child frame into the parent frame and `axis` is local to the joint.
All angles are in radians and distances in metres.

`home` and `kneesBent` are the fixture's `home` and `knees_bent` keyframes.
Each stores world position, a scalar-first body-to-world quaternion and 29
joint angles. The control targets at each keyframe are its last 29 entries.
An external velocity vector stores world linear velocity, body angular
velocity and 29 joint rates. The articulated-body solver uses angular
velocity first and expresses both root velocities in the pelvis frame.

Each symmetric spatial inertia is about the body origin in body axes.
For mass `m`, centre of mass `c`, cross-product matrix `C = skew(c)`,
principal moments `d` and principal-to-body rotation `R`, its four blocks are

```text
R diag(d) Rᵀ + m C Cᵀ     m C
            m Cᵀ          m I
```

The upper left block is rotational. Reflected rotor inertia is in
`armature` and is added separately. The 30 bodies weigh 33.341142 kg.

## Drives and contact

Each hinge has a unit-ratio position drive. Clip the target to
`controlRange`, compute `kp * (target - angle) - kd * rate`, then clip
the torque symmetrically to the joint's `effortLimit` in N·m.
`jointRange` gives the physical joint limits, whereas the allowed target
range extends past those limits. Passive damping and friction loss are zero.

The floor is geometry 0 at world height zero. Robot geometries 1–33 are
31 capsules and two spheres (IDs 1 and 25). Endpoints are cap centres
expressed in the owning body's frame, with the positive local z end first.
A sphere has coincident endpoints. The seven sole capsules on each foot
are IDs 6–12 and 17–23. The 502 explicit pairs retain their fixture order.
The first 33 pair the floor with each robot geometry.

`contactDimension` is 3 for the 348 pairs involving the floor or a sole,
and 1 for the 154 remaining normal-only pairs. The explicit pair friction
overrides the per-geometry values. Sliding friction is 0.6 between soles
and 1.0 otherwise, including sole-floor pairs. The fixture's torsional and
rolling coefficients are inactive for these dimensions. Pair margins and
gaps and joint limit margins are zero. All pairs and hinge limits share
`solref` and `solimp`. These are nominal values before any per-world
randomization of foot friction or torso centre of mass (body 16).

The fixture uses 5 ms time steps and holds each command for four steps.
Its implicit-fast integrator and pyramidal Newton constraints define the
external reference. The paper benchmark increases the Newton iteration
limit from 5 to 10. The interactive `Plant` uses compliant contact.
The comparison runs `Constrained.advance` with a ten-iteration budget
and a Newton tolerance of 1e-8. The separate, untimed first-iteration
test uses a budget of one to locate the onset of numerical differences.

## Sources and notices

- The [Unitree G1 model in MuJoCo Menagerie][menagerie] is copyright
  (c) 2016-2023 HangZhou YuShu TECHNOLOGY CO.,LTD. ("Unitree Robotics").
  [Resources/LICENSE](Resources/LICENSE) reproduces its BSD 3-Clause license.
- [mjlab](https://github.com/mujocolab/mjlab), Copyright 2025, The mjlab
  Developers, supplied configuration values for the soles, contacts,
  joint limits, drive gains and setpoint ranges under the
  [Apache License 2.0](../../../../../LICENSE).
- The [NablaEngine fixture][fixture] incorporates those changes and omits
  visual meshes. [Resources/NOTICE](Resources/NOTICE) retains the relevant
  upstream attribution. This conversion expresses the fixture as numeric
  Modelica constants. The compliant example uses rotation matrices and
  endpoints. The constrained step also retains the original quaternion
  mounts and capsule poses to preserve the forward kinematics rounding order.

[fixture]: https://github.com/sailab-ai/NablaEngine/tree/ac6f419878f4da47dfe6859a8316b5a409fbd656/fixtures/mjlab
[menagerie]: https://github.com/google-deepmind/mujoco_menagerie/tree/f3b6013629c7b94f8ee93fd977b161fa8350f9bc/unitree_g1
