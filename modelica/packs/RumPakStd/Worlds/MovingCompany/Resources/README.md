# Moving Company

## View the course

From the repository root with Node 22 or later, start the development server.

```sh
preview=$(mktemp -d)
node packages/sim/serve-ocean-preview.mjs "$preview" "$preview" --port 4520
```

Open [Group](http://127.0.0.1:4520/sim/moving-company.html?view=group) to
compare nearby flights or
[Overview](http://127.0.0.1:4520/sim/moving-company.html?view=overview)
to inspect the reference course. The scene starts in preview mode. Displaying
4,096 copies does not start a training job.

Open the [10 kg lift replay](http://127.0.0.1:4520/sim/moving-company.html?view=lift)
and select **Handhold** to inspect the fingertip contacts. Scrub the one-second
recording to compare measured height and support force. The orange capsules
follow prescribed paths in the simulation. No policy acts in the replay.

- Drag to orbit and scroll to zoom. Double-click a cell in Group to inspect it.
- Use `view=all` for the whole batch or `view=box` for a handhold close-up.
- Add `&style=white` for the white studio or `&clean=1` to hide the controls.
- Add `&agibotWristCameras=1` to display the wrist camera housings.

The generated color textures supply spatial detail for the epoxy, maple,
rubber, enamel, kraft paper and carton printing. The shaders derive surface
relief and roughness from those textures and material parameters. Tape,
dimension marks, grid lines and corner marks use the scene dimensions.
These finishes affect the image only. All materials use the same mechanical
contact parameters unless the collision model explicitly changes them.

## Reproduce the stairs

[Unitree Robotics' terrain example](https://github.com/unitreerobotics/unitree_mujoco/blob/1eb6642e3f3fdfb7fb13a9794fd6a2dd93ea0e7d/unitree_robots/go2/scene_terrain.xml)
supplies the ten MJCF stair boxes in [stairs.xml](Source/stairs.xml).
See the [BSD 3-Clause license](Source/LICENSE-Unitree.txt).
The source file had SHA-256
`1c63b540d69e7ee4eefe7e13c1cf4981de51a7f22d8c21812bdb6a88635a7eea`.
The conversion moves the first riser to the origin, fills the space under
the stairs, and changes the tread from 200 to 320 mm. It retains the
150 mm rise and 1.5 m width. The landing and turning flights are defined in
`Layout.mo`. To verify the conversion and viewer geometry, run

```sh
course=modelica/packs/RumPakStd/Worlds/MovingCompany
cargo run --locked --profile msl-fast -p rumoca-import-mjcf --example stair_flight -- \
  "$course/Resources/Source/stairs.xml" 0.32 | diff - "$course/Flight.mo"
node --test packages/sim/test/moving-company.test.mjs
```

To rebuild the articulated viewer model from a matching ECS scene and
rest-pose export, point `PREVIEW` at the directory containing `scene.json`
and `poses.json` and `P1` at the vendor's `a3_ultra_p1d0` directory.
See the [AgiBot geometry notice](../../../Entities/AgibotA3Ultra/Resources/Visualization/NOTICE.md).
Install the build dependencies in `packages/sim` first.

```sh
rig=modelica/packs/RumPakStd/Entities/AgibotA3Ultra/Resources/Visualization
node packages/sim/build-training-rig.mjs "$PREVIEW" "$P1" "$rig/A3Training.glb"
```

## Physics checks

`Handling` connects a free six-degree-of-freedom payload to the ECS
collision system. The side panels surround two 122 × 42 mm open slots.
Eight strips approximate each quarter circle at the rounded ends. The
collision mask sends fingers to these panels and scenery to one outer
box. Steps use finite box contacts and the floor uses plane samples.
The rigid approximation omits cardboard bending and tearing.

Run the models under `RumPakStd.Worlds.MovingCompany.Checks` with the
Modelica Standard Library, Rumoca and RumPakStd loaded. For OpenModelica,
use the new backend and a fixed 0.5 ms fourth-order Runge–Kutta step.

- `Apertures` tests insertion and contact at both rims and ends.
- `SetDown` tests whether the floor supports the payload at the destination.
- `Lift` moves eight prescribed fingertips. A successful test checks the
  contact geometry and force transfer only. Robot control requires a
  separate test.

The 10 kg carton is a simulated stress case. No hardware load rating is implied.
See the [training plan](Training/Plan.md) and [adversarial review](Training/Review.md)
for the evidence required before scaling up.

## AgiBot contact checks

Generate `AgibotA3UltraP1.mo` using the [P1 profile](../../../Entities/AgibotA3Ultra/README.md).
The six imported boxes and 18 rounded cylinders drive the 24 hand
frames in `AgibotHandling`. The shared `LinkContact` functions map joint
velocities to those frames and return their wrenches to the floating
base and actuated joints. The command has no direct base wrench.

With the libraries and generated P1 package loaded, run these checks
from the repository root using OpenModelica's new backend.

```modelica
loadFile("modelica/packs/RumPakStd/Worlds/MovingCompany/Resources/Training/HandProbe.mo");
checkModel(HandProbe.Connected);
simulate(HandProbe.LinkPower, stopTime=6, numberOfIntervals=32, outputFormat="csv");
simulate(HandProbe.Cases, stopTime=.01, numberOfIntervals=1, outputFormat="csv");
```

`LinkPower` tests synthetic simultaneous loads against point Jacobians.
`Cases` aligns each finger with each opening independently. It checks
2 mm clearance, 0.1 mm compression, force and moment balance, and the
work of the **fixed** measured wrench under a small pose perturbation.
The finite difference tests force transmission. Contact forces themselves
can change with pose. Neither check simulates an autonomous two-handed lift.
Moving Company enables `useSolidObstacles` on the AgiBot. The sole spheres
query the flat floor and the same ECS boxes used for stair collision.
Each sphere reports the deepest contact, including riser and edge normals.
The activation margin only enlarges candidate bounds. It does not change
the physical radius. A sphere touching a tread and a riser simultaneously
still returns one contact. The height field remains available for sensing.

Run `RumPakStd.Worlds.MovingCompany.Checks.StairContacts` from 0 to 1 s
to check seven sole placements against analytical gaps, normals and arms.

## Run the native unpowered tests

Set `P1` to the generated `AgibotA3UltraP1.mo` file and `MSL` to the
directory containing `Modelica 4.1.0`, `ModelicaServices 4.1.0` and
`Complex.mo`. With the native Rumoca CLI on the path, run

```sh
probe=modelica/packs/RumPakStd/Worlds/MovingCompany/Resources/Training/ContactProbes.mo
for model in ContactPair ClearPair SoleCompression RiserTouch RiserClear; do
  rumoca sim "$probe" -m "$model" \
    --source-root "$P1" --source-root modelica/Rumoca \
    --source-root modelica/packs/RumPakStd \
    --source-root "$MSL/Modelica 4.1.0" --source-root "$MSL/ModelicaServices 4.1.0" \
    --source-root "$MSL/Complex.mo" --solver fixed-step \
    --t-end 0.0001 --dt 0.000025 -o "$model.html"
done
```

In `ContactPair`, the unpowered hands start slightly inside a free carton
away from the landing. Compare the horizontal components of
`carton.shell.wrench` and `reaction`. They should have opposite signs and
equal magnitudes. The initial force is about 265 N. In `ClearPair`, the
carton starts 5 mm farther away and the force should be negligible.
`SoleCompression` starts the lowest sole 1 mm below the approach to test the
direction of the ground reaction.

In `RiserTouch` the leading toe starts 1 mm inside the first riser. In
`RiserClear` it starts 1 mm outside. Both soles clear the approach by 10 mm.
Both poses should see the horizontal face normal. Only the first should
receive a horizontal force. The pose offsets use the imported P1 geometry.

These five tests use point penalty forces at the feet. `CoupledContact`
keeps the full constraint solver enabled for a separate startup test.
The CLI's `--dt` sets the output interval. To check integration error,
set the internal RK4 step using `fixed_step_backend_options(step, 4)`
in `rumoca_sim` and compare the same final time. The tests measure passive
contact. A grasp also requires a sustained load under actuator control.

## Torque probe and gradient limits

`ContactSensitivity` exposes the effort of independent joint 32 as the
parameter `torque` in N m. It uses the two-hand pose of `ContactPair`.
Velocity index 38 includes the six free-base coordinates. At zero torque,
the two models gave equal results for 9,261 named variables at each of the
five output times in the fixed-step command above.

To replay the independent trials without rebuilding, prepare one
`rumoca_sim::SimulationSession` for `ContactPair` with the same internal
and output intervals. Apply each effort with
`session.set_input("command[32]", effort)` before advancing, then call
`session.reset(0.0)` before the next trial. Set the input again after
each reset. Repeat the zero-command trial last and compare its entire
trace with the first. This exercises the robot's existing command vector.

To reproduce the trajectory derivative request, run

```sh
rumoca sim "$probe" -m ContactSensitivity \
  --source-root "$P1" --source-root modelica/Rumoca \
  --source-root modelica/packs/RumPakStd \
  --source-root "$MSL/Modelica 4.1.0" --source-root "$MSL/ModelicaServices 4.1.0" \
  --source-root "$MSL/Complex.mo" --solver rk-like \
  --t-end 0.0001 --dt 0.000025 --inspect objective-gradient \
  --grad-mode adjoint --wrt torque --terminal 'carton.v_w[1]'
```

Expect a diagnostic about switching relations. The continuous adjoint
requires smooth dynamics along the trajectory. Its static check rejects
a possible change of branch even if both fingers carry a load at every
recorded instant. A derivative of a discrete contact step would have to
account for the active contact geometry and friction branch.

For a numerical reference, independently run the same pose for 100 µs
with 256 equal RK4 intervals at zero and ±0.005 and ±0.010 N m. The two
centered differences for final horizontal carton speed are about
−0.000234135 and −0.000234131 m/s per N m, respectively. They test a
short response to a joint command. They do not verify a policy gradient.
Use the robot's initial state and the same step length for a local
forward check. The derivative of horizontal carton speed with respect
to a constant torque on joint 32 starts at zero. After four 0.390625 µs
RK4 intervals it is about −1.38707 × 10⁻⁷ m/s per N m. The forward
check differentiates the right-hand side at each stage, including the
algebraic variables. Compare against signed torque runs and use the
world-frame speed. The underlying speed states use body coordinates.

For a pointwise reverse check, build a reference `SolveRuntime` and use
`projected_rhs_vjp` at the same settled state as the forward check.
The input cotangent has one entry per state derivative. The returned
vectors cover independent states and the full parameter and input layout.
For example, seed the rate of `carton.v_b[1]` and read the state entry for
`carton.p[1]` to test the horizontal acceleration response to displacement.
The implicit solve propagates derivatives through algebraic variables.
Calling `prepare_reverse_sensitivity()?.with_call_backend(backend.as_ref())?`
allows the reference sweep to use the native typed calls from
`rumoca_sim::native_execution_backend(&model)` for this model. This still
uses the CPU reference tape and checks the transposed residual.

A pointwise derivative follows the selected contact branch. To test a
fixed-step rollout, propagate the cotangents backward through each of the
four RK4 stages and add the contributions from the constant input. Record
contact state for both perturbations. If the branches differ, report the
two one-sided slopes separately. This check excludes event-time sensitivity
and does not change admission of the continuous trajectory adjoint.

The coarse five-point output above is only a comparison between the two
models. With the default step the second finger appears to unload too
early.

## Reproduce the contact checks

In OpenModelica with the new backend and the libraries above loaded, run
the following from the repository root. The independent orientation set
uses the same sizes and depths. Both checks assert that all imposed
overlaps produce an upward reaction above 1 N, all separated controls
stay below that threshold and the half-supported flat load is preserved.

```modelica
loadFile("modelica/packs/RumPakStd/Worlds/MovingCompany/Resources/Training/CartonEdgeProbe.mo");
simulate(CartonEdgeProbe.Cases, stopTime=.001, numberOfIntervals=1, outputFormat="csv");
simulate(CartonEdgeProbe.HeldOut, stopTime=.001, numberOfIntervals=1, outputFormat="csv");
simulate(RumPakStd.Worlds.MovingCompany.Checks.Lift, stopTime=1, numberOfIntervals=2000,
  method="gbode", simflags="-gbm=rungekutta -gbctrl=const", tolerance=1e-6,
  outputFormat="csv", variableFilter="height|supported");
```

To regenerate the replay, run the compiled fixture from its output
directory. Sample every 5 ms for playback. The solver still advances
at 0.5 ms. The last row at a repeated event time supplies the pose.

```sh
./RumPakStd.Worlds.MovingCompany.Checks.Lift -s=gbode -gbm=rungekutta -gbctrl=const \
  -variableFilter='lift|height|supported|hands\[[1-8]\].position\[[1-3]\]' -r=contact-trace.csv
awk -F, 'NR==1 || ($1*200-int($1*200+.5))^2 < 1e-12' contact-trace.csv > lift.csv
```

Replace `packages/sim/viewer/worlds/moving-company/lift.csv` with that file
and run `node --test packages/sim/test/moving-company.test.mjs` from the root.
