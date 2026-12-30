# MuJoCo primitive distance adapter

Run this adapter in the [benchmark shell](../README.md#reproduce).

```sh
cargo xtask collision distance --engine mujoco
```

Supply one whitespace-delimited query per line. Coordinates, radii and box
half-extents are in metres. Radii and extents must be positive. For example,

```text
sphere_sphere 0 0 0 1 3 0 0 1
sphere_box 0 0 0 0.2 0 0 0 2 1 3
```

The results here are 1 m separation and −1.2 m penetration. Standard output
contains one signed distance per case in input order, at 17 significant
digits. The optional repetition count defaults to 1. Standard error reports
`ns/query: NUMBER`.

The C loop calls the registered `mjCOLLISIONFUNC` sphere–sphere and
sphere–box functions. It sets the primitive sizes and world-space centres
for each case. Box axes remain aligned with the world. Each pair's contact
margin exceeds its centre distance, so separated pairs also return a distance.
Timing includes those per-query data writes, collision dispatch and storing
the result. Parsing, model and data allocation, forward kinematics and output
occur outside the timer. This measures primitive narrow-phase queries.

## Mechanical step parity

`DampedContactProbe` compares a single 5 ms mechanical step with the official
MuJoCo 4.1.0 WebAssembly runtime. It uses a sphere and plane, one slide joint,
implicit joint damping, armature, and a single frictionless contact. Each case
gives both implementations the same state and compares the normal force and
the next position and velocity.

`CoupledContactProbe` compares the Newton solve on a two-DOF body with two
simultaneous contacts, pyramidal contact friction, and load-independent joint
friction. The replay covers both dry friction bounds and the quadratic region
between them. Both solvers receive the mass, constraint rows, regularization,
reference acceleration, free acceleration and friction limits assembled by
MuJoCo. A complete MicroDuck comparison also requires matching articulated
state updates, collision and constraint assembly, joint limits and the controller.

Build the fixture from the Rumoca repository root, then run it with an
installed `@mujoco/mujoco` 4.1.0 package, a MicroDuck Web checkout that
provides `buildFmu` and `openFmuSession`, and `@bytecodealliance/jco-transpile`.
The comparison was developed against MicroDuck Web revision
`f567b8c452d5c759436a568ffad5632dc1046916` and jco-transpile 0.23.0.

```sh
fixture=infra/modelica_models/tools/collision_bench/mujoco
rumoca compile "$fixture/DampedContactProbe.mo" --source-root modelica \
  --target fmi-ls-wasm-kernel -o /tmp/rumoca-mechanical-step
rumoca compile "$fixture/CoupledContactProbe.mo" --source-root modelica \
  --target fmi-ls-wasm-kernel -o /tmp/rumoca-coupled-contact
node "$fixture/compare-integration.mjs" \
  /tmp/rumoca-mechanical-step/DampedContactProbe.fmu \
  "$MUJOCO_PACKAGE" "$MICRODUCK_WEB" "$JCO_MODULE" \
  /tmp/rumoca-coupled-contact/CoupledContactProbe.fmu
```

`MUJOCO_PACKAGE` is the installed package directory. `JCO_MODULE` is the path
to jco-transpile's `dist/index.js`.

Append `--time` to time the one-degree-of-freedom mechanical step after verifying
numerical parity. Both implementations receive the same sequence of positions and
velocities and return the contact force and next state. The first pass warms up
each engine. Nine paired rounds alternate which engine runs first, with 30,000
steps per engine per round and a checksum of every timed output. The report
includes raw round timings and the median paired Rumoca-to-MuJoCo time ratio.
Setup, loading and initialization run outside the timer.

The timing includes the Rumoca FMI input/output and the MuJoCo JavaScript
input/output calls. MuJoCo warm-starting is disabled for the independent cases.
Use this measurement to compare the two single-step interfaces. Whole-robot
timings also need matched geometry, contact parameters, joint dynamics,
substeps and policy updates, with pose and contact differences reported alongside
wall-clock time.

The Rumoca Modelica code is distributed under Apache-2.0. The papers below
describe the mathematical methods. Several routines also adapt MuJoCo source:
the contact manifold recovery follows MuJoCo 4.1.0, and the primal line search
follows MuJoCo 3.11.0.
The affected files retain their attribution. [Rumoca library notices](../../../../../NOTICE)

The primitive fixtures construct their own shapes. The MicroDuck comparisons
load the Pollen model assets and policy from the external inputs documented
below. The reference engine and Web tooling are also installed separately.
[MuJoCo license](https://github.com/google-deepmind/mujoco/blob/4.1.0/LICENSE)
· [MicroDuck Web tooling](https://github.com/CogniPilot/microduck_web/tree/f567b8c452d5c759436a568ffad5632dc1046916)

- Todorov, Erez, and Tassa (IROS 2012) present the original MuJoCo engine,
  including its articulated dynamics and contact algorithms.
  [MuJoCo: A Physics Engine for Model-Based Control](https://homes.cs.washington.edu/~todorov/papers/TodorovIROS12.pdf)
- Todorov (ICRA 2014) derives the regularized convex contact and constraint
  formulation, including dry friction and the pyramidal cone approximation.
  [Convex and Analytically-Invertible Dynamics with Contacts and Constraints](https://homes.cs.washington.edu/~todorov/papers/TodorovICRA14.pdf)
- Gill, Golub, Murray, and Saunders (1974) describe rank-one modifications
  to Cholesky factorizations. The MuJoCo 3.11.0 Newton implementation applies
  these updates when the set of quadratic constraint rows changes.
  [Methods for Modifying Matrix Factorizations](https://doi.org/10.1090/S0025-5718-1974-0343558-6)
  [MuJoCo 3.11.0 Newton solver](https://mujoco.readthedocs.io/en/3.11.0/computation/index.html#constraint-solver)

## Articulated constraint replay

`ArticulatedContactProbe` replays 105 standing, walking and sitting snapshots
from the [Pollen Robotics browser simulator](https://huggingface.co/spaces/pollen-robotics/microduck-simulator).
The capture reads the simulator's 26 velocity coordinates, including the
arena ball, and up to 48 constraint rows. It uses the original robot,
policies and collision geometry, with dense Newton, tolerance `1e-13`, and
warm starting disabled to obtain the reference forces for individual states.
Each Rumoca solve reproduces the accelerations and row forces using the same
mass and assembled constraint terms. The optional `ArticulatedStepProbe`
also advances the state by 5 ms using implicit joint damping and the
quaternion updates for the floating MicroDuck and arena ball.

The optional `MicroDuckTreeProbe` builds the robot's mass matrix and bias
forces from the recorded masses, inertias, hinge frames, and poses using
MultiBodyLie. It compares the 20 robot velocity coordinates with the
corresponding block in MuJoCo.

`MicroDuckConstraintSystemProbe` assembles the point-contact and dry-friction
rows from captured contact manifolds, body poses, and joint kinematics. It
rebuilds the Jacobian, the compliance and damping terms, and the
regularization before advancing the state. Both implementations use the
captured mass and free acceleration for this replay. The fixture covers
pyramidal contact and dry joint friction. A full comparison still needs
collision detection, joint limits, and controller execution in the timed loop.

Install Playwright and its Chromium browser for the capture, then run the
following alongside the two fixtures above. The capture saves only numerical
solver inputs and outputs.

```sh
node "$fixture/capture-pollen-constraints.cjs" /tmp/microduck-constraints.json
rumoca compile "$fixture/ArticulatedContactProbe.mo" --source-root modelica \
  --target fmi-ls-wasm-kernel -o /tmp/rumoca-articulated-contact
rumoca compile "$fixture/ArticulatedStepProbe.mo" --source-root modelica \
  --source-root "$fixture" --target fmi-ls-wasm-kernel -o /tmp/rumoca-articulated-step
rumoca compile "$fixture/MicroDuckTreeProbe.mo" --source-root modelica \
  --target fmi-ls-wasm-kernel -o /tmp/rumoca-articulated-tree
rumoca compile "$fixture/MicroDuckConstraintSystemProbe.mo" --source-root modelica \
  --source-root "$fixture" --target fmi-ls-wasm-kernel -o /tmp/rumoca-constraint-system
node "$fixture/compare-integration.mjs" \
  /tmp/rumoca-mechanical-step/DampedContactProbe.fmu \
  "$MUJOCO_PACKAGE" "$MICRODUCK_WEB" "$JCO_MODULE" \
  /tmp/rumoca-coupled-contact/CoupledContactProbe.fmu \
  /tmp/rumoca-articulated-contact/ArticulatedContactProbe.fmu \
  /tmp/microduck-constraints.json \
  /tmp/rumoca-articulated-step/ArticulatedStepProbe.fmu \
  /tmp/rumoca-articulated-tree/MicroDuckTreeProbe.fmu \
  /tmp/rumoca-constraint-system/MicroDuckConstraintSystemProbe.fmu --time
```

The articulated timings measure Rumoca's constraint solve, optional state
update, and optional row assembly, including FMI I/O. The MuJoCo capture
supplies reference values for accuracy. The scalar probe supplies paired
engine timings.

On the Ryzen 9 5950X test machine, three alternating runs per build on the
same logical CPU measured a mean of 1.21 ms for the bisection version of the
assembled-constraint solve and 1.06 ms for safeguarded Newton line search.
All 105 articulated snapshots matched with a maximum acceleration error of
`2.88e-13` and a maximum next-velocity error of `2.23e-15`. The mass and
bias assembly took about 0.09 ms including FMI I/O. In Chromium, the Ocean Web
position-servo boardwalk worker averaged 20.4 ms per 20 ms control tick with
its adaptive-contact plant.

The combined constraint and integration replay matched 4,126 rows across
the 105 snapshots. The largest differences were `5.56e-17` for the
Jacobian, `5.60e-13` for constraint forces, and `2.16e-14` for next
velocity. The fixture averaged 1.22 ms per 5 ms step with FMI input/output
and diagnostic readback before the sparse Hessian change.

Assembling only the nonzero Hessian entries reduced the articulated solve
from 0.940 ms to 0.525 ms across three alternating pairs pinned to one
logical CPU. Both builds used the same FMI fixture and matched the
reference force and acceleration errors above.

## Replay from joint state and servo commands

The staged replay runs the inertial tree, free motion, row assembly, and
constrained step as four FMI-LS-Wasm components in sequence. The free-motion
component computes the servo forces and free acceleration and adds the arena
ball's inertia. The host transfers arrays between components. The only
per-frame dynamics inputs beyond state, control, and the recorded non-servo
effort are the contact manifolds and, for the warm pass, the previous
substep's acceleration.

Build the free-motion and assembly fixtures alongside the existing tree
and step fixtures. Append all three archives below after the contact
system archive in the comparison command, before `--time`.

```sh
rumoca compile "$fixture/MicroDuckFreeMotionProbe.mo" --source-root modelica \
  --source-root "$fixture" --target fmi-ls-wasm-kernel -o /tmp/rumoca-free-motion
rumoca compile "$fixture/MicroDuckConstraintAssemblyProbe.mo" --source-root modelica \
  --source-root "$fixture" --target fmi-ls-wasm-kernel -o /tmp/rumoca-constraint-assembly
```

```text
/tmp/rumoca-free-motion/MicroDuckFreeMotionProbe.fmu
/tmp/rumoca-constraint-assembly/MicroDuckConstraintAssemblyProbe.fmu
/tmp/rumoca-articulated-step/ArticulatedStepProbe.fmu
```

Six alternating replay trials pinned to one logical CPU of the Ryzen 9
5950X measured a median of 0.976 ms per 5 ms step cold and 0.872 ms with
warm starts. The warm-run stage medians, including host transfers and
diagnostic readback, were 0.084 ms for the inertial tree, 0.113 ms for
free motion, 0.140 ms for row assembly, and 0.536 ms for the solve and
integration. Across the 105 warm snapshots, the maximum acceleration error
was `8.67e-13` and the maximum next-velocity error was `3.78e-15`.
Collision detection and policy inference are outside these timings.

In the isolated constraint-solve fixture, the median of six alternating
trials was about 0.543 ms for the original cold solver and 0.500 ms using
the previous acceleration. The reference snapshots use cold MuJoCo
solves. The warm candidate is accepted only when it lowers the same
objective used by the cold solve. The largest warm acceleration error
against MuJoCo was `2.10e-13`.

To measure the effect of combining the inertial tree and free-motion
stages, build the fused fixture and add
`--fused-motion=/tmp/rumoca-fused-motion/MicroDuckInertiaMotionProbe.fmu`
to the same comparison command.

```sh
rumoca compile "$fixture/MicroDuckInertiaMotionProbe.mo" --source-root modelica \
  --source-root "$fixture" --target fmi-ls-wasm-kernel -o /tmp/rumoca-fused-motion
```

In six alternating trials, the warm replay measured 0.836 ms per step
with separate inertial and free-motion components and 0.793 ms with
the fused component. Both paths matched the same 105 reference states
with a maximum next-velocity error of `3.78e-15`.

The tree replay computes mass and bias without computing the unused free
acceleration. Its change of velocity basis rotates the three linear
coordinates and permutes the others. In eight alternating pairs, these
changes reduced the median fused-motion stage from 0.123 ms to 0.108 ms.
The largest difference between the two fused builds was `2.85e-14`
across the mass, motion, and body-pose outputs.

Solving the Newton matrix directly with one right-hand side reduced the
median warm constraint-and-integration fixture time from 0.582 ms to
0.432 ms across six alternating pairs. Both builds matched the reference
acceleration within `2.10e-13` across all 105 states.

With the fused inertial component and the direct Newton solve together,
the median warm replay was 0.663 ms per 5 ms step on the same machine.
The constraint solve and integration took 0.392 ms of that replay.
The largest next-velocity error was `3.78e-15` against MuJoCo.

The implicit damping update now reads the existing Cholesky factor during
back substitution. Removing the transpose and repack improved the
constraint-and-integration fixture in 11 of 12 alternating comparisons.
The median paired improvement was 8.6%, with the same acceleration error
of `2.10e-13` across the reference states.

The Newton iteration now carries the contact and inertia products along
the search direction and recomputes them at the accepted acceleration.
In twelve alternating same-CPU comparisons, this reduced the median
constraint-and-integration fixture time from 0.310 ms to 0.300 ms with
the same peak error on the reference states.

The dense Newton solve updates only the lower triangle of its matrix.
It was faster in nine of twelve alternating cold-start comparisons,
with a median paired reduction of 5.6%. Both builds had a peak absolute
error of `2.88e-13` across the 105 constraint-and-integration snapshots.

The `MicroDuckRowsAndMotionProbe` fixture also evaluates row assembly in
the same component. It calls the row assembler directly so its discrete
input values are available in the same evaluation as the pose. Compile it
with the same source roots as the fused-motion fixture and append
`--fused-rows=/tmp/rumoca-fused-rows/MicroDuckRowsAndMotionProbe.fmu`
to the comparison command. With the contiguous Float64 host bindings,
the median on the loaded test machine was 0.769 ms per step for
the fused-row component and 0.838 ms with a separate assembly component.
The numerical results matched exactly between the two paths.

## Ground contact witnesses

The capture also stores Pollen's compiled convex-hull vertex order and
adjacency lists, mesh mounts, body poses, and arena plane. The fixture
computes each mesh pose from its body pose in Modelica. `MeshPlane` uses
those poses and hulls to generate contact gaps and world-space witness
midpoints. Its ordered manifold selection is adapted from
[MuJoCo 3.11.0's Apache-2.0 plane–convex solver](https://github.com/google-deepmind/mujoco/blob/3.11.0/src/engine/engine_collision_convex.c#L882-L1008).
The graph and tolerance are part of the geometry inputs.

```sh
rumoca compile "$fixture/MeshPlaneProbe.mo" --source-root modelica \
  --target fmi-ls-wasm-kernel -o /tmp/rumoca-plane-mesh
node "$fixture/compare-plane-mesh.mjs" /tmp/rumoca-plane-mesh/MeshPlaneProbe.fmu \
  /tmp/microduck-constraints.json "$MICRODUCK_WEB" "$JCO_MODULE"

rumoca compile "$fixture/MicroDuckPackedGroundProbe.mo" --source-root modelica \
  --target fmi-ls-wasm-kernel -o /tmp/rumoca-packed-ground
node "$fixture/compare-packed-plane-mesh.mjs" \
  /tmp/rumoca-packed-ground/MicroDuckPackedGroundProbe.fmu \
  /tmp/microduck-constraints.json "$MICRODUCK_WEB" "$JCO_MODULE"
```

All 409 mesh-to-plane contacts agreed across 105 reference poses. The
largest difference was 7.81e-18 m in contact gap and 1.12e-16 m in a
witness coordinate. The packed fixture submits the body poses to one
FMI session and shares a single graph across the meshes. Six alternating
same-CPU runs measured median times of 1.18 ms with separate sessions and
0.363 ms with packed integer graph inputs. The final packed fixture stores
exact integer indices in Float64 arrays and decodes entries as it traverses
the graph. It measured 0.108 ms per pose and retained the same numerical
agreement.

The packed probe also computes the arena ball's plane contact. Add
`--floor-manifolds=/tmp/rumoca-packed-ground/MicroDuckPackedGroundProbe.fmu`
alongside `--fused-motion` to feed the computed manifold to row assembly
and the Newton step. That mode supplies the 5 ms step with the reference
joint state and servo commands. The inertia, poses, ground contacts,
constraint rows, and state update all come from Modelica. On the 105
reference states, it matched MuJoCo's next velocities within `2.27e-14`
and took a median of 0.918 ms per 5 ms step. The benchmark covers the
Pollen flat arena and uses recorded controller commands.

To evaluate the same geometry and assemble the constraint rows in a single
Modelica call, build the ground-row fixture:

```sh
rumoca compile "$fixture/MicroDuckPackedGroundConstraintProbe.mo" --source-root modelica \
  --source-root "$fixture" --target fmi-ls-wasm-kernel -o /tmp/rumoca-ground-rows
```

Pass `--ground-rows=/tmp/rumoca-ground-rows/MicroDuckPackedGroundConstraintProbe.fmu`
alongside `--fused-motion` to use this stage in the feedback and continuous
replays. Include `--floor-manifolds` and `--time` to time both arrangements
on the same 105 captured states. The two arrangements share the
`Rumoca.Collision` algorithms and have identical worst next-velocity error
of `1.59e-13` in that warm-start run. The combined ground contact and
assembly stage took 146 µs per step, down from 285 µs. The whole physics
step fell from 799 to 653 µs across six trials.

For the two-stage replay, build the combined ground and integration fixture.

```sh
rumoca compile "$fixture/MicroDuckGroundStepProbe.mo" --model MicroDuckGroundStepProbe \
  --source-root modelica --source-root "$fixture" --target fmi-ls-wasm-kernel -o /tmp/rumoca-ground-step
```

Pass `--ground-and-step=/tmp/rumoca-ground-step/MicroDuckGroundStepProbe.fmu`
alongside `--fused-motion`. The first FMU computes inertia, free acceleration
and body poses. The second generates the contact manifolds, assembles the
constraint rows, solves for acceleration and integrates the state. The
48-by-26 Jacobian stays inside that FMU. Both layouts call the same Modelica
contact law and solver. The two-stage replay includes both session transfers in its physics time.

The paired CI benchmark uses `MicroDuckControlIntervalProbe`. The same
tree, actuator, ground-contact and integration functions run four times
within one FMI call per 50 Hz control update. Joint mount and body inertia
frames are prepared once per control interval. Every 5 ms step recomputes
the current body poses, contacts, forces and accelerations and checks
Newton convergence. To run this layout locally, build the interval FMU
and add `--control-interval=/tmp/rumoca-interval/MicroDuckControlIntervalProbe.fmu`
to the comparison command.

```sh
rumoca compile "$fixture/MicroDuckControlIntervalProbe.mo" --model MicroDuckControlIntervalProbe \
  --source-root modelica --source-root "$fixture" --target fmi-ls-wasm-kernel -o /tmp/rumoca-interval
```

Before timing, the harness switches the same FMU to one substep and checks
the next state, forces and per-island Newton iteration counts against the
reference. It restores four substeps for the feedback and recorded-control
runs. The feedback times include observations, policy inference, servo
commands, FMI transfers and all four physics steps.

The capture also stores the servo commands for the complete standing,
walking, and sitting sequences. The ground replay feeds each computed
state into the next substep. It reproduces 105 four-substep intervals and
three uninterrupted 560-step trajectories. After 2.8 simulated seconds,
the largest final-coordinate difference across the three trajectories
was `3.91e-10` in position and `5.93e-9` in velocity.

## Closed-loop Pollen policy

Capture with `--feedback` to retain the reference gyro, observations, and
policy actions. The capture synchronizes the gyro and pose at each
control boundary and records the hashes of the loaded ONNX weights.
Build the Modelica observation and servo-command component with

```sh
rumoca compile "$fixture/MicroDuckArenaPolicyProbe.mo" --source-root modelica \
  --target fmi-ls-wasm-kernel -o /tmp/rumoca-arena-policy
```

Add `--arena-policy=/tmp/rumoca-arena-policy/MicroDuckArenaPolicyProbe.fmu`,
`--walking-onnx=PATH`, and `--sitstand-onnx=PATH` to the floor replay
command. The host validates both ONNX files against the reference
capture. The walking and standing cases use Pollen's arena walking
policy. The sitting case switches to the sit/stand policy at tick 30.

The observation, action, and servo command matched exactly at the 105
sampled states. In the continuously fed-back sequences, the largest
final-coordinate difference over the three 560-step runs was
`5.14e-7` in position and `1.76e-5` in velocity. One headless run
with the incremental Newton solver measured 4.26×, 5.46× and 5.74×
realtime for standing, walking and sitting on this computer, including
policy inference.

Capture with `--feedback --slope=5,5` to exercise the contact frame on
a floor with 5° pitch and 5° roll. The Modelica probe builds the tangent
basis from the plane normal using
[MuJoCo 3.11.0's contact-frame convention](https://github.com/google-deepmind/mujoco/blob/3.11.0/src/engine/engine_util_spatial.c#L2132-L2175).
It reproduced all 213 mesh witnesses and 93 ball contacts in the
inclined trace. The live-policy runs matched the reference endpoints
within `9.13e-7` in position and `1.30e-5` in velocity.

### Paired engine timing

Capture a flat reference with `--feedback --model-binary=/tmp/pollen.mjb`.
Add `--paired-mujoco=/tmp/pollen.mjb` to the closed-loop benchmark and use
`MicroDuckPrimalStepProbe.fmu` as the final step archive. It is built with
the same command as `ArticulatedStepProbe.fmu`, using
`MicroDuckPrimalStepProbe.mo` as the source.
The host loads the exact compiled arena model in MuJoCo 4.1.0, resets
both engines to the same recorded initial state, and runs the same
Modelica observation function and ONNX controller for either engine.
Both do four 5 ms Euler substeps per policy update with dense Newton,
pyramidal friction, warm start disabled, and caps of 24 Newton iterations
and 56 line evaluations. Both pass the product `1e-13 * 1e-13` to the
bracketed Newton line search. The absolute slope threshold multiplies
that product by the direction norm and the inertia trace of the block
being solved. MuJoCo computes islands of its constraint graph and updates
the Cholesky factor when a row changes state. The Rumoca fixture supplies
the duck's 20 coordinates and the ball's 6 coordinates as a candidate
partition. The shared solver checks inertia and constraint coupling before
using it. This benchmark variant adds or removes each changed row's
rank-one contribution from the Cholesky factor and rebuilds the factor
if a downdate loses a positive pivot. The benchmark uses MuJoCo's
inertia-scaled primal Newton stopping criteria at `1e-13`. Before
measuring throughput, the comparator checks the accepted Newton step
counts for both bodies at every captured state. The 105-frame capture
matched all 512 cold-start steps and all 301 steps when both engines
received the same captured warm acceleration. The warm-start cost
comparison includes the full system before dispatching independent islands.
[MuJoCo 3.11.0 solver implementation](https://github.com/google-deepmind/mujoco/blob/b85fdca54f0e0038b804af146a0b4e94199e00d0/src/engine/engine_solver.c)

Paired timing uses cold starts by default. Add `--paired-warm-start` to
enable warm starts in both engines. That run still checks the original
cold capture before validating the live warm trajectory against MuJoCo
with the same initialization.

Medians across six alternating trials on one logical CPU are below.
Each default feedback replay advances the 2.8 simulated seconds in the
recorded reference. Physics includes the host interface and all work to
advance the state, including collision detection and row assembly. The
full feedback times also include observations, ONNX execution, and servo
commands.

To include the world transforms Ocean Web consumes, build the pose fixtures
with the same FMI 3 LS-Wasm compile command. The comparison workflow exposes
these choices under **Body pose readback for both engines**.

- `--rig-control-interval=MicroDuckPoseIntervalProbe.fmu` publishes all
  15 body transforms together with the integrated state every 20 ms of
  simulation time. Use this in place of the normal control interval flag.
- `--control-interval=MicroDuckControlIntervalProbe.fmu --sampled-rig=MicroDuckRigPose.fmu --rig-sim-hz=1.5`
  publishes 45 poses in 30 simulated seconds. This corresponds to a 30 Hz
  display at 20× real time. Both engines advance all 6,000 physics steps
  and evaluate the policy 1,500 times in that interval.

Both timings include packing the final world position and orientation of
each link. The untimed correctness pass independently recomputes those
transforms with MuJoCo from the same generalized coordinates. The reported
pose error isolates forward kinematics. Trajectory agreement between the
two engines is checked separately. The benchmark ends at pose publication,
before GPU rendering.

To time the application entry point, compile `MicroDuckClockedPlant` and pass
`--clocked-plant=MicroDuckClockedPlant.fmu` alongside `--control-interval`.
The FMU stores the positions, velocities and Newton acceleration between calls
to `fmi3DoStep`. One 20 ms clock tick integrates four 5 ms physics steps.
Before timing, the benchmark checks every tick against the four-step kernel
using the same live policy commands. The check covers state, contact forces,
convergence and Newton iteration counts. It also checks the initial state and
a communication step that ends before the first tick. The ordinary MuJoCo
trajectory and speed gates run on the clocked plant. The workflow exposes
this as **Drive the arena through FMI doStep** and uses the same runner.

Add `--feedback-seconds=30` for sustained timing on the same capture.
The duration must cover the recorded command sequence and be a multiple
of the 20 ms policy period. Both engines still check the original 2.8 s
endpoint. Beyond the recording, they hold the final desired command and
run fresh ONNX inference from each engine's own state at every policy tick.
Each trial resets to the recorded initial state. The six alternating
timed trials must reproduce their engine's verified endpoint.

The separate `extendedFeedback` report gives the Euclidean distance
between the two final trunk positions in metres and the maximum absolute
position and velocity coordinate differences over all policy ticks.
`firstToleranceViolation` records the first one-based policy step exceeding
either tolerance and its coordinate errors.
Position coordinates include translation, quaternion components, and
joint angles. Velocity coordinates include linear and angular velocities.
The command fails if any motion exceeds the existing position and velocity
tolerances of `2e-3` and `2e-2`. Throughput on a divergent trajectory is
diagnostic. For example, the flat-ground probe can diverge during an
extended walk that reaches arena walls or the heightfield present in the
MuJoCo model.

Add `--finite-arena` to a paired run using the control interval FMU to
exercise finite wall and terrain contacts. The fixture loads the pinned
heightfield samples from the reference MJB and rejects separated convex
hulls before evaluating penetration. The wall query returns one witness,
and the triangle-prism terrain query can choose different witnesses from
MuJoCo's CCD. The arena ball uses its existing plane contact. The full
trajectory gate also applies to this diagnostic comparison. With
`--clocked-plant`, both Rumoca entry points use the same geometry and the
replay checks their states, contact forces and Newton iterations.
Add `--wall-manifolds` to supply the original convex mesh polygons from
the same MJB, so the finite wall queries can produce multiple witnesses.

Add `--reseeded-walk` to a 30 s warm run with `--control-interval` and
`--finite-arena --wall-manifolds`. The benchmark captures all 6,000 physics
inputs from the live MuJoCo walking policy. Both engines then take one 5 ms
step per sample from the same position, velocity, command and Newton warm
acceleration. It checks peak position, velocity and acceleration errors and
reports peak contacts, peak active constraint rows, and contact and row
count mismatches. The pinned walk reaches eight contacts and 52 rows. The
arena fixture sizes its buffers to fit that peak and asserts on overflow.
The reference reports the ball touching the floor at zero gap on the
first step and assigns it no constraint row. Rumoca starts counting that
contact when the ball penetrates the floor.

The reseeded timing reports six alternating runs of the one-step physics
calls, including host state transfer and output reads. It excludes ONNX,
policy observation, and the clocked FMI `doStep` wrapper. The separate
full-feedback comparison still checks independent trajectories, and the
command fails if the free-running trajectory exceeds its tolerance.

Use `--min-feedback-realtime=20` to check a machine against a 20× real-time
target. Each of standing, walking and sitting must meet the target with
the live policy. The harness prints the median for each motion before
reporting any that fell below the target.

Pass `--require-faster` to use the paired replay as a performance test. It
requires every motion to pass the trajectory checks and show a median
paired speedup greater than one for both physics and full feedback. It
prints each motion's timings, accuracy, and paired ratios before reporting
any speed failure. Use a dedicated runner so both engines share the same
CPU and work runs without unrelated load.

The [MicroDuck engine comparison workflow](../../../../../.github/workflows/microduck-benchmark.yml)
builds the FMI 3 LS-Wasm fixtures and the pinned Pollen simulator on one
runner, captures the arena and policy inputs, and uploads the timing
report. Run the workflow in report mode while tuning performance. Enable
`require_faster` to enforce the speed test. The workflow defaults to
matched warm starts. Clear `warm_start` to time cold starts, or select
`sustained` to run the 30-second trajectory check in the same job.

### Matched MicroDuck feedback benchmark, December 2026

On an AMD Ryzen 9 5950X, Rumoca and MuJoCo each ran in WebAssembly on
the same logical CPU with the live, single-threaded Pollen ONNX policy.
The table gives simulated seconds per wall-clock second for a 2.8-second
motion without rendering. The four rounds ran cold, warm, warm, cold.
Each cell uses the median wall time of 12 trials, alternating engines
within each round. Both solvers accepted exactly 512 cold Newton steps
and 301 warm Newton steps over the same 105 captured states.

| Motion | Rumoca cold | MuJoCo cold | Rumoca warm | MuJoCo warm |
| --- | ---: | ---: | ---: | ---: |
| Standing | 19.68× | 27.74× | 24.79× | 30.09× |
| Walking | 29.15× | 35.66× | 26.85× | 33.31× |
| Sitting | 25.62× | 33.84× | 28.75× | 33.92× |

A separate six-trial, 30-second warm run on the same machine reached
23.33× standing and 27.85× sitting while passing the full trajectory
checks. MuJoCo reached 31.73× and 39.00×, respectively. Walking failed
the trajectory check with 1.41 m between the final trunk positions.
In the reference arena the feet can contact the heightfield, and the
jaw reaches the top edge of a finite wall. The integrated Rumoca fixture
currently supplies an infinite floor. These results cover the headless
arena plant. The Ocean Web worker uses a separate plant.

The same 30-second warm comparison also ran in a dedicated module worker
in headless Chromium 157.0.8103.78 on the 5950X. Both engines and live
ONNX inference ran in that worker. The browser and its child processes
shared one logical CPU. Six alternating trials per engine gave these
median simulated seconds per wall-clock second.

| Motion | Rumoca | MuJoCo | Trajectory agreement over all 1,500 policy ticks |
| --- | ---: | ---: | --- |
| Standing | 29.52× | 42.21× | Passed |
| Walking | 36.45× | 45.05× | Failed, 1.41 m final trunk separation |
| Sitting | 37.57× | 46.97× | Passed |

Chromium reproduced the same final trunk separation as Node for all
three motions. This isolates browser worker execution of the arena FMU
and policy. Ocean Web rendering, world interactions and its current
MicroDuck plant require a separate end-to-end measurement.

### Earlier partitioned-plant timing

| Motion | Rumoca physics per step | MuJoCo physics per step | Rumoca feedback | MuJoCo feedback |
| --- | ---: | ---: | ---: | ---: |
| Standing | 1,408 µs | 112 µs | 848.9 ms | 96.8 ms |
| Walking | 896 µs | 74 µs | 550.1 ms | 67.5 ms |
| Sitting | 1,325 µs | 126 µs | 808.4 ms | 118.4 ms |

The 105-frame constraint replay used two MuJoCo islands in 102 frames.
Across 12 alternating pairs on one logical CPU, the isolated Rumoca
constraint and integration step took 15.9% longer at the median after
adopting the MuJoCo line search. The largest absolute difference from
the reference across the checked acceleration, force and state outputs
was 3.6e-13.

With the bracketed search in both builds, providing the two-block
partition reduced the isolated step time by 6.5% at the median of
12 alternating pairs on one logical CPU. The largest absolute difference
from the reference across the checked outputs was 3.2e-13.

Packing rows that move along each search direction and returning early
when a one-sided Newton proposal rounds to the current point reduced
the isolated step time by 6.7% across 12 alternating pairs. The peak
error stayed at 3.2e-13. Across six alternating closed-loop trials
against the original two-block build, the median time ratios decreased
by 0.8% for standing, 3.0% for walking, and 3.8% for sitting.

Across 12 alternating isolated-step pairs, the rank-one variant took
1.76 times as long as rebuilding the factor. Peak error stayed at
3.2e-13 across 105 frames. In the warmed Linux `perf` sample of the
rank-one variant, the native memory-move routine and WebAssembly
memory-copy wrapper accounted for 27.3% of sampled user CPU cycles.
The dense update equations are from the
[MuJoCo 3.11.0 Cholesky update](https://github.com/google-deepmind/mujoco/blob/b85fdca54f0e0038b804af146a0b4e94199e00d0/src/engine/engine_util_solve.c#L95-L135).

### Ocean boardwalk contact

`MicroDuckBoardwalkPlant.mo` uses the indexed top triangles of the authored
Ocean island planks and helipad footbridge. Its `boardwalkOrigin` locates
the deck frame in the plant's east, north, up coordinates. The walking
surface includes the authored plank gaps and ends at the outside edges.
The Modelica provider uses one-sided deck triangles. The benchmark
omits the lower island ground, rails and deck accessories.

Regenerate the Modelica deck data from the pinned Ocean asset with
`node extract-ocean-boardwalk.mjs BOARDWALK.glb Boardwalk.mo` from this
directory. Build `MicroDuckBoardwalkGeometryProbe.mo` as an FMI 3 LS Wasm
component with the Rumoca and Modelica Standard Library source roots. Run
`node check-ocean-boardwalk.mjs GEOMETRY.fmu MICRODUCK_WEB JCO_MODULE`
to check simultaneous contacts at different heights, alternating stance
on the authored grade, the visible seam, and the footbridge and outside edges.

Build the Ocean FMI 3 LS Wasm hull sidecar from the
[pinned Pollen Robotics MicroDuck browser simulator](https://huggingface.co/spaces/pollen-robotics/microduck-simulator/tree/efedf47f4d4ae52d17ad2e108a5b8795d41537a3).
Use the reference capture from the MicroDuck benchmark workflow or capture
the same revision locally. Build the simulator on MuJoCo 4.1.0, as the
workflow does (`npm install --no-save @mujoco/mujoco@4.1.0` after `npm ci`):
a model binary loads only in the MuJoCo release that wrote it, and the paired
runtime is 4.1.0. With the pinned simulator running at `POLLEN_URL`
and Playwright on `NODE_PATH`, run these commands from this directory.

```sh
node capture-pollen-constraints.cjs reference.json --reference="$POLLEN_URL" \
  --model-binary=reference.mjb
node pack-ocean-microduck-hulls.mjs reference.json MicroDuckBoardwalkHulls.json
```

Stage the generated JSON with the `MicroDuckBoardwalkSystem` component.
It sets the scalar hull parameters on `plant` using the captured convex-hull
vertices and adjacency. Ocean's added jaw joint owns the lower-jaw hull.
The packer transforms its captured head-relative mount into the calibrated
jaw frame so the closed-jaw mesh pose coincides with the reference.

Build the MuJoCo reference from the same boardwalk asset with Node and
Playwright. Supply the Pollen MJLab directory containing
`robot_allcollisions.xml` and its meshes. `REFERENCE.mjb` is the pinned
Pollen reference used to verify that the inertial, actuator and solver
parameters match. The script writes the generated comparison model to
`OUTPUT.mjb`.

```sh
node build-boardwalk-reference.cjs BOARDWALK.glb POLLEN_MJLAB \
  MUJOCO_PACKAGE REFERENCE.mjb OUTPUT.mjb
```

The reference uses closed convex solids for the 184 planks and 12
footbridge components. Contact along those sidewalls may differ from
the one-sided Modelica surface, even with the same deck layout and
top vertex positions.

### Fifteen-hinge closed-loop boardwalk comparison

This benchmark compares the Ocean Web plant with an Ocean-calibrated MuJoCo
fixture built from the pinned Pollen MJCF. It retains the Pollen actuators and
collision hulls, adds the Ocean jaw hinge, and preserves the closed position
of the original lower-jaw hull. Both engines use the 16 body inertias from the
exact plant FMU under test. The native fixture writes each center of mass,
principal moment and inertial orientation explicitly, then checks the
compiled tensors against that calibration. The four-step plant and the
one-step probe must expose the same initialized rig. The report records the
mass, center and tensor differences against the original Pollen model for
the 14 unsplit links. [Pollen Robotics simulator source](https://huggingface.co/spaces/pollen-robotics/microduck-simulator/tree/efedf47f4d4ae52d17ad2e108a5b8795d41537a3) · [MuJoCo 3.11.0 solver](https://mujoco.readthedocs.io/en/3.11.0/computation/index.html#constraint-solver)

Both implementations start from the same state on the authored deck. The
benchmark uses four 5 ms physics steps per 20 ms position command, the same
single-threaded `velstand.onnx` policy, and zero water or grip load. Each
closed-loop controller receives the state of its own engine. The run also
replays the exact FMI position commands through MuJoCo and reports that mismatch
separately. The initial geometry and a structurally exported 5 ms step are
checked before interpreting trajectory error.

Both engines use the same algebraic Modelica policy interface. The importer
advances that FMU after writing the observation inputs and again after writing
the network action, then reads the resulting servo targets. This ordering
matters on the second tick when the previous-target filter switches on.
The untimed walk checks each target against the one the composed Rumoca plant
actually applied. [FMI 3.0.2 Co-Simulation Step Mode](https://fmi-standard.org/docs/3.0.2/#StepMode)

The boardwalk suites pack the 196 finite deck solids and ten Pollen contact
hulls from the compiled MuJoCo reference into both Rumoca exports. Both engines
apply bounded joint friction and hinge limits alongside pyramidal contact
constraints. The strict suites retain the Pollen collision mask. The diagnostic
option `--deck-only` restricts native pairs to the boardwalk and robot hulls.
[MuJoCo contact and friction computation](https://mujoco.readthedocs.io/en/3.11.0/computation/index.html)

Both engines use semi-implicit Euler with implicit joint damping, 5 ms substeps,
gravity of 9.80665 m/s², pyramidal contact friction and warm starts by default.
The native fixture uses dense Newton with 24 Newton iterations, 56 line-search
iterations and `1e-13` for both native tolerances. The report records the runtime
options and actual contact dimensions and coefficients, friction and limit row
counts, and Newton iterations from the native simulation. The separate arena
fixture also checks solver iteration and force agreement on identical assembled
constraint problems. [MuJoCo XML options](https://mujoco.readthedocs.io/en/3.11.0/XMLreference.html#option) · [MuJoCo Newton implementation](https://github.com/google-deepmind/mujoco/blob/3.11.0/src/engine/engine_solver.c)

From the repository root, build the three FMI 3 LS Wasm exports. `MSL` is the
root of the Modelica Standard Library source tree.

```sh
fixture=infra/modelica_models/tools/collision_bench/mujoco
node infra/modelica_models/assemble-library.mjs /tmp/rumoca-boardwalk-library --builtin
world=/tmp/rumoca-boardwalk-library/RumPakStd/Worlds/Ocean
exports=/tmp/rumoca-ocean-boardwalk-fmu

rumoca compile "$world/MicroDuckSolidBoardwalkSystem.mo" \
  --model RumPakStd.Worlds.Ocean.MicroDuckSolidBoardwalkSystem \
  --source-root /tmp/rumoca-boardwalk-library --source-root "$MSL" --target fmi-ls-wasm-kernel -o "$exports"
rumoca compile "$world/MicroDuckWalkingSignals.mo" \
  --model RumPakStd.Worlds.Ocean.MicroDuckWalkingSignals \
  --source-root /tmp/rumoca-boardwalk-library --source-root "$MSL" --target fmi-ls-wasm-kernel -o "$exports"
rumoca compile "$fixture/MicroDuckSolidBoardwalkOneStep.mo" --model MicroDuckSolidBoardwalkOneStep \
  --source-root /tmp/rumoca-boardwalk-library --source-root "$MSL" --target fmi-ls-wasm-kernel -o "$exports"

taskset -c "$CPU" node "$fixture/compare-ocean-boardwalk.mjs" \
  --glb "$BOARDWALK_GLB" --pollen-mjlab "$POLLEN_MJLAB" --reference "$POLLEN_REFERENCE_MJB" \
  --mujoco "$MUJOCO_PACKAGE" --microduck-web "$MICRODUCK_WEB" --jco "$JCO_MODULE" \
  --system "$exports/RumPakStd_Worlds_Ocean_MicroDuckSolidBoardwalkSystem.fmu" \
  --signals "$exports/RumPakStd_Worlds_Ocean_MicroDuckWalkingSignals.fmu" \
  --single-step "$exports/MicroDuckSolidBoardwalkOneStep.fmu" --solid-planks \
  --constraint-dry-friction --constraint-joint-limits --sparse-inertia --gate faster \
  --ort "$ORT_WASM_DIRECTORY" --policy "$VELSTAND_ONNX" --output /tmp/rumoca-boardwalk-comparison
```

Supply the captured 14-hinge Pollen MJB from the workflow above.
Use Playwright and Chromium, MuJoCo Wasm 4.1.0, Node 24, jco-transpile 0.23.0,
and the ONNX Runtime Web 1.31.1 directory containing `ort.js` and the SIMD WASM
files. The script verifies the pinned ONNX hash. The boardwalk asset used for
the reported run has SHA-256
`0254e32e6282c79125f817d12057d63d837bf354a79b04d6b916c079836527b6`.

`report.json` records pose and contact discrepancies, eight alternating timing
pairs, and their medians. Each pair runs 279 control ticks per engine and
measures ticks 51–279 after a separate untimed walk. Physics timing covers the
FMI `doStep` or four `mj_step` calls. Observation, inference, servo command and
position/velocity/acceleration readback are timed separately. Both implementations
run under the same Node Wasm engine on one pinned logical CPU.

To compare two Rumoca builds of the same plant, add `--compare-system VARIANT.fmu`
and use `--gate diagnostic`. The benchmark checks the initialized rig, solver
settings, and every walking state, sole force and motor command before timing
the builds in alternating order. In `variantComparison.timing`,
`pairedPhysicsRatio` is the physics time for `--system` divided by the time for
`--compare-system`. For a parameter-cost comparison, use the tunable plant as
`--system` and the same plant compiled with `annotation(Evaluate=true)` on its
rig parameter as the variant. Both use the same packed boardwalk geometry.

Choose a boardwalk suite in the [MicroDuck engine comparison workflow](../../../../../.github/workflows/microduck-benchmark.yml)
or pass its corresponding `--gate` value locally.

| CI suite | Command option | Checks |
| --- | --- | --- |
| `boardwalk-diagnostic` | `--gate diagnostic` | Record correctness and timings for investigation. |
| `boardwalk-parity` | `--gate parity` | Fail when a solver or trajectory check misses its threshold. |
| `boardwalk-faster` | `--gate faster` | Require solver and trajectory agreement before measuring speed, then require a sustained paired improvement. |

The parity check requires the initial world poses to agree, both 279-tick walks
to progress and stay upright, and matching active-contact counts in closed-loop
and shared-command replay. It limits peak trajectory error to 1 cm at the trunk,
0.05 rad in trunk and hinge angles and 0.01 rad at the jaw. Six 5 ms probes start
with the same pose, velocity, warm-start acceleration and commands, including
loaded stance. They compare position, velocity, acceleration and each sole's
vertical force against the component-wise thresholds recorded in `report.json`.
The native sole forces are transformed from each active contact's frame.

Strict timing runs only after the parity check passes. It uses at least eight
alternating trial pairs with 50 warm-up ticks and a one-sided paired sign test at
5% for both physics-step and total tick duration. With eight pairs and zero ties,
seven wins are required for each measure. The diagnostic job uploads its report
even when it records a physical discrepancy. Failed strict runs also retain their
report with speed marked `blocked-by-parity` when appropriate.

After a reviewed Rumoca commit passes `boardwalk-faster`, setting the repository
Actions variable `MICRODUCK_SPEED_BASELINE_SHA` to its full commit SHA enables
the same check on pull requests and pushes to main. Leave the variable unset
until the first qualifying run. The automatic job builds that revision's compiler,
plant and walking-signal FMUs with Nix. On a single runner it compares the
candidate against pinned MuJoCo and, after that check passes, alternates the
candidate with the winning Rumoca build on the same CPU. A one-sided paired sign
test at 5% rejects a repeatable slowdown in either physics or the full tick.
The `historicalSpeed` report records both archive hashes and every timing pair.
Promote a newer winning SHA after reviewing its strict report. Local runs can
supply the same two artifacts with `--gate faster --baseline-system PLANT.fmu
--baseline-signals SIGNALS.fmu`.

The workflow pins the Pollen model, policy and Wasm tools, plus the boardwalk GLB
and Modelica Standard Library 4.1.0 release. The report records input SHA-256
hashes and the dimensions of the packed solid geometry. Sparse tree inertia
is enabled by default in the workflow. Both exports report their effective
solver settings before the comparison starts.

### Earlier triangle-deck measurement

On an AMD Ryzen 9 5950X with Node 24.22.3, the deployed Ocean FMU ran at
**20.95× realtime** and the MuJoCo workload ran at **32.91× realtime**.
The deployed FMU has SHA-256
`2f22c65528f91cd7726dbde08294af7f025e7abe3601d5a0e400513fdc316da8`.

| Median per 20 ms control tick | Rumoca | MuJoCo |
| --- | ---: | ---: |
| Observe | 0.083 ms | 0.093 ms |
| Infer | 0.107 ms | 0.107 ms |
| Command | 0.104 ms | 0.063 ms |
| Step physics | 0.545 ms | 0.319 ms |
| Read back state | 0.119 ms | 0.016 ms |
| Total | 0.955 ms | 0.608 ms |

Both closed-loop runs stayed upright over 5.58 s. The largest trunk position
difference was 32.90 mm, and the largest hinge position difference was 0.537 rad.
The first 5 ms physics step had no terrain contact in either engine and separated
the trunk positions by 1.15 μm. Contact counts differed by the first 20 ms tick.
When replaying the same Rumoca position commands, MuJoCo fell at 1.64 s.
Restricting MuJoCo to deck contacts produced the same trajectory comparison
on this walk.

`MicroDuckBoardwalkJointStictionProbe.mo` isolates the first 5 ms of that
comparison using `RumPakStd.Entities.Microduck.ArticulatedPlant`. This
robot accepts contacts from its environment at each 5 ms physics step. Supply
the world-space point, unit normal from the surface toward the robot, signed
distance (negative for overlap), and one-based robot body index for each
active contact. The environment may also supply gravity and generalized loads.
The Ocean adapter uses the same `ContactDynamics.advance` after querying its
planks, water and rope at each substep of the policy clock.

At the initial pose there are zero geometric contacts, but MuJoCo
has 14 bounded dry-friction rows. Set `plant.useConstraintDryFriction=true`
in a comparison component to use those rows in place of the smooth servo law.
Compile the probe as an FMI 3 LS Wasm component and check the first velocity
against the recorded MuJoCo endpoint.

```sh
node check-ocean-boardwalk-joint-stiction.mjs PROBE.fmu MICRODUCK_WEB JCO_MODULE
```

The same probe enables constraint-based hinge stops. With the pinned
15-hinge `boardwalk.mjb` built by the whole-walk comparison, the following
check exercises lower, upper, jaw, and simultaneous opposite-limb stops. Each
case starts from the same airborne pose and compares all 21 generalized
velocities at the first 5 ms endpoint.

The check also compares all 32 body and 21 joint reference weights at hip
widths of 35 and 45 mm. Both engines recompute weights after changing the
rig. The articulated model uses the foot centres of mass and inertia tensors
from the [pinned Pollen robot](https://huggingface.co/spaces/pollen-robotics/microduck-simulator/blob/efedf47f4d4ae52d17ad2e108a5b8795d41537a3/app/public/robot/mjlab/robot_allcollisions.xml).

```console
node check-ocean-joint-limits.mjs PROBE.fmu MICRODUCK_WEB JCO_MODULE MUJOCO_DIR BOARDWALK.mjb
```

`MicroDuckSolidPlankManifoldProbe.mo` checks the finite hull–hull geometry in
isolation. Compile it as an FMI 3 LS Wasm component. Use the paired boardwalk
benchmark's 15-hinge deck-only `boardwalk.mjb` and pinned MuJoCo 4.1.0 WASM.
Every contact must match in order: its point, its own signed gap, and the
normal. The check first compares the probe with
`ocean-solid-plank-contacts.json`, MuJoCo 4.1.0's contacts at the five
touchdown probes of the boardwalk comparison (23 contacts on seven sole–plank
pairs). It refuses a MuJoCo release other than the fixture's. It then replays
both feet against two adjacent planks over 101 consecutive states and six
additional placements, including the seam, edge, and air, covering zero through
four points per pair. `--fixture-only` skips that replay, which needs the
Ocean reference itself; any model then provides the meshes if its planks and
Pollen feet match the hull digests the fixture records.

```sh
node check-ocean-solid-plank-manifold.mjs REFERENCE.mjb MUJOCO.js PROBE.fmu MICRODUCK_WEB JCO_MODULE [--fixture-only]
```

Record the fixture again from a model and its poses with
`node capture-solid-plank-contacts.mjs MUJOCO_DIR MODEL.mjb STATES.json OUTPUT.json SOURCE`.
`STATES.json` lists `{label, qpos}` entries for that model, and `SOURCE`
describes where those poses come from.

For the full solid deck path, export `RumPakStd.Worlds.Ocean.MicroDuckSolidBoardwalkSystem`
and `MicroDuckSolidBoardwalkOneStep` instead of the two triangulated-deck
exports above. Prepare their shape bindings from the deck-only `boardwalk.mjb`
produced by the paired benchmark. The sidecar uses the original compiled
closed planks and all ten enabled articulated hulls, including the moving jaw.

```sh
node pack-ocean-solid-planks.mjs REFERENCE.mjb MUJOCO.js MicroDuckBoardwalkSolids.json
```

Supply `MicroDuckBoardwalkSolids.json` as `--hulls` with `--deck-only`; the
walking-signals export and policy are shared with the previous comparison.

### Ocean MicroDuck water and rope loads

Compile `MicroDuckOceanLoadsProbe.mo` as FMI 3 LS Wasm with the Rumoca
and Modelica Standard Library source roots. Give the check the resulting
FMU and an Ocean Web `MicroduckWholeSystem.fmu` built with its legacy
`microduck-taxi.patch`.

```sh
node check-ocean-microduck-loads.mjs LOADS.fmu OCEAN_LEGACY.fmu \
  MICRODUCK_WEB JCO_MODULE
```

The check evaluates both FMUs at the same trunk and hinge state.
It covers dry and flooded states, the release threshold, uncapped and
capped grip in both seating directions, and a moving immersed state.
It compares the world forces and water couple, beak telemetry,
the moments on the trunk and four neck/head joints, and virtual power.
