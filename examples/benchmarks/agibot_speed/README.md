# AgiBot step speed

The gate measures 24 consecutive 5 ms steps of the pinned A3 Ultra fixtures.
It compares CPU time on one logical CPU and CUDA event time for one world.
The gate measures the production launch by default. Use
`--cooperative-gpu` to measure the cooperative entry when the target issues
one. Add `--warp-map-scratch-bytes 40960` to give it a shared-memory budget
for independent Maps. Each launch choice has its own baseline.
Add `--branch-kinematics` to evaluate the 13 root-to-leaf branches of
the Rumoca rig using quaternions. The benchmark sets a private storage budget
for cooperative workers and records the mode in its baseline protocol.
Use `--staged-gpu` to replay the checked exact refresh runs as separate CUDA
graph nodes. Both the staged and ordinary entries reuse the same assignment
bodies. The sequence uses the resident lane buffers and commits the next
state only after the final refresh stage. This mode measures the cost of the
launch boundaries with the existing assignment order and worker mapping.
The replay checks every timed sample against the ordinary CUDA entry from the
same module, comparing all coordinates bitwise after the elapsed-time sample.
Each initial-state upload is ordered on the replay stream before the start
event. To measure the ordinary entry from the same compiled module, run the
generated `replay-gpu host.so device.cubin --serial` instead of `--staged`.
Both comparisons use free motion and ground contact with self-collision
enabled in the collision scene. The five timing pairs alternate run order and
discard the first two runs of each engine. Every GPU replay checks the
generated CPU result after 24 steps before accepting timing. The MuJoCo
reference uses the 089 deployment MJCF with 47 bodies, 61 velocities, and
six explicit loop constraints. The Modelica plant uses the P1.0 MJCF with
64 moving bodies and 57 independent velocities, with 089 collision geometry.
Use this comparison to track throughput for the two fixtures. An exact
physics comparison requires a shared articulation and constraint model.

## SONIC 089 GPU deployment reference

Use the vendor SONIC 089 model on both sides of deployment parity. The Warp
reference uses Float32, a 5 ms Euler step, sparse Newton constraints, and the
vendor model's six explicit loop closures. The comparison scenarios use
either self and floor contacts or contacts disabled. The free-motion run
still solves the loop closures and other enabled constraints.

Capture the executed kernels of a CUDA graph, including device-side solver
loops. The JSON includes launch order and geometry, kernel resources,
module source and cubin hashes, and the pinned fixture identity. Each
matched cubin has a `driver_resources` entry with register, local memory,
and static shared memory attributes queried from its CUDA functions.
Use those local memory values for deployment comparisons. The CUPTI
graph records can report zero even when the function uses local memory.
The report directory also retains the generated CUDA source and cubins in
Warp's cache, the graph dependencies in DOT format, and the Nsight Systems
trace. Pass `--deterministic` to capture the deterministic physics path. The
report includes the resulting determinism flags. These commands assume the
reference Python and Nsight Systems are on PATH.

```sh
python examples/benchmarks/agibot_speed/warp_deployment.py \
  "$MJCF" collision "$TRACE_DIR" --worlds 1024
python examples/benchmarks/agibot_speed/reference.py \
  "$MJCF" collision gpu --worlds 1024
```

On the RTX 3090, one 1,024-world contact graph replay starting at first
floor contact executed 175 kernel launches. The corresponding
contact-disabled replay executed 87. Both dispatched the 11 kinematics
branches per world as 44 blocks of 256 threads. Each body inertial frame
used one thread, with 188 blocks of 256 threads. The dense inertia factor
and solve dispatched one 32-thread block per world, using 30,304 bytes of
dynamic shared memory per block. Newton's constraint kernels repeat
according to convergence.

Median aggregate rates from the 24-step CUDA graphs with zero controls were
approximately 346,000 physics steps/s with contacts and 494,000 physics
steps/s with contacts disabled, both across 1,024 worlds. These timings
cover physics rollout. A full training throughput comparison also needs
the same actions, observations, rewards, resets and policy update workload.

The Modelica probe uses the attributed Warp quaternion equations in
`Rumoca.Benchmarks.MuJoCo.Warp.QuaternionKinematics`. Rumoca exports a
standalone Binary32 Map with Warp's launch geometry. The probe checks all
worlds after each of 24 steps and reports Float32 bit differences and kernel
resources.
The current Map ABI packs each result into one array and duplicates the
immutable body-local inputs to fit the compiler's per-world capture layout.
The probe also substitutes the generated Map into the physics graph and
checks the resulting trajectory against unmodified Warp in deterministic
mode. This probe uses up to 16 worlds. The combined graph below also
checks larger batches.
All other physics kernels in the substituted graph come from Warp.

```sh
python examples/benchmarks/agibot_speed/inertial_frames.py \
  "$MJCF" "$TRACE_DIR/collision.json" "$RUMOCA" "$MSL_ROOT" "$STAGE_DIR"
```

The inertia capture records the smooth and damping-adjusted solves over
24 steps. It saves the packed mass, tile gather, right-hand side and
accelerations from world zero. Warp's cuSolverDx `POTRF` and `POTRS`
use one 32-thread block per 61-by-61 tile. The separate tile reference
replays those calls against the saved systems. Rumoca's existing scalar
Cholesky generates the same acceleration bits for all 48 captured systems
per scene. Its launch uses one thread per system and its rollout adapter
packs and publishes the buffers in separate launches. The cooperative
replay below runs the same solve with the reference's one-warp launch.

The branch probe follows the 11 paths from the pinned rig in their
original order and uses one thread per world and branch, matching the
44-block launch at 1,024 worlds. The probe verifies that overlapping
branches agree with Warp's published frame. The resident branch replay
reads poses and publishes body and joint frames in the same launch.
It matched 14,573,568 values at 1,024 worlds over 24 physics steps,
using the same visited-body order as Warp.

The resident inertial-frame entry reads and writes the reference pose
buffers directly. Each thread transforms one body's center of mass and
principal-axis orientation with the shared Modelica quaternion functions.
The same cubin passed direct Float32 bit comparisons on four fixtures.

| Fixture | Bodies | Velocity coordinates | Worlds | Bitwise values over 24 steps |
| --- | ---: | ---: | ---: | ---: |
| AgiBot SONIC 089 | 47 | 61 | 320 | 2,526,720 |
| Pollen MicroDuck walking scene | 17 | 21 | 128 | 365,568 |
| MjLab Unitree G1 | 31 | 35 | 128 | 666,624 |
| MuJoCo Warp humanoid fixture | 17 | 27 | 128 | 365,568 |

```sh
python "$B/inertial_frames_resident.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/resident-frames" "$MJCF" \
  --agibot-deployment "$REPORT"
python "$B/inertial_frames_resident.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/resident-frames" \
  "$MICRODUCK_XML" "$G1_XML" "$HUMANOID_XML" --worlds 128 \
  --cubin "$BUILD/resident-frames/generated/inertial_frames_resident.cubin"
```

Pass `--resident-inertial-cubin` with this artifact to the SONIC 089
combined replay. Across three paired 320-world collision traces the
resident entry took a median of 2.24 µs, compared with 2.30 µs for
Warp and 63.46 µs for the earlier generated map. The resident CUDA
entry and the Warp entry still differ in machine code. The multi-rig
check covers the inertial-frame kernel.
The separate [MicroDuck deployment capture](../microduck_gate/README.md#warp-deployment-and-assembly-parity)
exercises the MicroDuck replay's complete launch inventory.

Build the Warp-compatible inertial-frame variant with
`inertial_frames_resident.py --warp-parity`. The equations for the offset,
center, and principal axes are in `WarpInertialFrame.mo`. The CUDA target
renders the checked Modelica operators with Warp's vector ABI. The
comparison harness binds the live arrays and uses the reference launch.
Pass `--inertial-parity-preamble "$BUILD/inertial-parity/generated/warp_inertial_operators.cuh"`
to the combined replay. Use `--resident-inertial-cubin` to select the
independently scheduled entry from the previous example.

```sh
python "$B/inertial_frames_resident.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/inertial-parity" "$MJCF" \
  --agibot-deployment "$REPORT" --warp-parity
```

The Warp-compatible entry has the same NVIDIA instruction bytes and
device callees as the reference on the RTX 3090. It matched 2,526,720
Float32 values on SONIC 089 and 1,397,760 across MicroDuck, Unitree G1,
and the Warp humanoid fixture. The combined 320-world SONIC 089 replay
matched the checked state, constraint, and contact fields in both scenes.

The resident sparse-product replay uses one launch per operation on the
live mass and Jacobian buffers. The inertia product uses the same
per-DOF gather order and 244-block launch as Warp at 1,024 worlds.
The Jacobian product uses 1,792 blocks and preserves Warp's skip mask,
stored-column order and reference-subtraction modes. Both use 256 threads
per block and matched bitwise for 17,771,730 active outputs in a seeded
self-contact run at that batch size.

The current mass launch validates the static gather table once, then
streams its packed addresses and inlines the Modelica fused multiply-add
for each term. It matched 4,333,440 mass outputs over 222 launches in the
deterministic 320-world replay. Across three paired collision traces,
the seven iterative launches took a median of 67.1 µs in Rumoca and
73.8 µs in Warp. Each invocation's median paired difference favored
Rumoca. The exact NVIDIA instruction sequences still differ.

```sh
python "$B/kinematic_branches_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/resident-branches" "$REPORT" "$MJCF" \
  --worlds 1024 --self-contact
python "$B/sparse_products_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/resident-products" "$REPORT" "$MJCF" \
  --worlds 1024 --self-contact
```

Use a 1,024-world default collision report for these comparisons. Pass
`--resident-branches-cubin "$BUILD/resident-branches/generated/kinematic_branches_warp.cubin"`
and `--resident-products-cubin "$BUILD/resident-products/generated/sparse_products_warp.cubin"`
to substitute these entries in the combined rollout.

The attachment replay uses one thread per geometry, sensor site or
light. World-fixed geoms retain the pose written during data creation.
Dynamic geoms and sites compose the body frame with their model-local
pose. The two SONIC 089 lights use the fixed and subtree-center-targeted
modes. The targeted direction uses the FP32 square accumulation order
from the deployed Warp kernel.

At 1,024 worlds the three launches matched 12,349,440 output values
bitwise over 24 self-contact steps and a light probe with randomized
target centers. The probe includes a coincident target and light origin.

```sh
python "$B/attachment_frames_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/attachments" "$MJCF" --worlds 1024
```

Pass `--attachment-frames "$BUILD/attachments/generated/attachment_frames.cuh"`
to include the six published pose and direction buffers in the combined
rollout comparison.

Use `--attachment-parity-preamble "$BUILD/inertial-parity/generated/warp_inertial_operators.cuh"`
to run the geometry, site, and light operators from Modelica with Warp's
launch configuration. The same artifact provides the inertial-frame
operators. Light target offsets, normalization, and the fallback
direction are defined in `WarpInertialFrame.mo`. On the RTX 3090, all four
CUDA entries and their device callees match the reference with and without
contact. Both 320-world, 24-step rollouts match the six attachment outputs
bit for bit.

The motor replay emits FP32 transmission length, actuator velocity, fixed
gain, sparse force contributions, joint force limits and the smooth force
sum from Modelica. It uses the stock world-by-actuator or world-by-DOF
launches. Deterministic transmission and force scatter retain Warp's
counter reservation and summation schedules. In particular, the
transmission retains the stock eight counter records per thread.

The live comparison matched 10,011,648 outputs at 1,024 worlds with
default Warp atomics, and 3,128,640 at 320 worlds with full determinism.
The default comparison aligns sparse entries by actuator because atomic
reservations may change the backing storage order. High controls then
exercise both joint torque limits, clipping 29,696 forces at 1,024 worlds.

```sh
python "$B/actuation_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/actuation" "$MJCF" --worlds 1024
python "$B/actuation_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/actuation-check" "$MJCF" \
  --preamble "$BUILD/actuation/generated/actuation.cuh" --worlds 320 --deterministic
```

Pass `--actuation "$BUILD/actuation/generated/actuation.cuh"` to the
combined rollout to compare the actuator, moment, and smooth force
buffers at each step.

The rigid-body replay uses the stock world, joint, axis, body and branch
launches for spatial velocity, Newton–Euler acceleration and wrenches,
and passive forces. It preserves the free joint's three translational
updates before the angular-axis derivatives and the order of each
subtree's wrench sum. The passive replay uses the pinned model's
spring-free joints and supports world-specific DOF damping and gravity
compensation coefficients.

At 1,024 worlds it checked 99,905,536 values bitwise over 24 self-contact
steps and a probe with nonzero polynomial damping and gravity
compensation. Warp's scalar negation evaluates zero minus the operand,
which affects signed zero in the damping force.

```sh
python "$B/body_force_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/body-forces" "$MJCF" --worlds 1024
```

Pass `--body-forces "$BUILD/body-forces/generated/body_force.cuh"` to
include body velocities, bias and passive forces, and spatial
accelerations and wrenches in the combined rollout.

The subtree momentum replay computes each body's momentum, sums it
about the subtree center, and publishes the world subtree result. It
follows the stock body's inertia rotation order and the two passes over
tree roots for world linear and angular momentum. The live replay
matched 21,657,600 values at 1,024 worlds across 24 self-contact steps
and a probe with randomized spatial velocities and orientations.

```sh
python "$B/subtree_momentum_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/momentum" "$MJCF" --worlds 1024
```

Pass `--subtree-momentum "$BUILD/momentum/generated/subtree_momentum.cuh"`
to also compare subtree linear velocity, subtree angular momentum and the
published sensor buffer in the combined rollout.

The sensor replay publishes all 122 SONIC 089 channels in the original
position, velocity and acceleration launches. It uses generated FP32
site-frame gyro, velocimeter and accelerometer arithmetic along with the
real-sensor cutoff. At 1,024 worlds it matched 3,123,200 published
channels over 24 steps and a cutoff probe.

The wrench replay shifts applied wrenches into centroid coordinates,
projects them onto ancestor axes, and assembles the forces from the six
body-connect constraints and the four-edge contact pyramids. It retains
Warp's integer counts and deterministic atomic publications. At 320 worlds
the standalone replay matched 8,726,400 values across 24 steps and
six applied-wrench probes. The probes evaluate forces on live states before
the next integration step and cover 41,442 active contact wrenches.

```sh
python "$B/sensors_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/sensors" "$MJCF" --worlds 1024
python "$B/external_wrenches_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/wrenches" "$MJCF" --worlds 320
```

Pass `--sensors "$BUILD/sensors/generated/sensors.cuh"` and
`--external-wrenches "$BUILD/wrenches/generated/external_wrenches.cuh"`
to compare both stages during the combined rollout. The optional
`--wrench-seed` applies the same seeded body wrenches to both trajectories
every four steps. The combined 24-step rollout matched at 64 worlds with
seed 481 and at 320 worlds with motor controls alone.

For the 320-world free scene, use `--scene free --wrench-seed 481
--expect-badqacc` with the rollout options below. Both implementations
reported `BADQACC` for world 246 on steps 22–24 and matched raw FP32 bits
through the failure. Warp publishes its Cholesky output even when the
augmented pivot is nonpositive. The generated Newton and inertia launches
preserve that behavior, and the generated scalar constraint force preserves
Warp's NaN sign. The self-contact scene with those pushes requested 1,060
rows in world 246 on step 18, exceeding the 448-row capacity. Warp skips
canonical ordering for that world, and two unmodified Warp graphs produced
different row orders at that step. The rollout reports row capacity overflow
as a replay failure.

The Newton capture records the active CSR Jacobian, row counts and
types, regularization, warm start, initial matrix products and solver
outputs. The sparse Jacobian probe matches both the raw product and
the variant that subtracts the reference acceleration. At 1,024
worlds the sampled contact rollout has 130–193 active rows. The
contact-disabled rollout has 49 rows, including 18 scalar equality
rows and 31 DOF friction rows. Both run the sparse path for 61
velocities. The existing dense Modelica Newton replay assumes at most
32 velocities and cannot serve as the full SONIC 089 solver.

```sh
B=examples/benchmarks/agibot_speed
python "$B/warp_inertia.py" "$MJCF" collision "$TRACE_DIR/inertia.npz"
python "$B/inertia_tile_reference.py" "$TRACE_DIR/inertia.npz"
python "$B/inertia_arithmetic.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/inertia" "$TRACE_DIR/inertia.npz"
python "$B/kinematic_branches.py" "$MJCF" "$TRACE_DIR/collision.json" \
  "$RUMOCA" "$MSL_ROOT" "$BUILD/branches"
python "$B/warp_newton.py" "$MJCF" collision "$TRACE_DIR/newton.npz"
python "$B/mass_product.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/mass" \
  "$TRACE_DIR/collision.json" "$TRACE_DIR/newton.npz"
python "$B/jacobian_product.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/jacobian" \
  "$TRACE_DIR/collision.json" "$TRACE_DIR/newton.npz"
```

The Newton capture can also record the initial 64×64 padded upper
Hessian and factor, gradient, search direction, and reduction outputs.
Use deterministic captures to check the grouped Hessian arithmetic
with the same run-to-run atomic reduction as Warp. The Hessian replay
gathers the contributing Jacobian groups on the host and runs one
generated lane per upper entry. It is a numerical replay of the
captured ranges. Its CUDA assembler runs without optimization for the
parity check.

On the RTX 3090, Warp launches its blocked Newton solve with 32
threads per world, 7,504 bytes of dynamic shared memory per block,
and four 16×16 tiles per factorization. The generated Modelica replay
follows the augmented column and preserves the local fused reduction
of search length and Newton decrement. The initial factorization
and the cached-factor replay each match 49,920 upper entries, 1,464
search components, and both reductions at all 24 steps in each scene.
The cached-factor replay pairs each captured factor with the previous
sample's gradient, wrapping the first sample.

The blocked replay uses scalar clock lanes and GPU buffer adapters.
Its generated CUDA entry uses 164,704 bytes of local memory per thread
on this build. The deployment trace shows no local memory per thread in
Warp's corresponding initial and iterative solve kernels.

```sh
for scene in collision free; do
  python "$B/warp_newton.py" "$MJCF" "$scene" "$TRACE_DIR/newton-$scene.npz" \
    --worlds 16 --deterministic
done
python "$B/sparse_newton_hessian.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/hessian" \
  "$TRACE_DIR/newton-collision.npz" "$TRACE_DIR/newton-free.npz"
python "$B/blocked_newton.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/blocked" \
  "$TRACE_DIR/newton-collision.npz" "$TRACE_DIR/newton-free.npz"
python "$B/inertia_rollout.py" "$MJCF" "$BUILD/inertia/generated/Agibot089InertiaArithmetic.cubin" \
  --inertial-cubin "$STAGE_DIR/generated/inertial_frames.cubin" \
  --branches-cubin "$BUILD/branches/generated/Agibot089KinematicBranch.cubin" \
  --mass-cubin "$BUILD/mass/generated/Agibot089MassProductRow.cubin" \
  --jacobian-cubin "$BUILD/jacobian/generated/Agibot089JacobianRow.cubin" \
  --blocked-newton-cubin "$BUILD/blocked/generated/Agibot089BlockedNewton.cubin" --action-seed 157
```

The combined rollout substitutes the branch frames, body inertial
frames, both inertia solves, sparse mass and Jacobian products, and
the blocked Newton search throughout its iterations. With seeded
motor commands held for four physics steps, both scenes match
474,240 Float32 values bit for bit over 24 steps in 16 worlds.
Warp still runs collision detection, constraint assembly, the Newton
iteration schedule and its remaining kernels.

### Cooperative CUDA replay

The solve replays link the same cuSolverDx routines as the pinned Warp
deployment. Rumoca emits the Binary32 tile products, search terms, and
indexed inertia load from checked Modelica. The benchmark CUDA targets
schedule those operations against the solver's resident Warp buffers.
Each substitution replaces one original kernel and adds no packing or
publication launches.

| Kernel | Grid at 1,024 worlds | Threads per block | Dynamic shared memory per block |
| --- | ---: | ---: | ---: |
| Initial and iterative blocked Newton | 1,024 each | 32 | 7,504 bytes |
| Smooth and damping-adjusted inertia | 1,024 each | 32 | 30,304 bytes |
| Euler damping derivative and diagonal | 244 each | 256 | 0 |
| Euler velocity | 244 | 256 | 0 |
| Euler position | 176 | 256 | 0 |
| Euler time | 4 | 256 | 0 |

The 1,024-world Newton replay exercises both factorization paths, factor
reuse, and both skip conditions using the captured systems. The inertia
replay matches 62,464 outputs across the 48 captured systems in each
scene. The Euler replay checks the live kernel inputs over 24 seeded
steps in 1,024 worlds. The full substitution replay uses 16 worlds and
compares 474,240 state values per scene over 24 steps.

The resident Euler entries inline the Modelica operators and drop the
per-lane global call frame. All five stages matched bitwise over 24 steps
at 320 worlds in both scenes. The position kernel dropped from 54.4 µs
to 3.9 µs in paired collision traces. Warp took 4.7 µs.

Use `--euler-parity-preamble` in place of `--euler-warp-cubin` to run the
same five Modelica updates using the reference Euler launch boundaries
and Warp array routing. Rumoca's CUDA target renders the Euler
operators from Modelica. Build the preamble with `microduck_euler_warp.py`,
as in the [MicroDuck deployment capture](../microduck_gate/README.md#warp-deployment-and-assembly-parity).
The `--euler-warp-cubin` option keeps the independently scheduled Rumoca
Euler CUDA entries available in the same replay.

On an RTX 3090, the 320-world self-contact replay matched 48,998,424
state and scalar values, 2,945,328 constraint fields, and 1,117,038 sorted
contact fields over 24 steps. The free replay matched 48,998,400 state
and scalar values and 2,257,920 constraint fields. The captured CUDA
graphs matched launch configurations for 361 kernels and 754 dependency
edges with self-contact, and 332 kernels and 620 edges in free motion.
Time, velocity, position, damping derivative, and damping diagonal
matched the reference CUDA entry bytes. The velocity warning retains
the CUDA `vprintf` linkage.

The Newton benchmark inlines the generated tile operators into the
cooperative CUDA entries. Each lane computes eight ordered scalar dot
products from Modelica. The resident entry allocates no global typed
call frame and the CUDA driver reports zero bytes of thread-local
memory. The 1,024-world stage replay matched the factor, search direction,
squared search length and Newton decrement. The 320-world deterministic
rollout also matched bitwise. The compiled instructions still differ.

Paired CUDA traces of the fifth collision step at 320 worlds measured
10.8 ms total for Rumoca's Newton initialization and iterations before
inlining, 1.54 ms with inlining and a global typed frame, and 0.330 ms
with the resident operators. The corresponding stock Warp launches
took approximately 0.240 ms in each trace.
The initial and iterative kernels still differ in their executable
sections and static shared memory. Warp reserves 128 static shared bytes
for each entry. The Rumoca entries use dynamic shared memory for their
tiles and report zero static shared bytes.

Three fresh timings of the 320-world deterministic collision graph with
inlining and a global typed frame yielded median aggregate rates of
903.8 world-steps/s for Warp and 902.7 for Rumoca. The median paired
difference was −0.69% for Rumoca. The measurements time physics graph replay.

Three later physics replays with the resident Newton, loop closure, force
transpose, Hessian, mass product, and line search measured approximately
828 world-steps/s for both engines. The median paired difference was
under 0.01%. With resident Euler entries added, Warp and Rumoca measured
median rates of 895.7 and 902.6 world-steps/s. The median paired difference
was +0.21%, with individual runs between −0.46% and +1.04%. Each run
used 20 measured steps after four warmup steps and alternated the launch
order. The comparison still uses the Warp graph and its unsubstituted
kernels.

Three later replays with resident inertial frames and the shared
Euler operators measured median rates of 915.4 world-steps/s in Warp
and 918.0 in Rumoca. The median paired difference was +0.28%. The
collision trajectory matched bitwise in every run. This measures the
physics replay with the recorded launch schedule and substitutions.

#### Per-node timing

Pass `--scene collision --profile-graph-step 5` to the combined replay
under Nsight Systems. The profiler captures two graph launches from
the same initial state and action sequence, with Warp first and Rumoca
second. Use CUDA graph node tracing and export SQLite.

```sh
nsys profile --trace=cuda --sample=none --cpuctxsw=none \
  --capture-range=cudaProfilerApi --capture-range-end=stop \
  --cuda-graph-trace=node --export=sqlite -o "$BUILD/paired-collision" \
  python "$B/inertia_rollout.py" "$MJCF" --scene collision \
  --profile-graph-step 5 [combined replay options]
python "$B/compare_cuda_graph_timings.py" "$BUILD/paired-collision.sqlite"
```

The report matches kernel invocations by CUDA graph node index and
checks the launch dimensions and invocation counts. It includes repeated
invocations inside solver loops. With several fresh traces supplied, it
reports the median paired duration difference per node and the worst
median paired difference across that node's invocations. Pass
`--require-no-slower` to fail when any invocation has a positive median
paired difference. Allocation and other work outside traced kernels are
measured by the separate whole-graph event timing.

```sh
REPORT="$TRACE_DIR/collision.json"
for scene in collision free; do
  python "$B/warp_inertia.py" "$MJCF" "$scene" "$TRACE_DIR/inertia-$scene.npz"
done
python "$B/newton_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/newton-warp" "$REPORT" \
  "$TRACE_DIR/newton-collision.npz" "$TRACE_DIR/newton-free.npz"
python "$B/inertia_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/inertia-warp" "$REPORT" \
  "$TRACE_DIR/inertia-collision.npz" "$TRACE_DIR/inertia-free.npz"
python "$B/euler_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/euler-warp" \
  --deployment "$REPORT" --xml "$MJCF"
python "$B/inertia_rollout.py" "$MJCF" \
  --inertial-cubin "$STAGE_DIR/generated/inertial_frames.cubin" \
  --branches-cubin "$BUILD/branches/generated/Agibot089KinematicBranch.cubin" \
  --mass-cubin "$BUILD/mass/generated/Agibot089MassProductRow.cubin" \
  --jacobian-cubin "$BUILD/jacobian/generated/Agibot089JacobianRow.cubin" \
  --newton-warp-cubin "$BUILD/newton-warp/generated/newton_warp.cubin" \
  --inertia-warp-cubin "$BUILD/inertia-warp/generated/inertia_warp.cubin" \
  --euler-warp-cubin "$BUILD/euler-warp/generated/euler_warp.cubin" \
  --deployment "$REPORT" --action-seed 157
```

The reference source is [MuJoCo Warp v4.1.0](https://github.com/google-deepmind/mujoco_warp/tree/v4.1.0),
released under Apache 2.0. See the repository NOTICE for the Modelica
adaptations.

### Sparse constraint assembly replay

These replays run the pinned SONIC 089 collision scene for 24 steps,
changing the motor controls every four steps with seed 157. Rumoca
generates Binary32 contact eligibility and support widths, Jacobian
coefficients and row velocity contributions, and contact, loop closure,
and joint row properties. The benchmark uses the reference launch shapes,
allocation atomics, and float reduction modes. The replay adapters call
the generated arithmetic inside Warp kernels. The rigid contact update
uses a native CUDA kernel with the same input and output buffers.

| Substitution | Grid at 1,024 worlds | Threads per block | Registers per thread, Warp / generated | Generated local bytes per thread |
| --- | ---: | ---: | ---: | ---: |
| Rigid contact allocation | 384 | 256 | 48 / 54 | 784 |
| Sparse contact Jacobian | 5,248 | 128 | 90 / 126 | 1,440 |
| Rigid contact row update | 256 | 256 | 64 / 58 | 344 |
| DOF friction | 244 | 256 | 36 / 53 | 608 |
| Hinge and slide limits | 140 | 256 | 94 / 96 | 672 |
| Body connect equality | 24 | 256 | 99 / 176 | 2,912 |
| Constraint force initialization | 1,792 | 256 | 48 / 48 | 224 |
| Constraint force iteration | 1,792 | 256 | 56 / 60 | 224 |

The captured Warp kernels use zero local bytes per thread here. The
generated counts record the workspace-based typed-call ABI used for the
1,024-world capture. The resident body-connect replay below uses inlined
operators.

The ordinary 1,024-world launches check 2,255,340 contact allocations
and the widths of their 27,064,080 sparse entries. The Jacobian replay
compares 27,064,128 coefficients and column indices bitwise. Its 2,255,344
row velocities have a maximum absolute difference of zero. The contact
update compares 18,042,688 field values bitwise. The two joint kernels
compare eleven fields per row bitwise across 761,856 friction rows and
13,592 limit rows. The equality kernel compares 442,368 rows, with
6,635,520 Jacobian coefficients and column indices, bitwise across all six
loop closures. Independent atomic allocations are compared by row identity
and packing invariants since atomic reservation order can vary.

The resident body-connect replay inlines the Modelica anchor, column,
and row operators into the equality kernel. It matched 138,240 rows
and 2,073,600 Jacobian entries over 24 steps at 320 worlds. In three
paired traces, median kernel time was 57.5 µs for Rumoca and 62.8 µs
for Warp. The earlier workspace-based preamble also passed a 16-world
compatibility replay.

The two constraint force launches evaluate the scalar force and state for
equalities, dry friction, limits, and pyramidal contact rows. The direct
replay disables conditional graph execution so that it can inspect the row
states and force values after every active solver iteration. In 1,024
worlds it checks 3,473,156 rows across 24 initial launches and 17,601,998
rows across 213 iterative launches. It also checks both change counters
and the identities of rows changing quadratic membership.

Run these commands in the pinned GPU reference environment.

```sh
python "$B/contact_layout_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/contact-layout" "$REPORT" "$MJCF"
python "$B/contact_jacobian_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/contact-jacobian" "$REPORT" "$MJCF"
python "$B/contact_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/contact-rows" "$REPORT" "$MJCF"
python "$B/joint_rows_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/joint-rows" "$REPORT" "$MJCF"
python "$B/connect_rows_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/connect-rows" "$REPORT" "$MJCF"
python "$B/constraint_force_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/constraint-force" "$REPORT" "$MJCF"
```

Add these arguments to the cooperative rollout command above to run these
constraint kernels together with the original solver graph control flow.
The 16-world deterministic rollout compares 474,240 physics state values
bitwise in each scene, plus 112,896 constraint field values with contacts
disabled and 325,506 with contacts enabled.

```sh
--contact-layout "$BUILD/contact-layout/generated/contact_layout.cuh" \
--contact-column "$BUILD/contact-jacobian/generated/contact_column.cuh" \
--contact-row-cubin "$BUILD/contact-rows/generated/contact_row_warp.cubin" \
--joint-rows "$BUILD/joint-rows/generated/joint_rows.cuh" \
--connect-rows "$BUILD/connect-rows/generated/connect_rows.cuh" \
--constraint-force "$BUILD/constraint-force/generated/constraint_force.cuh"
```

### Deterministic contact and constraint ordering

Rumoca generates the total-order key for raw Float32 words from
`ContactRows.floatWordKey`. The target validates the key's checked Solve
operations before lowering them against the signed-word input and
unsigned-key output of the 32-bit ABI. The ordering preserves the signs
of zeros and the signs and payloads of NaNs. It runs in rigid contact
placement and sortedness checks, and in the contact and sparse constraint
rank and merge passes. The replay retains Warp's bucket scan, stable
tie-breaking, row gather, and remap launches.

```sh
python "$B/warp_deployment.py" "$MJCF" collision "$BUILD/deterministic-320" --worlds 320 --deterministic
python "$B/contact_order_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/contact-order" \
  "$BUILD/deterministic-320/collision.json" "$MJCF" --worlds 320
```

The direct 320-world replay matched 28,642 complete contact records and
24,084,480 constraint permutation indices over 24 steps. Separate probes
exercise 388 contact records and 20 sparse rows with tied keys, signed
zeros, NaNs, infinities, and differing sparse Jacobian layouts.
In the combined 320-world, 24-step collision rollout, 48,998,424 state
scalars, 2,945,328 constraint field values, and 1,117,038 sorted contact
field values matched bit for bit. The paired CUDA graphs matched launch
parameters and dependencies across 361 kernel nodes and 754 edges.
All six replaced sorting entries and their reachable device code matched
the captured sm86 machine code byte for byte. Emitting the typed bit
operations in sequence resolved an instruction-encoding difference in
the contact merge entry.

Use `--contact-order "$BUILD/contact-order/generated/contact_order.cuh"`
with the matching deterministic deployment report to include these
entries in the combined replay. Set `WARP_CACHE_PATH="$BUILD/candidate-cache"`
to a fresh directory for that replay and write the paired DOT graphs
with `--graph-directory "$BUILD/candidate-graphs"`. Compare the launched
entries against the pinned reference cubins using the Warp cache directory
reported at replay startup.

```sh
python "$B/compare_cuda_assembly.py" "$BUILD/deterministic-320/collision.json" "$CANDIDATE_WARP_CACHE" \
  --graphs "$BUILD/candidate-graphs" --scene collision --entry-and-calls \
  --entry-prefix _contact_place_ --entry-prefix _contact_unsorted_ \
  --entry-prefix _rank__ --entry-prefix _merge__
```

Add `--emit-primary` to the direct replay to generate and check the
constraint key producer. Its Modelica operations handle buffer overflow,
pyramidal contact width, and offsets within equality groups. The target's
`integer_deployment = "word"` selects signed 32-bit arithmetic after Solve
proves that every intermediate fits the input domains established by the
launch adapter. The arithmetic retains Modelica Integer semantics. The
parity replay checks both the row-capacity and sparse-capacity overflow paths.

Use `--constraint-primary "$BUILD/contact-order/primary/generated/constraint_order.cuh"`
with `--contact-order` in the combined replay, and include
`--entry-prefix _constraint_primary_` in the assembly comparison.

### Live sparse Hessian replay

Rumoca generates the packed inertia entry and friction diagonal arithmetic,
the quadratic group contributions, and the signed incremental updates. The
replay schedules them against the live solver buffers. It retains Warp's
sector ownership, one warp per group or changed row, and the original
deterministic reduction or ordinary atomic add.

| Substitution | Grid at 1,024 worlds | Threads per block |
| --- | ---: | ---: |
| Packed inertia and friction seed | 2,048 | 256 |
| Grouped constraint contribution | 4,352 | 128 |
| Incremental active set update | 2,944 | 256 |

At 16 worlds in deterministic mode, all 4,711,200 checked upper entries
matched bit for bit. In one 1,024-world run the 51,118,080 seed entries
matched bitwise. The group and incremental stages had differences from
atomic addition order. All observed differences fit the Float32 rounding
bound computed from the entry's seed and absolute contributions. The
largest absolute differences were 0.0001831 and 0.0003052 respectively.
The combined 16-world rollout retained the original graph control flow
and matched the state and constraint fields in both scenes.

The resident Hessian accumulates one quadratic row at a time using the
Modelica operation in Warp's member order. It matched 91,775,840 upper
matrix entries bit for bit in a 320-world deterministic replay over 24
steps. Across three paired traces the grouped kernel dropped from 165 µs
to 22.3 µs. Warp took 21.3 µs. The earlier exported Hessian preamble
also passed the 16-world deterministic compatibility replay.

```sh
python "$B/live_hessian_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/live-hessian" "$REPORT" "$MJCF"
python "$B/live_hessian_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/live-hessian" "$REPORT" "$MJCF" \
  --preamble "$BUILD/live-hessian/generated/live_hessian.cuh" --worlds 16 --deterministic
```

Pass `--live-hessian "$BUILD/live-hessian/generated/live_hessian.cuh"` to
the combined rollout to use all three Hessian kernels.

### Newton gradient and convergence replay

The sparse constraint force transpose uses the reference block scan and
one block per world. Rumoca supplies the four-row contraction, gradient
components and norm terms, retained-ray scaling, final force recovery, and
the convergence criteria. The GPU graph still uses the reference control
flow, including the active-world counter and skipped gradient rebuilds.
The 16-world deterministic direct replay checks the buffers during each
active solver iteration. The 1,024-world ordinary replay compares
force scatters and squared gradient norms with rounding bounds for Float32
atomic additions. Scalar gradient components, scaling, force recovery,
iteration counts, and convergence decisions are compared bitwise.

The resident force transpose accumulates each sparse row product in
reference order. Modelica supplies the fused multiply-add, and the
CUDA wrapper reads each member directly before publishing the result
through Warp's atomic add. A deterministic replay at 320 worlds
compared 2,351,855 transpose values bitwise. Across three profiled
collision steps, the iterative transpose node took a median of 265 µs
in Rumoca versus 239 µs in Warp. The previous Rumoca node took 812 µs.

```sh
python "$B/newton_gradient_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/newton-gradient" "$REPORT" "$MJCF"
python "$B/newton_gradient_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/newton-gradient" "$REPORT" "$MJCF" \
  --preamble "$BUILD/newton-gradient/generated/newton_gradient.cuh" --worlds 16 --deterministic
```

Pass `--newton-gradient "$BUILD/newton-gradient/generated/newton_gradient.cuh"`
to include these kernels in the combined rollout.

### Newton initialization replay

The six launches initialize acceleration and solver workspace, compute the
inverse inertia trace, skip worlds without constraint rows, and seed the
generalized force with DOF friction. Rumoca generates the Float32
acceleration selection and the ordered diagonal accumulation and
reciprocal. The launch wrappers use Warp's packed mass row offsets and
integer active-world counter.

```sh
python "$B/newton_init_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/newton-init" "$REPORT" "$MJCF" --worlds 320
```

Pass `--newton-init "$BUILD/newton-init/generated/newton_init.cuh"` to
include the six launches. The 320-world replay compares 49,868,505
published values over 24 steps and probes for empty constraints, signed
zeros, NaNs, and the inertia trace floor. The generated acceleration and
inertia scale entries match Warp's 18 and 34 registers per thread and use
no local memory on sm86. Their binaries differ. The generated inertia
scale uses a comparison and select where Warp uses a floating-point max.

### Newton line search replay

The line search uses one 32-thread block per world, the reference tile
reductions for the objective and three trial points, and the original
bracket and ray update order. The bracket step uses the reference
compiler's contraction. The accepted ray increments round their products
before addition to the live buffers.

All seven output fields matched bitwise in the 16-world deterministic and
1,024-world ordinary replays. One ordinary replay checked 32,963,900
values across 212 active launches and recorded 99,352 accepted bracketed
steps across the worlds. With the line search, Hessian, and gradient
substitutions enabled together, the 16-world CUDA graph matched 948,480
physics state values and 438,402 constraint values across the collision
and free scenes. Solver iteration counts also matched.

The shared Modelica bracket operator evaluates the three trial points
together. At 320 worlds the direct replay retained all seven output
fields bitwise and exercised 31,001 accepted bracketed steps. The
generated entry uses 94 registers and 56 bytes of local memory per
thread on the RTX 3090. The earlier generated entry used 105 registers
and 96 local bytes. Warp uses 104 registers and 8 local bytes.
In three paired collision traces, the seven line search launches fell
from 166 µs to 92.9 µs in Rumoca. Warp took 84.9 µs. Both use the same
launch geometry. The combined graph still calls Warp for stages outside
the substitutions.

```sh
python "$B/line_search_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/line-search" "$REPORT" "$MJCF"
python "$B/line_search_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/line-search" "$REPORT" "$MJCF" \
  --preamble "$BUILD/line-search/generated/line_search.cuh" --worlds 16 --deterministic
```

Pass `--line-search "$BUILD/line-search/generated/line_search.cuh"` to
include this kernel in the combined rollout.

### Center of mass and mass assembly replay

Six native CUDA kernels replace Warp's subtree center calculations,
body inertias, joint motion axes, composite body inertias, and packed
mass assembly. The CUDA schedules consume the resident buffers directly.
They preserve ascending body accumulation and the descending parent walk
that fills each sparse row. The pinned rig shares its spatial properties
and joint armature across worlds and has no actuator armature contribution.
The center of mass kernels accept both Warp's separate frame arrays and
the interleaved frames from the generated kinematics stages.

| Kernel | Blocks at 1,024 worlds | Threads per block | Checked Float32 values |
| --- | ---: | ---: | ---: |
| Subtree centers | 188 | 256 | 3,391,488 |
| World center | 4 | 256 | 73,728 |
| Body inertias | 188 | 256 | 11,550,720 |
| Joint motion axes | 176 | 256 | 8,994,816 |
| Composite inertias | 188 | 256 | 11,550,720 |
| Packed mass rows | 244 | 256 | 16,072,704 |

All values matched bitwise over 24 driven steps. The generated arithmetic
uses the checked Solve typed calls rendered as inline CUDA, with no local
memory for these six entries on the RTX 3090. Register counts still differ
from the pinned binaries. With both substitutions enabled, the captured
16-world graphs matched 2,562,048 state and inertia values and 438,402
constraint values across the free and collision scenes.

```sh
python "$B/center_of_mass_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/centers" "$REPORT" "$MJCF"
python "$B/mass_assembly_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/assembly" "$REPORT" "$MJCF"
```

Add these arguments to the combined rollout to capture the native stages:

```sh
--center-of-mass-cubin "$BUILD/centers/generated/center_of_mass_warp.cubin" \
--mass-assembly-cubin "$BUILD/assembly/generated/mass_assembly_warp.cubin"
```

### Collision broadphase replay

The native CUDA kernel evaluates the pinned robot's 1,799 prefiltered
geometry pairs per world. It uses one thread per world-pair iteration,
the captured grid-stride limit, and the original atomic queue publication.
The Modelica filters implement Warp's plane, bounding sphere, and
six-axis oriented box checks. The capture uses 5,904 blocks of 128
threads at 1,024 worlds. The generated kernel uses 47 registers and
zero bytes of local memory per thread. The Warp capture uses 56 registers
and zero local bytes per thread.

Over 24 driven steps at 1,024 worlds, the replay matched the candidate
multisets for all 44,212,224 pair tests, including 884,383 accepted
records. It also forced a 32-entry capacity and checked the full queue
count, the validity of every written entry, and the untouched element
following the capacity. The combined 16-world CUDA graph matched the
per-step broadphase counts, physics state, and constraints.

```sh
python "$B/broadphase_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/broadphase" "$REPORT" "$MJCF"
```

Pass `--broadphase-cubin "$BUILD/broadphase/generated/broadphase_warp.cubin"`
to the combined rollout.

### Plane-capsule narrowphase replay

The primitive CUDA kernel evaluates the Modelica plane-capsule distances,
points, and shared contact frame. It calls the reference publication
routine with the original endpoint order and preserves the other
primitive implementations. The 1,024-world replay matched 563,838
contact records bit for bit over 24 steps. At that batch size both kernels
launch 384 blocks of 256 threads and use 255 registers per thread.
The CUDA driver reports 808 local bytes per thread for the substitution
and 800 for the reference.

The combined 16-world collision rollout also matched 149,685 sorted
contact fields, including positions, distances, frame components, and
contact identities, before comparing the resulting state and constraints.

```sh
python "$B/plane_capsule_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/plane-capsule" "$REPORT" "$MJCF"
```

Pass `--plane-capsule "$BUILD/plane-capsule/generated/plane_capsule.cuh"`
to the combined rollout.

### Convex support replay

The five CCD CUDA entries use the captured Warp parameter layout, launch
bounds, and grid-stride processing. At 1,024 worlds they each launch 1,312
blocks of 64 threads. Sphere, capsule, box, and mesh support arithmetic is
generated from Modelica in Float32. The CUDA adapter preserves Warp's mesh
vertex search order, four-neighbor traversal, and cached vertex indices.
The support-only build uses the pinned Warp CUDA capture for the GJK
loop, EPA, and manifold construction.

```sh
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/convex-support" "$REPORT" "$MJCF"
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/convex-audit" "$REPORT" "$MJCF" \
  --worlds 16 --deterministic --audit
```

Keep the captured `warp-cache` directory beside `$REPORT`. The replay
checks live contact and CCD scratch counters over 24 steps, then forces overlapping
and separated pairs with each of the five compiled geometry combinations.
The audit compares each generated support point and its indices inside the
same GPU launch. It reports the first differing input for each geometry
type. Pass the ordinary build through
`--convex-support-cubins "$BUILD/convex-support/generated"` to the combined
rollout.

On the RTX 3090, the 1,024-world run matched all 570,968 audited support
queries, including the forced overlaps. The 16-world combined graph
matched bitwise over 24 seeded steps. The initial rotated capsule–mesh
probes exposed arithmetic differences in the GJK simplex update and EPA
support points. Tracing EPA with the same capsule poses and directions
showed that Warp rounds the Y product first in the local direction
transform. The updated Modelica operators match all 175 contact records
from the five forced overlap families. The in-kernel simplex comparison
still reports differences.

The experimental `--simplex` build also substitutes Modelica simplex
weights and witness reconstruction inside GJK. The independent operator
replay compiles Warp and Rumoca into separate CUDA binaries. This matters
because compiling both functions together changed the reference's
floating-point contraction. Traces of the pinned tetrahedron routine
identify different contraction orders for its face projections. The
independent replay matches the weights and reconstructed witnesses of all
1,024 seeded samples and four operands recorded by the collision audit.
In the 16-world collision replay, all 2,053 witness reconstructions match
the in-kernel audit.

Pass `--gjk-direction` to generate the GJK search direction and its
adjusted closest point from Modelica. The captured CUDA still evaluates
support callbacks and runs the GJK loop. A separate CUDA replay compares
the six outputs bitwise against Warp for 4,096 inputs, including discrete
edge and face searches, degenerate simplexes, and the tuning threshold.

```sh
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/convex-direction" "$REPORT" "$MJCF" \
  --worlds 16 --deterministic --gjk-direction
python "$B/convex_gjk_direction_replay.py" "$REPORT" "$BUILD/convex-direction/generated" "$BUILD/direction-compare"
```

`--gjk-loop` uses generated Modelica for the initial search state,
stall and duality-gap tests, cutoff decision, norm tracking, and final
separation and distance. The CUDA adapter supplies the captured
geometry and support callbacks, compacts the simplex, and preserves the
cached indices. The option includes the generated simplex and search
direction operators.

```sh
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/gjk-loop" \
  "$BUILD/deterministic-320/collision.json" "$MJCF" \
  --worlds 320 --deterministic --gjk-loop --epa-affine --epa-face --self-contact
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/gjk-loop-audit" \
  "$BUILD/deterministic-320/collision.json" "$MJCF" \
  --worlds 64 --deterministic --audit-gjk-loop --epa-affine --epa-face --self-contact
```

The loop audit compares the replacement against the captured GJK loop
using the same support and simplex operators in both paths. It compares
the complete result, including the vertices and cached indices passed
to EPA, and matched all 17,920 GJK calls at 64 worlds. The older in-kernel
simplex audit still reports weight differences. A separately compiled
simplex replay matched all 1,027 cases, including three inputs recorded
by that audit. Replays against unmodified Warp match 5,438 live contacts at
320 worlds with determinism enabled and 17,444 at 1,024 worlds with Warp's
default options. Both match 175 forced-overlap contacts. The combined rollout
also matches with
`--convex-support-cubins "$BUILD/gjk-loop/generated"`. The five generated
CCD entries use 2,496–3,104 bytes of local storage per thread on sm86.
The captured Warp entries use 960–1,584 bytes.

The experimental `--epa-affine` build also replaces the affine coordinates
used by EPA witnesses and triangle intersection. The independent replay
matches all 1,028 sampled affine outputs bit for bit. All 75 affine
coordinate calls match in the five forced overlap families.

`--epa-face` replaces the face's projection, outward orientation, squared
norm, and degeneracy test with generated Modelica. The enclosing CUDA
kernel continues to allocate and update polytope slots. The separate
operator replay matched all 4,096 cases, including degenerate geometry,
faces through the origin, and both outward orientations.

`--epa-loop` generates the expansion direction, bound updates, convergence
decision, face visibility, and admissible-face test from Modelica.
The CUDA adapter updates the packed vertices and faces, uses Warp's
horizon callbacks, and publishes the same overflow flag. The box–box
EPA support search rounds the Y product before contracting X and Z,
which preserves Warp's support vertex selection near a zero component.

```sh
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/epa-loop" \
  "$BUILD/deterministic-320/collision.json" "$MJCF" \
  --worlds 320 --deterministic --self-contact --gjk-loop --epa-loop
```

The replay compares all scratch slots directly against unmodified Warp
in 75 forced overlaps and 75 forced horizon overflows across the five
geometry pairs. The overflow probe reduces the horizon to two entries
and checks the flags and contact output. Pass `--epa-scratch-reference`
with a matching CCD build that retains the captured EPA loop to isolate
the effects of the expansion change on scratch state.

`--epa-witness` generates rigid witness reconstruction from Modelica,
including the alternate-face ray test and weighted points on both
geometries. The 64-world `--audit-epa-witness` replay matches all 331 live
and forced-overlap witnesses against the captured callback, including 40
that use an alternate face. A separate CUDA replay matches 1,024
polytopes with coplanar, deleted, and behind-the-origin faces.

```sh
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/epa-witness" \
  "$BUILD/deterministic-320/collision.json" "$MJCF" \
  --worlds 320 --deterministic --self-contact --gjk-loop --epa-loop --epa-witness
python "$B/convex_epa_witness_replay.py" "$BUILD/deterministic-320/collision.json" \
  "$BUILD/epa-witness/generated" "$BUILD/epa-witness-compare"
```

Use `--convex-support-cubins "$BUILD/epa-witness/generated"` in the combined
rollout.

### EPA initialization

Add `--epa-seed` to generate initialization from GJK segments, triangles,
and tetrahedra. Modelica specifies the centers, support directions,
ordered faces, containment and boundary decisions, and simplex differences
when retrying from a triangle. It also selects the GJK vertices and encodes
the face for contacts that GJK returns directly. The CUDA adapter issues
support queries and writes both geometries' vertices and IDs to the pinned
scratch layout. Use `--ccd-phase` to generate the enclosing phase dispatch.

```sh
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/epa-seed" \
  "$BUILD/deterministic-320/collision.json" "$MJCF" \
  --worlds 320 --deterministic --self-contact --gjk-loop --epa-loop --epa-witness \
  --manifold-contact --epa-seed
python "$B/convex_epa_seed_replay.py" "$BUILD/deterministic-320/collision.json" \
  "$BUILD/epa-seed/generated" "$BUILD/epa-seed-compare"
```

All 3,072 directed inputs matched bitwise, with 1,024 per initialization
path. Unit-radius sphere support exposes the generated segment and triangle
directions directly in the scratch comparison. The cases include degenerate
triangles, support points on the seed triangle, simplices that reject the
origin, and seeds that fall back to a face. The replay checks seed status,
counts, centers, face geometry, paired vertices and IDs, fallback triangles,
and the direct GJK face for all four simplex sizes.
At 320 deterministic worlds the collision step also matched 5,438 live
contacts, 175 forced-overlap contacts, 175 contacts with nonzero margins,
and 64 contacts in the six-face box probe. The forced-overlap and horizon
probes matched the corresponding scratch buffers. At 1,024 worlds with
Warp's default settings, 17,446 live contacts matched on frozen inputs.
The seeded 24-step rollouts at 320 worlds matched the physics state,
constraint fields, and sorted contacts bitwise in both scenes. The CUDA
graph launch dimensions and dependency edges also matched.

### CCD phase dispatch

`--ccd-phase` enables the generated GJK and EPA phases. Modelica supplies
the margin and cutoff transitions, the decision to inflate witnesses or
run EPA, and the resulting manifold eligibility. The CUDA adapter runs
the selected stages in Warp's order. Use `--ccd-publish` to generate the
publication path as well.

```sh
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/ccd-phase" \
  "$BUILD/deterministic-320/collision.json" "$MJCF" \
  --worlds 320 --deterministic --self-contact --manifold-contact --ccd-phase \
  --epa-scratch-reference "$BUILD/epa-seed/generated"
python "$B/convex_ccd_phase_replay.py" "$BUILD/epa-seed/generated" \
  "$BUILD/ccd-phase/generated" "$BUILD/ccd-phase-compare"
```

The synthetic replay isolates phase dispatch from witness inflation in
separate CUDA entries. All 1,024 cases matched the captured dispatch
bitwise, including 276 EPA requests, 305 cutoff returns and 439 shallow
contacts. The 320-world deterministic rollout matched the compared state,
constraints, contacts, launch dimensions, and graph dependencies. With
Warp's default settings, the 1,024-world frozen-input check matched 17,444
live contacts. The forced penetration and overflow probes also matched
the previous generated build's scratch buffers.

### Convex contact publication

`--ccd-publish` generates contact positions, distances, frames, both
paths for selecting friction, and the per-geometry material mix. Modelica
also decides when to publish a contact, whether it is active, and which
dimension and type flags it carries. The CUDA adapter resolves material
array indices, reserves the output slot with Warp's atomic counter, and
stores the contact fields in the original layout.

```sh
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/ccd-publish" \
  "$BUILD/deterministic-320/collision.json" "$MJCF" \
  --worlds 320 --deterministic --self-contact --manifold-contact --ccd-publish \
  --epa-scratch-reference "$BUILD/ccd-phase/generated"
python "$B/convex_ccd_publication_replay.py" "$BUILD/ccd-phase/generated" \
  "$BUILD/ccd-publish/generated" "$BUILD/ccd-publish-compare"
```

The three independent replays matched 1,024 cases each. The publication
cases exercise excluded pairs, sensor-only contacts, adhesive contacts,
and exhausted output capacity. At 320 deterministic worlds the collision
step matched 5,438 live contacts and the forced overlap, margin, and
overflow probes, including every published field.
The 24-step rollouts at 320 worlds matched all compared state and
constraint data, all 15 published contact fields, and the CUDA launch
dimensions and graph dependencies. With default Warp settings at 1,024
worlds, the frozen-input comparison matched 17,446 live contacts.

### Convex pair evaluation

`--ccd-pair` builds on `--ccd-publish`. It generates the geometry rotation,
pair margin and gap, relative geometry origin, sensor distance cutoff,
and contact separation test from Modelica. In all five captured convex
entries, the second geometry rounds its Z square before using it in the
three rotation diagonals. The CUDA adapter gathers the geometry inputs and
mesh views, calls GJK, reserves an EPA or manifold workspace as needed,
and publishes the reported contacts.

```sh
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/ccd-pair" \
  "$BUILD/deterministic-320/collision.json" "$MJCF" \
  --worlds 320 --deterministic --self-contact --manifold-contact --ccd-pair \
  --epa-scratch-reference "$BUILD/ccd-publish/generated"
python "$B/convex_ccd_pair_replay.py" "$BUILD/ccd-publish/generated" \
  "$BUILD/ccd-pair/generated" "$BUILD/ccd-pair-margins"
```

The margin replay matched all 1,024 cases bitwise. The zero-capacity
workspace probe matched the request counter and per-world overflow
flags for all five convex shape pairs. The deterministic collision
stage matched 5,438 live contacts at 320 worlds. The combined 24-step
rollouts at 320 worlds matched the physics state, constraints, sorted
contacts, and static CUDA graph deployment. The 1,024-world run with
default Warp settings matched 17,444 frozen-input collision records.

#### CUDA machine-code comparison

```sh
python "$B/compare_cuda_assembly.py" "$BUILD/deterministic-320/collision.json" \
  "$BUILD/ccd-pair/generated"
```

The comparison needs `readelf` and `nvdisasm` on PATH. It verifies each
captured cubin's digest, compares executable sections byte for byte, and
reports the first differing instruction and static local-memory
instructions. It exits unsuccessfully if any executable section differs.
A fresh compilation of the captured capsule–mesh source with the
pinned Warp toolchain matches its captured cubin's executable sections.
The Modelica-generated convex entries currently differ in all five
comparisons. In capsule–mesh, inlining the GJK phase to match the
reference drops candidate local storage from 7,808 to 5,024 bytes per
thread. The driver reports 1,288 bytes per thread for the stock kernel.

The geometry replay before the GJK inlining change measured median
throughputs of 893 world-steps/s for stock MuJoCo Warp and 871
world-steps/s for the Rumoca substitutions. The three runs used the
deterministic collision physics graph at 320 worlds on an RTX 3090.
One timed run with inlining measured 870 world-steps/s for stock Warp
and 837 for the Rumoca substitutions on that graph.

The CUDA emitter selects the values of small fixed-size aggregates
component by component. For capsule–mesh, this reduced local storage to
4,816 bytes per thread. A frozen-input replay at the first self-contact
step matched 320 contact records bitwise. Over 50 timed launches per
variant, median kernel time was 287 µs before the emitter change,
215 µs after it, and 87 µs for Warp. The regenerated build also passed
the 320-world deterministic and 1,024-world frozen-input comparisons.

An Nsight trace of a paired deterministic physics step with this emitter
measured 0.29 ms in the five Rumoca convex kernels and 0.18 ms in Warp.
Rumoca's blocked Newton initialization and iteration kernels took
10.8 ms combined. Sort and reduction kernels still accounted for most
of the total kernel time in both graphs.

The manifold path now dispatches edge recovery directly to each side.
Clipping writes separate reference and incident witnesses and publishes
them in geometry order after the clip. EPA seeding updates the existing
polytope through the same generated operations. The 320-world replay
matched all 5,438 live contacts and passed the overlap, margin, and
scratch-capacity probes. The 1,024-world frozen-input replay matched
17,446 live contacts with Warp's default determinism settings.

| Convex entry | Stock local bytes/thread | Previous Rumoca | Direct manifold destinations | With direct EPA seeding |
| --- | ---: | ---: | ---: | ---: |
| Sphere–mesh | 960 | 2,896 | 2,896 | 2,624 |
| Capsule–mesh | 1,288 | 4,816 | 3,216 | 2,912 |
| Box–box | 1,288 | 4,768 | 3,376 | 3,088 |
| Box–mesh | 1,416 | 4,896 | 3,408 | 3,136 |
| Mesh–mesh | 1,584 | 4,896 | 3,312 | 3,040 |

On a frozen self-contact step with 320 live capsule–mesh records, the
median of 60 alternating launches per variant was 192 µs before the
two changes, 172 µs with both enabled, and 85 µs for Warp. The launches
used identical inputs and matched the published contacts bitwise. The
generated convex entries still differ from Warp in machine code and
resource use.

Emitting typed assignments for single-element aggregate entries in the
shared CUDA renderer reduced local bytes per thread to 2,624, 2,848,
3,008, 3,088, and 2,976 in the same shape order. The 320-world contact
replay again matched all 5,438 live contacts. On MicroDuck, a 1,024-world
repeat matched 225,491,611 values over 96 physics substeps and retained
the twelve entry machine-code and CUDA driver resource matches.

The triangle simplex projection now selects fixed coordinate pairs and
visits the three edges in Warp's order. The isolated simplex, witness,
and affine replay matched 1,027 cases, including three recorded inputs.
The 320-world replay matched all 5,438 live contacts and the five
overlap families. The capsule–mesh entry dropped from 41,525 to 27,675
static instructions. Its local stores increased from 3,187 to 3,342
and local storage increased from 2,848 to 2,880 bytes per thread.
On the 320-contact frozen launch the median over 60 paired samples
was 179.2 µs before the triangle change, 165.9 µs after it, and 85.0 µs
for Warp. In the five controlled probes, 16 worlds in the 320-world
launch had forced overlaps. Those launches each ran 3–8% slower than
the preceding Rumoca build. With only the edge search changed, the
live capsule–mesh launch took 163.8 µs versus 173.1 µs before that
change, and the controlled overlap took 565.2 µs versus 535.6 µs.
Changing only the coordinate selection took 174.1 versus 169.0 µs
for the live launch and 539.6 versus 535.6 µs for the overlap.

With both changes, the 320-world, 24-step rollout matched 48,998,424
physics values, 2,945,328 constraint fields, and 1,117,038 sorted
contact fields. Two paired PPO runs matched actor and critic weights
after 5,120 policy transitions per engine per run. Median throughput
was 202.11 transitions/s for the Rumoca substitutions and 202.17
for Warp.

A segment projection trial carried the selected axis and signed
component difference through two fixed comparisons in Warp's order.
It matched the 1,027 simplex cases and both frozen contact outputs.
The 60-sample median live time rose from 160.8 to 214.0 µs, and the
controlled overlap rose from 564.3 to 571.4 µs. The measured build
retains the segment projection loop.

Nsight Compute counters below cover one frozen capsule–mesh launch
per variant on the RTX 3090, with 480 blocks of 64 threads. The live
launch made 320 contacts. The controlled launch made 30 contacts in
16 active worlds within the same 320-world grid. The table reports
executed warp instructions and local-memory sectors. Timings above
come from the separate alternating launch experiment.

| Variant | Live instructions | Live local load sectors | Live local store sectors | Overlap instructions | Overlap local load sectors | Overlap local store sectors |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Warp | 4,932,990 | 247,793 | 344,389 | 234,346 | 3,468 | 9,827 |
| Before fixed triangle branches | 6,398,484 | 509,057 | 1,764,241 | 230,225 | 4,179 | 14,966 |
| Fixed triangle branches | 6,078,933 | 441,405 | 1,678,686 | 237,646 | 8,483 | 30,526 |
| Fixed triangle branches with reused pair geometry | 5,436,078 | 270,951 | 1,290,124 | 228,929 | 3,110 | 13,559 |
| Geometry constructed after rotation | 5,474,874 | 318,581 | 654,710 | 227,701 | 3,384 | 12,103 |

Instruction-level source attribution assigned 617,211 theoretical
local-store sectors to geometry setup and 936,900 to the evaluator
call in the live fixed-triangle launch. The corresponding stock Warp
counts were 6,160 and 265,971. Adding CUDA line information to the
separate disassembly builds preserved the executable bytes on both sides.

The pair evaluator now keeps one private geometry value for each side
through GJK. EPA and manifold recovery read the geometry GJK updated.
The isolated phase replay matched all 1,024 cases. The 320-world
deterministic and 1,024-world default-configured frozen replays
matched 5,438 and 17,446 live contacts respectively. Local bytes per
thread fell from 2,624, 2,880, 2,864, 2,976, and 2,992 to 1,984,
2,224, 2,336, 2,400, and 2,320 in the shape order above. All five
convex entries still differ from Warp in machine code.

The live capsule–mesh launch took 122.9 µs after geometry reuse,
170.0 µs in the pushed build before the triangle rewrite, and
82.9 µs in Warp. All five controlled overlap launches became faster
than the pushed build. Capsule–mesh took 521.2 µs versus 528.4 µs
before the triangle rewrite and 507.9 µs in Warp. Each median uses
60 alternating launches per variant.

The combined 320-world rollout again matched 48,998,424 physics values,
2,945,328 constraint fields, and 1,117,038 sorted contact fields across
24 steps. Both captures had 361 kernel nodes and 754 dependency edges.
In two paired PPO runs of 5,120 transitions per engine, the median was
206.00 transitions/s with the Rumoca substitutions and 203.11 with
Warp. Final actor and critic weights matched bitwise in both pairs.
Some stages in the substituted graph still run Warp kernels.

Constructing the geometry record after the generated Modelica rotation
reduced capsule–mesh local storage from 2,224 to 1,792 bytes per thread.
Warp uses 1,288 bytes. Live local-store traffic fell by 49%. Source
attribution on the new entry counted 16,146 theoretical local-store
sectors at pair setup and 559,015 at the evaluator call. The line-info
build preserved the entry's executable bytes. A diagnostic that also
substituted the captured Warp rotation changed all 320 live contact
distances by two FP32 ULPs, so the measured build keeps the Modelica
rotation.

In the 60-sample alternating launch comparison, the live capsule–mesh
median was 97.3 µs, down from 122.9 µs with geometry reuse alone. Warp
took 80.9 µs in the same comparison. Across the five controlled overlap
launches, medians moved by at most 1.0% from the geometry reuse build.
The five generated entries still differ from Warp in machine code.

The new build matched all 5,438 and 17,444 live contacts in the
320-world deterministic and 1,024-world default frozen fixtures,
respectively. The 24-step rollout matched the same physics, constraint
and sorted contact fields as the geometry reuse build. Each CUDA
graph still had 361 kernel nodes and 754 dependency edges. The
median of two paired 5,120-transition PPO runs was 205.76 transitions/s
with Rumoca substitutions and 205.52 with Warp. Both pairs matched
the final actor and critic weights bitwise.

Using the private GJK result's simplex fields as loop storage removed
the final copies of the three vertex arrays and two index arrays. The
cutoff exit still publishes an empty simplex. Local allocation across
the five entries changed from 1,520, 1,792, 1,840, 1,936, and 1,888 to
1,456, 1,728, 1,840, 1,920, and 1,840 bytes per thread in the shape
order above. In the live capsule–mesh profile, executed warp
instructions fell from 5,474,874 to 5,339,663. Local load sectors fell
from 318,581 to 305,722 and local store sectors rose from 654,710 to
664,122. The separate 60-sample alternating comparison measured
88.1 µs for both Rumoca builds and 77.8 µs for Warp. All five
controlled overlap medians moved by less than 0.5%.

Giving GJK the caller's EPA seed as its direct destination increased
capsule–mesh local allocation to 3,632 bytes per thread. Calling
the generated triangle operator separately from the variable-arity
simplex operator used 3,824 bytes and raised the live median to
123.4 µs in a comparison where the geometry construction build
measured 92.2 µs. The replayed contact fields matched in both
experiments. The benchmark uses the private GJK result and the
variable-arity simplex operator.

The private-result build matched 5,438 and 17,444 live contacts in
the frozen 320- and 1,024-world fixtures. The 1,024-case phase
replay also matched the complete EPA seed, including all simplex
vertices and indices. The 320-world rollout
matched the prior physics, constraint, and sorted contact fields.
Its CUDA graph matched Warp's 361 kernel launch triples and 754
dependency edges. Two paired 5,120-transition PPO runs measured
median throughput of 205.52 transitions/s with Rumoca substitutions
and 206.09 with Warp, with bitwise-identical final actor and critic
weights. All five convex entries still differ in machine code.

The typed-call renderer now passes a null assertion observer through
nested calls when the parent has none. The generated checks still
return their failure statuses. A CUDA probe exercised successful and
failed calls with and without an observer and confirmed that failed
calls left the result field untouched. All 102 typed-call tests
passed, including the 12 assertion-carrier tests.

In the production build, the 60-sample live capsule–mesh median fell
from 96.3 to 94.2 µs, with Warp at 85.0 µs in the same comparison.
Across all five controlled overlap launches the medians changed by
less than 1%. Capsule–mesh local allocation fell from 1,728 to 1,712
bytes per thread. Mesh–mesh local allocation rose from 1,840 to
1,872 bytes. The live Nsight profile counted 5,273,763 executed
warp instructions, 276,112 local load sectors, and 636,086 local
store sectors. All three regenerated MicroDuck Euler and contact
ordering headers were byte-identical to the previous build.

The regenerated AgiBot branch kinematics matched 4,554,240 values
bitwise in its independent replay. With both affected stages rebuilt,
the 320-world combined rollout and final PPO weights remained
bitwise-identical. Two paired PPO runs of 5,120 transitions per engine
measured median throughput of 205.75 transitions/s with Rumoca
substitutions and 205.03 with Warp. The captures matched all 361
kernel launch triples and 754 dependency edges. The substituted graph
still includes 180 native CUB kernel nodes. All five convex entries
still differ from Warp in machine code.

Expanding all four tetrahedron faces into explicit Modelica branches
increased the live launch from 91.1 to 128.0 µs in a separate
comparison. Restricting the change to gathers or publication kept
the result within roughly 1 µs of the control. Leaving the
generated simplex-weight call out of line also slowed the live
launch. The checked variable-arity simplex equations remain in
the measured build.

### Deterministic scatter publication

The publication uses three checked Modelica operators. They form the
anchor differences and carry units in Binary32, sum the terms in
Warp's Binary64 order, and add the rounded Binary32 result to the
destination. The Binary64 profile admits explicit fused multiply-add
through the target's declared C operation capability. The adapter
widens and narrows the boundary values and uses the captured
accumulator layout, destination indices, and launch dimensions.

Build the CUDA module with [the standalone binned scatter command](#standalone-binned-force-scatter).
Pass `--binned-apply-cubin "$BUILD/binned/binned_apply.cubin"`
to `inertia_rollout.py` with the deterministic deployment and the
same AgiBot stage arguments. It replaces the scalar and component
publication entries in the main graph and conditional bodies before
instantiation. Warp still provides the preceding sort, reduction,
and accumulator buffers.

The isolated native-graph replay matched all 15,000 outputs bitwise
across scalar, three-component, and six-component buffers, including
subnormals, signed zeros, infinities, and NaNs. The same captured
block size of 256 ran both variants. CUDA 13.4.92 produced 2,432-byte
sm86 executable sections for both generated entries. Warp's scalar
and component sections were 5,632 and 5,760 bytes. The generated
entries use 26 and 23 registers per thread, respectively, with zero
local bytes. Machine code still differs.

Three runs each alternated 60 timed launches per variant on frozen
buffers from 128,000 records and 21,600 destinations. The median of
the three run medians was 8.69 µs for the scalar launch, 9.01 µs for
the last launch of the three-component case, and 8.19 µs for the last
launch of the six-component case. Warp measured 8.19 µs in each case.
On the same frozen scalar workload, Nsight Compute counted 12,132
executed FP64 warp instructions with mixed-precision reconstruction,
22,242 with the previous all-Binary64 reconstruction, and 10,784
with Warp. All three had zero local store sectors.

The AgiBot capture replaced nine scalar and twelve component
publication nodes, including three scalar nodes inside the
conditional solver graph. Launch geometry and all 754 dependency
edges matched the stock graph. The 320-world, 24-step rollout
matched 48,998,424 physics values, 2,945,328 constraint fields, and
1,117,038 sorted contact fields bitwise. Two paired PPO runs of
5,120 transitions per engine measured medians of 206.01
transitions/s with Rumoca substitutions and 205.26 with Warp.
The final actor and critic weights matched bitwise in both pairs.
The isolated graph replay measured 905.50 and 905.91 world-steps/s,
respectively. The graph still has 21 native CUB binned initialization
launches and 21 native binned reduce-by-key launches, both at 128
threads per block.

### Deterministic reduce-by-key arithmetic

The following measurements used the initial comparison build, which
substituted Modelica's Binary32 deposit and merge owners into the pinned Warp
translation unit. The Rust build now emits both scalar and component
modules independently using CUDA 13.4.92 and CCCL 3.4.3. See
[the standalone build and robot verification](#standalone-binned-force-scatter).

Record indexing, prefix accumulation, counter range checks, counter
subtraction, and replay comparison use generated Integer arithmetic.
The Modelica destination projection removes the low-word remainder
before division. Solve proves that this equals signed floor division
by `2^32`, allowing the word deployment to select a single high-word
projection while keeping Integer inputs and outputs unchanged.
The CUDA target uses the pinned CUB scheduling templates and emits the
conditional diagnostic call.

The isolated replay compared 47,382 fields bitwise, including all
destination values and the keys and six Binary32 accumulator words
in the last reduction of each scalar or component graph. A direct
native-buffer probe also checked 524,288 deposits and 262,144 merges
over finite, subnormal, and nonfinite inputs. The probe checked the
accumulator words before final rounding.

Recompiling Warp's unchanged source with the pinned compiler and
CCCL headers reproduced both captured reduce-by-key text sections
byte for byte. The stock sections were 455,424 bytes for scalar
inputs and 455,936 bytes for components. Inlining the generated arithmetic
made those sections 832,128 and 832,640 bytes. Keeping the merge as
a device call that takes accumulator values reduced the sections to
100,992 and 101,504 bytes, plus the separate merge routines.
This used 108 registers per thread, down from 128 with inlining.
Stock Warp used 80. A lower register cap increased spilling, and
keeping the device call by reference used 440 local bytes per thread
in the scalar screen. The by-value call used 24.
The current normalization owner moves the two high significand
digits into each carry using the Binary32 encoding. It replaces a
floating-point division and Integer conversion for each digit.
The byte comparison resolves full function names through ELF
symbols because CUDA truncates the CUB section names.

```sh
python "$B/compare_cuda_assembly.py" "$WARP_NATIVE_CUBIN" "$BUILD/binned-reduce/deterministic.cubin" \
  --warp-entry "$WARP_ENTRY" --rumoca-entry "$RUMOCA_ENTRY" --entry-and-calls
```

Use the full names from `readelf -Ws` for each binned scalar and
component entry. The check reports the first code difference and
fails when an entry or resolved device call differs.
For replay validation, use `--entry-code` and check the indirect
`vprintf` relocation in `.rel.nv.constant4` at offset `0x200`
with `readelf -Wr`.

In the 320-world collision workload, 21 reduce-by-key launches
and 21 publication launches used generated arithmetic. Four scatter
record-index launches, two counter prefix scans, and two each of
counter state construction, prefix scatter, counter writeback, and
replay validation used the generated Integer owners. The six distinct
counter entries had identical sm86 instruction bytes. The validation
kernel's indirect diagnostic call loaded the same `vprintf` binding
from constant storage. All 361 kernel launch descriptors and 754
dependency edges matched. Over 24 steps
the run matched all 48,998,424 checked physics values,
2,945,328 constraint fields, and 1,117,038 sorted contact fields
bitwise. Both paired PPO runs matched actor and critic weights.
Median throughput was 209.35 transitions/s with the generated
stages and 204.42 with stock Warp over two paired runs.
An Nsight Systems trace of physics step five recorded 39 binned
reduce-by-key invocations per engine, including solver-loop repeats.
With Binary32 encoding normalization, the 39 generated launches
totaled 193.34 ms and the matched Warp launches totaled 199.66 ms.
Arithmetic normalization took 350.47 ms when inlined and 281.66 ms
with a by-value call. The scalar and component
reduce-by-key entries still differ from stock Warp at the instruction
level.

### Standalone scatter radix sort

`RadixSortParity.mo` defines a stable, eight-pass permutation of signed
64-bit scatter keys. The CUDA target emits the checked digit body using
the unsigned word and contiguous mask supplied by the pinned radix
deployment. The CUDA library uses CCCL for tiling, scanning and
scattering. The build and replay use Rust and the native CUDA runtime.

```sh
cargo xtask verify cuda-radix "$RUMOCA" "$MSL_ROOT" "$BUILD/radix" \
  --nvcc "$NVCC" --cccl-include "$CCCL_INCLUDE" --cudart-dir "$CUDA_LIB" --check
```

`CCCL_INCLUDE` contains `cub/` from CCCL 3.4.3. Use NVCC 13.4.92 and
point `CUDA_LIB` at the CUDA runtime library directory. The command emits
`librumoca_radix.so`, its API header and `radix_sort.cubin`. The replay
checks both payload types with repeated keys, signed extremes, and exact
payload bits. It also runs the generated Modelica permutation and emits
`radix_graph.dot` for the native CUDA graph. The shared library and
replay run independently of Warp.

To compare against the Warp reference, extract the sm86 image from the
shared library with `cuobjdump -xelf all`. Compare each radix entry and
its resolved calls using `compare_cuda_assembly.py --entry-and-calls`.
The two signed-key specializations use Integer index and Binary32 payloads.

### Standalone counter prefixes and writeback

`WarpScatterIntegers.mo` defines thread indexing, destination decoding,
counter arithmetic and a sequential reference for exclusive prefixes and
final totals. The Rust probe captures record index initialization, the
standalone signed radix sort, counter preparation, CCCL inclusive scan,
prefix publication, writeback and replay validation in one CUDA graph.

```sh
cargo xtask verify cuda-counter "$RUMOCA" "$MSL_ROOT" "$BUILD/counter" \
  --nvcc "$NVCC" --cccl-include "$CCCL_INCLUDE" --cudart-dir "$CUDA_LIB" \
  --check --radix "$BUILD/radix"
```

The build emits `librumoca_counter.so`, its API header and `counter.cubin`.
The check runs the generated Modelica reference for 16 records and tests
native replay for 16 and 65,539 records, including signed extremes,
out-of-range destinations and replay divergence. It saves
`counter_graph.dot`. The probe uses the independently built radix library
and links to the CUDA runtime.

On the RTX 3090, six counter and scan entry sections in the embedded cubin
matched the pinned Warp reference byte for byte. The validation entry
differed in three bytes that select constant-storage addresses. The
relocations resolved to the same `vprintf` call and diagnostic string.

The same module supplies aligned Integer32 and Integer64 fills and the
strided Integer32 scan used by contact and constraint preparation. The
Modelica target supplies the index, stride, and addition expressions.
The Rust check covers fill boundaries, inclusive and exclusive scans,
and untouched lanes in a strided output. The five new entry sections
in the loaded image match the pinned Warp machine code byte for byte.

### Standalone binned force scatter

The Rust build compiles Modelica owners for Binary32 deposits, bin merges,
carry handling, Binary64 reconstruction and Binary32 publication. CUB
reduces adjacent records with the same destination after sorting. The Rust
replay captures the generated radix sort, reduction and publication in one
CUDA graph. Component scatter sorts record indices once and uses the same
order for each component.

```sh
cargo xtask verify cuda-binned "$RUMOCA" "$MSL_ROOT" "$BUILD/binned" \
  --nvcc "$NVCC" --cccl-include "$CCCL_INCLUDE" --cudart-dir "$CUDA_LIB" \
  --check --radix "$BUILD/radix" --counter "$BUILD/counter"
```

This command emits `binned_reduce.cubin`, `binned_apply.cubin`, and their
CUDA shared libraries. The Rust probe checks one, three and six components,
for 16 and 65,539 input records, and saves `binned_graph.dot`.

Pass `--reference-warp "$WARP_LIBRARY"` with the Warp 1.20.1 native shared
library to compare the same inputs through its CUDA ABI. The reference
comparison adds a mixed-magnitude fixture with signed zero, subnormals,
infinities and NaNs. It saves `binned_reference_graph.dot` and checks
15,000 Binary32 destination fields bitwise. Both the build and the
comparison run without Python. The candidate libraries link against CUDA
and can be used independently of the reference shared library. For the
65,539-record six-component case, the captured graphs matched 29 kernel
launches, 10 buffer operations and 38 dependency edges after normalizing
kernel names. Reduction and publication instruction bytes still differ
from Warp's.

The same build emits `librumoca_scatter_graph.so`. In the robot reference
harness, the Rust library binds the standalone radix, counter, reduction
and publication modules to the captured launches after checking each
kernel argument's count, offset and size. It keeps the captured launch
dimensions, buffers and graph dependencies. To exercise these modules on
the AgiBot collision rollout or the MicroDuck walking and PPO checks, add
the following options to the pinned reference command.

```sh
--native-scatter "$BUILD/binned/librumoca_scatter_graph.so" \
--scatter-radix-cubin "$BUILD/radix/radix_sort.cubin" \
--scatter-counter-cubin "$BUILD/counter/counter.cubin" \
--binned-reduce-cubin "$BUILD/binned/binned_reduce.cubin" \
--binned-apply-cubin "$BUILD/binned/binned_apply.cubin"
```

The robot harnesses still capture the surrounding physics graph with
MuJoCo Warp. This verifies the independent scatter modules on actual
robot data while the remaining physics stages are migrated.

On the RTX 3090, an AgiBot collision replay with 320 worlds and 24 physics
steps matched 48,998,424 state values, 2,945,328 constraint fields and
1,117,038 sorted contact fields bitwise. The Rust binder replaced 130
radix launches and 21 each of reduction initialization, reduction and
publication. The complete graph matched all 361 kernel launch
descriptors and 754 dependency edges. Both paired PPO runs matched the
actor and critic weights bitwise.

### Contact manifold clipping

`--manifold-clip` generates FP32 clipping planes, edge intersections, margin
tests, witness projection, and quadrilateral area from Modelica. The CUDA
adapter preserves Warp's clipping and reduction order. It uses captured CUDA
for contact feature selection, face retrieval, normal alignment, and final
manifold margin adjustment.

```sh
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/manifold-clip" \
  "$BUILD/deterministic-320/collision.json" "$MJCF" \
  --worlds 320 --deterministic --self-contact --gjk-loop --epa-loop --epa-witness --manifold-clip
python "$B/convex_polygon_clip_replay.py" "$BUILD/deterministic-320/collision.json" \
  "$BUILD/manifold-clip/generated" "$BUILD/manifold-clip-compare"
```

On the RTX 3090, all 1,024 independent polygons and segments matched Warp
bitwise across the contact count, witnesses, signed distances, clipping
planes, and both scratch polygon buffers. The AgiBot stage replay matched
all 5,438 live contacts at 320 deterministic worlds and 17,444 live contacts
at 1,024 worlds on frozen inputs with default Warp. Each run also matched 175
forced-overlap contacts, all 80 probed manifold scratch slots, and 75 EPA
horizon overflows.

With `--convex-support-cubins "$BUILD/manifold-clip/generated"`, seeded motor
rollouts at 320 worlds and seeded push rollouts at 64 worlds matched the
physics state, constraints, and sorted contacts bitwise for 24 steps. The
captured CUDA graph topology, kernel grid and block dimensions, and shared
memory sizes matched the corresponding Warp graphs.

`--manifold-features` also generates the feature dimension and vertex
ordering decision, the opposing-face tolerance, and the perpendicular
edge test. The CUDA adapter preserves candidate traversal and first-match
ordering. Use this option in place of `--manifold-clip` in the build command
above. The independent replay checks feature IDs, selected face and edge
indices, and the reordered vertices in the same 1,024 cases, including
repeated vertices, threshold ties, and empty candidate lists. All outputs
matched bitwise. The 320-world and 1,024-world stage replays, 320-world motor
rollout, and 64-world push rollout matched the same contact, constraint,
state, and launch checks as the clipping build. The five CCD kernels use
2,528–3,296 bytes of local memory per thread, compared with 960–1,584 for
Warp. Generation of candidate normals, face reconstruction, and the final
adjustment for uninflated margins still use captured CUDA.

`--manifold-faces` adds Modelica box and mesh face reconstruction and the
final correction for uninflated margins. The CUDA adapter retains Warp's
reverse mesh polygon traversal and writes vertices in the original order.
The independent replay checks box and mesh face counts, vertices, corrected
witnesses, and signed distances. It includes all six box faces, invalid
box faces, triangle and quadrilateral mesh polygons, and zero or nonzero
margins on either witness. Use this option in place of `--manifold-clip`
in the build command above. The standalone replay matched all 1,024 cases
bitwise. The 320-world and 1,024-world collision replays each matched 175
forced contacts with nonzero margins across all five convex pairs and all
80 probed manifold scratch slots. The 24-step motor and push rollouts
matched state, constraints, contacts, and CUDA launches under the same
320-world and 64-world checks as the clipping build.

The generated box–box face transform rounds the X product for the first
output component and the Y product for the other two. The box–mesh face
transform rounds Y for all three components. These choices follow
instruction traces whose CUDA text sections matched the recorded Warp
binaries byte for byte. A directed replay matched 64 box–box contacts and
the corresponding scratch buffers across all six box faces at 320 worlds.
The `--manifold-faces` build uses captured CUDA for candidate normals.

`--manifold-normals` adds Modelica face-normal rotations, the box normal
fallback, edge endpoint transforms and normalization, and capsule edge
geometry. Warp's candidate enumeration and buffer stores retain their
original order. Box–box reuses rounded products across adjacent corners,
including Z products for the X and Y neighbors. Box–mesh rounds Y before
contracting X and Z in the edge transforms. The standalone replay matched
all 1,024 cases bitwise, including zero-length edges. It selects the
arithmetic order of Warp's standalone callback. The collision replay
checks the arithmetic order of the deployed kernels separately. Use
`--manifold-normals` in place of `--manifold-clip` in the build command above.
On the RTX 3090, the generated build matched all 5,438 live contacts at
320 deterministic worlds and all 17,446 live contacts on frozen inputs
at 1,024 worlds. The forced overlap and nonzero-margin probes matched
their contact payloads and manifold scratch buffers across all five
convex pairs. The 24-step motor and push rollouts and their CUDA graph
comparisons passed at 320 and 64 worlds respectively.

`--manifold-candidates` adds Modelica box vertex and shared-face selection
and CUDA traversal of the mesh vertex-to-polygon tables. The mesh search
keeps the first two matches in Warp's nested loop order, including repeated
polygon IDs. The standalone replay includes reordered and empty incidence
lists, duplicate IDs, and predecessor edges both at and away from polygon
boundaries. All 1,024 cases matched bitwise.

`--manifold-contact` also replaces the manifold contact routine for the
pinned SONIC 089 convex entries. Modelica supplies the edge-trial decisions
and the uninflated margins. The CUDA adapter uses the existing generated
callbacks to select candidates, recover and clip faces, and return
the witnesses or the original EPA contact when no manifold is recovered.
Use this option in place of `--manifold-clip` in the build command above.
The standalone replay matched all 1,024 cases bitwise, including
the edge-trial decisions and the uninflated margins. At 320 deterministic
worlds the stage matched 5,438 live contacts, 175 forced-overlap contacts,
and 175 contacts with nonzero margins. The directed box probe also
matched 64 contacts and the manifold scratch buffers across all six faces.
The ordinary 1,024-world replay matched 17,444 live contacts on identical
collision inputs. The 24-step motor and push rollouts matched the physics
state, constraints, and contacts at 320 and 64 worlds, respectively.
The corresponding CUDA graph dependencies and launch dimensions matched.

Add `--time-graphs` to the combined `inertia_rollout.py` command to time
the physics graphs during the same bitwise comparison. CUDA events measure
steps 5–24 after four warmup steps, with the engine order alternating each
step. Input copies and output checks are outside the timed intervals. For
each engine, divide the number of timed steps times the world count by
the sum of `graph_step_ms` converted to seconds. Start a fresh process for
each repeat to replay the same initial state and seeded inputs.

On an RTX 3090, five fresh runs at 320 deterministic worlds with action
seed 157 produced the following median aggregate world-steps per second.
The collision scene started in the upper-body self-contact pose.

| Scene | Stock MuJoCo Warp | Rumoca substitutions |
| --- | ---: | ---: |
| Contacts disabled | 879 | 850 |
| Floor and self-contact | 873 | 850 |

The median paired throughput difference was 3.15% lower with contacts
disabled and 2.84% lower with contacts enabled. The physics state,
constraint fields, and sorted contacts matched bitwise in all five
runs. The candidate still uses Warp for parts of the physics step. These
measurements cover the deterministic physics graphs. The training
throughput comparison also requires matched observations, rewards, resets,
and policy updates.

A follow-up CUDA trace attributed 96% of summed kernel time to radix sort
and reduce-by-key in the deterministic collision graph on a step with
11,527 contacts. The contacts-disabled trace had a similar share. This
sorting and reduction also runs for joint constraints and loop closures.
With default determinism settings, a separate stock Warp run on the same
320-world seeds and poses measured about 190,000 world-steps/s with
contacts disabled and 171,000 with contacts enabled.

Pass `--self-contact` to start the collision replay or combined rollout
in a pinned upper body pose that exercises live capsule–mesh and
mesh–mesh collisions. In the radius-zero capsule GJK path, Warp uses
different floating-point contraction in the first, third, and fourth
tetrahedron face denominators and in the second numerator of a
three-vertex simplex. The mesh direction transform rounds the Y product
before accumulating X and Z. The generated collision stage matches all
live convex contact records on identical poses at 16, 64, and 256 worlds
with deterministic Warp. At 1,024 worlds with default Warp, the replay
matched all 17,446 live convex contact records and all 175 forced
overlaps in the recorded run. The replay checks identities and full
payloads with independent CCD workspaces.

The combined graph with seeded controls matches the physics state,
constraints, and sorted contact buffers bitwise for 24 steps at 16,
64, 256, and 320 worlds. At 1,024 worlds two stock Warp graphs with the same
start state and controls differ from each other on the first physics
step. Ordering contacts and constraints still leaves differences in
the solver outputs. The fully deterministic Warp graph at 1,024 worlds
exceeds the signed 32-bit array extent when allocating its sort/reduce
workspace. The 384-world capture also reaches this array limit.

```sh
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/convex-simplex" "$REPORT" "$MJCF" \
  --worlds 16 --deterministic --simplex --audit
python "$B/convex_simplex_replay.py" "$REPORT" "$BUILD/convex-simplex/generated" "$BUILD/simplex-operators"
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/convex-epa" "$REPORT" "$MJCF" \
  --worlds 16 --deterministic --simplex --epa-affine --audit > "$BUILD/convex-epa.log"
python "$B/convex_simplex_replay.py" "$REPORT" "$BUILD/convex-epa/generated" "$BUILD/epa-operators" \
  --epa-affine --witnesses "$BUILD/convex-epa.log"
python "$B/warp_deployment.py" "$MJCF" collision "$BUILD/deterministic-256" \
  --worlds 256 --deterministic
python "$B/convex_support_warp.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/self-contact" \
  "$BUILD/deterministic-256/collision.json" "$MJCF" \
  --worlds 256 --deterministic --simplex --epa-affine --epa-face --gjk-direction --self-contact
python "$B/convex_epa_face_replay.py" "$BUILD/deterministic-256/collision.json" \
  "$BUILD/self-contact/generated" "$BUILD/epa-face-compare"
python "$B/reference.py" "$MJCF" collision gpu \
  --worlds 1024 --self-contact --repeatability default
```

For the combined rollout at the same batch size, pass
`--worlds 256 --self-contact --action-seed 157`, the same deployment
report, and `--convex-support-cubins "$BUILD/self-contact/generated"`.
Pass `--graph-directory "$BUILD/graphs"` to save both CUDA graph topologies
and run `python "$B/compare_cuda_graphs.py" "$BUILD/graphs"` to compare them.
The 320-world graphs with the resident substitutions match in launch
geometry, memory-node parameters, conditional structure, and dependencies. Both engines have 332 static kernel nodes and 620
dependency edges in free motion, and 361 kernel nodes and 754 edges in the
collision graph. The comparison normalizes kernel names and memory
addresses. Individual device resource use and the source of the kernel
bodies vary across the substitutions.

### Paired GPU training

Use the pinned MuJoCo Warp environment with PyTorch and RSL-RL 5.0.1
available to the same interpreter. Build the Modelica policy signals
with the CUDA toolchain, then add the resulting cubin to the combined
collision rollout command above.

```sh
python "$B/training_rollout.py" "$RUMOCA" "$MSL_ROOT" "$BUILD/policy-signals"
```

Append `--training-signals "$BUILD/policy-signals/generated/Agibot089PolicySignals.cubin"`
to the replay. The replay first checks the seeded physics rollout. It
then resets the stock and substituted physics graphs and trains each on
the same velocity-tracking task from the ordinary grounded pose with zero
velocity. `--self-contact` selects the preceding physics replay pose.
`Agibot089PolicySignals.mo` supplies
observations, rewards, termination, and bounded motor efforts. The learner
applies 29 motor commands with four physics substeps per policy decision.

Each pair uses the same seed and PPO configuration. The harness warms up
both graphs and alternates which graph runs first. The report includes
rollout and update timing, reward and fall counts, aggregate policy transitions per wall second,
and a bitwise comparison of the trained actor and critic. The candidate
uses the selected Rumoca-generated stages within the Warp physics graph.

## Run locally

Prepare the MSL 4.1.0 source root and a directory with the inputs listed in
[SHA256SUMS](SHA256SUMS). The MuJoCo file and collision meshes are from the
[SONIC 089 deployment](https://github.com/AgibotTech/sonic_for_a3/tree/0311d712e3d6febbafd58dcb8b09417e4b2a3bb1).
The Modelica rig and collider records are upstream-derived assets prepared
with the importers described in the
[AgiBot Modelica documentation](../../../modelica/packs/RumPakStd/Entities/AgibotA3Ultra/README.md).
Keep the upstream licenses with the assets. The gate checks the rig,
collider table, XML and loaded mesh archive before compiling either scene.

```sh
nix develop .#ci-template-cuda --command cargo xtask verify agibot-speed \
  target/msl-fast/rumoca path/to/MSL-4.1.0 path/to/a3-089-assets target/new-agibot-run \
  --python path/to/reference-venv/bin/python --core 12
```

The reference environment contains MuJoCo 4.1.0, MuJoCo Warp 4.1.0 and Warp
1.20.1. Python only runs the reference engines. The Rumoca executable
renders the production CUDA kernel from Solve IR, and the native harness
calls those generated physics functions. Use `--backend cpu` to run
without CUDA. Both scenes must beat the reference for the command to pass.
The report and raw timings are written even if a case fails.

Pass `--baseline previous-run/gate.json` to also reject a slower
Rumoca-to-reference ratio in any checked case. Collect both runs on the same
machine. With `--regression-only` the previous result is the speed limit even
if it is still behind MuJoCo.

## CI

The AgiBot native speed workflow shares the `MICRODUCK_GPU_RUNNER` label.
Set `AGIBOT_BENCHMARK_ASSETS` and `AGIBOT_BENCHMARK_MSL` to the prepared
directories on that runner. Optionally set `AGIBOT_BENCHMARK_CORE` to its
dedicated benchmark core. A manual run requires both backends to beat the
reference. The workflow also runs on main and same-repository pull requests.
Set `AGIBOT_SPEED_BASELINE_REPORT` to a report on the same runner to enforce
that baseline on pushes and pull requests while working toward parity.

The existing [MicroDuck native speed gate](../microduck_gate/README.md)
continues to run its pinned CPU and GPU replays.
