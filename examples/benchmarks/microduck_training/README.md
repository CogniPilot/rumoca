# MicroDuck training benchmark

To test a trained flat-walking policy with Rumoca physics, run the
[closed-loop comparison and Lab replay](../../../infra/benchmarks/microduck/README.md).

To resume Pollen's released rough-terrain walking policy at iteration 3750,
follow the [PPO walkthrough](../robot-rl.md#resume-a-microduck-walking-policy).
It pins the trainer that produced the bundle. The broader task survey below
uses a different revision.

The target is a cold Rumoca export in 10 seconds or less, followed by
training at least 10 times faster than MuJoCo Warp to the same held-out
policy score.

The manifest pins Pollen Robotics' trainer and all 34 task IDs at commit
`5cb94acc14fdaeca0e0e2b20e076b18761db0aaf`. This includes flat and rough
walking, walking with recovery, standing up, sitting and standing, picking
from the ground, kicking with either foot, rolling, skating, spinning, and
the registered backlash variants. The Arena's sprint has its own training
recipe in the challenges repository. [Pollen training code](https://github.com/pollen-robotics/microduck_rl/tree/5cb94acc14fdaeca0e0e2b20e076b18761db0aaf) · [Arena training guide](https://huggingface.co/spaces/pollen-robotics/microduck-arena/blob/main/docs/guides/train-a-policy.md)

## Run the MuJoCo Warp reference

Install Python 3.12, `uv`, and a CUDA driver. The first run checks out the
trainer locally and installs the exact dependencies from its lockfile. All
logs and checkpoints stay on the machine.

Use `.#ci-template-cuda` for the Nix CUDA toolchain and invoke the pinned
trainer's Python interpreter by path. The native trainer uses Modelica
and Rust. Python is used to run the reference and the common policy evaluator.

```sh
nix develop .#ci-template-cuda --command /path/to/reference/bin/python \
  examples/benchmarks/microduck_training/run.py target/microduck-smoke \
  --task Mjlab-Velocity-Flat-MicroDuck --environments 8 --iterations 5
```

This smoke run trains flat-ground velocity and head-pose tracking for five
PPO updates. It verifies finite, nonzero policy and value gradients and
checks that both networks' parameters update.

```sh
nix develop .#ci-template-cuda --command target/microduck-training/upstream/.venv/bin/python \
  examples/benchmarks/microduck_training/run.py target/microduck-walk \
  --profile full --task Mjlab-Velocity-Flat-MicroDuck \
  --environments 8 --iterations 5 --record-worlds 8 --record-all-poses
```

The full profile uses 4,096 environments and each task's pinned iteration
count. `--environments` and `--iterations` record explicit overrides in
the run manifest. `--seconds` starts at the first training update and saves
a final checkpoint after the update that reaches the budget. Environment
setup is measured separately. The runner defaults to two CPU cores and one CUDA GPU.
Pass `--device cpu` to run the pinned Mjlab task on MuJoCo Warp's CPU device.
Each task directory contains its config, TensorBoard events, checkpoints,
and training log. `results.json` tracks progress and records failures as the
suite runs. `--no-sync` reuses an installed pinned environment.
Create `pause-after-task` inside the output directory to pause between tasks.
Remove it and rerun with `--resume` to keep completed tasks and continue.

The metrics record the simulation device, package versions, environment setup,
training wall time, rollout time, and PPO update time. Aggregate training
throughput counts completed policy transitions across all environments per
wall second. Wall time includes checkpoint writes. A smoke result or
a fixed-update result measures throughput. The 10× target requires paired
runs evaluated at a common policy score, with the same task, seed, and
environment count.

## Check the generated integration solve in Mjlab

The comparison harness can replace the implicit integration solve alone.
The pinned task still uses Mjlab for PPO and MuJoCo Warp for contacts, inertia
and force assembly, and state advance. The generated kernel uses the checked
tree layout from `PollenImplicitSolve.mo` and accepts the same matrices and
forces as Warp's integration solver. The harness checks that the model's DOF
ancestry matches the emitted layout before capturing the training graph.

```sh
nix develop .#ci-template-cuda --command cargo xtask verify microduck-cuda \
  path/to/rumoca path/to/ModelicaStandardLibrary-4.1.0 \
  target/microduck-implicit --implicit-kernel
nix develop .#ci-template-cuda --command target/microduck-training/upstream/.venv/bin/python \
  examples/benchmarks/microduck_training/implicit_compare.py \
  target/microduck-implicit/pollen-implicit.cubin --worlds 8 --ticks 16
```

Add `--time-solves` to time factorization and substitution on the same
device buffers. Those timings isolate the integration solver.

To run the comparison, repeat the reference training command with the same
seed, worlds, and iteration count, a new output directory, and
`--rumoca-implicit-kernel target/microduck-implicit/pollen-implicit.cubin`.
Run the two cases sequentially on an idle GPU and verify that the environment
and agent hashes in `metrics.json` match. The candidate is recorded as
`rumoca-implicit-mjlab` so these results identify the solver substitution.

## Check the generated Euler and ordering kernels during walking

Use the pinned Mjlab environment with MuJoCo Warp 4.1.0 and a checkpoint
from the flat walking task. Generate the Euler and ordering preambles with
the commands in the [MicroDuck GPU gate](../microduck_gate/README.md).
The evaluator uses the task's usual actions, domain randomization, and
resets, with Euler integration and all Warp determinism flags selected.

```sh
B=examples/benchmarks/agibot_speed
PYTHONPATH="$B${PYTHONPATH:+:$PYTHONPATH}" python \
  examples/benchmarks/microduck_training/verify_walking_step.py \
  "$CHECKPOINT" "$BUILD/walking-parity" --worlds 1024 --steps 192 \
  --contact-order "$BUILD/order/generated/contact_order.cuh" \
  --constraint-primary "$BUILD/order/primary/generated/constraint_order.cuh" \
  --euler "$BUILD/microduck-euler/generated/microduck_euler.cuh" --record-cubins

python "$B/compare_cuda_assembly.py" "$BUILD/walking-parity/result.json" \
  "$BUILD/walking-parity/warp-cache" --graphs "$BUILD/walking-parity" \
  --scene contact --entry-and-calls --entry-prefix _compute_damping_deriv_ \
  --entry-prefix _constraint_primary_ --entry-prefix _contact_ \
  --entry-prefix _euler_damp_qfrc_ --entry-prefix _merge__ --entry-prefix _rank__ \
  --entry-prefix _next_position_ --entry-prefix _next_time_
python "$B/compare_cuda_assembly.py" "$BUILD/walking-parity/result.json" \
  "$BUILD/walking-parity/warp-cache" --graphs "$BUILD/walking-parity" \
  --scene contact --entry-code --entry-prefix _next_velocity_
```

Two separately initialized stock runs can realize different mass and
inertia tensors even with the same seed. The step check runs both CUDA
graphs against the same realized model, restores the device state to the
start of each physics substep, and compares the outputs bitwise. It
advances the walking task from the substituted graph's output. If a
field differs, it repeats the stock graph from that snapshot and
reports any difference in the stock repeat. The task selects the rank
and merge path at 1,500 constraint rows per world. The small gate
fixture selects Warp's eight-row path.

The RTX 3090 run with 1,024 worlds matched 1,806,918,645 values across
768 physics substeps, including 31,285,020 live constraint rows. The
rollout processed 563 episode resets. The captured step graphs matched
294 kernel nodes and 627 dependency edges with twelve substituted
kernel entries. All twelve entries matched machine-code bytes and
CUDA driver resource attributes. Eleven also passed the device-call
comparison. For the velocity update,
`readelf -Wr` showed matching constant relocations for the CUDA
`vprintf` import and its warning string. The device-call checker
reports the register-indirect call to this import as unresolved.
The repeated captures and snapshots are outside the throughput benchmark.

For a PPO comparison on the same workload, start fresh networks and pair
the two environment and learner calls. Copy the realized startup
parameters before either runner resets its environment. Both runners
receive the same RNG state at each call. The comparison checks actions,
observations, rewards, terminations, timeouts, PPO losses, and the actor
and critic state at each update.

```sh
PYTHONPATH="$B${PYTHONPATH:+:$PYTHONPATH}" python \
  examples/benchmarks/microduck_training/verify_walking_training.py \
  "$BUILD/walking-ppo-parity" --worlds 1024 --updates 6 \
  --contact-order "$BUILD/order/generated/contact_order.cuh" \
  --constraint-primary "$BUILD/order/primary/generated/constraint_order.cuh" \
  --euler "$BUILD/microduck-euler/generated/microduck_euler.cuh"
```

The synchronized run matched 147,456 policy transitions and six PPO
updates per engine. Use independent runs to measure throughput. The
paired comparison includes RNG synchronization and reads training
signals from both engines on every policy step.

Pass `--binned-apply-cubin "$BUILD/binned-apply/single/generated/binned_apply_warp.cubin"`
to both walking checks to use the [AgiBot binned publication build](../agibot_speed/README.md#deterministic-scatter-publication).
The same cubin replaced four scalar and six component launches in the
MicroDuck step graph. The graph matched all 294 kernel launch descriptors
and 627 dependency edges. The 1,024-world walking check still matched all
1,806,918,645 values, and the six-update PPO check matched all training
signals and network weights. The two binned publication entry points
have different machine code from Warp.

Two alternating pairs of independent six-update runs used the same
realized model tensors, task and PPO configuration, seed, and batch size.
Median throughput was 7,580.36 transitions/s with the Euler, ordering, and
binned publication replacements and 7,580.50 with stock Warp. Each run
completed 147,456 transitions and had nonzero actor and critic gradients.

With the [standalone Rust scatter deployment](../agibot_speed/README.md#standalone-binned-force-scatter),
the walking and PPO checks also bind generated radix, counter and
reduce-by-key initialization and arithmetic. The 1,024-world step
graph replaced 90 radix launches and 10 binned reductions. It matched
294 kernel descriptors and 627 dependency edges. The 192-step walking
run checked 1,806,918,645 values bitwise, and the PPO comparison
matched six updates and 147,456 policy transitions per engine.
Weight parity was checked in the synchronized run.

Both checks also accept `--binned-reduce-cubin "$BUILD/binned-reduce/deterministic.cubin"`
with the publication cubin. [Reduction build](../agibot_speed/README.md#deterministic-reduce-by-key-arithmetic)
Using the same cubin as AgiBot replaced ten reduce-by-key launches,
five record-index launches, four counter prefix scans, and four each
of counter state construction, prefix scatter, writeback, and replay
validation in the 1,024-world walking step graph. The launch
descriptors, rollout values, and six PPO updates still matched.
Two alternating pairs of independent runs measured 7,642.94
transitions/s with the generated stages and 7,535.58 with stock Warp.
Each run completed 147,456 transitions with the same realized model
tensors, task, and PPO configuration.

## Check a native walking rollout with BAM servos

Build the shared Modelica binned operators once per toolchain. MicroDuck
uses the same deposit, merge and rounding equations as AgiBot. A warp
reduces the 21 squared gradients of one world directly, without sorting
or loading scatter libraries at runtime. Set `CUDA` to the toolkit prefix and
`CCCL_INCLUDE` to the CCCL 3.4.3 include directory containing `cub/`.

```sh
nix develop .#ci-template-cuda --command cargo xtask verify cuda-binned \
  "$RUMOCA" "$MSL_ROOT" "$BUILD/binned" --nvcc "$CUDA/bin/nvcc" \
  --cccl-include "$CCCL_INCLUDE" --cudart-dir "$CUDA/lib"
```

The walking build looks for `binned/generated` beside its output directory.
Pass `--binned DIR` to use a different build.
For the fixed-offset Modelica carry calculation, add `--aligned-bins`
to `cuda-binned` and generate a fresh walking cubin against those
headers. Omit `--replay-walking` for this first run.

Capture the flat walking task with the pinned reference interpreter and an
existing checkpoint. Choose fresh output directories. The default capture
uses seed 17, eight environments, 64 policy decisions and four Euler
substeps per decision. The Python process only records the stock oracle.
Keep both walking checks' fixtures in a local build directory. They include
collision mesh data from Pollen Robotics' separately installed
[MicroDuck models](https://github.com/pollen-robotics/microduck_rl/blob/5cb94acc14fdaeca0e0e2b20e076b18761db0aaf/LICENSE-MODELS.md).

```sh
B=examples/benchmarks/agibot_speed
PYTHONPATH="$B${PYTHONPATH:+:$PYTHONPATH}" nix develop .#ci-template-cuda \
  --command "$REFERENCE_PYTHON" examples/benchmarks/microduck_training/capture_walking_contact.py \
  "$CHECKPOINT" "$BUILD/walking-reference"
nix develop .#ci-template-cuda --command cargo xtask verify microduck-cuda \
  "$RUMOCA" "$MSL_ROOT" "$BUILD/walking-native" \
  --walking-contact "$BUILD/walking-reference" --walking-servo-build "$BUILD/walking-servo"
```

Repeat `--walking-contact DIR` to check several traces against the same
build. Add `--replay-walking` to reuse `walking-contact.cubin` and
`newton/walking-newton.cubin` together in the output directory. The
runner also accepts older single-module builds. If the solver lacks
`MicroDuckNewton`, `MicroDuckGradientNorm` or the
`RmcNewtonFrameBytes` descriptor, rerun without `--replay-walking` in a
fresh output directory. Use a fresh `--walking-servo-build` directory
or reuse the existing servo with `--walking-servo-cubin PATH`. Omitting
both servo options isolates the mechanical model by supplying recorded
torque, friction and damping.

The native walking runner checks every entry in each linked cubin before
loading it, including the servo and policy modules. Both the entry frame
and minimum stack must fit `--cuda-stack-bytes` (default 4,096 bytes
per thread). The `CUDA stack` log identifies the largest entry. Missing
or malformed metadata fails verification.

The solver separately allocates one persistent Newton frame per live
world using the stride published in `RmcNewtonFrameBytes`. The `CUDA frames`
log reports the allocation. For example, the 8,192-world build used
2,088 bytes per world, or 17,104,896 bytes total. All frames must fit
`--cuda-frame-mib` (default 2,048 MiB). If they exceed that budget,
reduce the world count on both sides or increase the pool budget. Worlds
retain their own state across graph stages, so the runner cannot reuse
a smaller pool or fall back to a guessed stride.

The Rust runner uploads the hull topology, controller parameters, delayed
joint targets and randomized model inputs. Only episode starts supply
position, velocity and acceleration warm starts. All other state slots
start as NaNs. The GPU graph carries the integrated state across physics
ticks and the host checks the resulting trace after the final tick.

* `MicroDuckWalkingServo.mo` calls `Rumoca.Actuators.BamServos.evaluateMotor`
  for each joint. Battery sag depends on the previous motor torques.
  The gearbox load removes the 15 dry friction forces from the generalized
  constraints. At each policy boundary Mjlab recomputes forces using the
  previous controls and current pose. A separate graph repeats that solve
  without advancing time. When any world resets, Mjlab applies an extra
  control to the entire batch. The trace supplies a fresh batch of gearbox
  histories at those boundaries.
* `MicroDuckWalkingContact.mo` computes body and joint poses, transforms 73
  geometries, and finds ordered contacts on the two sole meshes. Each
  branch recomputes its shared prefix and only the first publishes it.
* `MicroDuckWalkingNewton.mo` uses the packed mass matrix, generalized forces, dry friction,
  joint limits and pyramidal contact constraints. The Newton line search
  rounds the reciprocal before a fused subtraction. Damped Euler produces
  the next position and velocity.
* The checker compares Float32 words including signed zero, active rows,
  forces and solver iteration counts. It checks contact ordering within
  each world's sole independently of global queue interleaving.

The flat profile specializes the two plane–mesh pairs on the horizontal
floor. The checker rejects active mesh–mesh contacts, external body
wrenches and more than 64 constraints per world. The reference
checkpoint `model_5.pt` (SHA-256
`c3f50051310d52684936ee996e08d0c26c833d974b9e0258b06fd60fa2f3cf7e`)
gave 12,703 matching contacts and 82,688 active rows in 2,048 physics
steps. A second capture with `--worlds 4 --steps 48 --seed 779` gave 4,621
contacts and 30,517 active rows in 768 steps, with a mid-run reset.
Both exercised every contact count from zero to four. The generated
Modelica BAM actuator and contact solver matched the reference bitwise
on both trajectories, including 42,240 motor torques.

For the recorded-target check, the reference supplies the delayed position
targets, randomization schedule and reset events. This excludes observation
generation, policy inference, rewards and PPO updates. The runner retains
intermediate results for every step. Newton scratch is allocated once per
live world. One 32-thread warp owns the line search, constraint updates,
factorization and convergence check for a world. It exits as soon as that
world finishes, leaving its accepted state for force recovery.

The two robots share `NewtonStages`, `NewtonLine` and `NewtonArithmetic`
in the Modelica Warp package. The CUDA adapters live in
`crates/rumoca-exec-cuda/templates/newton`. MicroDuck uses 21 physical
coordinates, 24 columns in the padded constraint Jacobian and 64 row
slots. Its dense Newton matrix uses only the 21 physical coordinates.
Each world has a 256-thread block to assemble constraints. Ballot masks
preserve the order of active joint stops and sole contacts. Each contact
uses one warp to reduce the 24 velocity products in the original order.
Spatial frames use one warp per world. Dynamics uses two warps per world
to evaluate the ordered body forces and packed inertia rows in parallel.
The mass product reads the Modelica layout tables in place, avoiding a
private copy of the gather indices in every thread.
The initial Hessian uses 128 threads per world. The Newton warp copies
its 231 upper entries into shared memory and uses the lower triangle for
factorization scratch. The packed index map is checked at compile time.
Two ballot masks identify changes in quadratic row membership. Each
upper entry visits only the changed rows in ascending order and applies
the signed update from `NewtonArithmetic.hessianDelta`. The full dense
triangle is still required because contacts can couple different limbs.

## Compare one hosted walking PPO update

Use fresh output directories. Set `CUDA` to the toolkit prefix. Build the
shared controller once and let the second command capture the Warp reference
and run the native Rust replay. As in the walking check above, set
`REFERENCE_PYTHON` to the interpreter with the pinned Pollen dependencies.

```sh
nix develop .#ci-template-cuda --command cargo xtask verify cuda-policy-actor \
  "$RUMOCA" "$MSL_ROOT" "$BUILD/policy" --nvcc "$CUDA/bin/nvcc" \
  --cccl-include "$CUDA/include/cccl" --cudart-dir "$CUDA/lib" --check
nix develop .#ci-template-cuda --command cargo xtask verify microduck-cuda \
  "$RUMOCA" "$MSL_ROOT" "$BUILD/hosted-native" --nvcc "$CUDA/bin/nvcc" \
  --walking-contact "$BUILD/hosted-reference" --walking-servo-build "$BUILD/hosted-servo" \
  --walking-policy-build "$BUILD/policy" --walking-reference "$REFERENCE_PYTHON" "$CHECKPOINT" \
  --ppo-epochs 5 --timing-samples 5
```

The example reuses the policy build. To time a build including the hosted
policy, use the [training kernel build options](../robot-rl.md#measure-the-training-kernels).
The checkpoint initializes the reference environment. Both runners start
from the same grounded state after settling with zero actions. The default
seed of 17 preserves the original fixture. Use `--walking-seed` for the
[multi-seed study](../paired-training.md#microduck). This sets the reset
seed and selects shared initial policy parameters and noise.
They share generated Modelica kernels for the observations, linear Gaussian
actor, delayed targets, BAM servos, reward and PPO update. The actor takes
32 features. Fifteen outputs drive motors and the remaining 14 rows in the
shared 29-action layout are zero. Both use the same initial weights and
noise. The task requests 0.25 m/s forward with no turns or lateral motion.

MicroDuck uses the six-decision module in `update/policy_update.cubin`.
The archived walking trace pins that binary by hash. Replay with the
original policy build or use `--walking-reference` to capture a fresh
trace after rebuilding the module.

Each sample runs 24 worlds by default for six decisions, with four Euler ticks per
decision, five intermediate force refreshes and five full-batch PPO epochs.
The flat task uses a 5 ms timestep, pyramidal friction, up to ten Newton
iterations and up to twenty line-search iterations. The replay uses the
reference tolerances. At each intermediate decision boundary, a held
forward pass precedes observation. This pass ends after force recovery and
leaves the tick cursor unchanged. The reference recomputes the frames
after the servo update. Rumoca reuses the same positions, geometry,
contacts and spatial inertias until integration. Both paths recompute
forces and constraint rows using the updated friction and damping.
The first target is the home position. Each subsequent target uses the
previous decision's action. Any episode termination fails this short test.
The checkpoint's full policy and long-run reset behavior are outside its scope.

Timings include graph submission through synchronization for 144 policy
transitions and 576 physics steps per update. Both submit 24 tick graphs
with the policy kernels inside them and a single graph containing all
five PPO epochs. Both synchronize after PPO. Compilation, capture, warmup,
restoring initial state and verification are outside the timer. The native
path checks the deterministic Warp 4.1 (`ALL`) trace bitwise. Optional
`--default-warp-control` additionally times Warp with `NONE`, which can
follow different trajectories. That rate is a throughput control only.

For the largest supported batch, add
`--walking-worlds 8192 --reuse-physics-graphs --default-warp-control`
to the `microduck-cuda` command. The runner accepts 1 through 8,192 worlds
and checks the batch size against the physics and policy traces. Each
sample now contains 49,152 policy transitions and 196,608 physics steps.
Allow about 3.3 GiB for the verification trace. The native checker reads
the Jacobian and constraint rows in windows of up to 4,096 samples.

Changing `--walking-worlds` reuses the Rust executable. Supply a trace for
the new batch or generate one with `--walking-reference`. Add
`--estimate-time` for a calibrated prediction before the timed samples.
See the [timing checks](../gpu_execution_time/README.md) for the PPO
block width sweep.

The ordinary Warp capture keeps 13 distinct tick graphs and five forward
passes. Their deterministic workspaces can exhaust a 24 GiB GPU.
`--reuse-physics-graphs` uses MJLab's existing step and forward graphs and
captures the policy work separately. Warp then submits 60 graphs, including
one PPO update. Switching to default reductions recaptures the physics
graphs. The native runner reads the recorded submission count and splits
its graphs at refresh, servo and integration boundaries to match the
reference. Recordings without the count retain the old 25 submissions.
Both perform the same
24 physics steps, five force refreshes, six decisions and five PPO epochs.
Graph submission time is included.

For a separate launch audit, run the paired test with `--timing-samples 1`
under `nsys profile --cuda-graph-trace=node --trace=cuda`. Export the trace
to SQLite and run `sqlite3 -readonly trace.sqlite < crates/rumoca-exec-cuda/examples/common/hosted_launch_audit.sql`.
The original 24-world fixture has 25 graph submissions, 217 line searches
and five Adam updates per arm. With `--reuse-physics-graphs`, expect 60
submissions on each engine, with zero phase errors and zero
off-device copies on both sides. The audit selects the last timed interval
per process. Omit `--default-warp-control` when auditing deterministic
Warp. Collect throughput without the profiler.

### Check both acquisition orders

Follow the [paired protocol](../robot-comparisons.md) with
`--compare-nondeterministic --default-warp-control --timing-samples 5`.
Use a new `--walking-contact` directory for the second run and pass
`--walking-native-first` with the first directory. The Rust driver
replays the first trace without its timing data, then runs Warp again.
It restores the grounded joint position, velocity, warm start and servo
history after settling. A seed alone can produce a different start. The
fresh deterministic trace must match all non-timing files in the first
trace before a reverse-order ratio is accepted. Preserve both logs and
pass them to `cargo xtask verify training-samples` with `--matched` and
`--reverse-log`. The short linear-policy benchmark measures the simulator
inside a common training loop. Compare the released learner separately.

Use the same `--map-target` in both orders. The two reduction modes
can have different launch widths for `hosted_policy_gradient`. The
comparison runs the same compiled learner with the same width on both
engines within each mode. The sample verifier rejects differences in
launch width between engines or orders. The study verifier also rejects
a change of width across seeds for a given world count.

For a study, put each pair of `warp-first.log` and `rumoca-first.log`
in `$root/<seed>/<worlds>/`. List the seed and world count on each
line of `$root/plan.tsv`. Include at least four distinct seeds and
repeat the same seeds for each grid size. These commands aggregate the
two comparisons separately.

```bash
cargo xtask verify training-study microduck "$root" --sample-report "$root/samples.tsv"
cargo xtask verify training-study microduck "$root" --deterministic
```

The default compares nondeterministic reductions with Warp NONE.
`--deterministic` compares against Warp ALL and requires both
deterministic timing series. Each row includes both order-specific
ratios and a paired bootstrap interval over seeds. The live trajectory
report applies only to the nondeterministic captures.

## Watch a run

Open TensorBoard for live reward, loss, and throughput charts.

```sh
target/microduck-training/upstream/.venv/bin/python -m tensorboard.main \
  --logdir target/microduck-walk --host 127.0.0.1 --port 6006
```

The checkpoint viewer uses the CPU and can switch to newer snapshots from
the same run as they are saved.

```sh
target/microduck-training/upstream/.venv/bin/python \
  examples/benchmarks/microduck_training/view.py \
  Mjlab-Velocity-Flat-MicroDuck \
  target/microduck-walk/Mjlab-Velocity-Flat-MicroDuck/model_0.pt
```

Pass `--record-worlds 8` to save position, velocity, action, reward, and reset
data for eight environments at every rollout step. Add `--record-all-poses`
to save all environments' positions every fourth control step. The archive
includes the scene, PPO updates, elapsed training time, and aggregate step
counts. The live view reads those positions on the CPU.

```sh
target/microduck-training/upstream/.venv/bin/python \
  examples/benchmarks/microduck_training/live_rollouts.py \
  target/microduck-walk/Mjlab-Velocity-Flat-MicroDuck/rollout
```

Open [the live view](http://127.0.0.1:8081/). Add `--replay` to play the
archive in order. Use `--preview-rollout PATH` with a previous archive of
the same scene and world count to load the browser before starting a new run.
To capture the website at real wall-clock speed, run the
recorder with Chromium, Xvfb, and FFmpeg installed. Stop it with `Ctrl+C` to finalize
the movie. The frame journal and rollout index carry Unix timestamps for
aligning playback with training metrics.

```sh
target/microduck-training/upstream/.venv/bin/python \
  examples/benchmarks/microduck_training/record_website.py \
  http://127.0.0.1:8081/ target/microduck-training.mkv
```

Rebuild an eight-camera MP4 from the recorded poses on a machine with an EGL
driver and FFmpeg. The MP4 overlays the original training times.

```sh
target/microduck-training/upstream/.venv/bin/python \
  examples/benchmarks/microduck_training/render_rollouts.py \
  target/microduck-walk/Mjlab-Velocity-Flat-MicroDuck/rollout target/microduck-walk.mp4
```

The standalone [Three.js replay](http://127.0.0.1:8090/) shows all recorded
ducks and the cumulative environment steps per second. Choose **Full Pollen
mesh** to inspect one duck with the original mesh and materials. Install the
web package's dependencies for the local Three.js bundle. Pass `--compare`
with a second rollout directory to show both runs with the same camera and
scene. The labels come from each archive.

```sh
target/microduck-training/upstream/.venv/bin/python \
  examples/benchmarks/microduck_training/three_replay.py \
  target/microduck-walk/Mjlab-Velocity-Flat-MicroDuck/rollout
```

## Profile the rollout

Use a short run with `--profile-rollout` to add host and CUDA stream timing
to `metrics.json` and label the same scopes for Nsight Systems. Run a separate
unprofiled, unrecorded benchmark for throughput. For instruction, local-memory,
and occupancy measurements of the generated flight kernel, run the flight
benchmark with `--profile-only` under Nsight Compute.

## Score the checkpoints

Use the pinned trainer's Python environment for evaluation. By default the
evaluator runs three held-out seeds, each with 64 worlds and 1,000 control
steps. The flat walking test commands 0.25 m/s forward and zero lateral and
yaw velocity, with seeded nonzero head-pose commands. It scores the fraction
of scheduled frames before the first termination that track linear velocity
within 0.10 m/s, yaw rate within 0.50 rad/s, and all four head angles within
0.15 rad. It also reports the velocity and head tracking fractions, survival,
RMSE and accumulated reward. Other tasks use mean accumulated task reward.
The evaluator accepts the reference `.pt` checkpoints and ONNX policies that
match the task's observation and action widths. It scores the last checkpoint
by default.
Use `--all-checkpoints` on both runs to find when each first reached the
target score.

```sh
target/microduck-training/upstream/.venv/bin/python \
  examples/benchmarks/microduck_training/evaluate.py \
  target/microduck-walk/Mjlab-Velocity-Flat-MicroDuck --all-checkpoints
```

Use `compare.py WARP_TASK RUMOCA_TASK EXPORT_JSON --score THRESHOLD` after
evaluating both runs. It checks the evaluation protocol, GPU, seed, and
environment count. The candidate training record identifies its
`export.json` by SHA-256 in `cold_export_sha256`. A task qualifies only when
both policies reach the score and the cold export and training speedup meet
the manifest targets.

## Measure cold export

Assemble the built-in content once from the repository root. The commands
below use that directory as the Modelica source root.

```sh
node infra/modelica_models/assemble-library.mjs target/microduck-library --builtin
```

```sh
python3 examples/benchmarks/microduck_training/cold_export.py \
  path/to/MicroDuck.mo target/microduck-cold-export \
  --model MicroDuck --compiler path/to/rumoca --source-root target/microduck-library
```

The export runs with an empty compiler cache. `export.json` records the
elapsed time, compiler and model identity, and whether the export met the
10-second target. The export timer stops at generated sources. Report
device assembly and runtime initialization separately.

## Check the pinned rig in flight

Use a recorded scene to extract its inertias, joint frames, and armatures.
The flight probe applies prescribed joint forces and disables actuator and
constraint forces. It compares 24 generated CUDA steps with CPU MuJoCo and
times them against MuJoCo Warp in a CUDA graph. The first command can take
`--packed` to exercise the articulated-tree inertia solve.

```sh
bench=examples/benchmarks/microduck_training
py=target/microduck-training/upstream/.venv/bin/python
rollout=target/microduck-walk/Mjlab-Velocity-Flat-MicroDuck/rollout
"$py" "$bench/prepare_walk_probe.py" "$rollout" target/walk-flight --dynamic
"$py" "$bench/cold_export.py" target/walk-flight/PollenWalkInertiaProbe.mo \
  target/walk-flight-cuda --model PollenWalkInertiaProbe \
  --source-root target/microduck-library --source-root path/to/ModelicaStandardLibrary-4.1.0
nvcc -arch="${CUDA_ARCH:-sm_86}" -cubin target/walk-flight-cuda/generated/PollenWalkInertiaProbe_ode.cu \
  -o target/walk-flight-cuda/probe.cubin
"$py" "$bench/bench_flight.py" target/walk-flight-cuda "$rollout/scene.mjb" \
  --reference target/walk-flight/mujoco.json
```

For packed Float32, use `--direct-packed` and pass a copy of the built-in CUDA
target directory to `cold_export.py --target`. In its `target.toml`, set
`call_precision = "f32"` and `cuda_packed_calls = true` at the top level,
set the tensor `dtypes` to `["f32"]`, and append the specialization from
`examples/benchmarks/microduck_gate/gpu_profile.toml`. This uses the same
CUDA templates as the default target.

For a dynamics comparison, generate separate probes with `--dynamics local-frame`,
`--dynamics articulated-body`, and `--dynamics warp`. These use the same rig,
starting state, forces, and position integration. The Warp-style probe uses
Warp's rigid-body equations and Cholesky operation order with portable square
root. The articulated-body probe computes free acceleration from the rigid
tree and the actuator efforts. The CPU comparison uses the same FMI 3 C interface
for each model. Export each probe with `--target fmi3`, then run:

```sh
"$py" "$bench/bench_flight_fmi.py" \
  target/walk-flight-fmi/generated/PollenWalkInertiaProbe \
  "$rollout/scene.mjb" target/walk-flight/mujoco.json target/walk-flight-cpu
```

## Run the native flat walker

From the repository root, run the Modelica training model with a local
Modelica Standard Library on the source path.

```sh
rumoca sim examples/benchmarks/microduck_training/NativeWalker.mo \
  --model NativeWalker.Train --source-root target/microduck-library --source-root /path/to/MSL \
  --t-end 0 --output microduck-training.csv
```

`NativeWalker.Train` calls `Rumoca.ReinforcementLearning.PPO.train`
with MicroDuck's reset and step functions. Each tick advances four
5 ms articulated physics steps with sole contacts and a one-tick actuator
delay. The library runs PPO and writes policy weights, per-update reward and
loss, the number of transitions, and how far both network heads moved.

The native benchmark launcher accepts batch sizes, measures wall time, and
exports a trained policy. From the repository root, run:

~~~sh
nix develop --command cargo build --release --locked \
  --manifest-path examples/benchmarks/microduck_training/Cargo.toml \
  --target-dir target/microduck-training-tool
nix develop --command target/microduck-training-tool/release/native-walker \
  target/release/rumoca /path/to/MSL target/native-walker-smoke
~~~

Optional positional arguments after the output directory are worlds,
rollout steps, PPO updates, epochs and seed. Their defaults are
`2 8 2 2 42`. Use a fresh output directory. The launcher records compile
and training wall time together in `run.json`.

| Artifact | Use |
| --- | --- |
| `policy.onnx` | Deterministic float32 actor with a variable batch size. Load it with an ONNX runtime and pass `observation` with shape `[batch, 54]` to read `action` with shape `[batch, 15]`. |
| `policy.json` | Observation and action order, normalization, control period and actuator delay. |
| `NativeWalkerPolicy.mo` | Importable Modelica package. Call `NativeWalkerPolicy.evaluate` for the mean action and value. |
| `run.json` | Run settings, timing, transition and failure counts, and per-update rewards and losses. |
| `training.csv` | Raw Rumoca outputs used to produce the other artifacts. |

The native launcher uses Rumoca for training. The executable serializes the
frozen actor to ONNX with Prost. The exported policy carries inference weights.

### Profile the generated CUDA rollout

Run these commands sequentially on the same GPU with the same compiler.
Set `NVCC` to your CUDA compiler if it is outside `PATH`.

```sh
bench=examples/benchmarks/microduck_training
bash "$bench/profile_device_rollout.sh" target/release/rumoca /path/to/MSL target/walker-f64 f64
bash "$bench/profile_device_rollout.sh" target/release/rumoca /path/to/MSL target/walker-f32 f32
```

Both runs compile the same clocked Modelica environment through Solve IR
and replay 24 control ticks in 1,024 worlds with fixed actions. The
Binary32 target setting applies to typed physics calls. `export.log` and
`ptxas.log` report source export and device compilation time.
`replay.tsv` reports microseconds per batched control tick in each trial.
`trace.f32` contains the resulting positions and velocities for comparison.

On an RTX 3090, the median control tick fell from 68.8 ms to 33.8 ms
with Binary32 typed calls. The largest coordinate difference was
`1.2e-7` for positions and `2.1e-6` for velocities over the replay.

The native CPU trainer exercises a reduced flat-ground task and a small
shared actor/critic network. Its results measure this task. The Pollen
walking task also includes curriculum, domain randomization, a different
observation and reward layout, and its larger policy. The paired training
speed gate requires that task and held-out policy evaluation on both paths.

Run the native checks for generalized advantage estimation, PPO clipping,
and Adam with the Rumoca executable:

```sh
rumoca sim target/microduck-library/Rumoca/package.mo --source-root target/microduck-library --source-root /path/to/MSL \
  --model RumPakStd.Tests.ReinforcementLearningTests.Smoke \
  --t-end 0.01 --dt 0.01 -o target/microduck-ppo-smoke.csv

rumoca sim target/microduck-library/Rumoca/package.mo --source-root target/microduck-library --source-root /path/to/MSL \
  --model RumPakStd.Tests.ReinforcementLearningTests.LossSlope \
  --solver rk-like --t-end 0.01 --dt 0.01 \
  --inspect objective-gradient --terminal integratedLoss \
  --grad-mode adjoint --wrt logProbability --format json
```
