# MicroDuck training benchmark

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
node modelica/packs/assemble-library.mjs target/microduck-library --builtin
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
