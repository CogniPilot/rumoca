# MicroDuck PPO training and closed-loop checks

The throughput test follows [Pollen's flat walking quick start](https://github.com/pollen-robotics/microduck_rl/tree/5cb94acc14fdaeca0e0e2b20e076b18761db0aaf#quick-start).
Use the 15-motor `Mjlab-Velocity-Flat-MicroDuck` task on both sides.
The [deployed VelStand controller](https://github.com/pollen-robotics/microduck_rl/blob/5cb94acc14fdaeca0e0e2b20e076b18761db0aaf/docs/velstand_policy.md)
has a separate training history with behavior cloning, rough terrain, backlash
and multiple checkpoints. This benchmark measures flat PPO from scratch.
It cannot establish the time needed to reproduce VelStand. The original
[walking teacher](https://huggingface.co/pollen-robotics/microduck-training/blob/f6514b130383bca68e1ff456e398e0915849364f/bundles/velocity2/441tzs6d_3750/bundle.json)
also has a distinct 14-action rough-terrain environment. See the
[checkpoint replay walkthrough](../../../examples/benchmarks/robot-rl.md)
for that version. The following checks cover training the original teacher.

## Velocity2 walking teacher

Use the [reference checkout, locked environment and release bundle](../../../examples/benchmarks/rl-reference-setup.md).
Run the commands from the repository root with the original MuJoCo Warp
3.8.1 environment. Keep the optional 4.1 overlay off `PYTHONPATH`.
Set `RUMOCA`, `MSL_ROOT` and `CUDA` as described below. Select the installed
GPU architecture. Each invocation needs a fresh output directory.

Both arms use a storage correction before MJLab builds its graphs.
In the pinned environment, MJLab expands randomized bodies at startup
but leaves a single actuator acceleration row and one mean inertia value.
Warp 3.8.1's reset kernels in `mujoco_warp/_src/io.py`
index actuator results by world and wrap the inertia index. The teacher
setup expands those fields and the derived camera and light frames to
one row per world. This changes allocation on both backends. Rewards,
randomization, policy inputs and update budgets follow the release.
The report requires `reset_storage=per-world-reset-v1` for every arm and
evaluation. Retire measurements and fixtures that predate this correction.

### Compare the learners

Both runs here use Pollen's complete Warp simulator, with 14 actions, 61
actor inputs and 76 critic inputs. The second run replaces the PPO learner
with the Rumoca CUDA implementation. The release checkpoint verifies the
recipe. Both policies start from fresh weights.

```sh
BUILD=${BUILD:-"$PWD/target/duck-teacher"}
ARCH=${ARCH:-sm_86}
mkdir -p "$BUILD"
cargo build --locked -p rumoca-exec-cuda --example pollen_training
LIB="${CARGO_TARGET_DIR:-target}/debug/examples/libpollen_training.so"
cargo xtask verify cuda-mjlab-policy "$RUMOCA" "$BUILD/learner" \
  --nvcc "$CUDA/bin/nvcc" --arch "$ARCH" --curand-include "$POLLEN_SITE/nvidia/curand/include" \
  --rsl-5-0-1 61 76 14
cargo xtask verify microduck-teacher "$POLLEN" "$BUNDLE" "$BUILD/stock" \
  --python "$POLLEN_PYTHON" --through 5
cargo xtask verify microduck-teacher "$POLLEN" "$BUNDLE" "$BUILD/shared" \
  --python "$POLLEN_PYTHON" --through 5 \
  --rumoca-ppo "$BUILD/learner" "$LIB" "$POLLEN_BLAS/libcublasLt.so.12"
"$POLLEN_PYTHON" infra/benchmarks/microduck/teacher_report.py "$BUILD/shared" "$BUILD/stock"
```

`--through 5` selects six updates, each with 4,096 worlds and 24 control
decisions per world. Omit the flag to train through checkpoint 3,750
(3,751 updates) under the original 10,000-iteration schedule. The report
checks the recipe, initial observation and network hashes, and counters.
It rejects pose recording and capture. Overall throughput includes the
first update. Warm timings use the learner and collection intervals
reported by each runner after that first update. They include host work
and are diagnostic. Different random draws can change later trajectories.
Measure walking separately before comparing time to a trained policy.

### Replay a reference update

Use a small batch to capture the same samples and minibatch order.

```sh
cargo xtask verify microduck-teacher "$POLLEN" "$BUNDLE" "$BUILD/audit" \
  --python "$POLLEN_PYTHON" --worlds 16 --through 0 --capture
RUMOCA_POLICY_CAPTURE="$BUILD/audit/capture" RUMOCA_POLICY_BUILD="$BUILD/learner" \
  RUMOCA_POLICY_CUBLAS_LT="$POLLEN_BLAS/libcublasLt.so.12" \
  cargo test --locked -p rumoca-exec-cuda --example pollen_training \
  resident_first_update -- --ignored --nocapture
```

### Check the native physics stages

The stage checks replay recorded inputs for each isolated kernel group
and then run the full chain, including Rumoca's contact solve. Use 20
consecutive 5 ms ticks so the fixture includes touchdown. The rollout
starts from frame zero, keeps the native state and solver warm start,
and reads only the externally applied controls and forces thereafter.
Both checks report discrepancies at the default relative L2 tolerance
of 1e-6. Verify the contact counts in `capture.json` before interpreting
the results.

```sh
STAGES=kinematics,forces,inertia,broadphase,box-mesh,heightfield,constraint,newton,sensors,integration
cargo build --locked -p rumoca-exec-cuda --example backlash_kinematics
cargo xtask verify microduck-cuda "$RUMOCA" "$MSL_ROOT" "$BUILD/stages" \
  --nvcc "$CUDA/bin/nvcc" --cuda-arch "$ARCH" --backlash "$STAGES" --build-jobs 2 \
  --convex-local-bytes 98304
PROBE=examples/benchmarks/microduck_training/backlash_probe.py
POLLEN_SRC="$POLLEN/src" PYTHONPATH="$POLLEN/src:$PWD/examples/benchmarks/microduck_training" \
  "$POLLEN_PYTHON" "$PROBE" capture --bundle "$BUNDLE" --worlds 4 --frames 20 \
  --mode step --out "$BUILD/fixture"
"$POLLEN_PYTHON" "$PROBE" check --fixture "$BUILD/fixture" --stages "$STAGES" \
  --library "${CARGO_TARGET_DIR:-target}/debug/examples/libbacklash_kinematics.so" \
  --build "$BUILD/stages" --out "$BUILD/stage-check.json"
"$POLLEN_PYTHON" "$PROBE" rollout --fixture "$BUILD/fixture" \
  --library "${CARGO_TARGET_DIR:-target}/debug/examples/libbacklash_kinematics.so" \
  --build "$BUILD/stages" --out "$BUILD/rollout-check.json"
```

### Check Warp against itself

Capture additional trajectories in separate processes on the same GPU.
The comparison requires identical recorded model tensors, initial state,
commands and applied forces. It checks that each subsequent input state
comes from the preceding step. It reports per-tick differences and contact
IDs without changing the native replay tolerance or qualifying a timing.

```sh
for i in 1 2 3; do
  POLLEN_SRC="$POLLEN/src" PYTHONPATH="$POLLEN/src:$PWD/examples/benchmarks/microduck_training" \
    "$POLLEN_PYTHON" "$PROBE" capture --bundle "$BUNDLE" --worlds 4 --frames 20 \
    --mode step --out "$BUILD/repeat-$i"
done
"$POLLEN_PYTHON" examples/benchmarks/microduck_training/backlash_drift.py \
  "$BUILD/fixture" "$BUILD/repeat-1" "$BUILD/repeat-2" "$BUILD/repeat-3" \
  --out "$BUILD/repeatability.json"
```

### Verify the rest-pose weights

The optional `--reset-weights` mode recomputes body and joint inverse
weights and actuator responses after randomization. A world has one
matrix factor, 34 unit-force columns and six point Jacobian columns for
each of its 15 moving bodies. Unit gear lets the 14 actuators reuse
matching joint columns. The original MJLab task still sets the randomized
values. Warp updates the subtree masses, camera and light data, transmission
and mean inertia. Run this check with the current fixture before timing.

```sh
"$POLLEN_PYTHON" examples/benchmarks/microduck_training/backlash_weights.py \
  --fixture "$BUILD/fixture" --build "$BUILD/stages" \
  --library "${CARGO_TARGET_DIR:-target}/debug/examples/libbacklash_kinematics.so" \
  --out "$BUILD/weights.json"
```

The report compares every world at its rest pose to the corresponding
Warp output, with a maximum relative L2 error of 1e-6 per field per
world. The training flag is independent of contact reuse. Leave it off
when reproducing the original solver schedule.

### Measure compilation of the ten physics stages

Time the Modelica compiler and NVIDIA assembly separately. Give each
invocation a new output directory. Queue the two longest builds first.
The build order has no effect on the order of the physics steps.

```sh
BUILD_STAGES=box-mesh,heightfield,kinematics,forces,inertia,broadphase,constraint,newton,sensors,integration
cargo xtask verify microduck-cuda "$RUMOCA" "$MSL_ROOT" "$BUILD/source-only" \
  --backlash "$BUILD_STAGES" --build-jobs 3 --convex-local-bytes 98304 --compile-only
cargo xtask verify microduck-cuda "$RUMOCA" "$MSL_ROOT" "$BUILD/assembled" \
  --backlash "$BUILD_STAGES" --build-jobs 3 --convex-local-bytes 98304 --compile-only \
  --assemble --nvcc "$CUDA/bin/nvcc" --cuda-arch "$ARCH"
```

The first command generates the CUDA sources without invoking NVCC. The
second generates the sources again and builds the GPU binaries. Use the
final wall time for each command because the stage times overlap. Both
measurements exclude building the Rust tools and the policy learner.
The default stage build without either flag still produces GPU binaries.

For repeated builds on a trusted machine, pass an absolute
`--build-cache "$BUILD/compiler-cache"` to `verify microduck-cuda`.
Keep the cache location fixed and give each new build a fresh output
directory. Record the hit counts separately from cold compilation.

For policy edits, populate that cache once from an assembled physics
build. Then use the following pair with a fresh `RUN` directory each
time. This checks all physics inputs for reuse and compiles the learner
from scratch. It requires the same cuRAND headers as the learner check.

```sh
RUN=$(mktemp -d "$BUILD/iteration.XXXXXXXX")
cargo xtask verify microduck-cuda "$RUMOCA" "$MSL_ROOT" "$RUN/stages" \
  --backlash "$BUILD_STAGES" --build-jobs 3 --convex-local-bytes 98304 \
  --nvcc "$CUDA/bin/nvcc" --cuda-arch "$ARCH" --build-cache "$BUILD/compiler-cache"
cargo xtask verify cuda-mjlab-policy "$RUMOCA" "$RUN/learner" \
  --nvcc "$CUDA/bin/nvcc" --arch "$ARCH" --curand-include "$POLLEN_SITE/nvidia/curand/include" \
  --rsl-5-0-1 61 76 14
```

### Profile the rough-terrain collision graph

The optional `--convex-local-bytes` compiler setting moves arrays into
per-thread CUDA storage. The 98,304-byte setting used about 8.3 GiB more
device memory after binding and warming the isolated contact graph than
before binding on the test 3090. Omit it for a smaller external frame pool.
The default worker count uses the compiled frame stride and device occupancy.
Repeat the contact checks whenever changing the launch or compiler settings.

This diagnostic repeats the same four poses at a fixed contact density.
It times a warmed CUDA graph, including queue initialization and broadphase.
The final candidate list and contact witnesses must match the scaled
reference exactly. Use a captured tick with contacts. To reproduce the
previous four-block configuration, append `--threads 32 --workers 128`.
Every result needs a new output file. These times exclude integration
and policy updates.

```sh
"$POLLEN_PYTHON" examples/benchmarks/microduck_training/backlash_profile.py \
  --fixture "$BUILD/fixture" --tick 11 --copies 512 --repeats 7 \
  --library "${CARGO_TARGET_DIR:-target}/debug/examples/libbacklash_kinematics.so" \
  --build "$BUILD/stages" --out "$BUILD/collision.json"
```

### Train the rough-terrain teacher with Rumoca physics and PPO

This experimental path uses Pollen's original MJLab task for initialization,
motor commands, observations, rewards, curriculum and resets. Rumoca runs
the four dynamics ticks, one forward refresh per decision and the PPO
learner. The live graphs borrow the task's device arrays. Incomplete
physics deployments are rejected. MJLab still calls Warp for setup, reset
randomization (including derived inertia constants) and terrain sensing.
Use the same `--through` and `--worlds`
for both engines. A first diagnostic can use `--worlds 16 --through 0`.
Reporting requires at least two updates.

Use `--paired` for both training runs and a shared evaluation in one
command. The diagnostic below uses 100 updates per engine, or 9,830,400
control decisions per engine. To run through the published checkpoint,
use `--through 3750` and a fresh output directory. Each run starts from
fresh weights. The original 10,000-update learning schedule stays in effect.

```sh
cargo xtask verify microduck-teacher "$POLLEN" "$BUNDLE" "$BUILD/comparison" \
  --python "$POLLEN_PYTHON" --worlds 4096 --through 99 --paired \
  --rumoca-ppo "$BUILD/learner" "$LIB" "$POLLEN_BLAS/libcublasLt.so.12" \
  --rumoca-physics "$BUILD/stages" --reuse-contacts
cat "$BUILD/comparison/report.json"
```

The paired command enables contact reuse in the native arm. To run the
control, remove `--reuse-contacts`. The plant compares every bit of each moving geometry's
position and orientation with the pose used for its last collision pass.
It checks both during integration and during the post-decision refresh.
An exact match lets it reuse the contact witnesses. A single changed
bit takes the normal path. This requires static terrain and
collision shapes for the life of the plant. The constraint Jacobian,
forces, solver and sensors are recomputed. Inspect the recorded hit count
alongside integration and refresh counts. Keep this switch fixed across
repetitions and use a clean output directory for each run.

For the accelerated randomization path, first run the rest-weight
check above and add `--reset-weights` to both paired invocations.
The bridge reads the Newton block width from the new solver binary.
Earlier binaries without that field retain their 128-thread launch.
The paired command records SHA-256 hashes of both native networks,
the other learner kernels, all ten dynamics modules, the bridge and
cuBLASLt in `deployment.json`. It checks them again before reporting.

The command runs Pollen with Warp first by default. Repeat with `--native-first`
and a fresh output directory to reverse the training order. Keep the
deployment, worlds and training budget fixed across both pairs. The
report derives `training_order` from the sampling timestamps and rejects
overlapping pairs. After both training runs it evaluates both policies
on 128 Warp worlds for five simulated seconds. It keeps the two training
directories and two score directories. Check `gpu.uuid` at the top level
and the `gpu.tsv` samples in each directory for device load and competing
processes. The report's `device_samples` section includes scene setup and
shutdown. Its peak is sampled memory across the whole device, including
other processes. The throughput timer starts after
scene setup. This is one paired diagnostic on a single seed. For separate
runs, use the stock command above and the following native command.

```sh
cargo xtask verify microduck-teacher "$POLLEN" "$BUNDLE" "$BUILD/native" \
  --python "$POLLEN_PYTHON" --through 5 \
  --rumoca-ppo "$BUILD/learner" "$LIB" "$POLLEN_BLAS/libcublasLt.so.12" \
  --rumoca-physics "$BUILD/stages"
"$POLLEN_PYTHON" infra/benchmarks/microduck/teacher_report.py "$BUILD/native" "$BUILD/stock"
```

### Score the policies from the two training runs

Use the same held-out simulator and commands for both actors. Match
`LAST` to the zero-based `--through` used for training. The report checks
both checkpoint hashes and the initial observations and commands. These
evaluations run separately from training and add no time to its throughput
measurement. Report survival and foot transfers alongside speed error.
An early fall can shorten the time over which error is measured.

```sh
LAST=5
for arm in native stock
do
  cargo xtask verify microduck-teacher "$POLLEN" "$BUNDLE" "$BUILD/score-$arm" \
    --python "$POLLEN_PYTHON" --worlds 128 --evaluation-steps 250 \
    --evaluate "$BUILD/$arm/model_$LAST.pt"
done
"$POLLEN_PYTHON" infra/benchmarks/microduck/teacher_report.py \
  "$BUILD/native" "$BUILD/stock" --scores "$BUILD/score-native" "$BUILD/score-stock"
```

### Compare a frozen Velocity2 teacher on both plants

Both evaluators keep the release terrain (seed 42), reset with seed 43,
and run the same deterministic RSL-RL actor. This test leaves the learner disabled. The
report checks the checkpoint, initial observations, command and action
hashes. Replace the release checkpoint with a locally trained `model_N.pt`
to test transfer of that policy. Keep the same checkpoint on both sides.

```sh
POLICY="$BUNDLE/model_3750.pt"
cargo xtask verify microduck-teacher "$POLLEN" "$BUNDLE" "$BUILD/frozen-stock" \
  --python "$POLLEN_PYTHON" --worlds 128 --evaluation-steps 128 --evaluate "$POLICY"
cargo xtask verify microduck-teacher "$POLLEN" "$BUNDLE" "$BUILD/frozen-native" \
  --python "$POLLEN_PYTHON" --worlds 128 --evaluation-steps 128 --evaluate "$POLICY" \
  --evaluation-plant "$LIB" "$BUILD/stages"
"$POLLEN_PYTHON" infra/benchmarks/microduck/teacher_report.py --frozen \
  "$BUILD/frozen-native" "$BUILD/frozen-stock"
```

Measurements stop at the first reset of each world. A transfer requires
single support to move to the opposite foot. Repeated contacts with the
same foot do not count. Along-command speed projects body-frame velocity
onto the requested direction when the command magnitude is at least
0.1 m/s. Read it alongside survival, transfers and velocity error.
Velocity2 includes standing and turn-in-place commands.

For a five-second straight walking check use `--evaluation-steps 250`
and add `--straight-walk` to both frozen commands, with fresh output
directories. This issues a continuous body-frame 0.25 m/s forward
command with zero lateral speed, yaw rate and head and body offsets.
The original terrain, sensing and randomization remain active. The
evaluator checks the actor's initial command and all velocity requests.
Training and paired random-command scoring keep the release sampler.
Both `--frozen` and `--scores` reject mixed command profiles. To compare
the policies learned in a pair, evaluate each on Warp with the same
command profile. Pass both evaluation directories to `--scores`.

A frozen evaluation normally restores the checkpoint's curriculum.
Velocity2 changes the command distribution, randomization and action
penalty after 12,000 decisions per world. For a comparison across
training budgets, supply the same `--curriculum-step` to every frozen
run. For example, `--curriculum-step 6024` starts the evaluation at the
stage reached after 251 updates of 24 decisions. The counter advances
normally during evaluation. Check the recorded `checkpoint_step`,
`curriculum_step` and initial command and observation hashes. This
option cannot alter training. Compare the frozen scores separately
when the training budgets differ.

## Flat task frozen policy protocol

Run one frozen [Pollen flat-walking policy](https://github.com/pollen-robotics/microduck_rl/tree/5cb94acc14fdaeca0e0e2b20e076b18761db0aaf)
twice. In the first run, Rumoca compiles the Modelica equations for the
floating base, 15 joints, ground contacts, self-contact and Newton solve to
CUDA. In the second, MuJoCo Warp 3.8.1 advances the same system. Each engine
feeds its own evolving state and reaction forces back to the controller.
Only the first action has to match.

Pollen supplies the initial scene, the PyTorch PPO actor and observation
processing, and the BAM motor model in both runs. The commands stay fixed.
Observation noise and delays remain active. There are no interval pushes,
resets or optimizer updates. This diagnostic uses host transfers on every
physics tick. Use it to evaluate transfer and stability, not training speed.

## Run from the repository root

Use the [reference setup](../../../examples/benchmarks/microduck_training/README.md#run-the-mujoco-warp-reference)
and its Python 3.12 environment. The tested lock uses mjlab 1.3.0,
rsl-rl-lib 5.0.1, MuJoCo 3.10.0, warp-lang 1.12.0 and mujoco-warp 3.8.1.
For frozen policy evaluation, set `CHECKPOINT` to a trusted `Mjlab-Velocity-Flat-MicroDuck` checkpoint.
To train a new one at the tested scale, use `run.py` with
`--profile full --task Mjlab-Velocity-Flat-MicroDuck --environments 6144 --iterations 300`.
The last checkpoint is `model_299.pt`. New training runs may produce different weights.

Enter `nix develop .#ci-template-cuda`. Set `RUMOCA` to the compiler binary,
`MSL_ROOT` to the Modelica Standard Library 4.1.0 directory, `CUDA` to the
toolkit prefix, and `CCCL_INCLUDE` to the CCCL 3.4.3 include directory
containing `cub/`. Use a fresh output directory and the architecture of
the installed GPU. The example uses an RTX 3090.

```sh
B=infra/benchmarks/microduck
BUILD="$PWD/target/duck-physics"
PY="$PWD/target/microduck-training/upstream/.venv/bin/python"
export PYTHONPATH="$PWD/examples/benchmarks/microduck_training${PYTHONPATH:+:$PYTHONPATH}"
mkdir -p "$BUILD"
cargo xtask verify cuda-binned "$RUMOCA" "$MSL_ROOT" "$BUILD/binned" \
  --nvcc "$CUDA/bin/nvcc" --cccl-include "$CCCL_INCLUDE" --cudart-dir "$CUDA/lib"
cargo xtask verify microduck-cuda "$RUMOCA" "$MSL_ROOT" "$BUILD/physics" \
  --nvcc "$CUDA/bin/nvcc" --cuda-arch sm_86 --pollen-physics --binned "$BUILD/binned"
cargo build --locked -p rumoca-exec-cuda --example microduck_walking_contact --example pollen_training
RUNNER="${CARGO_TARGET_DIR:-target}/debug/examples/microduck_walking_contact"
```

## Run the pinned PPO comparison

Use a toolchain with the matching cuRAND headers. Set `CURAND_INCLUDE` to
the directory containing `curand_kernel.h`. Use the same cuBLASLt as the
Pollen environment. On Linux with the pinned Python 3.12 CUDA wheels, run

```sh
CUBLAS_LT="$(dirname "$PY")/../lib/python3.12/site-packages/nvidia/cublas/lib/libcublasLt.so.12"
cargo xtask verify cuda-mjlab-policy "$RUMOCA" "$BUILD/learner" \
  --nvcc "$CUDA/bin/nvcc" --arch sm_86 --curand-include "$CURAND_INCLUDE" --rsl-5-0-1 65 80 15
LIB="$(dirname "$RUNNER")/libpollen_training.so"
"$PY" "$B/benchmark.py" "$LIB" "$BUILD/physics" "$BUILD/learner" "$CUBLAS_LT" \
  "$BUILD/smoke" --worlds 64 --updates 5
"$PY" "$B/benchmark.py" "$LIB" "$BUILD/physics" "$BUILD/learner" "$CUBLAS_LT" \
  "$BUILD/paired" --worlds 4096 --updates 40 --record-worlds 64 --seed 42
```

The harness checks the upstream checkout and runs each trainer in a fresh
process, sequentially. Use a fresh output directory for each pair.
Use `--native-first` to reverse the order on a repeat. The stock side uses
Pollen's MJLab environment, MuJoCo Warp and RSL-RL. The native side initializes
the same scene and networks, then runs Rumoca CUDA dynamics, contact solving,
sensor readout, actor and critic inference, sampling, advantage estimation,
backpropagation and Adam. Pollen supplies the task, BAM motors, command and
observation processing, rewards, curriculum and resets. The native runner
still needs the upstream Python environment and Warp at startup. The two
backends do not share a random draw stream across the environment and PPO.

`comparison.json` reports aggregate policy transitions per second including
rollouts and PPO updates. Each update collects 24 decisions per world at
50 Hz with four physics ticks per decision. The clock starts after setup
and ends at the last training report. The warm rate omits the first update.
Both sides record the same subset of worlds. Collection and learner timings
are diagnostics because the trainers synchronize at different points. Compare
the end-to-end rates at a common batch size. A ratio greater than 1 means
Rumoca ran faster for this measurement. Check behavior independently before
making a claim about time to a usable gait.

## Train and watch in Rumoca Lab

```sh
"$PY" "$B/train.py" "$LIB" "$BUILD/physics" "$BUILD/learner" "$CUBLAS_LT" \
  "$BUILD/train" --worlds 4096 --updates 300 --record-worlds 64 --save-interval 50
```

For a live view, run this in a second shell with the same variables and a
built Lab `SITE` as described below.

```sh
node "$B/replay.mjs" --site "$SITE" --training "$BUILD/train" --port 48660
```

Open [the Lab monitor](http://127.0.0.1:48660/training/?task=train-rumoca).
The viewer shows a sample and reports full-batch rewards, terminations and
throughput. Omitting `--record-worlds` disables pose recording in `train.py`.
A 300-update run is a short pilot. To continue from an update boundary, run
`train.py` with a new output directory, the same seed and batch size, and
`--resume "$BUILD/train/checkpoint-300"`. The budget counts additional
updates. This restores both networks, observation statistics, optimizer,
learner sampler and curriculum step on freshly initialized worlds. It does
not resume the individual episodes. The native sampler rejects a budget that
would overflow its 32-bit Philox offset.

## Evaluate with fixed commands

To evaluate your new policy, convert the native checkpoint once. Skip this
conversion if `CHECKPOINT` already points to a Pollen training file.

```sh
CHECKPOINT="$BUILD/model_299.pt"
"$PY" "$B/export_actor.py" "$BUILD/train/checkpoint-300" "$CHECKPOINT"
```

Run both engines and the zero-speed control with the same weights.

```sh
"$PY" "$B/closed_loop.py" "$RUNNER" "$BUILD/physics" "$CHECKPOINT" "$BUILD/walk" \
  --worlds 32 --steps 500 --seed 42 --speed 0.25
"$PY" "$B/closed_loop.py" "$RUNNER" "$BUILD/physics" "$CHECKPOINT" "$BUILD/zero" \
  --worlds 32 --steps 500 --seed 42 --speed 0
```

Each run records the checkpoint SHA-256 in `run.json`. A successful pair
writes `paired.json` after comparing initial fields, the first action and
final CUDA RNG state. Each engine writes `metrics.json`, `qpos.bin` and
`trajectory.npz` with poses, foot contacts, observations and actions.
Keep these outputs local. The initial scene includes
[Pollen model data](https://github.com/pollen-robotics/microduck_rl/blob/5cb94acc14fdaeca0e0e2b20e076b18761db0aaf/LICENSE-MODELS.md).

## Watch the rollouts

Use a [Rumoca Lab installation](../../../packages/lab/training/README.md)
and set `SITE` to its built site directory containing `library/index.html`.
Pass `--views DIR` to reuse generated training views for this checkout.

```sh
node "$B/replay.mjs" --site "$SITE" --run "$BUILD/walk" --control "$BUILD/zero" --port 48659
```

Open the [Rumoca replay](http://127.0.0.1:48659/training/?task=walk-rumoca)
and switch between engines and speed commands under **Training task**.
Each 10-second trial has 500 policy decisions and 2,000 physics ticks.
Speed projects each displacement onto the current body heading. Forward
distance uses the initial heading. Drift is the absolute change in unwrapped
yaw. A support switch counts a change between left-only and right-only
floor contact, ignoring intermediate flight and double support. Upright
means tilt stayed within 70° at every recorded tick. Zero speed uses a
zero twist command with the same walking mode, without a separate standing mode.

## Isolate the physics differences

This separate test records an untrained Pollen rollout, including the
applied motor inputs. The anchored run restores each tick's starting state
and randomized parameters. Omit `--anchor` for an open-loop run that
carries the native state between ticks and follows the reference resets.
Neither mode measures policy transfer. Use a fresh output path for each.

```sh
"$PY" "$B/pollen_scene.py" "$BUILD/scene" --worlds 16 --seed 42 --oracle-steps 24
"$RUNNER" --worlds 16 pollen "$BUILD/physics" "$BUILD/scene/initial" \
  audit "$BUILD/scene/oracle" "$BUILD/anchored" --ticks 96 --anchor
"$PY" "$B/compare.py" "$BUILD/scene" "$BUILD/anchored" --ticks 96
"$PY" "$B/self_contact.py" "$BUILD/scene" "$BUILD/anchored" --ticks 96
```

`compare.py` reports discrepancies in kinematics, forces, solver counts,
acceleration, integrated state and floor point depths and positions. It
compares points in order where counts match and reports count changes
separately. Add `--require-exact` for a failing exit status on any mismatch
in those fields. `self_contact.py` separately checks self-contact witnesses,
sensor counts and constraint rows. It requires exact ordered equality for
a successful exit. These stricter checks can fail even with similar gaits.
