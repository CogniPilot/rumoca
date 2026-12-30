# MicroDuck straight walking with ∇PO

This experiment registers a walking task with the upstream NablaPO `BenchTask`.
It uses NablaEngine's 14-servo `load("microduck")` fixture, its four spheres per
foot and its recurrent BAM servo model. The Pollen PPO benchmark in the parent
directory uses 15 servos and a different contact model. Keep the two results
separate.

## Run the paired benchmark

From the repo root, use the robot study's single-GPU setup. The smoke test
requests one seed and three updates. Use `--scale both` to test one and 512
worlds. Inspect `--plan` for the configured methods and omissions.

```bash
cargo xtask verify robot-study --robot microduck --method nabla-po --smoke --scale both --plan
cargo xtask verify robot-study --robot microduck --method nabla-po --smoke --scale both
```

The Python adapter checks both clean source revisions and the packages pinned
in NablaPO's Python 3.12 lock. Source checkouts are
[NablaEngine ac6f419](https://github.com/sailab-ai/NablaEngine/tree/ac6f419878f4da47dfe6859a8316b5a409fbd656)
and [NablaPO 7519cca](https://github.com/sailab-ai/NablaPO/tree/7519cca7154688844a46f1864e962f509298730f).
Use the study's shared environment, CUDA 12.9.86 compiler and a single CUDA device.
The default cache relative to the repo is `target/robot-study/cache/nabla`.

The following commands generate independent diagnostics in fresh directories.
They require a prepared cache. Set `DK_ARCH` to the selected GPU's compute
capability, e.g. `sm_86` or `sm_120`.

```bash
set -eu
ref=examples/benchmarks/microduck_training/first_order/reference
cache="$PWD/target/robot-study/cache/nabla"
python="$cache/venv/bin/python"
engine="$cache/NablaEngine"
out=$(mktemp -d)
export NVCC="$(command -v nvcc)" # CUDA 12.9.86
export DK_CACHE_DIR="$cache/libraries" MUJOCO_GL=disable
export PYTHONNOUSERSITE=1 PYTHONDONTWRITEBYTECODE=1
export XLA_PYTHON_CLIENT_PREALLOCATE=false
unset PYTHONPATH
run_reference() {
    "$python" "$ref/study.py" "$1" --engine "$engine" --po "$cache/NablaPO" \
        --seed 0 --worlds 4 --updates 1 --out "$out/$1"
}
run_reference projection
run_reference update
"$python" "$ref/fixture.py" "$engine" "$out/mujoco.json"
"$python" "$ref/check_fd.py" "$engine" "$out/projection" "$out/fd.json"
"$python" "$ref/check_fd.py" "$engine" "$out/projection" "$out/fd-converged.json" --force-iterations
"$python" "$ref/check_fd.py" "$engine" "$out/projection" "$out/task.json" \
    --complete-task "$cache/NablaPO"
"$python" "$ref/check_fd.py" "$engine" "$out/projection" "$out/task-converged.json" \
    --complete-task "$cache/NablaPO" --force-iterations
```

Both finite-difference checks run separately on CPU. To repeat either one from
study evidence, use the native run's `projection` directory in place of
`"$out/projection"`. Neither check is a training stage.

## Native CUDA schedule

The native deployment uses the solver in
[NablaEngine's `g1_engine/step.py`](https://github.com/sailab-ai/NablaEngine/blob/ac6f419878f4da47dfe6859a8316b5a409fbd656/src/nablaengine/g1_engine/step.py)
and the objectives in
[NablaPO's trainer](https://github.com/sailab-ai/NablaPO/tree/7519cca7154688844a46f1864e962f509298730f/src/nablapo/core)
as algorithm references. `BamWalker.mo` supplies the Modelica operators.
Rumoca emits binary32 calls with copies up to 256 bytes inlined. The native
build records the Rumoca, C++ and CUDA compilation times separately.

- The host and device compare their training layouts before allocating the
  batch. Layout 3 lets the Rust runner check and combine the 48 consecutive
  world-local stages into one CUDA launch per update. One warp runs each
  world's eight decisions and their pullbacks. Processing across worlds
  begins at gradient scaling. Pose recording, CPU runs and older layout 2
  bundles keep the individual stages.
- Each physics tick fixes the mass matrix, damping and constraint Jacobian.
  A warp can reuse its Newton factor while every row weight matches,
  including the sign of zero. A change triggers refactorization. The reverse
  pass uses the saved damping factor and checks whether the final weights
  permit reuse of the Hessian factor. At 512 worlds the two 20×20 factors
  per tick occupy 50 MiB in total, excluding flags and alignment.
- Four consecutive samples of each feature share a 128-bit load. The
  gradient still accumulates one sample at a time in the original order.
  The line search distributes independent row evaluations across lanes
  and retains the original order of the two scalar sums.

To compare schedules, use the same upstream projection and first-update
draws for both deployments. For a full native replay, compare every actor
checkpoint and both saved evaluation trajectories at the same seed. These
comparisons test numerical consistency. Report survival and displacement
separately when interpreting training throughput.

## Learning and evaluation

Each decision advances four 5 ms steps. The XML requests 10 Newton iterations
and 20 line-search iterations. Both GPU paths use the Newton limit and follow
NablaEngine's `g1_engine/step.py` for the line search, allowing up to 40
updates followed by a final check of the active pieces. The search stops
early when a Newton step leaves every row on its previous piece.

The policy observes a velocity command, gyro, projected gravity, joint offsets,
scaled joint velocities and the previous action. Its 14 outputs pass through
the upstream tanh and the action-range transform. Targets are the initial
joint angles plus 0.5 times this action. Use the firmware current limits,
7.4 V supply and a voltage drop coefficient of 0.1. The solver warm start,
previous actuator torque and external load propagate between decisions.

`walking.toml` defines two 64-unit hidden layers per network, an eight-decision
horizon, eight actor regression steps and one critic epoch. Both the full
experiment and the three-update smoke test use the stock trainer on the
external arm. A seed's
transition count is the number of updates times eight times the world count.
`training.json` uses the final full checkpoint's `wall_s`. This includes
the upstream trainer's initial and periodic actor exports and any compilation
inside the loop. It excludes setup, explicit precompilation, the final full
checkpoint write and the subsequent evaluation. Native timing in `result.json`
includes CUDA updates and the initial, periodic and final actor exports.
Both trainers exclude evaluation. The native clock starts after compilation,
validation and setup. Smoke timings include large first-use costs.
The first update reproduces shared noise and training indices in a separate
check. Timed runs draw independent samples after initialization.

`evaluate` loads the exported policy without exploration and saves every
state in `trajectory.npz`. It tests the 0.25 m/s training command as well as
two unseen straight speeds (0.15 and 0.30 m/s) and two turns at 0.25 m/s
and ±0.5 rad/s. A fall ends the episode. Count zero velocity after the
fall when computing tracking errors across the five seconds. Report forward
displacement, survival and tracking errors separately from the return.
The reference and native evaluator must have matching FFI binary, solver
options and verified policy hashes.

The separate `reset-trajectory.npz` records eight starts at 0.25 m/s.
Perturb exactly one initial velocity at a time by ±0.03 m/s in x or y, or
±0.25 rad/s in roll or pitch. Keep the other velocities zero. These eight
starts test disturbances separately from command changes. Each is evaluated
for up to 250 decisions. Record the fraction still upright, decisions
completed, x displacement, forward, lateral and yaw rate errors, and
tracking return in the `reset_` fields of `quality.tsv`.

### Distinguishing walking from standing

After each trajectory, reconstruct the feet at every 20 ms decision before
the first fallen pose. MuJoCo forward kinematics uses the same pinned model.
The floor gap of a foot is the smallest signed sphere-to-plane distance across
its four collision spheres. The evaluator treats a gap of at most 1 mm as
geometric support. This measurement does not require a contact force.

In `quality.tsv`, `peak_clearance_m` is the highest gap of either foot, with
a lower bound of zero. `single_support_s` counts 20 ms for each sample with
exactly one foot in support. `support_switches` counts changes of side among
such samples. The `held_out_` and `reset_` columns average each measurement
across the corresponding episodes. Inspect these alongside displacement and
survival. A high return with no single support gives no evidence of stepping.
A switch alone can result from sway, and a short swing can fall between samples.

Run the offline geometry tests with `MUJOCO_GL=disable "$python" "$ref/test_foot_support.py"`.

## What the checks establish

- `projection` compares plain and taped forward outputs, records explicit
  per-step and eight-step pullbacks and includes a forced time limit and
  a falling lane. The warm-start cotangent is zero. The implicit contact
  derivative holds each discrete reset and active set fixed.
- `check_fd.py` compares a seeded actuator-state projection against central
  differences in MuJoCo C at two step sizes. It uses the upstream
  `bam_grad_check.py` coordinate groups and median and 90th percentile gates.
  `--complete-task` replaces the actuator-only output seed with the complete
  saved projection of the observation, reward, robot and actuator states and
  previous action. It adds input directions for the previous action and three
  orthonormal tangents to the unit quaternion. Each probe checks one decision
  along a recorded rollout with the recorded warm start held fixed.
- `update` saves the actual initial policy, exploration draws and sample indices.
  It replays the upstream learner with intermediate outputs and checks both
  networks and running moments against the trainer checkpoint. Native
  `--verify-one` consumes the same draws before the timed run. The native
  timed path uses CUDA for the mechanics, pullbacks, learner and draws.
  Native training uses a separate random generator from the first update.
  Matching the replayed update does not establish equal convergence.

### Interpreting the finite differences

The float64 CPU check retains a coordinate when central differences with
radii 1e−6 and 2.5e−7 agree within `1e−4 × max(abs(finer derivative), 0.01)`.
The report stores the projection SHA-256, solver settings, retained and
excluded counts, and excluded indices. It tests each group's median and
90th percentile world-relative error against 3e−4 and 1e−3, respectively.
An empty group fails. Inspect maxima too, especially near contact switches.

For seed 0 on an RTX 3090, the recorded eight-step, four-lane projection had
SHA-256 `01ae7c3545b0df268a0af0a4bf5083f49fac90b26984dd1094bf5939858f69af`.
The complete task passed all ten groups with the following results.

| CPU solver | Retained | Excluded | Largest median | Largest p90 | Largest retained world error |
|---|---:|---:|---:|---:|---:|
| XML early stopping | 3,060 | 76 | 7.66e−6 | 1.71e−4 | 1.68% |
| `--force-iterations` | 3,118 | 18 | 7.81e−6 | 5.38e−5 | 1.68% |

The actuator-only baseline retained 2,541 of 2,592 coordinates. Disabling
early stopping changes only the CPU finite-difference solver. These checks
test the seeded local pullback of the reference at the observed states.
They leave event-time derivatives and behavior at excluded points unresolved.
