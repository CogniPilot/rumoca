# Robot training benchmark protocol

Use **`cargo xtask verify robot-bench`** for the fixed, two-machine
comparison. See the [RTX 5090 setup](RTX-5090.md). Both participants
must use the same clean commit. The benchmark measures
**aggregate environment decisions per wall-clock second**, including
training updates. Count a decision once for each learner world. For example,
2,560 worlds × 64 decisions × 600 updates is 98,304,000 decisions. Physics
substeps, contact iterations and gradient evaluations do not add decisions.

The fixed command selects both widths, eight PPO seeds and four ∇PO seeds
(0–3). G1 carry uses 2,048 worlds for the batched pair on both machines.
Humanoid carry uses uniform sampling over valid reset frames in both
trainers. This changes the upstream default of adaptive bin weighting.
The report records that choice. The benchmark archives evidence, repeats
fresh compilation three times and verifies the ZIP from scratch.
Use `--check` to audit the earlier, separate development measurements.
Use `--report run1.zip run2.zip` for the returned files.

## Run a custom experiment

`cargo xtask verify robot-study` is the lower-level command. Its defaults
retain the earlier 2,560-world G1 width, three ∇PO seeds and upstream
reset sampler. Keep its results separate from the fixed benchmark.

Use a single visible NVIDIA GPU, full CUDA toolkit, cuBLAS and the Linux build
dependencies in the handoff. Review the plan before downloading the datasets
and installing isolated external reference environments. The plan works on
a CPU-only host. The smoke command is a preflight check at both widths.
Reserve the last command for a quiet machine.

```bash
cargo xtask verify robot-study --plan
cargo xtask verify robot-study --smoke --scale both --output target/check-both
cargo xtask verify robot-study --output target/custom-run
```

A full run includes both widths. To limit the scope, specify the same filters
on both machines. This example isolates the G1 box-carry comparison.

```bash
cargo xtask verify robot-study --robot g1 --method nabla-po --scale batch --output target/g1-carry
```

The command prepares the compiler, input data, native CUDA code, reference
installations and local caches. Preparation, correctness checks and independent
evaluation are outside the training clock. Keep the machine quiet for the
whole run. The first invocation can spend minutes compiling with little
GPU activity. Follow the printed log names under `raw/`. Use a new directory
for every independent run. To recover from an interruption, repeat the exact
command with `--resume`. A failed or contaminated measurement needs a fresh
directory. Keep the original evidence and record why it was excluded.

## Measure Modelica compilation

Use an existing study directory with both scales, such as `target/check-both`
from the smoke test above. The replay needs the prepared inputs and the
matching checkout. It runs on the CPU and does not launch training.

```bash
cargo build --locked --profile msl-fast -p rumoca --bin rumoca
RAYON_NUM_THREADS=2 cargo xtask verify robot-compile \
  --study target/check-both \
  --compiler "${CARGO_TARGET_DIR:-target}/msl-fast/rumoca" \
  --build-jobs 10 --repeats 3 --max-seconds 10 \
  --output target/robot-compile.json
```

The timer starts before launching independent Rumoca processes and stops
after the last process exits. Each pass has new output and cache directories.
The OS may cache files. The time includes emitting all Modelica-derived
CUDA sources and headers for the selected training workload. It excludes
preparing models and templates, building the Rust tools, checking hashes,
NVIDIA compilation, linking, device setup and training. Report **Modelica to
CUDA source wall time** separately from time to the first rollout. Stage
times overlap, so use the wall time of each pass.

The replay checks the stage inventory and compares all declared products
with the saved study. To compare two compiler builds against the same
prepared inputs, pass `--reference-compiler PATH`. The reference runs once
per workload outside the timer. The report includes compiler and product
SHA-256 hashes, pass times, medians and maxima. Use a new report path for
each invocation. The optional time limit applies to every measured pass.

For a partial study, pass the matching `--robot`, `--method` and `--scale`
filters. The two ∇PO widths reuse the same source templates. Their separate
measurements check repeatability. To include the separate 14-motor
[Velocity2 teacher](../../../infra/benchmarks/microduck/README.md#measure-compilation-of-the-ten-physics-stages),
append `--velocity2-physics "$RUN/stages" --velocity2-learner "$RUN/learner"`
using its prepared physics and policy directories.

## Workloads

The choice of simulator and learner differs by row. Compare engines only
within a row at the same width. Single-world results measure latency. The
batch column gives the prespecified throughput experiment on both GPUs.

| Robot and method | Batch | Reference | Measured work per world |
|---|---:|---|---|
| AgiBot SONIC 089 PPO | 8,192 | MuJoCo Warp 4.1 with mjlab | SONIC velocity tracking, 2 consecutive updates × 24 decisions |
| Unitree G1 PPO | 4,096 | NablaEngine | Forward physics comparison with the same CUDA learner, 6 updates × 24 decisions |
| MicroDuck PPO | 8,192 | MuJoCo Warp 4.1 | Pollen flat walking, 6 decisions with four substeps each and a five-epoch shared linear PPO update |
| AgiBot A3 Ultra ∇PO | 2,560 | NablaEngine with the AgiBot task adapter | Retargeted box carry, 600 updates × 64 decisions |
| Unitree G1 ∇PO | 2,048 (2,560 for custom runs by default) | NablaEngine with NablaPO | G1 box carry, 600 updates × 64 decisions |
| MicroDuck ∇PO | 512 | NablaEngine with NablaPO | Velocity tracking with BAM actuators, 600 updates × 8 decisions |

**Interpretation.** PPO measures repeated training intervals. It does not
establish time to learn a skill from scratch. G1 PPO holds the learner
constant to isolate the physics backend. The MicroDuck PPO reference uses
15 motors and the Pollen environment. Its preliminary walking checkpoint
initializes the fixture. The timed policy is the same in both arms. The
separate differentiable MicroDuck task has 14 actuators. Comparisons across
these two methods would confound the task with the learning algorithm.

Run the [14-motor Velocity2 walking teacher](../../../infra/benchmarks/microduck/README.md#velocity2-walking-teacher)
separately for an end-to-end MicroDuck PPO comparison. It starts both
networks from fresh weights, uses the published 4,096-world schedule
and evaluates both checkpoints on the same rough terrain. The two arms
are Rumoca dynamics and PPO, and MuJoCo Warp 3.8.1 with RSL-RL 5.0.1.
Report the reset storage correction in both arms. Keep this row separate
from the 15-motor flat comparison in the table above.

The G1 ∇PO task uses the same flat-ground 2 kg box motion and full-clip
evaluation for the native and upstream trainers. AgiBot uses a separately
adapted task on its own plant. Label this row as an external AgiBot port. Both tasks use fixed physics ticks. Contact and saturation
checks exercise the specified discrete update and its derivative. Agreement
on these checks does not imply continuous event-time sensitivities or
identical floating-point accumulation across long trajectories.

**Coverage.** The command lists exclusions and leaves the corresponding
cells empty. G1 PPO has no validated Warp contact and velocity match. The
AgiBot PPO task has no validated NablaEngine SONIC counterpart, and the
MicroDuck PPO reference differs in actuator count and foot contacts from
the NablaEngine model. The pinned stock Warp deployments have no validated
simulator pullback for these ∇PO tasks. A blank entry carries no speed claim.

## Reduction modes and replay checks

For AgiBot and MicroDuck PPO the reported ratio compares `rumoca_nondeterministic`
with `warp_default`. The per-seed `samples.tsv` files under each case also
retain the deterministic Rumoca measurements. MicroDuck retains deterministic
Warp measurements as well. These are separate controls. Never substitute the
fastest mode after timing. G1 PPO checks that the shared learner uses its
deterministic setting with both physics backends. This alone does not imply
bitwise repeatability of the simulator.

For a separate [AgiBot deterministic rollout check](../robot-rl.md#verify-a-large-policy-batch-in-smaller-physics-groups),
the reference can run independent physics groups with one full learner.
Keep these captures outside the timed study and record the physics group
size with the results.

For the two Warp comparisons, inspect the per-seed `errors.tsv` next to the
timings. Compare the runs between engines in both orders against the two
within-engine controls, `warp-repeat` and `rumoca-repeat`. Compare the same
update and field. The `all` rows summarize the entire window. Inspect the
root mean square, 99th percentile and maximum differences together with
termination counts. A small difference in mean rewards can hide a large
difference in a single contact trajectory. Keep solver iteration-limit flags
in the results. Changing an iteration budget requires a new experiment.

## Timing and analysis

- For PPO, each seed runs both arm orders. Each arm contributes the median
  of five timed repeats in that order. The eight seeds are 101, 203, 307,
  409, 503, 607, 709 and 811. Retain the separate order results to check
  for thermal drift and startup artifacts.
- For ∇PO, the engines alternate first position across seeds 0–3 (0–2 for custom runs by default).
  The training timer includes the learner, its simulation rollouts and
  scheduled checkpoint work. Preserve first-update costs included by the
  trainer. Inspect the process wall times separately for end-to-end
  startup and compilation costs. The three-update smoke path is for
  installation and correctness only. Per-seed `first_update_wall_s` and
  `post_first_steps_s` in `quality.tsv` expose startup overhead. The latter
  removes one complete learner window and its elapsed time. The headline
  rate always retains it. The smoke report leaves ratios empty because residual
  compilation in the first update can dominate a short timing.
- For MicroDuck ∇PO, both GPU runs export the initial policy, every 100th
  update and the final policy. Compare both policies on the same five
  velocity commands. At 0.25 m/s forward, also evaluate eight perturbed
  starts. Vary one initial velocity at a time by ±0.03 m/s longitudinally
  or laterally, or ±0.25 rad/s in roll or pitch. Keep those eight starts
  separate from the command sweep. Report survival, time to first fall,
  forward displacement, velocity errors and tracking return. The reference
  evaluator and held-out starts are shared across engines.
- Compute each rate from the decision count and elapsed seconds. Average
  log rates within each seed first. Report the geometric mean over seeds
  and the exponentiated mean paired log ratio, Rumoca divided by the
  reference. A ratio above one favors Rumoca. The paired 95% bootstrap
  interval requires at least four independent seed pairs. Repeat orders,
  individual worlds and checkpoints are correlated observations. They
  never increase the seed count. Report the individual seed results for
  the default three-seed ∇PO experiment.
- Interpret throughput alongside policy quality. For carry, score the
  saved exponential moving average policies every 100 updates on 256
  evaluation trials. Report final success, upright fraction, return and
  the first saved checkpoint at or above 90% success. A blank threshold
  time means no observed crossing. The actual crossing may be between
  saved checkpoints. Parallel contact reductions can change trial outcomes
  near the boundary. Keep scores from all seeds and all scheduled checks.
- For a separate capacity experiment, use `--carry-worlds N --scale batch`
  to vary the width of a paired ∇PO run. A native-only memory study can use
  `--robot g1 --native-only --scale batch --carry-worlds 5632 --mapped-replay`.
  It skips external scoring. Report any best-width result separately, with
  both widths and search budgets. Never pool it with matched-width runs.

## Reconstruct the tables

```bash
cargo xtask verify robot-study --report target/custom-run --output target/rechecked
cargo xtask verify robot-study --report /path/to/3090 /path/to/5090 --output target/comparison
```

These commands work without CUDA. Supply each run directory or an unpacked
archive containing its `evidence/` directory. The verifier checks manifests,
completed cases and file digests before writing a separate table for each
machine. Keep the original `evidence/` intact. Recompute the report from
the receipts instead of editing the generated tables.

| File | Use |
|---|---|
| `report.md` | Summary by GPU, matched ratios, task outcomes and exclusions |
| `results.tsv` | Machine-readable group estimates and paired intervals |
| `samples.tsv` | Individual seed and order measurements with links to evidence |
| `quality.tsv` | Task-specific diagnostics and final scores |
| `checkpoints.tsv` | Every saved carry evaluation and its cumulative training time, by seed |
| `gpu.tsv` inside a case | Sampled device utilization, memory, clocks, temperature, power and other compute activity |
| `commands.jsonl` inside a case | Invocation, wall-clock start, duration and exit status |

Inspect GPU telemetry, other compute processes and host load before including
any benchmark run. Telemetry is sampled and can miss short spikes. Record
power limits, clocks, driver, toolkit and competing processes for each host.
Retain all exclusions and rerun contaminated cases under the same protocol.
Hashes help detect corruption. They do not establish that a machine was
idle or that the reported experiment was independently witnessed.
