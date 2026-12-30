# G1 pick-up and carry

This comparison uses the [NablaPO box demo](https://github.com/sailab-ai/NablaPO/blob/7519cca7154688844a46f1864e962f509298730f/configs/demos/hoi_box.toml).
An articulated Unitree G1 approaches a free 2 kg box, lifts it and carries
it on level ground. The task follows one OmniRetarget reference motion.
The controller acts at 50 Hz with four 5 ms substeps, five Newton iterations,
2,048 learner windows of 64 control steps and the original 1,000-row replay.
The training sampler draws from 545 start frames, including validated poses
already in contact. Every evaluation starts at the beginning of the clip.

## Reference run

Use the [first-order environment](../README.md) and the pinned NablaPO
checkout with NablaEngine 1.0.5. Keep the data, outputs and caches outside
the source tree. In the CUDA development shell, run

```sh
export OMNIRETARGET_DIR="$HOME/.cache/rumoca/omniretarget"
bash "$NABLAPO/scripts/download_omniretarget.sh" "$OMNIRETARGET_DIR"
export CUDA_VISIBLE_DEVICES=0 MUJOCO_GL=disable
export XLA_PYTHON_CLIENT_PREALLOCATE=false XLA_PYTHON_CLIENT_MEM_FRACTION=0.85
out=$(mktemp -d)
cargo xtask verify nabla "$NABLAPO" "$out/reference" --python "$NABLAPO_PY" \
  hoi --clips "$OMNIRETARGET_DIR" --collectors 2048 --updates 600 --seed 0
```

The command checks the clip digest before training. Add `--report-only`
before `hoi` to validate and summarize the output. The upstream defaults
use 4,096 collectors and 3,000 updates. The example reduces the replay
collector width and the duration to fit the local 3090 experiment. Compare
runs with identical arguments. The number of unique states available for
replay depends on collector width.

## Scoring

The original evaluator tests the averaged actor every 100 updates in 256
worlds for 656 transitions. Success requires remaining upright with box
position error below 20 cm and orientation error below 30 degrees throughout.
Report the first evaluation with at least 90% success, subsequent drops,
and the final success rate. The trainer's clock excludes setup and the
evaluation calls. Cumulative learner transitions per second include policy
and value updates, with collector work in elapsed time only. Report startup
and evaluation overhead separately.

[BoxCarry.mo](BoxCarry.mo) defines the 11 reward terms and the position and
orientation errors. Each component of the derivative vector is an
instantaneous per-transition value. Read the right-hand side once per
control step without a second timestep scaling. The reference command
uses upstream physics and learning throughout. Computing these task
terms alone does not measure native simulator performance.

## Compare a trained actor

Set `RUMOCA` to a built Rumoca CLI executable. Use the same reference
directory, seed, update count and collector count as above.

```sh
cargo xtask verify nabla "$NABLAPO" "$out/reference" --python "$NABLAPO_PY" \
  hoi --clips "$OMNIRETARGET_DIR" --collectors 2048 --updates 600 --seed 0 \
  --replay-with "$RUMOCA"
```

The command validates the completed run, compiles the Modelica objective
to Rust, then evaluates the final EMA checkpoint in the original simulator.
The reference adapter streams one batch at a time. The Rust checker computes
the eleven reward components and two errors in double precision from the
same single-precision inputs as the reference. It rejects nonfinite values,
absolute differences above `2e-5` in any output or disagreement on any
full-clip verdict. The shared fall mask comes from the original evaluator.
A passing replay checks scoring on that trajectory. It cannot establish
gradient parity, independently validate box dynamics or measure Rumoca
training throughput. Keep this instrumented replay outside training timings.

## Contact and interval checks

Append `--capture-dynamics "$out/held" --also-ordered` to the actor replay above to record
four evaluation lanes at all 656 transitions. This costs one evaluation
and no additional training. Set `MSL` to the Modelica Standard Library
source root. Run the native CUDA check with

```sh
cargo xtask verify cuda-g1-carry "$out/carry" "$out/held" \
  --compiler "$RUMOCA" --msl "$MSL" --nvcc "$(command -v nvcc)"
```

The native command uses the Rumoca compiler, NVCC and the Rust CUDA driver.
Use `--replay` in place of the build options to reuse a cubin. The default
launch profile is for SM 86. Supply `--arch` and `--deployment` together on
another target.

The reference adapter first checks that the four 5 ms ticks reproduce the
evaluation states bit for bit, including the warm start. It saves the
inputs, first-tick contacts, pair table, implicit and constraint factors,
active rows, and the one- and four-tick results
with the same random terminal loss directions. File hashes, checkpoint,
engine build and protocol are recorded in `capture.toml`. One sample is a
single held action. The four lanes from a single actor are correlated.

[The carry configuration](../../G1CarryData.mo) contains the physical
parameters changed by the [source task's MJCF serialization](https://github.com/sailab-ai/NablaPO/blob/7519cca7154688844a46f1864e962f509298730f/src/nablapo/tasks/hoi/scene.py).
This rounds capsule sizes and orientations, drive parameters and armatures
to six significant digits before normalization and calculation of inverse
weights. The original G1 training fixture retains its own values.
[The nominal object](../../G1Carry.mo) has its own free joint, inertial
offset, orientation and half extents.

The first check evaluates all eight box corners and up to two witnesses
for each of the 33 robot shapes. The GPU receives the simulated state and
command. The host pairs the output with the reference by geometry ID and
contact slot. Any extra or missing point or nonzero numerical difference
in gap, position or normal fails. On the seed-0 final EMA replay below,
all 4,466 box–floor and 5,948 robot–box contacts matched across 2,624
samples. A second kernel checks all 40,492 contacts, including the robot's
self contacts and contacts with the floor.

With `--also-ordered`, the reference also replays exactly the same inputs
in a separate process with NablaEngine's sorted pair and slot deployment
(`DK_DEFER_BOX=1`). The checker requires identical contact sets and geometry
between the two deployments and exact order between Rumoca and the sorted
capture. With just the default capture it checks the set and geometry and
reports order differences. The training baseline uses upstream default order.

On this capture the two upstream deployments differed in first-tick order
on 2,521 of 2,624 samples. After four ticks, the relative L2 differences
were `2.09e-8` for generalized positions, `1.28e-6` for velocities and
`1.25e-5` for the action pullback. These measure variation within the
reference engine. They are neither tolerances nor native training results.

For an ordered capture, the native run holds the same command over four
5 ms physics ticks. The first-tick diagnostic reads the two packed
Cholesky factors, implicit accelerations for the robot and load, and active
row codes. The four-tick check starts again from the input, including the
original warm start. Reference factors and intermediate states are used
only for comparison. Positions, velocities and warm starts must match in
binary32 at ticks 1 and 4, and all four solver counters at each tick.

On the RTX 3090, the seed-0 checkpoint below gave zero differing bits in
the first-tick diagnostic and in the compared state arrays for all 2,624
held actions. All counters agreed. This tests forward dynamics on the
ordered sample.

## Coupled gradients and eligible starts

Use a fresh directory for the physics module with reverse differentiation.
The command below uses the ordered companion to the same captured inputs.

```sh
cargo xtask verify cuda-g1-carry "$out/adjoint" "$out/held" \
  --compiler "$RUMOCA" --msl "$MSL" --nvcc "$(command -v nvcc)" \
  --pullback --finite-difference
cargo xtask verify cuda-g1-hoi "$out/clip" --clips "$OMNIRETARGET_DIR" \
  --compiler "$RUMOCA" --msl "$MSL" --nvcc "$(command -v nvcc)" \
  --physics "$out/adjoint/carry.cubin"
```

The full and checkpointed reverse sweeps agreed bit for bit with the
ordered reference on 593,024 binary32 values. That covers the 84 state and
29 command derivatives for 2,624 samples at one and four ticks. The
finite-difference diagnostics test accuracy separately. At a command
perturbation of `2^-10` and four ticks, 361 samples retained the recorded
contact and solver decisions on both sides. Among those samples the median
scaled discrepancy was `7.60e-4` and the maximum was `0.485`. The scale
divides the absolute difference by one plus the larger absolute slope.
The outliers remain unresolved. Equality with the ordered implementation
does not establish accuracy at contact transitions.

The second command reads the original 395-frame clip in Rust, runs
[the Modelica resampler](CarryMotion.mo) in binary64 and packs 657 frames
of 43 coordinates and 41 velocities in binary32. Without `--physics` it
stops after verifying this file. With the physics module,
[the task](../../G1CarryTask.mo) labels 11 robot–box pairs per frame. The
last two frames cannot be starts. The sampler accepts 261 frames directly.
It probes 374 others at zero residual for four physics ticks, holding the
box pose and velocity fixed while advancing both warm starts. It accepts
284 of those original frames, for 545 eligible starts.

The native command checks SHA-256 digests of the complete motion, contact
labels and eligibility mask. The reference arrays come from the pinned
NablaPO task. Pack `ref_qpos` and `ref_qvel` side by side per frame and
`labels` in frame order as little-endian binary32. After
`contact_start_frames()`, pack `valid` as one byte per frame. Both
reference contact orders gave identical labels and masks on the 3090.
The check uses no upstream simulator at runtime. These checks cover clip
preparation and physics separately from end-to-end learning.

## Policy inputs and task gradients

A fresh `--capture-dynamics` run with `--also-ordered` also records the
[external task reference](task_reference.py) alongside the ordered
physics capture. Append `--compare "$out/held/ordered"` to the
`cuda-g1-hoi` command above. The native checker verifies the input
and reference digests. It advances the original states and warm starts
through four substeps, reads contact forces from the final solver state
and evaluates the generated Modelica functions on the GPU.

Each of the 2,624 rows tests a single transition. The action is reconstructed
from the held motor target and the previous action comes from the preceding
row of that lane. The initial miss counter is zero. These inputs exercise the
applied action, contact and goal features, but cannot recover an unclipped
policy output. The 918 entries include the newest 93 proprioceptive values,
786 goal inputs, 27 object features and 12 critic extras. The test checks
the reward gradient and one seeded vector–Jacobian product per observation
row. It does not exercise the actor history shift or update network weights.

For the 11 signed distances, both implementations differentiate at the
selected point on a capsule segment. NablaPO compares rounded distances
during a ternary search. Rumoca brackets the minimum using the sign of
the directional derivative. Very close distances can round to the same
value at distinct points. The checker reports the raw binary32 discrepancy
and flags peaks above `1e-5`. It requires the same `1e-5` absolute accuracy
for three separate comparisons.

- With the reference coordinates held fixed, check the gradient formula.
- With the distance seeds set to zero, check the other features.
- With independently selected points, compare the full gradient against
  the reference with only the distance contribution recomputed in binary64.
  The capture checks the latter against centered pelvis-height perturbations
  of ±1 μm and stores the resulting contribution in binary32.

Only the first diagnostic feeds reference contact coordinates to Rumoca.
The independent check measures accuracy against the refined result. Passing
it does not imply bitwise agreement with the upstream search or a proof of
differentiability across changes in contact.

On the RTX 3090 with the seed-0 checkpoint at update 600 and observation
seed 134, force values and touch flags matched exactly. Peak absolute
differences across the 2,624 rows were as follows.

| Checked quantity | Peak absolute difference |
| --- | ---: |
| Reward terms, penalty, sum and termination flag | 2.98e-8 |
| Reward gradient | 2.03e-7 |
| Observation values | 1.07e-6 |
| Observation gradient, independent searches in binary32 | 2.08e-4 |
| Observation gradient, shared reference segment coordinates | 2.36e-6 |
| Observation gradient, distance seeds zeroed | 1.43e-6 |
| Rumoca observation gradient vs refined reference | 1.43e-6 |
| NablaPO observation gradient vs refined reference | 2.08e-4 |
| Refined distance gradient vs centered pelvis-height difference | 1.83e-8 |

The raw independent comparison exceeded `1e-5`. The refined calculation
promotes the pose, rates and distance evaluation while keeping the same
input geometry. The centered difference checks one direction per row.
This comparison concerns observation gradients, separate from the
four-tick dynamics finite differences above.

## Native training and independent scoring

Use the same clip, start mask and held commands as above. On SM 86 the default
pullback profile is [rtx3090-carry.toml](../../deployments/rtx3090-carry.toml).
Add `--retain-contacts` to the `cuda-g1-carry --pullback` build for the
throughput experiment. It retains all contact witnesses instead of recomputing
overflow. This costs about 1.42 GiB extra at 2,048 worlds. The
`--deployment` override still accepts a different target.
Set `CUBLAS` to the shared library file. The following uses the existing
`$out/adjoint`, `$out/clip` and completed `$out/reference` directories.

```bash
cargo xtask verify cuda-action-targets "$out/projection" \
  --compiler "$RUMOCA" --nvcc "$(command -v nvcc)"
cargo xtask verify cuda-action-targets "$out/regression" --stage regression \
  --compiler "$RUMOCA" --nvcc "$(command -v nvcc)"
train_carry() {
  cargo xtask verify cuda-g1-train "$1" --worlds "$2" \
    --physics "$out/adjoint/carry.cubin" --task "$out/clip" \
    --fit "$out/regression/fit.cubin" --targets "$out/projection/targets.cubin" \
    --cublas "$CUBLAS" --updates 600 --seed 0 --batch 16384 "${@:3}"
}
train_carry "$out/native" 2048
cargo xtask verify nabla "$NABLAPO" "$out/reference" --python "$NABLAPO_PY" \
  hoi --clips "$OMNIRETARGET_DIR" --collectors 2048 --updates 600 --seed 0 \
  --score-native "$out/native"/ema-0*.f32
```

Training uses the Rust driver, Modelica kernels and cuBLAS. The last
command loads each saved actor into the original NablaPO evaluator. Compare
the native elapsed times at each checkpoint against the upstream training
clock. Use the final `training and final exports` message for total time.
These timers cover collection, sampling, policy rollout, the reverse
sweep, action targets, both optimizers, synchronization, metrics and
file writes. They exclude model building, setup and independent evaluation.
Summing `seconds` in `updates.tsv` measures the loop without logging and
weight exports. Use this narrower measure for schedule calibration only.
The training reward and the full-clip success count measure different things.

### Throughput and memory calibration

By default, the host prepares the next collector indices, learner indices
and exploration noise while the current optimizer runs on the GPU. The
draws follow all optimizer draws for the current update. The learner reads
the selected states only after the next collection finishes. The first
update generates its own inputs and the last generates no unused samples.
Use `--serial-sampling` to measure the original sampling order without
overlap across updates. The scheduler records this choice. Plans without
a `prefetch_samples` key keep the original timing behavior.

Run the Bash function above with short headless probes. Each discards one
warmup, then measures complete pairs of updates because the collector
alternates two and three steps. The `--updates` argument remains 600 to
keep the optimizer schedule and replay allocation fixed. For example,

```sh
mkdir "$out/prices" "$out/check"
for span in 1 2 4; do
  for n in 1024 2048; do
    train_carry "$out/prices/span-${span}-$n" "$n" --probe-updates 5 \
      --record-execution --checkpoint-span "$span"
    train_carry "$out/prices/serial-${span}-$n" "$n" --probe-updates 5 \
      --record-execution --checkpoint-span "$span" --serial-sampling
  done
  train_carry "$out/check/span-$span" 1536 --probe-updates 5 \
    --record-execution --checkpoint-span "$span"
  train_carry "$out/check/serial-$span" 1536 --probe-updates 5 \
    --record-execution --checkpoint-span "$span" --serial-sampling
done
cargo xtask compute schedule --input "$out/prices" --output "$out/held.toml" \
  --memory-mib 24576 --reserve-mib 1536 --worlds 1536 --validate "$out/check"
cargo xtask compute schedule --input "$out/prices" --output "$out/best.toml" \
  --memory-mib 24576 --reserve-mib 1536 --worlds auto --measured-only
```

To apply the measured choice to a new run, give the trainer the same
physics module and omit manual world and launch settings.

```sh
cargo xtask verify cuda-g1-train "$out/selected" \
  --physics "$out/adjoint/carry.cubin" --task "$out/clip" \
  --fit "$out/regression/fit.cubin" --targets "$out/projection/targets.cubin" \
  --cublas "$CUBLAS" --updates 600 --seed 0 --batch 16384 \
  --execution-plan "$out/best.toml"
```

The measured schedules identify the physics module by SHA-256. Set
`--task-worlds-per-block` from 1 to 32 to tune the scalar task maps
independently of the warp that advances each physics world. Vary
`--checkpoint-blocks-per-sm` with positive spans to test a lower residency
limit. Omit both options to test the module's own plan. Use different
directories when changing the GPU, task, probe length or training protocol.
The fixed-width search interpolates complete update costs between measured
widths. The automatic search here compares only the supplied widths. These
measurements include library calls and contact work that a cost model fitted
on regular maps alone cannot price reliably.

For a kernel breakdown, capture a separate three-update or five-update
probe with Nsight Systems (`--trace=cuda --cuda-graph-trace=node`) and export
SQLite. Run `sqlite3 -header trace.sqlite < stages.sql` from this directory.
[The query](stages.sql) uses graph membership to group kernels, including
cuBLAS. It expects one training stream, removes warmup and reports mean
kernel time per update. Check for missing or unknown stages. Keep profiled
times separate from the uninstrumented training clock.

## RTX 3090 pilot, 28 December 2026

The reference command above used one RTX 3090, NablaPO 0.1.1, the forest
backend in NablaEngine 1.0.5, seed 0 and a shared host with CPU affinity
12–17. Each row covers 256 evaluations of the same clip. Box error is the
mean position error over upright steps, averaged over trials. The angle is
the mean of each trial's peak orientation error over upright steps.

| Update | Training s | Successes | Upright | Box error (cm) | Mean peak angle (°) |
| ---: | ---: | ---: | ---: | ---: | ---: |
| 100 | 133.7 | 0 | 0 | 18.51 | 48.29 |
| 200 | 256.3 | 0 | 169 | 17.39 | 59.22 |
| 300 | 385.9 | 0 | 251 | 11.77 | 22.47 |
| 400 | 527.1 | 246 | 256 | 4.55 | 18.70 |
| 500 | 669.5 | 255 | 256 | 2.96 | 17.40 |
| 600 | 809.4 | 255 | 256 | 2.47 | 17.21 |

The final evaluation timestamp gives 78,643,200 learner transitions in
809.369 s, or 97,166/s. The entire command took 1,099.2 s, including
71.9 s in evaluation and 76 s compiling the upstream update. The
[published contact-start runs](https://github.com/sailab-ai/NablaPO/blob/7519cca7154688844a46f1864e962f509298730f/docs/results/demos/hoi.md#contact-starts-3000-updates-per-run)
first reached 90% at updates 300 and 400 on an RTX PRO 6000. This single
shorter run reached that threshold at 400. Collector width, hardware and
software versions differ, so the times cannot isolate engine performance
and the short run cannot test stability through update 3,000.

Replaying checkpoint 600 yielded the same verdict in all 256 lanes across
167,936 transitions. The largest absolute differences were `3.80e-9` or
less for any reward component, `1.97e-8` m or less for the position error
and `1.02e-7` rad or less for the angle. The trial data comes from
`eval_hoi_box_nominal.json`, the upstream timer and the replay command.

| Local artifact | SHA-256 |
| --- | --- |
| Resolved training configuration | `8e140dc049c72a213f2cb3c1668d9edeef4956583be1bd60564073167827c3a5` |
| Evaluation protocol | `66822979b8dee91664497fe9f86826240ba8fbabf197ac90d8d7198b427dfa42` |
| Final EMA checkpoint | `1559aa9b7bb88c90f2e5873f60c1110e17c3dbd4f8e302b5af5d141365eee164` |

## Native RTX 3090 pilot, 29 December 2026

We repeated the seed-0 protocol above on the same shared RTX 3090 and
cores 12–17. Both runs use 2,048 worlds and 600 updates. Rumoca used
the SM 86 carry profile with retained contacts, four ticks per reverse
launch and 32 task rows per block. The reference kept the upstream
default contact order. We scored all six native EMA checkpoints with
NablaPO's original evaluator. Each row covers the same clip and 256 trials.

| Update | Native train s including writes | Native successes | Reference successes | Native upright | Native box error (cm) | Native mean peak angle (°) |
| ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| 100 | 137.3 | 0 | 0 | 0 | 28.18 | 46.14 |
| 200 | 268.3 | 0 | 0 | 0 | 15.31 | 30.48 |
| 300 | 398.7 | 0 | 0 | 254 | 11.08 | 19.58 |
| 400 | 529.5 | 254 | 246 | 256 | 5.85 | 18.36 |
| 500 | 660.8 | 255 | 255 | 256 | 2.91 | 17.38 |
| 600 | 792.7 | 254 | 255 | 256 | 2.40 | 15.66 |

The 600 native updates took 791.748 s summed over the update timers.
The reference clock includes logging and saves. For this pilot the
write-inclusive native times above use the creation of `updates.tsv` and
the final write of each EMA file. Allowing for the remaining weight
exports through the critic file gives 792.880 s, about 99,187 learner
transitions/s versus 97,166/s for the reference. The two engines save
different checkpoint formats and frequencies. Use the native trainer's
elapsed checkpoint messages in future runs.

Full-run throughput was 1.021× the reference in this pair. Both first
cleared 90% success at the 400-update evaluation. The reference reached
that checkpoint 2.4 s sooner. A single seed on a shared host cannot
establish a reproducible lead. Repeat with multiple seeds, alternating
engine order and logging device clocks before drawing that conclusion.
Modelica-to-CUDA took 7.968 s for the native physics module and the full
build through NVCC took 82.273 s. Both are outside the training time.

The new schedule assigns independent contact directional derivatives to
warp lanes, preserving the original ordered sums. All six checkpoints
were byte-identical to the earlier native run (1,214.71 s over the same
update timers). The final EMA SHA-256 is
`a49e20f66047767967091c75153345d809628408733e4c639ea4822725ffcde2`.
The ordered replay and finite-difference limitations above still apply.

### Repeatability and sampling

The scheduler measured 1,536 and 2,048 worlds with one, two and four
physics ticks per reverse launch. The best measured schedule used
2,048 worlds, one tick per launch and 32 scalar task rows per block.
Its short calibration gave 103,733 steps/s. Applying that plan to a new
five-update probe gave 103,643 steps/s after the first update. These
short measurements exclude checkpoint writes and cover the start of
learning.

We repeated the 600-update trial twice with that plan. Times include
weight exports. The first repeat used the checkpoint timer and the
last file's write time. The second used the trainer's final export timer.

| Schedule | Seconds through update 400 | Seconds through update 500 | Total seconds | Learner steps/s | Throughput vs reference |
| --- | ---: | ---: | ---: | ---: | ---: |
| NablaEngine forest | 527.103 | 669.503 | 809.369 | 97,166 | 1.000× |
| Four ticks | 529.527 | 660.806 | 792.880 | 99,187 | 1.021× |
| One tick, A | 612.237 | 742.565 | 873.979 | 89,983 | 0.926× |
| One tick, B | 526.650 | 657.298 | 789.223 | 99,646 | 1.026× |
| One tick, overlapped sampling | 505.536 | 639.160 | 769.435 | 102,209 | 1.052× |

The same 11 updates (244–254) took 95.30 s in A, 14.33 s with four ticks
and 14.34 s in B. A concurrent host build overlapped the slowdown.
We kept the entire interval. Its cause was not isolated. Both repeat
runs matched the original native run byte for byte on all six EMA files,
the final actor and critic and all non-timing columns in `updates.tsv`.
NablaPO gave the same scores for their checkpoints. This is a test of
timing variation for one seed. These three runs used the original sampling
order, now selectable with `--serial-sampling`.

We also measured the gap between the last collector tick and the start
of the learner. In the original one-tick trace it lasted 49–60 ms. Two
new Nsight Systems traces with four warmed updates each measured 30.17 ms
on average with serial sampling and 2.51 ms with the next inputs prepared
during the preceding GPU fit. These gaps include host work and transfers.

Four independent, unprofiled five-update probes ran in serial, overlap,
overlap, serial order at 2,048 worlds. The scheduler measured 1,254.34 ms
per warmed update with serial sampling and 1,229.64 ms with overlap.
It selected overlap. The predicted 106,594 steps/s compared with 106,304
steps/s in a separate warmed replay. No extra replay or CUDA buffer was
needed. All probes agreed on every non-timing column.

The selected schedule then ran for 600 updates from scratch. The short
probe forecast exceeded the full write-inclusive rate by 4.3%. The
400-update checkpoint arrived 21.6 s before the reference and scored
254/256 versus 246/256. At update 500, both policies scored 255/256 and
the native checkpoint arrived 30.3 s earlier. Final success was 254/256
versus 255/256. Independent scoring reproduced the earlier native scores
at all six checkpoints. Their weights, final actor and critic, and all
600 rows of non-timing metrics matched the four-tick run byte for byte.

The 5.2% throughput lead is one observation on the shared host. The
overlap run and the reference each used one seed and one timed run.
The short paired probes isolate the change in sampling more closely than
the difference between two full training runs. A second cold build took
9.588 s to generate CUDA and 81.422 s through NVCC.

### Sparse pullbacks and activation storage

A subsequent 2,048-world run used the same 600 updates, seed, one-tick
schedule and overlapped sampling. The compiler retained sparse updates
through inlined gathers. The actor skipped unused activation writes during
prediction and used per-block scratch for the input gradient. The run
reached update 400 in 469.026 s and update 500 in 588.316 s. Training
through final exports took **710.062 s** (110,755 learner steps/s,
1.140× the 809.369 s NablaEngine run). The sum of the update timers
was 709.091 s. All 600 non-timing rows, final actor, critic and EMA weights
and all six checkpoint files matched the preceding 769.435 s run byte for
byte. The same single-seed and host-load caveats apply.

That measurement used the original replay storage and recomputed actor
products. Newly generated task modules store one 93-value observation per
row and reconstruct ten frames when drawing a sample. Nine extra rows
preserve the oldest history across eviction. They are never sampled as
extra transitions. At 2,048 worlds and 1,000 logical slots, replay storage
falls from 1,000 × 1,101 to 1,009 × 264 floats per world, saving 6.37 GiB.
Earlier task modules still select the original layout.

With a newly generated regression module, also measure the cost of keeping
the actor's packed matrix products until the reverse pass. This option
spends additional device memory to skip matrix multiplications while the
weights are fixed. Include both candidates in the scheduler input.

```bash
train_carry "$out/prices/recompute-2048" 2048 --probe-updates 5 \
  --record-execution --checkpoint-span 1
train_carry "$out/prices/products-2048" 2048 --probe-updates 5 \
  --record-execution --checkpoint-span 1 --cache-products
```

A 17-update check with compact replay and cached products agreed with
the first 17 non-timing rows of the full run. This short check does not
cover eviction. The replay unit test exercises resets and multiple wraps
with 3, 8 and 1,000 logical slots.

### Price replay for individual actor layers

Use one full-retention control per world count. The control supplies
whole-update time and peak memory from a run outside the profiler.
Separate Nsight Systems traces supply the cost of recomputing hidden
layers and restoring values at boundaries. Keep the device, binary
images, launch arguments, optimizer and seed fixed across these runs.
The scheduler compares complete updates including rollout and learning.

For the reference actor, mask bits 0–3 address the encoder and bits 5–8
address the decoder. A set bit recomputes that layer. Bit 4 is the latent
projection and stays outside the choice. Probe masks 0, 495, 165 and 330
to cover full retention, full replay and both alternating patterns. For
other widths, number the layers in forward order, skipping the latent
index. Start both alternating patterns anew at the decoder.

```bash
base="$out/activation"
mkdir -p "$base/controls"
prices=()
for n in 4096 4608; do
  control="$base/controls/c$n"
  traces="$base/ns$n"
  mkdir "$traces"
  opts=(--worlds "$n" --updates 600 --batch 16384 --seed 0
        --physics "$out/adjoint/carry.cubin" --task "$out/clip"
        --fit "$out/regression/fit.cubin" --targets "$out/projection/targets.cubin"
        --cublas "$CUBLAS" --record-execution --cache-products
        --checked-input-slice --checkpoint-span 2 --probe-updates 5)
  cargo xtask verify cuda-g1-train "$control" "${opts[@]}"
  for mask in 0 495 165 330; do
    nsys profile --trace=cuda --cuda-graph-trace=node --sample=none \
      --cpuctxsw=none --export=sqlite -o "$traces/m$mask" \
      cargo xtask verify cuda-g1-train "$traces/r$mask" "${opts[@]}" \
        --recompute-mask "$mask"
  done
  cargo xtask compute activation-costs --control "$control" --traces "$traces" \
    --sqlite sqlite3 --output "$base/prices$n.toml"
  prices+=(--activation-costs "$base/prices$n.toml")
done
cargo xtask compute schedule --input "$base/controls" --worlds auto \
  --memory-mib 20000 --reserve-mib 1000 "${prices[@]}" --output "$base/selection.toml"
```

Choose counts for which full retention fits the profiling device. The
last command asks which plan fits a smaller 19,000 MiB working budget.
Use `--worlds 4096` to hold the world count fixed. Repeat the price
argument for each measured control. Keep all three files in each
control directory, including `actor-shape.toml`. The trainer records
the goal, history and latent dimensions in `[ports]`. Older manifests
without this section use the original carry dimensions.

The extractor checks deployment identity, observed training outputs,
launch order, warmed timing and the recorded actor. It reserves the
largest memory discrepancy seen on the four profiled layouts. The
`activation_choices` entries show the optimal recompute mask as layer
indices and the extra time for forcing each layer to the opposite choice
while reoptimizing the rest. A projected plan still needs a live allocation
check and an independent measurement, especially near a memory limit.

In a test at 4,608 learners with a joined span of two, five memory
limits from 18,150 to 21,100 MiB and a 32 MiB reserve selected masks
493, 173, 33, 13 and 1 in order of increasing capacity. The predictions
overestimated the eight warmed update durations by 2.46% to 3.22%.
All nine non-timing rows in each validation probe agreed with the
full-retention control. These checks cover the measured actor and widths.

### End-to-end carry measurements

The following training runs used the same task, seed 0, horizon 64, 600
updates and one collector per learner. Training time includes the reverse
sweep, actor and critic fitting, logging and final weight exports. The
frozen reference is the 2,048-learner run above. Independent scoring used
the reference evaluator on all six saved averaged actors.

| Implementation | Learners | Training s | Learner steps/s | Successes at 500 | Successes at 600 |
| --- | ---: | ---: | ---: | ---: | ---: |
| NablaPO on NablaEngine | 2,048 | 809.369 | 97,166 | 255 | 255 |
| Compact replay with cached products | 2,048 | 704.415 | 111,643 | 255 | 254 |
| Batched reward gradient and narrower actor pullback | 2,048 | 619.214 | 127,005 | 255 | 254 |
| Wider deployment before narrowing the actor pullback | 3,840 | 1,052.281 | 140,130 | 215 | 251 |
| Compact state and per-root factors | 2,048 | 605.571 | 129,866 | 255 | 254 |
| NablaPO on NablaEngine, async allocator | 2,560 | 995.318 | 98,767 | 255 | 256 |
| Compact state, per-root factors and ordered contact folds | 2,560 | 666.863 | 147,412 | 256 | 255 |
| Split reverse, preloaded panels and normalized fit replay | 2,560 | 544.000 | 180,706 | 256 | 255 |
| Grouped contact candidates and bounded reciprocal square roots | 2,560 | 501.567 | 195,994 | 256 | 255 |
| Compact state and per-root factors | 4,096 | 952.869 | 165,066 | 255 | 252 |
| Compact replay frame and checked actor input slice | 4,096 | 891.373 | 176,454 | 255 | 252 |
| Joined reverse pairs | 4,736 | 937.827 | 193,919 | 254 | 254 |
| Separate reverse stages | 4,736 | 847.100 | 214,688 | 254 | 254 |
| Grouped contact candidates and bounded reciprocal square roots | 4,800 | 771.761 | 238,830 | 256 | 253 |
| Mapped replay archive | 5,632 | 901.635 | 239,863 | 253 | 254 |

The narrower pass keeps only the latent columns required by the decoder
during fitting. The regression still consumes the entire primal input for
the weight derivative. A frozen policy can retain bfloat16 hidden products
and binary32 row moments or recompute them. Temporary optimizer storage can
reuse expired physics checkpoints. Generate fresh modules before testing
these choices. To reproduce the schedule used for the 619.214 s run, use

```sh
train_carry "$out/learner-2048" 2048 --checkpoint-span 2 --cache-products
```

At 2,048 learners, this run completed 78,643,200 transitions at **1.307×**
the reference rate. The averaged actor at update 500 was written at
513.134 s. Its final full-clip return at update 600 was 0.96243. All six
checkpoints, final actor, averaged actor, critic and non-timing metrics were
byte-identical to the 769.435 s native run. This agreement is between
Rumoca implementations. The engines do not follow identical learning
trajectories.

Increasing the batch changes the number of examples seen per update.
The 3,840-learner run completed 147,456,000 transitions. It reached
256/256 successes at update 300 and then dropped to 217 and 215 before
recovering to 251. This is evidence for capacity and throughput, with
no guarantee of faster or more stable learning. Each number is a single
run on a shared workstation. Repeat across seeds and alternate engines
on an idle system before drawing population-level conclusions.

A subsequent Nsight Systems capture of four warm updates with 2,048
learners attributed 235.4 ms to physics forward and recording, 137.2 ms
to physics reverse, 229.8 ms to actor fitting, and 43.5 ms to critic
fitting per update. The actor forward and reverse stages including action
projection cost 152.9 ms. Task forward, task reverse and the batched reward
pullback cost 160.3 ms together. Kernel sums exclude setup, idle gaps and
host work. The full trainer clock above includes the time between kernels.

The per-root runs used the ordered pullback, four 5 ms ticks per action
and a capacity of 40 stored contacts per tick. Above the capacity the
reverse sweep regenerates the contacts. The limit does not remove
constraints. To reproduce the settings, build the physics module with
`--pullback --pack-root-q --contact-cache 40` in place of
`--pullback --retain-contacts`, rebuild the task against it, then run

```bash
train_carry "$out/compact-2048" 2048 --checkpoint-span 2 --cache-products
train_carry "$out/compact-2560" 2560 --checkpoint-span 2 --cache-products
train_carry "$out/compact-4096" 4096 --checkpoint-span 2 --cache-products
(
  unset XLA_PYTHON_CLIENT_MEM_FRACTION
  export XLA_CLIENT_MEM_FRACTION=0.856 XLA_PYTHON_CLIENT_PREALLOCATE=false
  export XLA_PYTHON_CLIENT_ALLOCATOR=cuda_async
  cargo xtask verify nabla "$NABLAPO" "$out/reference-2560" --python "$NABLAPO_PY" \
    hoi --clips "$OMNIRETARGET_DIR" --learners 2560 --collectors 2560 \
    --updates 600 --seed 0
)
```

At 2,048 learners the compact run reproduced all 600 non-timing rows
and nine weight files of the first native run and achieved **1.34×** the
same-width reference throughput. Its first checkpoint above 90% success
was update 400 at 401.950 s. The corresponding reference checkpoint took
527.103 s. At 2,560 learners both engines processed 98,304,000 transitions.
The earlier ordered run achieved **1.49×** throughput, with 0, 0, 88, 254, 256 and 255
successful evaluations. NablaPO scored 0, 0, 0, 197, 255 and 256. The
first evaluation above 90% was at 443.602 s for Rumoca and 832.902 s
for NablaPO. Checkpoints are 100 updates apart, so these are observation
times. The 4,096-learner run processed 157,286,400 transitions and
scored 0, 0, 0, 253, 255 and 252 successes. Its final full-clip return
was 0.96280 and its mean box position error was 24.7 mm. The throughput
ratio of **1.67×** compares 4,096 native learners with 2,560 reference
learners. It compares capacity choices on one card, with different
transition counts and different replay populations.

The compact 2,048 and 4,096 runs used the per-root factors and task
layout available at `1d886e796`. The earlier 2,560 run also used the ordered
contact reduction in `ba7ebf34b`. These runs
predate the smaller replay frame and checked actor input slice.

At the same 2,560 learners as the fastest measured reference, the
deployment at `772718763` used split reverse launches, contact prefetch,
preloaded triangle tiles, cached rollout products and normalized network
replay. Use `--checkpoint-span 0 --cache-products --checked-input-slice`
with the per-root, 40-contact build. A fresh seed 0 run took 542.013 s
in the learner and 544.000 s including exports, **1.83×** the reference
throughput. All six averaged policies, the final actor, critic and
average, and all 600 rows of training metrics excluding timing matched
the earlier 2,560-learner run exactly. Independent evaluation found
254 successes at update 400 (356.208 s to save), 256 at 500, and 255
at 600. The final full-clip return was 0.96407 with 23.3 mm mean box
position error. The short probe averaged 200,034 transitions/s and
overestimated the sustained rate by 10.7%.

### Compare reverse implementations at a fixed width

The 4,736-learner runs used the same compact state, contact capacity
of 40, cached products, checked input slice and actor architecture.
Each processed 181,862,400 learner transitions. Running the dual and
gradient stages separately saved 90.727 s over joining two reverse
steps, a **10.7%** increase in throughput. All 600 rows agreed exactly
after excluding the duration and rate columns. All six intermediate
averaged actors, the final averaged actor, actor and critic agreed
byte for byte. The final averaged actor SHA-256 was
`32c03334acdafd22e12bd57779decfe5fc0949ed50c5eb78e12b36b5a896ede0`.

The reference evaluator scored 0, 0, 20, 255, 254 and 254 successes out
of 256. The first checkpoint above 90% was written at 565.723 s for
the separate stages. The final full-clip return was 0.96486, with
23.9 mm mean box position error. The **2.17×** rate compares two
tested widths on this RTX 3090, 4,736 for Rumoca and 2,560 for NablaPO.
It does not predict the ratio of times to a successful policy. These
are single seed measurements. The two 4,736-learner runs used
separate builds with `max_span = 4` and `max_span = 0` respectively.

For new measurements use the carry deployment with `include_split = true`
to time both implementations from the same build. The following example
uses the uninstrumented whole-update clock. Choose widths that fit the
available device memory. Use a fresh directory for every probe.

```bash
mkdir "$out/reverse-prices"
for n in 4096 4608 4736; do
  for span in 0 2; do
    train_carry "$out/reverse-prices/n$n-s$span" "$n" --probe-updates 9 \
      --record-execution --checkpoint-span "$span" --cache-products --checked-input-slice
  done
done
cargo xtask compute schedule --input "$out/reverse-prices" --measured-only \
  --memory-mib 22846 --reserve-mib 128 --worlds auto --output "$out/reverse.toml"
cargo xtask verify cuda-g1-train "$out/selected" --execution-plan "$out/reverse.toml" \
  --physics "$out/adjoint/carry.cubin" --task "$out/clip" --fit "$out/regression/fit.cubin" \
  --targets "$out/projection/targets.cubin" --cublas "$CUBLAS" --updates 600 --seed 0 --batch 16384
```

The original split-only search timed eight warmed updates at each width.
It selected 4,736 learners with a measured process footprint of
23,358,078,976 bytes and estimated 221,810 learner steps/s. The full loop
averaged 215,291 steps/s before logging and exports. Reserve memory for
the desktop, any viewer and unrelated GPU jobs before choosing a width.

A separate calibration of a single module containing both implementations
reproduced the corresponding full runs' first nine non-timing rows at
2,560 and 4,736 learners. The split implementation delivered 187,869
and 224,307 learner steps/s, respectively. A joined span of two delivered
176,662 and 207,644. At 4,736 learners, spans one and four delivered
210,415 and 206,542. These figures exclude the first update and exports.

### Throughput and time to a successful checkpoint

With the deployment at `a78405608`, group the box contact candidates
by narrow phase, restore the original hit ranks and enable the
positive-floor reciprocal square root lowering. For the commands above,
probe 2,560, 4,096, 4,608, 4,736 and 4,800 learners with `--checkpoint-span 0`.
All nine non-timing rows at each count agreed with earlier measurements
at that count. The scheduler selected 4,800 learners with 23,647,485,952
resident bytes on the RTX 3090. The eight warmed updates predicted
243,681 steps/s. The full 600 updates took 769.883 s in the learner
(239,413 steps/s) and 771.761 s including logging and exports
(238,830 steps/s). This is a **2.42×** aggregate throughput ratio against
the measured 2,560-learner NablaPO baseline. The two runs processed
184,320,000 and 98,304,000 learner transitions respectively.

Scoring the six averaged policies with the upstream evaluator gave
0, 0, 0, 255, 256 and 253 successes out of 256. All 256 stayed upright
at update 600 with a full-clip return of 0.96134, 27.1 mm mean box error
and 17.1 degrees mean peak orientation error. The first checkpoint above
90% success took 513.691 s, compared with 832.902 s for NablaPO. At this
checkpoint cadence the 2,560-learner Rumoca run reached the same threshold
sooner than the higher-throughput 4,800-learner run. Both the throughput
and learning comparisons are single-seed observations. The final averaged
actor SHA-256 was
`0afe03bc2fabd051526e91fa8b1a796d36950dbe44e38378b9b4eeb722fcb3a0`.

### Match learner count or maximize aggregate throughput

With the same physics and fit modules, seed 0 and **2,560 learners** on
both engines, the Rumoca learner took 499.682 s (196,733 transitions/s).
Including logging and exports it took 501.567 s for 98,304,000 transitions,
**1.98×** the throughput of the 995.318 s NablaPO run. The first saved
policy above 90% success took 333.712 s versus 832.902 s. All 600 rows
excluding the timing columns and all nine weight files matched the
previous 544.000 s Rumoca run byte for byte. The upstream evaluator again
scored 0, 0, 88, 254, 256 and 255 successes out of 256. The final averaged
actor SHA-256 was
`51150f474a8e72d58e942b183e02d2c66c5d39a447cae0815a2e6b477dc4eb9e`.

At `e255487d0`, we also let the scheduler consider keeping the replay
archive in mapped host memory. This requires explicit consent for both
the search and the run. Choose probe counts and budgets for your machine.
Here the GPU budget includes a 256 MiB reserve for other GPU clients.
The host limit covers the mapped archive alone.

```bash
mkdir "$out/placement"
probe_carry() {
  train_carry "$out/placement/$1" "$2" --probe-updates 9 --record-execution \
    --checkpoint-span 0 --cache-products --checked-input-slice "${@:3}"
}
for n in 4096 4736 4800; do probe_carry "device$n" "$n"; done
for n in 4096 4736 4800 5120 5376 5504 5632; do
  probe_carry "mapped$n" "$n" --mapped-replay
done
free_mib=$(nvidia-smi -i 0 --query-gpu=memory.free --format=csv,noheader,nounits)
cargo xtask compute schedule --input "$out/placement" --measured-only --worlds auto \
  --memory-mib "$free_mib" --reserve-mib 256 --mapped-replay --host-memory-mib 4096 \
  --output "$out/placement.toml"
cargo xtask verify cuda-g1-train "$out/by-throughput" --execution-plan "$out/placement.toml" \
  --physics "$out/adjoint/carry.cubin" --task "$out/clip" --fit "$out/regression/fit.cubin" \
  --targets "$out/projection/targets.cubin" --cublas "$CUBLAS" --updates 600 --seed 0 \
  --batch 16384 --mapped-replay
```

The eight warmed updates at the selected 5,632 learners predicted
245,618 transitions/s. The probe used 23,433,576,448 GPU bytes and
3,955,150,848 mapped host bytes. At a 3,200 MiB host limit or with
mapping disabled the scheduler selected 4,800 learners on device.

At 5,632 learners the 600 updates processed 216,268,800 transitions in
899.329 s (240,478/s), or 901.635 s including exports (239,863/s).
The aggregate rate was **2.43×** the best measured reference. Its 0.43%
difference from the 4,800-learner result is small enough to warrant
repeated trials. The two widths also train on different numbers of
examples. The evaluator scored 0, 0, 234, 234, 253 and 254 successes out
of 256. The first checkpoint above 90% at this width took 447.934 s.
All 256 stayed upright at update 600, with a full-clip return of 0.95855,
27.7 mm mean box error and 17.1 degrees mean peak orientation error.
The final averaged actor SHA-256 was
`05cf0d1fe7f7c5c8644f9c7484417403721d50a50317debaa0b5165ec6470fca`.

### Reuse and validate the generated modules

Use an absolute path to a trusted local `--build-cache` with
`cuda-g1-carry` and `cuda-g1-hoi`. Both stages can reuse unchanged inputs
when the output directory moves. The CUDA key includes the toolchain,
options and preprocessed source. The Modelica key covers the compiler,
sources and target. Keep the uncached build as the control. One carry
module took 76.18 s to build cold, including 6.22 s to emit CUDA. Two
rebuilds into new directories took 0.86 s and 0.55 s and produced
byte-identical modules. `--split-compile` is a separate NVCC option.

The current replay buffer saves three gravity components with each state
and reconstructs joint positions, rates and gyro values using the goal
encoder. On a new run, add `--checked-input-slice` to compare a smaller
input pullback against the full cuBLAS product. The optional probe checks
the live columns on the device. It requires compatible reduction settings
and excludes split-K joins. Keep a full-width control when changing the
library, precision or target. The probe checks sampled values and does
not prove equivalence on every input.

### Check the normalized network kernels

For eligible layers the fit keeps one BF16 product per channel and three
FP32 moments per row. The backward pass recomputes the normalized value
and activation slope from these inputs. It preserves the forward
rounding point and the order of the channel sums. A layer that cannot
use the same reduction order, or a module without the replay kernels,
uses the stored FP32 values. This placement is independent of the
`--cache-products` choice for the frozen rollout.

To compare two trusted builds, generate the regression module from each
checkout with the same compiler, GPU architecture, Modelica operators and
CUDA toolchain. Give each invocation a fresh output directory.

```sh
cargo xtask verify cuda-action-targets "$out" --stage regression \
  --compiler "$RUMOCA" --nvcc "$(command -v nvcc)" --arch sm_86
```

In the candidate checkout set `old` and `new` to those two absolute
directories. The device test checks 23 shapes including partial warps,
unaligned widths, signed zeros and cancellation. It compares the actual
output bytes with two different initial memory patterns. It covers
individual operators. Check the weights and training traces separately.

```sh
RUMOCA_FIT_REFERENCE="$old/fit.cubin" RUMOCA_FIT_CANDIDATE="$new/fit.cubin" \
  cargo test --locked --profile msl-fast -p rumoca-exec-cuda \
  --example g1_adjoint -- --ignored --exact \
  actor_regression::normalized::device::normalized_kernels_match_original_bits \
  --nocapture
```

### Cost of the dense networks

A separate Nsight Systems capture with 4,096 learners and cached hidden
products averaged 690.1 ms for physics and its pullback, 619.7 ms for
actor and critic stages including projection and replay, and 203.9 ms
for the task and reward stages. These are kernel sums per update over
four warm updates. Checkpoint writes and host work are outside the sums.

For an arithmetic budget, count a multiply and an add as two operations.
Each dense layer with dimensions `m × k × n` contributes `2mkn` per
product. Count only the required columns of the input gradient when a
layer concatenates latent values and constant observations. For example,
with a checked 106-column goal pullback and padded 992-column history
splice, the rollout actor costs 4.99 TFLOP forward and 4.07 TFLOP
backward per update. Eight policy batches of 16,384 add 6.26 TFLOP.
Critic replay and five passes of value fitting add 1.77 TFLOP. At the
[GA102 reference rate, Appendix A](https://gcp-cdnx.nvidia.com/content/PDF/nvidia-ampere-ga-102-gpu-architecture-whitepaper-v2.pdf#page=44)
of 71 dense BF16 TFLOP/s with FP32 accumulation, those products alone
represent about 241 ms of arithmetic. This estimate excludes physics,
data movement, activation functions, normalization and optimizer math.
The optimizer adds approximately 0.98 TFLOP in FP32 matrix products for
its five Newton–Schulz iterations. Actual clocks, operand types, alignment
and algorithm choice affect sustained throughput.

### Scheduling diagnostics

Two warmed updates per node-level Nsight Systems trace gave the following
costs. Linear interpolation uses the 1,024- and 2,048-world traces to
predict the separate 1,536-world trace. Times are summed GPU kernel
milliseconds per update. The total includes smaller stages omitted here.

| Stage | 2,048 measured | 1,536 predicted | 1,536 measured |
| --- | ---: | ---: | ---: |
| Actor fit | 270.2 | 269.3 | 270.6 |
| Physics forward and record | 243.5 | 195.9 | 200.1 |
| Task reverse | 169.0 | 155.1 | 154.9 |
| Physics reverse | 138.9 | 105.1 | 105.9 |
| Projection and actor reverse | 130.6 | 95.1 | 89.2 |
| Actor replay and critic | 85.5 | 65.7 | 74.6 |
| Actor forward | 80.1 | 62.1 | 77.4 |
| Task forward and record | 71.6 | 68.6 | 66.0 |
| Critic fit | 42.8 | 33.2 | 32.6 |
| Total | 1,239.6 | 1,055.6 | 1,076.3 |

A separate uninstrumented search compared six schedules at 1,024 and
2,048 worlds. It varied the physics module, contact storage, direction
parallelism and scalar task block width. It predicted 90,299 steps/s at
1,536 worlds. A single validation pass gave 10.88% mean absolute timing
error and a 14.32% penalty versus the fastest measured candidate. Taking
the median of three passes in different orders, including the first,
gave 87,476 steps/s for the selected candidate, the fastest median.
Mean absolute percentage errors across the six schedules were 2.73% for
time and 0.13% for memory. All six produced identical logged rewards,
terminations, active counts and losses within each width over five updates.
These results test interpolation on one training graph. They leave
unseen graph structures and other GPUs untested.

### Device timing model

For a separate test of the device model, collect three independent
measurements of the CUDA map probes. Fit once and reuse that fit for
the other two measurements.

```sh
for run in 1 2 3; do
  cargo xtask compute identify --device cuda --compiler "$RUMOCA" \
    --nvcc "$(command -v nvcc)" --output "$out/device-$run" --repeats 11
done
cargo xtask compute fit --input "$out/device-1" --output "$out/fit" \
  --compiler "$RUMOCA" --diagnostics --test \
  --replay "$out/device-2" --replay "$out/device-3" \
  --modelica examples/benchmarks/cuda_map_stages/RowPipeline.mo --worlds 2048
```

The RTX 3090 measurements used 112 workloads for fitting and 48 for
validation. Validation selected the hybrid model. The following ranges
are from scoring the same 120 held-out workloads three times. The last
column compares the selected layout's time with the fastest measured
layout for each workload, using the geometric mean.

| Estimator | Mean absolute percentage error | 95th percentile error | Time above fastest |
| --- | ---: | ---: | ---: |
| Parametric | 5.27–5.49% | 16.00–17.01% | 1.16–1.28% |
| Neural | 34.56–34.81% | 83.91–84.59% | 10.70–10.82% |
| Hybrid | 5.17–5.39% | 15.67–16.51% | 1.13–1.23% |

The updated resource model accounts for multiple strided teams in one
warp. In [paired tests](../../../compute_identification/protocol.md) the
hybrid's advantage over the revised parametric model was inconclusive.
The probes cover regular maps. They do not validate predictions for
arbitrary Solve IR graphs. The complete carry schedule uses direct
update timings for each candidate and interpolates across world counts
when requested. Measure the full graph again after changing the workload
or hardware.

## Timing foot contact candidates

To measure foot guards without modifying the benchmark trajectory, add
`--time-guards` to the `cuda-g1-carry --pullback` build. With that build
available, replay the ordered capture with

```sh
cargo xtask verify cuda-g1-carry "$out/adjoint" "$out/held" \
  --replay --pullback --time-guards
```

[G1FootGuards.mo](../../G1FootGuards.mo) uses the saved poses at 0, 5, 10,
15 and 20 ms to reconstruct both endpoint heights and vertical velocities
of 14 foot capsules. Each window has 73,472 endpoint intervals across
2,624 actions. The diagnostic times a sign test, a Hermite crossing search
and a search preceded by a Bernstein hull exclusion. The latter two must
agree on candidates and regular crossings. A separate binary64 check
evaluates the residual at each reported time.

On the RTX 3090 the median across 41 measurements for the 20 ms window
was 4.90 µs for signs, 9.22 µs for crossing search and 9.47 µs with the
exclusion. Reconstructing each endpoint batch from a pose took another
102–104 µs. The exclusion skipped 70,384 searches. There were 2,962
candidate intervals including 78 with matching endpoint signs. Five
candidates were not regular. Across all five windows the largest residual
was below 0.1 µm.

Comparing the long cubic with the union of the four short sign tests gave
2,948 positive in both, 74 only in the short tests and 14 only in the
long cubic. The poses can already include a contact response. This
retrospective test cannot supply the incoming flow needed for the event
time derivative. Keep the four physics ticks for the comparison.
The [isolated contact example](../../../contact_sensitivity) checks
event-time derivatives separately against an analytical solution.

### Distinguish step error from crossing time error

Use a new build directory. The following command compiles four copies of
the same Modelica dynamics with different step sizes. The optional replay
runs the check again without rebuilding the modules.

```sh
cargo xtask verify cuda-g1-carry "$out/rates" "$out/held" \
  --compiler "$RUMOCA" --msl "$MSL" --nvcc "$(command -v nvcc)" \
  --pullback --retain-contacts --time-guards --step-study
cargo xtask verify cuda-g1-carry "$out/rates" "$out/held" \
  --replay --pullback --time-guards --step-study
```

Each of the 2,624 actions starts from the same state at all rates. It
holds the command for 20 ms and propagates the same terminal cotangent.
The check reconstructs the hinge position updates with the requested
tick duration and compares the four-tick state and pullback bit for bit
with the ordered capture. The 16-tick result is a **numerical reference**.
Finite steps, compliant contacts and changes of solver branch can all
affect it.

| Physics tick | Ticks per action | Forward and reverse per batch | Box position error, p95 | Box velocity error, RMS | Command VJP relative L2 |
| --- | ---: | ---: | ---: | ---: | ---: |
| 10 ms | 2 | 2.80 ms | 0.898 mm | 0.0373 m/s | 10.52% |
| 5 ms | 4 | 5.47 ms | 0.368 mm | 0.0121 m/s | 4.80% |
| 2.5 ms | 8 | 11.36 ms | 0.124 mm | 0.0053 m/s | 1.90% |
| 1.25 ms | 16 | 21.49 ms | Reference | Reference | Reference |

Times are medians over 41 interleaved CUDA graph measurements on one
RTX 3090. They exclude guard extraction and training. The last column
uses the norm of the differences across all command components and
actions divided by the norm of the corresponding reference gradient.

The `same path` check keeps the 1.25 ms poses fixed and subsamples the
foot guards. The timing reference is linear interpolation in the first
fine interval with a sign change. At a 5 ms check period, 2,978 endpoint
intervals contained a sampled transition. Of these, 45 had matching signs
at the two ends. Hermite interpolation recovered 25 of those, missed 20
and reported 18 additional candidates. For 2,933 transitions detected
by both methods, the 95th percentile absolute time difference was 4.77 ms
when using the end of the interval and 0.145 ms using the first root.
Across the recovered and common candidates, 118 estimates lay outside
the first fine bracket. The summed median costs of four sign checks and
four screened searches were 18.46 µs and 27.39 µs respectively with
endpoint data already present.

The `screen` check instead integrates each trajectory at its own rate.
Of 1,314 actions with no candidate in the four-tick replay, 62 had a
sampled sign change in the 16-tick replay. Even among the 1,326 actions
with no sampled foot transition at the finest resolution the command
gradient error rose from 4.32% at 5 ms to 9.72% at 10 ms.
Contact timing alone is insufficient
to choose a safe larger step. These checks leave the training integrator
and the reverse equations unchanged.

## Follow-up work

- [ ] Add an optional event-aware contact integrator alongside the fixed-tick
  comparison. Keep the 20 ms control period. Bracket the first signed-gap
  zero crossing within a physics substep, locate it, and advance the remainder
  with the new contact mode. Differentiate the crossing time and propagate
  the resulting saltation update through the reverse sweep. Check the
  identity case when the vector field is continuous and there is no reset.
  Test flight, touchdown and lift-off with centered differences, distinguish
  grazing or simultaneous contacts, and track GPU divergence and cost.
  See [Andersson and Goppert](https://doi.org/10.3384/ecp20799) and
  [Kong et al.](https://arxiv.org/abs/2306.06862).

## Attribution

The Modelica task adapts the [NablaPO task equations](https://github.com/sailab-ai/NablaPO/tree/7519cca7154688844a46f1864e962f509298730f/src/nablapo/tasks/hoi)
by The NablaPO Authors under Apache-2.0. See [NOTICE](NOTICE) and the
[repository license](../../../../../LICENSE). See also
[Lu et al., ∇PO](https://arxiv.org/abs/2611.39503) and
[Lu et al., NablaEngine](https://arxiv.org/abs/2612.14423).
