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
