# Unitree G1 with a shared GPU learner

For G1 walking with simulator gradients and action targets, see the
[separate NablaPO joystick experiment](first_order/README.md).

Compare two implementations of forward dynamics inside the same training loop.
The task is a short flat-ground throughput test. It measures the effect of
changing physics while retaining the same learner, task, initial parameters,
sampling stream, resets and precision. It does not measure time to learn to
walk or gradient propagation through the simulator.

The [NablaEngine PPO benchmark](https://github.com/sailab-ai/NablaEngine/blob/ac6f419878f4da47dfe6859a8316b5a409fbd656/README.md)
also uses 4,096 worlds, 24 decisions and 20 optimizer steps. The controls
here hold Rumoca's learner constant. Matching these counts alone does
not reproduce the upstream training task or device.
[Lu et al. (2026)](https://arxiv.org/abs/2611.39503) also train through
the dynamics with ∇PO, a different algorithm. Comparing with that work
requires a backward pass and a common criterion for policy quality.

## What runs

[G1WalkingTask.mo](G1WalkingTask.mo) supplies joint targets, reset, observations
and rewards. The 29 targets are offsets from the home pose. Each command
lasts four 5 ms physics ticks with up to ten Newton iterations per tick.
Each environment receives a forward command of 0.5 m/s. Both runs use a
friction scale of one and zero torso mass-center displacement.

The same Rust CUDA runner calls either the split deployment of
[G1Tree.mo](G1Tree.mo) or the forward entry point of the pinned
[NablaEngine G1 implementation](https://github.com/sailab-ai/NablaEngine/tree/ac6f419878f4da47dfe6859a8316b5a409fbd656/src/nablaengine/g1_engine).
The external ABI requires a contact output buffer even when only the state
and counters are consumed. Its optional adjoint tape is disabled. The
reference library receives the constants that initialized its original JAX
capture. Use a local, trusted build. The benchmark checks the fixture,
device, shared library and constant block against the captured metadata.

We reuse the 32-input, 29-action actor and scalar critic from the AgiBot
learner test as a fixed **initialization**. They have hidden widths of 512,
256 and 128 with ELU activations. The joint semantics, reward, observation
mapping and physics come from G1. This is a deliberately controlled
experiment, separate from upstream imitation learning. No Python process
sits in either timed loop.

## Reproduce the test

Use the repository root in `nix develop .#ci-template-cuda`. Follow the
[reference setup](../robot-comparisons.md#reproduce-the-reference-runs)
for `ENGINE` and `ENGINE_PY`. Use the compiler, toolkit, MSL and library paths
in [the learner setup](../robot-rl.md#train-an-agibot-velocity-controller).
Complete its 32-world deterministic policy capture and
`cuda-mjlab-policy` build. The paths below refer to those outputs. The
recorded experiment used an RTX 3090, driver 595.71.05, CUDA 13.4.92 for
the physics and task, NVCC 12.9 for the learner and cuBLASLt 13.
Choose a fresh output directory each time.

```bash
out=$(mktemp -d)
NVCC="$CUDA13/bin/nvcc"
export CUDA_VISIBLE_DEVICES=0 XLA_PYTHON_CLIENT_PREALLOCATE=false
for n in 1 4096
do
  cargo xtask verify nabla "$ENGINE" "$out/states-$n" --python "$ENGINE_PY" \
    g1 --worlds "$n"
done
cargo xtask verify cuda-g1 "$out/trace" "$out/states-1" --compile-only \
  --compiler "$RUMOCA" --msl "$MSL_ROOT" --nvcc "$NVCC"
cargo xtask verify cuda-g1 "$out/forward" "$out/states-1" --check-only \
  --compiler "$RUMOCA" --msl "$MSL_ROOT" --nvcc "$NVCC" \
  --trace-build "$out/trace" --split --tiled --tree --parallel-build \
  --deployment examples/benchmarks/robot-training/data/g1-deployment.toml
cargo xtask verify cuda-g1-ppo build "$out/task" --compiler "$RUMOCA" \
  --msl "$MSL_ROOT" --nvcc "$NVCC"
```

For the later experiment E, substitute
`examples/benchmarks/robot-training/data/g1-jacobian-cache.toml` in the
forward build. For F, use that deployment and add
`--integer-deployment compact` to the same command. This lets the
compiler select the smallest signed cell that contains every entry
of a private Integer tensor with proven bounds. Inputs and outputs
keep their declared representation. Use a fresh forward directory
for each build.

Set `NABLA_SO` to the exact local shared object used by the external
capture. The experiment used `libdk_g1_sm_86_4427560748d173b970ad.so`
under `~/.cache/nablaengine/`. Compare its SHA-256 with `library_sha256`
in `states-1/provenance.tsv`. A different compiler or driver can produce
a different artifact. Use the one identified by your own capture.

```bash
for n in 4096 1
do
  cargo xtask verify cuda-g1-ppo study "$out/states-$n" "$out/task" \
    --nabla "$NABLA_SO" --rumoca "$out/forward" \
    --policy "$BUILD/mlp-replay" --initial "$BUILD/mlp-reference" \
    --cublaslt "$BLAS/libcublasLt.so.13" --samples 5 --updates 6 \
    --seeds 101,203,307,409,503,607,709,811 --output "$out/study-$n"
  cat "$out/study-$n/rates.tsv"
done
```

## Tune the solver

After capturing both batch sizes and building the trace above, choose a
fresh output directory for the tuner. Keep the published baseline unchanged.

```bash
cargo xtask verify cuda-g1 "$out/tuning" "$out/states-4096" --check-only \
  --compiler "$RUMOCA" --msl "$MSL_ROOT" --nvcc "$NVCC" \
  --trace-build "$out/trace" --split --tiled --tree --parallel-build \
  --deployment examples/benchmarks/robot-training/data/g1-deployment.toml \
  --tune 18 --tune-reference "$out/states-1"
```

The budget includes the baseline. On aligned compact rows the first
probes vary `jacobian_store_width` between 4, 2 and 1, skipping the
baseline. These change only the producer stores. Three probes then toggle
`uniform_control`, `fuse_update_fold` and their combination for the
single-warp consumer. When an alternative compiler bound exists the
next four probes test all four combinations at that bound. This separates
the effects of voting and fold placement from changes in register use
and spills. See the
[compute identification guide](../../../docs/user-guide/src/codegen/compute-identification.md#check-warp-control-and-register-use-together).

The next probes isolate `packed`, `sparse_panels` and `cached_panels`
in the mass product while holding launch settings fixed. The two sparse variants
share the same producer. They skip columns absent from every row in a
warp, using the parent table in the Modelica model. The cached variant
also retains the first panel's coefficients across Newton iterations.
All three keep the pivot order and the complete triangle for Cholesky.

The next control compares zero and twelve cached Jacobian groups under
`cached_panels`. The consumer can retain the leading mass triangle in
registers, use the freed shared memory for the contact Jacobian and read
any remaining groups from the exchange buffer. The same solve covers
both parts. Set `jacobian_groups` in `[cuda_maps.pair]` to an integer
from 0 (default) through 32. More cached groups can reduce residency.

Later trials combine the two stages' estimated costs and also test local
changes around the best checked plan. The estimator learns allocation and
duration relative to the first measured build. Its Modelica stage model
learns both signed differences and the magnitude of changes, including
jumps in the number of waves on the measured GPU. The graph timer sets
the total and the stage timers estimate the split. The estimator rejects
duplicate rounds and missing ticks. The fifteen choices include pivot grouping,
unrolling and requested residency for each stage, queue capacity, triangular
tile height, two work ordering fields, the mass product, compact store
width, warp control, update and fold placement and the contact cache size.
The last three affect only the consumer estimate. The search tests 0, 4,
8, 12, 16, 24 and 32 groups without rescoring the producer.

When separate changes to each stage both improve total graph time, the
tuner can test them together. It only crosses isolated measurements with
the same shared work order and exchange layout. A combined deployment
must pass the same state checks and time comparisons as every other
candidate.

For each fixture the tuner warms up the intact graphs for at least five
calls and 100 ms of device time per graph, capped at 4,096 calls. The
initial build runs alone for 63 timed calls. Every subsequent build
runs against that original binary in the same process. Both use the
same inputs, separate writable buffers and the same tick checks.
Each block of four launches runs the original, the proposal, the
proposal again and the original again. The tuner divides the sum of
the two proposal times by the sum of the two original times, then
takes the median of 32 such ratios. Alternating order helps control
for clock drift during a long search.

With `--parallel-build`, the producer and consumer compile concurrently.
Each compiler invocation optimizes one entry with `--split-compile=1`.
On the RTX 3090 toolchain, splitting optimization within a single
entry could change constant offsets and register assignments between
builds of identical CUDA. Check the two instruction SHA-256 lines when
repeating a build. They cover the resolved executable sections only.
Line information can change full cubin digests across build directories,
and matching instructions alone do not verify the parameter data or the
trajectory. Arithmetic reduction order is a separate runtime choice.

Inspect `graph.tsv` for the trial timings and `graph-control.tsv` for
the matching baseline timings and order. Each capture's `images.tsv`
identifies the compiled programs by SHA-256. The reader checks the
control against trial zero. Older recordings without paired measurements
use the ratio of separate medians. To compare two archived builds
directly, add `--timing-control path/to/first/build` to a
`--replay --profile-stages --check-only --split --capture DIR` command.

Smaller ratios in `measured.tsv` are faster. Only a checked plan with
no measured slowdown on any supplied case can replace the baseline in
`deployment.toml`. These timings cover forward dynamics. Rerun the
paired PPO test on independent inputs with the chosen deployment before
drawing training conclusions.

### Test launch occupancy separately from compilation

Add `--profile-residency` to the tuning command to test the reachable
producer and consumer block limits on the baseline. The sweep records
one row per CUDA graph replay in each fixture's `residency.tsv`. It
changes one limit at a time and leaves actions, block widths, register
allocation and world assignments fixed. Each variant must agree with the
reference at every tick. The search uses the fitted Modelica response to
rank limits on the best measured build in `residency-ranking.tsv`.

If the proposal changes a limit, the runner reuses that build and checks
the combined choice in `reserved/`. Each comparison takes two runs per
variant in opposite orders. A grid with no more blocks in total than
the requested ceiling needs no additional reservation. These unchanged
launches are listed as `identical` and have no vote in the timing test.
Over 32 such pairs, the geometric mean time
ratio across fixtures must favor the proposal at least 23 times, and
no fixture's median paired time ratio may exceed one. Inspect
`residency-cases.tsv` and `residency-verification.tsv` before deploying.
These repetitions check timing stability on this device. They cannot
establish generalization to other GPUs or policies. An unreachable
proposal leaves the existing launch in place. Omitting the flag
preserves the compile-only search space.

### Calibrate with a policy rollout

Short reference trajectories may exercise fewer simultaneous contacts than
a policy that trips or falls. Use a separate seed to sample the external
engine under the common learner. Keep the evaluation seeds out of this step.

```bash
cargo xtask verify cuda-g1-ppo run "$out/states-4096" "$out/task" \
  --nabla "$NABLA_SO" --policy "$BUILD/mlp-replay" \
  --initial "$BUILD/mlp-reference" --cublaslt "$BLAS/libcublasLt.so.13" \
  --updates 6 --seed 991 --capture "$out/calibration" --calibration-steps 6
cargo xtask verify cuda-g1 "$out/tuning-live" "$out/states-4096" --check-only \
  --compiler "$RUMOCA" --msl "$MSL_ROOT" --nvcc "$NVCC" \
  --trace-build "$out/trace" --split --tiled --tree --parallel-build \
  --deployment examples/benchmarks/robot-training/data/g1-jacobian-cache.toml \
  --integer-deployment compact --tune 18 --tune-reference "$out/states-1" \
  --profile-rollout "$out/calibration/intervals"
```

The first command disables timing. It selects the midpoint of each
equal-length segment of the run, retaining **all** worlds in order.
Here that gives zero-based intervals 12, 36, 60, 84, 108 and 132.
The capture includes the warm start, held command, physical parameters
and reference output before any resets. Set the sample count from 1 to
32, up to the number of decisions. The final `intervals.tsv` records
the width, length, seed and sample count.

The second command adds those batches to the primary reference, which
must have the same world count. Other widths keep their original fixtures.
For each sample, the diagnostic kernel must reproduce the recorded final
state and solver counters bit for bit. The split kernel must then match
all four diagnostic ticks before and after profiling. Only the original
three fixtures have external traces at every tick. To inspect a single
deployment instead of searching, pass `--profile-rollout` with
`--replay --check-only --split --trace-build "$out/trace" --profile-stages`
and a fresh `--capture` directory. Time the selected policy separately
with the paired study above.

### Replay schedule selection without a GPU

Use a recorded tuning directory to check how fast the optimizer can
select its next trial. The following example makes the baseline and
trials 1 through 7 visible to the search. The budget still includes
the four unseen trials.

```bash
cargo xtask compute replay-search --input "$out/tuning" \
  --output "$out/replay" --compiler "$RUMOCA" \
  --observed 8 --budget 12 --repeats 5
cat "$out/replay"/{choice,ranking}.tsv
```

The command compiles the estimator from the current Modelica and Rust
sources. After one warmup, each timed run starts a fresh process, reads
the selected prefix, refits the models, ranks the remaining options and
writes the proposal. It checks for identical choices across repeats.
`ranking.tsv` records elapsed nanoseconds, excluding compilation and GPU
measurements. The proposal in `choice.tsv` still needs a measured trial.
Compare it with `trial-008/knobs.tsv` from the original run to see if the
search made the same decision.

To check prediction accuracy, add `--score-remaining` to that command
and use a fresh output directory. After timing the search, the evaluator
fits one model per stage on the observed prefix, freezes both, then
reads trials 8 through 11. Every held-out schedule must be absent from
the prefix. Keep the same fixtures and GPU across the whole recording.

- `holdout.tsv` gives the predicted and measured time ratios relative to
  trial zero. The prediction sums both stage contributions. The measured
  ratio uses the complete graph and weights each fixture equally in log
  space. The compiled column repeats the estimate using the actual register
  count, shared and local memory and occupancy to isolate resource errors.
  Only the prediction with estimated resources enters the ranking.
- `holdout-resources.tsv` separates the prediction from the measured
  allocation for each stage. Check the resident block count as well as
  register error. One extra register can cross an allocation boundary.
  The two duration columns are fractions of the reference graph time.
- `holdout-summary.tsv` compares mean absolute percentage error with
  predicting no change. Check how often the order agrees for pairs of
  schedules and how much time the predicted winner loses to the fastest
  measured alternative. Ties count separately and the first minimum wins.
  The comparison is within the held-out set. The deployment still requires
  the per-fixture checks against the original baseline.
- `holdout-grids.tsv` repeats the prediction for each world count. The
  pooled prediction is for the combined workload. The grid prediction
  comes from fitting just the fixtures at that size on the same prefix.
  Both are frozen before reading any of the remaining measurements.
- `holdout-grids-summary.tsv` scores these two predictions against each
  size's measurements separately. The `pooled` rows show the cost at each
  size of choosing one schedule for the combined workload. The `grid`
  rows show which schedule an independent fit would pick. Lower average
  error can still lead to a slower choice. These diagnostics leave the
  search and its acceptance checks unchanged.

When an occupancy sweep is available, `residency-holdout.tsv` reports
predictions for the perturbations on each held-out binary using its
unrestricted stage costs and measured resources. The separate
`residency-holdout-summary.tsv` scores them by fixture and stage. The
chosen limit is shared across fixtures. Zero keeps the control. Regret
measures the percentage of extra time relative to the best measured
single-stage limit including the control. An unavailable choice gets
`NaN`. This diagnostic tests transfer after compilation and does not
replace the paired verification of the combined deployment.

Select the prefix size before inspecting scores. Replaying a search
measures transfer within its recorded candidates. Use independent runs
and seeds to evaluate a published deployment.

## Interpret the evidence

1. The runner checks a free and two contact inputs against the recorded end
   of the fourth tick before starting either learner. Use the
   [forward validation protocol](../robot-comparisons.md#g1-validation-protocol)
   for checks of each intermediate tick on the fixed replay.
2. For each seed, two untimed runs capture the 109 fields per world before
   any episode reset at each control boundary, plus learner tensors. The
   study requires identical sizes and digests. Each seed gets a separate
   `identical.tsv`. The raw captures are temporary. To retain one, use
   `cuda-g1-ppo run` with one engine, `--seed`, `--capture` and the same
   workload. The runner disables timing while saving a trace.
3. Separate fresh processes run both orders. Each sample restores the
   starting conditions and executes six successive updates. Each update
   includes 24 control decisions per world, returns, five epochs of four
   minibatches and the optimizer step in every minibatch. The host clock
   includes GPU submission and completion. It excludes graph setup,
   restoring the sample, six warmup updates, recording and validation.
4. `samples.tsv` links each duration to its verification manifest.
   `inputs.tsv` identifies the measured binaries and initial tensors.
   `rates.tsv` uses medians within each order and geometric means across
   orders and seeds. Confidence intervals resample entire paired seeds.
   Keep clock logs and report any competing activity. The 4,096-world
   fixture is the larger validated input. GPU capacity was not measured.
5. Check reward, falls, parameter changes and iteration flags in the logs.
   An identical trace can still be a poor policy. In these measurements
   both arms averaged two falls per world across the six updates.

See [the review data](../robot-training/README.md) for the two measurement
series. The independent MuJoCo Warp replay changed G1 contact membership,
so the G1 training table has no Warp ratio.
