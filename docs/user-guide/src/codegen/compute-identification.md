# Calibrate a CPU or GPU before deployment

For the optional Lab survey and `rumoca sim hardware`, see
[Choose hardware settings](../simulation/hardware.md).

The same equation can run faster with a different number of workers or a
different processor. Rumoca can time small workloads on your machine, fit a
cost model and use it to rank choices for a Modelica graph. This experimental
workflow estimates execution time. It cannot bound the worst case.

For a first run, [measure a workload](#measure-once), then
[estimate a graph’s cost](#price-a-graph-offline) from the saved results.
Those two steps share the same shell variables. Later sections are
separate experiments. A fit describes the hardware, software and workloads
used for calibration. Evaluate its recommendation on a held-out workload
before changing a deployment.

Choose the measurement that matches your decision.

| `--device` | Decision | What the probe measures |
| --- | --- | --- |
| `cuda` | How many lanes and threads should a map use? | Binary32 pointwise arithmetic at different batch sizes and launch layouts |
| `cpu` | Which cores and memory access patterns merit a closer look? | Linux CPU affinity, cache access and binary64 maps |
| `workstation` | Is moving a stage across the host link worthwhile? | Binary64 CPU and GPU maps, host memory access, uploads and downloads |

## Measure once

Run from the repository root. For CUDA, use the `nix develop .#ci-template-cuda`
shell on a machine with a working NVIDIA driver. Select the desired device
with `CUDA_VISIBLE_DEVICES`. Close competing workloads and keep the power
settings you expect to use in deployment. The following commands use a
compiler built from this checkout and a fresh directory for each result.

```bash
cargo build --locked --profile msl-fast -p rumoca --bin rumoca
RUMOCA="$(realpath "${CARGO_TARGET_DIR:-target}/msl-fast/rumoca")"
out="$(mktemp -d)"
cargo xtask compute identify --device cuda --compiler "$RUMOCA" \
  --output "$out/gpu" --repeats 11 --capture-only
```

The recording includes the hardware description and the raw measurements.
Keep the whole directory. Without `--capture-only`, identification also
writes a fit under `fit/`. To check compilation away from the device, use
`--compile-only --cuda-arch sm_86` in place of `--capture-only` for an
RTX 3090. A compile-only run has no timing evidence.

## Price a graph offline

Fit the recording and estimate two dependent maps in 64 copies of the
[RowPipeline example](https://github.com/CogniPilot/rumoca/blob/main/examples/benchmarks/cuda_map_stages/RowPipeline.mo).
The first map combines each row of a matrix. The second uses those results
and the original matrix. Both maps have 64 rows per copy.

```bash
graph=examples/benchmarks/cuda_map_stages/RowPipeline.mo
cargo xtask compute fit --input "$out/gpu" --output "$out/layout" \
  --compiler "$RUMOCA" --modelica "$graph" --worlds 64
```

Open `layout/summary.tsv` under the output directory. For each workload,
the slowdown is the measured time at the recommended layout divided by
the time of the best measured layout. A value of 1.05 means the choice
cost 5% extra time. Compare the geometric mean and the 95th percentile.
A small average error in nanoseconds can still select the slower layout.

The fit compares a fixed layout, a parametric predictor, a neural predictor
and a hybrid that learns the residual of the parametric estimate. Use
`model.toml` to inspect the selected method. The CUDA study uses the
clock and dispatch assumptions in
`examples/benchmarks/compute_identification/rtx3090.toml` by default.
Pass a numeric TOML file with `--profile` to change those assumptions.
The device measurements and the assumed operating point both matter.

Once you have selected a method on validation data, repeat the fit in a
fresh directory with `--test`. For example, reuse the acquisition above.

```bash
cargo xtask compute fit --input "$out/gpu" --output "$out/held-out" \
  --compiler "$RUMOCA" --test --diagnostics
```

Read the `Test` rows in `summary.tsv` to check prediction error and the
cost of the chosen layouts on unseen workloads. In `paired.tsv`, a
negative `time_delta_pct` favors the hybrid over the parametric model.
The 95% bootstrap interval resamples groups of related workloads together.
If it includes zero, these measurements leave the faster choice uncertain.
Using test results to retune the model would require a fresh test set.

For eligible maps the fit emits a `[cuda_maps]` table in `cuda_maps.toml`.
Review the table and merge its settings into your CUDA target's
`target.toml`. Keep the rest of the target, including its templates.
Recompute the table after changing the graph, batch width or device.
Measure the resulting program and check its outputs before using the
schedule. The probe does not time the full robot or its policy update.

### Use timing sensitivities to narrow the search

The default fit prices every candidate layout. To check whether a
shortlist is useful on a new GPU, rerun the RowPipeline example
in a fresh directory.

```bash
cargo xtask compute fit --input "$out/gpu" --output "$out/short" \
  --compiler "$RUMOCA" --modelica "$graph" --worlds 64 \
  --diagnostics --map-shortlist 3
```

For each eligible map this retains the baseline and proposes up to two
other layouts. The proposals use a timing gradient evaluated at the
baseline. The predictor then evaluates each retained layout at its own
thread count, occupancy and tail length. The selected layout always
has integer launch dimensions. A smaller list can miss a good layout
near an occupancy change.

* Compare `measured_ns / best_ns` by budget in `sensitivity.tsv`. With
  `--test` the separate test workloads appear in `sensitivity-test.tsv`.
  `search_ns` times ranking and scoring after the hardware descriptions
  for all candidates are available.
* In `map-sensitivity.tsv`, a negative `slope_ns` predicts a saving for
  the whole composition. Compare it with `change_ns`, the change after
  repricing all uses of the map and rescheduling. Both are estimates.
* `map-weights.tsv` gives the estimated duration's sensitivity to each
  fitted coefficient. The hybrid model exposes a separate residual head.

These files cover the compiler's eligible pointwise maps and their
single-stream compositions. A fixed layout requires no search. A raw
timing table has no fitted gradient. Keep the full search for that case.

## Choose forward or reverse differentiation

A loss gradient is a vector–Jacobian product (VJP) with a scalar seed of
one. For a function `y = f(x)`, a VJP returns `J(x)ᵀ v` for a supplied
output seed `v`. The caller supplies the same inputs and seed in either
mode. Reverse mode pulls the seed back in one sweep. Forward mode can
push each input coordinate through the function and take the dot product
of each result with the seed. Rumoca performs those contractions without
storing a dense Jacobian.

Solve targets that use `typed_pullback_call(id)` in their templates can
put this table in `target.toml`.

```toml
[differentiation]
mode = "auto"
```

With `auto`, the scheduler compares the work of the available checked
programs per function, including the number of input directions and
the contractions. A full policy with a scalar loss and many parameters
usually favors reverse. A local operator can make a different choice.
Use `"forward"` or `"reverse"` to require one implementation for testing.
A forced choice fails if its implementation is unavailable or exceeds
the workspace limit.

Use a measured pair for a specific retained function when launch
overhead, register allocation or memory traffic dominate the work count.
Here is an illustrative table for a target requesting one function.

```toml
[differentiation]
mode = "auto"
max_workspace_bytes = 4096

[[differentiation.costs]]
family = 3
forward_ns = 2200
reverse_ns = 2400
forward_bytes = 4608
reverse_bytes = 3072
```

The scheduler selects reverse here because only its workspace fits.
Times cover the **whole product**, including every seed. Count peak live
storage in bytes for the same invocation. Omit the byte fields together
when there is no limit. With a limit, every requested family needs both
estimates. Without one, missing time pairs use structural work estimates.
Recalibrate after changing the generated program, device, precision or
batch size. Numeric family IDs belong to one compiled call table.

Omitting the table preserves the original reverse program. Templates
using `typed_reverse_call(id)` always request that exact program. Changing
mode can change floating-point reduction order. Check the derivatives
and replay the whole trajectory before adopting a faster deployment.
The [G1 exercise](https://github.com/CogniPilot/rumoca/tree/main/examples/benchmarks/unitree_g1/first_order)
shows how to time both choices and validate the compiled selection.

## Tune a coupled pair of CUDA stages

The [G1 example](https://github.com/CogniPilot/rumoca/blob/main/examples/benchmarks/unitree_g1/README.md#tune-the-solver)
shows how to measure the stage that constructs a mass matrix together with
the stage that consumes it. This experiment fits its cost model on checked
runs of that specific graph. The chain probe above cannot predict how often
a contact solver will reuse a matrix.

The tuner measures a reference build before predicting changes. The
Modelica function `encodeStageContrast` compares a proposed schedule
with that build. It tracks register use, shared and local storage,
residency, and the waves needed to run the grid. A change from one wave
to two can matter even when the resource counts differ only slightly.
The model also learns how changes to tiling, pivot groups, work ordering
and the contact cache affect elapsed time. An unchanged schedule with
the same allocation has zero contrast, so its predicted time ratio is one
for any fit.

Timing individual stages inserts markers. `attributeGraphTime` therefore
uses the measured duration of the uninterrupted graph to scale the stage
observations. If only one stage changed, the fit holds the other stage's
contribution fixed when that gives a positive duration for both. Otherwise
it preserves the measured proportions. The two contributions are estimates
of where time went. Always check the complete graph on new inputs.

For an eligible tree deployment, `mass_product` in `[cuda_maps.pair]` selects
how each warp reads a symmetric mass matrix.

| Setting | Work per matrix–vector product |
|---|---|
| `packed` (default) | Read the stored triangle and its reflection for every column. |
| `sparse_panels` | Skip columns outside the combined structural support of the warp's rows. |
| `cached_panels` | Apply the same skips and retain the first panel's coefficients across iterations. |

The sparse settings require an ordered parent table and a producer that
checks the ancestry of the rows it writes. A branching tree can have zero
entries between limbs. A serial chain can keep every column. A warp that
owns even one fully coupled row still needs all columns. The factorization
keeps its full triangle because constraints and elimination can introduce
additional entries.

Check the generated register count and the measured time. Reuse can help
a long solve and cost more on a short solve. Include both batch sizes when
you need one target to serve both, then verify on separate inputs.

### Select where contact data lives

The optional `clamped_rsqrt = true` in `[cuda_maps]` specializes a
single-precision native reciprocal square root after a scalar maximum.
A positive, normal constant must be one of the maximum's operands. This
guarantees a positive normal input or positive infinity even when the
other operand is NaN. The result is normal or positive zero, so flushing
subnormals on that instruction cannot change a value. Checks, additional
operations in a wrapper and unknown bounds keep the usual lowering.
The option leaves the rest of the graph's floating-point behavior intact.

A cooperative producer can set `prefetch_pairs = true` in
`[cuda_maps.pair]` when the graph provides an ordered scene table.
The compiler checks every row before packing two 8-bit shape indices and
a 16-bit source index. Each lane fetches its next row while processing
the current one. This changes the storage and leaves contact order intact.

With a full prefix queue (`queue_batches = 0`), `group_box_contacts`
lets a warp evaluate capsule–box candidates together. The graph must
contain one floor–box pair. Each hit receives its rank in the original
sequence before assembly. Multiple endpoints of one pair stay together.
This can reduce branch divergence when different shape pairs share a warp.
It also adds work for the merge. Check both sparse and dense contact clips.

For a cooperative consumer, `preload_triangle = true` reads the lane
assignments once before the solver loop. This requires nonzero
`triangle_rows`. With `singleton_panel`, a group with a single contact
can use a separate distribution of its triangle across lanes. Zero
disables the alternative. A positive value sets the first panel width
in columns, up to the smaller of the support width and 32.

The reverse pass has three independent placement choices in
`[cuda_maps.pullback]` on a warp-cooperative deployment.

| Setting | Effect |
|---|---|
| `stage_branch` | Share branch information and direction values between lanes. |
| `local_body_loads` | Keep each body's covector in its owning lane. Requires `parallel_directions`. |
| `coalesce_translations` | Process adjacent active translation columns together for each root. |

Time the whole update when changing placement. A saved load may cost
registers or shared memory and reduce the number of resident blocks.
The [compiled stage experiment](https://github.com/CogniPilot/rumoca/tree/main/examples/benchmarks/compute_identification/footprint)
shows how to compare the predicted and measured effects offline.
When stages run in sequence and share deployment choices, pass
`--rank-serial` to `cargo xtask compute replay-footprint`. It ranks
complete builds together, so the winner cannot mix incompatible stages.
Use `--reference-grid` to reuse measurements from a different grid size.
Read the first unmeasured choice in `serial.tsv`, time that build and
retain the faster measured result. Overlapping kernels require a
separate end-to-end timing.

### Estimate triangular work from generated bands

The cooperative contact solver assigns each lower-triangle entry to one
lane. `triangle_rows` limits the number of row entries a lane visits per
column in a band. The compiler partitions the triangle under this limit.
Raising the limit can reduce the number of bands, or it can leave the
entire partition unchanged.

Each new tiled capture saves the kernel's declared triangle side in
`triangle.tsv`. The tuner runs the compiler's partition algorithm once
per candidate row limit. It keeps one representative for identical
partitions and prefers the original setting if it belongs to that group.
Different assignments with the same band count remain candidates.
The fit scales the band count by the count for one row per worker.
For example, a 16-column triangle with 32 lanes takes five bands at
one row per lane and two at three rows. Limits of four and five give
the same two-band assignment as each other. Zero retains the separate
untiled implementation.

Older captures without a side use the row limit as a proxy and keep
every choice. A study must use the same triangle extent throughout.
When scoring unseen trials, an alias of an observed partition with all
other settings unchanged counts as an observed schedule.

### Estimate traffic before combining adjacent stores

For a tree producer with a compact exchange, set `jacobian_store_width`
in `[cuda_maps.pair]` to 1 (the default), 2 or 4. The two vector widths
require cooperating producer and consumer warps and a row width divisible
by four. One lane writes the coefficients and column IDs for its own row.
The layout aligns each row, pads the last consumer read with zeros and
keeps the even and odd accumulation chains in their original order.

`Rumoca.Compute.Execution.warpSectors` counts requested, ideal and excess
sectors for one aligned instruction on consecutive active lanes. Supply
the lane count, transfer width, lane stride, first offset and sector size
in bytes. The function returns three negative values for an incompatible
alignment. For 32 lanes writing 64 bytes each with a 192-byte stride on a
device with 32-byte sectors, the model gives these totals per axis.

| Coefficients per store | Instructions | Requested sectors | Ideal | Excess |
|---:|---:|---:|---:|---:|
| 1 | 16 | 512 | 64 | 448 |
| 2 | 8 | 256 | 64 | 192 |
| 4 | 4 | 128 | 64 | 64 |

The fit uses the fractional savings for full rows as a feature. The
device profile supplies the sector size. The compiled layout supplies
the pitch. Partial rows, inactive lanes, cache hits and register pressure
affect actual time. A 75% reduction in store requests does not imply a
75% reduction in kernel time. If an older capture lacks the pitch the
search retains scalar stores.

### Check warp control and register use together

The cooperative pyramid solver can publish a shared loop decision with a
warp vote. Set `uniform_control = true` in `[cuda_maps.pair]` to try it
with one 32-thread consumer warp per block. The default is false. Only
bounds from the shared layout, warp-wide counters and solver decisions
use this option. Each lane still decides which entries it owns. A mixed
stop vote reports a solver error. The option leaves the reduction order
and the choice of deterministic or nondeterministic reductions intact.

A separate `fuse_update_fold = true` option feeds each updated value
directly to its lane's cost accumulator. The default is false. This
requires the tiled solver with a single 32-thread consumer warp per block.
Each lane visits its original entries in order. Reduction across lanes
still follows the update barrier. Older captures omit this flag
and retain the separate traversals.

The CUDA compiler can remove reconvergence checks after a vote. Reusing
updated values may save reads or increase the number of live registers.
Compare the four combinations of voting and fold placement at the
original consumer launch bound and with the alternative
suggested by the tuner. When starting with an explicit minimum the
alternative is no minimum. When starting without one the tuner tries
the next higher residency that can save a wave, if one exists. The
Modelica fit includes their interaction. Read `consumer_local`,
`consumer_registers` and `consumer_resident` beside `duration_ratio`
and `worst_ratio` in `measured.tsv` before selecting a deployment.

### Search register budgets separately from occupancy

A block count can change the compiler's register budget even if it
cannot save a wave. For example, eight and twelve 32-thread blocks on
an RTX 3090 permit up to 255 and 168 registers per thread respectively.
Both grids can finish in one wave for a small batch. The compiled kernels
can still differ in instruction count, local loads and stores.

The pair tuner keeps the compiler default, the supplied minimum, the
bounds where a wave can be saved, and one minimum per distinct register
budget. For a proposed block count, it rounds threads up to whole warps,
then divides those warps across the device's register partitions. Only
whole allocation units fit in the busiest partition. This limits the
predicted register count before the tuner estimates shared memory and
residency. The device profile supplies the allocation units and partition
count. See NVIDIA's [launch bounds](https://docs.nvidia.com/cuda/cuda-programming-guide/05-appendices/cpp-language-extensions.html#launch-bounds)
for how the compiler uses these constraints.

An unroll request that spans a complete pivot band can change how
many live values the compiler keeps. For these requests with explicit
launch bounds, the model learns the mean fraction of the available
registers that the compiler used for that stage. It applies this
fraction to a new budget only after a matching observation. Partial
unrolls, default compiler settings and unobserved cases retain the
ordinary allocation estimate.

Check `measured.tsv` for the actual allocation and driver occupancy.
Shared memory can still lower residency. A register budget cannot
guarantee a speedup or validate a kernel's results.

### Tune active blocks on the compiled kernels

For the coupled launch, `min_blocks_per_sm` gives the CUDA compiler a
register budget through launch bounds. The runtime can also limit how
many blocks share a streaming multiprocessor (SM) while keeping the
compiled instructions fixed. Both settings are arrays in producer,
consumer order under `[cuda_maps.pair]`.

For example, keep `min_blocks_per_sm = [12, 12]` and add
`max_blocks_per_sm = [10, 0]` to the same pair. The runtime reserves
the smallest amount of dynamic shared memory that permits at most ten
producer blocks per SM. A grid of ten blocks or fewer already satisfies
this limit and needs no reservation. Zero leaves the consumer unrestricted.
Omit `max_blocks_per_sm` to use the original launches. The driver reports
an error if a required ceiling is unreachable within the kernel's existing
shared memory allowance.

Add `--profile-residency` to the G1 `--tune` command to identify these
limits on the GPU you will deploy to. Calibration varies one stage at a
time and records intact graph times. The Modelica model predicts the
change in graph duration from the number of waves, their final partial
wave, scheduler load and each stage's share of time. The tuner replays
the proposed pair and the original on the same binary. Check
`residency-verification.tsv` for the decision. Use the resulting
`deployment.toml` on a separate rollout before accepting a speedup.
Changing occupancy can change the order of floating-point atomics in
other graphs. This experiment requires bitwise replay on the supplied
fixtures and leaves the reduction algorithm unchanged.

### Choose how many reverse steps share a launch

A checkpointed recurrence can run several reverse steps in the same
warp when it owns every intermediate gradient and already has all the
inputs. Keeping gradients in shared memory can save transfers between
steps. It can also reduce the number of resident warps. Measure both
effects on the target GPU.

The G1 tracking deployment uses the following options for a four-step
interval. Each time is the cost of **one invocation** at the specified
batch size. Span zero prices both separate stages of one step.

```toml
[cuda_maps.pullback]
separate_contacts = true
max_span = 4
timings = [
    { worlds = 2048, span = 0, duration_ns = 159429 },
    { worlds = 2048, span = 1, duration_ns = 165505 },
    { worlds = 2048, span = 2, duration_ns = 305242 },
    { worlds = 2048, span = 4, duration_ns = 588868 },
]
```

With this table, the scheduler compares a single four-step invocation
(588,868 ns) with two two-step invocations (610,484 ns), four split
steps (637,716 ns) and other legal covers. It minimizes their summed
time once before graph capture. An unmeasured batch keeps the split
path. The table contains measurements from the RTX 3090 tracking
probe. The general map estimator has no calibration for this operation.

Use the schedule's `duration_ns()` to check the predicted total against
device traces from separate inputs. The tracking adapter prints
`checkpoint dynamics estimate` during setup when a measured schedule
is available. For a four-step plan, sum the reverse dynamics kernels
over all four ticks for each decision before taking the median. Exclude
the observation pullback, dispatch and learner from this comparison.
Check the end-to-end training rate separately.

For calibration, omit `timings` and set `max_span` to the width to test.
A zero width uses separate stages. A positive width normally joins
that many steps at a time and shortens the final span as needed.
Set `include_split = true` with a positive width to emit both
implementations for calibration. The G1 trainer checks the exported
kernels before graph capture and uses separate stages for an unpriced
batch when both implementations are available. Pass `--checkpoint-span 0`
or a legal positive span to time each choice on the same module.
The optional
`separate_contacts` setting keeps contact code in a device function
within the gradient kernel. Hold it fixed while comparing spans.
See `examples/benchmarks/unitree_g1/first_order/tracking.md` for the
replay checks and measurement procedure.

### Choose which forward results survive the backward sweep

A reverse sweep can keep solver factors and contact decisions in device
memory or reconstruct them by running the forward equations again. The
producer must first show that each interval can restart from its own
boundary and that both paths preserve the derivative and failure behavior.
Reserve the workspace for replay before assigning the remaining memory
to equal-sized records.

Check the arithmetic as well as the shapes. A policy can use rounded
weights in the rollout and the original weights when reconstructed for
differentiation. In that case, recompute the action with the original
random draw and rebuild the dependent physics before applying its
pullback. Preserve the rollout for training targets. One scratch record
can serve every decision in reverse order. The G1 runner labels those
measurements `rebuild = true` and prices them separately from saved
trajectories, even when the number of worlds and steps agrees.

Use `rumoca_phase_schedule::sequence::retention::Profile` to compare
implementations. Measure **complete, synchronized updates** for each
batch size and horizon. Include the cost of recording the forward pass.
One zero-record measurement supplies the common baseline. Add measured
prefix lengths for each candidate, including any interior points where
memory traffic or occupancy changes sharply.

For a given capacity the scheduler compares the measured points that fit
and the interpolated price at the capacity, if two measurements for the
same implementation bracket it. This finds the minimum of the piecewise
linear estimates in one pass over the samples. It never interpolates across
implementations, batch sizes or horizons. Equal prices favor less memory.
An unmeasured shape has no prediction.

When two kinds of saved values share a memory budget, use
`rumoca_phase_schedule::sequence::retention::Portfolio`. For example,
saving policy activation derivatives leaves less space for physics
checkpoints. Measure the whole update at several checkpoint counts
for **each** policy reservation, including zero checkpoints. Each
reservation gets its own timing curve because both kinds of writes
compete for cache and memory bandwidth. The scheduler subtracts the
reservation, fits a prefix into the remaining bytes, then compares
the predicted update times. By default it only considers measured
reservations.

If the second tape also consists of interchangeable, fixed-size records,
pass its record size and maximum legal count in `AuxiliaryPrefix` to
`Portfolio::select_with_auxiliary`. Only do this when both prefixes can
vary independently without changing the computation. For each pair of
adjacent reservations, the scheduler requires the same batch, horizon,
implementation and set of measured primary counts. Both reservations
must be whole numbers of legal records. It interpolates each primary
sample in the second dimension, then considers the resulting breakpoints
and the affordable end of the primary prefix. This scans the second
tape once per matching pair of curves, avoiding an exhaustive search
over both prefix lengths. The measured choices remain available.

For an example, see the G1 joystick update in
`examples/benchmarks/unitree_g1/first_order/README.md`. The options
`--checkpoint-mib` and `--checkpoint-profile` control the extra memory
budget and the calibration table. Set `--slope-mib` to collect samples
at a fixed policy reservation. Omit it when selecting from the table.
Add `--interpolate-slopes` to search whole policy records between samples.
The runner reads the record size from the actor. If the backward pass
needs different weights, it recomputes the corresponding activations.

For saved reverse sweeps, vary `--checkpoint-span` and, for positive
spans, `--checkpoint-blocks-per-sm`. The second option uses the GPU
driver to limit how many joined blocks share a streaming multiprocessor
without changing the binary. Omit the limit with an explicit span for
the unrestricted control. Check the reported reservation. Two limits
that request zero extra bytes exercise the same launch. Keep one of
those in calibration and use repeats to estimate timing noise. Record
a zero-checkpoint baseline without a limit for each policy reservation.

Calibrate each binary separately. Repeat each allocation in independent
runs, rotating their order. Put each run in a new subdirectory of a common
calibration directory using `--train-output`. With a fixed checkpoint
budget, the live trainer writes `checkpoint.toml` after a successful run.
It records the actual retained count and the mean synchronized time per
update after warmup. Adjacent updates share policy state and replay history.

Pass the calibration directory to `--checkpoint-profile`. Each immediate
child must be a run directory with a single measurement for the same
deployment. The scheduler uses the median of the run means for each
combination of shape, reservation, implementation and retained count
before interpolation. Keep the individual timings to check their spread.
For a manually prepared TOML file, provide one timing per point.
Rust callers can use `Portfolio::from_trials` with the same whole-run
means. Use `select_with` to inspect the best feasible prefix for each
reservation and implementation as the scheduler compares them.

Check both the estimate and the decision on a second seed at a memory
budget between the calibration points.

1. Record the predicted time and the two retained counts. Check that the
   training outputs still agree with replay. The G1 trainer reports
   predicted and measured nanoseconds per update and absolute percentage
   error on the `checkpoint validation` line.
2. Repeat at the same budget with each alternative policy reservation.
   Try both orders, holding the binary, inputs and warmup fixed.
3. Report the absolute prediction error divided by measured time. Also
   divide the chosen allocation's measured time by the best measured time
   at that budget. A ratio of 1 means the prediction led to the fastest
   tested choice even if the estimate missed its duration.

If changing the order changes the winner, report the spread and collect
more runs on a quiet device before claiming a speedup. A profile measured
inside the full update can capture contention that a standalone kernel
timing misses.

## Choose a training schedule and world count

For an update that advances `W` worlds by `H` control decisions in
`T` nanoseconds, the execution cost per step is `T / (W × H)`.
Aggregate throughput is `1e9 × W × H / T` steps per second. Fixed
`W` and `H` let the scheduler minimize update time directly. When
`W` varies, the scheduler minimizes time per step. In both modes, timing
includes the learner and the rollout. It excludes compilation, initial
validation, graph capture and warmup.

### Size an interactive training run

In [Rumoca Lab](../simulation/policy-training.md#start-training-from-an-entity),
choose **Worlds → Auto** and click **Auto size worlds**. On the first run,
Lab measures short deployments at increasing world counts. Subsequent runs
can reuse the profile for the same device, software, task and recording
mode. A profile built with **Live view** includes pose capture. **Benchmark**
uses its own timings.

The scheduler compares whole updates for the installed trainer at a fixed
kernel schedule. It uses measured times at sampled counts and fits a timing
model to rank intermediate counts. It considers only supported counts in
the measured range that fit the memory budget. It reserves 1 GiB by default
and checks available memory again before an automatic launch. If memory
counters are unavailable, Lab reports only measured throughput.

Before recommending a count, Lab runs fresh trials at the predicted best
size, adjacent eligible sizes and the fastest calibration point. It shows
predicted and measured time per update, plus the resulting aggregate
decision rate. The recommendation uses the fastest fresh measurement.
Overlapping timing ranges can make a small lead inconclusive.
The best size for throughput can differ from the best learning batch size.

If the measured times drift, inspect competing GPU work and use
**Recalibrate**. The warning requires at least five warm samples and
at least 80% outside the 25% timing tolerance in the same direction.
The check runs again after an automatically sized training run. Use
independent seeds and repetitions for a benchmark. Adjacent updates from
one run are correlated.

### Run a controlled scheduling experiment

Run an experiment on the target machine with the same software, numerical
settings, optimizer, horizon and number of updates throughout. Keep the
candidate schedules legal for the model. Collect independent repetitions
at several world counts. Reserve intermediate counts and a second seed for
validation. The G1 live training command above writes `execution.toml` next
to `checkpoint.toml`. Put each completed run in a separate child directory
under either `$out/fit` or `$out/check`.

For a long deployment, include the final replay allocation in the budget.
In G1, append `--full-replay` to the native training arguments during
profiling, validation and execution. A short timing run then pays for the
full allocation. The buffer still starts empty apart from the initial
state. Recheck timing after it fills. Default short-run profiles bind the
update count because they reserve only the storage needed by that run.

The first query below keeps the requested world count. The second searches
the given list of legal counts and schedules together.

```bash
cargo xtask compute schedule --input "$out/fit" --output "$out/fixed.toml" \
  --worlds 2048 --memory-mib 22000 --reserve-mib 1024
cargo xtask compute schedule --input "$out/fit" --output "$out/auto.toml" \
  --worlds auto --candidates 1024,1536,2048,2560,3072,3584,4096 \
  --memory-mib 22000 --reserve-mib 1024
```

Set `--memory-mib` to the memory available for the job. Leave room with
`--reserve-mib` for driver setup, transient allocations and other users.
The command defaults to recorded counts when `--candidates` is absent.
It reports the best priced pair in the supplied search space. A fixed count
outside calibration or without a fitting schedule produces an error.
Use `--measured-only` to require a direct timing at the selected size.

Each `execution.toml` contains a deployment fingerprint, horizon, world
count, warmed mean update duration in nanoseconds, sampled resident bytes
and a table of integer schedule settings. Keep settings in logical units
such as retained records so they have the same meaning at every size.
Separate precision and kernel dispatch regimes into distinct schedule
keys. The loader rejects different deployments or horizons. For each
schedule and size it takes the median of the independent run means and
the largest memory observation.

The model interpolates elapsed time and memory between adjacent sizes
of the same schedule. For an interpolated size it also sets aside the
largest absolute memory error observed when predicting each interior
calibration size from its two neighbors. With only two points it budgets
the larger endpoint allocation. This allowance is empirical.

Check `memory_basis` in the report. The G1 runner samples the current
process's GPU memory through `nvidia-smi` outside the timed loop. The
`process` total includes the CUDA context. When process accounting is
unavailable at startup, `device_delta` uses the change in free device memory
after context creation. This fallback can miss memory when another process
releases a buffer. Both methods can miss short peaks. Keep the same method
throughout calibration and validation. The loader rejects mixed profiles.

The report records the winning schedule, execution time per step, aggregate
steps per second, measurement count or interpolation bounds, and the
eligibility of every alternative. A row marked `within_memory_allowance`
fits at the central estimate and exceeds the budget once the allowance is
included. Consider measuring that candidate directly on a device with
sufficient free memory. Test a prediction on separate runs with
all the priced alternatives at each requested count.

```bash
cargo xtask compute schedule --input "$out/fit" --output "$out/test.toml" \
  --worlds auto --candidates 1536,2560,3584 --validate "$out/check" \
  --memory-mib 18000 --reserve-mib 1024
```

Read `validation.extra_time_pct` to see what the choice cost relative to
the best fitting measurement. A false fit means measured memory exceeded
the usable budget. A false exclusion means a rejected pair would have fit.
The report leaves extra time undefined if the chosen pair exceeded the
budget. Verify close contenders by timing them again in alternating order.
Changing the batch size can change learning dynamics. Evaluate time to
the target return separately.

### Predict the effect of caching actor products

For a fixed rollout horizon, holding intermediate actor products trades
device memory for fewer repeated forward passes. Probe both cache settings
at one small count and the uncached setting again at a larger count.
Keep the same model, replay capacity, physics module, learner and hardware.
Pass `--pair-caches` to borrow information between profiles whose only
difference is the presence of `cache_products = 1`. For example, time both
settings at 1,024 worlds and the uncached version at 2,048. Keep both
measurements at 1,536 separate for validation.

```bash
cargo xtask compute schedule --input "$out/fit" --output "$out/paired.toml" \
  --pair-caches --worlds 1536 --validate "$out/check" \
  --memory-mib 22528 --reserve-mib 1024
```

The model takes the median of the observed extra bytes per world at matched
counts. It subtracts this charge before interpolating the common allocation,
then adds it back for a cached candidate. At the nearest measured toggle,
the difference in update time per world converts unmatched endpoints into
the requested variant before timing interpolation. A cache can also slow a
run down. The scheduler always prefers a direct measurement or two
observations bracketing the count with the same cache setting.

For disjoint counts, supply the known allocation difference and the time
spent in stages with work independent of world count. The latter can come
from an independent profiler trace of fixed learner minibatches. For
example, the G1 compact actor at 64 decisions caches 7,680 two-byte products
and eight triples of four-byte normalization statistics for 63 extra
decisions. It retains 32 two-byte latent products for all 64 decisions.
That adds `(7680 × 2 + 8 × 3 × 4) × 63 + 32 × 2 × 64 = 977824` bytes per
world. An RTX 3090 trace measured 229.7836 ms for actor fit with a fixed
minibatch of 16,384. Exclude critic fit from that fixed cost because its
minibatch scales with worlds times horizon divided by four.

```bash
cargo xtask compute schedule --input "$out/fit" --output "$out/capacity.toml" \
  --pair-caches --cache-bytes-per-world 977824 --fixed-update-ns 229783600 \
  --worlds auto --candidates 2048,3072,3200,3328,3456,3840 \
  --memory-mib 22528 --reserve-mib 1024
```

The fallback subtracts the fixed time from the nearest same-variant timing,
scales the remaining time by world count, then restores the fixed time.
The report marks the assumptions in `cost.paired`. Both variants must have
been measured. Estimates stay within their combined range. The memory
allowance includes disagreement after removing the cache and the largest
interior interpolation error. With only two sizes the scheduler reserves at
least the larger observed allocation. The model cannot see every temporary
allocation or competing process. Keep the reserve and runtime memory checks.

The carry trainer samples memory after graph capture and after the last
update while all five learner graphs are alive. The deployment identifier
starts with `fit-graphs-v1:`. Earlier profiles sampled after releasing
those graphs. You can still analyze them together offline. Record new
probes before applying a carry plan. Keep old and new profiles separate.

#### Compare replay in GPU and host memory

For the carry trainer, `--mapped-replay` moves the replay archive to
page-locked host memory. The GPU writes and gathers the same rows through a
unified pointer. Weights, active states and the reverse tape stay on the
GPU. This can admit more worlds. Traffic across the CPU–GPU link can
also slow down a fixed-size run. Measure both placements.

1. Run `cargo xtask verify cuda-g1-train` with `--updates 600
   --probe-updates 9 --record-execution` at several world counts. Repeat
   with `--mapped-replay` in separate output directories. Use the same
   task with the joint-frame gather, seed and other arguments throughout.
2. Put each successful probe directory under `$out/placements`. Search
   both placements under the two memory budgets.

```bash
cargo xtask compute schedule --input "$out/placements" \
  --output "$out/placement.toml" --worlds auto --measured-only \
  --memory-mib 22528 --reserve-mib 256 \
  --mapped-replay --host-memory-mib 4096
```

3. Pass `--execution-plan "$out/placement.toml" --mapped-replay` to the
   same training command in place of the probe and recording options.
   Omit the explicit world count. The plan determines the placement.
   Without permission the selector ignores mapped candidates and the
   trainer refuses a mapped plan.

The optional host cap can only reduce the live allowance. Linux must
report available RAM and cgroup v2 limits. The allowance respects the
tightest ancestor, leaves at least 2 GiB free and uses at most half the
headroom. Each probe records the exact archive stride. For example, a
600-update run with 1,009 slots and 174 FP32 words uses 702,264 host bytes
per world. At launch the trainer verifies the bound layout and checks
available space again. A plan that no longer fits requires a fresh
selection.

#### RTX 3090 checks on historical G1 recordings

The following memory comparisons concern the historical sampling boundary.
Recheck the capacity on the target GPU before a deployment.

Withholding the cached 2,048-world measurement for one launch in a
six-schedule G1 check left five schedulable variants at 1,536 worlds.
Pairing restored the sixth. The model predicted 949.20 ms per update for
that variant against a held-out median of 967.15 ms. Across all six
schedules the mean absolute percentage errors were 1.19% for time and
0.16% for memory, with the same fastest schedule as the measurements.
Separate disjoint-count checks picked the fastest option at 2,560 worlds
and a 3.80% slower option at 3,072. Remeasure close choices.

In a separate test, the scheduler saw both variants at 2,048 worlds and
only the uncached variant at 3,840. We froze its prediction before examining
either 3,200-world result. Each run allocated all 1,000 replay slots and
measured six updates after one warmup.

| At 3,200 worlds | Predicted ms/update | Measured ms/update | Predicted MiB | Sampled MiB |
|---|---:|---:|---:|---:|
| Cached | 1,289.12 | 1,326.96 | 21,175.2 | 21,174 |
| Uncached | 1,382.52 | 1,413.76 | 18,184.6 | 18,184 |

The paired model inferred 979,968 bytes per cached world. It picked the
faster variant at 3,200, with 2.53% mean timing error and 0.0044% mean
memory error over both variants. With a 21,504 MiB budget it rejected
3,456 cached worlds. A separate probe at that size failed during graph
creation. The uncached 4,096-world probe also failed, outside the range
the model could price.

The automatic search across those counts favored 3,200 cached worlds.
They achieved 154,338 steps/s, spending 0.78% more time per step than
the measured 155,546 steps/s at 3,840 uncached worlds. The model ranked
the variants at a fixed size more accurately than the two best sizes.

Short probes can also miss long-run drift. In one 600-update G1 run at
2,048 worlds, updates 2–5 averaged 996.46 ms. The complete run averaged
1,029.40 ms per update and the last 100 averaged 1,052.92 ms. Use the
probe for sizing and a separate complete run for reporting throughput.

## Tune the distribution of independent work

The hosted AgiBot and MicroDuck training replays can change how a linear
kernel groups work into CUDA blocks. The caller has to admit that change.
A map with disjoint outputs retains the same logical indices, arithmetic and
final partial block guard. A scatter already using unordered atomics may
use different partitions in that mode. A launch with a fixed reduction
tree, shared temporary storage, or a captured reference width stays fixed.

A map can also have one independent output per coefficient across a
batch. In MicroDuck, each PPO gradient thread accumulates over the same
ordered sequence of decisions and worlds whatever the block width. The
scheduler can change the number of coefficients per block. It cannot
split or reassociate a coefficient's sum. The matched Warp benchmark
requires the same learner launch in both engines. Use its reference
width of 128 threads for that comparison.

Collect a baseline and several widths with the same build, seed, input
capture, world count and GPU. In the following example, `replay` is a Bash
array containing the complete working `cargo xtask verify microduck-cuda`
or `cargo xtask verify cuda-sonic-newton-init` command, including its input
paths and timing options. Use `--compare-nondeterministic` to exercise both
reduction modes. Retain the log and matching Nsight Systems export together.
Each capture needs a fresh output path for any newly written artifacts.

```bash
measure_maps() {
  local name="$1"
  shift
  nsys profile --sample=none --cpuctxsw=none --trace=cuda,nvtx \
    --cuda-graph-trace=node --export=sqlite --output="$out/$name" \
    "${replay[@]}" --profile-maps "$@" > "$out/$name.log" 2>&1
}

measure_maps original
for width in 32 64 128 512 192 384
do
  measure_maps "block$width" --probe-map-threads "$width"
done
```

A probe keeps the baseline on entries where the requested width would
violate launch bounds or leave no resident block. The log records actual
widths, registers, scratch usage and the driver's residency curve. The
reader matches process IDs and entry names and checks the recorded grid
against the profiler. Include at least two distinct alternative widths.
Reserve additional, disjoint widths to test prediction error.

The next command uses the RTX 3090's four scheduler partitions per SM.
Set this value for your own architecture. Both `sqlite3` and `rustc` must be
on the path. Use `--sqlite` to point to a different SQLite executable.

```bash
cargo xtask compute rank-launches "$RUMOCA" "$out/plan" --schedulers-per-sm 4 \
  --baseline "$out/original.log" "$out/original.sqlite" \
  --probe "$out/block32.log" "$out/block32.sqlite" \
  --probe "$out/block64.log" "$out/block64.sqlite" \
  --probe "$out/block128.log" "$out/block128.sqlite" \
  --probe "$out/block512.log" "$out/block512.sqlite" \
  --holdout "$out/block192.log" "$out/block192.sqlite" \
  --holdout "$out/block384.log" "$out/block384.sqlite"
```

The estimator compares a constant, SM issue demand, learned and hybrid
fits, and per-entry curves that interpolate measured residuals. Model
selection leaves out an entire calibration width across both modes at
once. A fit must still beat the constant if we drop any one width from
the calibration scores. `validation.tsv` reports predictions on the
separate holdout widths. If supplied, validation can veto a proposal for
either reduction mode when its mean absolute percentage error reaches
or exceeds the error from always predicting the reference time. This
check never refits the model or uses the validation widths to choose a
plan. Use a fresh run to measure throughput.
`ranking.tsv` shows the predicted time ratio and the cost used to rank
each choice in each mode that passed validation. The reference costs one.
For an estimated width, the cost includes a penalty for calibration error
and distance from the fitted observations. At a measured width that the
selected curve reproduces exactly, the fitter splits each trace into
three consecutive groups of launches and compares their median times
with the corresponding groups in the reference. It uses the larger of
the pooled ratio and the worst of the three ratios (`worst_window`).
The fitter interpolates the resulting increase in cost along with the
curve so nearby estimates inherit the observed drift. The groups share
a run and cannot establish statistical significance. A zero in that
column means no direct comparison was made, including when either sample
has fewer than nine events.
The scheduler scores total service time for those maps at the observed
launch counts. Its lower bound applies only to this additive cost.

Use the proposed `map-target.toml` in a new replay with the profiler
disabled. Alternate the original and the proposal in both orders on
separate rollouts before accepting any change. Check state and PPO
agreement alongside complete update throughput. Kernel timing alone
cannot establish a training speedup.

```bash
"${replay[@]}" --map-target "$out/plan/map-target.toml"
```

Each reduction mode has its own table. An empty table retains the original
partitioning. A changed device shape, world count or incompatible kernel
allocation invalidates the corresponding plan. Recalibrate after changing
the program, toolchain, data distribution or hardware.

### Change the number of workers per instance

Some kernels use a cyclic loop. A worker owns one residue class and
visits every item in it, up to the live count. The AgiBot replay admits
this change for sparse Jacobian products, indexed Hessian contributions
and unordered row updates. The launch builder fixes the team size, block
size, capacity, storage pitch and reduction contract. Each group spans a
whole warp. For a scalar row product, one group covers 32 workers on the
RTX 3090. A whole warp cooperates on one Hessian item, so one group
covers one worker there. Both the grid and loop stride come from the same
checked assignment. The captured reference, ordered counter and legacy
scatter with worker-dependent keys stay fixed.

Run a separate experiment with the same profiling command. Replace
`--profile-maps` with `--profile-groups` for every run including the
baseline. Use `--probe-map-groups N` for each additional capture. With a
baseline of two groups per instance, try one, three, four and eight for
calibration and hold out five and six. Check the baseline in the log
first. Retain at least two distinct alternatives for calibration. Pass
the new logs and traces to `rank-launches` as above. Use a fresh output
directory.

The `coordinate` column counts groups per instance in this experiment
and threads per block in the linear experiment. The execution time
model estimates how many passes the assigned workers would need at
capacity. A fitted curve can account for the live work being smaller.
A plan records both `groups` and `team_size` alongside the fixed
`threads` per block. The replay rejects a plan that changes the team's
logical width or would require a partial worker group.

## Check a CPU and GPU together

Use these commands on Linux in the same shell. The calibration uses the
current affinity. Add `--cpus 12-17` to `identify` only if those logical
CPUs are available to your process and are the deployment cores. Use
`--device cpu` for a CPU-only measurement and omit the placement steps.

```bash
cargo xtask compute identify --device workstation --compiler "$RUMOCA" \
  --output "$out/machine" --repeats 7 --capture-only
cargo xtask compute fit --input "$out/machine" --output "$out/placement" \
  --compiler "$RUMOCA" --modelica "$graph" --worlds 64
cargo xtask compute verify-placement --input "$out/machine" \
  --output "$out/check" --compiler "$RUMOCA" --repeats 12
```

Inspect `placement/fit.tsv` for the method selected per measurement family,
`placement/cache-curves.tsv` for access time versus working set and
`placement/model-placement.tsv` for the predicted stage and transfer costs.
Follow the input and output locations through the graph. A fast GPU stage
may lose its advantage when the next stage needs the result back on the CPU.

The verification command runs a separate two-stage probe on the measured
machine. It rotates through CPU–CPU, CPU–GPU, GPU–CPU and GPU–GPU in groups
of four. In `check/placement-results.tsv`, `regret_pct` measures the extra
time paid by the selected placement over the fastest measured placement.
The compiler does not automatically move the user's model across devices.

Use validation workloads to choose a model. Repeat the acquisition in a
new directory and pass it to `fit` with `--replay` to check drift. Reserve
`--test` for a frozen selection. If a new device, driver or workload changes
the ranking, collect a fresh calibration and validate it again.
