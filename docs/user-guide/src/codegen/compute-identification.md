# Calibrate a CPU or GPU before deployment

The same equation can run faster with a different number of workers or a
different processor. Rumoca can time small workloads on your machine, fit a
cost model and use it to rank choices for a Modelica graph. This experimental
workflow estimates execution time. It cannot bound the worst case.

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

For eligible maps the fit emits a `[cuda_maps]` table in `cuda_maps.toml`.
Review the table and merge its settings into your CUDA target's
`target.toml`. Keep the rest of the target, including its templates.
Recompute the table after changing the graph, batch width or device.
Measure the resulting program and check its outputs before using the
schedule. The probe does not time the full robot or its policy update.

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
