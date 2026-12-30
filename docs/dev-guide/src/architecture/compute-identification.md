# Learning a cost model for the scheduler

The scheduler has two different questions. Given one implementation of a
region, how long will it occupy each resource? Given several legal
implementations of that region, which one should run? A prediction in
nanoseconds supports overlap and critical path analysis. A relative
score can order alternatives for **one** region but has no meaning when
added to the cost of a transfer or another region. Keep both measurements
in the evaluation. See [execution time for GPU training](execution-time-model.md)
for how to compose costs.

## Which parts to learn

Consider an independent map with 35 outputs per instance. Assigning 32
workers leaves three lanes active on a second pass. Assigning 64 workers
removes that pass but schedules a second warp and spends register space
on the extra lanes. With one instance, the critical chain matters. With
thousands, interference between ready warps, resource limits and memory
traffic can reverse the decision. A model trained only on totals for
full grids can miss the reversal.

A good division of responsibilities emerges from the literature.

| Evidence | Decision for Rumoca |
|---|---|
| [Hong and Kim](https://faculty.cc.gatech.edu/~hyesoon/hong_isca09.pdf) model memory and compute warp parallelism. [Volkov](https://www2.eecs.berkeley.edu/Pubs/TechRpts/2016/EECS-2016-143.html) connects latency, concurrency and throughput. | Calculate passes, active masks, dependency length and resource demand before fitting. Separate resident warps from warps eligible to issue. |
| [A hardware-fitted cross-GPU model](https://arxiv.org/abs/1604.04997) uses calibration workloads to identify hardware-dependent coefficients. [Microbenchmark-driven modeling](https://arxiv.org/abs/2605.04178) tests distinct hardware mechanisms on different architectures. | Learn one profile per device and deployment regime. Vary resource pressure independently. Transfer the experiment design across devices and refit the coefficients. |
| [NeuSight](https://arxiv.org/abs/2407.13853) estimates utilization at tile level and [PipeWeave](https://arxiv.org/abs/2601.14910) passes analytically derived pipeline demand to a learned predictor. | Give the learner dimensionless ratios such as ready work per scheduler, sector utilization and working set relative to cache. Decomposing a kernel into operations helps the model generalize across different problem sizes. |
| [TileSight](https://arxiv.org/abs/2607.22432) reasons about tile overlap and reuse. [ForeSight](https://arxiv.org/abs/2611.13762) separates fixed stalls from pressure-dependent queueing. | Keep fixed latency distinct from contention. Predict a tile, then the number of full and partial waves, with explicit carried state for cache reuse only when the data support it. |
| [AutoTVM](https://arxiv.org/abs/1805.08166) compares ranking with regression. [TLP](https://arxiv.org/abs/2211.03578) represents schedule transformations and evaluates ranking loss. | Compare layouts of the same work. Keep the log-time regression for end-to-end costing. Evaluate the selected layout's measured slowdown and the quality of a small shortlist. |
| [GPU Bayesian optimization](https://arxiv.org/abs/2111.14991) treats constrained discrete configurations explicitly. [Counter-guided tuning](https://arxiv.org/abs/2102.05297) uses hardware measurements to guide further search. | Eliminate illegal configurations first. Measure promising alternatives which disagree near the best score. Never require an after-the-fact counter as an input for a new unrun program. |

These papers cover different devices and tasks. Some are recent preprints.
An error rate on tensor kernels or a simulator is a hypothesis to test
on rigid-body solves, with no direct transfer of the published numbers.

## A profile for the RTX 3090

A warp has 32 lanes. The GA102 SM has four processing partitions. The
FP32 rate depends on how much work also needs the shared FP32/INT32
datapath. Adding the two peak rates as independent resources overestimates
mixed throughput. See the [NVIDIA GA102 white paper](https://images.nvidia.com/aem-dam/en-zz/Solutions/geforce/ampere/pdf/NVIDIA-ampere-GA102-GPU-Architecture-Whitepaper-V1.pdf).
For compute capability 8.6 the limits include 48 resident warps, 16 blocks,
65,536 registers and 100 KiB shared memory per SM. NVIDIA reserves
space per block. The [Ampere tuning guide](https://docs.nvidia.com/cuda/ampere-tuning-guide/index.html)
distinguishes the 8.6 limits from those of the A100.

`Rumoca.Compute.Hardware.Rtx3090` holds nominal capacities. The driver
reports the visible SM count, occupancy ceiling and resources of the
actual compiled binary. `Rumoca.Compute.Execution.WarpGrid` rounds
register and shared allocations, accounts for partial groups and charges
whole warp instructions even when only a few lanes are active. It uses
a balanced placement approximation. It cannot predict exactly which
warps a scheduler will issue. The [Nsight Compute profiling guide](https://docs.nvidia.com/nsight-compute/ProfilingGuide/)
distinguishes active, eligible and issued warps and describes the stall
metrics for checking that approximation.

Count the 32-byte sectors touched per instruction separately from the
bytes reaching DRAM. A second read may hit L1 or L2. A broadcast in a
shared-memory bank also differs from a conflict on different addresses.
See the [CUDA best practices guide](https://docs.nvidia.com/cuda/cuda-c-best-practices-guide/index.html).
The chain probe uses contiguous inputs and outputs and an approximate
cache miss fraction. It does not measure dependent pointer chasing, bank
conflicts, atomics, divergent contact counts or concurrent kernels.

## Separate compiler and runtime occupancy decisions

[NablaEngine's G1 launcher](https://github.com/sailab-ai/NablaEngine/blob/ac6f419878f4da47dfe6859a8316b5a409fbd656/src/nablaengine/g1_engine/host.py#L80-L106)
uses distinct stage launch bounds. Its
[forest adjoint](https://github.com/sailab-ai/NablaEngine/blob/ac6f419878f4da47dfe6859a8316b5a409fbd656/src/nablaengine/forest_engine/adjoint.py#L1521-L1565)
also uses dynamic shared memory to limit residency on selected devices.
This gives the scheduler two independent decisions. A register budget
can change instruction count or spilling. A launch reservation can trade
concurrency for reduced contention at a fixed register allocation.

The pair runner searches the [driver occupancy function](https://docs.nvidia.com/cuda/cuda-driver-api/cuda_driver_api/group__CUDA__OCCUPANCY.html)
over the loaded entry's legal dynamic byte range. It never raises the
function's opt-in limit. The first byte count meeting the ceiling binds
the launch unless the grid itself proves that limit. The proof uses
the total grid size and requires no balanced scheduling assumption.
Only entries with no dynamic scratch are eligible here.
`Rumoca.Compute.Identification.ResidencyContrast` centers the service
features at the observed launch. The resulting log ratio vanishes for
unchanged grid service, including a limit above grid demand. That
prediction ignores any shared memory carveout effect on L1. The tighter
launch is measured together with the original on new interleaved
replays. This also checks interactions between the two stages that
single-stage perturbations alone cannot identify.

## Neural architectures for this problem

Start with a small log-time model. Given a positive resource estimate
`b` in nanoseconds and a vector of normalized descriptors `x`, the
parameterized prediction is `b exp(wᵀ x)`. This keeps the result positive.
A large negative correction can still violate a genuine lower bound.
Enforce a bound only where its assumptions hold. For example, a nominal
clock and a guessed miss rate do not prove a lower bound.

The pilot compares a log-linear calibration, a direct neural estimate
and a hybrid which learns the remaining log error after freezing the
parametric fit. The neural layer has 31 fixed tanh units and a bias.
Only the readout weights are learned. This is a small
[extreme learning machine](https://doi.org/10.1016/j.neucom.2005.12.126)
with [sequential least squares](https://pubmed.ncbi.nlm.nih.gov/17131657/).
The fixed projection can be prepared once. A unit ridge prior stabilizes
correlated features. The inverse covariance update costs quadratic work
in the basis width. A larger basis can improve average error while
choosing slower programs. Score the actual decision after every change.

The most useful experiments to try next follow from limitations of this
fit.

* **Local numerical features.** Try [piecewise linear embeddings](https://arxiv.org/abs/2203.05556)
  of working-set ratios and issue pressure. Put knots at known resource
  transitions. Preserve exact integer ceilings for occupancy, wave count
  and warp tails. A smooth network should not have to discover those
  discontinuities.
* **Small residual experts.** Share the analytic features. Fit small
  corrections for compute pressure, memory pressure and synchronization.
  Gate the corrections by relative resource demands. Compare against one
  fit with the same coefficient budget and leave whole kernel families
  out. Use explicit workload descriptors instead of a robot identifier.
* **Disagreement and selective timing.** [TabM](https://arxiv.org/abs/2410.24210)
  shares parameters across multiple predictions. [Deep ensembles](https://arxiv.org/abs/1612.01474)
  train independent predictors. At this scale several cheap random
  projections are sufficient to test the idea. Measure a runner-up when
  predictions disagree or gaps fall below run-to-run noise. Check coverage
  on independent workloads before interpreting spread as uncertainty.
* **Graph features.** On a much larger corpus of distinct programs,
  encode operation kinds, loop domains, data dependencies and schedules.
  [TLP](https://arxiv.org/abs/2211.03578) motivates a sequence encoder.
  A [latent model of scheduling actions](https://arxiv.org/abs/2606.09312)
  suggests caching representations of shared prefixes. Neither approach
  has enough distinct graphs in a single chain sweep to demonstrate
  generalization.

## How to search a discrete schedule

Separate changes to the program from changes to the parameters of a
fixed implementation. A split pullback has a different graph of launches,
dependencies and scratch buffers than a fused pullback. A dense multiply
and a packed multiply have different access patterns. Giving either pair
arbitrary numeric labels and differentiating those numbers does not
estimate the cost of a switch.

### Design evidence

* [Zhao, Sharif, Adve and Misailovic, Felix, ASPLOS 2024](https://doi.org/10.1145/3620666.3651348)
  optimize a relaxed schedule, project it onto integers, check the result
  and measure candidates. Their [factor transformation](https://github.com/uiuc-arc/felix/blob/4a0002258941f9c4ddcc8d0717badf27207f450c/src/felix/feat_transform.cc#L519-L565)
  gives exact loop tiling a useful coordinate system. For 96 iterations,
  distribute five factors of two and one factor of three among the levels
  of the nest. Nonnegative exponents whose sums are 5 and 1 preserve the
  iteration count. A masked final tile needs a separate coverage argument.
  Their [optimizer](https://github.com/uiuc-arc/felix/blob/4a0002258941f9c4ddcc8d0717badf27207f450c/python/tvm/felix/optim.py#L141-L216)
  also collects candidates along multiple trajectories. Keep the actual
  variant, its schedule and its score together through filtering and reranking.
* [Anderson et al., GPU autoscheduling for Halide](https://arxiv.org/abs/2012.07145)
  spend more time on expensive stages and sample related schedules in
  groups. In a training graph the useful quantity is the time saved on
  the critical path per second spent compiling and measuring. Recompute
  this priority after changing fusion or memory placement.
* [BaCO](https://arxiv.org/abs/2212.11142) handles ordered choices, permutations
  and constraints. This is a candidate for the outer search when layouts
  have few observations and no common smooth parameterization. Compare
  against structural sampling under the same compilation and timing budget.
* [Rockmate](https://proceedings.mlr.press/v202/zhao23b.html) uses the
  structure of the backward pass to plan recomputation. [Welder](https://www.usenix.org/conference/osdi23/presentation/shi)
  considers reuse at the level of tiles. The [layout pass](hybrid-expression-graphs.md#a-small-exact-layout-search)
  can exploit shared conversions when costs are additive. A compiler can
  also offer mixed dense and sparse candidates, as in [SparseTIR](https://arxiv.org/abs/2207.04606)
  and [Insum](https://arxiv.org/abs/2510.17505). Charge index reads, packing,
  workspace and synchronization to the candidate that requires them.
* The [TileSight preprint](https://arxiv.org/abs/2607.22432) models tile
  traffic, pipeline overlap and cache reuse. The [STEP preprint](https://arxiv.org/abs/2612.32631)
  tracks the transformation that created each operation when constructing
  a schedule for NPUs. Both motivate recording the origin of work in the
  cost graph. Neither study establishes accuracy for contact dynamics on
  an RTX 3090.

### Differentiate the fitted model and keep legal candidates

The map experiment uses a local approximation to screen a finite set.
Given a legal baseline and an alternative, compute the hardware descriptors
for both, including the discrete effects of partial waves and occupancy
limits. Dot the duration gradient at the baseline with the descriptor
difference. The derivative is with respect to the continuous inputs to
the timing model. It makes no smoothness assumption about CUDA's integer
launch decisions. Retain the baseline and reprice every short-listed
layout using the full predictor. Following the candidate search in
[Felix](https://doi.org/10.1145/3620666.3651348), keep several proposals
alive. In particular, keep each original layout index paired with its
own cost through [sorting and feasibility filtering](https://github.com/uiuc-arc/felix/blob/4a0002258941f9c4ddcc8d0717badf27207f450c/python/tvm/felix/optim.py#L352-L381).

The compiler emits derivatives of the Modelica feature and prediction
functions. Rust connects their pullbacks to the resource schedule.
For a composition, seed each invocation with the derivative of the
makespan with respect to that invocation's price. Sum the seeds for
a shared family before propagating through its predictor. For the hybrid
include the path from the correction through the calibrated baseline.
The reported slopes use unrounded durations. The rescheduled comparison
rounds to nanoseconds and reruns the schedule with the changed family
price. Ties can change the active path. Test the effects of a discrete
choice by repricing the actual graph.

On one RTX 3090 recording with 120 held-out pointwise workloads, screening
to three of eleven choices matched the full parametric predictor's choice
in 116 cases. The geometric mean measured slowdown relative to the best
timed layout was 1.0152 versus 1.0150 for all eleven. For the hybrid the
choices matched in 103 cases, with slowdowns of 1.0130 and 1.0132.
These differences are too small to establish a model ranking. Report the
time to build all hardware descriptions separately from screening. The
forward and reverse checks in the generated host also compare with centered
finite differences away from branch boundaries.

### What to test

For a fixed order, seed each group's duration with its
[critical-path contribution](execution-time-model.md#analytical-sensitivities).
Apply the Modelica cost function's pullback to continuous features before
rounding nanoseconds. At a tie, inspect the other critical paths as well.
For a change to a discrete setting, reprice the legal schedule, including
new transfers, launches, tails and resource limits. Probe both sides of a
register-allocation threshold. Two variants with the same occupancy can
still differ in issue stalls, spills and locality.

Keep one cost per executable and input shape. Include precision,
determinism, deployment, device and toolchain in the identity. Compare the
best complete update selected by each search with the best fitting
measurement in a held-out set. Report the time penalty, misses of the
memory limit and the number of probes as well as mean percentage error.
When reusing a measured control, report error on the change separately.
A large unchanged part of the update can hide a model that ranks every
change incorrectly.

## When continuous time is useful

A [neural ODE](https://arxiv.org/abs/1806.07366) learns a state derivative.
The current pilot fits a static function of a launch. There is no observed
state trajectory within its median label. A [universal differential equation](https://arxiv.org/abs/2001.04385)
is a useful analogy for the **division of work** between a known model
and a learned correction. [APHYNITY](https://arxiv.org/abs/2010.04456)
motivates limiting how much of the physical model the correction can
replace. [Work on identifiability](https://arxiv.org/abs/2608.13044)
explains why fitting observations alone may leave the individual
mechanisms poorly determined.

A better use of dynamics is to model how a sequence of kernels changes
the device. For a measured quantity such as board temperature, start
with a stable first-order response to power. For a constant input over
one interval, `x_next = x_eq + (x - x_eq) exp(-dt / tau)` with
`tau > 0`. Fit the time constant and equilibrium before adding a small
learned correction. The exact transition is cheap to evaluate between
scheduled groups. Compare it with a fixed-clock model and a model using
only the latest clock sample. [Thermal system identification](https://arxiv.org/abs/2112.10121)
compares linear and neural models of this kind on heterogeneous SoCs.
[Neural controlled differential equations](https://arxiv.org/abs/2005.08926)
are an option if measurements are irregular and history matters.

Collect time-aligned power, clock, temperature and ordered work under
load changes and cool-down periods. Hold out **whole traces** and use
only information available at prediction time. Slow telemetry cannot
explain the order of microsecond kernel events. Keep cache state and
stream dependencies as separate hypotheses with their own interventions.
Only add dynamic state if it reduces measured end-to-end schedule cost
after including the cost of computing the prediction.
