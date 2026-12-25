# Predicting execution time for GPU training

For training, estimate **elapsed time for a rollout and its complete policy
update**. A faster physics kernel helps only to the extent that it shortens
that interval. For a real-time controller, the question changes to whether
every admitted input can meet a deadline. The two analyses can share a
schedule and still require different evidence.

## Estimate the schedule that will run

[LLVM VPlan](https://llvm.org/docs/VectorizationPlan.html) sets a useful
design goal. A candidate plan should drive both cost estimation and code
generation. LLVM describes a transition toward that goal. Its
[loop vectorizer](https://github.com/llvm/llvm-project/blob/main/llvm/lib/Transforms/Vectorize/LoopVectorize.cpp)
still combines plan analysis with earlier cost decisions.
[MLIR's Transform dialect](https://mlir.llvm.org/docs/Dialects/Transform/)
offers a complementary pattern. A transformation refers to existing
operations and values, allowing different schedules to share one computation.

For Rumoca, retain checked iteration domains, dependencies, effects and
reduction order in Solve IR. Let `phase-codegen` prepare a legal grouping,
layout and launch schedule for the selected target. Have the Rust estimator
and Jinja renderer consume that same selection. Keep the source identities
of all assignments in a fused kernel and charge its interval once.

Reuse `SolveSpecializationIdentity` for the program and target declaration.
Keep device calibration separate from the resource limits in `target.toml`.
Include the emitted artifact, GPU, toolchain, driver, precision and workload
in the timing record. A layout budget describes what fits. The existing
`device_scalar_cost` estimates how much code a printer expands. Neither
quantity measures latency.

## Estimate a kernel on a particular device

[LLVM TTI](https://llvm.org/doxygen/classllvm_1_1TargetTransformInfo.html)
distinguishes latency, reciprocal throughput and code size. On CPUs,
[llvm-mca](https://llvm.org/docs/CommandGuide/llvm-mca.html) models
resource pressure from machine instructions and
[llvm-exegesis](https://llvm.org/docs/CommandGuide/llvm-exegesis.html)
measures instruction behavior on hardware. Apply that division of work
to CUDA with GPU-specific measurements.

[OpenXLA's latency hiding scheduler](https://openxla.org/xla/lhs_cost_model)
combines measured tables for recurring operations with analytical models
for work such as fused kernels. For robotics, measure launches, copies,
reductions and factorizations across shapes. Estimate new groups from
instruction mix, memory traffic and concurrent blocks. Refine promising
candidates with register counts, spills and shared memory from the build.
Compare [three kernel models](#how-far-can-a-kernel-model-extrapolate)
on the same held-out schedules.

## Connect kernel costs to elapsed time

[Daydream](https://www.usenix.org/conference/atc20/presentation/zhu-hongyu)
predicts training changes by transforming a dependency graph derived from
traces. [KPerfIR](https://www.usenix.org/conference/osdi25/presentation/guan)
places profiling in compiler passes. Together they suggest preserving a
mapping from each prepared group to its measured launches so a prediction
error can be traced back to the relevant equations.

[MLCommons Chakra](https://arxiv.org/abs/2605.11333) (MLSys 2026) records
computation, memory, communication and dependencies in a portable execution
trace. [MGraph](https://arxiv.org/abs/2612.11421), a December 2026 preprint,
aligns training operations with kernel traces and separates host launch
delays, execution and waits. For Rumoca, follow the actual submission
order, dependency edges and resource availability. Include copies, library
calls and conditional loop iterations. Start each operation when its inputs
and resources are available. Follow the critical path to the final result.
For example, when a host thread waits for a pending kernel, adding the full
wait time to the kernel duration counts their overlap twice.

## Evaluate complete updates

The short [AgiBot](../../../../examples/benchmarks/agibot_speed/README.md#standalone-gpu-training)
and [MicroDuck](../../../../examples/benchmarks/microduck_training/README.md#compare-one-hosted-walking-ppo-update)
comparisons use six decisions per world, four physics ticks per decision
and five full-batch proximal policy optimization (PPO) epochs. For `W`
worlds and `U` updates completed in `T` seconds, report `6 × W × U / T`
policy transitions/s and `24 × W × U / T` physics steps/s. Both rates include
PPO. Measure from the first warmed submission through final synchronization,
including any resets between updates. Record compilation and warmup separately.

1. Check the numerical contract, inputs, work counts and optimizer state
   before comparing times. Preserve the same collision and solver settings.
2. Calibrate on a subset of world counts and trajectories. Hold out other
   batch sizes, contact densities and iteration counts. Use traces to explain
   errors and unprofiled paired runs to measure elapsed time.
3. Report absolute prediction error and how often the model ranks schedules
   correctly. Measure the time lost by choosing its preferred schedule over
   the fastest measured candidate. Check transfer between the two robots.

## What the scheduling pass can measure

[Choosing scalar, sparse and dense regions](hybrid-expression-graphs.md)
describes a separate search over layouts shared between producers and
consumers. It includes a test for the case where two consumers reuse one
packed copy.

`rumoca-pass-schedule` takes an ordered graph of tasks, exclusive resources
and costs in nanoseconds. Its Rust search starts at the caller's baseline,
tries an earliest-finish assignment, then explores critical-path changes in
order of predicted finish time. After an edit it can reassign downstream
tasks greedily. It also keeps the original suffix so that a temporary
slowdown can lead to a better assignment. It prunes dominated alternatives
and uses the dependency path with minimum durations and unlimited resources
as a lower bound. A budget limits both assignments scored and greedy passes.
Reaching the bound certifies the best time for that graph. Exhausting the
budget alone gives no such guarantee.

The first codegen consumer takes the checked Solve Map invocations from
`prepare_map_stages` and [target timing rows](../../../../crates/rumoca-phase-codegen/src/templates/cuda-ode/README.md#choosing-the-width-of-a-checked-map).
All invocations share one stream, so the best width for each independent
family also minimizes their sum. The renderer uses the chosen widths and
preserves the ordinary entry, operand order, iterations and fault behavior.
The benchmark robots use a separate hosted launcher. They do not
automatically inherit these Map selections.

### Analytical sensitivities

For a fixed order, the predicted time is the maximum of path sums.
`Schedule::duration_vjp` propagates an upstream derivative along one
maximizing path. At a tie, this gives a consistent subgradient. Differentiating
each active path independently and adding the results would overcount shared
work. A smooth surrogate is also possible, as in
[Mensch and Blondel](https://proceedings.mlr.press/v80/mensch18a.html).

For a change to a single duration, `sensitivity::analyze` computes the
longest path bypassing the task and the longest path through it with that
duration removed. Its exact response for replacement duration `d` is
`max(bypass, other + d)`. If two parallel branches each take 8 ms,
shortening either one alone saves zero. When a placement changes resources,
or when a width changes several durations at once, rescore the full plan.
An integer choice has no ordinary Jacobian. A continuous relaxation such
as [Gumbel-Softmax](https://arxiv.org/abs/1611.01144) would optimize a
surrogate and would still require checking the final discrete plan.

### Device measurements

The [reproducible RTX 3090 checks](../../../../examples/benchmarks/gpu_execution_time/README.md)
separate two questions. A warm graph replay estimates the next synchronized
update. The Modelica hardware equations forecast a generated gradient
kernel at unseen batch sizes. The replay measures most of its inputs
directly and cannot predict a new robot from its source. The kernel fit
covers one template and device. Both require new tests for a new deployment.

## Choosing a schedule across CPUs and GPUs

Three decisions have different costs. A planner chooses where work runs.
A runtime dispatches ready tasks. The planner itself can use a GPU to score
many alternatives in parallel.

### Plan placement and transfers

| Method | Decision | Where to try it |
| --- | --- | --- |
| [HEFT](https://disco.ethz.ch/courses/fs14/seminar/paper/Jochen/4.pdf) | Rank tasks by remaining path cost and place each where it can finish earliest. | Establish a cheap CPU planner baseline. |
| [PEFT](https://ieeexplore.ieee.org/document/6471969/) | Include an optimistic estimate of downstream work for each processor choice. | Check whether moving an observation to the CPU delays a GPU policy that consumes it. |
| [HOFT](https://www.iccs-meeting.org/archive/iccs2020/papers/121370008.pdf) | Estimate earliest finishes separately for CPU and GPU to guide priority and placement. | Compare schedules when some tasks benefit much more from acceleration than others. |
| [Korch](https://arxiv.org/abs/2406.09465) | Decompose tensor operators and select a kernel combination by binary linear programming. | Solve a small region exactly within its legal candidates and modeled costs to check heuristic choices. |

Track each live buffer's location and lifetime. Charge for a transfer when a
consumer needs a missing copy. Reserve the link during the transfer and
destination memory through the last use. The November 2026
[HeteroTask preprint](https://arxiv.org/abs/2611.10055) combines PEFT with
multiple implementations per task, host buffer lifetimes and measured
overheads for repeated cluster workloads.

For a Ryzen 9 5950X paired with an RTX 3090, measure single-core cost,
scaling across physical cores, contention between sibling threads,
cache-local and cross-cache traffic, pinned host transfers in both
directions, and concurrent copy and compute. Fit the same work on each
device. Treat a transfer induced by a placement as an explicit copy task
with producer and consumer dependencies. The current pass requires a
fixed graph, so compare separate graphs when a placement adds or removes
transfers. Hardware calibration of CPU compute and automatic insertion of
those transfers remain open work.

The makespan of one graph is the time until its last task completes.
[Throughput HEFT](https://arxiv.org/abs/2112.13875) targets repeated work.
For training, score sustained updates with bounded buffers and carry the
dependencies through Adam. The next on-policy rollout needs the new weights.

### Dispatch ready work

[StarPU](https://starpu.gitlabpages.inria.fr/features.html) uses runtime
performance models and prefetching across heterogeneous workers. On a GPU,
[Atos](https://arxiv.org/abs/2112.00132) explores a shared task queue for
irregular work with relaxed dependencies. Preserve ordered reductions when
considering that approach for contact queues.

Two OSDI 2026 systems address different bottlenecks.
[GraCE](https://www.usenix.org/conference/osdi26/presentation/ghosh)
weighs CUDA graph capture and replay benefits, including parameter copies.
[MPK](https://www.usenix.org/conference/osdi26/presentation/cheng) uses
a persistent kernel with decentralized dispatch across multiprocessors.
Measure host submission gaps first. Consider device dispatch when the trace
also shows ready work stranded behind coarse kernel boundaries.

### When to accelerate the planner

[Parallel tabu search on CUDA](https://arxiv.org/abs/1711.04556) illustrates
how neighboring schedules can be evaluated together. Start with CPU planning
and cache the chosen schedule. For a batch of `B` candidates, time the same
search on both devices. Include packing, upload, launch, scoring, result
transfer and any training delayed by GPU contention. Use the GPU above the
measured batch size where this total reliably beats CPU search. If a larger
search costs an extra `C` seconds and saves `D` seconds per complete update,
run it only when `D > 0` and the remaining update count exceeds `C / D`.

## How far can a kernel model extrapolate?

**Parameterized model.** [Stevens and Klöckner](https://arxiv.org/abs/1604.04997)
combine symbolic operation counts with coefficients fitted on benchmark
kernels. Start with explicit RTX 3090 parameters in Modelica. Model jumps
in the number of waves of thread blocks as batch size grows. A linear fit
within one wave can miss the next boundary.

**Learned surrogate.** [Amaris et al.](https://www.sciencedirect.com/science/article/pii/S0743731522001903)
found that regular scaling favored their analytical model and that feature
selection improved learned CUDA predictors. Compare a regressor with the
parameterized baseline using only features available when choosing a plan.
Keep counters from the candidate run for diagnosis.

**Hybrid model.** [NeuSight](https://arxiv.org/abs/2407.13853) learns at tile
granularity. [PipeWeave](https://arxiv.org/html/2601.14910v2) (ISCA 2026)
learns interactions between instruction pipelines from analytical demand.
For four BF16 inference kernels, its Table VIII reports mean absolute
percentage error of 6.77% on familiar GPUs and 13.14% on held-out GPUs.
Robotics needs its own validation.

Try learning a correction to the Modelica estimate. Test interpolation
separately from extrapolation beyond the largest calibrated batch, then
hold out entire kernel families and devices. Mark predictions outside the
calibration range. When a new contact pattern or spill threshold makes the
ranking uncertain, measure the finalists on hardware before changing the
schedule.

## What a deadline claim requires

A measured maximum or high percentile describes sampled executions.
Worst-case execution time (WCET) requires a safe upper bound under explicit
assumptions. [ECRTS 2025](https://drops.dagstuhl.de/entities/document/10.4230/LIPIcs.ECRTS.2025.11)
models interference among warps in one thread block under specified
scheduling policies. [Beyond Exact](https://eprints.whiterose.ac.uk/id/eprint/242555/)
(DAC 2026) examines how divergent paths change block timing. Extending a
block bound to a deployment requires bounds on work queues, solver trips,
fallbacks, block scheduling, shared resources and host delays. Leave an
unsupported bound unknown. The [heterogeneous execution roadmap](./heterogeneous-execution-roadmap.md#predict-gpu-execution-time)
describes how to evaluate these assumptions for a deployment.
