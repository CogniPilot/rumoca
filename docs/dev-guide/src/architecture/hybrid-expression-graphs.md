# Choosing scalar, sparse and dense regions

The most useful question for a compiler is **where does expanding a compact
operation into scalars save time for the entire computation?** A local win
can disappear if two downstream operations need a matrix that the expansion
has broken apart. Conversely a sparse gather can be an excellent input to a
small dense computation.

Rumoca can preserve one structured Solve program and make separate decisions
about expression granularity, storage and execution. The Rust planner
tests layout selection given legal alternatives. The resident CUDA pair
tuner deploys alternatives for a repeated mass product. Finding candidate
regions automatically throughout the equation graph remains open.

## What to borrow from the literature

The following work informs the design. The measurements in these papers
cover other workloads. Their speedups do not predict robot training speed.

| Decision | Evidence | Application to Rumoca |
| --- | --- | --- |
| Which expressions can stay compact? | [CasADi's symbolic types](https://web.casadi.org/docs/) allow an MX graph to call a function expressed in SX. Both types support structural sparsity. | Keep a matrix product or a solve visible. Derive scalar programs only for selected regions. An unrolled scalar block may still be dense. |
| Where can independent scalar work be grouped? | [goSLP](https://arxiv.org/abs/1804.08733) separates statement packing from vector permutation and solves them using integer programming and dynamic programming. | Look for repeated independent scalar bodies with compatible operands. Include shuffle and unpack costs. Use a small exact solver to check cheaper decisions. CPU vector packing alone cannot establish GPU profitability. |
| Where can a large operator be split? | [Korch](https://arxiv.org/abs/2406.09465) decomposes tensor operators, then optimizes kernel coverage with binary linear programming. [Welder](https://www.usenix.org/conference/osdi23/presentation/shi) prices reuse and traffic between tiles. | Try whole operations, groups of rows and short producer–consumer regions. Compare a fused gather and multiply against packing a reusable panel. Include the cost of intermediate writes. |
| Can a sparse operation contain dense work? | [TACO's format abstraction](https://arxiv.org/abs/1804.10112) describes tensor storage by capabilities. [SparseTIR](https://arxiv.org/abs/2207.04606) composes formats and transformations. [Insum, ASPLOS 2026](https://doi.org/10.1145/3779212.3790176) maps sparse metadata to indirect indexing around dense operations. | Admit packed, dense, gather and blocked variants of one operator. Preserve a sparse outer traversal with dense inner work. Check precision, reduction order and skipped terms separately. |
| Which rows belong together? | [LiteForm, HPDC 2025](https://doi.org/10.1145/3731545.3731574) searches sparse format compositions with row buckets. [RSH-SpMM, March 2026 preprint](https://arxiv.org/abs/2603.08734) separates regular fragments from irregular rows. | Compare row lengths, common column runs, alignment and padding per tile. The robot examples below have long and short rows in the same matrix. These papers concern matrix products with multiple right-hand sides, so benchmark the single-vector case independently. |
| How should a choice depend on its consumers? | [Tensor Seeks Layout, August 2026 preprint](https://arxiv.org/abs/2608.21555) prices layout conversions per tensor. It gives an exact algorithm for bounded treewidth and a MaxSAT formulation for general graphs. It also reports losses when data movement estimates are inaccurate. | Charge a shared conversion once per value and requested layout. Use exact search for narrow graphs. Validate the timing model independently of search correctness. |
| What about changing sparsity? | [Galley](https://arxiv.org/abs/2408.14706) uses cost-based lowering for sparse tensor programs. [Crow's Nest, December 2026 preprint](https://arxiv.org/abs/2612.34958) estimates intermediate sparsity and considers fusion with learned costs. [WACO](https://commit.csail.mit.edu/papers/2023/WACO_ASPLOS23.pdf) jointly selects format and schedule using learned features. | Separate fixed kinematic topology from changing contact occupancy. Measure intermediate sizes and row histograms. Test whether learned residuals beat a simple parametric predictor on different traces, robots and batch sizes. |

## Find boundaries before choosing layouts

1. Start at an invocation with known shapes, iteration domains, typed
   arithmetic and effects. Keep its ordered fallback. Treat events, state
   updates, failure publication and a change in precision as boundaries
   unless an existing proof allows crossing them.
2. Find natural subdivisions in the structured owner. Examples include a
   repeated map body, a run of rows with identical support, the dense front
   of a branched factorization and a value with several consumers. Keep an
   unsplit candidate. Avoid constructing all scalar nodes of a large tensor
   to rediscover its shape.
3. For each legal subdivision, generate a small menu of implementations.
   Try straight-line scalar instructions for short irregular expressions,
   an ordered loop for packed gathers, a dense tile for regular regions
   and a combination inside a single launch. Scalar expansion and storage
   are independent choices. Two implementations that leave the same
   interface can differ in register pressure, local memory and occupancy.
4. Compare neighboring choices together. A fused implementation covers
   several primitive operations. Either enumerate alternative graph covers
   for a small region or use a constrained solver requiring each result to
   be computed and published exactly as permitted. Include a separate cost
   for recomputation when permitted. The layout planner below assumes
   coverage and operation order have already been chosen.
5. Check memory limits and the estimated whole update. Time the baseline
   and close finalists in interleaved trials on the target. Cache the result
   under the checked program, topology, workload, arithmetic policy, target,
   compiler and device identities. Fall back on a changed identity or
   insufficient evidence.

## A small exact layout search

For one fixed serial order, minimize the sum of implementation times plus
the cost of each distinct conversion from a produced value to a demanded
layout. For example, suppose a packed producer takes 4 µs and a dense
producer takes 9 µs. Two dense readers need the same conversion priced at
3 µs. Keeping the packed producer and one shared copy costs 7 µs before
reader time. Counting the conversion twice produces a spurious 10 µs cost
and chooses the wrong producer. If the conversion costs 6 µs, the dense
producer wins. These are illustrative numbers.

[`rumoca-phase-schedule::layout`](https://github.com/CogniPilot/rumoca/blob/main/crates/rumoca-phase-schedule/src/layout.rs)
uses dynamic programming in region order. At each boundary it remembers which earlier
values still have readers, their producing variants and which conversions
have already been paid for. It discards dead values. If two prefixes reach
the same state, their remaining choices and costs are identical, so the
cheaper prefix suffices. Following backpointers recovers a complete plan.
The search needs no CUDA knowledge. Its state count depends on live values
and representations across the cut.

For N regions with two choices each there are 2^N complete assignments.
In a chain only the previous result remains live, so the first region
needs two trials and each subsequent region has four possible transitions.
A chain of 1,024 binary choices takes 4,094 transitions in the test.
The independent exhaustive check enumerates 216 assignments per graph
on 384 six-region graphs and verifies the cost of the reconstructed plan
against the true minimum. A wide graph can exhaust the transition
budget. Exhaustion gives the caller an error and no suggested replacement.

With a storage cap, `plan_resident` keeps the undominated pairs of time
and bytes for each state. A faster prefix that uses more memory cannot
eliminate a slower prefix that might be the only one to fit later.
`analyze_resident` also traverses the cuts backwards. For each region
and implementation it joins compatible prefixes and suffixes under the
same cap. The result is the least time achievable with that choice
forced and all other choices free. Subtracting the optimum gives the
minimum saving needed to break even. An unavailable alternative has no
cost or witness. This calculation is exact for the supplied prices and
frontiers. A timing prediction can still be wrong.

The capacity applies to persistent allocations. A caller reserves common
workspace separately. This model admits only direct conversions. It
cannot price eviction, aliasing writes or overlap.
A changing matrix produces a new value at every write. For concurrent
resources, construct explicit conversion and dependency groups and compare
makespan using the [execution time model](execution-time-model.md). Adding
times across simultaneously active streams can reverse the ranking.

## Two robot experiments

### Ordered inertia product

The [AgiBot entry](https://github.com/CogniPilot/rumoca/blob/main/examples/benchmarks/agibot_speed/Agibot089NewtonRows.mo)
uses [`massProductRow`](https://github.com/CogniPilot/rumoca/blob/main/modelica/Rumoca/Benchmarks/MuJoCo/Warp/NewtonArithmetic.mo).
The [MicroDuck layout](https://github.com/CogniPilot/rumoca/blob/main/modelica/Rumoca/Benchmarks/MuJoCo/Examples/MicroDuckLayout.mo)
also gathers a packed symmetric matrix. The following counts use the
AgiBot 089 implicitfast capture and MicroDuck's constant tables. Entries
in the product count both uses of an off-diagonal coefficient.

| Fixture | Matrix | Packed coefficients | Ordered product entries | Full rows | Other row widths |
| --- | ---: | ---: | ---: | ---: | --- |
| AgiBot 089 | 61 × 61 | 654 | 1,247 of 3,721 | 6 × 61 | 11, 12, 13, 14, 16, 20, 33 |
| MicroDuck | 21 × 21 | 156 | 291 of 441 | 6 × 21 | 11 |

Test the existing gather, a fixed-index scalar specialization and a hybrid
with the first six rows in a dense panel. The panel requires 366 FP32
values per world on AgiBot and 126 on MicroDuck. Compare directly reading
the original packed values with forming that panel once and reusing it
for subsequent vectors. Reuse index metadata across worlds only after
checking their topology. Numeric coefficients change with the pose. For
one panel, if packing costs P and the dense implementation saves D per
use, the first profitable reuse count is the first integer k with kD > P,
assuming positive D and no overlap. The panel can lose for a single use.

Check the complete original column order and mass addresses before a
specialization. A full row in this fixture does not prove that all incoming
models have the same topology. Retain the original binary32 fused multiply-add
chain per row. Padding with zero multiplies, reducing lanes in a tree or
switching to TF32 can change results. Dense storage does not require any of
those changes.

### Contacts and factorization

For the Newton matrix, try a sparse update of touched cells against a
tile per output block. Include support gathering, publication and
synchronization. Preserve group membership, accumulation order, binning,
pivot checks and private restart on failure. Evaluate the same contact
traces across candidates, including empty, changing and sustained contacts.
An ancestry-only specialization needs proof that each update respects
its support. Cross-branch contacts can invalidate that assumption.

## Integration and acceptance

In Solve, [packed call contexts](https://github.com/CogniPilot/rumoca/blob/main/crates/rumoca-phase-solve/src/packed_substitution/call_paths.rs)
identify the specific invocation. [Factor admission](https://github.com/CogniPilot/rumoca/blob/main/crates/rumoca-phase-solve/src/packed_substitution/ancestry_factor.rs)
checks candidate programs. A useful extension is to retain all proved
alternatives with identical obligations. The [ancestry root fronts](https://github.com/CogniPilot/rumoca/blob/main/crates/rumoca-ir-solve/src/ancestry_elimination/chains.rs)
already expose dense cells and descendant pivots. Use those witnesses for
candidate boundaries. Codegen can supply device prices as it does for
[Map launches](https://github.com/CogniPilot/rumoca/blob/main/crates/rumoca-phase-codegen/src/cuda_map_launch.rs)
and render the chosen program. Preserve the normal fallback when no legal
candidate fits. The resident training templates currently bind arithmetic
owners directly. They would need to consume the chosen implementation to
change GPU execution.

Run `cargo test --locked -p rumoca-phase-schedule layout` for selection
checks. Separately measure prediction errors and the penalty of the chosen
plan against the best measured legal plan. The [RTX 3090 profiles](https://github.com/CogniPilot/rumoca/blob/main/examples/benchmarks/gpu_execution_time/README.md)
exercise one PPO kernel and warmed graph submissions. They do not calibrate
inertia or contact layout costs. Require stage and rollout parity, guarded
memory bounds, unchanged workload and independently repeated end-to-end
gains before changing a training default.

## What should the next optimizer search?

A layout choice leaves several independent decisions open. The compiler
can change the expression graph, choose the boundaries of kernels and
select a schedule inside each kernel. A given layout can win for one
schedule and lose for another. The following experiments keep exact
arithmetic as the default and use ordered captures to reject bad candidates.

### 1. Exploit an invariant robot graph

[NablaEngine, §II-C](https://arxiv.org/pdf/2612.14423) schedules a tree
level at a time within a warp, keeps factors in registers and reuses a
factor when all relevant constraint pieces are unchanged.
[Metamorphysics, §IV](https://arxiv.org/pdf/2612.29337) specializes
fixed joint types and parameters during code generation and keeps dynamic
counts on device. Both are December 2026 preprints. Different contact laws,
learners and GPUs limit performance comparisons.

* Derive row supports, common coefficient runs and independent subtrees
  from topology once. Specialize only the work common to all active worlds.
  Recheck address tables after a model change. Retain runtime checks on
  joint limits and changing contact occupancy.
* Compare one warp per world on MicroDuck with several warps per world
  on AgiBot. Track register spills and occupancy alongside kernel time.
  Keep products in the original column order.
* Reuse the existing retained-direction and factor checks. A new reuse
  rule needs a witness that all factor inputs are unchanged. Matching
  counts alone cannot establish this. A new pose may change inertia
  even when the set of contacts is identical.

### 2. Search computation boundaries and schedules together

[Korch](https://arxiv.org/abs/2406.09465) splits operators into primitives
and uses constrained kernel selection. [Welder](https://www.usenix.org/conference/osdi23/presentation/shi)
prices memory access through tiles. [Mirage, OSDI 2025](https://www.usenix.org/conference/osdi25/presentation/wu-mengdi)
searches kernel, block and thread programs jointly. For Rumoca, use
these techniques to generate alternatives around measured memory traffic.
Allow duplicating a cheap pure index calculation when doing so removes a
global temporary. Do not duplicate writes, failure checks or random draws.
A probabilistic equivalence screen can reject a candidate cheaply.
Acceptance requires the same typed operations, reduction and rounding
contracts and checked dependencies.

[InstantMimic, Fig. 5](https://arxiv.org/pdf/2609.09821) measures reward
computation separately in eager, graph-captured and fused forms. Apply that
experimental design to the pricing of publication, gradient and update
kernels. The hosted benchmark already uses CUDA graphs. Charge fusion
for any added barriers, private memory and lost concurrency. Measure
the remaining device traffic against the captured control.

### 3. Keep search bounded

[Fast and Optimal Extraction for Sparse Equality Graphs, OOPSLA 2024](https://2024.splashcon.org/details/splash-2024-oopsla/144/Fast-and-Optimal-Extraction-for-Sparse-Equality-Graphs)
and [Tensor Seeks Layout](https://arxiv.org/abs/2608.21555) solve distinct
selection problems using graph structure. Try decomposition around small
sets of shared values when the ordered frontier grows wide. Use exact
small cases to measure the penalty of pruning. For larger regions keep
a bounded set of candidates with distinct live storage costs. The current
serial planner provides no optimality guarantee for that extension.
Validate finalists with device timings on a held-out capture. Keep
training defaults unchanged if estimated gains disappear.

### 4. Separate reduction semantics from synchronization

[MuJoCo Warp's determinism options](https://mujoco.readthedocs.io/en/latest/mjwarp/)
separate contact order, constraint order and deterministic atomics.
[NVIDIA's CCCL discussion](https://developer.nvidia.com/blog/controlling-floating-point-determinism-in-nvidia-cccl/)
distinguishes repeatable reduction trees from reproducible accumulators.
Even a fixed tree may round differently from the existing binned sum.
Grouping contributions by destination and retaining the exact deposit,
merge, carry and final rounding rules is an experiment for the parity path.
Ordinary FP32 atomic additions belong in a separate throughput control.

In particular, writing contributions into a list lets the initial Hessian
seed and the record producer overlap. Updating the output in place with
atomics requires the seed to finish before additions begin. The next
consumer still has to wait for the producer in either implementation.

## A measured inertia example

`cargo xtask verify cuda-mass-layout` builds an isolated device probe.
Its scalar step comes from `NewtonStages.accumulateProduct`, exported by
`Agibot089NewtonRows`. The step takes three scalars, so the same compiled
owner runs on both matrix sizes. The Rust host checks both layouts and the
six full rows, reconstructs expected results with ordered FP32 fused
multiply-adds, and compares every product and packed panel bitwise. It
also checks the AgiBot product against active rows of the archived solver.
The probe computes every row, independent of any solver retirement mask.

Run in the CUDA development shell with the compiler, MSL and CUDA
toolchain paths from the [AgiBot benchmark](https://github.com/CogniPilot/rumoca/blob/main/examples/benchmarks/agibot_speed/README.md).
For AgiBot, supply a staged 24-tick solver fixture with `M.bin`,
`Ma_initial_vector.bin`, `Ma_initial.bin`, the row starts and gather.
The probe cycles those 24 matrix/vector pairs across 369 lanes. For
MicroDuck supply a staged walking capture. It takes the real 8,192
first-tick matrices and warm-start accelerations.

```sh
cargo xtask verify cuda-mass-layout "$RUMOCA" "$MSL" "$BUILD/mass-agi" \
  --nvcc "$NVCC" --cccl-include "$CCCL" --cudart-dir "$CUDART" \
  --check --fixture "$AGIBOT_TRACE" --worlds 369
cargo xtask verify cuda-mass-layout "$RUMOCA" "$MSL" "$BUILD/mass-duck" \
  --nvcc "$NVCC" --cccl-include "$CCCL" --cudart-dir "$CUDART" \
  --check --fixture "$MICRODUCK_TRACE" --worlds 8192
```

The RTX 3090 trial used 256 threads per block and the median of 15
interleaved CUDA event samples. Each sample replayed 16 dependent
operations on the same inputs. Times below are microseconds per batched
product or conversion, excluding uploads and audit reads.

| Batch | Packed gather | Full rows grouped, direct reads | Pack alone | Grouped with panel ready | Pack and use once |
| --- | ---: | ---: | ---: | ---: | ---: |
| AgiBot 369 | 8.866 | 8.708 | 3.422 | 8.862 | 11.796 |
| AgiBot repeat | 8.892 | 8.642 | 3.040 | 8.816 | 11.416 |
| MicroDuck 8,192 | 11.792 | 10.776 | 12.956 | 15.898 | 26.024 |
| MicroDuck repeat | 11.636 | 10.720 | 12.868 | 15.920 | 26.456 |

The serial layout selector chose grouped direct reads for both fixtures
at one, two, four and eight products per matrix. Only one use was timed
as a combined graph. The other reuse counts extrapolate from measured
component prices. Even a free panel conversion would have lost to
direct reads in these trials. Grouping the rows saved 1.8–2.8% of
product time on AgiBot and 7.9–8.6% on MicroDuck. The measurements
cover a single operator. No robot training default uses these results.

## Select a layout inside the training graph

The paired CUDA deployment accepts three values of
`[cuda_maps.pair].mass_product`. `packed` visits every column of the
symmetric matrix stored by triangle. `sparse_panels` omits columns outside
the union of the rows assigned to a warp. `cached_panels` also retains
entries between products. The order of the remaining terms is unchanged.

The compiler builds an ancestry pattern from the joint tree and validates
it with Solve’s packed layout checker. A base row can keep a whole panel
dense. A panel of distal joints can skip sibling branches. The producer
checks the body support used by this layout. This check concerns the free
mass product. Contacts and elimination can introduce nonzero entries
outside that support, so the solver still factors a dense triangle.

The deployment tuner times these choices together with scheduling
parameters on a complete physics graph. The objective includes the cost of
the cache, register pressure and their effect on other operations. The
[paired G1 study](https://github.com/CogniPilot/rumoca/blob/main/examples/benchmarks/robot-training/README.md)
records the winning configuration and measures a separate comparison with
PPO included.
