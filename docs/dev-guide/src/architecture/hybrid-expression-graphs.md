# Choosing scalar, sparse and dense regions

The most useful question for a compiler is **where does expanding a compact
operation into scalars save time for the entire computation?** A local win
can disappear if two downstream operations need a matrix that the expansion
has broken apart. Conversely a sparse gather can be an excellent input to a
small dense computation.

Rumoca can preserve one structured Solve program and make separate decisions
about expression granularity, storage and execution. The new Rust planner
tests layout selection given legal alternatives. Automatic discovery of
regions and deployment of the selected variants in training remain open.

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

[`rumoca-pass-schedule::layout`](../../../../crates/rumoca-pass-schedule/src/layout.rs)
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

This first version requires storage for all retained copies and admits only
direct conversions. It cannot price eviction, aliasing writes or overlap.
A changing matrix produces a new value at every write. For concurrent
resources, construct explicit conversion and dependency groups and compare
makespan using the [execution time model](execution-time-model.md). Adding
times across simultaneously active streams can reverse the ranking.

## Two robot experiments

### Ordered inertia product

The [AgiBot entry](../../../../examples/benchmarks/agibot_speed/Agibot089NewtonRows.mo)
uses [`massProductRow`](../../../../modelica/Rumoca/Benchmarks/MuJoCo/Warp/NewtonArithmetic.mo).
The [MicroDuck layout](../../../../modelica/Rumoca/Benchmarks/MuJoCo/Examples/MicroDuckLayout.mo)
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

In Solve, [packed call contexts](../../../../crates/rumoca-phase-solve/src/packed_substitution/call_paths.rs)
identify the specific invocation. [Factor admission](../../../../crates/rumoca-phase-solve/src/packed_substitution/ancestry_factor.rs)
checks candidate programs. A useful extension is to retain all proved
alternatives with identical obligations. The [ancestry root fronts](../../../../crates/rumoca-ir-solve/src/ancestry_elimination/chains.rs)
already expose dense cells and descendant pivots. Use those witnesses for
candidate boundaries. Codegen can supply device prices as it does for
[Map launches](../../../../crates/rumoca-phase-codegen/src/cuda_map_launch.rs)
and render the chosen program. Preserve the normal fallback when no legal
candidate fits. The resident training templates currently bind arithmetic
owners directly. They would need to consume the chosen implementation to
change GPU execution.

Run `cargo test --locked -p rumoca-pass-schedule layout` for selection
checks. Separately measure prediction errors and the penalty of the chosen
plan against the best measured legal plan. The [RTX 3090 profiles](../../../../examples/benchmarks/gpu_execution_time/README.md)
exercise one PPO kernel and warmed graph submissions. They do not calibrate
inertia or contact layout costs. Require stage and rollout parity, guarded
memory bounds, unchanged workload and independently repeated end-to-end
gains before changing a training default.
