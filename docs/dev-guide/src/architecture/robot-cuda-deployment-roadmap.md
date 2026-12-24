# Standalone CUDA deployment for AgiBot and MicroDuck

Finish the pinned SONIC 089 AgiBot and MicroDuck deployments through one
Modelica → Solve IR → CUDA path. Rust owns preparation, launch, replay, and
benchmark orchestration. Modelica owns physics, geometry, state transitions,
and task equations. The parity target uses the pinned reference launch
schedule and precision. The candidate compiles and runs in an environment
without Python, Warp, or MuJoCo. The reference comparison runs separately.

The release gate covers physics, machine code, and matched training throughput
on both robots. After that gate passes, add a faster target and keep the
parity target available for diagnosis and regression testing.

## Verified starting point

Tested on the RTX 3090 with MuJoCo Warp 4.1.0, Warp 1.20.1, CUDA 13.4.92,
and CCCL 3.4.3.

| Scope | Current evidence |
| --- | --- |
| Standalone deterministic scatter | Rust builds and runs radix sort, integer counter prefixes, binned reduction, and publication through the Modelica CUDA target. The binned probe matched 15,000 Binary32 outputs against the stock native library. The radix and counter checks include matching machine code, with a checked relocation difference for the counter diagnostic. Binned reduction and publication still differ at the instruction level. |
| Integer buffers | The standalone target runs aligned 32-bit and 64-bit fills and strided Integer scans. All five entry sections match the pinned Warp machine code. The captured AgiBot rollout replaced 16 fills and two scan pairs. MicroDuck replaced 18 fills and one scan pair. Both retained bitwise rollout and PPO results. |
| Rust-owned graph | `rumoca-exec-cuda` loads cubins and binds device buffers and graph dependencies. A compiler-issued Map composition matched 32,896 results bitwise against the generated CPU reference across two replays over 257 worlds. |
| AgiBot free-motion prefix | `cargo xtask verify cuda-sonic-free-prefix` renders Modelica device functions through the CUDA target's Jinja templates and assembles four cubins. The Rust graph replays eight stages from kinematics through sparse mass assembly. On the RTX 3090, it matched 23,216,640 Binary32 values from frozen MuJoCo Warp outputs across 320 worlds and 24 snapshots. Later stages, rollout integration, machine-code parity, and throughput remain open for this direct deployment. |
| AgiBot collision rollout | At 320 worlds over 24 physics steps, matched 48,998,424 checked values, 2,945,328 constraint fields, and 1,117,038 sorted contact fields bitwise. Both paired PPO runs matched actor and critic weights. The captured graphs matched 361 launch descriptors and 754 dependency edges. |
| MicroDuck walking and PPO | At 1,024 worlds over 192 policy steps and 768 physics substeps, matched 1,806,918,645 values bitwise. Also matched six PPO updates and 147,456 policy transitions per engine. The captured walking graphs matched 294 launch descriptors and 627 dependency edges. |

The latest same-process captures retain the original CUDA function handle for
20 of 361 AgiBot launches and 98 of 294 MicroDuck launches. Five rebound
AgiBot launches reuse their original entry names. The next inventory must
establish the provenance of each loaded module and entry. Both robot rollouts
still depend on a Warp-built graph and use stock kernels for portions of
collision, constraints, and conditional control.
Standalone training throughput remains unmeasured. [AgiBot verification](../../../../examples/benchmarks/agibot_speed/README.md#standalone-binned-force-scatter) · [MicroDuck verification](../../../../examples/benchmarks/microduck_training/README.md)

## Delivery sequence

### PR 1 — Record the reference deployment and candidate provenance

- Pin the exact robot geometry, initial state, actuator mapping, task,
  numerical settings, batch sizes, policy checkpoint and seeds, GPU
  architecture, driver, and toolchain. Use the SONIC 089 model on both sides of
  the AgiBot comparison.
- Export the reference's entry and cubin hashes, reachable calls, parameter
  ABI, grid and block dimensions, conditional and child-graph edges, buffer
  layouts, and captured stage inputs and outputs. Include the temporary setup
  and diagnostic kernels.
- For each graph entry, record its originating module, owning Modelica
  function when available, and the remaining work to generate or check it.
  Track the closeout inventory for both robots. Preserve upstream attribution
  on derived implementations and CogniPilot attribution on Rumoca work.

**Exit test** — Reproduce both pinned baseline captures. Account for every
launch and every graph edge, including entries whose names stay the same.

### PR 2 — Construct and run the graph in Rust

- Extend the prepared schedule to describe launch partitions, typed live
  buffers, parameter ABI, scratch lifetimes, aliases, dependencies, and
  conditional regions. Derive these facts from Solve IR and specify the
  reference block sizes, precision, and tuning policy in `target.toml`.
- Make the Rust runner allocate the buffers and build the graph directly
  from prepared artifacts. Reuse the verified standalone scatter modules.
  Put reset, initialization, state export, and observation on the normal
  model entry points. Reuse the same runner for both robot models.
- Bring up the matched AgiBot free-motion step first, including kinematics,
  mass and inertia, actuation, and integration. Keep the graph and stage
  buffers resident across the 24-step sequence.

**Exit test** — The candidate free-motion executable starts in a clean
environment without the reference libraries. It matches the frozen reference
at each stage and across the full rollout, with launch topology and argument
layouts checked.

### PR 3 — Complete the Modelica collision and constraint inputs

- Bring the matched geometry, pair masks, shape parameters, and body mappings
  into the Modelica packages. Retain source provenance and validate asset
  units and frames against the frozen reference data.
- Close the remaining broad-phase scan and compaction, convex dispatch,
  manifold handling, contact grouping, remapping, and sparse row packing.
  Carry the stable tie rules, ordering keys, capacity limits, and ownership
  through the checked schedule.
- Exercise ground contact, self-contact, grazes, empty contacts, and overflows.
  Include the different contact capacities used by AgiBot and MicroDuck.

**Exit test** — On identical inputs, compare pair IDs, contact counts and order,
witnesses, live row counts, sparse indices and values, and overflow status.
Run the generated stages inside the native Rust graph.

### PR 4 — Close solver, control, and machine-code parity

- Carry factorization, residual and force updates, warm starts, line search,
  solver convergence, and the conditional control launches into the prepared
  graph. Move any remaining fills, scans, sparse copies, and diagnostic
  launches onto the same deployment contract.
- Close the Binary32 and Binary64 binned reduction and publication instruction
  differences. Preserve floating-point operation order, widening, narrowing,
  and contraction as checked compiler facts. Require one matching generated
  implementation for each pinned stage.
- Compare the loaded cubin entries and their reachable device functions
  against the frozen reference. Verify relocation differences by resolving the
  target symbol and data. Keep every other instruction difference open until
  it is resolved.

**Exit test** — Both robots complete standalone contact rollouts. Save the
bitwise comparisons of contacts, constraints, forces, and state alongside the
launch, ABI, and machine-code checks. Every reachable entry has a provenance
record and evidence for the pinned parity contract.

### PR 5 — Complete standalone training and the throughput gate

- Connect the native Rust graph to observations, action application, reward,
  termination, reset, and policy updates. Use the same realized task
  parameters, checkpoint and optimizer state, random draws, transition count,
  and observation and action cadence in both runs.
- Establish matched CPU and GPU baselines for each robot. Use the pinned CPU
  MuJoCo path on an equivalent task and label its engine explicitly. Pin CPU
  core count, threading and affinity. For GPU use the same RTX 3090, world
  count, and substeps for candidate and reference. Record setup and compile
  time separately.
- Compare rollout tensors, losses, and actor and critic weights. Run warmed,
  independent throughput trials in alternating order. Report end-to-end policy
  transitions per second and physics world-steps per second, with run-to-run
  variation and stage timing. Use enough paired trials to resolve an ambiguous
  result before claiming throughput parity.

**Exit test** — A fresh checkout trains both robots through the native path.
The matched CPU and GPU reports show at least reference throughput for both
robots and pass the numerical and deployment checks. Publish the reproducible
commands, artifact hashes, raw results, and provenance with the parity change.

### PR 6 — Make the native path faster

- Keep both models on the pinned parity target for the regression suite.
  Use a separate target for improvements. Rank legal scheduling changes with
  the Rust cost model and measured hardware resources. Prioritize the measured
  critical path, then test fusions, layout changes, scratch reuse, and launch
  variants under the same numerical contract.
- Validate shortlisted candidates through the same training path and report
  stage counters and full training throughput. Require a reproducible
  improvement for AgiBot on the same hardware and workload and preserve the
  MicroDuck gates.

**Exit test** — The optimized target exceeds stock MuJoCo Warp's end-to-end
AgiBot training throughput in repeated paired runs, with the original parity
target and both robot qualification checks available.

## One-day execution plan

Target the pinned workloads on one RTX 3090. Run GPU comparisons sequentially
and keep the two existing robot rollouts as the regression checks.

| Elapsed time | Checkpoint |
| --- | --- |
| 0–3 hours | Inventory stock modules in both captures. Port the shared buffer fills and strided Integer scans. Re-run both captured robot comparisons with the standalone modules. |
| 3–8 hours | Build the Rust-owned graph from prepared artifacts, including buffer allocation and reset. Bring up one AgiBot free-motion rollout in a clean process. |
| 8–14 hours | Close the remaining collision, sparse row, conditional control, and solver stages. Run the pinned AgiBot collision and MicroDuck walking fixtures on the native graph. |
| 14–20 hours | Run matched training, close machine-code discrepancies, and repeat the CPU and GPU parity measurements. |
| 20–24 hours | Audit both parity gates and reproduce qualifying runs from a fresh build. If they pass, profile AgiBot and test the first measured optimization through the same training benchmark. |

These are execution checkpoints. Machine-code discrepancies and the amount of
reference-owned graph state are the largest uncertainties. At the 24-hour
checkpoint, report the exact remaining entries and first divergent stage if
any gate is open. Keep deployment and throughput measurements separate until
both qualify.

The compiler architecture, target scheduling rules, and cost-model work are
covered in the [heterogeneous execution roadmap](heterogeneous-execution-roadmap.md).
