# `cuda-ode`

## Use case

Use this target to evaluate one hybrid ODE model across many independent lanes
on an NVIDIA GPU—for Monte Carlo analysis, parameter sweeps, ensemble filters,
or batched control-design workloads. The host owns allocation, launch policy,
and integration (including event location and stopping at time events).

## Contract

- Input: checked Solve IR, lowered with the scalar simulation profile.
- Every CUDA thread evaluates one checked `(y, p)` lane with explicit strides.
- Algebraic variables: when every algebraic slot has an issued exact
  assignment (`exact_algebraic_assignments`), the kernels assign them in
  checked order (`<model>_refresh`, `<model>_refresh_batch`).
  `<model>_rhs_batch` settles the algebraics in place, then writes derivatives.
  Large exact-assignment matrix products with proven contiguous operands read
  the operands in place and accumulate in the issued order. The first product
  seeds each dot, preserving its sign when it is zero.
  A refresh that retains projection stages (coupled or implicit algebraic
  blocks) runs the shared Model-Exchange projection kernel
  (`fmi3/me_projection.jinja`, SPEC_0044 ME-PROJ-001), compiled into the
  source for the device: the target holds no projection solver of its own and
  does not declare `algebraic_projection`. A source that embeds the kernel
  builds with nvcc only: the kernel includes libc headers NVRTC lacks. Each
  lane owns one kernel instance (its coordinate, projection workspace and
  fallback counters) in a device
  buffer of `<model>_LANE_WORKSPACE_BYTES` bytes per lane that the host
  allocates and attaches once with `<model>_workspace_init_batch` before any
  other kernel. `RUMOCA_LANE_INDEX` (default
  `blockIdx.x * blockDim.x + threadIdx.x`) names the calling thread's lane.
  The algebraic slots a kernel receives are the warm start of its
  projections (SPEC_0044 ME-PROJ-005).
  `<model>_refresh_batch` and `<model>_rhs_batch` report a failed refresh in
  `status`, and `<model>_event_update_batch` reports it as `-1` passes.
  The kernel keeps each lane's fallback and fault reports (SPEC_0044
  ME-PROJ-003) in `<model>_LANE_STATUS_BYTES` bytes at offset
  `<model>_LANE_STATUS_OFFSET` of the lane's instance: the host copies them
  back and passes each copy to `<model>_lane_report`, which gives its sink
  the FMI component's categories and messages.
- State manifold: when index reduction retains constraints over the states
  (`<model>_MANIFOLD_BLOCKS` is not 0), the same kernel certifies the
  initialized states on them and `<model>_project_states_batch` moves the
  accepted states of every lane back onto them. Launch it after each
  accepted step; it reports a failed projection in `status`.
- Events: `<model>_event_indicators_batch` returns the root functions
  (those of the relation memories, then the crossings whose relation the
  rows read directly, such as `time < Tclose`; function assertions
  have none),
  `<model>_event_update_batch` iterates relation memories and discrete
  equations to a fixed point, and reports a non-finite root as `-1` passes.
  It re-encodes each relation from the sign of its root alone, so the host
  launches it where a located crossing has changed the root's sign. Static
  time events are listed in the host array `<model>_time_events`.
- A checked single periodic parameter partition exports
  `<model>_clock_schedule` and `<model>_clock_tick_batch`. The host dispatches
  that entry once per occurrence of the rational schedule, after initialization.
  The kernel publishes complete result ranges in clock order and commits
  ordinary `pre` bindings after the tick settles. A failed tick reports `-1`
  and restores the parameter ranges written by the clock.
- Delays: per-lane history ring buffers (`<model>_DELAY_HISTORY_STRIDE`
  doubles per lane, capacity `<model>_DELAY_CAPACITY`), with
  `<model>_delay_init_batch`, `<model>_delay_apply_batch` (before each RHS)
  and `<model>_delay_commit_batch` (after each accepted step). A lane reads
  its history as the runtime does (`delayed_value`), and reads NaN for a
  delay time outside `[0, delayMax]` or a time older than the points its
  ring kept. It keeps the values it read from the history alone and writes
  them again at the same time and delay times, until the next point.
- Initialization: `<model>_load_starts_batch` writes the compiled start values,
  `<model>_initialize_batch` runs the parameter and start bindings and the
  initial event. Initial equations solved for states or `fixed = false`
  parameters run through the shared kernel's `rmc_initialize`, per lane, as
  the C FMI components do (`status` adds 2 when it does not converge;
  `<MODEL>_INIT_TOLERANCE` can be overridden with `-D`). The shared kernel
  admits the initial equations of the C profile: rows evaluated on the
  settled algebraic refresh, and rows over state and parameter seeds that
  read no continuous algebraic. A delayed value equals its source while
  initializing (`delay(u, ...) = u`, MLS §3.7.2): `rmc_initialize` holds it
  there before each pass and refreshes it after the projection, and
  `<model>_delay_init_batch` then starts the history from the initialized
  lane.
- Functions: pure-function bodies that cannot be inlined (data-dependent
  loops, such as table interpolation or sorting) are emitted as typed
  `__device__` functions. A failed error-level assertion inside one fails
  the call, which makes that lane's results NaN as a domain error does; the
  lane does not locate it as an event. Allocate `<model>_TYPED_WORKSPACE_BYTES`
  bytes per lane and attach the buffer with `<model>_typed_workspace_attach`
  before running the generated entries. The stride covers the linked call
  frame. The calling scope provides argument and result storage.
- Floating-point contraction: nvcc fuses a multiply and an add into one FMA
  by default, which rounds once where the C printers round twice. Build with
  `--fmad=false` for results bit-identical to `c-ode`.
- Code size: the device build of the shared kernel keeps every function
  that many entries reach out of line (`__noinline__`): its program
  dispatchers, split into groups of consecutive programs; its runs of whole
  programs (parameter bindings, initial residual, initial delay rows,
  state-manifold rows), split into runs of a bounded number of operations;
  and its typed pure functions. Past these bounds, only a single program
  grows a function of the shared kernel with the model. The host C
  components keep their own inlining. The exact-assignment lane refresh
  also groups whole programs into bounded out-of-line functions. Proven
  read-only typed literal tables use one device array shared by the lanes.
- `<model>_EVENT_MAX_PASSES` can be overridden with `-D`.
- Build option: `-DRUMOCA_OMIT_INITIALIZATION` leaves out what only
  initialization uses (parameter and start initialization, start tables,
  bindings, `<model>_initialize_batch`), for a device build whose host
  initializes the lanes.

## Ordered refresh launches

A directory target can select a CUDA source template that sets
`export_refresh_stages = true` before including `cuda-model-ode.cu.jinja`.
For a checked assignment-only refresh, the template exports
`<model>_refresh_stage_0` through `<model>_refresh_stage_N` in the order of
the checked refresh runs used by the ordinary entry.
Each takes the same arguments as `<model>_refresh_batch`. Submit all entries
in order with the same time, buffers, strides, and lane layout. Keep those
buffers resident and commit the resulting state after the last entry. A
refresh with a shared projection kernel requires the ordinary batch entry.

## Fixed packed calls

A directory target based on `cuda-ode` can set `cuda_packed_calls = true`
at the top level of `target.toml`. For Binary64, declare a positive
`tile_bytes` budget in `[specialization]` and use portable arithmetic. For
Binary32, select `call_precision = "f32"`, include `"f32"` in
`capabilities.tensor.dtypes`, and select `device_arithmetic = "nvptx-f32"` in
`[specialization]`. The existing
`max_unrolled_operations` setting bounds the expansion of proved ancestry
factorization and substitution. `integer_deployment` selects the width
policy for checked integer operations.

The renderer selects a packed loop or fused multiply-add gather only at a
call with a matching Solve proof for its literal inputs. Other calls use
their typed bodies. The ordinary batch entries use one thread per instance.

Set `tile_bytes` in `[specialization]` to export cooperative ancestry factor
stages that fit the declared shared-memory budget. The generated
`rmc_packed_ancestry_factor_<context>_warp_batch` entry takes separate compact
per-world ranges for the input, packed result, inverse pivots, and Boolean
status, followed by the world count. Launch one 32-thread block per world.
Solve first considers independent chains with a shared separator. For other
ancestor-closed layouts, it can group independent destination cells by
ancestry level while retaining each cell's original pivot reduction order.
A failed phase restarts the checked scalar factor before publishing any
results. The renderer exports `<model>_refresh_warp_batch` and
`<model>_rhs_warp_batch` with the arguments of their corresponding scalar
batch entries. Launch one 32-thread block and allocate one workspace slice per
world. Both entries index the workspace by block index. On compute capability
7.0 or later, the warp joins lane zero at each checked factor call. Earlier
devices run the whole entry on lane zero. The clock kernel uses its scalar
call entries.

`[cuda_maps]` can enable cooperative Maps with `warp_scratch_bytes`, which
bounds bytes shared by the warp. `warp_local_bytes` bounds each worker's
private storage, including the largest linked call frame. Omit it to use
the specialization's local budget. Maps that exceed either limit use the
ordered entry. A Map proved with portable arithmetic can use its issued
Binary64 or Binary32 point type in the cooperative path.

Set `cuda_local_arrays = true` at the root of a CUDA Solve target
with typed C owners to place eligible arrays in private storage up to
the `[specialization]` table's `local_budget_bytes`. By default these
arrays stay in the workspace. With private arrays enabled, a Map point
that calls another owner uses the ordered entry. The linked workspace
alone cannot bound the callee's private arrays.

A directory target can extend `cuda-model-ode.cu.jinja` and override
`cuda_periodic_execution` to substitute a checked clock implementation.
The base template still provides the Solve clock schedule, initialization,
and history commit used by initialization. The specialized target defines
its launch geometry and publishes its clock results in the Solve layout.

Unclocked error assertions use their Solve IR action guards after the
initial event or an event update settles. A failed guard reports a lane
failure through the initialization status or event pass count. When a model
has these assertions, launch `<model>_check_assertions_batch` at each
accepted endpoint without an event. It settles the algebraics and writes
one status per lane.

## Unsupported

This is not an NVRTC executor, an FMU, or a full simulator: there is no
integrator. Initial equations outside the C initialization profile (a row
reading an algebraic without a settled row role, homotopy), a reduced chart
set with alternate charts, clock-owned error assertions, assertions with
discrete observation refresh, linear-solve tensor
ops, clocks outside the single-pass parameter profile, external functions,
callbacks, and unsupported operations fail
before source is written. No GPU availability is inferred from successful
source generation.

## Verification

- `cuda_ode_generated_kernel_compiles_and_executes_cpu_emulation` checks batched
  indexing and numerical outputs without requiring a GPU.
- `cuda_ode_generated_kernel_compiles_with_required_nvcc` is a required CI source
  compilation with the pinned Nix CUDA compiler.
- `cuda_ode_ladder_settles_its_nonlinear_nodes_per_lane`,
  `cuda_ode_torn_block_settles_from_any_tear_guess` and
  `cuda_ode_lanes_solve_their_initial_equations_with_the_shared_kernel` run
  the shared projection kernel per lane in CPU emulation.
- `cuda_ode_builtin_target_rejects_linsolve_before_writing_source` is a
  negative control.

## Example

```sh
rumoca compile Ensemble.mo --model Ensemble --target cuda-ode --output generated
nvcc -c generated/Ensemble_ode.cu
```

For device profiling with a separate Clang/LLVM pipeline, emit device bitcode
with `-O1 -Xclang -disable-llvm-passes -ffp-contract=off -gline-tables-only`,
then run the LLVM optimization passes before emitting PTX. At `-O0`, Clang
marks generated functions `noinline` even with `-disable-O0-optnone`. This
prevents the later passes from inlining small regions and can increase
thread-local memory traffic. The generated source still explicitly marks
shared functions that need out-of-line emission.

## Pointwise stages

Add `[cuda_maps]` to a directory target to request separate CUDA entries
for proved pointwise stages. `min_points` sets the minimum domain size
and defaults to one. The entry `<model>_map_<family>_batch` defaults to one
logical worker per point per world. Set `points_per_thread` to assign a
strided set of points from the same world to each logical worker.

A directory target can include `cuda-map-dispatch.json.jinja` in a second
artifact. It prints each issued stage's family, workspace bytes per thread,
worker and point counts per world, result type, and captured input positions
and types. For a proved composition, it prints the stage families in
dependency order. Launch them on one stream, passing each stage's result
buffer as the next stage's sole input. For stage inputs, pass a device array
of pointers to tightly packed, world-major buffers. Use disjoint storage for
inputs, results, and workspace. If statuses are requested, allocate one
status cell per point.

Use a one-dimensional grid. `block_threads` defaults to 128.
Divide the logical worker count across all worlds by that width and round up
to get the full grid size. For a positive `occupancy_waves` (default
eight), cap the grid at that many times the loaded kernel's maximum resident
blocks across the device. Threads in the capped grid stride through the
logical workers. Allocate workspace for the smaller of the logical worker
count and the launched thread count, and skip the launch for zero worlds.
These initial settings follow the launch choices in [MuJoCo Warp 4.1.0's
pair broad phase](https://github.com/google-deepmind/mujoco_warp/blob/f102bd8578f182d8352fe251d4102dfaacfeaf5c/mujoco_warp/_src/collision_driver.py#L1075-L1115).

### Choosing the width of a checked Map

A directory target can supply per-launch costs for a specific model, build,
device and batch. For example, these illustrative timings choose 64 threads
for family 3 on a 256-point domain.

```toml
[cuda_maps]
block_threads = 128
timings = [
  { family = 3, points = 256, block_threads = 128, duration_ns = 8500 },
  { family = 3, points = 256, block_threads = 64, duration_ns = 7100 },
]
```

Read family and point counts from the target's dispatch table. Measure
each candidate with its matching launch bound. Include the baseline in
each group of timings. Costs must be positive and each width unique.
Keep the target local to that deployment. Refresh the measurements if
family numbering, code, hardware, compiler flags or batch size change.
The lookup uses family and point count only.

The scheduling pass preserves the default on ties or missing measurements.
It chooses one width per family for both the kernel launch bound and the
host dispatch entry. When every stage has a cost, the composition's
`estimated_ns` includes each invocation on the ordered stream. This
estimate excludes transfers and host launch delays. A cost cannot enable
a Map that failed Solve's independence or fault checks.

A caller can place the stage in a CUDA graph before the first consumer of its
result. Rust hosts can bind the emitted symbol with
`CudaDriver::bind_pointwise_map`, allocate its reported workspace, and
enqueue it with resident buffers. A model's ordinary refresh evaluates the
original Map as part of its body.

Set `warp_scratch_bytes` in `[cuda_maps]` to also admit a standalone Map
inside `<model>_refresh_warp_batch` or `<model>_rhs_warp_batch`. The
setting bounds the per-world shared storage for captures and a private
result. The plan uses one warp per world and disjoint point results.
An index fault discards the private result and runs the original ordered
loop to report the first failing point. Maps outside the declared scratch
and local-frame budgets keep the ordered loop. A value of zero leaves this
mode disabled.
