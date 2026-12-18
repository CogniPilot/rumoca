# `fmi3`

## Use case

Use this target for FMI 3.0.2 exchange with native array variables. The emitted
source-code FMU supports both Model Exchange and Co-Simulation over the same
checked component state.

## Contract

- Readiness 1: official schemas, an independent importer, ABI lifecycle tests,
  and numerical ME/CS trace parity validate the source FMU.
- Input: one checked FMI component aggregate linking tensor-shaped DAE variables
  to exact Solve storage runs.
- Output: flat `.fmu`, `modelDescription.xml`, `buildDescription.xml`, and C
  source declared by the package.
- FMI 3 value references address complete tensor variables with declared
  dimensions.
- ME and CS are lifecycle profiles of one kernel, not independent lowerings.
- An enumeration variable is an `Enumeration` with `declaredType` over an
  `EnumerationType` in `TypeDefinitions`, read and set with `fmi3GetInt64` and
  `fmi3SetInt64`; a setter returns an error for an ordinal no literal has.
- Time events (static instants and periodic clocks) are announced as
  `nextEventTime`, and a Co-Simulation step ends exactly at the next one.
- A Co-Simulation step runs the component's `CoSimulationStepPlan`:
  error-controlled Dormand-Prince 5(4) substeps within the setup tolerance
  (1e-6 when the importer defines none), ending exactly at the communication
  point. Accuracy follows the tolerance rather than the communication step
  size; a step that cannot meet it within the plan's substep budget is rolled
  back and returns Discard. The FMI 2 target shares this rule.
  A custom FMI manifest can set `fmi_fixed_step` to a positive duration in
  seconds to select explicit Heun substeps with that maximum size.
- A custom FMI manifest can set `[fmi_co_simulation_accuracy]` to control
  the generated Co-Simulation integrator. `adaptive_method` selects
  `dormand_prince54` (the default) or `bogacki_shampine32` for adaptive
  substeps. `integration_tolerance` is the adaptive default when the
  importer supplies no tolerance.
  `max_root_scan_seconds` bounds the interval between state-indicator samples
  and supplies the resolution for an open-ended experiment. It must advance a
  one-second coordinate. If the scan cannot advance time at the current
  coordinate, the step returns Discard.
  `root_refinement_seconds` sets the minimum search tolerance for state
  crossings. It is capped by the current bracket width. Scheduled-event
  coincidence still uses interval roundoff. Supplied tolerances and
  durations must be positive and finite.

## Unsupported

Public variables keep their FMI value types: Real as Float64, Integer and
enumeration ordinals as Int64, Boolean as Boolean, and String parameters and
constants as String with their literal start text. A String whose declaration
gives no literal start is refused.

The current profile supports parameter-dependent error assertions, including
assertions inside pure array functions, and discrete equations and condition
memories determined by parameters alone. The checked profile retains the
predicates and original messages; invalid parameters fail initialization or the
next FMI evaluation after a legal parameter change. Discrete equations settle
with the parameter bindings in dependency order. Time-, state-, and
input-dependent assertions and discrete updates remain outside this profile.

Dependent parameters retain their Solve initialization assignments, evaluated
in dependency order, and export as calculated parameters. Changing an
independent tunable parameter recomputes these bindings before checking
assertions or reading outputs. An initialization residual runs the runtime's
settled initialization (bindings and the initialization projection alternate
until the bindings stop changing) through the shared projection kernel at the
FMI tolerance. When a row role reads a reconstructed algebraic, each residual
row is evaluated after the algebraic refresh; rows that read no continuous
algebraic (over state and parameter seeds) are evaluated on the instance
coordinates, with each one-row block's isolation of its unknown and the
residual's partial forward Jacobian, as the runtime does. A row reading an
algebraic without such a role, homotopy continuation, delay histories, and
retained state-manifold rows are refused.
A lane target that emits `manifold_kernel` admits the manifold rows: its
`rmc_initialize` certifies the settled states on the manifold, as the linked
kernel does.
A retained state-manifold projection is refused too: FMI 3 Model Exchange has
no call that moves the continuous states at an accepted point. The shared
kernel's `manifold_kernel` projects onto that manifold for a target that drives
it after its own accepted steps; with `device=true` it builds for a lane target
beside `device_kernel`.

The current profile executes state, input, and time events and periodic clocks
through the event iteration of SPEC_0044 ME-EVENT-002 and rejects dynamic time
events, runtime event history, external calls/tables, and random operations. A derivative inside a matrix
product (`J * der(w) = f`) lowers to a Solve IR `LinSolve` that the state
derivative kernel evaluates by the linked kernel's Gauss-Jordan elimination
with partial pivoting; a singular matrix fails the evaluation. A `LinSolve` in
a residual, projection, or initialization block is refused. Algebraic systems
run the shared ME projection kernel of SPEC_0044 ME-PROJ-001, which logs each
site whose fallback rate crosses the policy rate and each fault
(ME-PROJ-003). Built with `RMC_LANE_STATUS`, the kernel logs neither: it
keeps the counts of each site's first crossing, its first fault and its
fault count in the instance's `rmc_lane_status`, which the host copies alone
for `rmc_lane_report` (every crossed site in site order, then the first
fault). A directional derivative's private point reports to its instance,
and restoring an FMU state keeps the reports. The macro adds a member to
`ModelInstance`, so it goes in every translation unit: the units of a lane
build share names of their own and do not link with units built without it,
and its `rmc_lane_report` is a hidden symbol for a host linked with them.
The numeric CUDA example sets `RMC_FMI3_NO_FALLBACK_REPORTS` on every device
unit and publishes it in `hostDefines` for its paired host build. This
layout omits per-block fallback counters. The numerical fallback paths,
assertion evaluation and FMI failure statuses remain available. Build
all units with the same layout flags.
Non-finite refreshed values fail the FMI call and a failed CS step rolls
back its state.
Unimplemented FMI capabilities are absent from metadata and reject at the ABI.

The C sources are split into translation units that compile in parallel:
`model.c` (FMI surface, refresh, kernel), `rmc_assign.c` (exact assignments),
`rmc_rows.c` (residual rows), `rmc_jacobian.c` (forward Jacobians),
`rmc_isolators.c` (isolators and causal runs), and `rmc_functions.c` (pure
functions), sharing `model.h`.

## Verification

- `suite_template_runtime` validates official FMI 3.0.2 schemas, FMPy, FMI-VDM, source
  declarations, direct C ABI lifecycle, native-array access, and execution.
- ME and CS traces are checked against the analytic solution, FMI 2, and the
  linked checked kernel.
- Metadata and ABI negative controls prove unsupported capabilities stay absent.
- `packaged_fmi_tensor_products_and_transpose_match_independent_numpy_values`
  checks rectangular matrix/vector products and rank-three transpose against
  NumPy through both interfaces and FMI versions.
- `packaged_fmi_mass_matrix_derivatives_match_the_matrix_exponential` runs
  `J * der(w) = -w` (issue #363), including a pivoting inertia tensor, through
  both interfaces and FMI versions against the matrix exponential.
- `cargo test -p rumoca --features template-runtime-tests --test suite_template_runtime -- backend_template_runtime_regression::fmi2_and_fmi3_consume_an_exact_isolable_algebraic_schedule`
  proves both FMI consumers accept the checked exact schedule through their shared C kernel.
- `cargo test -p rumoca --features template-runtime-tests --test suite_template_runtime -- backend_template_runtime_regression::fmi3_exact_runtime_`
  compiles and runs final-step refresh, non-finite rollback, and chained-singleton
  order discriminators against the rendered C.
- `cargo test -p rumoca --features template-runtime-tests --test suite_template_runtime -- backend_template_runtime_regression::fmi2_and_fmi3_reject_a_tunable_algebraic_coefficient`
  proves the explicit profile fails closed when a runtime coefficient would
  require a residual solver.

## Example

```sh
rumoca compile Plant.mo --model Plant --target fmi3 --output generated
fmpy validate generated/Plant.fmu
```

## Internal arithmetic precision

The built-in targets use binary64. To select binary32 when deploying generated
FMI C, copy the target directory and set `fmi_call_precision = "f32"` at the
top level of its `target.toml`. Add `"f32"` alongside `"f64"` in
`[capabilities.tensor].dtypes`, and pass the directory to `--target`.

The choice applies to retained typed functions and their nested calls.
Function inputs convert at the scalar boundary and results widen on return.
The FMI variable types, scalar equations, time integration, and event
localization use the original precision. Binary32 can change function results,
assertion decisions and trajectories, so compare tolerances on the intended
workload. `RMC_FMI_CALL_REAL_BITS` in the generated `model.h` records
the selected width. The checked typed dense linear-solve operation currently
requires binary64.

`[specialization].integer_deployment` selects physical Integer widths for
typed C and CUDA functions. The built-in FMI 3 target uses `"compact"`. Solve
may issue 32-bit arithmetic for a proved range and 8-, 16-, or 32-bit cells for
private lookup tensors. Use `"word"` to limit narrowing to 32 bits, or
`"wide"` to use 64-bit cells and arithmetic throughout. All choices preserve
the same checked Integer semantics and FMI interface.
