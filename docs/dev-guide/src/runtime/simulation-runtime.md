# Simulation Runtime

The simulation runtime turns a compiled model into trajectories. It is
organized around shared solver interfaces: generic simulation policy lives
in the shared runtime layer, and solver backends are thin adapters.

## Layering

| Crate or package | Role |
|---|---|
| `rumoca-sim` | Simulation orchestration over the compiled model |
| `rumoca-solver` | Shared solver API, result types, report payloads |
| `Rumoca.DifferentialEquations` | Explicit Runge–Kutta stages, BDF/NDF startup, nonlinear iteration, error control and history updates |
| `rumoca_solver::fmi_me::bdf` | FMI callbacks, Jacobian assembly, factor reuse, trial buffers and accepted history |
| `rumoca-input`, `rumoca-input-keyboard`, `rumoca-input-gamepad` | Interactive input devices |
| `rumoca-signal-frame` | Signal payload types |
| `rumoca-transport-udp`, `rumoca-transport-websocket` | External coupling and viewer transport |
| `rumoca-web` | Browser viewer assets |

## Native Compilation Reuse

`native_compilation::NativeCompilationCache::during` scopes Cranelift's
incremental compilation to a host-owned memory budget. Queued functions inherit
that scope on the parallel compiler threads. Each module applies relocations
from its own context. Completed scopes report fresh compilations and hits.

## Shared Responsibilities

These belong in the shared runtime/solver API layer, never duplicated in a
backend:

- event schedules and root handling (zero-crossing location, event
  iteration, `__pre__.*` slot updates at event entry),
- input routing and zero-order-hold behavior,
- result collection and the report payload,
- termination (`terminate`) and assertion handling,
- pacing: `as_fast_as_possible`, `realtime`, and `lockstep` modes.

If two solvers need the same code, it moves into the shared layer. Solver
backends implement the integration method and consume resolved input
values — they must not know about keyboards, gamepads, or transports.

## Numerical Backend Options

`SimOptions::backend_options` carries an optional owned `BackendOptions`
value. The concrete configuration belongs to the selected backend crate:

| `SimSolverMode` | `NumericalBackend` | Concrete configuration |
|---|---|---|
| `Bdf` | `Bdf` | `rumoca_solver::fmi_me::bdf::BdfOptions` |
| `RkLike` | `Rk45` | `rumoca_solver::fmi_me::embedded::Rk45Options` |
| `VelImplicit` | `VelImplicit` | `rumoca_solver::fixed_step::linearly_implicit::VelImplicitConfig` |
| `FixedStep` | `FixedStep` | `rumoca_solver::fixed_step::FixedStepConfig` |

### Adding an explicit fixed-step method

Add a `final parameter Method` to
`modelica/Rumoca/DifferentialEquations/FixedStepMethods.mo`. The component name
is the public method name. Give it a strictly lower triangular stage matrix
and select at most one primary method for each order. Set `endStage` to the
one-based index of the slope at the end of the interval, or use zero for
linear interpolation. Include a numerical test in `Rumoca.Tests`.

Run `cargo run -p rumoca-sim --example numerics_codegen -- --write` to
regenerate the checked tables. The compiler evaluates the declarations.
The same driver interprets every table. For example,
`rumoca_sim::named_fixed_step_backend_options(0.001, "Midpoint")` selects
explicit midpoint, while `fixed_step_backend_options(0.001, 2)` selects Heun.

### Validating solver options

Leave the payload absent to use the selected backend's defaults, including
normal `Auto` selection. An explicit payload requires an explicit solver;
`Auto` does not distribute custom options among candidate backends. Backend
identity, concrete type, build availability and configuration values are
validated before model work or session-cache reuse. A rejected request
returns a typed `BackendOptionsError` rather than silently choosing another
configuration.

Cloning `BackendOptions` shares ownership of its captured value. The runtime
accepts the backend-owned concrete configuration and derives its cache
identity from that validated value. Absence and an explicitly supplied
default are distinct requests; callers do not supply cache keys.

Native embedding hosts can retain the checked component returned by
`SimulationSession::prepare_component`. Store its retained FMI wire with the
compiler build, source dependency identity and exact lowering inputs. Decode
it through `deserialize_fmi_component` and pass it to
`SimulationSession::from_prepared_component` with the matching options. Each
call instantiates its own backend, clock, inputs and integrator history.

A host that starts sessions in the same process can skip the wire: take the
fresh component with `PreparedSimulationComponent::into_component` and pass it
to `SimulationSession::from_prepared_component`. No workspace caller uses this
method; it is kept as an embedding contract.

## Passive Numerical Observation

`simulate_with_numerical_observation` selects the same numerical path as
`simulate_with_diagnostics`. The optional `SettingsCollector` records host
lifecycle facts and settings reported by the selected adapter. Observation
does not choose a solver or replace a failed integration with a different
method.

Requested settings and retained settings are separate records. In
particular, the scalar absolute tolerance and state nominals supplied to a
backend are different facts from its retained per-state tolerance vector.
An initial-step setting describes a configured hint or starting value, not
the first step an adaptive method actually accepts.

Readback distinguishes `Known`, `NotApplicable` and `Unsupported`.
Unsupported readback or exhausted diagnostic storage makes the snapshot
incomplete; it does not change the numerical result or manufacture an
effective setting. Auto capability probes, preparation checks and the
selected run also have distinct construction labels.

Both facades return `SimulationDiagnosticError`. Backend-option admission
errors remain typed, and simulation failures retain their `SimError` and
its existing typed cause when present. Use the error source chain when the
cause or ME stage matters; formatted text alone is not that contract.

## Events at Runtime

The DAE hands the runtime explicit metadata: relations (event condition
surfaces), scheduled events (`sample`), event actions (`assert`,
`terminate`), and the `pre`-slot bindings. The runtime's job is mechanical:
detect or schedule the event, advance to the event instant, write pre
slots, apply discrete updates, and restart integration. No backend
rediscovers event structure from expressions.

## Native Entry Diagnostics

Enable the `rumoca_exec_cranelift::native_entry=debug` tracing target before
constructing native entries to record the first dispatch of each retained
handle by family. This diagnoses which emitted entries a run actually uses;
it does not count all emissions or repeated calls. Embedding hosts configure
their existing tracing subscriber; the CLI accepts this raw target via
`--trace` with its tracing feature enabled.

## Failure Diagnostics

When a simulation produces a non-finite value, the runtime re-runs with NaN
tracing to name the offending variables — the user-facing behavior
documented in the handbook's troubleshooting chapter. Keep that path
working when touching solver internals; it is the difference between a
useful bug report and "solver error".
