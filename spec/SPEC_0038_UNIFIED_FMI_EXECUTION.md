# SPEC_0038: Unified FMI Execution

## Status
DRAFT

## Summary
Rumoca's sole internal solver boundary is FMI 3 Model Exchange. FMI 2/3 Model
Exchange and Co-Simulation are projections or hosts of that interface; eFMI
GALEC/Production Code is the primary safety-oriented code-generation path.

## Specification

The proposed once-built direct-native FMI-LS guest and its closed artifact-to-replayed-root binding are specified by SPEC_0044 rows ME-LSW-003 through ME-LSW-006. These rows grant no implementation or platform admission before their owning qualification gates pass.

Its native library linkage refinement MUST check the actual emitted module and
shared runtime memory contract under SPEC_0044 ME-LSW-003c before static entry
admission. Structural library compatibility alone does not establish that the
guest's allocator, resource buffers, or fresh source root own that entry.

```text
Modelica -> checked IR pipeline -> checked Solve/GALEC kernel
                                      |
                                      +-> FMI 2 ME / CS ----+-> native C
                                      |                     +-> in-process
                                      +-> FMI 3 ME / CS ----+-> packaged FMU
                                      |                     +-> Wasm component
                                      +-> eFMI Algorithm Code / Production Code
```

| Rule | Owner/Where | Brief Justification |
|---|---|---|
| All FMI forms consume one checked kernel | FMI lowering | Prevent semantic drift |
| ME and CS are capability profiles, not backends | target discovery | Avoid duplicate lowering |
| Native, packaged, and Wasm are deployment forms | FMI packaging | Packaging cannot change behavior |
| Deployment admission retains one checked inventory and artifact session; externally compiled assets publish only as a complete declared product | checked capability profile and generic packaging | SPEC_0044 ME-LSW-002 |
| Direct-native publication derives canonical metadata and its build request internally from the same consumed emitted-library/source pair. Native metadata admission checks every published getter, including parameters and constants, against the existing schedule/storage owner; parameter setters are admitted only before `ExitInitializationMode`. The facade retains the original artifact binding through transactional archive publication. | Native publication facade | SPEC_0044 ME-LSW-003e |
| The only solver-facing model interface is FMI 3 ME | simulation runtime | Remove the competing private model API |
| In-process simulation hosts FMI 3 ME with Diffsol | simulation runtime | One lifecycle |
| FMI CS embeds an FMI 3 ME host plus a selected integrator | CS runtime | Reuse integration semantics |
| `rumoca-solver` implements the FMI 3 ME importer/host contract | solver facade | Solver code never consumes `SolveModel` directly |
| Numerical methods implement an internal FMI 3 ME-host integrator contract | solver implementations | Solver choice does not change model semantics |
| Private `MeRuntimeHost` implements `MeSimulationSession`'s sole FMI 3 ME master algorithm | solver facade | The session remains the semantic owner; initialization, Event Mode, discrete-state iteration, output scheduling, and trace roles cannot fork by numerical method |
| Default root-location accuracy uses the existing host time-roundoff policy, independently of state-error tolerances and state units | common host option construction | State accuracy cannot define a duration |
| Numerical plugins implement only `MeIntegratorBackend` | solver implementations | A new solver supplies numerical advance/reset; it cannot invoke FMI lifecycle transitions, schedule observations, or construct traces |
| `MeSimulationSession` is the incremental master algorithm | solver facade | Batch simulation, live stepping, inputs, reset, events, timeouts, and observation ordering share one state machine |
| A replay with the same model, solver options, initial state, seed, and simulation-timestamped inputs must preserve its observation and event sequence regardless of wall-clock execution speed | simulation host | Host load controls throughput. It cannot select solver steps, retime input, or skip an observation used by the model. |
| `FmiComponent` is the only linked or packaged component source | checked FMI projection | Runtime and emitted metadata share one inventory |
| Modelica Integer uses FMI 3 Int64; FMI 2 narrowing checks source starts and bounds before rendering, and checks every dynamic read before conversion | checked FMI inventory and adapters | A narrower deployment cannot silently truncate |
| Native ME instances follow the retained-instance contract: one original immutable Solve root with a once-resolved start time, one private retained owner and lifecycle, pending-resource activation and refusal, original-default Reset, a closed execution inventory, and no retained assertion authority on analysis copies | Native ME execution, SPEC_0044 ME-NAT-001 through ME-NAT-017 | Engine availability, pre-init writes and resource brands survive failures; Instantiate and Reset cannot invent a second resolution or lifecycle |
| Component operations are exact FMI 3.0.2 semantic projections | FMI component | Private extensions cannot become solver dependencies |
| Integrator boundary values use checked constructors and private fields | solver facade | Invalid outcomes never enter the master algorithm |
| Native in-process calls may be zero-copy | FMI host | Preserve current performance |
| Completed-step callbacks execute their event/history dependencies and never evaluate state derivatives solely to populate a cache | FMI component | Numerical plugins request derivatives when their method needs them |
| A speculative event-left observation retains its sampled state and pre-callback FMU snapshot; output evaluation is deferred until publication is required, with the current component state restored on every exit | FMI host | Unpublished candidates must not force complete algebraic evaluation on every integration step |
| Settled-coordinate, factorization, and warm-start reuse, and certification of recovered algebraic coordinates, are valid only under SPEC_0044 ME-NUM-001 through ME-NUM-010 | FMI component numerical projection | Reuse is non-semantic; stale or unchecked reuse cannot move or erase an event |
| Wasm uses the FMI layered-standard WIT profile | Wasm adapter | Avoid a private ABI |
| Deployment admits accessor/interface capabilities on the correlated FMI component before any execution-backend refinement; C admission is a separate consuming refinement | `rumoca-ir-solve::fmi`, SPEC_0044 ME-DEP-001 | Deployment does not require C |
| Native and Wasm hosts expose batched state/variable access | FMI host | Avoid per-scalar boundary overhead |
| Within one fully validated typed getter request, consecutive ordinary time/Y/P reads share one completed public observation; derivative/indicator reads end that scope before executing their own observation and evaluation | Generated FMI getter, SPEC_0044 ME-BATCH-001 | One request-local observation, no cross-request cache or added runtime dirty bit |
| `rumoca-input` writes model inputs only through typed FMI setters | input/runtime boundary | One input lifecycle |
| Input mappings resolve to FMI value references before execution | scenario preparation | Reject unknown or mistyped inputs early |
| Input clocks use `fmi3SetClock`; structural parameters use Configuration Mode | input/runtime boundary | Preserve FMI lifecycle |
| Name-based private solver input setters are prohibited | bindings/runtime | Keep one model API |
| Native slot writes only implement validated FMI operations | linked runtime | Optimization is non-semantic |
| `rumoca-codec` remains bytes-to-signal-frame only | codec facade | Preserve transport neutrality |
| Codec/model mappings use typed batched FMI get/set operations | runtime adapter | One model boundary |
| Invalid codec/model mappings fail during preparation | scenario preparation | No runtime data loss |
| Transport crates move payloads and controls only | UDP/Zenoh/WebSocket | No model semantics |
| Transport timeout, disconnect, and failure remain distinct | scheduler boundary | Prevent false successful steps |
| Transport errors never become no-input or successful-step outcomes | scheduler boundary | Failures remain visible |
| FMI 2 and FMI 3 adapters share semantic state | FMI runtime | Reduce certification surface |
| eFMI GALEC/Production Code remains a main target | eFMI projection | Safety-oriented deployment |
| Symbolic targets project from computable checked Solve | analysis codegen | Avoid duplicate structural analysis |
| Every deployment form retains checked provenance | all adapters | Traceable evidence |
| Unsupported lifecycle capability fails before execution | capability analysis | No plausible bad results |
| Cross-form traces must be equivalent | conformance tests | Packaging is non-semantic |
| OMC comparison consumes a backend-neutral trace-runner contract | parity harness | Preserve evidence across hosts |

### Internal Solver Boundary

`SolveProblem` is compiler IR, projected once into an FMI 3 ME component kernel.
All numerical integrators use only FMI 3 ME lifecycle, state, derivative,
event-indicator, time, continuous-state, and discrete-state operations. They
MUST NOT inspect Solve rows, layouts, opcodes, events, or private runtime objects.

[SPEC_0044 §§6-8](SPEC_0044_FMI_EXECUTION_CATALOG.md#6-common-me-host-and-integrator-contract)
normatively defines the host, integrator, event-domain, deletion, and evidence
requirements. Plugins own numerical steps, never FMI lifecycle transitions,
output schedules, traces, or component-private Modelica state. Step clipping
preserves coefficient-dependent Jacobian refresh and convergence-estimate
policies (ME-INT-004).

The component-facing surface is an exact semantic projection of FMI 3.0.2 ME.
Host conveniences derive only from standard calls and the checked
`modelDescription`; no convenience reveals Solve rows, relation memory,
projection artifacts, internal delay samples or storage layout, or event
ownership. Namespaced annotations may mark a normal FMI variable carrying an
importer numerical bound derived from current Modelica expressions, or a nested
declaration's `input`/`output` prefix; neither is a private component operation
or storage view. The
strict surface and removal disposition are cataloged in
[SPEC_0044 §8](SPEC_0044_FMI_EXECUTION_CATALOG.md#8-strict-fmi-component-surface).

Native static dispatch, borrowed slices, and batching MAY optimize this
interface but MUST preserve its state machine and observable results.

Importer policy selects integrators under the capability and failure-preservation
obligations in
[SPEC_0044 §5](SPEC_0044_FMI_EXECUTION_CATALOG.md#5-automatic-integrator-selection).

### Bounded ME Verification Profile

The linked FMI 3 ME component shares its checked lifecycle aggregate and pure
properties between production and verification. Ordinary tests exhaust small
finite domains; Kani is reserved for symbolic floating-point and typed-state domains
that resist practical enumeration. Normative transitions, obligations, evidence
kinds, bounded domains, and claim limits are in
[SPEC_0044 §1](SPEC_0044_FMI_EXECUTION_CATALOG.md#1-bounded-me-verification-profile).
That bounded evidence does not claim arbitrary-model trajectory correctness,
floating-point accuracy, solver convergence, or end-to-end Modelica refinement.

### Phasing

Code movement MUST prove bit-identical traces against each phase's prior binary, except where stated in the ledger. The phase ledger, exit evidence, and the reduced state-only acceptance contract (`EX002`) are cataloged in [SPEC_0044 §10](SPEC_0044_FMI_EXECUTION_CATALOG.md#10-phasing-ledger-and-state-only-acceptance-contract).

### External I/O Profile Semantics

`rumoca-input` and `rumoca-codec` select neither ME nor CS and own no FMI
instance. The instance-owning host compiles their signal mappings into
a profile-specific I/O schedule. Signal names, types, shapes, causality, and
value references are shared metadata; legal update times and lifecycle calls
are profile capabilities.

| Active profile | Input application | Time advance | Output collection |
|---|---|---|---|
| FMI 3 ME | Host issues typed setters in a legal ME state and processes required events | Selected ME integrator sets time/states and evaluates derivatives | Host issues typed getters at requested observation points |
| FMI 3 CS | Importer issues typed setters at communication points | `fmi3DoStep` | Importer issues typed getters after accepted steps |
| FMI 3 CS with Intermediate Update | Importer may update declared inputs only in supported callbacks | `fmi3DoStep` with intermediate callbacks | Declared intermediate variables may be read in callbacks |

Linked native simulation uses the FMI 3 ME row; packaged or embedded CS uses
the CS row. An unavailable update cadence or intermediate value fails schedule
preparation. Input updates MUST NOT be delayed, dropped, interpolated, or
replaced to make a profile execute.

FMI 2 ME adapts the same component state. FMI 2/3 Co-Simulation is an FMI 3 ME
host with an integration method and communication-step policy. FMU or Wasm
packaging adds only transport and resources. These projections MUST NOT repeat
Modelica, DAE, or Solve lowering.

### Modelica composition

Proposed Modelica interfaces expose the checked model's numerical operations
and accept a Modelica integration function. The ME export binds the
original initialization, derivatives, event indicators and discrete updates,
and retains continuous states; the CS export adds the configured solver
function and advances the component between accepted communication
points. The model keeps its authored time and state events.

The CS composition takes the accepted state and next hard boundary from the
host. A step returns a candidate and continuous extension; the existing
event schedule and root location plan check the interval, truncate at a state
event, settle discrete updates and restart from the right limit. The host
publishes accepted state and records `lastSuccessfulTime`. FMI bindings
own ABI status values, value references, capability declarations, mode
checks, optional callbacks and rollback. The numerical function takes
explicit values, no FMI instance handle; a rejected trial returns the
original state and time. The binding keeps solver control flow and numerical
guards out of the physical model's event indicators.

Introduce it behind the existing checked component, qualified against ME and
CS traces (continuous motion, simultaneous time and state events, `pre`
and `reinit`, rejected trials, early return, FMU state restore) before
replacing the generated solver path.

### Target Surface

| User-visible profile | Solver ownership | Permitted deployment |
|---|---|---|
| FMI 2 ME | Host | linked native, FMU |
| FMI 2 CS | Component | linked native, FMU |
| FMI 3 ME | Host, including Diffsol | linked native, FMU, Wasm |
| FMI 3 CS | Component, optionally Diffsol | linked native, FMU, Wasm |
| FMI 3 ME+CS | Selected at instantiation | FMU, Wasm |
| eFMI Algorithm Code | Integrator/toolchain | eFMU |
| eFMI Production Code | Generated production runtime | eFMU, generated C |
| Fixed-step Rust kernel (`rust-fixed-ode`) | Component: fixed communication step, events located by the component | generated Rust module, no heap allocation |

CLI profiles select one generator's capabilities; independent equation lowering,
initialization, event, and state-machine code are prohibited. A generator that
executes events renders them from the checked scalar event profile and the
`RootLocationPlan` and `EventIterationSchedule` the compiler issued (SPEC_0044
ME-EVENT-002, 004, 006), never from its own derivation, and admits only the
event owners its differential evidence against the common host covers
(SPEC_0044 ME-FIX-001).
A raw derivative-only C kernel may remain an internal fixture, but MUST NOT be
a user-visible target once FMI 2/3 are exposed.

Symbolic exports are not FMI profiles; a symbolic engine's FMI ME host role
is separate.

### FMI-LS-DAE Layered Profile

FMI-LS-DAE is a layered profile of one FMI 3 Model Exchange component, not a
second DAE lowering. The component remains a valid ODE-form ME FMU when DAE
mode is disabled and exposes its original algebraic variables and residuals
when the structural `enableDAEModeVariable` is enabled in Configuration Mode.
The checked-construction, tensor, lifecycle, packaging, versioning, and target
registration obligations in
[SPEC_0044 §3](SPEC_0044_FMI_EXECUTION_CATALOG.md#3-fmi-ls-dae-layered-profile)
are normative by reference. The target stays unregistered until both profiles
execute and their negative controls pass.

The computable primal `SolveProblem` is the required projection input.
Compiler-produced AD, Jacobian, and mass-matrix `SolveArtifacts` are a separate,
optional product: a symbolic backend may consume compatible artifacts or derive
them. Optionality is represented by the presence of the artifact product,
not by silent empty or default derivatives inside a claimed one.

The OMC comparator owns model selection, time grids, outputs, tolerances,
diagnostics, and classification. Runners only compile executable artifacts,
enumerate outputs, execute requested grids, and return traces. Native FMI 3
and Wasm FMI-LS share this contract. The comparator and its inventory depend
on neither Diffsol nor a private Rumoca backend.

### Evidence

CI MUST test the exact standard version, interface profile, platform form, and
advertised capabilities. A profile is user-visible only after its mandatory
positive, negative-control, metadata, ABI, lifecycle, and execution evidence in
[SPEC_0044 §2](SPEC_0044_FMI_EXECUTION_CATALOG.md#2-standards-conformance-ci)
and its cross-form evidence in
[SPEC_0044 §4](SPEC_0044_FMI_EXECUTION_CATALOG.md#4-cross-form-evidence)
passes. Those catalog rows are normative by reference.

## References

- [SPEC_0007](SPEC_0007_IR_PIPELINE.md)
- [SPEC_0034](SPEC_0034_GALEC_EFMI_EXPORT.md)
- [Modelica 3.7 §3.7.2.1 `delay`](https://specification.modelica.org/maint/3.7/MLS.html)
- [FMI validation tools](https://fmi-standard.org/validation/)
- [FMI 3.0.2 specification](https://fmi-standard.org/docs/3.0.2/)
- [eFMI resources and compliance tools](https://www.efmi-standard.org/resources/)
- [FMI layered standard for WebAssembly](https://github.com/modelica/fmi-ls-wasm)
- [FMI layered standard for DAE](https://github.com/modelica/fmi-ls-dae)
- [Rumoca issue #34](https://github.com/CogniPilot/rumoca/issues/34)
