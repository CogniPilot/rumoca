# SPEC_0041: Crate Ownership Catalog

## Status
REFERENCE

## Summary

Lookup catalog of single-source helper owners, session-owned state, session
persistence, layer ownership, codegen target and command ownership, and the
process allocator referenced by
[SPEC_0029](SPEC_0029_CRATE_BOUNDARIES.md).

## How To Use This Catalog

This annex holds no rules of its own. Every row below is a SPEC_0029 ownership
assignment and is **normative by reference from SPEC_0029**; the owning section
in SPEC_0029 states the governing requirement and links here. Adding, moving,
or removing a row is a spec change, not an implementation detail.

## Specification

### 1. Single-Source Helper Catalog (SPEC_0029 §3b)

Direct-native FMI publication reuses `rumoca-ir-solve::fmi` metadata/getter coverage and the phase-codegen canonical lazy declaration projection. `rumoca::native_fmi_ls` owns source-correlated rendering, artifact identity/request issuance and final transactional packaging; `rumoca-sim` continues to own the paired whole-graph linker. None of these owners adds a second XML/VR inventory or execution engine (SPEC_0038, ME-LSW-003e).

Each helper has exactly one implementation in its listed module; callers MUST
import that path.

| Helper(s) | Owner | Notes |
|---|---|---|
| `resolve_scenario_codegen_target` | `rumoca-compile::scenario` | Shared scenario-relative target context for Python and LSP; built-in target IDs remain unchanged. |
| `build_identity`, `build_merge_parents` | `rumoca-tool-build-info` | One std-only leaf build script records the exact short Git commit, dirty marker and merge parents, tracking resolved HEAD/ref/index/packed refs and returning `None` when Git cannot determine identity. CLI and bindings depend on this owner directly; foundation, IR, evaluation and phase crates neither depend on it nor re-export it. Source-only commit identity changes must not invalidate compiler foundations. |
| `balance`, `balance_detail` | `rumoca-phase-dae::balance` | DAE equation/unknown balance arithmetic |
| `to_dae`, `to_dae_with_evidence`, `DaeConstructionResult`, `construction_evidence` | `rumoca-phase-dae::construction` (public projections in the crate root) | Canonical construction issues the DAE and its balance/ordered structural-selection evidence from one prepared Flat analysis; compiler consumption does not request a second analysis. The standalone evidence query retains its analyze-only domain. |
| `is_public_causality_root` | `rumoca-phase-dae::construction::analysis::model_roles` | Runtime input planning and exported causality consume one source-issued public-root inventory policy (SPEC_0040 DAE-C24). |
| `runtime_defined_unknown_names`, `runtime_defined_continuous_unknown_names` | `rumoca-phase-structural::runtime_defined` | Single implementation; phase-structural is the authoritative caller. |
| `expressions_semantically_equal`, `Expression::semantically_eq_ignoring_spans` | `rumoca-core` | Shared Flat/DAE expression identity. This is structural identity only; evaluation stays in `rumoca-eval-*`. |
| Numeric source initial-value Repeat/Literal construction; stored initialization/attribute owner and read-only dense view | `rumoca-eval-dae::numeric::initial_values` issues source runs; `rumoca-ir-solve::initial_values` owns stored values; one `rumoca-phase-solve` conversion binds borrowed source runs for model initialization and FMI attributes through checked declaration layout | Runtime, checked wire replay and compact FMI rendering consume the same stored owner. The phase maps borrowed source runs across the crate boundary; Solve depends on no evaluator. Equal dense values never discover repetition. The stored owner implements the shared finite-initialization admission check without dense reads. |
| Dense augmented matrix and partial-pivoting elimination | `rumoca-core::linear_solve` | Source initialization, Solve evaluation, reverse differentiation, and Jacobian inspection share one numerical kernel; expression ownership, tensor policy, and source diagnostics remain in their callers. |
| Fixed-order execution timing and assignment search | `rumoca-phase-schedule` | Callers supply legal variants, dependencies, durations and exclusive resources. The pass computes overlap, makespan, slack and duration sensitivities. |
| Exact typed declaration initialization and source expression selection | `rumoca-eval-dae::numeric` is the single typed expression and ordered function execution engine; `function_context::exact_initial` publishes its typed runs; `numeric::declaration_initial_expression` owns role precedence; `rumoca-ir-solve::exact_initial_values` retains exact runs and shares `initial_values::check_initial_partition`; `rumoca-phase-solve::numeric_values::from_exact` is the sole cross-boundary conversion | SPEC_0036 Exact Declaration Initialization. Exact and numerical APIs share compact source runs, invocation frames, and caches. The source facet remains `FmiVariable::declaration_start`; FMI metadata and native cells borrow `instantiation_start`, selecting the checked effective default when issued. XML visibility never removes runtime initialization authority. |
| Scalar component name rendering from declaration name, checked dimensions and flat ordinal | `rumoca-core::structured_domain` | DAE scalar views and checked FMI metadata share checked row-major geometry and one name renderer. The name and dimensions stay authoritative; no per-slot names are retained. |
| Input initialization policy and shared host preparation | `rumoca-ir-dae::InputInitializationPolicy` owns the semantic choice as a DAE-level contract that the reference evaluator and the Solve lowering both read; `rumoca-phase-solve::model_values` propagates it to structural trial evaluation and runtime construction; `rumoca-sim::solve_lowering::entry` is the shared native/GPU/FMI adapter | Sim imports the canonical IR-owned policy directly, with no evaluator dependency. Actual caller overrides remain separate from source starts; the explicit FMI export profile retains exact effective default ingredients and actual supply provenance in the same source execution owner before phase conversion. No host seed scalar map or source-binding rewrite. SPEC_0043 §8 owns admission and precedence. The shared `rumoca-phase-solve::fmi::text_start` owner applies Input binding precedence to String metadata without numeric coercion or changing other roles' text selection. |
| Elementary Real functions (`sin`, `exp`, `pow`, `atan2`, …) | `rumoca-core::real_math` | Constant folding, the interpreters, compiled code and the solvers call the same pure-Rust `libm` functions, so a model has the same bits on every platform and in every backend. The standard library's versions belong to the machine's C library and are not used for model values. |
| `modelica_sign`, `modelica_integer_power`, `escape_modelica_string` | `rumoca-core` | MLS `sign`, Real-result power with an exact signed Integer exponent, and source-string escaping. |
| `row_major_coordinates`, `flatten_coordinates`, `row_major_strides`, `checked_product` | `rumoca-core::structured_domain` | Checked row-major tensor address and extent arithmetic shared by DAE projection, Solve lowering, and backend views. |
| `ExtentConstraint`, `CheckedExtents`, `checked_extent_count` | `rumoca-core::ir_primitives::shape_rules` | The declared axis and concrete dimensions of a tensor value share rank, fixed-axis, extent-domain, and element-count checks. DAE and Solve retain their own value types and storage admission rules. |
| `Progression`, `IndexBox`, `IndexUnion`, `IndexAxis`, `SetAnswer`, `image`, `solve_point`, `IntegerInterval` | `rumoca-core::structured_domain` | Exact strided index and binder-region sets, affine subscript images, exact point solutions, and half-bounded Integer intervals shared by function-loop definedness and DAE dependency projection. Cost follows the number of boxes and offsets, never an array extent or a domain's point count; a form without an exact box description is a declared superset the caller handles. |
| nearest named tool-config discovery and `ToolConfigError` | `rumoca-core::tool_config` | One parent-directory walk and one typed read/parse error shape shared by fmt/lint; each tool owns only its accepted filenames and config schema. |
| `eval_ast_integer_binary` | `rumoca-core` | Checked MLS integer arithmetic shared by AST/Flat structural evaluators; `/` folds only when its Real result is exactly integral. |
| `integer_within_binary64_exact_range` | `rumoca-core::integer_binary` | Pure contiguous exact-range property shared by numerical Integer attribute projection, retained FMI bound checking, and the C numerical storage profile. It does not reconstruct Integer values or choose a backend admission policy. |
| AST scalar constant evaluation (`AstScalarContext`, `eval_integer`, `eval_real`, `eval_boolean`) | `rumoca-eval-ast::ast_scalar` | One syntax dispatch; compiler phases provide lookup, function-call, coercion, and diagnostic policy through adapters. |
| Flat constant evaluation and scoped value lookup (`EvalEnvironment`, `EvalContext`) | `rumoca-eval-flat::constant` | Owned and borrowed inventories use the same expression interpreter and scoped lookup order. Inventory adapters supply values, dimensions, and function definitions; they do not duplicate expression semantics. |
| Checked DAE function substitution, static branch selection (`FunctionCallContext`), and selected-value dependency traversal | `rumoca-eval-dae::function_context` | Value and differentiation proofs share exact caller substitutions and selected source expressions. Selection follows literal/constant scalar selectors with exact Integer arithmetic; tunable parameters and runtime coordinates remain unknown. Tensor projections borrow existing source elements without enumeration, and source calls/assertions remain owned by the DAE. Evaluated dependency queries share this branch proof and the IR traversal workspace; full source-DAG queries retain both arms. |
| Exact Integer value of a binder at an active lexical domain point | `rumoca-eval-dae::domain_point_integer` | Scalar selection, DAE dependency projection, and Solve binder lowering use the same innermost point for the same domain identity and binder ordinal. |
| DAE scalar dependency projection | `rumoca-eval-dae::projection` | One query visits a shared model expression once per scalar, record field, and lexical domain point. Query-local visitation cannot suppress a later query; function summaries and actual argument environments remain distinct. A projection with construction-issued stored-expression leaves owns one cache bound to an immutable issued-storage query; it does not reuse summaries from a different executable read context. |
| Declared scalar-component dimensions | `rumoca-eval-ast::eval::DeclaredDimensions` | Typecheck and Flatten share value-independent declaration proofs and universal scalar facts over the current overlay; every prefix must prove a namespace or scalar component. An array occurrence (including an empty one) or unapplied redeclaration vetoes a universal scalar fact. |
| Constant declarations by declaration identity (`DeclaredConstants`, `ConstantWalk`) | `rumoca-eval-ast::declared_constants` | Typecheck and Flatten evaluate a constant a dimension names in the constant's own lexical scope (MLS 5.3): the `DefId` Resolve attached to the reference selects the binding, aliases and expressions evaluate recursively, and a constant under evaluation is never re-entered. |
| Implicit record-constructor call (`RecordConstructorRef`) | `rumoca-core` | Every site that synthesizes a constructor call (MLS 12.6) builds it from the collected constructor's name, declaration, and resolved function instance, so no constructor call lacks the metadata DAE construction requires. |
| `ComponentOccurrence`, `ClassEquation` | `rumoca-core` | One identity for the component class equation a flat equation instantiates (SPEC_0040 FLAT-C08). Flatten records it; DAE and Solve carry it without depending on Flat, so repeated component structure is never recovered from names, spans or emitted code. |
| Dimensions of a product `lhs * rhs` of fully known operand dimensions (MLS §10.6.4) | `rumoca-core::multiplication_dimensions` | Typecheck, Flatten equation shapes, DAE function shapes and the DAE type rules share the scalar, vector and matrix product cases; each owner keeps its own extent type, its unknown-shape policy and its error. |
| AST/Flat array-constructor dimension compatibility for fully known operand extents | `rumoca-core::ArrayConstructor::checked_dimensions` (`checked_signed_dimensions` for the signed extents of Flat and constant evaluation) | Local shape construction validates element uniformity, promoted concatenation, and extent arithmetic; phase owners supply operand shapes and retain unknown-shape policy. Canonical DAE builtin construction independently checks its typed operands. |
| `dependency_first_sccs`, `DependencyScc` | `rumoca-core::dependency_graph` | Deterministic, iterative dependency-first SCC decomposition shared by checked recursive-owner construction. |
| `NativeBody` catalog, its interface signatures, its `ForeignStateCell`s, and its definitional evaluators | `rumoca-core::native_body` | One source for the SPEC_0040 DAE-C30 entry-point identity, the DAE interface proof, the Solve `Native` operation signature, and the value every evaluator and backend computes. |
| `TranslationRead` catalog of translation-only foreign functions (file readers and `ModelicaStrings` comparison, length, slicing and token scans), its interfaces and evaluators | `rumoca-eval-flat::translation_reads` | One source for the SPEC_0040 FLAT-C06 entry-point identity and the value both translation evaluators (Flatten structural values and the FLAT-C01 fold) compute; only the translation interpreter executes it. |
| Native table interpolation, derivatives, bounds, and event times over `ExternalTableData` | `rumoca-core::table_runtime` | DAE numeric evaluation, Solve, and Cranelift use the same table values, column selection, extrapolation, and error checks. |
| MLS §13.5 resource URI resolution (`ResourceRoots`) | `rumoca-core::resource_roots` | The caller supplies loaded package roots and owns file access. |
| MAT matrix decoding and encoding | `rumoca-mat::read_matrix`, `rumoca-mat::MatBuffer` and `Rumoca.IO.BinaryFrames` | Modelica owns MAT and zlib framing and checksums. The native transport copies row-major Real values to column-major binary64 and indexes the v4 records it created. The decoder returns rank-two numeric values in file column order. Callers own resource resolution and the evaluation lifecycle. Only explicit initialization writes prepare MAT bytes during simulation. For an array capture the host requests encoding in the selected version. Only the host chooses the destination, which must be a new file. |
| Terminal print call identity (`ModelicaInternal_print` interface) | `rumoca-phase-dae::construction::terminal_print` | One predicate for SPEC_0040 DAE-C31 shared by model-algorithm validation, call planning, and lowering. |
| Iterator provenance (`IndexBinderProvenance`) | `rumoca-core` | Source iterators retain Resolve's allocated `DefId` through AST/Core comprehension, for-index, and structured-domain vocabulary; source spelling is diagnostic data. Parser absence is refused at AST-to-Core lowering. Compiler-created axes explicitly carry `Generated`, not fabricated source declarations; their existing local construction vocabulary remains separate. Provenance constructs source references through checked component-reference construction. Structured-domain wire requires this provenance. |
| `InstanceId` | `rumoca-core` | Compact concrete-occurrence identity shared by Instanced and Flat reference vocabulary; source declarations continue to use `DefId`. |
| UTF-8 byte offset ↔ UTF-16 text position/range helpers | `rumoca-core::text_position` | Protocol-neutral `TextPosition`/`TextRange`; LSP crates convert to/from `lsp_types` locally. No `rumoca-lsp-position` micro-crate. |
| `INTERNAL_SAMPLE_FUNCTION_NAME`, `source_temporal_function_name`, `source_temporal_function_short_name`, `source_dae_forbidden_builtin_name` | `rumoca-core` | Single source for typed source temporal/synchronous operator vocabulary shared by DAE and Solve boundary validation. |
| `expr_contains_var` | `rumoca-ir-dae::expr_query` | Handles every `Expression` variant |
| `expr_refers_to_var` | `rumoca-ir-dae::expr_query` | Same single-source rule. |
| `expr_contains_der_of` | `rumoca-ir-dae::expr_query` | Same single-source rule. |
| `ValueType::accepts_value_type` | `rumoca-ir-dae::expression::value_types` | Read-only assignment compatibility: identical types or same-shape Integer-to-Real coercion (MLS §10.6.13), shared by checked storage construction and causal-definition analysis. |
| `DaeView::record_field_layout`, `RecordFieldLayout` | `rumoca-ir-dae::model::view` | Read-only element-major packing query shared by explicit DAE evaluation and Solve scalar-projection boundaries; compact record arrays remain owned by DAE-IR. |
| Construction-issued model conditional arms and `DaeView::model_expression_roots` | `rumoca-ir-dae::model::model_conditionals` | The checked conditional issues opaque arm contexts before either source arm is lowered. Its checked close discharges only its own arms. Wire and structural consumers replay these operations; shared functions retain their existing global construction boundary. The read-only dependency query projects both an expression and its exact issued activation guard, shared by scalar-coordinate admission, discrete producer-prefix proof, and clock/schedule consumers. |
| Solve clock dependency and observation traversal | `rumoca-phase-solve::lower::clock_ownership` | One multi-root traversal combines the IR expression walker with checked activation and condition-owner edges. Clock conflict, Previous-read, and continuous-root proofs share it. Partition ownership derives from Previous and clock-owned variables; periodic condition activation lanes retain their separate pulse semantics. |
| Runtime quotient event ownership and staged replay | `rumoca-ir-dae::model::runtime_quotients` | The existing checked quotient batch owns its scalar or compact structured event boundary. `RuntimeQuotientOwnerKind::StructuredModelEvent` exposes the issued domain/root to structural reconstruction; `replay_quotient_structured_root` consumes the existing opaque replay token only with its constructor-derived domain. Wire replay and structural replay use this owner; no independent event adapter or scalarized family owner. |
| `derive_target_assignment_shapes`, `derive_target_assignment_shape_for_output`, `CanonicalAssignmentQueries`, `ScalarProgramYDependency`, `ScalarProgramYDependencyQueries` | `rumoca-ir-solve` (`refresh::{assignment_shape, dependency}` internally) | One structural interpretation of checked Solve scalar programs shared by refresh-owner construction/wire replay and reference evaluation; the public helpers are re-exported from the crate root, and backend admissibility remains outside IR. |
| Workspace placement from issued lifetimes | `rumoca-phase-workspace` with checked Solve ranges in `rumoca-ir-solve::workspace_ranges` | The shared placement pass reads Solve lifetime requests and assigns contiguous ranges before emission. Solve validates the extent and disjointness of simultaneously live ranges, and the backend consumes the checked offsets. |
| Scalar assignment store groups | `rumoca-ir-solve::ScalarProgramBlock::deferred_assignment_stores` | The checked source placements and operation order determine every held value and barrier. Consumers choose group and range limits and implement the original nonfinite-store failure rule. See SOLVE-C116. |
| Structural register dependency families and their scalar/range projections | `rumoca-ir-solve::structural_pattern` | The exhaustive dependency walk issues immutable source-bound families. Refresh consumes this inventory, not a second dense table or independent tensor interpreter; its existing checked producer-prefix inventory remains authoritative for prefix availability. |
| Projection affinity selected-output query groups | `rumoca-ir-solve::affinity` | The canonical source lookup supplies exact node/program ordinals and logical output positions. Within a block, one degree dispatcher walks each selected program under the complete target inventory; selected stores consume the original register state. No pointer identity, numeric equality, or runtime cache establishes a degree proof. |
| Checked complete-domain call coordinate projections | `rumoca-ir-solve::typed_program::call::dependency` | The existing affine coordinate owner proves every multiplication, ordered accumulation prefix, domain product and input bound before a lazy register family is issued. Scalar views use that owner's mapping; an unproved certificate retains the original eager checked path and does not create a new refusal. |
| Canonical exact range assignments, checked output-span projections (`ScalarProgramOutputSpan`), and exact native-segment identity | `rumoca-ir-solve::{refresh::range_assignment, scalar_program_output_spans, linear_op::shared_values::checking}` | Source range stores and checked row/target associations issue compact assignments; the output-span owner proves their exact mapped indices. The checker compares complete canonical operation bytes with the pinned bincode codec, ordered targets, cardinality, and register flow before composing scalar proofs around unchanged native barriers. Renderers consume these facts and never reconstruct ranges from scalar stores. |
| Source-bound opt-in explicit-ODE full state Jacobian construction | `rumoca-eval-solve::model_jacobian` | Borrows one canonical model; `rumoca-ir-solve::StoredStateJacobianOutputOrder` locally checks complete stored-state axis bijections and retains that exact model; ordered construction consumes that descriptor without a second model. Canonical state-input order remains separate from final dense output placements. It admits complete scalar state/output coverage with no algebraic/event/refresh/structured/helper/lazy owner, and derives all dense directions through the existing typed scalar directional relations and value numbering. `rumoca-exec-cranelift::CompiledModelStateJacobian` mechanically compiles and consumes that exact issued owner; no benchmark equations, derivative rule or fallback lives in the adapter. General runtime projection remains separate. |
| Staged stored-state Jacobian product and opaque directions | `rumoca-ir-solve::StateJacobianProduct` checked data | Binds one borrowed source, checked stored-state axes, graph, target specialization and structural presence derived at original stores. Its compact factory joins the actual map, source captures, opaque output directions, affine seeds and concrete domain in one private receipt consumed by both target materialization and dependency placement. Numeric zero and cancellation retain presence. The API is unconsumed until the evaluator/native cutover; it does not replace the current runtime owner or solver coloring. Model analysis/source traversal remain evaluator-owned. |
| Prepared finite model-Jacobian action for implicit solver assembly | `rumoca-solver::runtime::solve_runtime::model_jacobian`, `rumoca-sim::native_execution::model_jacobian` | The native adapter retains the exact immutable `SolveExecutionSource` and borrowed issued product; the solver owns an exact-bit state/parameter/time cache and mechanical matrix actions. BDF/Velimplicit explicitly request the finite full-J domain through the host-issued derivative handle while keeping certified sparsity/coloring. The integrator factory binds `ModelStateJacobianRequest` into the ME instance request before runtime construction; `NotRequested` issues no preparation call and no decline, while requested unsupported products keep their reason. Alternate charts and restarts preserve that demand. Concrete execution adapters do not infer solver demand. General runtime and FMI directional APIs retain their domain and projection behavior. Unsupported capability records its reason and keeps the required directional base; preparation or call faults are fatal, never fallback. All finite guards and transactional publication remain product-owned. |
| Staged compact Jacobian placement receipt | `rumoca-ir-solve::CompactJacobianPlacement` | Checks nested affine row ownership and retains an IR-private affine/stacked coordinate relation without point expansion. A generative receipt and issued placement identity prevent same-shaped substitution; clones retain identity, while receipts have no wire representation. Coordinate geometry alone certifies no derivative; the product's compact body factory binds actual output directions before semantic exposure. |
| Checked typed-program and canonical primal/directional table traversal (`SolveVisitor`, `walk_typed_program`, `walk_pure_call_table`) | `rumoca-ir-solve::visitor` | One read-only structural walk; consumers retain backend policy and explicitly opt into typed owners. |
| Solve structural presence queries (`solve_has_events`, `solve_has_runtime_events`, `solve_has_clocks`, `solve_has_initialization`) and the event-class composition (`solve_event_class`, `SolveEventClass`) | `rumoca-ir-solve` (`feature_query` internally) | One reading of which partitions a checked `SolveProblem` contains, re-exported from the crate root and shared by `rumoca-compile`'s target-capability gate and the checked FMI event-free narrowing, so a class cannot be recognised by one and missed by the other. These are SPEC_0029 §3 read-only IR queries: presence only. Admissibility (comparing a class against a declared target capability, or against what a template can render) stays with the consumer and MUST NOT move here. |
| Solver runtime time-event helpers (`event_right_limit_time`, `sample_time_match_with_tol`, scheduled/periodic filtering, dynamic time-event lookup) | `rumoca-solver::timeline` | One semantic-instant implementation. |
| `bounded_event_right_limit_time` | `rumoca-solver::timeline` | Sole horizon-bounded right-limit composition. |
| Root scanning, localization, and application construction | `rumoca-solver::fmi_me::root` | Host owns earliest FMI domain change. |
| FMI event-indicator inventory | `rumoca-ir-solve::fmi::FmiComponent` | One checked ordered linked/package source. |
| Private FMI discrete-input history projection | `rumoca-ir-solve::fmi::scalar_events` | Derives checked parameter-base/count/seen-offset runs from the same problem's canonical variable storage runs, preserving order, repeated mappings, and Integer/Boolean/enumeration selection. Shared FMI 2/3 templates iterate these runs over the unchanged dense seen storage and byte-comparison event predicate (SPEC_0044 ME-EVENT-002). |
| `MeSimulationSession`, `MeComponentHost`, common batch/live drivers | `rumoca-solver::fmi_me::{session,driver}` | FMI ME master-algorithm owners. |
| `MeIntegratorBackend`, `MeAdvanceRequest`, `MeAcceptedStep`, host-private `MeRootSearchPolicy`, accepted-interval roundoff and containment helpers | `rumoca-solver::fmi_me::{integrator,root}` | FMI ME numerical and host-root contract owners; every plugin imports the same host-issued accepted-interval containment rule. |
| `MeTraceRecorder`, `TraceObservationRole` | `rumoca-solver::fmi_me::trace` | ME trace-construction owners. |
| `SessionCommand`, `SessionEvent`, `SimulationSession::apply`, `serve_session`, `SESSION_PROTOCOL_VERSION` | `rumoca-sim::session_protocol` | Sole definition of the externally driven session semantics; the WASM binding and `rumoca sim --serve-stdio` dispatch through `apply`, so no binding re-implements a command. |
| Component-side Modelica event-boundary helpers | `rumoca-solver::fmi_me::kernel` | FMI component Event Mode implementation. |
| Solver pre-parameter snapshot helpers (`write_pre_params_from_sources`, `update_slot`, `commit_pre_params_after_event`) | `rumoca-solver::runtime::pre_params` | Shared `pre(...)` snapshot mechanics. |
| Component-private algebraic settle helpers (`project_algebraics`, `project_algebraics_and_detect_changes`, `project_initial_*`) | `rumoca-solver::runtime::projection` | Used only while evaluating or initializing the FMI component; numerical plugins cannot import this policy. |
| Component-private Solve evaluation state (`SolveRuntime`, event/discrete row application, algebraic settle, Jacobian/sensitivity reports) | `rumoca-solver::runtime::solve_runtime` | Used only behind the FMI component projection; the common host reaches it solely through the FMI ME kernel. |
| Process global allocator and its startup configuration (`ProcessAllocator`, `ProcessAllocatorError`, `MIMALLOC_ARENA_RESERVE_KIB`, `MIMALLOC_ARENA_MAX_OBJECT_KIB`, `GLIBC_MALLOC_ARENA_MAX`) | `rumoca-allocator` | Rules in §6. The only production crate that implements `GlobalAlloc` or sets mimalloc/glibc allocator options; it has no workspace dependencies. `xtask` builds no compiler: its only workspace dependencies are declared leaves (row below), and it installs no global allocator. |
| MSL quality-gate per-model rules (`ModelState`, `ModelStage`, `BandLabel`, `TraceState`, `ReviewedChanges`, `snapshot`, `standalone`, `speed`, `stage_drops` (the standing list of reviewed stage drops)) | `rumoca-msl-quality` | Shared by the `rumoca-test-msl` quality gate and `xtask`'s baseline ratchet. A declared leaf: it depends on no workspace crate, so `xtask` can share the rules without building the compiler. The declared leaves are the only workspace crates `xtask` may depend on; adding one is a change to this row, and the architecture suite (`xtask_leaf_dependencies`) refuses any other `xtask` workspace dependency and any workspace dependency of a declared leaf. |
| MSL parity observation-grid policy (`msl_sim_output_dt`, `MSL_SIM_OUTPUT_INTERVALS`) | `rumoca-worker` | A valid Modelica experiment interval owns the grid; otherwise Rumoca uses the same scale-invariant uniform base grid as the OMC oracle. Solver event instants remain additional output points. |
| OMC init XML filename (`omc_init_xml_file_name`) | `rumoca-test-msl::msl_tools::common` | The state-selection comparator and keyed reference-cache transport name the same OMC-generated state inventory; cache transport preserves its exact bytes and never derives replacement states. |

### 2. Session-Owned Source-Root And Class-Graph Catalog (SPEC_0029 §10)

| Rule | Where | Why |
|---|---|---|
| One immutable Standard resolution artifact retains its exact resolved tree and ordered diagnostics. Strict compilation uses that actual globally successful input and its genuine Standard model-query provenance; any Standard parse/global resolution failure preserves the isolated strict target-closure path. Standard diagnostics consume the same producer and retain all earlier-stage gates, source-file/global warning scope, order, duplicate owners and spans. Save diagnostics keeps its isolated policy. | `rumoca-compile::session`, private Standard resolution artifact and strict compilation selection | Shares one issued input and checked construction without aliasing distinct modes/Flat inputs or reconstructing evidence from fingerprints. |
| Source-root membership, status, cache hydration live here | `rumoca-compile` | Single source of truth for project membership |
| Parsed-source inherited member queries share the same base candidates, checked against exact declarations in the session package map. The member list depends on the visited summaries and on the presence or absence of each earlier candidate. | `rumoca-compile::session` | Member lookup and completion agree across scoped declarations, including after a nearer base is added. Compiler name resolution stays with Resolve. |
| Portable source-root cache parsing/serialization lives here | `rumoca-compile` | `xtask` may invoke the compiler-owned command but MUST remain orchestration-only, depending on no workspace crate other than the declared leaves (§1); no documentation-tool micro-crate |
| Incremental class graph + namespace/package views live here | `rumoca-compile` | One incremental story across all clients |
| Workspace roots and imported roots are semantically identical | `rumoca-compile` | Retention/restore differ; semantics do not |
| Clients MUST NOT implement their own invalidation policy or rebuild scope | tool-lsp / bind-wasm / CLI | Avoid divergent cache stories |
| `rumoca-tool-lsp` owns transport, async, cancellation, progress | tool-lsp | Editor delivery, not compile semantics |
| `rumoca-bind-wasm` and the CLI adapt input/output only | bind-wasm / CLI | They are clients, not owners |

### 3. Session Persistence Catalog (SPEC_0029 §11)

| Persisted (MAY) | Not persisted (MUST NOT) |
|---|---|
| parsed-source-root cache files | typed-tree artifacts |
| file summaries, declaration indexes | flat-IR artifacts |
| package-membership / namespace state | DAE-IR artifacts |
| model names, class dependency graphs, dependency fingerprints | solve-IR artifacts |

A native strict compile that publishes a source selection may read existing
parsed artifacts during the initial library load and defer its parsed writes
to publication. It persists only the selected library documents, checked
against the same source content hashes that bind the selection.

Explicit application deployment products may transport current-version DAE wire outside session persistence. `rumoca-bind-wasm` adapts this transport: export compiles an explicit complete source set in isolation; load binds its exact sources, model, schema and known clean compiler identity, then consumes DAE-owned checked replay and the existing simulation owner. This grants no typed/DAE/Solve session cache, incremental invalidation policy or fallback reader.

Persisted cache types (parsed `rumoca-ir-ast` artifacts, `rumoca-compile`
persisted summaries, source maps) are decoded positionally and MUST NOT omit
fields by value (`skip_serializing_if`): a positional reader cannot detect the
omission. Format-specific omission belongs in an explicit `Serialize` keyed on
`is_human_readable`, as `rumoca-ir-solve` does for its human-readable wire.

### 4. Layering Ownership Catalog (SPEC_0029 §12)

| Rule | Owner | Why |
|---|---|---|
| In-process native target declaration selection | `rumoca-sim::native_execution::model_jacobian` reads `targets/cranelift/target.toml` | Selects declared facts; emitters compile the issued program without choosing expansion. |
| Compilation/session orchestration | `rumoca-compile` | Pipeline coordination only; no runtime |
| DAE structural analysis (Pantelides, BLT, tearing, demotion) | `rumoca-phase-structural` | SPEC_0007 §Structural Lowering Scope |
| Checked DAE causal-discrete orientation and dependency plan | `rumoca-phase-structural` | One target/value authority shared by Solve and GALEC; ambiguous residuals remain unowned. Solve supplies its structurally matched derivative source rows to the same-instant read query; the query follows those rows and exact aliases, retaining history and issued entry/storage exclusions. Matching and derivative substitution remain Solve-owned. |
| Typed executable programs plus distinct `SolveProblem` and `SolveAlgorithmBlock` roots | `rumoca-ir-solve` | Backend-neutral numerical and controller execution IR |
| Checked algorithm function call levels (`SolveAlgorithmBlock::call_levels`) | `rumoca-ir-solve` | The renderer consumes the same checked root's issued levels; serialized call text does not rederive them |
| DAE → `SolveProblem`; checked Algorithm Code → `SolveAlgorithmBlock` lowering | `rumoca-phase-solve` | Exhaustive semantic lowering only, not structural mutation or rendering |
| Checked DAE pure-function graph → numerical `SolveProblem` typed program regions and pure-call owners | `rumoca-phase-solve` | Numerical Solve lowering is distinct from the GALEC-first Algorithm Code refinement path |
| Formal derivative stage residual kernels and directional AD | `rumoca-phase-solve` shared typed expression lowering | Bound to formal source owners; numerical analysis alone cannot admit an executable model |
| Mechanical scalar/tensor JVP artifact derivation from issued Solve programs and complete current-version Solve/FMI wire replay | `rumoca-eval-solve::{ad,artifacts,model_wire,fmi_wire}` | Fresh phase construction and replay share one implementation consuming checked Solve/core data; no DAE/formal-source lowering, runtime lifecycle, or caller-selected linked entry admission. IR-local private pure-call tangent-relation construction retains its checked-constructor ownership. |
| Source-bound static coordinate proposals from formal stage kernels | `rumoca-phase-solve` | Composes checked stage semantics with numerical evaluation; structural reconstruction remains in `rumoca-phase-structural` |
| Finite dense trial corrections and preference-constrained numerical basis pivoting | `rumoca-eval-solve::dense_basis` | `rumoca-eval-solve::linalg` owns dense storage, pivoted LU, column-pivoted QR and deterministic thin Jacobi SVD. The linked solver shares these operations and owns fixed-pattern sparse LU. Source semantics and equation ownership stay with the compiler. |
| Independent numerical comparisons | `examples/benchmarks/solvers/{diffsol,linear-algebra}` | The integrator comparison resolves Diffsol and its nalgebra backend. The separately locked matrix comparison resolves Faer and nalgebra. The compiler workspace and shipped crates resolve none of these libraries. |
| Model-Exchange algebraic projection numerical policy (refresh tolerance, iteration budgets, trust fraction, torn caps, finite-difference step rule) | `rumoca-eval-solve::projection_policy` | Read by the linked ME kernel and by every generated C component, so neither converges under a private policy (SPEC_0044 ME-PROJ-001) |
| Checked FMI component aggregate (pending: SPEC_0038 both-crate absorption) | `rumoca-ir-solve::fmi` | Private invariant-bearing binding of DAE metadata/shape/provenance to one executable checked kernel; no parallel IR crate, ABI text, or runtime behavior |
| DAE + Solve → checked FMI component lowering (pending: SPEC_0038 both-crate absorption) | `rumoca-phase-solve::fmi` behind its `fmi` feature | One target-neutral semantic projection shared by FMI 2 and FMI 3; non-FMI consumers do not acquire its phase dependencies |
| Linked FMI component execution (pending: SPEC_0038 both-crate absorption) | `rumoca-solver` | Runtime reads `rumoca_ir_solve::fmi` through its existing Solve-IR dependency, never a phase crate |
| Source-correlated trajectory sensitivity admission (SOLVE-C74) | `rumoca-phase-solve::TrajectorySensitivityAdmission`, consumed only by `rumoca-solver/trajectory-sensitivity` | The phase consumes its private checked DAE/Solve pair and derives the once-computed classification; the opaque admission joins the exact immutable source with its numerical proof. Ordinary solver builds have no phase dependency. Raw classification or proof data does not grant execution authority. |
| Optimization/training orchestration | `rumoca-opt` | Consumes Solve/eval APIs; no Modelica semantics |
| GALEC `.alg` → checked GALEC parsing | `rumoca-phase-parse-galec` | Recoverable syntax state stays out of checked IR |
| DAE → checked GALEC Algorithm Code lowering | `rumoca-phase-galec` | Sole expression, function, lifecycle, and admissibility lowering for the GALEC-first export path; no text, templates, or packaging |
| Checked GALEC executable semantics | `rumoca-eval-galec` | Small explicit interpreter over `rumoca-ir-galec`; no DAE/Solve, lowering, rendering, target, or runtime-host dependencies |
| Typed Solve program evaluation and `SolveAlgorithmBlock` lifecycle execution | `rumoca-eval-solve` | Production reference/scalar fallback; remains independent of GALEC evaluation |
| Checked scalar-runtime ABI conversion of typed Integer inputs and outputs | `rumoca-eval-solve::{typed_kind_from_scalar, checked_scalar_payload_value}` | Interpreter, event payloads, and native scalar-call adapters share the signed-domain and exact-publication policy; raw typed Int64 interfaces and explicit Integer-to-Real conversion retain their own typed semantics. Cranelift emits equivalent domain/representability checks and reports failure through its existing kernel status ABI. |
| Final target specialization declarations (`SolveTargetProfile`), checked selection (`SolveTargetSelection`) and exact program/profile identity (`SolveSpecializationIdentity`) | `rumoca-ir-solve::typed_program::target_specialization` | Target data and program identity share one checked final construction boundary. |
| Local compact native invocation geometry against checked target resource facts | `rumoca-ir-solve::ComputeSourceView::native_dispatch_geometry` | Borrows the exact checked source and resource subproduct; preserves original affine-node order/domain counts and refuses unsupported nodes or target bounds. No scalar fallback, independent-execution/root admission, empty-request ABI or printer policy is issued. |
| Bounded final-template scalar views of checked Solve tensor programs and pure calls | `rumoca-eval-solve::lower_scalar_ops` | Mechanical scalar fallback for final scalar-template consumers (SPEC_0032 §4); shares the reference evaluator's checked numeric semantics, refuses unrepresentable checked faults, and bounds expansion before allocation. Canonical compiler/native programs retain compact tensor ownership. |
| Executable reference semantics for differential validation | `rumoca-reference` | Independent definitional interpreter of the Modelica event core; its dependency allowlist, dev-only compiler dependencies, refusal boundary, and the ban on optimizing it are stated by [SPEC_0037 §5](SPEC_0037_FORMALLY_VERIFIED_COMPILER.md#5-definitional-semantics) |
| Textual generated artifacts and templates | `rumoca-phase-codegen` | Jinja/minijinja rendering owns generated C, Rust, CUDA C, MLIR, FMI/eFMI and FMU/eFMU packaging text |
| CUDA artifact execution and resident graph construction | `rumoca-exec-cuda` | Loads CUDA modules and binds device buffers, native device-to-device copies, kernel arguments, launch geometry, and dependencies issued by the deployment. Code emission belongs to `rumoca-phase-codegen`. The MLIR adapter owns its memref ABI and consumes this shared runtime. |
| Resident CUDA packed-gather launch | `rumoca-exec-cuda::CudaDriver::bind_packed_gather` | A deployment binds the Solve-issued symbol and launch geometry to resident buffers once and enqueues the bound gather on its CUDA stream |
| Generated colored Jacobian lane function reuse | `rumoca-phase-codegen::me_projection::ProgramTable` | One existing Solve-owned `TangentLaneCatalog` issues shared widenings; the private render family retains exact `Arc` owner identity and complete diagnostic span, emitting each owner/span once while preserving every ordered seed, placement and invocation. Independently issued programs remain distinct even with identical bodies. |
| Generic checksum-web and archive assembly | `rumoca::packaging` behind `fmu-packaging` | Transactional target-declared filesystem/zip assembly only; no FMI/eFMI semantics and no scheduled-simulation feature dependency |
| Immutable generic build inventory and borrowed slot requests | `rumoca-core::artifact_build` | Pure data with private inventory identity; no tool calls, target filenames, or exposed transplantable brand. |
| Prepared artifact and externally compiled asset publication | `rumoca::packaging` behind `fmu-packaging` | Raw declared asset assembly is structural only. Target publication accepts the sealed adapter result after exact inventory/slot binding; its type-only dependency enables no tool feature. |
| Component build factory and sealed result | `rumoca-exec-wasm` | Private result constructor; `component-build` enables in-process core-module composition and retained-WIT validation on native and wasm32. A structural linked graph grants no FMI execution or sealed publication authority. Direct sealing additionally consumes exact admitted runtime/model products and their instance-isolation contract, binding the borrowed inventory/slot. The separately identified Cargo factory remains native-only and binds staged manifest/library artifacts while retaining its cache lease through validation and byte capture. |
| Fixed direct-native FMI-LS WIT adapter staging | `rumoca-runtime-fmi-ls` | Directly consumes existing solver and canonical capsule-reader owners; source staging has generated WIT bindings and a capability-taking retained/session adapter, with no standard instantiate or export implementation. WIT/platform adapter only, with no independent lifecycle/evaluator/projection/event/integration. Built once, never per model. Native library/static lease/outcome stay in `rumoca-exec-wasm`; retained-root capsule serialization belongs to `rumoca-eval-solve::fmi_wire`. SPEC_0044 ME-LSW-003–006 govern the proposal; no engine/deployment admission before qualification. |
| DRAFT fixed WASIP2 receiver canonical replay | `rumoca-exec-wasm::retained_native_program::linked_guest`, WASIP2-only `fixed-native-guest-receiver` | Platform qualification and maintainer acceptance remain pending. Calls the sole evaluation-owned complete FMI/Solve replay from its fixed internal source slot; no execution-to-phase exception. Default, browser and native tool profiles remain phase-free. The opaque component/code product has no public bytes/root/token/callback constructor or selectable consuming halves. |
| Source-correlated native FMI-LS orchestration | `rumoca-sim::native_fmi_ls`, behind `native-fmi-ls` | Consumes the opaque emitter/deployment library and invokes the existing phase-owned retained-component encoder on that library's original root. Private source capsule bytes and library are exposed only by borrowed queries. The final whole-graph factory consumes that same private pair and the execution owner's source-built fixed core; it never accepts separately selectable bytes/library halves. No new wire format, engine, phase dependency in the emitter or compilation-to-simulation dependency. SPEC_0044 ME-LSW-003b and SPEC_0036 linked construction govern admission |
| Actual native model core linkage contract | `rumoca-exec-wasm::component_build`, feature `component-build` | Checks the module retained by the opaque emitter product against its original native ABI/inventory before composition; generic raw-module validation cannot issue a replacement native model. Fixed-runtime allocator/relocation ownership remains with its once-built product. SPEC_0044 ME-LSW-003c; this contract alone issues no platform entry |
| Build-time model inclusion (`model!`) | `rumoca-macros` | A std-only proc macro with no workspace dependency: it runs a prebuilt `rumoca` executable's `rust-fixed-ode` target as a child process and declares the rendered module; no compiler semantics, rendering or target policy. |
| Prepared component delivery orchestration | `rumoca::component_delivery` behind `component-build` | CLI/library client sequences a borrowing slot request, execution adapter and exact-bound publication; no target filenames, semantic lowering or process calls enter the generic zipper. |
| GALEC `.alg` text | `rumoca-phase-codegen` | MiniJinja renders a checked GALEC semantic view; the language IR owns no text emitter (SPEC_0034 GAL-009) |
| GALEC-derived Production C/H text | `rumoca-phase-codegen` | MiniJinja mechanically renders checked `SolveAlgorithmBlock` operations and its preselected ABI; no semantic lowering in the C/H templates (the Production Code manifest still fixes its target types in `pc_manifest.xml.jinja`; SPEC_0047) |
| eFMI packaging XML (`__content.xml`, manifests) | `rumoca-phase-codegen` | Rendered like FMI `modelDescription`; validators + generic checksum/container build step, not typed serializers (SPEC_0042 D3 amended) |
| Compiled/JIT execution adapter crates | `rumoca-exec-*` | Invoke tools, load artifacts, wrap Cranelift/LLVM/CUDA/NVRTC APIs, expose ergonomic runtime calls; no compiler semantics |
| Private directional WASM seed marshalling | `rumoca-exec-wasm::emit::seed` | Admission and runtime-copy preparation share one seed-read range query over the exact original programs through the canonical Solve visitor. Scalar reads retain their coordinate; indexed and tensor reads retain every selectable coordinate, including nested regions. The private compiled entry copies those merged ranges afresh on every call, retaining the full declared seed extent check, source guards, arithmetic, tuple publication and error behavior. This is ABI storage metadata, not a derivative sparsity relation or a numerical-zero inference. |
| Backend-neutral solver interface types | `rumoca-solver` | Single contract shared across backends |
| Compiled directional committing execution | `rumoca-solver::runtime::solve_runtime::compiled_expressions` and `selected_programs` | Every backend explicitly issues `Some` or `None` through the required `programs_committing` accessor. Complete Jacobian construction binds the direct committing entry or its prepared program executor once; range and selected sweeps share the same ordered capability, which cannot decline execution. |
| Typed compiled execution error context and success-only output commit | `rumoca-solver::runtime::solve_runtime::support` | Execution returns the solver-owned `RuntimeSolveError`; the shared helper preserves source/numerical classifications and attaches issued context without guessing spans. Runtime transaction owners retain rollback authority. Compilation admission remains separate. |
| Native kernel status classification | `rumoca-exec-cranelift::emit::status` and `rumoca-exec-wasm::native_program` | Status IDs and issued fault inventories retain source category and provenance before adapters map to canonical runtime errors. No message classification. |
| WASM execution error to canonical runtime error conversion | `rumoca-solver::runtime::native_wasm_error::execution_error` behind `native-wasm` | One unchanged typed category/provenance mapping for native kernel and simulation adapters. |
| Evaluator pure-call execution fault categories | `rumoca-eval-solve::EvalSolveError` | Adapters retain backend failures and native source index faults canonically; evaluator-issued callsite spans survive runtime conversion. Missing native axis/index/extent details MUST NOT be fabricated. |
| Immutable precompiled ME hook association | `rumoca-solver::runtime::solve_runtime::PrecompiledSolveBackend` | Retains exact construction-issued scalar program owners, full layout, canonical call-table owner and precompiled expression/JVP callables. An optional pure-call executor binds once to that exact complete call-table lineage; binding never evaluates model code. `SolveRuntime` admits backend context before preparation; a mismatch refuses without fallback. No body matching, code generation, lifecycle fork or complete-deployment claim. Missing owners and unsupported hooks decline through the existing execution contract. |
| Exact execution layout and call-table context queries | `rumoca-ir-solve::{VarLayout::same_execution_layout,SolvePureCallTable::shares_table_owner}` | Read-only comparison of every ordered private layout field with IEEE constant payloads, and exact complete immutable call-table lineage; no scalar materialization or new serialization authority. |
| Generated FMI 2/3 lifecycle and ABI adapter text | `rumoca-phase-codegen` | Thin target-version templates over one checked FMI component; no Modelica, DAE, or Solve lowering |
| Concrete solver backends | Numerical drivers in `rumoca-solver` | MUST consume only `rumoca-solver`'s generic FMI ME importer/host contract; no DAE, Solve, FMI export-IR, or phase deps |
| Simulation facade | `rumoca-sim` | Composes optional solvers/reporting/viz; one private item gate shares scheduled-executor prerequisites. |
| Simulation session APIs | separate from runtime contracts | Simulation sessions are the scheduled runtime surface |
| One idle prepared-session cache and exclusive live lease | `rumoca-sim::SimulationSessionCache`, `SimulationSessionLease` | In-memory only. Match the compiler-returned DAE aggregate owner and every exact preparation option; no client source/dependency invalidation. Return only released, unfailed sessions. Expose passive time inspection only; all fallible reads and mutations use the error-tracking dispatcher, without dereferencing to the session. Each hit uses the existing original-default Reset; no Modelica evaluation on drop, no mutable instance sharing, and clearing prevents older leases from repopulating the cache. |
| Reporting payload contracts | separate from viz assets | Payload is data; viz is presentation |
| Browser visualization assets | `packages/rumoca-web` | Frontend source/deps; no solver/backend policy |
| Transport-neutral lockstep I/O | `rumoca-codec` | Separate from protocol codecs |
| Protocol codecs (FlatBuffers, etc.) | `rumoca-codec-*` | No simulation, no controller, no HTTP, no scene |

### 5. Input and Simulation Composition Catalog (SPEC_0029 §Dependency Tiers)

Input boundary:

- `rumoca-input` owns abstract input identifiers, config compilation, local
  state, and signal mapping only. It MUST NOT depend on concrete adapters or
  native device crates such as `gilrs` or `crossterm`.
- Concrete adapters depend on `rumoca-input` and translate device events.
- Facades MAY compose input adapters behind opt-in scheduling/input features.

Simulation composition:

- Simulation apps are data/config composition, not per-vehicle framework code.
- `rumoca-sim` and CLI MAY wire axes from config; app-specific signal names,
  routes, controller conventions, and viewer keys stay in examples/config/assets.
- Durable simulation axes are separate crate families:
  - `rumoca-codec` and codec implementations own logical signal-frame encoding.
  - Transport crates own bytes-on-the-wire movement.
  - Solver crates own numerical integration backends.
  - Input crates own abstract input state and native device adapters.
  - Browser packages own HTTP/viewer assets and npm locks; Rust crates MAY
    serve prepared assets, but MUST NOT build frontend packages.
- Coupled and standalone modes share compiler/solver contracts; loop policy is runtime.
- Configured signal references MAY read compiled model values, local input state,
  runtime counters, and constants. The signal-reference language must stay in the
  simulation/config layer and MUST NOT leak into compiler IR.

### 6. Process Allocator Catalog (SPEC_0029 §12)

A process's reserved address space, not only its resident memory, counts
against an address-space limit (`RLIMIT_AS`). `rumoca-allocator` owns the one
process allocator (row in §1).

| Rule | Brief Justification |
|---|---|
| Every workspace executable except `xtask` installs `rumoca_allocator::ProcessAllocator` as its `#[global_allocator]`; production code has no other global allocator, and `xtask`, whose only workspace dependencies are the declared leaves (§1), uses the platform allocator | One configuration, enforced by architecture test; the orchestration tool keeps its dependency-light boundary |
| `rumoca-allocator` is an audited `unsafe` boundary: its crate-local `unsafe_code` allowance covers only the `GlobalAlloc` forwarding and the mimalloc/glibc option calls, and the review scan treats `unsafe` added there as audit, not forbidden | The C allocator ABI cannot be crossed without `unsafe`; every other non-execution crate stays under the default deny |
| `rumoca-exec-wasm::retained_native_program::linked_guest` is a module-local audited execution boundary for its five fixed WASIP2 `env` imports; its local allowance covers only length/copy calls and the existing leased five-pointer entry | The checked whole graph supplies callback-free bodies. Copy destinations are live initialized guest allocations, exact copy completion is checked, and native entry borrows the original lease's checked buffers under the shared non-reentry gate. This introduces no execution-to-phase exception and admits no unqualified imported body. |
| On Linux the allocator applies its configuration inside its first allocation, before the Rust runtime reaches `main` and before any thread exists | mimalloc reserves its first arena before `main`; configuring from `main` is too late |
| The mimalloc arena reserve is `MIMALLOC_ARENA_RESERVE_KIB` = 64 MiB (mimalloc default: 1 GiB) | The smallest reservation mimalloc makes for a regular page; later arenas keep its geometric growth |
| The largest object mimalloc places in an arena is `MIMALLOC_ARENA_MAX_OBJECT_KIB` = 32 MiB (mimalloc default: 2 GiB) | One arena chunk; a larger object is mapped by the OS and unmapped when freed, instead of reserving an arena sized for it that is never released |
| On Linux glibc the malloc arena bound is `GLIBC_MALLOC_ARENA_MAX` = 1 (`mallopt(M_ARENA_MAX)`) | glibc malloc serves only libc/std internals; one 64 MiB arena per thread made address space grow with the pool |
| All three values are compile-time constants, independent of environment variables (`MIMALLOC_*`, `MALLOC_ARENA_MAX`) and of the core count | The bound holds on every host |
| An option the platform does not accept aborts the process with the typed `ProcessAllocatorError` diagnostic; nothing falls back to the defaults | A silently unapplied bound hides the failure it prevents |
| Off Linux, where reserved address space is not charged against a limit, `ProcessAllocator` is plain mimalloc | Behavior is unchanged where the bound buys nothing |
| Library bindings (Python, WASM) install no global allocator; the host process owns its allocator | A library must not reconfigure its embedder |

### 7. Codegen Target And Command Ownership Catalog (SPEC_0029 §12)

Source-export presentation stays with canonical source IR owners. The borrowed
`rumoca_ir_flat::source_view::SourceEquationPartition` selects complete regular
or initial equation rows and checked BinderSubstitution loop bodies. Unsupported
unmaterialized families, invalid ranges and overlaps refuse before any view is
returned; zero-point families consume no scalar rows. It does not render text,
change numerical Solve IR, or authorize a backend migration.
`flat::Equation::source_presentation` issues original ordered subtraction
operands or the complete zero-residual view, retaining span/origin without
rewriting or evaluating its source AST. The matching
`DaeView::source_equation_presentation` retains branded expression identities
and equation provenance without mutating the checked DAE or its wire.
`DaeView::source_derivative_projection` issues the original derivative-state
coordinate and ordered source selections only when every subscript is whole,
constant or parameter. Other indices stay outside `der`; no numerical graph
is rewritten. Record states remain refused by their existing constructor.

These rules are normative by reference from SPEC_0029 §12.

Target assets follow the same ownership rule. Builtin target discovery embeds
arbitrary assets declared beneath a target directory; external targets resolve
declared asset sources relative to their own directory. Rust MUST NOT maintain
a target-format bundle registry or map names such as an eFMI schema bundle to
hardcoded files.

Target-specific semantic lowering is a compiler phase, not code generation.
`rumoca-phase-codegen/src` MUST NOT contain target-named subsystems such as
`galec/`, C lowering, XML manifest models, target manglers, or target dispatch.
It MAY contain small IR-specific adapters under `views/` when they expose only
typed, read-only semantic data. Checked export data and constructors belong to
their `rumoca-ir-*` crate; semantic projection belongs to its
`rumoca-phase-*` crate; all target syntax and presentation belong to the target
directory.

Within `rumoca-phase-codegen`, `src/codegen/` is reserved for the public
MiniJinja extension-command surface. Rendering orchestration belongs in generic
renderer modules and IR adapters belong under `src/views/`. Every registered
command MUST be pure, deterministic, target-neutral, fail closed, and have
documented template syntax, typed inputs/outputs, failure behavior, complexity,
and focused tests. A single registry is the source of truth for registration
and user-facing command documentation. Commands may return semantic values or
checked arithmetic/query results; they MUST NOT return target-language
fragments or perform lowering, name resolution, type repair, target dispatch,
file assembly, or escaping for a particular output language.

## References

- [SPEC_0029](SPEC_0029_CRATE_BOUNDARIES.md) — owning boundary rules, tier
  graph, and the requirements each catalog row serves.
- [SPEC_0021](SPEC_0021_CODE_COMPLEXITY.md) — maintainability and
  deterministic-collection rules.

The Flat source-attribute catalog borrows a validated finalized Model and
issues `each` only from known scalar shape on an array occurrence. Exact
reference occurrence/type facts and canonical array-construction shape algebra
are reused. Unknown call/selection/compound shapes refuse; they require their
canonical typecheck facts before the corresponding source consumer can migrate.
No rendered delimiter/name heuristic or numerical Solve admission is introduced.
The `base-modelica` target takes the fact from the DAE built from the Flat
model, which holds each attribute as a checked scalar or array expression
(`rumoca-phase-codegen::views::each_attributes`).
