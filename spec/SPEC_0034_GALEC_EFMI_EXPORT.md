# SPEC_0034: eFMI/GALEC Algorithm Code Export

## Status
DRAFT

Candidate implementation. The Beta 2 AC XSD conflicts with §3.4.
Conformance remains open. See the [release checklist](../infra/verification/efmi-beta2.md).

## Summary
Rumoca exports Algorithm Code from checked GALEC and Production Code from
its checked Solve refinement without changing canonical numerical lowering.
MiniJinja performs no semantic lowering.

## Specification

## Pipeline Placement

```text
AST -> Flat -> DAE -> SolveProblem             canonical (SPEC_0007)
DAE
  -> rumoca-phase-galec
  -> AlgorithmCodePackage = checked GALEC + checked target-neutral correlations
       |-> typed Algorithm Code view -> MiniJinja -> .alg + AC metadata
       `-> rumoca-phase-solve -> SolveAlgorithmBlock
              -> typed executable view -> MiniJinja -> Production C/H + PC metadata
```

## Module Layout and Dependency Direction

```text
rumoca-compile -> rumoca-phase-galec -> rumoca-ir-dae
                                      -> rumoca-ir-galec
rumoca-phase-solve -> rumoca-ir-galec -> rumoca-ir-solve
rumoca-phase-parse-galec -> rumoca-ir-galec
rumoca-eval-galec -> rumoca-ir-galec
rumoca-phase-codegen -> typed Algorithm Code view -> MiniJinja
rumoca -> generic artifact/checksum/container graph + vendored schemas
```

## Rules

| ID | Rule | Owner/Where | Why |
|----|------|-------------|-----|
| GAL-001 | GALEC is a selectable checked export IR, but is not a canonical AST/Flat/DAE/Solve peer in phase ordering, caches, or wire schemas. | SPEC_0007 pipeline | A template input is not a compiler stage. |
| GAL-002 | Projection returns a separate `AlgorithmCodePackage`; MUST NOT mutate canonical DAE, clear symbol tables, delete condition/event/clock metadata, or store snapshots. | `rumoca-phase-galec` | One DAE contract for all consumers. |
| GAL-003 | No GALEC-only data in `rumoca_ir_dae::Dae`; algorithm structure rides as auxiliary provenance beside DAE (D4) unless SPEC_0007 is amended first. | `rumoca-ir-dae` | Backend fields rot the canonical schema. |
| GAL-004 | Generic capability checks and pre-projection admissibility run on untouched canonical artifacts; checked construction closes the package after lowering; destructive preparation MUST NOT erase unsupported constructs before checks run. | `rumoca-phase-galec` | Prevents vacuous gates. |
| GAL-005 | Parity source of truth is the §3.11 builtin catalog: accepted constructs lower to semantic operations that templates render exactly; Appendix C names are rejected. | `rumoca-phase-galec` + `rumoca-ir-galec` | Gate/template drift emits nonexistent functions (T8). |
| GAL-006 | Generic capability validation always runs; GALEC admissibility is additive. Manifests select checked GALEC; construction completes before rendering. | `rumoca-compile` | No validator bypass or render-time lowering (SPEC_0029 §12). |
| GAL-007 | Unsupported features fail with stable `unsupported-feature:<feature_id>` diagnostics; errors are structured phase-local enums with stable codes and spans (SPEC_0008); no silent defaults. | `rumoca-phase-galec` | Fail early; CI-aggregatable. |
| GAL-008 | Templates own syntax and artifact policy. Production C/H receives a closed checked `SolveAlgorithmBlock` view and makes no semantic choice. | target directories | SPEC_0029 §12. |
| GAL-009 | MiniJinja renders `.alg` from the checked semantic view. Rust exposes typed semantics and provenance; it MUST NOT print fragments. | `rumoca-phase-codegen` templates | Same boundary as every IR. |
| GAL-010 | IR owns checked Algorithm Code/correlations; parse owns `.alg` and private recovery; phase-galec owns projection/admissibility; codegen owns generic rendering and the typed view; target directories own GALEC/C/XML/package policy. No compatibility facade or codegen eFMI subsystem exists. | workspace layout | Enforce ownership. |
| GAL-011 | GALEC output via `--target galec` / `--target embedded-c-galec`; `--emit` stays reserved for canonical IR inspection. | `rumoca` CLI | Preserves the CLI contract. |
| GAL-012 | Template CI renders GALEC targets against a dedicated smoke fixture; skipped targets MUST NOT be marked covered; generated C is compile-checked (Testing Requirements). | template CI (xtask) | False coverage hides broken output. |
| GAL-013 | Generated C/H/object outputs MUST NOT be committed except as intentional, small, documented fixtures. | CI | Repository hygiene. |
| GAL-014 | The parser constructs a checked GALEC block only — never DAE/Solve, never Modelica input. Invalid documents use a private recoverable CST for diagnostics/navigation. | `rumoca-phase-parse-galec` | Keep syntax recovery out of checked IR. |
| GAL-015 | Checked names MUST be injective AND disjoint from keywords/reserved words/builtins/Appendix C names/`__` prefix space; quoted identifiers retain source identity. | `rumoca-ir-galec` + `rumoca-phase-galec` | Injectivity alone still emits illegal names (T13). |
| GAL-016 | Clocks derive from structured metadata, never heuristics. One static base period drives each block. Exact clock-lattice proofs may admit integer multiples whose absolute phase is an exact non-negative whole number of base periods, and emit one bounded counter per counted domain preserving tick-zero/order (`DoStep` call `k` is the base tick at `k` base periods); dynamic, fractionally shifted, incommensurate, or cyclic schedules fail, as does a delayed base domain that would own work outside every `when`. | `rumoca-phase-galec` | **Why** below. |
| GAL-017 | Beta 2 §3.4 requires exactly six parameter-free public functions in each block. In order, InitializeConstants, InitializeTunableParameters, InitializeDependentParameters, InitializeInputs and InitializeStatesAndOutputs each define their entire class. They may read earlier classes and previously assigned values of their own class. DoStep may update only states and outputs. Apply effects transitively. | GALEC and Solve construction | §3.4, §3.9 |
| GAL-018 | Runtime error signaling is language machinery, not SPEC_0008 diagnostics: checked GALEC data models signals/checks/closures/`limit`; construction enforces §3.10 escape-set dataflow; package data carries per-method Signals + ErrorSignalStatus. | `rumoca-ir-galec` | Not SPEC_0008 diagnostics. |
| GAL-019 | Template conformance: parenthesize every cross-precedence-class mix; no unary minus over non-references (T4); strict Real literal format; `/* */` comments only; mandatory `else`; parenthesized `not`; no re-association. | GALEC target templates | T4–T7, T12; evaluation order is normative. |
| GAL-020 | Variables classify per the Variable Classification table; independent parameters never constant-folded; dependents recomputed by InitializeDependentParameters; every variable has `start`; dimensions are literal integers ≥ 1. | `rumoca-phase-galec` + checked construction | §4.1.6 + repo policy. |
| GAL-021 | Claims follow machine-checked Conformance Ladder rungs. `target.toml` declares artifact/checksum graphs and schema gates; generic commands use exact bytes and CI recomputes from disk. No placeholder checksum; lower-rung targets self-describe honestly. | target directories + generic artifact commands | Wrong checksums invalidate eFMUs. |
| GAL-022 | Version pinning: profile string `efmi-1.0.0-beta-2`; container XSD `0.11.0` / AlgorithmCode `0.14.0` / ProductionCode `0.17.0`; `efmiVersion` fixed `"1.0.0"`. These are literals declared by the owning target's `target.toml` and templates, never Rust constants or context fields. | target directories | Beta-fixed constants change at 1.0.0 final. |
| GAL-023 | Vendored BSD-3-Clause Beta-2 XSDs live in target assets, retain LICENSE, and are copied by declared operations. CC-BY-SA standard text/grammar/examples are not copied beyond short attributed quotes; no endorsement is implied. | target directories | License terms. |
| GAL-024 | Both C tracks consume one float32-profile `SolveAlgorithmBlock`; its evaluator rounds every Real operation, and Production Code declares `efmiFloat32`/`32-bit`. | Solve lowering + templates | **Why** below. |
| GAL-025 | v1 scope rejections say "not yet supported by the Rumoca GALEC projection" — never "unsupported by eFMI". | `rumoca-phase-galec` | eFMI expects discretized models. |
| GAL-026 | Checked GALEC and Solve data are array-native; aggregate operations are first-class and templates only render them. | IR + lowering + templates | Preserve optimization. |
| GAL-027 | `rumoca-eval-galec` defines explicit semantics for checked blocks: statement order, method transitions, signals, escape sets, `limit`, NaN comparisons, and conversions. It returns typed failures and has no lowering/codegen dependency. | `rumoca-eval-galec` | Independent proof/differential oracle. |
| GAL-028 | Each target declares its Integer domain; range proofs cover every emitted Integer operation and the evaluator uses that domain. Unproved operations fail with provenance. Wrapping, saturation, guesses, and signed-C overflow are prohibited. | target config + proof view | Beta-2 leaves overflow undefined. |
| GAL-029 | Both C targets default to C99 and the [MISRA C:2025 design profile](../infra/verification/production-assurance.md). Assess the generator over every admitted substitution and its fixed runtime, with explicit target and caller assumptions. Build and link representative products separately. Generated artifacts disclaim compliance until project planning, guideline classification/enforcement, deviations, and review records satisfy MISRA Compliance:2020. A successful build or ledger replay alone cannot establish compliance. | C templates + assurance profile | Prevent false claims. |
| GAL-030 | Generated C prohibits dynamic allocation, recursion, reserved identifiers, implicit narrowing, and function-like macros; loops/storage are bounded and helper arguments evaluate once. Checked construction excludes every possible C undefined behavior or export fails. | checked view + C templates | Reviewable subset. |
| GAL-031 | Index generator obligations by guideline and bind arguments, guards, counterexamples and gaps to the source configuration. Cover every emitted C/H construct including shared kernels. Accepted diagnostics require narrow machine-readable deviations naming guideline, construct, scope, rationale, and verification; global suppressions are forbidden. | target CI + records | Repeatable evidence. |
| GAL-032 | Rumoca may claim only DO-178C project support. Evidence requires deterministic C, end-to-end traceability, requirements tests, target/tool/runtime assumptions and identities, structural-coverage inputs, and a DO-330 qualification versus independent-output-verification choice. Artifacts never claim compliance or a software level. | evidence bundle | Certification is project-level. |
| GAL-033 | Target-stronger operations and bounded selection are fully checked before rendering. | Solve construction | Preserve tensors through legalization. |
| GAL-034 | C storage follows checked lexical scopes and storage classes, never names or text. | Solve construction | Bound stack lifetimes. |
| GAL-035 | Whole-tensor storage, reaching definitions, and alias rules are checked call facts, never template inference. | GALEC → Solve refinement | Remove redundant copies. |
| GAL-036 | One aggregate source call becomes one action with exact result cardinality and semantic identities. | GALEC → Solve refinement | Preserve readable dataflow. |
| GAL-037 | C renders checked aggregate operations without constructing, scalarizing, fusing, or rescheduling them. | Solve view + templates | Bound source growth. |
| GAL-038 | Independent GALEC, Solve, and C execution are compared over all lifecycle-visible effects. | evaluator/codegen tests | Avoid self-confirming defects. |
| GAL-039 | Generated C working memory is owned by the caller-allocated block instance: distinct state objects have disjoint working storage, and no mutable file-scope scratch arena exists. Header reporting and manifest treatment follow [SPEC_0042](SPEC_0042_GALEC_LANGUAGE_CATALOG.md) §1 D12. | checked view + C templates | Reentrancy and RAM admission must be construction properties, not deployment assumptions. |
| GAL-040 | Error-signal accumulation is monotone inside a signal-check-free region: `ErrorSignalStatus` is cleared exactly once on entry to each method, raises set bits until exit and the method publishes the packed result without reading a prior invocation. An optimization may therefore change how many times a raising construct is evaluated inside such a region, provided it stays at least once and never becomes reachable where it was not. A signal check consumes what it catches, ending the region. Clauses, permitted rewrites, and enforcement: [SPEC_0042](SPEC_0042_GALEC_LANGUAGE_CATALOG.md) §4. | `rumoca-ir-galec` signal effects + C templates | Evaluation count is otherwise an eFMI-visible output. |

Rationale for GAL-016 and GAL-024 is recorded in
[SPEC_0042](SPEC_0042_GALEC_LANGUAGE_CATALOG.md) §3.

### Resolved Decisions (Phase 1 gates)

Decisions `D1`–`D11` are recorded in
[SPEC_0042 §1](SPEC_0042_GALEC_LANGUAGE_CATALOG.md#1-resolved-decisions-spec_0034-phase-1-gates).
Reopening one requires amending this spec.

### Conformance Ladder (GAL-021, GAL-024)

| Claim | Machine-checked requirement | Status |
|-------|-----------------------------|--------|
| "GALEC-derived text export" | `.alg` + `manifest.xml` render; honest self-description only | Earned (`galec`; `embedded-c-galec` is the honest non-eFMI track) |
| Algorithm Code | Official container and AC schemas, exact hashes and interface correspondence | Blocked. The Beta 2 AC XSD specifies exactly three Function children, conflicting with §3.4. Ship the original schema. Test the six-function interpretation separately and track upstream rejection. |
| GALEC syntax and structural round-trip | Render, parse and render emitted text idempotently | Internal consistency only. See the parser integration tests. |
| GALEC language conformance | Independent grammar, analysis and execution checks including error effects, initialization and static bounds | Open. Production Code separately requires a checked executable refinement. |
| Production Code | All AC obligations plus PC schema, exact LogicalData links, checksums and execution | Blocked by AC. MISRA release evidence is a separate gate. |

### Variable Classification and Checked Construction Scope

Declaration classification and whole-block analyses:
[SPEC_0042 §5](SPEC_0042_GALEC_LANGUAGE_CATALOG.md#5-variable-classification-and-checked-construction-scope).
GAL-020 and GAL-017 own the governing rules; both tables are normative by
reference from them.

### Language Traps (T1–T14)

Traps `T1`–`T14` catalog the GALEC-versus-Modelica language differences and the
emitter consequence each one imposes:
[SPEC_0042 §2](SPEC_0042_GALEC_LANGUAGE_CATALOG.md#2-language-traps-t1t14).
GAL-005, GAL-015, GAL-019, and GAL-028 own the governing rules; the trap rows
are normative by reference from them.

## Testing Requirements

| Test | Enforces |
|------|----------|
| Golden `.alg` from an independently-authored discrete fixture | happy path; GAL-023 |
| Negative fixtures (continuous states, runtime events, external functions, dynamic clocks) ⇒ stable diagnostics | GAL-007/016/025 |
| Gate-reachability regression through the public API | GAL-004 |
| Accept/lower/render parity anchored to the §3.11 catalog | GAL-005 |
| Reserved-name rejection; mangling injective + reserved-disjoint; quoted-id round-trip | GAL-015 |
| Type-inference failure ⇒ diagnostic, not default | GAL-007 |
| All six functions present, including empty ones. Check class-specific definition, access, start values and host overrides | GAL-017 |
| Full-container schema/checksum/id validation plus malformed-container negatives | GAL-021 |
| `--target galec` CLI smoke + real template-CI render | GAL-011/012 |
| Generated-C compile check (`cc -Wall -Werror`, temp dir) when C output exists | GAL-012/024 |
| Differential execution: checked source semantics ↔ `rumoca-eval-galec` ↔ Solve evaluator ↔ generated C/eFMI, including signal/error cases | GAL-027/038 |
| Correlated-operation construction rejects malformed references/extents; GALEC renders only the conforming expansion; C renders the correlated native operation; differential tests cover every in-range index and the out-of-range fallback | GAL-026/033 |
| Lexical-scope fixtures, sanitizer execution, and tensor/RDD2 stack budgets | GAL-026/030/034 |
| Call fixtures cover reaching definitions, aliasing, computed tensors, differential execution, and stack use | GAL-026/030/035 |
| Record-call fixtures and RDD2 ratchets pin one-call cardinality, identities, temporaries, and source size | GAL-026/030/035/036 |
| Rank-1/2 aggregate loops and stable C/GALEC layout goldens | GAL-026/030/037 |
| Target Integer boundary tests prove `minInteger`/`maxInteger`, conversion, arithmetic, and fail-closed unproved-overflow behavior | GAL-028 |
| Every C/H artifact passes profile preflight and deterministic re-render | GAL-029/030 |
| Replay generator scope and guards, resolve each applicable guideline and document target review and narrow deviations before any compliance claim | GAL-029/031 |
| Evidence-bundle schema/trace links reproduce from exact input and tool identities; negative tests reject missing/stale links | GAL-032 |
| Rendered C error-signal surface: six function-local resets and status publication on each exit, plus a signal-effect classification whose token refuses `Consume`/`Opaque`; plus a differential fixture whose per-tick `ErrorSignalStatus` records which ticks a raising guard ran on | GAL-040 |

## Non-Goals

- GALEC does not replace canonical DAE or numerical `SolveProblem`; the
  eFMI/embedded-C path refines checked DAE → GALEC → `SolveAlgorithmBlock`
  without changing Modelica semantics or authorizing canonical-DAE rewrites.
- No Behavioral Model (ch. 4; an eFMU is valid without one), FMU embedding, or
  Binary Code representation.
- The parser never accepts Modelica input — GALEC only (GAL-014).

## References

- Ground truth: **eFMI Standard 1.0.0 Beta 2** (CC-BY-SA text not reproduced,
  GAL-023): ch. 2 container, ch. 3 GALEC, ch. 4 manifest,
  App. C reserved names; ch. 6 Production Code.
- [SPEC_0042](SPEC_0042_GALEC_LANGUAGE_CATALOG.md) — language traps and resolved
  decisions, normative by reference from the GAL-NNN rules above.
- [SPEC_0007](SPEC_0007_IR_PIPELINE.md), [SPEC_0008](SPEC_0008_PHASE_ERRORS.md),
  [SPEC_0029](SPEC_0029_CRATE_BOUNDARIES.md) (§12 template boundary).
- [MISRA Compliance:2020](https://www.misra.org.uk/app/uploads/2021/06/MISRA-Compliance-2020.pdf)
  (process and claim boundary); MISRA C:2025 guideline text is not reproduced.
- [FAA AC 20-115D](https://www.faa.gov/airports/resources/advisory_circulars/index.cfm/go/document.information/documentNumber/20-115D)
  (DO-178C with DO-330/DO-331/DO-333 as applicable).
