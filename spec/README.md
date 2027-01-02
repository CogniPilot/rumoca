# Rumoca Specification Index

Read the status before using a spec in review.
[Specification guidelines](SPEC_0000_SPEC_GUIDELINES.md#statuses) distinguish
accepted rules from work in progress. `PROPOSED` awaits a vote and `DRAFT`
may describe features that do not exist yet. A `REFERENCE` catalog supplies
details for the parent rules that cite it. Its status does not promote a
draft parent to `ACCEPTED`.

From the repository root, use the [Cargo alias](../.cargo/config.toml)
for developer commands.

- `cargo xtask verify ...`
- `cargo xtask coverage ...`
- `cargo xtask repo ...`

For setup and day-to-day usage, see [CONTRIBUTING.md](../CONTRIBUTING.md).

## Active Specifications

| Spec | Title | Domain | Lines | Status |
|------|-------|--------|-------|--------|
| [SPEC_0000](SPEC_0000_SPEC_GUIDELINES.md) | Specification Writing Guidelines | process | ~258 | ACCEPTED |
| [SPEC_0001](SPEC_0001_DEFID.md) | DefId for Stable References | IR | ~129 | ACCEPTED |
| [SPEC_0002](SPEC_0002_SCOPE_TREE.md) | Scope Tree for Name Lookup | IR | ~119 | ACCEPTED |
| [SPEC_0007](SPEC_0007_IR_PIPELINE.md) | Compiler Pipeline and IR Contracts | architecture | ~329 | ACCEPTED |
| [SPEC_0008](SPEC_0008_PHASE_ERRORS.md) | Diagnostics, Traceability, and Phase-Local Errors | error | ~312 | ACCEPTED |
| [SPEC_0018](SPEC_0018_TOOL_CONFIG.md) | Tool Configuration Loading | tooling | ~329 | ACCEPTED |
| [SPEC_0021](SPEC_0021_CODE_COMPLEXITY.md) | Maintainability and Determinism Guidelines | convention | ~248 | ACCEPTED |
| [SPEC_0022](SPEC_0022_MLS_COMPILER_COMPLIANCE.md) | MLS Compiler Compliance (473 contracts) | MLS | ~1104 | REFERENCE |
| [SPEC_0025](SPEC_0025_PR_REVIEW_PROCESS.md) | Change Review Process | process | ~254 | ACCEPTED |
| [SPEC_0029](SPEC_0029_CRATE_BOUNDARIES.md) | Crate Boundaries as Collaboration Guardrails | architecture | ~342 | ACCEPTED |
| [SPEC_0031](SPEC_0031_COMPILER_PHILOSOPHY.md) | Compiler Scope and Philosophy | architecture | ~188 | REFERENCE |
| [SPEC_0032](SPEC_0032_RANGE_PRESERVING_TENSORS.md) | Range-Preserving Tensor IR | IR | ~126 | ACCEPTED |
| [SPEC_0033](SPEC_0033_DEVELOPMENT_PROCESS.md) | Development Process | process | ~177 | ACCEPTED |
| [SPEC_0034](SPEC_0034_GALEC_EFMI_EXPORT.md) | eFMI/GALEC Algorithm Code Export | target/codegen | ~170 | DRAFT |
| [SPEC_0035](SPEC_0035_COMPLEX_NUMERIC_TYPES.md) | Complex Numeric Types in Solve IR | IR | ~196 | DRAFT |
| [SPEC_0036](SPEC_0036_VALID_BY_CONSTRUCTION_IR.md) | Valid-by-Construction Compiler IR | IR | ~316 | DRAFT |
| [SPEC_0037](SPEC_0037_FORMALLY_VERIFIED_COMPILER.md) | Verification Architecture for Checkers and Semantics | verification | ~235 | DRAFT |
| [SPEC_0038](SPEC_0038_UNIFIED_FMI_EXECUTION.md) | Unified FMI Execution | target/runtime | ~219 | DRAFT |
| [SPEC_0039](SPEC_0039_PROOF_CARRYING_SPARSITY.md) | Proof-Carrying Structural Sparsity | IR | ~174 | DRAFT |
| [SPEC_0040](SPEC_0040_IR_STAGE_CONTRACT_CATALOG.md) | IR Stage Contract Catalog | architecture | ~333 | REFERENCE |
| [SPEC_0041](SPEC_0041_CRATE_OWNERSHIP_CATALOG.md) | Crate Ownership Catalog | architecture | ~315 | REFERENCE |
| [SPEC_0042](SPEC_0042_GALEC_LANGUAGE_CATALOG.md) | GALEC Language and Decision Catalog | target/codegen | ~155 | REFERENCE |
| [SPEC_0043](SPEC_0043_CONSTRUCTION_CATALOG.md) | Valid-by-Construction Catalog | IR | ~1715 | REFERENCE |
| [SPEC_0044](SPEC_0044_FMI_EXECUTION_CATALOG.md) | FMI Execution Contract Catalog | runtime/verification | ~680 | REFERENCE |
| [SPEC_0045](SPEC_0045_SOLVE_EXECUTABLE_VOCABULARY_AND_PROFILES.md) | Solve Executable Vocabulary and Profiles | IR | ~167 | DRAFT |
| [SPEC_0046](SPEC_0046_SCHEDULED_DISCRETE_OWNERSHIP.md) | Scheduled Discrete Ownership | IR/runtime | ~187 | DRAFT |
| [SPEC_0047](SPEC_0047_SOLVE_EXECUTABLE_VOCABULARY_CATALOG.md) | Solve Vocabulary and Target Refinement Catalog | IR/target | ~562 | REFERENCE |
| [SPEC_0048](SPEC_0048_TARGET_REFINEMENT_AND_PREPARED_PRODUCTS.md) | Target Refinement and Prepared Products | target/codegen | ~114 | DRAFT |
| [SPEC_0049](SPEC_0049_SOLVE_GRAMMAR_CATALOG.md) | Solve Grammar and Effect Catalog | IR | ~232 | REFERENCE |
| [SPEC_0050](SPEC_0050_TRACE_EVIDENCE_CATALOG.md) | Trace Evidence Catalog | process/verification | ~81 | REFERENCE |
| [SPEC_0051](SPEC_0051_JACOBIAN_SYNTHESIS.md) | Jacobian Synthesis by Forward-Mode Differentiation | phase/verification | ~226 | PROPOSED |
| [SPEC_0053](SPEC_0053_CONSTRAINED_STATE_SELECTION.md) | Constrained State Selection | compiler/runtime | ~188 | DRAFT |
| [SPEC_0054](SPEC_0054_PLAYGROUND_ASSISTANT.md) | Playground Assistant | tooling/web | ~101 | PROPOSED |
| [SPEC_0055](SPEC_0055_NUMERICS_LIBRARY.md) | Numerics, the Run-Time Numerical Library in Modelica | runtime/library | ~96 | PROPOSED |
| [SPEC_0056](SPEC_0056_ORDERED_INITIALIZATION_EFFECTS.md) | Ordered Initialization File Effects | IR/runtime | ~53 | PROPOSED |
| [SPEC_0057](SPEC_0057_TARGET_BOUND_ARITHMETIC.md) | Target-Bound Floating-Point Arithmetic | IR/target | ~46 | PROPOSED |
| [SPEC_0058](SPEC_0058_SIMULATION_SYSTEM_COMPOSITION.md) | Simulation System Composition | runtime/content | ~179 | PROPOSED |
| [SPEC_0059](SPEC_0059_ORDERED_MODEL_EVENT_EFFECTS.md) | Ordered Model Event Effects | IR/runtime | ~63 | PROPOSED |
| [SPEC_0061](SPEC_0061_RUMOCA_LAB_INTERFACE_DESIGN.md) | Rumoca Lab Interface Design and Playback | runtime/GUI | ~152 | PROPOSED |

### Reference annexes

`SPEC_0040`–`SPEC_0044`, `SPEC_0047`, `SPEC_0049`, and `SPEC_0050` are REFERENCE annexes:
they carry the lookup catalogs split out of their parent spec under SPEC_0000
§3/§3a size budgets. Every row in an annex is normative by reference from the
parent section that links it (SPEC_0007→0040, SPEC_0029→0041, SPEC_0034→0042,
SPEC_0036→0043, SPEC_0032→0043, SPEC_0038→0044, SPEC_0033→0050, SPEC_0008→0050, SPEC_0045→0047). `SPEC_0047` serves three
parents — SPEC_0045, SPEC_0046, and SPEC_0048 — and each gate row names the
parent rule it covers. `SPEC_0049` serves SPEC_0045 and SPEC_0048. It is bound
by SEV-001/002/007 (grammar and coverage), SEV-011/024 (contract
classes and element-kind splits), and TRP-042 (the capability profile keyed to
its rows). Annexes add no rules of their own; edit the parent when the
requirement itself changes.

Stable row disambiguation: the former second SOLVE-C114 (contiguous call span)
is SOLVE-C114a; the former second SOLVE-C118 (host local-byte requirement) is
SOLVE-C118a. The former second ME-LSW-003 (opaque direct assembly) is
ME-LSW-003q; the former second ME-LSW-003e (fixed-core heap globals) is
ME-LSW-003g. Existing unique references to the primary rows retain their meanings.

## Deferred Specifications

Deferred proposals are retained for context and do not gate reviews or CI.

| Spec | Title | Domain | Lines | Status |
|------|-------|--------|-------|--------|
| [SPEC_0012](archive/deferred/SPEC_0012_CST_AST.md) | CST vs AST Distinction | parser/tooling | ~167 | DEFERRED |
| [SPEC_0014](archive/deferred/SPEC_0014_EVAL_MEMO.md) | Eval Memoization at Phase Boundaries | performance | ~189 | DEFERRED |
| [SPEC_0015](archive/deferred/SPEC_0015_FORMATTER.md) | Token-Based Formatter | tooling | ~249 | DEFERRED |
| [SPEC_0028](archive/deferred/SPEC_0028_CERTIFICATION_CODEGEN.md) | Safety-Oriented Code Generation | codegen | ~97 | DEFERRED |
