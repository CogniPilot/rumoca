# SPEC_0042: GALEC Language and Decision Catalog

## Status
REFERENCE

## Summary

Lookup catalog of the GALEC language traps and the resolved eFMI export
decisions referenced by [SPEC_0034](SPEC_0034_GALEC_EFMI_EXPORT.md).

## How To Use This Catalog

This annex holds no rules of its own. Every row below is a SPEC_0034 obligation
or a recorded SPEC_0034 decision and is **normative by reference from
SPEC_0034**; the GAL-NNN rule in SPEC_0034 states the governing requirement and
links here. Cite rows by their catalog ID (`T4`, `D3`) as the surrounding code,
tests, and templates already do.

## Specification

### 1. Resolved Decisions (SPEC_0034 Phase 1 gates)

| # | Decision | Resolution |
|---|----------|------------|
| D1 | `.alg` text ownership | MiniJinja over the checked GALEC semantic view (GAL-009). |
| D2 | C text ownership | MiniJinja over the checked `SolveAlgorithmBlock` executable view and Algorithm Code correlations (GAL-008/GAL-038). Only `ir = "algorithm-block"` accepts top-level `inline_policy` in `target.toml` (`none`, `annotated`, `cost-model`, `all`). The default is `none`. These targets also accept top-level `tile_contractions` (boolean, default false). Explicit `--inline-policy` overrides only inlining. An explicit `--emission-policy` replaces both target defaults. Checked lowering applies these decisions to the executable projection and keeps packaged Algorithm Code structured. Experimental tiling is excluded from the certification path. It interleaves independent 3 by 3 output cells for whole dense local Real matrix products with a separate destination and optional right transpose. Both output extents must be positive multiples of three and the inner extent must be positive. Each cell keeps the positive-zero seed and ascending multiply then add order. Other assignments retain portable lowering. The target setting never enables scalarization. |
| D3 | eFMI package ownership | MiniJinja and `target.toml` over a closed target-neutral semantic view; no open `serde_json::Value` or Rust eFMI schema/context types. Templates own XML hierarchy, constants, references, filenames, and C mapping. Generic declared commands compute checksums, validate schemas, and assemble artifacts from rendered bytes. `rumoca-efmi` dissolves. |
| D4 | Provenance shape | Auxiliary artifact beside DAE with an equation-correspondence map (GAL-003); never "algorithms present ⇒ ignore f_z/f_m". |
| D5 | Manifest `renderer` extension | Rejected: covered by D1. |
| D6 | Clock strictness | XSD-strict (GAL-016): `constant`, seconds; older `tunableParameter` examples are nonconforming. |
| D7 | Historical grammar choices | AST adopts `(min=,max=)`, the error-signal statement, input/output prefixes; emitter rejects `//` comments and unsigned exponents. |
| D8 | Runtime signal scope | Full signal machinery in AST + validator; typed escape-set construction accounts for NAN from Real relational and equality operators (T9). |
| D9 | Embedded-C sequencing | GAL-024: non-eFMI C export after checked projection; PC container after AC packaging. |
| D10 | XSD vendoring | Asset trees owned and named by the eFMI target directories; builtin discovery embeds arbitrary declared target assets recursively, while external targets resolve them relative to their own directory (GAL-008/GAL-023). |
| D11 | GALEC AST source spans | GALEC AST nodes carry `rumoca_core::Span` (the *foundation* crate, not an IR stage — GAL-001/GAL-010 intent holds). Parsed nodes span `.alg` bytes; generated nodes require typed source/generated provenance and the nearest responsible Modelica span. Production `Span::DUMMY` is prohibited. Spans are provenance, not identity (round-trip equality is span-insensitive). |
| D12 | C working-memory ownership | The generated header reports the checked slot-storage budget and exposes the concrete instance/scratch types for `sizeof`-based target accounting. Working slots are execution storage, not GALEC LogicalData, so Production Code manifests do not map them as block variables (GAL-039). |
| D13 | Embedded resource evidence (GAL-008/GAL-038) | An `algorithm-block` target may set `[embedded_schedule]` instead of top-level `inline_policy`, `tile_contractions` or CLI emission flags. It requires a nonblank `profile`, one `objective` (`flash`, `scratch`, `stack`, `ram`, `preference`), and byte ceilings `max_flash_bytes`, `max_scratch_bytes`, `max_stack_bytes`, `max_ram_bytes`. One to four `[[embedded_schedule.candidates]]` rows each supply a unique pair of `inline_policy` and optional `tile_contractions` (default false), 64 lowercase hexadecimal digits each for `solve_blake3` and `step_sha256`, and byte counts `flash_bytes`, `scratch_bytes`, `nonstack_ram_bytes` (includes scratch), `stack_bound_bytes`. Flash and its ceiling must be positive. Identical step digests must agree on flash and stack. All ceilings are inclusive and peak RAM is nonstack RAM plus the inclusive stack bound. Reject missing bounds, stale Solve identities and empty feasible sets. Minimize the chosen byte count, breaking ties in declaration order. The `preference` objective takes the first feasible candidate in declaration order. Timing is outside this declaration. |
| D14 | Measured product graph (GAL-008/GAL-038/GAL-040) | Packaged algorithm-block targets with structured reference templates may instead select `[product_graph]`. Probe mode selects explicit legal `choices` (default all portable). At most eight single-assignment sites across straight-line helpers use the same dense ABI. A whole Real matrix addition or subtraction may connect two products when both operands are direct matrices of the exact output shape, the destination is distinct, an earlier product feeds the operation and a later product consumes its result. Such a site has its own portable-only choice, positive price and ordered input edges. It preserves source evaluation without fusion. Optimize mode requires a named target profile, structured reference Solve digest, a positive search budget, D13 byte ceilings, positive exact-site measured or fitted nanosecond samples and linked D13 footprint, digest and at least five positive warmed whole-step nanosecond samples per admitted assignment. Check the predicted time against the selected samples and report persistent deviations. Minimize additive median predicted time over the supplied fixed-order implementation graph subject to linked ceilings. Preserve each reduction order, effects, layout and interface. Reject stale Solve identities, incompatible, unpriced or unsupported variants, and exhausted searches. Report incomplete assignment coverage. Replay selected generated and linked artifacts independently under the named profile before relying on resource bounds. |

### 2. Language Traps (T1–T14)

Each trap records an eFMI Standard 1.0.0 Beta 2 language property that differs
from Modelica, plus the consequence it imposes on the emitter. The consequence
column is the obligation; SPEC_0034 GAL-005/GAL-015/GAL-019/GAL-028 own the
governing rules.

| # | Trap | Emitter consequence |
|---|------|---------------------|
| T1 | Interface functions have no arguments and access state through `block.*` | Never emit parameters on block interface methods |
| T2 | `previous()`/`derivative()` are NOT operators — only quoted-name conventions for materialized state | `pre(x)` lowers to `'previous(x)'` state. DoStep runs the sampled actions on their entry snapshots, commits the previous values equation-section definitions read, assigns those definitions (the settled event, MLS 3.7.5), then commits the rest; `firstTick` for first-sample behavior |
| T3 | min/max ranges saturate (implicit `limit block` at method entry/return; initialization must never read a later class); no assertions exist | Opposite of Modelica semantics; `limit` leaves qNaN as qNaN |
| T4 | Beta 2 §3.6 rejects an ungrouped `-b^2`. A negated function call is grammatical. The generated subset avoids negating non-references directly. | Template renders the checked semantic rewrite as `(-1.0)*(expr)`, which keeps the sign of zero; `0.0 - (expr)` maps `+0.0` to `+0.0` and is not used for Real |
| T5 | No implicit Integer↔Real promotion; equal-typed operands; `/` Real-only; no `%`; `^` returns Real | Insert explicit `real()`/`integer()` casts during lowering |
| T6 | Cross-precedence-class mixes need explicit parentheses (`a^2*b` invalid); evaluation order normative (no re-association, even `a+b+c`) | Parenthesize every cross-class mix; preserve order end-to-end |
| T7 | Real zero is `0.0`. Nonzero literals have one nonzero digit before the decimal point, at least one fractional digit, no redundant trailing zeroes and an optional lower-case signed nonzero exponent. | Reject legacy spellings, unsigned exponents and line comments |
| T8 | Real extrema use `rmin` and `rmax`, Integer extrema use `imin` and `imax`. Modelica floor conversion needs `integer(roundDown(x))`. The GALEC conversion alone truncates toward zero. | Use §3.11 signatures. Reject operations without a checked lowering, including unsupported rounding modes. |
| T9 | Relational operators on qNaN signal NAN and return false — comparisons are side-effecting | Escape sets account NAN for any Real comparison (slice 2, D8) |
| T10 | Signal checks catch (unset before the branch); `signals` clause must EXACTLY equal the computed escape set; testing an unsettable/caught signal is a compile error | Signal dataflow mandatory in the validator |
| T11 | No `while`/`break`/`return`/`String`/enumerations (reserved words only); loop bounds, dims, subscripts statically evaluable | No runtime-computed subscripts |
| T12 | `not` requires parenthesized argument; if-expressions self-parenthesized, mandatory `else`, no stateful calls inside; a stateful call has no sibling calls/state-refs in its expression | Checked construction + template rules |
| T13 | ASCII-letter-first identifiers, not keywords/reserved, no `__` prefix, no builtin/Appendix C collisions; quoted identifiers `'a.b[2].c'` (literal positive indices, no whitespace) are the traceability device | Prefer quoted identifiers (GAL-015) |
| T14 | Real division follows IEEE arithmetic. Inexact `real` can signal OVERFLOW. `integer`, `divisionTowardZero` and `remainderTowardZero` can signal NAN or OVERFLOW. | Check representability before C casts and exceptional operands before integer division. Account for the linear solver signals separately. |

### 3. Rule Rationale (SPEC_0034 GAL-016, GAL-024)

**GAL-016.** GALEC has no `previous()`/`sample()` (T2); `pre(x)` becomes
protected state `'previous(x)'`, committed once per DoStep. Sampled actions read
the entry snapshot; an equation-section definition outside any `when` publishes
the settled event, where event iteration has made `pre(x)` equal `x` (MLS
3.7.5), so the previous values it reads are committed before it and the others
after it; one reading the previous value of a variable those definitions
assign is refused (`pre-of-causal-definition`); the sample period is a
`constant` (seconds) named by the XSD-strict manifest `<Clock>` (§4.1.2).
That `<Clock>` has no phase, so a source phase of `d` whole base periods is
counted inside the block: the domain's protected Integer counter climbs from 0
to `d + divisor - 1` and wraps to `d`, and the domain ticks when it equals `d`.
Its range is literal, so GAL-028 proves it.

**GAL-024.** The manifest LogicalData mapping (every interface variable and
interface function), not C naming, is the conformance surface (ch. 6); PC-only is
non-conformant (§2.2).

### 4. Rule Rationale (SPEC_0034 GAL-040, the error-signal accumulation contract)

Real comparisons signal (T9), so a guard is not a pure test: it writes
`ErrorSignalStatus`. Any optimization that changes how often a guard runs is
therefore changing an eFMI-visible output unless something says otherwise.
GAL-040 is that something. It is a contract on the emitted artifact, not an
observation about today's templates, and each clause is mechanically enforced.

1. Each interface call starts with six clear signal bits in its own frame.
2. Within a region without signal checks, each raise sets a bit. The set
   union of raises is idempotent and commutative. Helper returns propagate
   raised bits, including on fault.
3. The generated method publishes the packed bits once per exit, with the
   additional fault flag on a fault exit. A host wrapper may inspect the
   published result between calls.
4. A signal check consumes the caught bits and branches on them. It ends a
   region. The Modelica projection emits no such checks. Handwritten code can.

**Permitted rewrites.** Inside one region, and only there: evaluate a construct
fewer times than the source form does, or at a different point in the region,
provided it is still evaluated on exactly the executions where the source form
evaluated it at least once, and provided the bits it raises are the same on each
of those evaluations. Concretely this licenses hoisting a loop-invariant guard
out of a loop whose trip count is *proved* to be at least one. It does not
license hoisting out of a possibly-empty loop, out of a conditional, or across a
signal check: each can make a raise reachable that the source form never
reaches, which changes the word.

**Enforcement.** `rumoca_ir_galec::signal_effect` classifies every expression,
condition and statement as `Inert`, `AccumulateOr`, `Consume` or `Opaque` over
exhaustive matches, so a construct added to the AST cannot be silently treated as
safe; `RepeatableSignalEffect` is a branded token with a private constructor,
mintable only from a repeatable classification. An optimizer holds that token
plus its own invariance and non-empty-range proofs before it may rewrite; there
is no boolean predicate to bypass. Tests inspect the template and
rendered status publication. Differential execution checks the resulting word.
These tests do not prove every possible program preserves signal semantics.

### 5. Variable Classification and Checked Construction Scope

**Variable classification (SPEC_0034 GAL-020, normative).**

| Modelica (DAE) | GALEC declaration position | Manifest `blockCausality` |
|----------------|---------------------------|---------------------------|
| input | `input` before `protected` | `input` |
| output | `output` before `protected` | `output` |
| independent parameter | `parameter` before `protected` | `tunableParameter` |
| parameter-derived value | `parameter` after `protected` | `dependentParameter` |
| true constant | `constant` | `constant` |
| discrete state / pre-value | plain declaration (protected) | internal, absent from AC and PC LogicalData |

XSD enum `dependentParameter` (not `calculatedParameter`); `start` row-major,
scalar broadcast; method-local variables unlisted; structurally-parametric
array sizes rejected.

**Checked construction scope (`rumoca-ir-galec`, §§3.7–3.10).**

| Analysis | Checks |
|----------|--------|
| Name | constructors reject keyword/reserved/`__`/builtin/Appendix C collisions and malformed quoted names |
| Type/shape | expressions carry exact type/extents; `/` is Real-only; `^`→Real; no implicit promotion; `else` mandatory |
| Static domain | dimensions, subscripts, and loop bounds carry checked constant-Integer proofs |
| Calls/effects | resolve calls and check recursion, reject procedural helpers, track class reads, writes and whole-variable initialization across branches |
| Signals | construction derives §3.10 escape sets, including NAN from Real comparisons; only settable signals testable; ≤16 user signals; method escape ⊆ predefined 6 |


## References

- [SPEC_0034](SPEC_0034_GALEC_EFMI_EXPORT.md) — owning GAL-NNN rules,
  conformance ladder, and testing requirements.
- Ground truth: **eFMI Standard 1.0.0 Beta 2** (CC-BY-SA text not reproduced,
  SPEC_0034 GAL-023): §4.1 manifest, §§3.2–3.11 syntax, analyses, signals and builtins,
  App. C reserved names.
