# Rust-first compiler assurance

Prefer a small checked constructor and an immutable proof-bearing product to
a second compiler implementation. Validate once at the owning phase and keep
the steady-state evaluator free of repeated proof work; revalidate untrusted
serialized inputs against their original producer. A failed check is a typed
refusal, not permission to execute an unproved fallback.

The verification architecture in [SPEC_0037](https://github.com/CogniPilot/rumoca/blob/main/spec/SPEC_0037_FORMALLY_VERIFIED_COMPILER.md)
is a draft. The phase contracts and their applicable annexes remain the
requirements; these evidence categories do not change any spec status.

| Evidence | Establishes | Does not establish |
|---|---|---|
| **Sealed/owned Rust phase product** | A valid value can enter only through its checked issuer; invalid foreign or replayed evidence is rejected at that boundary. | Correctness of the issuer's algorithm, or properties not enforced by the type or constructor. |
| **Bounded proof of actual Rust code** | Every symbolic input satisfying the named domain and assumptions reaches the proved assertion within the checked unwind and arithmetic model. Record proof tool/version, source SHA, harness, property, assumptions, and non-vacuity covers. | Unbounded semantics, unmodelled floating-point encodings, correctness of surrounding code or generated artifacts. |
| **Mathematical theorem** | A statement in its formal model, with assumptions and kernel axioms disclosed. | A Rust-to-model refinement, unless separately proved. |
| **Empirical qualification** | A reproducible positive/negative test or measured cohort on the specified artifact, environment, and seed/budget. | General proof over all inputs or platforms; passing execution does not imply correct numerical traces. |

## Current small milestones

- The [Kani manifest](https://github.com/CogniPilot/rumoca/blob/main/infra/verification/kani-proofs.json)
  lists three Rust harnesses. One checks event-history updates on three
  one-cell ranges. A second checks exact coverage **if** the checker
  accepts three runs. A third checks a single cursor step. Read the
  bounds, assumptions and cover obligations for each claim. None establishes
  correctness for a whole model. `cargo xtask verify kani` runs the pinned
  verifier. A release needs the matching revision's successful results.
- `infra/verification/lean/check.sh` is an optional pinned Lean check of the
  mathematical exact-cover certificate kernel: endpoint-adjacent positive
  half-open ranges cover every in-range ordinal exactly once. Its controls
  distinguish gap, overlap, duplicate, out-of-range and empty cases. The
  corresponding small Rust acceptance checker is exercised by common-vector
  and independent ordinal-count controls. These do not prove Rust's source
  placement-to-range normalization or machine representation correspondence.
  Lean is not linked into Rust or the runtime.
- Full MSL/OMC and backend differential qualification are separate empirical
  evidence. Publish exact commit, profile, cohort denominator, actual
  comparison count, typed exclusions, initial-condition disagreement and
  timing-frame roster; do not call raw simulation completion a proof.

## Next proof selection

Prioritize actual Rust checked kernels with compact state and well-defined
integer/finite domains: range admission and checked arithmetic, dense and
sparse coordinate extent/layout, source-to-replay ownership, and monotone
index/partition construction. Test the actual issuer using independent
positive and negative oracles first. Add bounded Kani proofs where build and
solver cost stay practical and every assumption is externally checkable.
Consider Verus only when an existing Rust owner benefits from a tractable,
incremental proof; do not duplicate the whole compiler or introduce a new
mandatory runtime/toolchain dependency to obtain a label. Mathematical
theorems are useful for narrow lemmas with a clear correspondence obligation.

When reporting a change, name each evidence category and its exact scope.
In particular, a theorem or a passing unit test cannot replace the
required review, pre-landing gate, full applicable qualification, or honest
unsupported-profile boundary.


## Contract-to-evidence migration

`infra/verification/ir-assurance.json` is a small priority-fact pilot, not a
second source of semantics. Its claimed scope is only an evidence mapping
(the explicit owner and positive/negative test entrypoints exist), not a
release proof or successful test run. Every actual result still belongs to
the owning CI lane and exact revision. An unresolved or unqualified fact
cannot be included in the claimed mapping set.

The MLS catalog census (`mls-formalization-coverage.json`) deliberately has
an unformalized default; reuse that convention instead of inventing whole
compiler credit. Expand the priority registry from audited P0 facts to
remaining accepted IR-stage contracts, splitting broad rows into precise
claims; link the actual Kani manifest only after real proof execution. Add
per-revision provenance and exact CI result bindings before promoting any
mapping to a release-qualified assertion. Draft-only contractual coverage
should stay separately marked. Do not mark the registry complete until every
in-scope normative row has explicit ownership, applicable tests, proof
disposition and verified evidence. Unmapped work remains visible, not a reason
to weaken the existing release checks.
