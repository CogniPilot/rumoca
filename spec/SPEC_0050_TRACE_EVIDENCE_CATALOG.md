# SPEC_0050: Trace Evidence Catalog

## Status
REFERENCE

## Summary
Lookup catalog for the trace-production, rejection, typed-exception, and
simulation-soundness rules governed by SPEC_0033 §6a, and the phase error pattern example for SPEC_0008.

## Specification

Rows below are normative by reference from SPEC_0033 §6a and add no independent
requirements.

| Rule | Owner/Where | Brief Justification |
|---|---|---|
| A successful MLS §8.3.8 `terminate()` ends the requested trajectory only when both tools report the same message, the requested spans and termination times agree under the existing endpoint check, and each trace records its terminal instant. Preserve the request and both terminal times. | MSL trace producers | Matching short traces alone cannot prove intentional termination |
| Produced traces MUST have finite nondecreasing time, unique channels, and rectangular data | trace producers | Interpolation needs a valid relation |
| Trace serialization and decoding MUST preserve finite time and channel values bit-for-bit, including adjacent event coordinates and signed zero | trace transport | Rounding can erase an event side and manufacture interpolation error |
| A time regression MUST fail unless the preceding row is settled and the shared predicate proves one semantic instant; retain that settled row unchanged | trace producers | Proximity alone cannot hide lateness |
| At one coordinate, settled replaces initialization, event-left, or nominal; event-left never replaces settled; exact duplicate nominal suppresses without reevaluation | trace producers | Preserve superdense role order |
| Published state events MUST use the common host application coordinate; localization and continuation coordinates stay private | ME host | Solvers cannot change trace semantics |
| The comparator MUST reject malformed time, names, or shape before interpolation and MUST NOT repair evidence | trace comparator | Oracles cannot manufacture evidence |
| Each scored positive-duration reference interval MUST contribute its two endpoint values to the reference percentiles, using the settled reference value at each endpoint when available. The error integral retains the incoming end. Clip intervals at the scored window and gaps in coverage. Candidate-only subdivisions MUST contribute to the error integral and sample count without adding weight to the reference percentiles. | trace comparator | Changing only the candidate output cadence cannot change the reference range |
| For a channel whose Rumoca `phasor` (SPEC_0040 SOLVE-C65) records an angle, the comparator MUST compare by the shortest signed difference modulo `2*pi` and interpolate along the shortest arc. It MAY drop a grid sample of an angle or cosine-of-angle channel only where the phasor magnitude is at most `n_h * min(S_re, S_im)` in both traces (`S` a component channel's normalization scale, `n_h` the largest normalized error of a high channel) and both component channels are compared and high; it MUST NOT drop a sample on the channel alone, so an angle recorded without components keeps every sample. A channel the dropped samples leave without a comparable sample pair is listed in `undefined_phasor_channels`, and every phasor channel records its function, components, and dropped samples. When both component channels of an angle channel are compared and high, some choice of signs makes every Rumoca sample's angle within `asin(r / |p|)` of `atan2(±im, ±re)` of its components (`r = n_h * hypot(S_re, S_im)`; any angle where `|p| <= r`), and under no choice is the reference's angle high when scored by the angle rule against the `atan2` of the reference's own components (no sample where `|p| <= r`), the comparator MUST report the channel as a `phasor_angle` reference defect instead of scoring it; it MUST NOT when the reference's angle is high under some choice | trace comparator | An undefined angle carries no evidence; a phase error at any resolved magnitude stays visible. A reference that evaluates one choice of signs scores high under it despite a few bad samples, so a Rumoca angle of the wrong signs keeps its error, while a reference that is no `atan2` of its own components is defective whatever the model's signs are |
| A continuous channel is an exact zero when one trace is `0.0` at every compared sample and the other never exceeds `1e-3` of the channel's normalization scale; its error is then exactly zero, and the channel metric records `exact_zero`. The comparator MUST NOT apply this where neither trace is exactly zero, to a discrete or phasor channel, or to a single-instant comparison | comparator | A true zero comes out of a tool as `0.0` or as roundoff of the cancelled operands, and two tools differ on which. One tool's exact zero is the evidence; the bound keeps a real value against it a disagreement. On 98 MSL models the other tool holds at most `3.64e-12` or pi, nothing between |
| The state-selection comparison MUST name each traced state by the source scalar its `state_coordinate` records (formal order `k` as `k` nested `der`), a state without one by its own name, and compare those names with the OMC `init.xml` states; it MUST NOT infer a source from a generated name | state-selection comparator | Coordinate naming must neither hide nor invent a selection difference |
| OMC references MUST be produced with OpenModelica's tool-specific `ModelicaServices` pinned as `[libraries.omc_services]` in `examples/modelica_dependencies.toml` and loaded before the MSL; a session whose `ModelicaServices` source is any other file MUST be refused, the pinned services MUST be part of the reference cache key, and the generic MSL implementation or a host-installed library MUST NOT be used | OMC reference producer | The generic implementation resolves a `modelica://` URI as a file name, so a reference would depend on which host produced it |
| A trace exception MUST be a typed row in `msl_trace_compare_exclusions.json` (schema `msl_trace_exceptions_v2`): kind `impure_source`, `reference_failure`, `reference_defect` (an OMC reference defect the comparator names: an isolated spike, incomplete reference coverage, or a phasor angle that contradicts its own components), `model_issue`, `nonidentifiable`, or `comparator_limitation`, a reason, and evidence stating at least one checkable fact (channel counts, tolerances, event times, reference values); a cited repository artifact MUST name the commit that recorded it (an `msl:` documentation artifact needs none); an untyped or unevidenced row MUST fail to load | comparator, review | An exception is a claim reviewed like code; free-form allowances cannot be audited |
| A `comparator_limitation` row MUST name a comparator improvement that has not yet landed and would retire it (`event_instant_alignment`, `aggregate_tolerance_at_annotation_scale`); an improvement is removed from this list with the last row it retired | comparator, review | The end state is fewer exceptions through a better comparator, not fewer through refusal |
| The exception file a run reads MUST be the one the reviewed baseline boundary pins: the band table records its SHA-256, the quality gate fails when it differs from the boundary's `exclusions_sha256`, and the baseline ratchet reports a changed digest without a boundary pinning it as a regression, so an added or changed row needs a new reviewed boundary with evidence | band table, harness gate, baseline ratchet | An unreviewed row could otherwise retire a roster member |
| Excepted rows remain visible and non-strict-high but are not refinement counterexamples | comparator, reports | Oracle-test boundaries must be auditable |
| Simulation soundness: completions that are neither strict-high nor covered by a typed exception MUST number zero. Until they do, the baseline names each one in `unexcepted_non_high_models`; a current completion outside that roster fails the gate, so the roster only shrinks, and the PR report lists it by triage package. A model joins the roster only through the `roster_additions` of a reviewed reference boundary naming its open defect, facts, and owner | harness gate, baseline, PR report | If it compiles, it simulates correctly; a count alone lets one model replace another |
| The PR report MUST split completed simulations into verified (strict-high), excepted (by exception kind), and unclassified, state compiled models that did not simulate, and define every table column in a legend under its table | PR report | A completion count alone reads as a correctness count |
| Certification timing margin: a strict-high completion enters the baseline's `certified_strict_high_models` and its ratcheted counts (successful simulations, initial-condition successes, models compared including trace-accounted exclusions, strict-high, high+near, no-severe) only when its evidence run used at most half of every phase budget it ran under (the model-attempt budget per worker phase, the solver timeout for the simulation run). Above it, the model stays simulated and reported, uncertified with the typed reason `timing_margin` in `timing_margin_models` (worst phase, budget share); a run compares its own counts against the baseline's counts less those models. The shards and the merge read one budget definition | harness gate, baseline ratchet, CI workflow | Two CI runs of one tree differed by up to 1.73x in per-model phase time, so a certification within that spread of its budget would fail a later run with no regression |
| Certification frame: a run decides a model's certification only when its shard ran within 1.25x of the reference frame, either way, and the model state records that speed (`certified_at`). A run off the frame, or with no shard speed, carries the baseline's certification and deciding speed for a model still strict-high, and certifies no model the baseline does not; a model that left strict-high is not carried, and an untrusted gauge stays inconclusive. The rosters are derived from the decided states. A certification decided off the frame and lost on a frame-speed run is a correction, not a regression | harness gate, baseline ratchet, manual promotion | Rumoca's times scale with runner speed model by model, not as the gauge assumes: every certification that flipped between full runs had a measurement off the frame |
| Ranking band: a model state records the mean channel error it was last ranked at, its anchor (`ranked_mean_channel_bounded_l1`). A run's error is risen only above both 2% over the anchor and the ranking floor (1% of the high-agreement mean limit), improved only below 2% under an anchor above the floor, and unranked otherwise. A ranked change moves the anchor; an unranked run carries it. A risen model MUST be stated in `msl_accuracy_changes.json` with its anchor and its error. A model's violation mass is anchored and ranked by the same rule (`ranked_trace_violation_mass`) wherever a floor or a migration compares it. A baseline before gate version 16 is anchored at its own values | harness gate, baseline ratchet | A change in the last bit of a run moves the error, by up to 22% on a model that amplifies it, and is neither a gain nor a loss. An anchor lets the band hide a drift of its own width once; a tolerance against the last baseline would let it add up |
| A model class known to simulate incorrectly MUST be refused at construction (SPEC_0036) | compiler owners | A wrong trace is false success |

### 1. Phase Error Pattern Example (SPEC_0008)

Moved from SPEC_0008 section "Phase Error Pattern"; rows and rules below are normative by reference from that section.

Each phase defines errors in a local `errors.rs`, derives `thiserror::Error` and
`miette::Diagnostic` for the message/code/label, and implements `PhaseError` by
handing the retained spans to `miette_phase_error_to_diagnostic`:

```rust
//! rumoca-phase-resolve/src/errors.rs

#[derive(Debug, Clone, Error, MietteDiagnostic)]
pub enum ResolveError {
    #[error("undefined reference: `{name}` not found")]
    #[diagnostic(
        code(rumoca::resolve::ER002),
        help("check that the name is declared before use")
    )]
    UndefinedReference {
        name: String,
        #[label("not found in scope")]
        span: Span,
    },
    // ER001, ER003, ER004 follow the same shape.
}

impl PhaseError for ResolveError {
    fn to_diagnostic(&self) -> Diagnostic {
        let span = match self {
            Self::UndefinedReference { span, .. } => span,
            // ... one arm per variant
        };
        miette_phase_error_to_diagnostic(self, std::slice::from_ref(span))
    }
}
```

Miette labels carry byte offsets but not source identity, so the phase error
retains the original `Span` values and passes them in `#[label]` order. Callers
emit with `ctx.diags.emit(err.to_diagnostic())` or bubble the `Result`, per the
propagation table above. Typecheck defines `TypeCheckError` in
`crates/rumoca-phase-typecheck/src/lib.rs` rather than in an `errors.rs`.

## References

- [SPEC_0033 §6a](SPEC_0033_DEVELOPMENT_PROCESS.md#6a-two-tier-verification-cadence)
  — owning development-process rules.
