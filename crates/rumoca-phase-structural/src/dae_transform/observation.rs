//! Observation-only seam for structural index reduction.
//!
//! Every borrowed type here names data the reducer already computed to make
//! its own decision; nothing is computed for observation's sake. `observe`
//! returns `()` and its argument only borrows, so an observer cannot feed
//! anything back into the reduction it is watching — that is a type-level
//! guarantee, not a promise. `()` is the production observer: its `observe`
//! body is empty, so [`crate::prepare_for_solve`] allocates and clones
//! nothing for this seam. `ReductionRecorder` is the one observer that does
//! real work, turning each borrowed event into an owned [`ReductionRecord`]
//! for [`crate::inspect_prepare_for_solve`], the sole crate-external surface.
//! Everything else in this module — the trait, the borrowed event types, the
//! recorder — stays private to [`super`]. A stalled intermediate may also
//! transfer into the recorder when the reducer would otherwise discard it.
//! Consumers receive only extracted data, never the reduction protocol.

use rumoca_core::Span;

use super::{DirectStateConstraint, HolonomicConstraint, ManifoldConstraint, StateDefinition};
use crate::StructuralError;
use rumoca_ir_dae as dae;

/// Which fixed-point lane a reduction event belongs to.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum Lane {
    Direct,
    Holonomic,
}

/// Which proof boundary produced one candidate list.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum CandidateGroup {
    DirectAdmissible,
    DirectConditional,
    Holonomic,
}

/// A borrowed identity for one attempted direct-state candidate.
#[derive(Clone, Copy)]
pub(super) struct DirectIdentity {
    pub(super) state_ordinal: u32,
    pub(super) definition: StateDefinition,
    pub(super) provenance_span: Span,
}

impl From<&DirectStateConstraint> for DirectIdentity {
    fn from(candidate: &DirectStateConstraint) -> Self {
        Self {
            state_ordinal: candidate.state,
            definition: candidate.rhs,
            provenance_span: candidate.owner.span(),
        }
    }
}

/// A borrowed identity for one attempted holonomic candidate.
#[derive(Clone, Copy)]
pub(super) struct HolonomicIdentity<'a> {
    pub(super) owner_ordinal: usize,
    pub(super) body_ordinal: Option<usize>,
    pub(super) component_scalar: Option<usize>,
    pub(super) residual_ordinal: u32,
    pub(super) owner_span: Span,
    pub(super) anchored_state_ordinals: &'a [u32],
}

impl<'a> From<&'a HolonomicConstraint> for HolonomicIdentity<'a> {
    fn from(candidate: &'a HolonomicConstraint) -> Self {
        Self {
            owner_ordinal: candidate.owner_ordinal,
            body_ordinal: candidate.body_ordinal,
            component_scalar: candidate
                .proof
                .component
                .as_ref()
                .map(|component| component.scalar),
            residual_ordinal: candidate.residual,
            owner_span: candidate.owner.span(),
            anchored_state_ordinals: &candidate.proof.anchored_states,
        }
    }
}

/// Which lane-specific identity one event names. Candidate counts alone
/// cannot distinguish discovery from selection, so every attempted candidate
/// carries its own identity rather than a shared ordinal space.
#[derive(Clone, Copy)]
pub(super) enum Identity<'a> {
    Direct(DirectIdentity),
    Holonomic(HolonomicIdentity<'a>),
}

/// What one attempted candidate's rebuilt-and-resorted system proved.
///
/// An improving attempt is not proof that it was chosen — `Reduced`/`Held`
/// candidates that lose to another candidate in the same pass never become a
/// [`ReductionEvent::Selected`]. Reconstruction errors are recorded here,
/// immediately before the existing `?` propagates them out of the pass.
#[derive(Clone, Copy)]
pub(super) enum AttemptOutcome<'a> {
    /// The rebuilt system matched completely; nothing residual is left.
    Sorted,
    /// The rebuilt system is still singular, with a strictly smaller residue.
    Reduced { residue: usize },
    /// The rebuilt system is still singular, with an unchanged residue. The
    /// direct lane may keep it as a fallback; the holonomic lane refuses it.
    Held { residue: usize },
    /// The rebuilt system's residue is larger; never accepted.
    Raised { residue: usize },
    /// A structural lower bound proves the residue cannot fall below `bound`,
    /// at least the current residue, so the candidate was not reconstructed
    /// while a reducing candidate was sought.
    CannotReduce { bound: usize },
    /// Reconstruction failed, or the rebuilt system failed to sort for a
    /// reason other than an ordinary singularity; never accepted.
    NonSingularFailure { error: &'a StructuralError },
    /// The rebuilt system no longer states an MLS 3.6 section 8.6 initial
    /// value the source system stated; never accepted.
    WouldDiscardInitial { variable: &'a str, span: Span },
    /// Demotion would invalidate a retained state-manifold projection row.
    WouldInvalidateManifold,
    /// Holonomic reconstruction produced no residual scalar containing a
    /// continuous unknown. Such an equation cannot participate in the
    /// structural replacement the certificate promises.
    WouldCreateVacuousResidual,
}

/// The final disposition [`crate::prepare_for_solve`] reached.
#[derive(Clone, Copy)]
pub(super) enum StoppedOutcome<'a> {
    Borrowed,
    Sorted,
    Failure { error: &'a StructuralError },
    Singular { error: &'a StructuralError },
    DiscardsInitial { variable: &'a str, span: Span },
}

/// One fact the reducer already computed, borrowed for the duration of one
/// `observe` call.
pub(super) enum ReductionEvent<'a> {
    /// One simultaneous demotion, with its joint matching proof.
    EqualStates {
        members: &'a [super::equal_states::Member],
        residue_before: usize,
        residue_after: usize,
    },
    /// One lane's residue and unmatched names as of round entry, read
    /// straight off the [`StructuralError::Singular`] that proved them — no
    /// new computation, no `matching`/`incidence` involvement.
    Round {
        lane: Lane,
        round: u32,
        error: &'a StructuralError,
    },
    /// How many candidates this pass discovered, before any is attempted.
    Candidates {
        lane: Lane,
        group: CandidateGroup,
        discovered: usize,
    },
    /// One attempted candidate and what its rebuilt system proved.
    Attempt {
        lane: Lane,
        identity: Identity<'a>,
        outcome: AttemptOutcome<'a>,
    },
    /// The candidate this pass actually chose, fired only after the
    /// `reduced.or(held)` / owner-order choice is final.
    Selected {
        lane: Lane,
        identity: Identity<'a>,
        residue_before: usize,
        residue_after: Option<usize>,
    },
    /// A stalled reduction over the demoted DAE was discarded before the
    /// reducer retried the pristine source DAE.
    RetriedPristine { lane: Lane },
    /// The one terminal event for a whole [`crate::prepare_for_solve`] call.
    Stopped { outcome: StoppedOutcome<'a> },
    /// One STRUCT-T02 alias class the quotient leaves unchanged, with the
    /// declaration ordinals of its members and the refusal that decided it.
    AliasClassUnchanged {
        /// Which application of the quotient left the class unchanged.
        scope: super::alias_quotient::QuotientScope,
        members: &'a [u32],
        reason: super::alias_quotient::AliasRefusal,
    },
}

/// The read-only seam production and diagnostic code share.
///
/// `observe` returns `()` and its argument is built entirely from data the
/// caller already had in hand, so an implementation cannot influence which
/// candidate is tried next, which is accepted, or what the reduction returns
/// — the trait admits no channel back into the reduction it watches.
pub(super) trait ReductionObserver {
    fn observe(&mut self, event: ReductionEvent<'_>);

    /// Whether this observer keeps what it is shown, so the reduction must
    /// show it events in their sequential order. `()` keeps nothing, and
    /// [`super::ReductionTally`] keeps only counts of the events the running
    /// thread shows it.
    fn records_events(&self) -> bool {
        true
    }

    /// Transfers a stalled intermediate only when reduction would discard it.
    /// The production observer drops these already-owned values unchanged.
    fn discard_stalled(
        &mut self,
        _model: dae::Dae,
        _manifold: Vec<ManifoldConstraint>,
        _error: &StructuralError,
    ) {
    }
}

impl ReductionObserver for () {
    fn observe(&mut self, _event: ReductionEvent<'_>) {}

    fn records_events(&self) -> bool {
        false
    }
}

/// A coarse, presentation-only classification of one unmatched unknown name.
///
/// Classified from the already-rendered [`StructuralError::Singular`] string
/// at recording time, never from IR: matching, incidence, and production
/// diagnostics never see this enum. The three forms mirror exactly the four
/// render arms of `unknown_label` in `lib.rs` — `der(name)` is a state
/// derivative, `y[i]` and `<unmatched f_x[i]>` are solver/unmatched
/// fallbacks classified as `Other`, and every other rendered name is a bare
/// scalar name, which for an unmatched unknown is always algebraic.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum UnmatchedKind {
    Derivative,
    Algebraic,
    Other,
}

fn classify_unmatched_kind(name: &str) -> UnmatchedKind {
    if name.starts_with("der(") {
        UnmatchedKind::Derivative
    } else if name.starts_with("y[") || name.starts_with("<unmatched") {
        UnmatchedKind::Other
    } else {
        UnmatchedKind::Algebraic
    }
}

/// One unmatched unknown's rendered name and presentation-only kind.
#[derive(Clone, Debug)]
pub struct UnmatchedName {
    pub name: String,
    pub kind: UnmatchedKind,
}

/// Which fixed-point lane an owned [`ReductionRecord`] reports.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ReductionLane {
    Direct,
    Holonomic,
}

/// Which proof boundary produced a recorded candidate list.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ReductionCandidateGroup {
    DirectAdmissible,
    DirectConditional,
    Holonomic,
}

impl From<CandidateGroup> for ReductionCandidateGroup {
    fn from(group: CandidateGroup) -> Self {
        match group {
            CandidateGroup::DirectAdmissible => Self::DirectAdmissible,
            CandidateGroup::DirectConditional => Self::DirectConditional,
            CandidateGroup::Holonomic => Self::Holonomic,
        }
    }
}

impl From<Lane> for ReductionLane {
    fn from(lane: Lane) -> Self {
        match lane {
            Lane::Direct => Self::Direct,
            Lane::Holonomic => Self::Holonomic,
        }
    }
}

/// The owned twin of `Identity`: one attempted candidate's lane-specific
/// identity, with every borrow resolved to an owned value.
#[derive(Clone, Debug)]
pub enum ReductionIdentity {
    Direct {
        state_ordinal: u32,
        rhs_ordinal: u32,
        provenance_span: Span,
    },
    DerivativeDefinition {
        state_ordinal: u32,
        rhs_ordinal: u32,
        provenance_span: Span,
    },
    AuxiliaryState {
        state_ordinal: u32,
        variable_ordinal: u32,
        provenance_span: Span,
    },
    Holonomic {
        owner_ordinal: usize,
        body_ordinal: Option<usize>,
        component_scalar: Option<usize>,
        residual_ordinal: u32,
        owner_span: Span,
        anchored_state_ordinals: Vec<u32>,
    },
}

impl From<Identity<'_>> for ReductionIdentity {
    fn from(identity: Identity<'_>) -> Self {
        match identity {
            Identity::Direct(DirectIdentity {
                state_ordinal,
                definition: StateDefinition::DerivativeExpression(rhs_ordinal),
                provenance_span,
            }) => Self::DerivativeDefinition {
                state_ordinal,
                rhs_ordinal,
                provenance_span,
            },
            Identity::Direct(DirectIdentity {
                state_ordinal,
                definition: StateDefinition::Expression(rhs_ordinal),
                provenance_span,
            }) => Self::Direct {
                state_ordinal,
                rhs_ordinal,
                provenance_span,
            },
            Identity::Direct(DirectIdentity {
                state_ordinal,
                definition: StateDefinition::Auxiliary(variable_ordinal),
                provenance_span,
            }) => Self::AuxiliaryState {
                state_ordinal,
                variable_ordinal,
                provenance_span,
            },
            Identity::Holonomic(HolonomicIdentity {
                owner_ordinal,
                body_ordinal,
                component_scalar,
                residual_ordinal,
                owner_span,
                anchored_state_ordinals,
            }) => Self::Holonomic {
                owner_ordinal,
                body_ordinal,
                component_scalar,
                residual_ordinal,
                owner_span,
                anchored_state_ordinals: anchored_state_ordinals.to_vec(),
            },
        }
    }
}

/// The owned twin of `AttemptOutcome`.
#[derive(Clone, Debug)]
pub enum ReductionOutcome {
    Sorted,
    Reduced { residue: usize },
    Held { residue: usize },
    Raised { residue: usize },
    CannotReduce { bound: usize },
    NonSingularFailure { error: StructuralError },
    WouldDiscardInitial { variable: String, span: Span },
    WouldInvalidateManifold,
    WouldCreateVacuousResidual,
}

impl From<AttemptOutcome<'_>> for ReductionOutcome {
    fn from(outcome: AttemptOutcome<'_>) -> Self {
        match outcome {
            AttemptOutcome::Sorted => Self::Sorted,
            AttemptOutcome::Reduced { residue } => Self::Reduced { residue },
            AttemptOutcome::Held { residue } => Self::Held { residue },
            AttemptOutcome::Raised { residue } => Self::Raised { residue },
            AttemptOutcome::CannotReduce { bound } => Self::CannotReduce { bound },
            AttemptOutcome::NonSingularFailure { error } => Self::NonSingularFailure {
                error: error.clone(),
            },
            AttemptOutcome::WouldDiscardInitial { variable, span } => Self::WouldDiscardInitial {
                variable: variable.to_string(),
                span,
            },
            AttemptOutcome::WouldInvalidateManifold => Self::WouldInvalidateManifold,
            AttemptOutcome::WouldCreateVacuousResidual => Self::WouldCreateVacuousResidual,
        }
    }
}

/// The owned twin of `StoppedOutcome`.
#[derive(Clone, Debug)]
pub enum ReductionStop {
    Borrowed,
    Sorted,
    Failure { error: StructuralError },
    Singular { residue: usize },
    DiscardsInitial { variable: String, span: Span },
}

impl From<StoppedOutcome<'_>> for ReductionStop {
    fn from(outcome: StoppedOutcome<'_>) -> Self {
        match outcome {
            StoppedOutcome::Borrowed => Self::Borrowed,
            StoppedOutcome::Sorted => Self::Sorted,
            StoppedOutcome::Failure { error } => Self::Failure {
                error: error.clone(),
            },
            StoppedOutcome::Singular { error } => Self::Singular {
                residue: super::unmatched_residue(error)
                    .expect("Stopped::Singular only fires for a Singular structural error"),
            },
            StoppedOutcome::DiscardsInitial { variable, span } => Self::DiscardsInitial {
                variable: variable.to_string(),
                span,
            },
        }
    }
}

/// One recorded fact from a traced [`crate::inspect_prepare_for_solve`] or
/// [`crate::inspect_quotient_aliases`] call, the owned twin of
/// `ReductionEvent`.
#[derive(Clone, Debug)]
pub enum ReductionRecord {
    /// Exact state equalities selected in one checked reconstruction.
    EqualStates {
        members: Vec<ReductionIdentity>,
        residue_before: usize,
        residue_after: usize,
    },
    Round {
        lane: ReductionLane,
        round: u32,
        residue: usize,
        unmatched_equations: Vec<String>,
        unmatched_unknowns: Vec<UnmatchedName>,
    },
    Candidates {
        lane: ReductionLane,
        group: ReductionCandidateGroup,
        discovered: usize,
    },
    Attempt {
        lane: ReductionLane,
        identity: ReductionIdentity,
        outcome: ReductionOutcome,
    },
    Selected {
        lane: ReductionLane,
        identity: ReductionIdentity,
        residue_before: usize,
        residue_after: Option<usize>,
    },
    RetriedPristine {
        lane: ReductionLane,
    },
    Stopped {
        outcome: ReductionStop,
    },
    /// One STRUCT-T02 alias class left unchanged: member declaration
    /// ordinals and the reason.
    AliasClassUnchanged {
        scope: super::alias_quotient::QuotientScope,
        members: Vec<u32>,
        reason: super::alias_quotient::AliasRefusal,
    },
}

/// The owned report [`crate::inspect_prepare_for_solve`] and
/// [`crate::inspect_quotient_aliases`] return: every event the traced call
/// actually observed, in the order it observed them.
#[derive(Debug, Default)]
pub struct ReductionReport {
    pub records: Vec<ReductionRecord>,
    /// Closest stalled intermediate, retained only when preparation fails.
    pub stalled: Option<ReductionSnapshot>,
}

/// A discarded, still-singular DAE and its exact structural failure.
///
/// This is diagnostic evidence, never a `PreparedDae`. The manifold ordinals
/// belong only to this immutable DAE. Ownership moves at the discard point;
/// inspection does not clone an IR or reconstruct a candidate a second time.
#[derive(Debug)]
pub struct ReductionSnapshot {
    model: dae::Dae,
    manifold: Vec<ManifoldConstraint>,
    error: StructuralError,
    observed_records: usize,
}

impl ReductionSnapshot {
    pub fn as_dae(&self) -> &dae::Dae {
        &self.model
    }

    pub fn error(&self) -> &StructuralError {
        &self.error
    }

    /// Presentation ordinals in this snapshot's expression arena.
    pub fn manifold_expression_ordinals(&self) -> impl Iterator<Item = u32> + '_ {
        self.manifold.iter().map(|entry| entry.expression)
    }

    /// Number of report records observed when this intermediate was discarded.
    pub fn observed_records(&self) -> usize {
        self.observed_records
    }
}

/// The one `ReductionObserver` outside `()` used in this crate: it clones
/// and classifies each borrowed event into an owned [`ReductionRecord`],
/// which is exactly the work `()` skips on every other call.
#[derive(Default)]
pub(super) struct ReductionRecorder {
    records: Vec<ReductionRecord>,
    stalled: Option<ReductionSnapshot>,
}

impl ReductionRecorder {
    pub(super) fn finish(self, failed: bool) -> ReductionReport {
        ReductionReport {
            records: self.records,
            stalled: self.stalled.filter(|_| failed),
        }
    }
}

impl ReductionObserver for ReductionRecorder {
    fn discard_stalled(
        &mut self,
        model: dae::Dae,
        manifold: Vec<ManifoldConstraint>,
        error: &StructuralError,
    ) {
        let Some(residue) = super::unmatched_residue(error) else {
            return;
        };
        if self.stalled.as_ref().is_some_and(|prior| {
            super::unmatched_residue(&prior.error).is_some_and(|prior| prior <= residue)
        }) {
            return;
        }
        self.stalled = Some(ReductionSnapshot {
            model,
            manifold,
            error: error.clone(),
            observed_records: self.records.len(),
        });
    }

    fn observe(&mut self, event: ReductionEvent<'_>) {
        let record = match event {
            ReductionEvent::EqualStates {
                members,
                residue_before,
                residue_after,
            } => ReductionRecord::EqualStates {
                members: members
                    .iter()
                    .map(|c| Identity::Direct((&c.definition).into()).into())
                    .collect(),
                residue_before,
                residue_after,
            },
            ReductionEvent::Round { lane, round, error } => {
                let StructuralError::Singular {
                    unmatched_equations,
                    unmatched_unknowns,
                    ..
                } = error
                else {
                    unreachable!("Round events only fire for a Singular structural error")
                };
                ReductionRecord::Round {
                    lane: lane.into(),
                    round,
                    residue: super::unmatched_residue(error)
                        .expect("Round events only fire for a Singular structural error"),
                    unmatched_equations: unmatched_equations.clone(),
                    unmatched_unknowns: unmatched_unknowns
                        .iter()
                        .map(|name| UnmatchedName {
                            kind: classify_unmatched_kind(name),
                            name: name.clone(),
                        })
                        .collect(),
                }
            }
            ReductionEvent::Candidates {
                lane,
                group,
                discovered,
            } => ReductionRecord::Candidates {
                lane: lane.into(),
                group: group.into(),
                discovered,
            },
            ReductionEvent::Attempt {
                lane,
                identity,
                outcome,
            } => ReductionRecord::Attempt {
                lane: lane.into(),
                identity: identity.into(),
                outcome: outcome.into(),
            },
            ReductionEvent::Selected {
                lane,
                identity,
                residue_before,
                residue_after,
            } => ReductionRecord::Selected {
                lane: lane.into(),
                identity: identity.into(),
                residue_before,
                residue_after,
            },
            ReductionEvent::RetriedPristine { lane } => {
                ReductionRecord::RetriedPristine { lane: lane.into() }
            }
            ReductionEvent::Stopped { outcome } => ReductionRecord::Stopped {
                outcome: outcome.into(),
            },
            ReductionEvent::AliasClassUnchanged {
                scope,
                members,
                reason,
            } => ReductionRecord::AliasClassUnchanged {
                scope,
                members: members.to_vec(),
                reason,
            },
        };
        self.records.push(record);
    }
}
