//! The source system's structural analysis, built once per preparation.

use rumoca_ir_dae as dae;
use std::ops::ControlFlow;
use std::sync::OnceLock;

use super::{PreparedDae, ReductionSource, SourceRound, structural_analysis_capturing};
use crate::StructuralError;

/// The structural analysis (scalar incidence, matching, singularity, BLT) of
/// one source system. State selection decides an early loop-closure reduction
/// from its singularity verdict and then hands it to the reducer as its first
/// round, so the source system is analyzed once (SPEC_0053 §1).
pub struct SourceStructuralAnalysis<'source> {
    model: &'source dae::Dae,
    round: OnceLock<SourceRound>,
    reduction: OnceLock<Box<ReductionSource<'source>>>,
}

impl<'source> SourceStructuralAnalysis<'source> {
    /// Analyze `model` once on demand. A requested state can replace it
    /// before either the matching or the differentiation facts are needed.
    #[must_use]
    pub fn of(model: &'source dae::Dae) -> Self {
        Self {
            model,
            round: OnceLock::new(),
            reduction: OnceLock::new(),
        }
    }

    pub(super) fn from_round(model: &'source dae::Dae, round: SourceRound) -> Self {
        Self {
            round: OnceLock::from(round),
            ..Self::of(model)
        }
    }

    pub(super) fn round(&self) -> &SourceRound {
        self.round
            .get_or_init(|| structural_analysis_capturing(self.model, None, None))
    }

    pub(super) fn reduction(&self) -> &ReductionSource<'source> {
        self.reduction
            .get_or_init(|| Box::new(ReductionSource::new(self.model)))
    }

    pub(super) fn into_round(self) -> (SourceRound, Option<Box<ReductionSource<'source>>>) {
        let round = self
            .round
            .into_inner()
            .unwrap_or_else(|| structural_analysis_capturing(self.model, None, None));
        (round, self.reduction.into_inner())
    }

    /// The analyzed source system.
    #[must_use]
    pub const fn model(&self) -> &'source dae::Dae {
        self.model
    }

    /// Whether the source system is structurally singular.
    #[must_use]
    pub fn is_singular(&self) -> bool {
        matches!(self.round().0, Err(StructuralError::Singular { .. }))
    }
}

/// [`super::prepare_for_solve`] of the analyzed source, reusing its analysis
/// as the reducer's first round.
///
/// Each reducer it runs calls `before_pass_b` where its pass A has stalled on
/// a demoted model, before pass B: `Continue` runs pass B and everything after
/// it as [`super::prepare_for_solve`] does; `Break` ends that reducer with its
/// singularity instead, and so the whole preparation, since nothing between
/// the reducer and this function handles a singularity.
pub fn prepare_for_solve_from_source<'source>(
    source: SourceStructuralAnalysis<'source>,
    before_pass_b: &mut dyn FnMut() -> ControlFlow<()>,
) -> Result<PreparedDae<'source>, StructuralError> {
    super::lc_repair::prepare_with_dependence_repair(source, &mut (), before_pass_b)
}

/// [`prepare_for_solve_from_source`], with the steps it took. The reduction
/// runs as it does without the tally.
pub fn prepare_for_solve_from_source_tallied<'source>(
    source: SourceStructuralAnalysis<'source>,
    before_pass_b: &mut dyn FnMut() -> ControlFlow<()>,
) -> (
    Result<PreparedDae<'source>, StructuralError>,
    super::ReductionTally,
) {
    let mut tally = super::ReductionTally::default();
    let prepared =
        super::lc_repair::prepare_with_dependence_repair(source, &mut tally, before_pass_b);
    (prepared, tally)
}
