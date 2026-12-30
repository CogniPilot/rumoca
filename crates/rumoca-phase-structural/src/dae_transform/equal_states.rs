//! Direct demotion of states the exact equality layer relates to retained states.

use rumoca_core::StateSelect;
use rumoca_ir_dae as dae;

use super::demotion_screen::DemotionScreen;
use super::equalities::EqualityAnchor;
use super::observation::{ReductionEvent, ReductionObserver};
use super::{
    DirectStateConstraint, SourceRound, SourceStructuralAnalysis, constraints,
    discarded_stated_initial_value, inert_states, reconstruction, stated_initial_variables,
    structural_analysis_capturing, unmatched_residue,
};

/// An exact, whole-state equality proved on this round's source.
#[derive(Clone, Copy)]
pub(super) struct Member {
    pub(super) definition: DirectStateConstraint,
    pub(super) anchor: u32,
}

/// The signed definitions in this batch all end at retained state coordinates.
/// No substitution can invalidate the derivative proof of another member.
pub(super) struct EqualStates {
    definitions: Vec<Member>,
    width: usize,
    stated: Vec<u32>,
}

impl EqualStates {
    pub(super) fn definitions(&self) -> &[Member] {
        &self.definitions
    }

    fn discover(
        view: dae::DaeView<'_>,
        facts: &constraints::DifferentiationFacts,
        screen: &DemotionScreen<'_>,
        before: usize,
    ) -> Option<Self> {
        let stated = stated_initial_variables(view);
        let foreign = inert_states::derivatives_read_outside_continuous_owners(view);
        let mut width = 0usize;
        let mut definitions = Vec::new();
        for definition in constraints::redundant_state_constraints(view, facts) {
            let state = definition.state;
            let Some((EqualityAnchor::State(anchor), _)) = facts.equalities.value_anchor_of(state)
            else {
                continue;
            };
            if stated.contains(&state) || foreign.contains(&state) {
                continue;
            }
            let variable = view.variable(view.variable_id(state as usize)?)?;
            let size = variable.scalar_count();
            let kept = view.variable(view.variable_id(anchor as usize)?)?;
            if variable.state_select() == StateSelect::Prefer
                || size == 0
                || variable.value_type() != kept.value_type()
            {
                continue;
            }
            // A state of width w replaces w derivative columns by value
            // columns. Skip it when even the optimistic matching cannot
            // gain w pairs. The joint matching below is the proof.
            let Some(best) = before.checked_sub(size.checked_mul(2)?) else {
                continue;
            };
            if screen.residue_bound(view, facts, &definition) != Some(best) {
                continue;
            }
            width = width.checked_add(size)?;
            definitions.push(Member { definition, anchor });
        }
        (definitions.len() > 1).then_some(Self {
            definitions,
            width,
            stated,
        })
    }
}

/// Each eliminated derivative column becomes a copy of an existing column
/// up to sign. Merging columns cannot increase the matching. Each newly
/// available value column can then add at most one matched pair. Require
/// this full gain on the checked reconstruction, with every stated initial
/// value preserved. Otherwise the ordinary reducer keeps its pristine input.
pub(super) fn reduce(
    analysis: &SourceStructuralAnalysis<'_>,
    observer: &mut impl ReductionObserver,
) -> Option<(dae::Dae, SourceRound)> {
    let first = analysis.round();
    let before = unmatched_residue(first.0.as_ref().err()?)?;
    if before < 4 {
        return None;
    }
    let incidence = first.1.as_ref()?;
    let source = analysis.reduction();
    let screen = DemotionScreen::new(incidence, &source.demotion_rows);
    let batch =
        source.inspect(|view, facts| EqualStates::discover(view, facts, &screen, before))?;
    let expected = before.checked_sub(batch.width.checked_mul(2)?)?;
    let reduced = reconstruction::rebuild_equal_states(source, &batch).ok()?;
    let round = structural_analysis_capturing(&reduced, None, None);
    let after = match &round.0 {
        Ok(_) => 0,
        Err(error) => unmatched_residue(error)?,
    };
    if expected != after {
        return None;
    }
    let discarded = source
        .model()
        .inspect(|source| {
            reduced.inspect(|target| discarded_stated_initial_value(source, target, &batch.stated))
        })
        .ok()?;
    if discarded.is_some() {
        return None;
    }
    observer.observe(ReductionEvent::EqualStates {
        members: batch.definitions(),
        residue_before: before,
        residue_after: after,
    });
    Some((reduced, round))
}
