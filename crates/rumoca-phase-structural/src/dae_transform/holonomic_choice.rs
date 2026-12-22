//! The choice one holonomic pass makes among its candidates, in order: the
//! first that sorts the system wins outright, else the first that reduces the
//! residue, else the first that holds it; the first blocked one is reported.
//!
//! A candidate whose residue bound is not below the residue can neither sort
//! nor reduce, and it cannot be blocked either: a holonomic rebuild demotes
//! nothing, an algebraic declared `fixed = true` is never lifted
//! (`causal_definition`), and the algebraic it does promote is reserved as a
//! state from its own declaration, whose start and `fixed` attributes are
//! copied whatever the role. So every stated initial value survives. Such a
//! candidate can only become the held fallback, so it is deferred and rebuilt
//! only when no candidate reduced and no earlier one holds.

use super::demotion_screen::DemotionScreen;
use super::*;

/// The candidates one holonomic pass has seen and the choice they make.
#[derive(Default)]
pub(super) struct HolonomicChoice {
    reduced: Option<(HolonomicConstraint, usize, HolonomicStep)>,
    /// The first holding candidate in order, with its position.
    held: Option<(usize, HolonomicConstraint, usize, HolonomicStep)>,
    blocked: Option<DiscardedInitialValue>,
    /// Candidates the residue bound deferred, in order.
    deferred: Vec<(usize, HolonomicConstraint)>,
}

impl HolonomicChoice {
    pub(super) const fn reduced(&self) -> bool {
        self.reduced.is_some()
    }

    /// Defer `constraint`, at position `index`, when its residue bound proves
    /// it cannot reduce `residue`; otherwise hand it back to be attempted.
    pub(super) fn defer_if_bounded(
        &mut self,
        (source, screen): (&ReductionSource<'_>, Option<&DemotionScreen<'_>>),
        (index, constraint): (usize, HolonomicConstraint),
        residue: usize,
        observer: &mut impl ReductionObserver,
    ) -> Option<HolonomicConstraint> {
        let bound = screen.and_then(|screen| {
            source.inspect(|view, facts| screen.holonomic_residue_bound(view, facts, &constraint))
        });
        match bound {
            Some(bound) if bound >= residue => {
                observer.observe(ReductionEvent::Attempt {
                    lane: Lane::Holonomic,
                    identity: Identity::Holonomic(HolonomicIdentity::from(&constraint)),
                    outcome: AttemptOutcome::CannotReduce { bound },
                });
                self.deferred.push((index, constraint));
                None
            }
            _ => Some(constraint),
        }
    }

    /// Record the attempt of the candidate at `index`. A sorting candidate
    /// ends the pass, which this returns.
    pub(super) fn record(
        &mut self,
        index: usize,
        residue: usize,
        attempt: HolonomicAttempt,
    ) -> Option<HolonomicPass> {
        match attempt {
            HolonomicAttempt::Sorted {
                dae,
                manifold,
                structural,
            } => {
                return Some(HolonomicPass {
                    step: Some(HolonomicStep::Sorted {
                        dae: *dae,
                        manifold,
                        structural,
                    }),
                    held: None,
                    blocked: None,
                });
            }
            HolonomicAttempt::Accepted {
                constraint,
                residue: next,
                step,
            } if next < residue => {
                self.reduced.get_or_insert((constraint, next, *step));
            }
            HolonomicAttempt::Accepted {
                constraint,
                residue: next,
                step,
            } => {
                if self.held.as_ref().is_none_or(|(first, ..)| index < *first) {
                    self.held = Some((index, constraint, next, *step));
                }
            }
            HolonomicAttempt::Blocked(discarded) => {
                self.blocked.get_or_insert(discarded);
            }
            HolonomicAttempt::Rejected => {}
        }
        None
    }

    /// Finish the pass: with no reduction, rebuild the deferred candidates in
    /// order until one holds or the first holding candidate is reached, then
    /// select the reduced candidate or report the held and blocked ones.
    pub(super) fn finish(
        mut self,
        source: &ReductionSource<'_>,
        (residue, prior_manifold, stated, base): (
            usize,
            &[ManifoldConstraint],
            &[u32],
            Option<&crate::incidence::ReusableIncidence>,
        ),
        differentiated_owners: &mut BTreeSet<HolonomicOwnerKey>,
        observer: &mut impl ReductionObserver,
    ) -> Result<HolonomicPass, StructuralError> {
        let deferred = std::mem::take(&mut self.deferred);
        let mut skipped = Vec::new();
        for (index, constraint) in deferred {
            if self.reduced.is_some()
                || self.held.as_ref().is_some_and(|(first, ..)| *first < index)
            {
                skipped.push(constraint);
                continue;
            }
            let attempt = attempt_holonomic_candidate(
                source,
                residue,
                prior_manifold,
                stated,
                constraint,
                base,
                observer,
            )?;
            debug_assert!(
                cannot_reduce_or_block(&attempt, residue),
                "a holonomic candidate the residue bound defers cannot reduce or be blocked"
            );
            if let Some(sorted) = self.record(index, residue, attempt) {
                return Ok(sorted);
            }
        }
        #[cfg(debug_assertions)]
        for constraint in skipped {
            let attempt = attempt_holonomic_candidate(
                source,
                residue,
                prior_manifold,
                stated,
                constraint,
                base,
                &mut (),
            )?;
            assert!(
                cannot_reduce_or_block(&attempt, residue),
                "a holonomic candidate the residue bound defers cannot reduce or be blocked"
            );
        }
        #[cfg(not(debug_assertions))]
        drop(skipped);
        Ok(match self.reduced {
            Some((constraint, residue_after, step)) => {
                differentiated_owners.insert(constraint.owner_key());
                observer.observe(ReductionEvent::Selected {
                    lane: Lane::Holonomic,
                    identity: Identity::Holonomic(HolonomicIdentity::from(&constraint)),
                    residue_before: residue,
                    residue_after: Some(residue_after),
                });
                HolonomicPass {
                    step: Some(step),
                    held: None,
                    blocked: None,
                }
            }
            None => HolonomicPass {
                step: None,
                held: self
                    .held
                    .map(|(_, constraint, next, step)| (constraint, next, step)),
                blocked: self.blocked,
            },
        })
    }
}

/// Whether `attempt` is one a residue bound at least `residue` admits: it
/// neither sorts nor reduces, and no stated initial value is discarded.
fn cannot_reduce_or_block(attempt: &HolonomicAttempt, residue: usize) -> bool {
    match attempt {
        HolonomicAttempt::Sorted { .. } | HolonomicAttempt::Blocked(_) => false,
        HolonomicAttempt::Accepted { residue: next, .. } => *next >= residue,
        HolonomicAttempt::Rejected => true,
    }
}
