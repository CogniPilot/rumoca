//! Success receipts for parameter observations derived from a closed instance.
//! Caller-owned parameter slices continue to use exact bit keys.

use std::{cell::Cell, ops::Range};

use rumoca_ir_solve::{ParameterAssertionReuse, ScalarSlot, SolveModel};

use super::RuntimeSolveError;

/// The parameter revision of an immutable observation from the same instance.
/// The instance brand is checked separately at the observation boundary.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct ParameterObservationStamp(u64);

pub(crate) struct OwnedParameterObservations {
    plan: ParameterAssertionReuse,
    passed: Box<[Cell<bool>]>,
    stamp: Option<ParameterObservationStamp>,
}

/// A receipt view obtained only when an owned observation's revision matches.
#[derive(Clone, Copy)]
pub(super) struct OwnedParameterChecks<'a> {
    plan: &'a ParameterAssertionReuse,
    passed: &'a [Cell<bool>],
}

/// A witness for publications to the closed component's own P buffer during
/// initialization. Trial coordinates use the ordinary scalar view.
pub(crate) struct BindingCommitWatch<'a> {
    plan: &'a ParameterAssertionReuse,
    changed: Cell<bool>,
}

impl OwnedParameterObservations {
    pub(crate) fn new(model: &SolveModel, closed: bool) -> Self {
        let plan = if closed {
            ParameterAssertionReuse::derive_for_observed_binding_commits(model)
        } else {
            ParameterAssertionReuse::default()
        };
        let programs = model.problem.events.action_conditions.programs().len();
        let tracks = (0..programs).any(|program| plan.can_track_external_writes(program));
        Self {
            plan,
            passed: vec![Cell::new(false); if tracks { programs } else { 0 }].into_boxed_slice(),
            stamp: tracks.then_some(ParameterObservationStamp(0)),
        }
    }

    pub(crate) fn stamp(&self) -> Option<ParameterObservationStamp> {
        self.stamp
    }

    pub(crate) fn watch_binding_commits(&self) -> BindingCommitWatch<'_> {
        BindingCommitWatch {
            plan: &self.plan,
            changed: Cell::new(false),
        }
    }

    pub(crate) fn invalidate(&mut self) {
        self.stamp = self
            .stamp
            .and_then(|stamp| stamp.0.checked_add(1).map(ParameterObservationStamp));
        self.passed.fill(Cell::new(false));
    }

    pub(crate) fn invalidate_writes(&mut self, writes: impl IntoIterator<Item = Range<usize>>) {
        if self.stamp.is_some()
            && writes
                .into_iter()
                .any(|write| self.plan.tracked_external_write_overlaps(write))
        {
            self.invalidate();
        }
    }

    pub(super) fn checks(
        &self,
        observed: Option<ParameterObservationStamp>,
    ) -> Option<OwnedParameterChecks<'_>> {
        let observed = observed?;
        (self.stamp == Some(observed)).then_some(OwnedParameterChecks {
            plan: &self.plan,
            passed: &self.passed,
        })
    }

    #[cfg(test)]
    pub(crate) fn test_passed(
        &self,
        stamp: Option<ParameterObservationStamp>,
        program: usize,
    ) -> Option<bool> {
        self.checks(stamp)?.passed(program)
    }

    #[cfg(test)]
    pub(crate) fn test_root_outputs(
        &self,
        stamp: Option<ParameterObservationStamp>,
        program: usize,
    ) -> Option<&[f64]> {
        let checks = self.checks(stamp)?;
        checks.root_outputs(program)
    }
}

impl BindingCommitWatch<'_> {
    pub(crate) fn tracked_values_changed(&self) -> bool {
        self.changed.get()
    }

    pub(super) fn observe_parameter_commit(&self, index: usize) {
        if self.plan.observes_binding_commit(index) {
            self.changed.set(true);
        }
    }

    pub(super) fn publish(
        &self,
        targets: &[ScalarSlot],
        values: &[f64],
        y: &mut [f64],
        p: &mut [f64],
    ) -> Result<bool, RuntimeSolveError> {
        let mut changed = false;
        for (&target, &value) in targets.iter().zip(values) {
            if !rumoca_eval_solve::apply_scalar_slot_value_exact(target, value, y, p)? {
                continue;
            }
            changed = true;
            if let ScalarSlot::P { index, .. } = target {
                self.observe_parameter_commit(index);
            }
        }
        Ok(changed)
    }
}

impl<'a> OwnedParameterChecks<'a> {
    pub(super) fn root_outputs(&self, program: usize) -> Option<&'a [f64]> {
        let (action, values) = self.plan.successful_root_projection(program)?;
        (self.passed(action) == Some(true)).then_some(values)
    }

    pub(super) fn passed(&self, program: usize) -> Option<bool> {
        self.plan
            .can_track_external_writes(program)
            .then(|| self.passed[program].get())
    }

    pub(super) fn record(&self, program: usize, selected: &[(usize, usize)], values: &[f64]) {
        if self
            .plan
            .records_complete_action_success(program, selected, values)
        {
            self.passed[program].set(true);
        }
    }
}
