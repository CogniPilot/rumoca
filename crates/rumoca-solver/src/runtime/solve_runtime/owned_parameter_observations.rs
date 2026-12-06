//! Success receipts for parameter observations derived from a closed instance.
//! Caller-owned parameter slices continue to use exact bit keys.

use std::{cell::Cell, ops::Range};

use rumoca_ir_solve::{ParameterAssertionReuse, SolveModel};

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

impl OwnedParameterObservations {
    pub(crate) fn new(model: &SolveModel, closed: bool) -> Self {
        let plan = if closed {
            ParameterAssertionReuse::derive_for_owned_coordinates(model)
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
