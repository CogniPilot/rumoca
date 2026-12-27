//! Source-bound preparation and resolved inputs for the existing complete native schedule.

use super::RetainedAssertionRoot;
use crate::{NativeRefreshAssignmentSchedule, NativeScheduleRefusal};
use std::sync::Arc;

#[derive(Debug, PartialEq, Eq, thiserror::Error)]
pub enum RetainedNativeScheduleError {
    #[error("canonical start-time resolution must precede native execution binding")]
    UnresolvedStartTime,
    #[error("the retained root has no issued native schedule")]
    NotIssued,
    #[error("{0}")]
    Refused(#[source] NativeScheduleRefusal),
    #[error("native preparation belongs to another root, metadata or schedule owner")]
    ForeignPreparation,
}

/// Preparation-only source inputs. This grants no native execution authority.
pub struct RetainedNativePreparation {
    root: RetainedAssertionRoot,
    continuous: Option<Arc<NativeRefreshAssignmentSchedule>>,
}

/// Exact resolved inputs, without a detached schedule or layout constructor.
pub struct RetainedNativeSchedule {
    inputs: RetainedNativePreparation,
}

impl RetainedAssertionRoot {
    pub fn native_preparation(
        &self,
    ) -> Result<RetainedNativePreparation, RetainedNativeScheduleError> {
        self.issued_native_schedule()?;
        Ok(RetainedNativePreparation {
            root: self.clone(),
            continuous: None,
        })
    }

    /// The retained FMI host owns the integrator and supplies a trial state
    /// at every call. This never issues a stateless schedule for an ODE.
    pub fn fmi_native_preparation(
        &self,
    ) -> Result<RetainedNativePreparation, RetainedNativeScheduleError> {
        if self.model.problem.solve_layout.state_scalar_count() == 0 {
            return self.native_preparation();
        }
        let schedule = NativeRefreshAssignmentSchedule::for_fmi_states(self)
            .map_err(RetainedNativeScheduleError::Refused)?;
        Ok(RetainedNativePreparation {
            root: self.clone(),
            continuous: Some(Arc::new(schedule)),
        })
    }

    pub fn native_schedule(&self) -> Result<RetainedNativeSchedule, RetainedNativeScheduleError> {
        if self.resolved_start_time.is_none() {
            return Err(RetainedNativeScheduleError::UnresolvedStartTime);
        }
        self.native_preparation()?.bind_resolved(self.clone())
    }

    fn issued_native_schedule(
        &self,
    ) -> Result<&NativeRefreshAssignmentSchedule, RetainedNativeScheduleError> {
        let owners = &self.model.problem.continuous.refresh_owners;
        let schedule = owners.native_assignment_schedule().ok_or_else(|| {
            owners
                .native_assignment_refusal()
                .map_or(RetainedNativeScheduleError::NotIssued, |refusal| {
                    RetainedNativeScheduleError::Refused(refusal.clone())
                })
        })?;
        if !schedule.matches_call_table(&self.model.pure_calls) {
            return Err(RetainedNativeScheduleError::ForeignPreparation);
        }
        Ok(schedule)
    }
}

impl RetainedNativePreparation {
    pub fn root(&self) -> &RetainedAssertionRoot {
        &self.root
    }

    pub fn schedule(&self) -> &NativeRefreshAssignmentSchedule {
        if let Some(continuous) = &self.continuous {
            return continuous;
        }
        self.root
            .issued_native_schedule()
            .expect("preparation selected this immutable root's issued schedule")
    }

    /// Activate only against the actual instance's resolved issuing owner.
    pub fn bind_resolved(
        &self,
        root: RetainedAssertionRoot,
    ) -> Result<RetainedNativeSchedule, RetainedNativeScheduleError> {
        if root.resolved_start_time.is_none() {
            return Err(RetainedNativeScheduleError::UnresolvedStartTime);
        }
        if !self.root.shares_root_owner(&root)
            || !std::ptr::eq(self.root.metadata(), root.metadata())
        {
            return Err(RetainedNativeScheduleError::ForeignPreparation);
        }
        // The immutable model owns the stateless schedule. For continuous
        // execution retain the exact preparation-issued allocation as well.
        Ok(RetainedNativeSchedule {
            inputs: RetainedNativePreparation {
                root,
                continuous: self.continuous.clone(),
            },
        })
    }
}

impl RetainedNativeSchedule {
    pub fn root(&self) -> &RetainedAssertionRoot {
        self.inputs.root()
    }

    pub fn schedule(&self) -> &NativeRefreshAssignmentSchedule {
        self.inputs.schedule()
    }
}
