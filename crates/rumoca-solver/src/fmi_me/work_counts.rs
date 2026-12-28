//! The work a numerical method did over one run, for measurement only.
//!
//! These are statistics, never method state (SPEC_0044 ME-INT-002), and nothing
//! reads them to decide a result. They reach the run's owner through a sink the
//! owner hands the backend's factory, so `MeIntegratorBackend` keeps exactly the
//! calls ME-INT-001 lists. A backend that keeps no statistics writes nothing, and
//! the run then reports none: `SimResult::work_counts` is `None`, never zeros.

use std::cell::Cell;
use std::rc::Rc;

use serde::{Deserialize, Serialize};

/// Totals over every accepted and rejected attempt of one run, summed across the
/// method's rebuilds at events.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Serialize, Deserialize)]
pub struct MeWorkCounts {
    /// Accepted steps.
    pub steps: u64,
    /// Accepted explicit Runge–Kutta steps within a composite method.
    #[serde(default)]
    pub explicit_steps: u64,
    /// Attempts rejected by the error test or by a failed nonlinear solve.
    pub rejected_steps: u64,
    /// Right-hand-side evaluations f(t, x) the method asked the host for.
    pub rhs_evaluations: u64,
    /// Jacobian-vector products J·v the method asked the host for.
    pub jacobian_products: u64,
    /// Factorizations of the iteration matrix.
    pub factorizations: u64,
    /// Newton iterations, summed over every nonlinear solve.
    pub newton_iterations: u64,
    /// Nonlinear solves that did not converge.
    pub newton_failures: u64,
}

impl MeWorkCounts {
    /// Field-by-field sum, saturating rather than wrapping.
    #[must_use]
    pub fn plus(self, other: Self) -> Self {
        Self {
            steps: self.steps.saturating_add(other.steps),
            explicit_steps: self.explicit_steps.saturating_add(other.explicit_steps),
            rejected_steps: self.rejected_steps.saturating_add(other.rejected_steps),
            rhs_evaluations: self.rhs_evaluations.saturating_add(other.rhs_evaluations),
            jacobian_products: self
                .jacobian_products
                .saturating_add(other.jacobian_products),
            factorizations: self.factorizations.saturating_add(other.factorizations),
            newton_iterations: self
                .newton_iterations
                .saturating_add(other.newton_iterations),
            newton_failures: self.newton_failures.saturating_add(other.newton_failures),
        }
    }
}

/// Where a backend writes its running totals; the factory's owner reads them
/// after the run. Clones share one slot. Empty until a backend writes.
#[derive(Debug, Clone, Default)]
pub struct MeWorkCountsSink(Rc<Cell<Option<MeWorkCounts>>>);

impl MeWorkCountsSink {
    #[must_use]
    pub fn new() -> Self {
        Self::default()
    }

    /// Replace the totals with `counts` (a backend publishes its running total).
    pub fn set(&self, counts: MeWorkCounts) {
        self.0.set(Some(counts));
    }

    /// The latest totals, or `None` if no backend wrote any.
    #[must_use]
    pub fn get(&self) -> Option<MeWorkCounts> {
        self.0.get()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn an_unwritten_sink_reports_none_and_clones_share_one_slot() {
        let sink = MeWorkCountsSink::new();
        assert_eq!(sink.get(), None);
        let writer = sink.clone();
        writer.set(MeWorkCounts {
            steps: 3,
            ..MeWorkCounts::default()
        });
        assert_eq!(sink.get().map(|counts| counts.steps), Some(3));
    }

    #[test]
    fn sums_saturate() {
        let near = MeWorkCounts {
            steps: u64::MAX - 1,
            ..MeWorkCounts::default()
        };
        let one = MeWorkCounts {
            steps: 2,
            rhs_evaluations: 5,
            ..MeWorkCounts::default()
        };
        assert_eq!(
            near.plus(one),
            MeWorkCounts {
                steps: u64::MAX,
                rhs_evaluations: 5,
                ..MeWorkCounts::default()
            }
        );
    }
}
