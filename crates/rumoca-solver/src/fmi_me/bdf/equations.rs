//! Only trial evaluations cross the numerical method boundary.

use crate::fmi_me::finite::FiniteValues;
use crate::fmi_me::{MeDerivativeHandle, MeIntegrationError, MeNumericalFailure, MeWorkCounts};

use super::numerical;

#[derive(Clone, Copy, Debug, PartialEq)]
pub(super) enum Failure {
    Refused,
    Discard(f64),
    NonFinite,
    Singular,
    Convergence,
}

impl Failure {
    pub(super) fn error(self, stage: MeNumericalFailure) -> MeIntegrationError {
        match self {
            Self::Refused => MeIntegrationError::DerivativeRefused,
            Self::Discard(time) => MeIntegrationError::ComponentDiscard { time },
            Self::NonFinite => numerical(stage, "nonfinite BDF trial"),
            Self::Singular => numerical(
                MeNumericalFailure::LinearAlgebra,
                "singular BDF iteration matrix",
            ),
            Self::Convergence => numerical(stage, "BDF chord iteration did not converge"),
        }
    }
}

pub(super) type Trial<T> = Result<T, Failure>;

/// Implemented by the retained host capability or a manufactured test equation.
pub(super) trait Source {
    fn rhs(&self, time: f64, state: &[f64], out: &mut [f64]) -> Trial<()>;
    fn product(&self, time: f64, state: &[f64], seed: &[f64], out: &mut [f64]) -> Trial<()>;
}

fn checked(source: &MeDerivativeHandle, time: f64) -> Trial<()> {
    if source.has_failed() {
        Err(Failure::Refused)
    } else if source.take_discard() {
        Err(Failure::Discard(time))
    } else {
        Ok(())
    }
}

impl Source for MeDerivativeHandle {
    fn rhs(&self, time: f64, state: &[f64], out: &mut [f64]) -> Trial<()> {
        self.derivatives_into(time, state, out);
        checked(self, time)
    }

    fn product(&self, time: f64, state: &[f64], seed: &[f64], out: &mut [f64]) -> Trial<()> {
        self.solver_jacobian_action_into(time, state, seed, out);
        checked(self, time)
    }
}

pub(super) fn finite(values: &[f64]) -> Trial<()> {
    FiniteValues::new(values)
        .map(|_| ())
        .map_err(|_| Failure::NonFinite)
}

/// Counters describe real operations, including rejected trials, and never
/// supply solver budgets or decisions.
pub(super) struct Equations<'a, M> {
    source: &'a M,
    pub(super) counts: &'a mut MeWorkCounts,
}

impl<'a, M: Source> Equations<'a, M> {
    pub(super) fn new(source: &'a M, counts: &'a mut MeWorkCounts) -> Self {
        Self { source, counts }
    }

    pub(super) fn rhs(&mut self, time: f64, state: &[f64], out: &mut [f64]) -> Trial<()> {
        finite(state)?;
        self.counts.rhs_evaluations += 1;
        self.source.rhs(time, state, out)?;
        finite(out)
    }

    pub(super) fn product(
        &mut self,
        time: f64,
        state: &[f64],
        seed: &[f64],
        out: &mut [f64],
    ) -> Trial<()> {
        finite(state)?;
        self.counts.jacobian_products += 1;
        self.source.product(time, state, seed, out)?;
        finite(out)
    }
}
