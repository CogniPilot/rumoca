//! Dormand–Prince as a phase of a single adaptive integrator. The outer
//! method retains the one derivative handle issued by the host.

use super::{
    MeAdvanceRequest, MeContinuousPoint, MeDerivativeHandle, MeIntegrationError,
    MeNumericalFailure, MeNumericalSetup, MeStepCandidate, MeWorkCounts, Rk45Integrator, switching,
};

const CHECK_INTERVAL: u8 = 8;
const PERSISTENCE: u8 = 3;

/// The slope and Jacobian norm used to admit the explicit formula at
/// the current point. Neither is retained as evidence for another start.
pub struct ExplicitSeed<'a> {
    rate: &'a [f64],
    jacobian_norm: f64,
}

impl<'a> ExplicitSeed<'a> {
    /// Check that the initial step has room to grow in nominal coordinates.
    #[must_use]
    pub fn new(rate: &'a [f64], step: f64, jacobian_norm: f64) -> Option<Self> {
        (switching::initial_margin([step, jacobian_norm])[0] > 0.0).then_some(Self {
            rate,
            jacobian_norm,
        })
    }
}

/// Owns the explicit stages and their continuous extension. No stage or
/// derivative handle crosses a restart.
pub struct ExplicitPhase {
    method: Rk45Integrator,
    monitor: Monitor,
    suggested_at: Option<f64>,
}

impl ExplicitPhase {
    /// Construct a phase at a checked point with its evaluated slope.
    pub fn start(
        setup: &MeNumericalSetup,
        point: &MeContinuousPoint,
        derivatives: &MeDerivativeHandle,
        seed: ExplicitSeed<'_>,
    ) -> Result<Self, MeIntegrationError> {
        let mut phase = Self {
            method: Rk45Integrator::new(setup),
            monitor: Monitor::default(),
            suggested_at: None,
        };
        phase.restart(point, derivatives, seed)?;
        Ok(phase)
    }

    /// At an accepted or truncated endpoint, keep only a spacing hint.
    /// All stages start over with the new point's slope and linearization.
    pub fn restart(
        &mut self,
        point: &MeContinuousPoint,
        derivatives: &MeDerivativeHandle,
        seed: ExplicitSeed<'_>,
    ) -> Result<(), MeIntegrationError> {
        let ExplicitSeed {
            rate,
            jacobian_norm,
        } = seed;
        if rate.len() != point.width() {
            return Err(MeIntegrationError::numerical(
                super::METHOD,
                MeNumericalFailure::Construction,
                "the initial rate and point have different widths",
            ));
        }
        let suggestion = self.method.next_step;
        self.method.initialize(point, derivatives)?;
        if self.suggested_at.take() == Some(point.time()) {
            [self.method.next_step] =
                switching::restart_step([self.method.initial_step, jacobian_norm, suggestion]);
        }
        self.monitor = Monitor::default();
        self.method.work.derivatives[6].copy_from_slice(rate);
        self.method.fsal_time = Some(point.time());
        Ok(())
    }

    /// Advance once using the explicit method's own controller and dense output.
    pub fn advance(
        &mut self,
        request: &MeAdvanceRequest,
        derivatives: &MeDerivativeHandle,
        counts: &mut MeWorkCounts,
    ) -> Result<MeStepCandidate, MeIntegrationError> {
        let (candidate, step) = self.method.advance(request, derivatives, counts)?;
        self.suggested_at = self.method.fsal_time;
        if self.monitor.due() {
            self.monitor.observe(self.method.fast_rate(step));
        }
        Ok(candidate)
    }

    /// Only offer a handoff for the exact endpoint the host accepted.
    #[must_use]
    pub fn handoff_rate(&self, point: &MeContinuousPoint) -> Option<&[f64]> {
        (self.monitor.consecutive >= PERSISTENCE
            && self.method.fsal_time == Some(point.time())
            && point.states() == self.method.work.states[5])
            .then_some(&self.method.work.derivatives[6])
    }

    /// Sample the last accepted explicit interval without evaluating the model.
    pub fn sample(&self, time: f64, states: &mut [f64]) -> Result<(), MeIntegrationError> {
        self.method.sample(time, states)
    }

    /// A root or discontinuous input invalidates the endpoint slope and rate estimate.
    pub fn truncate_reset(&mut self, point: &MeContinuousPoint) -> Result<(), MeIntegrationError> {
        self.suggested_at = self
            .method
            .accepted_interval
            .is_some()
            .then_some(point.time());
        self.monitor = Monitor::default();
        self.method.truncate_reset(point)
    }
}

impl Rk45Integrator {
    // Both final stages have c = 1. Their difference removes explicit time
    // dependence from the rate estimate without a further component call.
    fn fast_rate(&self, step: f64) -> bool {
        let mut state = 0.0;
        let mut rate = 0.0;
        let y = &self.work.states;
        let k = &self.work.derivatives;
        for (i, &scale) in self.state_absolute_tolerances.iter().enumerate() {
            state += switching::endpoint_distance([y[5][i], y[4][i], scale])[0];
            rate += switching::endpoint_distance([k[6][i], k[5][i], scale])[0];
        }
        let [margin] = switching::rate_margin([step, state, rate]);
        !margin.is_finite() || margin < 0.0
    }
}

#[derive(Default)]
struct Monitor {
    remaining: u8,
    consecutive: u8,
}

impl Monitor {
    fn due(&mut self) -> bool {
        if self.remaining == 0 {
            return true;
        }
        self.remaining -= 1;
        false
    }

    fn observe(&mut self, fast: bool) {
        if fast {
            self.consecutive = self.consecutive.saturating_add(1);
        } else {
            self.consecutive = 0;
            self.remaining = CHECK_INTERVAL - 1;
        }
    }
}
