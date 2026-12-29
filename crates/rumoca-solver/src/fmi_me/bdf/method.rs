//! One accepted step per request. All retries are local to that request.

mod startup;

use super::{
    MeIntegrationError, MeNumericalFailure, MeStepCandidate, Settings, accepted_step_roundoff,
    controller,
    decay::Series,
    equations::{Equations, Failure, Source, Trial},
    history::{Differences, History, Order, Step},
    kernels,
    newton::{Newton, Problem},
    numerical, try_copy,
};
use startup::{Start, Startup};

const EXHAUSTED: MeNumericalFailure = MeNumericalFailure::AdvanceExhausted;

pub(super) struct Method {
    pub(super) settings: Settings,
    pub(super) history: History,
    table: Differences,
    newton: Newton,
    series: Series,
    origin: Vec<f64>,
    startup_rate: Vec<f64>,
    sample_state: Vec<f64>,
    sample_rate: Vec<f64>,
    rhs: Vec<f64>,
    pub(super) next: Proposal,
    startup: Startup,
    /// Left edge of the available history after resolving a rapid transient.
    rapid_origin: Option<f64>,
    growth: Growth,
    previous_error: f64,
}

/// Where to apply the starter's safety margin when proposing the next grid.
/// Neither policy changes the error used for step acceptance.
#[derive(Clone, Copy)]
enum Growth {
    Spacing(f64),
    Error(f64),
}

impl Growth {
    fn safety(self) -> f64 {
        match self {
            Self::Spacing(safety) | Self::Error(safety) => safety,
        }
    }
}

#[derive(Clone, Copy)]
pub(super) struct Proposal {
    pub(super) order: Order,
    pub(super) h: f64,
}

impl Proposal {
    fn from_grid(grid: Option<(i64, f64)>) -> Result<Self, MeIntegrationError> {
        grid.and_then(|(degree, h)| {
            Some(Self {
                order: Order::from_degree(degree)?,
                h,
            })
        })
        .ok_or_else(|| numerical(EXHAUSTED, "invalid BDF controller proposal"))
    }

    fn bounded(self, time: f64, stop: f64) -> Result<Step, MeIntegrationError> {
        self.interval(time, stop).map(|(step, _)| step)
    }

    fn interval(self, time: f64, stop: f64) -> Result<(Step, f64), MeIntegrationError> {
        let [h, end, duration] = kernels::proposal([time, stop, self.h]);
        if !h.is_finite()
            || !end.is_finite()
            || duration <= accepted_step_roundoff(time, duration)
            || end > stop
        {
            return Err(numerical(
                EXHAUSTED,
                "BDF step cannot advance within the host interval",
            ));
        }
        Ok((
            Step {
                h,
                end,
                order: self.order,
            },
            duration,
        ))
    }
}

impl Method {
    pub(super) fn new(
        settings: Settings,
        pattern: &[Vec<usize>],
    ) -> Result<Self, MeIntegrationError> {
        let width = settings.atol.len();
        let next = Proposal {
            h: settings.initial,
            order: Order::First,
        };
        Ok(Self {
            settings,
            next,
            startup: Startup::Probe(None),
            rapid_origin: None,
            growth: Growth::Spacing(1.0),
            previous_error: 0.0,
            history: History::new(width),
            table: Differences::new(width),
            newton: Newton::new(width, pattern)?,
            series: Series::default(),
            origin: vec![0.0; width],
            startup_rate: vec![0.0; width],
            sample_state: vec![0.0; width],
            sample_rate: vec![0.0; width],
            rhs: vec![0.0; width],
        })
    }

    pub(super) fn advance<M: Source>(
        &mut self,
        calls: &mut Equations<M>,
        stop: f64,
    ) -> Result<MeStepCandidate, MeIntegrationError> {
        let mut failures = 0;
        let time = self.history.time;
        let floor = step_floor(time, self.settings.initial);
        let mut prepared = match self.start(calls, stop, floor)? {
            Start::Accepted(step) => return Ok(step),
            Start::Implicit(trial) => trial,
        };
        let mut next = self.next;
        let mut last = None;
        let (trials, failure_limit, ..) =
            controller::array_limits(self.origin.len() as i64).expect("BDF work limits");
        for attempt in 0..trials {
            let quadratic = prepared.is_some();
            let step = self.prepare_trial(prepared.take(), next, stop)?;
            if attempt != 0 && step.h < floor {
                break;
            }
            let can_refresh = self.newton.can_refresh();
            let result = self.attempt(calls, step);
            let accepted = result
                .as_ref()
                .ok()
                .and_then(|&(error, accepted)| accepted.then_some(error));
            // Past an implicit pole a growing mode can be damped below
            // the absolute tolerance and pass both local error tests.
            let limit = accepted.and_then(|_| self.newton.growth_limit(&self.history));
            if let Some(h) = limit
                && step.h > kernels::growth_boundary([time, h])[0]
            {
                calls.counts.rejected_steps += 1;
                [next.h] = kernels::minimum([next.h, h]);
                self.newton.invalidate();
                continue;
            }
            if let Some(error) = accepted {
                let state = try_copy(self.newton.state(), "BDF accepted endpoint")?;
                self.history.accept(step, &mut self.table);
                self.set_next_step(step, error, limit)?;
                calls.counts.steps += 1;
                return Ok(MeStepCandidate::new(
                    step.end,
                    state,
                    step.order.index() as u32,
                ));
            }
            calls.counts.rejected_steps += 1;
            match result {
                Ok((error, _)) => {
                    let ratio = kernels::rejection_factor([
                        error,
                        step.order.index() as f64,
                        f64::from(attempt != 0),
                    ])[0];
                    next.h = crate::fixed_step::right_hand_side(ratio, step.h);
                }
                Err(Failure::Refused) => return Err(MeIntegrationError::DerivativeRefused),
                Err(error) => {
                    failures += 1;
                    last = Some(error);
                    let stale =
                        can_refresh && matches!(error, Failure::Convergence | Failure::Singular);
                    next = Proposal::from_grid(controller::array_retry(
                        step.order.index() as i64,
                        step.h,
                        failures,
                        stale,
                    ))?;
                }
            }
            if quadratic {
                next.order = Order::First;
                [next.h] = kernels::minimum([next.h, self.next.h]);
            } else {
                // A failure on an ordinary grid ends the fixed error margin.
                self.growth = Growth::Spacing(self.growth.safety());
            }
            if failures >= failure_limit {
                break;
            }
        }
        Err(last.map_or_else(
            || {
                numerical(
                    EXHAUSTED,
                    format!(
                        "BDF error test exhausted at time {time} with step {}",
                        next.h
                    ),
                )
            },
            |failure| failure.error(EXHAUSTED),
        ))
    }

    fn prepare_trial(
        &mut self,
        prepared: Option<Step>,
        next: Proposal,
        stop: f64,
    ) -> Result<Step, MeIntegrationError> {
        if let Some(step) = prepared {
            return Ok(step);
        }
        let step = next.bounded(self.history.time, stop)?;
        self.history.prepare(step, &mut self.table)?;
        Ok(step)
    }

    fn attempt<M: Source>(&mut self, calls: &mut Equations<M>, step: Step) -> Trial<(f64, bool)> {
        let problem = Problem {
            step,
            settings: &self.settings,
            table: &self.table,
        };
        self.newton.solve(calls, &problem)?;
        let solved = self.newton.state();
        let delta = self.newton.delta();
        let error = self
            .settings
            .correction_norm(solved, delta, step.order.coefficient());
        if !error.is_finite() {
            return Err(Failure::NonFinite);
        }
        let endpoint = controller::array_acceptance(error, 0.0, 0.0).ok_or(Failure::NonFinite)?;
        if !endpoint.1 {
            return Ok(endpoint);
        }
        self.table
            .extend(solved, delta, &mut self.sample_state, &mut self.sample_rate)?;
        let [mid] = kernels::midpoint_time([self.history.time, step.h]);
        calls.rhs(mid, &self.sample_state, &mut self.rhs)?;
        let defect = self.midpoint_defect(step.h).ok_or(Failure::NonFinite)?;
        // A midpoint rejection together with an unresolved endpoint is
        // evidence that the chord no longer tracks the equation. Retrying
        // with only a smaller h can keep amplifying the same stale error.
        let midpoint =
            controller::array_acceptance(error, defect, 0.0).ok_or(Failure::NonFinite)?;
        if !midpoint.1 {
            if self.newton.unresolved_residual(&self.settings) {
                self.newton.invalidate();
            }
            return Ok(midpoint);
        }
        let coupling = self
            .newton
            .coupled_error(step, &self.settings, &self.history, &self.rhs)?;
        controller::array_acceptance(error, defect, coupling).ok_or(Failure::NonFinite)
    }

    fn midpoint_defect(&self, h: f64) -> Option<f64> {
        let (defect, valid) = controller::array_midpoint(
            self.rhs.len(),
            h,
            &self.sample_state,
            &self.sample_rate,
            &self.rhs,
            &self.origin,
            &self.settings.atol,
            self.settings.rtol,
            self.settings.newton_tolerance,
        )?;
        valid.then_some(defect)
    }

    fn set_next_step(
        &mut self,
        step: Step,
        error: f64,
        limit: Option<f64>,
    ) -> Result<(), MeIntegrationError> {
        self.next = self.propose(step, error)?;
        self.previous_error = error;
        if let Some(h) = limit
            && self.next.h > h
        {
            self.next.h = h;
            // Recheck growth before it constrains another proposal.
            self.newton.invalidate();
        }
        Ok(())
    }

    fn propose(&self, step: Step, error: f64) -> Result<Proposal, MeIntegrationError> {
        let order = step.order;
        if self.history.regular_steps <= order.index() {
            return Ok(Proposal { order, h: step.h });
        }
        let estimate = |degree| self.history.estimate(&self.settings, degree);
        let lower = order.lower().map_or(0.0, estimate);
        let same = if order.lower().is_some() {
            estimate(order)
        } else {
            0.0
        };
        let higher = order.higher().map_or(0.0, estimate);
        Proposal::from_grid(controller::array_next_step(
            order.index() as i64,
            step.h,
            self.previous_error,
            error,
            lower,
            same,
            higher,
            self.growth.safety(),
            matches!(self.growth, Growth::Error(_)),
            self.history.time,
            self.rapid_origin.is_some(),
            self.rapid_origin.unwrap_or_default(),
        ))
    }
}

fn step_floor(time: f64, initial_step: f64) -> f64 {
    kernels::step_floor([time, initial_step])[0]
}
