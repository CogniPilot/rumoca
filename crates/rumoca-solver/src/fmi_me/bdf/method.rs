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
    safety: f64,
    fixed_margin: bool,
    previous_error: f64,
}

#[derive(Clone, Copy)]
pub(super) struct Proposal {
    pub(super) order: Order,
    pub(super) h: f64,
}

impl Proposal {
    fn from_grid(grid: Option<(i64, f64, bool)>) -> Result<(Self, bool), MeIntegrationError> {
        grid.and_then(|(degree, h, flag)| {
            let order = Order::from_degree(degree)?;
            Some((Self { order, h }, flag))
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
            safety: 1.0,
            fixed_margin: false,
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
            let limit = match result {
                Ok((_, true)) => self.newton.growth_limit(&self.history),
                _ => None,
            };
            if let Some(bound) = limit
                && let (true, width) = controller::array_check_growth(time, step.h, next.h, bound)
                    .expect("scalar BDF growth check")
            {
                calls.counts.rejected_steps += 1;
                next.h = width;
                self.newton.invalidate();
                continue;
            }
            if let Ok((error, true)) = result {
                let state = try_copy(self.newton.state(), "BDF accepted endpoint")?;
                self.accept(step, error, limit)?;
                calls.counts.steps += 1;
                return Ok(MeStepCandidate::new(
                    step.end,
                    state,
                    step.order.index() as u32,
                ));
            }
            calls.counts.rejected_steps += 1;
            let error = match result {
                Ok((error, _)) => error,
                Err(Failure::Refused) => return Err(MeIntegrationError::DerivativeRefused),
                Err(failure) => {
                    failures += 1;
                    last = Some(failure);
                    0.0
                }
            };
            let stale =
                can_refresh && matches!(result, Err(Failure::Convergence | Failure::Singular));
            (next, self.fixed_margin) = Proposal::from_grid(controller::array_rejected_grid(
                step.order.index() as i64,
                step.h,
                error,
                attempt != 0,
                result.is_err(),
                failures,
                stale,
                quadratic,
                self.next.h,
                self.fixed_margin,
            ))?;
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

    fn accept(
        &mut self,
        step: Step,
        error: f64,
        limit: Option<f64>,
    ) -> Result<(), MeIntegrationError> {
        // The candidate polynomial is still private until the controller
        // returns a valid order for the next trial.
        let (next, refresh) = Proposal::from_grid(controller::array_accepted_grid(
            self.settings.atol.len(),
            self.table.columns(),
            &self.settings.atol,
            self.settings.rtol,
            Order::error_weights(),
            step.order.index() as i64,
            self.history.regular_steps_after(step),
            step.h,
            self.previous_error,
            error,
            self.safety,
            self.fixed_margin,
            step.end,
            self.rapid_origin.is_some(),
            self.rapid_origin.unwrap_or_default(),
            limit.is_some(),
            limit.unwrap_or_default(),
        ))?;
        self.history.accept(step, &mut self.table);
        self.next = next;
        self.previous_error = error;
        if refresh {
            self.newton.invalidate();
        }
        Ok(())
    }
}

fn step_floor(time: f64, initial_step: f64) -> f64 {
    kernels::step_floor([time, initial_step])[0]
}
