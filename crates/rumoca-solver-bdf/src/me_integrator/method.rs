//! One accepted step per request. All retries are local to that request.

mod startup;

use super::{
    MeIntegrationError, MeNumericalFailure, MeStepCandidate, Settings, accepted_step_roundoff,
    decay::Series,
    equations::{Equations, Failure, Source, Trial},
    history::{Differences, History, Order, Step, Update},
    kernels,
    newton::{Newton, Problem},
    numerical, try_copy,
};
use startup::{Start, Startup};

const MAX_TRIALS: usize = 24;
const MAX_SOLVE_FAILURES: usize = 10;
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

    fn factor(self, order: Order, error: f64) -> f64 {
        let input = [error, order.index() as f64, 5.0, self.safety()];
        match self {
            Self::Spacing(_) => kernels::step_factor(input)[0],
            Self::Error(_) => kernels::error_margin_factor(input)[0],
        }
    }
}

#[derive(Clone, Copy)]
pub(super) struct Proposal {
    pub(super) order: Order,
    pub(super) h: f64,
}

impl Proposal {
    fn bounded(self, time: f64, stop: f64) -> Result<Step, MeIntegrationError> {
        let limit = stop - time;
        let near_stop = limit - self.h <= accepted_step_roundoff(time, limit);
        let (h, end) = if near_stop {
            (limit, stop)
        } else {
            (self.h, time + self.h)
        };
        let duration = end - time;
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
        Ok(Step {
            h,
            end,
            order: self.order,
        })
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
            order: Order::FIRST,
        };
        Ok(Self {
            settings,
            next,
            startup: Startup::Probe(None),
            rapid_origin: None,
            growth: Growth::Spacing(1.0),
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
        for attempt in 0..MAX_TRIALS {
            let quadratic = prepared.is_some();
            let step = self.prepare_trial(prepared.take(), next, stop)?;
            if attempt != 0 && step.h < floor {
                break;
            }
            let can_refresh = self.newton.can_refresh();
            let result = self.attempt(calls, step);
            let accepted = result.as_ref().ok().copied().filter(|&error| error <= 1.0);
            // Past an implicit pole a growing mode can be damped below
            // the absolute tolerance and pass both local error tests.
            let limit = accepted.and_then(|_| self.newton.growth_limit(&self.history));
            if let Some(h) = limit
                && step.h > h + accepted_step_roundoff(time, h)
            {
                calls.counts.rejected_steps += 1;
                next.h = next.h.min(h);
                self.newton.invalidate();
                continue;
            }
            if let Some(error) = accepted {
                let state = try_copy(self.newton.state(), "BDF accepted endpoint")?;
                self.history.accept(step, &mut self.table);
                self.set_next_step(step, error, limit);
                calls.counts.steps += 1;
                return Ok(MeStepCandidate::new(
                    step.end,
                    state,
                    step.order.index() as u32,
                ));
            }
            calls.counts.rejected_steps += 1;
            match result {
                Ok(error) => {
                    let ratio = kernels::rejection_factor([
                        error,
                        step.order.index() as f64,
                        f64::from(attempt != 0),
                    ])[0];
                    next.h = step.h * ratio;
                }
                Err(Failure::Refused) => return Err(MeIntegrationError::DerivativeRefused),
                Err(error) => {
                    failures += 1;
                    last = Some(error);
                    next = retry_after_failure(step, error, can_refresh, failures);
                }
            }
            if quadratic {
                next.order = Order::FIRST;
                next.h = next.h.min(self.next.h);
            } else {
                // A failure on an ordinary grid ends the fixed error margin.
                self.growth = Growth::Spacing(self.growth.safety());
            }
            if failures >= MAX_SOLVE_FAILURES {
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
        self.history.prepare(step, &mut self.table);
        Ok(step)
    }

    fn attempt<M: Source>(&mut self, calls: &mut Equations<M>, step: Step) -> Trial<f64> {
        let problem = Problem {
            step,
            settings: &self.settings,
            table: &self.table,
        };
        self.newton.solve(calls, &problem)?;
        let solved = self.newton.state();
        let delta = self.newton.delta();
        let error = self.settings.norm(
            delta
                .iter()
                .enumerate()
                .map(|(i, &correction)| {
                    self.settings
                        .square(i, solved[i], step.order.coefficient() * correction)
                })
                .sum(),
        );
        if !error.is_finite() {
            return Err(Failure::NonFinite);
        }
        if error > 1.0 {
            return Ok(error);
        }
        let update = if step.order == Order::SECOND && self.rapid_origin == Some(self.history.time)
        {
            Update::AnchoredQuadratic
        } else {
            Update::Differences(step.order)
        };
        self.table.extend(
            update,
            solved,
            delta,
            &mut self.sample_state,
            &mut self.sample_rate,
        )?;
        let mid = self.history.time + 0.5 * step.h;
        calls.rhs(mid, &self.sample_state, &mut self.rhs)?;
        let defect = self.midpoint_defect(step.h).ok_or(Failure::NonFinite)?;
        // A midpoint rejection together with an unresolved endpoint is
        // evidence that the chord no longer tracks the equation. Retrying
        // with only a smaller h can keep amplifying the same stale error.
        if defect > 1.0 {
            if self.newton.unresolved_residual(&self.settings) {
                self.newton.invalidate();
            }
            return Ok(defect);
        }
        let coupling = self
            .newton
            .coupled_error(step, &self.settings, &self.history, &self.rhs)?;
        Ok(error.max(defect).max(coupling))
    }

    fn midpoint_defect(&self, h: f64) -> Option<f64> {
        let defects = self.rhs.iter().enumerate().map(|(i, &rate)| {
            kernels::midpoint_defect([
                h,
                self.sample_rate[i],
                rate,
                self.sample_state[i],
                self.origin[i],
                self.settings.atol[i],
                self.settings.rtol,
                self.settings.newton_tolerance,
            ])
        });
        let [state, excursion] = self.settings.defect_norms(defects)?;
        Some(state.max(excursion))
    }

    fn set_next_step(&mut self, step: Step, error: f64, limit: Option<f64>) {
        self.next = self.propose(step, error);
        if let Some(h) = limit
            && self.next.h > h
        {
            self.next.h = h;
            // Recheck growth before it constrains another proposal.
            self.newton.invalidate();
        }
    }

    fn propose(&self, step: Step, error: f64) -> Proposal {
        let order = step.order;
        if self.history.regular_steps <= order.index() {
            return Proposal { order, h: step.h };
        }
        let growth = |degree, norm| self.growth.factor(degree, norm);
        let mut chosen = order;
        let mut factor = growth(order, error);
        for candidate in [order.lower(), order.higher()].into_iter().flatten() {
            let estimate = self.history.estimate(&self.settings, candidate);
            if !estimate.is_finite() {
                continue;
            }
            let alternate = growth(candidate, estimate);
            // A shorter polynomial cannot cure a midpoint defect. Compare
            // two truncation estimates before discarding a difference.
            // The higher-order candidate can improve either error source.
            let reference = if candidate.index() < order.index() {
                growth(order, self.history.estimate(&self.settings, order))
            } else {
                factor
            };
            let threshold = kernels::order_threshold([reference, self.growth.safety()])[0];
            // If both widths reach the same ceiling, prefer the higher
            // polynomial for a nonzero error. A constant slope needs no
            // extra history.
            let promote = candidate.index() > order.index() && error > 0.0;
            if alternate > threshold || (promote && alternate == threshold) {
                chosen = candidate;
                factor = alternate;
            }
        }
        if let Some(origin) = self.rapid_origin {
            [factor] = kernels::supported_growth([
                self.history.time,
                origin,
                step.h,
                factor,
                chosen.index() as f64,
            ]);
        }
        Proposal {
            order: chosen,
            h: kernels::grid_step([step.h, factor])[0],
        }
    }
}

fn step_floor(time: f64, initial_step: f64) -> f64 {
    // A host can only bind a candidate that advances beyond its roundoff
    // window. At a large time origin that window can exceed the step hint.
    let relative = (4.0 * f64::EPSILON * initial_step.abs()).min(1.0e-13);
    relative.max(2.0 * accepted_step_roundoff(time, 0.0))
}

/// A local error rejection changes only the spacing. Discarding differences
/// on each such retry can turn a small defect into a cascade of startup steps.
/// A failed chord solve with a stale Jacobian gets one retry at the same
/// spacing, charged against the same per-step failure budget.
fn retry_after_failure(step: Step, error: Failure, can_refresh: bool, failures: usize) -> Proposal {
    if can_refresh && matches!(error, Failure::Convergence | Failure::Singular) {
        return Proposal {
            order: step.order,
            h: step.h,
        };
    }
    let order = if failures > 1 {
        step.order.lower().unwrap_or(Order::FIRST)
    } else {
        step.order
    };
    Proposal {
        order,
        h: step.h * 0.25,
    }
}
