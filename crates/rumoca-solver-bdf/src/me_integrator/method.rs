//! One accepted step per request. All retries are local to that request.

use super::{
    MeIntegrationError, MeNumericalFailure, MeStepCandidate, Settings, accepted_step_roundoff,
    equations::{Equations, Failure, Source, Trial},
    history::{Differences, History, Order, Step},
    kernels,
    newton::{Newton, Problem},
    numerical, try_copy,
};

const MAX_TRIALS: usize = 24;
const MAX_SOLVE_FAILURES: usize = 10;
const EXHAUSTED: MeNumericalFailure = MeNumericalFailure::AdvanceExhausted;

pub(super) struct Method {
    pub(super) settings: Settings,
    pub(super) history: History,
    table: Differences,
    newton: Newton,
    origin: Vec<f64>,
    initial_rate: Vec<f64>,
    midpoint: Vec<f64>,
    midpoint_rate: Vec<f64>,
    rhs: Vec<f64>,
    pub(super) next: Proposal,
    pub(super) startup: bool,
    growth_safety: f64,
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
            startup: true,
            growth_safety: 1.0,
            history: History::new(width),
            table: Differences::new(width),
            newton: Newton::new(width, pattern)?,
            origin: vec![0.0; width],
            initial_rate: vec![0.0; width],
            midpoint: vec![0.0; width],
            midpoint_rate: vec![0.0; width],
            rhs: vec![0.0; width],
        })
    }

    pub(super) fn restart<M: Source>(
        &mut self,
        calls: &mut Equations<M>,
        time: f64,
        state: &[f64],
        nominals: &[f64],
        stage: MeNumericalFailure,
    ) -> Result<(), MeIntegrationError> {
        if state.len() != self.settings.atol.len() || nominals.len() != state.len() {
            return Err(numerical(stage, "BDF restart width changed"));
        }
        calls
            .rhs(time, state, &mut self.initial_rate)
            .map_err(|error| error.error(stage))?;
        // The host chooses an implicit integrator only after a successful
        // linearization at the initialized state. Keep that same Jacobian
        // for the first chord solve. An event invalidates it.
        self.newton.invalidate();
        if matches!(stage, MeNumericalFailure::Construction) {
            self.newton
                .initialize(calls, time, state)
                .map_err(|error| error.error(stage))?;
        }
        // Bound the Euler probe before building the first difference.
        // A failed projection at that point can be a terminal refusal.
        let h = self
            .settings
            .probe_limit(state, &self.initial_rate, nominals)
            .max(step_floor(time, self.settings.initial));
        self.history.restart(time, state, &self.initial_rate, h);
        self.origin.copy_from_slice(state);
        self.startup = true;
        self.growth_safety = 1.0;
        self.next = Proposal {
            h,
            order: Order::FIRST,
        };
        Ok(())
    }

    pub(super) fn advance<M: Source>(
        &mut self,
        calls: &mut Equations<M>,
        stop: f64,
    ) -> Result<MeStepCandidate, MeIntegrationError> {
        let mut failures = 0;
        let time = self.history.time;
        let floor = step_floor(time, self.settings.initial);
        let mut prepared = if self.startup {
            let trial = self.prepare_start(calls, stop)?;
            self.startup = false;
            trial
        } else {
            None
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

    /// The ordinary first-order proposal remains the fallback for every
    /// kind of rejection. A probe is never counted as an accepted step.
    fn prepare_start<M: Source>(
        &mut self,
        calls: &mut Equations<M>,
        stop: f64,
    ) -> Result<Option<Step>, MeIntegrationError> {
        let time = self.history.time;
        let probe = self.next.bounded(time, stop)?;
        self.history.prepare(probe, &mut self.table);
        let prediction = &self.table.prediction;
        self.next.h = probe.h * 0.25;
        match calls.rhs(probe.end, prediction, &mut self.rhs) {
            Ok(()) => {}
            Err(Failure::Refused) => return Err(MeIntegrationError::DerivativeRefused),
            Err(_) => return Ok(None),
        }
        let change = self.settings.norm(
            self.initial_rate
                .iter()
                .enumerate()
                .map(|(i, &rate)| {
                    self.settings
                        .square(i, prediction[i], probe.h * (self.rhs[i] - rate))
                })
                .sum(),
        );
        if !change.is_finite() {
            return Ok(None);
        }
        let limit = self.settings.initial.min(stop - time);
        let [suggested, safety, h] =
            kernels::start_grid([probe.h, change, self.settings.rtol, limit]);
        self.growth_safety = safety;
        let floor = step_floor(time, self.settings.initial);
        self.next.h = suggested.max(floor).min(probe.h);
        if h < floor || !h.is_finite() {
            return Ok(None);
        }
        let step = Proposal {
            h,
            order: Order::SECOND,
        }
        .bounded(time, stop)?;
        let ready = self.table.prepare_quadratic(
            step.h,
            probe.h,
            &self.origin,
            &self.initial_rate,
            &self.rhs,
        );
        Ok(ready.then_some(step))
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
        self.table.extend(
            step.order,
            solved,
            delta,
            &mut self.midpoint,
            &mut self.midpoint_rate,
        )?;
        let mid = self.history.time + 0.5 * step.h;
        calls.rhs(mid, &self.midpoint, &mut self.rhs)?;
        let defect = self.midpoint_defect(step.h);
        if !defect.is_finite() {
            return Err(Failure::NonFinite);
        }
        // A midpoint rejection together with an unresolved endpoint is
        // evidence that the chord no longer tracks the equation. Retrying
        // with only a smaller h can keep amplifying the same stale error.
        if defect > 1.0 && self.newton.unresolved_residual(&self.settings) {
            self.newton.invalidate();
        }
        Ok(error.max(defect))
    }

    fn midpoint_defect(&self, h: f64) -> f64 {
        // Enforce each state's own tolerance even beside many stationary
        // coordinates. The extra excursion check remains a vector RMS.
        let mut largest = 0.0_f64;
        let mut squares = 0.0;
        for (i, &rate) in self.rhs.iter().enumerate() {
            let [state, excursion_square] = kernels::midpoint_defect([
                h,
                self.midpoint_rate[i],
                rate,
                self.midpoint[i],
                self.origin[i],
                self.settings.atol[i],
                self.settings.rtol,
                self.settings.newton_tolerance,
            ]);
            if !state.is_finite() {
                return state;
            }
            largest = largest.max(state);
            squares += excursion_square;
        }
        if !squares.is_finite() {
            return squares;
        }
        largest.max(self.settings.norm(squares))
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
        let growth = |degree: Order, norm: f64| degree.factor(norm, 5.0, self.growth_safety);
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
            let threshold = kernels::order_threshold([reference, self.growth_safety])[0];
            // If both widths reach the same ceiling, prefer the higher
            // polynomial for a nonzero error. A constant slope needs no
            // extra history.
            let promote = candidate.index() > order.index() && error > 0.0;
            if alternate > threshold || (promote && alternate == threshold) {
                chosen = candidate;
                factor = alternate;
            }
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
