//! Startup after initialization or an event. Only an accepted candidate
//! can install a continuous extension or continue the decay grid.

use super::super::decay::{self, Grid, Handoff, Probe};
use super::{
    Equations, Failure, MeIntegrationError, MeNumericalFailure, MeStepCandidate, Method, Order,
    Proposal, Source, Step, Trial, kernels, numerical, step_floor, try_copy,
};

pub(super) enum Startup {
    Probe,
    Decay(Grid),
    Regular,
}

pub(super) enum Start {
    Accepted(MeStepCandidate),
    Implicit(Option<Step>),
}

impl Method {
    pub(in super::super) fn restart<M: Source>(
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
            .rhs(time, state, &mut self.startup_rate)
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
        self.begin(time, state, nominals);
        Ok(())
    }

    #[cfg(feature = "automatic")]
    pub(in super::super) fn explicit_seed(
        &mut self,
    ) -> Option<rumoca_solver_rk45::ExplicitSeed<'_>> {
        let matrix = self.newton.startup_jacobian()?;
        let norm = decay::jacobian_norm(matrix, &self.settings, &mut self.rhs)?;
        rumoca_solver_rk45::ExplicitSeed::new(&self.startup_rate, self.settings.initial, norm)
    }

    #[cfg(feature = "automatic")]
    pub(in super::super) fn resume_implicit(
        &mut self,
        time: f64,
        state: &[f64],
        nominals: &[f64],
        rate: &[f64],
    ) {
        self.newton.invalidate();
        self.startup_rate.copy_from_slice(rate);
        self.begin(time, state, nominals);
    }

    fn begin(&mut self, time: f64, state: &[f64], nominals: &[f64]) {
        // Bound the Euler probe before building the first difference.
        // A failed projection at that point can be a terminal refusal.
        let h = self
            .settings
            .probe_limit(state, &self.startup_rate, nominals)
            .max(step_floor(time, self.settings.initial));
        self.history.restart(time, state, &self.startup_rate, h);
        self.origin.copy_from_slice(state);
        self.startup = Startup::Probe;
        self.growth_safety = 1.0;
        self.next = Proposal {
            h,
            order: Order::FIRST,
        };
    }

    #[cfg(test)]
    pub(in super::super) fn skip_startup(&mut self) {
        self.startup = Startup::Regular;
    }

    pub(super) fn start<M: Source>(
        &mut self,
        calls: &mut Equations<M>,
        stop: f64,
        floor: f64,
    ) -> Result<Start, MeIntegrationError> {
        let prepared = if matches!(self.startup, Startup::Probe) {
            self.startup = Startup::Regular;
            self.prepare_start(calls, stop)?
        } else {
            None
        };
        if let Startup::Decay(grid) = self.startup {
            self.startup = Startup::Regular;
            if let Some(step) = self.try_decay(calls, grid, stop, floor)? {
                return Ok(Start::Accepted(step));
            }
        }
        Ok(Start::Implicit(prepared))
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
            self.startup_rate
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
        let rates = Probe {
            h: probe.h,
            origin: &self.origin,
            initial_rate: &self.startup_rate,
            state: prediction,
            rate: &self.rhs,
        };
        if change > 1.0 && rates.rapid_decay(limit, &self.settings) {
            // A reset retires the old chord. Build the new one at the
            // accepted state, never at a speculative exponential endpoint.
            if !self.newton.can_refresh()
                && let Err(Failure::Refused) = self.newton.initialize(calls, time, &self.origin)
            {
                return Err(MeIntegrationError::DerivativeRefused);
            }
            if let Some(matrix) = self.newton.startup_jacobian()
                && let Some(grid) = rates.grid(matrix, &self.settings, &mut self.sample_state)
            {
                self.startup = Startup::Decay(grid);
            }
        }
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
            &self.startup_rate,
            &self.rhs,
        );
        Ok(ready.then_some(step))
    }

    /// The difference table stays intact until all three checks succeed.
    /// A failed trial consumes the grid and falls through to ordinary BDF.
    fn try_decay<M: Source>(
        &mut self,
        calls: &mut Equations<M>,
        grid: Grid,
        stop: f64,
        floor: f64,
    ) -> Result<Option<MeStepCandidate>, MeIntegrationError> {
        let Some(matrix) = self.newton.startup_jacobian() else {
            return Ok(None);
        };
        if grid.spacing < floor || grid.spacing < self.next.h {
            return Ok(None);
        }
        let trial = Proposal {
            h: grid.spacing,
            order: Order::FIRST,
        }
        .bounded(self.history.time, stop)?;
        let h = trial.end - self.history.time;
        self.series.form(
            matrix,
            h,
            &self.history,
            &self.startup_rate,
            &mut self.sample_rate,
        )?;
        let handoff = match self.check_decay(calls, grid, trial.end, h) {
            Ok(Some(next)) => next,
            Err(Failure::Refused) => return Err(MeIntegrationError::DerivativeRefused),
            Ok(None) | Err(_) => {
                calls.counts.rejected_steps += 1;
                return Ok(None);
            }
        };
        let state = try_copy(&self.sample_state, "exponential startup endpoint")?;
        let next_h = match handoff {
            Handoff::Bdf(step) => step,
            Handoff::Continue => {
                self.startup = Startup::Decay(grid);
                self.startup_rate.copy_from_slice(&self.rhs);
                grid.spacing
            }
        };
        self.history
            .accept_series(trial.end, &state, &self.rhs, next_h, &mut self.series);
        self.next = Proposal {
            h: next_h,
            order: Order::FIRST,
        };
        calls.counts.steps += 1;
        // The frozen linearization is first order for a general time-dependent RHS.
        Ok(Some(MeStepCandidate::new(trial.end, state, 1)))
    }

    fn check_decay<M: Source>(
        &mut self,
        calls: &mut Equations<M>,
        grid: Grid,
        end: f64,
        h: f64,
    ) -> Trial<Option<Handoff>> {
        if !self.series.tail_resolved(&self.settings, h, grid) {
            return Ok(None);
        }
        self.series
            .evaluate(0.5, &mut self.sample_state, &mut self.sample_rate)?;
        calls.rhs(
            self.history.time + 0.5 * h,
            &self.sample_state,
            &mut self.rhs,
        )?;
        let defect = self.midpoint_defect(h);
        if !defect.is_finite() || defect > self.settings.newton_tolerance {
            return Ok(None);
        }
        self.series
            .evaluate(1.0, &mut self.sample_state, &mut self.sample_rate)?;
        calls.rhs(end, &self.sample_state, &mut self.rhs)?;
        decay::handoff(
            &self.settings,
            h,
            &self.sample_rate,
            &self.startup_rate,
            &self.sample_state,
            &self.rhs,
        )
    }
}
