//! Startup after initialization or an event. Only an accepted candidate
//! can install a continuous extension or continue the decay grid.

use super::super::decay::{self, Grid, Handoff, Probe};
use super::{
    Equations, Failure, Growth, MeIntegrationError, MeNumericalFailure, MeStepCandidate, Method,
    Order, Proposal, Source, Step, Trial, kernels, numerical, try_copy,
};
use crate::numerics::bdf_startup;

pub(super) enum Startup {
    /// The scaled norm of the Jacobian at this point, if already available.
    Probe(Option<f64>),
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

    pub(in super::super) fn explicit_seed(
        &self,
    ) -> Option<crate::fmi_me::embedded::ExplicitSeed<'_>> {
        let Startup::Probe(Some(norm)) = self.startup else {
            return None;
        };
        crate::fmi_me::embedded::ExplicitSeed::new(&self.startup_rate, self.settings.initial, norm)
    }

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
        let h = bdf_startup::array_initial_step(
            state.len(),
            state,
            &self.startup_rate,
            nominals,
            time,
            self.settings.initial,
        )
        .expect("validated startup dimensions");
        self.history.restart(time, state, &self.startup_rate, h);
        self.rapid_origin = None;
        self.origin.copy_from_slice(state);
        let norm = self
            .newton
            .startup_jacobian()
            .and_then(|matrix| decay::jacobian_norm(matrix, &self.settings, &mut self.sample_rate));
        self.startup = Startup::Probe(norm);
        self.growth = Growth::Spacing(1.0);
        self.next = Proposal {
            h,
            order: Order::First,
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
        let mut prepared = None;
        while let Startup::Probe(norm) = self.startup {
            self.startup = Startup::Regular;
            prepared = self.prepare_start(calls, stop, floor, norm)?;
        }
        if let Startup::Decay(grid) = self.startup {
            self.startup = Startup::Regular;
            if let Some(step) = self.try_decay(calls, grid, stop, floor)? {
                return Ok(Start::Accepted(step));
            }
        }
        Ok(Start::Implicit(prepared))
    }

    /// A probe measures the rate change without advancing the history.
    fn euler_probe<M: Source>(
        &mut self,
        calls: &mut Equations<M>,
        stop: f64,
        limit: f64,
    ) -> Result<Option<(f64, f64, bool)>, MeIntegrationError> {
        let time = self.history.time;
        let probe = self.next.bounded(time, stop)?;
        self.history.prepare(probe, &mut self.table)?;
        let prediction = &self.table.prediction;
        self.next.h = kernels::retry([probe.h])[0];
        match calls.rhs(probe.end, prediction, &mut self.rhs) {
            Ok(()) => {}
            Err(Failure::Refused) => return Err(MeIntegrationError::DerivativeRefused),
            Err(_) => return Ok(None),
        }
        let (change, rapid) = bdf_startup::array_probe(
            prediction.len(),
            prediction,
            &self.rhs,
            &self.startup_rate,
            &self.settings.atol,
            self.settings.rtol,
            probe.h,
            limit,
            self.rapid_origin.is_some(),
        )
        .ok_or_else(|| {
            numerical(
                MeNumericalFailure::Construction,
                "invalid Euler probe arrays",
            )
        })?;
        Ok(change.is_finite().then_some((probe.h, change, rapid)))
    }

    /// The ordinary first-order proposal remains the fallback for every
    /// kind of rejection. At most one shorter probe can refine the first.
    fn prepare_start<M: Source>(
        &mut self,
        calls: &mut Equations<M>,
        stop: f64,
        floor: f64,
        norm: Option<f64>,
    ) -> Result<Option<Step>, MeIntegrationError> {
        let time = self.history.time;
        let [limit] = kernels::start_limit([time, stop, self.settings.initial]);
        let Some((width, change, rapid)) = self.euler_probe(calls, stop, limit)? else {
            return Ok(None);
        };
        let [suggested, safety, spacing] =
            kernels::start_grid([width, change, self.settings.rtol, limit]);
        let rates = Probe {
            h: width,
            settings: &self.settings,
            suggested,
            change,
            origin: &self.origin,
            initial_rate: &self.startup_rate,
            state: &self.table.prediction,
            rate: &self.rhs,
        };
        // Only a possible rapid start can request a fresh chord.
        // Linearize at the accepted origin, never at a trial endpoint.
        if rapid
            && !self.newton.can_refresh()
            && let Err(Failure::Refused) = self.newton.initialize(calls, time, &self.origin)
        {
            return Err(MeIntegrationError::DerivativeRefused);
        }
        let tangent = self.newton.startup_jacobian().and_then(|matrix| {
            let norm = norm
                .or_else(|| decay::jacobian_norm(matrix, &self.settings, &mut self.sample_rate))?;
            Some(decay::Linearization { matrix, norm })
        });
        if let Some(tangent) = tangent.filter(|_| rapid) {
            let (grid, short) = rates.decay_grid(tangent, floor, &mut self.sample_state)?;
            if let Some(grid) = grid {
                self.startup = Startup::Decay(grid);
            } else if short > 0.0 {
                self.rapid_origin = Some(time);
                self.next.h = short;
                self.startup = Startup::Probe(Some(tangent.norm));
                return Ok(None);
            }
        }
        let [bounded] = kernels::maximum([suggested, floor]);
        let (h, fixed_margin) = match tangent {
            Some(tangent) => rates.quadratic_grid(tangent, spacing, &mut self.sample_rate)?,
            None => (spacing, false),
        };
        self.growth = if fixed_margin {
            Growth::Error(safety)
        } else {
            Growth::Spacing(safety)
        };
        [self.next.h] = kernels::minimum([bounded, width]);
        self.quadratic_trial(h, width, floor, stop)
    }

    fn quadratic_trial(
        &mut self,
        h: f64,
        width: f64,
        floor: f64,
        stop: f64,
    ) -> Result<Option<Step>, MeIntegrationError> {
        if h < floor || !h.is_finite() {
            return Ok(None);
        }
        let step = Proposal {
            h,
            order: Order::Second,
        }
        .bounded(self.history.time, stop)?;
        let ready = self.table.prepare_quadratic(
            step.h,
            width,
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
        let (trial, h) = Proposal {
            h: grid.spacing,
            order: Order::First,
        }
        .interval(self.history.time, stop)?;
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
            order: Order::First,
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
            kernels::midpoint_time([self.history.time, h])[0],
            &self.sample_state,
            &mut self.rhs,
        )?;
        let Some(defect) = self.midpoint_defect(h) else {
            return Ok(None);
        };
        if defect > self.settings.newton_tolerance {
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
