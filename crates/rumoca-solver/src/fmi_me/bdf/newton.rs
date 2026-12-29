//! Simplified Newton iteration with a colored, analytic state Jacobian.
//! A successful step has a correction measured at its returned point.

mod coupling;
mod growth;
mod secants;

use crate::{fmi_me::integrator::jacobian_column_groups, sparse_lu::SparseIterationLu};
use growth::ExpandingMode;
use secants::Secants;

use super::{
    MeIntegrationError, MeNumericalFailure, Settings, controller,
    equations::{Equations, Failure, Source, Trial},
    history::{Differences, History, Step},
    kernels, numerical,
};

struct Linearization {
    matrix: SparseIterationLu,
    groups: Vec<Vec<usize>>,
    seed: Vec<f64>,
    product: Vec<f64>,
    valid: bool,
    /// A full chord step failed to halve the correction on this matrix.
    weak_contraction: bool,
    factored: Option<f64>,
    expansion: Option<ExpandingMode>,
}

impl Linearization {
    fn new(width: usize, pattern: &[Vec<usize>]) -> Result<Self, MeIntegrationError> {
        let matrix = SparseIterationLu::new(width, pattern).ok_or_else(|| {
            numerical(
                MeNumericalFailure::Construction,
                "invalid BDF Jacobian structure",
            )
        })?;
        let groups = jacobian_column_groups(width, pattern)?;
        Ok(Self {
            matrix,
            groups,
            seed: vec![0.0; width],
            product: vec![0.0; width],
            valid: false,
            weak_contraction: false,
            factored: None,
            expansion: None,
        })
    }

    fn invalidate(&mut self) {
        self.valid = false;
        self.factored = None;
    }

    fn refresh<M: Source>(
        &mut self,
        calls: &mut Equations<M>,
        time: f64,
        state: &[f64],
    ) -> Trial<()> {
        self.invalidate();
        self.matrix.clear();
        for group in &self.groups {
            self.seed.fill(0.0);
            for &column in group {
                self.seed[column] = 1.0;
            }
            calls.product(time, state, &self.seed, &mut self.product)?;
            for &column in group {
                self.matrix.scatter_column(column, &self.product);
            }
        }
        self.matrix.prepare_repeated_solve();
        self.expansion = ExpandingMode::detect(&self.matrix, state, &mut self.seed);
        self.weak_contraction = false;
        self.valid = true;
        Ok(())
    }

    fn factor<M: Source>(
        &mut self,
        calls: &mut Equations<M>,
        step: Step,
        state: &[f64],
    ) -> Trial<()> {
        if !self.valid {
            self.refresh(calls, step.end, state)?;
        }
        let [shift] = kernels::shift([step.h, step.order.alpha()]);
        if self.factored == Some(shift) {
            return Ok(());
        }
        self.factored = None;
        let before = self.matrix.factorizations();
        let ok = self.matrix.factor(shift);
        calls.counts.factorizations += self.matrix.factorizations() - before;
        if !ok {
            return Err(Failure::Singular);
        }
        self.factored = Some(shift);
        Ok(())
    }
}

struct Iterate {
    state: Vec<f64>,
    delta: Vec<f64>,
    correction: Vec<f64>,
    norm: f64,
}

impl Iterate {
    fn new(width: usize) -> Self {
        Self {
            state: vec![0.0; width],
            delta: vec![0.0; width],
            correction: vec![0.0; width],
            norm: 0.0,
        }
    }

    fn update(&mut self, from: &Self, prediction: &[f64], direction: &[f64], damping: f64) {
        for (i, &predicted) in prediction.iter().enumerate() {
            [self.delta[i], self.state[i]] =
                kernels::correct([predicted, from.delta[i], direction[i], damping]);
        }
    }

    fn measure(
        &mut self,
        problem: &Problem,
        matrix: &mut Linearization,
        rhs: &mut [f64],
    ) -> Trial<()> {
        let Step { h, order, .. } = problem.step;
        // The midpoint check needs the unpreconditioned residual. Keep it
        // alongside the solve input as each component becomes available.
        for (i, (value, slot)) in rhs.iter_mut().zip(&mut self.correction).enumerate() {
            let [residual] = kernels::residual([
                h,
                order.alpha(),
                problem.table.harmonic[i],
                self.delta[i],
                *value,
            ]);
            if !residual.is_finite() {
                return Err(Failure::NonFinite);
            }
            *value = residual;
            *slot = residual;
        }
        if !matrix.matrix.solve_in_place(&mut self.correction) {
            return Err(Failure::NonFinite);
        }
        // A non-finite correction always gives a non-finite scaled RMS.
        self.norm = problem.settings.scaled_norm(&self.state, &self.correction);
        if !self.norm.is_finite() {
            return Err(Failure::NonFinite);
        }
        Ok(())
    }
}

pub(super) struct Problem<'a> {
    pub(super) step: Step,
    pub(super) settings: &'a Settings,
    pub(super) table: &'a Differences,
}

pub(super) struct Newton {
    linear: Linearization,
    current: Iterate,
    trial: Iterate,
    secants: Secants,
    coupling: controller::CouplingWorkspace,
    rhs: Vec<f64>,
}

impl Newton {
    pub(super) fn new(width: usize, pattern: &[Vec<usize>]) -> Result<Self, MeIntegrationError> {
        Ok(Self {
            linear: Linearization::new(width, pattern)?,
            current: Iterate::new(width),
            trial: Iterate::new(width),
            secants: Secants::new(width),
            coupling: controller::CouplingWorkspace::default(),
            rhs: vec![0.0; width],
        })
    }

    pub(super) fn invalidate(&mut self) {
        self.linear.invalidate();
    }

    pub(super) fn state(&self) -> &[f64] {
        &self.current.state
    }

    pub(super) fn delta(&self) -> &[f64] {
        &self.current.delta
    }

    /// The linear solve leaves the shifted equation residual at the last
    /// measured point in `rhs`. A stiff inverse can make the correction small
    /// while this residual still exceeds the nonlinear error budget.
    pub(super) fn unresolved_residual(&self, settings: &Settings) -> bool {
        self.residual_norm(settings) > settings.newton_tolerance
    }

    fn residual_norm(&self, settings: &Settings) -> f64 {
        settings.scaled_norm(&self.current.state, &self.rhs)
    }

    pub(super) fn initialize<M: Source>(
        &mut self,
        calls: &mut Equations<M>,
        time: f64,
        state: &[f64],
    ) -> Trial<()> {
        self.linear.refresh(calls, time, state)
    }

    /// Call after a successful trial. The chord may already be retired,
    /// but the mode belongs to the Jacobian that produced this endpoint.
    pub(super) fn growth_limit(&self, history: &History) -> Option<f64> {
        let mode = self.linear.expansion?;
        mode.active_limit(history, self.state())
    }

    pub(super) fn can_refresh(&self) -> bool {
        self.linear.valid
    }

    pub(super) fn startup_jacobian(&self) -> Option<&SparseIterationLu> {
        let chord = &self.linear;
        (chord.valid && !chord.weak_contraction && chord.expansion.is_none())
            .then_some(&chord.matrix)
    }

    pub(super) fn solve<M: Source>(
        &mut self,
        calls: &mut Equations<M>,
        problem: &Problem,
    ) -> Trial<()> {
        let result = self.iterate(calls, problem);
        if matches!(result, Err(Failure::Convergence | Failure::Singular)) {
            self.invalidate();
            calls.counts.newton_failures += 1;
        }
        result
    }

    fn iterate<M: Source>(&mut self, calls: &mut Equations<M>, problem: &Problem) -> Trial<()> {
        self.current.delta.fill(0.0);
        self.current
            .state
            .copy_from_slice(&problem.table.prediction);
        calls.rhs(problem.step.end, &self.current.state, &mut self.rhs)?;
        let retained = self.linear.valid;
        self.secants.clear();
        self.linear
            .factor(calls, problem.step, &self.current.state)?;
        self.current
            .measure(problem, &mut self.linear, &mut self.rhs)?;
        if self.current.norm == 0.0 {
            return Ok(());
        }
        let (_, _, iterations, _, _) =
            controller::array_limits(self.rhs.len() as i64).expect("BDF work limits");
        for iteration in 1..=iterations {
            calls.counts.newton_iterations += 1;
            if !self.propose(calls, problem, retained)? {
                continue;
            }
            std::mem::swap(&mut self.current, &mut self.trial);
            let (weak, converged, residual_limit, retire) = controller::array_convergence(
                self.trial.norm,
                self.current.norm,
                problem.settings.newton_tolerance,
                retained,
                self.linear.weak_contraction,
                iteration,
                iterations,
            )
            .ok_or(Failure::NonFinite)?;
            self.linear.weak_contraction = weak;
            if !converged {
                continue;
            }
            if residual_limit > 0.0
                && (iteration == 1 || self.current.state != self.trial.state)
                && self.residual_norm(problem.settings) > residual_limit
            {
                self.secants.record(problem, &self.trial, &self.current);
                continue;
            }
            if retire {
                self.invalidate();
            }
            return Ok(());
        }
        Err(Failure::Convergence)
    }

    /// A fresh Jacobian uses Armijo backtracking. With a retained matrix
    /// a failed direction can supply a new secant at this same point.
    /// Both paths must measure a decrease or satisfy the correction test.
    fn propose<M: Source>(
        &mut self,
        calls: &mut Equations<M>,
        problem: &Problem,
        retained: bool,
    ) -> Trial<bool> {
        let mut damping = 1.0;
        let direction = self.secants.direction(&self.current.correction);
        let (_, _, _, backtracks, _) =
            controller::array_limits(self.rhs.len() as i64).expect("BDF work limits");
        for _ in 0..=backtracks {
            self.trial
                .update(&self.current, &problem.table.prediction, direction, damping);
            calls.rhs(problem.step.end, &self.trial.state, &mut self.rhs)?;
            self.trial
                .measure(problem, &mut self.linear, &mut self.rhs)?;
            let (accept, record, retry) = controller::array_chord(
                self.current.norm,
                self.trial.norm,
                damping,
                problem.settings.newton_tolerance,
                retained,
            )
            .ok_or(Failure::NonFinite)?;
            if record {
                let independent = self.secants.record(problem, &self.current, &self.trial);
                return (accept || independent)
                    .then_some(accept)
                    .ok_or(Failure::Convergence);
            }
            if accept {
                return Ok(true);
            }
            damping = retry;
        }
        Err(Failure::Convergence)
    }
}
