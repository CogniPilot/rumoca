//! Simplified Newton iteration with a colored, analytic state Jacobian.
//! A successful step has a correction measured at its returned point.

mod coupling;
mod growth;
mod secants;

use growth::ExpandingMode;
use rumoca_solver::{fmi_me::integrator::jacobian_column_groups, sparse_lu::SparseIterationLu};
use secants::Secants;

use super::{
    MeIntegrationError, MeNumericalFailure, Settings,
    equations::{Equations, Failure, Source, Trial, finite},
    history::{Differences, History, Step},
    kernels, numerical,
};

const MAX_ITERATIONS: usize = 8;
const MAX_BACKTRACKS: usize = 6;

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
        self.expansion = ExpandingMode::detect(&self.matrix, &mut self.seed);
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
        let shift = step.h / step.order.alpha();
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
        for (i, value) in rhs.iter_mut().enumerate() {
            *value = kernels::residual([
                h,
                order.alpha(),
                problem.table.harmonic[i],
                self.delta[i],
                *value,
            ])[0];
        }
        finite(rhs)?;
        matrix.matrix.solve_into(rhs, &mut self.correction);
        finite(&self.correction)?;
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
    rhs: Vec<f64>,
}

impl Newton {
    pub(super) fn new(width: usize, pattern: &[Vec<usize>]) -> Result<Self, MeIntegrationError> {
        Ok(Self {
            linear: Linearization::new(width, pattern)?,
            current: Iterate::new(width),
            trial: Iterate::new(width),
            secants: Secants::default(),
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

    /// Recheck an unresolved first correction even when it rounds away.
    /// After a recheck, keep refining a weak chord or a residual larger
    /// than the whole local error budget while the endpoint can still move.
    fn needs_refinement(&self, settings: &Settings, iteration: usize) -> bool {
        if iteration == 0 {
            return self.unresolved_residual(settings);
        }
        if iteration + 1 == MAX_ITERATIONS || self.current.state == self.trial.state {
            return false;
        }
        if self.linear.weak_contraction {
            self.unresolved_residual(settings)
        } else {
            self.residual_norm(settings) > 1.0
        }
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
        for iteration in 0..MAX_ITERATIONS {
            calls.counts.newton_iterations += 1;
            if !self.propose(calls, problem, retained)? {
                continue;
            }
            std::mem::swap(&mut self.current, &mut self.trial);
            // The first accepted direction tests the chord itself. Later
            // corrections can already benefit from secant acceleration.
            if iteration == 0 {
                self.linear.weak_contraction |=
                    self.current.norm >= kernels::chord_tail_limit([self.trial.norm])[0];
            }
            if self.current.norm > problem.settings.newton_tolerance {
                continue;
            }
            if retained && self.needs_refinement(problem.settings, iteration) {
                self.secants.record(problem, &self.trial, &self.current);
                continue;
            }
            self.retire_slow_jacobian(iteration);
            return Ok(());
        }
        Err(Failure::Convergence)
    }

    fn retire_slow_jacobian(&mut self, iteration: usize) {
        if iteration >= 4 {
            self.invalidate();
        }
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
        for _ in 0..=MAX_BACKTRACKS {
            self.trial
                .update(&self.current, &problem.table.prediction, direction, damping);
            calls.rhs(problem.step.end, &self.trial.state, &mut self.rhs)?;
            self.trial
                .measure(problem, &mut self.linear, &mut self.rhs)?;
            if self.trial.norm <= problem.settings.newton_tolerance {
                return Ok(true);
            }
            let decreased =
                self.trial.norm <= kernels::contraction([self.current.norm, damping])[0];
            if retained {
                let independent = self.secants.record(problem, &self.current, &self.trial);
                return (decreased || independent)
                    .then_some(decreased)
                    .ok_or(Failure::Convergence);
            }
            if decreased {
                return Ok(true);
            }
            damping *= 0.5;
        }
        Err(Failure::Convergence)
    }
}
