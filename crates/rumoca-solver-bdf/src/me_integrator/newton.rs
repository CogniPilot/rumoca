//! Simplified Newton iteration with a colored, analytic state Jacobian.
//! A successful step has a correction measured at its returned point.

use rumoca_solver::{fmi_me::integrator::jacobian_column_groups, sparse_lu::SparseIterationLu};

use super::{
    MeIntegrationError, MeNumericalFailure, Settings,
    equations::{Equations, Failure, Source, Trial, finite},
    history::{Differences, Step},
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
    factored: Option<f64>,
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
            factored: None,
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

    fn update(&mut self, from: &Self, prediction: &[f64], damping: f64) {
        for (i, &predicted) in prediction.iter().enumerate() {
            [self.delta[i], self.state[i]] =
                kernels::correct([predicted, from.delta[i], from.correction[i], damping]);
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
        let sum = self
            .correction
            .iter()
            .enumerate()
            .map(|(i, &value)| problem.settings.square(i, self.state[i], value))
            .sum();
        self.norm = problem.settings.norm(sum);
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
    rhs: Vec<f64>,
}

impl Newton {
    pub(super) fn new(width: usize, pattern: &[Vec<usize>]) -> Result<Self, MeIntegrationError> {
        Ok(Self {
            linear: Linearization::new(width, pattern)?,
            current: Iterate::new(width),
            trial: Iterate::new(width),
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

    pub(super) fn initialize<M: Source>(
        &mut self,
        calls: &mut Equations<M>,
        time: f64,
        state: &[f64],
    ) -> Trial<()> {
        self.linear.refresh(calls, time, state)
    }

    pub(super) fn can_refresh(&self) -> bool {
        self.linear.valid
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
        self.linear
            .factor(calls, problem.step, &self.current.state)?;
        self.current
            .measure(problem, &mut self.linear, &mut self.rhs)?;
        if self.current.norm == 0.0 {
            return Ok(());
        }
        for iteration in 0..MAX_ITERATIONS {
            calls.counts.newton_iterations += 1;
            let previous = self.current.norm;
            self.backtrack(calls, problem)?;
            let remaining = self.current.norm;
            if remaining <= problem.settings.newton_tolerance {
                self.retire_slow_jacobian(iteration);
                return Ok(());
            }
            if remaining >= previous {
                return Err(Failure::Convergence);
            }
        }
        Err(Failure::Convergence)
    }

    fn retire_slow_jacobian(&mut self, iteration: usize) {
        if iteration >= 3 {
            self.invalidate();
        }
    }

    fn backtrack<M: Source>(&mut self, calls: &mut Equations<M>, problem: &Problem) -> Trial<()> {
        let mut damping = 1.0;
        for _ in 0..=MAX_BACKTRACKS {
            self.trial
                .update(&self.current, &problem.table.prediction, damping);
            calls.rhs(problem.step.end, &self.trial.state, &mut self.rhs)?;
            self.trial
                .measure(problem, &mut self.linear, &mut self.rhs)?;
            let bound = kernels::contraction([self.current.norm, damping])[0];
            if self.trial.norm <= bound || self.trial.norm <= problem.settings.newton_tolerance {
                std::mem::swap(&mut self.current, &mut self.trial);
                return Ok(());
            }
            damping *= 0.5;
        }
        Err(Failure::Convergence)
    }
}
