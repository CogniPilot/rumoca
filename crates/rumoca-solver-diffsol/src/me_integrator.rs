//! Diffsol BDF behind the solver-neutral FMI ME plugin contract.
//!
//! Only numerical-method state lives here: the BDF problem, nonlinear solver,
//! multistep history, and the most recently accepted native continuous
//! extension. FMI lifecycle, roots, events, output cadence, and trace policy
//! remain in the common host.

#[cfg(test)]
mod convergence_tests;
#[cfg(test)]
mod failure_budget_tests;
#[cfg(test)]
mod ndf_error_tests;
#[cfg(test)]
mod observation_tests;

use std::{cell::Cell, rc::Rc};

use diffsol::{
    BacktrackingLineSearch, BdfState, Closure, ConstantClosure, DefaultDenseMatrix, DiffsolError,
    NewtonNonlinearSolver, OdeBuilder, OdeSolverMethod, OdeSolverProblem, OdeSolverState,
    OdeSolverStopReason, UnitCallable, VectorHost, error::OdeSolverError,
};
use rumoca_solver::fmi_me::{
    MeAdvanceRequest, MeContinuousPoint, MeDerivativeHandle, MeIntegrationError,
    MeIntegratorBackend, MeNumericalFailure, MeNumericalSetup, MeStepCandidate, MeWorkCounts,
    MeWorkCountsSink, accepted_interval_contains, accepted_step_roundoff,
};
use self_cell::self_cell;

use crate::{LinearSolver, Matrix, Scalar, Vector};
use rumoca_solver::fmi_me::numerical_observation::{
    AdapterWriter, SettingField, SettingValue, SettingsStage,
};

const METHOD: &str = "diffsol-bdf";

#[cfg(test)]
mod tests;
#[cfg(test)]
mod work_counts_tests;

type RhsFn = Box<dyn Fn(&Vector, &Vector, Scalar, &mut Vector)>;
type JacobianFn = Box<dyn Fn(&Vector, &Vector, Scalar, &Vector, &mut Vector)>;
type InitialFn = Box<dyn Fn(&Vector, Scalar, &mut Vector)>;
type BdfRhs = Closure<Matrix, RhsFn, JacobianFn>;
type BdfInitial = ConstantClosure<Matrix, InitialFn>;
type EmptyOperation = UnitCallable<Matrix>;
type BdfEquations = diffsol::OdeSolverEquations<
    Matrix,
    BdfRhs,
    BdfInitial,
    EmptyOperation,
    EmptyOperation,
    EmptyOperation,
    EmptyOperation,
>;
type BdfProblem = OdeSolverProblem<BdfEquations>;
type BdfNonlinear = NewtonNonlinearSolver<Matrix, LinearSolver, BacktrackingLineSearch<Vector>>;
type BdfDenseMatrix = <Vector as DefaultDenseMatrix>::M;
type BdfSolver<'problem> = diffsol::Bdf<
    'problem,
    BdfEquations,
    BdfNonlinear,
    BdfDenseMatrix,
    diffsol::NoAug<BdfEquations>,
>;

self_cell!(
    /// One owned Diffsol problem and the BDF method that borrows it.
    ///
    /// Diffsol intentionally lends a problem to its method. Keeping the pair in
    /// a safe self-referential cell preserves multistep history across host
    /// calls without leaking the problem or manufacturing a `'static` borrow.
    struct BdfCell {
        owner: BdfProblem,

        #[not_covariant]
        dependent: BdfSolver,
    }
);

/// Build the Diffsol numerical plugin accepted by the common FMI ME host.
///
/// No Diffsol-specific type crosses the returned trait-object boundary.
#[must_use]
pub fn model_exchange_integrator(
    setup: MeNumericalSetup,
) -> Box<dyn MeIntegratorBackend + 'static> {
    model_exchange_integrator_with_observation(setup, None)
}

/// Construct the same numerical method with an optional write-only settings endpoint.
#[must_use]
pub fn model_exchange_integrator_with_observation(
    setup: MeNumericalSetup,
    observation: Option<AdapterWriter>,
) -> Box<dyn MeIntegratorBackend + 'static> {
    model_exchange_integrator_with_work_counts(setup, observation, None)
}

/// Construct the same numerical method, also publishing its running work totals
/// to `work` (measurement only; see `rumoca_solver::fmi_me::work_counts`).
#[must_use]
pub fn model_exchange_integrator_with_work_counts(
    setup: MeNumericalSetup,
    observation: Option<AdapterWriter>,
    work: Option<MeWorkCountsSink>,
) -> Box<dyn MeIntegratorBackend + 'static> {
    Box::new(DiffsolBdfIntegrator::new(setup, observation, work))
}

/// Host evaluations this backend asked for, kept across method rebuilds.
#[derive(Default)]
struct HostCalls {
    rhs: Rc<Cell<u64>>,
    jacobian_products: Rc<Cell<u64>>,
}

/// One run's totals. Diffsol's statistics restart with every method, and the
/// backend builds a new method at each (re)initialization, so the statistics of
/// replaced methods are kept here; host calls are counted across all of them.
#[derive(Default)]
struct WorkTotals {
    replaced: MeWorkCounts,
    calls: HostCalls,
}

impl WorkTotals {
    /// The current method is about to be replaced: keep what it did.
    fn replace_method(&mut self, current: MeWorkCounts) {
        self.replaced = self.replaced.plus(current);
    }

    /// The run so far, given the current method's statistics.
    fn total(&self, current: MeWorkCounts) -> MeWorkCounts {
        self.replaced.plus(current).plus(MeWorkCounts {
            rhs_evaluations: self.calls.rhs.get(),
            jacobian_products: self.calls.jacobian_products.get(),
            ..MeWorkCounts::default()
        })
    }
}

/// Diffsol's statistics for one method as work counts. Diffsol rejects an
/// attempt either at the error test or when its Newton solve fails.
fn counts_of(stats: &diffsol::ode_solver::bdf::BdfStatistics) -> MeWorkCounts {
    let count = |value: usize| u64::try_from(value).unwrap_or(u64::MAX);
    MeWorkCounts {
        steps: count(stats.number_of_steps),
        rejected_steps: count(stats.number_of_error_test_failures)
            .saturating_add(count(stats.number_of_nonlinear_solver_fails)),
        factorizations: count(stats.number_of_linear_solver_setups),
        newton_iterations: count(stats.number_of_nonlinear_solver_iterations),
        newton_failures: count(stats.number_of_nonlinear_solver_fails),
        ..MeWorkCounts::default()
    }
}

struct DiffsolBdfIntegrator {
    setup: MeNumericalSetup,
    observation: Option<AdapterWriter>,
    derivatives: Option<Rc<MeDerivativeHandle>>,
    solver: Option<BdfCell>,
    accepted_interval: Option<AcceptedInterval>,
    work: Option<MeWorkCountsSink>,
    totals: WorkTotals,
}

impl DiffsolBdfIntegrator {
    fn new(
        setup: MeNumericalSetup,
        observation: Option<AdapterWriter>,
        work: Option<MeWorkCountsSink>,
    ) -> Self {
        Self {
            setup,
            observation,
            derivatives: None,
            solver: None,
            accepted_interval: None,
            work,
            totals: WorkTotals::default(),
        }
    }

    /// Diffsol's own statistics for the current method (zeros before the first).
    fn method_counts(&self) -> MeWorkCounts {
        self.solver
            .as_ref()
            .map_or_else(MeWorkCounts::default, |solver| {
                solver.with_dependent(|_, method| counts_of(method.get_statistics()))
            })
    }

    /// Publish the run's totals so far, if the owner asked for them.
    fn publish_work(&self) {
        if let Some(work) = &self.work {
            work.set(self.totals.total(self.method_counts()));
        }
    }

    fn count_rhs(&self) {
        let rhs = &self.totals.calls.rhs;
        rhs.set(rhs.get().saturating_add(1));
    }

    fn rebuild(
        &mut self,
        point: &MeContinuousPoint,
        derivatives: Rc<MeDerivativeHandle>,
        failure: MeNumericalFailure,
    ) -> Result<(), MeIntegrationError> {
        self.require_width(point, derivatives.as_ref(), failure)?;
        let absolute_tolerances = scaled_absolute_tolerances(&self.setup)?;
        if let Some(observation) = &self.observation {
            record_diffsol_settings(
                observation,
                SettingsStage::Requested,
                &[
                    self.setup.relative_tolerance(),
                    self.setup.initial_step_hint().unwrap_or(1.0e-3),
                ],
                &absolute_tolerances,
            );
        }
        let problem = build_problem(
            point,
            Rc::clone(&derivatives),
            self.setup.relative_tolerance(),
            absolute_tolerances,
            self.setup.initial_step_hint().unwrap_or(1.0e-3),
            self.observation.as_ref(),
            &self.totals.calls,
        )?;
        self.count_rhs();
        let initial_derivatives = derivatives
            .derivatives(point.time(), point.states())
            .map_err(MeIntegrationError::from)?;
        let state = initial_state(&problem, point, &initial_derivatives, failure)?;
        let solver = BdfCell::try_new(problem, move |owned| {
            diffsol::Bdf::new(
                owned,
                state,
                NewtonNonlinearSolver::new(
                    LinearSolver::default(),
                    BacktrackingLineSearch::default(),
                ),
            )
            .map_err(|error| numerical(failure, error))
        })?;
        if derivatives.has_failed() {
            return Err(MeIntegrationError::DerivativeRefused);
        }
        self.derivatives = Some(derivatives);
        self.totals.replace_method(self.method_counts());
        self.solver = Some(solver);
        self.accepted_interval = None;
        self.publish_work();
        if let Some(observation) = &self.observation {
            observation.initialized();
        }
        Ok(())
    }

    fn require_width(
        &self,
        point: &MeContinuousPoint,
        derivatives: &MeDerivativeHandle,
        failure: MeNumericalFailure,
    ) -> Result<(), MeIntegrationError> {
        let width = self.setup.state_nominals().len();
        if point.width() == width && derivatives.state_count() == width {
            return Ok(());
        }
        Err(MeIntegrationError::numerical(
            METHOD,
            failure,
            format!(
                "numerical setup has width {width}, point has width {}, and derivative source has width {}",
                point.width(),
                derivatives.state_count()
            ),
        ))
    }

    fn require_solver(&self) -> Result<&BdfCell, MeIntegrationError> {
        self.solver.as_ref().ok_or_else(|| {
            MeIntegrationError::numerical(
                METHOD,
                MeNumericalFailure::Construction,
                "the host has not initialized the BDF problem",
            )
        })
    }

    fn require_solver_mut(&mut self) -> Result<&mut BdfCell, MeIntegrationError> {
        self.solver.as_mut().ok_or_else(|| {
            MeIntegrationError::numerical(
                METHOD,
                MeNumericalFailure::Construction,
                "the host has not initialized the BDF problem",
            )
        })
    }

    fn require_current_point(&self, request: &MeAdvanceRequest) -> Result<(), MeIntegrationError> {
        let solver = self.require_solver()?;
        solver.with_dependent(|_, method| {
            let state = method.state();
            if state.t.to_bits() != request.current().time().to_bits()
                || state.y.as_slice() != request.current().states()
            {
                return Err(MeIntegrationError::numerical(
                    METHOD,
                    MeNumericalFailure::AdvanceExhausted,
                    "the retained BDF history does not start at the host-issued current point",
                ));
            }
            Ok(())
        })
    }

    fn reset_in_place(
        &mut self,
        point: &MeContinuousPoint,
        derivatives: Rc<MeDerivativeHandle>,
    ) -> Result<(), MeIntegrationError> {
        self.require_width(point, derivatives.as_ref(), MeNumericalFailure::Reset)?;
        if let (Some(observation), Some(solver)) = (&self.observation, &self.solver) {
            let problem = solver.borrow_owner();
            record_diffsol_settings(
                observation,
                SettingsStage::RetainedAfterReset,
                &[problem.rtol, problem.h0],
                problem.atol.as_slice(),
            );
        }
        self.count_rhs();
        let values = derivatives
            .derivatives(point.time(), point.states())
            .map_err(MeIntegrationError::from)?;
        self.require_solver_mut()?
            .with_dependent_mut(|problem, method| {
                let mut fresh = BdfState::<Vector>::new_without_initialise(problem)
                    .map_err(|error| numerical(MeNumericalFailure::Reset, error))?;
                {
                    let state = fresh.as_mut();
                    state.y.as_mut_slice().copy_from_slice(point.states());
                    state.dy.as_mut_slice().copy_from_slice(&values);
                    *state.t = point.time();
                }
                fresh.set_step_size(problem.h0, &problem.atol, problem.rtol, &problem.eqn, 1);
                fresh
                    .set_problem(problem)
                    .map_err(|error| numerical(MeNumericalFailure::Reset, error))?;
                method.set_state(fresh);
                match method.set_stop_time(point.time()) {
                    Ok(())
                    | Err(DiffsolError::OdeSolverError(OdeSolverError::StopTimeAtCurrentTime)) => {
                        Ok(())
                    }
                    Err(error) => Err(numerical(MeNumericalFailure::Reset, error)),
                }
            })?;
        if derivatives.has_failed() {
            return Err(MeIntegrationError::DerivativeRefused);
        }
        self.derivatives = Some(derivatives);
        self.accepted_interval = None;
        Ok(())
    }
}

impl MeIntegratorBackend for DiffsolBdfIntegrator {
    fn initialize(
        &mut self,
        point: &MeContinuousPoint,
        derivatives: MeDerivativeHandle,
    ) -> Result<(), MeIntegrationError> {
        self.rebuild(
            point,
            Rc::new(derivatives),
            MeNumericalFailure::Construction,
        )
    }

    fn advance(
        &mut self,
        request: &MeAdvanceRequest,
    ) -> Result<MeStepCandidate, MeIntegrationError> {
        let result = self.advance_once(request);
        self.publish_work();
        result
    }

    fn sample(&self, time: f64, states: &mut [f64]) -> Result<(), MeIntegrationError> {
        self.sample_accepted(time, states)
    }

    fn truncate_reset(&mut self, point: &MeContinuousPoint) -> Result<(), MeIntegrationError> {
        self.truncate_reset_in_place(point)
    }
}

impl DiffsolBdfIntegrator {
    fn advance_once(
        &mut self,
        request: &MeAdvanceRequest,
    ) -> Result<MeStepCandidate, MeIntegrationError> {
        self.require_current_point(request)?;
        let latest = request.latest_accepted_time();
        let candidate = self.require_solver_mut()?.with_dependent_mut(|_, method| {
            method
                .set_stop_time(latest)
                .map_err(|error| numerical(MeNumericalFailure::AdvanceExhausted, error))?;
            let stop = method
                .step()
                .map_err(|error| numerical(MeNumericalFailure::AdvanceExhausted, error))?;
            if matches!(stop, OdeSolverStopReason::RootFound(..)) {
                return Err(MeIntegrationError::numerical(
                    METHOD,
                    MeNumericalFailure::AdvanceExhausted,
                    "Diffsol reported a root even though the numerical plugin owns no root function",
                ));
            }
            let state = method.state();
            let states = try_copy(state.y.as_slice(), "BDF accepted endpoint")?;
            if !states.iter().all(|value| value.is_finite()) {
                return Err(MeIntegrationError::numerical(
                    METHOD,
                    MeNumericalFailure::AdvanceExhausted,
                    "Diffsol accepted a non-finite endpoint",
                ));
            }
            let order = u32::try_from(method.order()).map_err(|_| {
                MeIntegrationError::numerical(
                    METHOD,
                    MeNumericalFailure::AdvanceExhausted,
                    "Diffsol reported an unrepresentable continuous-extension order",
                )
            })?;
            Ok(MeStepCandidate::new(state.t, states, order))
        })?;
        if self
            .derivatives
            .as_ref()
            .is_some_and(|derivatives| derivatives.has_failed())
        {
            return Err(MeIntegrationError::DerivativeRefused);
        }
        // A discarded trial filled its callback with NaN, which failed that
        // Newton iteration and made the method retry a smaller step; the step it
        // accepted converged on finite values, so the discard was a rejected
        // trial and is acknowledged here.
        if let Some(derivatives) = self.derivatives.as_ref() {
            derivatives.take_discard();
        }
        self.accepted_interval = Some(AcceptedInterval {
            start_time: request.current().time(),
            end_time: candidate.accepted_time(),
        });
        Ok(candidate)
    }

    fn sample_accepted(&self, time: f64, states: &mut [f64]) -> Result<(), MeIntegrationError> {
        let interval = self.accepted_interval.as_ref().ok_or_else(|| {
            MeIntegrationError::numerical(
                METHOD,
                MeNumericalFailure::Interpolation,
                "no accepted BDF interval is available",
            )
        })?;
        if states.len() != self.setup.state_nominals().len() {
            return Err(MeIntegrationError::numerical(
                METHOD,
                MeNumericalFailure::Interpolation,
                "the sampler output width differs from the initialized component width",
            ));
        }
        if !accepted_interval_contains(interval.start_time, interval.end_time, time) {
            return Err(MeIntegrationError::numerical(
                METHOD,
                MeNumericalFailure::Interpolation,
                format!(
                    "sample time {time} lies outside [{}, {}]",
                    interval.start_time, interval.end_time
                ),
            ));
        }
        // Roundoff-admitted neighbors use the native endpoint. Endpoint and
        // interior values come from the same extension, so the host can check
        // its consistency with the accepted state without an overriding copy.
        let time = time.clamp(interval.start_time, interval.end_time);
        self.require_solver()?.with_dependent(|_, method| {
            let sampled = method
                .interpolate(time)
                .map_err(|error| numerical(MeNumericalFailure::Interpolation, error))?;
            states.copy_from_slice(sampled.as_slice());
            Ok(())
        })
    }

    fn truncate_reset_in_place(
        &mut self,
        point: &MeContinuousPoint,
    ) -> Result<(), MeIntegrationError> {
        let derivatives = self.derivatives.as_ref().cloned().ok_or_else(|| {
            MeIntegrationError::numerical(
                METHOD,
                MeNumericalFailure::Reset,
                "the host has not initialized the derivative capability",
            )
        })?;
        self.reset_in_place(point, derivatives)
    }
}

struct AcceptedInterval {
    start_time: f64,
    end_time: f64,
}

fn build_problem(
    point: &MeContinuousPoint,
    derivatives: Rc<MeDerivativeHandle>,
    relative_tolerance: f64,
    absolute_tolerances: Vec<f64>,
    initial_step: f64,
    observation: Option<&AdapterWriter>,
    calls: &HostCalls,
) -> Result<BdfProblem, MeIntegrationError> {
    let initial = try_copy(point.states(), "BDF initial point")?;
    if derivatives.state_jacobian_columns().is_none() {
        return Err(numerical(
            MeNumericalFailure::Construction,
            "the component carries no certified state-Jacobian relation to color the BDF \
             Jacobian with",
        ));
    }
    let rhs_derivatives = Rc::clone(&derivatives);
    let rhs_calls = Rc::clone(&calls.rhs);
    let rhs: RhsFn = Box::new(move |state, _parameters, time, output| {
        rhs_calls.set(rhs_calls.get().saturating_add(1));
        rhs_derivatives.derivatives_into(time, state.as_slice(), output.as_mut_slice());
    });
    let jacobian_derivatives = derivatives;
    let probing = Rc::new(Cell::new(true));
    let jacobian_probe = Rc::clone(&probing);
    let jacobian_products = Rc::clone(&calls.jacobian_products);
    // Diffsol finds the Jacobian's nonzeros by probing the action with one
    // seeded column at a time. The probe answers from the component's
    // certified state-Jacobian relation (Solve IR), so the coloring is as
    // sparse as the model and this backend derives no structure itself.
    let jacobian: JacobianFn = Box::new(move |state, _parameters, time, seed, output| {
        if jacobian_probe.get() {
            probe_pattern(
                jacobian_derivatives
                    .state_jacobian_columns()
                    .unwrap_or_default(),
                seed.as_slice(),
                output.as_mut_slice(),
            );
            return;
        }
        jacobian_products.set(jacobian_products.get().saturating_add(1));
        jacobian_derivatives.solver_jacobian_action_into(
            time,
            state.as_slice(),
            seed.as_slice(),
            output.as_mut_slice(),
        );
    });
    let initialize: InitialFn = Box::new(move |_parameters, _time, output| {
        output.as_mut_slice().copy_from_slice(&initial);
    });
    if let Some(observation) = observation {
        record_diffsol_settings(
            observation,
            SettingsStage::ConstructionStarted,
            &[relative_tolerance, initial_step],
            &absolute_tolerances,
        );
    }
    let mut problem = OdeBuilder::<Matrix>::new()
        .t0(point.time())
        .h0(initial_step)
        .rtol(relative_tolerance)
        .atol(absolute_tolerances)
        .p(Vec::new())
        .rhs_implicit(rhs, jacobian)
        .init(initialize, point.width())
        .build()
        .map_err(|error| numerical(MeNumericalFailure::Construction, error));
    if let Ok(problem) = problem.as_mut() {
        problem.ode_options.min_timestep = scaled_step_floor(point.time(), initial_step);
        // A clock event starts a fresh first-order table even on a smooth
        // segment. Allow the controller to grow out of its startup steps
        // within that segment. Every proposal still goes through both the
        // endpoint error and continuous extension defect checks.
        problem.ode_options.max_timestep_growth = Some(5.0);
        if let Some(observation) = observation {
            record_diffsol_settings(
                observation,
                SettingsStage::Constructed,
                &[problem.rtol, problem.h0],
                problem.atol.as_slice(),
            );
        }
    }
    probing.set(false);
    problem
}

/// The structural Jacobian action the sparsity probe observes: each seeded
/// column reaches the rows `columns` lists for it, so a NaN seed marks exactly
/// the relation's rows.
fn probe_pattern(columns: &[Vec<usize>], seed: &[f64], output: &mut [f64]) {
    output.fill(0.0);
    for (column, value) in seed.iter().copied().enumerate() {
        if value == 0.0 {
            continue;
        }
        for &row in columns.get(column).map_or(&[][..], Vec::as_slice) {
            output[row] += value.abs();
        }
    }
}

/// diffsol's absolute minimum step.
const ABSOLUTE_STEP_FLOOR: f64 = 1e-13;

/// The smallest step BDF may take from `time`: diffsol's absolute floor,
/// lowered to what the time coordinate can still resolve. A nanosecond-scale
/// circuit needs first steps far below `1e-13` and failed at its start under
/// the absolute floor although every step it takes is resolvable. The floor
/// never drops below twice the host's accepted-step roundoff at `time`, so a
/// step the solver may still take is one the host accepts as progress, and
/// four units of roundoff in the requested first step bound it from below
/// where `time` is zero (the DASSL `hmin` rule).
fn scaled_step_floor(time: f64, initial_step: f64) -> f64 {
    (2.0 * accepted_step_roundoff(time, 0.0))
        .max(4.0 * f64::EPSILON * initial_step.abs())
        .min(ABSOLUTE_STEP_FLOOR)
}

fn initial_state(
    problem: &BdfProblem,
    point: &MeContinuousPoint,
    derivatives: &[f64],
    failure: MeNumericalFailure,
) -> Result<BdfState<Vector>, MeIntegrationError> {
    let mut state = BdfState::<Vector>::new_without_initialise(problem)
        .map_err(|error| numerical(failure, error))?;
    {
        let values = state.as_mut();
        values.y.as_mut_slice().copy_from_slice(point.states());
        values.dy.as_mut_slice().copy_from_slice(derivatives);
        *values.t = point.time();
    }
    state.set_step_size(problem.h0, &problem.atol, problem.rtol, &problem.eqn, 1);
    Ok(state)
}

fn try_copy(source: &[f64], context: &'static str) -> Result<Vec<f64>, MeIntegrationError> {
    let mut values = Vec::new();
    values
        .try_reserve_exact(source.len())
        .map_err(|_| MeIntegrationError::Allocation {
            context,
            entries: source.len(),
        })?;
    values.extend_from_slice(source);
    Ok(values)
}

fn scaled_absolute_tolerances(setup: &MeNumericalSetup) -> Result<Vec<f64>, MeIntegrationError> {
    let nominals = setup.state_nominals();
    let mut tolerances = Vec::new();
    tolerances
        .try_reserve_exact(nominals.len())
        .map_err(|_| MeIntegrationError::Allocation {
            context: "BDF absolute tolerances",
            entries: nominals.len(),
        })?;
    let absolute_tolerance = setup.absolute_tolerance();
    tolerances.extend(
        nominals
            .iter()
            .map(|nominal| (absolute_tolerance * nominal).clamp(f64::MIN_POSITIVE, f64::MAX)),
    );
    Ok(tolerances)
}

fn numerical(category: MeNumericalFailure, error: impl std::fmt::Display) -> MeIntegrationError {
    MeIntegrationError::numerical(METHOD, category, error.to_string())
}

/// BDF owns the schema: two scalar cells (rtol, initial step), then all actual
/// per-state absolute tolerances. The neutral record never assumes that shape.
fn record_diffsol_settings(
    observation: &AdapterWriter,
    stage: SettingsStage,
    scalars: &[f64; 2],
    absolute_tolerances: &[f64],
) {
    observation.backend_values(
        stage,
        rumoca_solver::NumericalBackend::Bdf,
        1,
        scalars,
        absolute_tolerances,
    );
    observation.setting(
        stage,
        SettingField::RelativeTolerance,
        SettingValue::Known(&scalars[..1]),
    );
    observation.setting(
        stage,
        SettingField::InitialStep,
        SettingValue::Known(&scalars[1..]),
    );
    // The problem uses its complete per-state vector (backend tag 1), not
    // a retained scalar tolerance. The scalar request stays host-owned.
    observation.setting(
        stage,
        SettingField::ScalarAbsoluteTolerance,
        SettingValue::NotApplicable,
    );
    observation.setting(
        stage,
        SettingField::StateAbsoluteTolerances,
        SettingValue::Known(absolute_tolerances),
    );
    // Diffsol stores scaled tolerances, not a separate nominal vector. The
    // host's complete issued nominals remain in the distinct setup record.
    observation.setting(
        stage,
        SettingField::StateNominals,
        SettingValue::NotApplicable,
    );
}
