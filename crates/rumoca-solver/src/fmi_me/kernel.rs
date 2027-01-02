use std::{
    cell::{OnceCell, RefCell},
    rc::Rc,
};

mod chart_switch;
mod committed_seed;
mod component;
mod dynamic_chart;
mod event_boundary;
mod input_transaction;
#[cfg(all(test, feature = "native-wasm"))]
pub(in crate::fmi_me) use component::fail_initialization_entry;
pub(in crate::fmi_me) use input_transaction::AcceptedInputWrite;
#[cfg(test)]
pub(in crate::fmi_me) use input_transaction::fail_input_restore;
#[cfg(test)]
pub(in crate::fmi_me) use input_transaction::snapshot_count;
#[cfg(feature = "native-wasm")]
mod native_typed;
mod solver_guess;

#[cfg(feature = "native-wasm")]
pub use native_typed::{MePendingNativeComponent, MePendingNativeState};

use super::finite::FiniteValues;
use super::integrator::reached_event_time;
use super::lifecycle::{MeLifecycle, MeLifecycleCommand, MeLifecycleViolation, MeState};
use super::{
    MeCompletedIntegratorStep, MeDiscreteStates, MeError, MeEventCause, MeEventEntry, MeEventStop,
    MeFloat64Backing, MeFmuState, MeInstanceConfig, MeModelDescription, MeModelSource,
    MeObservation, MeStage, MeTime, MeValueRef, advance_states_to_event_probe,
};
#[cfg(test)]
use super::{MeIndicatorCrossing, MeOutputSeries};
use crate::numerics::root_scan;
use crate::runtime::pre_params::clear_scheduled_root_relation_memory;
use crate::runtime::schedule::{RuntimeEventStop, ScheduledEventConsumption, SolveStopSchedule};
#[cfg(test)]
use crate::runtime::solve_ops::root_crossings_with_relation_memory;
use crate::runtime::solve_ops::{
    EventActionOutcome, EventPreMode, RootCrossing, convert_variable_meta, runtime_values_changed,
    write_observation_clock_activation_params,
};
use crate::runtime::solve_runtime::{
    AlgebraicLinearization, AlgebraicSettle, EventUpdateRowFilter, InitialEventObservation,
    OwnedParameterObservations, ParameterObservationStamp, ProjectedEventUpdateInput,
    ProjectedInitialEventInput, SolveRuntime, SolveRuntimeSnapshot,
};
use crate::runtime::time::time_match_with_tol;
use crate::solver::{SimTermination, SimVariableMeta};
use crate::timeline;
use rumoca_ir_solve::fmi::FmiIndicatorPlan;

/// Residual tolerance for the component's internal algebraic refresh.
const ALGEBRAIC_REFRESH_TOL: f64 =
    rumoca_eval_solve::projection_policy::ALGEBRAIC_REFRESH_TOLERANCE;
/// Iteration ceiling for the component's internal algebraic/event fixed points.
const UPDATE_MAX_ITERS: usize = rumoca_eval_solve::projection_policy::ALGEBRAIC_REFRESH_MAX_ITERS;

/// The values of one coordinate vector (parameters or solver-y), shared by
/// the component, its caches and its event-entry snapshots until one writes.
type SharedCoordinates = Rc<Vec<f64>>;

#[derive(Clone, Copy)]
enum JacobianActionProfile {
    Directional,
    FiniteModelJacobian,
}

#[derive(Clone)]
struct CachedDerivative {
    time: f64,
    state: Vec<f64>,
    derivative: Vec<f64>,
}

#[derive(Clone)]
struct CachedRootConditions {
    time: f64,
    state: Vec<f64>,
    parameters: SharedCoordinates,
    values: Vec<f64>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum SettledCoordinateKind {
    Derivative,
    Algebraic,
}

struct SettledIndicatorCoordinate {
    kind: SettledCoordinateKind,
    values: Vec<f64>,
}

/// Where a settled coordinate is held.
#[derive(Clone)]
enum SettledValues {
    /// A copy, for an algebraic settle the warm start later moves away from.
    Owned(Vec<f64>),
    /// The kernel's solver guess as `writes` left it: a derivative refresh
    /// settles there in place. A snapshot keeps this only while it is current
    /// and restores it against the guess it restores.
    Guess { writes: u64 },
}

#[derive(Clone)]
struct CachedContinuousLinearization {
    kind: SettledCoordinateKind,
    values: SettledValues,
    time: f64,
    state: Vec<f64>,
    parameters: SharedCoordinates,
}

impl CachedContinuousLinearization {
    fn matches(&self, time: f64, state: &[f64], parameters: &[f64]) -> bool {
        self.time.to_bits() == time.to_bits()
            && state_values_match(&self.state, state)
            && state_values_match(&self.parameters, parameters)
    }
}

#[derive(Clone, Copy)]
struct MeAlgebraicProjectionPolicy {
    tolerance: f64,
    settle: AlgebraicSettle,
    manifold: ManifoldAction,
}

#[derive(Clone, Copy)]
enum ManifoldAction {
    CertifyInitial,
    CorrectContinuous,
}

impl ManifoldAction {
    fn apply(
        self,
        runtime: &SolveRuntime,
        y: &mut [f64],
        p: &[f64],
        t: f64,
        tol: f64,
    ) -> Result<(), crate::runtime::solve_ops::RuntimeSolveError> {
        match self {
            Self::CertifyInitial => runtime.certify_state_manifold(y, p, t, tol),
            Self::CorrectContinuous => runtime.project_state_manifold(y, p, t, tol).map(|_| ()),
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum StateTimeCoincidence {
    None,
    Unconsumed,
    Consumed,
}

impl StateTimeCoincidence {
    fn is_some(self) -> bool {
        !matches!(self, Self::None)
    }

    fn is_consumed(self) -> bool {
        matches!(self, Self::Consumed)
    }
}

/// Only the two work vectors can survive a trace read. The component brand,
/// parameter stamp and observation time always come from the next observation.
#[derive(Default)]
pub(super) struct ObservationBuffers {
    solver_y: Vec<f64>,
    parameters: Vec<f64>,
}

impl From<MeObservation> for ObservationBuffers {
    fn from(value: MeObservation) -> Self {
        Self {
            solver_y: value.solver_y,
            parameters: value.parameters,
        }
    }
}

/// A pre-callback snapshot usable only if the completed step requested an
/// event. The linked component can omit the copy when the callback cannot
/// return that result. The session never sees the component's event sources.
pub(super) struct StepEventSnapshot(Option<Box<MeFmuState>>);

impl StepEventSnapshot {
    pub(super) fn capture(component: &SolveMeKernel) -> Result<Self, MeError> {
        let saved = if component.can_request_step_event() {
            Some(Box::new(component.fmu_state()?))
        } else {
            None
        };
        Ok(Self(saved))
    }

    pub(super) fn at_event(&self) -> Result<&MeFmuState, MeError> {
        self.0
            .as_deref()
            .ok_or_else(|| contract("step event without a pre-callback snapshot"))
    }
}

/// The one projection of a checked `SolveModel` into an FMI 3 ME component.
///
/// Every field below used to live in a backend. They are private here because
/// SPEC_0038 forbids integrators from reaching Solve rows, layouts, opcodes,
/// events, or runtime objects: the only way in is [`SolveMeKernel`].
pub struct SolveMeKernel {
    /// The active continuous basis. For a model with no folding first-integral
    /// group this is the only basis and never changes; a chart-bearing model
    /// swaps this pointer to `reduced_chart_runtimes[active_chart]` when the
    /// completed-step detector requests a basis change.
    runtime: Rc<ActiveRuntime>,
    scoped_event_history: bool,
    #[cfg(feature = "native-wasm")]
    native_transport: Option<RefCell<rumoca_exec_wasm::NativeTransport>>,
    /// The runtime-executable image of every reduced state selection chart, and
    /// the geometry the detector and the basis transition need. `None` for every
    /// model without a folding first-integral group, keeping that path inert.
    reduced_charts: Option<dynamic_chart::ReducedChartRuntimes>,
    /// The index of the active chart within `reduced_charts`. Always zero (the
    /// primary basis) when `reduced_charts` is `None`.
    active_chart: usize,
    /// The active chart's keep reference: its conditioning when it became
    /// active. `None` while the primary basis is active, whose reference is its
    /// construction conditioning.
    active_reference: Option<f64>,
    /// A completed step's request to transfer to a better-conditioned chart,
    /// applied atomically in the following Event-Mode transition.
    pending_basis_change: Option<dynamic_chart::PendingBasisChange>,
    /// The FMI event-indicator table, resolved once at instantiation.
    indicator_plan: FmiIndicatorPlan,
    /// The component's root-location rules (SPEC_0044 ME-EVENT-004).
    root_location: rumoca_ir_solve::fmi::RootLocationPlan,
    instance_brand: Rc<()>,
    instance_name: std::sync::Arc<str>,
    lifecycle: MeLifecycle,

    /// FMI `tolerance`.
    tolerance: f64,
    /// FMI `stopTime`.
    stop_time: f64,
    /// The time `fmi3SetTime` last set.
    time: f64,
    /// The event instant the integrator is stepping toward, if any.
    event_boundary: Option<f64>,
    /// The evaluation time that represents the right limit of the last event.
    post_event_eval_time: Option<f64>,
    /// The component time the right limit above belongs to.
    event_anchor_time: f64,

    states: Vec<f64>,
    // Callback caches and event-entry snapshots retain this exact version.
    // Every writer obtains its own mutable coordinate with Rc::make_mut.
    params: SharedCoordinates,
    parameter_observations: OwnedParameterObservations,
    state_count: usize,

    stop_schedule: SolveStopSchedule,
    pending_event_entry: Option<MeEventEntry>,
    last_event_entry: Option<MeEventEntry>,
    pending_event_stop: Option<(f64, RuntimeEventStop)>,
    advance_state_to_event_right_limit: bool,
    state_time_coincidence: StateTimeCoincidence,
    initial_event_pending: bool,
    pending_root_crossings: Vec<RootCrossing>,
    /// FMI event-indicator domains frozen at the previous completed point.
    /// `true` is `z > 0`; `false` is FMI's `z <= 0` domain.
    frozen_indicator_positive: Vec<bool>,
    pending_event_pre_y: Option<SharedCoordinates>,
    pending_event_pre_p: Option<SharedCoordinates>,
    /// The checked event-left point (time, states) of a located root. The
    /// event entry reads pre(y) there only when the application-point read
    /// fails (an arm read past its relation's crossing). Taken by the next
    /// event entry.
    event_entry_left: Option<(f64, Vec<f64>)>,
    boundary_event_pre_y: Option<SharedCoordinates>,
    boundary_event_pre_p: Option<SharedCoordinates>,

    solver_y_guess: solver_guess::SolverGuess,
    committed_seed: RefCell<Option<committed_seed::CommittedSeed>>,
    /// Who orders this instance's evaluations (Solve IR `RefreshExecutor`).
    refresh_executor: rumoca_ir_solve::RefreshExecutor,
    /// Indicator working storage sized once from [`FmiIndicatorPlan`], so an
    /// indicator read reserves nothing proportional to the model.
    indicator_root_scratch: RefCell<Vec<f64>>,
    indicator_deadline_scratch: RefCell<Vec<f64>>,
    indicator_value_scratch: Vec<f64>,
    indicator_domain_scratch: Vec<bool>,
    // Each delay query replaces both buffers from the live inputs before
    // reading them. The runtime snapshot owns the committed delay history.
    delay_params_scratch: RefCell<Vec<f64>>,
    delay_solver_y_scratch: RefCell<Vec<f64>>,
    derivative_cache: RefCell<Option<CachedDerivative>>,
    root_cache: RefCell<Option<CachedRootConditions>>,
    continuous_linearization_cache: RefCell<Option<CachedContinuousLinearization>>,

    initial_observations: Rc<[MeObservation]>,
    max_step_duration_value_reference: Option<u32>,
    last_projection_changed: bool,
    termination: Option<SimTermination>,
    visible_report: OnceCell<(Vec<String>, Vec<SimVariableMeta>)>,
    /// The settled full solver vector `exit_initialization_mode` produced, so
    /// the initial `update_discrete_states` continues from the same vector
    /// instead of rebuilding one.
    settled_initialization_y: Option<Vec<f64>>,
}

/// Complete continuation state captured by `fmi3GetFMUState`.
///
/// This stays opaque outside the component implementation so a host cannot
/// synthesize a state that bypasses lifecycle or buffer invariants.
#[derive(Clone)]
pub(crate) struct MeKernelSnapshot {
    #[cfg(feature = "native-wasm")]
    native_transport: Option<rumoca_exec_wasm::NativeTransportSnapshot>,
    lifecycle: MeState,
    stop_time: f64,
    time: f64,
    event_boundary: Option<f64>,
    post_event_eval_time: Option<f64>,
    event_anchor_time: f64,
    states: Vec<f64>,
    params: SharedCoordinates,
    stop_schedule: SolveStopSchedule,
    pending_event_entry: Option<MeEventEntry>,
    last_event_entry: Option<MeEventEntry>,
    pending_event_stop: Option<(f64, RuntimeEventStop)>,
    advance_state_to_event_right_limit: bool,
    state_time_coincidence: StateTimeCoincidence,
    initial_event_pending: bool,
    pending_root_crossings: Vec<RootCrossing>,
    frozen_indicator_positive: Vec<bool>,
    pending_event_pre_y: Option<SharedCoordinates>,
    pending_event_pre_p: Option<SharedCoordinates>,
    event_entry_left: Option<(f64, Vec<f64>)>,
    boundary_event_pre_y: Option<SharedCoordinates>,
    boundary_event_pre_p: Option<SharedCoordinates>,
    solver_y_guess: SharedCoordinates,
    committed_seed: Option<committed_seed::CommittedSeed>,
    derivative_cache: Option<CachedDerivative>,
    root_cache: Option<CachedRootConditions>,
    continuous_linearization_cache: Option<CachedContinuousLinearization>,
    initial_observations: Rc<[MeObservation]>,
    last_projection_changed: bool,
    termination: Option<SimTermination>,
    settled_initialization_y: Option<Vec<f64>>,
    active_chart: usize,
    active_reference: Option<f64>,
    pending_basis_change: Option<dynamic_chart::PendingBasisChange>,
    /// One snapshot per reduced-chart runtime, in chart index order; a single
    /// entry for a model with no folding first-integral group.
    runtimes: Vec<Option<SolveRuntimeSnapshot>>,
}

pub(super) fn event_right_limit_state_derivatives(
    runtime: &SolveRuntime,
    retained_solver_y: &[f64],
    time: f64,
    states: &[f64],
    params: &[f64],
    settle: AlgebraicSettle,
) -> Result<Vec<f64>, crate::runtime::solve_ops::RuntimeSolveError> {
    let mut solver_y_guess = retained_solver_y.to_vec();
    runtime.eval_state_derivatives_with_guess(
        time,
        states,
        params,
        &mut solver_y_guess,
        settle.tol,
        settle.max_iters,
    )
}

/// One active basis and its assertion eligibility, resolved together.
struct ActiveRuntime {
    solve: SolveRuntime,
    observes_accepted_step_assertions: bool,
}

impl ActiveRuntime {
    fn new(solve: SolveRuntime) -> Self {
        Self {
            observes_accepted_step_assertions: solve.observes_scalar_accepted_step_assertions(),
            solve,
        }
    }
}

impl std::ops::Deref for ActiveRuntime {
    type Target = SolveRuntime;

    fn deref(&self) -> &Self::Target {
        &self.solve
    }
}

impl SolveMeKernel {
    pub(in crate::fmi_me) fn trial_fault_message(
        &self,
        code: rumoca_ir_solve::SolveTrialFaultCode,
    ) -> Option<String> {
        self.runtime.trial_fault_message(code)
    }

    pub(super) fn instance_configuration(&self) -> MeInstanceConfig {
        MeInstanceConfig {
            instance_name: self.instance_name.clone(),
            tolerance: self.tolerance,
            start_time: self.time,
            stop_time: self.stop_time,
            executor: self.refresh_executor,
            model_jacobian_request: self.runtime.model_state_jacobian_request(),
        }
    }

    pub(super) fn has_native_resource(&self) -> bool {
        #[cfg(feature = "native-wasm")]
        {
            self.native_transport.is_some()
        }
        #[cfg(not(feature = "native-wasm"))]
        {
            false
        }
    }

    #[cfg(feature = "native-wasm")]
    pub(super) fn native_start_time(&self) -> Option<f64> {
        self.native_transport.as_ref().and_then(|transport| {
            transport
                .borrow()
                .product()
                .inputs()
                .root()
                .resolved_start_time()
        })
    }

    pub(super) fn initialization_state(&self) -> MeState {
        self.lifecycle.state()
    }

    /// The component's root-location rules.
    pub(crate) const fn root_location(&self) -> &rumoca_ir_solve::fmi::RootLocationPlan {
        &self.root_location
    }

    pub(crate) fn continuous_state_count(&self) -> usize {
        self.state_count
    }

    pub(in crate::fmi_me) fn source_model(&self) -> &rumoca_ir_solve::SolveModel {
        self.runtime.model()
    }
    pub(crate) fn event_indicator_count(&self) -> usize {
        self.indicator_plan.len()
    }
    pub(crate) fn needs_completed_integrator_step(&self) -> bool {
        true
    }

    #[cfg(test)]
    pub(crate) fn visible_report_is_materialized(&self) -> bool {
        self.visible_report.get().is_some()
    }

    pub(crate) fn model_description(&self) -> MeModelDescription<'_> {
        let (names, metadata) = self.visible_report.get_or_init(|| {
            (
                self.runtime.model().visible_names(),
                convert_variable_meta(&self.runtime.model().visible_metadata()),
            )
        });
        MeModelDescription {
            continuous_state_count: self.state_count,
            event_indicator_count: self.indicator_plan.len(),
            // The linked kernel commits accepted-point history and invalidates
            // component caches here. Discrete-delay models need this even when
            // they have no continuous delay channel, so the current component
            // profile honestly requires the call for every model.
            needs_completed_integrator_step: true,
            output_names: names,
            input_names: self
                .runtime
                .model()
                .problem
                .solve_layout
                .input_scalar_names(),
            output_meta: metadata,
        }
    }

    pub(crate) fn get_nominals_of_continuous_states(
        &self,
        nominals: &mut [f64],
    ) -> Result<(), MeError> {
        if nominals.len() != self.state_count {
            return Err(contract(format!(
                "nominal buffer has {} entries for {} continuous states",
                nominals.len(),
                self.state_count
            )));
        }
        for (index, slot) in nominals.iter_mut().enumerate() {
            *slot = self.active_state_nominal(index);
        }
        Ok(())
    }

    #[cfg(test)]
    pub(crate) fn value_reference(&self, name: &str) -> Option<MeValueRef> {
        self.input_value_reference(name).flatten()
    }

    /// The Float64 reference of declared input `name` from one name lookup:
    /// `None` when `name` is not a declared input, `Some(None)` when it is
    /// declared but has no Float64 reference.
    pub(crate) fn input_value_reference(&self, name: &str) -> Option<Option<MeValueRef>> {
        let index = self
            .runtime
            .model()
            .problem
            .solve_layout
            .input_parameter_index(name)?;
        Some(
            Some(index)
                .filter(|&index| {
                    #[cfg(feature = "native-wasm")]
                    {
                        self.native_parameter_is_real(index)
                    }
                    #[cfg(not(feature = "native-wasm"))]
                    {
                        let _ = index;
                        true
                    }
                })
                .map(|index| MeValueRef {
                    backing: MeFloat64Backing::InputParameter(index),
                    instance_brand: Rc::clone(&self.instance_brand),
                }),
        )
    }

    pub(crate) fn max_step_duration_value_reference(&self) -> Option<MeValueRef> {
        self.max_step_duration_value_reference
            .map(|value_reference| MeValueRef {
                backing: MeFloat64Backing::MaxStepDuration(value_reference),
                instance_brand: Rc::clone(&self.instance_brand),
            })
    }

    pub fn enter_configuration_mode(&mut self) -> Result<(), MeError> {
        self.require_lifecycle_transition(MeLifecycleCommand::EnterConfigurationMode)?;
        self.commit_lifecycle_transition(MeLifecycleCommand::EnterConfigurationMode)
    }

    pub fn exit_configuration_mode(&mut self) -> Result<(), MeError> {
        self.require_lifecycle_transition(MeLifecycleCommand::ExitConfigurationMode)?;
        self.commit_lifecycle_transition(MeLifecycleCommand::ExitConfigurationMode)
    }

    pub(crate) fn enter_initialization_mode(&mut self) -> Result<(), MeError> {
        self.require_lifecycle_transition(MeLifecycleCommand::EnterInitializationMode)
            .and_then(|()| self.enter_initialization_mode_inner())
            .and_then(|()| {
                self.commit_lifecycle_transition(MeLifecycleCommand::EnterInitializationMode)
            })
            .map_err(|error| error.at_stage(MeStage::Initialization))
    }

    pub(crate) fn exit_initialization_mode(&mut self) -> Result<(), MeError> {
        self.require_lifecycle_transition(MeLifecycleCommand::ExitInitializationMode)
            .and_then(|()| self.exit_initialization_mode_inner())
            .and_then(|()| {
                self.commit_lifecycle_transition(MeLifecycleCommand::ExitInitializationMode)
            })
            .map_err(|error| error.at_stage(MeStage::Initialization))
    }

    pub(crate) fn enter_event_mode(&mut self, entry: MeEventEntry) -> Result<(), MeError> {
        self.require_lifecycle_transition(MeLifecycleCommand::EnterEventMode)
            .map_err(|error| error.at_stage(MeStage::EventIteration))?;
        validate_event_entry(entry, self.tolerance)
            .map_err(|error| error.at_stage(MeStage::EventIteration))?;
        if entry.cause == MeEventCause::InputEvent {
            // Inputs are still on their event-left values. The importer writes
            // the new frame only after this standard Event Mode transition.
            self.capture_event_entry()
                .map_err(|error| error.at_stage(MeStage::EventIteration))?;
        }
        // Entering Event Mode is the standard signal that any continuous-
        // mode accepted-point cache is no longer authoritative. This replaces
        // the retired Rumoca-only `AtStateEvent` completed-step variant.
        self.clear_runtime_caches();
        self.suspend_seed();
        self.runtime.hold_delay_history_at_event_entry(self.time);
        self.last_event_entry = Some(entry);
        self.pending_event_entry = Some(entry);
        self.commit_lifecycle_transition(MeLifecycleCommand::EnterEventMode)
            .map_err(|error| error.at_stage(MeStage::EventIteration))
    }

    pub(crate) fn update_discrete_states(&mut self) -> Result<MeDiscreteStates, MeError> {
        self.require_lifecycle_transition(MeLifecycleCommand::UpdateDiscreteStates)
            .map_err(|error| error.at_stage(MeStage::EventIteration))?;
        // The event-entry checkpoint is separate from the input-write or
        // integrator-step checkpoint: neither owns this pending event's
        // internal transaction. No snapshot is taken on ordinary continuous
        // steps or per event-iteration pass.
        let checkpoint = self.fmu_state()?;
        match self.update_discrete_states_in_scope() {
            Ok(result) => Ok(result),
            Err(error) => {
                if let Err(restore) = self.reset_to_fmu_state(&checkpoint) {
                    // An incomplete restore cannot grant another event or
                    // continuous-time transition. A valid external snapshot
                    // may still recover the component.
                    self.lifecycle.restore(MeState::Terminated);
                    return Err(contract(format!(
                        "event failed: {error}; rollback failed: {restore}"
                    )));
                }
                Err(error)
            }
        }
    }

    fn update_discrete_states_in_scope(&mut self) -> Result<MeDiscreteStates, MeError> {
        let result = if self.initial_event_pending {
            self.run_initial_event_boundary()
                .map_err(|error| error.at_stage(MeStage::Initialization))
        } else {
            let entry = self
                .pending_event_entry
                .take()
                .ok_or_else(|| contract("event mode has no pending event entry"))
                .map_err(|error| error.at_stage(MeStage::EventIteration))?;
            self.run_runtime_event_boundary(entry)
                .map_err(|error| error.at_stage(MeStage::EventIteration))
        }?;
        self.commit_lifecycle_transition(MeLifecycleCommand::UpdateDiscreteStates)
            .map_err(|error| error.at_stage(MeStage::EventIteration))?;
        Ok(result)
    }

    pub(crate) fn enter_continuous_time_mode(&mut self) -> Result<(), MeError> {
        self.require_lifecycle_transition(MeLifecycleCommand::EnterContinuousTimeMode)?;
        if self.initial_event_pending || self.pending_event_entry.is_some() {
            return Err(contract(
                "enter_continuous_time_mode requires the pending event update to complete",
            ));
        }
        self.commit_delay_point()?;
        self.clear_all_scheduled_root_relation_memory()?;
        // Event Mode invalidates callback values, but `commit_delay_point`
        // has just certified the retained solver vector at this exact
        // coordinate. Preserve that proof for the root-domain seed. If
        // clearing scheduled relation memory changed a parameter slot, the
        // complete parameter-vector cache key forces the ordinary full solve.
        self.clear_callback_value_caches();
        self.commit_seed();
        self.seed_settled_indicator_domains()?;
        self.commit_lifecycle_transition(MeLifecycleCommand::EnterContinuousTimeMode)
    }

    pub(crate) fn terminate(&mut self) -> Result<(), MeError> {
        self.require_lifecycle_transition(MeLifecycleCommand::Terminate)?;
        rumoca_eval_solve::trace_solve_row_eval_snapshot(&self.instance_name);
        self.commit_lifecycle_transition(MeLifecycleCommand::Terminate)
    }

    pub(crate) fn set_time(&mut self, time: MeTime) -> Result<(), MeError> {
        self.require_active_lifecycle("set_time")?;
        if !time.time.is_finite() {
            return Err(contract("set_time requires a finite time"));
        }
        if time
            .event_boundary
            .is_some_and(|boundary| !boundary.is_finite())
        {
            return Err(contract("set_time event boundary must be finite"));
        }
        self.time = time.time;
        self.event_boundary = time.event_boundary;
        Ok(())
    }

    pub(crate) fn set_continuous_states(&mut self, states: &[f64]) -> Result<(), MeError> {
        let target = self.continuous_state_buffer(states.len())?;
        target.copy_from_slice(FiniteValues::continuous_states(states)?.as_slice());
        Ok(())
    }

    pub(super) fn set_finite_continuous_states(
        &mut self,
        states: FiniteValues<'_>,
    ) -> Result<(), MeError> {
        let states = states.as_slice();
        self.continuous_state_buffer(states.len())?
            .copy_from_slice(states);
        Ok(())
    }

    fn continuous_state_buffer(&mut self, width: usize) -> Result<&mut [f64], MeError> {
        self.require_active_lifecycle("set_continuous_states")?;
        if width != self.state_count {
            return Err(contract(format!(
                "continuous state buffer has {width} entries for {} continuous states",
                self.state_count
            )));
        }
        Ok(&mut self.states)
    }

    pub(crate) fn get_continuous_states(&self, states: &mut [f64]) -> Result<(), MeError> {
        self.require_active_lifecycle("get_continuous_states")?;
        if states.len() != self.state_count {
            return Err(contract(format!(
                "continuous state buffer has {} entries for {} continuous states",
                states.len(),
                self.state_count
            )));
        }
        states.copy_from_slice(&self.states);
        Ok(())
    }

    /// The parameter vector, inputs included, for the input write audit.
    #[cfg(any(test, feature = "input-write-audit"))]
    pub(crate) fn audit_parameters(&self) -> &[f64] {
        &self.params
    }

    /// The derived input event reach, one bit per declared input scalar.
    #[cfg(any(test, feature = "input-write-audit"))]
    pub(crate) fn audit_input_event_reach(&self) -> Vec<bool> {
        let reach = self.runtime.input_event_reach();
        (0..reach.len()).map(|input| reach.reaches(input)).collect()
    }

    #[cfg(any(test, feature = "input-write-audit"))]
    pub(crate) fn get_continuous_state_derivatives(
        &self,
        derivatives: &mut Vec<f64>,
    ) -> Result<(), MeError> {
        derivatives.resize(self.state_count, 0.0);
        self.continuous_state_derivatives_into(derivatives)
    }

    pub(crate) fn get_directional_derivative(
        &self,
        seed: &[f64],
        sensitivity: &mut [f64],
    ) -> Result<(), MeError> {
        self.get_jacobian_action(JacobianActionProfile::Directional, seed, sensitivity)
    }

    /// Implicit-solver assembly opts into the finite full-Jacobian product.
    /// Ordinary FMI directional derivatives retain their original domain.
    pub(crate) fn get_solver_jacobian_action(
        &self,
        seed: &[f64],
        sensitivity: &mut [f64],
    ) -> Result<(), MeError> {
        self.get_jacobian_action(
            JacobianActionProfile::FiniteModelJacobian,
            seed,
            sensitivity,
        )
    }

    fn get_jacobian_action(
        &self,
        profile: JacobianActionProfile,
        seed: &[f64],
        sensitivity: &mut [f64],
    ) -> Result<(), MeError> {
        self.require_active_lifecycle("get_directional_derivative")?;
        if seed.len() != self.state_count {
            return Err(contract(format!(
                "directional-derivative seed has {} entries for {} continuous states",
                seed.len(),
                self.state_count
            ))
            .at_stage(MeStage::Integration));
        }
        if sensitivity.len() != self.state_count {
            return Err(contract(format!(
                "directional-derivative sensitivity buffer has {} entries for {} state derivatives",
                sensitivity.len(),
                self.state_count
            ))
            .at_stage(MeStage::Integration));
        }
        // The same evaluation time and the same algebraic settle
        // `get_continuous_state_derivatives` uses, so the returned sensitivity
        // is the derivative of exactly the vector that operation reports rather
        // than of a differently-settled one.
        let time = self.continuous_eval_time();
        let settle = self.numerics_settle();
        self.with_delay_evaluation_params(time, &self.states, |params| {
            if matches!(profile, JacobianActionProfile::FiniteModelJacobian)
                && let Some(result) = self.runtime.prepared_finite_state_jacobian_action(
                    time,
                    &self.states,
                    params,
                    seed,
                    sensitivity,
                )
            {
                return result.map_err(MeError::from);
            }
            self.directional_derivative_at_parameters(time, params, settle, seed, sensitivity)
        })
        .map_err(|error| error.at_stage(MeStage::Integration))?
        .map_err(|error| error.at_stage(MeStage::Integration))
    }

    /// Rows per state column of the continuous-state Jacobian's certified
    /// relation, read from the Solve IR artifacts (a superset of every
    /// directional derivative's nonzeros). A component that switches reduced
    /// charts states the union of its charts' relations; `None` when the
    /// artifacts carry none.
    pub(crate) fn state_jacobian_columns(&self) -> Option<Rc<[Vec<usize>]>> {
        if self.state_count == 0 {
            return Some(Rc::from(Vec::new()));
        }
        let pattern = match &self.reduced_charts {
            Some(charts) => charts.state_jacobian()?,
            None => self
                .runtime
                .model()
                .artifacts
                .continuous
                .structural
                .state_jacobian()?
                .clone(),
        };
        Some(Rc::from(pattern.column_rows()))
    }

    pub(crate) fn get_event_indicators(&self, indicators: &mut Vec<f64>) -> Result<(), MeError> {
        indicators.resize(self.indicator_plan.len(), 0.0);
        self.event_indicators_into(indicators)
    }

    pub(crate) fn project_continuous_states(
        &mut self,
        states: &mut [f64],
    ) -> Result<bool, MeError> {
        self.require_active_lifecycle("project_continuous_states")?;
        self.project_continuous_states_inner(states)
            .map_err(|error| error.at_stage(MeStage::ManifoldProjection))
    }

    /// The two step-event sources are fixed at component construction.
    /// Scheduled events have their own left observation even without either.
    fn can_request_step_event(&self) -> bool {
        super::protocol::array_step_event_possible(
            self.event_indicator_count() != 0,
            self.switches_reduced_charts(),
        )
    }

    pub(crate) fn completed_integrator_step(
        &mut self,
        _no_set_fmu_state_prior_to_current_point: bool,
    ) -> Result<MeCompletedIntegratorStep, MeError> {
        self.require_active_lifecycle("completed_integrator_step")?;
        self.post_event_eval_time = None;
        self.mark_seed();
        let can_request = self.can_request_step_event();
        let indicator_event = can_request && self.complete_indicator_domains()?;
        // A located indicator event takes precedence; a basis change is only
        // requested when the step is otherwise accepted, and is re-detected on
        // the next completed step if an event preempts it here.
        let basis_change = can_request && !indicator_event && self.detect_basis_change_request()?;
        let enter_event_mode = indicator_event || basis_change;
        if enter_event_mode {
            self.clear_runtime_caches();
        } else if self.last_projection_changed {
            self.clear_derivative_cache();
        }
        let accepted_without_event = !enter_event_mode
            && reached_event_time(self.pending_event_stop.map(|(time, _)| time), self.time)
                .is_none();
        if accepted_without_event {
            if self.runtime.observes_accepted_step_assertions {
                self.check_error_assertions_at_accepted_step()?;
            }
            self.check_native_effects_at_accepted_step()?;
        }
        self.commit_delay_point()
            .map_err(|error| error.at_stage(MeStage::Integration))?;
        Ok(MeCompletedIntegratorStep {
            enter_event_mode,
            terminate_simulation: false,
            basis_change,
        })
    }

    #[cfg(test)]
    pub(crate) fn next_event_stop(&mut self, horizon: f64) -> Result<MeEventStop, MeError> {
        self.require_active_lifecycle("next_event_stop")?;
        self.next_event_stop_inner(horizon)
            .map_err(|error| error.at_stage(MeStage::Integration))
    }

    #[cfg(test)]
    pub(crate) fn event_indicator_crossings(
        &self,
        before: &[f64],
        after: &[f64],
        crossings: &mut Vec<MeIndicatorCrossing>,
    ) -> Result<(), MeError> {
        self.require_active_lifecycle("event_indicator_crossings")?;
        let expected = self.indicator_plan.len();
        if before.len() != expected || after.len() != expected {
            return Err(contract(format!(
                "event-indicator crossing buffers have {}/{} entries for {expected} indicators",
                before.len(),
                after.len(),
            )));
        }
        if before.iter().chain(after).any(|value| !value.is_finite()) {
            return Err(contract(
                "event-indicator crossing buffers must contain finite values",
            ));
        }
        let located = root_crossings_with_relation_memory(
            before,
            after,
            self.tolerance,
            self.indicator_plan.relation_memory_targets(),
            &self.params,
        );
        crossings.clear();
        crossings.extend(located.into_iter().map(|crossing| MeIndicatorCrossing {
            index: crossing.index,
            post_indicator_value: crossing.post_relation_memory_value,
        }));
        Ok(())
    }

    #[cfg(test)]
    pub(crate) fn capture_pre_event_state(&mut self) -> Result<(), MeError> {
        self.require_active_lifecycle("capture_pre_event_state")?;
        self.capture_event_entry()
    }

    #[cfg(test)]
    pub(crate) fn arm_state_event(
        &mut self,
        crossings: &[MeIndicatorCrossing],
    ) -> Result<(), MeError> {
        self.require_active_lifecycle("arm_state_event")?;
        let indicator_count = self.indicator_plan.len();
        if let Some(crossing) = crossings.iter().find(|crossing| {
            crossing.index >= indicator_count
                || !crossing.post_indicator_value.is_finite()
                || !matches!(crossing.post_indicator_value, 0.0 | 1.0)
        }) {
            return Err(contract(format!(
                "state-event crossing index {} value {} is invalid for {indicator_count} indicators",
                crossing.index, crossing.post_indicator_value,
            )));
        }
        self.pending_root_crossings.clear();
        self.pending_root_crossings
            .extend(crossings.iter().filter_map(|crossing| {
                let index = self.indicator_plan.crossing_root_index(crossing.index)?;
                Some(RootCrossing {
                    index,
                    post_relation_memory_value: crossing.post_indicator_value,
                })
            }));
        Ok(())
    }

    pub(crate) fn observe(&self) -> Result<MeObservation, MeError> {
        self.observe_reusing(ObservationBuffers::default())
    }

    pub(super) fn observe_reusing(
        &self,
        buffers: ObservationBuffers,
    ) -> Result<MeObservation, MeError> {
        let _span = tracing::debug_span!("me_observe_coordinate").entered();
        self.require_active_lifecycle("observe")?;
        let (solver_y, parameters) = self.observation_coordinate(buffers)?;
        Ok(MeObservation {
            time: self.time,
            solver_y,
            parameters,
            instance_brand: Rc::clone(&self.instance_brand),
            parameter_stamp: self.parameter_observation_stamp(),
        })
    }

    fn parameter_observation_stamp(&self) -> Option<ParameterObservationStamp> {
        if !self.initial_event_pending
            && matches!(
                self.lifecycle.state(),
                MeState::EventMode | MeState::ContinuousTimeMode
            )
        {
            self.parameter_observations.stamp()
        } else {
            None
        }
    }

    #[cfg(test)]
    pub(crate) fn record_outputs(
        &self,
        observation: &MeObservation,
        sample_time: f64,
        series: &mut MeOutputSeries,
    ) -> Result<(), MeError> {
        self.require_active_lifecycle("record_outputs")?;
        self.require_observation_brand(observation)?;
        if series.columns_mut().len() != self.runtime.model().visible_projection.scalar_count() {
            return Err(contract(format!(
                "output series has {} columns for {} visible outputs",
                series.columns_mut().len(),
                self.runtime.model().visible_projection.scalar_count(),
            )));
        }
        self.runtime
            .record_visible_sample(
                series.columns_mut(),
                &observation.solver_y,
                &observation.parameters,
                sample_time,
            )
            .map_err(MeError::from)
    }

    /// Report the violated warning-level assertions at one accepted output
    /// point (MLS §8.3.7); the observation itself is unchanged. A violated
    /// error-level assertion whose condition changes between events (inside
    /// `noEvent`, MLS §8.5) aborts here as it would at an event.
    pub(crate) fn report_warnings(&self, observation: &MeObservation) -> Result<(), MeError> {
        self.require_active_lifecycle("report_warnings")?;
        self.require_observation_brand(observation)?;
        match self
            .runtime
            .observe_instance_assertions(
                &observation.solver_y,
                &observation.parameters,
                observation.time,
                &self.parameter_observations,
                observation.parameter_stamp,
            )
            .map_err(MeError::from)?
        {
            EventActionOutcome::AssertionFailed { time, message } => {
                Err(MeError::Assertion { time, message })
            }
            EventActionOutcome::Continue | EventActionOutcome::Terminated { .. } => Ok(()),
        }
    }

    /// A native component's value schedule owns its checked effects (an
    /// assigned-read check, a checked call): they fault where the schedule is
    /// evaluated. A step accepted without a pending event evaluates it at the
    /// accepted point, so a fault surfaces there with its source span, whether
    /// or not the caller reads an output (#692). At a located or scheduled
    /// event the schedule reads the settled event state instead.
    fn check_native_effects_at_accepted_step(&self) -> Result<(), MeError> {
        #[cfg(feature = "native-wasm")]
        if self.native_transport.is_some() {
            self.native_coordinate(
                self.public_time_eval_time(self.time),
                &self.solver_y_guess.borrow(),
                &self.params,
            )?;
        }
        Ok(())
    }

    /// An error-level assertion whose condition changes between events
    /// (inside `noEvent`, MLS §8.5) owns no indicator, so it is checked at
    /// each step accepted without a pending event. A step that crossed an
    /// indicator ends past an event not yet located. At a located or scheduled
    /// event, assertion conditions read the settled event state.
    ///
    /// The rows are checked on a coordinate that settles only the closure
    /// the event consumers read (Solve IR's event refresh plan, which covers
    /// every unclocked event action), refreshed as the public observation
    /// refreshes everything else. A pass there is a pass on the full
    /// observation; anything else is decided on the full observation, so a
    /// reported violation and its message are exactly the public ones.
    fn check_error_assertions_at_accepted_step(&self) -> Result<(), MeError> {
        self.require_active_lifecycle("observe")?;
        let (solver_y, parameters) = self.accepted_step_assertion_coordinate()?;
        let outcome = self
            .runtime
            .check_error_assertions(&solver_y, &parameters, self.time)
            .map_err(MeError::from)?;
        if matches!(outcome, EventActionOutcome::Continue) {
            #[cfg(debug_assertions)]
            self.assert_accepted_step_assertion_pass_holds_on_the_observation()?;
            return Ok(());
        }
        let observation = self.observe()?;
        match self
            .runtime
            .check_error_assertions(
                &observation.solver_y,
                &observation.parameters,
                observation.time,
            )
            .map_err(MeError::from)?
        {
            EventActionOutcome::AssertionFailed { time, message } => {
                Err(MeError::Assertion { time, message })
            }
            EventActionOutcome::Continue | EventActionOutcome::Terminated { .. } => Ok(()),
        }
    }

    /// Debug builds (every test build) check each accepted-step pass against
    /// the full public observation it stands in for.
    #[cfg(debug_assertions)]
    fn assert_accepted_step_assertion_pass_holds_on_the_observation(&self) -> Result<(), MeError> {
        let observation = self.observe()?;
        let outcome = self
            .runtime
            .check_error_assertions(
                &observation.solver_y,
                &observation.parameters,
                observation.time,
            )
            .map_err(MeError::from)?;
        assert!(
            matches!(outcome, EventActionOutcome::Continue),
            "an accepted-step pass at t = {} on the event-consumer closure fails on the public observation",
            self.time
        );
        Ok(())
    }

    /// The named Modelica arrays from this component's settled events.
    pub(crate) fn matrix_outputs(&self) -> crate::SimMatrixOutputs {
        self.runtime.matrix_outputs()
    }

    /// The non-aborting diagnostics this component has reported.
    pub(crate) fn diagnostics(&self) -> Vec<crate::SimDiagnostic> {
        self.runtime.diagnostics()
    }

    pub(crate) fn diagnostics_since(&self, first: usize) -> (Vec<crate::SimDiagnostic>, usize) {
        self.runtime.diagnostics_since(first)
    }

    pub(crate) fn get_outputs(
        &self,
        observation: &MeObservation,
        sample_time: f64,
        values: &mut Vec<f64>,
    ) -> Result<(), MeError> {
        self.require_output_getter(observation)?;
        self.runtime.scalar_execution()?.replace_visible_values(
            &observation.solver_y,
            &observation.parameters,
            sample_time,
            values,
        )?;
        Ok(())
    }

    /// The outputs `names` select at `observation`, in request order; `None`
    /// for a name the component does not expose.
    pub(crate) fn get_selected_outputs<N: AsRef<str>>(
        &self,
        observation: &MeObservation,
        sample_time: f64,
        names: &[N],
        values: &mut Vec<Option<f64>>,
    ) -> Result<(), MeError> {
        self.require_output_getter(observation)?;
        self.runtime.visible_values_selected(
            &observation.solver_y,
            &observation.parameters,
            sample_time,
            names,
            values,
        )?;
        Ok(())
    }

    /// What either output getter requires of the component and the observation.
    fn require_output_getter(&self, observation: &MeObservation) -> Result<(), MeError> {
        self.require_active_lifecycle("get_outputs")?;
        self.require_observation_brand(observation)?;
        #[cfg(feature = "native-wasm")]
        if self.native_transport.is_some() {
            return Err(contract(
                "native outputs require original typed FMI value references",
            ));
        }
        Ok(())
    }

    pub(crate) fn set_float64(
        &mut self,
        refs: &[MeValueRef],
        values: &[f64],
    ) -> Result<(), MeError> {
        self.require_active_lifecycle("set_float64")?;
        if refs.len() != values.len() {
            return Err(contract(format!(
                "{} value references do not match {} values",
                refs.len(),
                values.len()
            )));
        }
        let indices = self.writable_float64_inputs(refs, values)?;
        #[cfg(feature = "native-wasm")]
        if self.native_transport.is_some() {
            let batches: Vec<_> = indices
                .iter()
                .zip(values)
                .map(|(index, value)| (*index, std::slice::from_ref(value)))
                .collect();
            return self.commit_native_float64_inputs(&batches);
        }
        let checkpoint = self.fmu_state()?;
        self.parameter_observations
            .invalidate_writes(indices.iter().map(|&index| index..index + 1));
        for (index, value) in indices.iter().zip(values.iter().copied()) {
            Rc::make_mut(&mut self.params)[*index] = value;
        }
        self.clear_runtime_caches();
        #[cfg(feature = "native-wasm")]
        if let Err(error) = self.sync_native_coordinates() {
            return Err(self.restore_after_failed_write(&checkpoint, error));
        }
        if let Err(error) = self.commit_delay_point() {
            return Err(self.restore_after_failed_write(&checkpoint, error));
        }
        Ok(())
    }

    /// The admission [`Self::set_float64`] applies, proved without writing, so
    /// the host can refuse a batch before it moves anything (issue #513).
    pub(crate) fn check_float64_inputs(
        &self,
        refs: &[MeValueRef],
        values: &[f64],
    ) -> Result<(), MeError> {
        self.require_active_lifecycle("set_float64")?;
        if refs.len() != values.len() {
            return Err(contract(format!(
                "{} value references do not match {} values",
                refs.len(),
                values.len()
            )));
        }
        self.writable_float64_inputs(refs, values).map(|_| ())
    }

    /// Every reference belongs to this instance and addresses a readable native cell.
    #[cfg(feature = "native-wasm")]
    fn check_native_float64_reads(
        &self,
        transport: &RefCell<rumoca_exec_wasm::NativeTransport>,
        refs: &[MeValueRef],
    ) -> Result<(), MeError> {
        for reference in refs {
            if !Rc::ptr_eq(&reference.instance_brand, &self.instance_brand) {
                return Err(contract(
                    "Float64 value reference belongs to a different ME instance",
                ));
            }
            match reference.backing {
                MeFloat64Backing::InputParameter(index) => transport
                    .borrow()
                    .check_float64_inputs(index, 1)
                    .map_err(native_typed::transport_error)?,
                MeFloat64Backing::MaxStepDuration(value_reference)
                    if self.max_step_duration_value_reference == Some(value_reference) => {}
                MeFloat64Backing::MaxStepDuration(_) => {
                    return Err(contract(
                        "maximum-step-duration value reference is undeclared",
                    ));
                }
            }
        }
        Ok(())
    }

    /// Parameter index of every reference when the whole batch is writable.
    fn writable_float64_inputs(
        &self,
        refs: &[MeValueRef],
        values: &[f64],
    ) -> Result<Vec<usize>, MeError> {
        refs.iter()
            .zip(values.iter().copied())
            .map(|(reference, value)| {
                let MeFloat64Backing::InputParameter(index) = reference.backing else {
                    return Err(self.unwritable_float64(reference, value));
                };
                let writable = Rc::ptr_eq(&reference.instance_brand, &self.instance_brand)
                    && index < self.params.len()
                    && value.is_finite()
                    && self.native_float64_admits(index);
                if writable {
                    Ok(index)
                } else {
                    Err(self.unwritable_float64(reference, value))
                }
            })
            .collect()
    }

    fn native_float64_admits(&self, index: usize) -> bool {
        #[cfg(feature = "native-wasm")]
        {
            self.native_parameter_is_real(index)
        }
        #[cfg(not(feature = "native-wasm"))]
        {
            let _ = index;
            true
        }
    }

    fn unwritable_float64(&self, reference: &MeValueRef, value: f64) -> MeError {
        contract(format!(
            "Float64 value reference {:?} with value {value} is not a writable input for {} parameters",
            reference.backing,
            self.params.len(),
        ))
    }

    /// Roll a failed parameter write back to the checkpoint taken before it;
    /// a restore that also fails is reported together with the write error.
    fn restore_after_failed_write(&mut self, checkpoint: &MeFmuState, error: MeError) -> MeError {
        match self.reset_to_fmu_state(checkpoint) {
            Ok(()) => error,
            Err(restore) => contract(format!(
                "{error}; restoring the pre-write checkpoint also failed: {restore}"
            )),
        }
    }

    pub(crate) fn get_float64(
        &self,
        refs: &[MeValueRef],
        values: &mut [f64],
    ) -> Result<(), MeError> {
        self.require_active_lifecycle("get_float64")?;
        if refs.len() != values.len() {
            return Err(contract(format!(
                "{} Float64 value references do not match {} result slots",
                refs.len(),
                values.len()
            )));
        }
        #[cfg(feature = "native-wasm")]
        if refs.iter().any(|reference| {
            matches!(reference.backing, MeFloat64Backing::InputParameter(index) if !self.native_parameter_is_real(index))
        }) {
            return Err(contract("Float64 getters cannot read native Integer or Boolean cells"));
        }
        #[cfg(feature = "native-wasm")]
        if let Some(transport) = &self.native_transport {
            self.check_native_float64_reads(transport, refs)?;
        }
        for (reference, value) in refs.iter().zip(values) {
            if !Rc::ptr_eq(&reference.instance_brand, &self.instance_brand) {
                return Err(contract(
                    "Float64 value reference belongs to a different ME instance",
                ));
            }
            *value = match reference.backing {
                MeFloat64Backing::InputParameter(index) => self
                    .params
                    .get(index)
                    .copied()
                    .ok_or_else(|| float64_param_out_of_range(index, self.params.len()))?,
                MeFloat64Backing::MaxStepDuration(value_reference)
                    if self.max_step_duration_value_reference == Some(value_reference) =>
                {
                    self.runtime
                        .committed_delay_bound()
                        .unwrap_or(rumoca_ir_solve::fmi::MAX_STEP_DURATION_UNCONSTRAINED)
                }
                MeFloat64Backing::MaxStepDuration(_) => {
                    return Err(contract(
                        "maximum-step-duration value reference is undeclared",
                    ));
                }
            };
        }
        Ok(())
    }

    pub(crate) fn fmu_state(&self) -> Result<MeFmuState, MeError> {
        #[cfg(test)]
        input_transaction::count_snapshot();
        Ok(MeFmuState {
            component: MeKernelSnapshot {
                #[cfg(feature = "native-wasm")]
                native_transport: self
                    .native_transport
                    .as_ref()
                    .map(|transport| transport.borrow().snapshot())
                    .transpose()
                    .map_err(native_typed::transport_error)?,
                lifecycle: self.lifecycle.state(),
                stop_time: self.stop_time,
                time: self.time,
                event_boundary: self.event_boundary,
                post_event_eval_time: self.post_event_eval_time,
                event_anchor_time: self.event_anchor_time,
                states: snapshot_values(&self.states)?,
                params: Rc::clone(&self.params),
                stop_schedule: self.stop_schedule.clone(),
                pending_event_entry: self.pending_event_entry,
                last_event_entry: self.last_event_entry,
                pending_event_stop: self.pending_event_stop,
                advance_state_to_event_right_limit: self.advance_state_to_event_right_limit,
                state_time_coincidence: self.state_time_coincidence,
                initial_event_pending: self.initial_event_pending,
                pending_root_crossings: snapshot_values(&self.pending_root_crossings)?,
                frozen_indicator_positive: snapshot_values(&self.frozen_indicator_positive)?,
                pending_event_pre_y: self.pending_event_pre_y.clone(),
                pending_event_pre_p: self.pending_event_pre_p.clone(),
                event_entry_left: self
                    .event_entry_left
                    .as_ref()
                    .map(|(time, values)| snapshot_values(values).map(|values| (*time, values)))
                    .transpose()?,
                boundary_event_pre_y: self.boundary_event_pre_y.clone(),
                boundary_event_pre_p: self.boundary_event_pre_p.clone(),
                solver_y_guess: self.solver_y_guess.snapshot(),
                committed_seed: self.committed_seed.borrow().clone(),
                derivative_cache: self.derivative_cache.borrow().clone(),
                root_cache: self.root_cache.borrow().clone(),
                continuous_linearization_cache: self.snapshot_settled_coordinate(),
                initial_observations: Rc::clone(&self.initial_observations),
                last_projection_changed: self.last_projection_changed,
                termination: self.termination.clone(),
                settled_initialization_y: self
                    .settled_initialization_y
                    .as_ref()
                    .map(|values| snapshot_values(values))
                    .transpose()?,
                active_chart: self.active_chart,
                active_reference: self.active_reference,
                pending_basis_change: self.pending_basis_change.clone(),
                runtimes: self.chart_runtime_snapshots(),
            },
            instance_brand: Rc::clone(&self.instance_brand),
        })
    }

    pub(crate) fn reset_to_fmu_state(&mut self, saved: &MeFmuState) -> Result<(), MeError> {
        if !Rc::ptr_eq(&saved.instance_brand, &self.instance_brand) {
            return Err(contract(
                "component snapshot belongs to a different ME instance",
            ));
        }
        let state = &saved.component;
        #[cfg(feature = "native-wasm")]
        match (&self.native_transport, &state.native_transport) {
            (Some(transport), Some(snapshot)) => transport
                .borrow_mut()
                .restore(snapshot)
                .map_err(|error| contract(error.to_string()))?,
            (None, None) => {}
            _ => {
                return Err(contract(
                    "native snapshot profile differs from this instance",
                ));
            }
        }
        self.stop_time = state.stop_time;
        self.time = state.time;
        self.event_boundary = state.event_boundary;
        self.post_event_eval_time = state.post_event_eval_time;
        self.event_anchor_time = state.event_anchor_time;
        self.states.clone_from(&state.states);
        self.parameter_observations.invalidate();
        self.params.clone_from(&state.params);
        self.stop_schedule.clone_from(&state.stop_schedule);
        self.pending_event_entry = state.pending_event_entry;
        self.last_event_entry = state.last_event_entry;
        self.pending_event_stop = state.pending_event_stop;
        self.advance_state_to_event_right_limit = state.advance_state_to_event_right_limit;
        self.state_time_coincidence = state.state_time_coincidence;
        self.initial_event_pending = state.initial_event_pending;
        self.pending_root_crossings
            .clone_from(&state.pending_root_crossings);
        self.frozen_indicator_positive
            .clone_from(&state.frozen_indicator_positive);
        self.pending_event_pre_y
            .clone_from(&state.pending_event_pre_y);
        self.pending_event_pre_p
            .clone_from(&state.pending_event_pre_p);
        self.event_entry_left.clone_from(&state.event_entry_left);
        self.boundary_event_pre_y
            .clone_from(&state.boundary_event_pre_y);
        self.boundary_event_pre_p
            .clone_from(&state.boundary_event_pre_p);
        self.solver_y_guess.restore(&state.solver_y_guess);
        self.committed_seed
            .borrow_mut()
            .clone_from(&state.committed_seed);
        self.derivative_cache
            .borrow_mut()
            .clone_from(&state.derivative_cache);
        self.root_cache.borrow_mut().clone_from(&state.root_cache);
        self.restore_settled_coordinate(state.continuous_linearization_cache.as_ref());
        self.initial_observations
            .clone_from(&state.initial_observations);
        self.last_projection_changed = state.last_projection_changed;
        self.termination.clone_from(&state.termination);
        self.settled_initialization_y
            .clone_from(&state.settled_initialization_y);
        self.restore_chart_runtimes(state.active_chart, &state.runtimes)?;
        self.active_reference = state.active_reference;
        self.pending_basis_change
            .clone_from(&state.pending_basis_change);
        self.lifecycle.restore(state.lifecycle);
        Ok(())
    }

    pub(crate) fn restart_from_fmu_state(
        &mut self,
        saved: &MeFmuState,
        start_time: f64,
    ) -> Result<(), MeError> {
        if !start_time.is_finite() {
            return Err(contract("component restart requires a finite start time"));
        }
        self.reset_to_fmu_state(saved)?;
        self.time = start_time;
        self.event_boundary = None;
        self.stop_schedule =
            SolveStopSchedule::new(&self.runtime.model().problem, start_time, self.stop_time);
        self.termination = None;
        self.pending_root_crossings.clear();
        self.pending_event_pre_y = None;
        self.pending_event_pre_p = None;
        self.boundary_event_pre_y = None;
        self.boundary_event_pre_p = None;
        self.post_event_eval_time = None;
        self.event_anchor_time = start_time;
        self.pending_event_entry = None;
        self.last_event_entry = None;
        self.pending_event_stop = None;
        self.advance_state_to_event_right_limit = false;
        self.state_time_coincidence = StateTimeCoincidence::None;
        self.initial_observations = Rc::default();
        self.clear_runtime_caches();
        self.runtime.reset_delay_history();
        self.commit_delay_point()
    }

    #[cfg(test)]
    pub(crate) fn extend_stop_time(
        &mut self,
        from_time: f64,
        stop_time: f64,
    ) -> Result<(), MeError> {
        self.require_active_lifecycle("extend_stop_time")?;
        if !from_time.is_finite() || !stop_time.is_finite() || stop_time < from_time {
            return Err(contract(
                "extended stop time requires finite values with stop_time >= from_time",
            ));
        }
        self.stop_time = stop_time;
        self.stop_schedule =
            SolveStopSchedule::new(&self.runtime.model().problem, from_time, stop_time);
        Ok(())
    }
}

fn float_slice_bit_eq(left: &[f64], right: &[f64]) -> bool {
    left.len() == right.len()
        && left
            .iter()
            .zip(right)
            .all(|(left, right)| left.to_bits() == right.to_bits())
}

pub(super) fn continuous_state_values_changed(before: &[f64], after: &[f64]) -> bool {
    !float_slice_bit_eq(before, after)
}

#[cfg(test)]
fn option_float_bit_eq(left: Option<f64>, right: Option<f64>) -> bool {
    match (left, right) {
        (Some(left), Some(right)) => left.to_bits() == right.to_bits(),
        (None, None) => true,
        _ => false,
    }
}

/// Select the time owned by the first event-update pass.
///
/// An unconsumed coincident clock owns its exact semantic tick. A located
/// state event after that tick has committed is applied at the host's current
/// coordinate; the consumed clock still suppresses replay of its owned rows.
pub(super) fn event_update_application_time(
    semantic_event_time: f64,
    component_time: f64,
    coincidence: StateTimeCoincidence,
) -> f64 {
    if matches!(coincidence, StateTimeCoincidence::Unconsumed) {
        semantic_event_time
    } else {
        component_time
    }
}

#[cfg(test)]
fn option_float_vec_bit_eq<T>(left: &Option<T>, right: &Option<T>) -> bool
where
    T: std::ops::Deref,
    T::Target: AsRef<[f64]>,
{
    match (left, right) {
        (Some(left), Some(right)) => float_slice_bit_eq(left.as_ref(), right.as_ref()),
        (None, None) => true,
        _ => false,
    }
}

#[cfg(test)]
fn option_event_entry_bit_eq(left: Option<MeEventEntry>, right: Option<MeEventEntry>) -> bool {
    match (left, right) {
        (Some(left), Some(right)) => {
            left.cause == right.cause
                && left.event_time.to_bits() == right.event_time.to_bits()
                && left.horizon.to_bits() == right.horizon.to_bits()
        }
        (None, None) => true,
        _ => false,
    }
}

#[cfg(test)]
fn option_event_stop_bit_eq(
    left: Option<(f64, RuntimeEventStop)>,
    right: Option<(f64, RuntimeEventStop)>,
) -> bool {
    match (left, right) {
        (Some((left_time, left)), Some((right_time, right))) => {
            left_time.to_bits() == right_time.to_bits() && left == right
        }
        (None, None) => true,
        _ => false,
    }
}

#[cfg(test)]
fn root_crossings_bit_eq(left: &[RootCrossing], right: &[RootCrossing]) -> bool {
    left.len() == right.len()
        && left.iter().zip(right).all(|(left, right)| {
            left.index == right.index
                && left.post_relation_memory_value.to_bits()
                    == right.post_relation_memory_value.to_bits()
        })
}

#[cfg(test)]
fn derivative_cache_bit_eq(
    left: Option<&CachedDerivative>,
    right: Option<&CachedDerivative>,
) -> bool {
    match (left, right) {
        (Some(left), Some(right)) => {
            left.time.to_bits() == right.time.to_bits()
                && float_slice_bit_eq(&left.state, &right.state)
                && float_slice_bit_eq(&left.derivative, &right.derivative)
        }
        (None, None) => true,
        _ => false,
    }
}

#[cfg(test)]
fn root_cache_bit_eq(
    left: Option<&CachedRootConditions>,
    right: Option<&CachedRootConditions>,
) -> bool {
    match (left, right) {
        (Some(left), Some(right)) => {
            left.time.to_bits() == right.time.to_bits()
                && float_slice_bit_eq(&left.state, &right.state)
                && float_slice_bit_eq(&left.parameters, &right.parameters)
                && float_slice_bit_eq(&left.values, &right.values)
        }
        (None, None) => true,
        _ => false,
    }
}

#[cfg(test)]
fn continuous_linearization_cache_bit_eq(
    left: Option<&CachedContinuousLinearization>,
    right: Option<&CachedContinuousLinearization>,
) -> bool {
    match (left, right) {
        (Some(left), Some(right)) => {
            left.time.to_bits() == right.time.to_bits()
                && match (&left.values, &right.values) {
                    (SettledValues::Owned(left), SettledValues::Owned(right)) => {
                        float_slice_bit_eq(left, right)
                    }
                    // Both name their own solver guess, compared on its own.
                    (SettledValues::Guess { .. }, SettledValues::Guess { .. }) => true,
                    _ => false,
                }
                && float_slice_bit_eq(&left.state, &right.state)
                && float_slice_bit_eq(&left.parameters, &right.parameters)
                && left.kind == right.kind
        }
        (None, None) => true,
        _ => false,
    }
}

#[cfg(test)]
fn observations_bit_eq(left: &[MeObservation], right: &[MeObservation]) -> bool {
    left.len() == right.len()
        && left.iter().zip(right).all(|(left, right)| {
            left.time.to_bits() == right.time.to_bits()
                && float_slice_bit_eq(&left.solver_y, &right.solver_y)
                && float_slice_bit_eq(&left.parameters, &right.parameters)
                && Rc::ptr_eq(&left.instance_brand, &right.instance_brand)
        })
}

#[cfg(test)]
fn termination_bit_eq(left: Option<&SimTermination>, right: Option<&SimTermination>) -> bool {
    match (left, right) {
        (Some(left), Some(right)) => {
            left.time.to_bits() == right.time.to_bits() && left.message == right.message
        }
        (None, None) => true,
        _ => false,
    }
}

/// Error for a Float64 input value reference outside the parameter vector.
fn float64_param_out_of_range(index: usize, len: usize) -> MeError {
    contract(format!(
        "Float64 input value reference {index} is outside {len} parameters"
    ))
}

fn contract(reason: impl Into<String>) -> MeError {
    MeError::Contract {
        reason: reason.into(),
    }
}

fn lifecycle_contract(violation: MeLifecycleViolation) -> MeError {
    contract(format!(
        "{} is invalid in ME lifecycle state {}",
        violation.command.name(),
        violation.state.name(),
    ))
}

fn validate_event_entry(entry: MeEventEntry, tolerance: f64) -> Result<(), MeError> {
    if !root_scan::array_event_order(entry.event_time, entry.horizon, tolerance) {
        return Err(contract(format!(
            "event entry requires finite values with horizon >= event_time; cause={:?} event_time={} horizon={}",
            entry.cause, entry.event_time, entry.horizon
        )));
    }
    Ok(())
}

fn state_values_match(a: &[f64], b: &[f64]) -> bool {
    std::ptr::eq(a, b)
        || (a.len() == b.len()
            && a.iter()
                .zip(b)
                .all(|(lhs, rhs)| lhs.to_bits() == rhs.to_bits()))
}

fn project_algebraics(
    runtime: &SolveRuntime,
    y: &mut [f64],
    p: &mut [f64],
    t: f64,
    policy: MeAlgebraicProjectionPolicy,
) -> Result<bool, crate::runtime::solve_ops::RuntimeSolveError> {
    let tol = policy.tolerance;
    let before = y.to_vec();
    policy.manifold.apply(runtime, y, p, t, tol)?;
    runtime.refresh_algebraic_and_output_slots_certified(
        t,
        y,
        p,
        ALGEBRAIC_REFRESH_TOL,
        UPDATE_MAX_ITERS,
    )?;
    Ok(runtime_values_changed(&before, y, tol))
}

fn project_event_algebraics(
    runtime: &SolveRuntime,
    before: &mut Vec<f64>,
    y: &mut [f64],
    p: &[f64],
    t: f64,
    policy: MeAlgebraicProjectionPolicy,
) -> Result<bool, crate::runtime::solve_ops::RuntimeSolveError> {
    before.clear();
    before.extend_from_slice(y);
    policy.manifold.apply(runtime, y, p, t, policy.tolerance)?;
    runtime.refresh_event_dependency_slots_certified(
        t,
        y,
        p,
        policy.settle.tol,
        policy.settle.max_iters,
    )?;
    Ok(runtime_values_changed(before, y, policy.tolerance))
}

/// SPEC_0038 "Unsupported lifecycle capability fails before execution".
fn validate_explicit_solve_model(model: &rumoca_ir_solve::SolveModel) -> Result<(), MeError> {
    super::validation::validate_explicit_solve_model(model)
}

fn snapshot_values<T: Clone>(source: &[T]) -> Result<Vec<T>, MeError> {
    let mut values = Vec::new();
    values
        .try_reserve_exact(source.len())
        .map_err(|_| contract("component snapshot allocation refused"))?;
    values.extend_from_slice(source);
    Ok(values)
}
