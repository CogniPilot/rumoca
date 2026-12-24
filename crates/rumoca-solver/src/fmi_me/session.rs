//! The sole FMI 3 Model Exchange master algorithm (SPEC_0044 §6, ME-HOST-001).
//!
//! `MeSimulationSession` owns initialization, the FMI modes, the discrete
//! iteration, the time-event cache, the timeout, inputs, reset, termination,
//! output roles and coordinates, and `SimResult` construction. A numerical
//! plugin supplies one accepted step, its native continuous extension, and
//! truncate/reset; nothing else crosses that boundary.
//!
//! One FMI instance is leased exclusively. [`MeRetainedComponent`] instantiates
//! the component once; [`MeRetainedComponent::lease`] borrows it **mutably** to
//! produce an [`MeComponentHost`], and every session derived from that host
//! carries the same borrow. A second host, a reset, or a mutation behind a live
//! session is therefore a compile error rather than a runtime hazard

mod deferred_crossing;
use deferred_crossing::YieldDecision;
mod error;
mod host_state;
#[cfg(any(test, feature = "input-write-audit"))]
pub mod input_write_audit;
mod inputs;
#[cfg(feature = "native-wasm")]
mod native_inputs;
mod numerical_observation;
mod options;
mod recovery;
mod selected_values;
#[cfg(test)]
mod verification;
mod visible_values;

use std::{
    cell::{Cell, RefCell},
    marker::PhantomData,
    rc::Rc,
};

use indexmap::IndexMap;

use super::instance::MeKernelCell;
use host_state::{InitializationOutcome, MeHostState, run_fmi_initialization};

pub use error::{MePluginArity, MeSessionError, MeSessionLoss};
pub use options::{MeAdvanceOutcome, MeOutputCursor, MeSessionOptions, MeSessionOptionsInput};

use error::latched_failure;
use options::trace_capacity;
use selected_values::{TraceChannels, select_outputs};
use visible_values::VisibleLayout;

use super::{
    MeEventCause, MeExecutionBackend, MeInstanceConfig, MeModelSource, SolveMeKernel,
    integrator::{
        MeAcceptedStep, MeAdvanceRequest, MeContinuousPoint, MeDerivativeController,
        MeIntegrationError, MeIntegratorBackend, MeNumericalSetup, MeStepProposal,
        accepted_step_roundoff, canonical_coordinate, reachable_bound, sample_complete,
        time_only::TimeOnlyIntegrator,
    },
    root::{
        MeRootApplication, MeRootSearchPolicy, RootScanTarget, RootScanWorkspace, accept_step,
        scan_accepted_interval_with_workspace,
    },
    trace::{MeTraceRecorder, TraceObservationRole},
};
use crate::{
    runtime::timeout::TimeoutBudget,
    solver::{SimResult, SimTermination, SimVariableMeta},
};

/// One instantiated FMI 3 ME component retained across runs.
///
/// Instantiation performs the eager compiles a component's runtime owns, so a
/// prepared simulation keeps exactly one instance and restores its original
/// defaults per run. Native reset returns the same storage to preparation;
/// continuation snapshots are a separate operation.
///
/// It exposes no derivative handle and no host of its own: the only way to use
/// the instance is [`Self::lease`], which takes `&mut self`.
pub struct MeRetainedComponent {
    kernel: Rc<MeKernelCell>,
    state_count: usize,
    leases: u64,
}

impl MeRetainedComponent {
    /// Copy only newly committed diagnostics at an explicitly requested reporting boundary.
    pub fn diagnostics_since(&self, first: usize) -> (Vec<crate::SimDiagnostic>, usize) {
        self.kernel.diagnostics_since(first)
    }
    /// `fmi3InstantiateModelExchange` plus the original-default reset owner.
    pub fn instantiate(
        source: MeModelSource<'_>,
        config: &MeInstanceConfig,
        execution_backend: Option<MeExecutionBackend>,
    ) -> Result<Self, MeSessionError> {
        let kernel =
            SolveMeKernel::instantiate_with_execution_backend(source, config, execution_backend)?;
        Ok(Self::from_kernel(kernel))
    }

    /// Prepare the same native resource without inventing initialization time.
    #[cfg(feature = "native-wasm")]
    pub fn prepare_retained_native_wasm(
        source: MeModelSource<'_>,
        code: &rumoca_exec_wasm::PreparedNativeWasmCode,
    ) -> Result<Self, super::MeError> {
        let pending = super::MePendingNativeComponent::instantiate(source, code)?;
        let state_count = pending.continuous_state_count();
        Ok(Self {
            kernel: Rc::new(MeKernelCell::prepared(pending)),
            state_count,
            leases: 0,
        })
    }

    /// Actual FMI EnterInitializationMode activates the same resource once.
    #[cfg(feature = "native-wasm")]
    pub fn enter_initialization_mode(
        &mut self,
        config: &MeInstanceConfig,
    ) -> Result<(), super::MeError> {
        self.kernel.enter_initialization_mode(config)
    }

    fn from_kernel(kernel: SolveMeKernel) -> Self {
        let state_count = kernel.continuous_state_count();
        Self {
            kernel: Rc::new(MeKernelCell::new(kernel)),
            state_count,
            leases: 0,
        }
    }

    /// Consume the actual native Initialization Mode kernel into the common host owner.
    /// This admits no new engine and preserves its source reset receipt.
    #[cfg(feature = "native-wasm")]
    pub fn from_initializing_native_kernel(
        kernel: SolveMeKernel,
    ) -> Result<Self, (Box<SolveMeKernel>, super::MeError)> {
        if !kernel.has_native_resource()
            || kernel.initialization_state() != super::lifecycle::MeState::InitializationMode
        {
            return Err((
                Box::new(kernel),
                super::MeError::Contract {
                    reason: "native host handoff requires its actual Initialization Mode kernel"
                        .to_owned(),
                },
            ));
        }
        Ok(Self::from_kernel(kernel))
    }

    /// FMI Reset restores the original instance source without inventing startTime.
    pub fn reset(&mut self) -> Result<(), MeSessionError> {
        self.kernel.reset()?;
        Ok(())
    }

    #[must_use]
    pub fn state_count(&self) -> usize {
        self.state_count
    }

    /// Read options from the actual Initialization Mode request, without a guest copy.
    pub fn initialization_options(&self) -> Result<MeSessionOptions, MeSessionError> {
        let config = self.kernel.initialization_configuration()?;
        let kernel = self.kernel.borrow()?;
        super::driver::fmi_session_options(kernel.root_location(), &config)
    }

    pub fn terminate(&mut self) -> Result<(), MeSessionError> {
        self.kernel.terminate()?;
        Ok(())
    }

    #[cfg(feature = "native-wasm")]
    pub fn native_value_count(
        &self,
        references: &[u32],
        kind: rumoca_ir_solve::SolveVariableValueKind,
    ) -> Result<usize, super::MeError> {
        self.kernel.native_value_count(references, kind)
    }

    /// Runs this component has been leased for, each one an initialization.
    #[must_use]
    pub const fn lease_count(&self) -> u64 {
        self.leases
    }

    /// Lease the sole FMI instance: complete an actual initialization handoff
    /// or restore source defaults and initialize the next run.
    ///
    /// The exclusive `&mut self` borrow travels into the returned host and into
    /// every session built from it, so no second host can exist and the
    /// component cannot be reset behind a live session. Use this when a
    /// prepared simulation reuses one instance across runs.
    pub fn lease(
        &mut self,
        options: MeSessionOptions,
    ) -> Result<MeComponentHost<'_>, MeSessionError> {
        self.leases += 1;
        self.kernel
            .prepare_lease(options.start_time(), options.stop_time())?;
        self.host_over_component(options)
    }

    /// Consume the component into a single host.
    ///
    /// The stronger of the two exclusivity proofs: after this call there is no
    /// other handle to the instance at all, which is what an open live session
    /// needs, because it must own its component rather than borrow one.
    pub fn into_lease(
        self,
        options: MeSessionOptions,
    ) -> Result<MeComponentHost<'static>, MeSessionError> {
        self.kernel
            .prepare_host(options.start_time(), options.stop_time())?;
        let host = build_host_state(Rc::clone(&self.kernel), options)?;
        Ok(MeComponentHost {
            host,
            owned_component: Some(self),
            lease: PhantomData,
        })
    }

    fn host_over_component(
        &self,
        options: MeSessionOptions,
    ) -> Result<MeComponentHost<'_>, MeSessionError> {
        let host = build_host_state(Rc::clone(&self.kernel), options)?;
        Ok(MeComponentHost {
            host,
            owned_component: None,
            lease: PhantomData,
        })
    }
}

/// Construct the host state with every aggregate already valid.
///
/// The derivative controller is minted here, per lease, from the same single
/// instance: `MeRetainedComponent::lease(&mut self)` is what proves only one
/// lease — and therefore only one controller — exists at a time.
fn build_host_state(
    kernel: Rc<MeKernelCell>,
    options: MeSessionOptions,
) -> Result<MeHostState, MeSessionError> {
    let (state_count, indicator_count, channels, max_step_duration_reference) = {
        let borrowed = kernel.borrow()?;
        let channels = if options.records_trace() {
            let description = borrowed.model_description();
            select_outputs(
                description.output_names.to_vec(),
                description.output_meta.to_vec(),
                options.output_variables(),
            )?
        } else {
            TraceChannels::default()
        };
        (
            borrowed.continuous_state_count(),
            borrowed.event_indicator_count(),
            channels,
            borrowed.max_step_duration_value_reference(),
        )
    };
    let capacity = trace_capacity(&options);
    let mut trace = MeTraceRecorder::new(
        channels.names,
        channels.meta,
        state_count,
        capacity,
        channels.selection,
        channels.source_width,
    )?;
    let outcome = run_fmi_initialization(
        &mut *kernel.borrow_mut()?,
        &options,
        options.records_trace(),
    )?;
    let root_location = *kernel.borrow()?.root_location();
    let policy = build_policy(&options, &outcome, state_count, &root_location)?;
    if let Some(values) = &outcome.initial_values {
        trace.record_slice(
            TraceObservationRole::Initialization,
            options.start_time(),
            values,
        )?;
    }
    let terminated = outcome.termination.is_some();
    let mut states = outcome.states;
    states.resize(state_count, 0.0);
    let derivatives = MeDerivativeController::over_kernel(Rc::clone(&kernel))?;
    Ok(MeHostState {
        kernel,
        max_step_duration_reference,
        derivatives,
        policy,
        trace,
        budget: TimeoutBudget::new(options.max_wall_seconds()),
        time: options.start_time(),
        states,
        retained_indicators: Vec::new(),
        retained_interval: None,
        next_event_time: outcome.next_event_time,
        termination: outcome.termination,
        terminated,
        state_count,
        indicator_count,
        inputs: IndexMap::new(),
        event_streak_time: None,
        event_streak_count: 0,
        sliding: rumoca_ir_solve::fmi::SlidingModes::new(indicator_count),
        usability: Cell::new(None),
        options,
    })
}

fn build_policy(
    options: &MeSessionOptions,
    outcome: &InitializationOutcome,
    state_count: usize,
    root_location: &rumoca_ir_solve::fmi::RootLocationPlan,
) -> Result<Option<MeRootSearchPolicy>, MeSessionError> {
    if outcome.termination.is_some() {
        // A session that terminated during initialization never scans, so it
        // holds no policy at all rather than an invented one.
        return Ok(None);
    }
    MeRootSearchPolicy::new(
        options.root_scan_resolution(),
        options.root_location_tolerance(),
        options.absolute_tolerance(),
        options.relative_tolerance(),
        outcome.nominals.clone(),
        state_count,
        *root_location,
    )
    .map(Some)
}

/// An instantiated, initialized FMI 3 ME component awaiting its plugin.
pub struct MeComponentHost<'lease> {
    host: MeHostState,
    owned_component: Option<MeRetainedComponent>,
    lease: PhantomData<&'lease ()>,
}

impl MeComponentHost<'_> {
    /// The checked numerical configuration a plugin may scale with.
    ///
    /// The host validated these nominals for its own root policy; the plugin
    /// never queries component nominal policy itself.
    pub fn numerical_setup(
        &self,
        initial_step_hint: Option<f64>,
    ) -> Result<MeNumericalSetup, MeSessionError> {
        let nominals = self.host.policy()?.nominals().to_vec();
        Ok(MeNumericalSetup::new(
            self.host.options.relative_tolerance(),
            self.host.options.absolute_tolerance(),
            nominals,
            self.host.state_count,
            initial_step_hint,
        )?)
    }

    #[must_use]
    pub fn state_count(&self) -> usize {
        self.host.state_count
    }

    #[must_use]
    pub fn is_terminated(&self) -> bool {
        self.host.terminated
    }

    #[must_use]
    pub fn termination(&self) -> Option<&SimTermination> {
        self.host.termination.as_ref()
    }

    pub fn output_names(&self) -> Result<Vec<String>, MeSessionError> {
        self.host.output_names()
    }

    pub fn output_meta(&self) -> Result<Vec<SimVariableMeta>, MeSessionError> {
        self.host.output_meta()
    }

    /// Publish the trace of a run that terminated during initialization.
    #[must_use]
    pub fn finish(self) -> SimResult {
        self.host.finish_trace()
    }

    /// Attach the numerical plugin and start the master algorithm.
    ///
    /// `None` selects the time-only plugin, which is the only admissible choice
    /// for a component with zero continuous states.
    pub fn into_session<'lease, 'plugin>(
        self,
        backend: Option<Box<dyn MeIntegratorBackend + 'plugin>>,
    ) -> Result<MeSimulationSession<'lease, 'plugin>, MeSessionError>
    where
        Self: 'lease,
    {
        self.into_session_with_numerical_observation(backend, None)
    }
}

/// One natural step accepted and scanned but not yet committed, holding the
/// live yield it serves from its continuous extension (issue #513).
struct DeferredCrossing {
    step: MeAcceptedStep,
    located: Option<MeRootApplication>,
    observed_time: f64,
    observed_states: Vec<f64>,
}

/// The one FMI 3 ME master algorithm.
pub struct MeSimulationSession<'lease, 'plugin> {
    host: MeHostState,
    owned_component: Option<MeRetainedComponent>,
    backend: Box<dyn MeIntegratorBackend + 'plugin>,
    numerical_observation: Option<super::numerical_observation::HostWriter>,
    scan_workspace: RefCell<RootScanWorkspace>,
    /// A live yield served from inside a natural step that is not yet committed
    /// (issue #513): observation cadence must not change the trajectory.
    deferred: Option<DeferredCrossing>,
    /// The exact yield a deferring session reported when its committed point
    /// ended within roundoff of it (issue #513): the caller sees its own time.
    snapped_yield: Option<f64>,
    /// The order `visible_values` keys its entries in, kept so a caller can
    /// read the same values without rebuilding every name on each step.
    visible_layout: RefCell<Option<VisibleLayout>>,
    /// Whether no event indicator can move between this session's own input
    /// writes, derived on the first scan.
    indicators_held: std::cell::OnceCell<bool>,
    lease: PhantomData<&'lease ()>,
}

impl MeSimulationSession<'_, '_> {
    /// This observes the existing log; it evaluates no source effect or warning site.
    pub fn diagnostics_since(&self, first: usize) -> (Vec<crate::SimDiagnostic>, usize) {
        self.host.kernel.diagnostics_since(first)
    }
    // -- public incremental surface ----------------------------------------

    /// The session's coordinate as its caller sees it: a deferred live yield
    /// (issue #513) stands before the accepted point of the step that holds it.
    #[must_use]
    pub fn time(&self) -> f64 {
        match (&self.deferred, self.snapped_yield) {
            (Some(deferred), _) => deferred.observed_time,
            (None, Some(snapped)) => snapped,
            (None, None) => self.host.time,
        }
    }

    /// The horizon held by this actual driver, rather than a caller's copy.
    #[must_use]
    pub fn stop_time(&self) -> Option<f64> {
        self.host.options.stop_time()
    }

    pub fn terminate(&mut self) -> Result<(), MeSessionError> {
        self.require_live()?;
        // Terminate where the caller stands: a deferred live yield (issue #513)
        // becomes the accepted point first, exactly as for an input change.
        self.truncate_deferred_at_observation()?;
        self.snapped_yield = None;
        if self.host.terminated {
            return Ok(());
        }
        self.host.terminate_component(None)
    }

    #[cfg(feature = "native-wasm")]
    pub fn native_value_count(
        &self,
        references: &[u32],
        kind: rumoca_ir_solve::SolveVariableValueKind,
    ) -> Result<usize, MeSessionError> {
        self.require_live()?;
        Ok(self.host.kernel.native_value_count(references, kind)?)
    }

    #[must_use]
    pub fn state_count(&self) -> usize {
        self.host.state_count
    }

    #[must_use]
    pub fn termination(&self) -> Option<&SimTermination> {
        self.host.termination.as_ref()
    }

    #[must_use]
    pub fn is_terminated(&self) -> bool {
        self.host.terminated
    }

    pub fn output_names(&self) -> Result<Vec<String>, MeSessionError> {
        self.host.output_names()
    }

    pub fn input_names(&self) -> Vec<String> {
        self.host
            .kernel
            .with_model(|model| {
                model
                    .problem
                    .solve_layout
                    .input_scalar_names()
                    .iter()
                    .collect()
            })
            .unwrap_or_default()
    }

    pub fn output_meta(&self) -> Result<Vec<SimVariableMeta>, MeSessionError> {
        self.host.output_meta()
    }

    /// Batched `fmi3GetFloat64` over every output at the current coordinate.
    pub fn output_values(&self) -> Result<Vec<f64>, MeSessionError> {
        self.require_live()?;
        match self.off_point_observation() {
            Some((time, states)) => self.host.observe_off_point(time, states),
            None => Ok(self.host.observe_current()?),
        }
    }

    /// Whether every event indicator is fixed while this session holds the
    /// component's inputs, so that an accepted interval needs no root scan.
    pub(super) fn indicators_held_between_input_writes(&self) -> Result<bool, MeSessionError> {
        if let Some(held) = self.indicators_held.get() {
            return Ok(*held);
        }
        let held = self
            .host
            .kernel
            .borrow()?
            .indicators_held_between_input_writes();
        Ok(*self.indicators_held.get_or_init(|| held))
    }

    /// Current visible values keyed by name, including host-applied inputs.
    pub fn visible_values(&self) -> Result<IndexMap<String, f64>, MeSessionError> {
        self.visible_values_with_names()
    }

    fn visible_values_with_names(&self) -> Result<IndexMap<String, f64>, MeSessionError> {
        let _span = tracing::debug_span!("me_visible_values").entered();
        let names = {
            let _span = tracing::debug_span!("me_output_names").entered();
            self.output_names()?
        };
        let values = {
            let _span = tracing::debug_span!("me_output_values").entered();
            self.output_values()?
        };
        if names.len() != values.len() {
            return Err(MeSessionError::Contract {
                reason: format!(
                    "the component returned {} output values for {} declared outputs",
                    values.len(),
                    names.len()
                ),
            });
        }
        let mut visible: IndexMap<String, f64> = names.into_iter().zip(values).collect();
        for (name, value) in &self.host.inputs {
            visible.insert(name.clone(), *value);
        }
        Ok(visible)
    }

    /// Restart the session at `start_time` from the pristine component state.
    ///
    /// Every piece of session-owned evidence and every cache is discarded
    /// together: trace rows, inputs, termination, the time-event cache, the
    /// event streak, the timeout budget, and the plugin's history
    pub fn reset(&mut self, start_time: f64) -> Result<(), MeSessionError> {
        self.require_usable()?;
        // Rejecting an inadmissible restart coordinate moves nothing, so it
        // leaves an ordinary live session; everything after it does move the
        // component and the host caches together.
        let options = self.host.options.restarted_at(start_time)?;
        self.deferred = None;
        self.snapped_yield = None;
        let restarted = self.restart_session(options);
        self.host.guard_mutation(MeSessionLoss::Restart, restarted)
    }

    /// Discard every cache and rebuild the whole lifecycle.
    fn restart_session(&mut self, options: MeSessionOptions) -> Result<(), MeSessionError> {
        self.host
            .kernel
            .restart(options.start_time(), options.stop_time())?;
        self.host.trace.clear();
        self.host.inputs.clear();
        self.host.termination = None;
        self.host.terminated = false;
        self.host.next_event_time = None;
        self.host.retained_indicators.clear();
        self.host.retained_interval = None;
        self.host.event_streak_time = None;
        self.host.event_streak_count = 0;
        self.host.sliding.reset();
        self.host.budget = TimeoutBudget::new(options.max_wall_seconds());
        self.host.options = options;

        let outcome = run_fmi_initialization(
            &mut *self.host.kernel.borrow_mut()?,
            &self.host.options,
            self.host.options.records_trace(),
        )?;
        let root_location = *self.host.kernel.borrow()?.root_location();
        self.host.policy = build_policy(
            &self.host.options,
            &outcome,
            self.host.state_count,
            &root_location,
        )?;
        if let Some(values) = &outcome.initial_values {
            self.host
                .record_initialization(self.host.options.start_time(), values)?;
        }
        self.host.time = self.host.options.start_time();
        self.host.states = outcome.states;
        self.host.states.resize(self.host.state_count, 0.0);
        self.host.next_event_time = outcome.next_event_time;
        self.host.terminated = outcome.termination.is_some();
        self.host.termination = outcome.termination;
        self.start_plugin()
    }

    /// Advance the master algorithm to `yield_time`, materializing every soft
    /// observation the cursor requests on the way.
    pub fn advance_to(
        &mut self,
        yield_time: f64,
        cursor: &mut MeOutputCursor,
    ) -> Result<MeAdvanceOutcome, MeSessionError> {
        self.require_usable()?;
        if !yield_time.is_finite() {
            return Err(MeSessionError::Contract {
                reason: format!("advance_to requires a finite yield boundary, got {yield_time}"),
            });
        }
        let now = self.time();
        let roundoff = accepted_step_roundoff(now, 0.0);
        if yield_time - now < -roundoff {
            return Err(MeSessionError::Contract {
                reason: format!(
                    "advance_to({yield_time}) would move the session backward from t={now}"
                ),
            });
        }
        self.snapped_yield = None;
        if let Some(outcome) = self.serve_deferred(yield_time, cursor)? {
            return Ok(outcome);
        }
        let defer = self.defers_yields(cursor);
        loop {
            if self.host.terminated {
                return Ok(MeAdvanceOutcome::Terminated);
            }
            self.host.budget.check()?;
            let resolved = self.resolve_without_advance(yield_time, cursor)?;
            if let LoopStep::Finished(outcome) = resolved {
                self.snap_to_yield(defer, outcome, yield_time);
                return Ok(outcome);
            }
            // A step that fails numerically after a trial read an unwritten
            // value reports that authored failure, with the step's own error
            // in its text, however the step failed (advance, root location,
            // acceptance); an authored assertion keeps its own report.
            let deferred = matches!(resolved, LoopStep::Advance)
                && self
                    .advance_one_accepted_step(yield_time, cursor)
                    .map_err(|error| error.after_trial_fault(&self.host.derivatives))?;
            if deferred {
                return Ok(MeAdvanceOutcome::Yielded);
            }
        }
    }

    /// A deferring session's natural step can end within roundoff of the
    /// yield; the caller still stands exactly on the yield it asked for.
    fn snap_to_yield(&mut self, defer: bool, outcome: MeAdvanceOutcome, yield_time: f64) {
        if defer
            && matches!(outcome, MeAdvanceOutcome::Yielded)
            && self.host.time.to_bits() != yield_time.to_bits()
        {
            self.snapped_yield = Some(yield_time);
        }
    }

    /// A live session with nothing scheduled (no stop time, no output cursor)
    /// treats a yield as an observation, not a step boundary (issue #513).
    /// A native component's typed value references read and write the
    /// component's own coordinate, so it keeps every yield a step boundary.
    fn defers_yields(&self, cursor: &MeOutputCursor) -> bool {
        self.host.options.stop_time().is_none()
            && cursor.peek().is_none()
            && self
                .host
                .kernel
                .borrow()
                .is_ok_and(|kernel| !kernel.has_native_resource())
    }

    /// Serve `yield_time` from a deferred natural step when it lies inside it
    /// (before its end and before any located root); otherwise commit that step
    /// exactly as an undeferred one and let the master loop continue.
    ///
    /// Serving is an advance like any other, so the wall budget is checked
    /// first. Soft observations a newly supplied cursor requests up to the
    /// yield are materialized from the same retained extension, so adding an
    /// output schedule never cuts the natural step; an observation behind the
    /// caller's coordinate is refused before anything moves.
    fn serve_deferred(
        &mut self,
        yield_time: f64,
        cursor: &mut MeOutputCursor,
    ) -> Result<Option<MeAdvanceOutcome>, MeSessionError> {
        let Some(observed_time) = self.deferred.as_ref().map(|d| d.observed_time) else {
            return Ok(None);
        };
        self.host.budget.check()?;
        let roundoff = accepted_step_roundoff(observed_time, 0.0);
        if let Some(observation) = cursor.peek()
            && observation - observed_time < -roundoff
        {
            return Err(MeSessionError::Contract {
                reason: format!(
                    "the output schedule requests t={observation} behind t={observed_time}"
                ),
            });
        }
        let decision = {
            let deferred = self.deferred.as_ref().expect("checked above");
            self.decide_yield(deferred, yield_time)?
        };
        let at_yield = match decision {
            YieldDecision::Serve => None,
            YieldDecision::Commit => Some(None),
            YieldDecision::CommitAt(application) => Some(Some(application)),
        };
        if at_yield.is_none() {
            self.materialize_nominals_before(yield_time, cursor)?;
            let mut states = try_filled(self.host.state_count, 0.0, "deferred live observation")?;
            self.sample_states(yield_time, &mut states)?;
            if cursor
                .peek()
                .is_some_and(|observation| observation - yield_time <= roundoff)
            {
                self.host
                    .record_off_point(TraceObservationRole::Nominal, yield_time, &states)?;
                cursor.advance();
            }
            let deferred = self.deferred.as_mut().expect("checked above");
            deferred.observed_time = yield_time;
            deferred.observed_states = states;
            return Ok(Some(MeAdvanceOutcome::Yielded));
        }
        let deferred = self.deferred.take().expect("checked above");
        let located = at_yield.flatten().or(deferred.located);
        let finished = self.finish_accepted_step(&deferred.step, located, cursor);
        self.host
            .guard_mutation(MeSessionLoss::NumericalStep, finished)?;
        Ok(None)
    }

    pub(super) fn clear_snapped_yield(&mut self) {
        self.snapped_yield = None;
    }

    /// An input change at a deferred observation is a real discontinuity:
    /// truncate the natural step there, exactly as a located root is applied.
    pub(super) fn truncate_deferred_at_observation(&mut self) -> Result<(), MeSessionError> {
        let Some(deferred) = self.deferred.take() else {
            return Ok(());
        };
        let truncated = self.truncate_at(deferred.observed_time, &deferred.observed_states);
        self.host
            .guard_mutation(MeSessionLoss::NumericalStep, truncated)
    }

    fn truncate_at(&mut self, time: f64, states: &[f64]) -> Result<(), MeSessionError> {
        {
            let _span = tracing::debug_span!("me_adopt_projected_point").entered();
            self.host.adopt_projected_point(time, states)?;
        }
        let point = self.host.checked_point()?;
        self.run_observed_lifecycle(
            super::numerical_observation::LifecycleCall::TruncateReset,
            |backend| backend.truncate_reset(&point),
        )?;
        self.host.retained_interval = None;
        let completed = {
            let _span = tracing::debug_span!("me_completed_integrator_step").entered();
            self.host.completed_integrator_step()?
        };
        {
            let _span = tracing::debug_span!("me_refresh_indicators").entered();
            self.host.refresh_retained_indicators()?;
        }
        if completed.terminate_simulation {
            self.host.terminate_at_current_point(
                "the component requested termination at a truncated live observation",
            )?;
            return Ok(());
        }
        if completed.enter_event_mode {
            let cause = if completed.basis_change {
                MeEventCause::BasisChange
            } else {
                MeEventCause::StateEvent
            };
            self.process_event_boundary(cause, time)?;
        }
        Ok(())
    }

    /// Drive the whole defined experiment through the same incremental session.
    ///
    /// There is no second event or integration loop here: the batch call only
    /// supplies the output cursor and the final yield boundary.
    pub fn run_to_stop(&mut self, cursor: &mut MeOutputCursor) -> Result<(), MeSessionError> {
        let stop = self
            .host
            .options
            .stop_time()
            .ok_or_else(|| MeSessionError::Contract {
                reason: "a batch run requires a defined experiment stop time".to_owned(),
            })?;
        self.advance_to(stop, cursor)?;
        Ok(())
    }

    /// Publish the trace the session owns.
    #[must_use]
    pub fn finish(self) -> SimResult {
        self.host.finish_trace()
    }

    fn require_live(&self) -> Result<(), MeSessionError> {
        self.require_usable()?;
        if self.host.terminated {
            return Err(MeSessionError::Contract {
                reason: "the component is Terminated; no further FMI call is legal".to_owned(),
            });
        }
        Ok(())
    }

    /// Refuse a session that stopped being usable.
    ///
    /// Terminal by construction: some pair of correlated owners names different
    /// states and nothing here can re-establish that, so the session is an
    /// explicit non-reusable failed session. Metadata inspection and consuming
    /// the already durable trace stay available; every mutating or evaluating
    /// call is refused.
    fn require_usable(&self) -> Result<(), MeSessionError> {
        match self.host.usability_loss() {
            Some(loss) => Err(MeSessionError::SessionNotReusable { loss }),
            None => Ok(()),
        }
    }

    // -- plugin lifecycle --------------------------------------------------

    fn start_plugin(&mut self) -> Result<(), MeSessionError> {
        if self.host.terminated {
            // A component that terminated during initialization is never asked
            // for another FMI value, and no plugin history is meaningful.
            return Ok(());
        }
        self.restart_plugin_history()
    }

    fn restart_plugin_history(&mut self) -> Result<(), MeSessionError> {
        let point = self.host.checked_point()?;
        let handle = self.host.derivatives.issue_handle();
        self.record_current_numerical_policy();
        {
            let _span = tracing::debug_span!("me_restart_plugin").entered();
            self.run_observed_lifecycle(
                super::numerical_observation::LifecycleCall::Initialize,
                |backend| backend.initialize(&point, handle),
            )?;
        }
        // A restarted plugin holds no accepted interval, so no left limit can
        // be sampled from one until the next accepted step.
        self.host.retained_interval = None;
        let _span = tracing::debug_span!("me_refresh_indicators").entered();
        self.host.refresh_retained_indicators()
    }

    /// Run exactly one plugin call that may evaluate the component.
    ///
    /// This is the whole activation policy of SPEC_0044 §6's retained-handle
    /// ruling, owned once in this order:
    ///
    /// 1. surface any already-latched failure and stop, because it is a
    ///    request the backend made from outside every host wrapper: the
    ///    capability was inactive, so nothing was evaluated and nothing moved,
    ///    and it must be reported rather than cleared;
    /// 2. open the window by guard, for this call and nothing else;
    /// 3. execute the one plugin call;
    /// 4. close the window **infallibly**, including on a backend error or a
    ///    panic;
    /// 5. join the newly latched failure ahead of whatever the backend
    ///    returned, so a generic library error — or an `Ok` — can never hide
    ///    the typed component, discard, or misuse failure that caused it; and
    /// 6. restore the accepted point fallibly under the dual-failure rule,
    ///    because the plugin evaluated derivatives at trial coordinates the
    ///    session never adopted.
    ///
    /// A backend that panics exits through the same steps rather than around
    /// them: the window is closed by its guard, and steps 5 and 6 are the one
    /// caught-excursion close every host excursion shares, so the accepted point
    /// is restored through the same transaction, the session records why it is
    /// no longer callable, and then the **original** payload resumes unwinding.
    /// It is never rendered into prose and never converted into a library error,
    /// so an embedding that catches it sees exactly what its plugin threw and
    /// holds a session that refuses every later evaluation
    fn run_with_derivatives<T>(
        &mut self,
        body: impl FnOnce(&mut dyn MeIntegratorBackend) -> Result<T, MeIntegrationError>,
    ) -> Result<T, MeSessionError> {
        self.run_with_derivatives_until(None, body)
    }

    fn run_with_derivatives_until<T>(
        &mut self,
        event_boundary: Option<f64>,
        body: impl FnOnce(&mut dyn MeIntegratorBackend) -> Result<T, MeIntegrationError>,
    ) -> Result<T, MeSessionError> {
        if let Some(stale) = self.host.derivatives.take_error() {
            // An inactive request cannot move the component, so this needs no
            // restoration transaction and must not open a window.
            return Err(latched_failure(stale));
        }
        let Self { host, backend, .. } = self;
        host.settle_caught_excursion(|| {
            let outcome = {
                let window = host.derivatives.activate_until(event_boundary);
                let outcome = body(backend.as_mut());
                drop(window);
                outcome
            };
            debug_assert!(
                !host.derivatives.is_active(),
                "the activation window closes before any fallible host work"
            );
            match host.derivatives.take_error() {
                Some(latched) => Err(latched_failure(latched)),
                None => match host.derivatives.settle_discard(outcome.is_ok()) {
                    Some(cause) => Err(latched_failure(cause)),
                    None => outcome.map_err(MeSessionError::from),
                },
            }
        })
    }

    /// Evaluate the plugin's native continuous extension.
    ///
    /// The session stands on its own accepted point here, so nothing above this
    /// call moved the component and nothing below it could: the sampler's own
    /// unwind has only the plugin's interior history to lose, and that loss is
    /// committed before the payload resumes.
    fn sample_states(&self, time: f64, states: &mut [f64]) -> Result<(), MeSessionError> {
        match caught_sample(self.backend.as_ref(), &self.host.derivatives, time, states) {
            Ok(sampled) => sampled,
            Err(payload) => {
                self.host.mark_unusable(MeSessionLoss::NumericalStep);
                std::panic::resume_unwind(payload);
            }
        }
    }

    // -- master algorithm --------------------------------------------------

    /// Resolve everything the session owes at, or behind, its own coordinate
    /// before it asks for a numerical advance.
    ///
    /// Coincidence is `|delta| <= roundoff` in both directions; a coordinate
    /// that lies *strictly* behind the session is a typed contract failure, not
    /// a coincidence to be processed backward.
    fn resolve_without_advance(
        &mut self,
        yield_time: f64,
        cursor: &mut MeOutputCursor,
    ) -> Result<LoopStep, MeSessionError> {
        let now = self.host.time;
        let roundoff = accepted_step_roundoff(now, 0.0);

        if let Some(event) = self.host.next_event_time {
            if event - now < -roundoff {
                return Err(MeSessionError::Contract {
                    reason: format!("the cached next event {event} lies behind t={now}"),
                });
            }
            if event - now <= roundoff {
                self.process_event_boundary(MeEventCause::TimeEvent, event)?;
                return Ok(LoopStep::Continue);
            }
        }

        if let Some(observation) = cursor.peek() {
            if observation - now < -roundoff {
                return Err(MeSessionError::Contract {
                    reason: format!(
                        "the output schedule still requests t={observation} behind t={now}"
                    ),
                });
            }
            if observation - now <= roundoff {
                self.materialize_reached_observation(now)?;
                cursor.advance();
                return Ok(LoopStep::Continue);
            }
        }

        if let Some(stop) = self.host.options.stop_time()
            && stop - now <= roundoff
        {
            // The defined experiment is complete.  FMI termination is a real
            // component lifecycle transition, not merely a host-side flag;
            // perform it here after the final coincident observation/event has
            // been materialized and before reporting success.
            self.host.terminate_component(None)?;
            return Ok(LoopStep::Finished(MeAdvanceOutcome::ReachedStop));
        }
        if yield_time - now <= roundoff {
            return Ok(LoopStep::Finished(MeAdvanceOutcome::Yielded));
        }
        Ok(LoopStep::Advance)
    }

    /// One accepted numerical step, as an explicit transaction.
    ///
    /// Everything rejectable — the fresh maximum-duration read, the bound
    /// arithmetic, and the checked request — is proven **before** the plugin is
    /// asked to move, so those failures stay ordinary and leave a live session.
    /// From `backend.advance` onward the plugin's private history has no
    /// rollback proof, so any failure through the proposal proof, the scan and
    /// its refinement, truncation, the completed-step callback, Event Mode, or
    /// trace publication ends the session while returning the original typed
    /// failure.
    fn advance_one_accepted_step(
        &mut self,
        yield_time: f64,
        cursor: &mut MeOutputCursor,
    ) -> Result<bool, MeSessionError> {
        let defer = self.defers_yields(cursor);
        // A deferring session bounds the step by its own fixed horizon, never by
        // the caller's yield, so the step sequence is independent of cadence.
        let bound = if defer {
            self.deferred_observation_bound()?
        } else {
            yield_time
        };
        let request = self.build_advance_request(bound, cursor)?;
        let stepped = self.take_one_numerical_step(request, defer.then_some(yield_time), cursor);
        self.host
            .guard_mutation(MeSessionLoss::NumericalStep, stepped)
    }

    /// Lend the request for one advance, then consume it into the proposal.
    ///
    /// The plugin returns raw numbers, and `request` is the one value this
    /// stack frame owns: it is lent for exactly the `advance` call, cannot be
    /// cloned, and is then moved into [`MeStepProposal::bind`]. So the proposal
    /// that comes out holds the actual host-issued coordinates the plugin was
    /// serving, by construction rather than by comparison, and there is no
    /// foreign, cached, or plugin-supplied request it could have been built
    /// from instead. Every coordinate the candidate reports (its start,
    /// direction, finiteness, bounds, and state arity) is proved during that
    /// move, against the linked component's own width, before any later stage
    /// may consume it.
    fn take_one_numerical_step(
        &mut self,
        request: MeAdvanceRequest,
        deferred_yield: Option<f64>,
        cursor: &mut MeOutputCursor,
    ) -> Result<bool, MeSessionError> {
        let event_boundary = self.host.next_event_time;
        let state_count = self.host.state_count;
        // Only a step that made no progress fails the call, so after an
        // acknowledged discard it is reported as that discard: the retries
        // shrank the step until it made none. Every other refusal of the
        // proposal is a contract failure and is reported as itself.
        let bound = self.run_with_derivatives_until(event_boundary, |backend| {
            let candidate = backend.advance(&request)?;
            match MeStepProposal::bind(request, candidate, state_count) {
                Err(stalled @ MeIntegrationError::NoProgress { .. }) => Err(stalled),
                bound => Ok(bound),
            }
        })?;
        let proposal = bound?;
        let (step, located) = self.accept_and_scan(proposal)?;
        if let Some(yield_time) = deferred_yield {
            let crossing = DeferredCrossing {
                observed_time: yield_time,
                observed_states: Vec::new(),
                step,
                located,
            };
            let located = match self.decide_yield(&crossing, yield_time)? {
                YieldDecision::Serve => {
                    // The served part of the step is the caller's trajectory now.
                    self.require_finite_at_refused_times(
                        crossing.step.previous().time(),
                        yield_time,
                    )?;
                    let mut states =
                        try_filled(self.host.state_count, 0.0, "deferred live observation")?;
                    self.sample_states(yield_time, &mut states)?;
                    self.deferred = Some(DeferredCrossing {
                        observed_states: states,
                        ..crossing
                    });
                    return Ok(true);
                }
                YieldDecision::Commit => crossing.located,
                YieldDecision::CommitAt(at_yield) => Some(at_yield),
            };
            self.finish_accepted_step(&crossing.step, located, cursor)?;
            return Ok(false);
        }
        self.finish_accepted_step(&step, located, cursor)?;
        Ok(false)
    }

    /// Prove every coordinate of one request before anything moves.
    fn build_advance_request(
        &mut self,
        yield_time: f64,
        cursor: &MeOutputCursor,
    ) -> Result<MeAdvanceRequest, MeSessionError> {
        let now = self.host.time;
        let roundoff = accepted_step_roundoff(now, 0.0);
        let mut hard_stop = self
            .host
            .options
            .stop_time()
            .filter(|stop| *stop - now > roundoff);
        if let Some(event) = self
            .host
            .next_event_time
            .filter(|event| *event - now > roundoff)
        {
            hard_stop = Some(hard_stop.map_or(event, |stop| stop.min(event)));
        }
        let max_step_duration = self.host.read_max_step_duration()?;
        let latest = reachable_bound(now, hard_stop, yield_time, max_step_duration);
        let observation = cursor
            .peek()
            .filter(|time| *time - now > roundoff && *time - latest <= roundoff);
        Ok(MeAdvanceRequest::new(
            self.host.checked_point()?,
            hard_stop,
            yield_time,
            observation,
            max_step_duration,
        )?)
    }

    /// Validate the plugin's sampler over the whole accepted interval, then
    /// scan the resulting host-issued proof for the earliest domain change.
    ///
    /// Endpoint validation is unconditional: a model with no event indicators
    /// still owes the accepted-step sampler contract,
    /// and only the validated [`MeSampledStep`] can be scanned at all
    fn accept_and_scan(
        &mut self,
        proposal: MeStepProposal,
    ) -> Result<(MeAcceptedStep, Option<MeRootApplication>), MeSessionError> {
        let step = self.accept_proposal(proposal)?;
        crate::runtime::hotpath_stats::inc_solver_step();
        self.host.sliding.begin_interval();
        debug_assert!(
            step.order() > 0,
            "a checked accepted step always carries a positive declared order"
        );
        // The plugin now holds a native continuous extension over exactly this
        // interval, and the host has proved it. Every left-limit materialization
        // below samples that retained interval, so it is tracked from here until
        // a truncate or a history restart destroys it.
        self.host.retained_interval = Some((step.previous().time(), step.accepted().time()));
        let retained = std::mem::take(&mut self.host.retained_indicators);
        let located = self.scan_with_retained(&step, &retained);
        self.host.retained_indicators = retained;
        Ok((step, located?))
    }

    /// Commit one accepted, scanned interval: apply its located root, or
    /// complete its endpoint.
    fn finish_accepted_step(
        &mut self,
        step: &MeAcceptedStep,
        located: Option<MeRootApplication>,
        cursor: &mut MeOutputCursor,
    ) -> Result<(), MeSessionError> {
        let reached = located
            .as_ref()
            .map_or(step.accepted().time(), |application| {
                application.application().time()
            });
        self.require_finite_at_refused_times(step.previous().time(), reached)?;
        self.host
            .derivatives
            .clear_trial_fault_through(step.accepted().time());
        match located {
            Some(application) if !self.coincides_with_time_event(step, &application)? => {
                crate::runtime::hotpath_stats::inc_root_hit();
                self.record_sliding_modes(&application)?;
                self.apply_located_root(step, &application, cursor)
            }
            _ => self.commit_accepted_endpoint(step, cursor),
        }
    }

    /// Evaluate the model on the accepted trajectory at every refused trial
    /// time this step covers, from `start` through `end`.
    ///
    /// A trial refused because a value was not finite is retried with a smaller
    /// step, and a later step may then cross the refused time with no stage
    /// there. Where the accepted trajectory itself has no finite value, the run
    /// ends with the component's own error, as it would had a stage landed
    /// there; where it has one, the refused trial lay off the trajectory.
    fn require_finite_at_refused_times(&self, start: f64, end: f64) -> Result<(), MeSessionError> {
        let refused = self.host.derivatives.take_refused_times_through(start, end);
        if refused.is_empty() {
            return Ok(());
        }
        let width = self.host.state_count;
        let mut states = try_filled(width, 0.0, "refused trial states")?;
        let mut derivatives = try_filled(width, 0.0, "refused trial derivatives")?;
        let event_boundary = self.host.next_event_time;
        for time in refused {
            self.sample_states(time, &mut states)?;
            self.host.settle_caught_excursion(|| {
                self.host
                    .derivatives
                    .evaluate_on_trajectory(time, &states, event_boundary, &mut derivatives)
                    .map_err(|error| latched_failure(MeIntegrationError::from(error)))
            })?;
        }
        Ok(())
    }

    /// Record a state event in the plan's sliding-mode history (SPEC_0044
    /// ME-EVENT-005), and count one applied without refinement.
    fn record_sliding_modes(
        &mut self,
        application: &MeRootApplication,
    ) -> Result<(), MeSessionError> {
        let policy = self.host.policy()?;
        let plan = policy.root_location();
        let gap = plan.sliding_gap(policy.scan_resolution());
        let streak = plan.sliding_streak();
        if application.sliding() {
            crate::runtime::fallbacks::note_sliding_mode(application.changed_indicators());
        }
        self.host.sliding.record_event(
            application.application().time(),
            application.changed_indicators(),
            gap,
            streak,
        );
        Ok(())
    }

    /// Whether a located root is the scheduled time event this step reaches,
    /// under the component's `RootLocationPlan` (SPEC_0044 ME-EVENT-004); the
    /// endpoint's time-event iteration then handles it.
    fn coincides_with_time_event(
        &self,
        step: &MeAcceptedStep,
        application: &MeRootApplication,
    ) -> Result<bool, MeSessionError> {
        let Some(event_time) = self.host.reached_cached_event_time(step.accepted().time()) else {
            return Ok(false);
        };
        let start = step.previous().time();
        Ok(self
            .host
            .kernel
            .borrow()?
            .root_location()
            .coincides_with_time_event(
                application.application().time(),
                event_time,
                start,
                step.accepted().time() - start,
            ))
    }

    fn scan_target(&self) -> SessionScanTarget<'_> {
        SessionScanTarget {
            kernel: &self.host.kernel,
            derivatives: &self.host.derivatives,
            backend: self.backend.as_ref(),
            budget: &self.host.budget,
            event_boundary: self.host.next_event_time,
        }
    }

    /// Prove the plugin's sampler covers the proposed interval.
    ///
    /// Wrapped in one excursion because the whole validation is component work
    /// away from the accepted point, and in the caught
    /// form because a sampler that unwinds out of the middle of it leaves that
    /// obligation to exactly this transaction.
    /// The proposal carries the consumed request, so the proof that leaves this
    /// call is a proof about the request the session actually served: the
    /// correlation travels through acceptance inside the value rather than
    /// alongside it.
    fn accept_proposal(&self, proposal: MeStepProposal) -> Result<MeAcceptedStep, MeSessionError> {
        self.host.settle_caught_excursion(|| {
            let policy = self.host.policy()?;
            accept_step(&mut self.scan_target(), policy, proposal)
        })
    }

    /// Scan and refine one accepted interval.
    ///
    /// The excursion covers the **entire** scan and its refinement, not each
    /// coordinate: the scan deliberately walks the component forward, and it is
    /// the exit — at the first domain change, at a component error, at an
    /// exhausted budget, at a failed reservation — that owes the accepted point
    /// back. A sampler that unwinds after an interior
    /// indicator evaluation already moved the component leaves through the same
    /// obligation, so this is the transaction that catches it, restores, and
    /// only then resumes.
    fn scan_with_retained(
        &self,
        step: &MeAcceptedStep,
        retained: &[f64],
    ) -> Result<Option<MeRootApplication>, MeSessionError> {
        // Every input write ends the accepted interval and refreshes the
        // retained indicators, so indicators that read only held values equal
        // the retained ones everywhere in it: sampling cannot find a crossing.
        if self.indicators_held_between_input_writes()? {
            self.host.budget.check()?;
            return Ok(None);
        }
        self.host.settle_caught_excursion(|| {
            let policy = self.host.policy()?;
            scan_accepted_interval_with_workspace(
                &mut self.scan_target(),
                policy,
                step,
                retained,
                &self.host.sliding,
                &mut self.scan_workspace.borrow_mut(),
            )
        })
    }

    /// Complete exactly one accepted endpoint.
    ///
    /// `fmi3CompletedIntegratorStep` commits the component's history, relation
    /// memory, and delay state, so every observation that must describe the
    /// *left* of an event at this endpoint retains its sampled states and FMU
    /// snapshot before the callback runs. Getters run only when an event needs
    /// that candidate: at a known time event or after `enterEventMode`, using
    /// the captured component state and restoring the completed state afterward.
    fn commit_accepted_endpoint(
        &mut self,
        step: &MeAcceptedStep,
        cursor: &mut MeOutputCursor,
    ) -> Result<(), MeSessionError> {
        let accepted = step.accepted();
        self.materialize_nominals_before(accepted.time(), cursor)?;
        // Establish the raw endpoint as the accepted anchor before observing
        // its continuous-left neighbor. A failed observation must restore this
        // accepted endpoint, while the plugin's native interval is still live.
        self.host.adopt_point(accepted.time(), accepted.states())?;
        let reached_time_event = self.host.reached_cached_event_time(accepted.time());
        let event_observation_time = reached_time_event.unwrap_or(accepted.time());
        let mut pending = self.capture_endpoint_event_left(event_observation_time)?;
        let projected = self
            .host
            .adopt_projected_point(accepted.time(), accepted.states())?;
        if projected {
            let point = self.host.checked_point()?;
            self.run_observed_lifecycle(
                super::numerical_observation::LifecycleCall::TruncateReset,
                |backend| backend.truncate_reset(&point),
            )?;
            self.host.retained_interval = None;
        }
        let reaches_time_event = reached_time_event.is_some();
        if reaches_time_event {
            self.publish_event_left(pending.take())?;
        }
        let completed = self.host.completed_integrator_step()?;
        self.host.refresh_retained_indicators()?;
        if completed.terminate_simulation {
            // Read the final row while the component is still live, then
            // transition; no getter runs afterwards.
            self.record_final_row()?;
            self.host.terminate_at_current_point(
                "the component requested termination at a completed integrator step",
            )?;
            return Ok(());
        }
        if completed.enter_event_mode {
            // The callback originated this event, so its pre-callback left
            // candidate is evaluated now. Every preceding nominal observation
            // is durable, so entering Event Mode here cannot strand evidence.
            self.publish_event_left(pending.take())?;
            let cause = if reaches_time_event {
                MeEventCause::TimeEvent
            } else if completed.basis_change {
                MeEventCause::BasisChange
            } else {
                MeEventCause::StateEvent
            };
            let event_time = reached_time_event.unwrap_or(self.host.time);
            self.process_event_boundary(cause, event_time)?;
        }
        // An endpoint that turned out not to be an event retains no candidate.
        Ok(())
    }

    /// Observe the event-left candidate of an accepted endpoint.
    ///
    /// This runs while the plugin's native interval still exists and before
    /// `fmi3CompletedIntegratorStep`, so the coordinate, the sampled states, and
    /// retained component context describe the same continuous-left point. The
    /// row's admissibility is decided here, before any FMI getter runs; the
    /// recorder makes its own atomic decision when the row is published.
    ///
    /// `None` means there is nothing to publish: the coordinate is inadmissible
    /// (SPEC_0050 leaves the row already standing at or behind it as the left
    /// evidence), or the plugin holds no retained interval covering it.
    fn capture_endpoint_event_left(
        &mut self,
        event_time: f64,
    ) -> Result<Option<PendingEventLeft>, MeSessionError> {
        if !self.host.options.records_trace() {
            return Ok(None);
        }
        let candidate = crate::timeline::event_left_limit_time(event_time);
        let Some(coordinate) = self.host.event_left_coordinate(candidate, event_time) else {
            return Ok(None);
        };
        let Some((previous, accepted)) = self.host.retained_interval else {
            return Ok(None);
        };
        if coordinate < previous || coordinate > accepted {
            return Ok(None);
        }
        let mut states = try_filled(self.host.state_count, 0.0, "event-left sample")?;
        self.sample_states(coordinate, &mut states)?;
        let component = self.host.kernel.borrow()?.fmu_state()?;
        Ok(Some(PendingEventLeft {
            coordinate,
            states,
            component,
        }))
    }

    /// Retain a captured left candidate as published evidence.
    fn publish_event_left(
        &mut self,
        pending: Option<PendingEventLeft>,
    ) -> Result<(), MeSessionError> {
        let Some(pending) = pending else {
            return Ok(());
        };
        let values = self.host.observe_saved_point(
            &pending.component,
            pending.coordinate,
            &pending.states,
        )?;
        self.host
            .record_observed(TraceObservationRole::EventLeft, pending.coordinate, &values)
    }

    fn apply_located_root(
        &mut self,
        step: &MeAcceptedStep,
        application: &MeRootApplication,
        cursor: &mut MeOutputCursor,
    ) -> Result<(), MeSessionError> {
        let event_time = application.application().time();
        if event_time < step.previous().time() || event_time > step.accepted().time() {
            return Err(MeSessionError::RootApplicationUnavailable {
                time: event_time,
                reason: format!(
                    "the located coordinate lies outside the accepted interval [{}, {}]",
                    step.previous().time(),
                    step.accepted().time()
                ),
            });
        }
        // SPEC_0044 §6's ordering, taken literally: everything that needs the
        // native interval is materialized while it still exists, in coordinate
        // order — pending nominals, then the *checked* event-left point, then
        // the application point.
        self.materialize_nominals_before(application.left().time(), cursor)?;
        self.materialize_nominals_at_left(application.left(), event_time, cursor)?;
        // The row coordinate and the component state/time read are the same
        // point: the checked `MeRootApplication::left()`. Labelling the
        // application observation as left evidence would invent a
        // coordinate/value pairing.
        self.materialize_event_left(application.left(), event_time)?;
        self.host
            .adopt_projected_point(event_time, application.application().states())?;
        // Only now is the uncompleted trial endpoint discarded. No sample is
        // requested after this point. The plugin re-establishes its history
        // through the retained capability, so this is an activated host call
        // and the application point is restored on both its exits.
        let point = self.host.checked_point()?;
        self.run_observed_lifecycle(
            super::numerical_observation::LifecycleCall::TruncateReset,
            |backend| backend.truncate_reset(&point),
        )?;
        self.host.retained_interval = None;
        self.host
            .kernel
            .borrow_mut()?
            .set_event_entry_left(application.left().time(), application.left().states());
        let completed = self.host.completed_integrator_step();
        // Only this root's event entry reads the left point.
        self.host.kernel.borrow_mut()?.clear_event_entry_left();
        let completed = completed?;
        if completed.terminate_simulation {
            self.host
                .record_from_component(TraceObservationRole::Nominal, self.host.time)?;
            self.host.terminate_at_current_point(
                "the component requested termination at a located event",
            )?;
            return Ok(());
        }
        self.enter_event_mode_and_settle(MeEventCause::StateEvent, event_time)
    }

    /// Enter Event Mode at a coordinate the session already stands on.
    ///
    /// This runs *after* the completed-step callback, so it materializes no
    /// observation of its own: the left evidence of an endpoint event was
    /// already observed and published pre-callback by
    /// [`Self::commit_accepted_endpoint`], and an event the session stands on
    /// without an intervening accepted step has no retained interval to sample
    fn process_event_boundary(
        &mut self,
        cause: MeEventCause,
        event_time: f64,
    ) -> Result<(), MeSessionError> {
        self.host.record_event_streak(event_time)?;
        self.enter_event_mode_and_settle(cause, event_time)
    }

    /// Publish the checked left-limit row of a located root.
    fn materialize_event_left(
        &mut self,
        left: &MeContinuousPoint,
        event_time: f64,
    ) -> Result<(), MeSessionError> {
        let Some(coordinate) = self.host.event_left_coordinate(left.time(), event_time) else {
            return Ok(());
        };
        self.host
            .record_off_point(TraceObservationRole::EventLeft, coordinate, left.states())
    }

    /// The complete Event Mode transition, as one transaction.
    ///
    /// Not only the continuous refresh: a failure in the discrete iteration or
    /// in re-entering Continuous-Time Mode leaves the component in a mode the
    /// host is no longer tracking, so it ends the session too
    fn enter_event_mode_and_settle(
        &mut self,
        cause: MeEventCause,
        event_time: f64,
    ) -> Result<(), MeSessionError> {
        self.host.derivatives.clear_trial_fault();
        self.host.derivatives.clear_refused_times();
        let settled = self.settle_event_mode(cause, event_time);
        self.host
            .guard_mutation(MeSessionLoss::EventRefresh, settled)
    }

    fn settle_event_mode(
        &mut self,
        cause: MeEventCause,
        event_time: f64,
    ) -> Result<(), MeSessionError> {
        // The session takes the exact event coordinate before the lifecycle
        // transition, so Event Mode is entered at the point the host names
        // rather than moving the component behind the host's back
        self.host.adopt_time(event_time)?;
        let discrete = self.host.run_event_mode(cause, event_time)?;
        self.complete_event_mode(discrete, event_time, true)
    }

    fn complete_event_mode(
        &mut self,
        discrete: super::MeDiscreteStates,
        event_time: f64,
        publish_observation: bool,
    ) -> Result<(), MeSessionError> {
        if let Some(termination) = discrete.terminate_simulation {
            // FMI: `terminateSimulation` ends the iteration immediately and
            // transitions to Terminated without another numerical request, even
            // when `discreteStatesNeedUpdate` is also true. The settled row is
            // read here, while Event Mode still makes the getters legal.
            if publish_observation {
                self.host.record_settled(event_time)?;
            }
            self.host.terminate_component(Some(termination))?;
            return Ok(());
        }
        {
            let _span = tracing::debug_span!("me_enter_continuous_time_mode").entered();
            self.host
                .kernel
                .borrow_mut()?
                .enter_continuous_time_mode()?;
        }
        // The boundary is set before the refresh: the retained indicators
        // refreshed there are the lower side of the next scan, which judges
        // against this boundary, not against the instant just settled.
        self.host.next_event_time = discrete.next_event_time;
        let _span = tracing::debug_span!("me_refresh_after_event").entered();
        self.refresh_after_event(
            discrete.values_of_continuous_states_changed,
            discrete.nominals_of_continuous_states_changed,
            event_time,
        )?;
        // A superdense chain at one coordinate publishes exactly one settled
        // row, at the end of the chain. Publishing per iteration would mint a
        // second settled row at one coordinate, which SPEC_0050 does not
        // authorize as a replacement.
        if publish_observation && !continues_at(discrete.next_event_time, event_time) {
            self.host.record_settled(event_time)?;
        }
        Ok(())
    }

    /// Publish a soft observation the session already stands on.
    ///
    /// The row carries the coordinate the session is actually on. If that
    /// coordinate is already published — the start row, or the settled row of an
    /// event at this instant — the schedule requests nothing new and no
    /// candidate is generated at all.
    fn materialize_reached_observation(&mut self, now: f64) -> Result<(), MeSessionError> {
        if self.host.already_published_at(now) {
            return Ok(());
        }
        self.host
            .record_from_component(TraceObservationRole::Nominal, now)
    }

    /// The last row of a run that terminated at a continuous coordinate.
    fn record_final_row(&mut self) -> Result<(), MeSessionError> {
        if self.host.already_published_at(self.host.time) {
            return Ok(());
        }
        self.host
            .record_from_component(TraceObservationRole::Nominal, self.host.time)
    }

    /// Commit the two continuous refreshes Event Mode may require, atomically.
    ///
    /// Event Mode may already have changed the component's continuous states,
    /// so from here the component, the host's state vector, the root policy's
    /// nominals, and the plugin's history must become the post-event model
    /// together. Any failure inside ends the session instead of leaving one of
    /// them on the pre-event model (SPEC_0044 §6's atomic-refresh rule). The
    /// surrounding Event Mode transaction records the loss
    /// for the whole transition, this step included.
    fn refresh_after_event(
        &mut self,
        values_changed: bool,
        nominals_changed: bool,
        event_time: f64,
    ) -> Result<(), MeSessionError> {
        let refreshed_states = if values_changed {
            let mut states = try_filled(self.host.state_count, 0.0, "refreshed continuous states")?;
            self.host
                .kernel
                .borrow()?
                .get_continuous_states(&mut states)?;
            Some(states)
        } else {
            None
        };
        let refreshed_policy = if nominals_changed {
            let nominals = self.host.read_nominals()?;
            Some(self.host.policy()?.with_nominals(nominals)?)
        } else {
            None
        };
        // Both refreshes commit only after both reads succeeded, so a failed
        // read or an invalid nominal leaves no partially refreshed host or
        // plugin state. The state adoption goes first because it is the one
        // step that can still fail: a failed component move restores the
        // previous point and leaves the policy untouched.
        self.host.adopt_owned(event_time, refreshed_states)?;
        if let Some(policy) = refreshed_policy {
            self.host.policy = Some(policy);
        }
        // Every event may change discrete values the derivatives read, so no
        // plugin history may span the boundary.
        self.restart_plugin_history()
    }

    // -- observation ownership ---------------------------------------------

    /// Nominal points from the checked event-left point up to the event lie
    /// inside the root's localization tolerance. The interpolant there can
    /// already be past the crossing while the relation still holds its
    /// pre-event value. Hold the value from the checked left time and states.
    fn materialize_nominals_at_left(
        &mut self,
        left: &MeContinuousPoint,
        boundary: f64,
        cursor: &mut MeOutputCursor,
    ) -> Result<(), MeSessionError> {
        while let Some(observation) = cursor.peek() {
            if observation >= boundary {
                return Ok(());
            }
            self.host.record_from_off_point(
                TraceObservationRole::Nominal,
                observation,
                left.time(),
                left.states(),
            )?;
            cursor.advance();
        }
        Ok(())
    }

    /// Materialize pending soft observations strictly before the boundary.
    /// The master revisits an observation exactly at the boundary after the
    /// event settles so that it carries the settled value.
    fn materialize_nominals_before(
        &mut self,
        boundary: f64,
        cursor: &mut MeOutputCursor,
    ) -> Result<(), MeSessionError> {
        let mut states = try_filled(self.host.state_count, 0.0, "soft observation sample")?;
        while let Some(observation) = cursor.peek() {
            if observation >= boundary {
                return Ok(());
            }
            self.sample_states(observation, &mut states)?;
            self.host
                .record_off_point(TraceObservationRole::Nominal, observation, &states)?;
            cursor.advance();
        }
        Ok(())
    }
}

/// Reserve a component-sized buffer without ever aborting on a failed
/// reservation.
///
/// Owned once, here, so every host path that claims typed allocation failure
/// actually has one. These are the *host's* buffers,
/// so exhaustion is [`MeSessionError::Allocation`] and never a component
/// failure.
pub(super) fn try_filled(
    entries: usize,
    value: f64,
    context: &'static str,
) -> Result<Vec<f64>, MeSessionError> {
    let mut values = Vec::new();
    values
        .try_reserve_exact(entries)
        .map_err(|_| MeSessionError::Allocation { context, entries })?;
    values.resize(entries, value);
    Ok(values)
}

/// Fallibly copy a component-sized slice.
pub(super) fn try_copied(
    source: &[f64],
    context: &'static str,
) -> Result<Vec<f64>, MeSessionError> {
    let mut values = try_filled(0, 0.0, context)?;
    values
        .try_reserve_exact(source.len())
        .map_err(|_| MeSessionError::Allocation {
            context,
            entries: source.len(),
        })?;
    values.extend_from_slice(source);
    Ok(values)
}

/// Whether the component scheduled another event at exactly this coordinate.
fn continues_at(next_event_time: Option<f64>, event_time: f64) -> bool {
    let coordinate = canonical_coordinate(event_time);
    next_event_time.is_some_and(|next| canonical_coordinate(next).to_bits() == coordinate.to_bits())
}

/// A left-limit coordinate sampled while the native interval exists, with its
/// pre-callback FMU state. Algebraics are evaluated only if an event needs it.
struct PendingEventLeft {
    coordinate: f64,
    states: Vec<f64>,
    component: super::MeFmuState,
}

/// One turn of the master loop.
enum LoopStep {
    /// Something was resolved without a numerical advance; re-enter the loop.
    Continue,
    /// The call is over.
    Finished(MeAdvanceOutcome),
    /// Ask the plugin for exactly one accepted internal step.
    Advance,
}

/// The scan's view of the component and the plugin's continuous extension.
///
/// It deliberately holds neither the accepted point nor the usability ledger:
/// the whole scan runs inside one
/// [`MeHostState::settle_caught_excursion`] transaction, so restoration and the
/// loss it implies are the caller's single obligation on every exit (returned
/// or unwound) rather than a per-coordinate one.
struct SessionScanTarget<'a> {
    kernel: &'a Rc<MeKernelCell>,
    derivatives: &'a MeDerivativeController,
    backend: &'a dyn MeIntegratorBackend,
    budget: &'a TimeoutBudget,
    /// The scheduled time event the accepted step stops at: an indicator at
    /// or past it is the event's left limit, exactly as the integrator
    /// evaluated the step, so a crossing before the event is not hidden by
    /// its post-event relations.
    event_boundary: Option<f64>,
}

impl RootScanTarget for SessionScanTarget<'_> {
    /// The scan has already walked the component off the accepted point, so a
    /// sampler that unwinds here must reach the enclosing scan transaction with
    /// nothing yet decided: it resumes the original payload untouched and lets
    /// that one transaction restore the point and record the loss its outcome
    /// implies.
    fn sample_states(&mut self, time: f64, states: &mut [f64]) -> Result<(), MeSessionError> {
        match caught_sample(self.backend, self.derivatives, time, states) {
            Ok(sampled) => sampled,
            Err(payload) => std::panic::resume_unwind(payload),
        }
    }

    fn indicators_at(
        &mut self,
        time: f64,
        states: &[f64],
        indicators: &mut Vec<f64>,
    ) -> Result<(), MeSessionError> {
        host_state::indicators_at_coordinate(
            self.kernel,
            time,
            self.event_boundary,
            states,
            indicators,
        )
    }

    fn check_budget(&self) -> Result<(), MeSessionError> {
        Ok(self.budget.check()?)
    }
}

/// The whole `sample` policy, owned once for both sampler wrappers.
///
/// The capability is deactivated throughout, so a plugin that reaches for the
/// component here latches the typed misuse failure instead of evaluating it,
/// and the host surfaces that rather than the sample.
///
/// A panic out of the sampler moves nothing for exactly that reason: with the
/// window closed the plugin could not have reached the component at all. It can
/// still leave the plugin's own interior history half written, and
/// `MeIntegratorBackend` promises no rollback of it, so the numerical step is
/// lost either way; *whether the accepted point is also lost* depends instead
/// on what the caller already did to the component, which only the caller knows.
/// The payload is therefore handed back rather than acted on: the direct
/// session sampler, which stands on its accepted point, commits the
/// numerical-history loss itself, while a sampler reached from inside a scan
/// leaves both decisions to the one enclosing transaction, so a failed
/// restoration is never hidden behind an already-written numerical step
fn caught_sample(
    backend: &dyn MeIntegratorBackend,
    derivatives: &MeDerivativeController,
    time: f64,
    states: &mut [f64],
) -> CaughtSample {
    let caught = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        sample_complete(backend, time, states)
    }));
    caught.map(|outcome| match derivatives.take_error() {
        Some(latched) => Err(latched_failure(latched)),
        None => outcome.map_err(MeSessionError::from),
    })
}

/// What one closed-capability sampler call produced: the typed sample outcome,
/// or the plugin's original panic payload for its caller to route.
type CaughtSample = Result<Result<(), MeSessionError>, Box<dyn std::any::Any + Send>>;

#[cfg(test)]
mod tests {
    use std::rc::Rc;

    use crate::fmi_me::{MeDerivativeHandle, MeStepCandidate};

    use super::*;

    /// A hostile sampler that reports success after writing only a prefix.
    struct PrefixSampler {
        written: usize,
    }

    impl MeIntegratorBackend for PrefixSampler {
        fn initialize(
            &mut self,
            _point: &MeContinuousPoint,
            _derivatives: MeDerivativeHandle,
        ) -> Result<(), MeIntegrationError> {
            Err(MeIntegrationError::contract(
                "not used by this sampler test",
            ))
        }

        fn advance(
            &mut self,
            _request: &MeAdvanceRequest,
        ) -> Result<MeStepCandidate, MeIntegrationError> {
            Err(MeIntegrationError::contract(
                "not used by this sampler test",
            ))
        }

        fn sample(&self, _time: f64, states: &mut [f64]) -> Result<(), MeIntegrationError> {
            for state in states.iter_mut().take(self.written) {
                *state = 0.0;
            }
            Ok(())
        }

        fn truncate_reset(&mut self, _point: &MeContinuousPoint) -> Result<(), MeIntegrationError> {
            Err(MeIntegrationError::contract(
                "not used by this sampler test",
            ))
        }
    }

    /// A successful sampler must replace every entry, including entries whose
    /// correct value is zero. This is the adversarial case a zero-filled host
    /// buffer could not distinguish from a backend that wrote nothing.
    #[test]
    fn an_incomplete_sampler_write_cannot_reuse_a_zero_or_stale_buffer_entry() {
        let derivatives =
            MeDerivativeController::over_closure(2, Rc::new(|_time, _states| vec![0.0, 0.0]));
        for (written, missing) in [(0, 0), (1, 1)] {
            let mut states = [0.0, 7.0];
            let failure =
                caught_sample(&PrefixSampler { written }, &derivatives, 0.25, &mut states)
                    .expect("the hostile sampler returned rather than panicked")
                    .expect_err("a successful no-write or partial write is incomplete");
            assert!(matches!(
                failure,
                MeSessionError::Integration(MeIntegrationError::Contract { .. })
            ));
            assert!(
                failure.to_string().contains(&format!("index {missing}")),
                "the first omitted entry is identified: {failure}"
            );
        }

        let mut states = [7.0, 7.0];
        caught_sample(
            &PrefixSampler { written: 2 },
            &derivatives,
            0.25,
            &mut states,
        )
        .expect("the complete sampler returned rather than panicked")
        .expect("finite zeros are valid when every entry was actually written");
        assert_eq!(states, [0.0, 0.0]);
    }

    /// The host's own component-sized buffers are the same category: a failed
    /// reservation is never an FMI component failure.
    #[test]
    fn a_host_buffer_reservation_failure_is_the_same_allocation_category() {
        let failure = try_filled(usize::MAX, 0.0, "oversized host buffer")
            .expect_err("an unrepresentable reservation cannot succeed");
        assert!(matches!(
            failure,
            MeSessionError::Allocation {
                context: "oversized host buffer",
                ..
            }
        ));
    }
}

#[cfg(feature = "native-wasm")]
macro_rules! retained_native_accessors {
    ($set:ident, $get:ident, $value:ty) => {
        impl MeRetainedComponent {
            pub fn $set(
                &mut self,
                references: &[u32],
                values: &[$value],
            ) -> Result<(), super::MeError> {
                self.kernel.$set(references, values)
            }
            pub fn $get(
                &self,
                references: &[u32],
                values: &mut [$value],
            ) -> Result<(), super::MeError> {
                self.kernel.$get(references, values)
            }
        }
    };
}
#[cfg(feature = "native-wasm")]
retained_native_accessors!(set_native_integer, get_native_integer, i64);
#[cfg(feature = "native-wasm")]
retained_native_accessors!(set_boolean, get_boolean, bool);
#[cfg(feature = "native-wasm")]
retained_native_accessors!(set_native_float64, get_native_float64, f64);
