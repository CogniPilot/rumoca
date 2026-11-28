mod caches;

mod indicators;
mod kinematic;
#[cfg(test)]
mod tests;

use rumoca_ir_solve::ScalarSlot;

use super::event_boundary::event_boundary_horizon;
use super::*;
use rumoca_ir_solve::fmi::{FmiIndicatorPlan, IndicatorZeroSide};

#[cfg(test)]
pub(crate) use indicators::IndicatorStorageIdentity;
use indicators::{indicator_reading_value, reserve_indicator_scratch};

#[cfg(all(test, feature = "native-wasm"))]
thread_local! {
    static FAIL_INITIALIZATION_ENTRY: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// The next kernel Initialization Mode entry on this thread fails.
#[cfg(all(test, feature = "native-wasm"))]
pub(in crate::fmi_me) fn fail_initialization_entry() {
    FAIL_INITIALIZATION_ENTRY.with(|fault| fault.set(true));
}

/// Which algebraic slots an observation coordinate settles. Everything else
/// a public observation refreshes (delay values, clock activation lanes and
/// the observation-time discrete rows) is refreshed in both.
#[derive(Clone, Copy)]
enum ObservationScope {
    /// Every algebraic and output slot: the public observation.
    Public,
    /// The closure the unclocked event consumers read (event conditions,
    /// discrete rows and event actions), as Solve IR issues it in the event
    /// refresh plan.
    EventConsumers,
}

pub(super) struct ResolvedInstanceFacts {
    root_location: rumoca_ir_solve::fmi::RootLocationPlan,
    indicator_plan: FmiIndicatorPlan,
    max_step_duration_value_reference: Option<u32>,
    lifecycle: MeLifecycle,
}

#[cfg(feature = "native-wasm")]
impl ResolvedInstanceFacts {
    pub(super) fn lifecycle(&self) -> MeLifecycle {
        self.lifecycle
    }
    pub(super) fn restore_lifecycle(&mut self, state: MeState) {
        self.lifecycle.restore(state);
    }

    #[cfg(feature = "native-wasm")]
    pub(super) fn recover_native(
        mut kernel: SolveMeKernel,
    ) -> (Self, rumoca_exec_wasm::NativeTransport) {
        let resource = kernel
            .native_transport
            .take()
            .expect("adopted kernel owns its native resource")
            .into_inner();
        (Self::recover_facts(kernel), resource)
    }

    pub(super) fn recover_facts(kernel: SolveMeKernel) -> Self {
        Self {
            root_location: kernel.root_location,
            indicator_plan: kernel.indicator_plan,
            max_step_duration_value_reference: kernel.max_step_duration_value_reference,
            lifecycle: kernel.lifecycle,
        }
    }
}

impl SolveMeKernel {
    pub(crate) fn continuous_state_derivatives_into(
        &self,
        derivatives: &mut [f64],
    ) -> Result<(), MeError> {
        if derivatives.len() != self.state_count {
            return Err(contract(format!(
                "continuous-state derivative buffer has {} entries for {} states",
                derivatives.len(),
                self.state_count,
            )));
        }
        self.require_active_lifecycle("get_continuous_state_derivatives")?;
        let time = self.continuous_eval_time();
        if self.copy_cached_derivative_into(time, &self.states, derivatives) {
            return Ok(());
        }
        let settle = self.numerics_settle();
        self.with_delay_evaluation_params(time, &self.states, |params| {
            self.state_derivatives_at_parameters(time, params, settle, derivatives)
        })
        .map_err(|error| error.at_stage(MeStage::Integration))?
        .map_err(|error| error.at_stage(MeStage::Integration))?;
        self.cache_derivative(time, &self.states, derivatives);
        Ok(())
    }

    pub(crate) fn event_indicators_into(&self, indicators: &mut [f64]) -> Result<(), MeError> {
        let indicator_count = self.indicator_plan.len();
        if indicators.len() != indicator_count {
            return Err(contract(format!(
                "event-indicator buffer has {} entries for {} indicators",
                indicators.len(),
                indicator_count,
            )));
        }
        self.require_active_lifecycle("get_event_indicators")?;
        if indicator_count == 0 {
            return Ok(());
        }
        let time = self.continuous_eval_time();
        self.with_delay_evaluation_params(time, &self.states, |params| {
            if self.copy_cached_root_conditions_into(time, &self.states, params, indicators) {
                return Ok(());
            }
            let mut settled_guess = self.cached_continuous_solver_y(time, &self.states, params);
            self.evaluate_inventory_indicators(time, params, &mut settled_guess, indicators)?;
            self.apply_indicator_zero_sides(params, indicators);
            self.cache_root_conditions_at_parameters(time, &self.states, params, indicators);
            Ok(())
        })
        .map_err(|error| error.at_stage(MeStage::Integration))?
        .map_err(|error: MeError| error.at_stage(MeStage::Integration))?;
        Ok(())
    }

    /// Read every FMI indicator position through the resolved plan.
    ///
    /// The plan already decides which runtime vectors this model reads, so the
    /// only per-read cost is the evaluation each declared position needs. A
    /// dynamic-time deadline is the one source that needs a settled algebraic
    /// coordinate of its own; a root-only inventory keeps the root search's
    /// own restricted refresh.
    fn evaluate_inventory_indicators(
        &self,
        time: f64,
        params: &[f64],
        settled_guess: &mut Option<SettledIndicatorCoordinate>,
        indicators: &mut [f64],
    ) -> Result<(), MeError> {
        // A dynamic-time deadline needs a settled coordinate of its own, and
        // between events a root refresh starts from the committed seed
        // (SPEC_0044 ME-PROJ-005), never from the declared start values; a
        // root-only inventory without a seed keeps the root search's own
        // restricted refresh.
        let needs_settled = self.indicator_plan.reads_deadlines() || self.seed_active();
        if needs_settled && settled_guess.is_none() {
            *settled_guess = Some(SettledIndicatorCoordinate {
                kind: SettledCoordinateKind::Algebraic,
                values: self.solver_y_at_parameters(time, params)?,
            });
        }
        if self.indicator_plan.reads_deadlines()
            && let Some(coordinate) = settled_guess
            && coordinate.kind == SettledCoordinateKind::Derivative
        {
            self.runtime.complete_algebraic_after_derivative(
                time,
                &mut coordinate.values,
                params,
                ALGEBRAIC_REFRESH_TOL,
                UPDATE_MAX_ITERS,
            )?;
            coordinate.kind = SettledCoordinateKind::Algebraic;
        }
        let mut root_values = self.indicator_root_scratch.borrow_mut();
        let mut deadlines = self.indicator_deadline_scratch.borrow_mut();
        if self.indicator_plan.reads_root_values() {
            root_values.fill(0.0);
            self.evaluate_root_conditions(time, params, settled_guess, &mut root_values)?;
        }
        if self.indicator_plan.reads_deadlines() {
            let guess = settled_guess
                .as_ref()
                .map(|coordinate| coordinate.values.as_slice())
                .ok_or_else(|| {
                    contract("FMI dynamic-time indicators need a settled algebraic coordinate")
                })?;
            self.runtime
                .eval_dynamic_time_event_rows_into(time, guess, params, &mut deadlines)?;
        }
        for (indicator, entry) in indicators.iter_mut().zip(self.indicator_plan.entries()) {
            *indicator = indicator_reading_value(entry.reading(), time, &root_values, &deadlines)?;
        }
        Ok(())
    }

    /// Report an exact zero on the side the plan assigned that position.
    fn apply_indicator_zero_sides(&self, params: &[f64], indicators: &mut [f64]) {
        for (position, (indicator, entry)) in indicators
            .iter_mut()
            .zip(self.indicator_plan.entries())
            .enumerate()
        {
            if *indicator != 0.0 {
                continue;
            }
            *indicator = match entry.zero_side() {
                IndicatorZeroSide::Positive => f64::EPSILON,
                IndicatorZeroSide::NonPositive => -f64::EPSILON,
                IndicatorZeroSide::Frozen => self.frozen_indicator_zero(position, params),
            };
        }
    }

    /// The side the previous completed point froze one indicator on.
    fn frozen_indicator_zero(&self, position: usize, params: &[f64]) -> f64 {
        if let Some(ScalarSlot::P { index, .. }) =
            self.indicator_plan.relation_memory_target(position)
            && let Some(memory) = params.get(index)
        {
            return if *memory > 0.5 {
                -f64::EPSILON
            } else {
                f64::EPSILON
            };
        }
        if self
            .frozen_indicator_positive
            .get(position)
            .copied()
            .unwrap_or(false)
        {
            f64::EPSILON
        } else {
            -f64::EPSILON
        }
    }

    fn evaluate_root_conditions(
        &self,
        time: f64,
        params: &[f64],
        settled_guess: &mut Option<SettledIndicatorCoordinate>,
        indicators: &mut [f64],
    ) -> Result<(), MeError> {
        // Solve retains relation roots that are useful during initialization
        // and event iteration but are not continuously monitored FMI
        // indicators. The checked root plan keeps the complete positional
        // vector while neutralizing those non-search rows, so the common host
        // cannot turn a parameter-static or purely algebraic relation into a
        // spurious state event.
        match settled_guess {
            Some(coordinate)
                if coordinate.kind == SettledCoordinateKind::Algebraic
                    && self
                        .runtime
                        .algebraic_settled_coordinate_can_refresh_roots()? =>
            {
                self.runtime
                    .eval_root_search_conditions_after_algebraic_settle_into(
                        time,
                        params,
                        &mut coordinate.values,
                        ALGEBRAIC_REFRESH_TOL,
                        UPDATE_MAX_ITERS,
                        indicators,
                    )
                    .map_err(MeError::from)?;
                Ok(())
            }
            Some(coordinate)
                if coordinate.kind == SettledCoordinateKind::Derivative
                    && self
                        .runtime
                        .derivative_settled_coordinate_can_refresh_roots()? =>
            {
                self.runtime
                    .eval_root_search_conditions_after_derivative_settle_into(
                        time,
                        params,
                        &mut coordinate.values,
                        ALGEBRAIC_REFRESH_TOL,
                        UPDATE_MAX_ITERS,
                        indicators,
                    )
                    .map_err(MeError::from)?;
                Ok(())
            }
            Some(coordinate) => {
                self.runtime
                    .eval_root_search_conditions_with_guess_into(
                        time,
                        &self.states,
                        params,
                        &mut coordinate.values,
                        ALGEBRAIC_REFRESH_TOL,
                        UPDATE_MAX_ITERS,
                        indicators,
                    )
                    .map_err(MeError::from)?;
                Ok(())
            }
            None => {
                self.runtime
                    .eval_root_search_conditions_into(
                        time,
                        &self.states,
                        params,
                        ALGEBRAIC_REFRESH_TOL,
                        UPDATE_MAX_ITERS,
                        indicators,
                    )
                    .map_err(MeError::from)?;
                Ok(())
            }
        }
    }

    /// Freeze the standard indicator domains at one completed point and retain
    /// any domain changes for the next argument-free Event Mode transition.
    ///
    /// This is component-owned state: the host classifies roots for location,
    /// while the component independently observes the standard callback at its
    /// own accepted coordinate. No crossing vector crosses the FMI boundary.
    pub(super) fn complete_indicator_domains(&mut self) -> Result<bool, MeError> {
        self.observe_indicator_domains(true)
    }

    fn observe_indicator_domains(&mut self, capture_pre: bool) -> Result<bool, MeError> {
        let count = self.indicator_plan.len();
        if count == 0 {
            self.frozen_indicator_positive.clear();
            self.pending_root_crossings.clear();
            return Ok(false);
        }
        let mut indicators = std::mem::take(&mut self.indicator_value_scratch);
        let read = self.event_indicators_into(&mut indicators);
        self.indicator_value_scratch = indicators;
        read?;
        let mut current = std::mem::take(&mut self.indicator_domain_scratch);
        current.clear();
        current.extend(
            self.indicator_value_scratch
                .iter()
                .map(|indicator| *indicator > 0.0),
        );
        if self.frozen_indicator_positive.len() != count {
            std::mem::swap(&mut self.frozen_indicator_positive, &mut current);
            self.indicator_domain_scratch = current;
            self.pending_root_crossings.clear();
            return Ok(false);
        }

        let domain_changed = self
            .frozen_indicator_positive
            .iter()
            .zip(&current)
            .any(|(before, after)| before != after);
        if !domain_changed {
            self.indicator_domain_scratch = current;
            self.pending_root_crossings.clear();
            return Ok(false);
        }
        if capture_pre {
            self.capture_event_entry()?;
        }
        let mut crossings = std::mem::take(&mut self.pending_root_crossings);
        crossings.clear();
        crossings.extend(
            self.frozen_indicator_positive
                .iter()
                .zip(&current)
                .enumerate()
                .filter(|(_, (before, after))| before != after)
                .filter_map(|(position, (_, after))| {
                    Some(RootCrossing {
                        index: self.indicator_plan.crossing_root_index(position)?,
                        post_relation_memory_value: if *after { 0.0 } else { 1.0 },
                    })
                }),
        );
        self.pending_root_crossings = crossings;
        std::mem::swap(&mut self.frozen_indicator_positive, &mut current);
        self.indicator_domain_scratch = current;
        Ok(true)
    }

    /// Seed the domain cache after Event Mode from the settled component state.
    ///
    /// A typed relation-memory target decides an exact-zero `Previous` root;
    /// roots without such a target retain the side the completed-step callback
    /// froze. Static strict/non-strict roots were already oriented by their
    /// checked `RootZeroDomain`.
    pub(super) fn seed_settled_indicator_domains(&mut self) -> Result<(), MeError> {
        let count = self.indicator_plan.len();
        if count == 0 {
            self.frozen_indicator_positive.clear();
            return Ok(());
        }
        let mut indicators = std::mem::take(&mut self.indicator_value_scratch);
        let read = self.event_indicators_into(&mut indicators);
        self.indicator_value_scratch = indicators;
        read?;
        let settled = self
            .indicator_value_scratch
            .iter()
            .map(|indicator| *indicator > 0.0)
            .collect();
        self.frozen_indicator_positive = settled;
        Ok(())
    }

    /// Capture the component's own pre-event values before relation-memory
    /// overrides are consumed by Event Mode.
    pub(super) fn capture_event_entry(&mut self) -> Result<(), MeError> {
        let pre_y = self.solver_y_at_time(self.time)?;
        self.pending_event_pre_y = Some(pre_y);
        self.pending_event_pre_p = Some(self.params.clone());
        Ok(())
    }

    /// The identity of the resolved indicator table and of the storage every
    /// indicator read uses.
    ///
    /// The plan shape comes from the constructor and the buffer addresses are
    /// the ones reserved with it, so a step that rebuilt or regrew either would
    /// change this value.
    #[cfg(test)]
    pub(crate) fn verification_indicator_storage(&self) -> IndicatorStorageIdentity {
        let mut domain_buffers = [
            self.frozen_indicator_positive.as_ptr() as usize,
            self.indicator_domain_scratch.as_ptr() as usize,
        ];
        domain_buffers.sort_unstable();
        IndicatorStorageIdentity {
            entries: self
                .indicator_plan
                .entries()
                .iter()
                .map(|entry| {
                    (
                        entry.reading(),
                        entry.zero_side(),
                        entry.crossing_root_index(),
                    )
                })
                .collect(),
            root_value_len: self.indicator_plan.root_value_len(),
            deadline_len: self.indicator_plan.deadline_len(),
            root_buffer: self.indicator_root_scratch.borrow().as_ptr() as usize,
            deadline_buffer: self.indicator_deadline_scratch.borrow().as_ptr() as usize,
            value_buffer: self.indicator_value_scratch.as_ptr() as usize,
            domain_buffers,
        }
    }

    #[cfg(test)]
    pub(crate) fn verification_observable_state(&self) -> (MeState, u64, Vec<u64>, Vec<u64>) {
        (
            self.lifecycle.state(),
            self.time.to_bits(),
            self.states.iter().map(|value| value.to_bits()).collect(),
            self.params.iter().map(|value| value.to_bits()).collect(),
        )
    }

    #[cfg(test)]
    pub(crate) fn verification_canonicalize_committed_event_view(
        &mut self,
        event_time: f64,
        solver_y: &mut [f64],
    ) -> Result<(), MeError> {
        self.canonicalize_committed_event_view(event_time, solver_y, &mut Vec::new())
    }

    #[cfg(test)]
    pub(crate) fn verification_continuous_linearization_cache_matches(
        &self,
        time: f64,
        state: &[f64],
        parameters: &[f64],
    ) -> bool {
        self.continuous_linearization_cache_matches(time, state, parameters)
    }

    #[cfg(test)]
    pub(crate) fn verification_cache_continuous_linearization(
        &self,
        time: f64,
        state: &[f64],
        parameters: &[f64],
        solver_y: &[f64],
    ) {
        self.solver_y_guess.borrow_mut().clone_from_slice(solver_y);
        self.cache_continuous_linearization(time, state, parameters);
    }

    /// A write to the solver guess that leaves its values as they are.
    #[cfg(test)]
    pub(crate) fn verification_touch_solver_guess(&self) {
        drop(self.solver_y_guess.borrow_mut());
    }

    #[cfg(test)]
    pub(crate) fn verification_matches_snapshot(&self, saved: &MeFmuState) -> bool {
        if !Rc::ptr_eq(&saved.instance_brand, &self.instance_brand) {
            return false;
        }
        let state = &saved.component;
        self.lifecycle.state() == state.lifecycle
            && self.stop_time.to_bits() == state.stop_time.to_bits()
            && self.time.to_bits() == state.time.to_bits()
            && option_float_bit_eq(self.event_boundary, state.event_boundary)
            && option_float_bit_eq(self.post_event_eval_time, state.post_event_eval_time)
            && self.event_anchor_time.to_bits() == state.event_anchor_time.to_bits()
            && float_slice_bit_eq(&self.states, &state.states)
            && float_slice_bit_eq(&self.params, &state.params)
            && self.stop_schedule.bit_eq(&state.stop_schedule)
            && option_event_entry_bit_eq(self.pending_event_entry, state.pending_event_entry)
            && option_event_entry_bit_eq(self.last_event_entry, state.last_event_entry)
            && option_event_stop_bit_eq(self.pending_event_stop, state.pending_event_stop)
            && self.advance_state_to_event_right_limit == state.advance_state_to_event_right_limit
            && self.state_time_coincidence == state.state_time_coincidence
            && self.initial_event_pending == state.initial_event_pending
            && root_crossings_bit_eq(&self.pending_root_crossings, &state.pending_root_crossings)
            && option_float_vec_bit_eq(&self.pending_event_pre_y, &state.pending_event_pre_y)
            && option_float_vec_bit_eq(&self.pending_event_pre_p, &state.pending_event_pre_p)
            && option_float_vec_bit_eq(&self.boundary_event_pre_y, &state.boundary_event_pre_y)
            && option_float_vec_bit_eq(&self.boundary_event_pre_p, &state.boundary_event_pre_p)
            && float_slice_bit_eq(&self.solver_y_guess.borrow(), &state.solver_y_guess)
            && float_slice_bit_eq(
                &self.delay_params_scratch.borrow(),
                &state.delay_params_scratch,
            )
            && float_slice_bit_eq(
                &self.delay_solver_y_scratch.borrow(),
                &state.delay_solver_y_scratch,
            )
            && derivative_cache_bit_eq(
                self.derivative_cache.borrow().as_ref(),
                state.derivative_cache.as_ref(),
            )
            && root_cache_bit_eq(self.root_cache.borrow().as_ref(), state.root_cache.as_ref())
            && continuous_linearization_cache_bit_eq(
                self.snapshot_settled_coordinate().as_ref(),
                state.continuous_linearization_cache.as_ref(),
            )
            && observations_bit_eq(&self.initial_observations, &state.initial_observations)
            && option_float_bit_eq(self.max_step_duration, state.max_step_duration)
            && self.last_projection_changed == state.last_projection_changed
            && termination_bit_eq(self.termination.as_ref(), state.termination.as_ref())
            && option_float_vec_bit_eq(
                &self.settled_initialization_y,
                &state.settled_initialization_y,
            )
            && self.active_chart == state.active_chart
            && self.active_reference.map(f64::to_bits) == state.active_reference.map(f64::to_bits)
            && self.chart_runtimes_match_snapshots(&state.runtimes)
    }

    /// Whether every reduced-chart runtime matches a saved snapshot, in chart
    /// index order. A model with no folding first-integral group compares its
    /// single primary runtime against the single saved snapshot.
    #[cfg(test)]
    fn chart_runtimes_match_snapshots(
        &self,
        snapshots: &[Option<crate::runtime::solve_runtime::SolveRuntimeSnapshot>],
    ) -> bool {
        match &self.reduced_charts {
            None => snapshots
                .first()
                .and_then(Option::as_ref)
                .is_some_and(|snapshot| self.runtime.as_ref().matches_snapshot(snapshot)),
            Some(charts) => charts.match_snapshots(snapshots),
        }
    }

    pub(super) fn require_lifecycle_transition(
        &self,
        command: MeLifecycleCommand,
    ) -> Result<(), MeError> {
        self.lifecycle
            .next(command)
            .map(|_| ())
            .map_err(lifecycle_contract)
    }

    pub(super) fn commit_lifecycle_transition(
        &mut self,
        command: MeLifecycleCommand,
    ) -> Result<(), MeError> {
        self.lifecycle
            .transition(command)
            .map_err(lifecycle_contract)
    }

    pub(super) fn require_active_lifecycle(&self, operation: &'static str) -> Result<(), MeError> {
        self.lifecycle.require_active(operation)
    }

    pub(super) fn require_observation_brand(
        &self,
        observation: &MeObservation,
    ) -> Result<(), MeError> {
        if !Rc::ptr_eq(&observation.instance_brand, &self.instance_brand) {
            return Err(contract("observation belongs to a different ME instance"));
        }
        Ok(())
    }

    /// `fmi3InstantiateModelExchange`: project the checked kernel once.
    ///
    /// Rejects a model the component cannot represent before any evaluation,
    /// per SPEC_0038 "Unsupported lifecycle capability fails before execution".
    pub fn instantiate(
        source: MeModelSource<'_>,
        config: &MeInstanceConfig,
    ) -> Result<Self, MeError> {
        Self::instantiate_with_execution_backend(source, config, None)
    }

    /// Instantiate with a host-supplied compiled-code execution backend.
    ///
    /// The backend arrives as the opaque [`crate::fmi_me::MeExecutionBackend`]
    /// handle so an integrator host never names a runtime object (SPEC_0038
    /// §Internal Solver Boundary); it is unwrapped here, inside the contract.
    pub fn instantiate_with_execution_backend(
        source: MeModelSource<'_>,
        config: &MeInstanceConfig,
        execution_backend: Option<crate::fmi_me::MeExecutionBackend>,
    ) -> Result<Self, MeError> {
        let execution_backend =
            execution_backend.map(crate::fmi_me::MeExecutionBackend::into_runtime_backend);
        Self::instantiate_inner(source, config, execution_backend)
            .map_err(|failure| failure.at_stage(MeStage::Instantiate))
    }

    pub(super) fn instantiate_inner(
        source: MeModelSource<'_>,
        config: &MeInstanceConfig,
        execution_backend: Option<Rc<dyn crate::SolveExecutionBackend>>,
    ) -> Result<Self, MeError> {
        let (model, facts) = Self::resolve_instance_source(source, config)?;
        let runtime = SolveRuntime::new_with_model_owner(
            model,
            execution_backend,
            config.model_jacobian_request,
        )?;
        Self::finish_instantiation(runtime, facts, config)
    }

    pub(super) fn resolve_instance_source(
        source: MeModelSource<'_>,
        config: &MeInstanceConfig,
    ) -> Result<(crate::SolveRuntimeModel, ResolvedInstanceFacts), MeError> {
        let (model, facts) = Self::instance_source_facts(source)?;
        let model = model
            .resolve_start_time(config.start_time)
            .map_err(|error| {
                contract(format!(
                    "periodic schedule cannot be anchored at FMI startTime: {error}"
                ))
            })?;
        Ok((model, facts))
    }

    pub(super) fn instance_source_facts(
        source: MeModelSource<'_>,
    ) -> Result<(crate::SolveRuntimeModel, ResolvedInstanceFacts), MeError> {
        let root_location = source.root_location();
        let (model, indicator_plan, max_step_duration_value_reference, configuration) = source
            .into_parts()
            .map_err(|error| contract(error.to_string()))?;
        let delay_bearing = !model.problem.events.delays.delay_time_rhs.is_empty();
        if max_step_duration_value_reference.is_some() != delay_bearing {
            return Err(contract(if delay_bearing {
                "a delay-bearing component has no maximum-step-duration Float64 variable"
            } else {
                "a delay-free component declares a maximum-step-duration Float64 variable"
            }));
        }
        rumoca_eval_solve::reset_solve_row_eval_trace();
        validate_explicit_solve_model(&model)?;
        Ok((
            model,
            ResolvedInstanceFacts {
                root_location,
                indicator_plan,
                max_step_duration_value_reference,
                lifecycle: MeLifecycle::instantiated(configuration),
            },
        ))
    }

    pub(super) fn finish_instantiation(
        runtime: SolveRuntime,
        facts: ResolvedInstanceFacts,
        config: &MeInstanceConfig,
    ) -> Result<Self, MeError> {
        Self::finish_instantiation_adopting(
            runtime,
            facts,
            config,
            #[cfg(feature = "native-wasm")]
            &mut None,
        )
    }

    pub(super) fn finish_instantiation_adopting(
        runtime: SolveRuntime,
        facts: ResolvedInstanceFacts,
        config: &MeInstanceConfig,
        #[cfg(feature = "native-wasm")] adoption: &mut Option<rumoca_exec_wasm::NativeTransport>,
    ) -> Result<Self, MeError> {
        Self::finish_instantiation_owned(
            runtime,
            &mut Some(facts),
            config,
            #[cfg(feature = "native-wasm")]
            adoption,
        )
    }

    pub(super) fn finish_instantiation_owned(
        runtime: SolveRuntime,
        source: &mut Option<ResolvedInstanceFacts>,
        config: &MeInstanceConfig,
        #[cfg(feature = "native-wasm")] adoption: &mut Option<rumoca_exec_wasm::NativeTransport>,
    ) -> Result<Self, MeError> {
        let runtime = Rc::new(ActiveRuntime::new(runtime));
        let facts = source
            .as_ref()
            .expect("constructor owns its checked source facts");
        let indicator_plan = &facts.indicator_plan;
        let state_count = runtime.state_count();
        let (initial_y, params) = Self::instantiation_coordinates(
            &runtime,
            #[cfg(feature = "native-wasm")]
            adoption.as_ref(),
        )?;
        let states = initial_y[..state_count].to_vec();
        let stop_schedule = SolveStopSchedule::new(
            &runtime.model().problem,
            config.start_time,
            config.stop_time,
        );
        // The Solve IR resolved the indicator table against the model's root
        // and delay rows; this runtime's root vector must be that vector.
        if runtime.root_condition_count() != indicator_plan.root_value_count() {
            return Err(contract(
                "the runtime root-condition vector differs from the resolved indicator table",
            ));
        }
        let scratch = reserve_indicator_scratch(indicator_plan)?;
        let reduced_charts = dynamic_chart::build_reduced_charts(&runtime, state_count)
            .map_err(|error| contract(error.to_string()))?;
        #[cfg(feature = "native-wasm")]
        let native_transport =
            Self::finalize_native_transport(&runtime, &initial_y, &params, adoption)?;
        let ResolvedInstanceFacts {
            root_location,
            indicator_plan,
            max_step_duration_value_reference,
            lifecycle,
        } = source
            .take()
            .expect("all fallible checks precede source transfer");
        Ok(Self {
            #[cfg(feature = "native-wasm")]
            native_transport,
            reduced_charts,
            active_chart: 0,
            active_reference: None,
            pending_basis_change: None,
            solver_y_guess: solver_guess::SolverGuess::new(initial_y.clone()),
            committed_seed: RefCell::default(),
            indicator_root_scratch: RefCell::new(scratch.indicator_root_scratch),
            indicator_deadline_scratch: RefCell::new(scratch.indicator_deadline_scratch),
            indicator_value_scratch: scratch.indicator_value_scratch,
            indicator_domain_scratch: scratch.indicator_domain_scratch,
            delay_params_scratch: RefCell::new(params.clone()),
            delay_solver_y_scratch: RefCell::new(initial_y.clone()),
            runtime,
            indicator_plan,
            root_location,
            instance_brand: Rc::new(()),
            instance_name: config.instance_name.clone(),
            lifecycle,
            tolerance: config.tolerance,
            stop_time: config.stop_time,
            refresh_executor: config.executor,
            time: config.start_time,
            event_boundary: None,
            post_event_eval_time: None,
            event_anchor_time: config.start_time,
            states,
            params,
            state_count,
            stop_schedule,
            pending_event_entry: None,
            last_event_entry: None,
            pending_event_stop: None,
            advance_state_to_event_right_limit: false,
            state_time_coincidence: StateTimeCoincidence::None,
            initial_event_pending: false,
            pending_root_crossings: Vec::new(),
            frozen_indicator_positive: scratch.frozen_indicator_positive,
            pending_event_pre_y: None,
            pending_event_pre_p: None,
            boundary_event_pre_y: None,
            boundary_event_pre_p: None,
            derivative_cache: RefCell::new(None),
            root_cache: RefCell::new(None),
            continuous_linearization_cache: RefCell::new(None),
            initial_observations: Vec::new(),
            max_step_duration: None,
            max_step_duration_value_reference,
            last_projection_changed: false,
            termination: None,
            visible_report: OnceCell::new(),
            settled_initialization_y: None,
        })
    }

    #[cfg(feature = "native-wasm")]
    fn finalize_native_transport(
        runtime: &SolveRuntime,
        initial_y: &[f64],
        params: &[f64],
        adoption: &mut Option<rumoca_exec_wasm::NativeTransport>,
    ) -> Result<Option<RefCell<rumoca_exec_wasm::NativeTransport>>, MeError> {
        match adoption.take() {
            Some(transport) => Ok(Some(RefCell::new(transport))),
            None => runtime
                .native_host()
                .map(|host| {
                    host.transport_from_source(initial_y, params)
                        .map(RefCell::new)
                        .map_err(native_typed::transport_error)
                })
                .transpose(),
        }
    }

    fn instantiation_coordinates(
        runtime: &SolveRuntime,
        #[cfg(feature = "native-wasm")] adoption: Option<&rumoca_exec_wasm::NativeTransport>,
    ) -> Result<(Vec<f64>, Vec<f64>), MeError> {
        #[cfg(feature = "native-wasm")]
        if let Some(transport) = adoption {
            let host = runtime.native_host().ok_or_else(|| {
                contract("native adoption requires the actual native runtime owner")
            })?;
            if !std::ptr::eq(host.product(), transport.product()) {
                return Err(contract(
                    "native adoption transport belongs to another prepared product",
                ));
            }
            let (y, p) = transport.coordinates();
            return Ok((y.to_vec(), p.to_vec()));
        }
        Ok((
            runtime.model().initial_y.to_vec(),
            runtime.model().parameters.to_vec(),
        ))
    }

    // -- internal time model ---------------------------------------------

    /// The evaluation time a variable read at the component's current time
    /// uses: after an event with a right limit, the right limit itself.
    pub(super) fn public_time_eval_time(&self, time: f64) -> f64 {
        match self.post_event_eval_time {
            Some(eval_time) if time_match_with_tol(time, self.event_anchor_time) => eval_time,
            _ => time,
        }
    }

    /// The evaluation time derivative and event-indicator reads use.
    pub(super) fn continuous_eval_time(&self) -> f64 {
        match self.event_boundary {
            Some(boundary) if self.time >= boundary => {
                // This is the host's known time-event boundary, not a located
                // root bracket. Preserve the continuous derivative's left
                // limit without moving physical time by a state tolerance.
                timeline::event_left_limit_time(boundary)
            }
            _ => self.public_time_eval_time(self.time),
        }
    }

    pub(super) fn set_post_event_eval_time(&mut self, right_limit: Option<f64>) {
        self.post_event_eval_time = right_limit;
        self.event_anchor_time = self.time;
    }

    pub(super) fn numerics_settle(&self) -> AlgebraicSettle {
        AlgebraicSettle {
            tol: ALGEBRAIC_REFRESH_TOL,
            max_iters: UPDATE_MAX_ITERS,
        }
    }

    pub(super) fn algebraic_projection_policy(&self) -> MeAlgebraicProjectionPolicy {
        MeAlgebraicProjectionPolicy {
            tolerance: self.tolerance,
            settle: self.numerics_settle(),
            manifold: if self.initial_event_pending
                || self.lifecycle.state() == MeState::InitializationMode
            {
                ManifoldAction::CertifyInitial
            } else {
                ManifoldAction::CorrectContinuous
            },
        }
    }

    pub(super) fn initialization_solver_y(&self) -> Result<Vec<f64>, MeError> {
        // MLS §8.6 owns the first solve of these coordinates. Ordinary
        // algebraics can be undefined at declaration guesses even when the
        // initialization equations determine a regular, unique point.
        let mut solver_y = self.solver_y_guess.borrow().clone();
        let states = solver_y.get_mut(..self.states.len()).ok_or_else(|| {
            contract("initialization solver vector does not contain the current state prefix")
        })?;
        states.copy_from_slice(&self.states);
        Ok(solver_y)
    }

    /// Run one continuous-time refresh from the committed seed (SPEC_0044
    /// ME-PROJ-005). `f` also receives the derivative already settled at
    /// `time` when that is the resolved accepted point.
    pub(super) fn with_callback_solver_y<T>(
        &self,
        time: f64,
        f: impl FnOnce(&mut Vec<f64>, Option<&[f64]>) -> Result<T, MeError>,
    ) -> Result<T, MeError> {
        let settled = self.load_seed(time)?;
        self.invalidate_continuous_linearization();
        f(&mut self.solver_y_guess.borrow_mut(), settled.as_deref())
    }

    /// A parameter-static state Jacobian (see `StateJacobianMemo`) forms each
    /// product once per parameter snapshot and seed; the coordinate and time
    /// do not enter it.
    pub(super) fn directional_derivative_at_parameters(
        &self,
        time: f64,
        parameters: &[f64],
        settle: AlgebraicSettle,
        seed: &[f64],
        sensitivity: &mut [f64],
    ) -> Result<(), MeError> {
        let memo = self.runtime.state_jacobian_memo();
        if memo.is_some_and(|memo| memo.get(parameters, seed, sensitivity)) {
            // Debug builds form the product at this point and require the
            // retained one, up to the sign of an exact zero.
            #[cfg(debug_assertions)]
            {
                let mut formed = vec![0.0; sensitivity.len()];
                self.directional_derivative_formed(time, parameters, settle, seed, &mut formed)?;
                assert!(
                    formed
                        .iter()
                        .zip(sensitivity.iter())
                        .all(|(a, b)| a == b || a.to_bits() == b.to_bits()),
                    "a retained parameter-static state Jacobian product is the one formed here"
                );
            }
            return Ok(());
        }
        self.directional_derivative_formed(time, parameters, settle, seed, sensitivity)?;
        if let Some(memo) = memo {
            memo.put(parameters, seed, sensitivity);
        }
        Ok(())
    }

    fn directional_derivative_formed(
        &self,
        time: f64,
        parameters: &[f64],
        settle: AlgebraicSettle,
        seed: &[f64],
        sensitivity: &mut [f64],
    ) -> Result<(), MeError> {
        let lin = AlgebraicLinearization {
            t: time,
            params: parameters,
            settle,
        };
        {
            let cache = self.continuous_linearization_cache.borrow();
            if let Some(values) = cache
                .as_ref()
                .filter(|cached| {
                    cached.kind == SettledCoordinateKind::Derivative
                        && cached.matches(time, &self.states, parameters)
                })
                .and_then(|cached| self.settled_values(cached))
            {
                return self
                    .runtime
                    .eval_state_jacobian_v_at_settled_solver_y_into(lin, &values, seed, sensitivity)
                    .map_err(MeError::from);
            }
        }
        self.with_callback_solver_y(time, |guess, _| {
            let result = self
                .runtime
                .eval_state_jacobian_v_ad_with_guess_into(
                    lin,
                    &self.states,
                    seed,
                    guess,
                    sensitivity,
                )
                .map_err(MeError::from);
            if result.is_ok() {
                self.cache_continuous_linearization(time, &self.states, parameters);
            } else {
                self.invalidate_continuous_linearization();
            }
            result
        })
    }

    fn state_derivatives_at_parameters(
        &self,
        time: f64,
        parameters: &[f64],
        settle: AlgebraicSettle,
        derivatives: &mut [f64],
    ) -> Result<(), MeError> {
        self.with_callback_solver_y(time, |guess, settled| {
            if let Some(settled) = settled {
                derivatives.copy_from_slice(settled);
                self.cache_continuous_linearization(time, &self.states, parameters);
                return Ok(());
            }
            let result = self
                .runtime
                .eval_state_derivatives_with_guess_into(
                    time,
                    &self.states,
                    parameters,
                    guess,
                    settle.tol,
                    settle.max_iters,
                    derivatives,
                )
                .map_err(MeError::from);
            if result.is_ok() {
                self.cache_continuous_linearization(time, &self.states, parameters);
            } else {
                self.invalidate_continuous_linearization();
            }
            result
        })
    }

    // -- internal solver vector ------------------------------------------

    pub(super) fn current_solver_y(&self) -> Result<Vec<f64>, MeError> {
        self.solver_y_at_time(self.public_time_eval_time(self.time))
    }

    /// Build one atomic public observation outside Event Mode.
    ///
    /// Periodic activation lanes are true only while Event Mode consumes a
    /// tick; MLS event indicators are false on either public side. Rewriting
    /// those hidden lanes and the construction-issued dependent discrete rows
    /// in cloned storage prevents an event-internal pulse from leaking into
    /// public output without mutating the component's canonical event state.
    pub(super) fn observation_coordinate(&self) -> Result<(Vec<f64>, Vec<f64>), MeError> {
        self.scoped_observation_coordinate(ObservationScope::Public)
    }

    /// The observation coordinate with only the algebraic closure the
    /// unclocked event consumers read settled: every slot an event condition,
    /// discrete row or event action (an accepted-step assertion among them)
    /// reads holds its public value; other algebraic and output slots keep
    /// their last values.
    pub(super) fn event_consumer_coordinate(&self) -> Result<(Vec<f64>, Vec<f64>), MeError> {
        self.scoped_observation_coordinate(ObservationScope::EventConsumers)
    }

    fn scoped_observation_coordinate(
        &self,
        scope: ObservationScope,
    ) -> Result<(Vec<f64>, Vec<f64>), MeError> {
        let time = self.public_time_eval_time(self.time);
        let parameters = self.params.clone();
        let mut solver_y = self.solver_y_guess.borrow().clone();
        if solver_y.len() < self.states.len() {
            return Err(contract(format!(
                "observation solver vector has {} entries for {} state values",
                solver_y.len(),
                self.states.len()
            )));
        }
        solver_y[..self.states.len()].copy_from_slice(&self.states);
        self.refresh_public_observation_coordinate(solver_y, parameters, time, scope)
    }

    /// Settle the algebraic slots `scope` names: the full algebraic and
    /// output plan, or the event refresh plan Solve IR issues for the event
    /// consumers.
    fn refresh_scoped_algebraics(
        &self,
        scope: ObservationScope,
        time: f64,
        solver_y: &mut [f64],
        parameters: &[f64],
        settle: AlgebraicSettle,
    ) -> Result<(), MeError> {
        match scope {
            ObservationScope::Public => self.runtime.refresh_algebraic_and_output_slots_certified(
                time,
                solver_y,
                parameters,
                settle.tol,
                settle.max_iters,
            ),
            ObservationScope::EventConsumers => {
                self.runtime.refresh_event_dependency_slots_certified(
                    time,
                    solver_y,
                    parameters,
                    settle.tol,
                    settle.max_iters,
                )
            }
        }
        .map_err(MeError::from)
    }

    fn refresh_public_observation_coordinate(
        &self,
        mut solver_y: Vec<f64>,
        mut parameters: Vec<f64>,
        time: f64,
        scope: ObservationScope,
    ) -> Result<(Vec<f64>, Vec<f64>), MeError> {
        #[cfg(feature = "native-wasm")]
        if self.native_transport.is_some() {
            let y = self.native_coordinate(time, &solver_y, &parameters)?;
            return Ok((y, parameters));
        }
        let settle = self.numerics_settle();
        if solver_y.len() != self.runtime.solver_count() {
            return Err(contract(format!(
                "observation solver vector has {} entries for {} solver values",
                solver_y.len(),
                self.runtime.solver_count()
            )));
        }
        if self.runtime.has_delay_channels() {
            self.runtime
                .refresh_delay_values(time, &solver_y, &mut parameters)
                .map_err(MeError::from)?;
        }
        write_observation_clock_activation_params(self.runtime.model(), &mut parameters);
        // Seed the coupled public fixed point from the already settled
        // component coordinate. Direct activation aliases therefore update
        // before the first algebraic projection, while a row that depends on
        // an activation-sensitive algebraic is corrected by the checked loop
        // below after that projection.
        self.runtime
            .refresh_observation_discrete_rows(
                &mut solver_y,
                &mut parameters,
                time,
                settle.tol,
                settle.max_iters,
            )
            .map_err(MeError::from)?;
        // Public values need coordinate convergence: a small residual can hide
        // a large variable error in a nearly singular algebraic block. Both
        // refreshes retain the frozen continuous-state prefix of this snapshot.
        self.refresh_scoped_algebraics(scope, time, &mut solver_y, &parameters, settle)?;
        if !self
            .runtime
            .model()
            .problem
            .discrete
            .observation_refresh_reads_y
        {
            return Ok((solver_y, parameters));
        }
        for _ in 0..settle.max_iters {
            let changed = self
                .runtime
                .refresh_observation_discrete_rows(
                    &mut solver_y,
                    &mut parameters,
                    time,
                    settle.tol,
                    settle.max_iters,
                )
                .map_err(MeError::from)?;
            if !changed {
                return Ok((solver_y, parameters));
            }
            self.refresh_scoped_algebraics(scope, time, &mut solver_y, &parameters, settle)?;
        }
        Err(MeError::from(
            crate::runtime::solve_ops::RuntimeSolveError::solve_ir(
                "public observation refresh did not converge",
            ),
        ))
    }

    pub(super) fn refresh_initial_observation(
        &self,
        observation: &InitialEventObservation,
    ) -> Result<MeObservation, MeError> {
        let (solver_y, parameters) = self.refresh_public_observation_coordinate(
            observation.y.clone(),
            observation.p.clone(),
            observation.t,
            ObservationScope::Public,
        )?;
        Ok(MeObservation {
            time: observation.t,
            solver_y,
            parameters,
            instance_brand: Rc::clone(&self.instance_brand),
        })
    }

    pub(super) fn solver_y_at_time(&self, time: f64) -> Result<Vec<f64>, MeError> {
        self.with_delay_evaluation_params(time, &self.states, |params| {
            self.solver_y_at_parameters(time, params)
        })?
    }

    fn solver_y_at_parameters(&self, time: f64, params: &[f64]) -> Result<Vec<f64>, MeError> {
        #[cfg(feature = "native-wasm")]
        if self.native_transport.is_some() {
            return self.native_coordinate(time, &self.solver_y_guess.borrow(), params);
        }
        let settle = self.numerics_settle();
        self.with_callback_solver_y(time, |guess, _| {
            self.runtime
                .full_solver_y_with_guess_certified(
                    time,
                    &self.states,
                    params,
                    guess,
                    settle.tol,
                    settle.max_iters,
                )
                .map(|()| guess.clone())
                .map_err(MeError::from)
        })
    }

    pub(super) fn copy_states_from_solver_y(&mut self, solver_y: &[f64]) {
        for (dst, src) in self.states.iter_mut().zip(solver_y.iter().copied()) {
            *dst = src;
        }
    }

    /// Evaluate `f` under the delay-refreshed parameters at `(time, state)`.
    /// A pending committed-seed refresh (SPEC_0044 ME-PROJ-005) runs first:
    /// it needs the same scratch, so it cannot run once `f` holds it.
    pub(super) fn with_delay_evaluation_params<R>(
        &self,
        time: f64,
        state: &[f64],
        f: impl FnOnce(&[f64]) -> R,
    ) -> Result<R, MeError> {
        self.resolve_seed()?;
        self.with_delay_params_unseeded(time, state, f)
    }

    pub(super) fn with_delay_params_unseeded<R>(
        &self,
        time: f64,
        state: &[f64],
        f: impl FnOnce(&[f64]) -> R,
    ) -> Result<R, MeError> {
        if !self.runtime.has_delay_channels() {
            return Ok(f(&self.params));
        }
        let mut params = self.delay_params_scratch.borrow_mut();
        params.resize(self.params.len(), 0.0);
        params.copy_from_slice(&self.params);
        let mut solver_y = self.delay_solver_y_scratch.borrow_mut();
        {
            let guess = self.solver_y_guess.borrow();
            solver_y.resize(guess.len(), 0.0);
            solver_y.copy_from_slice(&guess);
        }
        if solver_y.len() < state.len() {
            return Err(contract(format!(
                "delay evaluation solver vector has {} entries for {} state values",
                solver_y.len(),
                state.len()
            )));
        }
        solver_y[..state.len()].copy_from_slice(state);
        self.copy_cached_algebraic_solver_y(time, state, &self.params, &mut solver_y);
        self.runtime
            .refresh_delay_values(time, &solver_y, &mut params)?;
        Ok(f(&params))
    }

    pub(super) fn commit_delay_point(&mut self) -> Result<(), MeError> {
        self.commit_delay_point_recorded_at(self.time)
    }

    /// Commit the delay sources settled at `self.time` as the history point
    /// at `recorded_time`. An event commit records its settled values at the
    /// event instant, where the accepted left limit already sits, so the
    /// history receives the exact left/right pair that marks a jump. The
    /// coordinate the event settles at (a host's root a few ulps on, or the
    /// superdense right limit) is where the sources are read, not a history
    /// time: two history points an ulp apart would enter the interpolation
    /// stencil with weights of order 1/ulp.
    fn commit_delay_point_recorded_at(&mut self, recorded_time: f64) -> Result<(), MeError> {
        if !self.runtime.has_delay_channels() {
            return Ok(());
        }
        // A step that ends on a scheduled time event commits the event's left
        // limit. At the tick itself a time expression may already be on its
        // post-event branch (`if time < 1 then 0 else 1`, MSL Step), which
        // would record the jump as a ramp over the last step; the sources are
        // read at the adjacent coordinate before it, as the event's pre values
        // are. The right limit follows from the event iteration's commit.
        let time_event_left = self
            .pending_event_stop
            .filter(|_| recorded_time.to_bits() == self.time.to_bits())
            .filter(|(event_time, _)| time_match_with_tol(*event_time, self.time))
            .map(|_| timeline::event_left_limit_time(self.time));
        let left_solver_y = time_event_left
            .map(|left| self.solver_y_at_time(left))
            .transpose()?;
        let settle = self.numerics_settle();
        let mut solver_y = self.solver_y_guess.borrow_mut();
        if solver_y.len() < self.states.len() {
            return Err(contract(format!(
                "delay commit solver vector has {} entries for {} state values",
                solver_y.len(),
                self.states.len()
            )));
        }
        solver_y[..self.states.len()].copy_from_slice(&self.states);
        self.copy_cached_algebraic_solver_y(self.time, &self.states, &self.params, &mut solver_y);
        self.max_step_duration =
            self.runtime
                .refresh_delay_values(self.time, &solver_y, &mut self.params)?;
        let algebraic_cached = self.copy_cached_algebraic_solver_y(
            self.time,
            &self.states,
            &self.params,
            &mut solver_y,
        );
        if !algebraic_cached {
            self.invalidate_continuous_linearization();
            self.runtime.full_solver_y_with_guess_certified(
                self.time,
                &self.states,
                &self.params,
                &mut solver_y,
                settle.tol,
                settle.max_iters,
            )?;
            self.cache_algebraic_coordinate(self.time, &self.states, &self.params, &solver_y);
        }
        if let (Some(left), Some(left_y)) = (time_event_left, &left_solver_y) {
            self.runtime.commit_delay_history_evaluated_at(
                self.time,
                left,
                left_y,
                &self.params,
            )?;
        } else if recorded_time.to_bits() == self.time.to_bits() {
            self.runtime
                .commit_delay_history(self.time, &solver_y, &self.params)?;
        } else {
            self.runtime
                .commit_delay_event(recorded_time, self.time, &solver_y, &self.params)?;
        }
        Ok(())
    }

    // -- initialization ----------------------------------------------------

    /// `fmi3EnterInitializationMode`, unannotated; the trait method attaches
    /// [`MeStage::Initialization`].
    pub(super) fn enter_initialization_mode_inner(&mut self) -> Result<(), MeError> {
        #[cfg(all(test, feature = "native-wasm"))]
        if FAIL_INITIALIZATION_ENTRY.with(|fault| fault.replace(false)) {
            return Err(contract("injected Initialization Mode entry failure"));
        }
        self.runtime.reset_diagnostics();
        self.runtime.initialize_delay_history(
            self.time,
            &self.runtime.model().initial_y,
            &mut self.params,
        )?;
        self.runtime.set_initial_event_flag(&mut self.params, true);
        Ok(())
    }

    /// `fmi3ExitInitializationMode`, unannotated; the trait method attaches
    /// [`MeStage::Initialization`].
    pub(super) fn exit_initialization_mode_inner(&mut self) -> Result<(), MeError> {
        let mut solver_y = self.initialization_solver_y()?;
        #[cfg(feature = "native-wasm")]
        if self.native_transport.is_some() {
            solver_y = self.native_coordinate(self.time, &solver_y, &self.params)?;
            self.retain_settled_initialization(solver_y);
            return Ok(());
        }
        // MLS §8.6: ordinary discrete definitions hold while initialization
        // evaluates its algebraics (#468). The initial event then reapplies
        // them from their start values, so an edge such as a Boolean clock's
        // first tick still fires there.
        let binding_starts: Vec<_> = self
            .runtime
            .initial_binding_parameter_slots()?
            .into_iter()
            .map(|index| (index, self.params[index]))
            .collect();
        // The starts the seeded discrete rows overwrite (initial_seed_rows.rs),
        // saved from the instance before the seed; the initial event keeps
        // them in the seeded targets' `pre` slots.
        let seed_starts = self.runtime.initial_seed_pre_starts(&self.params)?;
        let policy = self.algebraic_projection_policy();
        let settle = policy.settle;
        self.runtime.settle_initialization_system(
            &mut solver_y,
            &mut self.params,
            self.time,
            self.tolerance,
            settle.max_iters,
        )?;
        project_algebraics(
            &self.runtime,
            &mut solver_y,
            &mut self.params,
            self.time,
            policy,
        )?;
        self.copy_states_from_solver_y(&solver_y);
        self.runtime.update_relation_memory_from_state(
            self.time,
            &self.states,
            &mut self.params,
            self.tolerance,
            settle.max_iters,
        )?;
        for (index, start) in binding_starts {
            self.params[index] = start;
        }
        self.runtime
            .keep_initial_seed_pre_params(&mut self.params, &seed_starts)?;
        self.retain_settled_initialization(solver_y);
        Ok(())
    }

    fn retain_settled_initialization(&mut self, solver_y: Vec<f64>) {
        self.copy_states_from_solver_y(&solver_y);
        self.invalidate_continuous_linearization();
        *self.solver_y_guess.borrow_mut() = solver_y.clone();
        // MLS 3.6 §8.6: before integration, v = pre(v). The initial event
        // therefore reads the values the initialization system just settled,
        // never the declared starts that seeded that solve.
        self.pending_event_pre_y = Some(solver_y.clone());
        self.pending_event_pre_p = Some(self.params.clone());
        self.settled_initialization_y = Some(solver_y);
        self.initial_event_pending = true;
    }

    // -- continuous time mode ----------------------------------------------

    /// [`SolveMeKernel::project_continuous_states`], unannotated; the
    /// trait method attaches [`MeStage::ManifoldProjection`].
    pub(super) fn project_continuous_states_inner(
        &mut self,
        states: &mut [f64],
    ) -> Result<bool, MeError> {
        let before = states.to_vec();
        let projected = self.project_continuous_states_for_observation(states)?;
        let changed = projected && runtime_values_changed(&before, states, self.tolerance);
        if !changed {
            // A correction below the component's certified runtime tolerance
            // is the same accepted point. Keeping the native endpoint avoids
            // discarding multistep history for roundoff-sized projections.
            states.copy_from_slice(&before);
        }
        self.last_projection_changed = changed;
        Ok(changed)
    }

    /// Project an off-point observation without making its correction the
    /// accepted-step fact consumed by `completed_integrator_step`.
    pub(crate) fn project_continuous_states_for_observation(
        &self,
        states: &mut [f64],
    ) -> Result<bool, MeError> {
        if states.len() != self.state_count {
            return Err(contract(format!(
                "state projection received {} states, expected {}",
                states.len(),
                self.state_count
            )));
        }
        if !self.runtime.requires_state_manifold_projection() {
            return Ok(false);
        }
        // Solve lowering excludes algebraics from retained constraints.
        // Passing the state prefix enforces that boundary during evaluation;
        // an algebraic output may be undefined before this correction.
        let changed = self.runtime.project_state_manifold(
            states,
            &self.params,
            self.time,
            ALGEBRAIC_REFRESH_TOL,
        )?;
        self.invalidate_continuous_linearization();
        self.solver_y_guess.borrow_mut()[..self.state_count].copy_from_slice(states);
        Ok(changed)
    }

    /// Query the next component-owned scheduled event while constructing
    /// `fmi3UpdateDiscreteStates` output.
    pub(super) fn next_event_stop_inner(&mut self, horizon: f64) -> Result<MeEventStop, MeError> {
        let solver_y = self
            .runtime
            .dynamic_time_event_stop_reads_solver_y()
            .then(|| self.current_solver_y())
            .transpose()?;
        let (time, event) = self.runtime.next_runtime_event_stop(
            solver_y.as_deref().unwrap_or(&[]),
            &self.params,
            &mut self.stop_schedule,
            self.time,
            horizon,
        )?;
        self.pending_event_stop = event.map(|event| (time, event));
        Ok(MeEventStop {
            time,
            is_event: event.is_some(),
        })
    }

    // -- event boundary ----------------------------------------------------

    /// `history_time` is the event instant the delay history records the
    /// settled values at; `event_time` is the coordinate they are applied at,
    /// which may be the superdense right limit one ulp after it.
    pub(super) fn apply_discrete_event_updates(
        &mut self,
        event_time: f64,
        history_time: f64,
        _event: RuntimeEventStop,
        row_filter: EventUpdateRowFilter,
        iteration_y: Option<Vec<f64>>,
    ) -> Result<(), MeError> {
        let event_entry_y = self
            .pending_event_pre_y
            .take()
            .map(Ok)
            .unwrap_or_else(|| self.current_solver_y())?;
        let event_entry_p = self
            .pending_event_pre_p
            .take()
            .unwrap_or_else(|| self.params.clone());
        let mut solver_y = iteration_y
            .map(Ok)
            .unwrap_or_else(|| self.event_iteration_solver_y(&event_entry_y))?;
        let mut root_overrides = self.take_pending_event_root_overrides();
        let runtime = Rc::clone(&self.runtime);
        let projection_runtime = Rc::clone(&runtime);
        let policy = self.algebraic_projection_policy();
        let tol = policy.tolerance;
        let settle = policy.settle;
        let outcome = runtime.apply_projected_event_update(
            ProjectedEventUpdateInput {
                y: &mut solver_y,
                p: &mut self.params,
                t: event_time,
                tol,
                event_pre_y: &event_entry_y,
                event_pre_p: &event_entry_p,
                max_iters: settle.max_iters,
                row_filter,
                root_relation_overrides: &mut root_overrides,
            },
            move |y, p| project_event_algebraics(&projection_runtime, y, p, event_time, policy),
        )?;
        // Event iteration uses its scoped closure; the commit certifies the
        // full post-event geometry shared by root and visible-value consumers.
        self.commit_event_runtime_state(event_time, history_time, solver_y, &mut root_overrides)?;
        self.record_event_action_outcome(outcome, event_time)?;
        // `commit_event_runtime_state` leaves a checked post-event
        // linearization in the retained solver vector. Event actions do not
        // mutate model storage, so only callback-result caches are stale here;
        // discarding the linearization would force Continuous-Time Mode to
        // solve the identical coordinate again.
        self.clear_callback_value_caches();
        Ok(())
    }

    fn take_pending_event_root_overrides(&mut self) -> Vec<(usize, f64)> {
        let pending = self.pending_root_crossings.drain(..).collect::<Vec<_>>();
        pending
            .iter()
            .map(|crossing| (crossing.index, crossing.post_relation_memory_value))
            .collect()
    }

    pub(super) fn commit_event_runtime_state(
        &mut self,
        event_time: f64,
        history_time: f64,
        mut solver_y: Vec<f64>,
        root_overrides: &mut Vec<(usize, f64)>,
    ) -> Result<(), MeError> {
        self.runtime.commit_pre_params_after_event_at(
            &solver_y,
            &mut self.params,
            Some(event_time),
            self.tolerance,
        );
        // A root query and the committed relation side must share the same
        // certified full geometry, even when no pre-history slot changed.
        self.canonicalize_committed_event_view(event_time, &mut solver_y, root_overrides)?;
        self.copy_states_from_solver_y(&solver_y);
        self.invalidate_continuous_linearization();
        self.cache_algebraic_coordinate(event_time, &self.states, &self.params, &solver_y);
        *self.solver_y_guess.borrow_mut() = solver_y;
        self.commit_delay_point_recorded_at(history_time)?;
        Ok(())
    }

    pub(super) fn event_iteration_solver_y(
        &self,
        event_entry_y: &[f64],
    ) -> Result<Vec<f64>, MeError> {
        Ok(event_entry_y.to_vec())
    }

    /// Reconstruct the canonical post-event view after `pre` history advances.
    ///
    /// This deliberately settles runtime assignments, algebraic projection,
    /// and typed root relation memory. Discrete event rows are not replayed:
    /// they already completed their one Appendix-B event iteration.
    pub(super) fn canonicalize_committed_event_view(
        &mut self,
        event_time: f64,
        solver_y: &mut [f64],
        root_relation_overrides: &mut Vec<(usize, f64)>,
    ) -> Result<(), MeError> {
        let runtime = Rc::clone(&self.runtime);
        let policy = self.algebraic_projection_policy();
        // Relation-free derived values are safe after `pre` commits and remain
        // the only discrete owners admitted to this coupled loop. Owners that
        // evaluate relations already settled during event iteration while
        // `pre` was frozen and must not be replayed here. Algebraic-dependent
        // relation memory refreshes from the projected canonical view;
        // parameter-only relation memory remains on its selected event side.
        for _ in 0..policy.settle.max_iters {
            runtime.apply_post_commit_assignments_until_stable(
                solver_y,
                &mut self.params,
                event_time,
                policy.settle.tol,
                policy.settle.max_iters,
            )?;
            project_algebraics(&runtime, solver_y, &mut self.params, event_time, policy)?;
            let mut changed = runtime
                .update_algebraic_relation_memory_from_solver_y_except_overrides(
                    event_time,
                    solver_y,
                    &mut self.params,
                    root_relation_overrides,
                )?;
            // The projection certifies the coordinate for its input parameters.
            // Recheck derived rows at that coordinate before accepting the view;
            // only a changed discrete value requires another certified projection.
            changed |= runtime.apply_post_commit_assignments_until_stable(
                solver_y,
                &mut self.params,
                event_time,
                policy.settle.tol,
                policy.settle.max_iters,
            )?;
            if !changed {
                return Ok(());
            }
        }
        Err(contract(format!(
            "post-commit derived event view did not converge at t={event_time}"
        )))
    }

    pub(super) fn record_event_action_outcome(
        &mut self,
        outcome: EventActionOutcome,
        event_time: f64,
    ) -> Result<(), MeError> {
        match outcome {
            EventActionOutcome::Continue => Ok(()),
            EventActionOutcome::AssertionFailed { time, message } => Err(MeError::Assertion {
                time: if time.is_finite() { time } else { event_time },
                message,
            }),
            EventActionOutcome::Terminated { time, message } => {
                let time = if time.is_finite() { time } else { event_time };
                self.termination
                    .get_or_insert(SimTermination { time, message });
                Ok(())
            }
        }
    }

    pub(super) fn event_pre_for_update(
        &mut self,
        event_time: f64,
        event: RuntimeEventStop,
    ) -> Result<(Vec<f64>, Vec<f64>), MeError> {
        if let Some(mut event_pre_y) = self.pending_event_pre_y.take() {
            if matches!(
                self.state_time_coincidence,
                StateTimeCoincidence::Unconsumed
            ) {
                // A located-root snapshot brackets the root with a
                // tolerance-wide probe so relation memory can classify its
                // post side. When a typed clock owns the same superdense
                // instant, that numerical probe is not the clock's semantic
                // `pre`: continuous states belong to the shared event-entry
                // point supplied by the importer. Preserve the located
                // non-state lanes required by the frozen profile, but restore
                // the continuous-state prefix before clock-owned rows sample
                // it.
                event_pre_y[..self.state_count].copy_from_slice(&self.states);
            }
            let event_pre_p = self
                .pending_event_pre_p
                .take()
                .unwrap_or_else(|| self.params.clone());
            return Ok((event_pre_y, event_pre_p));
        }
        let pre_time = match event.pre_mode {
            EventPreMode::EventEntry | EventPreMode::Fixed => {
                // A scheduled time event has no numerical root bracket. Use
                // the adjacent representable coordinate for its semantic
                // left limit: discontinuous time expressions remain on their
                // pre-event branch, while continuous expressions differ from
                // the exact tick by at most one ULP. A located state root
                // instead uses the importer's tolerance-clearing left probe.
                if self.advance_state_to_event_right_limit {
                    timeline::event_left_limit_time(event_time)
                } else {
                    timeline::event_left_probe_time(event_time, self.tolerance)
                }
            }
            EventPreMode::FollowCurrent => self.public_time_eval_time(self.time),
        };
        // Every lane of the entry snapshot belongs to one fresh evaluation.
        // In both cases `solver_y_at_time` evaluates against the exact
        // importer-owned event-entry state; only the evaluation coordinate
        // differs between a scheduled left limit and a located root bracket.
        let event_pre_y = self.solver_y_at_time(pre_time)?;
        let event_pre_p = self.params.clone();
        Ok((event_pre_y, event_pre_p))
    }

    pub(super) fn clear_event_entry_scheduled_root_relation_memory(
        &mut self,
        event_time: f64,
        event: RuntimeEventStop,
    ) -> Result<(), MeError> {
        if event.observe_right_limit || !matches!(event.pre_mode, EventPreMode::EventEntry) {
            return Ok(());
        }
        let root_indices = self.scheduled_root_indices_at_time(event_time);
        self.clear_scheduled_root_relation_memory(&root_indices)
    }

    pub(super) fn clear_all_scheduled_root_relation_memory(&mut self) -> Result<(), MeError> {
        let root_indices = self
            .runtime
            .model()
            .problem
            .events
            .scheduled_root_conditions
            .iter()
            .map(|root| root.root_index)
            .collect::<Vec<_>>();
        self.clear_scheduled_root_relation_memory(&root_indices)
    }

    pub(super) fn clear_scheduled_root_relation_memory(
        &mut self,
        root_indices: &[usize],
    ) -> Result<(), MeError> {
        clear_scheduled_root_relation_memory(self.runtime.model(), root_indices, &mut self.params)
            .map_err(contract)
    }

    pub(super) fn seed_scheduled_root_relation_overrides(
        &mut self,
        event_time: f64,
        event: RuntimeEventStop,
    ) {
        if event.observe_right_limit || !matches!(event.pre_mode, EventPreMode::EventEntry) {
            return;
        }
        for index in self.scheduled_root_indices_at_time(event_time) {
            self.pending_root_crossings.push(RootCrossing {
                index,
                post_relation_memory_value: 1.0,
            });
        }
    }

    pub(super) fn scheduled_root_indices_at_time(&self, event_time: f64) -> Vec<usize> {
        timeline::scheduled_root_indices_at_time(
            &self
                .runtime
                .model()
                .problem
                .events
                .scheduled_root_conditions,
            event_time,
        )
    }

    pub(super) fn run_initial_event_boundary(&mut self) -> Result<MeDiscreteStates, MeError> {
        #[cfg(feature = "native-wasm")]
        if self.native_transport.is_some() {
            let solver_y = self.settled_initialization_y.take().ok_or_else(|| {
                contract("native initial event requires the checked initialization result")
            })?;
            let solver_y = self.native_coordinate(self.time, &solver_y, &self.params)?;
            *self.solver_y_guess.borrow_mut() = solver_y;
            self.pending_event_pre_y = None;
            self.pending_event_pre_p = None;
            self.initial_event_pending = false;
            return self.discrete_states_after_update(false);
        }
        let continuous_states_before = self.states.clone();
        let event_time = self.time;
        let mut solver_y = self
            .settled_initialization_y
            .take()
            .ok_or_else(|| contract("initial event boundary requires a settled solver vector"))?;
        let startup_event_pre_y = self
            .pending_event_pre_y
            .take()
            .ok_or_else(|| contract("initial event boundary requires a latched pre-event state"))?;
        let startup_event_pre_p = self
            .pending_event_pre_p
            .take()
            .unwrap_or_else(|| self.params.clone());
        let dynamic_event =
            self.runtime
                .current_dynamic_time_event_stop(&solver_y, &self.params, self.time)?;
        let runtime = Rc::clone(&self.runtime);
        let projection_runtime = Rc::clone(&runtime);
        let policy = self.algebraic_projection_policy();
        let tol = policy.tolerance;
        let settle = policy.settle;
        let outcome = runtime.apply_projected_initial_event_boundary(
            ProjectedInitialEventInput {
                y: &mut solver_y,
                p: &mut self.params,
                t_start: self.time,
                t_end: self.stop_time,
                tol,
                event_pre_y: &startup_event_pre_y,
                event_pre_p: &startup_event_pre_p,
                max_iters: settle.max_iters,
                dynamic_event,
            },
            move |y, p, t| project_algebraics(&projection_runtime, y, p, t, policy),
        )?;
        self.copy_states_from_solver_y(&solver_y);
        self.invalidate_continuous_linearization();
        *self.solver_y_guess.borrow_mut() = solver_y;
        self.time = outcome.final_t;
        self.initial_observations = outcome
            .observations
            .iter()
            .map(|observation| self.refresh_initial_observation(observation))
            .collect::<Result<Vec<_>, _>>()?;
        self.record_event_action_outcome(outcome.action, event_time)?;
        self.initial_event_pending = false;
        let right_limit = (outcome.final_t > event_time).then_some(outcome.final_t);
        self.time = event_time;
        self.set_post_event_eval_time(right_limit);
        self.discrete_states_after_update(continuous_state_values_changed(
            &continuous_states_before,
            &self.states,
        ))
    }

    pub(super) fn run_runtime_event_boundary(
        &mut self,
        entry: MeEventEntry,
    ) -> Result<MeDiscreteStates, MeError> {
        #[cfg(feature = "native-wasm")]
        if self.native_transport.is_some() {
            if entry.cause != MeEventCause::InputEvent {
                return Err(contract(
                    "native stateless entry does not own this event cause",
                ));
            }
            let y =
                self.native_coordinate(self.time, &self.solver_y_guess.borrow(), &self.params)?;
            *self.solver_y_guess.borrow_mut() = y;
            return self.discrete_states_after_update(false);
        }
        let continuous_states_before = self.states.clone();
        if entry.cause == MeEventCause::InputEvent {
            // Reconcile the changed input's domains without replacing the
            // event-left coordinate captured before the importer wrote it.
            self.observe_indicator_domains(false)?;
        }
        match entry.cause {
            MeEventCause::StateEvent | MeEventCause::InputEvent => {
                self.advance_state_to_event_right_limit = false;
                let scheduled = self
                    .stop_schedule
                    .scheduled_event_coincidence_at(entry.event_time);
                let scheduled_event =
                    scheduled.map(|coincidence| (coincidence.event.time, coincidence.event.event));
                let pending_event = self
                    .pending_event_stop
                    .filter(|(time, _)| time_match_with_tol(*time, entry.event_time));
                let coincident_time_event =
                    merge_coincident_event_stops(scheduled_event, pending_event);
                self.state_time_coincidence = match scheduled.map(|value| value.consumption) {
                    Some(ScheduledEventConsumption::Unconsumed) => StateTimeCoincidence::Unconsumed,
                    Some(ScheduledEventConsumption::Consumed) => StateTimeCoincidence::Consumed,
                    None if coincident_time_event.is_some() => StateTimeCoincidence::Unconsumed,
                    None => StateTimeCoincidence::None,
                };
                let (event_time, event) = coincident_time_event.unwrap_or_else(|| {
                    (
                        entry.event_time,
                        RuntimeEventStop::static_event(EventPreMode::EventEntry),
                    )
                });
                let horizon_t = coincident_time_event
                    .map_or(entry.event_time.min(entry.horizon), |(_, event)| {
                        event_boundary_horizon(event, entry.horizon, self.stop_time)
                    });
                let outcome = self.process_runtime_event_boundary(event_time, horizon_t, event)?;
                let right_limit_t = outcome.right_limit_t;
                if coincident_time_event.is_some() {
                    self.stop_schedule.advance_past(event_time);
                    self.pending_event_stop = None;
                    self.set_post_event_eval_time(right_limit_t);
                    self.clear_event_entry_scheduled_root_relation_memory(outcome.final_t, event)?;
                    self.clear_runtime_caches();
                }
                self.state_time_coincidence = StateTimeCoincidence::None;
                self.discrete_states_after_update(continuous_state_values_changed(
                    &continuous_states_before,
                    &self.states,
                ))
            }
            MeEventCause::TimeEvent => {
                self.advance_state_to_event_right_limit = true;
                self.state_time_coincidence = StateTimeCoincidence::None;
                let (_, event) = self.pending_event_stop.take().ok_or_else(|| {
                    contract("time event entered without a scheduled component event")
                })?;
                let outcome = self.process_runtime_event_boundary(
                    entry.event_time,
                    event_boundary_horizon(event, entry.horizon, self.stop_time),
                    event,
                )?;
                self.advance_state_to_event_right_limit = false;
                self.stop_schedule.advance_past(entry.event_time);
                self.set_post_event_eval_time(outcome.right_limit_t);
                self.clear_event_entry_scheduled_root_relation_memory(outcome.final_t, event)?;
                self.clear_runtime_caches();
                self.discrete_states_after_update(continuous_state_values_changed(
                    &continuous_states_before,
                    &self.states,
                ))
            }
            MeEventCause::BasisChange => self.run_basis_change_boundary(),
        }
    }

    /// Build the exact `fmi3UpdateDiscreteStates` output set after the event
    /// iteration has settled. Time remains importer-owned; the next scheduled
    /// event is announced here rather than exposed through a second component
    /// scheduling operation.
    pub(super) fn discrete_states_after_update(
        &mut self,
        values_of_continuous_states_changed: bool,
    ) -> Result<MeDiscreteStates, MeError> {
        let next_event_time = if self.termination.is_some() || self.time >= self.stop_time {
            self.pending_event_stop = None;
            None
        } else {
            let stop = self.next_event_stop_inner(self.stop_time)?;
            stop.is_event.then_some(stop.time)
        };
        Ok(MeDiscreteStates {
            discrete_states_need_update: false,
            terminate_simulation: self.termination.clone(),
            values_of_continuous_states_changed,
            nominals_of_continuous_states_changed: false,
            next_event_time,
        })
    }
}

/// Working storage the component sizes once from the resolved indicator plan.
struct IndicatorScratch {
    indicator_value_scratch: Vec<f64>,
    indicator_root_scratch: Vec<f64>,
    indicator_deadline_scratch: Vec<f64>,
    indicator_domain_scratch: Vec<bool>,
    frozen_indicator_positive: Vec<bool>,
}

fn merge_coincident_event_stops(
    scheduled: Option<(f64, RuntimeEventStop)>,
    pending: Option<(f64, RuntimeEventStop)>,
) -> Option<(f64, RuntimeEventStop)> {
    match (scheduled, pending) {
        (Some((scheduled_time, scheduled_event)), Some((pending_time, pending_event))) => Some((
            scheduled_time.max(pending_time),
            scheduled_event.merge(pending_event),
        )),
        (Some(event), None) | (None, Some(event)) => Some(event),
        (None, None) => None,
    }
}
