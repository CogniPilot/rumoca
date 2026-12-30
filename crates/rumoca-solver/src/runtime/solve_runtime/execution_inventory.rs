//! Closed preparation owners for one immutable runtime source.

use super::*;

#[derive(Clone)]
pub(super) enum RuntimeExecutionInventory {
    Scalar(Box<ScalarExecutionInventory>),
    #[cfg(feature = "native-wasm")]
    Native(rumoca_exec_wasm::RetainedNativeWasmHost),
}

/// Borrowed scalar evaluator issued only from the scalar inventory.
/// Its private fields keep infallible numerical helpers behind admission.
#[derive(Clone, Copy)]
pub struct ScalarExecutionView<'runtime> {
    pub(super) runtime: &'runtime SolveRuntime,
    pub(super) scalar: &'runtime ScalarExecutionInventory,
    pub(super) instance_parameter_access: InstanceParameterAccess<'runtime>,
}

#[derive(Clone, Copy)]
pub(super) enum InstanceParameterAccess<'a> {
    Raw,
    Observe(OwnedParameterChecks<'a>),
    WriteBindings(&'a BindingCommitWatch<'a>),
}

impl std::ops::Deref for ScalarExecutionView<'_> {
    type Target = SolveRuntime;

    fn deref(&self) -> &Self::Target {
        self.runtime
    }
}

impl SolveRuntime {
    /// Admit the existing scalar evaluator before any scalar-only reader.
    pub fn scalar_execution(&self) -> Result<ScalarExecutionView<'_>, RuntimeSolveError> {
        match &self.execution {
            RuntimeExecutionInventory::Scalar(scalar) => Ok(ScalarExecutionView {
                runtime: self,
                scalar,
                instance_parameter_access: InstanceParameterAccess::Raw,
            }),
            #[cfg(feature = "native-wasm")]
            RuntimeExecutionInventory::Native(_) => Err(RuntimeSolveError::UnsupportedModel {
                reason: "prepared native execution has no scalar evaluation inventory".into(),
            }),
        }
    }

    /// Admit observations of the canonical coordinate of a closed component.
    /// Raw evaluations retain the exact-key view. In particular, raw event
    /// projections can supply a closure that changes the parameter slice.
    pub(crate) fn scalar_instance_execution<'a>(
        &'a self,
        observations: &'a OwnedParameterObservations,
        stamp: Option<ParameterObservationStamp>,
    ) -> Result<ScalarExecutionView<'a>, RuntimeSolveError> {
        let mut execution = self.scalar_execution()?;
        if let Some(checks) = observations.checks(stamp) {
            execution.instance_parameter_access = InstanceParameterAccess::Observe(checks);
        }
        Ok(execution)
    }

    /// Only the canonical initialization pass can observe committed writes.
    /// The read receipt is withheld until this view returns and its writer is
    /// reconciled by the component.
    pub(crate) fn scalar_instance_binding_execution<'a>(
        &'a self,
        watch: &'a BindingCommitWatch<'a>,
    ) -> Result<ScalarExecutionView<'a>, RuntimeSolveError> {
        let mut execution = self.scalar_execution()?;
        execution.instance_parameter_access = InstanceParameterAccess::WriteBindings(watch);
        Ok(execution)
    }

    pub(crate) fn observes_scalar_accepted_step_assertions(&self) -> bool {
        match &self.execution {
            RuntimeExecutionInventory::Scalar(scalar) => ScalarExecutionView {
                runtime: self,
                scalar,
                instance_parameter_access: InstanceParameterAccess::Raw,
            }
            .has_unclocked_error_assertions(),
            // The admitted native value schedule owns native assigned-read assertions.
            #[cfg(feature = "native-wasm")]
            RuntimeExecutionInventory::Native(_) => false,
        }
    }

    pub(super) fn scalar_backend(&self) -> Option<&dyn SolveExecutionBackend> {
        match &self.execution {
            RuntimeExecutionInventory::Scalar(scalar) => scalar.execution_backend.as_deref(),
            #[cfg(feature = "native-wasm")]
            RuntimeExecutionInventory::Native(_) => None,
        }
    }

    pub(super) fn scalar_evaluation(&self) -> Result<ScalarExecutionView<'_>, EvalSolveError> {
        self.scalar_execution()
            .map_err(|error| EvalSolveError::Scalarization {
                message: error.to_string(),
                span: None,
            })
    }

    /// Correlate the requested instance coordinate with both exact retained owners.
    /// Source identity alone does not distinguish scheduleless instance anchors.
    #[cfg(feature = "native-wasm")]
    pub fn new_with_native_owner(
        model: SolveRuntimeModel,
        host: rumoca_exec_wasm::RetainedNativeWasmHost,
        start_time: f64,
    ) -> Result<Self, RuntimeSolveError> {
        let root =
            model
                .retained_assertion_root()
                .ok_or_else(|| RuntimeSolveError::UnsupportedModel {
                    reason: "native execution requires the original correlated component".into(),
                })?;
        let prepared = host.product().inputs().root();
        if !root.shares_root_owner(prepared) || !std::ptr::eq(root.metadata(), prepared.metadata())
        {
            return Err(RuntimeSolveError::UnsupportedModel {
                reason: "prepared native entry belongs to another component source".into(),
            });
        }
        let requested = Some(start_time.to_bits());
        if !start_time.is_finite()
            || root.resolved_start_time().map(f64::to_bits) != requested
            || prepared.resolved_start_time().map(f64::to_bits) != requested
        {
            return Err(RuntimeSolveError::UnsupportedModel {
                reason: "native execution startTime differs from its original resolved anchors"
                    .into(),
            });
        }
        if let Some(authority) = model.artifacts.continuous.structural.checked_assignment() {
            authority.check_source(&model.problem).map_err(|error| {
                RuntimeSolveError::UnsupportedModel {
                    reason: error.to_string(),
                }
            })?;
        }
        let delay = DelayRuntime::new(&model.problem.events.delays)?;
        let roots = total_root_condition_count(&model, delay.event_root_count())?;
        Ok(Self::with_inventory(
            model,
            RuntimeExecutionInventory::Native(host),
            delay,
            roots,
        ))
    }

    #[cfg(feature = "native-wasm")]
    pub(crate) fn native_host(&self) -> Option<&rumoca_exec_wasm::RetainedNativeWasmHost> {
        match &self.execution {
            RuntimeExecutionInventory::Native(host) => Some(host),
            RuntimeExecutionInventory::Scalar(_) => None,
        }
    }

    pub(super) fn with_inventory(
        model: SolveRuntimeModel,
        execution: RuntimeExecutionInventory,
        delay_runtime: DelayRuntime,
        root_condition_count: usize,
    ) -> Self {
        let layout = &model.problem.solve_layout;
        let pre_bindings = PreBindingPlan::new(&layout.pre_param_bindings);
        let event_history_in_place =
            pre_bindings.can_advance_in_place(layout.initial_event_parameter_index);
        Self {
            state_count: model.state_scalar_count(),
            solver_count: model.solver_scalar_count(),
            runtime_state: solve_eval::SimulationRuntimeState::new(),
            delay_runtime,
            root_condition_count,
            event_reports: RefCell::new(warnings::EventReports::default()),
            clock_activation_cache: RefCell::new(ClockActivationCache::default()),
            pre_bindings,
            event_history_in_place,
            input_event_reach: std::cell::OnceCell::new(),
            model,
            execution,
        }
    }
}

#[cfg(test)]
mod tests;

impl ScalarExecutionView<'_> {
    /// [`solve::SolveModel::solver_variable_scale`] from the table formed at
    /// construction.
    pub(super) fn solver_variable_scale(&self, index: usize) -> f64 {
        self.scalar
            .solver_variable_scales
            .get(index)
            .copied()
            .unwrap_or_else(|| self.runtime.model.solver_variable_scale(index))
    }
}
