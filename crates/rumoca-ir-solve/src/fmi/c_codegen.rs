//! Consuming C profiles retain the checked component and its indicator order.

mod numeric_reads;
mod reusable_pure_calls;
mod typed_capabilities;

use super::{FmiCodegenView, FmiEventFreeCodegenView, FmiMetadata};
use serde::Serialize;
use serde::ser::{SerializeMap, Serializer};

#[derive(Debug, thiserror::Error)]
#[error("FMI C profile: {0}")]
pub struct FmiCCodegenError(pub(super) &'static str);

#[derive(Debug)]
enum Profile {
    EventFree(FmiEventFreeCodegenView),
    StaticAssertions(FmiCodegenView),
    ScalarEvents(
        FmiCodegenView,
        Box<super::scalar_events::ScalarEventProfile>,
    ),
}

/// A correlated component admitted by a complete C event-profile check.
///
/// Initialization retains the parameter bindings in dependency order and the
/// settled initialization projection. Static partitions
/// retain their executable predicates and parameter-determined discrete
/// equations without continuous FMI indicators;
/// the admission proof permits no continuously changing predicate, relation
/// memory, clock, scheduled event, or state-dependent discrete update.
#[derive(Debug)]
pub struct FmiCCodegenView {
    profile: Profile,
    deployment: super::FmiDeploymentCapabilities,
    local_tensor_bytes: u32,
    integer_deployment: crate::SolveIntegerDeployment,
    device_arithmetic: crate::SolveDeviceArithmetic,
    target_profile: Option<crate::SolveTargetProfile>,
    /// The folds the selected host target forks onto threads, if it declares any.
    host_forks: Option<crate::SolveHostForks>,
    fixed_step: Option<super::FixedCoSimulationStep>,
    co_simulation_accuracy: super::CoSimulationAccuracy,
    /// The dependency order of the parameter-binding programs.
    update_order: Vec<usize>,
    /// Whole-program evaluation and lifecycle-specific commits share one owner.
    binding_execution: super::binding_execution::BindingExecution,
    /// The dependency levels of the parameter bindings.
    update_levels: usize,
    /// Per published declaration: whether a source event may reset its state.
    state_reinitializations: Vec<bool>,
    /// The evaluation orders of the parameter-determined discrete rows.
    discrete_order: super::static_assertions::DiscreteOrder,
    /// The fmi-ls-dae DAE mode of the component, or why it has none.
    dae_mode: std::sync::Arc<super::FmiDaeModeOutcome>,
    terminals: Vec<super::terminal_plan::TerminalPlan>,
}

impl FmiCodegenView {
    pub fn try_c(self) -> Result<FmiCCodegenView, FmiCCodegenError> {
        self.try_deployment(super::FmiDeploymentCapabilities::default())
            .map_err(|error| FmiCCodegenError(error.profile()))?
            .try_c()
    }

    /// The narrowest profile that executes the component's events: none,
    /// events fixed between parameter changes, or the event iteration.
    fn profile(
        self,
    ) -> Result<(Profile, super::static_assertions::DiscreteOrder), FmiCCodegenError> {
        let no_order = super::static_assertions::DiscreteOrder::default;
        if !self.event_indicators.sources().is_empty() {
            return self.scalar_events();
        }
        if crate::solve_event_class(&self.model.problem).is_none() {
            return self
                .try_event_free()
                .map(|value| (Profile::EventFree(value), no_order()))
                .map_err(|_| FmiCCodegenError("event-free narrowing failed"));
        }
        match super::static_assertions::validate(&self.model) {
            Ok(order) => Ok((Profile::StaticAssertions(self), order)),
            // Events that follow time, states, or inputs, and the discrete
            // rows that follow them, run through the event iteration even
            // when no continuous indicator monitors them.
            Err(super::static_assertions::StaticRefusal::EventIteration(_)) => self.scalar_events(),
            Err(refusal) => Err(FmiCCodegenError(refusal.message())),
        }
    }

    fn scalar_events(
        self,
    ) -> Result<(Profile, super::static_assertions::DiscreteOrder), FmiCCodegenError> {
        let events = super::scalar_events::validate(&self.model).map_err(FmiCCodegenError)?;
        let accepted_actions =
            super::static_assertions::event_iteration_accepted_actions(&self.model)
                .map_err(FmiCCodegenError)?;
        let order = super::static_assertions::DiscreteOrder {
            accepted_actions,
            ..Default::default()
        };
        Ok((Profile::ScalarEvents(self, Box::new(events)), order))
    }
}

#[derive(Serialize)]
pub struct FmiWorkspace {
    #[serde(skip)]
    events: Option<(super::PlacedConditionalRegions, super::EventWorkspace)>,
    bytes: usize,
    typed_offset: usize,
    typed_bytes: usize,
    scalar_offset: usize,
    step_offset: usize,
    refresh_offset: usize,
}

impl FmiWorkspace {
    pub fn into_events(self) -> Option<(super::PlacedConditionalRegions, super::EventWorkspace)> {
        self.events
    }
}

impl FmiCCodegenView {
    /// The checked Co-Simulation deployment requests a portable state image.
    #[must_use]
    pub fn requests_serialized_state(&self) -> bool {
        self.deployment.serialize_fmu_state
    }

    /// Bind authored terminal members to this view's checked FMI inventory.
    pub fn with_terminal_declarations(
        mut self,
        declarations: &[rumoca_core::simulation_terminal::TerminalDeclaration],
    ) -> Result<Self, super::FmiTerminalError> {
        self.terminals = super::terminal_plan::lower(declarations, self.variables())?;
        Ok(self)
    }

    /// Address ranges for the instance-owned C workspace. Event snapshots
    /// and a typed call may be live simultaneously.
    pub fn workspace(
        &self,
        assignment_registers: usize,
        tangent_registers: [usize; 3],
        specialized_frames: &crate::SpecializedFrames<'_>,
        place: impl Fn(&[crate::workspace_ranges::WorkspaceLifetime]) -> Option<(Vec<usize>, usize)>,
    ) -> Result<FmiWorkspace, Option<rumoca_core::Span>> {
        let events = if let Profile::ScalarEvents(_, events) = &self.profile {
            let regions =
                super::PlacedConditionalRegions::prepare(&self.problem().discrete, &place)
                    .ok_or(None)?;
            let request = events.workspace_request(self.problem(), regions.extent());
            let (offsets, extent) = place(request.lifetimes()).ok_or(None)?;
            Some((regions, request.check(&offsets, extent).ok_or(None)?))
        } else {
            None
        };
        let event_bytes = match &events {
            Some((_, workspace)) => workspace.bytes().ok_or(None)?,
            None => 0,
        };
        let scalar_registers = tangent_registers
            .into_iter()
            .fold(assignment_registers.max(1), usize::max);
        let typed_bytes = self.pure_calls().host_workspace_bytes(specialized_frames)?;
        let scalar_offset = event_bytes.checked_add(typed_bytes).ok_or(None)?;
        let scalar_bytes = scalar_registers.checked_mul(8).ok_or(None)?;
        // A scalar program can run within a refresh whose rollback is live.
        // A co-simulation step can in turn hold its entry across that refresh.
        let step_offset = scalar_offset.checked_add(scalar_bytes).ok_or(None)?;
        let step_bytes = self
            .problem()
            .layout
            .y_scalars()
            .max(1)
            .checked_mul(8)
            .ok_or(None)?;
        let refresh_offset = step_offset.checked_add(step_bytes).ok_or(None)?;
        let bytes = refresh_offset.checked_add(step_bytes).ok_or(None)?;
        Ok(FmiWorkspace {
            events,
            bytes,
            typed_offset: event_bytes,
            typed_bytes,
            scalar_offset,
            step_offset,
            refresh_offset,
        })
    }

    /// Reuse plans for repeated value-only calls with complete buffers.
    pub fn reusable_pure_calls(&self) -> impl Serialize {
        reusable_pure_calls::derive(self.model())
    }

    pub(super) fn from_deployment(
        deployment: super::FmiDeploymentView,
    ) -> Result<Self, FmiCCodegenError> {
        let (view, deployment) = deployment.into_parts();
        let (update_order, update_levels) = admit_kernel(&view.model, Some(&view.metadata), false)?;
        let binding_execution = super::binding_execution::BindingExecution::checked(
            view.model.problem.initialization.update_rhs(),
            view.model.problem.initialization.update_targets(),
            &update_order,
        )
        .map_err(FmiCCodegenError)?
        .classify_quotient_seeds(&view.model.problem);
        let state_reinitializations =
            super::state_event_access::derive(&view.model.problem, view.metadata.variables());
        let dae_mode = view.dae_mode.clone();
        let (profile, discrete_order) = view.profile()?;
        Ok(Self {
            profile,
            deployment,
            local_tensor_bytes: 0,
            integer_deployment: Default::default(),
            device_arithmetic: Default::default(),
            target_profile: None,
            host_forks: None,
            fixed_step: None,
            co_simulation_accuracy: Default::default(),
            update_order,
            binding_execution,
            update_levels,
            state_reinitializations,
            discrete_order,
            dae_mode,
            terminals: Vec::new(),
        })
    }
}

impl TryFrom<FmiEventFreeCodegenView> for FmiCCodegenView {
    type Error = FmiCCodegenError;
    fn try_from(value: FmiEventFreeCodegenView) -> Result<Self, Self::Error> {
        let deployment = super::FmiDeploymentCapabilities::default()
            .admit(&value.metadata)
            .map_err(|error| FmiCCodegenError(error.profile()))?;
        let (update_order, update_levels) =
            admit_kernel(&value.model, Some(&value.metadata), false)?;
        let binding_execution = super::binding_execution::BindingExecution::checked(
            value.model.problem.initialization.update_rhs(),
            value.model.problem.initialization.update_targets(),
            &update_order,
        )
        .map_err(FmiCCodegenError)?
        .classify_quotient_seeds(&value.model.problem);
        let state_reinitializations =
            super::state_event_access::derive(&value.model.problem, value.metadata.variables());
        let dae_mode = value.dae_mode.clone();
        Ok(Self {
            dae_mode,
            profile: Profile::EventFree(value),
            deployment,
            local_tensor_bytes: 0,
            integer_deployment: Default::default(),
            device_arithmetic: Default::default(),
            target_profile: None,
            host_forks: None,
            fixed_step: None,
            co_simulation_accuracy: Default::default(),
            update_order,
            binding_execution,
            update_levels,
            state_reinitializations,
            discrete_order: super::static_assertions::DiscreteOrder::default(),
            terminals: Vec::new(),
        })
    }
}

/// What the C kernel requires of a lowered model, and the dependency order
/// and levels of its parameter bindings. `metadata` is the FMI component's;
/// a kernel compiled without a component has none to check, and its target
/// certifies the retained state manifold itself (`certifies_state_manifold`).
pub(super) fn admit_kernel(
    model: &crate::SolveModel,
    metadata: Option<&FmiMetadata>,
    certifies_state_manifold: bool,
) -> Result<(Vec<usize>, usize), FmiCCodegenError> {
    super::initial_mode::validate(model).map_err(FmiCCodegenError)?;
    validate_initial_values(model)?;
    if let Some(metadata) = metadata {
        validate_variables(metadata)?;
    }
    refuse_recursive_groups(&model.pure_calls)?;
    typed_capabilities::admit(&model.pure_calls)?;
    super::parameter_updates::validate(&model.problem, &model.pure_calls, certifies_state_manifold)
        .map_err(FmiCCodegenError)
}

fn validate_initial_values(model: &crate::SolveModel) -> Result<(), FmiCCodegenError> {
    for values in [&model.initial_y, &model.parameters] {
        values
            .require_finite()
            .map_err(|_| FmiCCodegenError("non-finite initialization value"))?;
    }
    if model.initial_y.len() != model.problem.layout.y_scalars()
        || model.parameters.len() != model.problem.layout.p_scalars()
    {
        return Err(FmiCCodegenError(
            "initial-value owners disagree with checked storage capacity",
        ));
    }
    Ok(())
}

/// The C profile emits no recursive call or depth-carrying frame, so a
/// SOLVE-C62 recursive owner group is refused before any C is generated.
fn refuse_recursive_groups(table: &crate::SolvePureCallTable) -> Result<(), FmiCCodegenError> {
    if table.recursive_groups().is_empty() {
        Ok(())
    } else {
        Err(FmiCCodegenError(
            "recursive function calls (SOLVE-C62 recursive owner groups) are not supported by the C FMI profile",
        ))
    }
}

/// Every public variable has one FMI value type the generated component
/// reads and writes through its storage: Real as Float64, Integer as Int64
/// (FMI 2 Integer), an enumeration ordinal as Int64 (FMI 2 Integer; the
/// ordinal range is its type's literal count), Boolean as Boolean, all
/// held in the numeric storage run; a String parameter or constant as its
/// literal text, which no numeric program reads.
fn validate_variables(metadata: &FmiMetadata) -> Result<(), FmiCCodegenError> {
    use crate::{SolveVariableStorageRole as Role, SolveVariableValueKind as Kind};
    for variable in metadata.variables() {
        if variable.instantiation_start().is_missing()
            && matches!(
                variable.value_kind(),
                Kind::Integer | Kind::Boolean | Kind::Enumeration
            )
        {
            return Err(FmiCCodegenError(
                "a typed C variable needs source-issued exact initialization",
            ));
        }
        if let crate::SolveDeclarationStart::Integer(values)
        | crate::SolveDeclarationStart::Enumeration(values) = variable.instantiation_start()
        {
            let representable =
                |value: &i64| rumoca_core::integer_within_binary64_exact_range(*value);
            if !values.runs().all(|run| match run {
                crate::SolveExactInitialRun::Repeat { value, .. } => representable(value),
                crate::SolveExactInitialRun::Literal { values, .. } => {
                    values.iter().all(representable)
                }
            }) {
                return Err(FmiCCodegenError(
                    "exact Integer initialization is outside the C numerical storage profile",
                ));
            }
        }
        match variable.value_kind() {
            Kind::Real => {}
            Kind::Integer | Kind::Boolean | Kind::Enumeration => {
                if variable.role() == Some(Role::State)
                    || variable.variability() == super::FmiVariability::Continuous
                {
                    return Err(FmiCCodegenError(
                        "an Integer, Boolean, or enumeration variable has continuous variability",
                    ));
                }
            }
            Kind::String => {
                if !matches!(variable.role(), Some(Role::Parameter | Role::Constant)) {
                    return Err(FmiCCodegenError(
                        "only String parameters and constants are supported by the C FMI profile",
                    ));
                }
                if variable.text_start().is_none() {
                    return Err(FmiCCodegenError(
                        "a String variable needs a literal start value in the C FMI profile",
                    ));
                }
            }
        }
    }
    Ok(())
}

impl FmiCCodegenView {
    /// Ordered derivative assignments that still execute after the first
    /// successful derivative in one Co-Simulation integration interval.
    pub fn derivative_trial_remainder(&self) -> Option<&crate::ExactRefreshAssignmentSchedule> {
        let problem = self.problem();
        let structural = &self.artifacts().continuous.structural;
        if self.fixed_step.is_some()
            || !problem.retains_static_trial_refresh(structural)
            || !problem.replayable_trial_assignments(structural)
        {
            return None;
        }
        problem
            .continuous
            .refresh_owners
            .derivative_trial_remainder()
    }

    /// Select the target settings for typed frames and arithmetic.
    pub fn with_target_profile(mut self, target: Option<&crate::SolveTargetProfile>) -> Self {
        let (local_budget, integer_deployment) = target
            .map(|profile| {
                let selected = profile.select();
                (selected.local_budget_bytes(), selected.integer_deployment())
            })
            .unwrap_or_default();
        self.target_profile = target.cloned();
        self.local_tensor_bytes = local_budget;
        self.integer_deployment = integer_deployment;
        self.device_arithmetic = target
            .map(crate::SolveTargetProfile::device_arithmetic)
            .unwrap_or_default();
        self
    }

    /// Whether a scalar program holding `registers` binary64 registers keeps
    /// them in non-memory locals: the target profile's local budget bounds
    /// simultaneously live register values, and values beyond it are placed
    /// in explicit workspace cells. Without a profile every register file
    /// stays in the workspace.
    #[must_use]
    pub fn keeps_scalar_registers_local(&self, registers: usize) -> bool {
        self.local_tensor_bytes != 0
            && registers.max(1).saturating_mul(8) <= self.local_tensor_bytes as usize
    }

    /// Admit the device operations required by this correlated Solve call table.
    pub fn admit_device_arithmetic(
        &self,
    ) -> Result<crate::SolveDeviceArithmetic, FmiCCodegenError> {
        use crate::{SolveDeviceArithmetic, SolveRealFormat};
        if self.pure_calls().first_ptx_arithmetic().is_none() {
            return Ok(SolveDeviceArithmetic::Portable);
        }
        if self.device_arithmetic != SolveDeviceArithmetic::NvptxF32
            || self.pure_calls().arithmetic().real_format() != SolveRealFormat::Binary32
        {
            return Err(FmiCCodegenError(
                "unsupported-feature:ptx-arithmetic: select Binary32 and nvptx-f32 device arithmetic",
            ));
        }
        Ok(self.device_arithmetic)
    }

    /// Device arithmetic selection, including targets whose programs need no
    /// explicit native arithmetic operation.
    pub const fn device_arithmetic(&self) -> crate::SolveDeviceArithmetic {
        self.device_arithmetic
    }

    pub fn target_profile(&self) -> Option<&crate::SolveTargetProfile> {
        self.target_profile.as_ref()
    }

    /// The selected target's local array budget in bytes (SOLVE-C152), 0
    /// without a target profile.
    pub const fn local_tensor_bytes(&self) -> u32 {
        self.local_tensor_bytes
    }

    /// Select the folds this host target forks onto threads (`[host_forks]`).
    #[must_use]
    pub const fn with_host_forks(mut self, forks: Option<crate::SolveHostForks>) -> Self {
        self.host_forks = forks;
        self
    }

    /// The folds the selected host target forks onto threads, if any.
    #[must_use]
    pub const fn host_forks(&self) -> Option<&crate::SolveHostForks> {
        self.host_forks.as_ref()
    }

    /// Deployment choice declared by the selected target.
    pub const fn integer_deployment(&self) -> crate::SolveIntegerDeployment {
        self.integer_deployment
    }

    /// Select the step rule for this C artifact's Co-Simulation interface.
    pub fn with_fixed_co_simulation_step(
        mut self,
        step: Option<super::FixedCoSimulationStep>,
    ) -> Self {
        self.fixed_step = step;
        self
    }

    /// Whether the last trial derivative is evaluated at the accepted state.
    pub fn has_endpoint_derivative(&self) -> bool {
        self.co_simulation().has_endpoint_derivative()
    }

    /// Select the target's numerical policy before creating the C template view.
    pub fn with_co_simulation_accuracy(mut self, accuracy: super::CoSimulationAccuracy) -> Self {
        self.co_simulation_accuracy = accuracy;
        self
    }

    fn co_simulation(&self) -> super::CoSimulationStepPlan {
        if self.problem().solve_layout.state_scalar_count == 0 {
            return super::CoSimulationStepPlan::stateless();
        }
        if let Some(step) = self.fixed_step {
            return super::CoSimulationStepPlan::fixed_step(step);
        }
        let plan = match &self.profile {
            Profile::EventFree(v) => v.co_simulation,
            Profile::StaticAssertions(v) | Profile::ScalarEvents(v, _) => v.co_simulation,
        };
        plan.with_accuracy(self.co_simulation_accuracy)
    }

    fn root_location(&self) -> Option<super::RootLocationPlan> {
        match &self.profile {
            Profile::ScalarEvents(view, _) => Some(
                view.root_location
                    .with_accuracy(self.co_simulation_accuracy),
            ),
            _ => None,
        }
    }

    fn model(&self) -> &crate::SolveModel {
        match &self.profile {
            Profile::EventFree(v) => &v.model,
            Profile::StaticAssertions(v) => &v.model,
            Profile::ScalarEvents(v, _) => &v.model,
        }
    }
    pub(super) fn metadata(&self) -> &FmiMetadata {
        match &self.profile {
            Profile::EventFree(v) => &v.metadata,
            Profile::StaticAssertions(v) => &v.metadata,
            Profile::ScalarEvents(v, _) => &v.metadata,
        }
    }
    pub fn problem(&self) -> &crate::SolveProblem {
        match &self.profile {
            Profile::EventFree(v) => v.problem(),
            Profile::StaticAssertions(v) => &v.model.problem,
            Profile::ScalarEvents(v, _) => &v.model.problem,
        }
    }
    pub fn artifacts(&self) -> &crate::SolveArtifacts {
        match &self.profile {
            Profile::EventFree(v) => v.artifacts(),
            Profile::StaticAssertions(v) => &v.model.artifacts,
            Profile::ScalarEvents(v, _) => &v.model.artifacts,
        }
    }
    /// The retained kernel's finite positive characteristic scale of one
    /// solver variable, the same scale its linked algebraic projection uses.
    pub fn solver_variable_scale(&self, index: usize) -> f64 {
        self.model().solver_variable_scale(index)
    }
    pub fn solver_variable_nominal(&self, index: usize) -> f64 {
        self.model().solver_variable_nominal(index)
    }
    pub fn pure_calls(&self) -> &crate::SolvePureCallTable {
        match &self.profile {
            Profile::EventFree(v) => v.pure_calls(),
            Profile::StaticAssertions(v) => &v.model.pure_calls,
            Profile::ScalarEvents(v, _) => &v.model.pure_calls,
        }
    }
    /// The retained kernel's initial solver vector and parameter values.
    pub fn instantiation_point(&self) -> (&[f64], &[f64]) {
        let model = self.model();
        (&model.initial_y, &model.parameters)
    }
}

/// Named, read-only instantiation buffers of the retained checked kernel.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum FmiInstantiationBuffer {
    Solver,
    Parameters,
}

impl FmiInstantiationBuffer {
    pub const ALL: [Self; 2] = [Self::Solver, Self::Parameters];

    pub const fn name(self) -> &'static str {
        match self {
            Self::Solver => "initial_y",
            Self::Parameters => "initial_parameters",
        }
    }
}

impl FmiCCodegenView {
    /// The fmi-ls-dae DAE mode of the component, or why it has none.
    pub fn dae_mode(&self) -> Result<&super::FmiDaeMode, &super::FmiDaeModeError> {
        self.dae_mode.as_ref().as_ref()
    }

    /// The first FMI 3 value reference of the DAE mode's variables: after the
    /// state derivatives and the event indicators. The residuals, the initial
    /// residuals and the DAE-mode switch follow in that order. `None` where
    /// the value references do not fit FMI's 32 bits.
    pub fn dae_value_reference_base(&self) -> Option<u32> {
        let metadata = self.metadata();
        let states = u32::try_from(metadata.state_variable_indices().len()).ok()?;
        let indicators = u32::try_from(self.event_indicator_roots().len()).ok()?;
        metadata
            .derivative_value_reference_base_fmi3()
            .checked_add(states)?
            .checked_add(indicators)
    }

    /// Borrow the declaration inventory admitted by this exact C profile.
    pub fn variables(&self) -> &[super::FmiVariable] {
        self.metadata().variables()
    }

    /// Discrete value rows recomputed by the admitted public getter.
    /// Other profiles emit no observation refresh; root metadata alone does
    /// not authorize differentiating a row the public getter never executes.
    pub fn public_observation_rows(&self) -> &[bool] {
        match &self.profile {
            Profile::ScalarEvents(_, events) => events.public_observation_rows(),
            _ => &[],
        }
    }

    /// Whether initialization requires the scalar-event transaction owner.
    pub fn requires_event_iteration(&self) -> bool {
        matches!(self.profile, Profile::ScalarEvents(..))
    }

    /// Exact dependency order of the admitted initialization binding programs.
    /// The shared execution projection owns lifecycle-specific output commits;
    /// neither a backend nor a numerical consumer may split source programs.
    pub fn parameter_binding_programs(&self) -> &[usize] {
        &self.update_order
    }

    /// The exact source allocation retained by the admitted binding projection.
    pub fn parameter_binding_source(&self) -> &crate::ScalarProgramBlock {
        self.binding_execution.source()
    }

    /// Whole programs in dependency order, with constructor-issued commit rows.
    pub fn parameter_binding_execution(&self) -> &[super::FmiBindingProgram] {
        self.binding_execution.programs()
    }

    /// Exact parameter-determined discrete programs the C refresh executes.
    /// These are program identities, not row ordinals or event-memory owners.
    pub fn parameter_discrete_programs(&self) -> &[usize] {
        &self.discrete_order.equations
    }

    pub fn instantiation_values(
        &self,
        buffer: FmiInstantiationBuffer,
    ) -> &crate::SolveInitialValues {
        match buffer {
            FmiInstantiationBuffer::Solver => &self.model().initial_y,
            FmiInstantiationBuffer::Parameters => &self.model().parameters,
        }
    }

    /// Project one checked declaration through the canonical template field issuer.
    pub fn serialize_variable_entries<M: SerializeMap>(
        &self,
        index: usize,
        entries: &mut M,
    ) -> Result<(), M::Error> {
        let variable = self.metadata().variables().get(index).ok_or_else(|| {
            <M::Error as serde::ser::Error>::custom("FMI variable ordinal is out of bounds")
        })?;
        super::metadata_projection::SerializedFmiVariable(variable).serialize_entries(entries)
    }

    /// The single field inventory for serde and read-only template projections.
    pub fn serialize_entries<M: SerializeMap>(&self, entries: &mut M) -> Result<(), M::Error> {
        let metadata = self.metadata();
        entries.serialize_entry("terminals", &self.terminals)?;
        entries.serialize_entry("deployment", &self.deployment)?;
        entries.serialize_entry(
            "numeric_reads",
            &numeric_reads::NumericReads::for_view(self),
        )?;
        entries.serialize_entry("local_tensor_bytes", &self.local_tensor_bytes)?;
        for buffer in FmiInstantiationBuffer::ALL {
            entries.serialize_entry(buffer.name(), self.instantiation_values(buffer))?;
        }
        entries.serialize_entry(
            "variables",
            &super::metadata_projection::SerializedFmiVariables::borrowing(metadata.variables()),
        )?;
        entries.serialize_entry("enumerations", &metadata.enumerations())?;
        entries.serialize_entry(
            "unit_definitions",
            &super::metadata_projection::unit_definitions(metadata.variables()),
        )?;
        entries.serialize_entry("state_variable_indices", metadata.state_variable_indices())?;
        entries.serialize_entry(
            "state_nominals",
            &super::metadata_projection::state_nominals(metadata)
                .map_err(<M::Error as serde::ser::Error>::custom)?,
        )?;
        entries.serialize_entry("state_reinitializations", &self.state_reinitializations)?;
        entries.serialize_entry(
            "derivative_value_reference_base_fmi3",
            &metadata.derivative_value_reference_base_fmi3(),
        )?;
        entries.serialize_entry(
            "assertions",
            &matches!(
                self.profile,
                Profile::StaticAssertions(_) | Profile::ScalarEvents(..)
            ),
        )?;
        let indicator_roots = self.event_indicator_roots();
        entries.serialize_entry("event_indicator_roots", &indicator_roots)?;
        entries.serialize_entry("co_simulation", &self.co_simulation())?;
        entries.serialize_entry("root_location", &self.root_location())?;
        entries.serialize_entry(
            "scalar_events",
            &match &self.profile {
                Profile::ScalarEvents(_, events) => Some(events.as_ref()),
                _ => None,
            },
        )?;
        let no_assertion_memories = self.discrete_order.memories.is_empty();
        let held_interval = no_assertion_memories
            && matches!(self.profile, Profile::ScalarEvents(..))
            && !indicator_roots.is_empty()
            && self
                .problem()
                .has_constant_interval_observations(&self.artifacts().continuous.structural);
        entries.serialize_entry("constant_interval_observations", &held_interval)?;
        entries.serialize_entry(
            "reuse_scan_projection",
            &(no_assertion_memories
                && self
                    .problem()
                    .projection_valid_after_history_copy(&self.artifacts().continuous.structural)),
        )?;
        let history = &self.problem().solve_layout;
        let history_runs = history.history_runs();
        let repeatable_history = no_assertion_memories && history.repeatable_parameter_history();
        entries.serialize_entry("reuse_interval_history", &repeatable_history)?;
        // Partial reuse may elide the stable runs. The existing whole-history
        // proof still controls endpoint and trial-coordinate reuse.
        let live_interval_history_runs = (no_assertion_memories
            && !repeatable_history
            && matches!(self.profile, Profile::ScalarEvents(..))
            && history_runs.iter().any(|run| run.reusable_between_events))
        .then(|| {
            history_runs
                .iter()
                .filter(|run| !run.reusable_between_events)
                .collect::<Vec<_>>()
        });
        entries.serialize_entry("live_interval_history_runs", &live_interval_history_runs)?;
        let structural = &self.artifacts().continuous.structural;
        let retain_trial_static =
            self.fixed_step.is_none() && self.problem().retains_static_trial_refresh(structural);
        entries.serialize_entry("retain_trial_static_refresh", &retain_trial_static)?;
        entries.serialize_entry(
            "replay_trial_assignments",
            &(retain_trial_static && self.problem().replayable_trial_assignments(structural)),
        )?;
        entries.serialize_entry("history_runs", &history_runs)?;
        entries.serialize_entry("update_order", &self.update_order)?;
        entries.serialize_entry("binding_execution", self.binding_execution.programs())?;
        entries.serialize_entry("discrete_equations", &self.discrete_order.equations)?;
        entries.serialize_entry("discrete_memories", &self.discrete_order.memories)?;
        entries.serialize_entry("accepted_actions", &self.discrete_order.accepted_actions)?;
        entries.serialize_entry(
            "accepted_assertions",
            &self.discrete_order.accepted_actions.contains(&true),
        )?;
        entries.serialize_entry("accepted_warnings", &self.accepted_warnings())?;
        entries.serialize_entry(
            "needs_completed_integrator_step",
            &super::needs_completed_integrator_step(self.problem()),
        )?;
        self.serialize_assertion_refresh(entries, held_interval)
    }

    fn accepted_warnings(&self) -> bool {
        matches!(
            self.profile,
            Profile::StaticAssertions(_) | Profile::ScalarEvents(..)
        ) && self
            .problem()
            .events
            .actions
            .iter()
            .any(|action| action.kind == crate::SolveEventActionKind::Warning)
    }

    fn serialize_assertion_refresh<M: SerializeMap>(
        &self,
        entries: &mut M,
        held_interval: bool,
    ) -> Result<(), M::Error> {
        let parameter_reuse =
            crate::ParameterAssertionReuse::derive_for_observed_binding_commits(self.model());
        entries.serialize_entry("parameter_assertion_reuse", &parameter_reuse)?;
        let discharged =
            crate::assertion_observation::RefreshAssertionDischarge::derive(self.model());
        let needs_direct_completion = discharged
            .as_ref()
            .is_some_and(|proof| proof.requires_direct_completion());
        let reuse_public_refresh = matches!(self.profile, Profile::ScalarEvents(..))
            && self
                .problem()
                .reuses_public_observation_refresh(&self.artifacts().continuous.structural);
        entries.serialize_entry(
            "covered_public_assertion_programs",
            &discharged
                .as_ref()
                .map_or(&[][..], |proof| proof.programs()),
        )?;
        entries.serialize_entry(
            "covered_assertions_require_direct_completion",
            &needs_direct_completion,
        )?;
        entries.serialize_entry("reuse_public_observation_refresh", &reuse_public_refresh)?;
        let static_event_refresh = matches!(self.profile, Profile::ScalarEvents(..))
            && self
                .problem()
                .static_event_refresh(&self.artifacts().continuous.structural);
        entries.serialize_entry("static_event_refresh", &static_event_refresh)?;
        // ME-CLOCK-001: the clocked tick step, for a component whose accepted
        // points carry no actions of their own.
        let clocked_tick = static_event_refresh
            && !self.discrete_order.accepted_actions.contains(&true)
            && self.event_indicator_roots().is_empty()
            && self
                .problem()
                .clocked_tick_step(&self.artifacts().continuous.structural);
        entries.serialize_entry("clocked_tick", &clocked_tick)?;
        entries.serialize_entry(
            "track_algebraic_refresh_completion",
            &(reuse_public_refresh || needs_direct_completion || held_interval),
        )?;
        Ok(())
    }
}

impl Serialize for FmiCCodegenView {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        let mut entries = serializer.serialize_map(None)?;
        self.serialize_entries(&mut entries)?;
        entries.end()
    }
}

impl FmiCCodegenView {
    /// The root output each FMI event-indicator position reads, in position
    /// order (the Solve IR indicator table; ME-EVENT-005).
    fn event_indicator_roots(&self) -> Vec<usize> {
        let Profile::ScalarEvents(view, _) = &self.profile else {
            return Vec::new();
        };
        view.event_indicators
            .plan()
            .entries()
            .iter()
            .filter_map(|entry| match entry.reading() {
                super::IndicatorReading::RootValue { index } => Some(index),
                super::IndicatorReading::DeadlineDistance { .. } => None,
            })
            .collect()
    }
}

impl FmiCCodegenView {
    /// The dependency levels of the parameter bindings: the simultaneous
    /// sweeps the runtime's `eval_and_apply_update_rows` needs to settle
    /// them from arbitrary values, plus one to observe that nothing changed.
    #[must_use]
    pub const fn parameter_binding_levels(&self) -> usize {
        self.update_levels
    }
}
