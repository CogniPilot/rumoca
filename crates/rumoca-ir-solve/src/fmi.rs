//! The FMI description of the simulation problem.
//!
//! FMI Model Exchange standardises the component/host boundary while leaving
//! numerical integration to the host. Its component description is a checked
//! refinement of Solve rather than a parallel solver vocabulary. An
//! [`FmiComponent`] binds tensor-native source
//! declarations to the exact Solve storage runs that execute them, and FMI 2
//! scalar variables and FMI 3 aggregate value references are derived views of
//! this one checked object.
//!
//! One ordered inventory holds every addressable declaration. Every nonempty
//! numeric entry is backed by one Solve storage run; a delay-bearing kernel also
//! publishes the maximum-step-duration local named [`MAX_STEP_DURATION_NAME`],
//! which is an ordinary entry of that same inventory whose value the component
//! derives rather than reads from storage. Each entry names its one backing
//! owner, so a storage-only reader filters the inventory instead of consulting
//! a second collection.
//!
//! Value-reference identity is assigned here, once, because it is a contract
//! between artefacts that cannot re-derive it independently: the
//! `modelDescription.xml`, the generated C, and the in-process solver must all
//! address the same storage slot by the same number.
//!
//! The component owns the executable kernel it describes. It consumes one
//! complete [`SolveModel`] into a private `Arc`, exposes only borrowed views of
//! it, and hands codegen a correlated [`FmiCodegenView`] that no caller can
//! build from parts. Metadata therefore cannot be paired with a foreign kernel,
//! and no path returns an owned bare Solve root.
//!
//! A storage-backed rendering never receives the correlated view directly. It
//! receives [`FmiCCodegenView`], whose consuming constructor admits either the
//! event-free type-state or the parameter-assertion profile. Whole-inventory
//! encoding is available only after one of those admission proofs.

mod binding_execution;
mod c_codegen;

/// The constructor-reserved independent Float64 time reference in FMI 3.
pub const FMI3_TIME_VALUE_REFERENCE: u32 = 0;
mod articulated_bindings;
pub use articulated_bindings::{FmiArticulatedReduction, FmiFactorChannel};
mod co_simulation;
mod co_simulation_accuracy;
mod dae_dependencies;
mod dae_mode;
mod param_attr;
pub use dae_dependencies::{FmiDaeDependencies, FmiDaeReads};
pub use dae_mode::{FmiDaeMode, FmiDaeModeError, FmiDaeModeOutcome, FmiDaeResidual};
pub use param_attr::{
    FmiAttribute, FmiAttributeInput, FmiAttributeKind, FmiAttributeSource, FmiParameterAttributes,
    literal as fmi_attribute_literal,
};
mod deployment;
mod derivative_operation;
mod event_free;
mod fixed_step_tableau;
mod immutable_parameters;
mod indicator_plan;
mod input_defaults;
pub use input_defaults::{
    FmiInputDefaultInput, FmiInputDefaultOrigin, FmiInputDefaultOriginRun,
    FmiInputInstantiationDefault,
};
mod initial_mode;
mod parameter_events;
pub use parameter_events::FmiParameterEventError;
mod max_step_duration;
mod metadata;
mod metadata_projection;
mod native_deployment;
mod parameter_updates;
mod root_location;
mod scalar_events;
pub use crate::conditional_regions::PlacedConditionalRegions;
pub use scalar_events::workspace::EventWorkspace;
mod state_event_access;
mod static_assertions;
#[cfg(test)]
mod tests;
mod time_events;

pub use binding_execution::{FmiBindingProgram, SolveBindingExecution};
pub use c_codegen::{FmiCCodegenError, FmiCCodegenView, FmiInstantiationBuffer, FmiWorkspace};
pub use terminal_plan::FmiTerminalError;
mod terminal_plan;
pub use co_simulation::{
    CoSimulationController, CoSimulationMethod, CoSimulationStepPlan, CoSimulationSubstep,
    FixedCoSimulationStep, FixedCoSimulationStepError,
};
pub use co_simulation_accuracy::CoSimulationAccuracy;
pub use deployment::{
    FmiDeploymentCapabilities, FmiDeploymentError, FmiDeploymentView, FmiInterfaceProfile,
};
pub use derivative_operation::{
    FmiDerivativeCausalOperation, FmiDerivativeCausalRefusal, FmiDerivativeControlInstruction,
    FmiDerivativeControlPlan, FmiDerivativeHelper, FmiDerivativeOperationRefusal,
    FmiDerivativeOperationSource, FmiDerivativeStatus, FmiDerivativeWorkspace,
    FmiKinematicDerivativeOperation, FmiKinematicRefusal,
};
pub use event_free::{FmiEventFreeCodegenView, FmiEventFreeError};
pub use fixed_step_tableau::{
    FIXED_STEP_FOLD_START, FixedStepStateRoles, FixedStepTableau, FixedStepTableauRefusal,
    FixedStepTerm,
};
pub use indicator_plan::{
    FmiIndicatorPlan, IndicatorEntry, IndicatorPlanError, IndicatorPlanInputs,
    IndicatorPlanRejection, IndicatorReading, IndicatorZeroSide,
};
pub use initial_mode::admit_initial_mode;
pub use max_step_duration::{
    MAX_STEP_DURATION_DESCRIPTION, MAX_STEP_DURATION_NAME, MAX_STEP_DURATION_UNCONSTRAINED,
    MAX_STEP_DURATION_UNIT,
};
pub use metadata::{
    FmiCausality, FmiDeclaredCausality, FmiInitial, FmiNumericAttribute, FmiStorageColumn,
    FmiStorageRun, FmiValueBacking, FmiVariability, FmiVariable, FmiVariableInput,
};
pub use native_deployment::{
    FmiCarryPair, FmiNativeDeploymentView, NativeCarryError, NativeDeploymentError,
    NativeTypedInventoryGap, check_native_typed_membership, reads_input_lanes,
};
pub use parameter_updates::initial_rows_read_settled_view;
pub use root_location::{
    RootBracket, RootLocationPlan, RootRefinementMethod, RootTieBreak, SlidingModes,
};
pub use scalar_events::{
    ScalarEventProfile, scalar_event_profile, scalar_event_profile_with_initial_seeds,
};
pub use static_assertions::accepted_step_assertions;

/// Configuration-Mode capability declared by the checked FMI component.
///
/// The ordinary Modelica-to-ME projection currently declares no structural
/// FMI parameter, so its constructor yields [`Self::Absent`]. The enabled
/// variants belong to the same aggregate for layered profiles that construct
/// such a variable; the runtime consumes this typed fact rather than inferring
/// capability from an ordinary tunable parameter.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FmiConfigurationCapability {
    Absent,
    FixedStructuralParameter,
    TunableStructuralParameter,
}

use crate::{
    ScalarSlot, SolveArtifacts, SolveModel, SolveProblem, SolveVariableDeclaration,
    SolveVariableStorageRole, SolveVariableStorageRun, SolveVariableValueKind,
};
use rumoca_core::Span;
use std::collections::BTreeSet;
use std::sync::Arc;

#[derive(Debug, Clone, PartialEq, thiserror::Error)]
pub enum FmiComponentError {
    #[error("Solve kernel is invalid: {0}")]
    InvalidSolve(String),
    #[error("FMI input `{name}` has invalid effective default: {message}")]
    InputDefault {
        name: String,
        message: &'static str,
        span: Span,
    },
    #[error("FMI declaration count {variables} does not match Solve storage count {storage}")]
    VariableCount { variables: usize, storage: usize },
    #[error("FMI variable `{name}` has {actual} scalars but its shape requires {expected}")]
    ScalarCount {
        name: String,
        actual: usize,
        expected: usize,
        span: Span,
    },
    #[error("FMI variable `{name}` has a non-finite `{attribute}` attribute")]
    NonFiniteAttribute {
        name: String,
        attribute: &'static str,
        span: Span,
    },
    #[error(
        "FMI state `{name}` scalar {scalar} nominal {declared} differs from Solve nominal {solver}"
    )]
    NominalMismatch {
        name: String,
        scalar: usize,
        declared: f64,
        solver: f64,
        span: Span,
    },
    #[error("FMI variable `{name}` has duplicate source identity")]
    DuplicateName { name: String, span: Span },
    #[error("FMI variable `{name}` does not match its Solve declaration or storage role")]
    StorageTypeMismatch { name: String, span: Span },
    #[error("FMI variable `{name}` is stored in a non-addressable Solve slot")]
    NonAddressableStorage { name: String, span: Span },
    #[error("FMI variable `{name}` records a declared causality its exported causality states")]
    RedundantDeclaredCausality { name: String, span: Span },
    #[error("FMI 3 value-reference space exceeds u32")]
    ValueReferenceOverflow,
    #[error("FMI state scalar count {actual} does not match Solve state count {expected}")]
    StateCount { actual: usize, expected: usize },
    #[error("source variable takes the `{name}` FMI local a delay-bearing kernel publishes")]
    ReservedMaxStepDurationName {
        name: &'static str,
        declaration: Span,
    },
    #[error("FMI event-indicator inventory is invalid: {message}")]
    EventIndicatorInventory { message: String, span: Option<Span> },
}

impl FmiComponentError {
    #[must_use]
    pub const fn span(&self) -> Option<Span> {
        match self {
            Self::ScalarCount { span, .. }
            | Self::InputDefault { span, .. }
            | Self::NonFiniteAttribute { span, .. }
            | Self::NominalMismatch { span, .. }
            | Self::DuplicateName { span, .. }
            | Self::StorageTypeMismatch { span, .. }
            | Self::NonAddressableStorage { span, .. }
            | Self::RedundantDeclaredCausality { span, .. } => Some(*span),
            Self::ReservedMaxStepDurationName { declaration, .. } => Some(*declaration),
            Self::EventIndicatorInventory { span, .. } => *span,
            Self::InvalidSolve(_)
            | Self::VariableCount { .. }
            | Self::ValueReferenceOverflow
            | Self::StateCount { .. } => None,
        }
    }
}

/// One source in the ordered FMI Model Exchange event-indicator vector.
///
/// This is compiler metadata, not a host-side filter: each entry identifies
/// the checked semantic owner whose scalar value occupies the corresponding
/// FMI position.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum FmiEventIndicatorSource {
    RootCondition { index: usize },
    DynamicTimeEvent { index: usize },
    DelayDiscontinuity { index: usize },
}

impl FmiEventIndicatorSource {
    #[must_use]
    pub const fn source_index(self) -> usize {
        match self {
            Self::RootCondition { index }
            | Self::DynamicTimeEvent { index }
            | Self::DelayDiscontinuity { index } => index,
        }
    }
}

#[derive(Debug)]
pub struct FmiEventIndicatorInventory {
    sources: Box<[FmiEventIndicatorSource]>,
    /// The positional reading of `sources` every executor uses: where each
    /// position reads its value, the side an exact zero takes, and the
    /// relation memory a crossing reseeds (SPEC_0044 ME-EVENT-005).
    plan: FmiIndicatorPlan,
}

impl FmiEventIndicatorInventory {
    pub fn derive(model: &SolveModel) -> Result<Self, FmiComponentError> {
        if static_assertions::validate(model).is_ok() {
            return Self::resolved(model, Vec::new());
        }
        let (search, static_y) = crate::RootSearchPlan::derive_with_static_targets(&model.problem);
        let scheduled = model
            .problem
            .events
            .scheduled_root_conditions
            .iter()
            .map(|root| root.root_index)
            .collect::<BTreeSet<_>>();
        // The searched roots are the Solve IR's own classification, the one
        // every executor evaluates during integration (ME-EVENT-005).
        let roots = &model.problem.events.root_conditions;
        let mut sources = Vec::new();
        for ordinal in search.searched() {
            let index = roots
                .output_indices()
                .get(ordinal)
                .copied()
                .ok_or_else(|| FmiComponentError::EventIndicatorInventory {
                    message: "a searched root has no checked output identity".to_string(),
                    span: roots.first_source_span(),
                })?;
            if !scheduled.contains(&index) {
                sources.push(FmiEventIndicatorSource::RootCondition { index });
            }
        }
        sources.extend(dependency_backed_indicator_sources(
            &model.problem.events.dynamic_time_event_rhs,
            &static_y,
            |index| Some(FmiEventIndicatorSource::DynamicTimeEvent { index }),
        )?);
        sources.extend(
            (0..model.problem.events.delays.delay_time_rhs.output_count())
                .map(|index| FmiEventIndicatorSource::DelayDiscontinuity { index }),
        );
        Self::resolved(model, sources)
    }

    /// Resolve `sources` against the model's root, delay, and deadline rows.
    fn resolved(
        model: &SolveModel,
        sources: Vec<FmiEventIndicatorSource>,
    ) -> Result<Self, FmiComponentError> {
        let events = &model.problem.events;
        let model_root_count = events.root_conditions.output_count();
        let plan = FmiIndicatorPlan::derive(
            &sources,
            IndicatorPlanInputs {
                root_value_count: model_root_count + events.delays.delay_time_rhs.output_count(),
                model_root_count,
                deadline_count: events.dynamic_time_event_rhs.output_count(),
                root_zero_domains: &events.root_zero_domains,
                root_relation_memory_targets: &events.root_relation_memory_targets,
            },
        )
        .map_err(|error| FmiComponentError::EventIndicatorInventory {
            message: error.to_string(),
            span: None,
        })?;
        Ok(Self {
            sources: sources.into_boxed_slice(),
            plan,
        })
    }

    /// The resolved positional reading of this inventory.
    #[must_use]
    pub const fn plan(&self) -> &FmiIndicatorPlan {
        &self.plan
    }

    #[must_use]
    pub fn sources(&self) -> &[FmiEventIndicatorSource] {
        &self.sources
    }

    #[must_use]
    pub const fn len(&self) -> usize {
        self.sources.len()
    }

    #[must_use]
    pub const fn is_empty(&self) -> bool {
        self.sources.is_empty()
    }
}

/// Select the rows of `block` that can change value during continuous
/// integration, in checked output order.
///
/// A dynamic-time deadline varies between events when it reads a solver-`Y`
/// coordinate the static causality does not fix. It is reported relative to
/// the evaluation time and the time schedule owns a state-independent
/// deadline exactly, so reading `time` alone does not make it an indicator.
fn dependency_backed_indicator_sources(
    block: &crate::ScalarProgramBlock,
    static_y: &crate::IndexIntervals,
    mut source: impl FnMut(usize) -> Option<FmiEventIndicatorSource>,
) -> Result<Vec<FmiEventIndicatorSource>, FmiComponentError> {
    let mut sources = Vec::new();
    let mut output_ordinal = 0usize;
    for (program_index, program) in block.programs().iter().enumerate() {
        let span = block.program_span(program_index);
        let dependencies =
            crate::StructuralPattern::derive_output_execution_y_dependency_ranges(program, span)
                .map_err(|error| FmiComponentError::EventIndicatorInventory {
                    message: error.to_string(),
                    span,
                })?;
        for dependencies in dependencies {
            let output_index = block
                .output_indices()
                .get(output_ordinal)
                .copied()
                .ok_or_else(|| FmiComponentError::EventIndicatorInventory {
                    message: "indicator output has no checked scalar identity".to_string(),
                    span,
                })?;
            if !dependencies.is_subset(static_y)
                && let Some(source) = source(output_index)
            {
                sources.push(source);
            }
            output_ordinal = output_ordinal.checked_add(1).ok_or_else(|| {
                FmiComponentError::EventIndicatorInventory {
                    message: "indicator output ordinal overflows".to_string(),
                    span,
                }
            })?;
        }
    }
    if output_ordinal != block.output_indices().len() {
        return Err(FmiComponentError::EventIndicatorInventory {
            message: "indicator programs and checked output identities disagree".to_string(),
            span: block.first_source_span(),
        });
    }
    sources.sort_by_key(|source| source.source_index());
    Ok(sources)
}

/// The checked FMI description of one component, with no kernel attached.
///
/// Every field is private and there is no public constructor, so the only way
/// to obtain this is from a [`FmiComponent`] that already proved the metadata
/// against its own kernel.
///
/// Deliberately not `Serialize`: a render context holds the proved type-state
/// of [`FmiCodegenView::try_event_free`], never this inventory itself.
#[derive(Debug)]
pub struct FmiMetadata {
    articulated_reductions: Vec<FmiArticulatedReduction>,
    variables: Vec<FmiVariable>,
    empty_declarations: Vec<(usize, FmiVariableInput)>,
    publication_defaults_complete: bool,
    state_variable_indices: Vec<usize>,
    derivative_value_reference_base_fmi3: u32,
}

impl FmiMetadata {
    /// Constructor-only local source correspondences. These are not exported
    /// annotations or a complete mechanical/numerical profile admission.
    pub fn articulated_reductions(&self) -> &[FmiArticulatedReduction] {
        &self.articulated_reductions
    }
    /// The one ordered value-reference inventory both FMI versions project.
    ///
    /// One entry per addressable checked Solve storage run in storage order,
    /// followed by the derived maximum-step-duration local when the kernel is
    /// delay-bearing. Zero-scalar declarations are checked against their runs
    /// but own no value reference. Entry `index` holds value reference
    /// `index + 1`.
    #[must_use]
    pub fn variables(&self) -> &[FmiVariable] {
        &self.variables
    }

    /// The storage-backed entries of [`Self::variables`], borrowed in the same
    /// order.
    ///
    /// This is a filter over the one inventory, not a second collection: a
    /// reader that needs a storage run per entry uses it without losing the
    /// inventory's value-reference order.
    pub fn storage_variables(&self) -> impl Iterator<Item = &FmiVariable> {
        self.variables
            .iter()
            .filter(|variable| variable.storage().is_some())
    }

    /// Replay includes every checked source declaration in Solve storage order.
    pub(crate) fn declaration_inputs(&self) -> impl Iterator<Item = FmiVariableInput> + '_ {
        let mut empty = self.empty_declarations.iter().peekable();
        let mut published = self
            .storage_variables()
            .filter_map(FmiVariable::source_input);
        (0..).map_while(move |index| {
            if let Some((_, input)) = empty.next_if(|(position, _)| *position == index) {
                return Some(input.clone());
            }
            published.next()
        })
    }

    /// The delay-bearing kernel's maximum-step-duration local, if it has one.
    ///
    /// The entry is an ordinary member of [`Self::variables`]; this borrows it
    /// so a reader need not rediscover which value reference it took.
    #[must_use]
    pub fn max_step_duration(&self) -> Option<&FmiVariable> {
        self.variables
            .iter()
            .find(|variable| matches!(variable.backing(), FmiValueBacking::MaxStepDuration))
    }

    #[must_use]
    pub fn state_variable_indices(&self) -> &[usize] {
        &self.state_variable_indices
    }

    /// Each published state declaration has one derivative reference. Its
    /// scalars occupy the same interval in the derivative and state vectors.
    #[must_use]
    pub fn derivative_storage_fmi3(&self, reference: u32) -> Option<FmiStorageRun> {
        let ordinal = reference.checked_sub(self.derivative_value_reference_base_fmi3())?;
        let index = *self.state_variable_indices.get(ordinal as usize)?;
        self.variables[index].storage()
    }

    /// The enumeration types the inventory's variables declare, each once, in
    /// the order the inventory first uses them: the type definitions of the
    /// model description.
    #[must_use]
    pub fn enumerations(&self) -> Vec<&rumoca_core::EnumerationDeclaration> {
        let mut declared: Vec<&rumoca_core::EnumerationDeclaration> = Vec::new();
        for declaration in self.variables.iter().filter_map(FmiVariable::enumeration) {
            if !declared.contains(&declaration) {
                declared.push(declaration);
            }
        }
        declared
    }

    #[must_use]
    pub const fn derivative_value_reference_base_fmi3(&self) -> u32 {
        self.derivative_value_reference_base_fmi3
    }
}

/// Prove the FMI declaration's nominal and the executable coordinate's
/// nominal describe the same state, once at component construction. Starts
/// do not enter this relation (they can be larger than the nominal).
fn check_state_nominals(
    model: &SolveModel,
    metadata: &FmiMetadata,
) -> Result<(), FmiComponentError> {
    for &index in metadata.state_variable_indices() {
        let state = &metadata.variables()[index];
        let storage = state.storage().expect("checked state storage");
        for scalar in 0..storage.scalar_count() {
            let declared = state
                .nominal()
                .and_then(|source| source.value(scalar))
                .unwrap_or(1.0);
            let solver = model.solver_variable_nominal(storage.base() + scalar);
            if declared != solver {
                return Err(FmiComponentError::NominalMismatch {
                    name: state.name().to_owned(),
                    scalar,
                    declared,
                    solver,
                    span: state.declaration().unwrap_or(Span::DUMMY),
                });
            }
        }
    }
    Ok(())
}

/// Semantic accepted-step work shared by the component and its C profile.
fn needs_completed_integrator_step(problem: &SolveProblem) -> bool {
    crate::solve_event_class(problem).is_some()
}

/// One checked FMI component: the metadata above bound to the exact executable
/// kernel it describes.
///
/// Deliberately not `Clone`. A second owner of the aggregate would be a second
/// place the FMI inventory could drift from its kernel; consumers borrow the
/// views below, and codegen consumes the whole thing into [`FmiCodegenView`].
#[derive(Debug)]
pub struct FmiComponent {
    metadata: Arc<FmiMetadata>,
    event_indicators: FmiEventIndicatorInventory,
    root_location: RootLocationPlan,
    co_simulation: CoSimulationStepPlan,
    model: Arc<SolveModel>,
    /// The fmi-ls-dae DAE mode lowered from the same prepared DAE, or why
    /// there is none.
    dae_mode: Arc<FmiDaeModeOutcome>,
}

impl FmiComponent {
    /// Bind one checked kernel to the FMI inventory that describes it.
    ///
    /// `inputs` is one entry per Solve storage run, and holds only facts the
    /// Modelica declaration owns. The maximum-step-duration local of
    /// SPEC_0044 §8 is not among them: this constructor derives it, exactly
    /// when the checked kernel is delay-bearing.
    pub fn construct(
        model: SolveModel,
        inputs: Vec<FmiVariableInput>,
    ) -> Result<Self, FmiComponentError> {
        let checked = crate::ValidatedSolveModel::new(model)
            .map_err(|error| FmiComponentError::InvalidSolve(error.to_string()))?;
        Self::construct_validated(checked, inputs)
    }

    /// Bind FMI declarations to the exact model consumed by Solve validation.
    pub fn construct_validated(
        checked: crate::ValidatedSolveModel,
        inputs: Vec<FmiVariableInput>,
    ) -> Result<Self, FmiComponentError> {
        let mut model = checked.into_model();
        let mut metadata = checked_metadata(&model.problem, inputs)?;
        check_state_nominals(&model, &metadata)?;
        metadata.publication_defaults_complete =
            input_defaults::check_model_defaults(&model, &metadata)?;
        metadata.articulated_reductions = articulated_bindings::derive(&model, &metadata);
        let event_indicators = FmiEventIndicatorInventory::derive(&model)?;
        crate::refresh::issue_model_native_assignment_schedule(&mut model);
        Ok(Self {
            metadata: Arc::new(metadata),
            event_indicators,
            root_location: RootLocationPlan::STANDARD,
            co_simulation: CoSimulationStepPlan::STANDARD,
            model: Arc::new(model),
            dae_mode: Arc::new(Err(FmiDaeModeError::new(
                "the DAE mode was not requested when the component was lowered",
            ))),
        })
    }

    /// Attach the DAE mode that the lowering of this component's prepared
    /// DAE issued, or the reason it could not.
    #[must_use]
    pub fn with_dae_mode(mut self, dae_mode: FmiDaeModeOutcome) -> Self {
        let projected = self
            .problem()
            .initialization
            .projection_unknowns()
            .iter()
            .filter_map(|slot| match slot {
                crate::ScalarSlot::Y { index, .. } => Some(*index),
                _ => None,
            })
            .collect();
        let layout = &self.problem().layout;
        let host = dae_mode::FmiDaeModeHost {
            variables: &self.metadata.variables,
            projected: &projected,
            layout: (layout.y_scalars(), layout.p_scalars()),
        };
        let resolved = dae_mode.and_then(|mode| mode.resolve(&host));
        self.dae_mode = Arc::new(resolved);
        self
    }

    /// The fmi-ls-dae DAE mode, or why the component has none.
    pub fn dae_mode(&self) -> Result<&FmiDaeMode, &FmiDaeModeError> {
        self.dae_mode.as_ref().as_ref()
    }

    #[must_use]
    pub fn metadata(&self) -> &FmiMetadata {
        &self.metadata
    }

    #[must_use]
    pub const fn event_indicators(&self) -> &FmiEventIndicatorInventory {
        &self.event_indicators
    }

    /// The root-location rules every executor of this component reads
    /// (SPEC_0044 ME-EVENT-004).
    #[must_use]
    pub const fn root_location(&self) -> &RootLocationPlan {
        &self.root_location
    }

    #[must_use]
    pub const fn co_simulation(&self) -> &CoSimulationStepPlan {
        &self.co_simulation
    }

    #[must_use]
    pub fn variables(&self) -> &[FmiVariable] {
        self.metadata.variables()
    }

    pub fn storage_variables(&self) -> impl Iterator<Item = &FmiVariable> {
        self.metadata.storage_variables()
    }

    #[must_use]
    pub fn max_step_duration(&self) -> Option<&FmiVariable> {
        self.metadata.max_step_duration()
    }

    #[must_use]
    pub fn state_variable_indices(&self) -> &[usize] {
        self.metadata.state_variable_indices()
    }

    #[must_use]
    pub fn derivative_value_reference_base_fmi3(&self) -> u32 {
        self.metadata.derivative_value_reference_base_fmi3()
    }

    /// Whether this component declares `needsCompletedIntegratorStep="true"`.
    ///
    /// SPEC_0044 §8 requires it of an event-bearing component, whose private
    /// indicator-domain cache advances only at a completed step, and of a
    /// delay-bearing component, whose accepted history commits only there. Both
    /// are semantic event classes, so the one
    /// [`crate::solve_event_class`] fact decides it.
    ///
    /// This is derived on demand from the kernel this component owns rather
    /// than stored: a second copy of the fact is a second thing that can drift
    /// from the kernel. It is a construction-owned capability fact only; the
    /// callback's runtime behaviour belongs to the linked component and is not
    /// implemented here.
    #[must_use]
    pub fn needs_completed_integrator_step(&self) -> bool {
        needs_completed_integrator_step(self.problem())
    }

    #[must_use]
    pub fn problem(&self) -> &SolveProblem {
        &self.model.problem
    }

    #[must_use]
    pub fn artifacts(&self) -> &SolveArtifacts {
        &self.model.artifacts
    }

    /// Borrow the executable root through the component that proved its FMI
    /// inventory.
    ///
    /// Runtime linking accepts this correlated view rather than an unrelated
    /// `SolveModel`, so metadata and execution cannot be paired after
    /// construction. The view is borrowed and has no public constructor or
    /// owned-root escape.
    #[must_use]
    pub fn runtime_view(&self) -> FmiRuntimeView<'_> {
        FmiRuntimeView {
            model: &self.model,
            metadata: &self.metadata,
            event_indicators: &self.event_indicators,
            root_location: &self.root_location,
        }
    }

    /// Consume this component into the correlated codegen view.
    ///
    /// This is the only producer of [`FmiCodegenView`], so a renderer cannot
    /// assemble one from metadata and an unrelated kernel.
    #[must_use]
    pub fn into_codegen_view(self) -> FmiCodegenView {
        FmiCodegenView {
            metadata: self.metadata,
            event_indicators: self.event_indicators,
            root_location: self.root_location,
            co_simulation: self.co_simulation,
            model: self.model,
            dae_mode: self.dae_mode,
        }
    }
}

/// Borrowed executable view minted only by [`FmiComponent::runtime_view`] or
/// [`FmiDeploymentView::runtime_view`].
///
/// This is the runtime counterpart of [`FmiCodegenView`]: it keeps the
/// correlation proof but does not consume the component. Deliberately not
/// `Clone` or `Copy`; a host lends it directly into one component instance.
#[derive(Debug)]
pub struct FmiRuntimeView<'component> {
    model: &'component Arc<SolveModel>,
    metadata: &'component Arc<FmiMetadata>,
    event_indicators: &'component FmiEventIndicatorInventory,
    root_location: &'component RootLocationPlan,
}

impl<'component> FmiRuntimeView<'component> {
    /// Retain the exact immutable root for checked assertion compilation.
    /// The opaque handle cannot recover an Arc or an owned bare model.
    #[must_use]
    pub fn retain_assertion_root(&self) -> crate::RetainedAssertionRoot {
        crate::RetainedAssertionRoot::from_fmi_root(self.model.clone(), self.metadata.clone())
    }

    #[must_use]
    pub const fn configuration_capability(&self) -> FmiConfigurationCapability {
        // The sole current constructor has no structural FMI variable. This
        // is an explicit absent capability, not a name-based inference from
        // ordinary Modelica parameters.
        FmiConfigurationCapability::Absent
    }

    /// The checked executable root borrowed from the correlated component.
    /// No owned `SolveModel` can be recovered through this view.
    #[must_use]
    pub fn model(self) -> &'component SolveModel {
        self.model
    }

    #[must_use]
    pub fn event_indicators(&self) -> &'component FmiEventIndicatorInventory {
        self.event_indicators
    }

    /// The component's root-location rules (SPEC_0044 ME-EVENT-004).
    #[must_use]
    pub fn root_location(&self) -> &'component RootLocationPlan {
        self.root_location
    }

    /// The checked maximum-step-duration entry, when the component is
    /// delay-bearing.
    ///
    /// Runtime linking borrows this typed inventory entry once; it never
    /// rediscovers the annotation by name or inspects Solve operations.
    #[must_use]
    pub fn max_step_duration(&self) -> Option<&'component FmiVariable> {
        self.metadata.max_step_duration()
    }

    #[must_use]
    pub fn into_parts(
        self,
    ) -> (
        &'component SolveModel,
        &'component FmiMetadata,
        &'component FmiEventIndicatorInventory,
    ) {
        (self.model, self.metadata, self.event_indicators)
    }
}

/// The correlated view codegen consumes: the same metadata and the same kernel
/// handle, with no constructor of its own.
///
/// The retained `Arc` is what lets the lazy render objects be `'static` without
/// copying the program graph, and it is also where rendering reads
/// [`SolveArtifacts`] from, so no second artifacts argument can disagree with
/// the kernel the metadata was checked against.
///
/// This is the unrestricted correlated view: it can describe a component whose
/// kernel or inventory a storage-backed template has no rendering for, which is
/// why the current renderers take [`FmiEventFreeCodegenView`] instead. An
/// event-capable renderer admitted by ME-EVENT-002 consumes this one directly.
///
/// Deliberately not `Serialize`, for the same reason as [`FmiMetadata`].
#[derive(Debug)]
pub struct FmiCodegenView {
    metadata: Arc<FmiMetadata>,
    event_indicators: FmiEventIndicatorInventory,
    root_location: RootLocationPlan,
    co_simulation: CoSimulationStepPlan,
    model: Arc<SolveModel>,
    dae_mode: Arc<FmiDaeModeOutcome>,
}

impl FmiCodegenView {
    #[must_use]
    pub const fn event_indicators(&self) -> &FmiEventIndicatorInventory {
        &self.event_indicators
    }

    #[must_use]
    pub fn problem(&self) -> &SolveProblem {
        &self.model.problem
    }

    #[must_use]
    pub fn artifacts(&self) -> &SolveArtifacts {
        &self.model.artifacts
    }
}

fn checked_metadata(
    solve: &SolveProblem,
    inputs: Vec<FmiVariableInput>,
) -> Result<FmiMetadata, FmiComponentError> {
    let runs = &solve.solve_layout.variable_storage_runs;
    let declarations = &solve.solve_layout.variable_declarations;
    if inputs.len() != runs.len() || inputs.len() != declarations.len() {
        return Err(FmiComponentError::VariableCount {
            variables: inputs.len(),
            storage: runs.len(),
        });
    }
    let delay_bearing = !solve.events.delays.delay_time_rhs.is_empty();

    let mut inventory = checked_storage_inventory(inputs, runs, declarations, delay_bearing)?;
    parameter_updates::classify_metadata(solve, &mut inventory.variables);
    if inventory.state_scalar_count != solve.solve_layout.state_scalar_count {
        return Err(FmiComponentError::StateCount {
            actual: inventory.state_scalar_count,
            expected: solve.solve_layout.state_scalar_count,
        });
    }
    if delay_bearing {
        let value_reference = value_reference_fmi3(inventory.variables.len())?;
        inventory
            .variables
            .push(max_step_duration::derived_local(value_reference));
    }

    let derivative_value_reference_base_fmi3 = value_reference_fmi3(inventory.variables.len())?;
    Ok(FmiMetadata {
        articulated_reductions: Vec::new(),
        publication_defaults_complete: false,
        variables: inventory.variables,
        empty_declarations: inventory.empty_declarations,
        state_variable_indices: inventory.state_variable_indices,
        derivative_value_reference_base_fmi3,
    })
}

/// The storage-backed prefix of the inventory, with the state facts proved
/// while it is built.
struct StorageInventory {
    variables: Vec<FmiVariable>,
    empty_declarations: Vec<(usize, FmiVariableInput)>,
    state_variable_indices: Vec<usize>,
    state_scalar_count: usize,
}

fn checked_storage_inventory(
    inputs: Vec<FmiVariableInput>,
    runs: &[SolveVariableStorageRun],
    declarations: &[SolveVariableDeclaration],
    delay_bearing: bool,
) -> Result<StorageInventory, FmiComponentError> {
    let mut names = BTreeSet::new();
    let mut inventory = StorageInventory {
        variables: Vec::with_capacity(inputs.len()),
        empty_declarations: Vec::new(),
        state_variable_indices: Vec::new(),
        state_scalar_count: 0,
    };
    for (index, (input, run)) in inputs.into_iter().zip(runs).enumerate() {
        max_step_duration::reject_reserved_name(&input, delay_bearing)?;
        if !names.insert(input.name.clone()) {
            return Err(FmiComponentError::DuplicateName {
                name: input.name,
                span: input.declaration,
            });
        }
        let variable = checked_variable(
            input,
            index,
            *run,
            declarations[index],
            value_reference_fmi3(inventory.variables.len())?,
        )?;
        if run.scalar_count == 0 {
            // `checked_variable` admitted the declaration only with the run's role.
            inventory
                .empty_declarations
                .push((index, variable.storage_source_input(run.role)));
            continue;
        }
        if variable.role() == Some(SolveVariableStorageRole::State) {
            inventory
                .state_variable_indices
                .push(inventory.variables.len());
            inventory.state_scalar_count = inventory
                .state_scalar_count
                .checked_add(run.scalar_count)
                .ok_or(FmiComponentError::ValueReferenceOverflow)?;
        }
        inventory.variables.push(variable);
    }
    Ok(inventory)
}

/// Value reference zero is `time`, so the inventory's `index`-th declaration
/// takes the next number.
fn value_reference_fmi3(index: usize) -> Result<u32, FmiComponentError> {
    u32::try_from(index)
        .ok()
        .and_then(|value| value.checked_add(1))
        .ok_or(FmiComponentError::ValueReferenceOverflow)
}

/// Text starts exist only for String storage and cover every scalar.
fn checked_text_start(
    input: &mut FmiVariableInput,
    scalar_count: usize,
) -> Result<Option<Vec<String>>, FmiComponentError> {
    match input.text_start.take() {
        Some(_) if input.value_kind != SolveVariableValueKind::String => {
            Err(FmiComponentError::StorageTypeMismatch {
                name: input.name.clone(),
                span: input.declaration,
            })
        }
        Some(values) if values.len() != scalar_count => Err(FmiComponentError::ScalarCount {
            name: input.name.clone(),
            actual: values.len(),
            expected: scalar_count,
            span: input.declaration,
        }),
        text_start => Ok(text_start),
    }
}

fn checked_variable(
    mut input: FmiVariableInput,
    index: usize,
    run: SolveVariableStorageRun,
    declaration: SolveVariableDeclaration,
    value_reference_fmi3: u32,
) -> Result<FmiVariable, FmiComponentError> {
    let effective_input_default = input
        .effective_input_default
        .clone()
        .map(|default| FmiInputInstantiationDefault::construct(default, index, &input))
        .transpose()?;
    let scalar_count = checked_scalar_count(&input)?;
    if scalar_count != run.scalar_count
        || input.role != run.role
        || input.value_kind != run.value_kind
        || input.role != declaration.role()
        || input.value_kind != declaration.value_kind()
    {
        return Err(FmiComponentError::StorageTypeMismatch {
            name: input.name,
            span: input.declaration,
        });
    }
    if input
        .declared_causality
        .is_some_and(|declared| declared.exported() == input.causality)
    {
        return Err(FmiComponentError::RedundantDeclaredCausality {
            name: input.name,
            span: input.declaration,
        });
    }
    let (column, base) = match run.base {
        ScalarSlot::Y { index, .. } => (FmiStorageColumn::Y, index),
        ScalarSlot::P { index, .. } => (FmiStorageColumn::P, index),
        ScalarSlot::Time | ScalarSlot::Constant(_) => {
            return Err(FmiComponentError::NonAddressableStorage {
                name: input.name,
                span: input.declaration,
            });
        }
    };
    let text_start = checked_text_start(&mut input, scalar_count)?;
    // An enumeration declaration is exactly what an `Enumeration` entry needs
    // to name its literals, and no other kind has one.
    if input.enumeration.is_some() != (input.value_kind == SolveVariableValueKind::Enumeration) {
        return Err(FmiComponentError::StorageTypeMismatch {
            name: input.name,
            span: input.declaration,
        });
    }
    let initial = metadata::initial_for_storage(input.role, input.causality, input.variability);
    if input.start.value_kind() != input.value_kind {
        return Err(FmiComponentError::StorageTypeMismatch {
            name: input.name,
            span: input.declaration,
        });
    }
    let declaration_start = input.start;
    let start_allowed = initial != Some(FmiInitial::Calculated)
        && input.causality != FmiCausality::Independent
        && (effective_input_default.is_some() || !declaration_start.is_missing());
    Ok(FmiVariable {
        name: input.name,
        value_kind: input.value_kind,
        dimensions: input.dimensions,
        backing: FmiValueBacking::SolveStorage {
            role: input.role,
            storage: FmiStorageRun {
                column,
                base,
                scalar_count,
            },
        },
        start_allowed,
        declaration_start,
        effective_input_default,
        minimum: input.minimum,
        maximum: input.maximum,
        nominal: input.nominal,
        text_start,
        enumeration: input.enumeration,
        unit: input.unit,
        description: input.description,
        causality: input.causality,
        declared_causality: input.declared_causality,
        variability: input.variability,
        initial,
        tunable: input.tunable,
        evaluable: input.evaluable,
        declaration: Some(input.declaration),
        value_reference_fmi3,
    })
}

fn checked_scalar_count(input: &FmiVariableInput) -> Result<usize, FmiComponentError> {
    let expected = input
        .dimensions
        .iter()
        .try_fold(1usize, |count, extent| count.checked_mul(*extent as usize))
        .ok_or(FmiComponentError::ValueReferenceOverflow)?;
    let counts = [
        input.start.len(),
        input
            .minimum
            .as_ref()
            .map_or(expected, crate::SolveInitialValues::len),
        input
            .maximum
            .as_ref()
            .map_or(expected, crate::SolveInitialValues::len),
        input
            .nominal
            .as_ref()
            .map_or(expected, crate::SolveInitialValues::len),
    ];
    if let Some(actual) = counts.into_iter().find(|actual| *actual != expected) {
        return Err(FmiComponentError::ScalarCount {
            name: input.name.clone(),
            actual,
            expected,
            span: input.declaration,
        });
    }
    if input.start.require_finite().is_err() {
        return Err(FmiComponentError::NonFiniteAttribute {
            name: input.name.clone(),
            attribute: "start",
            span: input.declaration,
        });
    }
    for (attribute, values) in [
        ("minimum", input.minimum.as_ref()),
        ("maximum", input.maximum.as_ref()),
        ("nominal", input.nominal.as_ref()),
    ] {
        if values.is_some_and(|values| values.require_finite().is_err()) {
            return Err(FmiComponentError::NonFiniteAttribute {
                name: input.name.clone(),
                attribute,
                span: input.declaration,
            });
        }
    }
    Ok(expected)
}
