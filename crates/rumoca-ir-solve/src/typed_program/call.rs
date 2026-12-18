mod articulated;
mod assertion_flow;
mod static_assertions;
pub use articulated::ArticulatedJointReduction;
mod boolean_link;
mod bound_body;
pub(super) mod dependency;
pub(in crate::typed_program) mod execution_reads;
mod lane_printable;
mod quaternion;
mod recursion;
pub use quaternion::BodyQuaternionKinematics;
mod scalar_boundary;
mod sites;
mod view;
mod wire_scope;

pub use assertion_flow::{
    AssertionRegionKind, AssertionRegionStep, AssertionSource, CheckedAssertionFlow,
};
mod observation_records;
mod trial_fault;
pub(super) use bound_body::BindingKey;
pub use bound_body::{BoundSolvePureCallBody, SolveCallValueRole};
pub use scalar_boundary::{
    SolveScalarBoundary, SolveScalarBoundaryError, SolveScalarCrossing, SolveScalarInput,
    SolveScalarOutput,
};
pub use trial_fault::{SolveTrialFaultClear, SolveTrialFaultCode};
pub use wire_scope::{ScopedSolvePureCallTable, SolvePureCallWireError, SolvePureCallWireScope};

use rumoca_core::Span;
use serde::{Deserialize, Deserializer, Serialize};
use std::collections::HashMap;
use std::num::NonZeroU64;
use std::sync::Arc;

use dependency::SolveCallDependency;
use dependency::affinity::{self, Affinity};
use dependency::value_projection::{self, ValueProjections};
use execution_reads::ExecutionReads;
pub(super) use recursion::visit_calls;
pub use recursion::{
    SolveRecursionProfile, SolveRecursiveGroup, SolveRecursiveMember, SpecializedFrames,
};
pub use sites::SolveCallSiteCount;
pub(super) use view::SolvePureCallTableView;

pub(in crate::typed_program) fn assertion_message_outputs(
    outputs: &[SolvePureCallOutput],
    predicate: usize,
) -> Vec<usize> {
    outputs
        .iter()
        .enumerate()
        .filter(|(index, output)| output.message_predicate_output(*index) == Some(predicate))
        .map(|(index, _)| index)
        .collect()
}

/// Complete runtime input coordinate of its issuing pure-call owner.
///
/// Pure-call construction admits only input/output/method-local slots and the
/// closed typed-operation vocabulary. Region construction enforces the same
/// slot restriction; calls name earlier checked owners or members of the
/// owner's own recursive group. Thus every result, assertion predicate,
/// recursion-depth failure, and numerical failure is determined by these
/// input cells at the owner's fixed arithmetic and recursion profiles. No ambient runtime state is
/// readable. Directional owners include all tangent cells in their coordinate.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SolvePureCallInputCoordinate {
    input_cells: u64,
    output_cells: u64,
}

impl SolvePureCallInputCoordinate {
    fn construct(
        inputs: &[SolveValueType],
        outputs: &[SolvePureCallOutput],
        provenance: Span,
    ) -> Result<Self, SolveProgramConstructionError> {
        let input_cells = inputs
            .iter()
            .try_fold(0u64, |count, value| {
                count.checked_add(u64::from(value.scalar_count()))
            })
            .ok_or(SolveProgramConstructionError::IdentityOverflow { provenance })?;
        let output_cells = outputs
            .iter()
            .try_fold(0u64, |count, output| {
                count.checked_add(u64::from(output.value_type().scalar_count()))
            })
            .ok_or(SolveProgramConstructionError::IdentityOverflow { provenance })?;
        Ok(Self {
            input_cells,
            output_cells,
        })
    }

    #[must_use]
    pub const fn input_cells(self) -> u64 {
        self.input_cells
    }

    #[must_use]
    pub const fn output_cells(self) -> u64 {
        self.output_cells
    }
}

use super::program::wire::{TypedProgramWire, replay_owner_program};
use super::program::{
    ProgramAssignedState, ProgramSlot, SolveOperation, SolveProgramConstructionError,
    SolveSlotAccess, SolveStorageClass, TypedProgram, TypedProgramBuilder,
};
use super::types::{SolveArithmeticProfile, SolveScalarType, SolveValueType};

fn shared_slice_eq<T: Eq>(left: &Arc<[T]>, right: &Arc<[T]>) -> bool {
    // Eq is reflexive; PartialEq alone would not justify shared-storage equality.
    Arc::ptr_eq(left, right) || left == right
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct SolvePureCallOwnerId(u32);

impl SolvePureCallOwnerId {
    /// The owner a block lifecycle method evaluates under (#483). A method
    /// is not a pure-call owner, and no table issues this index: a table's
    /// owner count stays below `u32::MAX`.
    pub const LIFECYCLE_METHOD: Self = Self(u32::MAX);

    pub(super) const fn from_index(index: u32) -> Self {
        Self(index)
    }

    #[must_use]
    pub const fn index(self) -> u32 {
        self.0
    }
}

/// Compiler-issued identity of one exact DAE call occurrence and semantic
/// context. It is opaque to Solve consumers: equality is meaningful, its
/// numeric representation is not.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct SolvePureCallIdentity(NonZeroU64);

impl SolvePureCallIdentity {
    #[must_use]
    pub const fn issued(value: NonZeroU64) -> Self {
        Self(value)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum SolvePureCallOutputKind {
    Result,
    AssertionPredicate,
    /// One scalar a call-scoped assertion message converts to text, evaluated
    /// in the frame of the function that declares the assertion.
    AssertionMessageValue,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct SolvePureCallOutput {
    value_type: SolveValueType,
    role: SolvePureCallOutputRole,
}

/// Source assertion severity, owned by its issued predicate output.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum SolveAssertionLevel {
    Error,
    Warning,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
enum SolvePureCallOutputRole {
    Result,
    AssertionPredicate { level: SolveAssertionLevel },
    AssertionMessageValue { predicate_distance: usize },
}

impl SolvePureCallOutput {
    #[must_use]
    pub fn result(value_type: SolveValueType) -> Self {
        Self {
            value_type,
            role: SolvePureCallOutputRole::Result,
        }
    }

    #[must_use]
    pub fn assertion_predicate() -> Self {
        Self::assertion_predicate_at_level(SolveAssertionLevel::Error)
    }

    #[must_use]
    pub fn assertion_predicate_at_level(level: SolveAssertionLevel) -> Self {
        Self {
            value_type: SolveValueType::scalar(SolveScalarType::Boolean),
            role: SolvePureCallOutputRole::AssertionPredicate { level },
        }
    }

    /// A converted assertion-message scalar of `value_type`.
    #[must_use]
    pub fn assertion_message_value(value_type: SolveValueType, predicate_distance: usize) -> Self {
        Self {
            value_type,
            role: SolvePureCallOutputRole::AssertionMessageValue { predicate_distance },
        }
    }

    /// Whether the directional form of the owner pairs this output with a
    /// tangent output: every Real result and Real message value does, a
    /// Boolean predicate never does.
    #[must_use]
    pub fn carries_tangent(&self) -> bool {
        self.kind() != SolvePureCallOutputKind::AssertionPredicate
            && matches!(self.value_type.element_type(), SolveScalarType::Real { .. })
    }

    #[must_use]
    pub const fn value_type(&self) -> &SolveValueType {
        &self.value_type
    }

    #[must_use]
    pub const fn kind(&self) -> SolvePureCallOutputKind {
        match self.role {
            SolvePureCallOutputRole::Result => SolvePureCallOutputKind::Result,
            SolvePureCallOutputRole::AssertionPredicate { .. } => {
                SolvePureCallOutputKind::AssertionPredicate
            }
            SolvePureCallOutputRole::AssertionMessageValue { .. } => {
                SolvePureCallOutputKind::AssertionMessageValue
            }
        }
    }

    #[must_use]
    pub const fn assertion_level(&self) -> Option<SolveAssertionLevel> {
        match self.role {
            SolvePureCallOutputRole::AssertionPredicate { level } => Some(level),
            _ => None,
        }
    }

    /// Earlier predicate output whose violated message consumes this scalar.
    #[must_use]
    pub fn message_predicate_output(&self, output: usize) -> Option<usize> {
        match self.role {
            SolvePureCallOutputRole::AssertionMessageValue { predicate_distance } => {
                (predicate_distance != 0)
                    .then(|| output.checked_sub(predicate_distance))
                    .flatten()
            }
            _ => None,
        }
    }
}

pub(in crate::typed_program) fn directional_output_locations(
    outputs: &[SolvePureCallOutput],
) -> impl Iterator<Item = usize> + '_ {
    outputs.iter().scan(0, |next, output| {
        let location = *next;
        *next += 1 + usize::from(output.carries_tangent());
        Some(location)
    })
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct SolvePureCallInterface<'owner> {
    pub(super) id: SolvePureCallOwnerId,
    pub(super) inputs: &'owner [SolveValueType],
    pub(super) outputs: &'owner [SolvePureCallOutput],
    /// Assigned states the owner receives and returns (#686): the flag that
    /// says whether a record result's field was written, carried across the
    /// call. Empty for every owner that carries none.
    pub(super) state_inputs: &'owner [SolveValueType],
    pub(super) state_outputs: &'owner [SolveValueType],
    pub(super) runtime_tensor_inputs: &'owner [super::SolveRuntimeTensorType],
    pub(super) runtime_tensor_results: &'owner [super::SolveRuntimeTensorType],
    pub(super) dependencies: &'owner [Box<[SolveCallDependency]>],
    pub(super) execution_reads: &'owner ExecutionReads,
    pub(super) projections: Option<&'owner ValueProjections>,
    pub(super) affinity: Option<&'owner Affinity>,
    pub(super) assertion_flow: Option<&'owner CheckedAssertionFlow>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SolvePureCallDirectionalOwner {
    input_coordinate: SolvePureCallInputCoordinate,
    dependencies: Arc<[Box<[SolveCallDependency]>]>,
    execution_reads: Arc<ExecutionReads>,
    projections: Option<Arc<ValueProjections>>,
    affinity: Option<Arc<Affinity>>,
    inputs: Arc<[SolveValueType]>,
    outputs: Arc<[SolvePureCallOutput]>,
    body: Arc<TypedProgram>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct SolvePureCallOwner {
    /// Proofs compare calls within one issued owner. Clones share this
    /// witness and wire replay issues a fresh one.
    #[serde(skip)]
    proof_issuer: Arc<()>,
    #[serde(skip)]
    articulated: Option<ArticulatedJointReduction>,
    #[serde(skip)]
    quaternion: Option<BodyQuaternionKinematics>,
    #[serde(skip)]
    input_coordinate: SolvePureCallInputCoordinate,
    #[serde(skip)]
    assertion_flow: Option<CheckedAssertionFlow>,
    #[serde(skip)]
    dependencies: Arc<[Box<[SolveCallDependency]>]>,
    #[serde(skip)]
    execution_reads: Arc<ExecutionReads>,
    #[serde(skip)]
    projections: Option<Arc<ValueProjections>>,
    #[serde(skip)]
    affinity: Option<Arc<Affinity>>,
    id: SolvePureCallOwnerId,
    identity: SolvePureCallIdentity,
    inputs: Arc<[SolveValueType]>,
    outputs: Arc<[SolvePureCallOutput]>,
    body: Arc<TypedProgram>,
    #[serde(skip)]
    directional: Option<SolvePureCallDirectionalOwner>,
    provenance: Span,
}

/// Checked compact interface for directional evaluation of one issued owner.
///
/// Real aggregate inputs/results are represented by adjacent primal and
/// tangent typed values. Integer and Boolean values remain primal-only.
#[derive(Debug, Clone, Eq)]
pub struct SolvePureCallDirectionalSite {
    proof_issuer: Arc<()>,
    dependencies: Arc<[Box<[SolveCallDependency]>]>,
    execution_reads: Arc<ExecutionReads>,
    projections: Option<Arc<ValueProjections>>,
    affinity: Option<Arc<Affinity>>,
    owner: SolvePureCallOwnerId,
    inputs: Arc<[SolveValueType]>,
    outputs: Arc<[SolvePureCallOutput]>,
}

/// Checked compact interface carried by one scalar-program invocation of an
/// issued model-level pure-call owner.
///
/// The interface contains no body and no scalar-coordinate catalog. One input
/// range is supplied per typed input leaf; each range width is derived from
/// its value type. Wire replay of the enclosing model additionally proves that
/// this interface exactly matches `owner` in its sole pure-call table.
/// Issued sites share immutable interface storage with that owner. Equality
/// remains value-based for independently reconstructed sites.
///
/// On the wire a site is only its owner id; the interface lives once in the
/// owner table and is resolved against it when the site is read.
#[derive(Debug, Clone, Eq)]
pub struct SolvePureCallSite {
    proof_issuer: Arc<()>,
    quaternion: Option<BodyQuaternionKinematics>,
    source_assertion_flow: bool,
    dependencies: Arc<[Box<[SolveCallDependency]>]>,
    execution_reads: Arc<ExecutionReads>,
    projections: Option<Arc<ValueProjections>>,
    affinity: Option<Arc<Affinity>>,
    owner: SolvePureCallOwnerId,
    inputs: Arc<[SolveValueType]>,
    outputs: Arc<[SolvePureCallOutput]>,
    directional: Option<Box<SolvePureCallDirectionalSite>>,
}

impl PartialEq for SolvePureCallDirectionalSite {
    fn eq(&self, other: &Self) -> bool {
        self.owner == other.owner
            && shared_slice_eq(&self.dependencies, &other.dependencies)
            && self.execution_reads == other.execution_reads
            && self.projections == other.projections
            && self.affinity == other.affinity
            && shared_slice_eq(&self.inputs, &other.inputs)
            && shared_slice_eq(&self.outputs, &other.outputs)
    }
}

impl PartialEq for SolvePureCallSite {
    fn eq(&self, other: &Self) -> bool {
        self.quaternion == other.quaternion
            && self.source_assertion_flow == other.source_assertion_flow
            && self.owner == other.owner
            && shared_slice_eq(&self.dependencies, &other.dependencies)
            && self.execution_reads == other.execution_reads
            && self.projections == other.projections
            && self.affinity == other.affinity
            && shared_slice_eq(&self.inputs, &other.inputs)
            && shared_slice_eq(&self.outputs, &other.outputs)
            && self.directional == other.directional
    }
}

impl SolvePureCallSite {
    /// Whether this owner issued complete source-positioned assertion flow.
    #[must_use]
    pub const fn has_source_assertion_flow(&self) -> bool {
        self.source_assertion_flow
    }

    pub(crate) fn proof_issuer(&self) -> &Arc<()> {
        &self.proof_issuer
    }

    /// Owner-derived source fact, shared without inspecting the body again.
    #[must_use]
    pub fn body_quaternion_kinematics(&self) -> Option<&BodyQuaternionKinematics> {
        self.quaternion.as_ref()
    }

    pub(crate) fn output_degrees(
        &self,
        inputs: &[crate::affinity::Degree],
    ) -> Option<Vec<crate::affinity::Degree>> {
        if inputs.len() != self.inputs.len() {
            return None;
        }
        self.affinity.as_ref()?.output_degrees(inputs)
    }

    pub(crate) fn projected_input_coordinate(&self, output: usize) -> Option<(usize, usize)> {
        self.projections
            .as_ref()?
            .input_coordinate(output, &self.inputs, &self.outputs)
    }

    /// Compact input-coordinate dependencies for each ordered output leaf.
    /// The enclosing owner table checks this summary against its issued body.
    #[must_use]
    pub fn output_dependencies(&self) -> &[Box<[SolveCallDependency]>] {
        &self.dependencies
    }

    /// Whole typed input leaves whose values can affect execution obligations.
    /// This constructor-derived fact is independent of value/Jacobian sparsity.
    #[must_use]
    pub fn execution_reads(&self) -> &[usize] {
        self.execution_reads.inputs()
    }

    /// Whether execution has an obligation, including a constant guard.
    #[must_use]
    pub fn has_execution_obligations(&self) -> bool {
        self.execution_reads.has_obligations()
    }

    #[must_use]
    pub const fn owner(&self) -> SolvePureCallOwnerId {
        self.owner
    }

    #[must_use]
    pub fn inputs(&self) -> &[SolveValueType] {
        &self.inputs
    }

    #[must_use]
    pub fn outputs(&self) -> &[SolvePureCallOutput] {
        &self.outputs
    }

    #[must_use]
    pub fn output_scalar_count(&self) -> Option<usize> {
        output_scalar_count(&self.outputs)
    }

    /// The registers that hold this call's assertion predicates when its
    /// outputs are written consecutively from `dst_start`, as `PureCall`
    /// writes them. `None` when a register number overflows.
    pub fn predicate_registers(&self, dst_start: crate::Reg) -> Option<Vec<crate::Reg>> {
        let mut next = dst_start;
        let mut registers = Vec::new();
        for output in self.outputs.iter() {
            let end = next.checked_add(output.value_type().scalar_count())?;
            if output.assertion_level().is_some() {
                registers.extend(next..end);
            }
            next = end;
        }
        Some(registers)
    }

    #[must_use]
    pub fn directional(&self) -> Option<&SolvePureCallDirectionalSite> {
        self.directional.as_deref()
    }
}

impl SolvePureCallDirectionalSite {
    pub(crate) fn proof_issuer(&self) -> &Arc<()> {
        &self.proof_issuer
    }

    pub(crate) fn output_degrees(
        &self,
        inputs: &[crate::affinity::Degree],
    ) -> Option<Vec<crate::affinity::Degree>> {
        if inputs.len() != self.inputs.len() {
            return None;
        }
        self.affinity.as_ref()?.output_degrees(inputs)
    }

    pub(crate) fn projected_input_coordinate(&self, output: usize) -> Option<(usize, usize)> {
        self.projections
            .as_ref()?
            .input_coordinate(output, &self.inputs, &self.outputs)
    }

    /// Compact input-coordinate dependencies for each ordered output leaf.
    /// The enclosing owner table checks this summary against its issued body.
    #[must_use]
    pub fn output_dependencies(&self) -> &[Box<[SolveCallDependency]>] {
        &self.dependencies
    }

    /// Whole typed input leaves whose values can affect execution obligations.
    /// This constructor-derived fact is independent of value/Jacobian sparsity.
    #[must_use]
    pub fn execution_reads(&self) -> &[usize] {
        self.execution_reads.inputs()
    }

    /// Whether execution has an obligation, including a constant guard.
    #[must_use]
    pub fn has_execution_obligations(&self) -> bool {
        self.execution_reads.has_obligations()
    }

    #[must_use]
    pub const fn owner(&self) -> SolvePureCallOwnerId {
        self.owner
    }

    #[must_use]
    pub fn inputs(&self) -> &[SolveValueType] {
        &self.inputs
    }

    #[must_use]
    pub fn outputs(&self) -> &[SolvePureCallOutput] {
        &self.outputs
    }

    #[must_use]
    pub fn output_scalar_count(&self) -> Option<usize> {
        output_scalar_count(&self.outputs)
    }
}

impl SolvePureCallDirectionalOwner {
    #[must_use]
    pub const fn input_coordinate(&self) -> SolvePureCallInputCoordinate {
        self.input_coordinate
    }

    pub(super) fn new(
        inputs: Vec<SolveValueType>,
        outputs: Vec<SolvePureCallOutput>,
        body: TypedProgram,
        dependencies: dependency::Execution,
        projections: Option<ValueProjections>,
        affinity: Option<Affinity>,
        provenance: Span,
    ) -> Result<Self, SolveProgramConstructionError> {
        let input_coordinate = validate_owner_body(&body, &inputs, &outputs, provenance)?;
        Ok(Self {
            input_coordinate,
            dependencies: dependencies.dependencies.into(),
            execution_reads: Arc::new(dependencies.execution_reads),
            projections: projections.map(Arc::new),
            affinity: affinity.map(Arc::new),
            inputs: inputs.into(),
            outputs: outputs.into(),
            body: Arc::new(body),
        })
    }

    #[must_use]
    pub fn inputs(&self) -> &[SolveValueType] {
        &self.inputs
    }

    #[must_use]
    pub fn outputs(&self) -> &[SolvePureCallOutput] {
        &self.outputs
    }

    #[must_use]
    pub fn body(&self) -> &TypedProgram {
        &self.body
    }

    /// How this directional interface crosses the flat binary64 scalar
    /// boundary.
    pub fn scalar_boundary(&self) -> Result<SolveScalarBoundary, SolveScalarBoundaryError> {
        SolveScalarBoundary::of(&self.inputs, &self.outputs)
    }

    fn interface(&self, id: SolvePureCallOwnerId) -> SolvePureCallInterface<'_> {
        SolvePureCallInterface {
            dependencies: &self.dependencies,
            execution_reads: &self.execution_reads,
            projections: self.projections.as_deref(),
            affinity: self.affinity.as_deref(),
            assertion_flow: None,
            id,
            inputs: &self.inputs,
            outputs: &self.outputs,
            state_inputs: self.body.assigned_state_inputs(),
            state_outputs: self.body.assigned_state_outputs(),
            runtime_tensor_inputs: self.body.runtime_tensor_inputs(),
            runtime_tensor_results: self.body.runtime_tensor_results(),
        }
    }

    fn call_site(
        &self,
        owner: SolvePureCallOwnerId,
        issuer: &Arc<()>,
    ) -> SolvePureCallDirectionalSite {
        SolvePureCallDirectionalSite {
            proof_issuer: Arc::clone(issuer),
            dependencies: self.dependencies.clone(),
            execution_reads: self.execution_reads.clone(),
            projections: self.projections.clone(),
            affinity: self.affinity.clone(),
            owner,
            inputs: self.inputs.clone(),
            outputs: self.outputs.clone(),
        }
    }

    fn matches_site(
        &self,
        owner: SolvePureCallOwnerId,
        site: &SolvePureCallDirectionalSite,
    ) -> bool {
        owner == site.owner
            && shared_slice_eq(&self.dependencies, &site.dependencies)
            && self.execution_reads == site.execution_reads
            && self.projections == site.projections
            && self.affinity == site.affinity
            && shared_slice_eq(&self.inputs, &site.inputs)
            && shared_slice_eq(&self.outputs, &site.outputs)
    }
}

impl SolvePureCallOwner {
    /// Exact original joint-factor formula, without granting tree/runtime admission.
    #[must_use]
    pub fn articulated_joint_reduction(&self) -> Option<&ArticulatedJointReduction> {
        self.articulated.as_ref()
    }

    /// Exact scalar-first `q_dot = 0.5*q*[0,omega_body]` source relation.
    #[must_use]
    pub fn body_quaternion_kinematics(&self) -> Option<&BodyQuaternionKinematics> {
        self.quaternion.as_ref()
    }

    /// How this owner's inputs and outputs cross its flat binary64 scalar
    /// boundary.
    pub fn scalar_boundary(&self) -> Result<SolveScalarBoundary, SolveScalarBoundaryError> {
        if !self.body.runtime_tensor_inputs().is_empty() {
            return Err(SolveScalarBoundaryError::RuntimeTensorInputs);
        }
        if !self.body.runtime_tensor_results().is_empty() {
            return Err(SolveScalarBoundaryError::RuntimeTensorResults);
        }
        SolveScalarBoundary::of(&self.inputs, &self.outputs)
    }

    /// The source output corresponding to a primal lane of this owner's
    /// checked directional ABI. Tangent lanes have no source output.
    #[must_use]
    pub fn directional_primal_output_index(&self, output: usize) -> Option<usize> {
        self.directional.as_ref()?;
        directional_output_locations(&self.outputs).position(|location| location == output)
    }

    #[must_use]
    pub fn assertion_flow(&self) -> Option<&CheckedAssertionFlow> {
        self.assertion_flow.as_ref()
    }

    #[must_use]
    pub const fn input_coordinate(&self) -> SolvePureCallInputCoordinate {
        self.input_coordinate
    }
    #[must_use]
    pub const fn id(&self) -> SolvePureCallOwnerId {
        self.id
    }

    #[must_use]
    pub const fn identity(&self) -> SolvePureCallIdentity {
        self.identity
    }

    #[must_use]
    pub fn inputs(&self) -> &[SolveValueType] {
        &self.inputs
    }

    #[must_use]
    pub fn outputs(&self) -> &[SolvePureCallOutput] {
        &self.outputs
    }

    #[must_use]
    pub fn body(&self) -> &TypedProgram {
        &self.body
    }

    /// Where each register of this owner's body lives in an assertion
    /// observation entry. That entry writes the cell of every asserting
    /// output itself, outside the body's stores, so no register may take an
    /// asserting output's slot; the alias rules run again without them, and
    /// a register freed from one may then share another's cells.
    #[must_use]
    pub fn observation_aliases(&self) -> super::program::SolveAliasPlan {
        let predicate_slots = self
            .outputs
            .iter()
            .enumerate()
            .filter_map(|(output, declared)| {
                declared
                    .assertion_level()
                    .map(|_| self.inputs.len() + output)
            })
            .collect::<Vec<_>>();
        let body = &self.body;
        super::program::SolveAliasPlan::of(
            body.slots(),
            body.register_types(),
            body.operations(),
            body.storage_plan().fusion(),
            &predicate_slots,
        )
    }

    /// The frame-cell groups of this owner's observation entry, with the
    /// alias rules for asserting outputs applied.
    #[must_use]
    #[cfg(test)]
    pub(in crate::typed_program) fn observation_cells(&self) -> super::program::SolveFrameCells {
        self.observation_cell_request()
            .expect("valid test observation request")
            .fixture()
    }

    pub fn observation_cell_request(&self) -> Option<super::program::SolveFrameCellsRequest> {
        let body = &self.body;
        body.frame_cell_request_for(&self.observation_aliases())
    }
    #[must_use]
    pub const fn directional(&self) -> Option<&SolvePureCallDirectionalOwner> {
        self.directional.as_ref()
    }

    #[must_use]
    pub const fn provenance(&self) -> Span {
        self.provenance
    }

    pub(super) fn interface(&self) -> SolvePureCallInterface<'_> {
        SolvePureCallInterface {
            assertion_flow: self.assertion_flow.as_ref(),
            id: self.id,
            inputs: &self.inputs,
            outputs: &self.outputs,
            state_inputs: self.body.assigned_state_inputs(),
            state_outputs: self.body.assigned_state_outputs(),
            runtime_tensor_inputs: self.body.runtime_tensor_inputs(),
            runtime_tensor_results: self.body.runtime_tensor_results(),
            dependencies: &self.dependencies,
            execution_reads: &self.execution_reads,
            projections: self.projections.as_deref(),
            affinity: self.affinity.as_deref(),
        }
    }

    #[must_use]
    pub fn call_site(&self) -> SolvePureCallSite {
        SolvePureCallSite {
            proof_issuer: self.proof_issuer.clone(),
            quaternion: self.quaternion,
            source_assertion_flow: self.assertion_flow.is_some(),
            dependencies: self.dependencies.clone(),
            execution_reads: self.execution_reads.clone(),
            projections: self.projections.clone(),
            affinity: self.affinity.clone(),
            owner: self.id,
            inputs: self.inputs.clone(),
            outputs: self.outputs.clone(),
            directional: self
                .directional
                .as_ref()
                .map(|directional| Box::new(directional.call_site(self.id, &self.proof_issuer))),
        }
    }
}

/// Which forms of each owner a table derives, chosen by the consumer the
/// table is built for. A consumer that never differentiates a call asks for
/// `Primal` and pays for no forward directional owner; every other consumer
/// keeps the default. The choice is part of the table: it is serialized,
/// compared and replayed, so a wire replay derives exactly the forms the
/// construction did. Recursive owners are primal in either case.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Serialize, Deserialize)]
pub enum SolvePureCallForms {
    /// Primal owners only: no owner carries a directional form.
    Primal,
    /// Primal owners and, where the body admits one, a forward directional
    /// owner.
    #[default]
    PrimalAndDirectional,
}

#[derive(Debug, Clone, Serialize)]
pub struct SolvePureCallTable {
    arithmetic: SolveArithmeticProfile,
    recursion: SolveRecursionProfile,
    forms: SolvePureCallForms,
    groups: Arc<[SolveRecursiveGroup]>,
    owners: Arc<[SolvePureCallOwner]>,
    #[serde(skip)]
    declared_bodies: Arc<HashMap<SolvePureCallOwnerId, SolvePureCallOwnerId>>,
    // Only Clone shares this witness. Every checked construction and wire replay
    // starts a fresh lineage; the complete table has no mutation API.
    #[serde(skip)]
    immutable_lineage: Arc<()>,
}

impl PartialEq for SolvePureCallTable {
    fn eq(&self, other: &Self) -> bool {
        self.arithmetic == other.arithmetic
            && (Arc::ptr_eq(&self.immutable_lineage, &other.immutable_lineage)
                || (self.recursion == other.recursion
                    && self.forms == other.forms
                    && self.groups == other.groups
                    && self.owners == other.owners))
    }
}

impl SolvePureCallTable {
    pub(crate) fn program_output_dependencies(
        &self,
        program: &TypedProgram,
    ) -> Result<Box<[Box<[SolveCallDependency]>]>, SolveProgramConstructionError> {
        let input_count = program
            .slots()
            .iter()
            .filter(|slot| slot.storage() == crate::SolveStorageClass::Input)
            .count();
        let output_count = program
            .slots()
            .iter()
            .filter(|slot| slot.storage() == crate::SolveStorageClass::Output)
            .count();
        dependency::derive(
            program,
            input_count,
            output_count,
            SolvePureCallTableView::primal(&self.owners),
        )
    }

    /// Whether both handles retain the same complete immutable call-table
    /// context. Independent construction or wire replay starts a new owner.
    pub fn shares_table_owner(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.immutable_lineage, &other.immutable_lineage)
    }

    pub(crate) fn native_source_lineage(&self) -> &Arc<()> {
        &self.immutable_lineage
    }
}

impl Eq for SolvePureCallTable {}

impl Default for SolvePureCallTable {
    fn default() -> Self {
        Self {
            arithmetic: SolveArithmeticProfile::construct(
                super::types::SolveRealFormat::Binary64,
                super::types::SolveIntegerDomain::FULL,
            ),
            recursion: SolveRecursionProfile::HOSTED,
            forms: SolvePureCallForms::default(),
            groups: Arc::from([]),
            owners: Arc::from([]),
            declared_bodies: Arc::default(),
            immutable_lineage: Arc::new(()),
        }
    }
}

impl SolvePureCallTable {
    pub fn construct(
        arithmetic: SolveArithmeticProfile,
        build: impl FnOnce(&mut SolvePureCallTableBuilder) -> Result<(), SolveProgramConstructionError>,
    ) -> Result<Self, SolveProgramConstructionError> {
        Self::construct_with_forms(arithmetic, SolvePureCallForms::default(), build)
    }

    /// [`Self::construct`] deriving owners in `forms`.
    pub fn construct_with_forms(
        arithmetic: SolveArithmeticProfile,
        forms: SolvePureCallForms,
        build: impl FnOnce(&mut SolvePureCallTableBuilder) -> Result<(), SolveProgramConstructionError>,
    ) -> Result<Self, SolveProgramConstructionError> {
        let mut builder = Self::builder_with_forms(arithmetic, forms);
        build(&mut builder)?;
        Ok(builder.finish())
    }

    #[must_use]
    pub fn builder(arithmetic: SolveArithmeticProfile) -> SolvePureCallTableBuilder {
        Self::builder_with_forms(arithmetic, SolvePureCallForms::default())
    }

    /// [`Self::builder`] deriving every owner in `forms`, chosen here so a
    /// table's owners all share one choice.
    #[must_use]
    pub fn builder_with_forms(
        arithmetic: SolveArithmeticProfile,
        forms: SolvePureCallForms,
    ) -> SolvePureCallTableBuilder {
        SolvePureCallTableBuilder {
            arithmetic,
            recursion: SolveRecursionProfile::HOSTED,
            forms,
            groups: Vec::new(),
            owners: Vec::new(),
            declared_bodies: HashMap::new(),
        }
    }

    /// The forms this table's owners were derived in.
    #[must_use]
    pub const fn forms(&self) -> SolvePureCallForms {
        self.forms
    }

    /// Every SOLVE-C62 recursive owner group, in owner order.
    #[must_use]
    pub fn recursive_groups(&self) -> &[SolveRecursiveGroup] {
        &self.groups
    }

    /// The recursive group `owner` belongs to, if any.
    #[must_use]
    pub fn recursive_group(&self, owner: SolvePureCallOwnerId) -> Option<&SolveRecursiveGroup> {
        self.groups.iter().find(|group| group.contains(owner))
    }

    #[must_use]
    /// The owners as the call interfaces a program built against this table
    /// may emit.
    pub(in crate::typed_program) fn primal_view(&self) -> SolvePureCallTableView<'_> {
        SolvePureCallTableView::primal(&self.owners)
    }

    pub fn owners(&self) -> &[SolvePureCallOwner] {
        &self.owners
    }

    #[must_use]
    pub fn owner(&self, id: SolvePureCallOwnerId) -> Option<&SolvePureCallOwner> {
        self.owners
            .get(id.index() as usize)
            .filter(|owner| owner.id == id)
    }

    /// Earlier owner whose immutable body, interfaces and derived facts this
    /// invocation shares by construction.
    #[must_use]
    pub fn shared_body_source(&self, id: SolvePureCallOwnerId) -> Option<SolvePureCallOwnerId> {
        self.declared_bodies
            .get(&id)
            .copied()
            .filter(|&source| source != id)
    }

    #[must_use]
    pub const fn arithmetic(&self) -> SolveArithmeticProfile {
        self.arithmetic
    }

    #[must_use]
    pub fn matches_site(&self, site: &SolvePureCallSite) -> bool {
        self.owner(site.owner).is_some_and(|owner| {
            shared_slice_eq(&owner.dependencies, &site.dependencies)
                && owner.execution_reads == site.execution_reads
                && owner.projections == site.projections
                && owner.affinity == site.affinity
                && owner.quaternion == site.quaternion
                && owner.assertion_flow.is_some() == site.source_assertion_flow
                && shared_slice_eq(&owner.inputs, &site.inputs)
                && shared_slice_eq(&owner.outputs, &site.outputs)
                && match (owner.directional.as_ref(), site.directional.as_deref()) {
                    (None, None) => true,
                    (Some(directional), Some(site)) => directional.matches_site(owner.id, site),
                    _ => false,
                }
        })
    }

    #[must_use]
    pub fn matches_directional_site(&self, site: &SolvePureCallDirectionalSite) -> bool {
        self.owner(site.owner).is_some_and(|owner| {
            owner
                .directional
                .as_ref()
                .is_some_and(|directional| directional.matches_site(owner.id, site))
        })
    }
}

pub struct SolvePureCallTableBuilder {
    arithmetic: SolveArithmeticProfile,
    recursion: SolveRecursionProfile,
    forms: SolvePureCallForms,
    groups: Vec<SolveRecursiveGroup>,
    owners: Vec<SolvePureCallOwner>,
    declared_bodies: HashMap<SolvePureCallOwnerId, SolvePureCallOwnerId>,
}

/// The source occurrence of a call and, when available, the declaration
/// that owns the body independently of its callers.
pub struct SolvePureCallProvenance {
    invocation: Span,
    declaration: Option<Span>,
}

impl SolvePureCallProvenance {
    pub const fn declared(invocation: Span, declaration: Span) -> Self {
        Self {
            invocation,
            declaration: Some(declaration),
        }
    }
}

impl From<Span> for SolvePureCallProvenance {
    fn from(invocation: Span) -> Self {
        Self {
            invocation,
            declaration: None,
        }
    }
}

#[derive(Default)]
struct AuxiliaryOwnerInterface<'result> {
    state_inputs: Vec<SolveValueType>,
    state_outputs: Vec<SolveValueType>,
    runtime_inputs: &'result [super::SolveRuntimeTensorType],
    runtime_results: &'result [super::SolveRuntimeTensorType],
}

impl SolvePureCallTableBuilder {
    #[must_use]
    pub const fn arithmetic(&self) -> SolveArithmeticProfile {
        self.arithmetic
    }

    /// A call's assertion observations always succeed for every typed input.
    /// The proof follows checked effects as well as predicate publications.
    /// An incomplete proof leaves the original invocation in the schedule.
    #[must_use]
    pub fn assertions_always_pass(&self, site: &SolvePureCallSite) -> bool {
        static_assertions::always_pass(&self.owners, &self.groups, site)
    }

    #[must_use]
    pub fn finish(self) -> SolvePureCallTable {
        SolvePureCallTable {
            arithmetic: self.arithmetic,
            recursion: self.recursion,
            forms: self.forms,
            groups: self.groups.into(),
            owners: self.owners.into(),
            declared_bodies: self.declared_bodies.into(),
            immutable_lineage: Arc::new(()),
        }
    }

    /// Reserve one recursive owner group (SOLVE-C62) and construct every
    /// member body; `build` receives the member ordinal and the reserved ids
    /// of all members, in member order.
    pub fn add_recursive_group(
        &mut self,
        members: Vec<SolveRecursiveMember>,
        mut build: impl for<'program> FnMut(
            usize,
            &[SolvePureCallOwnerId],
            &mut TypedProgramBuilder<'program>,
            &[ProgramSlot<'program>],
            &[ProgramSlot<'program>],
        ) -> Result<(), SolveProgramConstructionError>,
    ) -> Result<Vec<SolvePureCallOwnerId>, SolveProgramConstructionError> {
        let interfaces = members
            .iter()
            .map(SolveRecursiveMember::interface)
            .collect::<Vec<_>>();
        let arithmetic = self.arithmetic;
        let group = recursion::construct_group(
            &mut self.owners,
            &mut self.groups,
            arithmetic,
            self.recursion,
            members,
            |ordinal, ids, view| {
                let (inputs, outputs, provenance) = &interfaces[ordinal];
                TypedProgram::construct_with_owner(arithmetic, view, outputs, |builder| {
                    let (input_slots, output_slots) =
                        declare_owner_slots(builder, inputs, outputs, *provenance)?;
                    build(ordinal, ids, builder, &input_slots, &output_slots)
                })
            },
        )?;
        Ok((group.start()..group.end())
            .map(SolvePureCallOwnerId::from_index)
            .collect())
    }

    pub fn add_owner(
        &mut self,
        identity: SolvePureCallIdentity,
        inputs: Vec<SolveValueType>,
        outputs: Vec<SolvePureCallOutput>,
        provenance: impl Into<SolvePureCallProvenance>,
        build: impl for<'program> FnOnce(
            &mut TypedProgramBuilder<'program>,
            &[ProgramSlot<'program>],
            &[ProgramSlot<'program>],
        ) -> Result<(), SolveProgramConstructionError>,
    ) -> Result<SolvePureCallOwnerId, SolveProgramConstructionError> {
        self.add_owner_with_states(
            identity,
            inputs,
            outputs,
            (Vec::new(), Vec::new()),
            provenance,
            |builder, input_slots, output_slots, _| build(builder, input_slots, output_slots),
        )
    }

    /// An owner that also receives and returns assigned states (#686): a
    /// forwarded record field's value or absence, in state-interface order.
    /// `build` gets the owner's input states after its slots, and must store
    /// every output state exactly once.
    pub fn add_owner_with_states(
        &mut self,
        identity: SolvePureCallIdentity,
        inputs: Vec<SolveValueType>,
        outputs: Vec<SolvePureCallOutput>,
        (state_inputs, state_outputs): (Vec<SolveValueType>, Vec<SolveValueType>),
        provenance: impl Into<SolvePureCallProvenance>,
        build: impl for<'program> FnOnce(
            &mut TypedProgramBuilder<'program>,
            &[ProgramSlot<'program>],
            &[ProgramSlot<'program>],
            &[ProgramAssignedState<'program>],
        ) -> Result<(), SolveProgramConstructionError>,
    ) -> Result<SolvePureCallOwnerId, SolveProgramConstructionError> {
        self.add_owner_with_interface(
            identity,
            inputs,
            outputs,
            AuxiliaryOwnerInterface {
                state_inputs,
                state_outputs,
                ..AuxiliaryOwnerInterface::default()
            },
            provenance.into(),
            build,
        )
    }

    /// Declare the runtime tensor interface before lowering the owner's body.
    pub fn add_owner_with_runtime_tensors(
        &mut self,
        identity: SolvePureCallIdentity,
        inputs: Vec<SolveValueType>,
        outputs: Vec<SolvePureCallOutput>,
        (runtime_inputs, runtime_results): (
            &[super::SolveRuntimeTensorType],
            &[super::SolveRuntimeTensorType],
        ),
        provenance: impl Into<SolvePureCallProvenance>,
        build: impl for<'program> FnOnce(
            &mut TypedProgramBuilder<'program>,
            &[ProgramSlot<'program>],
            &[ProgramSlot<'program>],
        ) -> Result<(), SolveProgramConstructionError>,
    ) -> Result<SolvePureCallOwnerId, SolveProgramConstructionError> {
        self.add_owner_with_interface(
            identity,
            inputs,
            outputs,
            AuxiliaryOwnerInterface {
                runtime_inputs,
                runtime_results,
                ..AuxiliaryOwnerInterface::default()
            },
            provenance.into(),
            |builder, inputs, outputs, _| build(builder, inputs, outputs),
        )
    }

    fn add_owner_with_interface(
        &mut self,
        identity: SolvePureCallIdentity,
        inputs: Vec<SolveValueType>,
        outputs: Vec<SolvePureCallOutput>,
        interface: AuxiliaryOwnerInterface<'_>,
        source: SolvePureCallProvenance,
        build: impl for<'program> FnOnce(
            &mut TypedProgramBuilder<'program>,
            &[ProgramSlot<'program>],
            &[ProgramSlot<'program>],
            &[ProgramAssignedState<'program>],
        ) -> Result<(), SolveProgramConstructionError>,
    ) -> Result<SolvePureCallOwnerId, SolveProgramConstructionError> {
        let provenance = source.invocation;
        let body_provenance = source.declaration.unwrap_or(provenance);
        let AuxiliaryOwnerInterface {
            state_inputs,
            state_outputs,
            runtime_inputs,
            runtime_results,
        } = interface;
        require_owner_interface(self.arithmetic, &inputs, &outputs, provenance)?;
        if source
            .declaration
            .is_some_and(|declaration| declaration.is_dummy())
        {
            return Err(SolveProgramConstructionError::MissingProvenance);
        }
        if outputs.is_empty() && state_outputs.is_empty() && runtime_results.is_empty() {
            return Err(SolveProgramConstructionError::EmptyCallOutput { provenance });
        }
        if self.owners.iter().any(|owner| owner.identity == identity) {
            return Err(SolveProgramConstructionError::DuplicateCallIdentity { provenance });
        }
        let id = next_owner_id(self.owners.len(), provenance)?;
        let interfaces = SolvePureCallTableView::primal(&self.owners);
        let state_input_count = state_inputs.len();
        let body = TypedProgram::construct_with_typed_interface(
            self.arithmetic,
            interfaces,
            &outputs,
            (state_inputs, state_outputs),
            runtime_inputs.into(),
            Some(body_provenance),
            |builder| {
                let (input_slots, output_slots) =
                    declare_owner_slots(builder, &inputs, &outputs, body_provenance)?;
                let states = (0..state_input_count)
                    .map(|input| builder.assigned_input(input, body_provenance))
                    .collect::<Result<Vec<_>, _>>()?;
                build(builder, &input_slots, &output_slots, &states)
            },
        )?;
        if body.runtime_tensor_results() != runtime_results {
            return Err(SolveProgramConstructionError::InvalidCallOutput { provenance });
        }
        let input_coordinate = validate_owner_body(&body, &inputs, &outputs, provenance)?;
        let directional = derive_directional_form(
            self.forms,
            &body,
            (&inputs, &outputs),
            &self.owners,
            provenance,
        )?;
        let dependency::Execution {
            dependencies,
            execution_reads,
        } = dependency::derive_with_execution(&body, inputs.len(), outputs.len(), interfaces)?;
        let projections = derive_value_projections(&body, inputs.len(), &outputs, &self.owners);
        let affinity = derive_affinity(&body, inputs.len(), outputs.len(), &self.owners);
        let assertion_flow = assertion_flow::derive(&body, inputs.len(), &outputs, interfaces);
        self.owners.push(SolvePureCallOwner {
            proof_issuer: Arc::new(()),
            articulated: articulated::derive(&body, &inputs, &outputs),
            quaternion: quaternion::derive(&body, &inputs, &outputs),
            input_coordinate,
            assertion_flow,
            dependencies: dependencies.into(),
            execution_reads: Arc::new(execution_reads),
            projections: projections.map(Arc::new),
            affinity: affinity.map(Arc::new),
            id,
            identity,
            inputs: inputs.into(),
            outputs: outputs.into(),
            body: Arc::new(body),
            directional,
            provenance,
        });
        if source.declaration.is_some() {
            self.declared_bodies.insert(id, id);
        }
        Ok(id)
    }

    #[must_use]
    pub fn call_site(&self, id: SolvePureCallOwnerId) -> Option<SolvePureCallSite> {
        self.owners
            .get(id.index() as usize)
            .filter(|owner| owner.id == id)
            .map(SolvePureCallOwner::call_site)
    }

    /// Issue an independent invocation of a checked declaration-owned body.
    /// The lowering phase establishes which declaration and specialization
    /// the new call uses.
    pub fn add_invocation_of(
        &mut self,
        site: &SolvePureCallSite,
        identity: SolvePureCallIdentity,
        provenance: Span,
    ) -> Result<SolvePureCallSite, SolveProgramConstructionError> {
        if provenance.is_dummy() {
            return Err(SolveProgramConstructionError::MissingProvenance);
        }
        let Some(owner) = self
            .owners
            .get(site.owner.index() as usize)
            .filter(|owner| Arc::ptr_eq(&owner.proof_issuer, &site.proof_issuer))
        else {
            return Err(SolveProgramConstructionError::UnknownCallOwner { provenance });
        };
        let Some(&source) = self.declared_bodies.get(&owner.id) else {
            return Err(SolveProgramConstructionError::InvalidCallInterface { provenance });
        };
        if self.owners.iter().any(|owner| owner.identity == identity) {
            return Err(SolveProgramConstructionError::DuplicateCallIdentity { provenance });
        }
        let mut occurrence = owner.clone();
        occurrence.id = next_owner_id(self.owners.len(), provenance)?;
        occurrence.identity = identity;
        occurrence.provenance = provenance;
        occurrence.proof_issuer = Arc::new(());
        let site = occurrence.call_site();
        self.declared_bodies.insert(occurrence.id, source);
        self.owners.push(occurrence);
        Ok(site)
    }
}

/// Input slots, then output slots, of one owner body.
type OwnerSlots<'program> = (Vec<ProgramSlot<'program>>, Vec<ProgramSlot<'program>>);

/// Declare an owner's input slots, then its output slots, in interface order.
fn declare_owner_slots<'program>(
    builder: &mut TypedProgramBuilder<'program>,
    inputs: &[SolveValueType],
    outputs: &[SolvePureCallOutput],
    provenance: Span,
) -> Result<OwnerSlots<'program>, SolveProgramConstructionError> {
    let input_slots = inputs
        .iter()
        .cloned()
        .map(|value_type| {
            builder.declare_slot(
                value_type,
                SolveStorageClass::Input,
                SolveSlotAccess::ReadOnly,
                provenance,
            )
        })
        .collect::<Result<Vec<_>, _>>()?;
    let output_slots = outputs
        .iter()
        .map(|output| {
            builder.declare_slot(
                output.value_type.clone(),
                SolveStorageClass::Output,
                SolveSlotAccess::ReadWrite,
                provenance,
            )
        })
        .collect::<Result<Vec<_>, _>>()?;
    Ok((input_slots, output_slots))
}

/// The identity the next owner receives: the table's current length, which
/// must fit the owner index width. Kept out of the generic construction path
/// so the overflow branch exists once rather than per instantiation.
fn next_owner_id(
    owner_count: usize,
    provenance: Span,
) -> Result<SolvePureCallOwnerId, SolveProgramConstructionError> {
    let owner_index = u32::try_from(owner_count)
        .map_err(|_| SolveProgramConstructionError::IdentityOverflow { provenance })?;
    Ok(SolvePureCallOwnerId::from_index(owner_index))
}

fn derive_affinity(
    body: &TypedProgram,
    inputs: usize,
    outputs: usize,
    owners: &[SolvePureCallOwner],
) -> Option<Affinity> {
    affinity::derive(
        body,
        inputs,
        outputs,
        SolvePureCallTableView::primal(owners),
    )
}

fn derive_value_projections(
    body: &TypedProgram,
    input_count: usize,
    outputs: &[SolvePureCallOutput],
    owners: &[SolvePureCallOwner],
) -> Option<ValueProjections> {
    value_projection::derive(
        body,
        input_count,
        outputs,
        SolvePureCallTableView::primal(owners),
    )
}

fn output_scalar_count(outputs: &[SolvePureCallOutput]) -> Option<usize> {
    outputs.iter().try_fold(0usize, |count, output| {
        count.checked_add(output.value_type.scalar_count() as usize)
    })
}

fn require_owner_interface(
    arithmetic: SolveArithmeticProfile,
    inputs: &[SolveValueType],
    outputs: &[SolvePureCallOutput],
    provenance: Span,
) -> Result<(), SolveProgramConstructionError> {
    if provenance.is_dummy() {
        return Err(SolveProgramConstructionError::MissingProvenance);
    }
    if inputs
        .iter()
        .chain(outputs.iter().map(SolvePureCallOutput::value_type))
        .any(|value_type| !value_type.belongs_to(arithmetic))
    {
        return Err(SolveProgramConstructionError::ProfileMismatch { provenance });
    }
    if outputs
        .iter()
        .enumerate()
        .any(|(index, output)| match output.kind() {
            SolvePureCallOutputKind::Result => false,
            SolvePureCallOutputKind::AssertionPredicate => {
                output.value_type.element_type() != SolveScalarType::Boolean
                    || !output.value_type.dimensions().is_empty()
            }
            SolvePureCallOutputKind::AssertionMessageValue => {
                !output.value_type.dimensions().is_empty()
                    || output
                        .message_predicate_output(index)
                        .is_none_or(|predicate| {
                            outputs[predicate].kind() != SolvePureCallOutputKind::AssertionPredicate
                        })
            }
        })
    {
        return Err(SolveProgramConstructionError::InvalidCallOutput { provenance });
    }
    Ok(())
}

fn validate_owner_body(
    body: &TypedProgram,
    inputs: &[SolveValueType],
    outputs: &[SolvePureCallOutput],
    provenance: Span,
) -> Result<SolvePureCallInputCoordinate, SolveProgramConstructionError> {
    let input_count = inputs.len();
    let output_count = outputs.len();
    if outputs.is_empty()
        && body.assigned_state_outputs().is_empty()
        && body.runtime_tensor_results().is_empty()
    {
        return Err(SolveProgramConstructionError::EmptyCallOutput { provenance });
    }
    if (!body.runtime_tensor_results().is_empty() || !body.runtime_tensor_inputs().is_empty())
        && (!body.assigned_state_inputs().is_empty() || !body.assigned_state_outputs().is_empty())
    {
        return Err(SolveProgramConstructionError::InvalidCallInterface { provenance });
    }
    let interface_count = input_count
        .checked_add(output_count)
        .ok_or(SolveProgramConstructionError::IdentityOverflow { provenance })?;
    // An owner's assigned states (#686) are checked by the body's own
    // construction: every state output written exactly once.
    if body.slots().len() < interface_count
        || body.slots()[..input_count]
            .iter()
            .zip(inputs)
            .any(|(slot, expected)| {
                slot.storage() != SolveStorageClass::Input || slot.value_type() != expected
            })
        || body.slots()[input_count..interface_count]
            .iter()
            .zip(outputs)
            .any(|(slot, expected)| {
                slot.storage() != SolveStorageClass::Output
                    || slot.value_type() != expected.value_type()
            })
        || body.slots()[interface_count..]
            .iter()
            .any(|slot| slot.storage() != SolveStorageClass::MethodLocal)
    {
        return Err(SolveProgramConstructionError::InvalidCallInterface { provenance });
    }
    let mut stores = vec![0usize; output_count];
    for operation in body.operations() {
        match operation.operation() {
            SolveOperation::Load { slot, .. }
                if (input_count..interface_count).contains(&slot.index()) =>
            {
                return Err(SolveProgramConstructionError::IncompleteCallOutput { provenance });
            }
            SolveOperation::Store { slot, .. } => {
                if let Some(output) = slot
                    .index()
                    .checked_sub(input_count)
                    .filter(|output| *output < output_count)
                {
                    stores[output] += 1;
                }
            }
            _ => {}
        }
    }
    if stores.iter().any(|count| *count != 1) {
        return Err(SolveProgramConstructionError::IncompleteCallOutput { provenance });
    }
    SolvePureCallInputCoordinate::construct(inputs, outputs, provenance)
}

#[derive(Deserialize)]
struct OwnerWire {
    id: SolvePureCallOwnerId,
    identity: SolvePureCallIdentity,
    inputs: Box<[SolveValueType]>,
    outputs: Box<[SolvePureCallOutput]>,
    body: TypedProgramWire,
    provenance: Span,
}

/// Rebuild one serialized recursive group through its construction.
/// The serialized group must equal the one its construction derives.
fn replay_group(
    owners: &mut Vec<SolvePureCallOwner>,
    groups: &mut Vec<SolveRecursiveGroup>,
    (arithmetic, recursion): (SolveArithmeticProfile, SolveRecursionProfile),
    members: &[OwnerWire],
    serialized: &SolveRecursiveGroup,
) -> Result<(), SolveProgramConstructionError> {
    let first = owners.len();
    if members.len() != (serialized.end() - serialized.start()) as usize
        || members
            .iter()
            .enumerate()
            .any(|(ordinal, member)| member.id.index() as usize != first + ordinal)
    {
        return Err(SolveProgramConstructionError::WireMismatch);
    }
    let interfaces = members
        .iter()
        .map(|member| {
            SolveRecursiveMember::new(
                member.identity,
                member.inputs.to_vec(),
                member.outputs.to_vec(),
                member.provenance,
            )
        })
        .collect();
    recursion::construct_group(
        owners,
        groups,
        arithmetic,
        recursion,
        interfaces,
        |ordinal, _, view| {
            replay_owner_program(
                &members[ordinal].body,
                view,
                &members[ordinal].outputs,
                None,
            )
        },
    )
    .and_then(|replayed| {
        (replayed == *serialized)
            .then_some(())
            .ok_or(SolveProgramConstructionError::WireMismatch)
    })
}

/// An owner's directional form in `forms`: derived against the directional
/// forms of the owners before it, or none for a primal table.
fn derive_directional_form(
    forms: SolvePureCallForms,
    body: &TypedProgram,
    (inputs, outputs): (&[SolveValueType], &[SolvePureCallOutput]),
    prior: &[SolvePureCallOwner],
    provenance: Span,
) -> Result<Option<SolvePureCallDirectionalOwner>, SolveProgramConstructionError> {
    match forms {
        SolvePureCallForms::Primal => Ok(None),
        SolvePureCallForms::PrimalAndDirectional => body.derive_directional_owner(
            inputs,
            outputs,
            SolvePureCallTableView::directional(prior),
            provenance,
        ),
    }
}

/// Rebuild one nonrecursive owner and re-derive its facts against prior owners.
fn replay_single_owner(
    (arithmetic, forms): (SolveArithmeticProfile, SolvePureCallForms),
    owner: OwnerWire,
    prior: &[SolvePureCallOwner],
) -> Result<SolvePureCallOwner, SolveProgramConstructionError> {
    require_owner_interface(arithmetic, &owner.inputs, &owner.outputs, owner.provenance)?;
    let interfaces = SolvePureCallTableView::primal(prior);
    let body = replay_owner_program(
        &owner.body,
        interfaces,
        &owner.outputs,
        Some(owner.provenance),
    )?;
    let input_coordinate =
        validate_owner_body(&body, &owner.inputs, &owner.outputs, owner.provenance)?;
    let directional = derive_directional_form(
        forms,
        &body,
        (&owner.inputs, &owner.outputs),
        prior,
        owner.provenance,
    )?;
    let execution = dependency::derive_with_execution(
        &body,
        owner.inputs.len(),
        owner.outputs.len(),
        interfaces,
    )?;
    let projections = derive_value_projections(&body, owner.inputs.len(), &owner.outputs, prior);
    let affinity = derive_affinity(&body, owner.inputs.len(), owner.outputs.len(), prior);
    let assertion_flow =
        assertion_flow::derive(&body, owner.inputs.len(), &owner.outputs, interfaces);
    Ok(SolvePureCallOwner {
        proof_issuer: Arc::new(()),
        articulated: articulated::derive(&body, &owner.inputs, &owner.outputs),
        quaternion: quaternion::derive(&body, &owner.inputs, &owner.outputs),
        input_coordinate,
        assertion_flow,
        dependencies: execution.dependencies.into(),
        execution_reads: Arc::new(execution.execution_reads),
        projections: projections.map(Arc::new),
        affinity: affinity.map(Arc::new),
        id: owner.id,
        identity: owner.identity,
        inputs: owner.inputs.into(),
        outputs: owner.outputs.into(),
        body: Arc::new(body),
        directional,
        provenance: owner.provenance,
    })
}

impl<'de> Deserialize<'de> for SolvePureCallTable {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: Deserializer<'de>,
    {
        #[derive(Deserialize)]
        struct Wire {
            arithmetic: SolveArithmeticProfile,
            recursion: SolveRecursionProfile,
            forms: SolvePureCallForms,
            groups: Vec<SolveRecursiveGroup>,
            owners: Vec<OwnerWire>,
        }

        let wire = Wire::deserialize(deserializer)?;
        let mut owners: Vec<SolvePureCallOwner> = Vec::with_capacity(wire.owners.len());
        let mut groups = Vec::with_capacity(wire.groups.len());
        let mut pending_groups = wire.groups.iter().peekable();
        let mut wire_owners = wire.owners.into_iter().enumerate().peekable();
        while let Some((index, owner)) = wire_owners.next() {
            if let Some(group) = pending_groups.next_if(|group| group.start() as usize == index) {
                let rest = (group.end() - group.start()).saturating_sub(1) as usize;
                let members = std::iter::once(owner)
                    .chain(wire_owners.by_ref().take(rest).map(|(_, member)| member))
                    .collect::<Vec<_>>();
                replay_group(
                    &mut owners,
                    &mut groups,
                    (wire.arithmetic, wire.recursion),
                    &members,
                    group,
                )
                .map_err(serde::de::Error::custom)?;
                continue;
            }
            if owner.id.index() as usize != index {
                return Err(serde::de::Error::custom(
                    SolveProgramConstructionError::WireMismatch,
                ));
            }
            if owners.iter().any(|prior| prior.identity == owner.identity) {
                return Err(serde::de::Error::custom(
                    SolveProgramConstructionError::WireMismatch,
                ));
            }
            let replayed = replay_single_owner((wire.arithmetic, wire.forms), owner, &owners)
                .map_err(serde::de::Error::custom)?;
            owners.push(replayed);
        }
        if pending_groups.next().is_some() {
            return Err(serde::de::Error::custom(
                SolveProgramConstructionError::WireMismatch,
            ));
        }
        Ok(Self {
            arithmetic: wire.arithmetic,
            recursion: wire.recursion,
            forms: wire.forms,
            groups: groups.into(),
            owners: owners.into(),
            declared_bodies: Arc::default(),
            immutable_lineage: Arc::new(()),
        })
    }
}

#[cfg(test)]
mod tests {
    mod affinity;
    mod aggregate_logarithms;
    mod ancestry;
    mod assertion_flow;
    mod assertion_forwarding;
    mod assertion_roles;
    mod assigned_read_flow;
    mod assigned_state_calls;
    mod block_split;
    mod broadcast_division;
    mod call_sites;
    mod demand;
    mod dependencies;
    mod discrete_broadcast;
    mod execution_reads;
    mod integer_tensors;
    mod observation_aliases;
    mod observation_records;
    mod recursion;
    mod reduction_extrema;
    mod scalar_boundary;
    mod self_compare;
    mod shared_values;
    mod static_assertions;
    mod table_sharing;
    mod value_projections;
    mod views;
    mod wire_sites;

    use super::*;
    use crate::{SolveIntegerDomain, SolveRealFormat, SolveValue};
    use rumoca_core::SourceId;

    fn span(start: usize) -> Span {
        Span::from_offsets(
            SourceId::from_source_name("pure_call_owner.mo"),
            start,
            start + 1,
        )
    }

    fn profile() -> SolveArithmeticProfile {
        SolveArithmeticProfile::construct(
            SolveRealFormat::Binary64,
            SolveIntegerDomain::construct(i64::MIN, i64::MAX).unwrap(),
        )
    }

    fn vector_type() -> SolveValueType {
        SolveValueType::tensor(SolveScalarType::real(profile()), vec![3]).unwrap()
    }

    fn identity(value: u64) -> SolvePureCallIdentity {
        SolvePureCallIdentity::issued(NonZeroU64::new(value).unwrap())
    }

    fn add_passthrough_owner(
        table: &mut SolvePureCallTableBuilder,
        call_identity: SolvePureCallIdentity,
        vector: &SolveValueType,
        provenance: Span,
    ) -> Result<SolvePureCallOwnerId, SolveProgramConstructionError> {
        table.add_owner(
            call_identity,
            vec![vector.clone()],
            vec![SolvePureCallOutput::result(vector.clone())],
            provenance,
            |builder, inputs, outputs| {
                let value = builder.load(inputs[0], provenance)?;
                builder.store(outputs[0], value, provenance)
            },
        )
    }

    #[test]
    fn aggregate_result_and_assertion_share_one_pure_call_owner() {
        let vector = vector_type();
        let table = SolvePureCallTable::construct(profile(), |table| {
            table.add_owner(
                identity(1),
                vec![vector.clone()],
                vec![
                    SolvePureCallOutput::result(vector.clone()),
                    SolvePureCallOutput::assertion_predicate(),
                ],
                span(0),
                |builder, inputs, outputs| {
                    let value = builder.load(inputs[0], span(1))?;
                    let safe = builder.constant(SolveValue::boolean(true), span(2))?;
                    builder.store(outputs[0], value, span(3))?;
                    builder.store(outputs[1], safe, span(4))
                },
            )?;
            Ok(())
        })
        .unwrap();

        let [owner] = table.owners() else {
            panic!("one owner must be issued");
        };
        assert_eq!(owner.inputs(), std::slice::from_ref(&vector));
        assert_eq!(owner.outputs().len(), 2);
        assert_eq!(
            owner.outputs()[1].kind(),
            SolvePureCallOutputKind::AssertionPredicate
        );
        assert_eq!(owner.body().operations().len(), 4);
        assert!(matches!(
            owner.body().operations()[0].operation(),
            SolveOperation::Load { .. }
        ));
    }

    #[test]
    fn nested_owner_is_one_atomic_multi_result_call() {
        let vector = vector_type();
        let table = SolvePureCallTable::construct(profile(), |table| {
            let inner = table.add_owner(
                identity(1),
                vec![vector.clone()],
                vec![
                    SolvePureCallOutput::result(vector.clone()),
                    SolvePureCallOutput::assertion_predicate(),
                ],
                span(0),
                |builder, inputs, outputs| {
                    let value = builder.load(inputs[0], span(1))?;
                    let safe = builder.constant(SolveValue::boolean(true), span(2))?;
                    builder.store(outputs[0], value, span(3))?;
                    builder.store(outputs[1], safe, span(4))
                },
            )?;
            table.add_owner(
                identity(2),
                vec![vector.clone()],
                vec![
                    SolvePureCallOutput::result(vector.clone()),
                    SolvePureCallOutput::assertion_predicate(),
                ],
                span(5),
                |builder, inputs, outputs| {
                    let argument = builder.load(inputs[0], span(6))?;
                    let results = builder.call(inner, &[argument], span(7))?;
                    builder.store(outputs[0], results[0], span(8))?;
                    builder.store(outputs[1], results[1], span(9))
                },
            )?;
            Ok(())
        })
        .unwrap();

        let outer = &table.owners()[1];
        let calls = outer
            .body()
            .operations()
            .iter()
            .filter(|operation| matches!(operation.operation(), SolveOperation::Call { .. }))
            .count();
        assert_eq!(calls, 1);
        let SolveOperation::Call {
            owner,
            arguments,
            destinations,
            ..
        } = outer.body().operations()[1].operation()
        else {
            panic!("outer owner must call its issued inner owner");
        };
        assert_eq!(*owner, table.owners()[0].id());
        assert_eq!(arguments.len(), 1);
        assert_eq!(destinations.len(), 2);

        let json = serde_json::to_string(&table).expect("call table serializes");
        let replayed: SolvePureCallTable =
            serde_json::from_str(&json).expect("call table wire replays with issued interfaces");
        assert_eq!(replayed, table);
        for owner in replayed.owners() {
            let primal = owner.input_coordinate();
            assert_eq!(primal.input_cells(), u64::from(vector.scalar_count()));
            assert_eq!(primal.output_cells(), u64::from(vector.scalar_count()) + 1);
            let directional = owner.directional().unwrap().input_coordinate();
            assert_eq!(
                directional.input_cells(),
                2 * u64::from(vector.scalar_count())
            );
            assert_eq!(
                directional.output_cells(),
                2 * u64::from(vector.scalar_count()) + 1
            );
        }
    }

    #[test]
    fn complete_input_coordinates_keep_large_tensors_compact() {
        let vector =
            SolveValueType::tensor(SolveScalarType::real(profile()), vec![u32::MAX]).unwrap();
        let table = SolvePureCallTable::construct(profile(), |table| {
            table.add_owner(
                identity(1),
                vec![vector.clone(), vector.clone()],
                vec![SolvePureCallOutput::result(vector)],
                span(0),
                |builder, inputs, outputs| {
                    let value = builder.load(inputs[0], span(1))?;
                    builder.store(outputs[0], value, span(2))
                },
            )?;
            Ok(())
        })
        .unwrap();
        let owner = &table.owners()[0];
        assert_eq!(owner.body().operations().len(), 2);
        assert_eq!(
            owner.input_coordinate().input_cells(),
            2 * u64::from(u32::MAX)
        );
        assert_eq!(
            owner
                .directional()
                .unwrap()
                .input_coordinate()
                .input_cells(),
            4 * u64::from(u32::MAX)
        );
    }

    #[test]
    fn missing_assertion_output_fails_owner_construction() {
        let vector = vector_type();
        let error = SolvePureCallTable::construct(profile(), |table| {
            table.add_owner(
                identity(1),
                vec![vector.clone()],
                vec![
                    SolvePureCallOutput::result(vector.clone()),
                    SolvePureCallOutput::assertion_predicate(),
                ],
                span(0),
                |builder, inputs, outputs| {
                    let value = builder.load(inputs[0], span(1))?;
                    builder.store(outputs[0], value, span(2))
                },
            )?;
            Ok(())
        })
        .unwrap_err();
        assert_eq!(
            error,
            SolveProgramConstructionError::IncompleteCallOutput {
                provenance: span(0)
            }
        );
    }

    #[test]
    fn duplicate_semantic_identity_is_rejected_before_body_construction() {
        let vector = vector_type();
        let error = SolvePureCallTable::construct(profile(), |table| {
            add_passthrough_owner(table, identity(1), &vector, span(0))?;
            add_passthrough_owner(table, identity(1), &vector, span(10))?;
            Ok(())
        })
        .unwrap_err();
        assert_eq!(
            error,
            SolveProgramConstructionError::DuplicateCallIdentity {
                provenance: span(10)
            }
        );
    }

    #[test]
    fn call_output_cannot_be_read_before_its_single_definition() {
        let vector = vector_type();
        let error = SolvePureCallTable::construct(profile(), |table| {
            table.add_owner(
                identity(1),
                vec![vector.clone()],
                vec![SolvePureCallOutput::result(vector.clone())],
                span(0),
                |builder, _inputs, outputs| {
                    let stale = builder.load(outputs[0], span(1))?;
                    builder.store(outputs[0], stale, span(2))
                },
            )?;
            Ok(())
        })
        .unwrap_err();
        assert_eq!(
            error,
            SolveProgramConstructionError::UninitializedSlot {
                provenance: span(1)
            }
        );
    }

    #[test]
    fn pure_call_requires_every_capture_to_be_an_explicit_input() {
        let vector = vector_type();
        let error = SolvePureCallTable::construct(profile(), |table| {
            table.add_owner(
                identity(1),
                vec![vector.clone()],
                vec![SolvePureCallOutput::result(vector.clone())],
                span(0),
                |builder, inputs, outputs| {
                    builder.declare_slot(
                        vector.clone(),
                        SolveStorageClass::PersistentState,
                        SolveSlotAccess::ReadWrite,
                        span(1),
                    )?;
                    let value = builder.load(inputs[0], span(2))?;
                    builder.store(outputs[0], value, span(3))
                },
            )?;
            Ok(())
        })
        .unwrap_err();
        assert_eq!(
            error,
            SolveProgramConstructionError::InvalidCallInterface {
                provenance: span(0)
            }
        );
    }
}
