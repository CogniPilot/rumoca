mod arithmetic;
mod assertions;
mod assigned_state;
mod boolean_bindings;
mod calls;
mod construction;
mod construction_checks;
mod construction_error;
mod directional;
mod entry_interface;
mod fault_flow;
pub use fault_flow::SolveIntegerIntervals;
mod finite;
mod linear_solve;
mod loop_flow;
mod native;
mod operation_visit;
pub(super) mod parameter_stage;
mod pass_flow;
mod print_layout;
pub(crate) mod print_plan;
mod read_flow;
mod register_uses;
mod runtime_tensor;
mod storage_class;
mod storage_plan;
mod tensor;
#[cfg(test)]
mod tests;
mod value_numbering;
pub(in crate::typed_program) mod wire;

pub use boolean_bindings::SolveBooleanInput;
pub use calls::{ProgramCall, SolveAssertionForwarding};
use construction_checks::{
    binary_operator_accepts, checked_ordinal, construct_region, declare_interface_slots,
    indices_in_bounds, require_fold_domain, require_map_domain, require_provenance,
    slice_in_bounds,
};
pub use construction_error::SolveProgramConstructionError;

pub use assertions::{ProgramAssertion, SolveAssertionMessage};
use assigned_state::{AssignedStateConstruction, AssignedStateLayout};
pub use assigned_state::{
    ProgramAssignedState, SolveAssignedConditional, SolveAssignedStateId,
    SolveAssignedStateOperation,
};
pub use directional::{
    SolveAggregateBinaryDirectionalSource, SolveAggregateDirectionalColumns,
    SolveAggregateUnaryDirectionalSource, SolveBinaryDirectionalSource,
    SolveUnaryDirectionalSource,
};
pub use print_layout::{
    SolveFrameLayout, SolveFrameMember, SolveFrameMemberKind, SolveFramePool, SolvePooledProgram,
    SolveRegionField, SolveRegionStep,
};
pub use print_plan::{
    SolveBinaryToken, SolveBodyItem, SolveCheckedToken, SolveConversionToken, SolveDomainCheck,
    SolveElementOperand, SolveElementToken, SolveFrameItem, SolveIntegerLiteral, SolveKernel,
    SolveLiteral, SolveName, SolveNameSpace, SolveOutputCopy, SolvePrintPlan, SolveRegisterFrame,
    SolveUnaryToken,
};
pub(super) use storage_plan::DERIVED;
#[cfg(test)]
pub(super) use storage_plan::observation_cascades;
pub use storage_plan::{
    SOLVE_STATIC_MATRIX_WORK, SolveAliasPlan, SolveFrameCells, SolveFrameCellsRequest,
    SolveFusedRegister, SolveFusionPlan, SolveRegisterHome, SolveRegisterPlacement,
    SolveScalarLifetime, SolveSlotPlacement, SolveStoragePlan,
};
use value_numbering::ValueKey;

pub use loop_flow::{MAX_UNROLLED_OPERATIONS, MAX_UNROLLED_PASSES, invariant_guard};
pub use pass_flow::index_forms;
pub use tensor::promoted_concatenate_dimensions;

use std::marker::PhantomData;

use rumoca_core::native_body::NativeBody;
use rumoca_core::{Span, StructuredIndexDomain};
use serde::{Deserialize, Serialize};

use super::call::{SolvePureCallOutput, SolvePureCallOwnerId, SolvePureCallTableView};
use super::demand::{SolveLiveness, SolveOutputDemand};
use super::pass_independence::{IndependentPasses, LaneExactness, SolveIndexForm};
use super::types::{SolveArithmeticProfile, SolveScalarType, SolveValue, SolveValueType};
use super::{SolveRuntimeTensorId, SolveRuntimeTensorOperation, SolveRuntimeTensorType};
use crate::fault::FaultClass;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct SolveSlotId(u32);

impl SolveSlotId {
    #[must_use]
    pub const fn index(self) -> usize {
        self.0 as usize
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct SolveRegisterId(u32);

impl SolveRegisterId {
    #[must_use]
    pub const fn index(self) -> usize {
        self.0 as usize
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct ProgramSlot<'program> {
    id: SolveSlotId,
    marker: PhantomData<&'program mut &'program ()>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct ProgramRegister<'program> {
    id: SolveRegisterId,
    marker: PhantomData<&'program mut &'program ()>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct ProgramRuntimeTensor<'program> {
    id: SolveRuntimeTensorId,
    marker: PhantomData<&'program mut &'program ()>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ProgramTensorViewAxis<'program> {
    /// One runtime, one-based Modelica index; this axis is absent from the result.
    Index(ProgramRegister<'program>),
    /// One zero-based contiguous interval retained in the result.
    Span { origin: u32, extent: u32 },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum SolveTensorViewAxis {
    Index(SolveRegisterId),
    Span { origin: u32, extent: u32 },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum SolveStorageClass {
    Input,
    Output,
    TunableParameter,
    CalculatedParameter,
    Constant,
    PersistentState,
    PreviousState,
    MethodLocal,
    SignalStatus,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum SolveSlotAccess {
    ReadOnly,
    ReadWrite,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct SolveSlot {
    id: SolveSlotId,
    value_type: SolveValueType,
    storage: SolveStorageClass,
    access: SolveSlotAccess,
    provenance: Span,
}

impl SolveSlot {
    #[must_use]
    pub const fn id(&self) -> SolveSlotId {
        self.id
    }

    #[must_use]
    pub const fn value_type(&self) -> &SolveValueType {
        &self.value_type
    }

    #[must_use]
    pub const fn storage(&self) -> SolveStorageClass {
        self.storage
    }

    #[must_use]
    pub const fn access(&self) -> SolveSlotAccess {
        self.access
    }

    #[must_use]
    pub const fn provenance(&self) -> Span {
        self.provenance
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum SolveUnaryOperator {
    Negate,
    Not,
    Abs,
    Sign,
    Sqrt,
    Floor,
    Ceiling,
    Truncate,
    Sin,
    Cos,
    Tan,
    Asin,
    Acos,
    Atan,
    Sinh,
    Cosh,
    Tanh,
    Exp,
    Log,
    Log10,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum SolveBinaryOperator {
    Add,
    Subtract,
    Multiply,
    Divide,
    /// The exact Integer quotient truncated toward zero (MLS §3.7.2 `div`).
    /// A zero divisor or an unrepresentable quotient is an evaluation
    /// failure, never a wrapped or defaulted value. `Divide` stays Real-only,
    /// so an Integer `/` cannot bypass its explicit conversion to Real.
    IntegerQuotient,
    /// MLS `mod`: exact Integer remainder with the divisor's sign.
    IntegerModulo,
    /// MLS `rem`: exact Integer remainder with the dividend's sign.
    IntegerRemainder,
    Power,
    And,
    Or,
    Atan2,
    Min,
    Max,
}

impl SolveBinaryOperator {
    /// Exact Integer `div`, `mod` and `rem` (MLS 3.7.1): the truncating
    /// quotient, the remainder with the divisor's sign, and the remainder with
    /// the dividend's sign. `None` for a zero divisor, an unrepresentable
    /// quotient, or any other operator. The one definition: typed-program
    /// evaluation and translation-time index selection both call it.
    pub fn exact_integer(self, lhs: i64, rhs: i64) -> Option<i64> {
        // The remainder is representable even when the intermediate quotient
        // is not.
        let remainder = || {
            if rhs == -1 {
                Some(0)
            } else {
                lhs.checked_rem(rhs)
            }
        };
        match self {
            // `checked_div` refuses a zero divisor and the one overflowing quotient.
            Self::IntegerQuotient => lhs.checked_div(rhs),
            Self::IntegerRemainder => remainder(),
            Self::IntegerModulo => remainder().and_then(|remainder| {
                if remainder != 0 && (remainder < 0) != (rhs < 0) {
                    remainder.checked_add(rhs)
                } else {
                    Some(remainder)
                }
            }),
            _ => None,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum SolveCompareOperator {
    Equal,
    NotEqual,
    Less,
    LessEqual,
    Greater,
    GreaterEqual,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum SolveConversionOperator {
    IntegerToReal,
    RealToIntegerTowardZero,
    RealToIntegerTowardNegativeInfinity,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum SolveReductionOperator {
    Sum,
    Product,
    Minimum,
    Maximum,
    All,
}

/// The original invocation phase diagnosed by an explicit finite-domain guard.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(tag = "phase", rename_all = "snake_case")]
pub enum SolveFiniteCheck {
    Input {
        coordinate: u32,
    },
    Primal {
        program: u32,
        operation: u32,
    },
    /// A primal guard issued once in a compact map body for `point_count`
    /// scalar programs; see `SolveFiniteCheck::reported` in `finite.rs`.
    MappedPrimal {
        program_base: u32,
        point_count: u32,
        operation: u32,
    },
    /// The model state Jacobian guard. A failure's element is its position among
    /// the cells the constructor checks: the cells it cannot prove finite, in
    /// the output's row-major order (see `check_finite_cells`). It is not the
    /// dense output index.
    Derivative,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
#[serde(tag = "operation", rename_all = "snake_case")]
pub enum SolveOperation {
    RuntimeTensor {
        tensor: SolveRuntimeTensorOperation,
    },
    /// A compact, ordered Real-domain guard; it has no result or public slot.
    CheckFinite {
        operand: SolveRegisterId,
        check: SolveFiniteCheck,
        /// The integer map-point register of a `MappedPrimal` check only.
        #[serde(skip_serializing_if = "Option::is_none")]
        point: Option<SolveRegisterId>,
    },
    AssignedConditional {
        program: Box<SolveAssignedConditional>,
    },
    AssignedState {
        #[serde(rename = "state_operation")]
        operation: SolveAssignedStateOperation,
    },
    /// One source-ordered assertion with failed-only message captures.
    CheckAssertion {
        predicate_output: usize,
        message_outputs: Box<[usize]>,
        condition: SolveRegisterId,
        captures: Box<[SolveRegisterId]>,
        destinations: Box<[SolveRegisterId]>,
        message: SolveAssertionMessage,
    },
    Constant {
        destination: SolveRegisterId,
        value: SolveValue,
    },
    Load {
        destination: SolveRegisterId,
        slot: SolveSlotId,
    },
    Store {
        slot: SolveSlotId,
        source: SolveRegisterId,
    },
    Unary {
        destination: SolveRegisterId,
        operator: SolveUnaryOperator,
        operand: SolveRegisterId,
    },
    Binary {
        destination: SolveRegisterId,
        operator: SolveBinaryOperator,
        lhs: SolveRegisterId,
        rhs: SolveRegisterId,
    },
    Compare {
        destination: SolveRegisterId,
        operator: SolveCompareOperator,
        lhs: SolveRegisterId,
        rhs: SolveRegisterId,
    },
    Convert {
        destination: SolveRegisterId,
        operator: SolveConversionOperator,
        operand: SolveRegisterId,
    },
    Select {
        destination: SolveRegisterId,
        condition: SolveRegisterId,
        if_true: SolveRegisterId,
        if_false: SolveRegisterId,
    },
    /// One lazy structured conditional over exact compact captures/results:
    /// `if condition then if_true elseif … else otherwise`, with ordered arms.
    ///
    /// `condition` selects `if_true` over the captures. Otherwise each
    /// [`SolveConditionalArm`] is attempted in order: its guard reads the
    /// current capture tuple and returns its Boolean followed by the updated
    /// tuple, so a guard's status and effect writes are observed by the body
    /// it selects or by every later guard and `otherwise`. A guard after the
    /// selected arm never runs. Every body publishes the same destinations.
    Conditional {
        condition: SolveRegisterId,
        captures: Box<[SolveRegisterId]>,
        destinations: Box<[SolveRegisterId]>,
        if_true: Box<SolveProgramRegion>,
        #[serde(serialize_with = "serialize_arms")]
        else_ifs: Box<[SolveConditionalArm]>,
        otherwise: Box<SolveProgramRegion>,
    },
    /// One pointwise tensor map over a compact structured domain.
    Map {
        domain: StructuredIndexDomain,
        captures: Box<[SolveRegisterId]>,
        destination: SolveRegisterId,
        body: Box<SolveProgramRegion>,
    },
    /// One finite compact-domain loop with an explicit carried tuple.
    Fold {
        domain: StructuredIndexDomain,
        initial: Box<[SolveRegisterId]>,
        captures: Box<[SolveRegisterId]>,
        state_captures: Box<[SolveAssignedStateId]>,
        destinations: Box<[SolveRegisterId]>,
        transition: Box<SolveProgramRegion>,
        /// An early-exit predicate over the carried tuple, the captures and
        /// the binder values of the pass about to run, evaluated before each
        /// pass; the first false value ends the loop with the current tuple
        /// (MLS §11.2.3). The producer proves that every skipped pass would
        /// leave the tuple unchanged, so the domain stays the static capacity
        /// while a run-time bound such as `i <= n` decides how many passes
        /// execute.
        continuation: Option<Box<SolveProgramRegion>>,
    },
    /// Elementwise multiplication of one aggregate by one scalar.
    Scale {
        destination: SolveRegisterId,
        aggregate: SolveRegisterId,
        scalar: SolveRegisterId,
    },
    /// One elementwise tensor/scalar binary operation with scalar broadcasting.
    BroadcastBinary {
        destination: SolveRegisterId,
        operator: SolveBinaryOperator,
        aggregate: SolveRegisterId,
        scalar: SolveRegisterId,
        scalar_on_lhs: bool,
    },
    /// MLS transpose of the first two axes, retaining every trailing axis.
    Transpose {
        destination: SolveRegisterId,
        operand: SolveRegisterId,
    },
    /// MLS vector/matrix product over one shared inner dimension.
    MatrixMultiply {
        destination: SolveRegisterId,
        lhs: SolveRegisterId,
        rhs: SolveRegisterId,
    },
    /// MLS cross product over two numeric three-vectors.
    Cross {
        destination: SolveRegisterId,
        lhs: SolveRegisterId,
        rhs: SolveRegisterId,
    },
    /// One aggregate reduction without an IR-level coordinate list.
    Reduce {
        destination: SolveRegisterId,
        operator: SolveReductionOperator,
        operand: SolveRegisterId,
    },
    /// One square Real identity tensor; shape is owned by the destination type.
    Identity {
        destination: SolveRegisterId,
    },
    /// One vector-to-square-matrix diagonal construction.
    Diagonal {
        destination: SolveRegisterId,
        operand: SolveRegisterId,
    },
    /// One axis concatenation over compact same-rank tensor operands.
    Concatenate {
        destination: SolveRegisterId,
        axis: u32,
        operands: Box<[SolveRegisterId]>,
    },
    Fill {
        destination: SolveRegisterId,
        value: SolveRegisterId,
    },
    ConstructAggregate {
        destination: SolveRegisterId,
        elements: Box<[SolveRegisterId]>,
    },
    ProjectElement {
        destination: SolveRegisterId,
        aggregate: SolveRegisterId,
        /// Zero-based checked IR coordinates.
        indices: Box<[u32]>,
    },
    /// One runtime-indexed projection with explicit bounds failure.
    ProjectElementDynamic {
        destination: SolveRegisterId,
        aggregate: SolveRegisterId,
        /// Scalar Integer registers containing one-based Modelica coordinates.
        indices: Box<[SolveRegisterId]>,
    },
    ProjectSlice {
        destination: SolveRegisterId,
        aggregate: SolveRegisterId,
        /// Zero-based checked IR origin.
        origin: Box<[u32]>,
    },
    /// One rank-preserving or rank-reducing affine tensor view.
    ProjectView {
        destination: SolveRegisterId,
        aggregate: SolveRegisterId,
        axes: Box<[SolveTensorViewAxis]>,
    },
    SelectElement {
        destination: SolveRegisterId,
        aggregate: SolveRegisterId,
        /// Scalar Integer registers containing one-based Modelica coordinates.
        indices: Box<[SolveRegisterId]>,
        out_of_range: SolveRegisterId,
    },
    /// One functional aggregate update at one-based Modelica coordinates.
    UpdateElement {
        destination: SolveRegisterId,
        aggregate: SolveRegisterId,
        value: SolveRegisterId,
        indices: Box<[SolveRegisterId]>,
    },
    /// One functional compact slice update at a zero-based checked origin.
    UpdateSlice {
        destination: SolveRegisterId,
        aggregate: SolveRegisterId,
        value: SolveRegisterId,
        origin: Box<[u32]>,
    },
    /// One functional affine tensor-view update.
    UpdateView {
        destination: SolveRegisterId,
        aggregate: SolveRegisterId,
        value: SolveRegisterId,
        axes: Box<[SolveTensorViewAxis]>,
    },
    /// One atomic invocation of a compiler-issued pure-call owner.
    ///
    /// Aggregate arguments and results each retain one typed register. The
    /// destinations are ordered value results followed by assertion
    /// predicates exactly as declared by the owner interface.
    Call {
        assertion_forwarding: Box<[SolveAssertionForwarding]>,
        owner: SolvePureCallOwnerId,
        arguments: Box<[SolveRegisterId]>,
        destinations: Box<[SolveRegisterId]>,
        /// Assigned states handed to the owner, in its state-input order
        /// (#686): whether each forwarded record field was written.
        state_arguments: Box<[SolveAssignedStateId]>,
        /// Assigned states the owner returns, in its state-output order.
        state_destinations: Box<[SolveAssignedStateId]>,
        #[serde(skip_serializing_if = "<[_]>::is_empty")]
        runtime_destinations: Box<[SolveRuntimeTensorId]>,
    },
    /// A square Binary64 system over whole matrix/vector registers.
    LinearSolve {
        destination: SolveRegisterId,
        matrix: SolveRegisterId,
        rhs: SolveRegisterId,
    },
    /// One SPEC_0040 DAE-C30 compiler-defined foreign body, typed by its
    /// catalog interface: operands are its inputs and destinations its
    /// outputs, each in interface order.
    Native {
        body: NativeBody,
        operands: Box<[SolveRegisterId]>,
        destinations: Box<[SolveRegisterId]>,
    },
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct SolveProgramRegion {
    inputs: Box<[SolveValueType]>,
    outputs: Box<[SolveValueType]>,
    body: TypedProgram,
    provenance: Span,
    /// The input slot the body stores unchanged as its one output, issued
    /// at construction (see [`Self::broadcast_input`]).
    #[serde(serialize_with = "storage_plan::derived")]
    broadcast_input: Option<usize>,
}

impl SolveProgramRegion {
    #[must_use]
    pub const fn inputs(&self) -> &[SolveValueType] {
        &self.inputs
    }

    #[must_use]
    pub const fn outputs(&self) -> &[SolveValueType] {
        &self.outputs
    }

    #[must_use]
    pub const fn body(&self) -> &TypedProgram {
        &self.body
    }

    #[must_use]
    pub const fn provenance(&self) -> Span {
        self.provenance
    }

    /// The input slot this body repeats: its only operations load input
    /// slots and store one of them, of the output's type, unchanged as its
    /// single output. Element `n` of a map over the region is then element
    /// `n mod width` of the value bound to that slot.
    #[must_use]
    pub const fn broadcast_input(&self) -> Option<usize> {
        self.broadcast_input
    }
}

/// One `elseif` arm of a [`SolveOperation::Conditional`].
///
/// Every region of the chain reads the whole capture tuple as it stands when
/// the region runs. The guard returns a scalar Boolean followed by one value
/// for each capture position in `rebinds`, which are strictly ascending. A
/// position the guard does not rebind keeps its latest value: the chain's
/// capture, or the value the last earlier guard rebound it to, including a
/// guard whose decision was false (see [`conditional_chain_sources`]). The
/// body returns the conditional's destinations. Construction checks both
/// interfaces (see [`TypedProgramBuilder::conditional_arm`]).
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct SolveConditionalArm {
    guard: SolveProgramRegion,
    rebinds: Box<[usize]>,
    body: SolveProgramRegion,
}

impl SolveConditionalArm {
    #[must_use]
    pub const fn guard(&self) -> &SolveProgramRegion {
        &self.guard
    }

    #[must_use]
    pub const fn body(&self) -> &SolveProgramRegion {
        &self.body
    }

    /// The capture positions this guard rebinds, strictly ascending; guard
    /// output `1 + i` is the new value of position `rebinds()[i]`.
    #[must_use]
    pub fn rebinds(&self) -> &[usize] {
        &self.rebinds
    }

    /// Whether the guard only decides: it rebinds no capture position.
    #[must_use]
    pub fn guard_is_transparent(&self) -> bool {
        self.rebinds.is_empty()
    }
}

/// Where a chain region reads one capture position from.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum SolveChainSource {
    /// The conditional's own capture at that position.
    Capture,
    /// Output `output` of the guard of `else_ifs[arm]`.
    Rebind { arm: usize, output: usize },
}

/// The source of each of `captures` positions for a region of a conditional
/// entered after the guards of `else_ifs[..guards]` ran: `if_true` after
/// none, the guard of arm `k` after `k`, the body of arm `k` after `k + 1`,
/// and `otherwise` after all. Every one of those guards ran before the region,
/// whatever it decided, so a position reads the last of them that rebound it.
#[must_use]
pub fn conditional_chain_sources(
    else_ifs: &[SolveConditionalArm],
    guards: usize,
    captures: usize,
) -> Vec<SolveChainSource> {
    let mut sources = vec![SolveChainSource::Capture; captures];
    for (arm, conditional_arm) in else_ifs.iter().enumerate().take(guards) {
        for (index, &position) in conditional_arm.rebinds.iter().enumerate() {
            if let Some(source) = sources.get_mut(position) {
                *source = SolveChainSource::Rebind {
                    arm,
                    output: index + 1,
                };
            }
        }
    }
    sources
}

/// A printer reads each arm with the source of every capture position its
/// guard and its body read, resolved here by [`conditional_chain_sources`]:
/// the last arm's `body_reads` are also what `otherwise` reads.
fn serialize_arms<S: serde::Serializer>(
    arms: &[SolveConditionalArm],
    serializer: S,
) -> Result<S::Ok, S::Error> {
    #[derive(Serialize)]
    struct PrintedArm<'a> {
        guard: &'a SolveProgramRegion,
        rebinds: &'a [usize],
        body: &'a SolveProgramRegion,
        guard_reads: Vec<SolveChainSource>,
        body_reads: Vec<SolveChainSource>,
    }
    use serde::ser::SerializeSeq;
    let mut sequence = serializer.serialize_seq(Some(arms.len()))?;
    for (index, arm) in arms.iter().enumerate() {
        let captures = arm.guard.inputs().len();
        sequence.serialize_element(&PrintedArm {
            guard: &arm.guard,
            rebinds: &arm.rebinds,
            body: &arm.body,
            guard_reads: conditional_chain_sources(arms, index, captures),
            body_reads: conditional_chain_sources(arms, index + 1, captures),
        })?;
    }
    sequence.end()
}

/// What an `elseif` guard writes while [`TypedProgramBuilder::conditional_arm`]
/// builds it: its decision, and the capture positions it rebinds.
pub struct SolveGuardOutputs<'region> {
    decision: ProgramSlot<'region>,
    rebinds: GuardRebinds<'region>,
    provenance: Span,
}

enum GuardRebinds<'region> {
    /// Every position has an output; records which ones the guard rebinds.
    Probe {
        slots: Vec<ProgramSlot<'region>>,
        rebound: Vec<bool>,
    },
    /// Only the positions the probe found, ascending, each written once.
    Issue {
        positions: Vec<usize>,
        slots: Vec<ProgramSlot<'region>>,
        written: Vec<bool>,
    },
}

impl<'region> SolveGuardOutputs<'region> {
    /// Store the arm's decision.
    pub fn decide(
        &self,
        region: &mut TypedProgramBuilder<'region>,
        taken: ProgramRegister<'region>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        region.store(self.decision, taken, provenance)
    }

    /// Rebind capture `position` to `value` for every later region. Each
    /// position is rebound at most once.
    pub fn rebind(
        &mut self,
        region: &mut TypedProgramBuilder<'region>,
        position: usize,
        value: ProgramRegister<'region>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let invalid = SolveProgramConstructionError::InvalidRegion {
            provenance: self.provenance,
        };
        let (slot, seen) = match &mut self.rebinds {
            GuardRebinds::Probe { slots, rebound } => (
                *slots.get(position).ok_or(invalid.clone())?,
                rebound.get_mut(position).ok_or(invalid.clone())?,
            ),
            GuardRebinds::Issue {
                positions,
                slots,
                written,
            } => {
                let index = positions
                    .binary_search(&position)
                    .map_err(|_| invalid.clone())?;
                (slots[index], &mut written[index])
            }
        };
        if std::mem::replace(seen, true) {
            return Err(invalid);
        }
        region.store(slot, value, provenance)
    }
}

/// A conditional's regions in source order: `if_true`, each arm's guard and
/// then its body, and `otherwise`. No branch is selected or executed.
pub fn conditional_regions<'a>(
    if_true: &'a SolveProgramRegion,
    else_ifs: &'a [SolveConditionalArm],
    otherwise: &'a SolveProgramRegion,
) -> impl Iterator<Item = &'a SolveProgramRegion> {
    std::iter::once(if_true)
        .chain(else_ifs.iter().flat_map(|arm| [&arm.guard, &arm.body]))
        .chain(std::iter::once(otherwise))
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct SolveSpannedOperation {
    operation: SolveOperation,
    provenance: Span,
}

impl SolveSpannedOperation {
    #[must_use]
    pub const fn operation(&self) -> &SolveOperation {
        &self.operation
    }

    #[must_use]
    pub const fn provenance(&self) -> Span {
        self.provenance
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TypedProgram {
    arithmetic: SolveArithmeticProfile,
    slots: Box<[SolveSlot]>,
    register_types: Box<[SolveValueType]>,
    runtime_tensor_count: usize,
    runtime_tensor_results: Box<[SolveRuntimeTensorType]>,
    operations: Box<[SolveSpannedOperation]>,
    assigned_states: AssignedStateLayout,
    storage: SolveStoragePlan,
    print: SolvePrintPlan,
    /// What a C printer reads beside the program, built on first use; see
    /// [`print_layout::PrintLayout`].
    print_layout: print_layout::PrintLayoutCell,
    read_flow: read_flow::ReadFlow,
    fault_flow: fault_flow::FaultFlow,
    loop_flow: loop_flow::LoopFlow,
    pass_flow: pass_flow::PassFlow,
    call_demands: Box<[Option<SolveOutputDemand>]>,
}

impl TypedProgram {
    fn assemble(
        arithmetic: SolveArithmeticProfile,
        slots: Vec<SolveSlot>,
        register_types: Vec<SolveValueType>,
        (runtime_tensor_count, runtime_tensor_results): (usize, Vec<SolveRuntimeTensorType>),
        operations: Vec<SolveSpannedOperation>,
        assigned_states: AssignedStateLayout,
    ) -> Self {
        let read_flow = read_flow::ReadFlow::of(&operations, register_types.len(), &slots);
        let fault_flow = fault_flow::FaultFlow::of(&operations, &register_types, &slots, &[]);
        let loop_flow = loop_flow::LoopFlow::of(&operations, &register_types);
        let pass_flow = pass_flow::PassFlow::of(&operations, &fault_flow);
        let storage = SolveStoragePlan::host(
            &slots,
            &register_types,
            &assigned_states.types,
            &operations,
            read_flow.register_last_reads(),
        );
        let print = SolvePrintPlan::of(&slots, &register_types, &operations, &storage);
        let mut program = Self {
            arithmetic,
            slots: slots.into_boxed_slice(),
            register_types: register_types.into_boxed_slice(),
            runtime_tensor_count,
            runtime_tensor_results: runtime_tensor_results.into_boxed_slice(),
            operations: operations.into_boxed_slice(),
            assigned_states,
            storage,
            print,
            print_layout: print_layout::PrintLayoutCell::default(),
            read_flow,
            fault_flow,
            loop_flow,
            pass_flow,
            call_demands: Box::default(),
        };
        program.call_demands = SolveLiveness::call_site_demands(&program);
        program
    }

    /// The operations one pass of this program emits, counting each unrolled
    /// loop once per pass.
    #[must_use]
    pub fn emitted_weight(&self) -> usize {
        self.loop_flow.weight()
    }

    /// Whether a pass of this program can record an observation: an assertion
    /// check or a call anywhere in it.
    #[must_use]
    pub fn observes(&self) -> bool {
        self.loop_flow.observes()
    }

    /// The number of straight-line passes operation `operation` may be emitted
    /// as, when it is a loop with a proven constant trip count and a body
    /// within the cost bound, else `None`. A loop whose passes must not record
    /// an observation (`observed`) and whose body does has no unrolling.
    #[must_use]
    pub fn unrolled_passes(&self, operation: usize, observed: bool) -> Option<usize> {
        let passes = self.loop_flow.unrolled(operation)?;
        let body_observes = match self.operations.get(operation)?.operation() {
            SolveOperation::Fold { transition, .. } => transition.body().observes(),
            SolveOperation::Map { body, .. } => body.body().observes(),
            _ => return None,
        };
        (!(observed && body_observes)).then_some(passes)
    }

    /// Whether tensor operation `operation`, over a static shape, may be
    /// emitted as straight-line code with one pass per cell (and each cell's
    /// terms) instead of counted loops over its axes: decided once, under the
    /// unroll bounds of loops (`MAX_UNROLLED_PASSES` cells and
    /// `MAX_UNROLLED_OPERATIONS` scalar operations), which a target profile
    /// declares. `false` for any other operation.
    #[must_use]
    pub fn straight_cells(&self, operation: usize) -> bool {
        self.loop_flow.straight_cells(operation)
    }

    /// The independent-passes property of loop operation `operation`, proven
    /// once when this program was constructed (SPEC_0040 SOLVE-C104): no pass
    /// reads a value another pass writes or carries a value to the next, and
    /// the exactness of the operations of one pass says whether passes may be
    /// evaluated in lanes. `None` for an operation that is not such a loop.
    #[must_use]
    pub fn independent_passes(&self, operation: usize) -> Option<IndependentPasses> {
        self.pass_flow.passes(operation)
    }

    /// The outputs of the callee of call operation `operation` that this
    /// program reads, in output order; `None` for an operation that is not a
    /// call. This is the demand a plan built for the call site serves.
    #[must_use]
    pub fn call_site_demand(&self, operation: usize) -> Option<&SolveOutputDemand> {
        self.call_demands.get(operation)?.as_ref()
    }

    /// How operation `operation` can fail, proven once when this program was
    /// constructed. Every pass that drops, reorders or speculates an operation
    /// reads this one classification (SPEC_0040 SOLVE-C102).
    #[must_use]
    pub fn fault_class(&self, operation: usize) -> FaultClass {
        self.fault_flow
            .classes()
            .get(operation)
            .copied()
            .unwrap_or(FaultClass::HasEffect)
    }

    /// Whether operation `operation` is pure and cannot fault, so it may be
    /// dropped when nothing reads its results.
    #[must_use]
    pub fn is_prunable(&self, operation: usize) -> bool {
        self.fault_class(operation).is_prunable()
    }

    /// The Integer intervals this program's construction proved for its
    /// registers (SPEC_0040 SOLVE-C102), with those of every region body as
    /// entered from this program: under the intervals of its captures and
    /// binders, which its own construction cannot know. Executors read these
    /// rather than bounding values again.
    #[must_use]
    pub fn integer_intervals(&self) -> SolveIntegerIntervals<'_> {
        SolveIntegerIntervals {
            flow: &self.fault_flow,
        }
    }

    /// The class of this program entered as a region: the join of its
    /// operations, where a store to its own Output slot is not an effect.
    #[must_use]
    pub fn region_fault_class(&self) -> FaultClass {
        self.fault_flow.region_class(&self.operations, &self.slots)
    }

    /// The last operation of this program that reads each register, by register
    /// index; `None` for a register nothing reads. Every executor derives its
    /// value lifetimes from this relation.
    #[must_use]
    pub fn register_last_reads(&self) -> &[Option<usize>] {
        self.read_flow.register_last_reads()
    }

    /// Whether `operation` is the last operation of this program that reads
    /// `register` and lists it once. The register's value is dead afterwards,
    /// so an executor may move it out instead of sharing it.
    #[must_use]
    pub fn register_moves_at(&self, register: SolveRegisterId, operation: usize) -> bool {
        self.read_flow
            .register_moves_at(register.index(), operation)
    }

    /// Whether `operation` is the last load of the read-only `slot`, whose
    /// value is dead afterwards.
    #[must_use]
    pub fn slot_last_load_at(&self, slot: SolveSlotId, operation: usize) -> bool {
        self.read_flow.slot_last_load_at(slot.index(), operation)
    }

    #[must_use]
    pub const fn arithmetic(&self) -> SolveArithmeticProfile {
        self.arithmetic
    }

    #[must_use]
    pub fn slots(&self) -> &[SolveSlot] {
        &self.slots
    }

    #[must_use]
    pub fn register_types(&self) -> &[SolveValueType] {
        &self.register_types
    }

    pub fn runtime_tensor_count(&self) -> usize {
        self.runtime_tensor_count
    }

    pub fn runtime_tensor_results(&self) -> &[SolveRuntimeTensorType] {
        &self.runtime_tensor_results
    }

    #[must_use]
    pub fn operations(&self) -> &[SolveSpannedOperation] {
        &self.operations
    }
}

/// Registers belong to one construction scope, even when scopes share call owners.
///
/// ```compile_fail,E0521
/// use rumoca_ir_solve::{SolveArithmeticProfile, SolveUnaryOperator, SolveValue, TypedProgram};
/// fn cross_scope(profile: SolveArithmeticProfile, span: rumoca_core::Span) {
///     let _ = TypedProgram::construct(profile, |outer| {
///         let value = outer.constant(SolveValue::boolean(true), span)?;
///         TypedProgram::construct(profile, |inner| {
///             inner.unary(SolveUnaryOperator::Not, value, span)?;
///             Ok(())
///         })?;
///         Ok(())
///     });
/// }
/// # let _ = cross_scope;
/// ```
pub struct TypedProgramBuilder<'program> {
    arithmetic: SolveArithmeticProfile,
    slots: Vec<SolveSlot>,
    slot_initialized: Vec<bool>,
    entry_interface: entry_interface::EntryConstruction,
    register_types: Vec<SolveValueType>,
    runtime_tensors: Vec<SolveRuntimeTensorType>,
    runtime_tensor_results: Vec<SolveRuntimeTensorType>,
    operations: Vec<SolveSpannedOperation>,
    numbering: std::collections::HashMap<ValueKey, SolveRegisterId>,
    arithmetic_facts: arithmetic::ArithmeticFacts,
    /// Whether repeated scalar computations share a register; a replayed wire
    /// keeps every recorded register.
    numbered_values: bool,
    /// Whether this builder is a map body, the only scope that may map a finite check.
    map_body: bool,
    assigned_states: AssignedStateConstruction,
    available_calls: SolvePureCallTableView<'program>,
    assertion_outputs: &'program [SolvePureCallOutput],
    marker: PhantomData<&'program mut &'program ()>,
}

impl<'program> TypedProgramBuilder<'program> {
    #[must_use]
    pub const fn arithmetic(&self) -> SolveArithmeticProfile {
        self.arithmetic
    }

    pub(in crate::typed_program) fn bound_call_indices(
        &self,
    ) -> Option<(
        &'program [SolvePureCallOwnerId],
        &'program [Option<SolvePureCallOwnerId>],
    )> {
        self.available_calls.bound_indices()
    }

    pub(in crate::typed_program) fn bound_call_namespace(
        &self,
    ) -> Option<&'program [crate::BoundSolvePureCallBody<'program>]> {
        self.available_calls.bound_namespace()
    }

    pub(in crate::typed_program) fn shares_bound_call_namespace(
        &self,
        bindings: &[crate::BoundSolvePureCallBody<'_>],
    ) -> bool {
        self.available_calls.shares_bound_namespace(bindings)
    }

    pub fn declare_slot(
        &mut self,
        value_type: SolveValueType,
        storage: SolveStorageClass,
        access: SolveSlotAccess,
        provenance: Span,
    ) -> Result<ProgramSlot<'program>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        if !value_type.belongs_to(self.arithmetic) {
            return Err(SolveProgramConstructionError::ProfileMismatch { provenance });
        }
        if storage == SolveStorageClass::Constant && access != SolveSlotAccess::ReadOnly {
            return Err(SolveProgramConstructionError::WritableConstant { provenance });
        }
        let id = SolveSlotId(checked_ordinal(self.slots.len(), provenance)?);
        let slot = SolveSlot {
            id,
            value_type,
            storage,
            access,
            provenance,
        };
        self.entry_declare_slot(&slot)?;
        self.slots.push(slot);
        self.slot_initialized.push(storage.initialized_externally());
        Ok(ProgramSlot {
            id,
            marker: PhantomData,
        })
    }

    /// Treat `slot` as holding a value on entry: a block slot an earlier
    /// lifecycle method defined (#483). The GALEC lifecycle requires Startup
    /// to define every block variable, so Recalibrate and DoStep may read any.
    pub(crate) fn assume_slot_initialized(
        &mut self,
        slot: ProgramSlot<'program>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        let index = self.slot(slot, provenance)?.id.index();
        self.entry_assume_slot_initialized(index, provenance)?;
        self.slot_initialized[index] = true;
        Ok(())
    }

    pub fn load(
        &mut self,
        slot: ProgramSlot<'program>,
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let owned_slot = self.slot(slot, provenance)?;
        if !self
            .slot_initialized
            .get(owned_slot.id.index())
            .copied()
            .unwrap_or(false)
        {
            return Err(SolveProgramConstructionError::UninitializedSlot { provenance });
        }
        let value_type = owned_slot.value_type.clone();
        // Scalar immutable slots are stable for the complete invocation. Array
        // values remain distinct because their last reader may reuse payloads.
        let key = (owned_slot.access == SolveSlotAccess::ReadOnly
            && value_type.dimensions().is_empty())
        .then_some(ValueKey::ReadOnlyLoad(slot.id));
        if let Some(existing) = self.numbered(key.as_ref()) {
            return Ok(existing);
        }
        let destination = self.issue_register(value_type, provenance)?;
        self.push(
            SolveOperation::Load {
                destination: destination.id,
                slot: slot.id,
            },
            provenance,
        );
        self.number(key, destination);
        Ok(destination)
    }

    pub fn store(
        &mut self,
        slot: ProgramSlot<'program>,
        source: ProgramRegister<'program>,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let slot = self.slot(slot, provenance)?;
        if slot.access != SolveSlotAccess::ReadWrite {
            return Err(SolveProgramConstructionError::ReadOnlyStore { provenance });
        }
        let source_type = self.register_type(source, provenance)?;
        if slot.value_type != *source_type {
            return Err(SolveProgramConstructionError::TypeMismatch { provenance });
        }
        let slot_id = slot.id;
        self.entry_store(slot_id, provenance)?;
        self.push(
            SolveOperation::Store {
                slot: slot_id,
                source: source.id,
            },
            provenance,
        );
        self.slot_initialized[slot_id.index()] = true;
        Ok(())
    }

    pub fn compare(
        &mut self,
        operator: SolveCompareOperator,
        lhs: ProgramRegister<'program>,
        rhs: ProgramRegister<'program>,
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let lhs_type = self.register_type(lhs, provenance)?.clone();
        let rhs_type = self.register_type(rhs, provenance)?;
        let ordered = !matches!(
            operator,
            SolveCompareOperator::Equal | SolveCompareOperator::NotEqual
        );
        if lhs_type != *rhs_type || (ordered && !lhs_type.element_type().is_numeric()) {
            return Err(SolveProgramConstructionError::TypeMismatch { provenance });
        }
        // A comparison of a register with itself (equal constants numbered
        // into one register, say `3 == 3`) has a known result for an exact
        // type, so it isn't emitted: C compilers reject `x == x` on integers
        // as tautological. A Real keeps its comparison, where `x == x` is the
        // NaN test (false for NaN).
        if lhs.id == rhs.id && !matches!(lhs_type.element_type(), SolveScalarType::Real { .. }) {
            let reflexive = matches!(
                operator,
                SolveCompareOperator::Equal
                    | SolveCompareOperator::LessEqual
                    | SolveCompareOperator::GreaterEqual
            );
            let known = self.constant(SolveValue::boolean(reflexive), provenance)?;
            let dimensions = lhs_type.dimensions().to_vec();
            return if dimensions.is_empty() {
                Ok(known)
            } else {
                self.fill(known, dimensions, provenance)
            };
        }
        let key = lhs_type
            .dimensions()
            .is_empty()
            .then_some(ValueKey::Compare(operator, lhs.id, rhs.id));
        if let Some(existing) = self.numbered(key.as_ref()) {
            return Ok(existing);
        }
        let destination = self.issue_register(lhs_type.boolean_with_same_shape(), provenance)?;
        self.push(
            SolveOperation::Compare {
                destination: destination.id,
                operator,
                lhs: lhs.id,
                rhs: rhs.id,
            },
            provenance,
        );
        self.number(key, destination);
        Ok(destination)
    }

    pub fn convert(
        &mut self,
        operator: SolveConversionOperator,
        operand: ProgramRegister<'program>,
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let operand_type = self.register_type(operand, provenance)?;
        let scalar = match (operator, operand_type.element_type()) {
            (SolveConversionOperator::IntegerToReal, SolveScalarType::Integer(_)) => {
                SolveScalarType::real(self.arithmetic)
            }
            (
                SolveConversionOperator::RealToIntegerTowardZero
                | SolveConversionOperator::RealToIntegerTowardNegativeInfinity,
                SolveScalarType::Real { .. },
            ) => SolveScalarType::integer(self.arithmetic),
            _ => return Err(SolveProgramConstructionError::TypeMismatch { provenance }),
        };
        let value_type = operand_type.with_element_type(scalar);
        let key = value_type
            .dimensions()
            .is_empty()
            .then_some(ValueKey::Convert(operator, operand.id));
        if let Some(existing) = self.numbered(key.as_ref()) {
            return Ok(existing);
        }
        let destination = self.issue_register(value_type, provenance)?;
        self.push(
            SolveOperation::Convert {
                destination: destination.id,
                operator,
                operand: operand.id,
            },
            provenance,
        );
        self.number(key, destination);
        Ok(destination)
    }

    /// Preserve an already matching value or emit the one implicit numeric
    /// widening admitted by checked DAE construction.
    pub fn coerce_to(
        &mut self,
        value: ProgramRegister<'program>,
        target: &SolveValueType,
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let source = self.register_type(value, provenance)?;
        if source == target {
            return Ok(value);
        }
        let integer_to_real = source.dimensions() == target.dimensions()
            && matches!(source.element_type(), SolveScalarType::Integer(_))
            && matches!(target.element_type(), SolveScalarType::Real { .. });
        if !integer_to_real {
            return Err(SolveProgramConstructionError::TypeMismatch { provenance });
        }
        self.convert(SolveConversionOperator::IntegerToReal, value, provenance)
    }

    pub fn select(
        &mut self,
        condition: ProgramRegister<'program>,
        if_true: ProgramRegister<'program>,
        if_false: ProgramRegister<'program>,
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let condition_type = self.register_type(condition, provenance)?;
        let true_type = self.register_type(if_true, provenance)?.clone();
        let false_type = self.register_type(if_false, provenance)?;
        if condition_type.element_type() != SolveScalarType::Boolean
            || !condition_type.dimensions().is_empty()
            || true_type != *false_type
        {
            return Err(SolveProgramConstructionError::TypeMismatch { provenance });
        }
        let key = true_type
            .dimensions()
            .is_empty()
            .then_some(ValueKey::Select(condition.id, if_true.id, if_false.id));
        if let Some(existing) = self.numbered(key.as_ref()) {
            return Ok(existing);
        }
        let destination = self.issue_register(true_type, provenance)?;
        self.push(
            SolveOperation::Select {
                destination: destination.id,
                condition: condition.id,
                if_true: if_true.id,
                if_false: if_false.id,
            },
            provenance,
        );
        self.number(key, destination);
        Ok(destination)
    }

    pub fn conditional(
        &mut self,
        condition: ProgramRegister<'program>,
        captures: &[ProgramRegister<'program>],
        output_types: Vec<SolveValueType>,
        provenance: Span,
        build_true: impl for<'region> FnOnce(
            &mut TypedProgramBuilder<'region>,
            &[ProgramSlot<'region>],
            &[ProgramSlot<'region>],
        ) -> Result<(), SolveProgramConstructionError>,
        build_false: impl for<'region> FnOnce(
            &mut TypedProgramBuilder<'region>,
            &[ProgramSlot<'region>],
            &[ProgramSlot<'region>],
        ) -> Result<(), SolveProgramConstructionError>,
    ) -> Result<Vec<ProgramRegister<'program>>, SolveProgramConstructionError> {
        self.conditional_chain(
            condition,
            captures,
            Vec::new(),
            output_types,
            provenance,
            build_true,
            build_false,
        )
    }

    /// `if condition then … elseif … else …` over one capture tuple, with
    /// `else_ifs` built by [`Self::conditional_arm`] over the same captures
    /// and output types.
    #[allow(clippy::too_many_arguments)]
    pub fn conditional_chain(
        &mut self,
        condition: ProgramRegister<'program>,
        captures: &[ProgramRegister<'program>],
        else_ifs: Vec<SolveConditionalArm>,
        output_types: Vec<SolveValueType>,
        provenance: Span,
        build_true: impl for<'region> FnOnce(
            &mut TypedProgramBuilder<'region>,
            &[ProgramSlot<'region>],
            &[ProgramSlot<'region>],
        ) -> Result<(), SolveProgramConstructionError>,
        build_false: impl for<'region> FnOnce(
            &mut TypedProgramBuilder<'region>,
            &[ProgramSlot<'region>],
            &[ProgramSlot<'region>],
        ) -> Result<(), SolveProgramConstructionError>,
    ) -> Result<Vec<ProgramRegister<'program>>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let condition_type = self.register_type(condition, provenance)?;
        if condition_type.element_type() != SolveScalarType::Boolean
            || !condition_type.dimensions().is_empty()
            || output_types
                .iter()
                .any(|value_type| !value_type.belongs_to(self.arithmetic))
        {
            return Err(SolveProgramConstructionError::InvalidRegion { provenance });
        }
        let input_types = self.capture_types(captures, provenance)?;
        let if_true = self.build_region(
            input_types.clone(),
            output_types.clone(),
            provenance,
            build_true,
        )?;
        let if_false = self.build_region(input_types, output_types, provenance, build_false)?;
        self.conditional_from_regions(condition, captures, if_true, else_ifs, if_false, provenance)
    }

    /// One `elseif` arm over `captures`. `guard` decides through
    /// [`SolveGuardOutputs::decide`] and rebinds a capture position only
    /// through [`SolveGuardOutputs::rebind`]; a position it leaves alone keeps
    /// its latest value, so it has no output. `body` reads the tuple and
    /// writes `output_types`.
    ///
    /// The guard is run twice: once to learn which positions it rebinds, then
    /// to issue exactly those outputs, ascending. Both runs must rebind the
    /// same positions.
    pub fn conditional_arm(
        &self,
        captures: &[ProgramRegister<'program>],
        output_types: Vec<SolveValueType>,
        provenance: Span,
        guard: impl for<'region> Fn(
            &mut TypedProgramBuilder<'region>,
            &[ProgramSlot<'region>],
            &mut SolveGuardOutputs<'region>,
        ) -> Result<(), SolveProgramConstructionError>,
        body: impl for<'region> FnOnce(
            &mut TypedProgramBuilder<'region>,
            &[ProgramSlot<'region>],
            &[ProgramSlot<'region>],
        ) -> Result<(), SolveProgramConstructionError>,
    ) -> Result<SolveConditionalArm, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let input_types = self.capture_types(captures, provenance)?;
        let decision = SolveValueType::scalar(SolveScalarType::Boolean);
        let dense = std::iter::once(decision.clone())
            .chain(input_types.iter().cloned())
            .collect();
        let mut rebinds = Vec::new();
        self.build_region(
            input_types.clone(),
            dense,
            provenance,
            |region, inputs, outputs| {
                let (&decision, slots) = outputs
                    .split_first()
                    .ok_or(SolveProgramConstructionError::InvalidRegion { provenance })?;
                let mut probe = SolveGuardOutputs {
                    decision,
                    rebinds: GuardRebinds::Probe {
                        slots: slots.to_vec(),
                        rebound: vec![false; slots.len()],
                    },
                    provenance,
                };
                guard(region, inputs, &mut probe)?;
                let GuardRebinds::Probe { slots, rebound } = probe.rebinds else {
                    return Err(SolveProgramConstructionError::InvalidRegion { provenance });
                };
                for (position, (slot, rebound)) in slots.into_iter().zip(rebound).enumerate() {
                    if rebound {
                        rebinds.push(position);
                    } else {
                        let value = region.load(inputs[position], provenance)?;
                        region.store(slot, value, provenance)?;
                    }
                }
                Ok(())
            },
        )?;
        let guard_outputs = std::iter::once(decision)
            .chain(
                rebinds
                    .iter()
                    .map(|&position| input_types[position].clone()),
            )
            .collect();
        let guard = self.build_region(
            input_types.clone(),
            guard_outputs,
            provenance,
            |region, inputs, outputs| {
                let (&decision, slots) = outputs
                    .split_first()
                    .ok_or(SolveProgramConstructionError::InvalidRegion { provenance })?;
                let mut issue = SolveGuardOutputs {
                    decision,
                    rebinds: GuardRebinds::Issue {
                        positions: rebinds.clone(),
                        slots: slots.to_vec(),
                        written: vec![false; slots.len()],
                    },
                    provenance,
                };
                guard(region, inputs, &mut issue)?;
                match issue.rebinds {
                    GuardRebinds::Issue { written, .. } if written.iter().all(|&w| w) => Ok(()),
                    _ => Err(SolveProgramConstructionError::InvalidRegion { provenance }),
                }
            },
        )?;
        let body = self.build_region(input_types, output_types, provenance, body)?;
        Ok(SolveConditionalArm {
            guard,
            rebinds: rebinds.into_boxed_slice(),
            body,
        })
    }

    fn capture_types(
        &self,
        captures: &[ProgramRegister<'program>],
        provenance: Span,
    ) -> Result<Vec<SolveValueType>, SolveProgramConstructionError> {
        captures
            .iter()
            .map(|capture| self.register_type(*capture, provenance).cloned())
            .collect()
    }

    pub fn fold(
        &mut self,
        domain: StructuredIndexDomain,
        initial: &[ProgramRegister<'program>],
        captures: &[ProgramRegister<'program>],
        provenance: Span,
        build: impl for<'region> FnOnce(
            &mut TypedProgramBuilder<'region>,
            &[ProgramSlot<'region>],
            &[ProgramSlot<'region>],
            &[ProgramSlot<'region>],
            &[ProgramSlot<'region>],
        ) -> Result<(), SolveProgramConstructionError>,
    ) -> Result<Vec<ProgramRegister<'program>>, SolveProgramConstructionError> {
        self.fold_with_assigned(
            domain,
            initial,
            captures,
            &[],
            provenance,
            |builder, _, carried, captures, binders, outputs| {
                build(builder, carried, captures, binders, outputs)
            },
        )
    }

    pub fn fold_while(
        &mut self,
        domain: StructuredIndexDomain,
        initial: &[ProgramRegister<'program>],
        captures: &[ProgramRegister<'program>],
        provenance: Span,
        continuation: impl for<'region> FnOnce(
            &mut TypedProgramBuilder<'region>,
            &[ProgramSlot<'region>],
            &[ProgramSlot<'region>],
            &[ProgramSlot<'region>],
            &[ProgramSlot<'region>],
        ) -> Result<(), SolveProgramConstructionError>,
        build: impl for<'region> FnOnce(
            &mut TypedProgramBuilder<'region>,
            &[ProgramSlot<'region>],
            &[ProgramSlot<'region>],
            &[ProgramSlot<'region>],
            &[ProgramSlot<'region>],
        ) -> Result<(), SolveProgramConstructionError>,
    ) -> Result<Vec<ProgramRegister<'program>>, SolveProgramConstructionError> {
        self.fold_while_assigned(
            domain,
            initial,
            (captures, &[]),
            provenance,
            |builder, _, carried, captures, binders, outputs| {
                continuation(builder, carried, captures, binders, outputs)
            },
            |builder, _, carried, captures, binders, outputs| {
                build(builder, carried, captures, binders, outputs)
            },
        )
    }

    pub fn map(
        &mut self,
        domain: StructuredIndexDomain,
        captures: &[ProgramRegister<'program>],
        body_type: SolveValueType,
        provenance: Span,
        build: impl for<'region> FnOnce(
            &mut TypedProgramBuilder<'region>,
            &[ProgramSlot<'region>],
            &[ProgramSlot<'region>],
            ProgramSlot<'region>,
        ) -> Result<(), SolveProgramConstructionError>,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        require_map_domain(&domain, self.arithmetic, provenance)?;
        if !body_type.belongs_to(self.arithmetic) {
            return Err(SolveProgramConstructionError::InvalidMap { provenance });
        }
        let capture_types = self.register_types_for(captures, provenance)?;
        let binder_types = vec![
            SolveValueType::scalar(SolveScalarType::integer(self.arithmetic));
            domain.binders.len()
        ];
        let mut input_types = capture_types.clone();
        input_types.extend(binder_types);
        let capture_count = capture_types.len();
        let body = self.build_region(
            input_types,
            vec![body_type],
            provenance,
            |builder, inputs, outputs| {
                let (captures, binders) = inputs.split_at(capture_count);
                let [output] = outputs else {
                    return Err(SolveProgramConstructionError::InvalidMap { provenance });
                };
                builder.map_body = true;
                build(builder, captures, binders, *output)
            },
        )?;
        self.map_from_region(domain, captures, body, provenance)
    }

    fn build_region(
        &self,
        inputs: Vec<SolveValueType>,
        outputs: Vec<SolveValueType>,
        provenance: Span,
        build: impl for<'region> FnOnce(
            &mut TypedProgramBuilder<'region>,
            &[ProgramSlot<'region>],
            &[ProgramSlot<'region>],
        ) -> Result<(), SolveProgramConstructionError>,
    ) -> Result<SolveProgramRegion, SolveProgramConstructionError> {
        let body = TypedProgram::construct_with_owner(
            self.arithmetic,
            self.available_calls,
            self.assertion_outputs,
            |builder| {
                let input_slots = declare_interface_slots(
                    builder,
                    &inputs,
                    SolveStorageClass::Input,
                    SolveSlotAccess::ReadOnly,
                    provenance,
                )?;
                let output_slots = declare_interface_slots(
                    builder,
                    &outputs,
                    SolveStorageClass::Output,
                    SolveSlotAccess::ReadWrite,
                    provenance,
                )?;
                build(builder, &input_slots, &output_slots)
            },
        )?;
        construct_region(inputs, outputs, body, provenance)
    }

    fn check_conditional_regions(
        &self,
        condition: ProgramRegister<'program>,
        captures: &[ProgramRegister<'program>],
        if_true: &SolveProgramRegion,
        if_false: &SolveProgramRegion,
        provenance: Span,
    ) -> Result<(), SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let condition_type = self.register_type(condition, provenance)?;
        let capture_types = captures
            .iter()
            .map(|capture| self.register_type(*capture, provenance).cloned())
            .collect::<Result<Vec<_>, _>>()?;
        if condition_type.element_type() != SolveScalarType::Boolean
            || !condition_type.dimensions().is_empty()
            || if_true.inputs != if_false.inputs
            || if_true.outputs != if_false.outputs
            || capture_types.as_slice() != if_true.inputs.as_ref()
            || if_true.body.arithmetic() != self.arithmetic
            || if_false.body.arithmetic() != self.arithmetic
            || if_true.provenance != provenance
            || if_false.provenance != provenance
        {
            return Err(SolveProgramConstructionError::InvalidRegion { provenance });
        }
        Ok(())
    }

    fn conditional_from_regions(
        &mut self,
        condition: ProgramRegister<'program>,
        captures: &[ProgramRegister<'program>],
        if_true: SolveProgramRegion,
        else_ifs: Vec<SolveConditionalArm>,
        if_false: SolveProgramRegion,
        provenance: Span,
    ) -> Result<Vec<ProgramRegister<'program>>, SolveProgramConstructionError> {
        self.check_conditional_regions(condition, captures, &if_true, &if_false, provenance)?;
        let without_assigned_state = |region: &SolveProgramRegion| {
            region.body.assigned_state_inputs().is_empty()
                && region.body.assigned_state_outputs().is_empty()
        };
        // A guard returns its decision, then one value per rebound position:
        // positions unique, ascending and in range, each of its capture type.
        let rebinds_are_valid = |arm: &SolveConditionalArm| {
            arm.rebinds.windows(2).all(|pair| pair[0] < pair[1])
                && arm
                    .rebinds
                    .last()
                    .is_none_or(|&last| last < if_true.inputs.len())
                && arm
                    .guard
                    .outputs
                    .split_first()
                    .is_some_and(|(decision, rebound)| {
                        *decision == SolveValueType::scalar(SolveScalarType::Boolean)
                            && rebound.len() == arm.rebinds.len()
                            && rebound
                                .iter()
                                .zip(&arm.rebinds)
                                .all(|(value_type, &position)| {
                                    *value_type == if_true.inputs[position]
                                })
                    })
        };
        let arm_is_valid = |arm: &SolveConditionalArm| {
            [&arm.guard, &arm.body].into_iter().all(|region| {
                region.inputs == if_true.inputs
                    && region.body.arithmetic() == self.arithmetic
                    && region.provenance == provenance
                    && without_assigned_state(region)
            }) && rebinds_are_valid(arm)
                && arm.body.outputs == if_true.outputs
        };
        if !without_assigned_state(&if_true)
            || !without_assigned_state(&if_false)
            || !else_ifs.iter().all(arm_is_valid)
        {
            return Err(SolveProgramConstructionError::InvalidRegion { provenance });
        }
        let destinations = if_true
            .outputs
            .iter()
            .cloned()
            .map(|value_type| self.issue_register(value_type, provenance))
            .collect::<Result<Vec<_>, _>>()?;
        self.push(
            SolveOperation::Conditional {
                condition: condition.id,
                captures: captures
                    .iter()
                    .map(|capture| capture.id)
                    .collect::<Vec<_>>()
                    .into_boxed_slice(),
                destinations: destinations
                    .iter()
                    .map(|destination| destination.id)
                    .collect::<Vec<_>>()
                    .into_boxed_slice(),
                if_true: Box::new(if_true),
                else_ifs: else_ifs.into_boxed_slice(),
                otherwise: Box::new(if_false),
            },
            provenance,
        );
        Ok(destinations)
    }

    fn fold_from_region(
        &mut self,
        domain: StructuredIndexDomain,
        initial: &[ProgramRegister<'program>],
        (captures, state_captures): (
            &[ProgramRegister<'program>],
            &[ProgramAssignedState<'program>],
        ),
        transition: SolveProgramRegion,
        continuation: Option<SolveProgramRegion>,
        provenance: Span,
    ) -> Result<Vec<ProgramRegister<'program>>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        require_fold_domain(&domain, self.arithmetic, provenance)?;
        let state_types = state_captures
            .iter()
            .map(|state| self.assigned_state_type(*state, provenance).cloned())
            .collect::<Result<Vec<_>, _>>()?;
        let carried_types = self.register_types_for(initial, provenance)?;
        let capture_types = self.register_types_for(captures, provenance)?;
        let binder_type = SolveValueType::scalar(SolveScalarType::integer(self.arithmetic));
        let expected_inputs = carried_types
            .iter()
            .chain(&capture_types)
            .cloned()
            .chain(std::iter::repeat_n(binder_type, domain.binders.len()))
            .collect::<Vec<_>>();
        if carried_types.is_empty()
            || transition.body.assigned_state_inputs() != state_types
            || !transition.body.assigned_state_outputs().is_empty()
            || transition.inputs.as_ref() != expected_inputs
            || transition.outputs.as_ref() != carried_types
            || transition.body.arithmetic() != self.arithmetic
            || transition.provenance != provenance
            || continuation.as_ref().is_some_and(|predicate| {
                predicate.body.assigned_state_inputs() != state_types
                    || !predicate.body.assigned_state_outputs().is_empty()
                    || predicate.inputs.as_ref() != expected_inputs
                    || predicate.outputs.as_ref()
                        != [SolveValueType::scalar(SolveScalarType::Boolean)]
                    || predicate.body.arithmetic() != self.arithmetic
                    || predicate.provenance != provenance
            })
        {
            return Err(SolveProgramConstructionError::InvalidFold { provenance });
        }
        let destinations = carried_types
            .into_iter()
            .map(|value_type| self.issue_register(value_type, provenance))
            .collect::<Result<Vec<_>, _>>()?;
        self.push(
            SolveOperation::Fold {
                domain,
                initial: initial
                    .iter()
                    .map(|value| value.id)
                    .collect::<Vec<_>>()
                    .into_boxed_slice(),
                state_captures: state_captures
                    .iter()
                    .map(|state| state.id)
                    .collect::<Vec<_>>()
                    .into_boxed_slice(),
                captures: captures
                    .iter()
                    .map(|value| value.id)
                    .collect::<Vec<_>>()
                    .into_boxed_slice(),
                destinations: destinations
                    .iter()
                    .map(|value| value.id)
                    .collect::<Vec<_>>()
                    .into_boxed_slice(),
                transition: Box::new(transition),
                continuation: continuation.map(Box::new),
            },
            provenance,
        );
        Ok(destinations)
    }

    fn map_from_region(
        &mut self,
        domain: StructuredIndexDomain,
        captures: &[ProgramRegister<'program>],
        body: SolveProgramRegion,
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        require_map_domain(&domain, self.arithmetic, provenance)?;
        let capture_types = self.register_types_for(captures, provenance)?;
        let binder_type = SolveValueType::scalar(SolveScalarType::integer(self.arithmetic));
        let expected_inputs = capture_types
            .iter()
            .cloned()
            .chain(std::iter::repeat_n(binder_type, domain.binders.len()))
            .collect::<Vec<_>>();
        let [body_type] = body.outputs.as_ref() else {
            return Err(SolveProgramConstructionError::InvalidMap { provenance });
        };
        if !body.body.assigned_state_inputs().is_empty()
            || !body.body.assigned_state_outputs().is_empty()
            || body.inputs.as_ref() != expected_inputs
            || body.body.arithmetic() != self.arithmetic
            || body.provenance != provenance
        {
            return Err(SolveProgramConstructionError::InvalidMap { provenance });
        }
        // Mapped finite checks need their point proven in `0..point_count`; replay re-proves it.
        if !fault_flow::mapped_points_bounded(&body, captures.len(), &domain.binders) {
            return Err(SolveProgramConstructionError::InvalidMap { provenance });
        }
        let mut dimensions = domain
            .extents()
            .map_err(|_| SolveProgramConstructionError::InvalidMap { provenance })?
            .into_iter()
            .map(|extent| {
                u32::try_from(extent)
                    .map_err(|_| SolveProgramConstructionError::InvalidMap { provenance })
            })
            .collect::<Result<Vec<_>, _>>()?;
        dimensions.extend_from_slice(body_type.dimensions());
        let result_type = SolveValueType::tensor(body_type.element_type(), dimensions)
            .map_err(|_| SolveProgramConstructionError::InvalidMap { provenance })?;
        let destination = self.issue_register(result_type, provenance)?;
        self.push(
            SolveOperation::Map {
                domain,
                captures: captures
                    .iter()
                    .map(|value| value.id)
                    .collect::<Vec<_>>()
                    .into_boxed_slice(),
                destination: destination.id,
                body: Box::new(body),
            },
            provenance,
        );
        Ok(destination)
    }

    fn register_types_for(
        &self,
        registers: &[ProgramRegister<'program>],
        provenance: Span,
    ) -> Result<Vec<SolveValueType>, SolveProgramConstructionError> {
        registers
            .iter()
            .map(|register| self.register_type(*register, provenance).cloned())
            .collect()
    }

    pub fn fill(
        &mut self,
        value: ProgramRegister<'program>,
        dimensions: Vec<u32>,
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let value_type = self.register_type(value, provenance)?;
        if !value_type.dimensions().is_empty() {
            return Err(SolveProgramConstructionError::TypeMismatch { provenance });
        }
        let aggregate_type = SolveValueType::tensor(value_type.element_type(), dimensions)
            .map_err(|_| SolveProgramConstructionError::InvalidAggregate { provenance })?;
        let destination = self.issue_register(aggregate_type, provenance)?;
        self.push(
            SolveOperation::Fill {
                destination: destination.id,
                value: value.id,
            },
            provenance,
        );
        Ok(destination)
    }

    pub fn construct_aggregate(
        &mut self,
        elements: &[ProgramRegister<'program>],
        dimensions: Vec<u32>,
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let aggregate_type = self.aggregate_type(elements, dimensions, provenance)?;
        let destination = self.issue_register(aggregate_type, provenance)?;
        self.push(
            SolveOperation::ConstructAggregate {
                destination: destination.id,
                elements: elements
                    .iter()
                    .map(|element| element.id)
                    .collect::<Vec<_>>()
                    .into_boxed_slice(),
            },
            provenance,
        );
        Ok(destination)
    }

    pub fn project_element(
        &mut self,
        aggregate: ProgramRegister<'program>,
        indices: Vec<u32>,
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let aggregate_type = self.register_type(aggregate, provenance)?;
        if !indices_in_bounds(aggregate_type.dimensions(), &indices) {
            return Err(SolveProgramConstructionError::InvalidProjection { provenance });
        }
        let value_type = SolveValueType::scalar(aggregate_type.element_type());
        let key = Some(ValueKey::Project(
            aggregate.id,
            indices.clone().into_boxed_slice(),
        ));
        if let Some(existing) = self.numbered(key.as_ref()) {
            return Ok(existing);
        }
        let destination = self.issue_register(value_type, provenance)?;
        self.push(
            SolveOperation::ProjectElement {
                destination: destination.id,
                aggregate: aggregate.id,
                indices: indices.into_boxed_slice(),
            },
            provenance,
        );
        self.number(key, destination);
        Ok(destination)
    }

    pub fn project_element_dynamic(
        &mut self,
        aggregate: ProgramRegister<'program>,
        indices: &[ProgramRegister<'program>],
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let aggregate_type = self.register_type(aggregate, provenance)?;
        let index_types_are_valid = indices.iter().all(|index| {
            self.register_type(*index, provenance)
                .is_ok_and(|value_type| {
                    value_type.dimensions().is_empty()
                        && matches!(value_type.element_type(), SolveScalarType::Integer(_))
                })
        });
        if aggregate_type.dimensions().len() != indices.len() || !index_types_are_valid {
            return Err(SolveProgramConstructionError::InvalidProjection { provenance });
        }
        let value_type = SolveValueType::scalar(aggregate_type.element_type());
        let key = Some(ValueKey::ProjectDynamic(
            aggregate.id,
            indices.iter().map(|index| index.id).collect(),
        ));
        if let Some(existing) = self.numbered(key.as_ref()) {
            return Ok(existing);
        }
        let destination = self.issue_register(value_type, provenance)?;
        self.push(
            SolveOperation::ProjectElementDynamic {
                destination: destination.id,
                aggregate: aggregate.id,
                indices: indices
                    .iter()
                    .map(|index| index.id)
                    .collect::<Vec<_>>()
                    .into_boxed_slice(),
            },
            provenance,
        );
        self.number(key, destination);
        Ok(destination)
    }

    pub fn project_slice(
        &mut self,
        aggregate: ProgramRegister<'program>,
        origin: Vec<u32>,
        dimensions: Vec<u32>,
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let aggregate_type = self.register_type(aggregate, provenance)?;
        let slice_type = SolveValueType::tensor(aggregate_type.element_type(), dimensions)
            .map_err(|_| SolveProgramConstructionError::InvalidProjection { provenance })?;
        if !slice_in_bounds(
            aggregate_type.dimensions(),
            &origin,
            slice_type.dimensions(),
        ) {
            return Err(SolveProgramConstructionError::InvalidProjection { provenance });
        }
        let destination = self.issue_register(slice_type, provenance)?;
        self.push(
            SolveOperation::ProjectSlice {
                destination: destination.id,
                aggregate: aggregate.id,
                origin: origin.into_boxed_slice(),
            },
            provenance,
        );
        Ok(destination)
    }

    pub fn select_element(
        &mut self,
        aggregate: ProgramRegister<'program>,
        indices: &[ProgramRegister<'program>],
        out_of_range: ProgramRegister<'program>,
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let aggregate_type = self.register_type(aggregate, provenance)?.clone();
        let fallback_type = self.register_type(out_of_range, provenance)?;
        let element_type = SolveValueType::scalar(aggregate_type.element_type());
        let index_types_are_valid = indices.iter().all(|index| {
            self.register_type(*index, provenance)
                .is_ok_and(|value_type| {
                    value_type.dimensions().is_empty()
                        && matches!(value_type.element_type(), SolveScalarType::Integer(_))
                })
        });
        if aggregate_type.dimensions().len() != indices.len()
            || *fallback_type != element_type
            || !index_types_are_valid
        {
            return Err(SolveProgramConstructionError::InvalidProjection { provenance });
        }
        let destination = self.issue_register(element_type, provenance)?;
        self.push(
            SolveOperation::SelectElement {
                destination: destination.id,
                aggregate: aggregate.id,
                indices: indices
                    .iter()
                    .map(|index| index.id)
                    .collect::<Vec<_>>()
                    .into_boxed_slice(),
                out_of_range: out_of_range.id,
            },
            provenance,
        );
        Ok(destination)
    }

    pub fn update_element(
        &mut self,
        aggregate: ProgramRegister<'program>,
        value: ProgramRegister<'program>,
        indices: &[ProgramRegister<'program>],
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let aggregate_type = self.register_type(aggregate, provenance)?.clone();
        let value_type = self.register_type(value, provenance)?;
        let element_type = SolveValueType::scalar(aggregate_type.element_type());
        let index_types_are_valid = indices.iter().all(|index| {
            self.register_type(*index, provenance)
                .is_ok_and(|value_type| {
                    value_type.dimensions().is_empty()
                        && matches!(value_type.element_type(), SolveScalarType::Integer(_))
                })
        });
        if aggregate_type.dimensions().len() != indices.len()
            || *value_type != element_type
            || !index_types_are_valid
        {
            return Err(SolveProgramConstructionError::InvalidProjection { provenance });
        }
        let destination = self.issue_register(aggregate_type, provenance)?;
        self.push(
            SolveOperation::UpdateElement {
                destination: destination.id,
                aggregate: aggregate.id,
                value: value.id,
                indices: indices
                    .iter()
                    .map(|index| index.id)
                    .collect::<Vec<_>>()
                    .into_boxed_slice(),
            },
            provenance,
        );
        Ok(destination)
    }

    /// Whether zero-based `indices` address one element of `aggregate`: a
    /// full-rank index inside every extent (never true for an empty extent).
    pub fn element_in_bounds(&self, aggregate: ProgramRegister<'program>, indices: &[u32]) -> bool {
        !indices.is_empty()
            && self
                .register_types
                .get(aggregate.id.0 as usize)
                .is_some_and(|value_type| indices_in_bounds(value_type.dimensions(), indices))
    }

    /// Replace the element at zero-based `indices` of `aggregate` by `value`
    /// when those indices are proved in bounds: the one-element aggregate of
    /// `value` written by a static slice update, which cannot fault. An index
    /// that is not proved in bounds is refused here; the caller keeps the
    /// checked run-time `update_element` for it.
    pub fn update_element_static(
        &mut self,
        aggregate: ProgramRegister<'program>,
        value: ProgramRegister<'program>,
        indices: Vec<u32>,
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let element_type =
            SolveValueType::scalar(self.register_type(aggregate, provenance)?.element_type());
        if !self.element_in_bounds(aggregate, &indices)
            || *self.register_type(value, provenance)? != element_type
        {
            return Err(SolveProgramConstructionError::InvalidProjection { provenance });
        }
        let cell = self.construct_aggregate(&[value], vec![1; indices.len()], provenance)?;
        self.update_slice(aggregate, cell, indices, provenance)
    }

    pub fn update_slice(
        &mut self,
        aggregate: ProgramRegister<'program>,
        value: ProgramRegister<'program>,
        origin: Vec<u32>,
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        require_provenance(provenance)?;
        let aggregate_type = self.register_type(aggregate, provenance)?.clone();
        let value_type = self.register_type(value, provenance)?;
        if aggregate_type.element_type() != value_type.element_type()
            || !slice_in_bounds(
                aggregate_type.dimensions(),
                &origin,
                value_type.dimensions(),
            )
        {
            return Err(SolveProgramConstructionError::InvalidProjection { provenance });
        }
        let destination = self.issue_register(aggregate_type, provenance)?;
        self.push(
            SolveOperation::UpdateSlice {
                destination: destination.id,
                aggregate: aggregate.id,
                value: value.id,
                origin: origin.into_boxed_slice(),
            },
            provenance,
        );
        Ok(destination)
    }

    fn aggregate_type(
        &self,
        elements: &[ProgramRegister<'program>],
        dimensions: Vec<u32>,
        provenance: Span,
    ) -> Result<SolveValueType, SolveProgramConstructionError> {
        let Some(first) = elements.first().copied() else {
            return Err(SolveProgramConstructionError::InvalidAggregate { provenance });
        };
        let first_type = self.register_type(first, provenance)?;
        let aggregate_type = SolveValueType::tensor(first_type.element_type(), dimensions)
            .map_err(|_| SolveProgramConstructionError::InvalidAggregate { provenance })?;
        let element_count = u32::try_from(elements.len())
            .map_err(|_| SolveProgramConstructionError::IdentityOverflow { provenance })?;
        let shape_is_valid = if first_type.dimensions().is_empty() {
            aggregate_type.scalar_count() == element_count
        } else {
            aggregate_type.dimensions().first() == Some(&element_count)
                && aggregate_type.dimensions()[1..] == *first_type.dimensions()
        };
        if !shape_is_valid
            || !elements.iter().all(|element| {
                self.register_type(*element, provenance)
                    .is_ok_and(|candidate| candidate == first_type)
            })
        {
            return Err(SolveProgramConstructionError::InvalidAggregate { provenance });
        }
        Ok(aggregate_type)
    }

    fn slot(
        &self,
        slot: ProgramSlot<'program>,
        provenance: Span,
    ) -> Result<&SolveSlot, SolveProgramConstructionError> {
        self.slots
            .get(slot.id.0 as usize)
            .filter(|candidate| candidate.id == slot.id)
            .ok_or(SolveProgramConstructionError::UnknownSlot { provenance })
    }

    /// The checked type of a register this builder issued.
    pub fn value_type_of(
        &self,
        register: ProgramRegister<'program>,
        provenance: Span,
    ) -> Result<&SolveValueType, SolveProgramConstructionError> {
        self.register_type(register, provenance)
    }

    fn register_type(
        &self,
        register: ProgramRegister<'program>,
        provenance: Span,
    ) -> Result<&SolveValueType, SolveProgramConstructionError> {
        self.register_types
            .get(register.id.0 as usize)
            .ok_or(SolveProgramConstructionError::UnknownRegister { provenance })
    }

    /// The register of an earlier identical single-cell computation.
    fn numbered(&self, key: Option<&ValueKey>) -> Option<ProgramRegister<'program>> {
        key.filter(|_| self.numbered_values)
            .and_then(|key| self.numbering.get(key))
            .map(|&id| ProgramRegister {
                id,
                marker: PhantomData,
            })
    }

    fn number(&mut self, key: Option<ValueKey>, register: ProgramRegister<'program>) {
        if let Some(key) = key {
            self.numbering.insert(key, register.id);
        }
    }

    fn issue_register(
        &mut self,
        value_type: SolveValueType,
        provenance: Span,
    ) -> Result<ProgramRegister<'program>, SolveProgramConstructionError> {
        let id = SolveRegisterId(checked_ordinal(self.register_types.len(), provenance)?);
        self.register_types.push(value_type);
        Ok(ProgramRegister {
            id,
            marker: PhantomData,
        })
    }

    fn push(&mut self, operation: SolveOperation, provenance: Span) {
        self.arithmetic_facts.record(&operation);
        self.operations.push(SolveSpannedOperation {
            operation,
            provenance,
        });
    }
}
