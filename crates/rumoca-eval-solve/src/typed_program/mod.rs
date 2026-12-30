mod algorithm_block;
mod assertions;
mod assigned_state;
mod elements;
mod error;
mod error_bound;
mod linear_solve;
mod native;
pub(crate) mod number;
mod observation;
mod payload;
mod runtime_tensor;
mod shared_entry;
mod tensor;
#[cfg(test)]
mod tests;

use rumoca_core::Span;
use rumoca_core::StructuredIndexDomain;
use rumoca_ir_solve::{
    SolveAlgorithmBlock, SolveBinaryOperator, SolveConditionalArm, SolveOperation,
    SolveProgramRegion, SolvePureCallOwner, SolvePureCallOwnerId, SolvePureCallTable,
    SolveRealFormat, SolveReductionOperator, SolveRegisterId, SolveRuntimeTensorId,
    SolveScalarType, SolveSlotId, SolveStorageClass, SolveTensorViewAxis, SolveValue,
    SolveValueKind, SolveValueType, TypedProgram,
};

pub use algorithm_block::eval_algorithm_method;
pub use assertions::TypedAssertionFailure;
use assertions::{AssertionStop, InvocationCompletion, ObservedAssertion};
pub(crate) use elements::element_matches_type;
use elements::{
    ResolvedTensorViewAxis, increment_coordinate, invalid, invalid_error, modelica_element_offset,
    project_slice, project_tensor_view, row_major_offset, scalar_boolean, scalar_element,
    scalar_integer, select_modelica_element, tensor_view_coordinate,
};
pub use error::TypedProgramEvalError;
pub(crate) use error_bound::ROUNDING_UNIT;
pub use error_bound::{directional_error_bounds, rounding};
use number::{
    eval_binary_element, eval_binary_typed, eval_compare_typed, eval_convert_typed,
    eval_unary_typed,
};
pub(crate) use observation::eval_transaction;
pub use observation::{
    AssertionInvocationEvaluation, AssertionReport, eval_assertion_invocation,
    render_retained_message,
};
use payload::Payload;
pub use runtime_tensor::RuntimeTensorValue;
pub use shared_entry::eval_shared_entry_checked;

#[cfg(test)]
thread_local! {
    /// Payload copies made by aggregate updates on this thread.
    static PAYLOAD_COPIES: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// One runtime value for one typed register or slot.
///
/// A tensor remains one value with one compact shape. Its scalar payload is
/// materialized only at this evaluator boundary; no operation graph is
/// expanded or reconstructed.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct TypedValue {
    value_type: SolveValueType,
    // Registers expose immutable payloads; updates construct a distinct value.
    elements: Payload,
}

impl TypedValue {
    pub fn construct(
        value_type: SolveValueType,
        elements: Vec<SolveValueKind>,
    ) -> Result<Self, TypedValueConstructionError> {
        Self::check_elements(&value_type, &elements)?;
        Ok(Self {
            value_type,
            elements: Payload::of(elements),
        })
    }

    fn check_elements(
        value_type: &SolveValueType,
        elements: &[SolveValueKind],
    ) -> Result<(), TypedValueConstructionError> {
        if elements.len() != value_type.scalar_count() as usize {
            return Err(TypedValueConstructionError::ScalarCountMismatch);
        }
        if elements
            .iter()
            .copied()
            .any(|element| !element_matches_type(element, value_type.element_type()))
        {
            return Err(TypedValueConstructionError::ElementTypeMismatch);
        }
        Ok(())
    }

    #[must_use]
    pub const fn value_type(&self) -> &SolveValueType {
        &self.value_type
    }

    #[must_use]
    pub fn elements(&self) -> &[SolveValueKind] {
        &self.elements
    }

    fn scalar(value: &SolveValue) -> Self {
        Self {
            value_type: value.value_type().clone(),
            elements: Payload::Scalar(value.kind()),
        }
    }

    /// This value with elements rewritten by `update`, which writes exactly
    /// `written`. The payload is rewritten in place when no other
    /// value shares it and copied first otherwise (value semantics).
    fn updated(
        mut self,
        value_type: SolveValueType,
        written: &[SolveValueKind],
        provenance: Span,
        update: impl FnOnce(&mut [SolveValueKind]) -> Option<()>,
    ) -> Result<Self, TypedProgramEvalError> {
        let invalid = || invalid_error("update aggregate", provenance);
        if value_type.scalar_count() as usize != self.elements.len()
            || value_type.element_type() != self.value_type.element_type()
        {
            return Err(invalid());
        }
        if written
            .iter()
            .any(|element| !element_matches_type(*element, value_type.element_type()))
        {
            return Err(invalid());
        }
        #[cfg(test)]
        if self.elements.is_shared() {
            PAYLOAD_COPIES.with(|copies| copies.set(copies.get() + 1));
        }
        update(self.elements.make_mut()).ok_or_else(invalid)?;
        self.value_type = value_type;
        Ok(self)
    }

    fn checked(
        value_type: SolveValueType,
        elements: Vec<SolveValueKind>,
        provenance: Span,
    ) -> Result<Self, TypedProgramEvalError> {
        Self::construct(value_type, elements).map_err(|_| {
            TypedProgramEvalError::InvalidCheckedProgram {
                operation: "construct runtime value",
                provenance,
            }
        })
    }

    fn checked_elements(
        value_type: SolveValueType,
        mut elements: impl ExactSizeIterator<Item = Result<SolveValueKind, TypedProgramEvalError>>,
        provenance: Span,
    ) -> Result<Self, TypedProgramEvalError> {
        if elements.len() != 1 {
            return Self::checked(
                value_type,
                elements.collect::<Result<Vec<_>, _>>()?,
                provenance,
            );
        }
        let element = elements
            .next()
            .ok_or_else(|| invalid_error("construct runtime value", provenance))??;
        Self::check_elements(&value_type, std::slice::from_ref(&element))
            .map_err(|_| invalid_error("construct runtime value", provenance))?;
        Ok(Self {
            value_type,
            elements: Payload::Scalar(element),
        })
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum TypedValueConstructionError {
    ScalarCountMismatch,
    ElementTypeMismatch,
}

impl std::fmt::Display for TypedValueConstructionError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str(match self {
            Self::ScalarCountMismatch => "runtime value scalar count does not match its type",
            Self::ElementTypeMismatch => "runtime value element does not match its type",
        })
    }
}

impl std::error::Error for TypedValueConstructionError {}

/// Evaluate one compiler-issued pure-call owner with compact typed arguments.
pub fn eval_pure_call(
    table: &SolvePureCallTable,
    owner: SolvePureCallOwnerId,
    arguments: &[TypedValue],
) -> Result<Vec<TypedValue>, TypedProgramEvalError> {
    let owner = table
        .owner(owner)
        .ok_or(TypedProgramEvalError::UnknownOwner { owner })?;
    let chain = RecursionChain::ROOT.enter(table, owner.id(), owner.provenance())?;
    eval_owner_in_scope(
        table,
        owner,
        arguments,
        EvaluationMode::primal(AssertionPolicy::Value),
        chain,
        None,
    )?
    .into_complete()
}

/// Evaluate the construction-issued compact directional relation of one
/// typed owner. Arguments and results use the directional site's aggregate
/// primal/tangent ABI; tensor coordinates are materialized only as payload.
pub fn eval_pure_call_directional(
    table: &SolvePureCallTable,
    owner: SolvePureCallOwnerId,
    arguments: &[TypedValue],
) -> Result<Vec<TypedValue>, TypedProgramEvalError> {
    let owner = table
        .owner(owner)
        .ok_or(TypedProgramEvalError::UnknownOwner { owner })?;
    let chain = RecursionChain::ROOT.enter(table, owner.id(), owner.provenance())?;
    eval_owner_in_scope(
        table,
        owner,
        arguments,
        EvaluationMode::directional(AssertionPolicy::Value),
        chain,
        None,
    )?
    .into_complete()
}

/// Evaluate the construction-issued reverse (adjoint) form of one typed owner.
/// Arguments are the primal inputs, then the cotangents of the outputs that
/// carry tangents; results are the primal outputs, then the cotangents of the
/// Real inputs (`SolvePureCallReverseOwner`).
pub fn eval_pure_call_reverse(
    table: &SolvePureCallTable,
    owner: SolvePureCallOwnerId,
    arguments: &[TypedValue],
) -> Result<Vec<TypedValue>, TypedProgramEvalError> {
    let owner = table
        .owner(owner)
        .ok_or(TypedProgramEvalError::UnknownOwner { owner })?;
    let chain = RecursionChain::ROOT.enter(table, owner.id(), owner.provenance())?;
    eval_owner_in_scope(
        table,
        owner,
        arguments,
        EvaluationMode::reverse(AssertionPolicy::Value),
        chain,
        None,
    )?
    .into_complete()
}

/// Evaluate one owner with its source assertions in force: the first failed
/// Error-level assertion ends the call and is returned as the diagnostic
/// failure. Rows never evaluate this way; it serves diagnostics and the
/// construction tests of the assertion owner.
pub fn eval_pure_call_checked(
    table: &SolvePureCallTable,
    owner: SolvePureCallOwnerId,
    arguments: &[TypedValue],
) -> Result<Vec<TypedValue>, TypedProgramEvalError> {
    let owner = table
        .owner(owner)
        .ok_or(TypedProgramEvalError::UnknownOwner { owner })?;
    let chain = RecursionChain::ROOT.enter(table, owner.id(), owner.provenance())?;
    eval_owner(table, owner, arguments, chain)?.into_complete()
}

/// The directional counterpart of [`eval_pure_call_checked`].
pub fn eval_pure_call_directional_checked(
    table: &SolvePureCallTable,
    owner: SolvePureCallOwnerId,
    arguments: &[TypedValue],
) -> Result<Vec<TypedValue>, TypedProgramEvalError> {
    let owner = table
        .owner(owner)
        .ok_or(TypedProgramEvalError::UnknownOwner { owner })?;
    let chain = RecursionChain::ROOT.enter(table, owner.id(), owner.provenance())?;
    eval_directional_owner(table, owner, arguments, chain)?.into_complete()
}

/// The owner of one evaluated frame and its position in a SOLVE-C62
/// recursive group chain: `depth` counts the active invocations of that
/// owner's group along the chain and is zero outside every group.
#[derive(Clone, Copy)]
struct RecursionChain {
    owner: Option<SolvePureCallOwnerId>,
    depth: u32,
}

impl RecursionChain {
    const ROOT: Self = Self {
        owner: None,
        depth: 0,
    };

    /// The chain of a call from this frame to `callee`. Entering a group
    /// from outside it has depth 1; each member-to-member call adds 1.
    fn enter(
        self,
        table: &SolvePureCallTable,
        callee: SolvePureCallOwnerId,
        provenance: Span,
    ) -> Result<Self, TypedProgramEvalError> {
        let Some(group) = table.recursive_group(callee) else {
            return Ok(Self {
                owner: Some(callee),
                depth: 0,
            });
        };
        let depth = if self.owner.is_some_and(|caller| group.contains(caller)) {
            self.depth.saturating_add(1)
        } else {
            1
        };
        if depth > group.depth_limit() {
            return Err(TypedProgramEvalError::RecursionDepthExceeded {
                limit: group.depth_limit(),
                provenance,
            });
        }
        Ok(Self {
            owner: Some(callee),
            depth,
        })
    }
}

#[derive(Clone, Copy)]
enum Direction {
    Primal,
    Directional,
    /// The owner's reverse (adjoint) form.
    Reverse,
}

/// What an Error-level source assertion does to the evaluation that reaches it.
#[derive(Clone, Copy, PartialEq, Eq)]
enum AssertionPolicy {
    /// The invocation stops at the failed assertion and reports it as an
    /// observation; only the checked observation adapter evaluates this way.
    Stop,
    /// A value row: predicate and message outputs are ordinary values and the
    /// scheduled assertion owner alone raises failures.
    Value,
}

#[derive(Clone, Copy)]
struct EvaluationMode<'model> {
    direction: Direction,
    policy: AssertionPolicy,
    entry_plan: Option<&'model rumoca_ir_solve::SharedEntryCallPlan<'model>>,
}

impl EvaluationMode<'_> {
    const fn primal(policy: AssertionPolicy) -> Self {
        Self {
            direction: Direction::Primal,
            policy,
            entry_plan: None,
        }
    }

    const fn directional(policy: AssertionPolicy) -> Self {
        Self {
            direction: Direction::Directional,
            policy,
            entry_plan: None,
        }
    }

    const fn reverse(policy: AssertionPolicy) -> Self {
        Self {
            direction: Direction::Reverse,
            policy,
            entry_plan: None,
        }
    }
}

fn eval_owner<'model>(
    table: &'model SolvePureCallTable,
    owner: &'model SolvePureCallOwner,
    arguments: &[TypedValue],
    chain: RecursionChain,
) -> Result<InvocationCompletion<'model, Vec<TypedValue>>, TypedProgramEvalError> {
    eval_owner_in_scope(
        table,
        owner,
        arguments,
        EvaluationMode::primal(AssertionPolicy::Stop),
        chain,
        None,
    )
}

fn eval_directional_owner<'model>(
    table: &'model SolvePureCallTable,
    owner: &'model SolvePureCallOwner,
    arguments: &[TypedValue],
    chain: RecursionChain,
) -> Result<InvocationCompletion<'model, Vec<TypedValue>>, TypedProgramEvalError> {
    eval_owner_in_scope(
        table,
        owner,
        arguments,
        EvaluationMode::directional(AssertionPolicy::Stop),
        chain,
        None,
    )
}

fn eval_owner_in_scope<'model>(
    table: &'model SolvePureCallTable,
    owner: &'model SolvePureCallOwner,
    arguments: &[TypedValue],
    mode: EvaluationMode<'model>,
    chain: RecursionChain,
    block: Option<&'model SolveAlgorithmBlock>,
) -> Result<InvocationCompletion<'model, Vec<TypedValue>>, TypedProgramEvalError> {
    if !owner.body().runtime_tensor_inputs().is_empty()
        || !owner.body().runtime_tensor_results().is_empty()
    {
        return invalid(
            "transfer runtime tensor through a scalar call",
            owner.provenance(),
        );
    }
    Ok(
        match eval_owner_with_states(
            table,
            owner,
            (arguments, Vec::new(), Vec::new()),
            mode,
            chain,
            block,
        )? {
            InvocationCompletion::Complete {
                values: (values, _, _),
                observations,
            } => InvocationCompletion::Complete {
                values,
                observations,
            },
            InvocationCompletion::Stopped(stop) => InvocationCompletion::Stopped(stop),
            InvocationCompletion::Fault {
                error,
                observations,
                status,
            } => InvocationCompletion::Fault {
                error,
                observations,
                status,
            },
        },
    )
}

/// What an owner invocation returns: its value results and the assigned
/// states it produced (#686), each `None` when the field was never written.
type OwnerResults = (
    Vec<TypedValue>,
    Vec<Option<TypedValue>>,
    Vec<RuntimeTensorValue>,
);

/// One owner invocation, also handing it assigned states and returning the
/// states it produced (#686), in its state-interface order.
fn eval_owner_with_states<'model>(
    table: &'model SolvePureCallTable,
    owner: &'model SolvePureCallOwner,
    (arguments, state_arguments, runtime_arguments): (
        &[TypedValue],
        Vec<Option<TypedValue>>,
        Vec<RuntimeTensorValue>,
    ),
    mode: EvaluationMode<'model>,
    chain: RecursionChain,
    block: Option<&'model SolveAlgorithmBlock>,
) -> Result<InvocationCompletion<'model, OwnerResults>, TypedProgramEvalError> {
    let (inputs, outputs, body) = match mode.direction {
        Direction::Primal => (owner.inputs(), owner.outputs(), owner.body()),
        Direction::Directional => {
            let directional =
                owner
                    .directional()
                    .ok_or(TypedProgramEvalError::InvalidCheckedProgram {
                        operation: "evaluate unavailable directional owner",
                        provenance: owner.provenance(),
                    })?;
            (
                directional.inputs(),
                directional.outputs(),
                directional.body(),
            )
        }
        Direction::Reverse => {
            let reverse = owner
                .reverse()
                .ok_or(TypedProgramEvalError::InvalidCheckedProgram {
                    operation: "evaluate unavailable reverse owner",
                    provenance: owner.provenance(),
                })?;
            (reverse.inputs(), reverse.outputs(), reverse.body())
        }
    };
    validate_arguments(inputs, arguments, owner.provenance())?;
    let mut storage = FrameStorage::default();
    let mut frame = EvalFrame::new(table, body, &mut storage, mode, chain, owner.id());
    frame.block = block;
    frame.bound = block.is_some();
    if state_arguments.len() != body.assigned_state_inputs().len() {
        return Err(TypedProgramEvalError::InvalidCheckedProgram {
            operation: "bind pure-call assigned states",
            provenance: owner.provenance(),
        });
    }
    frame.storage.assigned_inputs = state_arguments;
    frame.bind_runtime_arguments(runtime_arguments, owner.provenance())?;
    for (slot, value) in frame.storage.slots.iter_mut().zip(arguments) {
        *slot = Some(value.clone());
    }
    frame.run();
    frame.retain_invocation(owner, arguments);
    if let Some(error) = frame.fault.take() {
        let status = frame.raised_status();
        return Ok(InvocationCompletion::Fault {
            error,
            observations: frame.observations,
            status,
        });
    }
    if let Some(stop) = frame.stopped.take() {
        return Ok(InvocationCompletion::Stopped(stop));
    }
    let output_start = arguments.len();
    let values = outputs
        .iter()
        .enumerate()
        .map(|(output, _)| {
            frame
                .storage
                .slots
                .get_mut(output_start + output)
                .and_then(Option::take)
                .ok_or(TypedProgramEvalError::InvalidCheckedProgram {
                    operation: "read pure-call output",
                    provenance: owner.provenance(),
                })
        })
        .collect::<Result<Vec<_>, _>>()?;
    let states = frame
        .storage
        .assigned_outputs
        .iter_mut()
        .map(|state| {
            state
                .take()
                .ok_or(TypedProgramEvalError::InvalidCheckedProgram {
                    operation: "read pure-call assigned-state output",
                    provenance: owner.provenance(),
                })
        })
        .collect::<Result<Vec<_>, _>>()?;
    let tensors = frame
        .storage
        .runtime_tensor_results
        .iter_mut()
        .map(|tensor| {
            tensor.take().ok_or_else(|| {
                invalid_error("read pure-call runtime tensor result", owner.provenance())
            })
        })
        .collect::<Result<Vec<_>, _>>()?;
    Ok(InvocationCompletion::Complete {
        values: (values, states, tensors),
        observations: frame.observations,
    })
}

fn validate_arguments(
    inputs: &[SolveValueType],
    arguments: &[TypedValue],
    provenance: Span,
) -> Result<(), TypedProgramEvalError> {
    let invalid = if inputs.len() != arguments.len() {
        Some(arguments.len().min(inputs.len()))
    } else {
        inputs
            .iter()
            .zip(arguments)
            .position(|(expected, actual)| expected != actual.value_type())
    };
    match invalid {
        Some(index) => Err(TypedProgramEvalError::InvalidArgument { index, provenance }),
        None => Ok(()),
    }
}

fn eval_region<'model>(
    table: &'model SolvePureCallTable,
    region: &'model SolveProgramRegion,
    arguments: Vec<TypedValue>,
    storage: &mut FrameStorage,
    mode: EvaluationMode<'model>,
    chain: RecursionChain,
    (owner, block): (SolvePureCallOwnerId, Option<&'model SolveAlgorithmBlock>),
) -> Result<InvocationCompletion<'model, Vec<TypedValue>>, TypedProgramEvalError> {
    let completed = eval_region_assigned(
        table,
        region,
        (arguments, Vec::new()),
        storage,
        mode,
        chain,
        (owner, block),
    )?;
    Ok(match completed {
        InvocationCompletion::Complete {
            values,
            observations,
        } => {
            if !values.states.is_empty() {
                return invalid(
                    "normal region exposed internal assigned state",
                    region.provenance(),
                );
            }
            InvocationCompletion::Complete {
                values: values.normal,
                observations,
            }
        }
        InvocationCompletion::Stopped(stop) => InvocationCompletion::Stopped(stop),
        InvocationCompletion::Fault {
            error,
            observations,
            status,
        } => InvocationCompletion::Fault {
            error,
            observations,
            status,
        },
    })
}

struct AssignedRegionValues {
    normal: Vec<TypedValue>,
    states: Vec<Option<TypedValue>>,
}

fn eval_region_assigned<'model>(
    table: &'model SolvePureCallTable,
    region: &'model SolveProgramRegion,
    arguments: (Vec<TypedValue>, Vec<Option<TypedValue>>),
    storage: &mut FrameStorage,
    mode: EvaluationMode<'model>,
    chain: RecursionChain,
    (owner, block): (SolvePureCallOwnerId, Option<&'model SolveAlgorithmBlock>),
) -> Result<InvocationCompletion<'model, AssignedRegionValues>, TypedProgramEvalError> {
    let (arguments, state_arguments) = arguments;
    if region.body().assigned_state_inputs().len() != state_arguments.len()
        || region
            .body()
            .assigned_state_inputs()
            .iter()
            .zip(&state_arguments)
            .any(|(expected, actual)| {
                actual
                    .as_ref()
                    .is_some_and(|actual| actual.value_type() != expected)
            })
    {
        return invalid(
            "bind structured assigned-state captures",
            region.provenance(),
        );
    }
    if region.inputs().len() != arguments.len()
        || region
            .inputs()
            .iter()
            .zip(&arguments)
            .any(|(expected, actual)| expected != actual.value_type())
    {
        return Err(TypedProgramEvalError::InvalidCheckedProgram {
            operation: "bind structured region captures",
            provenance: region.provenance(),
        });
    }
    let mut frame = EvalFrame::new(table, region.body(), storage, mode, chain, owner);
    // A region frame hands the block to its callees but owns no status slots:
    // a callee's payload passes through it to the bound frame.
    frame.block = block;
    frame.storage.assigned_inputs = state_arguments;
    let output_start = arguments.len();
    for (slot, value) in frame.storage.slots.iter_mut().zip(arguments) {
        *slot = Some(value);
    }
    frame.run();
    if let Some(error) = frame.fault.take() {
        return Ok(InvocationCompletion::Fault {
            error,
            observations: frame.observations,
            status: frame.pending.take(),
        });
    }
    if let Some(stop) = frame.stopped.take() {
        return Ok(InvocationCompletion::Stopped(stop));
    }
    let values = region
        .outputs()
        .iter()
        .enumerate()
        .map(|(output, _)| {
            frame
                .storage
                .slots
                .get_mut(output_start + output)
                .and_then(Option::take)
                .ok_or(TypedProgramEvalError::InvalidCheckedProgram {
                    operation: "read structured region output",
                    provenance: region.provenance(),
                })
        })
        .collect::<Result<Vec<_>, _>>()?;
    let states = frame
        .storage
        .assigned_outputs
        .iter_mut()
        .map(|state| {
            state.take().ok_or_else(|| {
                invalid_error("read structured assigned-state output", region.provenance())
            })
        })
        .collect::<Result<Vec<_>, _>>()?;
    Ok(InvocationCompletion::Complete {
        values: AssignedRegionValues {
            normal: values,
            states,
        },
        observations: frame.observations,
    })
}

/// Register and slot storage one frame runs in. A loop evaluates its body once
/// per domain point in the same storage, so a point allocates none.
#[derive(Default)]
struct FrameStorage {
    slots: Vec<Option<TypedValue>>,
    registers: Vec<Option<TypedValue>>,
    runtime_tensors: Vec<Option<RuntimeTensorValue>>,
    runtime_tensor_results: Vec<Option<RuntimeTensorValue>>,
    assigned_states: Vec<Option<Option<TypedValue>>>,
    assigned_inputs: Vec<Option<TypedValue>>,
    assigned_outputs: Vec<Option<Option<TypedValue>>>,
}

impl FrameStorage {
    /// Empty storage for one run of `program`.
    fn reset(&mut self, program: &TypedProgram) {
        self.slots.clear();
        self.slots.resize_with(program.slots().len(), || None);
        self.registers.clear();
        self.registers
            .resize_with(program.register_types().len(), || None);
        self.runtime_tensors.clear();
        self.runtime_tensors
            .resize_with(program.runtime_tensor_count(), || None);
        self.runtime_tensor_results.clear();
        self.runtime_tensor_results
            .resize_with(program.runtime_tensor_results().len(), || None);
        self.assigned_states.clear();
        self.assigned_states
            .resize_with(program.assigned_state_types().len(), || None);
        self.assigned_inputs.clear();
        self.assigned_outputs.clear();
        self.assigned_outputs
            .resize_with(program.assigned_state_outputs().len(), || None);
    }
}

struct EvalFrame<'model, 'scope> {
    owner: SolvePureCallOwnerId,
    /// The algorithm block whose method or function this frame runs, when
    /// its functions' status bits must survive a fault (#483 EL007).
    block: Option<&'model SolveAlgorithmBlock>,
    /// Whether this frame's slots are status-bound: a lifecycle method or a
    /// bound function owner, never a region frame inside one.
    bound: bool,
    /// Status a faulted callee carried into this region frame, passed on
    /// to the bound frame with this frame's own fault.
    pending: Option<Box<[bool]>>,
    stopped: Option<AssertionStop<'model>>,
    fault: Option<TypedProgramEvalError>,
    observations: Vec<ObservedAssertion<'model>>,
    table: &'model SolvePureCallTable,
    program: &'model TypedProgram,
    mode: EvaluationMode<'model>,
    chain: RecursionChain,
    storage: &'scope mut FrameStorage,
    /// Index of the operation being evaluated.
    operation: usize,
}

impl<'model, 'scope> EvalFrame<'model, 'scope> {
    fn new(
        table: &'model SolvePureCallTable,
        program: &'model TypedProgram,
        storage: &'scope mut FrameStorage,
        mode: EvaluationMode<'model>,
        chain: RecursionChain,
        owner: SolvePureCallOwnerId,
    ) -> Self {
        storage.reset(program);
        Self {
            owner,
            block: None,
            bound: false,
            pending: None,
            stopped: None,
            fault: None,
            observations: Vec::new(),
            table,
            program,
            mode,
            chain,
            storage,
            operation: 0,
        }
    }

    fn run(&mut self) {
        for (index, operation) in self.program.operations().iter().enumerate() {
            self.operation = index;
            if let Err(error) = self.eval_operation(operation.operation(), operation.provenance()) {
                self.fault = Some(error);
            }
            if self.stopped.is_some() || self.fault.is_some() {
                break;
            }
        }
    }

    // SPEC_0021: exhaustive dispatch over the closed typed operation vocabulary.
    // SPEC_0021: Exception - cohesive exhaustive flow stays contiguous so ordering remains auditable.
    #[allow(clippy::too_many_lines)]
    fn eval_operation(
        &mut self,
        operation: &'model SolveOperation,
        provenance: Span,
    ) -> Result<(), TypedProgramEvalError> {
        match operation {
            SolveOperation::RuntimeTensor { tensor } => {
                self.eval_runtime_tensor(tensor, provenance)
            }
            SolveOperation::CheckFinite {
                operand,
                check,
                point,
            } => {
                let value = self.read(*operand, provenance)?;
                let Some(element) = value.elements().iter().position(|value| match value {
                    SolveValueKind::Real64(bits) => !f64::from_bits(*bits).is_finite(),
                    SolveValueKind::Real32(bits) => !f32::from_bits(*bits).is_finite(),
                    _ => true,
                }) else {
                    return Ok(());
                };
                // A mapped check reports the scalar identity Solve IR issued
                // for this point; an unproven point is a malformed program.
                let point = match point {
                    Some(point) => match self.read(*point, provenance)?.elements() {
                        [SolveValueKind::Integer(value)] => u64::try_from(*value).ok().map(Some),
                        _ => None,
                    },
                    None => Some(None),
                };
                let check = point.and_then(|point| check.reported(point)).ok_or(
                    TypedProgramEvalError::InvalidCheckedProgram {
                        operation: "report mapped finite check",
                        provenance,
                    },
                )?;
                Err(TypedProgramEvalError::NonFinite {
                    check,
                    element,
                    provenance,
                })
            }
            SolveOperation::AssignedState { operation } => {
                self.eval_assigned_state(operation, provenance)
            }
            SolveOperation::AssignedConditional { program } => {
                self.eval_assigned_conditional(program, provenance)
            }
            SolveOperation::CheckAssertion {
                predicate_output,
                message_outputs,
                condition,
                captures,
                destinations,
                message,
            } => self.eval_assertion(
                (*predicate_output, message_outputs),
                *condition,
                captures,
                destinations,
                message,
                provenance,
            ),
            SolveOperation::Constant { destination, value } => {
                self.write(*destination, TypedValue::scalar(value), provenance)
            }
            SolveOperation::Load { destination, slot } => {
                let value = self.load_slot(*slot, provenance)?;
                self.write(*destination, value, provenance)
            }
            SolveOperation::Store { slot, source } => {
                let value = self.read(*source, provenance)?.clone();
                self.write_slot(*slot, value, provenance)
            }
            SolveOperation::Unary {
                destination,
                operator,
                operand,
            } => {
                let value =
                    eval_unary_typed(*operator, self.read(*operand, provenance)?, provenance)?;
                self.write(*destination, value, provenance)
            }
            SolveOperation::Binary {
                destination,
                operator,
                lhs,
                rhs,
            } => {
                let value = eval_binary_typed(
                    *operator,
                    self.read(*lhs, provenance)?,
                    self.read(*rhs, provenance)?,
                    provenance,
                )?;
                self.write(*destination, value, provenance)
            }
            SolveOperation::Compare {
                destination,
                operator,
                lhs,
                rhs,
            } => {
                let value = eval_compare_typed(
                    *operator,
                    self.read(*lhs, provenance)?,
                    self.read(*rhs, provenance)?,
                    provenance,
                )?;
                self.write(*destination, value, provenance)
            }
            SolveOperation::Convert {
                destination,
                operator,
                operand,
            } => {
                let destination_type = self.destination_type(*destination, provenance)?.clone();
                let value = eval_convert_typed(
                    *operator,
                    self.read(*operand, provenance)?,
                    destination_type,
                    provenance,
                )?;
                self.write(*destination, value, provenance)
            }
            SolveOperation::Select {
                destination,
                condition,
                if_true,
                if_false,
            } => {
                let selected = if scalar_boolean(self.read(*condition, provenance)?, provenance)? {
                    *if_true
                } else {
                    *if_false
                };
                let value = self.read(selected, provenance)?.clone();
                self.write(*destination, value, provenance)
            }
            SolveOperation::Conditional {
                condition,
                captures,
                destinations,
                if_true,
                else_ifs,
                otherwise,
            } => self.eval_conditional(
                *condition,
                captures,
                destinations,
                (if_true, else_ifs, otherwise),
                provenance,
            ),
            SolveOperation::Map {
                domain,
                captures,
                destination,
                body,
            } => self.eval_map(domain, captures, *destination, body, provenance),
            SolveOperation::Fold {
                domain,
                initial,
                captures,
                state_captures,
                destinations,
                transition,
                continuation,
            } => self.eval_fold(
                domain,
                initial,
                (captures, state_captures),
                destinations,
                (transition, continuation.as_deref()),
                provenance,
            ),
            SolveOperation::Scale {
                destination,
                aggregate,
                scalar,
            } => self.eval_scale(*destination, *aggregate, *scalar, provenance),
            SolveOperation::BroadcastBinary {
                destination,
                operator,
                aggregate,
                scalar,
                scalar_on_lhs,
            } => self.eval_broadcast_binary(
                *destination,
                *operator,
                *aggregate,
                *scalar,
                *scalar_on_lhs,
                provenance,
            ),
            SolveOperation::Transpose {
                destination,
                operand,
            } => self.eval_transpose(*destination, *operand, provenance),
            SolveOperation::MatrixMultiply {
                destination,
                lhs,
                rhs,
            } => self.eval_matrix_multiply(*destination, *lhs, *rhs, provenance),
            SolveOperation::LinearSolve {
                destination,
                matrix,
                rhs,
            } => self.eval_linear_solve(*destination, *matrix, *rhs, provenance),
            SolveOperation::Cross {
                destination,
                lhs,
                rhs,
            } => self.eval_cross(*destination, *lhs, *rhs, provenance),
            SolveOperation::Reduce {
                destination,
                operator,
                operand,
            } => self.eval_reduce(*destination, *operator, *operand, provenance),
            SolveOperation::Identity { destination } => {
                self.eval_identity(*destination, provenance)
            }
            SolveOperation::Diagonal {
                destination,
                operand,
            } => self.eval_diagonal(*destination, *operand, provenance),
            SolveOperation::Concatenate {
                destination,
                axis,
                operands,
            } => self.eval_concatenate(*destination, *axis, operands, provenance),
            SolveOperation::Fill { destination, value } => {
                self.eval_fill(*destination, *value, provenance)
            }
            SolveOperation::ConstructAggregate {
                destination,
                elements,
            } => self.eval_construct(*destination, elements, provenance),
            SolveOperation::ProjectElement {
                destination,
                aggregate,
                indices,
            } => self.eval_project_element(*destination, *aggregate, indices, provenance),
            SolveOperation::ProjectElementDynamic {
                destination,
                aggregate,
                indices,
            } => self.eval_project_element_dynamic(*destination, *aggregate, indices, provenance),
            SolveOperation::ProjectSlice {
                destination,
                aggregate,
                origin,
            } => self.eval_project_slice(*destination, *aggregate, origin, provenance),
            SolveOperation::ProjectView {
                destination,
                aggregate,
                axes,
            } => self.eval_project_view(*destination, *aggregate, axes, provenance),
            SolveOperation::SelectElement {
                destination,
                aggregate,
                indices,
                out_of_range,
            } => self.eval_select_element(
                *destination,
                *aggregate,
                indices,
                *out_of_range,
                provenance,
            ),
            SolveOperation::UpdateElement {
                destination,
                aggregate,
                value,
                indices,
            } => self.eval_update_element(*destination, *aggregate, *value, indices, provenance),
            SolveOperation::UpdateSlice {
                destination,
                aggregate,
                value,
                origin,
            } => self.eval_update_slice(*destination, *aggregate, *value, origin, provenance),
            SolveOperation::UpdateView {
                destination,
                aggregate,
                value,
                axes,
            } => self.eval_update_view(*destination, *aggregate, *value, axes, provenance),
            SolveOperation::Call {
                owner,
                arguments,
                destinations,
                state_arguments,
                state_destinations,
                runtime_arguments,
                runtime_destinations,
                ..
            } => self.eval_call(
                *owner,
                (arguments, state_arguments, runtime_arguments),
                (destinations, state_destinations, runtime_destinations),
                provenance,
            ),
            SolveOperation::Native {
                body,
                operands,
                destinations,
            } => self.eval_native(*body, operands, destinations, provenance),
        }
    }

    fn eval_fill(
        &mut self,
        destination: SolveRegisterId,
        value: SolveRegisterId,
        provenance: Span,
    ) -> Result<(), TypedProgramEvalError> {
        let element = scalar_element(self.read(value, provenance)?, provenance)?;
        let value_type = self.destination_type(destination, provenance)?.clone();
        let count = value_type.scalar_count() as usize;
        let elements = payload::fill(value_type.element_type(), count, element, provenance)?;
        let value = TypedValue {
            value_type,
            elements,
        };
        self.write(destination, value, provenance)
    }

    fn eval_fold(
        &mut self,
        domain: &StructuredIndexDomain,
        initial: &[SolveRegisterId],
        (captures, state_captures): (&[SolveRegisterId], &[rumoca_ir_solve::SolveAssignedStateId]),
        destinations: &[SolveRegisterId],
        (transition, continuation): (
            &'model SolveProgramRegion,
            Option<&'model SolveProgramRegion>,
        ),
        provenance: Span,
    ) -> Result<(), TypedProgramEvalError> {
        let mut carried = initial
            .iter()
            .map(|value| self.read_owned(*value, provenance))
            .collect::<Result<Vec<_>, _>>()?;
        let captures = captures
            .iter()
            .map(|value| self.read_owned(*value, provenance))
            .collect::<Result<Vec<_>, _>>()?;
        let state_captures = state_captures
            .iter()
            .map(|state| self.read_assigned(*state, provenance).cloned())
            .collect::<Result<Vec<_>, _>>()?;
        let tuples = domain
            .index_tuple_iter()
            .map_err(|_| invalid_error("iterate compact fold domain", provenance))?;
        let mut storage = FrameStorage::default();
        for tuple in tuples {
            // MLS §11.2.3: a bounded `while` stops before the first pass whose
            // condition is false, with the tuple that pass would have read.
            let continues = match continuation {
                Some(continuation) => self.fold_continues(
                    continuation,
                    (&carried, &captures),
                    &state_captures,
                    &tuple,
                    provenance,
                )?,
                None => Some(true),
            };
            match continues {
                None => return Ok(()),
                Some(false) => break,
                Some(true) => {}
            }
            let mut arguments = carried;
            arguments.extend(captures.iter().cloned());
            arguments.extend(
                tuple
                    .iter()
                    .copied()
                    .map(|value| self.fold_binder(value, provenance))
                    .collect::<Result<Vec<_>, _>>()?,
            );
            let completed = eval_region_assigned(
                self.table,
                transition,
                (arguments, state_captures.clone()),
                &mut storage,
                self.mode,
                self.chain,
                (self.owner, self.block),
            )?;
            let Some(updated) = self.accept_completion_at(completed, Some(&tuple)) else {
                return Ok(());
            };
            if !updated.states.is_empty() {
                return invalid("fold publishes optional carried outputs", provenance);
            }
            carried = updated.normal;
        }
        if carried.len() != destinations.len() {
            return invalid("transfer compact fold outputs", provenance);
        }
        for (destination, value) in destinations.iter().zip(carried) {
            self.write(*destination, value, provenance)?;
        }
        Ok(())
    }

    /// Whether an early-exit fold runs its next pass: its continuation region
    /// evaluated on the carried tuple, the captures and the pass's binders.
    fn fold_continues(
        &mut self,
        continuation: &'model SolveProgramRegion,
        (carried, captures): (&[TypedValue], &[TypedValue]),
        state_captures: &[Option<TypedValue>],
        point: &[i64],
        provenance: Span,
    ) -> Result<Option<bool>, TypedProgramEvalError> {
        let mut arguments = carried.to_vec();
        arguments.extend(captures.iter().cloned());
        arguments.extend(
            point
                .iter()
                .copied()
                .map(|value| self.fold_binder(value, provenance))
                .collect::<Result<Vec<_>, _>>()?,
        );
        let completed = eval_region_assigned(
            self.table,
            continuation,
            (arguments, state_captures.to_vec()),
            &mut FrameStorage::default(),
            self.mode,
            self.chain,
            (self.owner, self.block),
        )?;
        let Some(predicate) = self.accept_completion_at(completed, Some(point)) else {
            return Ok(None);
        };
        if !predicate.states.is_empty() {
            return invalid("fold predicate publishes internal state", provenance);
        }
        match predicate.normal.as_slice() {
            [value] if value.elements() == [SolveValueKind::Boolean(false)] => Ok(Some(false)),
            [value] if value.elements() == [SolveValueKind::Boolean(true)] => Ok(Some(true)),
            _ => invalid("evaluate compact fold continuation", provenance),
        }
    }

    fn eval_map(
        &mut self,
        domain: &StructuredIndexDomain,
        captures: &[SolveRegisterId],
        destination: SolveRegisterId,
        body: &'model SolveProgramRegion,
        provenance: Span,
    ) -> Result<(), TypedProgramEvalError> {
        let captures = captures
            .iter()
            .map(|value| self.read(*value, provenance).cloned())
            .collect::<Result<Vec<_>, _>>()?;
        let value_type = self.destination_type(destination, provenance)?.clone();
        let mut elements = Vec::with_capacity(value_type.scalar_count() as usize);
        let tuples = domain
            .index_tuple_iter()
            .map_err(|_| invalid_error("iterate compact map domain", provenance))?;
        let mut storage = FrameStorage::default();
        for tuple in tuples {
            let mut arguments = captures.clone();
            arguments.extend(
                tuple
                    .iter()
                    .copied()
                    .map(|value| self.fold_binder(value, provenance))
                    .collect::<Result<Vec<_>, _>>()?,
            );
            let completed = eval_region(
                self.table,
                body,
                arguments,
                &mut storage,
                self.mode,
                self.chain,
                (self.owner, self.block),
            )?;
            let Some(outputs) = self.accept_completion_at(completed, Some(&tuple)) else {
                return Ok(());
            };
            let [output] = outputs.as_slice() else {
                return invalid("collect compact map output", provenance);
            };
            elements.extend_from_slice(output.elements());
        }
        self.write(
            destination,
            TypedValue::checked(value_type, elements, provenance)?,
            provenance,
        )
    }

    fn fold_binder(
        &self,
        value: i64,
        provenance: Span,
    ) -> Result<TypedValue, TypedProgramEvalError> {
        let value_type = SolveValueType::scalar(SolveScalarType::integer(self.table.arithmetic()));
        TypedValue::checked(value_type, vec![SolveValueKind::Integer(value)], provenance)
    }

    fn eval_conditional(
        &mut self,
        condition: SolveRegisterId,
        captures: &[SolveRegisterId],
        destinations: &[SolveRegisterId],
        (if_true, else_ifs, otherwise): (
            &'model SolveProgramRegion,
            &'model [SolveConditionalArm],
            &'model SolveProgramRegion,
        ),
        provenance: Span,
    ) -> Result<(), TypedProgramEvalError> {
        let mut tuple = captures
            .iter()
            .map(|capture| self.read_owned(*capture, provenance))
            .collect::<Result<Vec<_>, _>>()?;
        let run = |this: &mut Self, region, arguments| {
            let completed = eval_region(
                this.table,
                region,
                arguments,
                &mut FrameStorage::default(),
                this.mode,
                this.chain,
                (this.owner, this.block),
            )?;
            Ok::<_, TypedProgramEvalError>(this.accept_completion(completed))
        };
        // Guards run in order and only until one holds: each returns its
        // Boolean and the values it rebinds, which replace those positions
        // for every later region.
        let mut selected =
            scalar_boolean(self.read(condition, provenance)?, provenance)?.then_some(if_true);
        for arm in else_ifs {
            if selected.is_some() {
                break;
            }
            let Some(returned) = run(self, arm.guard(), tuple.clone())? else {
                return Ok(());
            };
            if Self::apply_guard_outputs(&mut tuple, arm.rebinds(), returned, provenance)? {
                selected = Some(arm.body());
            }
        }
        let Some(outputs) = run(self, selected.unwrap_or(otherwise), tuple)? else {
            return Ok(());
        };
        if outputs.len() != destinations.len() {
            return invalid("transfer structured region outputs", provenance);
        }
        for (destination, value) in destinations.iter().zip(outputs) {
            self.write(*destination, value, provenance)?;
        }
        Ok(())
    }

    fn apply_guard_outputs(
        tuple: &mut [TypedValue],
        rebinds: &[usize],
        returned: Vec<TypedValue>,
        provenance: Span,
    ) -> Result<bool, TypedProgramEvalError> {
        let mut returned = returned.into_iter();
        let Some(taken) = returned.next() else {
            return invalid("transfer a conditional guard's outputs", provenance);
        };
        for (&position, value) in rebinds.iter().zip(returned) {
            let Some(entry) = tuple.get_mut(position) else {
                return invalid("transfer a conditional guard's outputs", provenance);
            };
            *entry = value;
        }
        scalar_boolean(&taken, provenance)
    }

    fn eval_construct(
        &mut self,
        destination: SolveRegisterId,
        elements: &[SolveRegisterId],
        provenance: Span,
    ) -> Result<(), TypedProgramEvalError> {
        let elements = elements
            .iter()
            .map(|element| {
                self.read(*element, provenance)
                    .map(|value| value.elements())
            })
            .collect::<Result<Vec<_>, _>>()?
            .into_iter()
            .flatten()
            .copied()
            .collect();
        let value = TypedValue::checked(
            self.destination_type(destination, provenance)?.clone(),
            elements,
            provenance,
        )?;
        self.write(destination, value, provenance)
    }

    fn eval_project_element(
        &mut self,
        destination: SolveRegisterId,
        aggregate: SolveRegisterId,
        indices: &[u32],
        provenance: Span,
    ) -> Result<(), TypedProgramEvalError> {
        let aggregate = self.read(aggregate, provenance)?;
        let offset = row_major_offset(aggregate.value_type.dimensions(), indices)
            .ok_or(invalid_error("project aggregate element", provenance))?;
        let element = aggregate
            .elements
            .get(offset)
            .copied()
            .ok_or(invalid_error("project aggregate element", provenance))?;
        let value = TypedValue::checked(
            self.destination_type(destination, provenance)?.clone(),
            vec![element],
            provenance,
        )?;
        self.write(destination, value, provenance)
    }

    fn eval_project_slice(
        &mut self,
        destination: SolveRegisterId,
        aggregate: SolveRegisterId,
        origin: &[u32],
        provenance: Span,
    ) -> Result<(), TypedProgramEvalError> {
        let aggregate = self.read(aggregate, provenance)?;
        let value_type = self.destination_type(destination, provenance)?.clone();
        let elements = project_slice(aggregate, origin, &value_type, provenance)?;
        let value = TypedValue::checked(value_type, elements, provenance)?;
        self.write(destination, value, provenance)
    }

    fn eval_project_view(
        &mut self,
        destination: SolveRegisterId,
        aggregate: SolveRegisterId,
        axes: &[SolveTensorViewAxis],
        provenance: Span,
    ) -> Result<(), TypedProgramEvalError> {
        let axes = self.resolve_tensor_view_axes(axes, provenance)?;
        let aggregate = self.read(aggregate, provenance)?;
        let value_type = self.destination_type(destination, provenance)?.clone();
        let elements = project_tensor_view(
            aggregate.value_type.dimensions(),
            &aggregate.elements,
            &axes,
            &value_type,
            provenance,
        )?;
        let value = TypedValue::checked(value_type, elements, provenance)?;
        self.write(destination, value, provenance)
    }

    fn eval_project_element_dynamic(
        &mut self,
        destination: SolveRegisterId,
        aggregate: SolveRegisterId,
        indices: &[SolveRegisterId],
        provenance: Span,
    ) -> Result<(), TypedProgramEvalError> {
        let coordinates = indices
            .iter()
            .map(|index| scalar_integer(self.read(*index, provenance)?, provenance))
            .collect::<Result<Vec<_>, _>>()?;
        let element =
            select_modelica_element(self.read(aggregate, provenance)?, &coordinates, provenance)?;
        let value = TypedValue::checked(
            self.destination_type(destination, provenance)?.clone(),
            vec![element],
            provenance,
        )?;
        self.write(destination, value, provenance)
    }

    fn eval_select_element(
        &mut self,
        destination: SolveRegisterId,
        aggregate: SolveRegisterId,
        indices: &[SolveRegisterId],
        out_of_range: SolveRegisterId,
        provenance: Span,
    ) -> Result<(), TypedProgramEvalError> {
        let coordinates = indices
            .iter()
            .map(|index| scalar_integer(self.read(*index, provenance)?, provenance))
            .collect::<Result<Vec<_>, _>>()?;
        let fallback = scalar_element(self.read(out_of_range, provenance)?, provenance)?;
        let element = match select_modelica_element(
            self.read(aggregate, provenance)?,
            &coordinates,
            provenance,
        ) {
            Ok(element) => element,
            Err(TypedProgramEvalError::TensorIndexOutOfBounds { .. }) => fallback,
            Err(error) => return Err(error),
        };
        let value = TypedValue::checked(
            self.destination_type(destination, provenance)?.clone(),
            vec![element],
            provenance,
        )?;
        self.write(destination, value, provenance)
    }

    fn eval_update_element(
        &mut self,
        destination: SolveRegisterId,
        aggregate: SolveRegisterId,
        value: SolveRegisterId,
        indices: &[SolveRegisterId],
        provenance: Span,
    ) -> Result<(), TypedProgramEvalError> {
        let coordinates = indices
            .iter()
            .map(|index| scalar_integer(self.read(*index, provenance)?, provenance))
            .collect::<Result<Vec<_>, _>>()?;
        let element = scalar_element(self.read(value, provenance)?, provenance)?;
        let aggregate = self.read_owned(aggregate, provenance)?;
        let offset = modelica_element_offset(
            aggregate.value_type.dimensions(),
            &coordinates,
            "update aggregate element",
            provenance,
        )?;
        let destination_type = self.destination_type(destination, provenance)?.clone();
        let value = aggregate.updated(destination_type, &[element], provenance, |elements| {
            *elements.get_mut(offset)? = element;
            Some(())
        })?;
        self.write(destination, value, provenance)
    }

    fn eval_update_slice(
        &mut self,
        destination: SolveRegisterId,
        aggregate: SolveRegisterId,
        value: SolveRegisterId,
        origin: &[u32],
        provenance: Span,
    ) -> Result<(), TypedProgramEvalError> {
        let update = self.read(value, provenance)?.clone();
        let aggregate = self.read_owned(aggregate, provenance)?;
        let aggregate_dimensions = aggregate.value_type.dimensions().to_vec();
        let dimensions = update.value_type.dimensions();
        let mut coordinate = vec![0u32; dimensions.len()];
        let mut offsets = Vec::with_capacity(update.elements.len());
        for _ in update.elements.iter() {
            let destination_coordinate = coordinate
                .iter()
                .zip(origin)
                .map(|(coordinate, origin)| coordinate.checked_add(*origin))
                .collect::<Option<Vec<_>>>()
                .ok_or(invalid_error("update aggregate slice", provenance))?;
            offsets.push(
                row_major_offset(&aggregate_dimensions, &destination_coordinate)
                    .ok_or(invalid_error("update aggregate slice", provenance))?,
            );
            increment_coordinate(&mut coordinate, dimensions);
        }
        let destination_type = self.destination_type(destination, provenance)?.clone();
        let value =
            aggregate.updated(destination_type, &update.elements, provenance, |elements| {
                for (offset, element) in offsets.iter().zip(update.elements.iter()) {
                    *elements.get_mut(*offset)? = *element;
                }
                Some(())
            })?;
        self.write(destination, value, provenance)
    }

    fn eval_update_view(
        &mut self,
        destination: SolveRegisterId,
        aggregate: SolveRegisterId,
        value: SolveRegisterId,
        axes: &[SolveTensorViewAxis],
        provenance: Span,
    ) -> Result<(), TypedProgramEvalError> {
        let axes = self.resolve_tensor_view_axes(axes, provenance)?;
        let update = self.read(value, provenance)?.clone();
        let aggregate = self.read_owned(aggregate, provenance)?;
        let aggregate_dimensions = aggregate.value_type.dimensions().to_vec();
        let dimensions = update.value_type.dimensions();
        let mut coordinate = vec![0u32; dimensions.len()];
        let mut offsets = Vec::with_capacity(update.elements.len());
        for _ in update.elements.iter() {
            let destination_coordinate = tensor_view_coordinate(&axes, &coordinate, provenance)?;
            offsets.push(
                row_major_offset(&aggregate_dimensions, &destination_coordinate)
                    .ok_or(invalid_error("update aggregate view", provenance))?,
            );
            increment_coordinate(&mut coordinate, dimensions);
        }
        let destination_type = self.destination_type(destination, provenance)?.clone();
        let value =
            aggregate.updated(destination_type, &update.elements, provenance, |elements| {
                for (offset, element) in offsets.iter().zip(update.elements.iter()) {
                    *elements.get_mut(*offset)? = *element;
                }
                Some(())
            })?;
        self.write(destination, value, provenance)
    }

    fn resolve_tensor_view_axes(
        &self,
        axes: &[SolveTensorViewAxis],
        provenance: Span,
    ) -> Result<Vec<ResolvedTensorViewAxis>, TypedProgramEvalError> {
        axes.iter()
            .map(|axis| match *axis {
                SolveTensorViewAxis::Index(index) => {
                    scalar_integer(self.read(index, provenance)?, provenance)?
                        .checked_sub(1)
                        .and_then(|index| u32::try_from(index).ok())
                        .map(ResolvedTensorViewAxis::Index)
                        .ok_or(invalid_error("resolve aggregate view index", provenance))
                }
                SolveTensorViewAxis::Span { origin, .. } => {
                    Ok(ResolvedTensorViewAxis::Span { origin })
                }
                // Each retained element is then checked against its axis.
                SolveTensorViewAxis::Window { start, .. } => {
                    scalar_integer(self.read(start, provenance)?, provenance)?
                        .checked_sub(1)
                        .and_then(|origin| u32::try_from(origin).ok())
                        .map(|origin| ResolvedTensorViewAxis::Span { origin })
                        .ok_or(invalid_error("resolve aggregate view window", provenance))
                }
            })
            .collect()
    }

    fn eval_call(
        &mut self,
        owner: SolvePureCallOwnerId,
        (arguments, state_arguments, runtime_arguments): (
            &[SolveRegisterId],
            &[rumoca_ir_solve::SolveAssignedStateId],
            &[SolveRuntimeTensorId],
        ),
        (destinations, state_destinations, runtime_destinations): (
            &[SolveRegisterId],
            &[rumoca_ir_solve::SolveAssignedStateId],
            &[SolveRuntimeTensorId],
        ),
        provenance: Span,
    ) -> Result<(), TypedProgramEvalError> {
        let arguments = arguments
            .iter()
            .map(|argument| self.read(*argument, provenance).cloned())
            .collect::<Result<Vec<_>, _>>()?;
        // A forwarded record field (#686): its value or absence, unchecked.
        let state_arguments = state_arguments
            .iter()
            .map(|state| self.read_assigned(*state, provenance).cloned())
            .collect::<Result<Vec<_>, _>>()?;
        let runtime_arguments = runtime_arguments
            .iter()
            .map(|&tensor| self.read_runtime_tensor(tensor, provenance).cloned())
            .collect::<Result<Vec<_>, _>>()?;
        let (called, mode) = match self.mode.entry_plan {
            Some(plan) => shared_entry::resolve_entry_call(
                plan,
                self.program,
                self.operation,
                provenance,
                self.mode.policy,
            )?,
            None => (
                self.table
                    .owner(owner)
                    .ok_or(TypedProgramEvalError::UnknownOwner { owner })?,
                self.mode,
            ),
        };
        let chain = self.chain.enter(self.table, called.id(), provenance)?;
        // Status is a primal effect: directional evaluation never carries it.
        let block = self
            .block
            .filter(|_| matches!(mode.direction, Direction::Primal));
        let completed = eval_owner_with_states(
            self.table,
            called,
            (&arguments, state_arguments, runtime_arguments),
            mode,
            chain,
            block,
        )?;
        let Some((outputs, states, tensors)) = self.accept_completion(completed) else {
            return Ok(());
        };
        if states.len() != state_destinations.len() {
            return invalid("transfer pure-call assigned states", provenance);
        }
        for (destination, state) in state_destinations.iter().zip(states) {
            self.write_assigned(*destination, state, provenance)?;
        }
        if tensors.len() != runtime_destinations.len() {
            return invalid("transfer pure-call runtime tensor results", provenance);
        }
        for (&destination, tensor) in runtime_destinations.iter().zip(tensors) {
            self.write_runtime_tensor(destination, tensor, provenance)?;
        }
        self.transfer_call_outputs(outputs, destinations, provenance)
    }

    /// This frame's status slots, in signal order: the block's signal status
    /// slots for a lifecycle method, its binding's slots for a function.
    /// `None` for a frame with no status channels: one outside a block, a
    /// region frame, or a function the block does not bind.
    fn status_slots(&self) -> Option<Vec<usize>> {
        let block = self.block.filter(|_| self.bound)?;
        if self.owner == SolvePureCallOwnerId::LIFECYCLE_METHOD {
            return Some(
                block
                    .slots()
                    .iter()
                    .enumerate()
                    .filter(|(_, slot)| slot.storage() == SolveStorageClass::SignalStatus)
                    .map(|(index, _)| index)
                    .collect(),
            );
        }
        block
            .status_binding(self.owner)
            .map(|binding| binding.slots().iter().map(|slot| slot.index()).collect())
    }

    /// The bits this frame has raised so far, when it is a bound function.
    fn raised_status(&self) -> Option<Box<[bool]>> {
        if self.owner == SolvePureCallOwnerId::LIFECYCLE_METHOD {
            return None;
        }
        Some(
            self.status_slots()?
                .into_iter()
                .map(|slot| {
                    self.storage
                        .slots
                        .get(slot)
                        .and_then(Option::as_ref)
                        .is_some_and(|value| value.elements() == [SolveValueKind::Boolean(true)])
                })
                .collect(),
        )
    }

    /// Take a faulted callee's or region's raised bits before the fault
    /// unwinds further: a bound frame unions them into its status slots
    /// (earlier bits stay), a region frame keeps them for its own fault.
    pub(super) fn absorb_status(&mut self, status: &[bool]) {
        if !self.bound {
            let pending = self
                .pending
                .get_or_insert_with(|| vec![false; status.len()].into_boxed_slice());
            for (kept, &raised) in pending.iter_mut().zip(status) {
                *kept |= raised;
            }
            return;
        }
        self.union_status(status);
    }

    /// Union `status` into this bound frame's status slots.
    fn union_status(&mut self, status: &[bool]) {
        let Some(slots) = self.status_slots() else {
            return;
        };
        for (&raised, slot) in status.iter().zip(slots) {
            if raised && let Some(value) = self.storage.slots.get_mut(slot) {
                *value = Some(TypedValue::scalar(&SolveValue::boolean(true)));
            }
        }
    }

    fn transfer_call_outputs(
        &mut self,
        outputs: Vec<TypedValue>,
        destinations: &[SolveRegisterId],
        provenance: Span,
    ) -> Result<(), TypedProgramEvalError> {
        if outputs.len() != destinations.len() {
            return invalid("transfer pure-call outputs", provenance);
        }
        for (destination, value) in destinations.iter().zip(outputs) {
            self.write(*destination, value, provenance)?;
        }
        Ok(())
    }

    /// The value of `register`, moved out when this operation is its last
    /// reader and shared otherwise.
    fn read_owned(
        &mut self,
        register: SolveRegisterId,
        provenance: Span,
    ) -> Result<TypedValue, TypedProgramEvalError> {
        if self.program.register_moves_at(register, self.operation)
            && let Some(value) = self
                .storage
                .registers
                .get_mut(register.index())
                .and_then(Option::take)
        {
            return Ok(value);
        }
        self.read(register, provenance).cloned()
    }

    /// The value of `slot`, moved out at the last load of a read-only slot.
    fn load_slot(
        &mut self,
        slot: SolveSlotId,
        provenance: Span,
    ) -> Result<TypedValue, TypedProgramEvalError> {
        if self.program.slot_last_load_at(slot, self.operation)
            && let Some(value) = self
                .storage
                .slots
                .get_mut(slot.index())
                .and_then(Option::take)
        {
            return Ok(value);
        }
        self.read_slot(slot, provenance).cloned()
    }

    fn read(
        &self,
        register: SolveRegisterId,
        provenance: Span,
    ) -> Result<&TypedValue, TypedProgramEvalError> {
        self.storage
            .registers
            .get(register.index())
            .and_then(Option::as_ref)
            .ok_or(invalid_error("read register", provenance))
    }

    fn write(
        &mut self,
        register: SolveRegisterId,
        value: TypedValue,
        provenance: Span,
    ) -> Result<(), TypedProgramEvalError> {
        if self.destination_type(register, provenance)? != value.value_type() {
            return invalid("write register", provenance);
        }
        let destination = self
            .storage
            .registers
            .get_mut(register.index())
            .ok_or(invalid_error("write register", provenance))?;
        if destination.replace(value).is_some() {
            return invalid("redefine register", provenance);
        }
        Ok(())
    }

    fn destination_type(
        &self,
        register: SolveRegisterId,
        provenance: Span,
    ) -> Result<&SolveValueType, TypedProgramEvalError> {
        self.program
            .register_types()
            .get(register.index())
            .ok_or(invalid_error("resolve register type", provenance))
    }

    fn read_slot(
        &self,
        slot: SolveSlotId,
        provenance: Span,
    ) -> Result<&TypedValue, TypedProgramEvalError> {
        self.storage
            .slots
            .get(slot.index())
            .and_then(Option::as_ref)
            .ok_or(invalid_error("read slot", provenance))
    }

    fn write_slot(
        &mut self,
        slot: SolveSlotId,
        value: TypedValue,
        provenance: Span,
    ) -> Result<(), TypedProgramEvalError> {
        let expected = self
            .program
            .slots()
            .get(slot.index())
            .ok_or(invalid_error("resolve slot type", provenance))?;
        if expected.value_type() != value.value_type() {
            return invalid("write slot", provenance);
        }
        let destination = self
            .storage
            .slots
            .get_mut(slot.index())
            .ok_or(invalid_error("write slot", provenance))?;
        *destination = Some(value);
        Ok(())
    }
}
