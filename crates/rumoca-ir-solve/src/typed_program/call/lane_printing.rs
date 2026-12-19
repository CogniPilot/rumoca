//! Facts a lane target needs before it prints a pure-call table: which
//! operation kinds the table holds, whether it recurses, and the workspace one
//! lane occupies.

use rumoca_core::Span;
use serde::Serialize;

use super::{SolvePureCallForms, SolvePureCallTable, SpecializedFrames};
use crate::{
    SolveOperation, SolveScalarType, SolveSpannedOperation, SolveValueType, SolveVisitor,
    TypedProgram,
};

/// The printed name of `operation`'s kind in `program`: its serialized tag,
/// or `tag.variant` for a variant a printer may lack: an `elseif` chain, a
/// fold that captures assigned states, a call with assigned-state or runtime
/// arguments, a matrix product of non-Real elements. Every unary, binary,
/// conversion and reduction operator the program builder admits is one kind.
#[must_use]
pub fn solve_operation_kind(program: &TypedProgram, operation: &SolveOperation) -> &'static str {
    match operation {
        SolveOperation::RuntimeTensor { .. } => "runtime_tensor",
        SolveOperation::CheckFinite { .. } => "check_finite",
        SolveOperation::AssignedConditional { .. } => "assigned_conditional",
        SolveOperation::AssignedState { .. } => "assigned_state",
        SolveOperation::CheckAssertion { .. } => "check_assertion",
        SolveOperation::Constant { .. } => "constant",
        SolveOperation::Load { .. } => "load",
        SolveOperation::Store { .. } => "store",
        SolveOperation::Unary { .. } => "unary",
        SolveOperation::Binary { .. } => "binary",
        SolveOperation::Compare { .. } => "compare",
        SolveOperation::Convert { .. } => "convert",
        SolveOperation::Select { .. } => "select",
        SolveOperation::Conditional { else_ifs, .. } if !else_ifs.is_empty() => {
            "conditional.else_if"
        }
        SolveOperation::Conditional { .. } => "conditional",
        SolveOperation::Map { .. } => "map",
        SolveOperation::Fold { state_captures, .. } if !state_captures.is_empty() => {
            "fold.state_captures"
        }
        SolveOperation::Fold { .. } => "fold",
        SolveOperation::Scale { .. } => "scale",
        SolveOperation::BroadcastBinary { .. } => "broadcast_binary",
        SolveOperation::Transpose { .. } => "transpose",
        SolveOperation::MatrixMultiply { destination, .. }
            if !matches!(
                program
                    .register_types()
                    .get(destination.index())
                    .map(SolveValueType::element_type),
                Some(SolveScalarType::Real { .. })
            ) =>
        {
            "matrix_multiply.non_real"
        }
        SolveOperation::MatrixMultiply { .. } => "matrix_multiply",
        SolveOperation::Cross { .. } => "cross",
        SolveOperation::Reduce { .. } => "reduce",
        SolveOperation::Identity { .. } => "identity",
        SolveOperation::Diagonal { .. } => "diagonal",
        SolveOperation::Concatenate { .. } => "concatenate",
        SolveOperation::Fill { .. } => "fill",
        SolveOperation::ConstructAggregate { .. } => "construct_aggregate",
        SolveOperation::ProjectElement { .. } => "project_element",
        SolveOperation::ProjectElementDynamic { .. } => "project_element_dynamic",
        SolveOperation::ProjectSlice { .. } => "project_slice",
        SolveOperation::ProjectView { .. } => "project_view",
        SolveOperation::SelectElement { .. } => "select_element",
        SolveOperation::UpdateElement { .. } => "update_element",
        SolveOperation::UpdateSlice { .. } => "update_slice",
        SolveOperation::UpdateView { .. } => "update_view",
        SolveOperation::Call {
            state_arguments,
            state_destinations,
            runtime_arguments,
            ..
        } if !(state_arguments.is_empty()
            && state_destinations.is_empty()
            && runtime_arguments.is_empty()) =>
        {
            "call.state_arguments"
        }
        SolveOperation::Call { .. } => "call",
        SolveOperation::LinearSolve { .. } => "linear_solve",
        SolveOperation::Native { .. } => "native",
    }
}

/// Where one owner's scalar wrapper stages its arrays, in workspace cells:
/// one entry per input and output, `None` for a scalar, which passes as a
/// value.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct SolveLaneStaging {
    pub inputs: Vec<Option<usize>>,
    pub outputs: Vec<Option<usize>>,
}

/// One lane's typed workspace, in host-frame cells
/// ([`TypedProgram::HOST_CELL_BYTES`] bytes each): every owner's wrapper
/// staging (indexed by owner id), then the called owner's frame at `frame`
/// with every callee and region frame above it, `cells` in all. Every array
/// slot and register of a program sits at its issued host-frame cell; a
/// scalar has none and is the program's own value.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct SolveLaneWorkspace {
    pub staging: Vec<SolveLaneStaging>,
    pub frame: usize,
    pub cells: usize,
    pub cell_bytes: usize,
}

impl SolvePureCallTable {
    /// The first operation whose kind ([`solve_operation_kind`]) is not in
    /// `printed`, and the span of the owner holding it.
    pub fn first_unprinted_operation<S: AsRef<str>>(
        &self,
        printed: &[S],
    ) -> Option<(&'static str, Span)> {
        let mut visitor = PrintedKinds(printed);
        self.owners().iter().find_map(|owner| {
            visitor
                .visit_typed_program(owner.body())
                .err()
                .map(|kind| (kind, owner.provenance()))
        })
    }

    /// The span of the first owner in a recursive group, if any recurses.
    #[must_use]
    pub fn first_recursive_owner(&self) -> Option<Span> {
        self.owners()
            .iter()
            .find(|owner| self.recursive_group(owner.id()).is_some())
            .map(|owner| owner.provenance())
    }

    /// The workspace of one lane, or `None` when an owner's host frame has
    /// no bound.
    #[must_use]
    pub fn lane_workspace(&self) -> Option<SolveLaneWorkspace> {
        let mut staging = Vec::with_capacity(self.owners().len());
        let mut frame = 0usize;
        for owner in self.owners() {
            let mut next = 0usize;
            let inputs = owner
                .inputs()
                .iter()
                .map(|ty| stage(&mut next, ty))
                .collect();
            let outputs = owner
                .outputs()
                .iter()
                .map(|output| stage(&mut next, output.value_type()))
                .collect();
            frame = frame.max(next);
            staging.push(SolveLaneStaging { inputs, outputs });
        }
        let frames = SpecializedFrames::from_linked_owners(
            self,
            vec![0; self.owners().len()],
            SolvePureCallForms::Primal,
        )?;
        let bytes = self.host_workspace_bytes(&frames).ok()?;
        let cell_bytes = TypedProgram::HOST_CELL_BYTES;
        Some(SolveLaneWorkspace {
            staging,
            frame,
            cells: frame.checked_add(bytes.div_ceil(cell_bytes))?,
            cell_bytes,
        })
    }
}

/// The staging cell of an array of `ty` at `next`, which then moves past it;
/// a scalar has none.
fn stage(next: &mut usize, ty: &SolveValueType) -> Option<usize> {
    let count = ty.scalar_count() as usize;
    (count > 1).then(|| {
        let at = *next;
        *next += count;
        at
    })
}

struct PrintedKinds<'a, S>(&'a [S]);

impl<S: AsRef<str>> SolveVisitor for PrintedKinds<'_, S> {
    type Error = &'static str;

    fn visit_typed_operation(
        &mut self,
        program: &TypedProgram,
        _: usize,
        operation: &SolveSpannedOperation,
    ) -> Result<(), Self::Error> {
        let kind = solve_operation_kind(program, operation.operation());
        if self.0.iter().any(|printed| printed.as_ref() == kind) {
            Ok(())
        } else {
            Err(kind)
        }
    }
}
