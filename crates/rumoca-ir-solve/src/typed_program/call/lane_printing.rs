//! Facts a lane target needs before it prints a pure-call table: which
//! operation kinds the table holds, whether it recurses, the workspace one
//! lane occupies, and the operations whose faults a lane reports.

use rumoca_core::Span;
use serde::Serialize;

use super::{SolvePureCallForms, SolvePureCallOwnerId, SolvePureCallTable, SpecializedFrames};
use crate::{
    SolveOperation, SolveScalarType, SolveSpannedOperation, SolveValueType, SolveVisitor,
    TypedProgram,
};

/// One operation of a lane owner that can fault by itself (an operation
/// whose fault is its own, not one of a region or callee it runs). A lane
/// reports the first fault as the 1-based position of its site in
/// [`SolvePureCallTable::lane_fault_sites`].
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct SolveLaneFaultSite {
    /// The operation's place in the printed function tree: the owner's index,
    /// then `_region_<op>_<arm>` for each enclosing region (arms `true`,
    /// `else_if_<k>`, `false`, `map`, `fold` and `continue`), then
    /// `_region_<op>` for the operation itself.
    pub key: String,
    pub owner: SolvePureCallOwnerId,
    /// The operation's source.
    pub span: Span,
}

/// Declares the kinds [`solve_operation_kind`] names: an enum its match must
/// return, and the published list, both from one table, so every kind the
/// match returns is listed by construction.
macro_rules! operation_kinds {
    ($($kind:ident => $name:literal,)*) => {
        #[derive(Clone, Copy)]
        enum OperationKind { $($kind,)* }

        impl OperationKind {
            const fn name(self) -> &'static str {
                match self { $(Self::$kind => $name,)* }
            }
        }

        /// Every kind [`solve_operation_kind`] names, which a target's
        /// `typed_operations` may list.
        pub const SOLVE_OPERATION_KINDS: &[&str] = &[$($name,)*];
    };
}

operation_kinds! {
    RuntimeTensor => "runtime_tensor",
    CheckFinite => "check_finite",
    AssignedConditional => "assigned_conditional",
    AssignedState => "assigned_state",
    CheckAssertion => "check_assertion",
    Constant => "constant",
    Load => "load",
    Store => "store",
    Unary => "unary",
    Binary => "binary",
    Compare => "compare",
    Convert => "convert",
    Select => "select",
    ConditionalElseIf => "conditional.else_if",
    Conditional => "conditional",
    Map => "map",
    FoldStateCaptures => "fold.state_captures",
    Fold => "fold",
    Scale => "scale",
    BroadcastBinary => "broadcast_binary",
    Transpose => "transpose",
    MatrixMultiplyNonReal => "matrix_multiply.non_real",
    MatrixMultiply => "matrix_multiply",
    Cross => "cross",
    Reduce => "reduce",
    Identity => "identity",
    Diagonal => "diagonal",
    Concatenate => "concatenate",
    Fill => "fill",
    ConstructAggregate => "construct_aggregate",
    ProjectElement => "project_element",
    ProjectElementDynamic => "project_element_dynamic",
    ProjectSlice => "project_slice",
    ProjectView => "project_view",
    SelectElement => "select_element",
    UpdateElement => "update_element",
    UpdateSlice => "update_slice",
    UpdateView => "update_view",
    CallStateArguments => "call.state_arguments",
    Call => "call",
    LinearSolve => "linear_solve",
    NativeFusedMultiplyAdd => "native.fused_multiply_add",
    NativePtx => "native.ptx",
    Native => "native",
}

/// The printed name of `operation`'s kind in `program`: its serialized tag,
/// or `tag.variant` for a variant a printer may lack: an `elseif` chain, a
/// fold that captures assigned states, a call with assigned-state or runtime
/// arguments, a matrix product of non-Real elements, a fused multiply-add or a
/// PTX body among native bodies. Every unary, binary,
/// conversion and reduction operator the program builder admits is one kind.
#[must_use]
pub fn solve_operation_kind(program: &TypedProgram, operation: &SolveOperation) -> &'static str {
    use OperationKind as K;
    let kind = match operation {
        SolveOperation::RuntimeTensor { .. } => K::RuntimeTensor,
        SolveOperation::CheckFinite { .. } => K::CheckFinite,
        SolveOperation::AssignedConditional { .. } => K::AssignedConditional,
        SolveOperation::AssignedState { .. } => K::AssignedState,
        SolveOperation::CheckAssertion { .. } => K::CheckAssertion,
        SolveOperation::Constant { .. } => K::Constant,
        SolveOperation::Load { .. } => K::Load,
        SolveOperation::Store { .. } => K::Store,
        SolveOperation::Unary { .. } => K::Unary,
        SolveOperation::Binary { .. } => K::Binary,
        SolveOperation::Compare { .. } => K::Compare,
        SolveOperation::Convert { .. } => K::Convert,
        SolveOperation::Select { .. } => K::Select,
        SolveOperation::Conditional { else_ifs, .. } if !else_ifs.is_empty() => {
            K::ConditionalElseIf
        }
        SolveOperation::Conditional { .. } => K::Conditional,
        SolveOperation::Map { .. } => K::Map,
        SolveOperation::Fold { state_captures, .. } if !state_captures.is_empty() => {
            K::FoldStateCaptures
        }
        SolveOperation::Fold { .. } => K::Fold,
        SolveOperation::Scale { .. } => K::Scale,
        SolveOperation::BroadcastBinary { .. } => K::BroadcastBinary,
        SolveOperation::Transpose { .. } => K::Transpose,
        SolveOperation::MatrixMultiply { destination, .. }
            if !matches!(
                program
                    .register_types()
                    .get(destination.index())
                    .map(SolveValueType::element_type),
                Some(SolveScalarType::Real { .. })
            ) =>
        {
            K::MatrixMultiplyNonReal
        }
        SolveOperation::MatrixMultiply { .. } => K::MatrixMultiply,
        SolveOperation::Cross { .. } => K::Cross,
        SolveOperation::Reduce { .. } => K::Reduce,
        SolveOperation::Identity { .. } => K::Identity,
        SolveOperation::Diagonal { .. } => K::Diagonal,
        SolveOperation::Concatenate { .. } => K::Concatenate,
        SolveOperation::Fill { .. } => K::Fill,
        SolveOperation::ConstructAggregate { .. } => K::ConstructAggregate,
        SolveOperation::ProjectElement { .. } => K::ProjectElement,
        SolveOperation::ProjectElementDynamic { .. } => K::ProjectElementDynamic,
        SolveOperation::ProjectSlice { .. } => K::ProjectSlice,
        SolveOperation::ProjectView { .. } => K::ProjectView,
        SolveOperation::SelectElement { .. } => K::SelectElement,
        SolveOperation::UpdateElement { .. } => K::UpdateElement,
        SolveOperation::UpdateSlice { .. } => K::UpdateSlice,
        SolveOperation::UpdateView { .. } => K::UpdateView,
        SolveOperation::Call {
            state_arguments,
            state_destinations,
            runtime_arguments,
            ..
        } if !(state_arguments.is_empty()
            && state_destinations.is_empty()
            && runtime_arguments.is_empty()) =>
        {
            K::CallStateArguments
        }
        SolveOperation::Call { .. } => K::Call,
        SolveOperation::LinearSolve { .. } => K::LinearSolve,
        SolveOperation::Native {
            body: rumoca_core::native_body::NativeBody::FusedMultiplyAdd,
            ..
        } => K::NativeFusedMultiplyAdd,
        SolveOperation::Native {
            body: rumoca_core::native_body::NativeBody::Ptx(_),
            ..
        } => K::NativePtx,
        SolveOperation::Native { .. } => K::Native,
    };
    kind.name()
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
/// with every callee and region frame above it, then the lane's status at
/// `status`, `cells` in all. Every array slot and register of a program sits
/// at its issued host-frame cell; a scalar has none and is the program's own
/// value. `lane_bytes` and `frame_bytes` are `cells` and `frame` in bytes, so
/// a printer that addresses bytes prints them as issued.
#[derive(Debug, Clone, PartialEq, Eq, Serialize)]
pub struct SolveLaneWorkspace {
    pub staging: Vec<SolveLaneStaging>,
    pub frame: usize,
    /// The first of [`Self::STATUS_CELLS`] cells: the number of faulted
    /// calls, then the first one's fault site (1-based in
    /// [`SolvePureCallTable::lane_fault_sites`]) and its refresh row.
    pub status: usize,
    pub cells: usize,
    pub cell_bytes: usize,
    pub frame_bytes: usize,
    pub lane_bytes: usize,
    /// Lane stride when the caller passes its buffers and reports faults directly.
    pub call_frame_bytes: usize,
}

impl SolveLaneWorkspace {
    pub const STATUS_CELLS: usize = 3;
    /// The fault site a lane records for a call whose argument is not an
    /// Integer or Boolean value: no site's id, since ids count from 1.
    pub const ARGUMENT_FAULT: u32 = u32::MAX;
}

impl SolvePureCallTable {
    /// Every operation of the table's owners that can fault by itself, in
    /// owner order and then program order, each region's operations after the
    /// operation that runs it. An operation Solve proved cannot fault has no
    /// site, so a printer prints no check for it.
    #[must_use]
    pub fn lane_fault_sites(&self) -> Vec<SolveLaneFaultSite> {
        let mut sites = Vec::new();
        for owner in self.owners() {
            fault_sites(
                owner.body(),
                owner.id(),
                &owner.id().index().to_string(),
                &mut sites,
            );
        }
        sites
    }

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
        let frame_cells = bytes.div_ceil(cell_bytes);
        let status = frame.checked_add(frame_cells)?;
        let cells = status.checked_add(SolveLaneWorkspace::STATUS_CELLS)?;
        Some(SolveLaneWorkspace {
            staging,
            frame,
            status,
            cells,
            cell_bytes,
            frame_bytes: frame.checked_mul(cell_bytes)?,
            lane_bytes: cells.checked_mul(cell_bytes)?,
            call_frame_bytes: frame_cells.max(1).checked_mul(cell_bytes)?,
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

fn fault_sites(
    program: &TypedProgram,
    owner: SolvePureCallOwnerId,
    path: &str,
    sites: &mut Vec<SolveLaneFaultSite>,
) {
    for (index, operation) in program.operations().iter().enumerate() {
        let here = format!("{path}_region_{index}");
        match operation.operation() {
            SolveOperation::Conditional {
                if_true,
                else_ifs,
                otherwise,
                ..
            } => {
                fault_sites(if_true.body(), owner, &format!("{here}_true"), sites);
                for (arm, branch) in else_ifs.iter().enumerate() {
                    let arm = format!("{here}_else_if_{arm}");
                    fault_sites(branch.guard().body(), owner, &format!("{arm}_guard"), sites);
                    fault_sites(branch.body().body(), owner, &arm, sites);
                }
                fault_sites(otherwise.body(), owner, &format!("{here}_false"), sites);
            }
            SolveOperation::Map { body, .. } => {
                fault_sites(body.body(), owner, &format!("{here}_map"), sites);
            }
            SolveOperation::Fold {
                transition,
                continuation,
                ..
            } => {
                fault_sites(transition.body(), owner, &format!("{here}_fold"), sites);
                if let Some(continuation) = continuation {
                    fault_sites(
                        continuation.body(),
                        owner,
                        &format!("{here}_continue"),
                        sites,
                    );
                }
            }
            _ if program.faults_by_itself(index) => {
                sites.push(SolveLaneFaultSite {
                    key: here,
                    owner,
                    span: operation.provenance(),
                });
            }
            _ => {}
        }
    }
}
