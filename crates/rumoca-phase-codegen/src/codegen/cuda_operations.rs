//! Admission for typed function operations printed as CUDA C++.

use rumoca_core::Span;
use rumoca_ir_solve::{
    SolveOperation, SolvePureCallTable, SolveSpannedOperation, SolveVisitor, TypedProgram,
};

/// The first unsupported operation and the source span of its primal owner.
pub fn first_unprintable_cuda_operation(
    table: &SolvePureCallTable,
) -> Option<(&'static str, Span)> {
    table.owners().iter().find_map(|owner| {
        CudaOperations
            .visit_typed_program(owner.body())
            .err()
            .map(|kind| (kind, owner.provenance()))
    })
}

struct CudaOperations;

impl SolveVisitor for CudaOperations {
    type Error = &'static str;

    fn visit_typed_operation(
        &mut self,
        _: &TypedProgram,
        _: usize,
        operation: &SolveSpannedOperation,
    ) -> Result<(), Self::Error> {
        check_operation(operation.operation())
    }
}

fn check_operation(operation: &SolveOperation) -> Result<(), &'static str> {
    match operation {
        // The shared `native_operation` printer has a form for each body; the
        // lane gate admits a PTX body only under its device arithmetic.
        SolveOperation::Native {
            body:
                rumoca_core::native_body::NativeBody::FusedMultiplyAdd
                | rumoca_core::native_body::NativeBody::Ptx(_),
            ..
        }
        | SolveOperation::AssignedState { .. }
        | SolveOperation::AssignedConditional { .. }
        | SolveOperation::CheckFinite { .. }
        | SolveOperation::CheckAssertion { .. }
        | SolveOperation::Constant { .. }
        | SolveOperation::Load { .. }
        | SolveOperation::Store { .. }
        | SolveOperation::Unary { .. }
        | SolveOperation::Binary { .. }
        | SolveOperation::Compare { .. }
        | SolveOperation::Convert { .. }
        | SolveOperation::Select { .. }
        | SolveOperation::Conditional { .. }
        | SolveOperation::Map { .. }
        | SolveOperation::Fold { .. }
        | SolveOperation::Scale { .. }
        | SolveOperation::BroadcastBinary { .. }
        | SolveOperation::Transpose { .. }
        | SolveOperation::MatrixMultiply { .. }
        | SolveOperation::Cross { .. }
        | SolveOperation::Reduce { .. }
        | SolveOperation::Identity { .. }
        | SolveOperation::Diagonal { .. }
        | SolveOperation::Concatenate { .. }
        | SolveOperation::Fill { .. }
        | SolveOperation::ConstructAggregate { .. }
        | SolveOperation::ProjectElement { .. }
        | SolveOperation::ProjectElementDynamic { .. }
        | SolveOperation::ProjectSlice { .. }
        | SolveOperation::ProjectView { .. }
        | SolveOperation::SelectElement { .. }
        | SolveOperation::UpdateElement { .. }
        | SolveOperation::UpdateSlice { .. }
        | SolveOperation::UpdateView { .. }
        | SolveOperation::Call { .. }
        | SolveOperation::LinearSolve { .. } => Ok(()),
        SolveOperation::Native { .. } => Err("Native"),
        SolveOperation::RuntimeTensor { .. } => Err("RuntimeTensor"),
    }
}
