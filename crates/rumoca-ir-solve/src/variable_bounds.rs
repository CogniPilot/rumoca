//! Layout addressability of Solve programs.
//!
//! A Solve program addresses state and parameter storage by flat index, and
//! [`VarLayout`] owns those extents. An index outside them is not a runtime
//! surprise but a construction defect: forward-mode AD places the parameter
//! seeds after the state seeds at offset `y_scalars`, so an understated state
//! extent aliases parameter columns onto state columns and the derived
//! Jacobian column space collapses (in the limit to zero columns) while the
//! primal program still evaluates. This check rejects that coupling where the
//! program and the layout are joined instead of letting sparsity derivation
//! report an empty seed range far downstream.

use rumoca_core::Span;

use crate::{
    ComputeBlock, LinearOp, LinearOpSliceKind, ScalarProgramBlock, SolveProblemShapeContractError,
    SolveVisitor, TensorInputKind, VarLayout,
};

/// Reject any `Y`/`P` load in `block` that the layout cannot address.
pub(crate) fn validate_compute_block_variable_bounds(
    block: &ComputeBlock,
    context: &'static str,
    layout: &VarLayout,
) -> Result<(), SolveProblemShapeContractError> {
    VariableBoundsVisitor { context, layout }.visit_compute_block(block)
}

pub(crate) fn validate_scalar_program_block_variable_bounds(
    block: &ScalarProgramBlock,
    context: &'static str,
    layout: &VarLayout,
) -> Result<(), SolveProblemShapeContractError> {
    VariableBoundsVisitor { context, layout }.visit_scalar_program_block(block)
}

pub(crate) fn validate_guarded_assignment_variable_bounds(
    program: &crate::GuardedAssignmentProgram,
    program_index: usize,
    layout: &VarLayout,
) -> Result<(), SolveProblemShapeContractError> {
    let kind = LinearOpSliceKind::GuardedAssignmentProgram {
        program_index,
        span: program.span(),
    };
    VariableBoundsVisitor {
        context: "discrete.guarded_assignments",
        layout,
    }
    .visit_linear_op_slice(kind, program.program())
}

struct VariableBoundsVisitor<'layout> {
    context: &'static str,
    layout: &'layout VarLayout,
}

impl VariableBoundsVisitor<'_> {
    /// Check the half-open storage run `base..base + count` against `extent`.
    fn check_run(
        &self,
        storage: &'static str,
        base: usize,
        count: usize,
        extent: usize,
        kind: LinearOpSliceKind,
    ) -> Result<(), SolveProblemShapeContractError> {
        let last = base
            .checked_add(count)
            .and_then(|end| end.checked_sub(1))
            .ok_or(SolveProblemShapeContractError::VariableIndexOutOfBounds {
                context: self.context,
                storage,
                index: base,
                extent,
                span: slice_span(kind),
            })?;
        if last < extent {
            return Ok(());
        }
        Err(SolveProblemShapeContractError::VariableIndexOutOfBounds {
            context: self.context,
            storage,
            index: last,
            extent,
            span: slice_span(kind),
        })
    }
}

impl SolveVisitor for VariableBoundsVisitor<'_> {
    type Error = SolveProblemShapeContractError;

    fn visit_linear_op(
        &mut self,
        kind: LinearOpSliceKind,
        _op_index: usize,
        op: &LinearOp,
    ) -> Result<(), Self::Error> {
        if let Some(run) = op.storage_run() {
            let (storage, extent) = match run.input {
                TensorInputKind::Y => ("Y", self.layout.y_scalars()),
                TensorInputKind::P => ("P", self.layout.p_scalars()),
            };
            return self.check_run(storage, run.first, run.count, extent, kind);
        }
        match *op {
            // The runtime index is clamped into `base..base + count`, so the
            // complete selectable run must be addressable.
            LinearOp::LoadIndexedP { base, count, .. } => {
                self.check_run("P", base, count, self.layout.p_scalars(), kind)
            }
            // Seed loads address the AD seed vector, whose extent belongs to
            // the selected seed mode rather than to the variable layout.
            _ => Ok(()),
        }
    }
}

fn slice_span(kind: LinearOpSliceKind) -> Option<Span> {
    let span = match kind {
        LinearOpSliceKind::ScalarProgram { span, .. } => return span,
        LinearOpSliceKind::GuardedAssignmentProgram { span, .. }
        | LinearOpSliceKind::MatMulLhs { span, .. }
        | LinearOpSliceKind::MatMulRhs { span, .. }
        | LinearOpSliceKind::LinSolveSetup { span, .. }
        | LinearOpSliceKind::MapBase { span, .. }
        | LinearOpSliceKind::AffineStencilBase { span, .. } => span,
    };
    (!span.is_dummy()).then_some(span)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// One load of adjacent slots must fit the layout with its last slot, in
    /// either storage.
    #[test]
    fn a_tensor_load_past_the_layout_is_refused() {
        let layout = VarLayout::from_parts(Default::default(), 3, 5);
        let checked = |input, input_start| {
            let program = vec![
                LinearOp::TensorLoad {
                    dst_start: 1,
                    input,
                    input_start,
                    count: 2,
                    seed_start: None,
                    lanes: 1,
                },
                LinearOp::Const { dst: 0, value: 0.0 },
                LinearOp::StoreOutput { src: 0 },
            ];
            let span = Span::from_offsets(
                rumoca_core::SourceId::from_source_name("variable_bounds.mo"),
                0,
                1,
            );
            let block = ScalarProgramBlock::with_program_spans(vec![program], vec![span]).unwrap();
            match validate_scalar_program_block_variable_bounds(&block, "test", &layout) {
                Ok(()) => None,
                Err(SolveProblemShapeContractError::VariableIndexOutOfBounds {
                    storage,
                    index,
                    extent,
                    ..
                }) => Some((storage, index, extent)),
                Err(other) => panic!("{other}"),
            }
        };
        assert_eq!(checked(TensorInputKind::Y, 2), Some(("Y", 3, 3)));
        assert_eq!(checked(TensorInputKind::P, 4), Some(("P", 5, 5)));
        assert_eq!(checked(TensorInputKind::Y, 1), None);
        assert_eq!(checked(TensorInputKind::P, 3), None);
    }
}
