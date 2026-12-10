//! Exact argument/result reuse for repeated value-only FMI calls.

use std::collections::BTreeMap;
use std::convert::Infallible;

use serde::Serialize;

use crate::{
    LinearOp, LinearOpSliceKind, SolveModel, SolveOperation, SolvePureCallOutputKind,
    SolveScalarType, SolveSpannedOperation, SolveVisitor, TypedProgram,
};

/// One instance-local slot for a successful complete primal call. The key is
/// the original ordered argument tuple, including every floating-point bit.
#[derive(Debug, Serialize)]
pub(super) struct ReusablePureCall {
    argument_widths: Vec<u32>,
    arguments: u32,
    results: u32,
}

struct UseCount(Vec<usize>);

impl SolveVisitor for UseCount {
    type Error = Infallible;

    fn visit_linear_op(
        &mut self,
        _: LinearOpSliceKind,
        _: usize,
        op: &LinearOp,
    ) -> Result<(), Self::Error> {
        if let LinearOp::PureCall { site, .. } = op {
            self.0[site.owner().index() as usize] += 1;
        }
        Ok(())
    }
}

struct NoObservations<'a>(&'a [bool]);

impl SolveVisitor for NoObservations<'_> {
    type Error = ();

    fn visit_typed_operation(
        &mut self,
        _: &TypedProgram,
        _: usize,
        op: &SolveSpannedOperation,
    ) -> Result<(), Self::Error> {
        match op.operation() {
            SolveOperation::CheckAssertion { .. } | SolveOperation::Native { .. } => Err(()),
            SolveOperation::Call { owner, .. }
                if self.0.get(owner.index() as usize) != Some(&true) =>
            {
                Err(())
            }
            _ => Ok(()),
        }
    }
}

pub(super) fn derive(model: &SolveModel) -> BTreeMap<u32, ReusablePureCall> {
    let owners = model.pure_calls.owners();
    let mut uses = UseCount(vec![0; owners.len()]);
    let Ok(()) = uses.visit_solve_problem(&model.problem);
    let Ok(()) = uses.visit_solve_artifacts(&model.artifacts);
    let mut trusted = Vec::with_capacity(owners.len());
    let mut available_cells = 16384;
    let mut result = BTreeMap::new();
    for owner in owners {
        let value_only = owner
            .outputs()
            .iter()
            .all(|output| output.kind() == SolvePureCallOutputKind::Result)
            && NoObservations(&trusted)
                .visit_typed_program(owner.body())
                .is_ok();
        trusted.push(value_only);
        let id = owner.id().index();
        if !value_only || uses.0[id as usize] < 2 || owner.outputs().len() < 2 {
            continue;
        }
        let inputs = owner.inputs();
        let output_types = owner.outputs().iter().map(|output| output.value_type());
        if inputs
            .iter()
            .chain(output_types.clone())
            .any(|value| !matches!(value.element_type(), SolveScalarType::Real { .. }))
        {
            continue;
        }
        let argument_widths: Vec<_> = inputs.iter().map(|value| value.scalar_count()).collect();
        let arguments = argument_widths
            .iter()
            .copied()
            .try_fold(0u32, u32::checked_add);
        let results = output_types
            .map(|value| value.scalar_count())
            .try_fold(0u32, u32::checked_add);
        if let (Some(arguments), Some(results)) = (arguments, results) {
            if let Some(cells) = arguments.checked_add(results) {
                if arguments != 0 && (64..=512).contains(&cells) && cells <= available_cells {
                    available_cells -= cells;
                    result.insert(
                        id,
                        ReusablePureCall {
                            argument_widths,
                            arguments,
                            results,
                        },
                    );
                }
            }
        }
    }
    result
}
