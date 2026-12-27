//! A single assignment has an unambiguous state transition (MLS §8.3.5).
//! Event iteration must read the same pre-state on every evaluation.

use super::*;
use rumoca_core::BuiltinFunction;

pub(super) fn thread(
    chains: &mut [flat::WhenChain],
    threaded: &IndexMap<VarName, Threaded>,
    drawn: &mut BTreeMap<ForeignStateCell, Span>,
) -> Result<(), FlattenError> {
    let equations = chains
        .iter_mut()
        .filter(|chain| chain.branch_count() == 1)
        .flat_map(|chain| chain.branches_mut())
        .flat_map(|branch| &mut branch.equations);
    for equation in equations {
        thread_assignment(equation, threaded, drawn)?;
    }
    Ok(())
}

fn thread_assignment(
    equation: &mut flat::WhenEquation,
    threaded: &IndexMap<VarName, Threaded>,
    drawn: &mut BTreeMap<ForeignStateCell, Span>,
) -> Result<(), FlattenError> {
    let flat::WhenEquation::Assign {
        target,
        value:
            Expression::FunctionCall {
                name,
                args,
                is_constructor: false,
                span: call_span,
            },
        span,
        origin,
    } = equation
    else {
        return Ok(());
    };
    let Some(plan) = threaded
        .get(name.var_name())
        .filter(|plan| plan.outputs == 1)
    else {
        return Ok(());
    };
    let mut outputs = vec![target.clone()];
    for cell in &plan.cells {
        if drawn.insert(*cell, *span).is_some() {
            return Err(FlattenError::unordered_foreign_state(
                format!(
                    "multiple writers reach the library state `{}` without a defined order",
                    cell.name()
                ),
                *span,
            ));
        }
        args.push(Expression::BuiltinCall {
            function: BuiltinFunction::Pre,
            args: vec![var_ref(cell.name(), *call_span)],
            span: *call_span,
        });
        outputs.push(VarName::new(cell.name()));
    }
    let call = Expression::FunctionCall {
        name: threaded_reference(plan, name),
        args: std::mem::take(args),
        is_constructor: false,
        span: *call_span,
    };
    *equation =
        flat::WhenEquation::function_call_outputs(outputs, call, *span, std::mem::take(origin));
    Ok(())
}
