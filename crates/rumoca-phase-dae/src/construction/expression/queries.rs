//! Read-only expression traversal, provenance and variable-attribute queries.

use super::*;

pub(in crate::construction) fn planned_input_variability(
    variable: &flat::Variable,
) -> dae::InputVariability {
    if matches!(variable.variability, Variability::Discrete(_)) || variable.is_discrete_type {
        dae::InputVariability::Discrete
    } else {
        dae::InputVariability::Continuous
    }
}

pub(in crate::construction) fn expression_span(
    expression: &Expression,
) -> Result<Span, ToDaeError> {
    expression
        .span()
        .ok_or_else(|| ToDaeError::MissingProvenance {
            owner: format!("{expression:?}"),
        })
}

pub(in crate::construction) fn require_span(
    span: Span,
    owner: impl Into<String>,
) -> Result<(), ToDaeError> {
    if span.is_dummy() {
        return Err(ToDaeError::MissingProvenance {
            owner: owner.into(),
        });
    }
    Ok(())
}

pub(in crate::construction) fn variable_attribute_expressions(
    variable: &flat::Variable,
) -> impl Iterator<Item = &Expression> {
    [
        variable.start.as_ref(),
        variable.min.as_ref(),
        variable.max.as_ref(),
        variable.nominal.as_ref(),
        variable.binding.as_ref(),
    ]
    .into_iter()
    .flatten()
}

/// Every model-level expression, each shared call once as its own owner. A
/// walk over these that collects facts independent of where an expression
/// sits passes [`OWNED_CALLS`], so a read of a call does not walk it again.
pub(in crate::construction) fn all_model_expressions(
    flat: &flat::Model,
) -> impl Iterator<Item = &Expression> {
    flat.variables
        .values()
        .flat_map(variable_attribute_expressions)
        .chain(flat.equations.iter().map(|equation| &equation.residual))
        .chain(
            flat.initial_equations
                .iter()
                .map(|equation| &equation.residual),
        )
        .chain(flat.call_results.iter().map(|(_, entry)| &entry.call))
}

/// The call table of a walk whose owners include every shared call (see
/// [`all_model_expressions`]): a read is a leaf, its call walked as an owner.
pub(in crate::construction) struct OwnedCalls;

impl rumoca_core::CallResultTable for OwnedCalls {
    fn call_result(&self, _: rumoca_core::CallResultId) -> Option<&Expression> {
        None
    }
}

pub(in crate::construction) const OWNED_CALLS: &OwnedCalls = &OwnedCalls;

/// The direct operands of `expression`. A read of a shared call has the call
/// as its one operand, looked up in `calls`, so every caller says what a read
/// means: the model (follow it), [`OWNED_CALLS`] (a leaf, its call walked as
/// an owner) or [`crate::construction::FUNCTION_BODY_CALLS`] (refused).
pub(in crate::construction) fn expression_children<'a>(
    calls: &'a dyn rumoca_core::CallResultTable,
    expression: &'a Expression,
) -> Vec<&'a Expression> {
    match expression {
        Expression::CallResult { id, .. } => calls.call_result(*id).into_iter().collect(),

        Expression::Binary { lhs, rhs, .. } => vec![lhs, rhs],
        Expression::Unary { rhs, .. } => vec![rhs],
        Expression::BuiltinCall { args, .. } | Expression::FunctionCall { args, .. } => {
            args.iter().collect()
        }
        Expression::StringConversion { value, format, .. } => std::iter::once(value.as_ref())
            .chain(format.operands())
            .collect(),
        Expression::If {
            branches,
            else_branch,
            ..
        } => branches
            .iter()
            .flat_map(|(condition, value)| [condition, value])
            .chain(std::iter::once(else_branch.as_ref()))
            .collect(),
        Expression::Array { elements, .. } | Expression::Tuple { elements, .. } => {
            elements.iter().collect()
        }
        Expression::Range {
            start, step, end, ..
        } => std::iter::once(start.as_ref())
            .chain(step.as_deref())
            .chain(std::iter::once(end.as_ref()))
            .collect(),
        Expression::ArrayComprehension {
            expr,
            indices,
            filter,
            ..
        } => std::iter::once(expr.as_ref())
            .chain(indices.iter().map(|index| &index.range))
            .chain(filter.as_deref())
            .collect(),
        Expression::Index {
            base, subscripts, ..
        } => std::iter::once(base.as_ref())
            .chain(subscripts.iter().filter_map(subscript_expression))
            .collect(),
        Expression::VarRef { subscripts, .. } => {
            subscripts.iter().filter_map(subscript_expression).collect()
        }
        Expression::FieldAccess { base, .. } => vec![base],
        Expression::Literal { .. } | Expression::Empty { .. } => Vec::new(),
    }
}
