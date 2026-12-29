//! MLS §§4.9.1, 8.6. A Real parameter determined during initialization
//! satisfies its limits at the solution. Its start is only a guess.

use super::DeclaredType;
use rumoca_core::{Expression, Literal, OpBinary, Reference, Variability};
use rumoca_eval_flat::constant::DeclaredScalar;
use rumoca_ir_flat as flat;

/// Carry the predefined Real assertions through the ordinary assertion
/// owner. A parameter is constant after initialization.
pub(super) fn check_at_initialization(model: &mut flat::Model) {
    for variable in model.variables.values() {
        if !matches!(variable.variability, Variability::Parameter(_))
            || variable.fixed_uniform() != Some(false)
            || !variable.dims.is_empty()
            || !DeclaredType::of_variable(model, variable).is(DeclaredScalar::Real)
        {
            continue;
        }
        for (limit, op, attribute) in [
            (&variable.min, OpBinary::Ge, "min"),
            (&variable.max, OpBinary::Le, "max"),
        ] {
            if let Some(bound) = limit {
                model
                    .initial_assert_equations
                    .push(assert_limit(variable, bound, op, attribute));
            }
        }
    }
}

fn assert_limit(
    variable: &flat::Variable,
    bound: &Expression,
    op: OpBinary,
    attribute: &str,
) -> flat::AssertEquation {
    let span = variable.source_span;
    let name = &variable.name;
    let value = Expression::VarRef {
        name: Reference::from_var_name(name.clone()).with_instance_id(variable.instance_id),
        subscripts: Vec::new(),
        span,
    };
    let condition = Expression::Binary {
        op,
        lhs: Box::new(value),
        rhs: Box::new(bound.clone()),
        span,
    };
    let message = Expression::Literal {
        value: Literal::String(format!("Variable value out of limit: {name}.{attribute}")),
        span,
    };
    flat::AssertEquation::new(
        condition,
        message,
        None,
        span,
        flat::EquationOrigin::Binding {
            variable: name.to_string(),
        },
    )
}
