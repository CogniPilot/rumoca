//! Close only the independent inputs a retained zero coefficient needs.
//! The instance still carries the Modelica call and its validation effects.

use std::collections::BTreeMap;

use rumoca_eval_dae::{NumericEvaluator, ZeroCoefficients};
use rumoca_ir_dae as dae;

use crate::StructuralError;

/// Construct one immutable parameter choice for a simulation with no later
/// parameter writes. The second result identifies overrides already bound in
/// that instance. The source model remains available for every other choice.
pub fn bind_instance_parameters(
    model: &dae::Dae,
    actual: impl Fn(&str) -> Option<f64>,
) -> Result<Option<(dae::Dae, Vec<String>)>, StructuralError> {
    let selected = model.inspect(|view| candidates(view, actual));
    if selected.is_empty() {
        return Ok(None);
    }
    let (bindings, names): (Vec<_>, Vec<_>) = selected
        .into_iter()
        .map(|(index, (name, value))| ((index, value), name))
        .unzip();
    let instance = super::reconstruction::rebuild_parameters(model, &[], &bindings)?;
    Ok(Some((instance, names)))
}

fn candidates<'dae>(
    view: dae::DaeView<'dae>,
    actual: impl Fn(&str) -> Option<f64>,
) -> BTreeMap<usize, (String, f64)> {
    let mut selected = BTreeMap::new();
    let mut products = ZeroCoefficients::default();
    let mut evaluator = None;
    let mut literal = |variable: dae::VariableView<'dae>| {
        if !independent_real(view, variable) {
            return None;
        }
        let values = evaluator.get_or_insert_with(|| {
            NumericEvaluator::with_overrides(view, |variable, scalar| {
                actual(&variable.scalar_name(scalar)?)
            })
        });
        let value = *values.initial_value(variable.id()).ok()?.first()?;
        value.is_finite().then_some(value)
    };
    for index in 0..view.expression_count() {
        let Some(node) = view.expression_id(index).and_then(|id| view.expression(id)) else {
            continue;
        };
        let inputs = products.instance_candidates(view, node, &mut literal);
        for (id, value) in inputs {
            let variable = view
                .variable(id)
                .expect("selected parameter belongs to the source");
            selected.insert(
                id.index() as usize,
                (variable.scalar_name(0).expect("selected scalar"), value),
            );
        }
    }
    selected
}

/// A signed numeric literal carries no evaluation obligations. Other
/// bindings can read tunable parents or issue diagnostics and stay live.
fn independent_real<'dae>(view: dae::DaeView<'dae>, variable: dae::VariableView<'dae>) -> bool {
    if variable.role() != dae::VariableRole::Parameter
        || variable.fixed_uniform() == Some(false)
        || !variable.value_type().is_scalar()
        || variable.value_type().scalar_type() != dae::ScalarType::Real
    {
        return false;
    }
    let Some(source) = variable.binding().and_then(|id| view.expression(id)) else {
        return false;
    };
    let literal = match source.operation() {
        dae::ExpressionOperation::Unary {
            operator: dae::UnaryOperator::Plus | dae::UnaryOperator::Negate,
            operand,
        } => view
            .expression(operand)
            .expect("checked signed literal operand"),
        _ => source,
    };
    matches!(
        literal.operation(),
        dae::ExpressionOperation::Literal(dae::DaeLiteral::Real(_) | dae::DaeLiteral::Integer(_))
    )
}
