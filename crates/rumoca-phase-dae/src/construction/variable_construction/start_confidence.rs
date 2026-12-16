//! How confident a variable's `start` is as a guess, after the non-normative
//! procedure of MLS 3.7 §8.6.2 "Start Value Recommended Priority".
//!
//! Instantiation records the level each start and each binding was set on. The
//! one thing left for this phase is the parameter rule: a start that is exactly
//! a parameter has the lowest level along that parameter's chain of bindings,
//! where each link is again a binding that is exactly a parameter. An
//! expression that merely depends on parameters is not such a start.

use std::collections::HashSet;

use rumoca_core::{Expression, StartConfidence, StartOrigin, Variability};
use rumoca_ir_flat as flat;

/// The confidence of `variable`'s start, or `None` when nothing writes one.
pub(super) fn start_confidence(
    flat: &flat::Model,
    variable: &flat::Variable,
) -> Option<StartConfidence> {
    let start = variable.start.as_ref()?;
    Some(match variable.start_origin? {
        StartOrigin::Type => StartConfidence::FROM_TYPE,
        StartOrigin::Level(own_level) => {
            StartConfidence::on_level(own_level, parameter_chain_level(flat, start))
        }
    })
}

/// The lowest binding level along the chain of parameters `expression` is
/// exactly equal to, or `None` when it is not exactly a bound parameter.
fn parameter_chain_level(flat: &flat::Model, expression: &Expression) -> Option<u32> {
    let mut lowest: Option<u32> = None;
    let mut seen = HashSet::new();
    let mut link = expression;
    while let Some(parameter) = exact_parameter(flat, link)
        && seen.insert(&parameter.name)
        && let (Some(binding), Some(level)) = (parameter.binding.as_ref(), parameter.binding_level)
    {
        lowest = Some(lowest.map_or(level, |lowest| lowest.min(level)));
        link = binding;
    }
    lowest
}

/// The parameter or constant `expression` names, when it is nothing else.
/// A start shared by the elements of an array, `each start = p`, is
/// `fill(p, n)` in Flat and names `p` the same way.
fn exact_parameter<'flat>(
    flat: &'flat flat::Model,
    expression: &Expression,
) -> Option<&'flat flat::Variable> {
    let expression = match expression {
        Expression::BuiltinCall {
            function: rumoca_core::BuiltinFunction::Fill,
            args,
            ..
        } => args.first()?,
        _ => expression,
    };
    let Expression::VarRef {
        name, subscripts, ..
    } = expression
    else {
        return None;
    };
    if !subscripts.is_empty() {
        return None;
    }
    flat.variables.get(name.var_name()).filter(|variable| {
        matches!(
            variable.variability,
            Variability::Parameter(_) | Variability::Constant(_)
        )
    })
}
