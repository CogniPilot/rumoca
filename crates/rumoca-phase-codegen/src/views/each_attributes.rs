//! The attributes of array variables whose value is a scalar: one value for
//! every element, which Modelica writes with `each` (MLS §7.2.5). The Flat
//! model keeps no type per expression; the DAE built from it holds each
//! attribute as a checked expression, a scalar or of the shape of the variable.

use rumoca_ir_dae as dae;
use rumoca_ir_flat as flat;
use serde_json::{Map, Value, json};

/// Array variable name to its `each` attribute names.
pub(crate) fn context_value(model: &flat::Model, dae: &dae::Dae) -> Value {
    dae.inspect(|view| {
        let mut variables = Map::new();
        for (_, variable) in view.variables() {
            let Some(declared) = model.variables.get(variable.name()) else {
                continue;
            };
            if declared.dims.is_empty() {
                continue;
            }
            // Only an attribute the Flat variable has: the DAE may add a
            // default start value of its own.
            let each = [
                ("start", declared.start.is_some(), variable.start()),
                ("min", declared.min.is_some(), variable.minimum()),
                ("max", declared.max.is_some(), variable.maximum()),
                ("nominal", declared.nominal.is_some(), variable.nominal()),
            ]
            .into_iter()
            .filter(|(_, present, value)| {
                *present
                    && value
                        .and_then(|value| view.expression(value))
                        .is_some_and(|value| value.value_type().dimensions().is_empty())
            })
            .map(|(attribute, _, _)| attribute)
            .collect::<Vec<_>>();
            variables.insert(variable.name().as_str().to_string(), json!(each));
        }
        Value::Object(variables)
    })
}
