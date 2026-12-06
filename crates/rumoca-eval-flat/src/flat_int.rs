//! Structural integer evaluation against a flat model.
//!
//! This module evaluates structural integer uses, including model array
//! dimensions, model for-equation bounds and checked static when coordinates.
//! It resolves these translation-time expressions to an `i64` by following
//! parameter/constant bindings recorded in `flat::Model` (MLS §4.5, §10.1).

use rumoca_ir_flat as flat;

#[cfg(test)]
mod tests;

/// Maximum binding-chain depth followed while resolving a structural value.
const MAX_EVAL_DEPTH: u8 = 8;

/// Recursively evaluate a flat expression to an integer value.
///
/// Uses the shared constant interpreter with parameter/constant values and
/// fixed shape metadata. Only an exact Integer result is admitted; Real
/// arithmetic requires an explicit language conversion such as `integer`.
pub fn try_eval_flat_expr_i64(
    expr: &rumoca_core::Expression,
    flat: &flat::Model,
    depth: u8,
) -> Option<i64> {
    if let rumoca_core::Expression::Literal {
        value: rumoca_core::Literal::Integer(value),
        ..
    } = expr
    {
        return Some(*value);
    }
    if depth > MAX_EVAL_DEPTH {
        return None;
    }
    let environment = StructuralBindings { flat, depth };
    match crate::constant::eval_expr(expr, &environment).ok()? {
        crate::constant::Value::Integer(value) => Some(value),
        _ => None,
    }
}

struct StructuralBindings<'a> {
    flat: &'a flat::Model,
    depth: u8,
}

impl StructuralBindings<'_> {
    fn value(&self, variable: &flat::Variable) -> Option<crate::constant::Value> {
        if self.depth >= MAX_EVAL_DEPTH
            || !matches!(
                variable.variability,
                rumoca_core::Variability::Constant(_) | rumoca_core::Variability::Parameter(_)
            )
            || variable.evaluate_refused
            || variable.fixed_uniform() == Some(false)
        {
            return None;
        }
        let binding = variable.binding.as_ref()?;
        let next = Self {
            flat: self.flat,
            depth: self.depth + 1,
        };
        crate::constant::eval_expr_with_span(binding, &next, variable.source_span).ok()
    }
}

impl crate::constant::EvalEnvironment for StructuralBindings<'_> {
    fn get_value(&self, name: &str) -> Option<std::borrow::Cow<'_, crate::constant::Value>> {
        self.value(self.flat.variables.get(&rumoca_core::VarName::new(name))?)
            .map(std::borrow::Cow::Owned)
    }

    fn get_reference_value(
        &self,
        name: &rumoca_core::Reference,
    ) -> Option<std::borrow::Cow<'_, crate::constant::Value>> {
        let variable = self.flat.variables.get(name.var_name())?;
        if name
            .instance_id()
            .is_some_and(|identity| !names_variable(self.flat, identity, variable))
        {
            return None;
        }
        self.value(variable).map(std::borrow::Cow::Owned)
    }

    fn get_enum(&self, _name: &str) -> Option<&(String, String)> {
        None
    }

    fn get_function(&self, name: &str) -> Option<&rumoca_core::Function> {
        self.flat.functions.get(&rumoca_core::VarName::new(name))
    }

    fn get_array_dimensions(&self, name: &str) -> Option<&[i64]> {
        self.flat
            .variables
            .get(&rumoca_core::VarName::new(name))
            .map(|variable| variable.dims.as_slice())
    }

    fn deferred_parameter(&self, _name: &str) -> Option<crate::constant::DeferredParameterSource> {
        None
    }
}

/// The Real value of a translation-time flat expression, such as a declared
/// `min` or `max` attribute written over parameters (MLS 3.7 §4.8), by the
/// same parameter/constant bindings as [`try_eval_flat_expr_i64`]. An Integer
/// result converts to Real; any other value, or a binding chain that reaches a
/// parameter without an evaluable binding, gives `None`.
pub fn try_eval_flat_expr_f64(
    expr: &rumoca_core::Expression,
    flat: &flat::Model,
    depth: u8,
) -> Option<f64> {
    if depth > MAX_EVAL_DEPTH {
        return None;
    }
    let environment = StructuralBindings { flat, depth };
    match crate::constant::eval_expr(expr, &environment).ok()? {
        crate::constant::Value::Real(value) => Some(value),
        crate::constant::Value::Integer(value) => Some(value as f64),
        _ => None,
    }
}

/// Whether a reference carrying `identity` names `variable`. A reference is
/// stamped either with the occurrence it names or with the class occurrence
/// it was written in (its instance scope, as for a binding or an attribute
/// modifier, MLS 3.7 §7.2). A scope names the variable when it is the class
/// occurrence that declares it; any other scope is a different occurrence.
fn names_variable(
    flat: &flat::Model,
    identity: rumoca_core::InstanceId,
    variable: &flat::Variable,
) -> bool {
    identity == variable.instance_id
        || flat
            .instance_relations
            .get(&variable.instance_id)
            .and_then(|relation| relation.owner)
            == Some(identity)
}

/// Evaluate `size(array, dim)` from literal array shape or variable dimensions.
pub fn eval_size_call_i64(
    array_arg: &rumoca_core::Expression,
    dim_arg: &rumoca_core::Expression,
    flat: &flat::Model,
    depth: u8,
) -> Option<i64> {
    let span = array_arg.span().or_else(|| dim_arg.span())?;
    try_eval_flat_expr_i64(
        &rumoca_core::Expression::BuiltinCall {
            function: rumoca_core::BuiltinFunction::Size,
            args: vec![array_arg.clone(), dim_arg.clone()],
            span,
        },
        flat,
        depth,
    )
}

/// Structural integer value of a flat variable that is a `constant` or
/// `parameter` with a compile-time-known binding.
///
/// Returns `None` for continuous/discrete variables, for parameters without a
/// binding, and for bindings that are not structurally constant. Per MLS §4.5
/// only such values may legally appear in a subscript that has to be folded at
/// compile time.
pub fn structural_integer_value(var: &flat::Variable, flat: &flat::Model) -> Option<i64> {
    match (StructuralBindings { flat, depth: 0 }).value(var)? {
        crate::constant::Value::Integer(value) => Some(value),
        _ => None,
    }
}

/// Whether `var`'s resolved effective type is known and is not Integer, so
/// its binding need not be evaluated to learn it holds no Integer vector (a
/// Real table, for example). An unresolved type decides nothing.
fn declared_non_integer(var: &flat::Variable, flat: &flat::Model) -> bool {
    flat.effective_types
        .get(&var.type_id)
        .is_some_and(|effective| effective.canonical_type() != flat.predefined_types.integer)
}

/// The elements of a one-dimensional Integer `constant`/`parameter` whose
/// binding is structurally constant, under the same rules as
/// [`structural_integer_value`]: `final parameter Integer idx[:] = f(m)` with
/// `f` and `m` evaluable at translation. `None` for any other variable, and for
/// a binding with a non-Integer element.
pub fn structural_integer_vector(var: &flat::Variable, flat: &flat::Model) -> Option<Vec<i64>> {
    if var.dims.len() != 1 || declared_non_integer(var, flat) {
        return None;
    }
    match (StructuralBindings { flat, depth: 0 }).value(var)? {
        crate::constant::Value::Array(items) => items
            .iter()
            .map(|item| match item {
                crate::constant::Value::Integer(value) => Some(*value),
                _ => None,
            })
            .collect(),
        _ => None,
    }
}
