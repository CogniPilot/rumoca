//! Extents of uninitialized locals supplied by one whole tuple assignment.

use rumoca_core::{FunctionParam, Statement};

use super::value_relevance::for_each_statement;
use super::*;

#[derive(Clone, Debug)]
pub(in crate::construction) struct TupleExtentCheck {
    pub(in crate::construction) axis: usize,
    pub(in crate::construction) expected: Expression,
}

/// Keep a tensor descriptor when its tuple producer supplies the value and
/// a settled Integer record field determines a declared extent. Lowering
/// checks the concrete returned extent before any later statement reads it.
pub(super) fn tuple_local_axes(
    flat: &flat::Model,
    function: &rumoca_core::Function,
    local: &FunctionParam,
    assigned: &HashSet<String>,
    values: &ShapeEnvironment,
) -> Option<(Box<[ExtentConstraint]>, Vec<TupleExtentCheck>)> {
    if local.default.is_some()
        || !local
            .shape_expr
            .iter()
            .any(|axis| matches!(axis, Subscript::Expr { .. }))
        || !matches!(
            effective_function_scalar_type(flat, local),
            Some(dae::ScalarType::Real | dae::ScalarType::Integer | dae::ScalarType::Boolean)
        )
    {
        return None;
    }
    let mut axes = Vec::new();
    let mut checks = Vec::new();
    for (axis, declared) in local.dimensions().iter().copied().enumerate() {
        match declared_axis(local, axis, declared, values) {
            Ok(ExtentConstraint::Fixed(extent)) => axes.push(ExtentConstraint::Fixed(extent)),
            Ok(ExtentConstraint::Flexible) => axes.push(ExtentConstraint::Flexible),
            Err(_) => {
                let Subscript::Expr { expr, .. } = local.shape_expr.get(axis)? else {
                    return None;
                };
                if values.fold_value(expr).is_some()
                    || !immutable_integer_field(flat, function, expr, assigned, values)
                {
                    return None;
                }
                axes.push(ExtentConstraint::Flexible);
                checks.push(TupleExtentCheck {
                    axis,
                    expected: expr.as_ref().clone(),
                });
            }
        }
    }
    if checks.is_empty() || !one_whole_tuple_write(&function.body, local.def_id?) {
        return None;
    }
    Some((axes.into_boxed_slice(), checks))
}

fn immutable_integer_field(
    flat: &flat::Model,
    function: &rumoca_core::Function,
    expression: &Expression,
    assigned: &HashSet<String>,
    values: &ShapeEnvironment,
) -> bool {
    let Some(reference) = runtime_record_fields::whole_value_reference(expression) else {
        return false;
    };
    let Some(component) = reference.component_ref() else {
        return false;
    };
    let [record, field] = component.parts() else {
        return false;
    };
    if assigned.contains(&record.ident)
        || !values
            .get(reference.var_name())
            .is_some_and(|shape| shape.is_empty())
    {
        return false;
    }
    function
        .inputs
        .iter()
        .chain(
            function
                .locals
                .iter()
                .filter(|local| local.default.is_some()),
        )
        .find(|owner| owner.def_id == Some(record.def_id))
        .is_some_and(|owner| {
            record_field_projections(owner, flat)
                .into_iter()
                .any(|(path, _, member)| {
                    &path == reference.var_name()
                        && member.def_id == Some(field.def_id)
                        && effective_function_scalar_type(flat, member)
                            == Some(dae::ScalarType::Integer)
                })
        })
}

fn one_whole_tuple_write(statements: &[Statement], local: DefId) -> bool {
    let targets_local = |target: &rumoca_core::ComponentReference| target.root_def_id() == local;
    let top_level = statements.iter().any(|statement| match statement {
        Statement::FunctionCall { outputs, .. } if outputs.len() > 1 => {
            outputs.iter().flatten().any(|target| {
                targets_local(target) && matches!(target.parts(), [part] if part.subs.is_empty())
            })
        }
        _ => false,
    });
    if !top_level {
        return false;
    }
    let mut writes = 0;
    for_each_statement(statements, &mut |statement| {
        writes += match statement {
            Statement::Assignment { comp, .. } | Statement::Reinit { variable: comp, .. } => {
                usize::from(targets_local(comp))
            }
            Statement::FunctionCall { outputs, .. } => outputs
                .iter()
                .flatten()
                .filter(|target| targets_local(target))
                .count(),
            _ => 0,
        };
    });
    writes == 1
}
