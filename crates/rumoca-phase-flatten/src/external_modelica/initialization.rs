//! Specialize only direct initial calls. Other call contexts retain the
//! impure declaration so that evaluating one can never reuse a stale sample.

use super::{Implementation, integer_return, standard_linkage};
use crate::{FlattenError, functions};
use rumoca_core::initialization_input::InitializationInput;
use rumoca_core::{
    Expression, ExpressionRewriter, Function, FunctionInstanceId, Literal, Reference, Span,
    VarName, Variability,
};
use rumoca_ir_ast as ast;
use rumoca_ir_flat as flat;

pub(crate) fn bind_initialization_inputs(
    flat: &mut flat::Model,
    tree: &ast::ClassTree,
    index: &ast::ClassDefIndex<'_>,
) -> Result<bool, FlattenError> {
    let Some(target) = Implementation::GlobalSeed.target(tree) else {
        return Ok(false);
    };
    let instances = flat
        .functions
        .values()
        .filter_map(|function| seed_declaration(function, tree, index))
        .collect::<Vec<_>>();
    if instances.is_empty() {
        return Ok(false);
    }
    let rows = flat
        .initial_equations
        .iter()
        .enumerate()
        .filter(|(_, equation)| {
            equation
                .residual
                .contains_subexpression(flat, |expr| seed_call(expr, &instances))
        })
        .map(|(row, _)| row)
        .collect::<Vec<_>>();
    let Some(&first) = rows.first() else {
        return Ok(false);
    };
    let span = flat.initial_equations[first].span;
    let name = functions::class_path_reference(index, target, span).ok_or_else(|| {
        FlattenError::internal("missing initialization implementation".to_owned())
    })?;
    let mut rewriter = SeedCalls {
        instances,
        name,
        args: vec![
            host_parameter(flat, InitializationInput::MillisecondsOfDay, span)?,
            host_parameter(flat, InitializationInput::ProcessId, span)?,
        ],
    };
    for row in rows {
        let residual = &mut flat.initial_equations[row].residual;
        *residual = rewriter.rewrite_expression(residual);
    }
    Ok(true)
}

fn seed_declaration(
    function: &Function,
    tree: &ast::ClassTree,
    index: &ast::ClassDefIndex<'_>,
) -> Option<FunctionInstanceId> {
    let external = function.external.as_ref()?;
    let class = index.get(function.def_id?)?;
    if Implementation::requested_by(class)? != Implementation::GlobalSeed
        || !function.inputs.is_empty()
        || !function.locals.is_empty()
        || function.outputs.len() != 1
        || !matches!(
            external.args.as_slice(),
            [Expression::Literal {
                value: Literal::Real(0.0),
                ..
            }]
        )
        || !standard_linkage(external, "#include \"ModelicaRandom.h\"")
    {
        return None;
    }
    integer_return(function, tree, class)?;
    function.instance_id
}

fn seed_call(expr: &Expression, instances: &[FunctionInstanceId]) -> bool {
    matches!(expr, Expression::FunctionCall { name, args, is_constructor: false, .. }
        if args.is_empty() && name.resolved_function().is_some_and(|f| instances.contains(&f.instance_id)))
}

struct SeedCalls {
    instances: Vec<FunctionInstanceId>,
    name: Reference,
    args: Vec<Expression>,
}

impl ExpressionRewriter for SeedCalls {
    fn rewrite_expression(&mut self, expr: &Expression) -> Expression {
        if let Expression::FunctionCall { span, .. } = expr
            && seed_call(expr, &self.instances)
        {
            return Expression::FunctionCall {
                name: self.name.clone(),
                args: self.args.clone(),
                is_constructor: false,
                span: *span,
            };
        }
        self.walk_expression(expr)
    }

    fn rewrite_call_result(&mut self, id: rumoca_core::CallResultId, span: Span) -> Expression {
        Expression::CallResult { id, span }
    }
}

fn host_parameter(
    flat: &mut flat::Model,
    source: InitializationInput,
    span: Span,
) -> Result<Expression, FlattenError> {
    let name = VarName::new(match source {
        InitializationInput::MillisecondsOfDay => "$initialMillisecondsOfDay",
        InitializationInput::ProcessId => "$initialProcessId",
    });
    let start = Expression::Literal {
        value: Literal::Integer(0),
        span,
    };
    let mut variable = functions::protected_integer(flat, name.clone(), start, span)?;
    variable.variability = Variability::Parameter(Default::default());
    let instance_id = variable.instance_id;
    if flat.variables.insert(name.clone(), variable).is_some() {
        return Err(FlattenError::internal(format!(
            "reserved initialization input {name}"
        )));
    }
    flat.initialization_inputs.insert(instance_id, source);
    Ok(Expression::VarRef {
        name: Reference::from_var_name(name).with_instance_id(instance_id),
        subscripts: Vec::new(),
        span,
    })
}
