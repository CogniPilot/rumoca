//! A whole-array initial assignment can consume a fixed text input.
//! Keep the guard and assignment in the model, including every later write.

use rumoca_core::{
    BuiltinFunction, ComponentReference, Expression, FallibleExpressionRewriter, Statement,
    StatementBlock,
};
use rumoca_eval_flat::constant::{EvalEnvironment, Value};
use rumoca_ir_flat as flat;

use super::BindingEvaluator;

impl BindingEvaluator<'_> {
    pub(super) fn specialize_initial_array(&mut self, statements: &mut [Statement]) -> Option<()> {
        let Statement::If {
            cond_blocks,
            else_block: None,
            ..
        } = statements.first_mut()?
        else {
            return None;
        };
        let [
            StatementBlock {
                cond:
                    Expression::BuiltinCall {
                        function: BuiltinFunction::Initial,
                        args,
                        ..
                    },
                stmts,
                ..
            },
        ] = cond_blocks.as_mut_slice()
        else {
            return None;
        };
        let [Statement::Assignment { comp, value, .. }] = stmts.as_mut_slice() else {
            return None;
        };
        if !args.is_empty() {
            return None;
        }
        let target = whole_array(self.flat, comp)?;
        *value = self.initial_array_value(value, target)?;
        Some(())
    }

    fn initial_array_value(
        &mut self,
        expr: &Expression,
        target: &flat::Variable,
    ) -> Option<Expression> {
        let Expression::FunctionCall {
            name, args, span, ..
        } = expr
        else {
            return None;
        };
        let function = self.functions.resolved_function(name)?;
        let output = function.outputs.first()?;
        if !function.body_is_pure()
            || function.external.is_some()
            || output.effective_type.canonical_type()
                != self
                    .flat
                    .effective_types
                    .get(&target.type_id)?
                    .canonical_type()
            || !args.iter().all(direct_argument)
            || !self.reads_string_value(expr)
        {
            return None;
        }
        let closed = self.rewrite_expression(expr).ok()?;
        let result = self.functions.pure_value(&closed)?;
        if !matches_shape(&result, &target.dims) {
            return None;
        }
        self.functions.binding(&result, *span, false)
    }
}

fn direct_argument(arg: &Expression) -> bool {
    match arg {
        Expression::Literal { .. } => true,
        Expression::VarRef { subscripts, .. } => subscripts.is_empty(),
        _ => false,
    }
}

fn whole_array<'a>(
    flat: &'a flat::Model,
    target: &ComponentReference,
) -> Option<&'a flat::Variable> {
    let variable = flat.variables.get(&target.to_var_name())?;
    (!variable.dims.is_empty()
        && target.parts().iter().all(|part| part.subs.is_empty())
        && target.target_def_id() == variable.component_ref.as_ref()?.target_def_id())
    .then_some(variable)
}

fn matches_shape(value: &Value, shape: &[i64]) -> bool {
    match (value, shape) {
        (Value::Array(values), [extent, tail @ ..]) => {
            !values.is_empty()
                && usize::try_from(*extent) == Ok(values.len())
                && values.iter().all(|value| matches_shape(value, tail))
        }
        (Value::Array(_) | Value::Record(_) | Value::String(_), _) => false,
        (_, []) => true,
        _ => false,
    }
}
