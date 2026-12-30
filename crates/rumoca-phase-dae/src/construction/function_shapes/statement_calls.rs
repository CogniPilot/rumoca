//! Function calls with explicit receivers or an event or procedure owner.

use super::*;
use crate::construction::terminal_print::terminal_print_message;
use rumoca_core::Reference;

fn resolved_function<'a>(
    flat: &'a flat::Model,
    callee: &Reference,
) -> Option<&'a rumoca_core::Function> {
    let resolved = callee.resolved_function()?;
    flat.get_function_instance(resolved.instance_id)
        .filter(|f| !f.is_constructor)
}

pub(in crate::construction) fn event_callee(flat: &flat::Model, callee: &Reference) -> bool {
    resolved_function(flat, callee).is_some()
}

/// Pure checking functions are replayed by their assertion owner. Only a
/// resolved procedure with no results can occupy an ordered effect statement.
pub(in crate::construction) fn is_procedure(flat: &flat::Model, callee: &Reference) -> bool {
    resolved_function(flat, callee).is_some_and(|f| f.outputs.is_empty() && !f.body_is_pure())
}

pub(in crate::construction) fn when_call_parts(
    expression: &Expression,
    span: Span,
) -> Result<(&Reference, &[Expression]), ToDaeError> {
    match expression {
        Expression::FunctionCall {
            name,
            args,
            is_constructor: false,
            ..
        } => Ok((name, args)),
        _ => Err(ToDaeError::unsupported_flat(
            "when call equation",
            "expected a function call",
            span,
        )),
    }
}

impl ShapeAnalyzer<'_> {
    /// A call without a receiver still owns the exact argument shapes.
    /// It has no value expression from which to discover the specialization.
    pub(super) fn discover_statement_call(
        &mut self,
        callee: &rumoca_core::Reference,
        args: &[Expression],
        span: Span,
        values: &ShapeEnvironment,
        outputs: &[Option<rumoca_core::ComponentReference>],
        in_when: bool,
    ) -> Result<(), ToDaeError> {
        let inputs = args
            .iter()
            .map(|argument| self.discover_value_shape(argument, values))
            .collect::<Result<Vec<_>, _>>()?;
        if outputs.iter().all(Option::is_none) {
            let procedure = outputs.is_empty()
                && !self.active_specializations.is_empty()
                && is_procedure(self.flat, callee);
            let event = in_when
                && event_callee(self.flat, callee)
                && terminal_print_message(self.flat, callee, args).is_none();
            if !procedure && !event {
                return Ok(());
            }
        }
        let function = callee.var_name().clone();
        let input_values = self.keyed_input_values(&function, args, values, span);
        let (index, prefix) =
            self.certify_regular_call(callee, function, inputs, input_values, span)?;
        if !prefix.is_empty() && self.analysis.certificates[index].results.is_empty() {
            return Err(ToDaeError::unsupported_flat(
                "function call statement",
                "an implicitly vectorized procedure needs ordered iteration",
                span,
            ));
        }
        Ok(())
    }
}
