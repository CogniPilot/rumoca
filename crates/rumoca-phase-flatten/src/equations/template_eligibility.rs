//! Decide whether a symbolic body can own every occurrence in a loop.

use rumoca_core::{BuiltinFunction, ComprehensionTemplate, Expression, ExpressionVisitor};

/// Keep the family domain and concrete rows when a temporal operator needs
/// an identity that becomes available only after substituting the binders.
pub(super) fn supports_symbolic_body(template: &ComprehensionTemplate) -> bool {
    let mut visitor = RequiresConcreteRows(false);
    for residual in &template.body {
        visitor.visit_expression(residual);
    }
    !visitor.0
}

struct RequiresConcreteRows(bool);

impl ExpressionVisitor for RequiresConcreteRows {
    /// Templates are captured before bindings introduce shared calls.
    fn visit_call_result(&mut self, _id: rumoca_core::CallResultId) {}

    fn visit_builtin_call(&mut self, function: &BuiltinFunction, args: &[Expression]) {
        use BuiltinFunction::{Change, Delay, Der, Edge, Pre, Previous};
        match function {
            // Each delay owns a concrete history and timing expression (MLS §3.7.2).
            Delay => self.0 = true,
            Der | Pre | Previous | Change | Edge if args.iter().any(projected_coordinate) => {
                self.0 = true;
            }
            _ => self.walk_builtin_call(function, args),
        }
    }
}

/// An indexed tensor has one coordinate. A field of an array of components
/// (e.g. cells[i].x[k]) has a distinct flat coordinate for each component.
fn projected_coordinate(mut operand: &Expression) -> bool {
    while let Expression::Index { base, .. } = operand {
        operand = base;
    }
    matches!(operand, Expression::FieldAccess { .. })
}
