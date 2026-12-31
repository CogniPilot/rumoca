//! Prove exact zeros through definitions, projections and resolved function calls.

use super::{FactSlots, FunctionCallContext, MaterializedAnchors, WitnessKey, dae};

impl MaterializedAnchors<'_> {
    /// A zero proof reads only the factors it inspects. It can succeed even
    /// when the entire product cannot be reconstructed. Its dependencies
    /// must therefore stay separate from the coordinate's value witness.
    pub(in crate::dae_transform) fn expression_is_zero<'dae>(
        &mut self,
        view: dae::DaeView<'dae>,
        expression: dae::ExprId<'dae>,
        context: &FunctionCallContext<'dae>,
    ) -> bool {
        let zero = self.prove_zero(view, expression, context);
        self.finish_zero(zero)
    }

    /// The caller has already entered this expression's scope and
    /// followed any projection. Use that same operation for its zero proof.
    pub(in crate::dae_transform::constraints) fn selected_is_zero<'dae>(
        &mut self,
        view: dae::DaeView<'dae>,
        expression: dae::ExprId<'dae>,
        operation: dae::ExpressionOperation<'dae>,
        context: &FunctionCallContext<'dae>,
    ) -> bool {
        let zero = self.prove_selected(view, expression, operation, context);
        self.finish_zero(zero)
    }

    fn finish_zero(&mut self, zero: bool) -> bool {
        // A failed search exhausted all reachable factors. A successful
        // search may have found a zero *after* cutting a cycle. In that case
        // the cut's readers must be allowed to use the new proof next time.
        if let Some(provisional) = self.after_zero_cut.take()
            && zero
        {
            for key in provisional {
                self.witnesses.remove(&key);
            }
        }
        zero
    }

    fn prove_zero<'dae>(
        &mut self,
        view: dae::DaeView<'dae>,
        expression: dae::ExprId<'dae>,
        context: &FunctionCallContext<'dae>,
    ) -> bool {
        let Some(node) = view.expression(expression) else {
            return false;
        };
        let operation = node.operation();
        let context = &context.scoped_to_expression(view, expression);
        if let Some(selected) = self.selected_operand(view, expression, operation, context) {
            return self.prove_zero(view, selected, context);
        }
        self.prove_selected(view, expression, operation, context)
    }

    fn prove_selected<'dae>(
        &mut self,
        view: dae::DaeView<'dae>,
        expression: dae::ExprId<'dae>,
        operation: dae::ExpressionOperation<'dae>,
        context: &FunctionCallContext<'dae>,
    ) -> bool {
        match operation {
            dae::ExpressionOperation::Call { .. } => context
                .call_result(view, expression)
                .is_some_and(|(result, nested)| self.prove_zero(view, result, &nested)),
            dae::ExpressionOperation::Literal(
                dae::DaeLiteral::Real(0.0) | dae::DaeLiteral::Integer(0),
            )
            | dae::ExpressionOperation::Builtin {
                builtin: dae::PureBuiltin::Zeros,
                ..
            } => true,
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::FunctionParameter(
                parameter,
            )) => context
                .parameter_argument(parameter)
                .is_some_and(|argument| self.prove_zero(view, argument, context)),
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::Algebraic(algebraic)) => {
                self.algebraic_is_zero(view, algebraic, context)
            }
            dae::ExpressionOperation::Unary {
                operator: dae::UnaryOperator::Plus | dae::UnaryOperator::Negate,
                operand,
            } => self.prove_zero(view, operand, context),
            dae::ExpressionOperation::Binary {
                operator: dae::BinaryOperator::Multiply,
                lhs,
                rhs,
            } => self.prove_zero(view, lhs, context) || self.prove_zero(view, rhs, context),
            dae::ExpressionOperation::Field { base, field } => context
                .projected_field(view, base, field)
                .is_some_and(|(projected, projected_context)| {
                    self.prove_zero(view, projected, &projected_context)
                }),
            _ => false,
        }
    }

    fn algebraic_is_zero<'dae>(
        &mut self,
        view: dae::DaeView<'dae>,
        algebraic: dae::AlgebraicId<'dae>,
        context: &FunctionCallContext<'dae>,
    ) -> bool {
        let prove = |table: &mut Self| {
            table
                .facts
                .algebraic(algebraic.index())
                .zero_test_value(view, algebraic)
                .is_some_and(|value| table.prove_zero(view, value, context))
        };
        if !context.is_empty() {
            return prove(self);
        }
        self.witnessed(
            WitnessKey::Zero(algebraic.index()),
            &mut Vec::new(),
            |table, _, _| prove(table),
        )
    }
}
