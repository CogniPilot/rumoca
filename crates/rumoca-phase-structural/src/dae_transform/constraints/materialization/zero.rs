//! Prove exact zeros through definitions, projections and resolved function calls.

use super::{
    FactSlots, FunctionCallContext, MaterializedAnchors, WitnessKey, dae, projected_element,
};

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
        let scoped_context = context.scoped_to_expression(view, expression);
        let context = &scoped_context;
        if let Some(branch) = context.selected_branch(view, expression) {
            return self.prove_zero(view, branch, context);
        }
        if let Some(element) = projected_element(view, &self.facts, expression) {
            return self.prove_zero(view, element, context);
        }
        if let Some((result, nested)) = context.call_result(view, expression) {
            return self.prove_zero(view, result, &nested);
        }
        let Some(node) = view.expression(expression) else {
            return false;
        };
        match node.operation() {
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
