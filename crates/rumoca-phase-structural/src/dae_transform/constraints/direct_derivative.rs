//! Direct-state derivative preflight for one immutable source round.

#[cfg(test)]
mod tests;

use rustc_hash::FxHashMap;

use super::super::{
    auxiliary_blocks::AuxiliaryBlock,
    differentiation::held_between_events,
    function_derivatives::{SelectedFunctionDerivative, select_derivative},
    parameter_conditionals,
};
use super::{
    DifferentiationFacts, EqualityAnchor, FunctionCallContext, VisitMarks,
    can_materialize_holonomic_value, dae, has_invariant_subscripts, is_differentiable_binary,
    is_differentiable_builtin, is_differentiable_power, is_time_invariant, projected_element,
};

/// Keep the last state's walk. Neighboring affine definitions often prove
/// the same chain. Changing the excluded state changes the anchors, so the
/// old proof must be discarded even if the right-hand side is identical.
pub(super) struct DirectDerivatives<'facts, 'dae> {
    pub(super) view: dae::DaeView<'dae>,
    pub(super) facts: &'facts DifferentiationFacts,
    current: Option<DirectDerivative<'facts, 'dae>>,
}

impl<'facts, 'dae> DirectDerivatives<'facts, 'dae> {
    pub(super) fn new(view: dae::DaeView<'dae>, facts: &'facts DifferentiationFacts) -> Self {
        Self {
            view,
            facts,
            current: None,
        }
    }

    pub(super) fn for_state(
        &mut self,
        demoted: dae::StateId<'dae>,
    ) -> &mut DirectDerivative<'facts, 'dae> {
        self.current.take_if(|walk| walk.demoted != demoted);
        self.current.get_or_insert_with(|| DirectDerivative {
            view: self.view,
            facts: self.facts,
            demoted,
            proved: FxHashMap::default(),
        })
    }
}

pub(super) struct DirectDerivative<'facts, 'dae> {
    view: dae::DaeView<'dae>,
    facts: &'facts DifferentiationFacts,
    demoted: dae::StateId<'dae>,
    proved: FxHashMap<u32, bool>,
}

impl<'dae> DirectDerivative<'_, 'dae> {
    pub(super) fn expression(&mut self, expression: dae::ExprId<'dae>) -> bool {
        self.in_context(expression, &FunctionCallContext::default())
    }

    fn in_context(
        &mut self,
        expression: dae::ExprId<'dae>,
        context: &FunctionCallContext<'dae>,
    ) -> bool {
        let context = context.scoped_to_expression(self.view, expression);
        if !context.is_empty() {
            return self.prove(expression, &context);
        }
        // Each operation requires every operand selected by the immutable
        // facts. A cycle therefore fails every path through it. Mark it false
        // on entry and promote it only after all prerequisites have passed.
        let index = expression.index();
        if let Some(&proved) = self.proved.get(&index) {
            return proved;
        }
        self.proved.insert(index, false);
        let proved = self.prove(expression, &context);
        if proved {
            self.proved.insert(index, true);
        }
        proved
    }

    fn prove(
        &mut self,
        expression: dae::ExprId<'dae>,
        context: &FunctionCallContext<'dae>,
    ) -> bool {
        let view = self.view;
        if let Some(branch) = context.selected_branch(view, expression) {
            return self.in_context(branch, context);
        }
        if let Some(element) = projected_element(view, self.facts, expression) {
            return self.in_context(element, context);
        }
        if let Some(selected) = select_derivative(view, context, expression, 1) {
            return self.selected_derivative(selected, context);
        }
        if let Some((result, nested)) = context.call_result(view, expression) {
            return self.in_context(result, &nested);
        }
        if self.facts.expression_is_zero(view, expression, context)
            || (context.is_empty() && is_time_invariant(view, expression))
        {
            return true;
        }
        view.expression(expression)
            .is_some_and(|node| self.operation(node.operation(), context))
    }

    pub(super) fn block(&mut self, block: &AuxiliaryBlock) -> bool {
        let view = self.view;
        let demoted = self.demoted;
        !block.state_anchors.contains(&demoted.index())
            && block.operands().all(|operand| {
                self.in_context(
                    view.expression_id(operand.expression as usize).unwrap(),
                    &operand.context(view),
                )
            })
    }

    fn operation(
        &mut self,
        operation: dae::ExpressionOperation<'dae>,
        context: &FunctionCallContext<'dae>,
    ) -> bool {
        let view = self.view;
        match operation {
            dae::ExpressionOperation::Literal(_) => true,
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::FunctionParameter(
                parameter,
            )) => context
                .parameter_argument(parameter)
                .is_some_and(|argument| self.in_context(argument, context)),
            dae::ExpressionOperation::Coordinate(coordinate) => self.coordinate(coordinate),
            dae::ExpressionOperation::Unary {
                operator: dae::UnaryOperator::Plus | dae::UnaryOperator::Negate,
                operand,
            } => self.in_context(operand, context),
            dae::ExpressionOperation::Binary { operator, lhs, rhs }
                if context.is_empty() && is_differentiable_power(view, operator, lhs, rhs) =>
            {
                self.in_context(lhs, context)
            }
            dae::ExpressionOperation::Binary { operator, lhs, rhs }
                if is_differentiable_binary(operator) =>
            {
                self.in_context(lhs, context) && self.in_context(rhs, context)
            }
            dae::ExpressionOperation::Builtin { builtin, arguments } => {
                self.builtin(builtin, arguments, context)
            }
            dae::ExpressionOperation::Array(elements) => elements
                .iter()
                .all(|element| self.in_context(element, context)),
            dae::ExpressionOperation::Conditional(operands) => {
                parameter_conditionals::has_parameter_guards(view, context, operands)
                    && parameter_conditionals::values(operands)
                        .all(|value| self.in_context(value, context))
            }
            dae::ExpressionOperation::Field { base, field } => {
                context.projected_field(view, base, field).is_some_and(
                    |(projected, projected_context)| self.in_context(projected, &projected_context),
                )
            }
            dae::ExpressionOperation::Index { base, subscripts } => {
                has_invariant_subscripts(view, subscripts) && self.in_context(base, context)
            }
            _ => false,
        }
    }

    fn selected_derivative(
        &mut self,
        selected: SelectedFunctionDerivative<'dae>,
        context: &FunctionCallContext<'dae>,
    ) -> bool {
        let view = self.view;
        let facts = self.facts;
        let mut value_visited = VisitMarks::default();
        selected
            .arguments
            .iter()
            .all(|argument| match argument.order {
                0 => can_materialize_holonomic_value(
                    view,
                    facts,
                    argument.source,
                    &mut value_visited,
                    context,
                ),
                1 => self.in_context(argument.source, context),
                _ => false,
            })
    }

    /// Admit exactly the pure builtins whose first derivative has a closed DAE
    /// representation. The checked DAE constructor already proves builtin arity
    /// and tensor shapes; this walk proves only that each value operand can itself
    /// be differentiated under the current function-call substitution.
    fn builtin(
        &mut self,
        builtin: dae::PureBuiltin,
        arguments: dae::ExpressionOperands<'dae>,
        context: &FunctionCallContext<'dae>,
    ) -> bool {
        is_differentiable_builtin(builtin, 1)
            && arguments
                .iter()
                .all(|argument| self.in_context(argument, context))
    }

    fn coordinate(&mut self, coordinate: dae::CoordinateView<'dae>) -> bool {
        let view = self.view;
        let facts = self.facts;
        let demoted = self.demoted;
        match coordinate {
            value if held_between_events(value) => true,
            dae::CoordinateView::Time => true,
            dae::CoordinateView::Input(input) => facts.input_derivative(input.index(), 1).is_some(),
            // A retained state differentiates to its explicit rate, if any.
            // Rebuilding a rate that reads der(demoted) would recursively
            // request this substitution. Check the actual leaf reached through
            // auxiliaries, equality anchors, calls, or causal definitions.
            dae::CoordinateView::State(state) => {
                state != demoted
                    && facts.derivative_definitions[state.index() as usize].is_none_or(
                        |definition| {
                            view.expression_id(definition.expression as usize)
                                .is_some_and(|rate| !dae::expr_contains_der_of(view, rate, demoted))
                        },
                    )
            }
            dae::CoordinateView::Algebraic(algebraic) => {
                if let Some(block) = &facts.auxiliary_blocks[algebraic.index() as usize] {
                    return self.block(block);
                }
                if let Some(definition) = &facts.component_definitions[algebraic.index() as usize] {
                    return definition
                        .leaves()
                        .into_iter()
                        .all(|leaf| self.expression(view.expression_id(leaf as usize).unwrap()));
                }
                match facts
                    .equalities
                    .anchor_for_demotion(algebraic.index(), demoted.index())
                {
                    Some((EqualityAnchor::Invariant { .. }, _)) => true,
                    Some((anchor @ EqualityAnchor::State(_), _)) => facts
                        .equalities
                        .payload_anchor_expression(anchor)
                        .and_then(|anchor| view.expression_id(anchor as usize))
                        .is_some_and(|anchor| self.expression(anchor)),
                    None => facts
                        .algebraic_definition(view, algebraic)
                        .is_some_and(|definition| self.expression(definition)),
                }
            }
            dae::CoordinateView::Derivative(state) => {
                state != demoted
                    && facts.derivative_definitions[state.index() as usize].is_some_and(
                        |definition| {
                            view.expression_id(definition.expression as usize)
                                .is_some_and(|definition| self.expression(definition))
                        },
                    )
            }
            _ => false,
        }
    }
}
