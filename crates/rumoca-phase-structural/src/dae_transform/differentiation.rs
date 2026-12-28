//! Exact symbolic differentiation over the rebuilt expression graph.
//!
//! Differentiation emits into the same construction as the rebuild, so a
//! derivative and the value it was taken from share subexpressions rather than
//! duplicating them. [`Derivative::Zero`] is a real algebraic zero, not a
//! literal, which keeps a structurally vanishing term out of the rebuilt graph
//! entirely instead of leaving `0 * x` for a later pass to notice.
//!
//! Every `unreachable!` below is discharged by a preflight in
//! [`constraints`](super::constraints): only an expression that
//! `is_differentiable` or `can_differentiate_order` already accepted ever
//! reaches these arms.

mod algebra;
pub(super) mod conditionals;
mod formal;
pub(super) use formal::FORMAL_OPERATION_REFUSAL;
mod geometry;
mod lifted_values;
mod linear_solve;

use rumoca_ir_dae as dae;

use super::HolonomicDifferentiationProof;
use super::builtin_profiles::{is_linear_tensor_map, is_materializable_builtin};
use super::component_projection::projected_element;
use super::equalities::{DerivativeAnchors, EqualityAnchor, EqualitySign, is_time_invariant};
use super::expressions::ExpressionRebuilder;
use super::variables::TargetVariable;

/// MLS Appendix B.1b holds a discrete Real and its left limit between
/// events. Neither is a time-invariant coefficient: a rebuilt value must
/// still read its own coordinate after an event.
pub(super) const fn held_between_events(coordinate: dae::CoordinateView<'_>) -> bool {
    matches!(
        coordinate,
        dae::CoordinateView::Parameter(_)
            | dae::CoordinateView::DiscreteReal(_)
            | dae::CoordinateView::PreDiscreteReal(_)
    )
}

impl<'source, 'borrow, 'storage, 'target> ExpressionRebuilder<'source, 'borrow, 'storage, 'target> {
    /// Differentiate only under the certificate collected for this exact
    /// residual from the finalized source DAE.
    pub(super) fn differentiate_holonomic(
        &mut self,
        source_id: dae::ExprId<'source>,
        order: u8,
        proof: &HolonomicDifferentiationProof,
        provenance: dae::DaeProvenance,
    ) -> Result<Derivative<'target>, dae::DaeConstructionError> {
        assert_eq!(source_id.index(), proof.residual);
        assert!(order <= proof.maximum_order);
        assert!(!proof.anchored_states.is_empty());
        let previous = self.state_only_derivative;
        // Only a lower-order derivative retained as a manifold row must be
        // materialized through exact state anchors. A first derivative that
        // is itself the replacement equation must retain its algebraic
        // unknowns.
        self.state_only_derivative = order < proof.maximum_order;
        let previous_anchors = std::mem::replace(
            &mut self.derivative_anchors,
            if self.state_only_derivative {
                DerivativeAnchors::Exact
            } else {
                proof.derivative_anchors
            },
        );
        let differentiated = match &proof.component {
            Some(component) => self.differentiate_component(component, order, provenance),
            None => self.differentiate_order(source_id, order, provenance),
        };
        self.state_only_derivative = previous;
        self.derivative_anchors = previous_anchors;
        differentiated
    }

    /// Re-express a proved holonomic position residual entirely through exact
    /// state or invariant anchors before it enters the retained manifold.
    pub(super) fn materialize_holonomic_value(
        &mut self,
        source_id: dae::ExprId<'source>,
        proof: &HolonomicDifferentiationProof,
        provenance: dae::DaeProvenance,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        assert_eq!(source_id.index(), proof.residual);
        match &proof.component {
            Some(component) => self.materialize_component_value(component, provenance),
            None => self.materialize_exact_value(source_id, provenance),
        }
    }

    pub(super) fn differentiate(
        &mut self,
        source_id: dae::ExprId<'source>,
        provenance: dae::DaeProvenance,
    ) -> Result<Derivative<'target>, dae::DaeConstructionError> {
        self.differentiate_order(source_id, 1, provenance)
    }

    pub(super) fn differentiate_lifted_algebraic(
        &mut self,
        source_algebraic: u32,
        proof: &HolonomicDifferentiationProof,
        provenance: dae::DaeProvenance,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        let definition = self
            .source
            .expression_id(proof.residual as usize)
            .expect("lift proof definition resolves");
        assert_eq!(proof.maximum_order, 1);
        let TargetVariable::State(target_state) =
            self.variables[source_algebraic as usize].identity
        else {
            unreachable!("lift proof target was reserved as a state")
        };
        let derivative = self
            .target
            .at(provenance)
            .coordinate(dae::CoordinateInput::Derivative(target_state))?;
        assert_eq!(definition.index(), proof.residual);
        assert!(!proof.anchored_states.is_empty());
        let previous = std::mem::replace(&mut self.derivative_anchors, proof.derivative_anchors);
        let rhs = match &proof.lifted_value {
            Some(value) => self.reconstruct_lifted_value(value, true, provenance),
            None => self.differentiate_order(definition, 1, provenance),
        };
        self.derivative_anchors = previous;
        match rhs? {
            Derivative::Zero => Ok(derivative),
            Derivative::Expression(rhs) => {
                self.target
                    .at(provenance)
                    .binary(dae::BinaryOperator::Subtract, derivative, rhs)
            }
        }
    }

    pub(super) fn materialize_lifted_algebraic_value(
        &mut self,
        source_algebraic: u32,
        proof: &HolonomicDifferentiationProof,
        provenance: dae::DaeProvenance,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        let definition = self
            .source
            .expression_id(proof.residual as usize)
            .expect("lift proof definition resolves");
        let TargetVariable::State(target_state) =
            self.variables[source_algebraic as usize].identity
        else {
            unreachable!("lift proof target was reserved as a state")
        };
        let state = self
            .target
            .at(provenance)
            .coordinate(dae::CoordinateInput::State(target_state))?;
        let value = match &proof.lifted_value {
            Some(value) => {
                let value = self.reconstruct_lifted_value(value, false, provenance)?;
                self.materialize_derivative(value, definition, provenance)?
            }
            None => self.materialize_exact_value(definition, provenance)?,
        };
        self.target
            .at(provenance)
            .binary(dae::BinaryOperator::Subtract, state, value)
    }

    pub(super) fn differentiate_order(
        &mut self,
        source_id: dae::ExprId<'source>,
        order: u8,
        provenance: dae::DaeProvenance,
    ) -> Result<Derivative<'target>, dae::DaeConstructionError> {
        let scoped = self
            .function_context
            .scoped_to_expression(self.source, source_id);
        let previous = std::mem::replace(&mut self.function_context, scoped);
        let key = self.scoped_reconstruction_key(source_id, order, provenance);
        let differentiated = match self.scoped_cache.derivatives.get(&key).copied() {
            Some(value) => Ok(value),
            None => {
                let result = self.differentiate_order_scoped(source_id, order, provenance);
                if let Ok(value) = result {
                    self.scoped_cache.derivatives.insert(key, value);
                }
                result
            }
        };
        self.function_context = previous;
        differentiated
    }

    fn differentiate_unary(
        &mut self,
        operator: dae::UnaryOperator,
        operand: dae::ExprId<'source>,
        order: u8,
        provenance: dae::DaeProvenance,
    ) -> Result<Derivative<'target>, dae::DaeConstructionError> {
        let derivative = self.differentiate_order(operand, order, provenance)?;
        match (operator, derivative) {
            (_, Derivative::Zero) => Ok(Derivative::Zero),
            (dae::UnaryOperator::Plus, derivative) => Ok(derivative),
            (dae::UnaryOperator::Negate, Derivative::Expression(operand)) => self
                .target
                .at(provenance)
                .unary(dae::UnaryOperator::Negate, operand)
                .map(Derivative::Expression),
            (dae::UnaryOperator::Not, _) => {
                unreachable!("differentiability preflight rejects Boolean negation")
            }
        }
    }

    fn differentiate_order_scoped(
        &mut self,
        source_id: dae::ExprId<'source>,
        order: u8,
        provenance: dae::DaeProvenance,
    ) -> Result<Derivative<'target>, dae::DaeConstructionError> {
        if let Some(branch) = self
            .function_context
            .selected_branch(self.source, source_id)
        {
            return self.differentiate_order(branch, order, provenance);
        }
        if self.formal_products.is_none()
            && let Some(element) = projected_element(self.source, self.facts, source_id)
        {
            return self.differentiate_order(element, order, provenance);
        }
        let supplied = super::function_derivatives::select_derivative(
            self.source,
            &self.function_context,
            source_id,
            order,
        );
        if supplied.is_none()
            && let Some((result, nested)) =
                self.function_context.call_result(self.source, source_id)
        {
            let previous = std::mem::replace(&mut self.function_context, nested);
            let differentiated = self.differentiate_order(result, order, provenance);
            self.function_context = previous;
            return differentiated;
        }
        if self.formal_products.is_none()
            && self
                .facts
                .expression_is_zero(self.source, source_id, &self.function_context)
        {
            return Ok(Derivative::Zero);
        }
        if let Some(selected) = supplied {
            return self.differentiate_supplied_function(selected, provenance);
        }
        let source = self
            .source
            .expression(source_id)
            .expect("differentiable expression identity resolves");
        if self.function_context.is_empty()
            && self.facts.invariance.expression(self.source, source_id)
        {
            return Ok(Derivative::Zero);
        }
        if let Some(products) = &mut self.formal_products {
            // Structural projection did not issue rates for a factor read
            // only by an omitted term. Never request those coordinates.
            if self.function_context.is_empty()
                && products.omits_scalar_product(self.source, source)
            {
                return Ok(Derivative::Zero);
            }
            if order > 2
                && let dae::ExpressionOperation::Binary { operator, lhs, rhs } = source.operation()
            {
                return self
                    .differentiate_linear_binary(source_id, operator, lhs, rhs, order, provenance);
            }
            self.check_formal_operation(source_id, order, provenance)?;
        }
        match source.operation() {
            dae::ExpressionOperation::Literal(_) => Ok(Derivative::Zero),
            dae::ExpressionOperation::Coordinate(coordinate) => {
                self.differentiate_coordinate(coordinate, order, provenance)
            }
            dae::ExpressionOperation::Unary { operator, operand } => {
                self.differentiate_unary(operator, operand, order, provenance)
            }
            dae::ExpressionOperation::Binary { operator, lhs, rhs } => {
                self.differentiate_binary(operator, lhs, rhs, order, provenance)
            }
            dae::ExpressionOperation::Array(elements) => {
                self.differentiate_array(elements.iter(), &[], order, provenance)
            }
            // A comprehension's checked domain is fixed. Differentiate its
            // body at the same binders and close it over that domain again.
            dae::ExpressionOperation::Comprehension { domain, body } => {
                match self.differentiate_order(body, order, provenance)? {
                    Derivative::Zero => Ok(Derivative::Zero),
                    Derivative::Expression(value) => self
                        .close_comprehension(domain, value, provenance)
                        .map(Derivative::Expression),
                }
            }
            dae::ExpressionOperation::Conditional(operands) => self
                .materialize_parameter_conditional(source_id, operands, Some(order), provenance)
                .map(Derivative::Expression),
            dae::ExpressionOperation::Builtin { builtin, arguments }
                if is_linear_tensor_map(builtin) =>
            {
                self.differentiate_linear_tensor_map(builtin, arguments, order, provenance)
            }
            dae::ExpressionOperation::Builtin { builtin, arguments } => {
                self.differentiate_builtin(builtin, arguments, order, provenance)
            }
            dae::ExpressionOperation::Index { base, subscripts } => {
                self.differentiate_index(base, subscripts, order, provenance)
            }
            dae::ExpressionOperation::Field { base, field } => {
                self.differentiate_projected_field(base, field, order, provenance)
            }
            _ => unreachable!("differentiability preflight rejects this operation"),
        }
    }

    /// A coordinate's own definition lies outside the `smooth` that reads it,
    /// so it is differentiated without that certificate.
    fn differentiate_coordinate(
        &mut self,
        coordinate: dae::CoordinateView<'source>,
        order: u8,
        provenance: dae::DaeProvenance,
    ) -> Result<Derivative<'target>, dae::DaeConstructionError> {
        let enclosing = self.smooth_certificate.take();
        let derivative = self.differentiate_uncertified_coordinate(coordinate, order, provenance);
        self.smooth_certificate = enclosing;
        derivative
    }

    fn differentiate_uncertified_coordinate(
        &mut self,
        coordinate: dae::CoordinateView<'source>,
        order: u8,
        provenance: dae::DaeProvenance,
    ) -> Result<Derivative<'target>, dae::DaeConstructionError> {
        if held_between_events(coordinate) {
            return Ok(Derivative::Zero);
        }
        if self.formal_products.is_some()
            && let Some(derivative) = self.formal_coordinate(coordinate, order, provenance)?
        {
            return Ok(derivative);
        }
        match coordinate {
            dae::CoordinateView::Input(input) => {
                let derivative = self
                    .facts
                    .input_derivative(input.index(), order)
                    .expect("differentiability preflight proved a derivative input");
                let TargetVariable::Input(derivative) =
                    self.variables[derivative as usize].identity
                else {
                    unreachable!("a derivative input is rebuilt as an input")
                };
                self.target
                    .at(provenance)
                    .coordinate(dae::CoordinateInput::Input(derivative))
                    .map(Derivative::Expression)
            }
            dae::CoordinateView::Time if order == 1 => self
                .target
                .at(provenance)
                .literal(dae::DaeLiteral::Real(1.0))
                .map(Derivative::Expression),
            dae::CoordinateView::Time => Ok(Derivative::Zero),
            dae::CoordinateView::State(state) => self.differentiate_state(state, order, provenance),
            dae::CoordinateView::FunctionParameter(parameter) => {
                let argument = self
                    .function_context
                    .parameter_argument(parameter)
                    .expect("differentiability preflight resolved this function parameter");
                self.differentiate_order(argument, order, provenance)
            }
            dae::CoordinateView::Algebraic(algebraic) => {
                self.differentiate_algebraic(algebraic, order, provenance)
            }
            dae::CoordinateView::Derivative(state) => {
                let definition = self.facts.derivative_definitions[state.index() as usize]
                    .expect("differentiability preflight proved this derivative defined");
                let definition = self
                    .source
                    .expression_id(definition.expression as usize)
                    .expect("explicit derivative definition resolves");
                self.differentiate_order(definition, order, provenance)
            }
            _ => unreachable!("differentiability preflight rejects this coordinate"),
        }
    }

    fn differentiate_supplied_function(
        &mut self,
        selected: super::function_derivatives::SelectedFunctionDerivative<'source>,
        provenance: dae::DaeProvenance,
    ) -> Result<Derivative<'target>, dae::DaeConstructionError> {
        let mut arguments = Vec::new();
        for argument in &selected.arguments {
            let value = if argument.order > 0 {
                let tangent =
                    self.differentiate_order(argument.source, argument.order, provenance)?;
                self.materialize_derivative(tangent, argument.source, provenance)?
            } else if self.state_only_derivative {
                self.materialize_exact_value(argument.source, provenance)?
            } else {
                self.rebuild_instantiated(argument.source)?
            };
            arguments.push(value);
        }
        let dae::ExpressionOperation::Call {
            arguments: source_arguments,
            ..
        } = self.source.expression(selected.source).unwrap().operation()
        else {
            unreachable!("a supplied derivative starts from a call")
        };
        let mut prefix = source_arguments.len();
        let mut call =
            self.rebuild_call_value(selected.source, &arguments[..prefix], provenance)?;
        for link in selected.chain {
            prefix += link.tangent_inputs().count();
            let link = self.rebuilt_derivative(link.id());
            call = self.target.at(provenance).differentiated_call(
                call,
                link.ordinal(),
                arguments[..prefix].iter().copied(),
            )?;
        }
        Ok(Derivative::Expression(call))
    }

    fn differentiate_index(
        &mut self,
        base: dae::ExprId<'source>,
        subscripts: dae::SubscriptsView<'source>,
        order: u8,
        provenance: dae::DaeProvenance,
    ) -> Result<Derivative<'target>, dae::DaeConstructionError> {
        let Derivative::Expression(derivative) =
            self.differentiate_order(base, order, provenance)?
        else {
            return Ok(Derivative::Zero);
        };
        let subscripts = self.rebuild_instantiated_subscripts(subscripts)?;
        self.target
            .at(provenance)
            .index(derivative, subscripts)
            .map(Derivative::Expression)
    }

    fn differentiate_projected_field(
        &mut self,
        base: dae::ExprId<'source>,
        field: u32,
        order: u8,
        provenance: dae::DaeProvenance,
    ) -> Result<Derivative<'target>, dae::DaeConstructionError> {
        let (projected, projected_context) = self
            .function_context
            .projected_field(self.source, base, field)
            .expect("differentiability preflight resolved this record field");
        let previous = std::mem::replace(&mut self.function_context, projected_context);
        let differentiated = self.differentiate_order(projected, order, provenance);
        self.function_context = previous;
        differentiated
    }

    /// Differentiate an algebraic through either its equality-class anchor or
    /// the unique acyclic causal definition proved for the finalized DAE.
    fn differentiate_algebraic(
        &mut self,
        algebraic: dae::AlgebraicId<'source>,
        order: u8,
        provenance: dae::DaeProvenance,
    ) -> Result<Derivative<'target>, dae::DaeConstructionError> {
        if self.facts.auxiliary_blocks[algebraic.index() as usize].is_some() {
            return self
                .auxiliary_value(algebraic.index(), order, provenance)
                .map(Derivative::Expression);
        }
        if let Some(definition) =
            self.facts.component_definitions[algebraic.index() as usize].clone()
        {
            return self.differentiate_definition(&definition, order, provenance);
        }
        let anchor = self.facts.equalities.reconstruction_anchor(
            algebraic.index(),
            self.derivative_anchors,
            self.candidate.map(|candidate| candidate.state),
        );
        let Some((anchor, sign)) = anchor else {
            let definition = self
                .facts
                .algebraic_definition(self.source, algebraic)
                .expect("differentiability preflight proves a causal algebraic definition");
            return self.differentiate_order(definition, order, provenance);
        };
        let EqualityAnchor::State(_) = anchor else {
            // A class pinned to a time-invariant value has derivative zero.
            return Ok(Derivative::Zero);
        };
        let anchor = self
            .facts
            .equalities
            .payload_anchor_expression(anchor)
            .and_then(|anchor| self.source.expression_id(anchor as usize))
            .expect("a state equality anchor has a checked payload expression");
        let derivative = match self.differentiate_order(anchor, order, provenance)? {
            Derivative::Zero => Derivative::Zero,
            Derivative::Expression(value) => {
                Derivative::Expression(self.shape_equality_anchor(algebraic, value, provenance)?)
            }
        };
        match (sign, derivative) {
            (EqualitySign::Same, derivative)
            | (EqualitySign::Opposite, derivative @ Derivative::Zero) => Ok(derivative),
            (EqualitySign::Opposite, Derivative::Expression(anchor)) => self
                .target
                .at(provenance)
                .unary(dae::UnaryOperator::Negate, anchor)
                .map(Derivative::Expression),
        }
    }

    fn differentiate_state(
        &mut self,
        source_state: dae::StateId<'source>,
        order: u8,
        provenance: dae::DaeProvenance,
    ) -> Result<Derivative<'target>, dae::DaeConstructionError> {
        if let Some(definition) = self.facts.derivative_definitions[source_state.index() as usize] {
            let definition = self
                .source
                .expression_id(definition.expression as usize)
                .expect("explicit derivative definition resolves");
            if order > 1 {
                return self.differentiate_order(definition, order - 1, provenance);
            }
            let definition = if self.state_only_derivative {
                self.materialize_exact_value(definition, provenance)?
            } else {
                self.rebuild(definition)?
            };
            return Ok(Derivative::Expression(definition));
        }
        let TargetVariable::State(state) = self.variables[source_state.index() as usize].identity
        else {
            unreachable!("candidate RHS cannot refer to the demoted state")
        };
        self.target
            .at(provenance)
            .coordinate(dae::CoordinateInput::Derivative(state))
            .map(Derivative::Expression)
    }

    /// Rebuild one scalar expression while replacing algebraic coordinates by
    /// the exact value anchor proved for their equality class.
    pub(super) fn materialize_exact_value(
        &mut self,
        source_id: dae::ExprId<'source>,
        provenance: dae::DaeProvenance,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        let scoped = self
            .function_context
            .scoped_to_expression(self.source, source_id);
        let previous = std::mem::replace(&mut self.function_context, scoped);
        let key = self.scoped_reconstruction_key(source_id, 0, provenance);
        let materialized = match self.scoped_cache.materialized.get(&key).copied() {
            Some(value) => Ok(value),
            None => {
                let result = self
                    .materialize_exact_value_scoped(source_id, provenance)
                    .and_then(|value| self.preserve_real_value_type(source_id, value, provenance));
                if let Ok(value) = result {
                    self.scoped_cache.materialized.insert(key, value);
                }
                result
            }
        };
        self.function_context = previous;
        materialized
    }

    fn materialize_exact_value_scoped(
        &mut self,
        source_id: dae::ExprId<'source>,
        provenance: dae::DaeProvenance,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        if let Some(branch) = self
            .function_context
            .selected_branch(self.source, source_id)
        {
            return self.materialize_exact_value(branch, provenance);
        }
        if let Some(element) = projected_element(self.source, self.facts, source_id) {
            return self.materialize_exact_value(element, provenance);
        }
        let source = self
            .source
            .expression(source_id)
            .expect("materializable expression resolves");
        // The holonomic value preflight accepts a value this predicate proves
        // zero without asking for its factors (`i * 0`), so it is rebuilt as
        // that zero here.
        if self
            .facts
            .expression_is_zero(self.source, source_id, &self.function_context)
        {
            return super::expressions::shaped_zero(
                self.target,
                source.value_type().dimensions(),
                provenance,
            );
        }
        match source.operation() {
            dae::ExpressionOperation::Literal(_) | dae::ExpressionOperation::Range(_) => {
                self.rebuild(source_id)
            }
            dae::ExpressionOperation::Coordinate(coordinate) => {
                self.materialize_coordinate_value(source_id, coordinate, provenance)
            }
            dae::ExpressionOperation::Unary {
                operator: operator @ (dae::UnaryOperator::Plus | dae::UnaryOperator::Negate),
                operand,
            } => {
                let operand = self.materialize_exact_value(operand, provenance)?;
                self.target.at(provenance).unary(operator, operand)
            }
            dae::ExpressionOperation::Binary { operator, lhs, rhs }
                if super::builtin_profiles::is_differentiable_binary(operator)
                    || operator == dae::BinaryOperator::Power =>
            {
                let lhs = self.materialize_exact_value(lhs, provenance)?;
                let rhs = self.materialize_exact_value(rhs, provenance)?;
                self.target.at(provenance).binary(operator, lhs, rhs)
            }
            dae::ExpressionOperation::Array(elements) => {
                self.materialize_array(elements.iter(), &[], provenance)
            }
            dae::ExpressionOperation::Call { arguments, .. } => {
                let arguments = arguments
                    .iter()
                    .map(|argument| self.materialize_exact_value(argument, provenance))
                    .collect::<Result<Vec<_>, _>>()?;
                self.rebuild_call_value(source_id, &arguments, provenance)
            }
            dae::ExpressionOperation::Conditional(operands) => {
                self.materialize_parameter_conditional(source_id, operands, None, provenance)
            }
            dae::ExpressionOperation::Field { base, field } => {
                self.materialize_projected_field(source_id, base, field, provenance)
            }
            dae::ExpressionOperation::Index { base, subscripts } => {
                let base = self.materialize_exact_value(base, provenance)?;
                let subscripts = self.rebuild_instantiated_subscripts(subscripts)?;
                self.target.at(provenance).index(base, subscripts)
            }
            dae::ExpressionOperation::Builtin { builtin, arguments }
                if is_materializable_builtin(builtin) =>
            {
                self.materialize_builtin_value(builtin, arguments, provenance)
            }
            _ => Err(dae::DaeConstructionError::IncompleteDefinition {
                kind: "state-only manifold substitution",
                index: source_id.index(),
                span: provenance.span(),
            }),
        }
    }

    fn materialize_coordinate_value(
        &mut self,
        source_id: dae::ExprId<'source>,
        coordinate: dae::CoordinateView<'source>,
        provenance: dae::DaeProvenance,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        match coordinate {
            value if held_between_events(value) => self.rebuild(source_id),
            dae::CoordinateView::Time
            | dae::CoordinateView::Input(_)
            | dae::CoordinateView::State(_) => self.rebuild(source_id),
            dae::CoordinateView::FunctionParameter(parameter) => {
                let argument = self
                    .function_context
                    .parameter_argument(parameter)
                    .expect("holonomic value preflight resolves this function parameter");
                self.materialize_exact_value(argument, provenance)
            }
            dae::CoordinateView::Algebraic(algebraic) => {
                self.materialize_algebraic_value(algebraic, provenance)
            }
            dae::CoordinateView::Derivative(state) => {
                let definition = self.facts.derivative_definitions[state.index() as usize]
                    .expect("holonomic value preflight proves an independent rate definition");
                let expression = self
                    .source
                    .expression_id(definition.expression as usize)
                    .expect("explicit derivative definition resolves");
                self.materialize_exact_value(expression, provenance)
            }
            _ => Err(dae::DaeConstructionError::IncompleteDefinition {
                kind: "state-only manifold substitution",
                index: source_id.index(),
                span: provenance.span(),
            }),
        }
    }

    fn materialize_projected_field(
        &mut self,
        source_id: dae::ExprId<'source>,
        base: dae::ExprId<'source>,
        field: u32,
        provenance: dae::DaeProvenance,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        let (projected, context) = self
            .function_context
            .projected_field(self.source, base, field)
            .ok_or(dae::DaeConstructionError::IncompleteDefinition {
                kind: "state-only manifold substitution",
                index: source_id.index(),
                span: provenance.span(),
            })?;
        let previous = std::mem::replace(&mut self.function_context, context);
        let materialized = self.materialize_exact_value(projected, provenance);
        self.function_context = previous;
        materialized
    }

    fn materialize_algebraic_value(
        &mut self,
        algebraic: dae::AlgebraicId<'source>,
        provenance: dae::DaeProvenance,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        if self.facts.auxiliary_blocks[algebraic.index() as usize].is_some() {
            return self.auxiliary_value(algebraic.index(), 0, provenance);
        }
        if let Some(definition) =
            self.facts.component_definitions[algebraic.index() as usize].clone()
        {
            return self.materialize_definition(&definition, provenance);
        }
        if self.facts.is_zero_pinned(algebraic.index()) {
            let variable = self
                .source
                .variable(algebraic.into())
                .expect("materialized algebraic declaration resolves");
            return super::expressions::shaped_zero(
                self.target,
                variable.value_type().dimensions(),
                provenance,
            );
        }
        let (anchor, sign) = self
            .facts
            .algebraic_value_definition(self.source, algebraic)
            .expect("holonomic value preflight proves an exact algebraic value");
        let anchor = self.materialize_exact_value(anchor, provenance)?;
        let anchor = self.shape_equality_anchor(algebraic, anchor, provenance)?;
        match sign {
            EqualitySign::Same => Ok(anchor),
            EqualitySign::Opposite => self
                .target
                .at(provenance)
                .unary(dae::UnaryOperator::Negate, anchor),
        }
    }

    fn materialize_builtin_value(
        &mut self,
        builtin: dae::PureBuiltin,
        arguments: dae::ExpressionOperands<'source>,
        provenance: dae::DaeProvenance,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        let function = (builtin == dae::PureBuiltin::LinearSolve)
            .then(|| self.linear_solve_function(arguments));
        let arguments = arguments
            .iter()
            .map(|argument| self.materialize_exact_value(argument, provenance))
            .collect::<Result<Vec<_>, _>>()?;
        match function {
            Some(function) => self.target.at(provenance).call(function, 0, arguments),
            None => self.target.at(provenance).builtin(builtin, arguments),
        }
    }

    pub(super) fn materialize_array(
        &mut self,
        elements: impl Iterator<Item = dae::ExprId<'source>>,
        inner_dimensions: &[u32],
        provenance: dae::DaeProvenance,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        let elements = elements
            .map(|element| self.materialize_exact_value(element, provenance))
            .collect::<Result<Vec<_>, _>>()?;
        self.assemble_array(elements, inner_dimensions, provenance)
    }

    pub(super) fn differentiate_array(
        &mut self,
        elements: impl Iterator<Item = dae::ExprId<'source>>,
        inner_dimensions: &[u32],
        order: u8,
        provenance: dae::DaeProvenance,
    ) -> Result<Derivative<'target>, dae::DaeConstructionError> {
        let mut derivatives = Vec::with_capacity(elements.size_hint().0);
        let mut any_nonzero = false;
        for element in elements {
            let derivative = self.differentiate_order(element, order, provenance)?;
            any_nonzero |= matches!(derivative, Derivative::Expression(_));
            derivatives.push((element, derivative));
        }
        if !any_nonzero {
            return Ok(Derivative::Zero);
        }
        let elements = derivatives
            .into_iter()
            .map(|(source, derivative)| self.materialize_derivative(derivative, source, provenance))
            .collect::<Result<Vec<_>, _>>()?;
        self.assemble_array(elements, inner_dimensions, provenance)
            .map(Derivative::Expression)
    }

    /// Literal arrays already carry nested element shapes. A complete set
    /// of indexed scalar definitions supplies the inner extents in row-major order.
    fn assemble_array(
        &mut self,
        mut elements: Vec<dae::ExprId<'target>>,
        inner_dimensions: &[u32],
        provenance: dae::DaeProvenance,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        for &extent in inner_dimensions.iter().rev() {
            elements = elements
                .chunks(extent as usize)
                .map(|row| self.target.at(provenance).array(row.to_vec()))
                .collect::<Result<_, _>>()?;
        }
        self.target.at(provenance).array(elements)
    }

    fn differentiate_linear_tensor_map(
        &mut self,
        builtin: dae::PureBuiltin,
        arguments: dae::ExpressionOperands<'source>,
        order: u8,
        provenance: dae::DaeProvenance,
    ) -> Result<Derivative<'target>, dae::DaeConstructionError> {
        let mut derivatives = Vec::with_capacity(arguments.len());
        let mut any_nonzero = false;
        for argument in arguments.iter() {
            let derivative = self.differentiate_order(argument, order, provenance)?;
            any_nonzero |= matches!(derivative, Derivative::Expression(_));
            derivatives.push((argument, derivative));
        }
        if !any_nonzero {
            return Ok(Derivative::Zero);
        }
        let arguments = derivatives
            .into_iter()
            .map(|(source, derivative)| self.materialize_derivative(derivative, source, provenance))
            .collect::<Result<Vec<_>, _>>()?;
        self.target
            .at(provenance)
            .builtin(builtin, arguments)
            .map(Derivative::Expression)
    }

    fn differentiate_binary(
        &mut self,
        operator: dae::BinaryOperator,
        lhs: dae::ExprId<'source>,
        rhs: dae::ExprId<'source>,
        order: u8,
        provenance: dae::DaeProvenance,
    ) -> Result<Derivative<'target>, dae::DaeConstructionError> {
        match operator {
            dae::BinaryOperator::Add
            | dae::BinaryOperator::Subtract
            | dae::BinaryOperator::ElementwiseAdd
            | dae::BinaryOperator::ElementwiseSubtract => {
                self.differentiate_sum(operator, lhs, rhs, order, provenance)
            }
            dae::BinaryOperator::Multiply | dae::BinaryOperator::ElementwiseMultiply => {
                self.differentiate_product(operator, lhs, rhs, order, provenance)
            }
            dae::BinaryOperator::Divide | dae::BinaryOperator::ElementwiseDivide => {
                self.differentiate_quotient(operator, lhs, rhs, order, provenance)
            }
            dae::BinaryOperator::Power => self.differentiate_power(lhs, rhs, order, provenance),
            _ => unreachable!("differentiability preflight rejects this binary operator"),
        }
    }

    fn differentiate_builtin(
        &mut self,
        builtin: dae::PureBuiltin,
        arguments: dae::ExpressionOperands<'source>,
        order: u8,
        provenance: dae::DaeProvenance,
    ) -> Result<Derivative<'target>, dae::DaeConstructionError> {
        use dae::PureBuiltin as Builtin;

        match builtin {
            // Their operands are checked structural extents, not values in the
            // continuous system, so these constructors are time invariant.
            Builtin::Zeros | Builtin::Ones | Builtin::Identity => Ok(Derivative::Zero),
            Builtin::Fill => self.differentiate_fill(arguments, order, provenance),
            Builtin::Cross | Builtin::OuterProduct => {
                self.differentiate_bilinear_builtin(builtin, arguments, order, provenance)
            }
            Builtin::Sin | Builtin::Cos | Builtin::Sqrt => {
                self.differentiate_unary_geometry(builtin, arguments, order, provenance)
            }
            Builtin::Exp | Builtin::Log => {
                self.differentiate_exponential(builtin, arguments, order, provenance)
            }
            Builtin::Atan | Builtin::Tanh => {
                self.differentiate_atan_or_tanh(builtin, arguments, order, provenance)
            }
            Builtin::Atan2 => self.differentiate_atan2_builtin(arguments, order, provenance),
            Builtin::LinearSolve => self.differentiate_linear_solve(arguments, order, provenance),
            Builtin::Smooth => self.differentiate_smooth(arguments, order, provenance),
            Builtin::Min | Builtin::Max => {
                self.differentiate_selection(builtin, arguments, provenance)
            }
            _ => unreachable!("differentiability preflight rejects this builtin"),
        }
    }

    /// `min(a, b)` and `max(a, b)` are continuous and equal one argument on
    /// each side of `a = b`, so the first derivative is that argument's. It
    /// jumps where the selection changes, so the comparison that selects it
    /// owns an event (MLS §8.5).
    fn differentiate_selection(
        &mut self,
        builtin: dae::PureBuiltin,
        arguments: dae::ExpressionOperands<'source>,
        provenance: dae::DaeProvenance,
    ) -> Result<Derivative<'target>, dae::DaeConstructionError> {
        let (lhs, rhs) = (
            arguments.get(0).expect("checked selection operand"),
            arguments.get(1).expect("checked selection operand"),
        );
        let lhs_derivative = self.differentiate_order(lhs, 1, provenance)?;
        let rhs_derivative = self.differentiate_order(rhs, 1, provenance)?;
        if matches!(
            (&lhs_derivative, &rhs_derivative),
            (Derivative::Zero, Derivative::Zero)
        ) {
            return Ok(Derivative::Zero);
        }
        let lhs_derivative = self.materialize_derivative(lhs_derivative, lhs, provenance)?;
        let rhs_derivative = self.materialize_derivative(rhs_derivative, rhs, provenance)?;
        let lhs_value = self.differentiation_value(lhs, provenance)?;
        let rhs_value = self.differentiation_value(rhs, provenance)?;
        let selects_lhs = if builtin == dae::PureBuiltin::Min {
            dae::BinaryOperator::LessEqual
        } else {
            dae::BinaryOperator::GreaterEqual
        };
        let guard = self
            .target
            .at(provenance)
            .binary(selects_lhs, lhs_value, rhs_value)?;
        self.event_relations.push((guard, provenance.span()));
        self.target
            .at(provenance)
            .conditional([(guard, lhs_derivative)], rhs_derivative)
            .map(Derivative::Expression)
    }

    /// `d^k/dt^k smooth(p, e) = smooth(p - k, d^k e)` while `k <= p` (MLS
    /// §3.7.5): the derivative keeps the differentiability the operand still
    /// certifies. Past `p` the operand certifies nothing about its derivative,
    /// which is returned as it is: its conditionals own their events.
    fn differentiate_smooth(
        &mut self,
        arguments: dae::ExpressionOperands<'source>,
        order: u8,
        provenance: dae::DaeProvenance,
    ) -> Result<Derivative<'target>, dae::DaeConstructionError> {
        let (smoothness, value) = super::smooth_order::smooth_operands(self.source, arguments)
            .expect("differentiability preflight proved a literal smooth order");
        let certificate =
            super::smooth_order::certificate_within(self.smooth_certificate, smoothness);
        let enclosing = std::mem::replace(&mut self.smooth_certificate, certificate);
        let derivative = self.differentiate_order(value, order, provenance);
        self.smooth_certificate = enclosing;
        let Derivative::Expression(derivative) = derivative? else {
            return Ok(Derivative::Zero);
        };
        if order > smoothness {
            return Ok(Derivative::Expression(derivative));
        }
        let remaining = super::smooth_order::remaining_order(smoothness, order);
        let remaining = self
            .target
            .at(provenance)
            .literal(dae::DaeLiteral::Integer(i64::from(remaining)))?;
        self.target
            .at(provenance)
            .builtin(dae::PureBuiltin::Smooth, vec![remaining, derivative])
            .map(Derivative::Expression)
    }

    fn differentiate_atan2_builtin(
        &mut self,
        arguments: dae::ExpressionOperands<'source>,
        order: u8,
        provenance: dae::DaeProvenance,
    ) -> Result<Derivative<'target>, dae::DaeConstructionError> {
        assert!((1..=2).contains(&order));
        let mut arguments = arguments.iter();
        let y = arguments.next().expect("checked atan2 y argument");
        let x = arguments.next().expect("checked atan2 x argument");
        let y_derivative = self.differentiate_order(y, 1, provenance)?;
        let x_derivative = self.differentiate_order(x, 1, provenance)?;
        if matches!(y_derivative, Derivative::Zero) && matches!(x_derivative, Derivative::Zero) {
            return Ok(Derivative::Zero);
        }
        let y_value = self.differentiation_value(y, provenance)?;
        let x_value = self.differentiation_value(x, provenance)?;
        let x_dy = self.multiply(y_derivative, Derivative::Expression(x_value), provenance)?;
        let y_dx = self.multiply(x_derivative, Derivative::Expression(y_value), provenance)?;
        let numerator = self.combine_sum(dae::BinaryOperator::Subtract, x_dy, y_dx, provenance)?;
        let Derivative::Expression(numerator) = numerator else {
            return Ok(Derivative::Zero);
        };
        let x_squared =
            self.target
                .at(provenance)
                .binary(dae::BinaryOperator::Multiply, x_value, x_value)?;
        let y_squared =
            self.target
                .at(provenance)
                .binary(dae::BinaryOperator::Multiply, y_value, y_value)?;
        let denominator =
            self.target
                .at(provenance)
                .binary(dae::BinaryOperator::Add, x_squared, y_squared)?;
        let first = self.target.at(provenance).binary(
            dae::BinaryOperator::Divide,
            numerator,
            denominator,
        )?;
        if order == 1 {
            return Ok(Derivative::Expression(first));
        }

        // With D=x*x+y*y and N=x*y'-y*x', theta''=(N'-theta'*D')/D.
        // The mixed terms in N' cancel exactly. Retain D and the original
        // source constraint; no denominator cancellation changes the domain.
        let y_second = self.differentiate_order(y, 2, provenance)?;
        let x_second = self.differentiate_order(x, 2, provenance)?;
        let x_ddy = self.multiply(y_second, Derivative::Expression(x_value), provenance)?;
        let y_ddx = self.multiply(x_second, Derivative::Expression(y_value), provenance)?;
        let numerator_second =
            self.combine_sum(dae::BinaryOperator::Subtract, x_ddy, y_ddx, provenance)?;
        let x_dx = self.multiply(x_derivative, Derivative::Expression(x_value), provenance)?;
        let y_dy = self.multiply(y_derivative, Derivative::Expression(y_value), provenance)?;
        let radius_rate = self.combine_sum(dae::BinaryOperator::Add, x_dx, y_dy, provenance)?;
        let correction = self.multiply(Derivative::Expression(first), radius_rate, provenance)?;
        let correction = self.twice(correction, provenance)?;
        let numerator = self.combine_sum(
            dae::BinaryOperator::Subtract,
            numerator_second,
            correction,
            provenance,
        )?;
        let Derivative::Expression(numerator) = numerator else {
            return Ok(Derivative::Zero);
        };
        self.target
            .at(provenance)
            .binary(dae::BinaryOperator::Divide, numerator, denominator)
            .map(Derivative::Expression)
    }

    pub(super) fn materialize_derivative(
        &mut self,
        derivative: Derivative<'target>,
        source_value: dae::ExprId<'source>,
        provenance: dae::DaeProvenance,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        let value = match derivative {
            Derivative::Zero => self.materialize_shaped_zero(source_value, provenance),
            Derivative::Expression(expression) => self
                .target
                .at(provenance)
                .unary(dae::UnaryOperator::Plus, expression),
        }?;
        self.preserve_real_value_type(source_value, value, provenance)
    }

    /// Materialize an exact algebraic zero with the range-preserving shape of
    /// the value whose derivative vanished.
    fn materialize_shaped_zero(
        &mut self,
        source_value: dae::ExprId<'source>,
        provenance: dae::DaeProvenance,
    ) -> Result<dae::ExprId<'target>, dae::DaeConstructionError> {
        let source = self
            .source
            .expression(source_value)
            .expect("differentiated source expression resolves");
        super::expressions::shaped_zero(self.target, source.value_type().dimensions(), provenance)
    }

    fn multiply(
        &mut self,
        lhs: Derivative<'target>,
        rhs: Derivative<'target>,
        provenance: dae::DaeProvenance,
    ) -> Result<Derivative<'target>, dae::DaeConstructionError> {
        let (Derivative::Expression(lhs), Derivative::Expression(rhs)) = (lhs, rhs) else {
            return Ok(Derivative::Zero);
        };
        self.target
            .at(provenance)
            .binary(dae::BinaryOperator::Multiply, lhs, rhs)
            .map(Derivative::Expression)
    }

    pub(super) fn combine_sum(
        &mut self,
        operator: dae::BinaryOperator,
        lhs: Derivative<'target>,
        rhs: Derivative<'target>,
        provenance: dae::DaeProvenance,
    ) -> Result<Derivative<'target>, dae::DaeConstructionError> {
        match (lhs, rhs) {
            (Derivative::Zero, Derivative::Zero) => Ok(Derivative::Zero),
            (Derivative::Expression(expression), Derivative::Zero) => {
                Ok(Derivative::Expression(expression))
            }
            (Derivative::Zero, Derivative::Expression(expression))
                if matches!(
                    operator,
                    dae::BinaryOperator::Add | dae::BinaryOperator::ElementwiseAdd
                ) =>
            {
                Ok(Derivative::Expression(expression))
            }
            (Derivative::Zero, Derivative::Expression(expression)) => self
                .target
                .at(provenance)
                .unary(dae::UnaryOperator::Negate, expression)
                .map(Derivative::Expression),
            (Derivative::Expression(lhs), Derivative::Expression(rhs)) => {
                self.combine_nonzero_sum(operator, lhs, rhs, provenance)
            }
        }
    }

    fn combine_nonzero_sum(
        &mut self,
        operator: dae::BinaryOperator,
        lhs: dae::ExprId<'target>,
        rhs: dae::ExprId<'target>,
        provenance: dae::DaeProvenance,
    ) -> Result<Derivative<'target>, dae::DaeConstructionError> {
        if matches!(
            operator,
            dae::BinaryOperator::Subtract | dae::BinaryOperator::ElementwiseSubtract
        ) && lhs == rhs
        {
            return Ok(Derivative::Zero);
        }
        self.target
            .at(provenance)
            .binary(operator, lhs, rhs)
            .map(Derivative::Expression)
    }
}

#[derive(Clone, Copy)]
pub(super) enum Derivative<'dae> {
    Zero,
    Expression(dae::ExprId<'dae>),
}
