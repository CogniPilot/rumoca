//! Checked Integer evaluation for subscripts, sizes and Integer profiles.
use super::*;

impl<'dae> Projection<'_, 'dae> {
    pub(super) fn integer(
        &mut self,
        expression: dae::ExprId<'dae>,
        scalar_index: usize,
    ) -> Result<i64, ProjectionError> {
        let raw = expression.index();
        if !self.integer_stack.insert(raw) {
            return Err(ProjectionError::DynamicSubscript {
                span: self.node(expression).provenance().span(),
            });
        }
        let result = self.integer_inner(expression, scalar_index);
        self.integer_stack.remove(&raw);
        result
    }

    pub(super) fn integer_inner(
        &mut self,
        expression: dae::ExprId<'dae>,
        scalar_index: usize,
    ) -> Result<i64, ProjectionError> {
        let node = self.node(expression);
        self.expect_scalar_index(node, scalar_index)?;
        let span = node.provenance().span();
        match node.operation() {
            dae::ExpressionOperation::Literal(
                dae::DaeLiteral::Integer(value) | dae::DaeLiteral::Enumeration(value),
            ) => Ok(*value),
            dae::ExpressionOperation::Range(range) => {
                Self::integer_range(range, scalar_index, span)
            }
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::Binder(binder)) => {
                self.binder_reads.push(binder.domain().index());
                crate::domain_point_integer(
                    binder.domain(),
                    binder.ordinal() as usize,
                    &self.domain_contexts.points,
                )
                .map_err(|_| ProjectionError::DynamicSubscript { span })
            }
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::FunctionParameter(
                parameter,
            )) => self.integer_parameter(parameter, scalar_index, span),
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::Parameter(parameter)) => {
                let variable = self
                    .view
                    .variable(parameter.into())
                    .expect("checked parameter coordinate resolves");
                let binding = variable
                    .binding()
                    .ok_or(ProjectionError::DynamicSubscript { span })?;
                self.integer(binding, scalar_index)
            }
            dae::ExpressionOperation::Unary { operator, operand } => {
                let value = self.integer(operand, scalar_index)?;
                match operator {
                    dae::UnaryOperator::Plus => Ok(value),
                    dae::UnaryOperator::Negate => value
                        .checked_neg()
                        .ok_or(ProjectionError::IntegerOverflow { span }),
                    dae::UnaryOperator::Not => Err(ProjectionError::DynamicSubscript { span }),
                }
            }
            dae::ExpressionOperation::Binary { operator, lhs, rhs } => {
                self.integer_binary_expression(operator, lhs, rhs, scalar_index, span)
            }
            dae::ExpressionOperation::Conditional(_) if node.value_type().is_scalar() => {
                self.binder_reads.push(super::ALL_DOMAINS);
                let points = &self.domain_contexts.points;
                crate::FunctionCallContext::integer_at_domain_point(self.view, expression, points)
                    .ok_or(ProjectionError::DynamicSubscript { span })
            }
            dae::ExpressionOperation::Call {
                function,
                output,
                arguments,
                ..
            } => self.integer_call(function, output, arguments, scalar_index, span),
            dae::ExpressionOperation::Comprehension { domain, body } => self
                .with_comprehension_point(
                    domain,
                    self.scalar_count(body),
                    scalar_index,
                    |this, component| this.integer(body, component),
                ),
            dae::ExpressionOperation::Array(elements) => {
                let first = elements.get(0).expect("checked array is nonempty");
                let element_count = self.scalar_count(first);
                self.integer(
                    elements
                        .get(scalar_index / element_count)
                        .expect("checked integer array projection selects an element"),
                    scalar_index % element_count,
                )
            }
            dae::ExpressionOperation::Index { base, subscripts } => {
                let base_index = self.indexed_base_scalar(
                    base,
                    subscripts,
                    node.value_type().dimensions(),
                    scalar_index,
                )?;
                self.integer(base, base_index)
            }
            dae::ExpressionOperation::FunctionValue { definition, .. } => {
                self.integer(definition.rhs(), scalar_index)
            }
            dae::ExpressionOperation::Builtin { builtin, arguments }
                if node.value_type().scalar_type() == dae::ScalarType::Integer =>
            {
                self.integer_builtin(builtin, arguments, scalar_index, span)
            }
            _ => Err(ProjectionError::DynamicSubscript { span }),
        }
    }

    fn integer_range(
        range: dae::RangeView<'dae>,
        scalar_index: usize,
        span: Span,
    ) -> Result<i64, ProjectionError> {
        let overflow = || ProjectionError::IntegerOverflow { span };
        let offset = i64::try_from(scalar_index).map_err(|_| overflow())?;
        let delta = range
            .effective_step()
            .checked_mul(offset)
            .ok_or_else(overflow)?;
        range
            .start()
            .value()
            .checked_add(delta)
            .ok_or_else(overflow)
    }

    /// MLS §3.7.1 and §3.7.2: the Integer value of `div`, `mod`, `rem`,
    /// `abs`, `sign`, and two-argument `min` and `max`, so a subscript such
    /// as `x[1 + div(q, l)]` selects one scalar at each point instead of
    /// reading every scalar of `x`. A zero divisor, an overflow, or any other
    /// builtin keeps the subscript dynamic.
    fn integer_builtin(
        &mut self,
        builtin: dae::PureBuiltin,
        arguments: dae::ExpressionOperands<'dae>,
        scalar_index: usize,
        span: Span,
    ) -> Result<i64, ProjectionError> {
        let dynamic = || ProjectionError::DynamicSubscript { span };
        let arity = match builtin {
            dae::PureBuiltin::Abs | dae::PureBuiltin::Sign => 1,
            dae::PureBuiltin::Div
            | dae::PureBuiltin::Mod
            | dae::PureBuiltin::Rem
            | dae::PureBuiltin::Min
            | dae::PureBuiltin::Max => 2,
            _ => return Err(dynamic()),
        };
        if arguments.len() != arity {
            return Err(dynamic());
        }
        let mut operands = Vec::with_capacity(arity);
        for argument in arguments.iter() {
            let scalar = if self.node(argument).value_type().is_scalar() {
                0
            } else {
                scalar_index
            };
            operands.push(self.integer(argument, scalar)?);
        }
        match (builtin, operands.as_slice()) {
            (dae::PureBuiltin::Div, &[lhs, rhs]) => {
                rumoca_core::eval_integer_div_builtin(lhs, rhs).ok_or_else(dynamic)
            }
            (dae::PureBuiltin::Mod, &[lhs, rhs]) => {
                rumoca_core::eval_integer_mod_builtin(lhs, rhs).ok_or_else(dynamic)
            }
            (dae::PureBuiltin::Rem, &[lhs, rhs]) => {
                rumoca_core::eval_integer_rem_builtin(lhs, rhs).ok_or_else(dynamic)
            }
            (dae::PureBuiltin::Abs, &[value]) => value
                .checked_abs()
                .ok_or(ProjectionError::IntegerOverflow { span }),
            (dae::PureBuiltin::Sign, &[value]) => Ok(value.signum()),
            (dae::PureBuiltin::Min, &[lhs, rhs]) => Ok(lhs.min(rhs)),
            (dae::PureBuiltin::Max, &[lhs, rhs]) => Ok(lhs.max(rhs)),
            _ => Err(dynamic()),
        }
    }

    /// MLS §10.6: `*` with two array operands is a matrix or scalar product
    /// whose result entries sum several operand products; rank-zero operands
    /// broadcast. Neither form reads both operands at the result ordinal.
    fn integer_binary_expression(
        &mut self,
        operator: dae::BinaryOperator,
        lhs: dae::ExprId<'dae>,
        rhs: dae::ExprId<'dae>,
        scalar_index: usize,
        span: Span,
    ) -> Result<i64, ProjectionError> {
        let lhs_dimensions = self.node(lhs).value_type().dimensions().to_vec();
        let rhs_dimensions = self.node(rhs).value_type().dimensions().to_vec();
        if operator == dae::BinaryOperator::Power && !lhs_dimensions.is_empty() {
            // Matrix power couples result entries; it is not element-wise.
            return Err(ProjectionError::DynamicSubscript { span });
        }
        if operator == dae::BinaryOperator::Multiply
            && !lhs_dimensions.is_empty()
            && !rhs_dimensions.is_empty()
        {
            let mut sum = 0i64;
            for (lhs_scalar, rhs_scalar) in
                multiplication_scalar_pairs(&lhs_dimensions, &rhs_dimensions, scalar_index)
            {
                let product = self
                    .integer(lhs, lhs_scalar)?
                    .checked_mul(self.integer(rhs, rhs_scalar)?)
                    .ok_or(ProjectionError::IntegerOverflow { span })?;
                sum = sum
                    .checked_add(product)
                    .ok_or(ProjectionError::IntegerOverflow { span })?;
            }
            return Ok(sum);
        }
        let operand_scalar = |dimensions: &[u32]| {
            if dimensions.is_empty() {
                0
            } else {
                scalar_index
            }
        };
        let lhs = self.integer(lhs, operand_scalar(&lhs_dimensions))?;
        let rhs = self.integer(rhs, operand_scalar(&rhs_dimensions))?;
        integer_binary(operator, lhs, rhs, span)
    }

    pub(super) fn integer_parameter(
        &mut self,
        parameter: dae::FunctionParameterId<'dae>,
        scalar_index: usize,
        span: Span,
    ) -> Result<i64, ProjectionError> {
        let Some(frame) = self.function_frames.last() else {
            return Err(ProjectionError::FunctionRecursion { span });
        };
        if frame.function() != parameter.function() {
            return Err(ProjectionError::FunctionRecursion { span });
        }
        let ordinal = parameter.ordinal();
        match frame {
            FunctionFrame::Actual { arguments, .. } => {
                let argument = arguments
                    .get(ordinal as usize)
                    .copied()
                    .ok_or(ProjectionError::FunctionRecursion { span })?;
                self.in_caller_context(|projection| projection.integer(argument, scalar_index))
            }
            FunctionFrame::Summary { function, integers } => {
                if let Some(binding) = integers
                    .iter()
                    .find(|binding| binding.parameter == ordinal && binding.scalar == scalar_index)
                {
                    return Ok(binding.value);
                }
                // An unbound conditional selector retains the ordinary dynamic
                // base/subscript union. Do not request a stronger actual-value
                // certificate from the caller or specialize Boolean/Real inputs.
                if self.activation == Activation::Conditional {
                    return Err(ProjectionError::DynamicSubscript { span });
                }
                let function = function.index();
                if let Some(capture) = self
                    .function_summary_captures
                    .last_mut()
                    .filter(|capture| capture.function == function)
                    && !capture.needed_integers.contains(&(ordinal, scalar_index))
                {
                    capture.cacheable = false;
                    capture.needed_integers.push((ordinal, scalar_index));
                }
                Err(ProjectionError::DynamicSubscript { span })
            }
        }
    }

    pub(super) fn integer_call(
        &mut self,
        function: dae::FunctionId<'dae>,
        output: u32,
        arguments: dae::ExpressionOperands<'dae>,
        scalar_index: usize,
        span: Span,
    ) -> Result<i64, ProjectionError> {
        if self.function_frames.len() >= 256 {
            return Err(ProjectionError::FunctionRecursion { span });
        }
        let arguments = arguments.iter().collect::<Vec<_>>();
        let result = self.function_result(function, output, span)?;
        self.push_frame(FunctionFrame::Actual {
            function,
            arguments,
        });
        let value = self.integer(result, scalar_index);
        self.pop_frame();
        value
    }
}

fn integer_binary(
    operator: dae::BinaryOperator,
    lhs: i64,
    rhs: i64,
    span: Span,
) -> Result<i64, ProjectionError> {
    let overflow = || ProjectionError::IntegerOverflow { span };
    match operator {
        dae::BinaryOperator::Add | dae::BinaryOperator::ElementwiseAdd => {
            lhs.checked_add(rhs).ok_or_else(overflow)
        }
        dae::BinaryOperator::Subtract | dae::BinaryOperator::ElementwiseSubtract => {
            lhs.checked_sub(rhs).ok_or_else(overflow)
        }
        dae::BinaryOperator::Multiply | dae::BinaryOperator::ElementwiseMultiply => {
            lhs.checked_mul(rhs).ok_or_else(overflow)
        }
        dae::BinaryOperator::Divide | dae::BinaryOperator::ElementwiseDivide if rhs != 0 => {
            lhs.checked_div(rhs).ok_or_else(overflow)
        }
        dae::BinaryOperator::Power | dae::BinaryOperator::ElementwisePower if rhs >= 0 => lhs
            .checked_pow(u32::try_from(rhs).map_err(|_| overflow())?)
            .ok_or_else(overflow),
        _ => Err(ProjectionError::DynamicSubscript { span }),
    }
}
