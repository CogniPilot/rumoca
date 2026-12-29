//! Compile-time constant reads over checked DAE expressions.
//!
//! Solve lowering needs two different constant questions, and conflating them
//! would be unsound. Probing a coefficient's *declared* value may reject a
//! model but must never choose what a program computes; only a value a
//! simulation cannot override may select a branch. [`ConstantReach`] keeps the
//! two apart, and every fold mirrors the operator the surrounding lowering
//! emits so a probe and the run it describes cannot disagree.

#[cfg(test)]
mod tests;

use super::*;

impl<'dae> ScalarSelector<'dae> {
    /// The exact Boolean guard fixed by immutable declarations and this
    /// lexical domain point. Runtime inputs and tunable parameter defaults
    /// never select an arm during lowering.
    pub(in crate::lower) fn translation_guard(
        &self,
        condition: dae::ExprId<'dae>,
    ) -> Result<Option<bool>, LowerError> {
        Ok(self
            .translation_scalar(condition)?
            .map(|value| value != 0.0))
    }

    pub(super) fn translation_scalar(
        &self,
        expression: dae::ExprId<'dae>,
    ) -> Result<Option<f64>, LowerError> {
        if !self.translation_guard_scalar(expression, &mut Vec::new())? {
            return Ok(None);
        }
        match self.constant_real_inner(expression, 0, ConstantReach::Translation, &mut Vec::new()) {
            Ok(value) => Ok(Some(value)),
            Err(LowerError::NonComputable { .. }) => Ok(None),
            Err(error) => Err(error),
        }
    }

    /// This probe follows only scalar immutable arithmetic. Aggregate products
    /// and indexed reads require different projection rules, and must retain
    /// their ordinary checked lowering rather than borrow coefficient defaults.
    fn translation_guard_scalar(
        &self,
        expression: dae::ExprId<'dae>,
        active: &mut Vec<dae::ExprId<'dae>>,
    ) -> Result<bool, LowerError> {
        let node = self.node(expression);
        let span = node.provenance().span();
        if !node.value_type().dimensions().is_empty() {
            return Ok(false);
        }
        check_constant_recursion(active, expression, span)?;
        active.push(expression);
        let eligible = match node.operation() {
            dae::ExpressionOperation::Literal(_) => true,
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::Binder(_)) => true,
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::Parameter(parameter)) => {
                match self.constant_parameter_binding(parameter, ConstantReach::Translation, span) {
                    Ok(binding) => self.translation_guard_scalar(binding, active)?,
                    Err(LowerError::NonComputable { .. }) => false,
                    Err(error) => return Err(error),
                }
            }
            dae::ExpressionOperation::Unary { operand, .. } => {
                self.translation_guard_scalar(operand, active)?
            }
            dae::ExpressionOperation::Binary { operator, lhs, rhs } => {
                !matches!(
                    operator,
                    dae::BinaryOperator::Power | dae::BinaryOperator::ElementwisePower
                ) && self.translation_guard_scalar(lhs, active)?
                    && self.translation_guard_scalar(rhs, active)?
            }
            dae::ExpressionOperation::Conditional(operands) => {
                self.translation_conditional_guard(operands, span, active)?
            }
            _ => false,
        };
        active.pop();
        if !eligible {
            return Ok(false);
        }
        // The coefficient evaluator uses f64. Decline integers it cannot
        // represent exactly, including intermediate results, instead of
        // changing an exact Integer comparison through rounding.
        if node.value_type().scalar_type() == dae::ScalarType::Integer {
            let value = self.integer(expression, 0)?;
            return Ok(value.unsigned_abs() <= (1_u64 << 53));
        }
        Ok(true)
    }

    // Eligibility follows the same lazy selection as the constant evaluator.
    // An inactive runtime operand cannot disqualify an immutable guard.
    fn translation_conditional_guard(
        &self,
        operands: dae::ExpressionOperands<'dae>,
        span: Span,
        active: &mut Vec<dae::ExprId<'dae>>,
    ) -> Result<bool, LowerError> {
        let selected = Self::select_conditional_branch(operands, span, |condition| {
            if !self.translation_guard_scalar(condition, active)? {
                return Err(LowerError::non_computable(
                    "conditional guard is not fixed scalar arithmetic at translation time",
                    self.node(condition).provenance().span(),
                ));
            }
            self.constant_real_inner(condition, 0, ConstantReach::Translation, active)
                .map(|value| value != 0.0)
        });
        match selected {
            Ok(selected) => self.translation_guard_scalar(selected, active),
            Err(LowerError::NonComputable { .. }) => Ok(false),
            Err(error) => Err(error),
        }
    }

    pub(in crate::lower) fn constant_real(
        &self,
        expression: dae::ExprId<'dae>,
        scalar: usize,
    ) -> Result<f64, LowerError> {
        self.constant_real_inner(expression, scalar, ConstantReach::Declared, &mut Vec::new())
    }

    fn constant_real_inner(
        &self,
        expression: dae::ExprId<'dae>,
        scalar: usize,
        reach: ConstantReach,
        active: &mut Vec<dae::ExprId<'dae>>,
    ) -> Result<f64, LowerError> {
        let node = self.node(expression);
        let span = node.provenance().span();
        check_constant_recursion(active, expression, span)?;
        active.push(expression);
        let result = match node.operation() {
            dae::ExpressionOperation::Literal(dae::DaeLiteral::Real(value)) => Ok(*value),
            // A Real-valued constant converts an Integer literal the way MLS 3.7
            // section 10.6 converts Integer to Real: to the nearest binary64, exact
            // or not. Integer-typed storage keeps the exactness proof instead.
            dae::ExpressionOperation::Literal(
                dae::DaeLiteral::Integer(value) | dae::DaeLiteral::Enumeration(value),
            ) => Ok(*value as f64),
            dae::ExpressionOperation::Literal(dae::DaeLiteral::Boolean(value)) => {
                Ok(f64::from(u8::from(*value)))
            }
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::Parameter(parameter)) => {
                let binding = self.constant_parameter_binding(parameter, reach, span)?;
                self.constant_real_inner(binding, scalar, reach, active)
            }
            dae::ExpressionOperation::Unary { operator, operand } => {
                let value = self.constant_real_inner(operand, scalar, reach, active)?;
                match operator {
                    dae::UnaryOperator::Plus => Ok(value),
                    dae::UnaryOperator::Negate => Ok(-value),
                    dae::UnaryOperator::Not => Ok(f64::from(u8::from(value == 0.0))),
                }
            }
            dae::ExpressionOperation::Binary { operator, lhs, rhs } => {
                self.check_scalar_binary_projection(operator, lhs, rhs, span)?;
                let lhs_scalar = scalar_operand(self.view, lhs, scalar);
                let rhs_scalar = scalar_operand(self.view, rhs, scalar);
                let lhs_value = self.constant_real_inner(lhs, lhs_scalar, reach, active)?;
                if matches!(
                    operator,
                    dae::BinaryOperator::Power | dae::BinaryOperator::ElementwisePower
                ) && self.node(rhs).value_type().scalar_type() == dae::ScalarType::Integer
                {
                    let exponent = self.integer(rhs, rhs_scalar)?;
                    finite_constant(
                        rumoca_core::modelica_integer_power(lhs_value, exponent),
                        span,
                    )
                } else {
                    let rhs_value = self.constant_real_inner(rhs, rhs_scalar, reach, active)?;
                    constant_binary(operator, lhs_value, rhs_value, span)
                }
            }
            dae::ExpressionOperation::Builtin { builtin, arguments } => {
                self.constant_builtin(builtin, arguments, scalar, reach, span, active)
            }
            dae::ExpressionOperation::Conditional(operands) => {
                let selected =
                    self.constant_conditional_branch(operands, scalar, reach, span, active)?;
                self.constant_real_inner(selected, scalar, reach, active)
            }
            // Aggregates select the one scalar this read names, through the
            // same projections the runtime program uses (a per-segment line
            // inductance `lm[k]` of a comprehension binding, for one).
            dae::ExpressionOperation::Index { base, subscripts } => {
                let selected = self.probed_indexed_base_scalar(
                    base,
                    subscripts,
                    node.value_type().dimensions(),
                    scalar,
                )?;
                self.constant_real_inner(base, selected, reach, active)
            }
            dae::ExpressionOperation::Array(_) => {
                let (element, selected) = self.select_array_element(expression, scalar)?;
                self.constant_real_inner(element, selected, reach, active)
            }
            dae::ExpressionOperation::Comprehension { domain, body } => {
                let (nested, body_scalar) = self.comprehension_point(domain, body, scalar)?;
                nested.constant_real_inner(body, body_scalar, reach, active)
            }
            dae::ExpressionOperation::Coordinate(dae::CoordinateView::Binder(_)) => {
                self.integer(expression, scalar).map(|value| value as f64)
            }
            _ => Err(LowerError::non_computable(
                "affine derivative coefficient is not compile-time numeric",
                span,
            )),
        };
        active.pop();
        result.and_then(|value| finite_constant(value, span))
    }

    /// The declaration binding a compile-time constant read may follow.
    ///
    /// A translation-time read refuses a tunable parameter outright: its
    /// declared value is only a default, so folding it would bake a value a
    /// simulation is allowed to replace into the program's semantics.
    fn constant_parameter_binding(
        &self,
        parameter: dae::ParameterId<'dae>,
        reach: ConstantReach,
        span: Span,
    ) -> Result<dae::ExprId<'dae>, LowerError> {
        let variable = self
            .view
            .variable(parameter.into())
            .expect("checked parameter coordinate resolves");
        if reach == ConstantReach::Translation && variable.is_tunable() {
            return Err(LowerError::non_computable(
                "a tunable parameter cannot select a translation-time branch",
                span,
            ));
        }
        variable.binding().ok_or_else(|| {
            LowerError::non_computable(
                "affine derivative coefficient parameter has no static binding",
                span,
            )
        })
    }

    /// Fold the pure builtins whose scalar value is a function of their scalar
    /// arguments alone. Every arm mirrors the operator this same file emits for
    /// the runtime program, so the probe and the run agree by construction.
    fn constant_builtin(
        &self,
        builtin: dae::PureBuiltin,
        arguments: dae::ExpressionOperands<'dae>,
        scalar: usize,
        reach: ConstantReach,
        span: Span,
        active: &mut Vec<dae::ExprId<'dae>>,
    ) -> Result<f64, LowerError> {
        let argument = |index: usize| {
            arguments
                .get(index)
                .ok_or_else(|| LowerError::contract("checked builtin argument is missing", span))
        };
        match builtin {
            dae::PureBuiltin::Abs
            | dae::PureBuiltin::Sign
            | dae::PureBuiltin::Sqrt
            | dae::PureBuiltin::Floor
            | dae::PureBuiltin::Ceil
            | dae::PureBuiltin::Integer
            | dae::PureBuiltin::Sin
            | dae::PureBuiltin::Cos
            | dae::PureBuiltin::Tan
            | dae::PureBuiltin::Asin
            | dae::PureBuiltin::Acos
            | dae::PureBuiltin::Atan
            | dae::PureBuiltin::Sinh
            | dae::PureBuiltin::Cosh
            | dae::PureBuiltin::Tanh
            | dae::PureBuiltin::Exp
            | dae::PureBuiltin::Log
            | dae::PureBuiltin::Log10 => {
                let value = self.constant_real_inner(argument(0)?, scalar, reach, active)?;
                Ok(constant_unary_builtin(unary_builtin(builtin), value))
            }
            // `smooth` and `noEvent` are value-transparent: only event handling
            // differs. `homotopy` is not — its run-time value interpolates
            // toward the actual expression — so it stays unfolded.
            dae::PureBuiltin::Smooth => {
                self.constant_real_inner(argument(1)?, scalar, reach, active)
            }
            dae::PureBuiltin::NoEvent => {
                self.constant_real_inner(argument(0)?, scalar, reach, active)
            }
            dae::PureBuiltin::Vector => {
                self.constant_real_inner(argument(0)?, scalar, reach, active)
            }
            dae::PureBuiltin::Transpose => {
                let operand = argument(0)?;
                self.constant_real_inner(
                    operand,
                    self.transpose_scalar(operand, scalar),
                    reach,
                    active,
                )
            }
            dae::PureBuiltin::Diagonal
            | dae::PureBuiltin::OuterProduct
            | dae::PureBuiltin::Skew => {
                self.constant_matrix_builtin(builtin, arguments, scalar, reach, span, active)
            }
            dae::PureBuiltin::Atan2 => {
                let lhs = self.constant_real_inner(argument(0)?, scalar, reach, active)?;
                let rhs = self.constant_real_inner(argument(1)?, scalar, reach, active)?;
                Ok(rumoca_core::real_math::atan2(lhs, rhs))
            }
            dae::PureBuiltin::Min | dae::PureBuiltin::Max if arguments.len() == 2 => {
                let lhs = argument(0)?;
                let rhs = argument(1)?;
                let lhs = self.constant_real_inner(
                    lhs,
                    scalar_operand(self.view, lhs, scalar),
                    reach,
                    active,
                )?;
                let rhs = self.constant_real_inner(
                    rhs,
                    scalar_operand(self.view, rhs, scalar),
                    reach,
                    active,
                )?;
                Ok(if builtin == dae::PureBuiltin::Min {
                    lhs.min(rhs)
                } else {
                    lhs.max(rhs)
                })
            }
            dae::PureBuiltin::Identity => {
                let extent = usize::try_from(self.integer(argument(0)?, 0)?).map_err(|_| {
                    LowerError::contract("checked identity extent is non-negative", span)
                })?;
                if extent == 0 {
                    return Err(LowerError::contract(
                        "a zero-size identity has no scalar projection",
                        span,
                    ));
                }
                Ok(f64::from(u8::from(scalar / extent == scalar % extent)))
            }
            _ => Err(LowerError::non_computable(
                "affine derivative coefficient is not compile-time numeric",
                span,
            )),
        }
    }

    fn constant_matrix_builtin(
        &self,
        builtin: dae::PureBuiltin,
        arguments: dae::ExpressionOperands<'dae>,
        scalar: usize,
        reach: ConstantReach,
        span: Span,
        active: &mut Vec<dae::ExprId<'dae>>,
    ) -> Result<f64, LowerError> {
        let argument = |index| {
            arguments
                .get(index)
                .ok_or_else(|| LowerError::contract("checked builtin argument is missing", span))
        };
        match builtin {
            dae::PureBuiltin::Diagonal => {
                let operand = argument(0)?;
                let extent = scalar_count(self.view, operand);
                let row = scalar / extent;
                if row == scalar % extent {
                    self.constant_real_inner(operand, row, reach, active)
                } else {
                    Ok(0.0)
                }
            }
            dae::PureBuiltin::OuterProduct => {
                let lhs = argument(0)?;
                let rhs = argument(1)?;
                let columns = scalar_count(self.view, rhs);
                let lhs = self.constant_real_inner(lhs, scalar / columns, reach, active)?;
                let rhs = self.constant_real_inner(rhs, scalar % columns, reach, active)?;
                Ok(lhs * rhs)
            }
            dae::PureBuiltin::Skew => {
                let (operand_scalar, negate) = match scalar {
                    0 | 4 | 8 => return Ok(0.0),
                    1 => (2, true),
                    2 => (1, false),
                    3 => (2, false),
                    5 => (0, true),
                    6 => (1, true),
                    7 => (0, false),
                    _ => unreachable!("checked skew scalar belongs to its 3x3 result"),
                };
                let value =
                    self.constant_real_inner(argument(0)?, operand_scalar, reach, active)?;
                Ok(if negate { -value } else { value })
            }
            _ => unreachable!("only compact matrix builtins use this constant evaluator"),
        }
    }

    /// Select the branch of a checked conditional whose condition this reach
    /// proves constant. Operands are `[condition, value]` pairs followed by the
    /// single `else` fallback, so a checked conditional holds an odd count of
    /// at least three.
    fn constant_conditional_branch(
        &self,
        operands: dae::ExpressionOperands<'dae>,
        scalar: usize,
        reach: ConstantReach,
        span: Span,
        active: &mut Vec<dae::ExprId<'dae>>,
    ) -> Result<dae::ExprId<'dae>, LowerError> {
        Self::select_conditional_branch(operands, span, |condition| {
            let condition_scalar = scalar_operand(self.view, condition, scalar);
            self.constant_real_inner(condition, condition_scalar, reach, active)
                .map(|value| value != 0.0)
        })
    }

    fn select_conditional_branch(
        operands: dae::ExpressionOperands<'dae>,
        span: Span,
        mut condition_truth: impl FnMut(dae::ExprId<'dae>) -> Result<bool, LowerError>,
    ) -> Result<dae::ExprId<'dae>, LowerError> {
        let operands = operands.conditional().ok_or_else(|| {
            LowerError::contract(
                "conditional operands are not condition/value pairs plus a fallback",
                span,
            )
        })?;
        for (condition, value) in operands.branches() {
            if condition_truth(condition)? {
                return Ok(value);
            }
        }
        Ok(operands.fallback())
    }

    /// Resolve the conditional selections the model fixes at translation time.
    ///
    /// Accepted conditions are literals, translation-time parameters (`final`
    /// or `annotation(Evaluate=true)`, which no simulation override can
    /// change), and the arithmetic, comparison, and logical operators over
    /// them. A run-time condition is left standing, so an expression this
    /// cannot resolve reaches its original checked rejection unchanged.
    pub(in crate::lower) fn structural_branch(
        &self,
        expression: dae::ExprId<'dae>,
        scalar: usize,
    ) -> Result<dae::ExprId<'dae>, LowerError> {
        let mut selected = expression;
        for _ in 0..STRUCTURAL_BRANCH_DEPTH_LIMIT {
            let node = self.node(selected);
            let dae::ExpressionOperation::Conditional(operands) = node.operation() else {
                return Ok(selected);
            };
            match self.constant_conditional_branch(
                operands,
                scalar,
                ConstantReach::Translation,
                node.provenance().span(),
                &mut Vec::new(),
            ) {
                Ok(branch) => selected = branch,
                // A condition this reach cannot evaluate is an ordinary
                // run-time condition: the conditional stays, and the caller's
                // own rejection reports it. A broken contract still fails.
                Err(LowerError::NonComputable { .. }) => return Ok(selected),
                Err(error) => return Err(error),
            }
        }
        Err(LowerError::contract(
            "structural conditional nesting exceeded its checked limit",
            self.node(expression).provenance().span(),
        ))
    }
}

/// How far a compile-time constant read may look through parameters.
#[derive(Clone, Copy, PartialEq, Eq)]
enum ConstantReach {
    /// Read every parameter's declared binding, tunable or not. A result only
    /// describes the model as declared, so it may reject a program but must
    /// never select its semantics.
    Declared,
    /// Read only the parameters a simulation cannot override, so the result is
    /// the value every run observes and may select program semantics.
    Translation,
}

/// Nesting bound for translation-time branch selection. A conditional chain
/// deeper than this is a construction defect rather than a model.
const STRUCTURAL_BRANCH_DEPTH_LIMIT: usize = 64;

/// Apply the scalar unary operator this file emits for the same builtin, so a
/// folded coefficient and its runtime program never disagree.
fn constant_unary_builtin(op: solve::UnaryOp, value: f64) -> f64 {
    match op {
        solve::UnaryOp::Neg => -value,
        solve::UnaryOp::Not => f64::from(u8::from(value == 0.0)),
        solve::UnaryOp::Abs => value.abs(),
        solve::UnaryOp::Sign => rumoca_core::modelica_sign(value),
        solve::UnaryOp::Sqrt => value.sqrt(),
        solve::UnaryOp::Floor => value.floor(),
        solve::UnaryOp::Ceil => value.ceil(),
        solve::UnaryOp::Trunc => value.trunc(),
        solve::UnaryOp::Sin => rumoca_core::real_math::sin(value),
        solve::UnaryOp::Cos => rumoca_core::real_math::cos(value),
        solve::UnaryOp::Tan => rumoca_core::real_math::tan(value),
        solve::UnaryOp::Asin => rumoca_core::real_math::asin(value),
        solve::UnaryOp::Acos => rumoca_core::real_math::acos(value),
        solve::UnaryOp::Atan => rumoca_core::real_math::atan(value),
        solve::UnaryOp::Sinh => rumoca_core::real_math::sinh(value),
        solve::UnaryOp::Cosh => rumoca_core::real_math::cosh(value),
        solve::UnaryOp::Tanh => rumoca_core::real_math::tanh(value),
        solve::UnaryOp::Exp => rumoca_core::real_math::exp(value),
        solve::UnaryOp::Log => rumoca_core::real_math::log(value),
        solve::UnaryOp::Log10 => rumoca_core::real_math::log10(value),
    }
}

fn check_constant_recursion<'dae>(
    active: &[dae::ExprId<'dae>],
    expression: dae::ExprId<'dae>,
    span: Span,
) -> Result<(), LowerError> {
    if active.contains(&expression) {
        return Err(LowerError::non_computable(
            "affine derivative coefficient has a cyclic parameter definition",
            span,
        ));
    }
    if active.len() >= 256 {
        return Err(LowerError::non_computable(
            "affine derivative coefficient exceeded the checked recursion limit",
            span,
        ));
    }
    Ok(())
}

fn constant_binary(
    operator: dae::BinaryOperator,
    lhs: f64,
    rhs: f64,
    span: Span,
) -> Result<f64, LowerError> {
    let value = match operator {
        dae::BinaryOperator::Add | dae::BinaryOperator::ElementwiseAdd => lhs + rhs,
        dae::BinaryOperator::Subtract | dae::BinaryOperator::ElementwiseSubtract => lhs - rhs,
        dae::BinaryOperator::Multiply | dae::BinaryOperator::ElementwiseMultiply => lhs * rhs,
        dae::BinaryOperator::Divide | dae::BinaryOperator::ElementwiseDivide if rhs != 0.0 => {
            lhs / rhs
        }
        dae::BinaryOperator::Power | dae::BinaryOperator::ElementwisePower => {
            rumoca_core::real_math::pow(lhs, rhs)
        }
        // Relations and connectives carry Boolean truth as 0.0/1.0, exactly as
        // the emitted `Compare` and `Binary` ops do at run time.
        dae::BinaryOperator::Equal => f64::from(u8::from(lhs == rhs)),
        dae::BinaryOperator::NotEqual => f64::from(u8::from(lhs != rhs)),
        dae::BinaryOperator::Less => f64::from(u8::from(lhs < rhs)),
        dae::BinaryOperator::LessEqual => f64::from(u8::from(lhs <= rhs)),
        dae::BinaryOperator::Greater => f64::from(u8::from(lhs > rhs)),
        dae::BinaryOperator::GreaterEqual => f64::from(u8::from(lhs >= rhs)),
        dae::BinaryOperator::And => f64::from(u8::from(lhs != 0.0 && rhs != 0.0)),
        dae::BinaryOperator::Or => f64::from(u8::from(lhs != 0.0 || rhs != 0.0)),
        dae::BinaryOperator::Divide | dae::BinaryOperator::ElementwiseDivide => {
            return Err(LowerError::non_computable(
                "affine derivative coefficient divides by zero",
                span,
            ));
        }
    };
    finite_constant(value, span)
}

fn finite_constant(value: f64, span: Span) -> Result<f64, LowerError> {
    if value.is_finite() {
        Ok(value)
    } else {
        Err(LowerError::non_computable(
            "affine derivative coefficient is not finite",
            span,
        ))
    }
}
