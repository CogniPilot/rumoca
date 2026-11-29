//! Tensor-native expression lowering.

use super::*;
use crate::lower::{LiteralPower, literal_power_plan};

enum BinaryTensorBuiltin {
    Cross,
    LinearSolve,
}

impl<'program, 'dae> ExpressionLowerer<'_, 'program, 'dae> {
    /// `base` raised to a literal Integer exponent as the shared plan of the
    /// canonical integer-power rule.
    fn repeated_product(
        &mut self,
        base: solve::ProgramRegister<'program>,
        plan: LiteralPower,
        at: rumoca_core::Span,
    ) -> Result<solve::ProgramRegister<'program>, solve::SolveProgramConstructionError> {
        let one = self
            .builder
            .constant(solve::SolveValue::real(self.builder.arithmetic(), 1.0), at)?;
        if plan.magnitude == 0 {
            return Ok(one);
        }
        let base = if plan.reciprocal {
            self.builder
                .binary(solve::SolveBinaryOperator::Divide, one, base, at)?
        } else {
            base
        };
        let mut values = vec![base];
        let mut latest = base;
        for (first, second) in plan.steps() {
            latest = self.builder.binary(
                solve::SolveBinaryOperator::Multiply,
                values[first],
                values[second],
                at,
            )?;
            values.push(latest);
        }
        Ok(latest)
    }

    // SPEC_0021: Exception - exhaustive binary-operator lowering dispatch.
    #[allow(clippy::too_many_lines)]
    pub(super) fn binary(
        &mut self,
        value_type: dae::ValueTypeId<'dae>,
        operator: dae::BinaryOperator,
        lhs: dae::ExprId<'dae>,
        rhs: dae::ExprId<'dae>,
        at: rumoca_core::Span,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        if operator == dae::BinaryOperator::Power
            && self
                .view
                .expression(lhs)
                .is_some_and(|node| !node.value_type().is_scalar())
        {
            return Err(solve::SolveProgramConstructionError::InvalidTensorAlgebra {
                provenance: at,
            });
        }
        if let Some(value) = self.proven_zero_product(value_type, operator, lhs, rhs, at)? {
            return Ok(value);
        }
        let lhs_lowered = self.expression(lhs)?;
        let rhs_lowered = self.expression(rhs)?;
        // MLS 3.7 §10.6: an element-wise result over a zero-size operand is
        // itself zero-size, which holds no leaf; the operands are still lowered
        // above, so any call they contain keeps its evaluation.
        if self.is_zero_size(value_type)? {
            return Ok(LoweredValue::empty(value_type));
        }
        let lhs_value = lhs_lowered.only_register(at)?;
        let rhs_value = rhs_lowered.only_register(at)?;
        self.binary_operands(value_type, operator, (lhs, rhs), (lhs_value, rhs_value), at)
    }

    /// Source literal-power planning is shared by whole and selected values.
    pub(super) fn binary_operands(
        &mut self,
        value_type: dae::ValueTypeId<'dae>,
        operator: dae::BinaryOperator,
        source: (dae::ExprId<'dae>, dae::ExprId<'dae>),
        values: (
            solve::ProgramRegister<'program>,
            solve::ProgramRegister<'program>,
        ),
        at: rumoca_core::Span,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        let (lhs_value, rhs_value) = values;
        // A typed body takes the plan for a scalar source base only. An
        // aggregate source base, whole or through its selected lanes, keeps
        // the compact element map (`integer_exponent_power`), whose result is
        // the same value.
        let scalar_source = self
            .view
            .expression(source.0)
            .is_some_and(|base| base.value_type().is_scalar());
        if scalar_source
            && let Some(plan) = literal_power_plan(self.view, operator, source.0, source.1)
        {
            let register = self.repeated_product(lhs_value, plan, at)?;
            return Ok(LoweredValue::scalar(value_type, register));
        }
        self.binary_registers(value_type, operator, lhs_value, rhs_value, at)
    }

    /// One arithmetic/type rule for whole tensors and source-selected lanes.
    /// Selection changes geometry before operand demand, never these rules.
    // SPEC_0021: Exception - exhaustive binary-operator lowering dispatch.
    #[allow(clippy::too_many_lines)]
    pub(super) fn binary_registers(
        &mut self,
        value_type: dae::ValueTypeId<'dae>,
        operator: dae::BinaryOperator,
        mut lhs_value: solve::ProgramRegister<'program>,
        mut rhs_value: solve::ProgramRegister<'program>,
        at: rumoca_core::Span,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        let lhs_type = self.builder.value_type_of(lhs_value, at)?.clone();
        let rhs_type = self.builder.value_type_of(rhs_value, at)?.clone();
        let division = matches!(
            operator,
            dae::BinaryOperator::Divide | dae::BinaryOperator::ElementwiseDivide
        );
        let power = matches!(
            operator,
            dae::BinaryOperator::Power | dae::BinaryOperator::ElementwisePower
        );
        let real_result = self
            .view
            .value_type(value_type)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?
            .scalar_type()
            == dae::ScalarType::Real;
        // Operand conversion follows the registers the operands lowered to,
        // which may already be Real where the DAE type is Integer (a literal
        // array in a Real context). Division and power are computed in Real
        // (MLS 3.7 §10.6.5, §10.6.7), and an Integer operand meeting a Real one
        // is converted.
        let lhs_integer = self.integer_register(lhs_value, at)?;
        let rhs_integer = self.integer_register(rhs_value, at)?;
        if power && real_result && rhs_integer {
            if lhs_integer {
                lhs_value = self.builder.convert(
                    solve::SolveConversionOperator::IntegerToReal,
                    lhs_value,
                    at,
                )?;
            }
            let register = self.integer_exponent_power(lhs_value, rhs_value, at)?;
            return Ok(LoweredValue::scalar(value_type, register));
        }
        let in_real = division
            || power
            || real_result
            || lhs_integer != rhs_integer
            || matches!(lhs_type.element_type(), solve::SolveScalarType::Real { .. })
            || matches!(rhs_type.element_type(), solve::SolveScalarType::Real { .. });
        let comparison = matches!(
            operator,
            dae::BinaryOperator::Equal
                | dae::BinaryOperator::NotEqual
                | dae::BinaryOperator::Less
                | dae::BinaryOperator::LessEqual
                | dae::BinaryOperator::Greater
                | dae::BinaryOperator::GreaterEqual
        );
        let numeric = lhs_type.element_type() != solve::SolveScalarType::Boolean
            && rhs_type.element_type() != solve::SolveScalarType::Boolean;
        if numeric && (in_real || comparison && lhs_integer != rhs_integer) {
            if lhs_integer {
                lhs_value = self.builder.convert(
                    solve::SolveConversionOperator::IntegerToReal,
                    lhs_value,
                    at,
                )?;
            }
            if rhs_integer {
                rhs_value = self.builder.convert(
                    solve::SolveConversionOperator::IntegerToReal,
                    rhs_value,
                    at,
                )?;
            }
        }
        let register = match operator {
            dae::BinaryOperator::Multiply | dae::BinaryOperator::ElementwiseMultiply
                if lhs_type.dimensions().is_empty() && !rhs_type.dimensions().is_empty() =>
            {
                self.builder.scale(rhs_value, lhs_value, at)
            }
            dae::BinaryOperator::Multiply | dae::BinaryOperator::ElementwiseMultiply
                if !lhs_type.dimensions().is_empty() && rhs_type.dimensions().is_empty() =>
            {
                self.builder.scale(lhs_value, rhs_value, at)
            }
            dae::BinaryOperator::ElementwiseAdd
            | dae::BinaryOperator::ElementwiseSubtract
            | dae::BinaryOperator::ElementwiseDivide
            | dae::BinaryOperator::ElementwisePower
                if !lhs_type.dimensions().is_empty() && rhs_type.dimensions().is_empty() =>
            {
                self.builder.broadcast_binary(
                    binary_operator(operator)?,
                    lhs_value,
                    rhs_value,
                    false,
                    at,
                )
            }
            dae::BinaryOperator::ElementwiseAdd
            | dae::BinaryOperator::ElementwiseSubtract
            | dae::BinaryOperator::ElementwiseDivide
            | dae::BinaryOperator::ElementwisePower
                if lhs_type.dimensions().is_empty() && !rhs_type.dimensions().is_empty() =>
            {
                self.builder.broadcast_binary(
                    binary_operator(operator)?,
                    rhs_value,
                    lhs_value,
                    true,
                    at,
                )
            }
            dae::BinaryOperator::Multiply
                if !lhs_type.dimensions().is_empty() && !rhs_type.dimensions().is_empty() =>
            {
                self.builder.matrix_multiply(lhs_value, rhs_value, at)
            }
            dae::BinaryOperator::Divide | dae::BinaryOperator::ElementwiseDivide
                if !lhs_type.dimensions().is_empty() && rhs_type.dimensions().is_empty() =>
            {
                self.builder.broadcast_binary(
                    solve::SolveBinaryOperator::Divide,
                    lhs_value,
                    rhs_value,
                    false,
                    at,
                )
            }
            dae::BinaryOperator::Equal
            | dae::BinaryOperator::NotEqual
            | dae::BinaryOperator::Less
            | dae::BinaryOperator::LessEqual
            | dae::BinaryOperator::Greater
            | dae::BinaryOperator::GreaterEqual => {
                self.builder
                    .compare(compare_operator(operator), lhs_value, rhs_value, at)
            }
            _ => self
                .builder
                .binary(binary_operator(operator)?, lhs_value, rhs_value, at),
        }?;
        // An Integer result computed in Real (`{2, 3} .^ 2`) is the exact
        // integer the Real value rounds to.
        let integer_result = self
            .view
            .value_type(value_type)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?
            .scalar_type()
            == dae::ScalarType::Integer;
        let register = if integer_result && !self.integer_register(register, at)? {
            self.round_to_integer(register, at)?
        } else {
            register
        };
        Ok(LoweredValue::scalar(value_type, register))
    }

    fn vector_conversion(
        &mut self,
        value_type: dae::ValueTypeId<'dae>,
        argument: dae::ExprId<'dae>,
        at: rumoca_core::Span,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        let node = self
            .view
            .expression(argument)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
        let dimensions = node.value_type().dimensions();
        let value = self.expression(argument)?.only_register(at)?;
        if dimensions.is_empty() {
            let result = self.builder.construct_aggregate(&[value], vec![1], at)?;
            return Ok(LoweredValue::scalar(value_type, result));
        }
        if dimensions.len() == 1 {
            return Ok(LoweredValue::scalar(value_type, value));
        }
        let axis = dimensions
            .iter()
            .position(|&extent| extent != 1)
            .unwrap_or(0);
        let one = solve::SolveValue::integer(self.builder.arithmetic(), 1).map_err(|_| {
            solve::SolveProgramConstructionError::ProfileMismatch { provenance: at }
        })?;
        let one = self.builder.constant(one, at)?;
        let axes = dimensions
            .iter()
            .enumerate()
            .map(|(index, &extent)| {
                if index == axis {
                    solve::ProgramTensorViewAxis::Span { origin: 0, extent }
                } else {
                    solve::ProgramTensorViewAxis::Index(one)
                }
            })
            .collect::<Vec<_>>();
        let result = self.builder.project_view(value, &axes, at)?;
        Ok(LoweredValue::scalar(value_type, result))
    }

    // SPEC_0021: Exception - exhaustive pure-builtin lowering dispatch.
    #[allow(clippy::excessive_nesting, clippy::too_many_lines)]
    pub(super) fn builtin(
        &mut self,
        value_type: dae::ValueTypeId<'dae>,
        builtin: dae::PureBuiltin,
        arguments: dae::ExpressionOperands<'dae>,
        at: rumoca_core::Span,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        if let Some(actual) = self.eager.homotopy.actual(builtin, arguments) {
            let value = self.expression(actual)?;
            return self.coerce_value(value, value_type, at);
        }
        // Function bodies have no event generation (MLS 3.7 §3.7.2), so
        // `smooth` and `noEvent` are value-transparent here just as they are
        // in scalar lowering. Preserve the compact operand instead of
        // scalarizing its tensor payload.
        if matches!(
            builtin,
            dae::PureBuiltin::Smooth | dae::PureBuiltin::NoEvent
        ) {
            let index = usize::from(builtin == dae::PureBuiltin::Smooth);
            let value = arguments.get(index).ok_or(
                solve::SolveProgramConstructionError::InvalidCallInterface { provenance: at },
            )?;
            return self.expression(value);
        }
        if builtin == dae::PureBuiltin::Vector {
            let argument = arguments.get(0).ok_or(
                solve::SolveProgramConstructionError::InvalidCallInterface { provenance: at },
            )?;
            return self.vector_conversion(value_type, argument, at);
        }
        if builtin == dae::PureBuiltin::Size {
            let aggregate = arguments.get(0).ok_or(
                solve::SolveProgramConstructionError::InvalidCallInterface { provenance: at },
            )?;
            let dimension = arguments.get(1).ok_or(
                solve::SolveProgramConstructionError::InvalidCallInterface { provenance: at },
            )?;
            let aggregate_type = self
                .view
                .expression(aggregate)
                .ok_or(solve::SolveProgramConstructionError::WireMismatch)?
                .value_type();
            let dimension = self
                .view
                .expression(dimension)
                .and_then(|node| match node.operation() {
                    dae::ExpressionOperation::Literal(dae::DaeLiteral::Integer(value)) => {
                        usize::try_from(*value).ok()?.checked_sub(1)
                    }
                    _ => None,
                })
                .ok_or(solve::SolveProgramConstructionError::InvalidCallInterface {
                    provenance: at,
                })?;
            let extent = aggregate_type.dimensions().get(dimension).copied().ok_or(
                solve::SolveProgramConstructionError::InvalidCallInterface { provenance: at },
            )?;
            let value = solve::SolveValue::integer(self.builder.arithmetic(), i64::from(extent))
                .map_err(
                    |_| solve::SolveProgramConstructionError::InvalidCallInterface {
                        provenance: at,
                    },
                )?;
            let register = self.builder.constant(value, at)?;
            return Ok(LoweredValue::scalar(value_type, register));
        }
        // MLS 3.7 §10.4: a zero-size array holds no scalar, so it holds no leaf,
        // whichever generator builds it.
        if matches!(
            builtin,
            dae::PureBuiltin::Zeros | dae::PureBuiltin::Ones | dae::PureBuiltin::Fill
        ) && self.is_zero_size(value_type)?
        {
            return Ok(LoweredValue::empty(value_type));
        }
        if matches!(builtin, dae::PureBuiltin::Zeros | dae::PureBuiltin::Ones) {
            let generated = self
                .view
                .value_type(value_type)
                .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
            let element = i64::from(builtin == dae::PureBuiltin::Ones);
            // The element has the scalar type of the generated array.
            let value = match generated.scalar_type() {
                dae::ScalarType::Real => {
                    solve::SolveValue::real(self.builder.arithmetic(), element as f64)
                }
                _ => solve::SolveValue::integer(self.builder.arithmetic(), element).map_err(
                    |_| solve::SolveProgramConstructionError::ProfileMismatch { provenance: at },
                )?,
            };
            let dimensions = generated.dimensions().to_vec();
            let value = self.builder.constant(value, at)?;
            let register = self.builder.fill(value, dimensions, at)?;
            return Ok(LoweredValue::scalar(value_type, register));
        }
        if builtin == dae::PureBuiltin::Fill {
            let value = arguments.get(0).ok_or(
                solve::SolveProgramConstructionError::InvalidCallInterface { provenance: at },
            )?;
            let value = self.expression(value)?.only_register(at)?;
            let dimensions = self
                .view
                .value_type(value_type)
                .ok_or(solve::SolveProgramConstructionError::WireMismatch)?
                .dimensions()
                .to_vec();
            let register = self.builder.fill(value, dimensions, at)?;
            return Ok(LoweredValue::scalar(value_type, register));
        }
        if matches!(
            builtin,
            dae::PureBuiltin::PromotedCat1 | dae::PureBuiltin::PromotedCat2
        ) {
            let target_scalar = self
                .view
                .value_type(value_type)
                .ok_or(solve::SolveProgramConstructionError::WireMismatch)?
                .scalar_type();
            let mut operands = Vec::with_capacity(arguments.len());
            for argument in arguments.iter() {
                let value = self.expression(argument)?;
                let source_scalar = self
                    .view
                    .value_type(value.value_type)
                    .ok_or(solve::SolveProgramConstructionError::WireMismatch)?
                    .scalar_type();
                let mut register = value.only_register(at)?;
                if target_scalar == dae::ScalarType::Real
                    && matches!(
                        source_scalar,
                        dae::ScalarType::Integer | dae::ScalarType::Enumeration
                    )
                {
                    register = self.builder.convert(
                        solve::SolveConversionOperator::IntegerToReal,
                        register,
                        at,
                    )?;
                }
                operands.push(register);
            }
            let axis = u32::from(builtin == dae::PureBuiltin::PromotedCat2);
            let register = self.builder.concatenate(axis, &operands, at)?;
            return Ok(LoweredValue::scalar(value_type, register));
        }
        if builtin == dae::PureBuiltin::Identity {
            let dimensions = self
                .view
                .value_type(value_type)
                .ok_or(solve::SolveProgramConstructionError::WireMismatch)?
                .dimensions();
            let [rows, columns] = dimensions else {
                return Err(solve::SolveProgramConstructionError::InvalidTensorAlgebra {
                    provenance: at,
                });
            };
            if rows != columns {
                return Err(solve::SolveProgramConstructionError::InvalidTensorAlgebra {
                    provenance: at,
                });
            }
            let element_type =
                lower_primitive_type(self.view, value_type, self.builder.arithmetic())?
                    .element_type();
            let register = self.builder.identity(element_type, *rows, at)?;
            return Ok(LoweredValue::scalar(value_type, register));
        }
        if builtin == dae::PureBuiltin::Diagonal {
            let operand = arguments.get(0).ok_or(
                solve::SolveProgramConstructionError::InvalidCallInterface { provenance: at },
            )?;
            let operand = self.expression(operand)?.only_register(at)?;
            let register = self.builder.diagonal(operand, at)?;
            return Ok(LoweredValue::scalar(value_type, register));
        }
        if builtin == dae::PureBuiltin::OuterProduct {
            return self.outer_product(value_type, arguments, at);
        }
        if builtin == dae::PureBuiltin::Skew {
            return self.skew(value_type, arguments, at);
        }
        let tensor_builtin = match builtin {
            dae::PureBuiltin::Cross => Some(BinaryTensorBuiltin::Cross),
            dae::PureBuiltin::LinearSolve => Some(BinaryTensorBuiltin::LinearSolve),
            _ => None,
        };
        if let Some(tensor_builtin) = tensor_builtin {
            let lhs = arguments.get(0).ok_or(
                solve::SolveProgramConstructionError::InvalidCallInterface { provenance: at },
            )?;
            let rhs = arguments.get(1).ok_or(
                solve::SolveProgramConstructionError::InvalidCallInterface { provenance: at },
            )?;
            if arguments.len() != 2 {
                return Err(solve::SolveProgramConstructionError::InvalidCallInterface {
                    provenance: at,
                });
            }
            let lhs = self.expression(lhs)?.only_register(at)?;
            let rhs = self.expression(rhs)?.only_register(at)?;
            let register = match tensor_builtin {
                BinaryTensorBuiltin::Cross => self.builder.cross(lhs, rhs, at)?,
                BinaryTensorBuiltin::LinearSolve => self.builder.linear_solve(lhs, rhs, at)?,
            };
            return Ok(LoweredValue::scalar(value_type, register));
        }
        let binary_operator = match builtin {
            dae::PureBuiltin::Atan2 => Some(solve::SolveBinaryOperator::Atan2),
            dae::PureBuiltin::Min => Some(solve::SolveBinaryOperator::Min),
            dae::PureBuiltin::Max => Some(solve::SolveBinaryOperator::Max),
            _ => None,
        };
        if let Some(operator) = binary_operator
            && arguments.len() == 2
        {
            let lhs = self.expression(arguments.get(0).expect("checked binary builtin lhs"))?;
            let rhs = self.expression(arguments.get(1).expect("checked binary builtin rhs"))?;
            if self.is_zero_size(value_type)? {
                return Ok(LoweredValue::empty(value_type));
            }
            let mut operands = [lhs.only_register(at)?, rhs.only_register(at)?];
            let real_result = self
                .view
                .value_type(value_type)
                .ok_or(solve::SolveProgramConstructionError::WireMismatch)?
                .scalar_type()
                == dae::ScalarType::Real;
            if real_result {
                for operand in &mut operands {
                    if self.integer_register(*operand, at)? {
                        *operand = self.builder.convert(
                            solve::SolveConversionOperator::IntegerToReal,
                            *operand,
                            at,
                        )?;
                    }
                }
            }
            let [lhs, rhs] = operands;
            let lhs_scalar = self.builder.value_type_of(lhs, at)?.dimensions().is_empty();
            let rhs_scalar = self.builder.value_type_of(rhs, at)?.dimensions().is_empty();
            let register = match (lhs_scalar, rhs_scalar) {
                (true, false) => self.builder.broadcast_binary(operator, rhs, lhs, true, at),
                (false, true) => self.builder.broadcast_binary(operator, lhs, rhs, false, at),
                _ => self.builder.binary(operator, lhs, rhs, at),
            }?;
            return Ok(LoweredValue::scalar(value_type, register));
        }
        // MLS 3.7 §3.7.2 makes function bodies event-free, so the exact
        // arithmetic composition in `quotient` is the whole semantics — no
        // event surface exists to own, unlike the model-level quotient.
        if matches!(
            builtin,
            dae::PureBuiltin::Div | dae::PureBuiltin::Mod | dae::PureBuiltin::Rem
        ) && arguments.len() == 2
        {
            return self.quotient(value_type, builtin, arguments, at);
        }
        if builtin == dae::PureBuiltin::Integer {
            let argument = arguments.get(0).ok_or(
                solve::SolveProgramConstructionError::InvalidCallInterface { provenance: at },
            )?;
            let lowered = self.expression(argument)?;
            let source_type = self
                .view
                .value_type(lowered.value_type)
                .ok_or(solve::SolveProgramConstructionError::WireMismatch)?;
            let value = lowered.only_register(at)?;
            // One builtin serves both `integer(x)` (MLS 3.7.1: floor of a Real)
            // and `Integer(e)` (MLS 4.9.5.2: an enumeration's ordinal). An
            // Integer or enumeration source already holds that Integer value,
            // since enumerations lower to the profile Integer.
            if matches!(
                source_type.scalar_type(),
                dae::ScalarType::Integer | dae::ScalarType::Enumeration
            ) {
                return Ok(LoweredValue::scalar(value_type, value));
            }
            let register = self.builder.convert(
                solve::SolveConversionOperator::RealToIntegerTowardNegativeInfinity,
                value,
                at,
            )?;
            return Ok(LoweredValue::scalar(value_type, register));
        }
        let argument = arguments
            .get(0)
            .ok_or(solve::SolveProgramConstructionError::InvalidCallInterface { provenance: at })?;
        let mut argument_value = self.expression(argument)?;
        if matches!(
            builtin,
            dae::PureBuiltin::Sqrt
                | dae::PureBuiltin::Floor
                | dae::PureBuiltin::Ceil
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
                | dae::PureBuiltin::Log10
        ) {
            argument_value = self.coerce_value(argument_value, value_type, at)?;
        }
        // MLS 3.7 §10.3.4: a zero-size array holds no leaf, and its sum or
        // product is the operation's identity element.
        if argument_value.leaves.is_empty()
            && matches!(builtin, dae::PureBuiltin::Sum | dae::PureBuiltin::Product)
        {
            return self.reduction_identity(value_type, builtin == dae::PureBuiltin::Sum, at);
        }
        let value = argument_value.only_register(at)?;
        let register = match builtin {
            dae::PureBuiltin::Abs => self
                .builder
                .unary(solve::SolveUnaryOperator::Abs, value, at),
            // MLS 3.7 §3.7.1 expands `sign(v)` into an if-expression over the
            // Integer literals -1, 0 and 1, so a Real operand yields an Integer.
            dae::PureBuiltin::Sign => {
                let sign = self
                    .builder
                    .unary(solve::SolveUnaryOperator::Sign, value, at)?;
                if self.integer_register(sign, at)? {
                    Ok(sign)
                } else {
                    self.builder.convert(
                        solve::SolveConversionOperator::RealToIntegerTowardZero,
                        sign,
                        at,
                    )
                }
            }
            dae::PureBuiltin::Sqrt => {
                self.builder
                    .unary(solve::SolveUnaryOperator::Sqrt, value, at)
            }
            dae::PureBuiltin::Floor => {
                self.builder
                    .unary(solve::SolveUnaryOperator::Floor, value, at)
            }
            dae::PureBuiltin::Ceil => {
                self.builder
                    .unary(solve::SolveUnaryOperator::Ceiling, value, at)
            }
            dae::PureBuiltin::Sin => self
                .builder
                .unary(solve::SolveUnaryOperator::Sin, value, at),
            dae::PureBuiltin::Cos => self
                .builder
                .unary(solve::SolveUnaryOperator::Cos, value, at),
            dae::PureBuiltin::Tan => self
                .builder
                .unary(solve::SolveUnaryOperator::Tan, value, at),
            dae::PureBuiltin::Asin => {
                self.builder
                    .unary(solve::SolveUnaryOperator::Asin, value, at)
            }
            dae::PureBuiltin::Acos => {
                self.builder
                    .unary(solve::SolveUnaryOperator::Acos, value, at)
            }
            dae::PureBuiltin::Atan => {
                self.builder
                    .unary(solve::SolveUnaryOperator::Atan, value, at)
            }
            dae::PureBuiltin::Sinh => {
                self.builder
                    .unary(solve::SolveUnaryOperator::Sinh, value, at)
            }
            dae::PureBuiltin::Cosh => {
                self.builder
                    .unary(solve::SolveUnaryOperator::Cosh, value, at)
            }
            dae::PureBuiltin::Tanh => {
                self.builder
                    .unary(solve::SolveUnaryOperator::Tanh, value, at)
            }
            dae::PureBuiltin::Exp => self
                .builder
                .unary(solve::SolveUnaryOperator::Exp, value, at),
            dae::PureBuiltin::Log => self
                .builder
                .unary(solve::SolveUnaryOperator::Log, value, at),
            dae::PureBuiltin::Log10 => {
                self.builder
                    .unary(solve::SolveUnaryOperator::Log10, value, at)
            }
            dae::PureBuiltin::Transpose => self.builder.transpose(value, at),
            dae::PureBuiltin::Sum => {
                self.builder
                    .reduce(solve::SolveReductionOperator::Sum, value, at)
            }
            dae::PureBuiltin::Product => {
                self.builder
                    .reduce(solve::SolveReductionOperator::Product, value, at)
            }
            dae::PureBuiltin::Min if arguments.len() == 1 => {
                self.builder
                    .reduce(solve::SolveReductionOperator::Minimum, value, at)
            }
            dae::PureBuiltin::Max if arguments.len() == 1 => {
                self.builder
                    .reduce(solve::SolveReductionOperator::Maximum, value, at)
            }
            _ => Err(solve::SolveProgramConstructionError::InvalidCallInterface { provenance: at }),
        }?;
        Ok(LoweredValue::scalar(value_type, register))
    }

    /// The identity of `sum` (zero) or `product` (one) in the result's scalar
    /// type, the value of that reduction over a zero-size array.
    fn reduction_identity(
        &mut self,
        value_type: dae::ValueTypeId<'dae>,
        sum: bool,
        at: rumoca_core::Span,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        let scalar = self
            .view
            .value_type(value_type)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?
            .scalar_type();
        let value = match scalar {
            dae::ScalarType::Real => {
                solve::SolveValue::real(self.builder.arithmetic(), if sum { 0.0 } else { 1.0 })
            }
            dae::ScalarType::Integer => {
                solve::SolveValue::integer(self.builder.arithmetic(), i64::from(!sum)).map_err(
                    |_| solve::SolveProgramConstructionError::InvalidCallInterface {
                        provenance: at,
                    },
                )?
            }
            _ => {
                return Err(solve::SolveProgramConstructionError::InvalidCallInterface {
                    provenance: at,
                });
            }
        };
        let register = self.builder.constant(value, at)?;
        Ok(LoweredValue::scalar(value_type, register))
    }

    /// Lower at the Solve boundary through checked element projections while
    /// retaining one compact matrix result.
    fn outer_product(
        &mut self,
        value_type: dae::ValueTypeId<'dae>,
        arguments: dae::ExpressionOperands<'dae>,
        at: rumoca_core::Span,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        let lhs = arguments
            .get(0)
            .ok_or(solve::SolveProgramConstructionError::InvalidCallInterface { provenance: at })?;
        let rhs = arguments
            .get(1)
            .ok_or(solve::SolveProgramConstructionError::InvalidCallInterface { provenance: at })?;
        if arguments.len() != 2 {
            return Err(solve::SolveProgramConstructionError::InvalidCallInterface {
                provenance: at,
            });
        }
        let lhs_extent = vector_extent(self.view, lhs, at)?;
        let rhs_extent = vector_extent(self.view, rhs, at)?;
        let lhs = self.expression(lhs)?.only_register(at)?;
        let rhs = self.expression(rhs)?.only_register(at)?;
        let mut elements = Vec::new();
        for row in 0..lhs_extent {
            let left = self.builder.project_element(lhs, vec![row], at)?;
            for column in 0..rhs_extent {
                let right = self.builder.project_element(rhs, vec![column], at)?;
                elements.push(self.builder.binary(
                    solve::SolveBinaryOperator::Multiply,
                    left,
                    right,
                    at,
                )?);
            }
        }
        let register =
            self.builder
                .construct_aggregate(&elements, vec![lhs_extent, rhs_extent], at)?;
        Ok(LoweredValue::scalar(value_type, register))
    }

    /// Construct the exact row-major skew matrix at the Solve boundary.
    fn skew(
        &mut self,
        value_type: dae::ValueTypeId<'dae>,
        arguments: dae::ExpressionOperands<'dae>,
        at: rumoca_core::Span,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        let operand = arguments
            .get(0)
            .ok_or(solve::SolveProgramConstructionError::InvalidCallInterface { provenance: at })?;
        if arguments.len() != 1 || vector_extent(self.view, operand, at)? != 3 {
            return Err(solve::SolveProgramConstructionError::InvalidCallInterface {
                provenance: at,
            });
        }
        let operand = self.expression(operand)?.only_register(at)?;
        let x = self.builder.project_element(operand, vec![0], at)?;
        let y = self.builder.project_element(operand, vec![1], at)?;
        let z = self.builder.project_element(operand, vec![2], at)?;
        let negative_x = self
            .builder
            .unary(solve::SolveUnaryOperator::Negate, x, at)?;
        let negative_y = self
            .builder
            .unary(solve::SolveUnaryOperator::Negate, y, at)?;
        let negative_z = self
            .builder
            .unary(solve::SolveUnaryOperator::Negate, z, at)?;
        let zero = self
            .builder
            .constant(solve::SolveValue::real(self.builder.arithmetic(), 0.0), at)?;
        let elements = [
            zero, negative_z, y, z, zero, negative_x, negative_y, x, zero,
        ];
        let register = self
            .builder
            .construct_aggregate(&elements, vec![3, 3], at)?;
        Ok(LoweredValue::scalar(value_type, register))
    }

    /// Lower one MLS 3.7 §3.7.2 Operator 3.4/3.5/3.6 quotient with a checked
    /// Real result: `ratio = lhs / rhs`, floored (`mod`) or truncated
    /// (`div`/`rem`), then `lhs - quotient * rhs` for the remainder forms —
    /// the same composition the model-level scalar lowering uses. Integer
    /// results use exact typed quotient operations. Mixed Integer operands
    /// promote through `IntegerToReal`, exactly
    /// like the binary arithmetic promotion above.
    fn quotient(
        &mut self,
        value_type: dae::ValueTypeId<'dae>,
        builtin: dae::PureBuiltin,
        arguments: dae::ExpressionOperands<'dae>,
        at: rumoca_core::Span,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        let result_scalar = self
            .view
            .value_type(value_type)
            .ok_or(solve::SolveProgramConstructionError::WireMismatch)?
            .scalar_type();
        let malformed =
            || solve::SolveProgramConstructionError::InvalidCallInterface { provenance: at };
        let dividend = arguments.get(0).ok_or_else(malformed)?;
        let divisor = arguments.get(1).ok_or_else(malformed)?;
        if result_scalar == dae::ScalarType::Integer {
            return self.integer_quotient(value_type, builtin, (dividend, divisor), at);
        }
        if result_scalar != dae::ScalarType::Real {
            return Err(solve::SolveProgramConstructionError::InvalidCallInterface {
                provenance: at,
            });
        }
        let mut operand = |argument: dae::ExprId<'dae>| {
            let value = self.expression(argument)?;
            let scalar_type = self
                .view
                .value_type(value.value_type)
                .ok_or(solve::SolveProgramConstructionError::WireMismatch)?
                .scalar_type();
            let register = value.only_register(at)?;
            if scalar_type == dae::ScalarType::Integer {
                return self.builder.convert(
                    solve::SolveConversionOperator::IntegerToReal,
                    register,
                    at,
                );
            }
            Ok(register)
        };
        let lhs = operand(dividend)?;
        let rhs = operand(divisor)?;
        let ratio = self
            .builder
            .binary(solve::SolveBinaryOperator::Divide, lhs, rhs, at)?;
        let quotient = self.builder.unary(
            if builtin == dae::PureBuiltin::Mod {
                solve::SolveUnaryOperator::Floor
            } else {
                solve::SolveUnaryOperator::Truncate
            },
            ratio,
            at,
        )?;
        if builtin == dae::PureBuiltin::Div {
            return Ok(LoweredValue::scalar(value_type, quotient));
        }
        let multiple =
            self.builder
                .binary(solve::SolveBinaryOperator::Multiply, quotient, rhs, at)?;
        let register =
            self.builder
                .binary(solve::SolveBinaryOperator::Subtract, lhs, multiple, at)?;
        Ok(LoweredValue::scalar(value_type, register))
    }

    /// MLS 3.7 §3.7.2 quotients of Integer operands, exactly: `div(a, b)` is
    /// the truncating Integer quotient `q`, `rem(a, b) = a - q*b`, and
    /// `mod(a, b)` is `rem(a, b) + b` when that remainder is nonzero and its
    /// sign differs from `b`'s, else `rem(a, b)`. A zero divisor fails the
    /// quotient itself.
    fn integer_quotient(
        &mut self,
        value_type: dae::ValueTypeId<'dae>,
        builtin: dae::PureBuiltin,
        (dividend, divisor): (dae::ExprId<'dae>, dae::ExprId<'dae>),
        at: rumoca_core::Span,
    ) -> Result<LoweredValue<'program, 'dae>, solve::SolveProgramConstructionError> {
        let lhs = self.expression(dividend)?.only_register(at)?;
        let rhs = self.expression(divisor)?.only_register(at)?;
        let operator = match builtin {
            dae::PureBuiltin::Div => solve::SolveBinaryOperator::IntegerQuotient,
            dae::PureBuiltin::Mod => solve::SolveBinaryOperator::IntegerModulo,
            dae::PureBuiltin::Rem => solve::SolveBinaryOperator::IntegerRemainder,
            _ => {
                return Err(solve::SolveProgramConstructionError::InvalidCallInterface {
                    provenance: at,
                });
            }
        };
        let register = self.builder.binary(operator, lhs, rhs, at)?;
        Ok(LoweredValue::scalar(value_type, register))
    }
}

fn vector_extent<'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
    provenance: rumoca_core::Span,
) -> Result<u32, solve::SolveProgramConstructionError> {
    let dimensions = view
        .expression(expression)
        .ok_or(solve::SolveProgramConstructionError::WireMismatch)?
        .value_type()
        .dimensions();
    let [extent] = dimensions else {
        return Err(solve::SolveProgramConstructionError::InvalidCallInterface { provenance });
    };
    Ok(*extent)
}

fn compare_operator(operator: dae::BinaryOperator) -> solve::SolveCompareOperator {
    match operator {
        dae::BinaryOperator::Equal => solve::SolveCompareOperator::Equal,
        dae::BinaryOperator::NotEqual => solve::SolveCompareOperator::NotEqual,
        dae::BinaryOperator::Less => solve::SolveCompareOperator::Less,
        dae::BinaryOperator::LessEqual => solve::SolveCompareOperator::LessEqual,
        dae::BinaryOperator::Greater => solve::SolveCompareOperator::Greater,
        dae::BinaryOperator::GreaterEqual => solve::SolveCompareOperator::GreaterEqual,
        _ => unreachable!("caller selects only comparison operators"),
    }
}

fn binary_operator(
    operator: dae::BinaryOperator,
) -> Result<solve::SolveBinaryOperator, solve::SolveProgramConstructionError> {
    let operator = match operator {
        dae::BinaryOperator::Add | dae::BinaryOperator::ElementwiseAdd => {
            solve::SolveBinaryOperator::Add
        }
        dae::BinaryOperator::Subtract | dae::BinaryOperator::ElementwiseSubtract => {
            solve::SolveBinaryOperator::Subtract
        }
        dae::BinaryOperator::Multiply | dae::BinaryOperator::ElementwiseMultiply => {
            solve::SolveBinaryOperator::Multiply
        }
        dae::BinaryOperator::Divide | dae::BinaryOperator::ElementwiseDivide => {
            solve::SolveBinaryOperator::Divide
        }
        dae::BinaryOperator::Power | dae::BinaryOperator::ElementwisePower => {
            solve::SolveBinaryOperator::Power
        }
        dae::BinaryOperator::And => solve::SolveBinaryOperator::And,
        dae::BinaryOperator::Or => solve::SolveBinaryOperator::Or,
        _ => return Err(solve::SolveProgramConstructionError::WireMismatch),
    };
    Ok(operator)
}

impl<'program> ExpressionLowerer<'_, 'program, '_> {
    /// Whether a lowered register holds Integer elements.
    fn integer_register(
        &self,
        register: solve::ProgramRegister<'program>,
        at: rumoca_core::Span,
    ) -> Result<bool, solve::SolveProgramConstructionError> {
        Ok(matches!(
            self.builder.value_type_of(register, at)?.element_type(),
            solve::SolveScalarType::Integer(_)
        ))
    }

    /// The nearest Integer to every element of a Real register,
    /// `floor(x + 0.5)`.
    fn round_to_integer(
        &mut self,
        register: solve::ProgramRegister<'program>,
        at: rumoca_core::Span,
    ) -> Result<solve::ProgramRegister<'program>, solve::SolveProgramConstructionError> {
        let half = self
            .builder
            .constant(solve::SolveValue::real(self.builder.arithmetic(), 0.5), at)?;
        let shifted = if self
            .builder
            .value_type_of(register, at)?
            .dimensions()
            .is_empty()
        {
            self.builder
                .binary(solve::SolveBinaryOperator::Add, register, half, at)?
        } else {
            self.builder.broadcast_binary(
                solve::SolveBinaryOperator::Add,
                register,
                half,
                false,
                at,
            )?
        };
        self.builder.convert(
            solve::SolveConversionOperator::RealToIntegerTowardNegativeInfinity,
            shifted,
            at,
        )
    }
}
