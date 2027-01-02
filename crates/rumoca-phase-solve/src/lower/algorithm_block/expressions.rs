//! Lowering of GALEC expressions.

use super::*;

pub(super) fn lower_expression<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    scope: &MethodScope<'_>,
    env: &mut Env<'p>,
    expression: &Expression,
    span: Span,
) -> Result<ProgramRegister<'p>, SolveProgramConstructionError> {
    let arithmetic = scope.scope.arithmetic;
    match expression {
        Expression::Bool(value) => builder.constant(SolveValue::boolean(*value), span),
        Expression::Real(value) => builder.constant(SolveValue::real(arithmetic, *value), span),
        Expression::Integer(value) => builder.constant(
            SolveValue::integer(arithmetic, *value)
                .map_err(|_| SolveProgramConstructionError::TypeMismatch { provenance: span })?,
            span,
        ),
        Expression::Ref(reference) => lower_reference(builder, scope, env, reference, span),
        Expression::Neg(reference) => {
            let value = lower_reference(builder, scope, env, reference, span)?;
            builder.unary(SolveUnaryOperator::Negate, value, span)
        }
        Expression::Size { .. } => {
            let size = static_int(scope, expression)
                .ok_or(SolveProgramConstructionError::InvalidRegion { provenance: span })?;
            builder.constant(
                SolveValue::integer(arithmetic, size).map_err(|_| {
                    SolveProgramConstructionError::TypeMismatch { provenance: span }
                })?,
                span,
            )
        }
        Expression::Paren(inner) => lower_expression(builder, scope, env, inner, span),
        Expression::Not(inner) => {
            let value = lower_expression(builder, scope, env, inner, span)?;
            builder.unary(SolveUnaryOperator::Not, value, span)
        }
        Expression::Binary { op, lhs, rhs } => {
            let lhs = lower_expression(builder, scope, env, lhs, span)?;
            if *op == BinaryOp::Pow && exponent_is_two(rhs) && is_real_scalar(builder, lhs, span)? {
                // A Real square is the correctly rounded multiply, with its
                // base evaluated once (as the GALEC C export always printed
                // it): no `powf` on the target.
                return builder.binary(SolveBinaryOperator::Multiply, lhs, lhs, span);
            }
            let rhs = lower_expression(builder, scope, env, rhs, span)?;
            lower_binary(builder, scope, env, *op, lhs, rhs, span)
        }
        // GAL-033: a bounded selection is GALEC's static-subscript spelling of
        // one runtime element read. Solve keeps that read, not the chain. A
        // one-candidate selection has no branch and never reaches Solve: the
        // package refuses a branchless if-expression (EG009).
        Expression::If(if_expression) => match if_expression
            .bounded_selection_correlation()
            .and_then(|selection| whole_aggregate_selection(scope, selection))
        {
            Some(place) => lower_bounded_selection(builder, scope, env, place, if_expression, span),
            None => lower_if_expression(builder, scope, env, if_expression, span),
        },
        Expression::Call(call) => lower_call(builder, scope, env, call, span),
        // The pre-pass refused every other expression.
        _ => Err(SolveProgramConstructionError::InvalidRegion { provenance: span }),
    }
}

/// Whether an exponent is exactly the literal 2: bare, parenthesized, or
/// as the `real(2)` the GALEC projection wraps a mixed-type power in.
fn exponent_is_two(exponent: &Expression) -> bool {
    match exponent {
        Expression::Integer(value) => *value == 2,
        Expression::Real(value) => value.to_bits() == 2.0_f64.to_bits(),
        Expression::Paren(inner) => exponent_is_two(inner),
        Expression::Call(call) => {
            Builtin::of(call) == Some(Builtin::ToReal)
                && matches!(call.arguments.as_slice(), [argument] if exponent_is_two(argument))
        }
        _ => false,
    }
}

fn is_real_scalar<'p>(
    builder: &TypedProgramBuilder<'p>,
    value: ProgramRegister<'p>,
    span: Span,
) -> Result<bool, SolveProgramConstructionError> {
    let value_type = builder.value_type_of(value, span)?;
    Ok(value_type.dimensions().is_empty()
        && matches!(value_type.element_type(), SolveScalarType::Real { .. }))
}

/// A variable's value, or one element of it (1-based Modelica indices).
fn lower_reference<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    scope: &MethodScope<'_>,
    env: &mut Env<'p>,
    reference: &Reference,
    span: Span,
) -> Result<ProgramRegister<'p>, SolveProgramConstructionError> {
    let (id, subscripts) = scope
        .resolve_place(reference)
        .map_err(|_| SolveProgramConstructionError::InvalidRegion { provenance: span })?;
    let value = env.read(builder, scope, id, span)?;
    if subscripts.is_empty() {
        return Ok(value);
    }
    let indices = lower_indices(builder, scope, env, subscripts, span)?;
    builder.project_element_dynamic(value, &indices, span)
}

/// The variable a bounded selection reads when its extents are exactly the
/// variable's declared dimensions, so the selection covers every element
/// and no other. Only then is "the element at the runtime coordinates, else
/// the fallback" the chain's answer for every coordinate: with smaller
/// extents an in-range coordinate past them selects the fallback in the
/// chain but a real element of the variable.
fn whole_aggregate_selection<'r>(
    scope: &MethodScope<'_>,
    selection: &'r BoundedSelection,
) -> Option<(VarId, &'r [Expression])> {
    let place = scope.resolve_place(selection.reference()).ok()?;
    (scope.value_type(place.0).dimensions() == selection.extents()).then_some(place)
}

/// A bounded selection over a whole aggregate as one `select_element`: the
/// selected element when every runtime coordinate is in range, and otherwise
/// the selection's fallback (its `else` value), exactly as the checked GALEC
/// chain answers for every coordinate, in range or not, without a fault. The
/// chain's first condition already compares every runtime subscript (Solve's
/// `and` is not short-circuit), so reading them once evaluates nothing the
/// chain did not.
fn lower_bounded_selection<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    scope: &MethodScope<'_>,
    env: &mut Env<'p>,
    (id, subscripts): (VarId, &[Expression]),
    if_expression: &IfExpression,
    span: Span,
) -> Result<ProgramRegister<'p>, SolveProgramConstructionError> {
    let aggregate = env.read(builder, scope, id, span)?;
    let indices = lower_indices(builder, scope, env, subscripts, span)?;
    let fallback = lower_expression(builder, scope, env, &if_expression.else_value, span)?;
    builder.select_element(aggregate, &indices, fallback, span)
}

fn lower_if_expression<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    scope: &MethodScope<'_>,
    env: &mut Env<'p>,
    if_expression: &IfExpression,
    span: Span,
) -> Result<ProgramRegister<'p>, SolveProgramConstructionError> {
    if needs_lazy_arms(scope, if_expression) {
        return lower_lazy_arms(
            builder,
            scope,
            env,
            &if_expression.branches,
            &if_expression.else_value,
            span,
        );
    }
    // No arm can fault or raise a signal, so eager evaluation in source
    // order and a `select` chain compute exactly what GALEC computes.
    let mut arms = Vec::with_capacity(if_expression.branches.len());
    for (condition, value) in &if_expression.branches {
        let condition = lower_expression(builder, scope, env, condition, span)?;
        let value = lower_expression(builder, scope, env, value, span)?;
        arms.push((condition, value));
    }
    let mut result = lower_expression(builder, scope, env, &if_expression.else_value, span)?;
    for (condition, value) in arms.into_iter().rev() {
        result = builder.select(condition, value, result, span)?;
    }
    Ok(result)
}

/// Whether an arm GALEC may not evaluate could fault or raise a signal: then
/// only the selected arm may run. Every condition but
/// the first, and every value, is such an arm.
fn needs_lazy_arms(scope: &MethodScope<'_>, if_expression: &IfExpression) -> bool {
    let effectful = |expression: &Expression| {
        may_fault(expression) || has_comparison(expression) || may_overflow(scope, expression)
    };
    if_expression
        .branches
        .iter()
        .enumerate()
        .any(|(arm, (condition, value))| (arm > 0 && effectful(condition)) || effectful(value))
        || effectful(&if_expression.else_value)
}

/// Whether evaluating `expression` does Integer arithmetic, which faults on
/// overflow.
pub(super) fn may_overflow(scope: &MethodScope<'_>, expression: &Expression) -> bool {
    let integer = |expression: &Expression| {
        expression_type(scope, expression).is_some_and(|value_type| {
            matches!(value_type.element_type(), SolveScalarType::Integer(_))
        })
    };
    match expression {
        Expression::Neg(_) => integer(expression),
        Expression::Binary { op, lhs, rhs } => {
            (matches!(
                op,
                BinaryOp::Add | BinaryOp::Sub | BinaryOp::Mul | BinaryOp::Div | BinaryOp::Pow
            ) && (integer(lhs) || integer(rhs)))
                || may_overflow(scope, lhs)
                || may_overflow(scope, rhs)
        }
        Expression::Paren(inner) | Expression::Not(inner) => may_overflow(scope, inner),
        Expression::If(if_expression) => {
            if_expression.branches.iter().any(|(condition, value)| {
                may_overflow(scope, condition) || may_overflow(scope, value)
            }) || may_overflow(scope, &if_expression.else_value)
        }
        Expression::Call(call) => call
            .arguments
            .iter()
            .any(|argument| may_overflow(scope, argument)),
        _ => false,
    }
}

/// Whether evaluating `expression` compares, which may raise NAN.
fn has_comparison(expression: &Expression) -> bool {
    match expression {
        Expression::Binary { op, lhs, rhs } => {
            matches!(
                op,
                BinaryOp::Lt
                    | BinaryOp::Gt
                    | BinaryOp::Le
                    | BinaryOp::Ge
                    | BinaryOp::Eq
                    | BinaryOp::Ne
            ) || has_comparison(lhs)
                || has_comparison(rhs)
        }
        Expression::Paren(inner) | Expression::Not(inner) => has_comparison(inner),
        Expression::If(if_expression) => {
            if_expression
                .branches
                .iter()
                .any(|(condition, value)| has_comparison(condition) || has_comparison(value))
                || has_comparison(&if_expression.else_value)
        }
        // `integer()` raises NAN or OVERFLOW.
        // A user function may raise anything its clause declares.
        Expression::Call(call) => {
            Builtin::of(call).is_none_or(|builtin| {
                matches!(
                    builtin,
                    Builtin::ToInteger | Builtin::ToReal | Builtin::IntegerDivision(_)
                )
            }) || call.arguments.iter().any(has_comparison)
        }
        _ => false,
    }
}

/// The type an expression evaluates to, from declarations and literals.
pub(super) fn expression_type(
    scope: &MethodScope<'_>,
    expression: &Expression,
) -> Option<SolveValueType> {
    let arithmetic = scope.scope.arithmetic;
    let boolean = || SolveValueType::scalar(SolveScalarType::Boolean);
    match expression {
        Expression::Bool(_) | Expression::Not(_) => Some(boolean()),
        Expression::Integer(_) | Expression::Size { .. } => Some(SolveValueType::scalar(
            SolveScalarType::Integer(arithmetic.integer_domain()),
        )),
        Expression::Real(_) => Some(SolveValueType::scalar(SolveScalarType::Real {
            format: arithmetic.real_format(),
        })),
        Expression::Ref(reference) | Expression::Neg(reference) => {
            let (id, subscripts) = scope.resolve_place(reference).ok()?;
            let whole = scope.value_type(id);
            Some(if subscripts.is_empty() {
                whole
            } else {
                SolveValueType::scalar(whole.element_type())
            })
        }
        Expression::Paren(inner) => expression_type(scope, inner),
        Expression::Binary { op, lhs, .. } => match op {
            BinaryOp::Lt
            | BinaryOp::Gt
            | BinaryOp::Le
            | BinaryOp::Ge
            | BinaryOp::Eq
            | BinaryOp::Ne
            | BinaryOp::And
            | BinaryOp::Or => Some(boolean()),
            _ => expression_type(scope, lhs),
        },
        Expression::If(if_expression) => if_expression
            .branches
            .first()
            .and_then(|(_, value)| expression_type(scope, value)),
        Expression::Call(call) if scope.scope.functions.is_user(call) => {
            scope.scope.functions.output_type(call)
        }
        Expression::Call(call) => {
            let builtin = Builtin::of(call)?;
            let result = builtin.result(arithmetic);
            // A unary built-in applies element-wise: the argument's shape.
            match (builtin, call.arguments.first()) {
                (Builtin::Unary(_), Some(argument)) => {
                    let shape = expression_type(scope, argument)?.dimensions().to_vec();
                    Some(if shape.is_empty() {
                        SolveValueType::scalar(result)
                    } else {
                        SolveValueType::tensor(result, shape).ok()?
                    })
                }
                _ => Some(SolveValueType::scalar(result)),
            }
        }
        Expression::Array(_) => None,
    }
}

/// `if c then v elseif ... else w` with only the selected arm evaluated:
/// one `conditional` whose regions carry the result and the six signal
/// status bits, so an unselected arm neither faults nor raises.
fn lower_lazy_arms<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    scope: &MethodScope<'_>,
    env: &mut Env<'p>,
    arms: &[(Expression, Expression)],
    else_value: &Expression,
    span: Span,
) -> Result<ProgramRegister<'p>, SolveProgramConstructionError> {
    let Some(((condition, value), rest)) = arms.split_first() else {
        return lower_expression(builder, scope, env, else_value, span);
    };
    let condition = lower_expression(builder, scope, env, condition, span)?;
    lower_lazy_select(
        builder, scope, env, condition, value, rest, else_value, span,
    )
}

/// `if condition then value elseif ... else else_value` for an evaluated
/// `condition`, as one `conditional`: each value a region carrying the
/// result and the status bits, and each `elseif` condition the guard of its
/// arm, evaluated only when every earlier test failed and threading the
/// status bits its comparisons write to the regions after it.
// SPEC_0021: Exception - one lazy-select chain threads the builder, scope, env, arms and status channels together.
#[allow(clippy::too_many_arguments)]
pub(super) fn lower_lazy_select<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    scope: &MethodScope<'_>,
    env: &mut Env<'p>,
    condition: ProgramRegister<'p>,
    value: &Expression,
    rest: &[(Expression, Expression)],
    else_value: &Expression,
    span: Span,
) -> Result<ProgramRegister<'p>, SolveProgramConstructionError> {
    let value_type = expression_type(scope, value)
        .ok_or(SolveProgramConstructionError::TypeMismatch { provenance: span })?;
    let status = scope
        .scope
        .status
        .iter()
        .map(|&index| VarId::Block(index))
        .collect::<Vec<_>>();
    let mut read = status.iter().copied().collect::<BTreeSet<_>>();
    expression_reads(scope, value, &mut read);
    for (later_condition, later_value) in rest {
        expression_reads(scope, later_condition, &mut read);
        expression_reads(scope, later_value, &mut read);
    }
    expression_reads(scope, else_value, &mut read);
    let captures = read
        .into_iter()
        .filter(|&id| env.available(scope, id))
        .collect::<Vec<_>>();
    let mut capture_values = Vec::with_capacity(captures.len());
    for &id in &captures {
        capture_values.push(env.read(builder, scope, id, span)?);
    }
    let mut output_types = vec![value_type];
    output_types.extend(
        status
            .iter()
            .map(|_| SolveValueType::scalar(SolveScalarType::Boolean)),
    );
    let rebinds = status_positions(scope, &captures);
    let arms = rest
        .iter()
        .map(|(test, value)| {
            builder.conditional_arm(
                &capture_values,
                &rebinds,
                output_types.clone(),
                span,
                |region, inputs, outputs| {
                    lower_guard(region, scope, &captures, inputs, outputs, test, span)
                },
                |region, inputs, outputs| {
                    lower_lazy_arm(
                        region, scope, &captures, &status, inputs, outputs, value, span,
                    )
                },
            )
        })
        .collect::<Result<Vec<_>, _>>()?;
    let results = builder.conditional_chain(
        condition,
        &capture_values,
        (arms, output_types),
        span,
        |region, inputs, outputs| {
            lower_lazy_arm(
                region, scope, &captures, &status, inputs, outputs, value, span,
            )
        },
        |region, inputs, outputs| {
            lower_lazy_arm(
                region, scope, &captures, &status, inputs, outputs, else_value, span,
            )
        },
    )?;
    for (&id, &value) in status.iter().zip(&results[1..]) {
        env.write(builder, scope, id, value, span)?;
    }
    Ok(results[0])
}

// SPEC_0021: Exception - one region per lazy arm needs the parent scope, captures and status channels together.
#[allow(clippy::too_many_arguments)]
fn lower_lazy_arm<'r>(
    region: &mut TypedProgramBuilder<'r>,
    scope: &MethodScope<'_>,
    captures: &[VarId],
    status: &[VarId],
    inputs: &[ProgramSlot<'r>],
    outputs: &[ProgramSlot<'r>],
    value: &Expression,
    span: Span,
) -> Result<(), SolveProgramConstructionError> {
    let mut env = Env {
        values: BTreeMap::new(),
        slots: None,
    };
    for (&id, &input) in captures.iter().zip(inputs) {
        env.values.insert(id, region.load(input, span)?);
    }
    let value = lower_expression(region, scope, &mut env, value, span)?;
    region.store(outputs[0], value, span)?;
    for (&id, &output) in status.iter().zip(&outputs[1..]) {
        let value = env
            .values
            .get(&id)
            .copied()
            .ok_or(SolveProgramConstructionError::UninitializedSlot { provenance: span })?;
        region.store(output, value, span)?;
    }
    Ok(())
}

fn lower_call<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    scope: &MethodScope<'_>,
    env: &mut Env<'p>,
    call: &FunctionCall,
    span: Span,
) -> Result<ProgramRegister<'p>, SolveProgramConstructionError> {
    if scope.scope.functions.is_user(call) {
        return lower_user_call(builder, scope, env, call, span)?
            .into_iter()
            .next()
            .ok_or(SolveProgramConstructionError::InvalidCallInterface { provenance: span });
    }
    let builtin = Builtin::of(call)
        .ok_or(SolveProgramConstructionError::InvalidRegion { provenance: span })?;
    let mut arguments = Vec::with_capacity(call.arguments.len());
    for argument in &call.arguments {
        arguments.push(lower_expression(builder, scope, env, argument, span)?);
    }
    match (builtin, arguments.as_slice()) {
        (Builtin::Constant(value), []) => {
            builder.constant(SolveValue::real(scope.scope.arithmetic, value), span)
        }
        (Builtin::Unary(SolveUnaryOperator::Sign), [value]) => {
            // GALEC sign propagates a NaN. The shared Modelica primitive
            // returns zero on unordered input, so preserve that operand.
            let sign = builder.unary(SolveUnaryOperator::Sign, *value, span)?;
            let nan = builder.compare(SolveCompareOperator::NotEqual, *value, *value, span)?;
            builder.select(nan, *value, sign, span)
        }
        (Builtin::Unary(operator), [value]) => builder.unary(operator, *value, span),
        (Builtin::IsNaN, [value]) => {
            builder.compare(SolveCompareOperator::NotEqual, *value, *value, span)
        }
        (Builtin::Atan2, [y, x]) => lower_atan2(builder, scope, *y, *x, span),
        // A raw comparison: a built-in raises no NAN (only operators do).
        (Builtin::Extremum(operator, domain), [a, b]) => {
            let first = builder.compare(operator, *a, *b, span)?;
            // An unordered comparison selects b. Propagate a NaN in a as
            // well, without invoking GALEC's signaling relational operators.
            let first = if matches!(domain, super::check::Domain::Real) {
                let nan = builder.compare(SolveCompareOperator::NotEqual, *a, *a, span)?;
                builder.binary(SolveBinaryOperator::Or, first, nan, span)?
            } else {
                first
            };
            builder.select(first, *a, *b, span)
        }
        (Builtin::ToReal, [value]) => lower_real_conversion(builder, scope, env, *value, span),
        (Builtin::IntegerDivision(operator), [a, b]) => {
            lower_integer_division(builder, scope, env, operator, [*a, *b], span)
        }
        (Builtin::ToInteger, [value]) => {
            lower_integer_conversion(builder, scope, env, *value, span)
        }
        _ => Err(SolveProgramConstructionError::InvalidRegion { provenance: span }),
    }
}

/// Beta 2 §3.11 leaves the negative axis and origin undefined for both
/// zero signs. These are internal predicates, without GALEC NAN effects.
fn lower_atan2<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    scope: &MethodScope<'_>,
    y: ProgramRegister<'p>,
    x: ProgramRegister<'p>,
    span: Span,
) -> Result<ProgramRegister<'p>, SolveProgramConstructionError> {
    let arithmetic = scope.scope.arithmetic;
    let zero = builder.constant(SolveValue::real(arithmetic, 0.0), span)?;
    let one = builder.constant(SolveValue::real(arithmetic, 1.0), span)?;
    let nan = builder.constant(SolveValue::real(arithmetic, f64::NAN), span)?;
    let horizontal = builder.compare(SolveCompareOperator::Equal, y, zero, span)?;
    let left = builder.compare(SolveCompareOperator::LessEqual, x, zero, span)?;
    let pole = builder.binary(SolveBinaryOperator::And, horizontal, left, span)?;
    let safe_x = builder.select(pole, one, x, span)?;
    let angle = builder.binary(SolveBinaryOperator::Atan2, y, safe_x, span)?;
    builder.select(pole, nan, angle, span)
}

/// The raw Solve operation faults on zero and MIN / -1 (SOLVE-C33).
/// Beta 2 instead defines a result and a signal. Select a safe divisor
/// before executing the operation, including on eager targets.
fn lower_integer_division<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    scope: &MethodScope<'_>,
    env: &mut Env<'p>,
    operator: SolveBinaryOperator,
    [a, b]: [ProgramRegister<'p>; 2],
    span: Span,
) -> Result<ProgramRegister<'p>, SolveProgramConstructionError> {
    let arithmetic = scope.scope.arithmetic;
    let mut constant = |i| {
        let value = SolveValue::integer(arithmetic, i)
            .map_err(|_| SolveProgramConstructionError::InvalidRegion { provenance: span })?;
        builder.constant(value, span)
    };
    let zero = constant(0)?;
    let one = constant(1)?;
    let negative_one = constant(-1)?;
    let minimum = constant(arithmetic.integer_domain().minimum())?;
    let eq = SolveCompareOperator::Equal;
    let zero_divisor = builder.compare(eq, b, zero, span)?;
    let zero_dividend = builder.compare(eq, a, zero, span)?;
    let nan = builder.binary(SolveBinaryOperator::And, zero_dividend, zero_divisor, span)?;
    let min = builder.compare(eq, a, minimum, span)?;
    let neg = builder.compare(eq, b, negative_one, span)?;
    let unrepresentable = builder.binary(SolveBinaryOperator::And, min, neg, span)?;
    let invalid = builder.binary(SolveBinaryOperator::Or, zero_divisor, unrepresentable, span)?;
    let valid_number = builder.unary(SolveUnaryOperator::Not, nan, span)?;
    let overflow = builder.binary(SolveBinaryOperator::And, invalid, valid_number, span)?;
    let divisor = builder.select(invalid, one, b, span)?;
    let normal = builder.binary(operator, a, divisor, span)?;
    let fallback = if operator == SolveBinaryOperator::IntegerQuotient {
        zero
    } else {
        a
    };
    raise(builder, scope, env, NAN_SIGNAL, nan, span)?;
    raise(builder, scope, env, OVERFLOW_SIGNAL, overflow, span)?;
    builder.select(invalid, fallback, normal, span)
}

/// Beta 2 §3.11 signals loss of integer precision even for finite results.
/// The rounded upper endpoint (e.g. INT32_MAX -> 2^31) cannot safely be
/// converted back. Substitute zero before the cast, which then differs
/// from the original nonzero integer. The negative endpoint is exact.
fn lower_real_conversion<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    scope: &MethodScope<'_>,
    env: &mut Env<'p>,
    value: ProgramRegister<'p>,
    span: Span,
) -> Result<ProgramRegister<'p>, SolveProgramConstructionError> {
    let arithmetic = scope.scope.arithmetic;
    let result = builder.convert(SolveConversionOperator::IntegerToReal, value, span)?;
    let (_, high) = integer_conversion_limits(arithmetic)
        .ok_or(SolveProgramConstructionError::InvalidRegion { provenance: span })?;
    if super::check::real_conversion_may_signal(arithmetic) {
        let high = builder.constant(SolveValue::real(arithmetic, high), span)?;
        let zero = builder.constant(SolveValue::real(arithmetic, 0.0), span)?;
        let below = builder.compare(SolveCompareOperator::Less, result, high, span)?;
        let safe = builder.select(below, result, zero, span)?;
        let back = builder.convert(SolveConversionOperator::RealToIntegerTowardZero, safe, span)?;
        let changed = builder.compare(SolveCompareOperator::NotEqual, value, back, span)?;
        raise(builder, scope, env, OVERFLOW_SIGNAL, changed, span)?;
    }
    Ok(result)
}

/// `integer(x)`: the truncation when it lies in the Integer domain, else
/// zero with NAN (x is NaN) or OVERFLOW raised. The conversion only ever sees
/// an in-range value, so it cannot fault.
fn lower_integer_conversion<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    scope: &MethodScope<'_>,
    env: &mut Env<'p>,
    value: ProgramRegister<'p>,
    span: Span,
) -> Result<ProgramRegister<'p>, SolveProgramConstructionError> {
    let arithmetic = scope.scope.arithmetic;
    let (low, high) = integer_conversion_limits(arithmetic)
        .ok_or(SolveProgramConstructionError::InvalidRegion { provenance: span })?;
    let real = |builder: &mut TypedProgramBuilder<'p>, value: f64| {
        builder.constant(SolveValue::real(arithmetic, value), span)
    };
    let nan = builder.compare(SolveCompareOperator::NotEqual, value, value, span)?;
    let truncated = builder.unary(SolveUnaryOperator::Truncate, value, span)?;
    // Test the original value, before truncation. When MAX rounds up to
    // the exclusive power-of-two endpoint, that endpoint is out of range.
    let max = arithmetic.integer_domain().maximum();
    let rounded = match arithmetic.real_format() {
        SolveRealFormat::Binary32 => f64::from(max as f32),
        SolveRealFormat::Binary64 => max as f64,
    };
    let low = real(builder, low)?;
    let above = builder.compare(SolveCompareOperator::GreaterEqual, value, low, span)?;
    let below = if rounded < high {
        let max = real(builder, rounded)?;
        builder.compare(SolveCompareOperator::LessEqual, value, max, span)?
    } else {
        let high = real(builder, high)?;
        builder.compare(SolveCompareOperator::Less, value, high, span)?
    };
    let in_domain = builder.binary(SolveBinaryOperator::And, above, below, span)?;
    let zero = real(builder, 0.0)?;
    let safe = builder.select(in_domain, truncated, zero, span)?;
    let result = builder.convert(SolveConversionOperator::RealToIntegerTowardZero, safe, span)?;
    let out_of_domain = builder.unary(SolveUnaryOperator::Not, in_domain, span)?;
    let finite = builder.unary(SolveUnaryOperator::Not, nan, span)?;
    let overflow = builder.binary(SolveBinaryOperator::And, finite, out_of_domain, span)?;
    raise(builder, scope, env, NAN_SIGNAL, nan, span)?;
    raise(builder, scope, env, OVERFLOW_SIGNAL, overflow, span)?;
    Ok(result)
}

/// OR `condition` into the status bit of `signal` (an index into `SIGNALS`).
pub(super) fn raise<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    scope: &MethodScope<'_>,
    env: &mut Env<'p>,
    signal: usize,
    condition: ProgramRegister<'p>,
    span: Span,
) -> Result<(), SolveProgramConstructionError> {
    scope.raised.borrow_mut().insert(signal);
    let status = VarId::Block(scope.scope.status[signal]);
    let raised = env.read(builder, scope, status, span)?;
    let raised = builder.binary(SolveBinaryOperator::Or, raised, condition, span)?;
    env.write(builder, scope, status, raised, span)
}

fn lower_binary<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    scope: &MethodScope<'_>,
    env: &mut Env<'p>,
    op: BinaryOp,
    lhs: ProgramRegister<'p>,
    rhs: ProgramRegister<'p>,
    span: Span,
) -> Result<ProgramRegister<'p>, SolveProgramConstructionError> {
    let mut compare = |operator| lower_compare(builder, scope, env, operator, lhs, rhs, span);
    // `None` is division, whose operator the operand type decides below.
    let arithmetic = match op {
        BinaryOp::Lt => return compare(SolveCompareOperator::Less),
        BinaryOp::Gt => return compare(SolveCompareOperator::Greater),
        BinaryOp::Le => return compare(SolveCompareOperator::LessEqual),
        BinaryOp::Ge => return compare(SolveCompareOperator::GreaterEqual),
        BinaryOp::Eq => return compare(SolveCompareOperator::Equal),
        BinaryOp::Ne => return compare(SolveCompareOperator::NotEqual),
        BinaryOp::Add => Some(SolveBinaryOperator::Add),
        BinaryOp::Sub => Some(SolveBinaryOperator::Subtract),
        BinaryOp::Mul => Some(SolveBinaryOperator::Multiply),
        BinaryOp::Div => None,
        BinaryOp::Pow => Some(SolveBinaryOperator::Power),
        BinaryOp::And => Some(SolveBinaryOperator::And),
        BinaryOp::Or => Some(SolveBinaryOperator::Or),
    };
    let (lhs, rhs) = broadcast_scalar(builder, lhs, rhs, span)?;
    let real = matches!(
        builder.value_type_of(lhs, span)?.element_type(),
        SolveScalarType::Real { .. }
    );
    // MLS/GALEC Integer division truncates toward zero and faults on a zero
    // divisor or an unrepresentable quotient (SOLVE-C33).
    let operator = arithmetic.unwrap_or(if real {
        SolveBinaryOperator::Divide
    } else {
        SolveBinaryOperator::IntegerQuotient
    });
    builder.binary(operator, lhs, rhs, span)
}

/// GALEC arithmetic between an array and a scalar applies the scalar to every
/// element: fill it to the array's shape first.
fn broadcast_scalar<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    lhs: ProgramRegister<'p>,
    rhs: ProgramRegister<'p>,
    span: Span,
) -> Result<(ProgramRegister<'p>, ProgramRegister<'p>), SolveProgramConstructionError> {
    let lhs_dims = builder.value_type_of(lhs, span)?.dimensions().to_vec();
    let rhs_dims = builder.value_type_of(rhs, span)?.dimensions().to_vec();
    match (lhs_dims.is_empty(), rhs_dims.is_empty()) {
        (true, false) => Ok((builder.fill(lhs, rhs_dims, span)?, rhs)),
        (false, true) => Ok((lhs, builder.fill(rhs, lhs_dims, span)?)),
        _ => Ok((lhs, rhs)),
    }
}

/// A GALEC comparison: a Real NaN operand makes it false and raises NAN.
fn lower_compare<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    scope: &MethodScope<'_>,
    env: &mut Env<'p>,
    operator: SolveCompareOperator,
    lhs: ProgramRegister<'p>,
    rhs: ProgramRegister<'p>,
    span: Span,
) -> Result<ProgramRegister<'p>, SolveProgramConstructionError> {
    let result = builder.compare(operator, lhs, rhs, span)?;
    let real = matches!(
        builder.value_type_of(lhs, span)?.element_type(),
        SolveScalarType::Real { .. }
    );
    if !real {
        return Ok(result);
    }
    let lhs_nan = builder.compare(SolveCompareOperator::NotEqual, lhs, lhs, span)?;
    let rhs_nan = builder.compare(SolveCompareOperator::NotEqual, rhs, rhs, span)?;
    let nan = builder.binary(SolveBinaryOperator::Or, lhs_nan, rhs_nan, span)?;
    raise(builder, scope, env, NAN_SIGNAL, nan, span)?;
    if operator == SolveCompareOperator::NotEqual {
        // IEEE `!=` is true on NaN; GALEC `<>` is false.
        let ordered = builder.unary(SolveUnaryOperator::Not, nan, span)?;
        return builder.binary(SolveBinaryOperator::And, result, ordered, span);
    }
    Ok(result)
}
