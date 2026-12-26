use super::*;

/// Validate a condition evaluated in continuous context: a when-clause's own
/// activation condition or an equation-section assertion condition (MLS §8.3.7).
///
/// A when-clause condition decides whether the event happens, so it is not yet
/// inside that event, and an assertion is checked along the continuous
/// trajectory: both keep [`PreContext::Continuous`]'s `pre()` rule. Both read
/// enumeration literals through the literal catalog, so they may compare
/// against `E.lit` (MLS §4.9.5) the same way a plain equation may.
pub(super) fn validate_condition_expression(
    calls: &dyn rumoca_core::CallResultTable,
    expression: &Expression,
    roles: &HashMap<VarName, PlannedRole>,
    states: &HashSet<VarName>,
    constants: &EvalContext,
    sample_lattices: &mut Vec<(Span, PeriodicClockSchedule)>,
    enumeration_literals: &ShapeEnvironment,
) -> Result<(), ToDaeError> {
    validate_condition_in_scope(
        ConditionScope {
            calls,
            roles,
            states,
            constants,
            when_clause: PreContext::Continuous,
            enumeration_literals: Some(enumeration_literals),
        },
        expression,
        sample_lattices,
    )
}

/// What a condition is validated against: the reads it may make, the `pre()`
/// rule of where it is evaluated, and the literal catalog it compares with.
///
/// A guard of an if-equation or assertion inside a when-clause *body* is
/// reached only after the clause has activated, so MLS §3.7.5 admits `pre()` of
/// a continuous coordinate in it (`when_body_context`); the clause's own
/// activation condition keeps the continuous rule
/// ([`validate_condition_expression`]).
#[derive(Clone, Copy)]
pub(super) struct ConditionScope<'a> {
    pub(super) calls: &'a dyn rumoca_core::CallResultTable,
    pub(super) roles: &'a HashMap<VarName, PlannedRole>,
    pub(super) states: &'a HashSet<VarName>,
    pub(super) constants: &'a EvalContext,
    pub(super) when_clause: PreContext,
    pub(super) enumeration_literals: Option<&'a ShapeEnvironment>,
}

pub(super) fn validate_condition_in_scope(
    scope: ConditionScope<'_>,
    expression: &Expression,
    sample_lattices: &mut Vec<(Span, PeriodicClockSchedule)>,
) -> Result<(), ToDaeError> {
    let ConditionScope {
        calls,
        roles,
        states,
        constants,
        when_clause,
        enumeration_literals,
    } = scope;
    match expression {
        Expression::BuiltinCall {
            function: BuiltinFunction::Initial,
            args,
            span,
        } => {
            if args.is_empty() {
                Ok(())
            } else {
                Err(ToDaeError::unsupported_runtime_operator(
                    "initial",
                    "initial() takes no arguments",
                    *span,
                ))
            }
        }
        Expression::BuiltinCall {
            function: BuiltinFunction::Sample,
            args,
            span,
        } => {
            let schedule = evaluate_sample_schedule(args, constants, *span)?;
            if !sample_lattices
                .iter()
                .any(|(existing, _)| *existing == *span)
            {
                sample_lattices.push((*span, schedule));
            }
            Ok(())
        }
        Expression::Unary {
            op: OpUnary::Not,
            rhs,
            ..
        } => validate_condition_in_scope(scope, rhs, sample_lattices),
        Expression::Binary {
            op: OpBinary::And | OpBinary::Or,
            lhs,
            rhs,
            ..
        } => {
            validate_condition_in_scope(scope, lhs, sample_lattices)?;
            validate_condition_in_scope(scope, rhs, sample_lattices)
        }
        // MLS §8.5 states the vector form as one of the two ways to enable a
        // `when` during initialization — "`when initial() then` or
        // `when {…, initial(), …} then`" — and `lower_vector_condition` lowers
        // each element through the same condition tree as a scalar activation.
        // Validating the elements as plain expressions instead would reject
        // that spelling of `initial()`, and would let a `sample(...)` element
        // reach lowering with no collected clock lattice.
        Expression::Array { elements, .. } => {
            for element in elements {
                validate_condition_in_scope(scope, element, sample_lattices)?;
            }
            Ok(())
        }
        _ => validate_expression_in_context_with_literals(
            calls,
            expression,
            roles,
            states,
            when_clause,
            enumeration_literals,
        ),
    }
}

pub(super) fn validate_algorithm_condition(
    calls: &dyn rumoca_core::CallResultTable,
    expression: &Expression,
    roles: &HashMap<VarName, PlannedRole>,
    states: &HashSet<VarName>,
    constants: &EvalContext,
    sample_lattices: &mut Vec<(Span, PeriodicClockSchedule)>,
) -> Result<(), ToDaeError> {
    match expression {
        Expression::BuiltinCall {
            function: BuiltinFunction::Sample,
            args,
            span,
        } => {
            let schedule = evaluate_sample_schedule(args, constants, *span)?;
            if !sample_lattices
                .iter()
                .any(|(existing, _)| *existing == *span)
            {
                sample_lattices.push((*span, schedule));
            }
            Ok(())
        }
        Expression::Unary {
            op: OpUnary::Not,
            rhs,
            ..
        } => validate_algorithm_condition(calls, rhs, roles, states, constants, sample_lattices),
        Expression::Binary {
            op: OpBinary::And | OpBinary::Or,
            lhs,
            rhs,
            ..
        } => {
            validate_algorithm_condition(calls, lhs, roles, states, constants, sample_lattices)?;
            validate_algorithm_condition(calls, rhs, roles, states, constants, sample_lattices)
        }
        // Same MLS §8.5 vector activation, reached through `lower_algorithm_when`.
        Expression::Array { elements, .. } => {
            for element in elements {
                validate_algorithm_condition(
                    calls,
                    element,
                    roles,
                    states,
                    constants,
                    sample_lattices,
                )?;
            }
            Ok(())
        }
        _ => validate_expression(calls, expression, roles, states),
    }
}

pub(super) fn evaluate_sample_schedule(
    arguments: &[Expression],
    constants: &EvalContext,
    span: Span,
) -> Result<rumoca_core::PeriodicClockSchedule, ToDaeError> {
    let [start, interval] = arguments else {
        return Err(ToDaeError::unsupported_runtime_operator(
            "sample",
            "sample(start, interval) requires exactly two scalar parameter arguments",
            span,
        ));
    };
    let start_result = evaluate_clock_seconds(start, constants, "sample start", span);
    let (start, anchor) = match start_result {
        Ok(start) => (start, rumoca_core::ClockPhaseAnchor::Absolute),
        Err(error) => match affine_start_instant_coefficients(start, constants) {
            Some((slope, offset)) if slope == 1.0 && offset.is_finite() => {
                (offset, rumoca_core::ClockPhaseAnchor::SimulationStart)
            }
            _ => return Err(error),
        },
    };
    let interval = evaluate_clock_seconds(interval, constants, "sample interval", span)?;
    let phase = ClockRational::from_seconds(start).map_err(|error| {
        ToDaeError::unsupported_runtime_operator("sample", error.to_string(), span)
    })?;
    let period = ClockRational::from_seconds(interval).map_err(|error| {
        ToDaeError::unsupported_runtime_operator("sample", error.to_string(), span)
    })?;
    let lattice = ClockLattice::new(period, phase).map_err(|error| {
        ToDaeError::unsupported_runtime_operator("sample", error.to_string(), span)
    })?;
    let schedule = match anchor {
        rumoca_core::ClockPhaseAnchor::Absolute => {
            rumoca_core::PeriodicClockSchedule::absolute(lattice)
        }
        rumoca_core::ClockPhaseAnchor::SimulationStart => {
            rumoca_core::PeriodicClockSchedule::simulation_start_relative(lattice)
        }
    };
    schedule.map_err(|error| {
        ToDaeError::unsupported_runtime_operator("sample", error.to_string(), span)
    })
}

/// `(slope, offset)` of an expression affine in the simulation start instant.
///
/// Only parameters already proved to be initialized directly from `time` are
/// variables of this affine form. Every other leaf must evaluate as a finite
/// translation-time scalar, so the result cannot launder a general deferred
/// initialization value into a runtime schedule.
fn affine_start_instant_coefficients(
    expression: &Expression,
    constants: &EvalContext,
) -> Option<(f64, f64)> {
    if let Expression::VarRef {
        name, subscripts, ..
    } = expression
        && subscripts.is_empty()
        && constants.deferred_parameter(name.as_str())
            == Some(rumoca_eval_flat::constant::DeferredParameterSource::StartInstant)
    {
        return Some((1.0, 0.0));
    }
    if let Ok(value) = eval_expr(expression, constants)
        && let Some(value) = value.to_real()
        && value.is_finite()
    {
        return Some((0.0, value));
    }
    match expression {
        Expression::Unary {
            op: OpUnary::Minus,
            rhs,
            ..
        } => affine_start_instant_coefficients(rhs, constants)
            .map(|(slope, offset)| (-slope, -offset)),
        Expression::Unary {
            op: OpUnary::Plus,
            rhs,
            ..
        } => affine_start_instant_coefficients(rhs, constants),
        Expression::Binary {
            op: op @ (OpBinary::Add | OpBinary::Sub),
            lhs,
            rhs,
            ..
        } => {
            let (lhs_slope, lhs_offset) = affine_start_instant_coefficients(lhs, constants)?;
            let (rhs_slope, rhs_offset) = affine_start_instant_coefficients(rhs, constants)?;
            let sign = if matches!(op, OpBinary::Add) {
                1.0
            } else {
                -1.0
            };
            Some((lhs_slope + sign * rhs_slope, lhs_offset + sign * rhs_offset))
        }
        Expression::Binary {
            op: OpBinary::Mul,
            lhs,
            rhs,
            ..
        } => {
            let (lhs_slope, lhs_offset) = affine_start_instant_coefficients(lhs, constants)?;
            let (rhs_slope, rhs_offset) = affine_start_instant_coefficients(rhs, constants)?;
            if lhs_slope != 0.0 && rhs_slope != 0.0 {
                return None;
            }
            Some((
                lhs_slope * rhs_offset + rhs_slope * lhs_offset,
                lhs_offset * rhs_offset,
            ))
        }
        Expression::Binary {
            op: OpBinary::Div,
            lhs,
            rhs,
            ..
        } => {
            let (lhs_slope, lhs_offset) = affine_start_instant_coefficients(lhs, constants)?;
            let (rhs_slope, rhs_offset) = affine_start_instant_coefficients(rhs, constants)?;
            if rhs_slope != 0.0 || rhs_offset == 0.0 {
                return None;
            }
            Some((lhs_slope / rhs_offset, lhs_offset / rhs_offset))
        }
        _ => None,
    }
}

pub(super) fn evaluate_clock_seconds(
    expression: &Expression,
    constants: &EvalContext,
    owner: &'static str,
    span: Span,
) -> Result<f64, ToDaeError> {
    let value = eval_expr(expression, constants).map_err(|error| {
        ToDaeError::unsupported_runtime_operator(
            "sample",
            format!("{owner} is not parameter-evaluable: {error}"),
            span,
        )
    })?;
    value
        .to_real()
        .filter(|value| value.is_finite())
        .ok_or_else(|| {
            ToDaeError::unsupported_runtime_operator(
                "sample",
                format!("{owner} must evaluate to a finite scalar Real"),
                span,
            )
        })
}
