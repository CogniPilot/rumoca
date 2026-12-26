use super::*;

/// The evidence one `when` chain is validated against.
///
/// The two role maps are the point of this struct and they are **not**
/// interchangeable:
///
/// * `roles` is the *coordinate* plan. It answers the ownership questions —
///   may this name be assigned, is it a state, does it own a clock, is this
///   `previous(...)` operand a clocked coordinate.
/// * `expression_roles` is that plan plus the values a name may denote without
///   being a coordinate: the enumeration literals of
///   `Model::enum_literal_ordinals` (MLS §4.9.5) and the record aggregates. It
///   is the map every expression *read* inside the chain resolves against.
///
/// Reads used to resolve against the coordinate plan, which is why
/// `mode = Mode.Armed` inside a `when` was rejected as an unresolved Flat
/// reference (`ED008`) while the identical literal in a plain equation
/// resolved: `validate_model_expressions` already used the expression roles.
#[derive(Clone, Copy)]
struct WhenScope<'a> {
    flat: &'a flat::Model,
    roles: &'a HashMap<VarName, PlannedRole>,
    expression_roles: &'a HashMap<VarName, PlannedRole>,
    states: &'a HashSet<VarName>,
    constants: &'a EvalContext,
    /// The exact literal-name and enumeration-declaration evidence, so a name
    /// that merely spells like a cataloged literal without its enumeration's
    /// declaration identity stays unresolved here too.
    model_values: &'a ShapeEnvironment,
}

pub(super) fn validate_when_chains(
    flat: &flat::Model,
    roles: &HashMap<VarName, PlannedRole>,
    expression_roles: &HashMap<VarName, PlannedRole>,
    states: &HashSet<VarName>,
    constants: &EvalContext,
    model_values: &ShapeEnvironment,
    sample_lattices: &mut Vec<(Span, PeriodicClockSchedule)>,
) -> Result<(), ToDaeError> {
    let scope = WhenScope {
        flat,
        roles,
        expression_roles,
        states,
        constants,
        model_values,
    };
    for chain in &flat.when_chains {
        for branch in chain.branches() {
            // A when-clause's own activation condition is evaluated to decide
            // whether the event happens, so it is not yet inside the event it
            // guards: `pre()` of a continuous coordinate has no left limit to
            // read there. OMC rejects the shape for the same reason
            // ("Argument 1 of pre must be a discrete expression").
            validate_condition_expression(
                flat,
                &branch.condition,
                scope.expression_roles,
                scope.states,
                scope.constants,
                sample_lattices,
                scope.model_values,
            )?;
            // MLS §16.5.1: a branch is clocked when it names a `Clock`
            // coordinate or uses the inferred-clock constructor `Clock()`; the
            // clock-domain analysis proves the inferred branch's owner.
            let clocked = matches!(
                &branch.condition,
                Expression::VarRef { name, .. }
                    if matches!(scope.roles.get(name.var_name()), Some(PlannedRole::Clock))
            ) || is_inferred_clock_condition(&branch.condition);
            validate_when_equations(&branch.equations, scope, sample_lattices, clocked)?;
        }
    }
    Ok(())
}

fn validate_when_equations(
    equations: &[flat::WhenEquation],
    scope: WhenScope<'_>,
    sample_lattices: &mut Vec<(Span, PeriodicClockSchedule)>,
    clocked: bool,
) -> Result<(), ToDaeError> {
    for equation in equations {
        match equation {
            flat::WhenEquation::Assign {
                target,
                value,
                span,
                ..
            } => validate_assignment(target, value, *span, scope, clocked)?,
            flat::WhenEquation::AssignElement {
                target,
                subscripts,
                value,
                span,
                ..
            } => {
                let selected =
                    when_elements::selected_target(scope.flat, target, subscripts, *span)?;
                validate_assignment(&selected.name, value, *span, scope, clocked)?;
            }
            flat::WhenEquation::Reinit {
                state, value, span, ..
            } => validate_reinitialization(state, value, *span, scope, clocked)?,
            flat::WhenEquation::Assert {
                condition,
                message,
                level,
                ..
            } => {
                validate_branch_condition(condition, scope, sample_lattices, clocked)?;
                validate_read(message, scope, clocked)?;
                if let Some(level) = level {
                    validate_read(level, scope, clocked)?;
                }
            }
            flat::WhenEquation::Terminate { message, .. } => {
                validate_read(message, scope, clocked)?;
            }
            flat::WhenEquation::Conditional {
                branches,
                else_branch,
                span,
                ..
            } => {
                validate_non_real_branch_targets(branches, else_branch, scope.roles, *span)?;
                for (condition, equations) in branches {
                    validate_branch_condition(condition, scope, sample_lattices, clocked)?;
                    validate_when_equations(equations, scope, sample_lattices, clocked)?;
                }
                if let Some(else_branch) = else_branch {
                    validate_when_equations(else_branch, scope, sample_lattices, clocked)?;
                }
            }
            // `analyze_when_function_calls` proves the receivers; the call
            // itself is read like any other when-body value.
            flat::WhenEquation::FunctionCallOutputs { function, .. } => {
                validate_clocked_temporal_expressions(scope.flat, function, scope.roles, clocked)?;
                validate_read(function, scope, clocked)?;
            }
        }
    }
    Ok(())
}

/// One expression the when body *reads*, resolved against the expression roles.
fn validate_read(
    expression: &Expression,
    scope: WhenScope<'_>,
    clocked: bool,
) -> Result<(), ToDaeError> {
    validate_when_expression(
        scope.flat,
        expression,
        scope.expression_roles,
        scope.states,
        clocked,
        scope.model_values,
    )
}

/// The guard of an if-equation or assertion written inside the when body. The
/// body has already activated when it is reached, so it keeps the body's
/// `pre()` rule — and, like every other read, the expression roles.
fn validate_branch_condition(
    condition: &Expression,
    scope: WhenScope<'_>,
    sample_lattices: &mut Vec<(Span, PeriodicClockSchedule)>,
    clocked: bool,
) -> Result<(), ToDaeError> {
    validate_condition_in_scope(
        ConditionScope {
            calls: scope.flat,
            roles: scope.expression_roles,
            states: scope.states,
            constants: scope.constants,
            when_clause: when_body_context(clocked),
            enumeration_literals: Some(scope.model_values),
        },
        condition,
        sample_lattices,
    )
}

fn validate_non_real_branch_targets(
    branches: &[(Expression, Vec<flat::WhenEquation>)],
    else_branch: &Option<Vec<flat::WhenEquation>>,
    roles: &HashMap<VarName, PlannedRole>,
    span: Span,
) -> Result<(), ToDaeError> {
    let expected = branches
        .first()
        .map(|(_, equations)| non_real_targets(equations, roles))
        .unwrap_or_default();
    if branches
        .iter()
        .skip(1)
        .map(|(_, equations)| non_real_targets(equations, roles))
        .chain(
            else_branch
                .iter()
                .map(|equations| non_real_targets(equations, roles)),
        )
        .all(|targets| targets == expected)
    {
        return Ok(());
    }
    Err(ToDaeError::discrete_solved_form_violation(
        "all branches of a non-Real if-equation must assign the same resolved coordinates",
        span,
    ))
}

fn non_real_targets(
    equations: &[flat::WhenEquation],
    roles: &HashMap<VarName, PlannedRole>,
) -> HashSet<VarName> {
    let mut targets = HashSet::new();
    for equation in equations {
        match equation {
            flat::WhenEquation::Assign { target, .. }
                if matches!(roles.get(target), Some(PlannedRole::DiscreteValue)) =>
            {
                targets.insert(target.clone());
            }
            flat::WhenEquation::FunctionCallOutputs { outputs, .. } => {
                targets.extend(
                    outputs
                        .iter()
                        .filter(|output| {
                            matches!(roles.get(*output), Some(PlannedRole::DiscreteValue))
                        })
                        .cloned(),
                );
            }
            flat::WhenEquation::Conditional {
                branches,
                else_branch,
                ..
            } => {
                for (_, equations) in branches {
                    targets.extend(non_real_targets(equations, roles));
                }
                if let Some(else_branch) = else_branch {
                    targets.extend(non_real_targets(else_branch, roles));
                }
            }
            flat::WhenEquation::Assign { .. }
            | flat::WhenEquation::AssignElement { .. }
            | flat::WhenEquation::Reinit { .. }
            | flat::WhenEquation::Assert { .. }
            | flat::WhenEquation::Terminate { .. } => {}
        }
    }
    targets
}

fn validate_assignment(
    target: &VarName,
    value: &Expression,
    span: Span,
    scope: WhenScope<'_>,
    clocked: bool,
) -> Result<(), ToDaeError> {
    validate_discrete_target(target, span, scope)?;
    // `previous(...)` names a coordinate, so its operand is proven against the
    // coordinate plan, not the expression catalog.
    validate_clocked_temporal_expressions(scope.flat, value, scope.roles, clocked)?;
    validate_read(value, scope, clocked)
}

/// An event assignment, including each output of a multi-result call, defines
/// a discrete coordinate. An input of the simulated model gets its value from
/// outside the model, so an assignment to it is an invalid model, not an
/// unsupported one.
fn validate_discrete_target(
    target: &VarName,
    span: Span,
    scope: WhenScope<'_>,
) -> Result<(), ToDaeError> {
    match scope.roles.get(target) {
        Some(PlannedRole::DiscreteReal | PlannedRole::DiscreteValue) => Ok(()),
        Some(PlannedRole::Input) => {
            Err(ToDaeError::input_defined_by_model(target.to_string(), span))
        }
        _ => Err(ToDaeError::unsupported_flat(
            "when assignment",
            format!("`{target}` is not a discrete coordinate"),
            span,
        )),
    }
}

fn validate_clocked_temporal_expressions(
    calls: &dyn rumoca_core::CallResultTable,
    expression: &Expression,
    roles: &HashMap<VarName, PlannedRole>,
    clocked: bool,
) -> Result<(), ToDaeError> {
    if let Expression::BuiltinCall {
        function: BuiltinFunction::Previous,
        args,
        span,
    } = expression
    {
        if !clocked {
            return Err(ToDaeError::unsupported_runtime_operator(
                "previous",
                "requires an owning clocked when-clause",
                *span,
            ));
        }
        let [argument] = args.as_slice() else {
            return Err(ToDaeError::unsupported_runtime_operator(
                "previous",
                "requires exactly one coordinate operand",
                *span,
            ));
        };
        let Some((coordinate, _)) = derivative_reference(argument) else {
            return Err(ToDaeError::unsupported_runtime_operator(
                "previous",
                "requires a direct component expression",
                *span,
            ));
        };
        if !matches!(
            roles.get(coordinate.var_name()),
            Some(PlannedRole::DiscreteReal | PlannedRole::DiscreteValue)
        ) {
            return Err(ToDaeError::unsupported_runtime_operator(
                "previous",
                "requires a clocked discrete coordinate",
                *span,
            ));
        }
        return Ok(());
    }
    for child in expression_children(calls, expression) {
        validate_clocked_temporal_expressions(calls, child, roles, clocked)?;
    }
    Ok(())
}

/// MLS §8.3.6 `reinit(x, expr)`.
///
/// The value expression is evaluated at the event instant, so `pre(x)` inside
/// it is the ordinary left limit `x(t^pre)` and lowers through the same
/// event-entry lane as every other continuous `pre()` read. It used to be
/// rewritten to a plain `x` here, which read the wrong value once the lane
/// existed and turned `reinit(x, pre(x) + 1)` into the unsolvable
/// `reinit(x, x + 1)`.
fn validate_reinitialization(
    state: &VarName,
    value: &Expression,
    span: Span,
    scope: WhenScope<'_>,
    clocked: bool,
) -> Result<(), ToDaeError> {
    if !matches!(scope.roles.get(state), Some(PlannedRole::State)) {
        return Err(ToDaeError::reinit_non_state(state.as_str(), span));
    }
    validate_read(value, scope, clocked)
}
