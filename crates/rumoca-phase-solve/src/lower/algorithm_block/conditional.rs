//! Lower checked algorithm conditionals and carry each guard’s status writes.

use super::expressions::lower_lazy_select;
use super::*;
use rumoca_ir_solve::SolveGuardOutputs;

/// Lower an `if`/`elseif`/`else` chain SSA-style.
pub(super) fn lower_if<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    scope: &MethodScope<'_>,
    env: &mut Env<'p>,
    branches: &[IfBranch],
    else_body: Option<&[Spanned<Statement>]>,
    span: Span,
) -> Result<(), SolveProgramConstructionError> {
    let Some((first, rest)) = branches.split_first() else {
        return match else_body {
            Some(body) => lower_statements(builder, scope, env, body),
            None => Ok(()),
        };
    };
    let Condition::Expression(condition) = &first.condition else {
        return Err(SolveProgramConstructionError::InvalidRegion { provenance: span });
    };
    let condition = lower_expression(builder, scope, env, condition, span)?;
    let true_body = Body::Statements(&first.body);
    let false_body = else_body.map_or(Body::Empty, Body::Statements);
    lower_conditional(
        builder,
        scope,
        env,
        condition,
        (&true_body, rest, &false_body),
        span,
    )
}

/// One `conditional` over an evaluated `condition`: the true region, one
/// guarded arm per `elseif` and the final `else`, as one Solve operation.
///
/// Each `elseif` condition is lowered in its arm's guard region, entered
/// only when every earlier test failed. The guard returns the condition and
/// every capture as it leaves them, comparison status bits included, and
/// the regions after it read that tuple.
fn lower_conditional<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    scope: &MethodScope<'_>,
    env: &mut Env<'p>,
    condition: ProgramRegister<'p>,
    (true_body, else_ifs, false_body): (&Body<'_>, &[IfBranch], &Body<'_>),
    span: Span,
) -> Result<(), SolveProgramConstructionError> {
    // Status bits are written by comparisons inside any region, so they are
    // always carried.
    let mut assigned = BTreeSet::new();
    let mut read = BTreeSet::new();
    true_body.effects(scope, &mut assigned, &mut read);
    chain_effects(scope, else_ifs, None, &mut assigned, &mut read);
    false_body.effects(scope, &mut assigned, &mut read);
    assigned.extend(scope.scope.status.iter().map(|&index| VarId::Block(index)));
    read.extend(scope.scope.status.iter().map(|&index| VarId::Block(index)));
    let captures = read
        .union(&assigned)
        .copied()
        .filter(|&id| env.available(scope, id))
        .collect::<Vec<_>>();
    let mut capture_values = Vec::with_capacity(captures.len());
    for &id in &captures {
        capture_values.push(env.read(builder, scope, id, span)?);
    }
    let outputs = assigned.iter().copied().collect::<Vec<_>>();
    let output_types = outputs
        .iter()
        .map(|&id| scope.variable(id).value_type.clone())
        .collect::<Vec<_>>();
    let definite_true = else_ifs
        .iter()
        .map(|branch| definite_writes(scope, &branch.body))
        .fold(true_body.definite(scope), |acc, set| {
            acc.intersection(&set).copied().collect()
        });
    let definite_false = false_body.definite(scope);
    let rebinds = status_positions(scope, &captures);
    let arms = else_ifs
        .iter()
        .map(|branch| {
            let Condition::Expression(test) = &branch.condition else {
                return Err(SolveProgramConstructionError::InvalidRegion { provenance: span });
            };
            let body = Body::Statements(&branch.body);
            builder.conditional_arm(
                &capture_values,
                &rebinds,
                output_types.clone(),
                span,
                |region, inputs, region_outputs| {
                    lower_guard(region, scope, &captures, inputs, region_outputs, test, span)
                },
                |region, inputs, region_outputs| {
                    lower_branch(
                        region,
                        scope,
                        (&captures, &outputs),
                        inputs,
                        region_outputs,
                        &body,
                        span,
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
        |region, inputs, region_outputs| {
            lower_branch(
                region,
                scope,
                (&captures, &outputs),
                inputs,
                region_outputs,
                true_body,
                span,
            )
        },
        |region, inputs, region_outputs| {
            lower_branch(
                region,
                scope,
                (&captures, &outputs),
                inputs,
                region_outputs,
                false_body,
                span,
            )
        },
    )?;
    for (&id, value) in outputs.iter().zip(results) {
        if let Some(slot) = env.slot(scope, id) {
            builder.store(slot, value, span)?;
        }
        env.values.insert(id, value);
    }
    env.definite
        .extend(definite_true.intersection(&definite_false).copied());
    Ok(())
}

/// A top-level `if` lowered split (see [`lower_if_split`]), recording what
/// it definitely writes.
pub(super) fn lower_top_level_split<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    scope: &MethodScope<'_>,
    env: &mut Env<'p>,
    if_statement: &IfStatement,
    span: Span,
) -> Result<(), SolveProgramConstructionError> {
    lower_if_split(builder, scope, env, if_statement, None, span)?;
    env.definite.extend(
        Body::Chain(&if_statement.branches, if_statement.else_body.as_deref()).definite(scope),
    );
    Ok(())
}

/// A top-level `if` chain under an optional enclosing `guard`: each condition
/// is evaluated once, only where no earlier branch was taken, and each body
/// statement runs in its own region guarded by its branch.
fn lower_if_split<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    scope: &MethodScope<'_>,
    env: &mut Env<'p>,
    if_statement: &IfStatement,
    guard: Option<ProgramRegister<'p>>,
    span: Span,
) -> Result<(), SolveProgramConstructionError> {
    // Where no earlier branch was taken (within `guard`).
    let mut remaining = guard;
    for branch in &if_statement.branches {
        let Condition::Expression(condition) = &branch.condition else {
            return Err(SolveProgramConstructionError::InvalidRegion { provenance: span });
        };
        let value = match remaining {
            None => lower_expression(builder, scope, env, condition, span)?,
            Some(remaining) => lower_lazy_select(
                builder,
                scope,
                env,
                remaining,
                condition,
                &[],
                &Expression::Bool(false),
                span,
            )?,
        };
        let taken = match remaining {
            None => value,
            Some(remaining) => builder.binary(SolveBinaryOperator::And, remaining, value, span)?,
        };
        lower_guarded_statements(builder, scope, env, taken, &branch.body)?;
        let not_taken = builder.unary(SolveUnaryOperator::Not, value, span)?;
        remaining = Some(match remaining {
            None => not_taken,
            Some(remaining) => {
                builder.binary(SolveBinaryOperator::And, remaining, not_taken, span)?
            }
        });
    }
    if let (Some(body), Some(remaining)) = (&if_statement.else_body, remaining) {
        lower_guarded_statements(builder, scope, env, remaining, body)?;
    }
    Ok(())
}

fn lower_guarded_statements<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    scope: &MethodScope<'_>,
    env: &mut Env<'p>,
    guard: ProgramRegister<'p>,
    statements: &[Spanned<Statement>],
) -> Result<(), SolveProgramConstructionError> {
    for statement in statements {
        if let Statement::If(nested) = &statement.node {
            lower_if_split(builder, scope, env, nested, Some(guard), statement.span)?;
            continue;
        }
        let body = Body::Statements(std::slice::from_ref(statement));
        lower_conditional(
            builder,
            scope,
            env,
            guard,
            (&body, &[], &Body::Empty),
            statement.span,
        )?;
    }
    Ok(())
}

/// The capture positions an `elseif` guard rebinds: the status signals, the
/// only captures a condition writes (its comparisons raise them). Every chain
/// carries all of them (see [`lower_conditional`]).
pub(super) fn status_positions(scope: &MethodScope<'_>, captures: &[VarId]) -> Vec<usize> {
    captures
        .iter()
        .enumerate()
        .filter(|&(_, &id)| {
            scope
                .scope
                .status
                .iter()
                .any(|&index| VarId::Block(index) == id)
        })
        .map(|(position, _)| position)
        .collect()
}

/// The guard region of an `elseif` arm: the arm's condition over the tuple
/// it is entered with. It rebinds every status capture its contract declares
/// (see [`status_positions`]) to the value the condition leaves, for the
/// regions after it; any other capture it changed is refused.
pub(super) fn lower_guard<'r>(
    region: &mut TypedProgramBuilder<'r>,
    scope: &MethodScope<'_>,
    captures: &[VarId],
    inputs: &[ProgramSlot<'r>],
    guard_outputs: &mut SolveGuardOutputs<'r>,
    test: &Expression,
    span: Span,
) -> Result<(), SolveProgramConstructionError> {
    let mut env = Env {
        values: BTreeMap::new(),
        slots: None,
        definite: BTreeSet::new(),
    };
    let mut entered = Vec::with_capacity(captures.len());
    for (&id, &input) in captures.iter().zip(inputs) {
        let value = region.load(input, span)?;
        env.values.insert(id, value);
        entered.push(value);
    }
    let taken = lower_expression(region, scope, &mut env, test, span)?;
    guard_outputs.decide(region, taken, span)?;
    for (position, (&id, &entered)) in captures.iter().zip(&entered).enumerate() {
        let value = env
            .values
            .get(&id)
            .copied()
            .ok_or(SolveProgramConstructionError::UninitializedSlot { provenance: span })?;
        if guard_outputs.positions().binary_search(&position).is_ok() {
            guard_outputs.rebind(region, position, value, span)?;
        } else if value != entered {
            return Err(SolveProgramConstructionError::InvalidRegion { provenance: span });
        }
    }
    Ok(())
}

fn lower_branch<'r>(
    region: &mut TypedProgramBuilder<'r>,
    scope: &MethodScope<'_>,
    (captures, outputs): (&[VarId], &[VarId]),
    inputs: &[ProgramSlot<'r>],
    region_outputs: &[ProgramSlot<'r>],
    body: &Body<'_>,
    span: Span,
) -> Result<(), SolveProgramConstructionError> {
    let mut env = Env {
        values: BTreeMap::new(),
        slots: None,
        definite: BTreeSet::new(),
    };
    for (&id, &input) in captures.iter().zip(inputs) {
        let value = region.load(input, span)?;
        env.values.insert(id, value);
    }
    match body {
        Body::Empty => {}
        Body::Statements(statements) => lower_statements(region, scope, &mut env, statements)?,
        Body::Chain(branches, else_body) => {
            lower_if(region, scope, &mut env, branches, *else_body, span)?;
        }
    }
    for (&id, &output) in outputs.iter().zip(region_outputs) {
        let value = env
            .values
            .get(&id)
            .copied()
            .ok_or(SolveProgramConstructionError::UninitializedSlot { provenance: span })?;
        region.store(output, value, span)?;
    }
    Ok(())
}
