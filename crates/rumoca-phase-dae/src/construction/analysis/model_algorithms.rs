use super::*;

mod continuous_calls;
pub(super) use continuous_calls::analyze_continuous_calls;

pub(in crate::construction) enum ModelAlgorithmPlan {
    /// One total tuple assignment to continuous coordinates, with no sequential
    /// intermediate reads: the checked call owns all retained result ordinals.
    DeclarativeFunctionCall {
        receivers: Vec<Expression>,
        plan: MultiOutputEquationPlan,
    },
    Declarative {
        target: VarName,
    },
    TotalArrayDefinition {
        target: VarName,
        domain: StructuredIndexDomain,
        binder_spans: Vec<Span>,
    },
    SeparatedArraySum {
        array_target: VarName,
        scalar_target: VarName,
        domain: StructuredIndexDomain,
        binder_spans: Vec<Span>,
    },
    Event {
        tensor_loops: HashMap<Span, ModelEventTensorLoopPlan>,
        function_calls: HashMap<Span, ModelEventFunctionCallPlan>,
    },
    /// An algorithm of `assert` statements only: MLS §11.1.2 and §11.2.8.1 check it like
    /// the assert equations it states, one per statement.
    Assertions {
        assertions: Vec<flat::AssertEquation>,
    },
    /// An event algorithm whose continuous targets are each defined by one
    /// top-level assignment: every such assignment is its own declarative
    /// section and the rest is the event section (see
    /// `split_mixed_event_algorithm`).
    Sections {
        sections: Vec<(flat::Algorithm, ModelAlgorithmPlan)>,
    },
}

#[derive(Clone)]
pub(in crate::construction) struct ModelEventTensorLoopPlan {
    pub(in crate::construction) targets: Vec<VarName>,
    pub(in crate::construction) domain: StructuredIndexDomain,
    pub(in crate::construction) binder_spans: Vec<Span>,
}

pub(super) fn analyze_model_algorithm(
    flat: &flat::Model,
    algorithm: &flat::Algorithm,
    roles: &HashMap<VarName, PlannedRole>,
    shapes: &FunctionShapeAnalysis,
) -> Result<ModelAlgorithmPlan, ToDaeError> {
    let model_values = shapes.model_values();
    if let Some(assertions) = assertion_only_algorithm(flat, algorithm) {
        return Ok(ModelAlgorithmPlan::Assertions { assertions });
    }
    if let Some(sections) = split_algorithm_checks(flat, algorithm) {
        return analyze_algorithm_sections(flat, sections, roles, shapes);
    }
    let targets = model_algorithm_targets(flat, algorithm);
    if discrete_execution(flat, algorithm, &targets, roles).is_some() {
        if targets.iter().any(|target| {
            !matches!(
                roles[target],
                PlannedRole::DiscreteReal | PlannedRole::DiscreteValue
            )
        }) {
            let Some(sections) = split_mixed_event_algorithm(flat, algorithm, roles) else {
                return Err(ToDaeError::unsupported_algorithm(
                    "model",
                    "a mixed continuous/event algorithm requires one checked atomic owner",
                    algorithm.span,
                ));
            };
            return analyze_algorithm_sections(flat, sections, roles, shapes);
        }
        let mut tensor_loops = HashMap::new();
        analyze_event_tensor_loops(flat, &algorithm.statements, model_values, &mut tensor_loops)?;
        let mut function_calls = HashMap::new();
        analyze_event_function_calls(
            flat,
            &algorithm.statements,
            roles,
            shapes,
            &mut function_calls,
        )?;
        return Ok(ModelAlgorithmPlan::Event {
            tensor_loops,
            function_calls,
        });
    }
    if let Some(plan) = analyze_separated_array_sum(flat, algorithm, &targets, roles, model_values)?
    {
        return Ok(plan);
    }
    let [target] = targets.as_slice() else {
        return Err(ToDaeError::unsupported_algorithm(
            "model",
            "a multi-output algorithm requires one checked atomic vector-equation owner",
            algorithm.span,
        ));
    };
    let variable = &flat.variables[target];
    if !variable.dims.is_empty() {
        return analyze_total_array_definition(
            flat,
            algorithm,
            target,
            &variable.dims,
            model_values,
        );
    }
    if !is_declarative_role(roles[target]) {
        return Err(ToDaeError::unsupported_algorithm(
            "model",
            format!(
                "algorithm target `{target}` has non-computable role {:?}",
                roles[target]
            ),
            algorithm.span,
        ));
    }
    let assigned = validate_declarative_sequence(flat, &algorithm.statements, target, false)?;
    if !assigned {
        return Err(ToDaeError::unsupported_algorithm(
            "model",
            format!("algorithm does not define `{target}` on every control-flow path"),
            algorithm.span,
        ));
    }
    Ok(ModelAlgorithmPlan::Declarative {
        target: target.clone(),
    })
}

/// Without event control, one Always branch can publish the final SSA
/// values of several discrete targets. Require a definition to dominate
/// each read so that no target acquires implicit memory (MLS §11.1.2).
fn is_total_discrete_sequence(
    flat: &flat::Model,
    algorithm: &flat::Algorithm,
    targets: &[VarName],
    roles: &HashMap<VarName, PlannedRole>,
) -> bool {
    if targets.len() < 2
        || !targets.iter().all(|target| {
            matches!(roles.get(target), Some(PlannedRole::DiscreteValue))
                && flat.variables[target].dims.is_empty()
        })
    {
        return false;
    }
    let mut pending = targets.iter().cloned().collect::<HashSet<_>>();
    for statement in &algorithm.statements {
        let rumoca_core::Statement::Assignment { comp, value, .. } = statement else {
            return false;
        };
        if comp.parts().iter().any(|part| !part.subs.is_empty())
            || !uses_sequential_values(flat, value)
        {
            return false;
        }
        let mut reads = Vec::new();
        value.collect_var_refs(flat, &mut reads);
        if reads
            .iter()
            .any(|read| pending.iter().any(|target| names_overlap(read, target)))
        {
            return false;
        }
        pending.remove(&assignment_target(comp));
    }
    pending.is_empty()
}

/// Ordinary expressions read the reaching definitions. Explicit `pre`
/// selects the previous coordinate. Other temporal operators, notably
/// `edge` and `change`, can observe the final coordinate instead, and a
/// separate function body may have effects even if its result is overwritten.
pub(super) fn uses_sequential_values(flat: &flat::Model, expression: &Expression) -> bool {
    !expression.contains_subexpression(flat, |part| match part {
        Expression::BuiltinCall { function, .. } => {
            *function != BuiltinFunction::Pre
                && super::initial_algorithms::reads_history_or_clock(*function)
        }
        Expression::FunctionCall { .. } => true,
        _ => false,
    })
}

fn analyze_algorithm_sections(
    flat: &flat::Model,
    sections: Vec<flat::Algorithm>,
    roles: &HashMap<VarName, PlannedRole>,
    shapes: &FunctionShapeAnalysis,
) -> Result<ModelAlgorithmPlan, ToDaeError> {
    let sections = sections
        .into_iter()
        .map(|section| {
            analyze_model_algorithm(flat, &section, roles, shapes).map(|plan| (section, plan))
        })
        .collect::<Result<Vec<_>, _>>()?;
    Ok(ModelAlgorithmPlan::Sections { sections })
}

/// The assert equations of an algorithm whose statements only check (see
/// [`statement_checks`]), or `None` for any other algorithm.
fn assertion_only_algorithm(
    flat: &flat::Model,
    algorithm: &flat::Algorithm,
) -> Option<Vec<flat::AssertEquation>> {
    let origin = flat::EquationOrigin::Algorithm {
        component: algorithm.origin.clone(),
    };
    let mut assertions = Vec::new();
    for statement in &algorithm.statements {
        if !statement_checks(flat, statement, None, &origin, &mut assertions) {
            return None;
        }
    }
    (!assertions.is_empty()).then_some(assertions)
}

/// Collect the assertions of a statement that writes nothing: an `assert`, an
/// empty statement, or an `if` whose branches hold only such statements.
/// Returns `false` for any other statement.
///
/// A check inside branch `k` of an `if` chain runs when every earlier
/// condition is false and `c_k` holds (MLS §11.2.6), so it asserts its
/// condition under that branch guard ([`guard_condition`]), as initial
/// algorithms assert a guarded check too.
fn statement_checks(
    flat: &flat::Model,
    statement: &rumoca_core::Statement,
    guard: Option<&Expression>,
    origin: &flat::EquationOrigin,
    assertions: &mut Vec<flat::AssertEquation>,
) -> bool {
    if let Some(assertion) = assertion_call(flat, statement) {
        assertions.push(flat::AssertEquation::new(
            guard_condition(guard, assertion.condition.clone(), assertion.span),
            assertion.message.clone(),
            assertion.level.cloned(),
            assertion.span,
            origin.clone(),
        ));
        return true;
    }
    match statement {
        rumoca_core::Statement::Empty { .. } => true,
        rumoca_core::Statement::If {
            cond_blocks,
            else_block,
            span,
        } => {
            let mut unreached = Vec::with_capacity(cond_blocks.len());
            let branch_checks =
                |statements: &[rumoca_core::Statement],
                 reached: Vec<Expression>,
                 assertions: &mut Vec<flat::AssertEquation>| {
                    let branch_guard =
                        conjunction(guard.cloned().into_iter().chain(reached).collect(), *span);
                    statements.iter().all(|statement| {
                        statement_checks(flat, statement, branch_guard.as_ref(), origin, assertions)
                    })
                };
            for block in cond_blocks {
                let reached = unreached
                    .iter()
                    .cloned()
                    .chain([block.cond.clone()])
                    .collect();
                if !branch_checks(&block.stmts, reached, assertions) {
                    return false;
                }
                unreached.push(negate(&block.cond, *span));
            }
            else_block
                .as_deref()
                .is_none_or(|fallback| branch_checks(fallback, unreached, assertions))
        }
        _ => false,
    }
}

/// Split the checks of an algorithm from the statements that assign, when
/// the algorithm has both and no check, nor any `if` condition guarding one,
/// reads a value the algorithm writes.
///
/// Such a check reads the same values wherever it stands in the section, so
/// it is its own assertion section, and the assignments form the section that
/// defines the algorithm's targets. A check inside an `if` that also assigns
/// keeps its branch: the assertion section holds the same `if` chain with
/// only its checks (see [`split_statement_checks`]), so the check runs under
/// the same branch guard it had (MLS §11.2.6).
fn split_algorithm_checks(
    flat: &flat::Model,
    algorithm: &flat::Algorithm,
) -> Option<Vec<flat::Algorithm>> {
    let targets = model_algorithm_targets(flat, algorithm)
        .into_iter()
        .collect::<HashSet<_>>();
    let mut checks = Vec::new();
    let mut assigning = Vec::new();
    for statement in &algorithm.statements {
        let split = split_statement_checks(flat, statement);
        if let Some(check) = split.checks {
            let mut reads = Vec::new();
            collect_statement_reads(flat, &check, &mut reads);
            if reads.iter().any(|read| targets.contains(read)) {
                return None;
            }
            checks.push(check);
        }
        assigning.extend(split.rest);
    }
    if checks.is_empty() || assigning.is_empty() {
        return None;
    }
    Some(vec![
        flat::Algorithm::new(checks, algorithm.span, algorithm.origin.clone()),
        flat::Algorithm::new(assigning, algorithm.span, algorithm.origin.clone()),
    ])
}

/// One statement split into its checks and everything else.
struct SplitStatement {
    /// The statement's checks: an assertion, or an `if` with the same
    /// conditions whose branches hold only the checks its branches held.
    checks: Option<rumoca_core::Statement>,
    /// The statement without its checks, when anything else is left.
    rest: Option<rumoca_core::Statement>,
}

/// Split `statement` into its checks and the rest (see [`SplitStatement`]).
/// A check is an assertion at the top of the statement or anywhere in its
/// `if` branches; a statement of any other kind is all rest.
fn split_statement_checks(
    flat: &flat::Model,
    statement: &rumoca_core::Statement,
) -> SplitStatement {
    if assertion_call(flat, statement).is_some() {
        return SplitStatement {
            checks: Some(statement.clone()),
            rest: None,
        };
    }
    let rumoca_core::Statement::If {
        cond_blocks,
        else_block,
        span,
    } = statement
    else {
        return SplitStatement {
            checks: None,
            rest: Some(statement.clone()),
        };
    };
    let split_branch = |statements: &[rumoca_core::Statement]| {
        let (mut checks, mut rest) = (Vec::new(), Vec::new());
        for statement in statements {
            let split = split_statement_checks(flat, statement);
            checks.extend(split.checks);
            rest.extend(split.rest);
        }
        (checks, rest)
    };
    let (mut check_blocks, mut rest_blocks) = (Vec::new(), Vec::new());
    for block in cond_blocks {
        let (checks, rest) = split_branch(&block.stmts);
        check_blocks.push(rumoca_core::StatementBlock {
            cond: block.cond.clone(),
            stmts: checks,
        });
        rest_blocks.push(rumoca_core::StatementBlock {
            cond: block.cond.clone(),
            stmts: rest,
        });
    }
    let (check_else, rest_else) = match else_block.as_deref() {
        Some(fallback) => {
            let (checks, rest) = split_branch(fallback);
            (Some(checks), Some(rest))
        }
        None => (None, None),
    };
    let has_checks = check_blocks.iter().any(|block| !block.stmts.is_empty())
        || check_else.as_ref().is_some_and(|checks| !checks.is_empty());
    let has_rest = rest_blocks.iter().any(|block| !block.stmts.is_empty())
        || rest_else.as_ref().is_some_and(|rest| !rest.is_empty());
    let rebuild = |blocks, fallback: Option<Vec<_>>| rumoca_core::Statement::If {
        cond_blocks: blocks,
        else_block: fallback,
        span: *span,
    };
    SplitStatement {
        checks: has_checks.then(|| rebuild(check_blocks, check_else)),
        rest: (has_rest || !has_checks).then(|| rebuild(rest_blocks, rest_else)),
    }
}

fn analyze_event_tensor_loops(
    flat: &flat::Model,
    statements: &[rumoca_core::Statement],
    model_values: &ShapeEnvironment,
    plans: &mut HashMap<Span, ModelEventTensorLoopPlan>,
) -> Result<(), ToDaeError> {
    for statement in statements {
        match statement {
            rumoca_core::Statement::For { span, .. } => {
                let plan = analyze_event_tensor_loop(flat, statement, model_values)?;
                if plans.insert(*span, plan).is_some() {
                    return Err(ToDaeError::unsupported_algorithm(
                        "model",
                        "event tensor loops require distinct source owners",
                        *span,
                    ));
                }
            }
            rumoca_core::Statement::If {
                cond_blocks,
                else_block,
                ..
            } => {
                for block in cond_blocks {
                    analyze_event_tensor_loops(flat, &block.stmts, model_values, plans)?;
                }
                if let Some(fallback) = else_block {
                    analyze_event_tensor_loops(flat, fallback, model_values, plans)?;
                }
            }
            rumoca_core::Statement::When { blocks, .. } => {
                for block in blocks {
                    analyze_event_tensor_loops(flat, &block.stmts, model_values, plans)?;
                }
            }
            _ => {}
        }
    }
    Ok(())
}

fn analyze_event_tensor_loop(
    flat: &flat::Model,
    statement: &rumoca_core::Statement,
    model_values: &ShapeEnvironment,
) -> Result<ModelEventTensorLoopPlan, ToDaeError> {
    let rumoca_core::Statement::For {
        indices,
        equations,
        span,
    } = statement
    else {
        unreachable!("event tensor-loop analysis receives a for statement")
    };
    if equations.is_empty() {
        return Err(ToDaeError::unsupported_algorithm(
            "model",
            "an event tensor loop requires total element assignments",
            *span,
        ));
    }
    let mut targets = Vec::with_capacity(equations.len());
    let mut dimensions = None;
    for equation in equations {
        let rumoca_core::Statement::Assignment { comp, .. } = equation else {
            return Err(ToDaeError::unsupported_algorithm(
                "model",
                "an event tensor loop requires only total element assignments",
                required_statement_span(equation, "event tensor-loop statement")?,
            ));
        };
        let target = assignment_target(comp);
        if targets.contains(&target) {
            return Err(ToDaeError::unsupported_algorithm(
                "model",
                format!("event tensor loop assigns `{target}` more than once"),
                *span,
            ));
        }
        let target_dimensions = &flat.variables[&target].dims;
        validate_event_tensor_target(indices, comp, target_dimensions, model_values, *span)?;
        match &dimensions {
            Some(expected) if expected != target_dimensions => {
                return Err(ToDaeError::unsupported_algorithm(
                    "model",
                    "event tensor-loop targets must share one exact domain",
                    *span,
                ));
            }
            None => dimensions = Some(target_dimensions.clone()),
            _ => {}
        }
        targets.push(target);
    }
    let dimensions = dimensions.expect("a nonempty event tensor loop has one target shape");
    let (domain, binder_spans) = event_tensor_domain(indices, &dimensions, *span)?;
    let target_set = targets.iter().cloned().collect::<HashSet<_>>();
    let mut available = HashSet::new();
    for (target, equation) in targets.iter().zip(equations) {
        let rumoca_core::Statement::Assignment { comp, value, .. } = equation else {
            unreachable!("event tensor-loop grammar was checked above")
        };
        let subscripts = comp
            .parts()
            .last()
            .expect("event tensor-loop target is nonempty")
            .subs
            .as_slice();
        validate_tensor_target_reads(flat, value, &target_set, &available, subscripts)?;
        available.insert(target.clone());
    }
    Ok(ModelEventTensorLoopPlan {
        targets,
        domain,
        binder_spans,
    })
}

fn validate_event_tensor_target(
    indices: &[rumoca_core::ForIndex],
    component: &rumoca_core::ComponentReference,
    dimensions: &[i64],
    model_values: &ShapeEnvironment,
    span: Span,
) -> Result<(), ToDaeError> {
    let Some(part) = component.parts().last() else {
        return Err(ToDaeError::unsupported_algorithm(
            "model",
            "event tensor-loop assignment has no checked target",
            span,
        ));
    };
    if dimensions.is_empty()
        || indices.len() != dimensions.len()
        || part.subs.len() != dimensions.len()
    {
        return Err(ToDaeError::unsupported_algorithm(
            "model",
            "event tensor loop must cover every target axis exactly once",
            span,
        ));
    }
    for ((index, subscript), extent) in indices.iter().zip(&part.subs).zip(dimensions) {
        validate_total_axis(index, subscript, *extent, model_values)?;
    }
    Ok(())
}

fn event_tensor_domain(
    indices: &[rumoca_core::ForIndex],
    dimensions: &[i64],
    span: Span,
) -> Result<(StructuredIndexDomain, Vec<Span>), ToDaeError> {
    let mut binders = Vec::with_capacity(indices.len());
    let mut binder_spans = Vec::with_capacity(indices.len());
    for (ordinal, (index, extent)) in indices.iter().zip(dimensions).enumerate() {
        binders.push(StructuredIndexBinder {
            provenance: index.binder,
            id: ordinal,
            display_name: index.ident.clone(),
            lower: 1,
            upper: *extent,
            step: 1,
        });
        binder_spans.push(expression_span(&index.range)?);
    }
    let domain = StructuredIndexDomain { binders };
    domain.scalar_count().map_err(|error| {
        ToDaeError::unsupported_algorithm(
            "model",
            format!("event tensor-loop domain is not computable: {error}"),
            span,
        )
    })?;
    Ok((domain, binder_spans))
}

fn validate_tensor_target_reads(
    flat: &flat::Model,
    value: &Expression,
    targets: &HashSet<VarName>,
    available: &HashSet<VarName>,
    expected_subscripts: &[Subscript],
) -> Result<(), ToDaeError> {
    struct CurrentTargetRead<'target> {
        calls: rumoca_core::CallResultWalk<'target>,
        targets: &'target HashSet<VarName>,
        available: &'target HashSet<VarName>,
        expected_subscripts: &'target [Subscript],
        invalid: Option<(VarName, bool)>,
    }

    impl rumoca_core::ExpressionVisitor for CurrentTargetRead<'_> {
        fn visit_call_result(&mut self, id: rumoca_core::CallResultId) {
            if let Some(call) = self.calls.first_visit(id) {
                self.visit_expression(call);
            }
        }
        fn visit_var_ref(&mut self, name: &rumoca_core::Reference, subscripts: &[Subscript]) {
            if !self.targets.contains(name.var_name()) {
                self.walk_var_ref(name, subscripts);
                return;
            }
            let available = self.available.contains(name.var_name());
            let same_element = same_tensor_element(subscripts, self.expected_subscripts);
            if !available || !same_element {
                self.invalid = Some((name.var_name().clone(), available));
            }
            self.walk_var_ref(name, subscripts);
        }

        fn visit_builtin_call(&mut self, function: &BuiltinFunction, args: &[Expression]) {
            if matches!(function, BuiltinFunction::Pre | BuiltinFunction::Previous) {
                return;
            }
            self.walk_builtin_call(function, args);
        }
    }

    let mut proof = CurrentTargetRead {
        calls: rumoca_core::CallResultWalk::new(flat),
        targets,
        available,
        expected_subscripts,
        invalid: None,
    };
    rumoca_core::ExpressionVisitor::visit_expression(&mut proof, value);
    if let Some((target, available)) = proof.invalid {
        let detail = if available {
            "reads a different tensor element"
        } else {
            "reads itself or a later tensor target"
        };
        return Err(ToDaeError::unsupported_algorithm(
            "model",
            format!("event tensor loop {detail} through `{target}`"),
            expression_span(value)?,
        ));
    }
    Ok(())
}

fn same_tensor_element(actual: &[Subscript], expected: &[Subscript]) -> bool {
    actual.len() == expected.len()
        && actual
            .iter()
            .zip(expected)
            .all(|(actual, expected)| match (actual, expected) {
                (Subscript::Expr { expr: actual, .. }, Subscript::Expr { expr: expected, .. }) => {
                    rumoca_core::expressions_semantically_equal(actual, expected)
                }
                _ => false,
            })
}

fn analyze_separated_array_sum(
    flat: &flat::Model,
    algorithm: &flat::Algorithm,
    targets: &[VarName],
    roles: &HashMap<VarName, PlannedRole>,
    model_values: &ShapeEnvironment,
) -> Result<Option<ModelAlgorithmPlan>, ToDaeError> {
    let Some((array_target, scalar_target)) =
        separated_array_sum_targets(flat, algorithm, targets, roles)?
    else {
        return Ok(None);
    };
    let [
        rumoca_core::Statement::Assignment {
            comp: initial_target,
            value: initial,
            ..
        },
        rumoca_core::Statement::For {
            indices,
            equations,
            span,
        },
    ] = algorithm.statements.as_slice()
    else {
        return Ok(None);
    };
    let [
        rumoca_core::Statement::Assignment {
            comp: array_component,
            value: element,
            ..
        },
        rumoca_core::Statement::Assignment {
            comp: update_target,
            value: update,
            ..
        },
    ] = equations.as_slice()
    else {
        return Ok(None);
    };
    if assignment_target(initial_target) != *scalar_target
        || !is_zero(initial)
        || assignment_target(array_component) != *array_target
        || assignment_target(update_target) != *scalar_target
    {
        return Ok(None);
    }
    let Some(subscripts) = array_component
        .parts()
        .last()
        .map(|part| part.subs.as_slice())
    else {
        return Ok(None);
    };
    let dimensions = &flat.variables[array_target].dims;
    if indices.len() != dimensions.len() || subscripts.len() != dimensions.len() {
        return Ok(None);
    }
    let mut binders = Vec::with_capacity(indices.len());
    let mut binder_spans = Vec::with_capacity(indices.len());
    for (ordinal, ((index, subscript), extent)) in
        indices.iter().zip(subscripts).zip(dimensions).enumerate()
    {
        validate_total_axis(index, subscript, *extent, model_values)?;
        let range_span = expression_span(&index.range)?;
        binders.push(StructuredIndexBinder {
            provenance: index.binder,
            id: ordinal,
            display_name: index.ident.clone(),
            lower: 1,
            upper: *extent,
            step: 1,
        });
        binder_spans.push(range_span);
    }
    reject_read_before_definition(flat, element, array_target, false)?;
    reject_read_before_definition(flat, element, scalar_target, false)?;
    if !is_additive_element_update(update, scalar_target, array_target, subscripts) {
        return Ok(None);
    }
    let domain = StructuredIndexDomain { binders };
    domain.scalar_count().map_err(|error| {
        ToDaeError::unsupported_algorithm(
            "model",
            format!("separated array-reduction domain is not computable: {error}"),
            *span,
        )
    })?;
    Ok(Some(ModelAlgorithmPlan::SeparatedArraySum {
        array_target: array_target.clone(),
        scalar_target: scalar_target.clone(),
        domain,
        binder_spans,
    }))
}

fn separated_array_sum_targets<'targets>(
    flat: &flat::Model,
    algorithm: &flat::Algorithm,
    targets: &'targets [VarName],
    roles: &HashMap<VarName, PlannedRole>,
) -> Result<Option<(&'targets VarName, &'targets VarName)>, ToDaeError> {
    let [first, second] = targets else {
        return Ok(None);
    };
    let targets = match (
        flat.variables[first].dims.is_empty(),
        flat.variables[second].dims.is_empty(),
    ) {
        (false, true) => (first, second),
        (true, false) => (second, first),
        _ => return Ok(None),
    };
    if !is_declarative_role(roles[targets.0]) || !is_declarative_role(roles[targets.1]) {
        return Err(ToDaeError::unsupported_algorithm(
            "model",
            "separated array reduction has a non-computable target role",
            algorithm.span,
        ));
    }
    Ok(Some(targets))
}

fn is_declarative_role(role: PlannedRole) -> bool {
    matches!(
        role,
        PlannedRole::Algebraic
            | PlannedRole::Output
            | PlannedRole::DiscreteReal
            | PlannedRole::DiscreteValue
    )
}

fn is_zero(expression: &Expression) -> bool {
    matches!(
        expression,
        Expression::Literal {
            value: Literal::Integer(0) | Literal::Real(0.0),
            ..
        }
    )
}

fn is_additive_element_update(
    expression: &Expression,
    scalar_target: &VarName,
    array_target: &VarName,
    expected_subscripts: &[Subscript],
) -> bool {
    let Expression::Binary {
        op: OpBinary::Add | OpBinary::AddElem,
        lhs,
        rhs,
        ..
    } = expression
    else {
        return false;
    };
    is_unsubscripted_reference(lhs, scalar_target)
        && is_exact_element_reference(rhs, array_target, expected_subscripts)
}

fn is_unsubscripted_reference(expression: &Expression, target: &VarName) -> bool {
    matches!(
        expression,
        Expression::VarRef {
            name, subscripts, ..
        } if name.var_name() == target && subscripts.is_empty()
    )
}

fn is_exact_element_reference(
    expression: &Expression,
    target: &VarName,
    expected_subscripts: &[Subscript],
) -> bool {
    let Expression::VarRef {
        name, subscripts, ..
    } = expression
    else {
        return false;
    };
    name.var_name() == target
        && subscripts.len() == expected_subscripts.len()
        && subscripts
            .iter()
            .zip(expected_subscripts)
            .all(|(actual, expected)| match (actual, expected) {
                (Subscript::Expr { expr: actual, .. }, Subscript::Expr { expr: expected, .. }) => {
                    rumoca_core::expressions_semantically_equal(actual, expected)
                }
                _ => false,
            })
}

fn analyze_total_array_definition(
    flat: &flat::Model,
    algorithm: &flat::Algorithm,
    target: &VarName,
    dimensions: &[i64],
    model_values: &ShapeEnvironment,
) -> Result<ModelAlgorithmPlan, ToDaeError> {
    let [
        rumoca_core::Statement::For {
            indices,
            equations,
            span,
        },
    ] = algorithm.statements.as_slice()
    else {
        return Err(ToDaeError::unsupported_algorithm(
            "model",
            "an array algorithm requires one compact total-definition loop",
            algorithm.span,
        ));
    };
    let [rumoca_core::Statement::Assignment { comp, value, .. }] = equations.as_slice() else {
        return Err(ToDaeError::unsupported_algorithm(
            "model",
            "a total array-definition loop requires one element assignment",
            *span,
        ));
    };
    let Some(component) = comp.parts().last() else {
        return Err(ToDaeError::unsupported_algorithm(
            "model",
            "array loop assignment has no checked target",
            *span,
        ));
    };
    if assignment_target(comp) != *target
        || indices.len() != dimensions.len()
        || component.subs.len() != dimensions.len()
    {
        return Err(ToDaeError::unsupported_algorithm(
            "model",
            "array loop must bind every target axis exactly once",
            *span,
        ));
    }
    let mut binders = Vec::with_capacity(indices.len());
    let mut binder_spans = Vec::with_capacity(indices.len());
    for (ordinal, ((index, subscript), extent)) in indices
        .iter()
        .zip(&component.subs)
        .zip(dimensions)
        .enumerate()
    {
        validate_total_axis(index, subscript, *extent, model_values)?;
        let range_span = expression_span(&index.range)?;
        binders.push(StructuredIndexBinder {
            provenance: index.binder,
            id: ordinal,
            display_name: index.ident.clone(),
            lower: 1,
            upper: *extent,
            step: 1,
        });
        binder_spans.push(range_span);
    }
    reject_read_before_definition(flat, value, target, false)?;
    let domain = StructuredIndexDomain { binders };
    domain.scalar_count().map_err(|error| {
        ToDaeError::unsupported_algorithm(
            "model",
            format!("array loop domain is not computable: {error}"),
            *span,
        )
    })?;
    Ok(ModelAlgorithmPlan::TotalArrayDefinition {
        target: target.clone(),
        domain,
        binder_spans,
    })
}

fn validate_total_axis(
    index: &rumoca_core::ForIndex,
    subscript: &Subscript,
    extent: i64,
    model_values: &ShapeEnvironment,
) -> Result<(), ToDaeError> {
    let span = expression_span(&index.range)?;
    let Expression::Range {
        start, step, end, ..
    } = &index.range
    else {
        return Err(invalid_total_axis(
            index,
            "axis requires an explicit range",
            span,
        ));
    };
    let exact_range = settled_integer_value(start, model_values) == Some(1)
        && step
            .as_deref()
            .map(|step| settled_integer_value(step, model_values))
            .unwrap_or(Some(1))
            == Some(1)
        && settled_integer_value(end, model_values) == Some(extent);
    let exact_subscript = fixed_loops::indexes_axis(index, subscript);
    if exact_range && exact_subscript && extent >= 0 {
        Ok(())
    } else {
        Err(invalid_total_axis(
            index,
            "range and subscript must cover one declared array axis exactly",
            span,
        ))
    }
}

fn invalid_total_axis(index: &rumoca_core::ForIndex, detail: &str, span: Span) -> ToDaeError {
    ToDaeError::unsupported_algorithm(
        "model",
        format!("loop index `{}`: {detail}", index.ident),
        span,
    )
}

fn integer_value(expression: &Expression) -> Option<i64> {
    match expression {
        Expression::Literal {
            value: Literal::Integer(value),
            ..
        } => Some(*value),
        _ => None,
    }
}

fn settled_integer_value(expression: &Expression, model_values: &ShapeEnvironment) -> Option<i64> {
    integer_value(expression).or_else(|| model_values.proven_extent(expression))
}

fn validate_declarative_sequence(
    flat: &flat::Model,
    statements: &[rumoca_core::Statement],
    target: &VarName,
    mut assigned: bool,
) -> Result<bool, ToDaeError> {
    for statement in statements {
        match statement {
            rumoca_core::Statement::Assignment { comp, value, span } => {
                let written = assignment_target(comp);
                if &written != target || comp.parts().iter().any(|part| !part.subs.is_empty()) {
                    return Err(ToDaeError::unsupported_algorithm(
                        "model",
                        "declarative scalar algorithm assignment escaped its checked target",
                        *span,
                    ));
                }
                reject_read_before_definition(flat, value, target, assigned)?;
                assigned = true;
            }
            rumoca_core::Statement::If {
                cond_blocks,
                else_block,
                ..
            } => {
                let mut exits = Vec::with_capacity(cond_blocks.len() + 1);
                for block in cond_blocks {
                    reject_read_before_definition(flat, &block.cond, target, assigned)?;
                    exits.push(validate_declarative_sequence(
                        flat,
                        &block.stmts,
                        target,
                        assigned,
                    )?);
                }
                exits.push(match else_block {
                    Some(fallback) => {
                        validate_declarative_sequence(flat, fallback, target, assigned)?
                    }
                    None => assigned,
                });
                assigned = exits.into_iter().all(std::convert::identity);
            }
            _ => {
                let span = required_statement_span(
                    statement,
                    "unsupported declarative model algorithm statement",
                )?;
                return Err(ToDaeError::unsupported_algorithm(
                    "model",
                    "declarative algorithm requires scalar assignments and conditionals",
                    span,
                ));
            }
        }
    }
    Ok(assigned)
}

pub(super) fn reject_read_before_definition(
    flat: &flat::Model,
    expression: &Expression,
    target: &VarName,
    assigned: bool,
) -> Result<(), ToDaeError> {
    if assigned {
        return Ok(());
    }
    let mut references = Vec::new();
    expression.collect_var_refs(flat, &mut references);
    if references.iter().any(|reference| reference == target) {
        return Err(ToDaeError::unsupported_algorithm(
            "model",
            format!(
                "`{target}` is read before definition; checked start/pre initialization is required"
            ),
            expression_span(expression)?,
        ));
    }
    Ok(())
}

pub(in crate::construction) fn event_targets(flat: &flat::Model) -> HashSet<VarName> {
    let mut written = when_chain_targets(flat);
    for algorithm in &flat.algorithms {
        collect_event_control_targets(
            &algorithm.statements,
            EventTargetScope::EventControl,
            &mut written,
        );
    }
    resolve_written_targets(flat, written)
}

/// Actual when ownership, excluding an ordinary if(sample(...)) event observer.
pub(super) fn source_when_targets(flat: &flat::Model) -> HashSet<VarName> {
    let mut written = when_chain_targets(flat);
    for algorithm in &flat.algorithms {
        collect_event_control_targets(
            &algorithm.statements,
            EventTargetScope::WhenOnly,
            &mut written,
        );
    }
    resolve_written_targets(flat, written)
}

pub(in crate::construction) fn when_chain_targets(flat: &flat::Model) -> HashSet<VarName> {
    let mut written = HashSet::new();
    for chain in &flat.when_chains {
        for branch in chain.branches() {
            collect_when_equation_targets(&branch.equations, &mut written);
        }
    }
    resolve_written_targets(flat, written)
}

pub(in crate::construction) fn algorithm_targets(flat: &flat::Model) -> HashSet<VarName> {
    flat.algorithms
        .iter()
        .flat_map(|algorithm| model_algorithm_targets(flat, algorithm))
        .collect()
}

pub(in crate::construction) fn model_algorithm_targets(
    flat: &flat::Model,
    algorithm: &flat::Algorithm,
) -> Vec<VarName> {
    let mut written = HashSet::new();
    collect_statement_targets(&algorithm.statements, &mut written);
    let mut targets = resolve_written_targets(flat, written)
        .into_iter()
        .collect::<Vec<_>>();
    targets.sort_by(|left, right| left.as_str().cmp(right.as_str()));
    targets
}

fn collect_statement_targets(
    statements: &[rumoca_core::Statement],
    targets: &mut HashSet<VarName>,
) {
    for statement in statements {
        match statement {
            rumoca_core::Statement::Assignment { comp, .. } if !comp.parts().is_empty() => {
                targets.insert(assignment_target(comp));
            }
            rumoca_core::Statement::FunctionCall { outputs, .. } => {
                targets.extend(outputs.iter().flatten().map(|output| output.to_var_name()));
            }
            rumoca_core::Statement::For { equations, .. } => {
                collect_statement_targets(equations, targets);
            }
            rumoca_core::Statement::While { block, .. } => {
                collect_statement_targets(&block.stmts, targets);
            }
            rumoca_core::Statement::If {
                cond_blocks,
                else_block,
                ..
            } => {
                for block in cond_blocks {
                    collect_statement_targets(&block.stmts, targets);
                }
                if let Some(fallback) = else_block {
                    collect_statement_targets(fallback, targets);
                }
            }
            rumoca_core::Statement::When { blocks, .. } => {
                for block in blocks {
                    collect_statement_targets(&block.stmts, targets);
                }
            }
            _ => {}
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum DiscreteExecution {
    /// All reads in a statement see the definitions reaching that statement.
    Sequential,
    /// Activations can release a target to its current event coordinate.
    EventControl,
}

/// A discrete algorithm can explicitly initialize its memory in an
/// `if initial()` arm (MLS §11.1.2). The initial predicate has a Boolean
/// value, so the ordinary if-join still supplies subsequent statements.
/// Checking a constant at initialization alone does not create storage.
pub(super) fn discrete_execution(
    flat: &flat::Model,
    algorithm: &flat::Algorithm,
    targets: &[VarName],
    roles: &HashMap<VarName, PlannedRole>,
) -> Option<DiscreteExecution> {
    if contains_event_control(&algorithm.statements) {
        return Some(DiscreteExecution::EventControl);
    }
    let initializes = targets
        .iter()
        .all(|target| matches!(roles.get(target), Some(PlannedRole::DiscreteValue)))
        && algorithm.statements.iter().any(initializes_discrete_value);
    (initializes || is_total_discrete_sequence(flat, algorithm, targets, roles))
        .then_some(DiscreteExecution::Sequential)
}

fn initializes_discrete_value(statement: &rumoca_core::Statement) -> bool {
    let rumoca_core::Statement::If { cond_blocks, .. } = statement else {
        return false;
    };
    let Some(first) = cond_blocks.first() else {
        return false;
    };
    if !matches!(
        &first.cond,
        Expression::BuiltinCall { function: BuiltinFunction::Initial, args, .. } if args.is_empty()
    ) {
        return false;
    }
    let mut written = HashSet::new();
    collect_statement_targets(&first.stmts, &mut written);
    !written.is_empty()
}

fn contains_event_control(statements: &[rumoca_core::Statement]) -> bool {
    statements.iter().any(|statement| match statement {
        rumoca_core::Statement::When { .. } => true,
        rumoca_core::Statement::For { equations, .. } => contains_event_control(equations),
        rumoca_core::Statement::While { block, .. } => contains_event_control(&block.stmts),
        rumoca_core::Statement::If {
            cond_blocks,
            else_block,
            ..
        } => {
            cond_blocks.iter().any(|block| {
                is_event_condition(&block.cond) || contains_event_control(&block.stmts)
            }) || else_block.as_deref().is_some_and(contains_event_control)
        }
        _ => false,
    })
}

pub(in crate::construction) fn is_event_condition(expression: &Expression) -> bool {
    match expression {
        Expression::BuiltinCall {
            function: BuiltinFunction::Change | BuiltinFunction::Sample,
            ..
        } => true,
        Expression::Unary {
            op: OpUnary::Not,
            rhs,
            ..
        } => is_event_condition(rhs),
        Expression::Binary {
            op: OpBinary::And | OpBinary::Or,
            lhs,
            rhs,
            ..
        } => is_event_condition(lhs) || is_event_condition(rhs),
        _ => false,
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum EventTargetScope {
    EventControl,
    WhenOnly,
}

fn collect_event_control_targets(
    statements: &[rumoca_core::Statement],
    scope: EventTargetScope,
    targets: &mut HashSet<VarName>,
) {
    for statement in statements {
        match statement {
            rumoca_core::Statement::When { blocks, .. } => {
                for block in blocks {
                    collect_statement_targets(&block.stmts, targets);
                }
            }
            rumoca_core::Statement::For { equations, .. } => {
                collect_event_control_targets(equations, scope, targets);
            }
            rumoca_core::Statement::While { block, .. } => {
                collect_event_control_targets(&block.stmts, scope, targets);
            }
            rumoca_core::Statement::If {
                cond_blocks,
                else_block,
                ..
            } => collect_conditional_event_targets(
                cond_blocks,
                else_block.as_deref(),
                scope,
                targets,
            ),
            _ => {}
        }
    }
}

fn collect_conditional_event_targets(
    blocks: &[rumoca_core::StatementBlock],
    fallback: Option<&[rumoca_core::Statement]>,
    scope: EventTargetScope,
    targets: &mut HashSet<VarName>,
) {
    let event_control = scope == EventTargetScope::EventControl
        && blocks.iter().any(|block| is_event_condition(&block.cond));
    for statements in blocks
        .iter()
        .map(|block| block.stmts.as_slice())
        .chain(fallback)
    {
        if event_control {
            collect_statement_targets(statements, targets);
        } else {
            collect_event_control_targets(statements, scope, targets);
        }
    }
}

fn collect_when_equation_targets(equations: &[flat::WhenEquation], targets: &mut HashSet<VarName>) {
    for equation in equations {
        match equation {
            flat::WhenEquation::Assign { target, .. } => {
                targets.insert(target.clone());
            }
            flat::WhenEquation::AssignElement { target, .. } => {
                targets.insert(target.var_name().clone());
            }
            flat::WhenEquation::Conditional {
                branches,
                else_branch,
                ..
            } => {
                for (_, equations) in branches {
                    collect_when_equation_targets(equations, targets);
                }
                if let Some(else_branch) = else_branch {
                    collect_when_equation_targets(else_branch, targets);
                }
            }
            flat::WhenEquation::FunctionCallOutputs { outputs, .. } => {
                targets.extend(outputs.iter().cloned());
            }
            flat::WhenEquation::Reinit { .. }
            | flat::WhenEquation::Assert { .. }
            | flat::WhenEquation::Terminate { .. } => {}
        }
    }
}

fn resolve_written_targets(flat: &flat::Model, written: HashSet<VarName>) -> HashSet<VarName> {
    let mut targets = HashSet::new();
    for target in written {
        if flat.variables.contains_key(&target) {
            targets.insert(target);
            continue;
        }
        let prefix = format!("{target}.");
        targets.extend(
            flat.variables
                .keys()
                .filter(|name| name.as_str().starts_with(&prefix))
                .cloned(),
        );
    }
    targets
}

fn assignment_target(component: &rumoca_core::ComponentReference) -> VarName {
    rumoca_core::component_ref_to_base_reference(component)
        .var_name()
        .clone()
}

/// Split an event algorithm that also defines continuous targets into
/// sections that each own one kind of target, when that preserves MLS
/// §11.1.2 sequential semantics.
///
/// A continuous target must be defined by exactly one top-level assignment
/// whose value reads no discrete target of the algorithm and no continuous
/// target the algorithm assigns later; its value is then the same at every
/// point after that assignment, so the assignment is its own declarative
/// section. Every other statement must write only discrete targets and may
/// read a continuous target only after its assignment, where the variable
/// already holds the assigned value. Returns `None` when any of this fails.
fn split_mixed_event_algorithm(
    flat: &flat::Model,
    algorithm: &flat::Algorithm,
    roles: &HashMap<VarName, PlannedRole>,
) -> Option<Vec<flat::Algorithm>> {
    let targets = model_algorithm_targets(flat, algorithm);
    let is_discrete = |name: &VarName| {
        matches!(
            roles.get(name),
            Some(PlannedRole::DiscreteReal | PlannedRole::DiscreteValue)
        )
    };
    let continuous = targets
        .iter()
        .filter(|target| !is_discrete(target))
        .cloned()
        .collect::<HashSet<_>>();
    let discrete = targets
        .iter()
        .filter(|target| is_discrete(target))
        .cloned()
        .collect::<HashSet<_>>();
    let mut defined = HashSet::new();
    let mut declarative = Vec::new();
    let mut event = Vec::new();
    for statement in &algorithm.statements {
        let mut written = HashSet::new();
        collect_statement_targets(std::slice::from_ref(statement), &mut written);
        let written = resolve_written_targets(flat, written);
        let mut reads = Vec::new();
        collect_statement_reads(flat, statement, &mut reads);
        if written.iter().any(|target| continuous.contains(target)) {
            let rumoca_core::Statement::Assignment { comp, .. } = statement else {
                return None;
            };
            let target = written.iter().next().cloned()?;
            let reads_unready = reads.iter().any(|read| {
                discrete.contains(read) || (continuous.contains(read) && !defined.contains(read))
            });
            if written.len() != 1
                || !comp.parts().iter().all(|part| part.subs.is_empty())
                || reads_unready
                || !defined.insert(target)
            {
                return None;
            }
            declarative.push(statement.clone());
            continue;
        }
        if reads
            .iter()
            .any(|read| continuous.contains(read) && !defined.contains(read))
        {
            return None;
        }
        event.push(statement.clone());
    }
    if defined.len() != continuous.len() {
        return None;
    }
    let mut sections = declarative
        .into_iter()
        .map(|statement| {
            flat::Algorithm::new(vec![statement], algorithm.span, algorithm.origin.clone())
        })
        .collect::<Vec<_>>();
    sections.push(flat::Algorithm::new(
        event,
        algorithm.span,
        algorithm.origin.clone(),
    ));
    Some(sections)
}

/// Every variable a statement reads, at any nesting depth.
fn collect_statement_reads(
    flat: &flat::Model,
    statement: &rumoca_core::Statement,
    reads: &mut Vec<VarName>,
) {
    match statement {
        rumoca_core::Statement::Assignment { comp, value, .. } => {
            value.collect_var_refs(flat, reads);
            let subscripts = comp.parts().iter().flat_map(|part| &part.subs);
            for subscript in subscripts {
                if let Subscript::Expr { expr, .. } = subscript {
                    expr.collect_var_refs(flat, reads);
                }
            }
        }
        rumoca_core::Statement::FunctionCall { args, .. } => {
            for argument in args {
                argument.collect_var_refs(flat, reads);
            }
        }
        rumoca_core::Statement::If {
            cond_blocks,
            else_block,
            ..
        } => {
            for block in cond_blocks {
                block.cond.collect_var_refs(flat, reads);
                for statement in &block.stmts {
                    collect_statement_reads(flat, statement, reads);
                }
            }
            for statement in else_block.iter().flatten() {
                collect_statement_reads(flat, statement, reads);
            }
        }
        rumoca_core::Statement::When { blocks, .. } => {
            for block in blocks {
                block.cond.collect_var_refs(flat, reads);
                for statement in &block.stmts {
                    collect_statement_reads(flat, statement, reads);
                }
            }
        }
        rumoca_core::Statement::For {
            indices, equations, ..
        } => {
            for index in indices {
                index.range.collect_var_refs(flat, reads);
            }
            for statement in equations {
                collect_statement_reads(flat, statement, reads);
            }
        }
        rumoca_core::Statement::While { block, .. } => {
            block.cond.collect_var_refs(flat, reads);
            for statement in &block.stmts {
                collect_statement_reads(flat, statement, reads);
            }
        }
        rumoca_core::Statement::Assert {
            condition, message, ..
        } => {
            condition.collect_var_refs(flat, reads);
            message.collect_var_refs(flat, reads);
        }
        _ => {}
    }
}
