use super::*;

pub(super) fn check_function_assignment_target(
    storage: &Storage,
    body: &FunctionBody<'_>,
    target: FunctionValueId<'_>,
    provenance: DaeProvenance,
) -> Result<(), DaeConstructionError> {
    let build = function_build_state(storage, body);
    if build.active_fold.is_some()
        && !build.carried_targets.contains(&target.ordinal())
        && !build.iteration_local_targets.contains(&target.ordinal())
    {
        return Err(incomplete(
            "function loop target",
            target.ordinal() as usize,
            provenance,
        ));
    }
    Ok(())
}

pub(super) fn expect_complete_function(
    storage: &Storage,
    function: FunctionId<'_>,
    provenance: DaeProvenance,
) -> Result<(), DaeConstructionError> {
    let entry = storage
        .functions
        .get(function.index() as usize)
        .ok_or_else(|| unknown("function", function.index(), provenance))?;
    if entry.definition.is_some() {
        return Ok(());
    }
    Err(DaeConstructionError::IncompleteDefinition {
        kind: "function",
        index: function.index(),
        span: provenance.span(),
    })
}

pub(super) fn function_build_state<'storage>(
    storage: &'storage Storage,
    body: &FunctionBody<'_>,
) -> &'storage FunctionBuildState {
    let build = storage.functions[body.function.index() as usize]
        .build
        .as_ref()
        .expect("linear function body capability references aggregate build state");
    assert_eq!(
        body.scope, build.active_scope,
        "linear body owns the active region"
    );
    build
}

pub(super) fn function_build_state_mut<'storage>(
    storage: &'storage mut Storage,
    body: &FunctionBody<'_>,
) -> &'storage mut FunctionBuildState {
    let build = storage.functions[body.function.index() as usize]
        .build
        .as_mut()
        .expect("linear function body capability references aggregate build state");
    assert_eq!(
        body.scope, build.active_scope,
        "linear body owns the active region"
    );
    build
}

pub(super) fn validate_function_dependencies(
    storage: &Storage,
    body: &FunctionBody<'_>,
    provenance: DaeProvenance,
) -> Result<(), DaeConstructionError> {
    let limit = match body.construction {
        FunctionConstruction::Acyclic => body.function.index(),
        FunctionConstruction::Recursive { start, end } => {
            if !(start..end).contains(&body.function.index()) {
                return Err(DaeConstructionError::InvalidRecursiveFunctionGroup {
                    span: provenance.span(),
                });
            }
            end
        }
    };
    let function = &storage.functions[body.function.index() as usize];
    let mut roots = function
        .definitions
        .iter()
        .map(|definition| definition.rhs)
        .collect::<Vec<_>>();
    push_function_expression_roots(storage, function, &mut roots);
    for expression in roots {
        let latest_call = storage
            .expressions
            .function_latest_calls
            .get(expression as usize)
            .copied()
            .ok_or_else(|| unknown("expression", expression, provenance))?;
        let Some(call) = latest_call else {
            continue;
        };
        if call.target < limit {
            continue;
        }
        let span = storage
            .expressions
            .provenance
            .get(call.witness as usize)
            .copied()
            .ok_or_else(|| unknown("expression provenance", call.witness, provenance))?
            .span();
        return Err(DaeConstructionError::InvalidFunctionDependency {
            function: body.function.index(),
            target: call.target,
            span,
        });
    }
    Ok(())
}

pub(super) fn validate_recursive_function_group(
    storage: &Storage,
    functions: &[FunctionId<'_>],
    provenance: DaeProvenance,
) -> Result<(), DaeConstructionError> {
    let start = functions[0].index();
    let end = start + functions.len() as u32;
    let mut edges = vec![Vec::new(); functions.len()];
    for (ordinal, function) in functions.iter().enumerate() {
        if function.index() != start + ordinal as u32 {
            return Err(DaeConstructionError::InvalidRecursiveFunctionGroup {
                span: provenance.span(),
            });
        }
        collect_group_dependencies(storage, *function, start, end, &mut edges[ordinal])?;
    }
    let components = rumoca_core::dependency_first_sccs(&edges)
        .expect("checked recursive calls reference their reserved group");
    if matches!(components.as_slice(), [component] if component.recursive) {
        return Ok(());
    }
    Err(DaeConstructionError::InvalidRecursiveFunctionGroup {
        span: provenance.span(),
    })
}

fn collect_group_dependencies(
    storage: &Storage,
    function: FunctionId<'_>,
    group_start: u32,
    group_end: u32,
    dependencies: &mut Vec<usize>,
) -> Result<(), DaeConstructionError> {
    let entry = &storage.functions[function.index() as usize];
    let mut seen = vec![false; storage.expressions.nodes.len()];
    let mut pending = entry
        .definitions
        .iter()
        .map(|definition| definition.rhs)
        .collect::<Vec<_>>();
    push_function_expression_roots(storage, entry, &mut pending);
    while let Some(expression) = pending.pop() {
        let index = expression as usize;
        if std::mem::replace(&mut seen[index], true) {
            continue;
        }
        if let ExprNode::Call { function, .. } = &storage.expressions.nodes[index] {
            record_group_dependency(*function, group_start, group_end, dependencies);
        }
        storage.expressions.nodes[index]
            .for_each_child(&storage.expressions, |child| pending.push(child));
    }
    dependencies.sort_unstable();
    Ok(())
}

fn function_statements(function: &FunctionEntry) -> &[FunctionStatementWire] {
    if let Some(build) = function.build.as_ref() {
        return &build.statements;
    }
    function
        .definition
        .as_ref()
        .and_then(FunctionBodyEntry::modelica)
        .map_or(&[], |definition| definition.statements.as_slice())
}

/// Collect procedure arguments, statement conditions and messages, and
/// each compact loop's continuation predicate outside the definitions.
fn push_function_expression_roots(
    storage: &Storage,
    function: &FunctionEntry,
    pending: &mut Vec<u32>,
) {
    push_function_statement_expressions(function, function_statements(function), pending);
    pending.extend(
        function
            .folds
            .iter()
            .filter_map(|raw| storage.function_folds[*raw as usize].continuation),
    );
}

fn push_function_statement_expressions(
    function: &FunctionEntry,
    statements: &[FunctionStatementWire],
    pending: &mut Vec<u32>,
) {
    for statement in statements {
        match statement {
            FunctionStatementWire::Assignment { .. }
            | FunctionStatementWire::AssignmentGroup { .. }
            | FunctionStatementWire::RequireAssigned { .. } => {}
            FunctionStatementWire::Procedure { arguments, .. } => pending.extend(arguments),
            FunctionStatementWire::Assertion {
                condition, message, ..
            } => {
                pending.push(*condition);
                pending.push(*message);
            }
            FunctionStatementWire::For { statements, .. } => {
                push_function_statement_expressions(function, statements, pending);
            }
            FunctionStatementWire::ScopedConditional { owner } => {
                let conditional = &function.conditionals[*owner as usize];
                pending.extend(conditional.conditions.iter().copied());
                for branch in conditional
                    .branches
                    .iter()
                    .copied()
                    .chain(std::iter::once(conditional.fallback))
                {
                    push_function_statement_expressions(
                        function,
                        &function.branches[branch as usize].statements,
                        pending,
                    );
                }
            }
        }
    }
}

fn record_group_dependency(
    function: u32,
    group_start: u32,
    group_end: u32,
    dependencies: &mut Vec<usize>,
) {
    if !(group_start..group_end).contains(&function) {
        return;
    }
    let ordinal = (function - group_start) as usize;
    if !dependencies.contains(&ordinal) {
        dependencies.push(ordinal);
    }
}

pub(super) fn expect_function_body_expression(
    storage: &Storage,
    body: &FunctionBody<'_>,
    expression: ExprId<'_>,
    provenance: DaeProvenance,
) -> Result<(), DaeConstructionError> {
    storage.expect_discharged_model_arm(expression, provenance)?;
    match body.domain {
        Some(domain) => storage.expect_domain_expression(expression, domain, provenance)?,
        None => {
            if let Some(found_domain) = storage.expr_binder_domain(expression, provenance)? {
                return Err(DaeConstructionError::InvalidBinderScope {
                    expected_domain: None,
                    found_domain,
                    span: provenance.span(),
                });
            }
        }
    }
    match storage.expr_function_scope(expression, provenance)? {
        None => Ok(()),
        Some(function) if function == body.function.index() => Ok(()),
        Some(function) => Err(DaeConstructionError::InvalidFunctionScope {
            expected_function: Some(body.function.index()),
            found_function: function,
            span: provenance.span(),
        }),
    }
}

pub(super) fn function_fold_raw(
    storage: &Storage,
    fold: FunctionFoldId<'_>,
    provenance: DaeProvenance,
) -> Result<u32, DaeConstructionError> {
    let raw = storage
        .functions
        .get(fold.function().index() as usize)
        .and_then(|function| function.folds.get(fold.ordinal() as usize))
        .copied()
        .ok_or_else(|| unknown("function fold", fold.ordinal(), provenance))?;
    let entry = storage
        .function_folds
        .get(raw as usize)
        .ok_or_else(|| unknown("function fold", raw, provenance))?;
    if entry.function != fold.function().index() || entry.ordinal != fold.ordinal() {
        return Err(DaeConstructionError::UnknownId {
            kind: "function fold",
            index: u64::from(fold.ordinal()),
            span: provenance.span(),
        });
    }
    Ok(raw)
}

pub(super) struct FunctionFoldReservation {
    pub(super) parent: Option<u32>,
    pub(super) domain: u32,
    pub(super) targets: Vec<u32>,
    pub(super) iteration_locals: Vec<u32>,
    pub(super) initial_values: Vec<u32>,
    pub(super) provenance: DaeProvenance,
}

pub(super) struct CheckedFunctionLoopValues<'dae> {
    pub(super) targets: Vec<FunctionValueId<'dae>>,
    pub(super) target_set: rustc_hash::FxHashSet<u32>,
    pub(super) raw_targets: Vec<u32>,
    pub(super) iteration_locals: Vec<FunctionValueId<'dae>>,
    pub(super) iteration_local_set: rustc_hash::FxHashSet<u32>,
    pub(super) raw_iteration_locals: Vec<u32>,
}

pub(super) fn check_function_loop_values<'dae>(
    storage: &Storage,
    parent: &FunctionBody<'dae>,
    targets: impl IntoIterator<Item = FunctionValueId<'dae>>,
    iteration_locals: impl IntoIterator<Item = FunctionValueId<'dae>>,
    provenance: DaeProvenance,
) -> Result<CheckedFunctionLoopValues<'dae>, DaeConstructionError> {
    let targets = targets.into_iter().collect::<Vec<_>>();
    let mut target_set = rustc_hash::FxHashSet::default();
    target_set.reserve(targets.len());
    let mut raw_targets = Vec::with_capacity(targets.len());
    for target in &targets {
        check_function_value_owner(parent.function, *target, provenance)?;
        if !target_set.insert(target.ordinal()) {
            return Err(DaeConstructionError::DuplicateDefinition {
                kind: "function loop target",
                index: target.ordinal(),
                span: provenance.span(),
            });
        }
        raw_targets.push(target.ordinal());
    }
    let iteration_locals = iteration_locals.into_iter().collect::<Vec<_>>();
    let mut iteration_local_set = rustc_hash::FxHashSet::default();
    iteration_local_set.reserve(iteration_locals.len());
    let mut raw_iteration_locals = Vec::with_capacity(iteration_locals.len());
    for target in &iteration_locals {
        check_function_value_owner(parent.function, *target, provenance)?;
        let entry = function_value_entry(storage, *target, provenance)?;
        if entry.role != FunctionValueRole::Local
            || target_set.contains(&target.ordinal())
            || !iteration_local_set.insert(target.ordinal())
        {
            return Err(DaeConstructionError::DuplicateDefinition {
                kind: "function loop iteration local",
                index: target.ordinal(),
                span: provenance.span(),
            });
        }
        raw_iteration_locals.push(target.ordinal());
    }
    Ok(CheckedFunctionLoopValues {
        targets,
        target_set,
        raw_targets,
        iteration_locals,
        iteration_local_set,
        raw_iteration_locals,
    })
}

pub(super) fn reserve_function_fold<'dae>(
    storage: &mut Storage,
    function: FunctionId<'dae>,
    reservation: FunctionFoldReservation,
) -> Result<FunctionFoldId<'dae>, DaeConstructionError> {
    let FunctionFoldReservation {
        parent,
        domain,
        targets,
        iteration_locals,
        initial_values,
        provenance,
    } = reservation;
    let ordinal = storage
        .functions
        .get(function.index() as usize)
        .map(|function| function.folds.len())
        .ok_or_else(|| unknown("function", function.index(), provenance))?;
    let ordinal = checked_u32(ordinal, "function fold", provenance)?;
    let raw = checked_u32(
        storage.function_folds.len(),
        "function fold arena",
        provenance,
    )?;
    storage.functions[function.index() as usize].folds.push(raw);
    // A nested loop is reserved while its parent is open, so the parent ordinal
    // is always strictly smaller: the scope forest can never contain a cycle.
    if parent.is_some_and(|parent| parent >= ordinal) {
        return Err(DaeConstructionError::InvalidRecursiveFunctionGroup {
            span: provenance.span(),
        });
    }
    let scope = reserve_function_scope(storage, function, provenance)?;
    storage.function_folds.push(FunctionFoldEntry {
        function: function.index(),
        ordinal,
        scope,
        parent,
        domain,
        targets,
        iteration_locals,
        parameter_definitions: Vec::new(),
        continuation: None,
        initial_definitions: initial_values,
        update_definitions: Vec::new(),
        output_definitions: Vec::new(),
        provenance,
    });
    storage.unfilled_function_folds += 1;
    Ok(FunctionFoldId::from_raw(function.index(), ordinal))
}

pub(super) fn ensure_unique_function_name(
    function: &FunctionEntry,
    name: &VarName,
    provenance: DaeProvenance,
) -> Result<(), DaeConstructionError> {
    if function
        .parameter_values
        .iter()
        .any(|value| &value.name == name)
        || function.values.iter().any(|value| &value.name == name)
    {
        return Err(DaeConstructionError::DuplicateKey {
            kind: "function value",
            key: name.to_string(),
            span: provenance.span(),
        });
    }
    Ok(())
}

pub(super) fn function_value_entry<'storage>(
    storage: &'storage Storage,
    value: FunctionValueId<'_>,
    provenance: DaeProvenance,
) -> Result<&'storage FunctionValueEntry, DaeConstructionError> {
    storage
        .functions
        .get(value.function().index() as usize)
        .and_then(|function| function.values.get(value.ordinal() as usize))
        .ok_or_else(|| unknown("function value", value.ordinal(), provenance))
}

pub(super) fn function_definition_entry<'storage>(
    storage: &'storage Storage,
    definition: FunctionDefinitionId<'_>,
    provenance: DaeProvenance,
) -> Result<&'storage FunctionDefinitionEntry, DaeConstructionError> {
    storage
        .functions
        .get(definition.function().index() as usize)
        .and_then(|function| function.definitions.get(definition.ordinal() as usize))
        .ok_or_else(|| unknown("function definition", definition.ordinal(), provenance))
}

pub(super) fn insert_function_definition<'dae>(
    storage: &mut Storage,
    target: FunctionValueId<'dae>,
    rhs: ExprId<'dae>,
    provenance: DaeProvenance,
) -> Result<FunctionDefinitionId<'dae>, DaeConstructionError> {
    let function = storage
        .functions
        .get_mut(target.function().index() as usize)
        .ok_or_else(|| unknown("function", target.function().index(), provenance))?;
    let ordinal = checked_u32(
        function.definitions.len(),
        "function definition arena",
        provenance,
    )?;
    // Issuing the identity and recording the region that issued it is one act.
    // Nothing downstream may recover the region from insertion order.
    let scope = function
        .build
        .as_ref()
        .ok_or_else(|| unknown("function body", target.function().index(), provenance))?
        .active_scope;
    // Only a record assigned to an output may carry: a bare forward or
    // carried definition as a right-hand side would return a scalar that
    // may be absent, which no call site can check.
    if crate::expression::carries_assigned_state(storage, rhs.index())
        && (!matches!(
            storage.expressions.nodes.get(rhs.index() as usize),
            Some(ExprNode::Record { .. })
        ) || storage.functions[target.function().index() as usize]
            .values
            .get(target.ordinal() as usize)
            .is_none_or(|value| value.role != FunctionValueRole::Output))
    {
        return Err(DaeConstructionError::InvalidAssignedStatePass {
            span: provenance.span(),
        });
    }
    let function = &mut storage.functions[target.function().index() as usize];
    function.definitions.push(FunctionDefinitionEntry {
        target: target.ordinal(),
        rhs: rhs.index(),
        provenance,
    });
    function.definition_scopes.push(scope);
    Ok(FunctionDefinitionId::from_raw(
        target.function().index(),
        ordinal,
    ))
}

pub(super) fn reserve_function_scope(
    storage: &mut Storage,
    function: FunctionId<'_>,
    provenance: DaeProvenance,
) -> Result<u32, DaeConstructionError> {
    let entry = storage
        .functions
        .get_mut(function.index() as usize)
        .ok_or_else(|| unknown("function", function.index(), provenance))?;
    let parent = entry
        .build
        .as_ref()
        .ok_or_else(|| unknown("function body", function.index(), provenance))?
        .active_scope;
    let scope = checked_u32(entry.scopes.len(), "function scope", provenance)?;
    entry.scopes.push(FunctionScopeEntry { parent });
    Ok(scope)
}

pub(super) fn next_function_definition_id<'dae>(
    storage: &Storage,
    function: FunctionId<'dae>,
    provenance: DaeProvenance,
) -> Result<FunctionDefinitionId<'dae>, DaeConstructionError> {
    let definitions = &storage
        .functions
        .get(function.index() as usize)
        .ok_or_else(|| unknown("function", function.index(), provenance))?
        .definitions;
    let ordinal = checked_u32(definitions.len(), "function definition arena", provenance)?;
    Ok(FunctionDefinitionId::from_raw(function.index(), ordinal))
}

pub(super) fn check_function_value_owner<'dae>(
    function: FunctionId<'dae>,
    value: FunctionValueId<'dae>,
    provenance: DaeProvenance,
) -> Result<(), DaeConstructionError> {
    if value.function() == function {
        return Ok(());
    }
    Err(DaeConstructionError::InvalidFunctionScope {
        expected_function: Some(function.index()),
        found_function: value.function().index(),
        span: provenance.span(),
    })
}

pub(super) fn validate_function_value_reads(
    storage: &Storage,
    body: &FunctionBody<'_>,
    expression: ExprId<'_>,
    provenance: DaeProvenance,
) -> Result<(), DaeConstructionError> {
    if let Some(raw) = storage
        .expressions
        .function_illegal_coordinates
        .get(expression.index() as usize)
        .copied()
        .ok_or_else(|| unknown("expression", expression.index(), provenance))?
    {
        let node = storage
            .expressions
            .nodes
            .get(raw as usize)
            .ok_or_else(|| unknown("expression", raw, provenance))?;
        let coordinate_provenance = storage
            .expressions
            .provenance
            .get(raw as usize)
            .copied()
            .ok_or_else(|| unknown("expression provenance", raw, provenance))?;
        reject_model_coordinate(node, coordinate_provenance)?;
    }
    let reads = storage
        .expressions
        .function_read_sets
        .get(expression.index() as usize)
        .copied()
        .ok_or_else(|| unknown("expression", expression.index(), provenance))?;
    let current_values = &function_build_state(storage, body).current_values;
    storage.function_read_sets.try_for_each(reads, &mut |fact| {
        let expected = current_values
            .get(fact.value as usize)
            .copied()
            .and_then(FunctionValueState::definition);
        if expected == Some(fact.definition) {
            return Ok(());
        }
        let span = storage
            .expressions
            .provenance
            .get(fact.witness as usize)
            .copied()
            .ok_or_else(|| unknown("expression provenance", fact.witness, provenance))?
            .span();
        Err(DaeConstructionError::InvalidFunctionValueRead {
            value: fact.value,
            expected_definition: expected,
            found_definition: fact.definition,
            span,
        })
    })
}

pub(super) fn reject_model_coordinate(
    node: &ExprNode,
    provenance: DaeProvenance,
) -> Result<(), DaeConstructionError> {
    let coordinate = match node {
        ExprNode::Coordinate(Coordinate::FunctionParameter { .. } | Coordinate::Binder { .. })
        | ExprNode::Literal(_)
        | ExprNode::FunctionValue { .. }
        | ExprNode::FunctionFoldParameter { .. }
        | ExprNode::FunctionFoldOutput { .. }
        | ExprNode::FunctionConditionalOutput { .. }
        | ExprNode::AssignedParameter { .. }
        | ExprNode::Unary { .. }
        | ExprNode::Binary { .. }
        | ExprNode::Field { .. }
        | ExprNode::PassAssigned { .. }
        | ExprNode::Range { .. }
        | ExprNode::Comprehension { .. }
        | ExprNode::Index { .. }
        | ExprNode::ArrayUpdate { .. }
        | ExprNode::Conditional { .. }
        | ExprNode::Array { .. }
        | ExprNode::Record { .. }
        | ExprNode::Builtin { .. }
        | ExprNode::Call { .. }
        | ExprNode::StringConversion { .. } => return Ok(()),
        ExprNode::ClockTransfer { .. } => "clock transfer",
        ExprNode::Coordinate(Coordinate::Parameter(_)) => "parameter",
        ExprNode::Coordinate(Coordinate::Input(_)) => "input",
        ExprNode::Coordinate(Coordinate::State(_)) => "state",
        ExprNode::Coordinate(Coordinate::Derivative(_)) => "derivative",
        ExprNode::Coordinate(Coordinate::Algebraic(_)) => "algebraic",
        ExprNode::Coordinate(Coordinate::DiscreteReal(_)) => "discrete real",
        ExprNode::Coordinate(Coordinate::DiscreteValue(_)) => "discrete value",
        ExprNode::Coordinate(Coordinate::PreDiscreteReal(_)) => "pre(discrete real)",
        ExprNode::Coordinate(Coordinate::PreDiscreteValue(_)) => "pre(discrete value)",
        ExprNode::Coordinate(Coordinate::PreState(_)) => "pre(state)",
        ExprNode::Coordinate(Coordinate::PreAlgebraic(_)) => "pre(algebraic)",
        ExprNode::Coordinate(Coordinate::Time) => "time",
        ExprNode::Coordinate(Coordinate::ClockInterval(_)) => "clock interval",
        ExprNode::Coordinate(Coordinate::Condition(_)) => "condition",
        ExprNode::Coordinate(Coordinate::Delay(_)) => "delay",
        ExprNode::Coordinate(Coordinate::Previous(_)) => "previous",
        ExprNode::Coordinate(Coordinate::Terminal(_)) => "terminal",
    };
    Err(DaeConstructionError::InvalidFunctionCoordinate {
        coordinate,
        span: provenance.span(),
    })
}
