mod guarded_loop_analysis;
mod iteration_local_decisions;
mod loop_definitions;
mod top_level_definedness;

use super::fold_scopes::IterationSummary;
use super::*;
use crate::construction::function_shapes::ProvenValue;
pub(super) use guarded_loop_analysis::statement_reads_target;
use guarded_loop_analysis::{confine_guarded_seeds, seed_guarded_sequence_scratch};
use loop_definitions::resolve_function_loop_definitions;
pub(in crate::construction) use loop_definitions::{SelectedLoopEntry, selected_loop_entry};
use rumoca_core::Progression;
use std::rc::Rc;
use top_level_definedness::{
    after_top_level_statement, before_top_level_statement, later_top_level_uses,
    validate_top_level_statements,
};

pub(super) fn validate_functions(
    flat: &flat::Model,
    shapes: &FunctionShapeAnalysis,
) -> Result<HashMap<FunctionSpecializationKey, FunctionPlan>, ToDaeError> {
    let mut plans = HashMap::with_capacity(shapes.certificates().len());
    for certificate in shapes.certificates() {
        let plan = validate_function_certificate(flat, shapes, certificate)?;
        plans.insert(certificate.key.clone(), plan);
    }
    Ok(plans)
}

pub(in crate::construction) fn validate_function_certificate(
    flat: &flat::Model,
    shapes: &FunctionShapeAnalysis,
    certificate: &FunctionShapeCertificate,
) -> Result<FunctionPlan, ToDaeError> {
    let function = &flat.functions[&certificate.key.function];
    certify_function(function, flat, shapes, certificate)
        .map_err(|error| error.within_function(function.name.as_str()))
}

fn certify_function(
    function: &rumoca_core::Function,
    flat: &flat::Model,
    shapes: &FunctionShapeAnalysis,
    certificate: &FunctionShapeCertificate,
) -> Result<FunctionPlan, ToDaeError> {
    validate_function_declaration(function, flat, &certificate.values)?;
    let static_integers = immutable_integer_defaults(function, flat, &certificate.values)?;
    let roles = function_expression_roles(function, flat);
    let record_roots = record_field_roots(function, flat);
    let staged_record_fields = HashSet::new();
    let loop_binders = HashSet::new();
    let scalars = super::guard_facts::ValueKinds::of(function, flat);
    let context = FunctionValidationContext {
        function,
        flat,
        roles: &roles,
        record_roots: &record_roots,
        static_integers: &static_integers,
        comprehension_values: None,
        shapes: &certificate.values,
        shape_analysis: shapes,
        generated_booleans: &[],
        snapshot_loops: &[],
        staged_record_fields: &staged_record_fields,
        loop_binders: &loop_binders,
        dominated_locals: &[],
        scalars: &scalars,
        call_scoped_actions: true,
        inside_fold: false,
    };
    if function.external.is_some() {
        return validate_external_body(function, context);
    }
    if let Some(plan) = validate_guarded_function_return(function, context)? {
        return Ok(plan);
    }
    if let Some(plan) = validate_integer_reduction(function, context)? {
        return Ok(plan);
    }
    validate_statement_function(function, context)
}

fn validate_function_declaration(
    function: &rumoca_core::Function,
    flat: &flat::Model,
    values: &ShapeEnvironment,
) -> Result<(), ToDaeError> {
    require_span(function.span, "function declaration")?;
    if function.is_constructor {
        return Err(ToDaeError::unsupported_flat(
            "function lifecycle",
            format!("`{}` is not a pure Modelica function body", function.name),
            function.span,
        ));
    }
    if function.external.is_none() && !function.pure {
        return Err(ToDaeError::unsupported_flat(
            "function lifecycle",
            format!(
                "`{}` declares an impure Modelica body, which this runtime does not support",
                function.name
            ),
            function.span,
        ));
    }
    let inputs = function.inputs.iter().map(|input| (input, true));
    let others = function.outputs.iter().chain(&function.locals);
    for (parameter, is_input) in inputs.chain(others.map(|value| (value, false))) {
        require_span(parameter.span, "function parameter declaration")?;
        validate_function_value_type(parameter, function, flat, &mut HashSet::new())?;
        let Some(default) = &parameter.default else {
            continue;
        };
        let empty_input_default = is_input
            .then(|| empty_array_formal_default(parameter, default))
            .flatten();
        if let Some(span) = empty_input_default {
            // The array formal it defaults proves the element type, and Flat
            // supplies the default as the call's argument, where it is checked.
            require_span(span, "empty array input default")?;
        } else {
            validate_function_expression(default, function, flat, values)?;
        }
    }
    Ok(())
}

/// MLS §12.4.1: a call that omits an input takes the input's default as its
/// argument. An empty array literal there has no element of its own, so its
/// element type comes from the array formal it defaults, exactly as for an
/// empty array passed explicitly.
fn empty_array_formal_default(
    parameter: &rumoca_core::FunctionParam,
    default: &Expression,
) -> Option<Span> {
    let Expression::Array { elements, span, .. } = default else {
        return None;
    };
    (elements.is_empty() && !parameter.shape_expr.is_empty()).then_some(*span)
}

fn validate_external_body(
    function: &rumoca_core::Function,
    context: FunctionValidationContext<'_>,
) -> Result<FunctionPlan, ToDaeError> {
    if !function.body.is_empty() {
        return Err(ToDaeError::unsupported_flat(
            "function lifecycle",
            format!(
                "`{}` declares both an algorithm body and an external interface",
                function.name
            ),
            function.span,
        ));
    }
    if let Some(plan) = super::function_native_lapack::native_lapack_plan(function, context) {
        return Ok(plan);
    }
    Ok(FunctionPlan::External(validate_external_function(
        function, context,
    )?))
}

fn validate_statement_function(
    function: &rumoca_core::Function,
    context: FunctionValidationContext<'_>,
) -> Result<FunctionPlan, ToDaeError> {
    let normalized = normalize_function_source(function, &function.body, context, true)?;
    let roles = roles_with_guards(context.roles, &normalized.guards);
    let shapes = shapes_with_guards(context.shapes, &normalized.guards);
    let snapshot_loops =
        branch_snapshots::bind_loop_selections(&normalized.statements, &normalized.loop_selections);
    let normalized_context = FunctionValidationContext {
        roles: &roles,
        shapes: &shapes,
        generated_booleans: &normalized.guards,
        snapshot_loops: &snapshot_loops,
        ..context
    };
    let mut definitions = FunctionDefinitions::new(function);
    definitions.assume_declaration_bindings(normalized_context);
    let mut entry_seeds = certified_return_output_seeds(
        function,
        normalized.has_returns && !normalized.guards.iter().any(|guard| guard.mutable),
        normalized_context,
        &mut definitions,
    )?;
    entry_seeds.extend(definitions.entry_value_seeds(normalized_context)?);
    let (statements, definedness) = validate_top_level_statements(
        function,
        &normalized.statements,
        normalized_context,
        &mut definitions,
    )?;
    require_total_outputs(function, &definitions)?;
    Ok(FunctionPlan::Statements {
        statements,
        generated_booleans: normalized
            .guards
            .iter()
            .map(|guard| (guard.target.clone(), guard.span))
            .collect(),
        source: normalized.statements,
        entry_seeds,
        definedness,
    })
}

fn validate_nonreturn_path(
    function: &rumoca_core::Function,
    context: FunctionValidationContext<'_>,
) -> Result<(), ToDaeError> {
    certify_nonleading_return_branches(function, context)?;
    validate_output_path(function, &nonreturn_path(&function.body), context)
}

pub(super) fn validate_output_path(
    function: &rumoca_core::Function,
    path: &[rumoca_core::Statement],
    context: FunctionValidationContext<'_>,
) -> Result<(), ToDaeError> {
    let nonreturn = normalize_function_source(function, path, context, false)?;
    let roles = roles_with_guards(context.roles, &nonreturn.guards);
    let shapes = shapes_with_guards(context.shapes, &nonreturn.guards);
    let snapshot_loops =
        branch_snapshots::bind_loop_selections(&nonreturn.statements, &nonreturn.loop_selections);
    let nonreturn_context = FunctionValidationContext {
        roles: &roles,
        shapes: &shapes,
        generated_booleans: &nonreturn.guards,
        snapshot_loops: &snapshot_loops,
        ..context
    };
    let mut definitions = FunctionDefinitions::new(function);
    definitions.assume_declaration_bindings(nonreturn_context);
    definitions.entry_value_seeds(nonreturn_context)?;
    validate_top_level_statements(
        function,
        &nonreturn.statements,
        nonreturn_context,
        &mut definitions,
    )?;
    require_total_outputs(function, &definitions)
}

/// The one normalized statement sequence a function body is planned from.
///
/// Early returns become lexical continuations first, then semantics-preserving
/// compact loop rewrites run over the source conditionals, and finally every
/// conditional that owns a loop has its branch selection captured at its source
/// position. Captures are introduced last, so no compaction rewrite reasons
/// about a definition it cannot read.
fn normalize_function_source(
    function: &rumoca_core::Function,
    body: &[rumoca_core::Statement],
    context: FunctionValidationContext<'_>,
    certify_nonreturn_path: bool,
) -> Result<function_returns::NormalizedFunctionReturns, ToDaeError> {
    // Mutable exit stores must not be hidden from source compaction's write analysis.
    // Compact the source first; branch snapshots then see the checked exit state.
    // Every rewrite reads a `break` as the exit of the loop around it, so each
    // breaking loop is first written with the one iterator it ends.
    let precompacted = function_returns::needs_exit_state(body);
    let returned = if precompacted {
        let nested = function_returns::nest_breaking_iterators(body);
        let compacted = compact_function_loops(
            &nested,
            context.static_integers,
            context.shapes,
            function,
            context.flat,
        )?;
        normalize_function_returns(&compacted, function.span)?
    } else {
        normalize_function_returns(body, function.span)?
    };
    let roles = roles_with_guards(context.roles, &returned.guards);
    let shapes = shapes_with_guards(context.shapes, &returned.guards);
    let returned_context = FunctionValidationContext {
        roles: &roles,
        shapes: &shapes,
        generated_booleans: &returned.guards,
        ..context
    };
    check_function_assignment_shapes(&returned.statements, returned_context)?;
    if certify_nonreturn_path
        && returned.has_returns
        && !returned.guards.iter().any(|guard| guard.mutable)
    {
        validate_nonreturn_path(function, context)?;
    }
    let compacted = if precompacted {
        returned.statements.clone()
    } else {
        compact_function_loops(
            &returned.statements,
            context.static_integers,
            &shapes,
            function,
            context.flat,
        )?
    };
    let function_values = function
        .outputs
        .iter()
        .chain(&function.locals)
        .map(|value| VarName::new(&value.name))
        .collect::<Vec<_>>();
    let compacted = super::assignment_conditionals::normalize(&compacted, &function_values);
    let mut guards = returned.guards.clone();
    let (statements, loop_selections) =
        branch_snapshots::snapshot_loop_conditionals_with_entries(&compacted, &mut guards)?;
    Ok(function_returns::NormalizedFunctionReturns {
        statements,
        guards,
        loop_selections,
        has_returns: returned.has_returns,
    })
}

fn roles_with_guards(
    roles: &HashMap<VarName, PlannedRole>,
    guards: &[function_returns::GeneratedBooleanDefinition],
) -> HashMap<VarName, PlannedRole> {
    let mut guarded = roles.clone();
    guarded.extend(
        guards
            .iter()
            .map(|guard| (guard.target.clone(), PlannedRole::Parameter)),
    );
    guarded
}

fn shapes_with_guards(
    shapes: &ShapeEnvironment,
    guards: &[function_returns::GeneratedBooleanDefinition],
) -> ShapeEnvironment {
    let mut guarded = shapes.clone();
    for guard in guards {
        guarded.insert(guard.target.clone(), Vec::new());
    }
    guarded
}

fn certified_return_output_seeds(
    function: &rumoca_core::Function,
    has_returns: bool,
    context: FunctionValidationContext<'_>,
    definitions: &mut FunctionDefinitions,
) -> Result<Vec<(VarName, FunctionValueSeed)>, ToDaeError> {
    if !has_returns {
        return Ok(Vec::new());
    }
    let mut seeds = Vec::with_capacity(function.outputs.len());
    for output in &function.outputs {
        let target = VarName::new(&output.name);
        // MLS §12.4.4 gives a declaration binding the status of an initial
        // value the algorithm may keep. `FunctionDefinitions::new` already
        // certified exactly those outputs, so seeding one here would emit a
        // dead-value store *over* the declared default at function entry —
        // observable on every path that keeps the default, and silent.
        if definitions.is_defined(&target) {
            continue;
        }
        let seed = definitions.whole_loop_seed(&target, context, output.span)?;
        seeds.push((target, seed));
    }
    definitions.assume_certified_outputs(function);
    Ok(seeds)
}

fn validate_function_expression(
    expression: &Expression,
    function: &rumoca_core::Function,
    flat: &flat::Model,
    values: &ShapeEnvironment,
) -> Result<(), ToDaeError> {
    let roles = function_expression_roles(function, flat);
    validate_function_expression_with_roles(expression, &roles, flat, values)
}

fn function_expression_roles(
    function: &rumoca_core::Function,
    flat: &flat::Model,
) -> HashMap<VarName, PlannedRole> {
    let mut roles = function
        .inputs
        .iter()
        .map(|parameter| (VarName::new(&parameter.name), PlannedRole::Parameter))
        .collect::<HashMap<_, _>>();
    roles.extend(
        function
            .outputs
            .iter()
            .chain(&function.locals)
            .map(|value| (VarName::new(&value.name), PlannedRole::Parameter)),
    );
    // MLS §12.2: a record-typed formal, result, or local also names each of its
    // declared fields, which Flat renders as one joined reference identity.
    for value in function
        .inputs
        .iter()
        .chain(&function.outputs)
        .chain(&function.locals)
    {
        roles.extend(
            record_field_projections(value, flat)
                .into_iter()
                .map(|(path, _, _)| (path, PlannedRole::Parameter)),
        );
    }
    for literal in flat.enum_literal_ordinals.keys() {
        roles.insert(VarName::new(literal), PlannedRole::EnumerationLiteral);
    }
    roles
}

/// Validate one expression of a value-proven function specialization.
///
/// `values` is the specialization's proven environment: MLS §12.2 lets a
/// function body be written over its inputs, so a construct that must be static
/// — the compact range of MLS §10.4.1 — is static here exactly when this
/// specialization settles its operands.
pub(super) fn validate_function_expression_with_roles(
    expression: &Expression,
    roles: &HashMap<VarName, PlannedRole>,
    flat: &flat::Model,
    values: &ShapeEnvironment,
) -> Result<(), ToDaeError> {
    validate_specialized_expression(
        crate::construction::FUNCTION_BODY_CALLS,
        expression,
        roles,
        values,
    )?;
    validate_known_function_calls(expression, flat)
}

/// Prove every function output owns a definition of every declared element.
///
/// MLS §12.4.4 leaves an unwritten function value undefined, so a body that
/// returns one has no checked DAE denotation. The definedness certificate also
/// carries the totality proof that keeps a generated aggregate seed dead.
fn require_total_outputs(
    function: &rumoca_core::Function,
    definitions: &FunctionDefinitions,
) -> Result<(), ToDaeError> {
    for output in &function.outputs {
        let name = VarName::new(&output.name);
        if !definitions.is_total(&name) {
            return Err(ToDaeError::unsupported_flat(
                "function output definition",
                format!(
                    "`{}` returns `{name}` without defining every declared element",
                    function.name
                ),
                output.span,
            ));
        }
    }
    Ok(())
}

/// Plan one statement sequence and prove its definedness certificate.
pub(super) fn validate_function_statements(
    statements: &[rumoca_core::Statement],
    context: FunctionValidationContext<'_>,
    definitions: &mut FunctionDefinitions,
) -> Result<Vec<FunctionStatementPlan>, ToDaeError> {
    let mut plans = plan_function_statements(statements, context)?;
    annotate_iteration_locals(statements, &mut plans, context)?;
    resolve_function_definitions(statements, &mut plans, context, definitions)?;
    Ok(plans)
}

/// Separate nonescaping per-iteration scratch from the fold's carried tuple.
///
/// This is deliberately conservative. A candidate must be a declared local,
/// have no incoming base or value read on any executed path,
/// nor a read after the loop or across an enclosing back edge. Anything
/// not proved here remains carried and keeps the older, more general semantics.
fn annotate_iteration_locals(
    statements: &[rumoca_core::Statement],
    plans: &mut [FunctionStatementPlan],
    context: FunctionValidationContext<'_>,
) -> Result<(), ToDaeError> {
    iteration_local_decisions::annotate(statements, plans, context)
}

enum LocalDefinition {
    /// Every read follows a whole write, even without using guard facts.
    Dominated,
    /// The entry value is dead only because its guard excludes the read.
    Guarded,
}

fn iteration_local_targets(
    lowering: &FunctionLoopLowering,
    (body, body_plans): (&[rumoca_core::Statement], &[FunctionStatementPlan]),
    (locals, generated): (&HashSet<VarName>, &HashSet<VarName>),
    (prefix, suffix, back_edges): (
        &[loop_compaction::StatementSequence<'_>],
        &[loop_compaction::StatementSequence<'_>],
        &[loop_compaction::StatementSequence<'_>],
    ),
    context: FunctionValidationContext<'_>,
) -> HashMap<VarName, LocalDefinition> {
    let FunctionLoopLowering::Fold { targets, .. } = lowering else {
        return HashMap::new();
    };
    let body = loop_compaction::StatementSequence {
        statements: body,
        plans: Some(body_plans),
    };
    let regions = std::iter::once(vec![body])
        .chain(suffix.iter().map(|sequence| vec![*sequence]))
        .chain(std::iter::once(back_edges.to_vec()))
        .collect::<Vec<_>>();
    // Each region is walked once for every candidate that no earlier region
    // has already shown to read its incoming value.
    let mut candidates = targets
        .iter()
        .filter(|target| !generated.contains(*target) && locals.contains(*target))
        .collect::<Vec<_>>();
    for region in &regions {
        if candidates.is_empty() {
            break;
        }
        let reads =
            loop_compaction::planned_sequences_read_incoming_names(region, &candidates, context);
        candidates = candidates
            .into_iter()
            .zip(reads)
            .filter_map(|(target, read)| (!read).then_some(target))
            .collect();
    }
    let mut decisions = keep_carried_with_entry_definition(candidates, &regions, prefix);
    for target in targets {
        if generated.contains(target)
            && loop_has_dominating_whole_definition(body.statements, body_plans, target, context)
        {
            decisions.insert(target.clone(), LocalDefinition::Dominated);
        }
    }
    decisions
}

/// Leave carried every candidate whose reads only a guard excludes from its
/// undefined paths, when a definition on every path reaches the loop.
///
/// Such a local leaves each iteration with a definition that exists only
/// where its guard holds. Reading it under that guard needs the checked
/// assigned-state read, which targets that cannot hold an optional
/// executed-path value refuse. A carried value instead enters the loop with
/// the definition made before it, and the guard facts still prove every
/// read. A candidate nothing defines before the loop keeps its
/// iteration-local slot, which needs no entry value.
fn keep_carried_with_entry_definition(
    candidates: Vec<&VarName>,
    regions: &[Vec<loop_compaction::StatementSequence<'_>>],
    prefix: &[loop_compaction::StatementSequence<'_>],
) -> HashMap<VarName, LocalDefinition> {
    let mut guard_dependent = vec![false; candidates.len()];
    for region in regions {
        let reads = loop_compaction::planned_sequences_structurally_read_incoming_names(
            region,
            &candidates,
        );
        for (flag, read) in guard_dependent.iter_mut().zip(reads) {
            *flag |= read;
        }
    }
    let defined = guard_dependent
        .contains(&true)
        .then(|| loop_compaction::planned_sequences_define_names(prefix, &candidates));
    candidates
        .into_iter()
        .zip(guard_dependent)
        .enumerate()
        .filter_map(|(index, (target, dependent))| {
            let definition = if !dependent {
                LocalDefinition::Dominated
            } else if defined.as_ref().is_some_and(|names| names[index]) {
                return None;
            } else {
                LocalDefinition::Guarded
            };
            Some((target.clone(), definition))
        })
        .collect()
}

/// Prove that one iteration defines `target` unconditionally before any
/// control-flow-owned definition or read can reach it.
///
/// This intentionally recognizes only a direct whole assignment in the loop's
/// statement sequence.  A definition nested under a rectangularization guard
/// does not dominate the inactive domain points, even when all of its active
/// uses are locally dominated; such a value still needs the fold's seeded
/// carried slot rather than an iteration-local slot with no entry value.
fn loop_has_dominating_whole_definition(
    statements: &[rumoca_core::Statement],
    plans: &[FunctionStatementPlan],
    target: &VarName,
    context: FunctionValidationContext<'_>,
) -> bool {
    debug_assert_eq!(statements.len(), plans.len());
    for (statement, plan) in statements.iter().zip(plans) {
        if loop_compaction::planned_statement_reads_incoming(statement, plan, target, context) {
            return false;
        }
        let defines_whole = match plan {
            FunctionStatementPlan::Assignment(assignment) => {
                assignment.target() == target && assignment.is_whole()
            }
            FunctionStatementPlan::RecordAssembly(assembly) => &assembly.target == target,
            FunctionStatementPlan::GeneratedBooleanAssignment {
                target: generated, ..
            } => generated == target,
            FunctionStatementPlan::MultiOutputCall { outputs, .. } => outputs
                .iter()
                .flatten()
                .any(|output| output.target() == target && output.is_whole()),
            _ => false,
        };
        if defines_whole {
            return true;
        }
        if statement_reads_target(statement, target) || statement_assigns_target(statement, target)
        {
            return false;
        }
    }
    false
}

fn statement_assigns_target(statement: &rumoca_core::Statement, target: &VarName) -> bool {
    match statement {
        rumoca_core::Statement::Assignment { comp, .. } => &comp.to_var_name() == target,
        rumoca_core::Statement::FunctionCall { outputs, .. } => outputs
            .iter()
            .flatten()
            .any(|output| &output.to_var_name() == target),
        rumoca_core::Statement::For { equations, .. } => equations
            .iter()
            .any(|statement| statement_assigns_target(statement, target)),
        rumoca_core::Statement::While { block, .. } => block
            .stmts
            .iter()
            .any(|statement| statement_assigns_target(statement, target)),
        rumoca_core::Statement::If {
            cond_blocks,
            else_block,
            ..
        } => {
            cond_blocks.iter().any(|block| {
                block
                    .stmts
                    .iter()
                    .any(|statement| statement_assigns_target(statement, target))
            }) || else_block.as_ref().is_some_and(|statements| {
                statements
                    .iter()
                    .any(|statement| statement_assigns_target(statement, target))
            })
        }
        rumoca_core::Statement::When { blocks, .. } => blocks.iter().any(|block| {
            block
                .stmts
                .iter()
                .any(|statement| statement_assigns_target(statement, target))
        }),
        rumoca_core::Statement::Reinit { variable, .. } => &variable.to_var_name() == target,
        rumoca_core::Statement::Assert { .. }
        | rumoca_core::Statement::Empty { .. }
        | rumoca_core::Statement::Return { .. }
        | rumoca_core::Statement::Break { .. } => false,
    }
}

/// Prove the checked owner shape of one statement sequence.
///
/// Definedness is a separate pass because the array-assembly coalescing below
/// rewrites whole runs of element writes into one aggregate owner, and only the
/// coalesced plan says which value each statement actually defines.
pub(super) fn plan_function_statements(
    statements: &[rumoca_core::Statement],
    context: FunctionValidationContext<'_>,
) -> Result<Vec<FunctionStatementPlan>, ToDaeError> {
    let (mut staged_records, staged_members) = plan_staged_record_assemblies(statements, context)?;
    let mut staged_record_fields = context.staged_record_fields.clone();
    let mut plans = Vec::with_capacity(statements.len());
    let mut index = 0usize;
    while index < statements.len() {
        let statement_context = FunctionValidationContext {
            staged_record_fields: &staged_record_fields,
            ..context
        };
        if let Some(guard) = function_returns::generated_boolean_definition(
            &statements[index],
            context.generated_booleans,
        )? {
            validate_function_expression_with_roles(
                &guard.value,
                statement_context.roles,
                statement_context.flat,
                statement_context.shapes,
            )?;
            plans.push(FunctionStatementPlan::GeneratedBooleanAssignment {
                mutable: guard.mutable,
                target: guard.target.clone(),
                value: guard.value.clone(),
                span: guard.span,
                proven_reads: Vec::new(),
                selected: super::assignment_conditionals::selected_capture(
                    &guard.target,
                    &guard.value,
                    guard.span,
                    statement_context,
                )?,
            });
            index += 1;
            continue;
        }
        if let Some(assertion) = function_assertion(&statements[index], statement_context.flat)? {
            plans.push(plan_proven_function_assertion(
                assertion,
                statement_context,
            )?);
            index += 1;
            continue;
        }
        if let Some(assembly) = staged_records.remove(&index) {
            let count = assembly.statement_count;
            let staged_field = FunctionRecordFieldCoordinate {
                target: assembly.target.clone(),
                field: assembly.field.name.clone(),
            };
            let finalizes_record = assembly.finalize_fields.is_some();
            let target = assembly.target.clone();
            plans.push(FunctionStatementPlan::RecordFieldAssembly(assembly));
            plans.extend(
                std::iter::repeat_with(|| FunctionStatementPlan::RecordFieldAssemblyMember)
                    .take(count - 1),
            );
            if finalizes_record {
                staged_record_fields.retain(|field| field.target != target);
            } else {
                staged_record_fields.insert(staged_field);
            }
            index += count;
            continue;
        }
        if staged_members.contains(&index) {
            unreachable!("a staged record member follows its owning field assembly")
        }
        if let Some((assembly, count)) =
            validate_record_output_assembly(statements, index, statement_context)?
        {
            plans.push(FunctionStatementPlan::RecordAssembly(assembly));
            plans.extend(
                std::iter::repeat_with(|| FunctionStatementPlan::RecordAssemblyMember)
                    .take(count - 1),
            );
            index += count;
            continue;
        }
        plans.push(plan_one_function_statement(
            &statements[index],
            statement_context,
        )?);
        index += 1;
    }
    coalesce_function_array_assemblies(statements, &mut plans, context)?;
    Ok(plans)
}

fn plan_one_function_statement(
    statement: &rumoca_core::Statement,
    context: FunctionValidationContext<'_>,
) -> Result<FunctionStatementPlan, ToDaeError> {
    match statement {
        rumoca_core::Statement::Assignment { comp, value, span } => {
            require_span(*span, "function assignment")?;
            let assignment = validate_function_assignment_target(context, comp, *span)?;
            validate_function_expression_with_roles(
                value,
                context.roles,
                context.flat,
                context.shapes,
            )?;
            Ok(FunctionStatementPlan::Assignment(assignment))
        }
        rumoca_core::Statement::For { .. } => validate_function_loop(statement, context),
        rumoca_core::Statement::If {
            cond_blocks,
            else_block,
            span,
        } => plan_function_conditional(cond_blocks, else_block.as_deref(), *span, context),
        rumoca_core::Statement::FunctionCall {
            comp,
            args,
            outputs,
            span,
        } => plan_function_multi_output_call(
            MultiOutputCallStatement {
                callee: comp,
                args,
                outputs,
                span: *span,
            },
            context,
        ),
        rumoca_core::Statement::While { .. } => Err(unsupported_statement(
            statement,
            "unbounded function while loop",
            "function loop domain",
            format!(
                "a `while` loop of `{}` has no translation-time iteration bound: its condition {}",
                context.function.name,
                loop_compaction::UNBOUNDED_LOOP_DOMAIN
            ),
        )),
        _ => Err(unsupported_statement(
            statement,
            "unsupported function body statement",
            "function statement",
            format!(
                "`{}` contains a statement without a checked DAE owner",
                context.function.name
            ),
        )),
    }
}

#[derive(Clone, Copy)]
pub(in crate::construction) struct FunctionAssertion<'statement> {
    pub(in crate::construction) condition: &'statement Expression,
    pub(in crate::construction) message: &'statement Expression,
    pub(in crate::construction) level: dae::AssertionLevel,
    pub(in crate::construction) span: Span,
}

/// The MLS §8.3.7 level of one function assertion whose level flattening
/// settled.
fn function_assertion_level(
    level: Option<&Expression>,
    span: Span,
) -> Result<dae::AssertionLevel, ToDaeError> {
    match flat::AssertionLevel::of_settled(level) {
        Some(flat::AssertionLevel::Error) => Ok(dae::AssertionLevel::Error),
        Some(flat::AssertionLevel::Warning) => Ok(dae::AssertionLevel::Warning),
        None => Err(dae::DaeConstructionError::UnsupportedAssertionLevel { span }.into()),
    }
}

/// Recognize MLS §8.3.7 `assert` in both statement shapes Flat retains.
///
/// Algorithm syntax reaches Flat as a zero-output call to the predefined
/// operator, while some producers use the dedicated statement. A declared
/// function named `assert` remains an ordinary user call: exact Flat function
/// identity wins over the predefined short name.
pub(in crate::construction) fn function_assertion<'statement>(
    statement: &'statement rumoca_core::Statement,
    flat: &flat::Model,
) -> Result<Option<FunctionAssertion<'statement>>, ToDaeError> {
    match statement {
        rumoca_core::Statement::Assert {
            condition,
            message,
            level,
            span,
        } => Ok(Some(FunctionAssertion {
            condition,
            message,
            level: function_assertion_level(level.as_deref(), *span)?,
            span: *span,
        })),
        rumoca_core::Statement::FunctionCall {
            comp,
            args,
            outputs,
            span,
        } if outputs.iter().all(Option::is_none) => {
            let name = comp.as_str();
            if comp
                .resolved_function()
                .and_then(|resolved| flat.get_function_instance(resolved.instance_id))
                .is_some()
                || rumoca_core::runtime_flow_action_function_short_name(name) != Some("assert")
            {
                return Ok(None);
            }
            let (condition, message, level) = match args.as_slice() {
                [condition, message] => (condition, message, None),
                [condition, message, level] => (condition, message, Some(level)),
                _ => {
                    return Err(ToDaeError::unsupported_flat(
                        "function assertion",
                        "the predefined `assert` statement requires condition, message, and an optional level",
                        *span,
                    ));
                }
            };
            Ok(Some(FunctionAssertion {
                condition,
                message,
                level: function_assertion_level(level, *span)?,
                span: *span,
            }))
        }
        _ => Ok(None),
    }
}

/// Prove that one function assertion has no executable failure path.
///
/// Function bodies lower to pure result DAGs, so an assertion that is not
/// settled needs a call-scoped flow-action owner rather than a value-expression
/// substitute. The specialization environment is exact for the Integer,
/// enumeration, and Boolean inputs carried by its key; only an exact `true`
/// proof permits semantic erasure.
fn plan_proven_function_assertion(
    assertion: FunctionAssertion<'_>,
    context: FunctionValidationContext<'_>,
) -> Result<FunctionStatementPlan, ToDaeError> {
    require_span(assertion.span, "function body assertion")?;
    validate_function_expression_with_roles(
        assertion.condition,
        context.roles,
        context.flat,
        context.shapes,
    )?;
    validate_function_expression_with_roles(
        assertion.message,
        context.roles,
        context.flat,
        context.shapes,
    )?;
    let proved = context
        .shapes
        .proven_value(assertion.condition)
        .or_else(|| {
            context.shapes.uniform_record_field(
                assertion.condition,
                context.flat,
                context.loop_binders,
            )
        });
    if proved == Some(ProvenValue::Boolean(true)) {
        return Ok(FunctionStatementPlan::ProvenAssertion);
    }
    if !context.call_scoped_actions {
        return Err(ToDaeError::unsupported_flat(
            "function assertion",
            format!(
                "`{}` contains an assertion inside a runtime branch or loop without a nested flow-action owner",
                context.function.name
            ),
            assertion.span,
        ));
    }
    Ok(FunctionStatementPlan::RuntimeAssertion {
        proven_reads: Vec::new(),
    })
}

fn validate_function_assignment_target(
    context: FunctionValidationContext<'_>,
    component: &rumoca_core::ComponentReference,
    span: Span,
) -> Result<FunctionAssignmentPlan, ToDaeError> {
    let (target, subscripts) = match component.parts() {
        [target] => (VarName::new(&target.ident), &target.subs),
        [root, field]
            if root.subs.is_empty()
                && context
                    .function
                    .outputs
                    .iter()
                    .chain(&context.function.locals)
                    .any(|value| {
                        value.name == root.ident
                            && value.type_class == Some(rumoca_core::ClassType::Record)
                    }) =>
        {
            (component.to_var_name(), &field.subs)
        }
        _ => {
            return Err(ToDaeError::unsupported_flat(
                "function assignment target",
                "a mutable function value must resolve to one value or one exact record field",
                span,
            ));
        }
    };
    if context.shapes.get(&target).is_none() && context.shapes.runtime_axes(&target).is_none() {
        return Err(ToDaeError::unsupported_flat(
            "function assignment target",
            format!(
                "`{}.{}` is not a whole mutable function value",
                context.function.name, target
            ),
            span,
        ));
    }
    validate_function_subscripts(subscripts, context)?;
    Ok(FunctionAssignmentPlan {
        target,
        subscripts: subscripts.clone().into_boxed_slice(),
        proven_reads: Vec::new(),
        base_reads: Vec::new(),
        seed: None,
        opens_carry: false,
    })
}

pub(super) struct MultiOutputCallStatement<'statement> {
    pub(super) callee: &'statement rumoca_core::Reference,
    pub(super) args: &'statement [Expression],
    pub(super) outputs: &'statement [Option<rumoca_core::ComponentReference>],
    pub(super) span: Span,
}

/// Prove the checked owner of an MLS §11.2.1.1 multi-result call statement.
///
/// MLS §11.2.1.1 writes the statement as
/// `"(" output-expression-list ")" ":=" component-reference function-call-args`
/// and states: "A function with n results needs m≤n receiving variables on the
/// left-hand side, and the variables are assigned from left to right." An
/// omitted receiver — `(out1, , out3)` — is a hole in that list, not a value.
///
/// The DAE owns one call expression per *read* result ordinal (the same
/// `call(function, ordinal, ..)` node an MLS §11.2.1 single-result call builds
/// at ordinal 0), so a receiving slot becomes an ordinary whole-value
/// definition of its target and an omitted slot becomes nothing at all.
fn plan_function_multi_output_call(
    call: MultiOutputCallStatement<'_>,
    context: FunctionValidationContext<'_>,
) -> Result<FunctionStatementPlan, ToDaeError> {
    require_span(call.span, "function multi-result call statement")?;
    let Some(component) = call.callee.component_ref() else {
        return Err(ToDaeError::unsupported_flat(
            "function call statement",
            "a multi-result call statement requires one structured function reference",
            call.span,
        ));
    };
    if component.parts().iter().any(|part| !part.subs.is_empty()) {
        return Err(ToDaeError::unsupported_flat(
            "function call statement",
            "a multi-result call statement requires one resolved, unsubscripted function",
            call.span,
        ));
    }
    // A statement call that reads no result defines nothing, so no DAE owner
    // observes it. MLS §12.3 admits such a call for its effect, but this body
    // has no effect owner either way.
    if call.outputs.iter().all(Option::is_none) {
        return Err(ToDaeError::unsupported_flat(
            "function call statement",
            format!(
                "`{}` calls `{}` as a statement without reading a result, which the canonical \
                 DAE has no owner for",
                context.function.name,
                call.callee.var_name()
            ),
            call.span,
        ));
    }
    let callee_name = call.callee.var_name();
    let Some(resolved) = call.callee.resolved_function() else {
        return Err(ToDaeError::unsupported_flat(
            "function call statement",
            format!("`{callee_name}` has no exact Flat function instance"),
            call.span,
        ));
    };
    let Some(callee) = context.flat.get_function_instance(resolved.instance_id) else {
        return Err(ToDaeError::unsupported_flat(
            "function call statement",
            format!("`{callee_name}` is not a declared function of the flat model"),
            call.span,
        ));
    };
    // MLS §12.6 makes a record constructor an expression-only callable: it has
    // one result and no statement form, so it never owns a receiving list.
    if callee.is_constructor {
        return Err(ToDaeError::unsupported_flat(
            "function call statement",
            format!(
                "`{callee_name}` is a record constructor, which owns no multi-result call statement"
            ),
            call.span,
        ));
    }
    // MLS §12.4.3 and §11.2.1.1 evaluate the right-hand call *once* and then
    // assign the receiving variables. The canonical DAE has no multi-result
    // node: it owns one `call(function, ordinal, ..)` per result read, so a
    // statement that reads k results denotes k invocations. That is
    // indistinguishable from one evaluation only for a function whose result
    // depends on nothing but its arguments. `body_is_pure` is exactly that
    // predicate: MLS 3.7 §12.3 treats an MLS §12.9 external body that declared
    // no purity as impure, which is the form rumoca already reports as
    // deprecated (WR001). Such callees are refused by name rather than being
    // silently invoked once per receiver.
    if !callee.body_is_pure() {
        return Err(ToDaeError::unsupported_flat(
            "function call statement",
            format!(
                "MLS §12.4.3 evaluates a multi-result call once, but the canonical DAE reads each \
                 result as its own call: `{callee_name}` is an impure external function, whose \
                 repeated invocation is not its single evaluation"
            ),
            call.span,
        ));
    }
    if call.outputs.len() > callee.outputs.len() {
        return Err(ToDaeError::unsupported_flat(
            "function call statement",
            format!(
                "MLS §11.2.1.1 admits at most one receiving variable per result: `{callee_name}` declares {} but the call site writes {}",
                callee.outputs.len(),
                call.outputs.len()
            ),
            call.span,
        ));
    }
    for argument in call.args {
        validate_function_expression_with_roles(
            argument,
            context.roles,
            context.flat,
            context.shapes,
        )?;
    }
    let key = context
        .shape_analysis
        .call_key(call.callee, call.args, context.shapes, call.span)?;
    let certificate = context
        .shape_analysis
        .certificate(&key)
        .expect("call_key proves the certificate it returns a key for");
    plan_multi_output_call_receivers(call, callee_name, certificate, context)
}

fn plan_multi_output_call_receivers(
    call: MultiOutputCallStatement<'_>,
    callee_name: &VarName,
    certificate: &FunctionShapeCertificate,
    context: FunctionValidationContext<'_>,
) -> Result<FunctionStatementPlan, ToDaeError> {
    if let Some(assembly) =
        plan_record_multi_output_assembly(call.outputs, certificate, call.span, context)?
    {
        return Ok(FunctionStatementPlan::RecordMultiOutputAssembly(assembly));
    }
    let mut outputs = Vec::with_capacity(call.outputs.len());
    for (ordinal, target) in call.outputs.iter().enumerate() {
        let Some(target) = target else {
            outputs.push(None);
            continue;
        };
        outputs.push(Some(plan_multi_output_receiver(
            target,
            ordinal,
            callee_name,
            certificate,
            call.span,
            context,
        )?));
    }
    Ok(FunctionStatementPlan::MultiOutputCall {
        outputs,
        argument_reads: Vec::new(),
    })
}

fn plan_record_multi_output_assembly(
    outputs: &[Option<rumoca_core::ComponentReference>],
    certificate: &FunctionShapeCertificate,
    span: Span,
    context: FunctionValidationContext<'_>,
) -> Result<Option<FunctionRecordCallAssemblyPlan>, ToDaeError> {
    let Some(Some(first)) = outputs.first() else {
        return Ok(None);
    };
    let [root, _] = first.parts() else {
        return Ok(None);
    };
    let Some(target) = context
        .function
        .outputs
        .iter()
        .chain(&context.function.locals)
        .find(|value| {
            value.name == root.ident && value.type_class == Some(rumoca_core::ClassType::Record)
        })
    else {
        return Ok(None);
    };
    let constructor = record_constructor(target, context)?;
    if outputs.len() != constructor.inputs.len() || outputs.iter().any(Option::is_none) {
        return Ok(None);
    }

    let mut fields = Vec::with_capacity(constructor.inputs.len());
    for field in &constructor.inputs {
        let field_def_id = field.def_id.ok_or_else(|| {
            ToDaeError::unsupported_flat(
                "record output assembly",
                format!(
                    "`{}.{}` has no exact field identity",
                    target.name, field.name
                ),
                field.span,
            )
        })?;
        let Some((ordinal, receiver)) =
            outputs.iter().enumerate().find_map(|(ordinal, receiver)| {
                let receiver = receiver.as_ref()?;
                let [candidate_root, candidate_field] = receiver.parts() else {
                    return None;
                };
                (candidate_root.ident == target.name
                    && candidate_field.ident == field.name
                    && candidate_field.def_id == field_def_id
                    && candidate_root.subs.is_empty()
                    && candidate_field.subs.is_empty())
                .then_some((ordinal, candidate_field))
            })
        else {
            return Ok(None);
        };
        let expected = field
            .dimensions()
            .iter()
            .map(|extent| u32::try_from(*extent))
            .collect::<Result<Vec<_>, _>>()
            .map_err(|_| {
                ToDaeError::unsupported_flat(
                    "record output assembly",
                    format!("`{}.{}` has an invalid extent", target.name, receiver.ident),
                    span,
                )
            })?;
        let Some(result) = certificate
            .results
            .get(ordinal)
            .and_then(|result| result.fixed())
        else {
            return Ok(None);
        };
        if *result != expected {
            return Err(ToDaeError::unsupported_flat(
                "record output assembly",
                format!(
                    "`{}.{}` has shape {:?}, but result {} has shape {:?}",
                    target.name,
                    field.name,
                    expected,
                    ordinal + 1,
                    result
                ),
                span,
            ));
        }
        fields.push(FunctionRecordCallField {
            name: VarName::new(&field.name),
            result_ordinal: ordinal,
        });
    }
    Ok(Some(FunctionRecordCallAssemblyPlan {
        argument_reads: Vec::new(),
        target: VarName::new(&target.name),
        fields,
    }))
}

/// Prove one receiving variable of an MLS §11.2.1.1 multi-result call.
fn plan_multi_output_receiver(
    target: &rumoca_core::ComponentReference,
    ordinal: usize,
    callee_name: &VarName,
    certificate: &FunctionShapeCertificate,
    span: Span,
    context: FunctionValidationContext<'_>,
) -> Result<FunctionAssignmentPlan, ToDaeError> {
    let plan = validate_function_assignment_target(context, target, span)?;
    // MLS §12.4.3: "The type of each component reference in the list must agree
    // with the type of the corresponding output component." (SPEC_0022
    // FUNC-025). The proven result shape is the one the constructed callee
    // actually returns. A certified whole runtime receiver keeps its
    // descriptor, with DAE checking both value types before the group commits.
    if plan.subscripts().is_empty()
        && !context.shapes.tuple_extent_checks(plan.target()).is_empty()
        && matches!(
            certificate.results.get(ordinal),
            Some(function_shapes::FunctionValueShape::Runtime(_))
        )
    {
        return Ok(plan);
    }
    let Some(declared) = call_free_target_shape(target, context.shapes, |extent, _| extent) else {
        return Err(ToDaeError::unsupported_flat(
            "function call statement",
            format!(
                "receiving variable `{}` has no proven shape in this specialization",
                plan.target()
            ),
            span,
        ));
    };
    let result = certificate
        .results
        .get(ordinal)
        .and_then(|result| result.fixed())
        .ok_or_else(|| {
            ToDaeError::unsupported_flat(
                "function call statement",
                format!("`{callee_name}` proves no fixed result shape for ordinal {ordinal}"),
                span,
            )
        })?;
    if &declared != result {
        return Err(ToDaeError::unsupported_flat(
            "function call statement",
            format!(
                "receiving variable `{}` has shape {declared:?} but result {ordinal} of \
                 `{callee_name}` has shape {result:?}",
                plan.target()
            ),
            span,
        ));
    }
    Ok(plan)
}

/// Prove the MLS §12.4.4 definedness certificate of one planned sequence.
///
/// Every statement reads only values whose elements already have a definition,
/// every element write names the aggregate seed it starts from, and every
/// conditional joins exactly the values it can define on all of its paths.
pub(super) fn resolve_function_definitions(
    statements: &[rumoca_core::Statement],
    plans: &mut [FunctionStatementPlan],
    context: FunctionValidationContext<'_>,
    definitions: &mut FunctionDefinitions,
) -> Result<(), ToDaeError> {
    resolve_sequence_definitions(statements, plans, context, definitions, None)
}

/// Resolve one statement sequence; `definedness` is present exactly for the
/// function's top-level sequence, the only one that admits path-partial
/// values behind definedness assertions.
fn resolve_sequence_definitions(
    statements: &[rumoca_core::Statement],
    plans: &mut [FunctionStatementPlan],
    context: FunctionValidationContext<'_>,
    definitions: &mut FunctionDefinitions,
    mut definedness: Option<&mut FunctionDefinednessPlan>,
) -> Result<(), ToDaeError> {
    debug_assert_eq!(statements.len(), plans.len());
    let seeds = seed_guarded_sequence_scratch(statements, plans, context, definitions)?;
    let later_uses = definedness
        .is_some()
        .then(|| later_top_level_uses(statements, plans, context.function));
    let mut index = 0usize;
    while index < statements.len() {
        if let (Some(plan), Some(later_uses)) = (definedness.as_deref_mut(), &later_uses) {
            let function = VarName::new(context.function.name.as_str());
            before_top_level_statement(
                statements,
                plans,
                index,
                later_uses,
                definitions,
                plan,
                &|local| {
                    context
                        .shape_analysis
                        .absent_fields()
                        .carries_field_local(&function, local)
                },
            );
        }
        let count = match &mut plans[index] {
            FunctionStatementPlan::RecordFieldAssembly(assembly) => {
                resolve_record_field_assembly_definitions(
                    &statements[index..index + assembly.statement_count],
                    assembly,
                    context,
                    definitions,
                )?;
                assembly.statement_count
            }
            plan => {
                if let FunctionStatementPlan::RecordAssembly(assembly) = plan {
                    assembly.reads = require_record_assembly_readable(
                        &statements[index..index + assembly.statement_count],
                        context,
                        definitions,
                    )?;
                }
                resolve_function_definition(
                    &statements[index],
                    &mut plans[index],
                    context,
                    definitions,
                )?;
                1
            }
        };
        if definedness.is_some() {
            after_top_level_statement(statements, plans, index, definitions);
        }
        definitions.advance_facts_over(&statements[index..index + count], context);
        index += count;
    }
    confine_guarded_seeds(statements, seeds, context, definitions);
    Ok(())
}

fn extend_unique_reads(reads: &mut Vec<(VarName, Span)>, new: Vec<(VarName, Span)>) {
    for read in new {
        if !reads.contains(&read) {
            reads.push(read);
        }
    }
}

/// A record assembly reads its field values where its group stands.
fn require_record_assembly_readable(
    statements: &[rumoca_core::Statement],
    context: FunctionValidationContext<'_>,
    definitions: &FunctionDefinitions,
) -> Result<Vec<(VarName, Span)>, ToDaeError> {
    let mut reads = Vec::new();
    for statement in statements {
        if let rumoca_core::Statement::Assignment { value, span, .. } = statement {
            definitions.require_readable(value, context, *span)?;
            extend_unique_reads(
                &mut reads,
                definitions.proven_assignment_reads(value, context, *span),
            );
        }
    }
    Ok(reads)
}

fn resolve_record_field_assembly_definitions(
    statements: &[rumoca_core::Statement],
    assembly: &mut FunctionRecordFieldAssemblyPlan,
    context: FunctionValidationContext<'_>,
    definitions: &mut FunctionDefinitions,
) -> Result<(), ToDaeError> {
    for statement in statements {
        let rumoca_core::Statement::Assignment { value, span, .. } = statement else {
            unreachable!("record field assembly contains assignments")
        };
        definitions.require_readable(value, context, *span)?;
        extend_unique_reads(
            &mut assembly.reads,
            definitions.proven_assignment_reads(value, context, *span),
        );
    }
    let staged = function_record_field_name(&assembly.target, &assembly.field.name);
    definitions.define_whole(&staged);
    if assembly.finalize_fields.is_some() {
        definitions.define_whole(&assembly.target);
    }
    Ok(())
}

fn resolve_function_definition(
    statement: &rumoca_core::Statement,
    plan: &mut FunctionStatementPlan,
    context: FunctionValidationContext<'_>,
    definitions: &mut FunctionDefinitions,
) -> Result<(), ToDaeError> {
    match (statement, plan) {
        (statement, FunctionStatementPlan::ProvenAssertion) => {
            resolve_function_assertion_definition(statement, false, context, definitions)?
        }
        (statement, FunctionStatementPlan::RuntimeAssertion { proven_reads }) => {
            resolve_function_assertion_definition(statement, true, context, definitions)?;
            *proven_reads = proven_assertion_reads(statement, context, definitions);
        }
        (
            _,
            FunctionStatementPlan::GeneratedBooleanAssignment {
                target,
                value,
                span,
                proven_reads,
                selected,
                ..
            },
        ) => {
            if let Some(selected) = selected {
                resolve_function_definition(
                    &selected.source,
                    &mut selected.plan,
                    context,
                    definitions,
                )?;
                definitions.assign_facts(target, value, context);
            } else {
                resolve_generated_boolean_definition(
                    value,
                    target,
                    *span,
                    proven_reads,
                    context,
                    definitions,
                )?;
            }
        }
        (
            rumoca_core::Statement::Assignment { value, span, .. },
            FunctionStatementPlan::Assignment(assignment),
        ) => {
            resolve_function_assignment_definition(value, *span, assignment, context, definitions)?
        }
        (
            statement @ rumoca_core::Statement::If { .. },
            plan @ (FunctionStatementPlan::If { .. } | FunctionStatementPlan::ProvenBranch { .. }),
        ) => resolve_function_conditional_definition(statement, plan, context, definitions)?,
        (
            rumoca_core::Statement::For {
                indices,
                equations,
                span,
            },
            FunctionStatementPlan::For {
                domain,
                lowering,
                statements: body,
                source_depth,
                ..
            },
        ) => resolve_function_loop_definitions(
            (indices, equations, *span),
            (domain, *source_depth, lowering, body),
            context,
            definitions,
        )?,
        (
            rumoca_core::Statement::FunctionCall { args, span, .. },
            FunctionStatementPlan::MultiOutputCall {
                outputs,
                argument_reads,
            },
        ) => resolve_multi_output_definitions(
            args,
            *span,
            (outputs, argument_reads),
            context,
            definitions,
        )?,
        (
            rumoca_core::Statement::FunctionCall { args, span, .. },
            FunctionStatementPlan::RecordMultiOutputAssembly(assembly),
        ) => resolve_record_multi_output(args, *span, assembly, context, definitions)?,
        (_, FunctionStatementPlan::ArrayAssembly(assembly)) => {
            definitions.define_whole(&assembly.target)
        }
        (_, FunctionStatementPlan::RecordAssembly(assembly)) => {
            definitions.define_whole(&assembly.target)
        }
        (_, FunctionStatementPlan::ArrayAssemblyMember)
        | (_, FunctionStatementPlan::RecordAssemblyMember)
        | (_, FunctionStatementPlan::RecordFieldAssemblyMember) => {}
        (_, FunctionStatementPlan::RecordFieldAssembly(_)) => {
            unreachable!("record field assemblies are resolved with their source run")
        }
        _ => unreachable!("function planning aligns statement and plan shapes"),
    }
    Ok(())
}

fn resolve_function_conditional_definition(
    statement: &rumoca_core::Statement,
    plan: &mut FunctionStatementPlan,
    context: FunctionValidationContext<'_>,
    definitions: &mut FunctionDefinitions,
) -> Result<(), ToDaeError> {
    match (statement, plan) {
        (
            rumoca_core::Statement::If {
                cond_blocks,
                else_block,
                span,
            },
            FunctionStatementPlan::If {
                branches,
                fallback,
                targets,
                condition_reads,
            },
        ) => {
            *targets = resolve_planned_conditional(
                (cond_blocks, else_block.as_deref(), *span),
                FunctionConditionalPlans {
                    branches,
                    fallback: fallback.as_mut(),
                    condition_reads,
                },
                context,
                definitions,
            )?
        }
        (
            rumoca_core::Statement::If {
                cond_blocks,
                else_block,
                ..
            },
            FunctionStatementPlan::ProvenBranch {
                selected,
                statements: branch,
            },
        ) => {
            // MLS §11.5 executes exactly these statements, so they carry
            // the definedness certificate straight into the enclosing
            // sequence: nothing about the values they own is conditional.
            let selected =
                selected_conditional_statements(cond_blocks, else_block.as_deref(), *selected);
            resolve_function_definitions(selected, branch, context, definitions)?;
        }
        _ => unreachable!("a conditional plan owns its source conditional"),
    }
    Ok(())
}

fn resolve_planned_conditional(
    source: (
        &[rumoca_core::StatementBlock],
        Option<&[rumoca_core::Statement]>,
        Span,
    ),
    plan: FunctionConditionalPlans<'_>,
    context: FunctionValidationContext<'_>,
    definitions: &mut FunctionDefinitions,
) -> Result<Vec<VarName>, ToDaeError> {
    resolve_function_conditional(source.0, source.1, plan, source.2, context, definitions)
}

fn resolve_generated_boolean_definition(
    value: &Expression,
    target: &VarName,
    span: Span,
    proven_reads: &mut Vec<(VarName, Span)>,
    context: FunctionValidationContext<'_>,
    definitions: &mut FunctionDefinitions,
) -> Result<(), ToDaeError> {
    definitions.require_readable(value, context, span)?;
    *proven_reads = definitions.proven_assignment_reads(value, context, span);
    definitions.define_whole(target);
    // The capture holds its condition's value from here on, so a branch it
    // selects later sees that condition's facts.
    definitions.assign_facts(target, value, context);
    Ok(())
}

fn prove_call_argument_reads(
    arguments: &[Expression],
    span: Span,
    context: FunctionValidationContext<'_>,
    definitions: &FunctionDefinitions,
) -> Result<Vec<(VarName, Span)>, ToDaeError> {
    let mut reads = Vec::new();
    // MLS §11.2.1.1 reads every argument before defining receivers.
    for argument in arguments {
        definitions.require_readable(argument, context, span)?;
        reads.extend(definitions.proven_assignment_reads(argument, context, span));
    }
    Ok(reads)
}

fn resolve_record_multi_output(
    arguments: &[Expression],
    span: Span,
    assembly: &mut FunctionRecordCallAssemblyPlan,
    context: FunctionValidationContext<'_>,
    definitions: &mut FunctionDefinitions,
) -> Result<(), ToDaeError> {
    assembly.argument_reads = prove_call_argument_reads(arguments, span, context, definitions)?;
    definitions.define_whole(&assembly.target);
    Ok(())
}

fn resolve_function_assertion_definition(
    statement: &rumoca_core::Statement,
    reads_message: bool,
    context: FunctionValidationContext<'_>,
    definitions: &mut FunctionDefinitions,
) -> Result<(), ToDaeError> {
    let assertion = function_assertion(statement, context.flat)?
        .expect("an assertion plan owns an assertion statement");
    definitions.require_readable(assertion.condition, context, assertion.span)?;
    if reads_message {
        definitions.require_readable(assertion.message, context, assertion.span)?;
    }
    Ok(())
}

/// The mutable values a runtime assertion reads that are defined on its path
/// only: construction checks each one where the assertion is evaluated, as it
/// does for the reads of an assignment.
fn proven_assertion_reads(
    statement: &rumoca_core::Statement,
    context: FunctionValidationContext<'_>,
    definitions: &FunctionDefinitions,
) -> Vec<(VarName, Span)> {
    let assertion = function_assertion(statement, context.flat)
        .expect("the assertion was resolved")
        .expect("an assertion plan owns an assertion statement");
    let mut reads =
        definitions.proven_assignment_reads(assertion.condition, context, assertion.span);
    extend_unique_reads(
        &mut reads,
        definitions.proven_assignment_reads(assertion.message, context, assertion.span),
    );
    reads
}

fn resolve_multi_output_definitions(
    arguments: &[Expression],
    span: Span,
    planned: (
        &mut [Option<FunctionAssignmentPlan>],
        &mut Vec<(VarName, Span)>,
    ),
    context: FunctionValidationContext<'_>,
    definitions: &mut FunctionDefinitions,
) -> Result<(), ToDaeError> {
    let (outputs, argument_reads) = planned;
    *argument_reads = prove_call_argument_reads(arguments, span, context, definitions)?;
    for plan in outputs.iter_mut().flatten() {
        for expression in plan.subscripts().iter().filter_map(subscript_expression) {
            definitions.require_readable(expression, context, span)?;
        }
        if plan.is_whole() {
            define_whole_assignment(plan, span, context, definitions)?;
        } else {
            let seed =
                definitions.write_elements(plan.target(), plan.subscripts(), context, span)?;
            plan.seed = plan.seed.take().or(seed);
        }
    }
    Ok(())
}

/// Dead entry storage never grants definedness. A local whose whole writes
/// dominate all reads needs no placeholder. Seeding it would make the
/// conditional publish scratch that only one branch observes.
fn define_whole_assignment(
    assignment: &mut FunctionAssignmentPlan,
    span: Span,
    context: FunctionValidationContext<'_>,
    definitions: &mut FunctionDefinitions,
) -> Result<(), ToDaeError> {
    if definitions.folds.is_active()
        && !context.dominated_locals.contains(assignment.target())
        && !definitions.is_defined(assignment.target())
        && !definitions.has_join_value(assignment.target())
        && assignment.seed.is_none()
    {
        assignment.seed = Some(definitions.whole_loop_seed(assignment.target(), context, span)?);
        assignment.opens_carry = true;
    }
    definitions.define_whole(assignment.target());
    Ok(())
}

/// Prove what one assignment reads and record what it defines.
fn resolve_function_assignment_definition(
    value: &Expression,
    span: Span,
    assignment: &mut FunctionAssignmentPlan,
    context: FunctionValidationContext<'_>,
    definitions: &mut FunctionDefinitions,
) -> Result<(), ToDaeError> {
    definitions.require_readable(value, context, span)?;
    assignment.proven_reads = definitions.proven_assignment_reads(value, context, span);
    for expression in assignment
        .subscripts
        .iter()
        .filter_map(subscript_expression)
    {
        definitions.require_readable(expression, context, span)?;
        assignment
            .proven_reads
            .extend(definitions.proven_assignment_reads(expression, context, span));
    }
    if assignment.is_whole() {
        return define_whole_assignment(assignment, span, context, definitions);
    }
    assignment.base_reads = definitions.proven_carried_entry_reads(
        std::slice::from_ref(assignment.target()),
        context,
        span,
    );
    let seed =
        definitions.write_elements(&assignment.target, &assignment.subscripts, context, span)?;
    assignment.seed = assignment.seed.take().or(seed);
    Ok(())
}

fn subscript_expression(subscript: &Subscript) -> Option<&Expression> {
    match subscript {
        rumoca_core::Subscript::Expr { expr, .. } => Some(expr),
        rumoca_core::Subscript::Index { .. } | rumoca_core::Subscript::Colon { .. } => None,
    }
}

pub(super) fn validate_function_subscripts(
    subscripts: &[Subscript],
    context: FunctionValidationContext<'_>,
) -> Result<(), ToDaeError> {
    validate_specialized_subscripts(
        crate::construction::FUNCTION_BODY_CALLS,
        subscripts,
        context.roles,
        context.shapes,
    )?;
    for subscript in subscripts {
        if let rumoca_core::Subscript::Expr { expr, .. } = subscript {
            validate_known_function_calls(expr, context.flat)?;
        }
    }
    Ok(())
}
