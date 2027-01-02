//! Array-native projection of reachable Modelica functions into GALEC.

mod declarations;
pub(super) mod finite_counter_bounds;
mod guard_fusion;
mod indexed_update;
mod loop_invariants;
mod tensor_loops;
mod update_aliasing;
mod value_dependencies;

use super::*;
use declarations::{FunctionDeclarations, function_declarations};
pub(super) use guard_fusion::{
    coalesce_correlated_guards, fuse_guarded_tensor_loop, merge_guarded_tensor_loops,
};
pub(super) use loop_invariants::{partition_by_dependence, partition_tensor_prefixes};
pub(super) use value_dependencies::{
    collect_defined_names, expression_depends_on, statement_depends_on,
};

use indexed_update::{lower_indexed_function_update, preserves_function_target};
/// Only the contraction-fission recognizer still asks this.
pub(super) use tensor_loops::is_reorderable;
pub(super) use tensor_loops::nest_tensor_loops;
pub(in crate::lower) use update_aliasing::same_index;
use update_aliasing::{GroupDefinition, UpdatedAggregate, order_by_value_dependency};

pub(super) fn lower_reachable<'a, 'dae>(
    view: dae::DaeView<'dae>,
    definitions: &rumoca_phase_structural::CausalDefinitions<'dae>,
    roots: HashSet<u32>,
    emission: EmissionFacts<'a>,
) -> Result<Vec<gast::UserFunction>, GalecTargetError> {
    let mut pending = roots.into_iter().collect::<Vec<_>>();
    pending.sort_unstable();
    let mut lowered = HashMap::new();
    while let Some(raw) = pending.pop() {
        if lowered.contains_key(&raw) {
            continue;
        }
        let id =
            view.function_id(raw as usize)
                .ok_or_else(|| GalecTargetError::LoweringInternal {
                    detail: format!("reachable function identity {raw} does not resolve"),
                })?;
        let (function, calls) = lower_function(view, definitions, id, emission)?;
        lowered.insert(raw, function);
        for call in calls {
            if !lowered.contains_key(&call) {
                pending.push(call);
            }
        }
    }
    let mut functions = lowered.into_iter().collect::<Vec<_>>();
    functions.sort_by_key(|(id, _)| *id);
    Ok(functions
        .into_iter()
        .map(|(_, function)| function)
        .collect())
}

pub(super) fn is_directly_lowerable<'dae>(
    view: dae::DaeView<'dae>,
    function: dae::FunctionId<'dae>,
) -> bool {
    let Some(function) = view.function(function) else {
        return false;
    };
    if function.is_external() || function.result_types().is_empty() {
        return false;
    }
    function
        .parameters()
        .all(|parameter| is_direct_value_type(view, parameter.value_type()))
        && function
            .result_types()
            .iter()
            .all(|result| is_direct_value_type(view, result))
        && function
            .values()
            .all(|value| is_direct_value_type(view, value.value_type()))
}

fn is_direct_value_type<'dae>(
    view: dae::DaeView<'dae>,
    value_type: dae::ValueTypeId<'dae>,
) -> bool {
    let Some(ty) = view.value_type(value_type) else {
        return false;
    };
    !ty.is_record()
        || (ty.dimensions().is_empty()
            && (0..ty.record_field_count()).all(|ordinal| {
                view.record_field(value_type, ordinal)
                    .and_then(|(_, field)| view.value_type(field))
                    .is_some_and(|field| !field.is_record())
            }))
}

pub(super) fn function_name(
    view: dae::DaeView<'_>,
    function: dae::FunctionView<'_>,
) -> Result<gast::Name, GalecTargetError> {
    let duplicate_count = (0..view.function_count())
        .filter_map(|index| view.function_id(index))
        .filter_map(|id| view.function(id))
        .filter(|candidate| candidate.name() == function.name())
        .count();
    let name = if duplicate_count > 1 {
        format!(
            "{}_specialization_{}",
            function.name(),
            function.id().index()
        )
    } else {
        function.name().to_string()
    };
    crate::mangle::galec_variable_name(&name)
}

pub(super) fn parameter_name(
    parameter: dae::FunctionParameterView<'_>,
) -> Result<gast::Name, GalecTargetError> {
    crate::mangle::galec_variable_name(parameter.name().as_str())
}

pub(super) fn value_name(
    value: dae::FunctionValueView<'_>,
) -> Result<gast::Name, GalecTargetError> {
    crate::mangle::galec_variable_name(value.name().as_str())
}

pub(super) fn record_value_field_name(
    value: dae::FunctionValueView<'_>,
    field: &rumoca_core::VarName,
) -> Result<gast::Name, GalecTargetError> {
    crate::mangle::galec_variable_name(&format!("{}.{}", value.name(), field))
}

pub(super) fn record_parameter_field_name(
    parameter: dae::FunctionParameterView<'_>,
    field: &rumoca_core::VarName,
) -> Result<gast::Name, GalecTargetError> {
    crate::mangle::galec_variable_name(&format!("{}.{}", parameter.name(), field))
}

pub(super) fn flattened_result_index<'dae>(
    view: dae::DaeView<'dae>,
    function: dae::FunctionView<'dae>,
    selected_output: u32,
    selected_field: Option<u32>,
) -> Option<usize> {
    let mut flattened = 0;
    for (output, result) in function.result_types().iter().enumerate() {
        let ty = view.value_type(result)?;
        if !ty.is_record() {
            if output == selected_output as usize && selected_field.is_none() {
                return Some(flattened);
            }
            flattened += 1;
            continue;
        }
        for field in 0..ty.record_field_count() {
            if output == selected_output as usize && selected_field == Some(field as u32) {
                return Some(flattened);
            }
            flattened += 1;
        }
    }
    None
}

pub(super) fn dimensions(extents: &[u32]) -> Vec<gast::Dimension> {
    extents
        .iter()
        .map(|extent| gast::Dimension::Expr(gast::Expression::Integer(i64::from(*extent))))
        .collect()
}

fn lower_function<'a, 'dae>(
    view: dae::DaeView<'dae>,
    definitions: &rumoca_phase_structural::CausalDefinitions<'dae>,
    id: dae::FunctionId<'dae>,
    emission: EmissionFacts<'a>,
) -> Result<(gast::UserFunction, HashSet<u32>), GalecTargetError> {
    if !is_directly_lowerable(view, id) {
        return Err(unsupported(
            "galec-user-function",
            "reachable Modelica function is external, has no result, or uses a nested record value type that the GALEC profile cannot represent"
                .to_owned(),
            view.function(id)
                .expect("checked function identity resolves")
                .declaration()
                .span(),
        ));
    }
    let function = view
        .function(id)
        .expect("checked function identity resolves");
    let variables = HashMap::new();
    let previous = HashMap::new();
    let mut lowerer =
        ExpressionLowerer::with_do_step_effects(view, definitions, &variables, &previous)
            .with_emission(emission);
    lowerer.function_scope = Some(id);
    let FunctionDeclarations {
        parameters,
        mut locals,
    } = function_declarations(view, function)?;
    let mut statements = Vec::new();
    for statement in function.statements() {
        lower_function_statement(view, statement, &mut lowerer, &mut statements)?;
    }
    let statements = coalesce_correlated_guards(statements);
    locals.extend(lowerer.take_temporary_locals());
    let calls = lowerer.take_called_user_functions();
    Ok((
        gast::UserFunction {
            kind: gast::FunctionKind::Stateless,
            name: function_name(view, function)?,
            signals: Vec::new(),
            parameters,
            locals,
            statements,
            span: function.declaration().span(),
        },
        calls,
    ))
}

/// Names of the function locals a statement list may assign, including inside
/// nested loops and conditional groups.
///
/// Structural only: it reads targets, never expressions, so it is cheap enough
/// to run at each block boundary and cannot depend on lowering having happened.
fn assigned_local_names<'dae>(
    view: dae::DaeView<'dae>,
    statements: dae::FunctionStatements<'dae>,
) -> HashSet<String> {
    let mut assigned = HashSet::new();
    collect_assigned_local_names(view, statements, &mut assigned);
    assigned
}

fn collect_assigned_local_names<'dae>(
    view: dae::DaeView<'dae>,
    statements: dae::FunctionStatements<'dae>,
    assigned: &mut HashSet<String>,
) {
    for statement in statements {
        match statement {
            dae::FunctionStatementView::Assignment { definition } => {
                insert_definition_target(view, definition, assigned);
            }
            dae::FunctionStatementView::AssignmentGroup { definitions, .. } => {
                for definition in definitions.iter() {
                    insert_definition_target(view, definition, assigned);
                }
            }
            dae::FunctionStatementView::For {
                statements: body, ..
            } => collect_assigned_local_names(view, body, assigned),
            dae::FunctionStatementView::Conditional { conditional } => {
                for branch in conditional
                    .branches()
                    .chain(std::iter::once(conditional.fallback()))
                {
                    collect_assigned_local_names(view, branch.statements(), assigned);
                }
            }
            dae::FunctionStatementView::Procedure { .. }
            | dae::FunctionStatementView::RequireAssigned { .. }
            | dae::FunctionStatementView::CarryAssigned { .. }
            | dae::FunctionStatementView::Assertion { .. } => {}
        }
    }
}

fn insert_definition_target<'dae>(
    view: dae::DaeView<'dae>,
    definition: dae::FunctionDefinitionView<'dae>,
    assigned: &mut HashSet<String>,
) {
    if let Some(target) = view
        .function(definition.id().function())
        .expect("checked function identity resolves")
        .values()
        .find(|value| value.id() == definition.target())
    {
        assigned.insert(target.name().as_str().to_owned());
    }
}

fn lower_function_statement<'a, 'dae>(
    view: dae::DaeView<'dae>,
    statement: dae::FunctionStatementView<'dae>,
    lowerer: &mut ExpressionLowerer<'a, 'dae>,
    statements: &mut Vec<gast::Spanned<gast::Statement>>,
) -> Result<(), GalecTargetError> {
    match statement {
        dae::FunctionStatementView::Assignment { definition } => {
            lower_function_assignment(view, definition, lowerer, statements)?;
            lowerer.finish_statement_group();
        }
        dae::FunctionStatementView::AssignmentGroup { definitions } => {
            let group = definitions.iter().collect::<Vec<_>>();
            let group = order_by_value_dependency(view, &group, |definition| GroupDefinition {
                target: definition.target(),
                value: definition.rhs(),
                span: definition.provenance().span(),
            })?;
            let outer = lowerer.carry_assigned_primitives(group.carried);
            let lowered = group.ordered.into_iter().try_for_each(|definition| {
                lower_function_assignment(view, definition, lowerer, statements)
            });
            lowerer.carry_assigned_primitives(outer);
            lowered?;
            lowerer.finish_statement_group();
        }
        dae::FunctionStatementView::Conditional { conditional } => {
            lower_owned_function_conditional(view, conditional, lowerer, statements)?;
            lowerer.finish_statement_group();
        }
        dae::FunctionStatementView::Procedure { provenance, .. } => {
            return Err(function_assertions::unsupported_procedure(
                provenance.span(),
            ));
        }
        dae::FunctionStatementView::RequireAssigned { provenance, .. }
        | dae::FunctionStatementView::CarryAssigned { provenance, .. } => {
            return Err(unsupported(
                "function-assigned-state",
                "GALEC function projection does not represent an optional executed-path value"
                    .to_owned(),
                provenance.span(),
            ));
        }
        dae::FunctionStatementView::Assertion {
            level: dae::AssertionLevel::Warning,
            ..
        } => {}
        dae::FunctionStatementView::Assertion {
            condition,
            level: dae::AssertionLevel::Error,
            provenance,
            ..
        } => {
            lowerer.lower_function_assertion(condition, provenance.span())?;
            statements.extend(lowerer.take_prefix_statements());
        }
        dae::FunctionStatementView::For {
            fold,
            statements: body,
            provenance,
        } => {
            finite_counter_bounds::lower_loop(
                view,
                fold,
                body,
                provenance.span(),
                lowerer,
                statements,
            )?;
            lowerer.finish_statement_group();
        }
    }
    Ok(())
}

struct LoweredFunctionConditionalBranch {
    prefix: Vec<gast::Spanned<gast::Statement>>,
    condition: gast::Expression,
    body: Vec<gast::Spanned<gast::Statement>>,
    span: Span,
}

fn lower_owned_function_conditional<'a, 'dae>(
    view: dae::DaeView<'dae>,
    conditional: dae::FunctionConditionalBodyView<'dae>,
    lowerer: &mut ExpressionLowerer<'a, 'dae>,
    statements: &mut Vec<gast::Spanned<gast::Statement>>,
) -> Result<(), GalecTargetError> {
    let identity = vec![
        conditional.id().function().index(),
        conditional.id().ordinal(),
    ];
    let entry_materialization = lowerer.conditional_materialization_snapshot();
    let mut reaching_bounds = ConditionalIntegerBounds::enter(lowerer);
    let mut branches = Vec::new();
    for (ordinal, (condition_id, branch)) in conditional
        .conditions()
        .zip(conditional.branches())
        .enumerate()
    {
        reaching_bounds.start_arm(lowerer);
        let prefix_start = lowerer.pending_prefix_statements.len();
        let condition = lowerer.lower(condition_id)?;
        let span = view
            .expression(condition_id)
            .expect("checked condition resolves")
            .provenance()
            .span();
        require_boolean(&condition, span)?;
        let prefix = lowerer.pending_prefix_statements.split_off(prefix_start);
        let condition_materialization = lowerer.conditional_materialization_snapshot();
        let body = lower_owned_function_branch(view, branch, ordinal, &identity, lowerer)?;
        lowerer.restore_conditional_materialization(&condition_materialization);
        reaching_bounds.finish_arm(lowerer);
        branches.push(LoweredFunctionConditionalBranch {
            prefix,
            condition: condition.expression,
            body,
            span,
        });
    }
    reaching_bounds.start_arm(lowerer);
    let fallback = lower_owned_function_branch(
        view,
        conditional.fallback(),
        branches.len(),
        &identity,
        lowerer,
    )?;
    lowerer.restore_conditional_materialization(&entry_materialization);
    reaching_bounds.finish_arm(lowerer);
    reaching_bounds.commit(lowerer);
    statements.extend(nest_function_conditional_branches(branches, fallback));
    Ok(())
}

fn lower_owned_function_branch<'a, 'dae>(
    view: dae::DaeView<'dae>,
    branch: dae::FunctionBranchView<'dae>,
    ordinal: usize,
    identity: &[u32],
    lowerer: &mut ExpressionLowerer<'a, 'dae>,
) -> Result<Vec<gast::Spanned<gast::Statement>>, GalecTargetError> {
    let ordinal = u32::try_from(ordinal).map_err(|_| GalecTargetError::LoweringInternal {
        detail: "function branch ordinal exceeds capacity".to_owned(),
    })?;
    lowerer
        .conditional_activation_path
        .push(ConditionalActivationKey {
            kind: ConditionalActivationKind::OwnedFunctionConditional,
            operands: identity.to_vec(),
            branch: ordinal,
        });
    let mut body = Vec::new();
    let result = branch
        .statements()
        .try_for_each(|statement| lower_function_statement(view, statement, lowerer, &mut body));
    lowerer.conditional_activation_path.pop();
    result?;
    Ok(body)
}

fn nest_function_conditional_branches(
    branches: Vec<LoweredFunctionConditionalBranch>,
    mut fallback: Vec<gast::Spanned<gast::Statement>>,
) -> Vec<gast::Spanned<gast::Statement>> {
    for branch in branches.into_iter().rev() {
        let mut statements = branch.prefix;
        statements.push(gast::Spanned::new(
            gast::Statement::If(gast::IfStatement::new(
                vec![gast::IfBranch {
                    condition: gast::Condition::Expression(branch.condition),
                    body: branch.body,
                    span: branch.span,
                }],
                Some(fallback),
            )),
            branch.span,
        ));
        fallback = statements;
    }
    fallback
}

fn lower_function_assignment<'a, 'dae>(
    view: dae::DaeView<'dae>,
    definition: dae::FunctionDefinitionView<'dae>,
    lowerer: &mut ExpressionLowerer<'a, 'dae>,
    statements: &mut Vec<gast::Spanned<gast::Statement>>,
) -> Result<(), GalecTargetError> {
    let target = view
        .function(definition.id().function())
        .expect("checked function identity resolves")
        .values()
        .find(|value| value.id() == definition.target())
        .expect("checked function definition target resolves");
    lower_function_value_assignment(
        view,
        target,
        definition.rhs(),
        definition.provenance().span(),
        lowerer,
        statements,
    )?;
    if let Some(bounds) = lowerer.finite_counter_bounds.range(definition.id()) {
        lowerer
            .local_integer_bounds
            .insert(value_name(target)?.lexeme().to_owned(), bounds);
    }
    Ok(())
}

fn lower_function_value_assignment<'a, 'dae>(
    view: dae::DaeView<'dae>,
    target: dae::FunctionValueView<'dae>,
    expression: dae::ExprId<'dae>,
    span: Span,
    lowerer: &mut ExpressionLowerer<'a, 'dae>,
    statements: &mut Vec<gast::Spanned<gast::Statement>>,
) -> Result<(), GalecTargetError> {
    let target_type = view
        .value_type(target.value_type())
        .expect("checked function target type resolves");
    if lower_shared_record_assignment(
        view,
        target,
        target_type,
        expression,
        span,
        lowerer,
        statements,
    )? {
        return Ok(());
    }
    if let dae::ExpressionOperation::Conditional(operands) = view
        .expression(expression)
        .expect("checked function assignment expression resolves")
        .operation()
    {
        lower_conditional_function_value_assignment(
            view, target, operands, span, lowerer, statements,
        )?;
        if !target_type.is_record() {
            lowerer.remember_joined_assignment(expression.index(), value_name(target)?);
        }
        return Ok(());
    }
    if preserves_function_target(view, target, expression) {
        if !target_type.is_record() {
            lowerer.remember_primitive_assignment(expression.index(), value_name(target)?);
        }
        return Ok(());
    }
    if let Some(updates) =
        lower_indexed_function_update(view, target, target_type, expression, lowerer, span)?
    {
        statements.extend(lowerer.drain_prefix_statements());
        statements.extend(updates);
        lowerer.remember_primitive_assignment(expression.index(), value_name(target)?);
        return Ok(());
    }
    if target_type.is_record() {
        lower_record_function_assignment(
            view,
            target,
            target_type,
            expression,
            span,
            lowerer,
            statements,
        )
    } else {
        lower_primitive_function_assignment(
            target,
            target_type,
            expression,
            span,
            lowerer,
            statements,
        )?;
        lowerer.remember_primitive_assignment(expression.index(), value_name(target)?);
        Ok(())
    }
}

fn lower_shared_record_assignment<'a, 'dae>(
    view: dae::DaeView<'dae>,
    target: dae::FunctionValueView<'dae>,
    target_type: &dae::ValueType,
    expression: dae::ExprId<'dae>,
    span: Span,
    lowerer: &mut ExpressionLowerer<'a, 'dae>,
    statements: &mut Vec<gast::Spanned<gast::Statement>>,
) -> Result<bool, GalecTargetError> {
    if !target_type.is_record()
        || !target_type.dimensions().is_empty()
        || !lowerer
            .materialized_shared_record_fields
            .contains_key(&(expression.index(), 0))
    {
        return Ok(false);
    }
    for ordinal in 0..target_type.record_field_count() {
        let (field_name, _) = view
            .record_field(target.value_type(), ordinal)
            .expect("checked shared record target field resolves");
        let value = lowerer
            .materialized_shared_record_fields
            .get(&(expression.index(), ordinal))
            .expect("checked shared record materializes every field")
            .clone();
        let destination = gast::Reference::local(record_value_field_name(target, field_name)?);
        if matches!(&value, gast::Expression::Ref(source) if same_local_reference(&destination, source))
        {
            continue;
        }
        statements.push(gast::Spanned::new(
            gast::Statement::Assignment {
                target: destination,
                value,
            },
            span,
        ));
    }
    Ok(true)
}

fn lower_conditional_function_value_assignment<'a, 'dae>(
    view: dae::DaeView<'dae>,
    target: dae::FunctionValueView<'dae>,
    operands: dae::ExpressionOperands<'dae>,
    span: Span,
    lowerer: &mut ExpressionLowerer<'a, 'dae>,
    statements: &mut Vec<gast::Spanned<gast::Statement>>,
) -> Result<(), GalecTargetError> {
    materialize_common_record_conditionals(view, operands, lowerer, statements)?;
    let activation_operands = conditional_activation_operands(operands);
    let entry_materialization = lowerer.conditional_materialization_snapshot();
    let mut reaching_bounds = ConditionalIntegerBounds::enter(lowerer);
    let mut branches = Vec::with_capacity(operands.len() / 2);
    for ordinal in (0..operands.len() - 1).step_by(2) {
        reaching_bounds.start_arm(lowerer);
        let condition_id = operands
            .get(ordinal)
            .expect("checked conditional assignment condition");
        let prefix_start = lowerer.pending_prefix_statements.len();
        let condition = lowerer.lower(condition_id)?;
        require_boolean(&condition, span)?;
        let prefix = lowerer.pending_prefix_statements.split_off(prefix_start);
        let condition_materialization = lowerer.conditional_materialization_snapshot();
        lowerer
            .conditional_activation_path
            .push(ConditionalActivationKey {
                kind: ConditionalActivationKind::FunctionConditional,
                operands: activation_operands.clone(),
                branch: u32::try_from(ordinal / 2).map_err(|_| {
                    GalecTargetError::LoweringInternal {
                        detail: "nested function conditional branch exceeds capacity".to_owned(),
                    }
                })?,
            });
        let mut body = Vec::new();
        lower_function_value_assignment(
            view,
            target,
            operands
                .get(ordinal + 1)
                .expect("checked conditional assignment branch value"),
            span,
            lowerer,
            &mut body,
        )?;
        lowerer.conditional_activation_path.pop();
        lowerer.restore_conditional_materialization(&condition_materialization);
        reaching_bounds.finish_arm(lowerer);
        branches.push(LoweredFunctionConditionalBranch {
            prefix,
            condition: condition.expression,
            body,
            span,
        });
    }
    lowerer
        .conditional_activation_path
        .push(ConditionalActivationKey {
            kind: ConditionalActivationKind::FunctionConditional,
            operands: activation_operands,
            branch: u32::try_from(operands.len() / 2).map_err(|_| {
                GalecTargetError::LoweringInternal {
                    detail: "nested function conditional fallback exceeds capacity".to_owned(),
                }
            })?,
        });
    reaching_bounds.start_arm(lowerer);
    let mut fallback = Vec::new();
    lower_function_value_assignment(
        view,
        target,
        operands
            .get(operands.len() - 1)
            .expect("checked conditional assignment fallback"),
        span,
        lowerer,
        &mut fallback,
    )?;
    lowerer.conditional_activation_path.pop();
    lowerer.restore_conditional_materialization(&entry_materialization);
    reaching_bounds.finish_arm(lowerer);
    reaching_bounds.commit(lowerer);
    statements.extend(nest_function_conditional_branches(branches, fallback));
    Ok(())
}

fn materialize_common_record_conditionals<'a, 'dae>(
    view: dae::DaeView<'dae>,
    operands: dae::ExpressionOperands<'dae>,
    lowerer: &mut ExpressionLowerer<'a, 'dae>,
    statements: &mut Vec<gast::Spanned<gast::Statement>>,
) -> Result<(), GalecTargetError> {
    let value_roots = (1..operands.len() - 1)
        .step_by(2)
        .chain(std::iter::once(operands.len() - 1))
        .map(|ordinal| operands.get(ordinal).expect("checked conditional value"))
        .collect::<Vec<_>>();
    let mut common: Option<HashSet<u32>> = None;
    for root in value_roots {
        let mut descendants = HashSet::new();
        dae::for_each_expression(view, root, |id, _| {
            descendants.insert(id.index());
        });
        common = Some(match common {
            Some(current) => current.intersection(&descendants).copied().collect(),
            None => descendants,
        });
    }
    let mut candidates = common.unwrap_or_default().into_iter().collect::<Vec<_>>();
    candidates.sort_unstable();
    for raw in candidates {
        let Some(expression) = view.expression_id(raw as usize) else {
            continue;
        };
        let node = view
            .expression(expression)
            .expect("checked common record expression resolves");
        if !node.value_type().is_record()
            || !node.value_type().dimensions().is_empty()
            || !matches!(node.operation(), dae::ExpressionOperation::Conditional(_))
            || function_assertions::expression_calls_function_with_actions(view, expression)
            || lowerer
                .materialized_shared_record_fields
                .contains_key(&(raw, 0))
        {
            continue;
        }
        statements.extend(materialize_shared_record(view, expression, lowerer)?);
    }
    Ok(())
}

fn materialize_shared_record<'a, 'dae>(
    view: dae::DaeView<'dae>,
    expression: dae::ExprId<'dae>,
    lowerer: &mut ExpressionLowerer<'a, 'dae>,
) -> Result<Vec<gast::Spanned<gast::Statement>>, GalecTargetError> {
    let node = view
        .expression(expression)
        .expect("checked shared record expression resolves");
    let record_type = node.value_type();
    let span = node.provenance().span();
    let mut statements = Vec::new();
    let mut fields = Vec::with_capacity(record_type.record_field_count());
    for ordinal in 0..record_type.record_field_count() {
        let (field_name, field_type_id) = view
            .record_field(node.value_type_id(), ordinal)
            .expect("checked shared record field resolves");
        let field_type = view
            .value_type(field_type_id)
            .expect("checked shared record field type resolves");
        let name = crate::mangle::galec_variable_name(&format!(
            "rumoca.tmp.shared.expr{}.{}",
            expression.index(),
            field_name
        ))?;
        lowerer.temporary_locals.push(gast::VariableDeclaration {
            ty: gast::TypeRef::Primitive(scalar_type(
                field_type.scalar_type(),
                field_name.as_str(),
                span,
            )?),
            name: name.clone(),
            dimensions: dimensions(field_type.dimensions()),
            range: gast::RangeAttributes::default(),
            span,
        });
        if let Some(lowered) = lower_tensor_function_assignment(
            TensorAssignment {
                target: name.clone(),
                target_type: field_type,
                expression,
                record_field: Some(ordinal),
                aggregate: None,
                span,
            },
            lowerer,
        )? {
            statements.extend(lowered.before);
            if let Some(nested) = lowered.nested {
                statements.push(nested);
            }
        } else {
            let value = lowerer.lower_aggregate_record_field(expression, ordinal, field_type_id)?;
            statements.extend(lowerer.drain_prefix_statements());
            statements.push(gast::Spanned::new(
                gast::Statement::Assignment {
                    target: gast::Reference::local(name.clone()),
                    value,
                },
                span,
            ));
        }
        fields.push((
            (expression.index(), ordinal),
            gast::Expression::Ref(gast::Reference::local(name)),
        ));
    }
    lowerer.materialized_shared_record_fields.extend(fields);
    Ok(statements)
}

fn lower_record_function_assignment<'a, 'dae>(
    view: dae::DaeView<'dae>,
    target: dae::FunctionValueView<'dae>,
    target_type: &dae::ValueType,
    expression: dae::ExprId<'dae>,
    span: Span,
    lowerer: &mut ExpressionLowerer<'a, 'dae>,
    statements: &mut Vec<gast::Spanned<gast::Statement>>,
) -> Result<(), GalecTargetError> {
    if let Some(call) =
        lowerer.lower_direct_record_call_assignment(expression, target, target_type, span)?
    {
        statements.extend(lowerer.drain_prefix_statements());
        statements.push(call);
        return Ok(());
    }
    let mut record_statements = Vec::new();
    for ordinal in 0..target_type.record_field_count() {
        lower_record_function_field(
            view,
            target,
            expression,
            span,
            ordinal,
            lowerer,
            &mut record_statements,
        )?;
    }
    statements.extend(merge_guarded_tensor_loops(record_statements));
    Ok(())
}

fn lower_record_function_field<'a, 'dae>(
    view: dae::DaeView<'dae>,
    target: dae::FunctionValueView<'dae>,
    expression: dae::ExprId<'dae>,
    span: Span,
    ordinal: usize,
    lowerer: &mut ExpressionLowerer<'a, 'dae>,
    statements: &mut Vec<gast::Spanned<gast::Statement>>,
) -> Result<(), GalecTargetError> {
    let (field_name, field_type) = view
        .record_field(target.value_type(), ordinal)
        .expect("checked record target field resolves");
    let field_view = view
        .value_type(field_type)
        .expect("checked record target field type resolves");
    if let Some(lowered) = lower_tensor_function_assignment(
        TensorAssignment {
            target: record_value_field_name(target, field_name)?,
            target_type: field_view,
            expression,
            record_field: Some(ordinal),
            aggregate: None,
            span,
        },
        lowerer,
    )? {
        statements.extend(lowered.before);
        if let Some(nested) = lowered.nested
            && !is_identity_assignment_tree(&nested)
        {
            statements.push(nested);
        }
        return Ok(());
    }
    let value = lowerer.lower_aggregate_record_field(expression, ordinal, field_type)?;
    statements.extend(lowerer.drain_prefix_statements());
    let target = gast::Reference::local(record_value_field_name(target, field_name)?);
    if matches!(&value, gast::Expression::Ref(source) if same_local_reference(&target, source)) {
        return Ok(());
    }
    statements.push(gast::Spanned::new(
        gast::Statement::Assignment { target, value },
        span,
    ));
    Ok(())
}

fn is_identity_assignment_tree(statement: &gast::Spanned<gast::Statement>) -> bool {
    match &statement.node {
        gast::Statement::Assignment { target, value } => {
            matches!(value, gast::Expression::Ref(source) if same_local_reference(target, source))
        }
        gast::Statement::For(loop_statement) if loop_statement.body.len() == 1 => {
            is_identity_assignment_tree(&loop_statement.body[0])
        }
        _ => false,
    }
}

fn same_local_reference(lhs: &gast::Reference, rhs: &gast::Reference) -> bool {
    let (gast::Reference::Local(lhs), gast::Reference::Local(rhs)) = (lhs, rhs) else {
        return false;
    };
    lhs.name.lexeme() == rhs.name.lexeme() && lhs.subscripts == rhs.subscripts
}

fn lower_primitive_function_assignment<'a, 'dae>(
    target: dae::FunctionValueView<'dae>,
    target_type: &dae::ValueType,
    expression: dae::ExprId<'dae>,
    span: Span,
    lowerer: &mut ExpressionLowerer<'a, 'dae>,
    statements: &mut Vec<gast::Spanned<gast::Statement>>,
) -> Result<(), GalecTargetError> {
    let target_name = value_name(target)?;
    if let Some(call) =
        lowerer.lower_direct_aggregate_call_assignment(expression, target_name.clone(), span)?
    {
        statements.extend(lowerer.drain_prefix_statements());
        statements.push(call);
        return Ok(());
    }
    if let Some(lowered) = lower_tensor_function_assignment(
        TensorAssignment {
            target: target_name.clone(),
            target_type,
            expression,
            record_field: None,
            aggregate: Some(UpdatedAggregate {
                value: target,
                rank: target_type.dimensions().len(),
            }),
            span,
        },
        lowerer,
    )? {
        statements.extend(lowered.before);
        if let Some(nested) = lowered.nested {
            statements.push(nested);
        }
        return Ok(());
    }
    let target_scalar = scalar_type(target_type.scalar_type(), target.name().as_str(), span)?;
    let value = lowerer.lower_aggregate_expression_as(expression, target_scalar)?;
    statements.extend(lowerer.drain_prefix_statements());
    // Carry the assigned range forward so a later subscript by this local can
    // be proven in bounds. `pivotRow := n - reverseIndex + 1` is the shape that
    // matters: an index derived from a loop binder, then used to subscript in
    // the same body. The record is narrowed at each control-flow join (a
    // conditional unions its arms, a loop drops what its body writes), so what
    // is remembered always bounds every value a reader can observe.
    if target_scalar == gast::ScalarType::Integer && target_type.dimensions().is_empty() {
        lowerer.remember_local_integer_bounds(target_name.clone(), &value);
    }
    statements.push(gast::Spanned::new(
        gast::Statement::Assignment {
            target: gast::Reference::local(target_name),
            value,
        },
        span,
    ));
    Ok(())
}

fn lower_function_for<'a, 'dae>(
    view: dae::DaeView<'dae>,
    fold: dae::FunctionFoldId<'dae>,
    body: dae::FunctionStatements<'dae>,
    span: Span,
    lowerer: &mut ExpressionLowerer<'a, 'dae>,
    statements: &mut Vec<gast::Spanned<gast::Statement>>,
) -> Result<(), GalecTargetError> {
    let fold_view = view
        .function_fold(fold)
        .expect("checked function fold resolves");
    let domain = view
        .domain(fold_view.domain())
        .expect("checked function fold domain resolves");
    let names = function_loop_names(fold, domain);
    let bounds_depth = lowerer.loop_index_bounds.len();
    for (binder, name) in domain.structured().binders.iter().zip(&names) {
        lowerer.loop_index_bounds.push(LoopIndexBound {
            name: name.clone(),
            minimum: binder.lower.min(binder.upper),
            maximum: binder.lower.max(binder.upper),
        });
    }
    lowerer.comprehension_frames.push(ComprehensionFrame {
        domain: fold_view.domain().index(),
        binders: names
            .iter()
            .cloned()
            .map(|name| gast::Expression::Ref(gast::Reference::local(name)))
            .collect(),
    });
    let mut lowered_body = Vec::new();
    for nested in body {
        lower_function_statement(view, nested, lowerer, &mut lowered_body)?;
    }
    lowerer.comprehension_frames.pop();
    lowerer.loop_index_bounds.truncate(bounds_depth);
    statements.extend(wrap_function_loops(domain, names, lowered_body, span));
    Ok(())
}

/// Whether the loop nest emitted for one fold always runs its body.
///
/// Every binder is emitted with a literal start, stop and step, so the nest runs
/// its body exactly when each binder's range holds at least one value. A fold
/// with no binder emits no loop at all and so runs its body once.
fn function_loop_runs_body<'dae>(
    view: dae::DaeView<'dae>,
    fold: dae::FunctionFoldId<'dae>,
) -> bool {
    let Some(fold_view) = view.function_fold(fold) else {
        return false;
    };
    let Some(domain) = view.domain(fold_view.domain()) else {
        return false;
    };
    domain
        .structured()
        .binders
        .iter()
        .all(|binder| match binder.step.signum() {
            1 => binder.lower <= binder.upper,
            -1 => binder.lower >= binder.upper,
            _ => false,
        })
}

fn function_loop_names(
    fold: dae::FunctionFoldId<'_>,
    domain: dae::DomainView<'_>,
) -> Vec<gast::Name> {
    domain
        .structured()
        .binders
        .iter()
        .enumerate()
        .map(|(ordinal, binder)| {
            gast::Name::ident(format!(
                "rumoca_loop_{}_{}_{}_{}",
                fold.function().index(),
                fold.ordinal(),
                binder.id,
                ordinal
            ))
        })
        .collect()
}

fn wrap_function_loops(
    domain: dae::DomainView<'_>,
    names: Vec<gast::Name>,
    mut body: Vec<gast::Spanned<gast::Statement>>,
    span: Span,
) -> Vec<gast::Spanned<gast::Statement>> {
    for (binder, name) in domain.structured().binders.iter().zip(names).rev() {
        body = vec![gast::Spanned::new(
            gast::Statement::for_loop(gast::ForLoop::new(
                Some(name),
                gast::Expression::Integer(binder.lower),
                (binder.step != 1).then_some(gast::Expression::Integer(binder.step)),
                gast::Expression::Integer(binder.upper),
                body,
            )),
            span,
        )];
    }
    body
}

struct TensorAssignment<'a, 'dae> {
    target: gast::Name,
    target_type: &'a dae::ValueType,
    expression: dae::ExprId<'dae>,
    record_field: Option<usize>,
    /// The storage the emitted element loop writes, when `target` names a
    /// whole function value and the right-hand side is that value's own
    /// assignment. `None` where the target is a materialization local, whose
    /// storage no right-hand side can name and which therefore cannot alias.
    aggregate: Option<UpdatedAggregate<'dae>>,
    span: Span,
}

struct LoweredTensorAssignment {
    before: Vec<gast::Spanned<gast::Statement>>,
    nested: Option<gast::Spanned<gast::Statement>>,
}

/// One elementwise leg of a tensor assignment: the per-axis iterator names,
/// their index expressions, the coerced element value, and the element scalar
/// type.
struct TensorElementValue {
    names: Vec<gast::Name>,
    indices: Vec<gast::Expression>,
    value: gast::Expression,
    scalar: gast::ScalarType,
}

fn lower_tensor_element_value<'a, 'dae>(
    assignment: &TensorAssignment<'_, 'dae>,
    lowerer: &mut ExpressionLowerer<'a, 'dae>,
) -> Result<TensorElementValue, GalecTargetError> {
    materialize_eager_aggregate_calls(assignment.expression, lowerer)?;
    let scalar = scalar_type(
        assignment.target_type.scalar_type(),
        assignment.target.lexeme(),
        assignment.span,
    )?;
    let names = assignment
        .target_type
        .dimensions()
        .iter()
        .enumerate()
        .map(|(axis, _)| {
            gast::Name::ident(format!(
                "rumoca_tensor_{}_{}_{}",
                lowerer.temporary_namespace, lowerer.temporary_counter, axis
            ))
        })
        .collect::<Vec<_>>();
    lowerer.temporary_counter += 1;
    let bounds_depth = lowerer.loop_index_bounds.len();
    for (name, &extent) in names.iter().zip(assignment.target_type.dimensions()) {
        lowerer.loop_index_bounds.push(LoopIndexBound {
            name: name.clone(),
            minimum: 1,
            maximum: i64::from(extent),
        });
    }
    let indices = names
        .iter()
        .cloned()
        .map(|name| gast::Expression::Ref(gast::Reference::local(name)))
        .collect::<Vec<_>>();
    let value = match assignment.record_field {
        Some(field) => lowerer.lower_record_field_at(
            assignment.expression,
            field,
            &indices,
            scalar,
            assignment.span,
        ),
        None => lowerer.lower_at(assignment.expression, &indices),
    };
    lowerer.loop_index_bounds.truncate(bounds_depth);
    let value = coerce(value?, scalar, assignment.span)?;
    Ok(TensorElementValue {
        names,
        indices,
        value,
        scalar,
    })
}

/// Materialize aggregate calls before scalar projection introduces a tensor
/// loop or index-selection branches.
///
/// The DAE call owner proves one source invocation. Eager traversal stops at
/// lazy control-flow owners, so moving these calls to the assignment prefix
/// preserves branch execution while ensuring every projection reads the same
/// materialized result.
pub(super) fn materialize_eager_aggregate_calls<'a, 'dae>(
    expression: dae::ExprId<'dae>,
    lowerer: &mut ExpressionLowerer<'a, 'dae>,
) -> Result<(), GalecTargetError> {
    let mut seen_expressions = HashSet::new();
    let mut seen_owners = HashSet::new();
    let mut calls = Vec::new();
    expression_functions::for_each_eager_call(
        lowerer.view,
        expression,
        &mut seen_expressions,
        &|_| None,
        &mut |site| {
            let expression_functions::EagerSite::Call { call, owner } = site else {
                return;
            };
            let node = lowerer
                .view
                .expression(call)
                .expect("checked eager call resolves");
            let dae::ExpressionOperation::Call { function, .. } = node.operation() else {
                unreachable!("eager call traversal reports only calls")
            };
            let aggregate =
                node.value_type().is_record() || !node.value_type().dimensions().is_empty();
            if aggregate
                && is_directly_lowerable(lowerer.view, function)
                && seen_owners.insert(owner)
            {
                calls.push(call);
            }
        },
    );
    for call in calls {
        lowerer.materialize_eager_call(call)?;
    }
    Ok(())
}

/// The assignment whose right-hand side is already one whole aggregate, moved
/// without an element loop.
///
/// A whole-array assignment reads its source in full before it stores, so a
/// source that is the target itself is a self-copy and needs no snapshot.
fn lower_direct_aggregate_move<'a, 'dae>(
    assignment: &TensorAssignment<'_, 'dae>,
    lowerer: &mut ExpressionLowerer<'a, 'dae>,
) -> Result<Option<LoweredTensorAssignment>, GalecTargetError> {
    let direct = match assignment.record_field {
        Some(field) => lowerer.direct_aggregate_record_field(assignment.expression, field)?,
        None => lowerer.direct_whole_aggregate_reference(assignment.expression)?,
    };
    Ok(direct.map(|value| LoweredTensorAssignment {
        before: lowerer.drain_prefix_statements(),
        nested: Some(gast::Spanned::new(
            gast::Statement::Assignment {
                target: gast::Reference::local(assignment.target.clone()),
                value,
            },
            assignment.span,
        )),
    }))
}

/// Which axes of the target this assignment stores at a single coordinate.
///
/// This is the one fact the emitted statements no longer carry: projection
/// replaces the source subscripts with coordinate arithmetic over the loop
/// iterators, so it is read off the checked DAE. The reads it exempts are
/// counted after projection instead, where the ones hoisted out of the loop
/// have already left.
///
/// A target without a named aggregate gets no exemption and is proven through
/// the identity rule alone: the region walk is stated over one whole function
/// value, so a record field's own region is not among the things it can name,
/// and a materialization local is not storage any right-hand side can name at
/// all.
fn stored_single_coordinate_axes<'dae>(
    assignment: &TensorAssignment<'_, 'dae>,
    view: dae::DaeView<'dae>,
) -> Vec<bool> {
    assignment.aggregate.as_ref().map_or_else(
        || vec![false; assignment.target_type.dimensions().len()],
        |aggregate| update_aliasing::single_coordinate_axes(view, aggregate, assignment.expression),
    )
}

fn lower_tensor_function_assignment<'a, 'dae>(
    assignment: TensorAssignment<'_, 'dae>,
    lowerer: &mut ExpressionLowerer<'a, 'dae>,
) -> Result<Option<LoweredTensorAssignment>, GalecTargetError> {
    if assignment.target_type.dimensions().is_empty() {
        return Ok(None);
    }
    if let Some(moved) = lower_direct_aggregate_move(&assignment, lowerer)? {
        return Ok(Some(moved));
    }
    let single_coordinate = stored_single_coordinate_axes(&assignment, lowerer.view);
    let TensorElementValue {
        names,
        indices,
        mut value,
        scalar,
    } = lower_tensor_element_value(&assignment, lowerer)?;
    let (mut before, mut body) =
        partition_tensor_prefixes(lowerer.drain_prefix_statements(), &names);
    let prologue = update_aliasing::snapshot_prologue(
        lowerer,
        &update_aliasing::SnapshotRewrite {
            target: &assignment.target,
            indices: &indices,
            single_coordinate: &single_coordinate,
        },
        update_aliasing::SnapshotShape {
            extents: assignment.target_type.dimensions(),
            scalar,
            span: assignment.span,
        },
        (&mut value, &mut body),
    );
    if body.is_empty()
        && let Some(source) = whole_array_move::provable_whole_array_move(
            lowerer,
            &value,
            &indices,
            assignment.target_type.dimensions(),
            scalar,
        )
    {
        return Ok(Some(update_aliasing::after_snapshot(
            prologue,
            LoweredTensorAssignment {
                before,
                nested: Some(gast::Spanned::new(
                    gast::Statement::Assignment {
                        target: gast::Reference::local(assignment.target),
                        value: gast::Expression::Ref(source),
                    },
                    assignment.span,
                )),
            },
        )));
    }
    body.push(gast::Spanned::new(
        gast::Statement::Assignment {
            target: gast::Reference::Local(gast::RefPart {
                name: assignment.target,
                subscripts: indices,
                span: assignment.span,
            }),
            value,
        },
        assignment.span,
    ));
    if let Some(fused) = fuse_guarded_tensor_loop(
        before.clone(),
        body.clone(),
        &names,
        assignment.target_type.dimensions(),
        assignment.span,
    ) {
        return Ok(Some(update_aliasing::after_snapshot(
            prologue,
            LoweredTensorAssignment {
                before: fused,
                nested: None,
            },
        )));
    }
    let span = assignment.span;
    let mut nest = nest_tensor_loops(
        body,
        &names,
        &expression_projection::AxisBounds {
            extents: assignment.target_type.dimensions(),
            proven: &|index, extent| lowerer.prove_dynamic_index(index, extent, span).is_ok(),
        },
        span,
    );
    let outer = nest.pop().expect("tensor assignment has one outer loop");
    before.extend(nest);
    Ok(Some(update_aliasing::after_snapshot(
        prologue,
        LoweredTensorAssignment {
            before,
            nested: Some(outer),
        },
    )))
}
