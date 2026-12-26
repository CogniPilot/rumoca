//! MLS §12.4.4 definedness assertions of a function's top-level sequence.
//!
//! "It is an error to use or return an uninitialized variable in a function."
//! The error belongs to the executed path, not to the program text: an
//! `if`/`elseif` chain without an `else` may leave a value unwritten on the
//! paths the caller never takes. A top-level conditional therefore joins a
//! value that every writing path defines totally even when other paths leave
//! it undefined; the ordered owner retains explicit absent state on those paths. The value is
//! path-partial until a top-level statement reads it, which the construction
//! precedes with a call-scoped assertion that the executed path defined it.
//! Every path that survives the assertion has the total definition, so the
//! value is total afterwards. Reads in nested statements and writes the
//! construction does not admit through the ordered assigned-state action keep the
//! static rejection.

use super::*;

/// Plan and resolve the top-level sequence of a function body, returning the
/// definedness assertions construction emits for it.
pub(super) fn validate_top_level_statements(
    function: &rumoca_core::Function,
    statements: &[rumoca_core::Statement],
    context: FunctionValidationContext<'_>,
    definitions: &mut FunctionDefinitions,
) -> Result<(Vec<FunctionStatementPlan>, FunctionDefinednessPlan), ToDaeError> {
    let mut plans = plan_function_statements(statements, context)?;
    annotate_iteration_locals(statements, &mut plans, context)?;
    let mut definedness = FunctionDefinednessPlan::default();
    resolve_sequence_definitions(
        statements,
        &mut plans,
        context,
        definitions,
        Some(&mut definedness),
    )?;
    let outputs = function
        .outputs
        .iter()
        .map(|output| VarName::new(&output.name))
        .collect::<Vec<_>>();
    let _ = definitions.admit_asserted_reads(&outputs);
    definedness.returned = outputs;
    Ok((plans, definedness))
}

/// Admit the reads of a flat top-level statement, or open the next
/// conditional's path-partial join.
pub(super) fn before_top_level_statement(
    statements: &[rumoca_core::Statement],
    plans: &[FunctionStatementPlan],
    index: usize,
    later_uses: &PathPartialAdmission,
    definitions: &mut FunctionDefinitions,
    definedness: &mut FunctionDefinednessPlan,
    carries: &dyn Fn(&VarName) -> bool,
) {
    match &plans[index] {
        FunctionStatementPlan::If { .. } => {
            definitions.admit_next_path_partial_join(later_uses.starting_at(index + 1));
        }
        plan => {
            let Some(count) = flat_group_len(plan) else {
                return;
            };
            let reads = flat_group_reads(&statements[index..index + count]);
            let admitted = definitions.admit_asserted_reads(&reads);
            // The assembly of the record result does not use its field
            // locals: it hands each one on, with its state, to whoever reads
            // the field (MLS §12.4.4).
            let (carried, asserted): (Vec<_>, Vec<_>) = admitted.into_iter().partition(|name| {
                matches!(plan, FunctionStatementPlan::RecordAssembly(_)) && carries(name)
            });
            if !asserted.is_empty() {
                definedness.asserted_reads.insert(index, asserted);
            }
            if !carried.is_empty() {
                definedness.carried_reads.insert(index, carried);
            }
        }
    }
}

/// Withdraw read-check admission from values another compound statement writes.
pub(super) fn after_top_level_statement(
    statements: &[rumoca_core::Statement],
    plans: &[FunctionStatementPlan],
    index: usize,
    definitions: &mut FunctionDefinitions,
) {
    match &plans[index] {
        FunctionStatementPlan::If { .. } => {}
        plan if flat_group_len(plan).is_some() => {}
        FunctionStatementPlan::RecordAssemblyMember
        | FunctionStatementPlan::RecordFieldAssemblyMember => {}
        _ => definitions.withdraw_path_partial(&statement_targets(&statements[index])),
    }
}

/// The values a later top-level statement may read where the definedness
/// assertion can own the read, plus the outputs the function returns.
///
/// A conditional joins a path-partial value only when such a use exists:
/// a value nothing reads afterwards needs no definition past the
/// conditional, and keeps the branch-local form it has without one.
pub(super) fn later_top_level_uses(
    statements: &[rumoca_core::Statement],
    plans: &[FunctionStatementPlan],
    function: &rumoca_core::Function,
) -> PathPartialAdmission {
    let returned = function
        .outputs
        .iter()
        .map(|output| VarName::new(&output.name))
        .collect::<HashSet<_>>();
    let mut last_read = HashMap::new();
    let mut index = 0usize;
    while index < statements.len() {
        let count = flat_group_len(&plans[index]);
        if let Some(count) = count {
            for name in flat_group_reads(&statements[index..index + count]) {
                last_read.insert(name, index);
            }
        }
        index += count.unwrap_or(1);
    }
    PathPartialAdmission::new(returned, last_read)
}

/// The statement count of a top-level group whose statements all evaluate at
/// the top level, so a read in it is a top-level read.
fn flat_group_len(plan: &FunctionStatementPlan) -> Option<usize> {
    match plan {
        FunctionStatementPlan::Assignment(_)
        | FunctionStatementPlan::ProvenAssertion
        | FunctionStatementPlan::RuntimeAssertion { .. }
        | FunctionStatementPlan::GeneratedBooleanAssignment { .. }
        | FunctionStatementPlan::MultiOutputCall { .. }
        | FunctionStatementPlan::RecordMultiOutputAssembly(_) => Some(1),
        FunctionStatementPlan::RecordAssembly(assembly) => Some(assembly.statement_count),
        FunctionStatementPlan::RecordFieldAssembly(assembly) => Some(assembly.statement_count),
        _ => None,
    }
}

/// Every value a flat statement group reads, in source order.
fn flat_group_reads(statements: &[rumoca_core::Statement]) -> Vec<VarName> {
    let mut reads = Vec::new();
    for statement in statements {
        match statement {
            rumoca_core::Statement::Assignment { comp, value, .. } => {
                value.collect_var_refs(crate::construction::FUNCTION_BODY_CALLS, &mut reads);
                collect_reference_subscript_reads(comp, &mut reads);
            }
            rumoca_core::Statement::FunctionCall { args, outputs, .. } => {
                for argument in args {
                    argument.collect_var_refs(crate::construction::FUNCTION_BODY_CALLS, &mut reads);
                }
                for output in outputs.iter().flatten() {
                    collect_reference_subscript_reads(output, &mut reads);
                }
            }
            rumoca_core::Statement::Assert {
                condition,
                message,
                level,
                ..
            } => {
                condition.collect_var_refs(crate::construction::FUNCTION_BODY_CALLS, &mut reads);
                message.collect_var_refs(crate::construction::FUNCTION_BODY_CALLS, &mut reads);
                if let Some(level) = level {
                    level.collect_var_refs(crate::construction::FUNCTION_BODY_CALLS, &mut reads);
                }
            }
            _ => {}
        }
    }
    reads
}

fn collect_reference_subscript_reads(
    reference: &rumoca_core::ComponentReference,
    reads: &mut Vec<VarName>,
) {
    for part in reference.parts() {
        for subscript in &part.subs {
            if let Subscript::Expr { expr, .. } = subscript {
                expr.collect_var_refs(crate::construction::FUNCTION_BODY_CALLS, reads);
            }
        }
    }
}

/// Every value a statement assigns anywhere inside it.
fn statement_targets(statement: &rumoca_core::Statement) -> Vec<VarName> {
    let mut targets = Vec::new();
    collect_statement_targets(statement, &mut targets);
    targets
}

fn collect_statement_targets(statement: &rumoca_core::Statement, targets: &mut Vec<VarName>) {
    let mut push = |reference: &rumoca_core::ComponentReference| {
        let path = reference
            .parts()
            .iter()
            .map(|part| part.ident.as_str())
            .collect::<Vec<_>>();
        let name = VarName::new(path.join("."));
        if !targets.contains(&name) {
            targets.push(name);
        }
    };
    match statement {
        rumoca_core::Statement::Assignment { comp, .. } => push(comp),
        rumoca_core::Statement::FunctionCall { outputs, .. } => {
            outputs.iter().flatten().for_each(push);
        }
        rumoca_core::Statement::If {
            cond_blocks,
            else_block,
            ..
        } => {
            for statement in cond_blocks
                .iter()
                .flat_map(|block| &block.stmts)
                .chain(else_block.iter().flatten())
            {
                collect_statement_targets(statement, targets);
            }
        }
        rumoca_core::Statement::For { equations, .. } => {
            for statement in equations {
                collect_statement_targets(statement, targets);
            }
        }
        rumoca_core::Statement::While { block, .. } => {
            for statement in &block.stmts {
                collect_statement_targets(statement, targets);
            }
        }
        _ => {}
    }
}
