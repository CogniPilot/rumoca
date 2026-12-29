//! Whole scalar definitions in unclocked sections (MLS §11.1.2).

use super::*;
use rumoca_core::Statement;

pub(super) fn total(
    flat: &flat::Model,
    algorithm: &flat::Algorithm,
    targets: &[VarName],
) -> Result<bool, ToDaeError> {
    let mut pending = targets.iter().collect();
    sequence(flat, &algorithm.statements, targets, &mut pending)?;
    Ok(pending.is_empty())
}

fn sequence<'a>(
    flat: &flat::Model,
    statements: &[Statement],
    targets: &'a [VarName],
    pending: &mut HashSet<&'a VarName>,
) -> Result<(), ToDaeError> {
    for statement in statements {
        match statement {
            Statement::Assignment { comp, value, span } => {
                let written = assignment_target(comp);
                if !targets.contains(&written) || comp.parts().iter().any(|p| !p.subs.is_empty()) {
                    return Err(ToDaeError::unsupported_algorithm(
                        "model",
                        "declarative scalar algorithm assignment escaped its checked target",
                        *span,
                    ));
                }
                check_reads(flat, value, targets, pending)?;
                pending.remove(&written);
            }
            Statement::If {
                cond_blocks,
                else_block,
                ..
            } => {
                // Every arm starts with the same reaching definitions. A target
                // still missing on any exit is missing at the join, including
                // the fallthrough of an if without an else.
                let mut missing = HashSet::new();
                for block in cond_blocks {
                    check_reads(flat, &block.cond, targets, pending)?;
                    let mut branch = pending.clone();
                    sequence(flat, &block.stmts, targets, &mut branch)?;
                    missing.extend(branch);
                }
                if let Some(fallback) = else_block {
                    sequence(flat, fallback, targets, pending)?;
                    pending.extend(missing);
                }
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
    Ok(())
}

fn check_reads(
    flat: &flat::Model,
    expression: &Expression,
    targets: &[VarName],
    pending: &HashSet<&VarName>,
) -> Result<(), ToDaeError> {
    if targets.len() > 1 && !uses_sequential_values(flat, expression) {
        return Err(ToDaeError::unsupported_algorithm(
            "model",
            "discrete sequence needs a current-value expression",
            expression_span(expression)?,
        ));
    }
    if pending.is_empty() {
        return Ok(());
    }
    reject_pending_reads(flat, expression, |read| {
        pending.iter().any(|target| names_overlap(read, target))
    })
}
