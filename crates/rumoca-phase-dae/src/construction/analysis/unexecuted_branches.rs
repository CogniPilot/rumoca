//! Statement checking for the branches MLS §11.5 does not execute.
//!
//! When a value-proven specialization settles a function conditional's
//! conditions, `plan_function_conditional` plans only the selected branch and
//! the DAE lowering never sees the others. MLS §11.5 justifies that for
//! *execution* — but well-formedness is not execution. This module carries the
//! part of the base compiler's strength that the fold would otherwise drop.

use super::*;

/// Prove every unexecuted branch is still a legal algorithm section.
///
/// # Acceptance contract (SPEC_0008 §"Acceptance Contract Before Rejection")
///
/// MLS §11.2.1 makes an assignment statement's compatibility between its
/// right-hand-side expression and its component reference a property of *the
/// statement*. MLS §11.5 says which statements run; it does not say which are
/// well formed. Before this phase folded proven conditionals, an unexecuted
/// branch was lowered like any other and the DAE constructor rejected a
/// mismatched assignment there (`ED020`, "expression shape mismatch"). Folding
/// removes the lowering, so the check moves here and the strength is kept.
///
/// **Rejected.** An assignment whose target shape and value shape this scope
/// both proves and which disagree — checked with the same `expression_shape`
/// rule every executed statement is proven with, so the two cannot drift.
///
/// **Exempt — not an error, and deliberately so.** Anything this scope cannot
/// answer *without owning a proof the executed path never needs*:
///
/// * a value containing a function call. Specializing the callee is what would
///   answer its result shape, and an unexecuted branch must mint no
///   certificate: `symmetricOrientation(3)`'s unexecuted arm calls
///   `symmetricOrientation(1)`, which the program never evaluates.
/// * an extent only the unexecuted path settles — a comprehension, a compact
///   range, or a subscript over a value this specialization does not fix. MLS
///   §4.4.2 evaluability is required of the extents a *constructed* function
///   declares, and no function is constructed from this branch.
/// * every statement form other than an assignment, plus the nested bodies of
///   loops and conditionals, which are walked for their assignments only.
/// * an extent pair whose target extent depends on a function input. The
///   specialization's values are exactly the ones under which this branch does
///   not run, so a disagreement that exists only under them describes a state
///   the statement is never in: MSL's `indexNonPositiveSequence` assigns
///   `fill(0, 0)` to `ind[nBase*(integer(m/nBase)-1)]` in the arm that runs for
///   `m = 1`, where the two agree, and that arm is dead for `m = 3`. Whether an
///   extent depends on an input is followed through declaration bindings of
///   outputs and locals, in declaration order; an extent the analysis cannot place (a subscripted
///   target, a variable assigned only in the body) is compared as before.
///   Ranks are always compared, and so are extents fixed by the function text
///   alone. Executed statements are checked with the specialization's values
///   as before.
///
/// Both exemptions are one-sided: they can only fail to report, never accept a
/// mismatch this scope proved. A branch whose two sides are both proven is
/// checked exactly as if it were executed.
///
/// **Owner.** `plan_proven_conditional_branch`, the only place a branch becomes
/// unexecuted.
///
/// **Evidence.** `rumoca/tests/function_proven_branch_test.rs`:
/// `a_dead_arm_shape_error_is_still_rejected` (rejected) and
/// `a_dead_arm_call_no_specialization_can_prove_stays_accepted` (exempt).
pub(super) fn check_unexecuted_branches(
    blocks: &[rumoca_core::StatementBlock],
    fallback: Option<&[rumoca_core::Statement]>,
    selected: Option<usize>,
    context: FunctionValidationContext<'_>,
) -> Result<(), ToDaeError> {
    let dead = input_dependent_extents(context.function);
    for (ordinal, block) in blocks.iter().enumerate() {
        if selected == Some(ordinal) {
            continue;
        }
        check_statements(&block.stmts, context, context.shapes, Some(&dead))?;
    }
    if selected.is_some()
        && let Some(fallback) = fallback
    {
        check_statements(fallback, context, context.shapes, Some(&dead))?;
    }
    Ok(())
}

/// For each declared variable of `function`, which of its extents depend on a
/// function input: an input's flexible extent (`[:]`), or an extent expression
/// that reads an input or a local or output whose declaration binding does.
fn input_dependent_extents(function: &rumoca_core::Function) -> HashMap<VarName, Vec<bool>> {
    let reads_any = |expression: &Expression, names: &HashSet<VarName>| {
        let mut read = Vec::new();
        expression.collect_var_refs(crate::construction::FUNCTION_BODY_CALLS, &mut read);
        read.iter().any(|name| names.contains(name))
    };
    let mut dependent: HashSet<VarName> = function
        .inputs
        .iter()
        .map(|input| VarName::new(&input.name))
        .collect();
    // One pass in declaration order, outputs before the protected locals that
    // follow them: a binding that reads a later declaration is not
    // value-proven by the function shape proof, so nothing this pass misses
    // can reach an assignment check. Missing a dependence only keeps the
    // comparison as before.
    for param in function.outputs.iter().chain(&function.locals) {
        if let Some(binding) = &param.default
            && reads_any(binding, &dependent)
        {
            dependent.insert(VarName::new(&param.name));
        }
    }
    let inputs: HashSet<&str> = function
        .inputs
        .iter()
        .map(|input| input.name.as_str())
        .collect();
    function
        .inputs
        .iter()
        .chain(&function.outputs)
        .chain(&function.locals)
        .map(|param| {
            let extents = param
                .shape_expr
                .iter()
                .map(|extent| match extent {
                    rumoca_core::Subscript::Index { .. } => false,
                    rumoca_core::Subscript::Colon { .. } => inputs.contains(param.name.as_str()),
                    rumoca_core::Subscript::Expr { expr, .. } => reads_any(expr, &dependent),
                })
                .collect();
            (VarName::new(&param.name), extents)
        })
        .collect()
}

/// Whether a dead-arm mismatch is exempt: the target is a whole declared
/// variable, the ranks agree, and every extent pair that disagrees has a target
/// extent that depends on a function input.
fn exempt_in_dead_arm(
    component: &rumoca_core::ComponentReference,
    target: &ValueShape,
    found: &ValueShape,
    dead: &HashMap<VarName, Vec<bool>>,
) -> bool {
    let [part] = component.parts() else {
        return false;
    };
    if !part.subs.is_empty() || target.len() != found.len() {
        return false;
    }
    let Some(extents) = dead.get(&VarName::new(&part.ident)) else {
        return false;
    };
    extents.len() == target.len()
        && target
            .iter()
            .zip(found)
            .zip(extents)
            .all(|((target, found), depends)| target == found || *depends)
}

/// Check assignment compatibility before semantics-preserving normalization.
///
/// Loop and scratch compaction may remove a source statement whose value is
/// dead, but MLS §11.2.1 well-formedness is a property of that statement, not
/// of its liveness. Running this call-free proof before normalization retains
/// every mismatch the specialization can establish without minting a callee
/// certificate for an unexecuted path.
pub(super) fn check_function_assignment_shapes(
    statements: &[rumoca_core::Statement],
    context: FunctionValidationContext<'_>,
) -> Result<(), ToDaeError> {
    check_statements(statements, context, context.shapes, None)
}

/// `dead` is set for the statements of an unexecuted branch: the extents of
/// each declared variable that depend on a function input.
fn check_statements(
    statements: &[rumoca_core::Statement],
    context: FunctionValidationContext<'_>,
    shapes: &ShapeEnvironment,
    dead: Option<&HashMap<VarName, Vec<bool>>>,
) -> Result<(), ToDaeError> {
    for statement in statements {
        check_statement(statement, context, shapes, dead)?;
    }
    Ok(())
}

fn check_statement(
    statement: &rumoca_core::Statement,
    context: FunctionValidationContext<'_>,
    shapes: &ShapeEnvironment,
    dead: Option<&HashMap<VarName, Vec<bool>>>,
) -> Result<(), ToDaeError> {
    match statement {
        rumoca_core::Statement::Assignment { comp, value, span } => {
            check_assignment(comp, value, *span, context, shapes, dead)
        }
        rumoca_core::Statement::For {
            indices, equations, ..
        } => {
            // MLS §11.2.2 opens each index as a fresh scalar of the loop, so the
            // body is checked in a scope where the index shadows any enclosing
            // coordinate and carries no proven value.
            let mut loop_shapes = shapes.clone();
            for index in indices {
                loop_shapes.insert(VarName::new(&index.ident), Vec::new());
            }
            check_statements(equations, context, &loop_shapes, dead)
        }
        rumoca_core::Statement::While { block, .. } => {
            check_statements(&block.stmts, context, shapes, dead)
        }
        rumoca_core::Statement::If {
            cond_blocks,
            else_block,
            ..
        } => {
            // An arm the specialization proves MLS §11.5 does not execute is
            // checked as an unexecuted branch; the selected arm, and every arm
            // of a conditional the specialization does not settle, as before.
            let selected = crate::construction::function_shapes::proven_conditional_branch(
                cond_blocks,
                shapes,
            );
            let proven_dead = selected.map(|_| input_dependent_extents(context.function));
            let arm_mode = |arm: Option<usize>| match (&selected, &proven_dead) {
                (Some(selected), Some(extents)) if *selected != arm => Some(extents),
                _ => dead,
            };
            for (ordinal, block) in cond_blocks.iter().enumerate() {
                check_statements(&block.stmts, context, shapes, arm_mode(Some(ordinal)))?;
            }
            check_statements(
                else_block.as_deref().unwrap_or_default(),
                context,
                shapes,
                arm_mode(None),
            )
        }
        rumoca_core::Statement::When { blocks, .. } => {
            for block in blocks {
                check_statements(&block.stmts, context, shapes, dead)?;
            }
            Ok(())
        }
        rumoca_core::Statement::FunctionCall { .. }
        | rumoca_core::Statement::Reinit { .. }
        | rumoca_core::Statement::Assert { .. }
        | rumoca_core::Statement::Empty { .. }
        | rumoca_core::Statement::Return { .. }
        | rumoca_core::Statement::Break { .. } => Ok(()),
    }
}

fn check_assignment(
    component: &rumoca_core::ComponentReference,
    value: &Expression,
    span: Span,
    context: FunctionValidationContext<'_>,
    shapes: &ShapeEnvironment,
    dead: Option<&HashMap<VarName, Vec<bool>>>,
) -> Result<(), ToDaeError> {
    let (Some(target), Some(found)) = (
        call_free_target_shape(component, shapes),
        call_free_expression_shape(value, shapes),
    ) else {
        return Ok(());
    };
    // MLS §10.6.13 lets a scalar right-hand side fill an array target, which is
    // the one shape relation an assignment admits beyond equality.
    if target == found || found.is_empty() {
        return Ok(());
    }
    if let Some(dead) = dead
        && exempt_in_dead_arm(component, &target, &found, dead)
    {
        return Ok(());
    }
    Err(ToDaeError::unsupported_flat(
        "function conditional",
        format!(
            "`{}` assigns a value of shape {found:?} to a target of shape {target:?}; MLS \
             §11.2.1 requires the two to be compatible in every branch, including the ones \
             this specialization proves unreachable",
            context.function.name
        ),
        span,
    ))
}
