use super::*;
use rumoca_core::Reference;

#[cfg(test)]
mod tests;

mod exit_states;
pub(super) use exit_states::{contains_break, nest_breaking_iterators, statements_break};

pub(super) fn validate_guarded_function_return(
    function: &rumoca_core::Function,
    context: FunctionValidationContext<'_>,
) -> Result<Option<FunctionPlan>, ToDaeError> {
    let Some((first, tail)) = function.body.split_first() else {
        return Ok(None);
    };
    let Some((cond_blocks, span)) = guarded_return(first) else {
        return Ok(None);
    };
    // This owner lowers its tail as written. A tail holding a conditional that
    // owns a loop needs the normalized source of `validate_statement_function`,
    // which owns leading returns as well.
    if tail.is_empty()
        || contains_return(tail)
        || contains_break(&function.body)
        || super::branch_snapshots::contains_loop_conditional(tail)
    {
        return Ok(None);
    }
    require_span(span, "function return conditional")?;

    let targets = function
        .outputs
        .iter()
        .map(|output| VarName::new(&output.name))
        .collect::<Vec<_>>();
    let mut branches = Vec::with_capacity(cond_blocks.len());
    for block in cond_blocks {
        validate_function_expression_with_roles(
            &block.cond,
            context.roles,
            context.flat,
            context.shapes,
        )?;
        let Some((rumoca_core::Statement::Return { span }, statements)) = block.stmts.split_last()
        else {
            return unsupported_return_shape(function, first);
        };
        require_span(*span, "function return statement")?;
        // A returning branch runs from the entry state, so it proves its own
        // definedness certificate independently of the non-returning path.
        let mut branch_definitions = FunctionDefinitions::new(function);
        let plans = validate_function_statements(statements, context, &mut branch_definitions)?;
        validate_return_definitions(function, statements, &plans, &targets, *span)?;
        branches.push(plans);
    }
    let mut definitions = FunctionDefinitions::new(function);
    let tail = validate_function_statements(tail, context, &mut definitions)?;
    if targets
        .iter()
        .any(|target| !sequence_defines_target(&tail, target))
    {
        return Err(ToDaeError::unsupported_flat(
            "function return",
            format!(
                "`{}` must define every output on its non-returning path",
                function.name
            ),
            span,
        ));
    }
    Ok(Some(FunctionPlan::GuardedReturn {
        branches,
        tail,
        targets,
    }))
}

/// Convert non-leading early returns into lexical conditional continuations.
///
/// Each returning branch owns the statements before its `return`; the
/// non-returning path owns the remaining sequence exactly once. More complex
/// control flow uses a mutable state shared by every exit from the same scope.
pub(super) struct NormalizedFunctionReturns {
    pub(super) statements: Vec<rumoca_core::Statement>,
    pub(super) guards: Vec<GeneratedBooleanDefinition>,
    pub(super) loop_selections: Vec<super::branch_snapshots::SnapshotLoopSelection>,
    pub(super) has_returns: bool,
}

#[derive(Clone, Debug)]
pub(super) struct GeneratedBooleanDefinition {
    pub(super) mutable: bool,
    pub(super) target: VarName,
    pub(super) value: Expression,
    pub(super) span: Span,
}

/// The generated Boolean `statement` defines, if it is a definition marker.
///
/// A marker whose ID has no issued definition at its provenance in
/// `definitions`, including an empty catalog, is a typed refusal: the
/// statements were paired with a catalog that did not issue them. The scope
/// certificate resolves markers through this same rule. Function planning
/// ([`plan_function_statements`](super::function_bodies)) visits every
/// normalized statement and propagates it, so such a function is refused.
pub(super) fn generated_boolean_definition<'a>(
    statement: &rumoca_core::Statement,
    definitions: &'a [GeneratedBooleanDefinition],
) -> Result<Option<&'a GeneratedBooleanDefinition>, ToDaeError> {
    marker_definition(statement, definitions)
        .transpose()
        .map_err(|span| {
            ToDaeError::unsupported_flat(
                "function branch selection",
                "a generated Boolean marker has no issued definition at its provenance",
                span,
            )
        })
}

/// The catalog rule both lookups share, building no error: `None` for an
/// ordinary statement, else the issued definition or the unissued marker's span.
fn marker_definition<'a>(
    statement: &rumoca_core::Statement,
    definitions: &'a [GeneratedBooleanDefinition],
) -> Option<Result<&'a GeneratedBooleanDefinition, Span>> {
    let rumoca_core::Statement::Empty {
        generated_boolean: Some(id),
        span,
    } = statement
    else {
        return None;
    };
    Some(
        definitions
            .get(id.0)
            .filter(|definition| definition.span == *span)
            .ok_or(*span),
    )
}

/// [`generated_boolean_definition`] for a read-only analysis.
///
/// An unissued marker defines nothing here; planning refuses the function
/// with the typed error, so no analysis result over it is ever used. A
/// source-only analysis (an empty catalog) has no authority over generated
/// stores and sees none.
pub(super) fn issued_generated_boolean<'a>(
    statement: &rumoca_core::Statement,
    definitions: &'a [GeneratedBooleanDefinition],
) -> Option<&'a GeneratedBooleanDefinition> {
    if definitions.is_empty() {
        return None;
    }
    marker_definition(statement, definitions)?.ok()
}

/// MLS 3.7 §11.2.6: a top-level `return` ends the algorithm, so the statements
/// before it are exactly the sequence that runs (a trailing `return;` in
/// `Basic.OpAmpDetailed`'s limiters).
fn reachable_prefix(statements: &[rumoca_core::Statement]) -> &[rumoca_core::Statement] {
    statements
        .iter()
        .position(|statement| matches!(statement, rumoca_core::Statement::Return { .. }))
        .map_or(statements, |end| &statements[..end])
}

/// Lexical continuations can represent a sequence of simple guards followed
/// by at most one partially returning conditional. A deeper exit must suppress
/// both the rest of its branch and the continuation of every enclosing block.
pub(super) fn needs_exit_state(statements: &[rumoca_core::Statement]) -> bool {
    let reachable = reachable_prefix(statements);
    contains_break(statements)
        || reachable.iter().enumerate().any(|(index, statement)| {
            contains_return(std::slice::from_ref(statement))
                && guarded_return(statement).is_none()
                && (branch_return(statement).is_none() || contains_return(&reachable[index + 1..]))
        })
}

pub(super) fn normalize_function_returns(
    statements: &[rumoca_core::Statement],
    function_span: Span,
) -> Result<NormalizedFunctionReturns, ToDaeError> {
    if needs_exit_state(statements) {
        return exit_states::normalize(statements, function_span);
    }
    let statements = reachable_prefix(statements);
    let has_returns = contains_return(statements);
    let mut normalized = Vec::new();
    let mut guards = Vec::new();
    let mut active: Option<Expression> = None;
    for (position, statement) in statements.iter().enumerate() {
        if let Some((cond_blocks, span)) = guarded_return(statement) {
            let return_condition = disjoin_conditions(cond_blocks, span);
            let guard_span = cond_blocks
                .iter()
                .filter_map(|block| block.stmts.last())
                .find_map(rumoca_core::Statement::source_span)
                .unwrap_or(span);
            let target = rumoca_core::function_return_guard_name(guard_span.start.0);
            let value = active.as_ref().map_or_else(
                || return_condition.clone(),
                |active| Expression::If {
                    branches: vec![(active.clone(), return_condition.clone())],
                    else_branch: Box::new(Expression::Literal {
                        value: Literal::Boolean(false),
                        span: guard_span,
                    }),
                    span: guard_span,
                },
            );
            normalized.push(rumoca_core::Statement::Empty {
                span: guard_span,
                generated_boolean: Some(rumoca_core::GeneratedBooleanId(guards.len())),
            });
            guards.push(GeneratedBooleanDefinition {
                mutable: false,
                target: target.clone(),
                value,
                span: guard_span,
            });
            // Even a branch with only a return shields every later predicate.
            // Strip the exits without changing first-match selection.
            let guarded_blocks = cond_blocks
                .iter()
                .map(|block| rumoca_core::StatementBlock {
                    cond: active.as_ref().map_or_else(
                        || block.cond.clone(),
                        |active| and_condition(active.clone(), block.cond.clone(), span),
                    ),
                    stmts: block.stmts[..block.stmts.len() - 1].to_vec(),
                })
                .collect::<Vec<_>>();
            if guarded_blocks.iter().any(|block| !block.stmts.is_empty()) {
                normalized.push(rumoca_core::Statement::If {
                    cond_blocks: guarded_blocks,
                    else_block: None,
                    span,
                });
            }
            let not_returned = Expression::Unary {
                op: OpUnary::Not,
                rhs: Box::new(Expression::VarRef {
                    name: Reference::generated(target.as_str()),
                    subscripts: Vec::new(),
                    span: guard_span,
                }),
                span: guard_span,
            };
            active = Some(active.map_or(not_returned.clone(), |active| {
                and_condition(active, not_returned, guard_span)
            }));
            continue;
        }
        if let Some(continued) =
            continue_branch_return(statement, &statements[position + 1..], active.as_ref())?
        {
            normalized.push(continued);
            break;
        }
        normalized.push(match &active {
            Some(active) => guarded_statement(statement, active.clone())?,
            None => statement.clone(),
        });
    }
    Ok(NormalizedFunctionReturns {
        statements: normalized,
        guards,
        loop_selections: Vec::new(),
        has_returns,
    })
}

pub(super) fn guarded_statement(
    statement: &rumoca_core::Statement,
    condition: Expression,
) -> Result<rumoca_core::Statement, ToDaeError> {
    guarded_sequence(vec![statement.clone()], condition)
}

fn guarded_sequence(
    statements: Vec<rumoca_core::Statement>,
    condition: Expression,
) -> Result<rumoca_core::Statement, ToDaeError> {
    let first = statements
        .first()
        .ok_or_else(|| ToDaeError::MissingProvenance {
            owner: "guarded function continuation".into(),
        })?;
    let span = required_statement_span(first, "guarded function continuation")?;
    Ok(rumoca_core::Statement::If {
        cond_blocks: vec![rumoca_core::StatementBlock {
            cond: condition,
            stmts: statements,
        }],
        else_block: None,
        span,
    })
}

pub(super) fn certify_nonleading_return_branches(
    function: &rumoca_core::Function,
    context: FunctionValidationContext<'_>,
) -> Result<(), ToDaeError> {
    // A non-leading return inherits all stores on the path reaching it.
    // Earlier returning branches cannot reach this point on that path.
    let mut prefix = Vec::new();
    for statement in &function.body {
        if let Some((blocks, _)) = guarded_return(statement) {
            for block in blocks {
                let mut path = prefix.clone();
                path.extend_from_slice(&block.stmts[..block.stmts.len() - 1]);
                function_bodies::validate_output_path(function, &path, context)?;
            }
        } else {
            prefix.push(statement.clone());
        }
    }
    Ok(())
}

pub(super) fn nonreturn_path(statements: &[rumoca_core::Statement]) -> Vec<rumoca_core::Statement> {
    statements
        .iter()
        .filter(|statement| guarded_return(statement).is_none())
        .cloned()
        .collect()
}

fn guarded_return(
    statement: &rumoca_core::Statement,
) -> Option<(&[rumoca_core::StatementBlock], Span)> {
    let rumoca_core::Statement::If {
        cond_blocks,
        else_block: None,
        span,
    } = statement
    else {
        return None;
    };
    (!cond_blocks.is_empty() && cond_blocks.iter().all(|block| ends_in_return(&block.stmts)))
        .then_some((cond_blocks, *span))
}

fn disjoin_conditions(blocks: &[rumoca_core::StatementBlock], span: Span) -> Expression {
    // MLS §11.2.6 selects the first true clause without evaluating later
    // predicates. Ordinary Boolean operators do not own that statement-level
    // control flow; retain it explicitly in the generated return predicate.
    Expression::If {
        branches: blocks
            .iter()
            .map(|block| {
                (
                    block.cond.clone(),
                    Expression::Literal {
                        value: Literal::Boolean(true),
                        span,
                    },
                )
            })
            .collect(),
        else_branch: Box::new(Expression::Literal {
            value: Literal::Boolean(false),
            span,
        }),
        span,
    }
}

pub(super) fn and_condition(left: Expression, right: Expression, span: Span) -> Expression {
    // A continuation after an earlier return must not evaluate its original
    // source predicate. This is an algorithm activation, not a source `and`.
    Expression::If {
        branches: vec![(left, right)],
        else_branch: Box::new(Expression::Literal {
            value: Literal::Boolean(false),
            span,
        }),
        span,
    }
}

fn validate_return_definitions(
    function: &rumoca_core::Function,
    statements: &[rumoca_core::Statement],
    plans: &[FunctionStatementPlan],
    targets: &[VarName],
    span: Span,
) -> Result<(), ToDaeError> {
    let mut assigned = HashSet::new();
    let mutable = function
        .outputs
        .iter()
        .chain(&function.locals)
        .map(|value| VarName::new(&value.name))
        .collect::<HashSet<_>>();
    for (statement, plan) in statements.iter().zip(plans) {
        let statement_span =
            required_statement_span(statement, "guarded function return definition")?;
        let (values, assignments): (Vec<&Expression>, Vec<&FunctionAssignmentPlan>) =
            match (statement, plan) {
                (
                    rumoca_core::Statement::Assignment { value, .. },
                    FunctionStatementPlan::Assignment(assignment),
                ) => (vec![value], vec![assignment]),
                (
                    rumoca_core::Statement::FunctionCall { args, .. },
                    FunctionStatementPlan::MultiOutputCall { outputs, .. },
                ) => (args.iter().collect(), outputs.iter().flatten().collect()),
                _ => return unsupported_return_shape(function, statement),
            };
        let mut references = Vec::new();
        for value in values {
            value.collect_var_refs(crate::construction::FUNCTION_BODY_CALLS, &mut references);
        }
        if references
            .iter()
            .any(|reference| mutable.contains(reference))
        {
            return Err(ToDaeError::unsupported_flat(
                "function return",
                format!(
                    "`{}` requires independent whole-output definitions before return",
                    function.name
                ),
                statement_span,
            ));
        };
        for assignment in assignments {
            let target = assignment.target();
            if !assignment.is_whole()
                || !targets.contains(target)
                || !assigned.insert(target.clone())
            {
                return Err(ToDaeError::unsupported_flat(
                    "function return",
                    format!(
                        "`{}` requires independent whole-output definitions before return",
                        function.name
                    ),
                    statement_span,
                ));
            }
        }
    }
    if assigned.len() != targets.len() {
        return Err(ToDaeError::unsupported_flat(
            "function return",
            format!(
                "`{}` must define every output before returning",
                function.name
            ),
            span,
        ));
    }
    Ok(())
}

fn sequence_defines_target(plans: &[FunctionStatementPlan], target: &VarName) -> bool {
    plans.iter().any(|plan| match plan {
        FunctionStatementPlan::Assignment(assignment) if assignment.is_whole() => {
            assignment.target() == target
        }
        FunctionStatementPlan::If { targets, .. } => targets.contains(target),
        // A proven branch runs unconditionally, so it defines exactly what its
        // own statement sequence defines.
        FunctionStatementPlan::ProvenBranch { statements, .. } => {
            sequence_defines_target(statements, target)
        }
        _ => false,
    })
}

pub(super) fn contains_return(statements: &[rumoca_core::Statement]) -> bool {
    statements.iter().any(|statement| match statement {
        rumoca_core::Statement::Return { .. } => true,
        rumoca_core::Statement::For { equations, .. } => contains_return(equations),
        rumoca_core::Statement::While { block, .. } => contains_return(&block.stmts),
        rumoca_core::Statement::If {
            cond_blocks,
            else_block,
            ..
        } => {
            cond_blocks
                .iter()
                .any(|block| contains_return(&block.stmts))
                || else_block.as_deref().is_some_and(contains_return)
        }
        _ => false,
    })
}

fn unsupported_return_shape<T>(
    function: &rumoca_core::Function,
    statement: &rumoca_core::Statement,
) -> Result<T, ToDaeError> {
    Err(unsupported_statement(
        statement,
        "unsupported guarded function return statement",
        "function return",
        format!(
            "`{}` requires a leading guarded return with total output definitions",
            function.name
        ),
    ))
}

/// An `if` statement some of whose branches end in `return` (MLS 3.7
/// §11.2.6), with no other `return` inside it: the else part of IF97-style
/// dispatch (`Modelica.Fluid.Utilities.regRoot2_utility` returns from its
/// else branch).
struct BranchReturn<'statement> {
    cond_blocks: &'statement [rumoca_core::StatementBlock],
    else_block: Option<&'statement [rumoca_core::Statement]>,
    span: Span,
}

/// MLS 3.7 §11.2.6: the statements after a partially returning conditional
/// run exactly on its non-returning branches, so they continue each of those
/// branches; the result runs under the guard of earlier returns. Any other
/// nested `return` is refused.
fn continue_branch_return(
    statement: &rumoca_core::Statement,
    rest: &[rumoca_core::Statement],
    active: Option<&Expression>,
) -> Result<Option<rumoca_core::Statement>, ToDaeError> {
    let Some(branches) = branch_return(statement) else {
        if contains_return(std::slice::from_ref(statement)) {
            return Err(unsupported_statement(
                statement,
                "nested function return",
                "function return",
                "a non-guarded nested return requires a checked control-flow owner",
            ));
        }
        return Ok(None);
    };
    if contains_return(rest) {
        return Err(unsupported_statement(
            statement,
            "nested function return",
            "function return",
            "a return after a partially returning conditional requires a checked control-flow owner",
        ));
    }
    let continued = branches.continued_by(rest);
    Ok(Some(match active {
        Some(active) => guarded_statement(&continued, active.clone())?,
        None => continued,
    }))
}

fn ends_in_return(statements: &[rumoca_core::Statement]) -> bool {
    matches!(
        statements.last(),
        Some(rumoca_core::Statement::Return { .. })
    ) && !contains_return(&statements[..statements.len() - 1])
}

fn branch_return(statement: &rumoca_core::Statement) -> Option<BranchReturn<'_>> {
    let rumoca_core::Statement::If {
        cond_blocks,
        else_block,
        span,
    } = statement
    else {
        return None;
    };
    let branches = cond_blocks
        .iter()
        .map(|block| block.stmts.as_slice())
        .chain(else_block.as_deref());
    let mut returning = false;
    for statements in branches {
        if ends_in_return(statements) {
            returning = true;
        } else if contains_return(statements) {
            return None;
        }
    }
    returning.then_some(BranchReturn {
        cond_blocks,
        else_block: else_block.as_deref(),
        span: *span,
    })
}

impl BranchReturn<'_> {
    /// The conditional whose returning branches end at their `return` and
    /// whose other branches, including an absent else part, continue with
    /// `rest`.
    fn continued_by(&self, rest: &[rumoca_core::Statement]) -> rumoca_core::Statement {
        let continue_with = |statements: &[rumoca_core::Statement]| {
            if ends_in_return(statements) {
                statements[..statements.len() - 1].to_vec()
            } else {
                statements.iter().chain(rest).cloned().collect()
            }
        };
        let cond_blocks = self
            .cond_blocks
            .iter()
            .map(|block| rumoca_core::StatementBlock {
                cond: block.cond.clone(),
                stmts: continue_with(&block.stmts),
            })
            .collect();
        let else_block = continue_with(self.else_block.unwrap_or_default());
        rumoca_core::Statement::If {
            cond_blocks,
            else_block: (!else_block.is_empty()).then_some(else_block),
            span: self.span,
        }
    }
}
