//! Early loop exits: MLS §11.2.4 `break` ends its innermost enclosing loop,
//! and MLS §11.2.5 `return` inside a loop ends the enclosing function
//! algorithm.
//!
//! Each exit is one mutable generated Boolean, its *exit state*: the function
//! owns one return state, defined false on entry, and every loop whose body
//! breaks owns one break state, defined false before each execution of that
//! loop. An exit stores true in its state. Every statement that may run after
//! an exit is selected by the conjunction of the active states being false.
//! A loop body enters that selection once, then opens a new selection for
//! any suffix following an exit. A suffix ends where the selection can
//! change again. Each region keeps the definitions and reads of the
//! executed path together.
//!
//! The selection is the same expression throughout one loop body, so it is the
//! common selection the fold's continuation is derived from
//! (`function_body::loop_exit`): every executor ends the fold at the pass
//! after the exit.
use super::*;
use rumoca_core::{ExpressionRewriter, Statement, StatementRewriter};

/// Whether `statements` leave a loop early: a `break`, or a `return` inside a
/// `for` or `while` loop.
pub(in crate::construction::analysis) fn contains_loop_exit(
    statements: &[rumoca_core::Statement],
) -> bool {
    contains_break(statements) || contains_loop_return(statements)
}

fn contains_loop_return(statements: &[rumoca_core::Statement]) -> bool {
    statements.iter().any(|statement| match statement {
        rumoca_core::Statement::For { equations, .. } => contains_return(equations),
        rumoca_core::Statement::While { block, .. } => contains_return(&block.stmts),
        rumoca_core::Statement::If {
            cond_blocks,
            else_block,
            ..
        } => {
            cond_blocks
                .iter()
                .any(|block| contains_loop_return(&block.stmts))
                || else_block.as_deref().is_some_and(contains_loop_return)
        }
        _ => false,
    })
}

/// Whether `statements` contain a `break` at any depth.
pub(in crate::construction::analysis) fn contains_break(
    statements: &[rumoca_core::Statement],
) -> bool {
    statements.iter().any(|statement| match statement {
        rumoca_core::Statement::Break { .. } => true,
        rumoca_core::Statement::For { equations, .. } => contains_break(equations),
        rumoca_core::Statement::While { block, .. } => contains_break(&block.stmts),
        rumoca_core::Statement::If {
            cond_blocks,
            else_block,
            ..
        } => {
            cond_blocks.iter().any(|block| contains_break(&block.stmts))
                || else_block.as_deref().is_some_and(contains_break)
        }
        _ => false,
    })
}

/// Whether `statements` can leave their innermost enclosing loop through
/// `break` (a `break` inside a nested loop leaves only that loop).
pub(in crate::construction::analysis) fn statements_break(
    statements: &[rumoca_core::Statement],
) -> bool {
    statements.iter().any(|statement| match statement {
        rumoca_core::Statement::Break { .. } => true,
        rumoca_core::Statement::If {
            cond_blocks,
            else_block,
            ..
        } => {
            cond_blocks
                .iter()
                .any(|block| statements_break(&block.stmts))
                || else_block.as_deref().is_some_and(statements_break)
        }
        _ => false,
    })
}

/// `statements` with every loop a `break` ends written as a loop of one
/// iterator.
///
/// MLS §11.2.2.3 defines a `for` with several iterators as the nest of one
/// loop per iterator, so a `break` in its body ends the loop of the last
/// iterator and the next pass of the others runs it again. Such a loop
/// becomes the loop of its last iterator, which owns the body and its break,
/// inside one loop of the iterators before it. A loop that does not break
/// keeps its iterators together: the nest and their product run the same
/// passes in the same order.
pub(in crate::construction::analysis) fn nest_breaking_iterators(
    statements: &[Statement],
) -> Vec<Statement> {
    BreakingIterators.rewrite_statements(statements)
}

struct BreakingIterators;

impl ExpressionRewriter for BreakingIterators {
    /// The read of a shared call keeps pointing at its entry: function
    /// bodies never hold one, and a model pass rewrites each entry once with
    /// the model (`flat.call_results`), never once per field (MLS §7.2.3).
    fn rewrite_call_result(
        &mut self,
        id: rumoca_core::CallResultId,
        span: rumoca_core::Span,
    ) -> rumoca_core::Expression {
        rumoca_core::Expression::CallResult { id, span }
    }
}

impl StatementRewriter for BreakingIterators {
    fn rewrite_statement(&mut self, statement: &Statement) -> Statement {
        match self.walk_statement(statement) {
            Statement::For {
                mut indices,
                equations,
                span,
            } if indices.len() > 1 && statements_break(&equations) => {
                let last = indices.split_off(indices.len() - 1);
                Statement::For {
                    indices,
                    equations: vec![Statement::For {
                        indices: last,
                        equations,
                        span,
                    }],
                    span,
                }
            }
            walked => walked,
        }
    }
}

pub(super) fn normalize(
    statements: &[rumoca_core::Statement],
    span: Span,
) -> Result<NormalizedFunctionReturns, ToDaeError> {
    require_span(span, "function loop exit state")?;
    let mut exits = LoopExits { guards: Vec::new() };
    let returned = contains_return(statements).then(|| ExitState {
        target: rumoca_core::function_return_state_name(span.start.0),
        span,
    });
    let mut normalized = Vec::new();
    if let Some(state) = &returned {
        normalized.push(exits.store(state, false, span));
    }
    let active = Active {
        returned,
        broken: None,
    };
    let body = exits.sequence(statements, &active, &mut normalized)?;
    normalized.extend(body);
    Ok(NormalizedFunctionReturns {
        statements: normalized,
        guards: exits.guards,
        loop_selections: Vec::new(),
        has_returns: active.returned.is_some(),
    })
}

/// One exit state and the span every read of it carries, so the selection it
/// makes is one expression wherever it is read.
#[derive(Clone)]
struct ExitState {
    target: VarName,
    span: Span,
}

impl ExitState {
    /// `not state`: no exit has happened.
    fn active(&self) -> Expression {
        Expression::Unary {
            op: OpUnary::Not,
            rhs: Box::new(Expression::VarRef {
                name: Reference::generated(self.target.as_str()),
                subscripts: Vec::new(),
                span: self.span,
            }),
            span: self.span,
        }
    }
}

/// The exit states a statement sequence can set: the function's return state
/// where the sequence can return, and the break state of its innermost loop
/// where that loop breaks.
struct Active {
    returned: Option<ExitState>,
    broken: Option<ExitState>,
}

impl Active {
    /// The selection of a statement that may follow an exit.
    fn selection(&self) -> Option<Expression> {
        match (&self.returned, &self.broken) {
            (Some(returned), Some(broken)) => Some(and_condition(
                returned.active(),
                broken.active(),
                broken.span,
            )),
            (Some(state), None) | (None, Some(state)) => Some(state.active()),
            (None, None) => None,
        }
    }

    fn exits(&self, statement: &rumoca_core::Statement) -> bool {
        let statement = std::slice::from_ref(statement);
        (self.returned.is_some() && contains_return(statement))
            || (self.broken.is_some() && statements_break(statement))
    }
}

struct LoopExits {
    guards: Vec<GeneratedBooleanDefinition>,
}

impl LoopExits {
    /// The definition marker of one store of `value` into `state`.
    fn store(&mut self, state: &ExitState, value: bool, span: Span) -> rumoca_core::Statement {
        let id = rumoca_core::GeneratedBooleanId(self.guards.len());
        self.guards.push(GeneratedBooleanDefinition {
            mutable: true,
            target: state.target.clone(),
            value: Expression::Literal {
                value: Literal::Boolean(value),
                span,
            },
            span,
        });
        rumoca_core::Statement::Empty {
            span,
            generated_boolean: Some(id),
        }
    }

    /// `statements` with their exits stored and suffixes selected after a
    /// possible exit. `resets` receives the definitions of the break
    /// states of the loops `statements` hold outside any nested loop; the
    /// caller places them where each loop's every execution follows them.
    fn sequence(
        &mut self,
        statements: &[rumoca_core::Statement],
        active: &Active,
        resets: &mut Vec<rumoca_core::Statement>,
    ) -> Result<Vec<rumoca_core::Statement>, ToDaeError> {
        let mut normalized = Vec::with_capacity(statements.len());
        let mut selection: Option<Expression> = None;
        let mut suffix = Vec::new();
        for statement in statements {
            let span = required_statement_span(statement, "function loop exit continuation")?;
            let next = self.statement(statement, active, span, resets)?;
            let exits = active.exits(statement);
            let Some(condition) = &selection else {
                normalized.push(next);
                selection = exits.then(|| active.selection()).flatten();
                continue;
            };
            suffix.push(next);
            if exits {
                normalized.push(guarded_sequence(
                    std::mem::take(&mut suffix),
                    condition.clone(),
                )?);
            }
        }
        if let Some(condition) = selection
            && !suffix.is_empty()
        {
            normalized.push(guarded_sequence(suffix, condition)?);
        }
        Ok(normalized)
    }

    fn statement(
        &mut self,
        statement: &rumoca_core::Statement,
        active: &Active,
        span: Span,
        resets: &mut Vec<rumoca_core::Statement>,
    ) -> Result<rumoca_core::Statement, ToDaeError> {
        Ok(match statement {
            rumoca_core::Statement::Return { .. } => {
                let Some(state) = &active.returned else {
                    return Err(unsupported_statement(
                        statement,
                        "function return",
                        "function loop exit",
                        "a `return` was met in a sequence that was not found to return",
                    ));
                };
                self.store(state, true, span)
            }
            rumoca_core::Statement::Break { .. } => {
                let Some(state) = &active.broken else {
                    return Err(unsupported_statement(
                        statement,
                        "function break",
                        "function loop exit",
                        "a `break` must be inside a `for` or `while` loop (MLS §11.2.4)",
                    ));
                };
                self.store(state, true, span)
            }
            // One break state ends one loop. `nest_breaking_iterators` gives
            // every breaking loop one iterator before any state is assigned.
            rumoca_core::Statement::For {
                indices, equations, ..
            } if indices.len() > 1 && statements_break(equations) => {
                return Err(unsupported_statement(
                    statement,
                    "function break under several iterators",
                    "function loop exit",
                    "a `break` ends the loop of the last iterator only (MLS §11.2.2.3), so its loop must have one iterator when its exit state is assigned",
                ));
            }
            rumoca_core::Statement::For {
                indices, equations, ..
            } => rumoca_core::Statement::For {
                indices: indices.clone(),
                equations: self.loop_body(equations, active, span, resets)?,
                span,
            },
            // A branch runs only where its conditional runs, so it starts
            // with no exit since the conditional; its own exits select what
            // follows them in it.
            rumoca_core::Statement::If {
                cond_blocks,
                else_block,
                ..
            } => rumoca_core::Statement::If {
                cond_blocks: cond_blocks
                    .iter()
                    .map(|block| {
                        Ok(rumoca_core::StatementBlock {
                            cond: block.cond.clone(),
                            stmts: self.sequence(&block.stmts, active, resets)?,
                        })
                    })
                    .collect::<Result<_, ToDaeError>>()?,
                else_block: else_block
                    .as_ref()
                    .map(|body| self.sequence(body, active, resets))
                    .transpose()?,
                span,
            },
            // Loop compaction lowers every `while` whose pass bound it proves
            // to a `for` first; one that is left has no bound.
            rumoca_core::Statement::While { block, .. }
                if statements_break(&block.stmts) || contains_return(&block.stmts) =>
            {
                return Err(unsupported_statement(
                    statement,
                    "unbounded function while loop",
                    "function loop domain",
                    format!(
                        "a `while` loop that leaves through `break` or `return` has no translation-time iteration bound: its condition {}",
                        super::super::loop_compaction::UNBOUNDED_LOOP_DOMAIN
                    ),
                ));
            }
            _ => statement.clone(),
        })
    }

    /// The body of a loop at `span` that runs under `enclosing`.
    ///
    /// Its break state is defined false in `resets`, which the enclosing
    /// sequence places before every execution of the loop. The break states
    /// of the loops the body holds are defined first in the body itself, so
    /// each pass enters them false and they are never carried across passes.
    fn loop_body(
        &mut self,
        equations: &[rumoca_core::Statement],
        enclosing: &Active,
        span: Span,
        resets: &mut Vec<rumoca_core::Statement>,
    ) -> Result<Vec<rumoca_core::Statement>, ToDaeError> {
        let broken = statements_break(equations).then(|| ExitState {
            target: rumoca_core::function_break_state_name(span.start.0, self.guards.len()),
            span,
        });
        if let Some(state) = &broken {
            resets.push(self.store(state, false, span));
        }
        let active = Active {
            returned: enclosing
                .returned
                .clone()
                .filter(|_| contains_return(equations)),
            broken,
        };
        let mut body = Vec::new();
        let statements = self.sequence(equations, &active, &mut body)?;
        if let Some(condition) = active.selection() {
            body.push(guarded_sequence(statements, condition)?);
        } else {
            body.extend(statements);
        }
        Ok(body)
    }
}
