//! Rectangularize finite dependent domains without scalar expansion.

#[cfg(test)]
mod tests;
mod window;

use super::super::guard_facts::{FactScope, GuardFacts, ValueKinds};
use super::*;
use rumoca_core::BuiltinFunction;

struct DependentEnvelope {
    lower: i64,
    upper: i64,
    step: i64,
}

pub(super) fn rectangularize_dependent_loops(
    statements: &[rumoca_core::Statement],
    static_integers: &HashMap<VarName, i64>,
    shapes: &ShapeEnvironment,
    kinds: &ValueKinds,
) -> Result<Vec<rumoca_core::Statement>, ToDaeError> {
    let mut facts = GuardFacts::entry();
    rectangularize_loops_in_scope(
        statements,
        Scope {
            static_integers,
            shapes,
            bounds: &HashMap::new(),
            kinds,
            active_window: None,
        },
        &mut facts,
    )
}

/// The proven values, value bounds and binder bounds of one lexical scope.
#[derive(Clone, Copy)]
struct Scope<'a> {
    static_integers: &'a HashMap<VarName, i64>,
    shapes: &'a ShapeEnvironment,
    bounds: &'a HashMap<VarName, (i64, i64)>,
    kinds: &'a ValueKinds,
    active_window: Option<&'a window::Window>,
}

impl<'a> Scope<'a> {
    fn facts(self) -> FactScope<'a> {
        self.kinds.scope(self.shapes)
    }
}

/// Rewrite one statement sequence in order, carrying the guard facts that
/// hold before each statement.
fn rectangularize_loops_in_scope(
    statements: &[rumoca_core::Statement],
    scope: Scope<'_>,
    facts: &mut GuardFacts,
) -> Result<Vec<rumoca_core::Statement>, ToDaeError> {
    statements
        .iter()
        .enumerate()
        .map(|(index, statement)| {
            rectangularize_statement(statement, &statements[..index], scope, facts)
        })
        .collect()
}

fn rectangularize_statement(
    statement: &rumoca_core::Statement,
    previous: &[rumoca_core::Statement],
    scope: Scope<'_>,
    facts: &mut GuardFacts,
) -> Result<rumoca_core::Statement, ToDaeError> {
    if let rumoca_core::Statement::If {
        cond_blocks,
        else_block,
        span,
    } = statement
    {
        return rectangularize_conditional(cond_blocks, else_block.as_deref(), *span, scope, facts);
    }
    let rumoca_core::Statement::For {
        indices,
        equations,
        span,
    } = statement
    else {
        facts.after(statement, scope.facts());
        return Ok(statement.clone());
    };
    rectangularize_for(indices, equations, *span, previous, scope, facts)
}

fn rectangularize_for(
    indices: &[rumoca_core::ForIndex],
    equations: &[rumoca_core::Statement],
    span: Span,
    previous: &[rumoca_core::Statement],
    scope: Scope<'_>,
    facts: &mut GuardFacts,
) -> Result<rumoca_core::Statement, ToDaeError> {
    // MLS §11.2.2 evaluates the ranges once on entry, under the facts that
    // hold before the loop; the body sees only facts no iteration changes.
    let range_facts = facts.clone();
    let binders = indices
        .iter()
        .map(|index| VarName::new(&index.ident))
        .collect::<Vec<_>>();
    let head = facts.for_head(indices, equations, scope.facts());
    let mut body_facts = head.loop_entry(&[], &binders);
    *facts = head;
    let mut bounds = scope.bounds.clone();
    if let Some((window, selected)) = static_masked_window(
        indices,
        equations,
        previous,
        scope,
        &range_facts,
        &mut bounds,
    ) {
        return lower_window(window, selected, span, scope, &bounds, &mut body_facts);
    }
    let mut rectangular = Vec::with_capacity(indices.len());
    let mut guards = Vec::new();
    for index in indices {
        let range_span = expression_span(&index.range)?;
        let (index_static, mut index_shapes) =
            scoped_domain_facts(scope.static_integers, scope.shapes, &bounds);
        if let Some((lower, step, upper)) =
            static_function_range(&index.range, &index_static, &index_shapes)?
        {
            bounds.insert(
                VarName::new(&index.ident),
                ordered_range_bounds(lower, step, upper),
            );
            rectangular.push(index.clone());
            continue;
        }
        range_facts.refine(&mut index_shapes);
        let envelope = if let Some(envelope) =
            dependent_range_envelope(&index.range, &index_static, &index_shapes, &bounds)?
        {
            envelope
        } else if indices.len() == 1
            && let Some(envelope) =
                indexed_loop_envelope(index, equations, &index_static, &index_shapes)?
        {
            envelope
        } else {
            rectangular.push(index.clone());
            continue;
        };
        require_entry_invariant_range(&index.range, equations, range_span)?;
        if indices.len() == 1
            && let Some(window) = dependent_window(index, equations, &envelope, &index_shapes)?
        {
            bounds.insert(VarName::new(&index.ident), (envelope.lower, envelope.upper));
            return lower_window(window, equations, span, scope, &bounds, &mut body_facts);
        }
        // A body that never reads its binder still runs once per element of
        // the source range, so its guard reads the binder it introduces.
        guards.push(range_membership_guard(
            index.binder,
            &index.ident,
            &index.range,
            envelope.step,
            range_span,
        )?);
        rectangular.push(rumoca_core::ForIndex {
            binder: index.binder,
            ident: index.ident.clone(),
            range: oriented_integer_range(
                envelope.lower,
                envelope.upper,
                envelope.step,
                range_span,
            ),
        });
        bounds.insert(VarName::new(&index.ident), (envelope.lower, envelope.upper));
    }
    let equations = rectangularize_loop_body(
        equations,
        Scope {
            active_window: None,
            ..scope
        },
        &bounds,
        &mut body_facts,
    )?;
    let equations = match combine_guards(guards) {
        Some(condition) => vec![rumoca_core::Statement::If {
            cond_blocks: vec![rumoca_core::StatementBlock {
                cond: condition,
                stmts: equations,
            }],
            else_block: None,
            span,
        }],
        None => equations,
    };
    Ok(rumoca_core::Statement::For {
        indices: rectangular,
        equations,
        span,
    })
}

/// The offset window of a single dependent range. The definedness proof
/// covers an output from the writes its binders select, so a binder that
/// selects a written element keeps its own range and membership guard.
fn dependent_window(
    index: &rumoca_core::ForIndex,
    equations: &[rumoca_core::Statement],
    envelope: &DependentEnvelope,
    shapes: &ShapeEnvironment,
) -> Result<Option<window::Window>, ToDaeError> {
    let binder = VarName::new(&index.ident);
    if super::loop_local_substitution::statements_write_at_name(equations, &binder) {
        return Ok(None);
    }
    let range_span = expression_span(&index.range)?;
    Ok(window::Window::of(index, envelope, shapes, range_span))
}

fn static_masked_window<'a>(
    indices: &[rumoca_core::ForIndex],
    equations: &'a [rumoca_core::Statement],
    previous: &[rumoca_core::Statement],
    scope: Scope<'_>,
    facts: &GuardFacts,
    bounds: &mut HashMap<VarName, (i64, i64)>,
) -> Option<(window::Window, &'a [rumoca_core::Statement])> {
    let [index] = indices else { return None };
    let [rumoca_core::Statement::If { .. }] = equations else {
        return None;
    };
    let (integers, mut shapes) = scoped_domain_facts(scope.static_integers, scope.shapes, bounds);
    let (start, step, end) = static_function_range(&index.range, &integers, &shapes).ok()??;
    if !matches!(step, -1 | 1) {
        return None;
    }
    let (lower, upper) = ordered_range_bounds(start, step, end);
    let span = expression_span(&index.range).ok()?;
    let envelope = DependentEnvelope { lower, upper, step };
    facts.refine(&mut shapes);
    let selected = window::masked(
        index,
        equations,
        previous,
        &envelope,
        (&shapes, scope.active_window),
        span,
    )?;
    bounds.insert(VarName::new(&index.ident), (lower, upper));
    Some(selected)
}

fn lower_window(
    mut window: window::Window,
    equations: &[rumoca_core::Statement],
    span: Span,
    scope: Scope<'_>,
    bounds: &HashMap<VarName, (i64, i64)>,
    facts: &mut GuardFacts,
) -> Result<rumoca_core::Statement, ToDaeError> {
    let equations = rectangularize_loop_body(
        equations,
        Scope {
            active_window: Some(&window),
            ..scope
        },
        bounds,
        facts,
    )?;
    let active = window.rewrite(&equations);
    Ok(rumoca_core::Statement::For {
        indices: vec![window.axis],
        equations: vec![rumoca_core::Statement::If {
            cond_blocks: vec![rumoca_core::StatementBlock {
                cond: window.select,
                stmts: active,
            }],
            else_block: None,
            span,
        }],
        span,
    })
}

/// An unconditional array read in the iteration's first expression bounds
/// every successful ascending, unit-step iteration. Keep one extra iteration
/// to diagnose an oversized domain at the original point in execution. A
/// prior break/return may legitimately exit before this first invalid index.
fn indexed_loop_envelope(
    index: &rumoca_core::ForIndex,
    equations: &[rumoca_core::Statement],
    static_integers: &HashMap<VarName, i64>,
    shapes: &ShapeEnvironment,
) -> Result<Option<DependentEnvelope>, ToDaeError> {
    let Expression::Range {
        start, step: None, ..
    } = &index.range
    else {
        return Ok(None);
    };
    let Some(lower) = static_shape_integer_expression(start, static_integers, shapes)? else {
        return Ok(None);
    };
    let first = match equations.first() {
        Some(rumoca_core::Statement::Assignment { value, .. }) => Some(value),
        Some(rumoca_core::Statement::If { cond_blocks, .. }) => {
            cond_blocks.first().map(|b| &b.cond)
        }
        _ => None,
    };
    let extent = first
        .and_then(|expr| eager_index_extent(expr, index, shapes))
        .or_else(|| guarded_effect_extent(equations, index, shapes, static_integers));
    let Some(extent) = extent else {
        return Ok(None);
    };
    if lower < 1 || lower > extent + 1 {
        return Ok(None);
    }
    Ok(Some(DependentEnvelope {
        lower,
        upper: extent + 1,
        step: 1,
    }))
}

/// A scan guarded by `invariant && row[i] == ...` may perform no read at
/// all. Beyond the axis extent its first iteration either diagnoses a checked
/// read or performs no writes. In the latter case every subsequent iteration
/// follows the same invariant path from the same state.
fn guarded_effect_extent(
    statements: &[rumoca_core::Statement],
    index: &rumoca_core::ForIndex,
    shapes: &ShapeEnvironment,
    static_integers: &HashMap<VarName, i64>,
) -> Option<i64> {
    use rumoca_core::Statement;
    match statements {
        [
            Statement::For {
                indices, equations, ..
            },
        ] if indices.iter().all(|inner| {
            inner.ident != index.ident
                && static_function_range(&inner.range, static_integers, shapes)
                    .ok()
                    .flatten()
                    .is_some()
        }) =>
        {
            guarded_effect_extent(equations, index, shapes, static_integers)
        }
        [
            Statement::If {
                cond_blocks,
                else_block: None,
                ..
            },
        ] => {
            let [branch] = cond_blocks.as_slice() else {
                return None;
            };
            let Expression::Binary {
                op: OpBinary::And,
                lhs,
                rhs,
                ..
            } = &branch.cond
            else {
                return None;
            };
            if !repeatable_guard(lhs) || expression_reads_name(lhs, &VarName::new(&index.ident)) {
                return None;
            }
            eager_index_extent(rhs, index, shapes)
        }
        _ => None,
    }
}

/// Only compare existing locals and literals. A function call could have a
/// side effect or read external state even when the iterator does not occur.
fn repeatable_guard(expr: &Expression) -> bool {
    let simple_subscripts = |subscripts: &[Subscript]| {
        subscripts.iter().all(|s| match s {
            Subscript::Expr { expr, .. } => repeatable_guard(expr),
            Subscript::Index { .. } => true,
            _ => false,
        })
    };
    match expr {
        Expression::Literal { .. } => true,
        Expression::VarRef { subscripts, .. } => simple_subscripts(subscripts),
        Expression::Index {
            base, subscripts, ..
        } => repeatable_guard(base) && simple_subscripts(subscripts),
        Expression::Binary { lhs, rhs, .. } => repeatable_guard(lhs) && repeatable_guard(rhs),
        Expression::Unary { rhs, .. } => repeatable_guard(rhs),
        _ => false,
    }
}

fn eager_index_extent(
    expr: &Expression,
    index: &rumoca_core::ForIndex,
    shapes: &ShapeEnvironment,
) -> Option<i64> {
    match expr {
        Expression::VarRef {
            name, subscripts, ..
        } => indexed_axis_extent(name, subscripts, index, shapes),
        Expression::Index {
            base, subscripts, ..
        } => {
            let Expression::VarRef {
                name,
                subscripts: inner,
                ..
            } = base.as_ref()
            else {
                return None;
            };
            if !inner.is_empty() {
                return None;
            }
            indexed_axis_extent(name, subscripts, index, shapes)
        }
        Expression::Unary { rhs, .. } => eager_index_extent(rhs, index, shapes),
        Expression::BuiltinCall {
            function: BuiltinFunction::Abs,
            args,
            ..
        } if args.len() == 1 => eager_index_extent(&args[0], index, shapes),
        Expression::Binary { op, lhs, rhs, .. } => {
            eager_index_extent(lhs, index, shapes).or_else(|| {
                if matches!(op, OpBinary::And | OpBinary::Or) {
                    None
                } else {
                    eager_index_extent(rhs, index, shapes)
                }
            })
        }
        _ => None,
    }
}

fn indexed_axis_extent(
    name: &Reference,
    subscripts: &[Subscript],
    index: &rumoca_core::ForIndex,
    shapes: &ShapeEnvironment,
) -> Option<i64> {
    let shape = shapes.get(name.var_name())?;
    subscripts
        .iter()
        .zip(shape)
        .find_map(|(subscript, extent)| {
            let Subscript::Expr { expr, .. } = subscript else {
                return None;
            };
            let Expression::VarRef {
                name, subscripts, ..
            } = expr.as_ref()
            else {
                return None;
            };
            let bound = match index.binder {
                rumoca_core::IndexBinderProvenance::Source(id) => name.target_def_id() == Some(id),
                rumoca_core::IndexBinderProvenance::Generated => {
                    name.is_generated() && name.as_str() == index.ident
                }
            };
            (bound && subscripts.is_empty()).then_some(i64::from(*extent))
        })
}

fn rectangularize_loop_body(
    equations: &[rumoca_core::Statement],
    scope: Scope<'_>,
    bounds: &HashMap<VarName, (i64, i64)>,
    facts: &mut GuardFacts,
) -> Result<Vec<rumoca_core::Statement>, ToDaeError> {
    let (body_static, body_shapes) =
        scoped_domain_facts(scope.static_integers, scope.shapes, bounds);
    let equations = rectangularize_loops_in_scope(
        equations,
        Scope {
            static_integers: &body_static,
            shapes: &body_shapes,
            bounds,
            kinds: scope.kinds,
            active_window: scope.active_window,
        },
        facts,
    )?;
    let mut rewriter = MaskedComprehensionRewriter {
        static_integers: &body_static,
        shapes: &body_shapes,
        bounds,
        error: None,
    };
    let equations = rewriter.rewrite_statements(&equations);
    match rewriter.error {
        Some(error) => Err(error),
        None => Ok(equations),
    }
}

fn scoped_domain_facts(
    static_integers: &HashMap<VarName, i64>,
    shapes: &ShapeEnvironment,
    bounds: &HashMap<VarName, (i64, i64)>,
) -> (HashMap<VarName, i64>, ShapeEnvironment) {
    let static_integers = static_integers
        .iter()
        .filter(|(name, _)| !bounds.contains_key(*name))
        .map(|(name, value)| (name.clone(), *value))
        .collect();
    let mut shapes = shapes.clone();
    for (name, (lower, upper)) in bounds {
        shapes.bind_integer_bounds(name.clone(), *lower, *upper);
    }
    (static_integers, shapes)
}

fn rectangularize_conditional(
    branches: &[rumoca_core::StatementBlock],
    fallback: Option<&[rumoca_core::Statement]>,
    span: Span,
    scope: Scope<'_>,
    facts: &mut GuardFacts,
) -> Result<rumoca_core::Statement, ToDaeError> {
    let conditions = branches.iter().map(|block| &block.cond).collect::<Vec<_>>();
    let mut entries = facts.branch_entries(&conditions, scope.facts());
    let mut fallthrough = entries.pop().ok_or_else(|| {
        ToDaeError::unsupported_flat(
            "bounded loop conditional",
            "a conditional has no fall-through entry",
            span,
        )
    })?;
    let cond_blocks = branches
        .iter()
        .zip(&mut entries)
        .map(|(block, entry)| {
            Ok(rumoca_core::StatementBlock {
                cond: block.cond.clone(),
                stmts: rectangularize_loops_in_scope(&block.stmts, scope, entry)?,
            })
        })
        .collect::<Result<Vec<_>, ToDaeError>>()?;
    let else_block = fallback
        .map(|branch| rectangularize_loops_in_scope(branch, scope, &mut fallthrough))
        .transpose()?;
    entries.push(fallthrough);
    *facts = GuardFacts::join(&entries);
    Ok(rumoca_core::Statement::If {
        cond_blocks,
        else_block,
        span,
    })
}

fn require_entry_invariant_range(
    range: &Expression,
    body: &[rumoca_core::Statement],
    span: Span,
) -> Result<(), ToDaeError> {
    // MLS §10.1: `size(x, i)` reads the declared shape of `x`, which a body
    // write cannot change, so only value reads pin the entry snapshot.
    let mut reads = super::super::ValueReads::new(crate::construction::FUNCTION_BODY_CALLS);
    rumoca_core::ExpressionVisitor::visit_expression(&mut reads, range);
    if reads
        .names
        .iter()
        .any(|reference| super::loop_local_substitution::statements_assign_name(body, reference))
    {
        return Err(ToDaeError::unsupported_flat(
            "function loop domain",
            "a bounded dynamic range requires an entry snapshot when its body writes a range operand",
            span,
        ));
    }
    Ok(())
}

struct MaskedComprehensionRewriter<'a> {
    static_integers: &'a HashMap<VarName, i64>,
    shapes: &'a ShapeEnvironment,
    bounds: &'a HashMap<VarName, (i64, i64)>,
    error: Option<ToDaeError>,
}

impl ExpressionRewriter for MaskedComprehensionRewriter<'_> {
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
    fn rewrite_expression(&mut self, expression: &Expression) -> Expression {
        let Expression::ArrayComprehension {
            expr,
            indices,
            filter: None,
            span,
        } = expression
        else {
            return self.walk_expression(expression);
        };
        let [index] = indices.as_slice() else {
            return self.walk_expression(expression);
        };
        let is_static = match static_function_range(&index.range, self.static_integers, self.shapes)
        {
            Ok(value) => value.is_some(),
            Err(error) => {
                self.error.get_or_insert(error);
                return expression.clone();
            }
        };
        if is_static {
            return self.walk_expression(expression);
        }
        let envelope = match dependent_range_envelope(
            &index.range,
            self.static_integers,
            self.shapes,
            self.bounds,
        ) {
            Ok(value) => value,
            Err(error) => {
                self.error.get_or_insert(error);
                return expression.clone();
            }
        };
        let Some(envelope) = envelope else {
            return self.walk_expression(expression);
        };
        // This zero-filled reduction view retains its existing unit-stride
        // shape contract. Strided statement domains are admitted separately.
        if envelope.step != 1 {
            return self.walk_expression(expression);
        }
        if !comprehension_body_reads_binder(expr, index) {
            return self.walk_expression(expression);
        }
        let guard = match range_membership_guard(
            index.binder,
            &index.name,
            &index.range,
            envelope.step,
            *span,
        ) {
            Ok(guard) => guard,
            Err(error) => {
                self.error.get_or_insert(error);
                return expression.clone();
            }
        };
        Expression::ArrayComprehension {
            expr: Box::new(Expression::If {
                branches: vec![(guard, self.rewrite_expression(expr))],
                else_branch: Box::new(Expression::Literal {
                    value: Literal::Integer(0),
                    span: *span,
                }),
                span: *span,
            }),
            indices: vec![rumoca_core::ComprehensionIndex {
                binder: index.binder,
                name: index.name.clone(),
                range: integer_range(envelope.lower, envelope.upper, *span),
            }],
            filter: None,
            span: *span,
        }
    }
}

impl StatementRewriter for MaskedComprehensionRewriter<'_> {}

fn ordered_range_bounds(lower: i64, step: i64, upper: i64) -> (i64, i64) {
    if (step > 0 && lower <= upper) || (step < 0 && lower >= upper) {
        (lower.min(upper), lower.max(upper))
    } else {
        (lower, lower)
    }
}

fn dependent_range_envelope(
    range: &Expression,
    static_integers: &HashMap<VarName, i64>,
    shapes: &ShapeEnvironment,
    bounds: &HashMap<VarName, (i64, i64)>,
) -> Result<Option<DependentEnvelope>, ToDaeError> {
    let Expression::Range {
        start, step, end, ..
    } = range
    else {
        return Ok(None);
    };
    let step = match step {
        None => 1,
        Some(step) => {
            let Some(step) = static_shape_integer_expression(step, static_integers, shapes)? else {
                return Ok(None);
            };
            step
        }
    };
    if step == 0 || step.checked_abs().is_none() {
        return Ok(None);
    }
    let mut scoped_shapes = shapes.clone();
    for (name, value) in static_integers {
        scoped_shapes.bind_scalar_value(name.clone(), EvalValue::Integer(*value));
    }
    for (name, (lower, upper)) in bounds {
        scoped_shapes.bind_integer_bounds(name.clone(), *lower, *upper);
    }
    // MLS §10.4.1: every element lies between the start and the end, so an
    // ascending range needs only the least start and the greatest end, each
    // proven by any source (settled values, binders, guards).
    let start = scoped_shapes.proven_integer_interval(start);
    let end = scoped_shapes.proven_integer_interval(end);
    let (lower, upper) = if step > 0 {
        (start.lower, end.upper)
    } else {
        (end.lower, start.upper)
    };
    let (Some(lower), Some(upper)) = (lower, upper) else {
        return Ok(None);
    };
    if step != 1 && step != -1 {
        // A strided membership guard is anchored at the start.
        let Some((start_lower, start_upper)) = start.bounds() else {
            return Ok(None);
        };
        if lower.checked_sub(start_upper).is_none() || upper.checked_sub(start_lower).is_none() {
            return Ok(None);
        }
    }
    Ok(Some(DependentEnvelope { lower, upper, step }))
}

fn comprehension_body_reads_binder(
    expression: &Expression,
    index: &rumoca_core::ComprehensionIndex,
) -> bool {
    struct Reads<'a> {
        index: &'a rumoca_core::ComprehensionIndex,
        found: bool,
    }
    impl rumoca_core::ExpressionVisitor for Reads<'_> {
        /// A read is a leaf: function bodies hold no shared call (see `FUNCTION_BODY_CALLS`).
        fn visit_call_result(&mut self, _id: rumoca_core::CallResultId) {}
        fn visit_var_ref(&mut self, reference: &Reference, subscripts: &[Subscript]) {
            self.found |= subscripts.is_empty()
                && match self.index.binder {
                    rumoca_core::IndexBinderProvenance::Source(id) => {
                        reference.target_def_id() == Some(id)
                    }
                    rumoca_core::IndexBinderProvenance::Generated => {
                        reference.is_generated() && reference.as_str() == self.index.name
                    }
                };
            self.walk_var_ref(reference, subscripts);
        }
    }
    let mut reads = Reads {
        index,
        found: false,
    };
    rumoca_core::ExpressionVisitor::visit_expression(&mut reads, expression);
    reads.found
}

fn range_membership_guard(
    binder: rumoca_core::IndexBinderProvenance,
    display_name: &str,
    range: &Expression,
    stride: i64,
    span: Span,
) -> Result<Expression, ToDaeError> {
    let Expression::Range { start, end, .. } = range else {
        return Err(ToDaeError::unsupported_flat(
            "function loop domain",
            "a masked compact loop requires an explicit range",
            span,
        ));
    };
    let range_span = expression_span(range)?;
    let binder = binder
        .reference(display_name, range_span)
        .map_err(|error| {
            ToDaeError::unsupported_flat(
                "function loop iterator",
                format!("invalid issued iterator identity: {error}"),
                range_span,
            )
        })?;
    let binder = || Expression::VarRef {
        name: binder.clone(),
        subscripts: Vec::new(),
        span: range_span,
    };
    let lower = Expression::Binary {
        op: if stride > 0 {
            OpBinary::Ge
        } else {
            OpBinary::Le
        },
        lhs: Box::new(binder()),
        rhs: start.clone(),
        span,
    };
    let upper = Expression::Binary {
        op: if stride > 0 {
            OpBinary::Le
        } else {
            OpBinary::Ge
        },
        lhs: Box::new(binder()),
        rhs: end.clone(),
        span,
    };
    let membership = Expression::Binary {
        op: OpBinary::And,
        lhs: Box::new(lower),
        rhs: Box::new(upper),
        span,
    };
    if stride == 1 || stride == -1 {
        return Ok(membership);
    }
    let Some(magnitude) = stride.checked_abs().filter(|magnitude| *magnitude > 0) else {
        return Err(ToDaeError::unsupported_flat(
            "function loop domain",
            "a bounded dynamic stride must have a finite positive magnitude",
            span,
        ));
    };
    let integer = |value| Expression::Literal {
        value: Literal::Integer(value),
        span,
    };
    let congruence = Expression::Binary {
        op: OpBinary::Eq,
        lhs: Box::new(Expression::BuiltinCall {
            function: BuiltinFunction::Mod,
            args: vec![
                Expression::Binary {
                    op: OpBinary::Sub,
                    lhs: Box::new(binder()),
                    rhs: start.clone(),
                    span,
                },
                integer(magnitude),
            ],
            span,
        }),
        rhs: Box::new(integer(0)),
        span,
    };
    Ok(Expression::Binary {
        op: OpBinary::And,
        lhs: Box::new(membership),
        rhs: Box::new(congruence),
        span,
    })
}

fn oriented_integer_range(lower: i64, upper: i64, source_step: i64, span: Span) -> Expression {
    if source_step > 0 {
        return integer_range(lower, upper, span);
    }
    Expression::Range {
        start: Box::new(Expression::Literal {
            value: Literal::Integer(upper),
            span,
        }),
        step: Some(Box::new(Expression::Literal {
            value: Literal::Integer(-1),
            span,
        })),
        end: Box::new(Expression::Literal {
            value: Literal::Integer(lower),
            span,
        }),
        span,
    }
}

pub(super) fn integer_range(lower: i64, upper: i64, span: Span) -> Expression {
    let integer = |value| Expression::Literal {
        value: Literal::Integer(value),
        span,
    };
    Expression::Range {
        start: Box::new(integer(lower)),
        step: None,
        end: Box::new(integer(upper)),
        span,
    }
}

fn combine_guards(mut guards: Vec<Expression>) -> Option<Expression> {
    let mut condition = guards.pop()?;
    while let Some(guard) = guards.pop() {
        let span = expression_span(&condition).ok()?;
        condition = Expression::Binary {
            op: OpBinary::And,
            lhs: Box::new(guard),
            rhs: Box::new(condition),
            span,
        };
    }
    Some(condition)
}
