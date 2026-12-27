//! Read-only queries over the checked expression arena.
//!
//! Queries use branded identities directly. They never recover variable
//! identity from display text and never need malformed-expression branches:
//! every operand was checked when its node entered the arena.

use std::collections::BTreeSet;

use crate::{
    ConditionId, ConditionOperation, CoordinateView, DaeView, DomainId, ExprId,
    ExpressionOperation, ExpressionView, FunctionConditionalId, FunctionValueId, StateId,
    SubscriptView, VariableId,
};

impl<'dae> DaeView<'dae> {
    /// Expression roots read by a condition, following its checked Boolean
    /// operands. Initial, unconditional and clock activations have no data
    /// expression. A caller can seed `seen` to prune a subgraph and share it
    /// across roots so a common condition is expanded only once.
    pub fn condition_expressions(
        self,
        root: ConditionId<'dae>,
        seen: &mut BTreeSet<ConditionId<'dae>>,
    ) -> impl Iterator<Item = ExprId<'dae>> {
        let mut pending = vec![root];
        std::iter::from_fn(move || self.next_condition_expression(&mut pending, seen))
    }

    fn next_condition_expression(
        self,
        pending: &mut Vec<ConditionId<'dae>>,
        seen: &mut BTreeSet<ConditionId<'dae>>,
    ) -> Option<ExprId<'dae>> {
        while let Some(id) = pending.pop() {
            if !seen.insert(id) {
                continue;
            }
            let condition = self
                .condition(id)
                .expect("checked condition identity resolves");
            match condition.operation() {
                ConditionOperation::Relation(id) => {
                    let relation = self
                        .relation(id)
                        .expect("checked relation identity resolves");
                    return Some(relation.expression());
                }
                ConditionOperation::Discrete(expression) => return Some(expression),
                ConditionOperation::Not(inner) => pending.push(inner),
                ConditionOperation::And(lhs, rhs)
                | ConditionOperation::Or(lhs, rhs)
                | ConditionOperation::AnyRise(lhs, rhs) => pending.extend([lhs, rhs]),
                ConditionOperation::Initial
                | ConditionOperation::Always
                | ConditionOperation::Clock(_) => {}
            }
        }
        None
    }
}

/// Visit one expression DAG, including index and slice expressions.
///
/// Shared nodes are visited once. The root is visited before its operands.
pub fn for_each_expression<'dae>(
    dae: DaeView<'dae>,
    root: ExprId<'dae>,
    mut visit: impl FnMut(ExprId<'dae>, ExpressionView<'dae>),
) {
    walk_root(dae, root, &mut |expression, node| {
        visit(expression, node);
        true
    });
}

/// Visit one expression DAG while allowing a semantic owner to stop descent.
///
/// The visitor returns `true` to visit an expression's operands and `false`
/// when the expression is already an owned leaf for the query. Shared nodes
/// are visited once. This keeps dependency selection at the checked DAE
/// boundary without requiring consumers to reproduce the expression grammar.
/// The visited set is this thread's shared stamp table, so a call costs only
/// the nodes it reaches, nested or not; a multi-root pass uses an
/// [`ExpressionTraversal`].
pub fn for_each_expression_pruned<'dae>(
    dae: DaeView<'dae>,
    root: ExprId<'dae>,
    mut visit: impl FnMut(ExprId<'dae>, ExpressionView<'dae>) -> bool,
) {
    walk_root(dae, root, &mut visit);
}

/// One shared walker for every visitor type, so callers do not each compile a
/// copy of the traversal.
fn walk_root<'dae>(
    dae: DaeView<'dae>,
    root: ExprId<'dae>,
    visit: &mut dyn FnMut(ExprId<'dae>, ExpressionView<'dae>) -> bool,
) {
    with_shared_stamps(dae, &mut |stamps| {
        walk_pruned(
            dae,
            stamps,
            &mut vec![root],
            &mut |_, _| false,
            &mut |id, node| Some(visit(id, node)),
        );
    });
}

/// Walk `pending`, last first, marking each expression in `stamps`' open pass.
/// The visitor answers `Some(true)` to descend, `Some(false)` to prune, and
/// `None` to stop; the walk returns whether it stopped.
fn walk_pruned<'dae>(
    dae: DaeView<'dae>,
    stamps: &mut StampTable,
    pending: &mut Vec<ExprId<'dae>>,
    prune_state: &mut dyn FnMut(FunctionConditionalId<'dae>, FunctionValueId<'dae>) -> bool,
    visit: &mut dyn FnMut(ExprId<'dae>, ExpressionView<'dae>) -> Option<bool>,
) -> bool {
    walk_projected(dae, stamps, pending, prune_state, visit, &mut |_, _| None)
}

fn walk_projected<'dae>(
    dae: DaeView<'dae>,
    stamps: &mut StampTable,
    pending: &mut Vec<ExprId<'dae>>,
    prune_state: &mut dyn FnMut(FunctionConditionalId<'dae>, FunctionValueId<'dae>) -> bool,
    visit: &mut dyn FnMut(ExprId<'dae>, ExpressionView<'dae>) -> Option<bool>,
    project: &mut dyn FnMut(ExprId<'dae>, ExpressionView<'dae>) -> Option<ExprId<'dae>>,
) -> bool {
    while let Some(expression) = pending.pop() {
        if !stamps.mark(expression) {
            continue;
        }
        let node = dae
            .expression(expression)
            .expect("a branded expression identity resolves in its owning DAE");
        match visit(expression, node) {
            Some(true) => {
                push_projected_children(dae, expression, node, pending, prune_state, project)
            }
            Some(false) => {}
            None => return true,
        }
    }
    false
}

fn push_projected_children<'dae>(
    dae: DaeView<'dae>,
    expression: ExprId<'dae>,
    node: ExpressionView<'dae>,
    pending: &mut Vec<ExprId<'dae>>,
    prune_state: &mut dyn FnMut(FunctionConditionalId<'dae>, FunctionValueId<'dae>) -> bool,
    project: &mut dyn FnMut(ExprId<'dae>, ExpressionView<'dae>) -> Option<ExprId<'dae>>,
) {
    match project(expression, node) {
        Some(selected) => pending.push(selected),
        None => push_children(dae, node.operation(), pending, prune_state),
    }
}

/// Generation-stamped visited marks: stamp `0` is never visited, and each pass
/// marks with a fresh generation, so opening a pass never clears the table
/// (except after the generation counter wraps).
#[derive(Debug, Default)]
struct StampTable {
    stamps: Vec<u32>,
    generation: u32,
}

impl StampTable {
    fn begin_pass(&mut self, len: usize) {
        if self.stamps.len() < len {
            #[cfg(test)]
            STAMP_TABLE_GROWTHS.with(|growths| growths.set(growths.get() + 1));
            self.stamps.resize(len, 0);
        }
        self.generation = self.generation.checked_add(1).unwrap_or_else(|| {
            self.stamps.fill(0);
            1
        });
    }

    /// Mark `expression` in the open pass; `false` when it already was.
    fn mark(&mut self, expression: ExprId<'_>) -> bool {
        let stamp = &mut self.stamps[expression.index() as usize];
        (*stamp != self.generation) && {
            *stamp = self.generation;
            true
        }
    }
}

#[cfg(test)]
thread_local! {
    /// How many times a stamp table on this thread grew to cover a larger arena.
    pub(crate) static STAMP_TABLE_GROWTHS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

thread_local! {
    /// Stamp tables idle on this thread. A walk takes one for its duration and
    /// returns it, so a walk nested in another walk's visitor takes a second
    /// table instead of allocating one: the pool holds one table per nesting
    /// depth ever reached, each sized once to the largest arena it has seen,
    /// and a query costs only the nodes it reaches.
    static STAMP_POOL: std::cell::RefCell<Vec<StampTable>> = const {
        std::cell::RefCell::new(Vec::new())
    };
}

fn with_shared_stamps(dae: DaeView<'_>, walk: &mut dyn FnMut(&mut StampTable)) {
    let mut table = STAMP_POOL
        .with(|pool| pool.borrow_mut().pop())
        .unwrap_or_default();
    table.begin_pass(dae.expression_count());
    walk(&mut table);
    STAMP_POOL.with(|pool| pool.borrow_mut().push(table));
}

/// Reusable workspace for pruned expression walks over one DAE.
///
/// The visited set is the whole expression arena, so allocating one per walk
/// makes a multi-root query cost `roots * arena` before it looks at a single
/// operand. The visited sets are therefore the thread's pooled stamp tables,
/// shared by every traversal and every nested walk: each pass stamps nodes
/// with a fresh generation instead of clearing, so a workspace is free to
/// create and a query costs only the nodes it reaches. The pending stack is
/// kept across passes so a steady-state query allocates nothing at all.
///
/// [`visit_pruned`](Self::visit_pruned) takes all of a pass's roots together
/// and shares one visited set across them. A node reachable from several roots
/// is therefore visited once per pass rather than once per root, which is the
/// exact semantics an accumulating query wants: the visitor decides from the
/// node alone, so a second arrival could only repeat the first answer.
#[derive(Debug, Default)]
pub struct ExpressionTraversal<'dae> {
    pending: Vec<ExprId<'dae>>,
}

impl<'dae> ExpressionTraversal<'dae> {
    /// An empty workspace that sizes itself on its first pass.
    #[must_use]
    pub const fn new() -> Self {
        Self {
            pending: Vec::new(),
        }
    }

    /// Visit every expression reachable from `roots`, pruned by the visitor.
    ///
    /// The visitor returns `true` to descend into an expression's operands and
    /// `false` when the expression is an owned leaf for the query. Roots are
    /// visited in the order given.
    pub fn visit_pruned(
        &mut self,
        dae: DaeView<'dae>,
        roots: impl IntoIterator<Item = ExprId<'dae>>,
        visit: impl FnMut(ExprId<'dae>, ExpressionView<'dae>) -> bool,
    ) {
        self.visit_pruned_with_conditional_states(dae, roots, |_, _| false, visit);
    }

    /// Visit expressions while treating selected exact conditional states as leaves.
    /// The predicate selects state interfaces; it issues no assignedness or payload.
    pub fn visit_pruned_with_conditional_states(
        &mut self,
        dae: DaeView<'dae>,
        roots: impl IntoIterator<Item = ExprId<'dae>>,
        mut prune_state: impl FnMut(FunctionConditionalId<'dae>, FunctionValueId<'dae>) -> bool,
        mut visit: impl FnMut(ExprId<'dae>, ExpressionView<'dae>) -> bool,
    ) {
        self.pending.clear();
        self.pending.extend(roots);
        self.pending.reverse();
        let pending = &mut self.pending;
        with_shared_stamps(dae, &mut |stamps| {
            walk_pruned(dae, stamps, pending, &mut prune_state, &mut |id, node| {
                Some(visit(id, node))
            });
        });
    }

    /// Visit a semantic projection of existing checked source expressions.
    ///
    /// A semantic owner may select an existing value instead of descending
    /// into every source operand. `None` retains the full source descent.
    /// This read-only query changes neither the source DAG nor its owners.
    /// The same pending stack and visited stamps cover all selected values.
    pub fn visit_projected(
        &mut self,
        dae: DaeView<'dae>,
        roots: impl IntoIterator<Item = ExprId<'dae>>,
        mut project: impl FnMut(ExprId<'dae>, ExpressionView<'dae>) -> Option<ExprId<'dae>>,
        mut visit: impl FnMut(ExprId<'dae>, ExpressionView<'dae>),
    ) {
        self.pending.clear();
        self.pending.extend(roots);
        self.pending.reverse();
        with_shared_stamps(dae, &mut |stamps| {
            walk_projected(
                dae,
                stamps,
                &mut self.pending,
                &mut |_, _| false,
                &mut |id, node| {
                    visit(id, node);
                    Some(true)
                },
                &mut project,
            );
        });
    }
}

/// True when any coordinate in `root` belongs to `variable`.
///
/// Current, derivative, `pre`, and role-specific coordinate forms all retain
/// the same declaration identity and therefore all count as uses.
pub fn expr_contains_var<'dae>(
    dae: DaeView<'dae>,
    root: ExprId<'dae>,
    variable: VariableId<'dae>,
) -> bool {
    expression_any(dae, root, |node| {
        node.variable_coordinate() == Some(variable)
    })
}

/// True when `root` itself denotes `variable`, optionally through indexing.
///
/// This intentionally does not search arithmetic operands. Use
/// [`expr_contains_var`] for a recursive occurrence query.
pub fn expr_refers_to_var<'dae>(
    dae: DaeView<'dae>,
    root: ExprId<'dae>,
    variable: VariableId<'dae>,
) -> bool {
    let node = dae
        .expression(root)
        .expect("a branded expression identity resolves in its owning DAE");
    if node.variable_coordinate() == Some(variable) {
        return true;
    }
    match node.operation() {
        ExpressionOperation::Index { base, .. } => expr_refers_to_var(dae, base, variable),
        _ => false,
    }
}

/// True when `root` reads a binder of `domain`.
pub fn expr_reads_binder_of<'dae>(
    dae: DaeView<'dae>,
    root: ExprId<'dae>,
    domain: DomainId<'dae>,
) -> bool {
    expression_any(dae, root, |node| {
        matches!(
            node.operation(),
            ExpressionOperation::Coordinate(CoordinateView::Binder(binder))
                if binder.domain() == domain
        )
    })
}

/// True when `root` contains the derivative coordinate of `state`.
pub fn expr_contains_der_of<'dae>(
    dae: DaeView<'dae>,
    root: ExprId<'dae>,
    state: StateId<'dae>,
) -> bool {
    expression_any(dae, root, |node| {
        matches!(
            node.operation(),
            ExpressionOperation::Coordinate(CoordinateView::Derivative(candidate))
                if candidate == state
        )
    })
}

/// True when `root` contains a derivative accepted by `matches`.
pub fn expr_contains_der_of_any<'dae>(
    dae: DaeView<'dae>,
    root: ExprId<'dae>,
    mut matches: impl FnMut(StateId<'dae>) -> bool,
) -> bool {
    expression_any(dae, root, |node| match node.operation() {
        ExpressionOperation::Coordinate(CoordinateView::Derivative(state)) => matches(state),
        _ => false,
    })
}

fn expression_any<'dae>(
    dae: DaeView<'dae>,
    root: ExprId<'dae>,
    mut predicate: impl FnMut(ExpressionView<'dae>) -> bool,
) -> bool {
    let mut found = false;
    with_shared_stamps(dae, &mut |stamps| {
        found = walk_pruned(
            dae,
            stamps,
            &mut vec![root],
            &mut |_, _| false,
            &mut |_, node| (!predicate(node)).then_some(true),
        );
    });
    found
}

fn push_children<'dae>(
    dae: DaeView<'dae>,
    operation: ExpressionOperation<'dae>,
    pending: &mut Vec<ExprId<'dae>>,
    prune_state: &mut dyn FnMut(FunctionConditionalId<'dae>, FunctionValueId<'dae>) -> bool,
) {
    match operation {
        ExpressionOperation::Literal(_)
        | ExpressionOperation::Coordinate(_)
        | ExpressionOperation::AssignedParameter { .. }
        | ExpressionOperation::FunctionFoldParameter { .. } => {}
        ExpressionOperation::Range(range) => {
            pending.push(range.stop().expression());
            if let Some(step) = range.explicit_step() {
                pending.push(step.expression());
            }
            pending.push(range.start().expression());
        }
        ExpressionOperation::Unary { operand, .. } => pending.push(operand),
        ExpressionOperation::ClockTransfer { source, .. } => pending.push(source),
        ExpressionOperation::Binary { lhs, rhs, .. } => {
            pending.push(rhs);
            pending.push(lhs);
        }
        ExpressionOperation::Conditional(operands)
        | ExpressionOperation::Array(operands)
        | ExpressionOperation::Record(operands)
        | ExpressionOperation::Builtin {
            arguments: operands,
            ..
        }
        | ExpressionOperation::Call {
            arguments: operands,
            ..
        } => pending.extend(operands.iter()),
        ExpressionOperation::StringConversion { value, format, .. } => {
            pending.push(value);
            match format {
                crate::StringConversionFormatView::Options {
                    minimum_length,
                    left_justified,
                    significant_digits,
                } => {
                    pending.extend(minimum_length);
                    pending.extend(left_justified);
                    pending.extend(significant_digits);
                }
                crate::StringConversionFormatView::Format { value } => pending.push(value),
            }
        }
        ExpressionOperation::Comprehension { body, .. } => pending.push(body),
        ExpressionOperation::Field { base, .. } => pending.push(base),
        ExpressionOperation::PassAssigned { operand } => pending.push(operand),
        ExpressionOperation::FunctionValue { definition, .. } => pending.push(definition.rhs()),
        ExpressionOperation::FunctionFoldOutput { fold, .. } => {
            let fold = dae
                .function_fold(fold)
                .expect("checked function fold identity resolves");
            pending.extend(fold.initial_values().rhs_iter());
            pending.extend(fold.update_values().rhs_iter());
            pending.extend(fold.continuation());
        }
        ExpressionOperation::FunctionConditionalOutput {
            conditional, value, ..
        } => {
            let conditional = dae
                .function_conditional(conditional)
                .expect("checked function conditional identity resolves");
            assert!(
                conditional
                    .visit_value_inputs_pruned(value, prune_state, |input| pending.push(input))
            );
        }
        ExpressionOperation::Index { base, subscripts } => {
            push_subscripts(subscripts, pending);
            pending.push(base);
        }
        ExpressionOperation::ArrayUpdate {
            base,
            value,
            subscripts,
        } => {
            push_subscripts(subscripts, pending);
            pending.extend([base, value]);
        }
    }
}

fn push_subscripts<'dae>(subscripts: crate::SubscriptsView<'dae>, pending: &mut Vec<ExprId<'dae>>) {
    for subscript in subscripts.iter() {
        match subscript {
            SubscriptView::Index { expression, .. } | SubscriptView::Slice { expression, .. } => {
                pending.push(expression)
            }
            SubscriptView::Whole { .. } => {}
        }
    }
}
