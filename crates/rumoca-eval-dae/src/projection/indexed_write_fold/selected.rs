//! Walk only the points that write one cell of a fold's carried array.
//!
//! A fold node projects one cell of a carried array. The reference walk
//! projects the update at every point of the fold, so a loop that writes `k`
//! cells per point costs `points` passes for each of the `extent` cells. When
//! the update is a chain of unconditional scalar writes whose addresses are
//! exact at every point and read the same coordinates at every point, a point
//! that does not write the cell projects exactly what any other such point
//! projects: the incoming cell, then every address. So the walk visits point
//! zero, every point that writes the cell, and the first point that does not,
//! in ascending order. That is the reference walk's first-occurrence order of
//! dependencies and fold edges, at `O(writes of the cell + 1)` passes.

use super::super::{
    Activation, HashMap, IntegerBinding, Projection, ProjectionError, domain_context::Context,
    fold_graph::FoldNode,
};
use super::transparent;
use rumoca_ir_dae as dae;
use std::sync::Arc;

type ChainOwner<'dae> = (dae::FunctionFoldId<'dae>, u32, dae::ExprId<'dae>);

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
struct Invocation<'dae> {
    owner: ChainOwner<'dae>,
    activation: Activation,
    integer_profile: Arc<[IntegerBinding]>,
    parent: Arc<Context>,
}

/// The fold's points, and for each cell the ascending ordinals of the points
/// whose chain writes it.
#[derive(Debug)]
struct WriteTable {
    points: Box<[Vec<i64>]>,
    writers: Box<[Box<[u32]>]>,
}

#[derive(Default, Debug)]
pub(in crate::projection) struct SelectedWrites<'dae> {
    /// Each eligible chain's addresses, outermost write first.
    chains: HashMap<ChainOwner<'dae>, Option<Arc<[dae::ExprId<'dae>]>>>,
    tables: HashMap<Invocation<'dae>, Arc<WriteTable>>,
}

impl<'dae> Projection<'_, 'dae> {
    pub(in crate::projection) fn project_selected_writes(
        &mut self,
        node: &FoldNode<'dae>,
    ) -> Result<bool, ProjectionError> {
        #[cfg(test)]
        if self.cache.uncached_fold_reference || self.cache.uncached_indexed_write_folds {
            return Ok(false);
        }
        let view = self.view;
        let owner = (node.fold, node.carried, node.update);
        let chain = self
            .cache
            .selected_writes
            .chains
            .entry(owner)
            .or_insert_with(|| write_chain(view, node))
            .clone();
        let Some(addresses) = chain else {
            return Ok(false);
        };
        let key = Invocation {
            owner,
            activation: self.activation,
            integer_profile: Arc::clone(&node.integer_profile),
            parent: Arc::clone(&node.parent),
        };
        let table = match self.cache.selected_writes.tables.get(&key) {
            Some(table) => Arc::clone(table),
            None => {
                let Some(table) = self.write_table(node, &addresses) else {
                    return Ok(false);
                };
                let table = Arc::new(table);
                self.cache
                    .selected_writes
                    .tables
                    .insert(key, Arc::clone(&table));
                table
            }
        };
        let Some(writers) = table.writers.get(node.scalar) else {
            return Ok(false);
        };
        let mut first_other = 0u32;
        for &writer in writers.iter() {
            if writer != first_other {
                break;
            }
            first_other += 1;
        }
        let mut visits = Vec::with_capacity(writers.len() + 2);
        visits.push(0);
        visits.extend(writers.iter().copied());
        if (first_other as usize) < table.points.len() {
            visits.push(first_other);
        }
        visits.sort_unstable();
        visits.dedup();
        #[cfg(test)]
        {
            self.cache.selected_write_folds += 1;
        }
        let domain = view.function_fold(node.fold).unwrap().domain();
        let points = visits
            .into_iter()
            .map(|ordinal| table.points[ordinal as usize].clone());
        self.walk_fold_points(domain, points, |projection| {
            projection.projected_value(node.update, None, node.scalar)
        })?;
        Ok(true)
    }

    /// Every chain address at every point, or `None` when one is not exact
    /// or not in range there; the reference walk then reports it.
    fn write_table(
        &mut self,
        node: &FoldNode<'dae>,
        addresses: &[dae::ExprId<'dae>],
    ) -> Option<WriteTable> {
        let domain = self.view.function_fold(node.fold)?.domain();
        let points = self.view.domain(domain)?.structured().index_tuples().ok()?;
        if points.is_empty() {
            return None;
        }
        let initial = self.view.expression(node.initial)?;
        let [extent] = initial.value_type().dimensions() else {
            return None;
        };
        let mut writers = vec![Vec::new(); *extent as usize];
        let reads = self.binder_reads.len();
        let mut complete = true;
        for (ordinal, point) in points.iter().enumerate() {
            self.domain_contexts.push(domain, point.clone());
            let cells = self.written_cells(addresses, *extent);
            self.domain_contexts.pop();
            let (Some(cells), Ok(ordinal)) = (cells, u32::try_from(ordinal)) else {
                complete = false;
                break;
            };
            for cell in cells {
                writers[cell].push(ordinal);
            }
        }
        self.binder_reads.truncate(reads);
        complete.then(|| WriteTable {
            points: points.into_boxed_slice(),
            // Two writes of one cell at one point visit that point once.
            writers: writers
                .into_iter()
                .map(|mut points| {
                    points.dedup();
                    points.into_boxed_slice()
                })
                .collect(),
        })
    }

    /// The zero-based cells the chain writes at the active point, or `None`
    /// when an address is not exact or not within `1..=extent`.
    fn written_cells(
        &mut self,
        addresses: &[dae::ExprId<'dae>],
        extent: u32,
    ) -> Option<Vec<usize>> {
        let mut cells = Vec::with_capacity(addresses.len());
        for &address in addresses {
            let index = self.constant_update_integer(address, 0).ok()?;
            if !(1..=i64::from(extent)).contains(&index) {
                return None;
            }
            cells.push(usize::try_from(index - 1).ok()?);
        }
        Some(cells)
    }
}

/// The addresses of a chain of unconditional scalar `Index` writes on the
/// node's carried one-dimensional array, outermost first, when every address
/// reads the same coordinates at every point of the fold.
fn write_chain<'dae>(
    view: dae::DaeView<'dae>,
    node: &FoldNode<'dae>,
) -> Option<Arc<[dae::ExprId<'dae>]>> {
    if node.field.is_some() {
        return None;
    }
    let fold = view.function_fold(node.fold)?;
    let mut addresses = Vec::new();
    let mut update = transparent(view, node.update);
    loop {
        let expression = view.expression(update)?;
        match expression.operation() {
            dae::ExpressionOperation::ArrayUpdate {
                base,
                value,
                subscripts,
            } => {
                let replacement = view.expression(value)?.value_type();
                if expression.value_type().is_record()
                    || replacement.is_record()
                    || !replacement.dimensions().is_empty()
                    || expression.value_type().dimensions().len() != 1
                    || subscripts.len() != 1
                {
                    return None;
                }
                let Some(dae::SubscriptView::Index {
                    expression: address,
                    ..
                }) = subscripts.get(0)
                else {
                    return None;
                };
                if !same_reads_at_every_point(view, fold.domain(), node.fold, address) {
                    return None;
                }
                addresses.push(address);
                update = transparent(view, base);
            }
            dae::ExpressionOperation::FunctionFoldParameter { fold, carried, .. }
                if fold == node.fold && carried == node.carried =>
            {
                break;
            }
            _ => return None,
        }
    }
    (!addresses.is_empty()).then(|| addresses.into())
}

/// Whether every coordinate, parameter, and fold value `address` reads is
/// selected without this fold's binders or carried values, so a pass at any
/// point reads the same ones. Only Integer arithmetic, builtins, local
/// definitions, and indexing by point-independent subscripts are accepted.
fn same_reads_at_every_point<'dae>(
    view: dae::DaeView<'dae>,
    domain: dae::DomainId<'dae>,
    fold: dae::FunctionFoldId<'dae>,
    address: dae::ExprId<'dae>,
) -> bool {
    let Some(expression) = view.expression(address) else {
        return false;
    };
    let children = |operands: dae::ExpressionOperands<'dae>| {
        operands
            .iter()
            .all(|operand| same_reads_at_every_point(view, domain, fold, operand))
    };
    match expression.operation() {
        dae::ExpressionOperation::Literal(_) | dae::ExpressionOperation::Coordinate(_) => true,
        dae::ExpressionOperation::Unary { operand, .. } => {
            same_reads_at_every_point(view, domain, fold, operand)
        }
        dae::ExpressionOperation::Binary { lhs, rhs, .. } => {
            same_reads_at_every_point(view, domain, fold, lhs)
                && same_reads_at_every_point(view, domain, fold, rhs)
        }
        dae::ExpressionOperation::Builtin { arguments, .. } => children(arguments),
        dae::ExpressionOperation::FunctionValue { definition, .. } => {
            same_reads_at_every_point(view, domain, fold, definition.rhs())
        }
        dae::ExpressionOperation::FunctionFoldParameter { fold: read, .. } => read != fold,
        dae::ExpressionOperation::Index { base, subscripts } => {
            subscripts.iter().all(|subscript| match subscript {
                dae::SubscriptView::Index { expression, .. } => {
                    !reads_point(view, domain, fold, expression)
                        && same_reads_at_every_point(view, domain, fold, expression)
                }
                dae::SubscriptView::Whole { .. } | dae::SubscriptView::Slice { .. } => false,
            }) && same_reads_at_every_point(view, domain, fold, base)
        }
        _ => false,
    }
}

/// Whether `expression`'s value can differ between points of this fold: it
/// reads one of the fold's binders or carried values, directly or through a
/// local definition. Anything not understood counts as point-dependent.
fn reads_point<'dae>(
    view: dae::DaeView<'dae>,
    domain: dae::DomainId<'dae>,
    fold: dae::FunctionFoldId<'dae>,
    expression: dae::ExprId<'dae>,
) -> bool {
    let Some(node) = view.expression(expression) else {
        return true;
    };
    match node.operation() {
        dae::ExpressionOperation::Literal(_) => false,
        dae::ExpressionOperation::Coordinate(dae::CoordinateView::Binder(binder)) => {
            binder.domain() == domain
        }
        dae::ExpressionOperation::Coordinate(_) => false,
        dae::ExpressionOperation::Unary { operand, .. } => reads_point(view, domain, fold, operand),
        dae::ExpressionOperation::Binary { lhs, rhs, .. } => {
            reads_point(view, domain, fold, lhs) || reads_point(view, domain, fold, rhs)
        }
        dae::ExpressionOperation::Builtin { arguments, .. } => arguments
            .iter()
            .any(|argument| reads_point(view, domain, fold, argument)),
        dae::ExpressionOperation::FunctionValue { definition, .. } => {
            reads_point(view, domain, fold, definition.rhs())
        }
        dae::ExpressionOperation::FunctionFoldParameter { fold: read, .. } => read == fold,
        dae::ExpressionOperation::Index { base, subscripts } => {
            reads_point(view, domain, fold, base)
                || subscripts.iter().any(|subscript| match subscript {
                    dae::SubscriptView::Index { expression, .. }
                    | dae::SubscriptView::Slice { expression, .. } => {
                        reads_point(view, domain, fold, expression)
                    }
                    dae::SubscriptView::Whole { .. } => false,
                })
        }
        _ => true,
    }
}
