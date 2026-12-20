//! Share the scalar-independent part of an unresolved indexed fold update.

use super::super::{
    Activation, HashMap, Projection, ProjectionError,
    domain_context::Context,
    fold_graph::{FoldNode, FoldRecipe},
};
use super::SingleIndexWrite;
use rumoca_ir_dae as dae;
use std::sync::Arc;

type WriteOwner<'dae> = (dae::FunctionFoldId<'dae>, u32, dae::ExprId<'dae>);

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
struct Invocation<'dae> {
    owner: WriteOwner<'dae>,
    replacement: usize,
    activation: Activation,
    parent: Arc<Context>,
}

#[derive(Default, Debug)]
pub(in crate::projection) struct DynamicIndexedWrites<'dae> {
    writes: HashMap<WriteOwner<'dae>, Option<SingleIndexWrite<'dae>>>,
    fragments: HashMap<Invocation<'dae>, FoldRecipe<'dae>>,
}

impl<'dae> Projection<'_, 'dae> {
    /// Whether a function-body `address` has an exact value at the first
    /// point of `domain`, under the active summary's integer profile.
    fn exact_at_first_point(
        &mut self,
        domain: dae::DomainId<'dae>,
        address: dae::ExprId<'dae>,
    ) -> bool {
        let view = self.view;
        if view.expression(address).unwrap().function_scope().is_none() {
            return false;
        }
        let Some(first) = view
            .domain(domain)
            .unwrap()
            .structured()
            .index_tuples()
            .ok()
            .and_then(|points| points.into_iter().next())
        else {
            return false;
        };
        let reads = self.binder_reads.len();
        self.domain_contexts.push(domain, first);
        let exact = self.constant_update_integer(address, 0).is_ok();
        self.domain_contexts.pop();
        self.binder_reads.truncate(reads);
        exact
    }

    pub(in crate::projection) fn project_dynamic_indexed_write(
        &mut self,
        node: &FoldNode<'dae>,
    ) -> Result<bool, ProjectionError> {
        #[cfg(test)]
        if self.cache.uncached_fold_reference || self.cache.uncached_indexed_write_folds {
            return Ok(false);
        }
        let view = self.view;
        let owner = (node.fold, node.carried, node.update);
        let function = node.fold.function();
        let capture = self.fold_summary_capture(function).unwrap();
        let checked = capture
            .dynamic_writes
            .writes
            .entry(owner)
            .or_insert_with(|| {
                let write = SingleIndexWrite::of(view, node)?;
                let address = view.expression(write.address)?;
                (address.variability() != dae::ExpressionVariability::Constant).then_some(write)
            });
        let Some(write) = *checked else {
            return Ok(false);
        };
        let domain = view.function_fold(node.fold).unwrap().domain();
        let points = view.domain(domain).unwrap().structured().scalar_count();
        if matches!(points, Ok(0)) {
            return Ok(true);
        }
        // Inside a function body an address can be exact although it is not
        // `Constant`; the ordinary walk then selects its cells exactly.
        if self.exact_at_first_point(domain, write.address) {
            return Ok(false);
        }
        // An unresolved write reads the incoming cell first. Destinations
        // that differ only on the indexed axis share their remaining reads.
        self.enqueue_fold(node.fold, node.carried, None, node.scalar)?;
        let replacement = write.replacement(node.scalar);
        let key = Invocation {
            owner,
            replacement,
            activation: self.activation,
            parent: Arc::clone(&node.parent),
        };
        let capture = self.fold_summary_capture(function).unwrap();
        if let Some(recipe) = capture.dynamic_writes.fragments.get(&key) {
            // The original walk recorded these reads in this summary.
            capture.folds.replay_fragment(recipe);
            #[cfg(test)]
            {
                self.cache.dynamic_write_replays += 1;
            }
            return Ok(true);
        }
        let previous = capture.folds.begin_fragment();
        self.project_fold_points(domain, |projection| {
            projection.expression(write.value, replacement)?;
            projection.expression(write.address, 0)
        })?;
        let capture = self.fold_summary_capture(function).unwrap();
        let recipe = capture.folds.finish_fragment(previous);
        capture.dynamic_writes.fragments.insert(key, recipe);
        Ok(true)
    }
}
