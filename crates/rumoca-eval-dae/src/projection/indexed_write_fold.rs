//! Exact projection of a single owned-binder array write, not RNG evaluation.
use super::*;
use crate::projection::fold_graph::FoldNode;

mod dynamic;
mod selected;
pub(super) use dynamic::DynamicIndexedWrites;
pub(super) use selected::SelectedWrites;

/// Positive certificate for one checked, unconditional, scalar indexed write.
/// Other update families retain the authoritative ordinary point traversal.
struct IndexedWrite<'dae> {
    domain: dae::DomainId<'dae>,
    value: dae::ExprId<'dae>,
    scalar: usize,
    point: Option<Vec<i64>>,
    ordinal: Option<usize>,
    points: usize,
}

impl<'dae> Projection<'_, 'dae> {
    pub(super) fn project_indexed_write_fold(
        &mut self,
        node: &FoldNode<'dae>,
    ) -> Result<bool, ProjectionError> {
        // The reference path remains independently executable for differential
        // controls. Initial-value projection is owned by project_fold_node.
        #[cfg(test)]
        if self.cache.uncached_fold_reference || self.cache.uncached_indexed_write_folds {
            return Ok(false);
        }
        let Some(checked) = indexed_write(self.view, node) else {
            return Ok(false);
        };
        #[cfg(test)]
        {
            self.cache.indexed_write_folds += 1;
        }
        // Preserve first-occurrence graph edge order. A passthrough precedes
        // the selected write iff the selected point is not ordinal zero.
        if checked.points > 0 && checked.ordinal != Some(0) {
            self.enqueue_fold(node.fold, node.carried, None, node.scalar)?;
        }
        if let Some(point) = checked.point {
            self.domain_contexts.push(checked.domain, point);
            let projected = self.expression(checked.value, checked.scalar);
            self.domain_contexts.pop();
            projected?;
        }
        if checked.ordinal == Some(0) && checked.points > 1 {
            self.enqueue_fold(node.fold, node.carried, None, node.scalar)?;
        }
        Ok(true)
    }
}

fn indexed_write<'dae>(
    view: dae::DaeView<'dae>,
    node: &FoldNode<'dae>,
) -> Option<IndexedWrite<'dae>> {
    prove_write_domain(view, node, SingleIndexWrite::of(view, node)?)
}

#[derive(Clone, Copy, Debug)]
struct SingleIndexWrite<'dae> {
    value: dae::ExprId<'dae>,
    address: dae::ExprId<'dae>,
    axis_extent: u32,
    inner_width: usize,
}

impl<'dae> SingleIndexWrite<'dae> {
    fn of(view: dae::DaeView<'dae>, node: &FoldNode<'dae>) -> Option<Self> {
        let (base, value, subscripts) = owned_array_write(view, node)?;
        let mut selected = None;
        let dimensions = view.expression(base)?.value_type().dimensions();
        for axis in 0..dimensions.len() {
            match subscripts.get(axis) {
                Some(dae::SubscriptView::Index { expression, .. }) if selected.is_none() => {
                    selected = Some((axis, expression));
                }
                Some(dae::SubscriptView::Whole { .. }) | None => {}
                _ => return None,
            }
        }
        let (axis, address) = selected?;
        let axis_extent = dimensions[axis];
        let inner_width = dimensions[axis + 1..]
            .iter()
            .map(|&extent| extent as usize)
            .product();
        (axis_extent > 0 && inner_width > 0).then_some(Self {
            value,
            address,
            axis_extent,
            inner_width,
        })
    }

    fn coordinate(self, scalar: usize) -> i64 {
        (scalar / self.inner_width % self.axis_extent as usize) as i64 + 1
    }

    // Whole axes retain their coordinates and the indexed axis is removed.
    fn replacement(self, scalar: usize) -> usize {
        let outer = scalar / self.inner_width / self.axis_extent as usize;
        outer * self.inner_width + scalar % self.inner_width
    }
}

fn owned_array_write<'dae>(
    view: dae::DaeView<'dae>,
    node: &FoldNode<'dae>,
) -> Option<(
    dae::ExprId<'dae>,
    dae::ExprId<'dae>,
    dae::SubscriptsView<'dae>,
)> {
    if node.field.is_some() {
        return None;
    }
    let update = transparent(view, node.update);
    let dae::ExpressionOperation::ArrayUpdate {
        base,
        value,
        subscripts,
    } = view.expression(update)?.operation()
    else {
        return None;
    };
    let carry = view.expression(transparent(view, base))?;
    if !matches!(carry.operation(), dae::ExpressionOperation::FunctionFoldParameter { fold, carried, .. }
        if fold == node.fold && carried == node.carried)
    {
        return None;
    }
    if carry.value_type().is_record() || view.expression(value)?.value_type().is_record() {
        return None;
    }
    Some((base, value, subscripts))
}

fn prove_write_domain<'dae>(
    view: dae::DaeView<'dae>,
    node: &FoldNode<'dae>,
    write: SingleIndexWrite<'dae>,
) -> Option<IndexedWrite<'dae>> {
    let address = view.expression(write.address)?;
    // Match the ordinary array-update owner's exact-address eligibility. A
    // nonconstant selector instead walks all replacement scalars and must not
    // silently become an exact-selection shortcut.
    if address.variability() != dae::ExpressionVariability::Constant {
        return None;
    }
    let dae::ExpressionOperation::Coordinate(dae::CoordinateView::Binder(binder)) =
        address.operation()
    else {
        return None;
    };
    let fold = view.function_fold(node.fold)?;
    if binder.domain() != fold.domain() || binder.ordinal() != 0 {
        return None;
    }
    let domain = view.domain(fold.domain())?.structured();
    let [axis] = domain.binders.as_slice() else {
        return None;
    };
    let points = domain.scalar_count().ok()?;
    // Positive whole-domain address proof, including source direction/stride.
    // Empty domains never execute an address; nonempty source endpoints must
    // both be in-range. Conservative for strides whose terminal endpoint is
    // outside extent even when their last reached coordinate would be valid.
    if points > 0
        && (axis.lower < 1
            || axis.upper < 1
            || axis.lower > i64::from(write.axis_extent)
            || axis.upper > i64::from(write.axis_extent))
    {
        return None;
    }
    let point = vec![write.coordinate(node.scalar)];
    let ordinal = domain.ordinal_of(&point).ok()?;
    Some(IndexedWrite {
        domain: fold.domain(),
        value: write.value,
        scalar: write.replacement(node.scalar),
        point: ordinal.map(|_| point),
        ordinal,
        points,
    })
}

pub(super) fn transparent<'dae>(
    view: dae::DaeView<'dae>,
    mut value: dae::ExprId<'dae>,
) -> dae::ExprId<'dae> {
    while let dae::ExpressionOperation::FunctionValue { definition, .. } = view
        .expression(value)
        .expect("construction-owned expression resolves")
        .operation()
    {
        value = definition.rhs();
    }
    value
}
