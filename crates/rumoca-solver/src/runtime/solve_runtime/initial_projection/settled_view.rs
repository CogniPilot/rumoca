//! Share a certified algebraic view across residual and tangent evaluations
//! within one initial projection. Each invocation fixes its runtime, history,
//! tolerances and iteration budget.

use super::*;

/// A selection keeps the simultaneous plan's order and original block identities.
pub(super) struct SelectedBlocks {
    positions: Vec<usize>,
    plan: solve::AlgebraicProjectionPlan,
    indices: Vec<usize>,
}

impl SelectedBlocks {
    pub(super) fn plan(&self) -> (&solve::AlgebraicProjectionPlan, &[usize]) {
        (&self.plan, &self.indices)
    }
}

pub(super) struct Coordinates {
    pub(super) y: Vec<f64>,
    pub(super) p: Vec<f64>,
}

struct Settlement {
    inputs: PointBits,
    selection: Rc<SelectedBlocks>,
    value: Rc<Coordinates>,
}

#[derive(Default)]
pub(super) struct SettledView {
    selection: RefCell<Option<Rc<SelectedBlocks>>>,
    settlement: RefCell<Option<Settlement>>,
}

impl InitialProjectionModel<'_> {
    /// Coordinate-only rows have an empty cone. Leave the last nonempty
    /// selection available for the next pass through the coupled block.
    pub(super) fn selected_blocks(&self, positions: Vec<usize>) -> Rc<SelectedBlocks> {
        if let Some(previous) = self.view.selection.borrow().as_ref()
            && previous.positions == positions
        {
            return previous.clone();
        }
        let (plan, indices) = self.runtime.refresh_block_subset(&positions);
        let selected = Rc::new(SelectedBlocks {
            positions,
            plan,
            indices,
        });
        if !selected.positions.is_empty() {
            *self.view.selection.borrow_mut() = Some(selected.clone());
        }
        selected
    }

    /// A successful pass may set the binding watch's "changed" bit. A repeat
    /// at identical inputs in this projection observes the same watch, whose
    /// bit stays set until the entire projection returns. Structured quotient
    /// updates are outside the scalar repeatability proof.
    pub(super) fn settled_view(
        &self,
        point: RowEvalPoint<'_>,
        selection: Option<&Rc<SelectedBlocks>>,
    ) -> Result<Rc<Coordinates>, RuntimeSolveError> {
        let Some(selected) = selection.filter(|s| {
            !s.positions.is_empty()
                && self.initial_scales_repeatable()
                && self.runtime.scalar.structured_discrete_rows.is_empty()
        }) else {
            return self
                .settle_at(point, selection.map(Rc::as_ref))
                .map(Rc::new);
        };
        if let Some(previous) = self.view.settlement.borrow().as_ref()
            && Rc::ptr_eq(&previous.selection, selected)
            && previous.inputs.matches(point)
        {
            return Ok(previous.value.clone());
        }
        let mut inputs = self
            .view
            .settlement
            .take()
            .map(|s| s.inputs)
            .unwrap_or_default();
        let value = Rc::new(self.settle_at(point, Some(selected))?);
        inputs.record(point);
        *self.view.settlement.borrow_mut() = Some(Settlement {
            inputs,
            selection: selected.clone(),
            value: value.clone(),
        });
        Ok(value)
    }
}
