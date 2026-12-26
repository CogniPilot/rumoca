//! Earlier iterations identified by an ordering between two live binders.
//!
//! Under `j < i`, a row completed at outer iteration `j` is available at
//! iteration `i`. This fact proves reads only. It cannot turn a triangular
//! branch into a rectangular region of certain writes.

use super::*;

#[derive(Clone, Copy)]
pub(super) struct StrictOrder {
    smaller: usize,
    larger: usize,
}

impl FoldScopes {
    pub(super) fn strict_order(
        &self,
        condition: &Expression,
        value: bool,
        context: FunctionValidationContext<'_>,
    ) -> Option<StrictOrder> {
        let Expression::Binary { op, lhs, rhs, .. } = selection_value(condition, context) else {
            return None;
        };
        let relation = Relation::of(op)?;
        let (less, greater) = match if value { relation } else { relation.negated() } {
            Relation::Less => (lhs, rhs),
            Relation::Greater => (rhs, lhs),
            _ => return None,
        };
        Some(StrictOrder {
            smaller: self.binder_coordinate(less)?,
            larger: self.binder_coordinate(greater)?,
        })
    }
}

impl StrictOrder {
    /// Exchange the two coordinates. The first that changes must move
    /// strictly earlier in iteration order (MLS §11.2.2).
    pub(super) fn proves_read(
        self,
        scope: &FoldScope,
        coordinate: usize,
        descending: bool,
        write: &SymbolicWrite,
        read: &[IndexAxis],
    ) -> bool {
        let (earlier, current) = if descending {
            (self.larger, self.smaller)
        } else {
            (self.smaller, self.larger)
        };
        if earlier <= current
            || current != coordinate
            || scope.origins[current].is_some()
            || scope.origins[earlier].is_some()
        {
            return false;
        }
        let Some(part) = write.region.boxes().first() else {
            return false;
        };
        let mut prior = scope.region.clone();
        prior.0.swap(current, earlier);
        prior.0.truncate(part.0.len());
        write.region.contains_box(&prior)
            && read.len() == write.axes.len()
            && read.iter().zip(&write.axes).all(|(read, write)| {
                axis_covered(read, write, current, earlier, &scope.region) == Some(true)
            })
    }
}

/// For each current point p, verify that the read offsets translated by
/// `read(p) - write(prior(p))` fit inside the write offsets. An overestimate
/// of that difference is sufficient for this containment proof.
fn axis_covered(
    read: &IndexAxis,
    write: &IndexAxis,
    current: usize,
    earlier: usize,
    region: &IndexBox,
) -> Option<bool> {
    let mut prior = write.form.clone();
    prior.coeffs.resize(region.0.len(), 0);
    prior.coeffs.swap(current, earlier);
    let difference = IndexAxis {
        form: read.form.checked_add(&prior.checked_neg()?)?,
        offsets: read.offsets.clone(),
    };
    let needed = image(&[difference], region)?.bound();
    let written = IndexUnion::of(write.offsets.iter().map(|axis| IndexBox(vec![*axis])));
    Some(written.contains_set(&needed))
}
