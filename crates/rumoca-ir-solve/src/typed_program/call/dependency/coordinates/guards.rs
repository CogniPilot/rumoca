//! Checked affine restrictions on the coordinate relation's finite box.
use super::*;
use crate::IndexIntervals;
use std::iter::once;
use std::ops::RangeInclusive;

#[derive(Clone, Debug, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub(super) struct Guard {
    pub(super) form: AffineForm,
    pub(super) lower: i64,
    pub(super) upper: i64,
}

impl Guard {
    /// Shift the guarded interval to the minimum value on this box. Guards
    /// with the same coefficients then share an origin even when their
    /// constant terms differ.
    fn interval(&self, dimensions: &[u32]) -> Option<RangeInclusive<usize>> {
        let (min, max) = checked_prefix_bounds(&self.form, dimensions)?;
        let lower = self.lower.max(min);
        let upper = self.upper.min(max);
        if lower > upper {
            return None;
        }
        Some(
            usize::try_from(lower.abs_diff(min)).ok()?
                ..=usize::try_from(upper.abs_diff(min)).ok()?,
        )
    }
}

impl Coordinates {
    /// Each assembled cell can carry a separately guarded read of the same
    /// input. The union is a whole read only if the guards cover the common
    /// affine image for every output and every free input coordinate.
    pub(in super::super) fn guards_cover_whole_access<'a>(
        output: &[u32],
        input: &[u32],
        relations: impl Iterator<Item = &'a Self>,
    ) -> bool {
        let mut guards = relations.filter_map(|relation| match &*relation.guards {
            [guard] if relation.has_whole_axes(output.len(), input) => Some(guard),
            _ => None,
        });
        let Some(first) = guards.next() else {
            return false;
        };
        let dimensions = [output, input].concat();
        let coefficients = &first.form.coeffs;
        if coefficients.len() != dimensions.len() {
            return false;
        }
        let Some((min, max)) = checked_prefix_bounds(&first.form, &dimensions) else {
            return false;
        };
        // The same scalar index domain must be provable on every target.
        let Ok(last) = u32::try_from(max.abs_diff(min)) else {
            return false;
        };
        let covered = IndexIntervals::of_intervals(
            once(first)
                .chain(guards)
                .filter(|guard| guard.form.coeffs == *coefficients)
                .filter_map(|guard| guard.interval(&dimensions)),
        );
        covered.intervals().eq(once(0..=last as usize))
    }

    /// Restrict the relation to `lower <= form <= upper`, keeping the guards
    /// canonical: one guard per affine form (bounds intersected) in a fixed
    /// order. Equal coordinate sets then have equal representations, so
    /// relations composed through different call paths deduplicate instead of
    /// multiplying.
    pub(in super::super) fn restricted(mut self, form: AffineForm, lower: i64, upper: i64) -> Self {
        let mut guards = self.guards.into_vec();
        guards.push(Guard { form, lower, upper });
        self.guards = Self::canonical_guards(
            guards,
            self.output_rank.checked_add(self.free_dimensions.len()),
        );
        self
    }

    pub(super) fn canonical_guards(mut guards: Vec<Guard>, arity: Option<usize>) -> Box<[Guard]> {
        guards.retain(|guard| {
            let constant = arity == Some(guard.form.coeffs.len())
                && guard
                    .form
                    .coeffs
                    .iter()
                    .all(|&coefficient| coefficient == 0);
            !(constant && (guard.lower..=guard.upper).contains(&guard.form.constant))
        });
        guards.sort_unstable_by(|a, b| {
            (&a.form.coeffs, a.form.constant).cmp(&(&b.form.coeffs, b.form.constant))
        });
        guards.dedup_by(|next, kept| {
            if next.form != kept.form {
                return false;
            }
            kept.lower = kept.lower.max(next.lower);
            kept.upper = kept.upper.min(next.upper);
            true
        });
        guards.into()
    }

    pub(in super::super) fn is_empty(&self) -> bool {
        self.guards.iter().any(|guard| {
            guard.lower > guard.upper
                || (guard.form.coeffs.iter().all(|&c| c == 0)
                    && !(guard.lower..=guard.upper).contains(&guard.form.constant))
        })
    }

    pub(super) fn check_guard_domain(&self, dimensions: &[u32]) -> Option<()> {
        for guard in &self.guards {
            if guard.form.coeffs.len() != dimensions.len() {
                return None;
            }
            super::checked_prefix_bounds(&guard.form, dimensions)?;
        }
        Some(())
    }

    pub(super) fn guards_match(&self, point: &[i64]) -> Option<bool> {
        for guard in &self.guards {
            if guard.form.coeffs.len() != point.len() {
                return None;
            }
            let value = guard
                .form
                .coeffs
                .iter()
                .zip(point)
                .try_fold(guard.form.constant, |sum, (c, x)| {
                    sum.checked_add(c.checked_mul(*x)?)
                })?;
            if !(guard.lower..=guard.upper).contains(&value) {
                return Some(false);
            }
        }
        Some(true)
    }
}

#[cfg(test)]
mod tests;
