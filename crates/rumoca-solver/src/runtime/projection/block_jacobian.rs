//! Storage of one projection block's Jacobian.

use std::borrow::Cow;
use std::ops::Range;
use std::sync::Arc;

use rumoca_eval_solve::linalg::{DenseMatrix, accumulate};
use rumoca_ir_solve::CompactPatternLayout;

use crate::runtime::execution_inputs::same_range;

/// A projection block's Jacobian, stored densely when the block carries no
/// structural pattern and compactly, one value per certified entry in the
/// pattern's [`CompactPatternLayout`], when it does. A compact matrix is zero
/// outside its pattern by construction: no entry outside the pattern has
/// storage, so forming one costs the pattern, never the dense block.
#[derive(Clone, Debug)]
pub(crate) struct BlockJacobian {
    storage: Storage,
}

#[derive(Clone, Debug)]
enum Storage {
    Dense(DenseMatrix),
    Compact {
        layout: Arc<CompactPatternLayout>,
        values: Vec<f64>,
    },
}

/// The value every entry outside a compact pattern reads.
static OUTSIDE: f64 = 0.0;

/// Both the affine revision and the torn factor compare compact sources.
/// Skip identical stretches in contiguous storage before looking up any rows.
#[inline]
pub(super) fn changed_row_span(
    layout: &CompactPatternLayout,
    held: &[f64],
    next: &[f64],
) -> Range<usize> {
    debug_assert_eq!(held.len(), layout.len());
    debug_assert_eq!(next.len(), layout.len());
    // A fixed width lets the bit comparison use packed loads on either end.
    const WIDTH: usize = 16;
    let mut start = 0;
    let mut end = held.len();
    while start + WIDTH <= end
        && same_range(&held[start..start + WIDTH], &next[start..start + WIDTH])
    {
        start += WIDTH;
    }
    while start + WIDTH <= end && same_range(&held[end - WIDTH..end], &next[end - WIDTH..end]) {
        end -= WIDTH;
    }
    let mut entries = held[start..end].iter().zip(&next[start..end]).enumerate();
    let differs = |&(_, (a, b)): &(usize, (&f64, &f64))| a.to_bits() != b.to_bits();
    let Some((first, _)) = entries.find(differs) else {
        return 0..0;
    };
    let last = entries.rfind(differs).map_or(first, |(slot, _)| slot);
    layout.rows_covering_slots(start + first..start + last + 1)
}

impl BlockJacobian {
    pub(crate) fn dense(matrix: DenseMatrix) -> Self {
        Self {
            storage: Storage::Dense(matrix),
        }
    }

    pub(crate) fn zeros(rows: usize, columns: usize) -> Self {
        Self::dense(DenseMatrix::zeros(rows, columns))
    }

    /// A zero matrix stored in `layout`.
    pub(crate) fn compact(layout: &Arc<CompactPatternLayout>) -> Self {
        Self {
            storage: Storage::Compact {
                values: vec![0.0; layout.len()],
                layout: Arc::clone(layout),
            },
        }
    }

    pub(crate) fn nrows(&self) -> usize {
        match &self.storage {
            Storage::Dense(matrix) => matrix.nrows(),
            Storage::Compact { layout, .. } => layout.rows(),
        }
    }

    pub(crate) fn ncols(&self) -> usize {
        match &self.storage {
            Storage::Dense(matrix) => matrix.ncols(),
            Storage::Compact { layout, .. } => layout.columns(),
        }
    }

    pub(crate) fn shape(&self) -> (usize, usize) {
        (self.nrows(), self.ncols())
    }

    pub(crate) fn is_square(&self) -> bool {
        self.nrows() == self.ncols()
    }

    /// Whether this matrix is stored in `layout`.
    pub(crate) fn is_stored_in(&self, layout: &CompactPatternLayout) -> bool {
        matches!(&self.storage, Storage::Compact { layout: own, .. }
            if std::ptr::eq(&**own, layout) || **own == *layout)
    }

    /// A compact row is unchanged only under the same placement and with
    /// identical coefficient bits, including signed zeros.
    pub(super) fn changed_rows<'a>(
        &'a self,
        previous: &'a Self,
    ) -> Option<impl Iterator<Item = usize> + 'a> {
        let (layout, values) = self.compact_storage()?;
        if !previous.is_stored_in(layout) {
            return None;
        }
        let (_, held) = previous.compact_storage()?;
        let span = changed_row_span(layout, held, values);
        Some(span.clone().filter(move |&row| {
            if row == span.start || row + 1 == span.end {
                return true;
            }
            let slots = layout.row_slots(row);
            values[slots.clone()]
                .iter()
                .zip(&held[slots])
                .any(|(a, b)| a.to_bits() != b.to_bits())
        }))
    }

    /// Zero every stored entry, keeping the storage.
    pub(crate) fn clear(&mut self) {
        match &mut self.storage {
            Storage::Dense(matrix) => matrix.as_mut_slice().fill(0.0),
            Storage::Compact { values, .. } => values.fill(0.0),
        }
    }

    /// The stored values: column-major for dense storage, in layout order for
    /// compact storage.
    pub(super) fn stored_values(&self) -> &[f64] {
        match &self.storage {
            Storage::Dense(matrix) => matrix.as_slice(),
            Storage::Compact { values, .. } => values,
        }
    }

    /// Mutable view in the same order as [`Self::stored_values`].
    pub(crate) fn storage_mut(&mut self) -> &mut [f64] {
        match &mut self.storage {
            Storage::Dense(matrix) => matrix.as_mut_slice(),
            Storage::Compact { values, .. } => values,
        }
    }

    /// The dense form, borrowed when the storage is dense. Only a dense
    /// kernel (a small block's LU, a rank-deficient fallback) asks for it.
    pub(crate) fn as_dense(&self) -> Cow<'_, DenseMatrix> {
        match &self.storage {
            Storage::Dense(matrix) => Cow::Borrowed(matrix),
            Storage::Compact { layout, values } => Cow::Owned(compact_to_dense(layout, values)),
        }
    }

    /// Only the slot addresses are invariant. A coefficient can vanish or
    /// become nonzero at any new operating point.
    pub(super) fn column_is_zero(
        &self,
        column: usize,
        structure: Option<&rumoca_ir_solve::ColoredJacobianStructure>,
    ) -> bool {
        let values = match &self.storage {
            Storage::Dense(matrix) => return matrix.column(column).iter().all(|&v| v == 0.0),
            Storage::Compact { values, .. } => values,
        };
        if let Some(structure) = structure
            && self.is_stored_in(structure.compact_layout())
            && let Some(slots) = structure.column_slots()
        {
            return slots[column].iter().all(|&slot| values[slot] == 0.0);
        }
        (0..self.nrows()).all(|row| self[(row, column)] == 0.0)
    }

    /// Visit every stored entry of `row` that can be nonzero, as `(column,
    /// value)`: the compact entries of compact storage, else the columns of
    /// `structure` (every column without one). An entry not visited is zero.
    pub(crate) fn visit_row(
        &self,
        row: usize,
        structure: Option<&rumoca_ir_solve::StructuralPattern>,
        visit: &mut dyn FnMut(usize, f64),
    ) {
        match &self.storage {
            Storage::Compact { layout, values } => {
                let (slots, columns) = layout.row(row);
                for (&column, &value) in columns.iter().zip(&values[slots]) {
                    visit(column, value);
                }
            }
            Storage::Dense(matrix) => match structure {
                Some(pattern) => {
                    pattern
                        .visit_row_columns(row, &mut |column| visit(column, matrix[(row, column)]));
                }
                None => (0..matrix.ncols()).for_each(|column| visit(column, matrix[(row, column)])),
            },
        }
    }

    /// Replace the structural entries with their reverse gradient and report
    /// whether any stored bits changed, including the sign of zero.
    pub(super) fn set_gradient_row(
        &mut self,
        row: usize,
        structure: &rumoca_ir_solve::StructuralPattern,
        y_indices: &[usize],
        gradient: &[f64],
    ) -> bool {
        let mut changed = false;
        let mut replace = |column: usize, entry: &mut f64| {
            let value = gradient[y_indices[column]];
            changed |= entry.to_bits() != value.to_bits();
            *entry = value;
        };
        match &mut self.storage {
            Storage::Compact { layout, values } => {
                let (slots, columns) = layout.row(row);
                for (entry, &column) in values[slots].iter_mut().zip(columns) {
                    replace(column, entry);
                }
            }
            Storage::Dense(matrix) => {
                structure.visit_row_columns(row, &mut |column| {
                    replace(column, &mut matrix[(row, column)])
                });
            }
        }
        changed
    }

    /// The compact layout and its values, when stored compactly.
    pub(crate) fn compact_storage(&self) -> Option<(&Arc<CompactPatternLayout>, &[f64])> {
        match &self.storage {
            Storage::Dense(_) => None,
            Storage::Compact { layout, values } => Some((layout, values)),
        }
    }

    /// `self * vector`.
    pub(crate) fn mul_vector(&self, vector: &[f64]) -> Vec<f64> {
        match &self.storage {
            Storage::Dense(matrix) => matrix.mul_vector(vector),
            Storage::Compact { layout, values } => (0..layout.rows())
                .map(|row| {
                    let (slots, columns) = layout.row(row);
                    columns
                        .iter()
                        .zip(&values[slots])
                        .fold(-0.0, |sum, (&column, &value)| {
                            accumulate(sum, value, vector[column])
                        })
                })
                .collect::<Vec<_>>(),
        }
    }
}

fn compact_to_dense(layout: &CompactPatternLayout, values: &[f64]) -> DenseMatrix {
    let mut dense = DenseMatrix::zeros(layout.rows(), layout.columns());
    for row in 0..layout.rows() {
        let (slots, columns) = layout.row(row);
        for (&column, &value) in columns.iter().zip(&values[slots]) {
            dense[(row, column)] = value;
        }
    }
    dense
}

impl std::ops::Index<(usize, usize)> for BlockJacobian {
    type Output = f64;

    fn index(&self, (row, column): (usize, usize)) -> &f64 {
        match &self.storage {
            Storage::Dense(matrix) => &matrix[(row, column)],
            Storage::Compact { layout, values } => layout
                .slot(row, column)
                .map_or(&OUTSIDE, |slot| &values[slot]),
        }
    }
}

impl std::ops::IndexMut<(usize, usize)> for BlockJacobian {
    /// A compact matrix has storage only inside its pattern, and every
    /// structured writer writes only pattern entries.
    fn index_mut(&mut self, (row, column): (usize, usize)) -> &mut f64 {
        match &mut self.storage {
            Storage::Dense(matrix) => &mut matrix[(row, column)],
            Storage::Compact { layout, values } => {
                let slot = layout
                    .slot(row, column)
                    .expect("a structured Jacobian writer writes only pattern entries");
                &mut values[slot]
            }
        }
    }
}

#[cfg(test)]
mod tests;
