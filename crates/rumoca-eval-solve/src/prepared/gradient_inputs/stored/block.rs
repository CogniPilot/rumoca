//! A projection block's whole Jacobian read from storage: one fact, issued
//! here for every consumer.
//!
//! The rows' proof is [`stored_y_gradients`]. A block reads its Jacobian from
//! storage only when every row proves, every proved entry lies in the block's
//! structural pattern, and every constant is finite. The fact is then one
//! [`StoredValue`] per pattern entry, in the pattern's visit order (row by
//! row, each row's columns as `visit_row_columns` gives them). A pattern
//! entry the proof shows absent is the constant `+0.0`: the directional
//! evaluation gives zero there, up to the sign of a zero.
//!
//! A non-finite constant coefficient declines the block. Its directional
//! evaluation multiplies the constant by the zero seed of every other column,
//! which is NaN, while a stored read would give a finite zero. A non-finite
//! coordinate value read at run time has the same effect on the directional
//! evaluation; the stored read keeps the finite zeros there, and the
//! non-finite entry itself still reaches the factorization.

use std::collections::BTreeMap;
use std::collections::btree_map::Entry;

use rumoca_ir_solve::StructuralPattern;

use super::{StoredEntry, StoredSource, stored_y_gradients};
use crate::PreparedScalarProgramBlock;

/// One entry of a block Jacobian read from storage.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum StoredValue {
    /// The solver coordinate `y[index]`, negated when `negated`.
    Y { index: usize, negated: bool },
    /// The parameter slot `p[index]`, negated when `negated`.
    P { index: usize, negated: bool },
    /// A finite constant, as the IEEE 754 bits of its value with the sign
    /// applied.
    Constant(u64),
}

impl StoredValue {
    fn of(entry: &StoredEntry) -> Option<Self> {
        let negated = entry.negated;
        Some(match entry.source {
            StoredSource::Y(index) => Self::Y { index, negated },
            StoredSource::P(index) => Self::P { index, negated },
            StoredSource::Constant(bits) => {
                let value = f64::from_bits(bits);
                if !value.is_finite() {
                    return None;
                }
                Self::Constant(if negated { -value } else { value }.to_bits())
            }
        })
    }
}

impl PreparedScalarProgramBlock {
    /// The Jacobian of the block whose residual `rows` are solved for
    /// `unknowns`, read from storage in `pattern`'s visit order; `None` keeps
    /// the directional Jacobian. `pattern` is over local columns, positions
    /// in `unknowns`.
    pub fn stored_block_jacobian(
        &self,
        rows: &[usize],
        unknowns: &[usize],
        pattern: &StructuralPattern,
    ) -> Option<Vec<StoredValue>> {
        // One analysis per program: a tensor program answers many rows.
        let mut programs: BTreeMap<usize, Vec<Option<Vec<StoredEntry>>>> = BTreeMap::new();
        let mut values = Vec::new();
        for (local, &row) in rows.iter().enumerate() {
            let (program, offset) = self.row_output_position(row)?;
            let outputs = match programs.entry(program) {
                Entry::Occupied(analysed) => analysed.into_mut(),
                Entry::Vacant(slot) => slot.insert(stored_y_gradients(
                    self.block().program(program)?,
                    unknowns,
                )?),
            };
            let entries = outputs.get(offset)?.as_ref()?;
            let mut columns = Vec::new();
            pattern.visit_row_columns(local, &mut |column| columns.push(column));
            let mut placed = 0;
            for column in columns {
                let (value, proved) = pattern_value(entries, unknowns.get(column).copied()?);
                values.push(value?);
                placed += usize::from(proved);
            }
            // A proved entry outside the pattern has no place to be read into.
            if placed != entries.len() {
                return None;
            }
        }
        Some(values)
    }
}

/// The stored value at the pattern entry of unknown `y` in a row whose proved
/// entries are `entries` (sorted by column), and whether the proof names it;
/// an entry the proof shows absent is `+0.0`.
fn pattern_value(entries: &[StoredEntry], y: usize) -> (Option<StoredValue>, bool) {
    match entries.binary_search_by_key(&y, |entry| entry.column) {
        Ok(found) => (StoredValue::of(&entries[found]), true),
        Err(_) => (Some(StoredValue::Constant(0)), false),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn entry(source: StoredSource, negated: bool) -> StoredEntry {
        StoredEntry {
            column: 0,
            source,
            negated,
        }
    }

    #[test]
    fn a_value_carries_its_sign_and_a_non_finite_constant_declines() {
        let bits = |value: f64| value.to_bits();
        let cases = [
            (
                entry(StoredSource::Y(7), true),
                Some(StoredValue::Y {
                    index: 7,
                    negated: true,
                }),
            ),
            (
                entry(StoredSource::P(3), false),
                Some(StoredValue::P {
                    index: 3,
                    negated: false,
                }),
            ),
            (
                entry(StoredSource::Constant(bits(2.5)), true),
                Some(StoredValue::Constant(bits(-2.5))),
            ),
            (
                entry(StoredSource::Constant(bits(0.0)), true),
                Some(StoredValue::Constant(bits(-0.0))),
            ),
            (
                entry(StoredSource::Constant(bits(f64::INFINITY)), false),
                None,
            ),
            (entry(StoredSource::Constant(bits(f64::NAN)), true), None),
        ];
        for (entry, expected) in cases {
            assert_eq!(StoredValue::of(&entry), expected, "{entry:?}");
        }
    }
}
