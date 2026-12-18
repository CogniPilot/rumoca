//! An affine block whose every Jacobian entry is a stored value: the
//! `(kind, index)` pairs `rmc_jacobian` reads in pattern order in place of
//! the block's directional evaluations.
//!
//! The proof is `rumoca_eval_solve::stored_y_gradients` over the block's row
//! programs. Every row must prove, and every proved entry must lie in the
//! block's pattern. A pattern entry the proof shows absent reads `+0.0`, as
//! the directional evaluation gives up to the sign of a zero. A source this
//! table cannot name (a constant other than `1`, `-1` or `+0`) keeps the
//! directional Jacobian.

use std::collections::BTreeMap;
use std::collections::btree_map::Entry;

use rumoca_eval_solve::{
    PreparedScalarProgramBlock, StoredEntry, StoredSource, stored_y_gradients,
};

/// How `rmc_jacobian` reads one stored entry: `y[index]`, `p[index]`, the
/// unit or a structural zero, an odd kind negated.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum StoredKind {
    Y = 0,
    NegY = 1,
    P = 2,
    NegP = 3,
    One = 4,
    NegOne = 5,
    Zero = 6,
}

impl StoredKind {
    fn pair(self, index: usize) -> [usize; 2] {
        [self as usize, index]
    }
}

/// The pair one proved entry is read through, `None` for a constant the table
/// cannot name.
fn pair(entry: &StoredEntry) -> Option<[usize; 2]> {
    let signed = |positive: StoredKind, negative: StoredKind| {
        if entry.negated { negative } else { positive }
    };
    Some(match entry.source {
        StoredSource::Y(index) => signed(StoredKind::Y, StoredKind::NegY).pair(index),
        StoredSource::P(index) => signed(StoredKind::P, StoredKind::NegP).pair(index),
        StoredSource::Constant(bits) => {
            let value = f64::from_bits(bits);
            let value = if entry.negated { -value } else { value };
            let kind = [
                (1.0_f64, StoredKind::One),
                (-1.0, StoredKind::NegOne),
                (0.0, StoredKind::Zero),
            ]
            .into_iter()
            .find(|(named, _)| named.to_bits() == value.to_bits())?
            .1;
            kind.pair(0)
        }
    })
}

/// Two entries per pattern entry when every row of the block proves; `None`
/// keeps the directional Jacobian. `positions` are the block rows' (program,
/// output offset) in block order, and `row_ptr`/`col_idx` the block's
/// compressed-row pattern over local columns of `unknowns`.
pub(super) fn stored_entries(
    implicit: &PreparedScalarProgramBlock,
    unknowns: &[usize],
    positions: &[(usize, usize)],
    (row_ptr, col_idx): (&[usize], &[usize]),
) -> Option<Vec<usize>> {
    // One analysis per program: a tensor program answers many rows.
    let mut programs: BTreeMap<usize, Vec<Option<Vec<StoredEntry>>>> = BTreeMap::new();
    let mut pairs = Vec::with_capacity(col_idx.len().checked_mul(2)?);
    for (row, &(program, offset)) in positions.iter().enumerate() {
        let outputs = match programs.entry(program) {
            Entry::Occupied(analysed) => analysed.into_mut(),
            Entry::Vacant(slot) => slot.insert(stored_y_gradients(
                implicit.block().program(program)?,
                unknowns,
            )?),
        };
        let entries = outputs.get(offset)?.as_ref()?;
        let pattern = col_idx.get(*row_ptr.get(row)?..*row_ptr.get(row + 1)?)?;
        let mut placed = 0;
        for &column in pattern {
            let y = *unknowns.get(column)?;
            match entries.binary_search_by_key(&y, |entry| entry.column) {
                Ok(found) => {
                    pairs.extend(pair(&entries[found])?);
                    placed += 1;
                }
                Err(_) => pairs.extend(StoredKind::Zero.pair(0)),
            }
        }
        // A proved entry outside the pattern has no place to be read into.
        if placed != entries.len() {
            return None;
        }
    }
    Some(pairs)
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
    fn each_source_reads_through_its_kind() {
        let one = 1.0_f64.to_bits();
        let cases = [
            (entry(StoredSource::Y(7), false), Some([0, 7])),
            (entry(StoredSource::Y(7), true), Some([1, 7])),
            (entry(StoredSource::P(3), false), Some([2, 3])),
            (entry(StoredSource::P(3), true), Some([3, 3])),
            (entry(StoredSource::Constant(one), false), Some([4, 0])),
            (entry(StoredSource::Constant(one), true), Some([5, 0])),
            (
                entry(StoredSource::Constant((-1.0_f64).to_bits()), true),
                Some([4, 0]),
            ),
            (
                entry(StoredSource::Constant(0.0_f64.to_bits()), false),
                Some([6, 0]),
            ),
            // A negated zero is `-0.0`, which the table does not name.
            (entry(StoredSource::Constant(0.0_f64.to_bits()), true), None),
            (
                entry(StoredSource::Constant(2.0_f64.to_bits()), false),
                None,
            ),
        ];
        for (entry, expected) in cases {
            assert_eq!(pair(&entry), expected, "{entry:?}");
        }
    }
}
