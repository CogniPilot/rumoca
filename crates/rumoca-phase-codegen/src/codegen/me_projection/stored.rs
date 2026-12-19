//! An affine block whose Jacobian eval-solve reads from storage
//! ([`PreparedScalarProgramBlock::stored_block_jacobian`]): the
//! `(kind, index)` pairs `rmc_jacobian` reads in pattern order in place of
//! the block's directional evaluations. Admission is that fact alone; this
//! module only names each value's read.

use rumoca_eval_solve::{PreparedScalarProgramBlock, stored::StoredValue};
use rumoca_ir_solve::StructuralPattern;

use super::table::ProgramTable;

/// How `rmc_jacobian` reads one stored entry: `y[index]`, `p[index]` (an odd
/// kind negated), or entry `index` of the stored constant table.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum StoredKind {
    Y = 0,
    NegY = 1,
    P = 2,
    NegP = 3,
    Constant = 4,
}

/// The pair one stored value is read through; a constant is entered in
/// `table`'s constant table.
fn pair(value: StoredValue, table: &mut ProgramTable) -> [usize; 2] {
    let signed = |negated: bool, positive: StoredKind, negative: StoredKind| {
        if negated { negative } else { positive }
    };
    let (kind, index) = match value {
        StoredValue::Y { index, negated } => {
            (signed(negated, StoredKind::Y, StoredKind::NegY), index)
        }
        StoredValue::P { index, negated } => {
            (signed(negated, StoredKind::P, StoredKind::NegP), index)
        }
        StoredValue::Constant(bits) => (StoredKind::Constant, table.stored_constant(bits)),
    };
    [kind as usize, index]
}

/// Two entries per pattern entry of the block solving `rows` for `unknowns`
/// when eval-solve reads its Jacobian from storage; `None` keeps the
/// directional Jacobian.
pub(super) fn stored_entries(
    implicit: &PreparedScalarProgramBlock,
    (rows, unknowns): (&[usize], &[usize]),
    pattern: &StructuralPattern,
    table: &mut ProgramTable,
) -> Option<Vec<usize>> {
    let values = implicit.stored_block_jacobian(rows, unknowns, pattern)?;
    Some(
        values
            .into_iter()
            .flat_map(|value| pair(value, table))
            .collect(),
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn each_value_reads_through_its_kind() {
        let mut table = ProgramTable::default();
        let two = 2.0_f64.to_bits();
        let minus_one = (-1.0_f64).to_bits();
        let cases = [
            (
                StoredValue::Y {
                    index: 7,
                    negated: false,
                },
                [0, 7],
            ),
            (
                StoredValue::Y {
                    index: 7,
                    negated: true,
                },
                [1, 7],
            ),
            (
                StoredValue::P {
                    index: 3,
                    negated: false,
                },
                [2, 3],
            ),
            (
                StoredValue::P {
                    index: 3,
                    negated: true,
                },
                [3, 3],
            ),
            (StoredValue::Constant(two), [4, 0]),
            (StoredValue::Constant(minus_one), [4, 1]),
            // One table entry per distinct constant.
            (StoredValue::Constant(two), [4, 0]),
        ];
        for (value, expected) in cases {
            assert_eq!(pair(value, &mut table), expected, "{value:?}");
        }
    }
}
