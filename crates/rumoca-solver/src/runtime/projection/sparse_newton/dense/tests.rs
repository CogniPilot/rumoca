use super::DenseNewtonFactor;
use crate::runtime::projection::BlockJacobian;
use rumoca_ir_solve::CompactPatternLayout;
use std::sync::Arc;

fn packed(columns: [usize; 2], values: [f64; 2]) -> BlockJacobian {
    let layout =
        CompactPatternLayout::packed_square(Box::new([0, 1, 2]), Box::new(columns)).unwrap();
    let mut source = BlockJacobian::compact(&Arc::new(layout));
    source.storage_mut().copy_from_slice(&values);
    source
}

#[test]
fn compact_keys_keep_only_stored_values_and_distinguish_their_placements() {
    let mut cache = DenseNewtonFactor::default();
    let scales = (&[1.0; 2][..], &[1.0; 2][..]);
    for (columns, expected) in [([0, 1], [2.0, 3.0]), ([1, 0], [3.0, 2.0])] {
        let source = packed(columns, [2.0, 4.0]);
        let mut result = [4.0, 12.0];
        assert!(cache.solve(&source, &mut result, scales));
        assert_eq!(result, expected);
        // Two extents, two stored entries and both scale vectors.
        assert_eq!(cache.key.len(), 8);
    }
}

#[test]
fn a_factor_can_change_storage_and_size_between_blocks() {
    let mut cache = DenseNewtonFactor::default();
    let mut dense = BlockJacobian::zeros(2, 2);
    dense.storage_mut().copy_from_slice(&[2.0, 1.0, 1.0, 3.0]);
    let mut scalar = BlockJacobian::zeros(1, 1);
    scalar.storage_mut()[0] = 4.0;
    let compact = packed([0, 1], [2.0, 3.0]);
    for source in [&dense, &compact, &dense, &scalar, &compact] {
        let rhs = &[4.0, 12.0][..source.nrows()];
        let scale = &[1.0, 1.0][..source.nrows()];
        let solve = |factor: &mut DenseNewtonFactor| {
            let mut result = rhs.to_vec();
            factor
                .solve(source, &mut result, (scale, scale))
                .then_some(result)
        };
        let fresh = solve(&mut DenseNewtonFactor::default()).unwrap();
        assert_eq!(solve(&mut cache).unwrap(), fresh);
    }
}

#[test]
fn changed_systems_and_failed_refactors_match_fresh_solves() {
    let mut cache = DenseNewtonFactor::default();
    for (values, rows, vars) in [
        ([2.0, 3.0], [1.0, 1.0], [1.0, 1.0]),
        ([2.0, 3.0], [4.0, 1.0], [1.0, 1.0]),
        ([2.0, 3.0], [4.0, 1.0], [1.0, 2.0]),
        ([0.0, 3.0], [4.0, 1.0], [1.0, 2.0]),
        ([5.0, 3.0], [4.0, 1.0], [1.0, 2.0]),
    ] {
        let source = packed([0, 1], values);
        let solve = |factor: &mut DenseNewtonFactor| {
            let mut result = [4.0, 12.0];
            factor
                .solve(&source, &mut result, (&rows, &vars))
                .then_some(result)
        };
        let fresh = solve(&mut DenseNewtonFactor::default());
        assert_eq!(solve(&mut cache), fresh);
        if values[0] == 0.0 {
            assert!(fresh.is_none());
        }
    }
}
