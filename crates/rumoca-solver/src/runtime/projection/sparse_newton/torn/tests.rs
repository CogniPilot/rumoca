use super::{ReducedFactor, storage::Pattern};
use rumoca_eval_solve::linalg::DenseMatrix;

/// A compact update can include unchanged rows between edits. Its endpoints
/// must still cover both edits, even next to an empty row or a signed zero.
#[test]
fn compact_changes_cover_first_and_last_modified_slots() {
    let pattern = Pattern {
        ranges: vec![
            [1, 0, 0],
            [1, 1, 1],
            [2, 3, 3],
            [4, 3, 0],
            [4, 4, 4],
            [5, 6, 5],
        ],
        index: vec![1, 2, 3, 5, 1, 6],
    };
    assert_eq!(pattern.diagonal(0), None);
    assert_eq!(pattern.diagonal(2), Some(2));
    assert_eq!(pattern.diagonal(5), Some(1));
    let held = [0.0, 2.0, 3.0, f64::NAN, 5.0, 6.0];
    let owners = [1, 2, 2, 4, 5, 5];
    assert!(pattern.changed_rows(&held, &held).is_empty());
    for (first, &start) in owners.iter().enumerate() {
        for (last, &end) in owners.iter().enumerate().skip(first) {
            let mut next = held;
            next[first] = -held[first];
            next[last] = -held[last];
            assert_eq!(pattern.changed_rows(&held, &next), start..end + 1);
        }
    }
}

/// The pivot of a one-tear system solves bit for bit as the LU it
/// replaces, and refuses exactly the matrices the LU does.
#[test]
fn a_one_tear_pivot_solves_as_its_lu() {
    for (entry, rhs) in [
        (3.0, 1.0),
        (-0.1, 7.25),
        (1.0e-300, 2.5e-10),
        (6.02e23, -1.0e-30),
        (-7.0, -0.0),
    ] {
        let matrix = DenseMatrix::filled(1, 1, entry);
        let Some(factor @ ReducedFactor::Pivot(_)) = ReducedFactor::of(matrix.clone()) else {
            panic!("a nonzero 1x1 entry is its own pivot");
        };
        let mut pivoted = vec![rhs; 1];
        let mut factored = pivoted.clone();
        assert!(factor.solve_mut(&mut pivoted));
        assert!(matrix.lu().solve_mut(&mut factored));
        assert_eq!(pivoted[0].to_bits(), factored[0].to_bits());
    }
    let singular = DenseMatrix::filled(1, 1, 0.0);
    assert!(!singular.clone().lu().is_invertible());
    assert!(ReducedFactor::of(singular).is_none());
}
