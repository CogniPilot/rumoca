use super::{ReducedFactor, storage::Pattern};
use rumoca_eval_solve::linalg::DenseMatrix;

#[test]
fn pivot_slots_are_relative_to_their_rows() {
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
