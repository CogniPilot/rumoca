use crate::linear::DenseLu;
use rumoca_solver::sparse_lu::SparseIterationLu;

/// A banded pattern with two columns lacking their diagonal.
fn pattern() -> Vec<Vec<usize>> {
    vec![vec![0, 1], vec![0, 2], vec![1, 2, 3], vec![2]]
}

fn jacobian_column(column: usize) -> Vec<f64> {
    let mut out = vec![0.0; 4];
    for &row in &pattern()[column] {
        let diagonal = if row == column { 3.0 } else { 0.0 };
        out[row] = 1.0 + f64::from(u8::try_from(row * 4 + column).unwrap()) * 0.37 - diagonal;
    }
    out
}

#[test]
fn matches_the_dense_factorization_on_a_structural_pattern() {
    let width = 4;
    let step = 0.25;
    let mut sparse = SparseIterationLu::new(width, &pattern()).expect("structure is accepted");
    assert_eq!(sparse.stored_entries(), 10);
    sparse.clear();
    let mut dense = vec![0.0; width * width];
    for column in 0..width {
        let derivative = jacobian_column(column);
        sparse.scatter_column(column, &derivative);
        for &row in &pattern()[column] {
            dense[row * width + column] = -step * derivative[row];
        }
    }
    for diagonal in 0..width {
        dense[diagonal * width + diagonal] += 1.0;
    }
    assert!(sparse.factor(step));
    let mut lu = DenseLu::default();
    assert!(lu.factor(&dense, width));
    let rhs = [1.0, -2.0, 0.5, 3.0];
    let (mut got, mut want) = ([0.0; 4], [0.0; 4]);
    sparse.solve_into(&rhs, &mut got);
    lu.solve_into(&rhs, &mut want);
    for (got, want) in got.iter().zip(want) {
        assert!(
            (got - want).abs() <= 1.0e-13 * want.abs().max(1.0),
            "{got} vs {want}"
        );
    }
}

#[test]
fn an_unfactored_solve_is_not_finite() {
    let mut sparse = SparseIterationLu::new(2, &[vec![0], vec![1]]).expect("structure");
    let mut out = [0.0; 2];
    sparse.solve_into(&[1.0, 1.0], &mut out);
    assert!(out.iter().all(|value| value.is_nan()));
}

#[test]
fn a_singular_iteration_matrix_is_not_solved() {
    // J = I / h makes I - h J the zero matrix. faer reports a singular
    // factorization as an error, or a zero pivot surfaces as a non-finite
    // solve, which the step rejects as a non-finite state.
    let mut sparse = SparseIterationLu::new(2, &[vec![0], vec![1]]).expect("structure");
    sparse.clear();
    sparse.scatter_column(0, &[4.0, 0.0]);
    sparse.scatter_column(1, &[0.0, 4.0]);
    let factored = sparse.factor(0.25);
    let mut out = [0.0; 2];
    sparse.solve_into(&[1.0, 1.0], &mut out);
    assert!(!factored || out.iter().any(|value| !value.is_finite()));
}
