use super::{DenseMatrix, Factors, SparseLuSystem};

fn stored(system: &SparseLuSystem) -> usize {
    let Factors::Sparse(factors) = &system.factors else {
        panic!("expected sparse storage");
    };
    factors.stored_entries()
}

#[test]
fn exact_cancellation_does_not_hide_a_pivot_in_the_next_panel() {
    // Entry (4,1) cancels after the first elimination. The lower edge
    // from column 0 is the only remaining path to the final pivot.
    let a = [
        [4., 2., 0., 0., 1.],
        [2., 5., 0., 0., 0.],
        [0., 0., 1., 0., 0.],
        [0., 0., 0., 1., 0.],
        [2., 1., 0., 0., 0.],
    ];
    // The upper triangle makes the symbolic graph complete, keeping
    // the original column order. The last diagonal slot is absent.
    let upper = (0..4).flat_map(|i| (i..5).map(move |j| (i, j)));
    let mut system = SparseLuSystem::new(5, upper.chain([(1, 0), (4, 0), (4, 1)])).unwrap();
    system.fill(|_, i, j| a[i][j]);
    assert!(system.refactor_if_changed());
    let solution = system.solve(&[11., 12., 3., 4., 4.]).unwrap();
    assert_eq!(solution, [1., 2., 3., 4., 3.]);
}

#[test]
fn every_ternary_three_by_three_with_a_missing_diagonal_agrees_with_its_determinant() {
    let coords = (0..3)
        .flat_map(|i| (0..3).map(move |j| (i, j)))
        .filter(|&ij| ij != (0, 0));
    let mut system = SparseLuSystem::new(3, coords).unwrap();
    let expected = [2., -1., 3.];
    for mut code in 0..3_i32.pow(8) {
        let mut matrix = [[0.; 3]; 3];
        let mut rhs = [0.; 3];
        system.fill(|_, i, j| {
            let v = f64::from(code % 3 - 1);
            code /= 3;
            matrix[i][j] = v;
            rhs[i] += v * expected[j];
            v
        });
        let [[_, b, c], [d, e, f], [g, h, i]] = matrix;
        let regular = c * (d * h - e * g) != b * (d * i - f * g);
        assert_eq!(system.refactor_if_changed(), regular, "{matrix:?}");
        let original = rhs;
        assert_eq!(system.solve_in_place(&mut rhs), regular);
        assert_eq!(rhs, if regular { expected } else { original }, "{matrix:?}");
    }
}

#[test]
fn long_chain_uses_linear_storage_and_no_recursive_traversal() {
    let n = 8192usize;
    let band = (0..n).flat_map(|i| (i.saturating_sub(1)..=(i + 1).min(n - 1)).map(move |j| (i, j)));
    let mut system = SparseLuSystem::new(n, band).unwrap();
    let mut rhs = vec![0.; n];
    system.fill(|_, row, col| {
        let value = if row == col { 4. } else { -1. };
        rhs[row] += value;
        value
    });
    assert!(system.refactor_if_changed());
    let Factors::Band(factors) = &system.factors else {
        panic!("a tridiagonal pattern fits compact band storage");
    };
    assert_eq!(factors.storage().len(), 4 * n);
    assert_eq!(
        factors.storage().iter().filter(|&&v| v != 0.).count(),
        3 * n - 2
    );
    assert!(system.solve_in_place(&mut rhs));
    assert!(rhs.iter().all(|&v| (v - 1.).abs() < 1e-14));
}

#[test]
fn band_solve_overflow_does_not_invalidate_the_factorization() {
    let mut system = SparseLuSystem::new(4, [(0, 0), (1, 0), (1, 1), (2, 2), (3, 3)]).unwrap();
    assert!(matches!(system.factors, Factors::Band(_)));
    system.fill(|_, i, _| if i == 0 { 1e-250 } else { 1. });
    assert!(system.refactor_if_changed());
    let mut overflow = [1e250, 2., 3., 4.];
    assert!(!system.solve_in_place(&mut overflow));
    assert_eq!(
        system.solve(&[1e-250, 2., 3., 4.]).unwrap(),
        [1., 1., 3., 4.]
    );
    assert_eq!(system.factorizations, 1);
}

#[test]
fn an_arrowhead_does_not_create_a_dense_trailing_matrix() {
    let n = 512;
    let pattern = (0..n).flat_map(|i| [(0, i), (i, 0), (i, i)]);
    let mut system = SparseLuSystem::new(n, pattern).unwrap();
    system.fill(|_, i, j| if i == j { n as f64 } else { -1. });
    assert!(system.refactor_if_changed());
    assert!(stored(&system) <= 5 * n);
    let mut rhs = vec![n as f64 - 1.; n];
    rhs[0] = 1.;
    assert!(system.solve_in_place(&mut rhs));
    assert!(rhs.iter().all(|&v| (v - 1.).abs() < 1e-13));
}

#[test]
fn sparse_and_dense_pivots_solve_the_same_permuted_systems() {
    for n in [7, 11, 23, 37] {
        for shift in 0..n {
            check_permutation(n, shift);
        }
    }
}

fn check_permutation(n: usize, shift: usize) {
    // Each diagonal slot is moved to another row. Extra entries create
    // nonlocal fill, cancellation and structural zeros.
    let pattern = (0..n).flat_map(|j| {
        [j, (j + 1) % n, (j * 3 + 1) % n, (j * 7 + 2) % n].map(|i| ((i + shift) % n, j))
    });
    let mut system = SparseLuSystem::new(n, pattern).unwrap();
    let mut a = DenseMatrix::zeros(n, n);
    let x = (0..n).map(|i| i as f64 - 3.25).collect::<Vec<_>>();
    let mut b = vec![0.; n];
    system.fill(|_, i, j| {
        let v = if i == (j + shift) % n {
            16.
        } else {
            ((5 * i + 2 * j) % 7) as f64 - 3.
        };
        a[(i, j)] = v;
        b[i] += v * x[j];
        v
    });
    assert!(system.refactor_if_changed());
    let sparse = system.solve(&b).unwrap();
    assert!(a.lu().solve_mut(&mut b));
    for ((value, reference), exact) in sparse.iter().zip(b).zip(x) {
        assert!((value - reference).abs() < 1e-12 && (value - exact).abs() < 1e-12);
    }
}

#[test]
fn abandoned_refills_leave_the_last_factorization_key_intact() {
    let mut system = SparseLuSystem::new(1, [(0, 0)]).unwrap();
    for value in [2.0, 0.0] {
        system.fill(|_, _, _| value);
        assert_eq!(system.refactor_if_changed(), value != 0.0);
        let count = system.factorizations;
        system.fill(|_, _, _| 3.0);
        assert!(!system.solve_in_place(&mut [4.0]));
        system.fill(|_, _, _| value);
        assert_eq!(system.refactor_if_changed(), value != 0.0);
        assert_eq!(system.factorizations, count);
    }
}

#[test]
fn changing_numeric_pivots_and_rejected_refills_cannot_reuse_stale_factors() {
    let mut system =
        SparseLuSystem::new(3, [(0, 0), (1, 0), (0, 1), (1, 1), (1, 2), (2, 2)]).unwrap();
    let fill = |m: &mut SparseLuSystem, a: f64, off: f64| {
        m.fill(|_, i, j| [[a, 1., 0.], [1., 1., off], [0., 0., 1.]][i][j]);
    };
    let workspace = system.workspace_address();
    for a in [2., 0., 1., f64::NAN, f64::INFINITY, -3.] {
        fill(&mut system, a, 0.);
        let mut rhs = [2., 1., 3.];
        assert!(!system.solve_in_place(&mut rhs));
        assert_eq!(rhs, [2., 1., 3.]);
        let regular = a.is_finite() && a != 1.;
        let before = system.factorizations;
        for _ in 0..2 {
            fill(&mut system, a, 0.);
            assert_eq!(system.refactor_if_changed(), regular);
            assert_eq!(system.factorizations, before + 1);
            assert_eq!(system.workspace_address(), workspace);
        }
        assert_eq!(system.solve_in_place(&mut rhs), regular);
        if regular {
            let x = 1. / (a - 1.);
            assert_eq!(rhs, [x, 1. - x, 3.]);
        } else {
            assert_eq!(rhs, [2., 1., 3.]);
        }
    }
    fill(&mut system, -3., -0.);
    assert!(system.refactor_if_changed());
    assert_eq!(system.factorizations, 7);
}
