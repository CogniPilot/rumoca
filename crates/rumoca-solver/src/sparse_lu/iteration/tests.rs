use super::SparseIterationLu;

fn full_pattern(n: usize) -> SparseIterationLu {
    SparseIterationLu::new(n, &vec![(0..n).collect(); n]).unwrap()
}

#[test]
fn an_augmented_dense_pattern_still_scatters_only_structural_rows() {
    let mut matrix = SparseIterationLu::new(3, &[vec![1, 2], vec![2, 0, 1], vec![1, 0]]).unwrap();
    for column in 0..3 {
        matrix.scatter_column(column, &[1., 2., 3.]);
    }
    let entries: Vec<_> = matrix.jacobian_entries().map(|(_, _, a)| a).collect();
    assert_eq!(entries, [0., 2., 3., 1., 2., 3., 1., 2., 0.]);
}

#[test]
fn a_frozen_band_pivots_and_invalidates_on_scatter() {
    let mut dense = full_pattern(8);
    let mut compact = full_pattern(8);
    for m in [&mut dense, &mut compact] {
        for j in 0usize..8 {
            let mut column = [0.; 8];
            column[j] = if j == 0 { 1. } else { -2. };
            if j > 0 {
                column[j - 1] = 1.;
            }
            if j < 7 {
                column[j + 1] = 1.;
            }
            m.scatter_column(j, &column);
        }
    }
    compact.prepare_repeated_solve();
    assert!(compact.active.as_ref().unwrap().band.is_some());
    let mut x = [0.; 8];
    let mut y = [0.; 8];
    for step in [1., 1., 0.25] {
        assert!(compact.factor(step));
        assert!(dense.factor(step));
        dense.solve_into(&[1.; 8], &mut x);
        compact.solve_into(&[1.; 8], &mut y);
        assert_eq!(x, y);
    }
    assert_eq!(compact.factorizations(), 2);
    for m in [&mut dense, &mut compact] {
        m.scatter_column(7, &[1., 0., 0., 0., 0., 0., 1., -2.]);
    }
    compact.solve_into(&[1.; 8], &mut y);
    assert!(y.iter().all(|v| v.is_nan()));
    compact.prepare_repeated_solve();
    assert!(compact.active.as_ref().unwrap().band.is_none());
    assert!(compact.factor(0.25) && dense.factor(0.25));
    dense.solve_into(&[1.; 8], &mut x);
    compact.solve_into(&[1.; 8], &mut y);
    assert_eq!(x, y);
    assert_eq!(compact.factorizations(), 3);
}

#[test]
fn a_frozen_product_cannot_hide_later_coefficients() {
    let mut matrix = full_pattern(4);
    let entries = |m: &SparseIterationLu| {
        let (rows, columns, values) = m.modelica_entries().unwrap();
        rows.iter()
            .zip(columns)
            .zip(values)
            .filter_map(|((&i, &j), &a)| (a != 0.).then_some((i - 1, j - 1, a)))
            .collect::<Vec<_>>()
    };
    matrix.scatter_column(2, &[0., -3., 0., 0.]);
    matrix.prepare_repeated_solve();
    assert_eq!(entries(&matrix), [(1, 2, -3.)]);
    assert_eq!(matrix.jacobian_entries().count(), 16);
    matrix.scatter_column(1, &[0., 0., 2., -0.]);
    assert!(matrix.modelica_entries().is_none());
    matrix.prepare_repeated_solve();
    assert_eq!(entries(&matrix), [(2, 1, 2.), (1, 2, -3.)]);
    matrix.clear();
    assert!(matrix.modelica_entries().is_none());
    matrix.prepare_repeated_solve();
    assert!(entries(&matrix).is_empty());
    matrix.scatter_column(2, &[1., 0., 0., f64::MIN_POSITIVE]);
    matrix.prepare_repeated_solve();
    assert_eq!(entries(&matrix), [(0, 2, 1.), (3, 2, f64::MIN_POSITIVE)]);
}
