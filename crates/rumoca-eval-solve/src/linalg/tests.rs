use super::*;

#[test]
fn line_scales_bound_the_ratio_on_both_sides_of_each_power_of_two() {
    let line_scale = |own, whole, row| arrays::array_line_scale(own, whole, row);
    let is_low = |size, whole| arrays::array_low_line(size, whole);
    for exponent in 1..=1023 {
        let power = 2.0_f64.powi(-exponent);
        let inverse = 2.0_f64.powi(exponent);
        assert_eq!(line_scale(power, 1.0, true), inverse);
        assert_eq!(line_scale(power, 1.0, false), power);
        assert_eq!(line_scale(power.next_down(), 1.0, true), inverse);
        assert_eq!(line_scale(power.next_down(), 1.0, false), power);
        assert_eq!(line_scale(power.next_up(), 1.0, true), inverse / 2.);
        assert_eq!(line_scale(power.next_up(), 1.0, false), power * 2.);
    }
    let low = f64::EPSILON.sqrt();
    assert!(is_low(low, 1.0));
    assert!(!is_low(low.next_up(), 1.0));
    assert!(!is_low(0.0, 1.0));
}

#[test]
fn column_major_storage_and_row_input_have_the_same_coordinates() {
    let a = DenseMatrix::from_row_slice(2, 3, &[1., 2., 3., 4., 5., 6.]);
    assert_eq!(a.as_slice(), &[1., 4., 2., 5., 3., 6.]);
    assert_eq!(a.column(1), &[2., 5.]);
    assert_eq!(a.row(1).collect::<Vec<_>>(), [4., 5., 6.]);
    assert_eq!(a.ordered_row_dot(1, &[0., 1., 0.]), Some(5.));
    assert_eq!(a.ordered_row_dot(2, &[0., 1., 0.]), None);
    assert_eq!(a.ordered_row_dot(usize::MAX, &[0., 1., 0.]), None);
    assert_eq!(a.ordered_row_dot(1, &[0., 1.]), None);
    assert_eq!(a.ordered_row_dot(1, &[0.; 4]), None);
}

#[test]
fn outer_product_checks_both_axes_before_updating_column_major_storage() {
    let mut matrix = DenseMatrix::from_row_slice(2, 3, &[2., 1., 0., 0., 0., 1.]);
    let original = matrix.clone();
    assert_eq!(matrix.add_outer_product(&[1.], &[2., 0., 3.]), None);
    assert_eq!(matrix.add_outer_product(&[1., -1.], &[2., 0.]), None);
    assert_eq!(matrix, original);
    matrix.add_outer_product(&[1., -1.], &[2., 0., 3.]).unwrap();
    assert_eq!(matrix.as_slice(), &[4., -2., 1., 0., 3., -2.]);
    assert_eq!(
        DenseMatrix::zeros(0, 2).add_outer_product(&[], &[1., 2.]),
        Some(())
    );
}

#[test]
fn ordered_row_dot_preserves_the_empty_sum_and_the_sign_of_zero() {
    let empty = DenseMatrix::zeros(2, 0);
    assert_eq!(
        empty.ordered_row_dot(1, &[]).unwrap().to_bits(),
        (-0.0f64).to_bits()
    );
    assert_eq!(empty.ordered_row_dot(2, &[]), None);
    let negative = DenseMatrix::filled(2, 3, -0.0);
    assert_eq!(
        negative.ordered_row_dot(0, &[1.; 3]).unwrap().to_bits(),
        (-0.0f64).to_bits()
    );
}

fn check_row_visits(matrix: &DenseMatrix, direction: &[f64], stop: usize) {
    let mut visits = 0;
    let accepted = matrix.row_products_satisfy(direction, |row, value| {
        assert_eq!(row, visits);
        let single = matrix.ordered_row_dot(row, direction).unwrap();
        assert_eq!(value.to_bits(), single.to_bits());
        visits += 1;
        row != stop
    });
    assert_eq!(accepted, stop == matrix.nrows());
    assert_eq!(visits, matrix.nrows().min(stop + 1));
}

#[test]
fn row_blocks_preserve_scalar_products_and_stop_at_the_first_rejected_row() {
    for rows in 0..=25 {
        for direction in [&[][..], &[1.0, 1.0, 1.0][..]] {
            let matrix = DenseMatrix::from_fn(rows, direction.len(), |row, col| match row % 3 {
                0 => -0.0,
                1 => [1.0e16, 1.0, -1.0e16][col],
                _ => row as f64,
            });
            for stop in 0..=rows {
                check_row_visits(&matrix, direction, stop);
            }
            assert!(!matrix.row_products_satisfy(&[1.0], |_, _| panic!("mismatched vector")));
        }
    }
}

#[test]
fn row_windows_stay_inside_one_column() {
    let values = [1.0; 18];
    for first in [i64::MIN, -1, 0, 3, 10, i64::MAX] {
        assert!(products::array_ordered_row_block((9, 2), &values, &[1.0; 2], first).is_none());
    }
    assert!(products::array_ordered_row_block((9, 2), &values, &[1.0; 2], 2).is_some());
}

#[test]
fn column_procedures_refuse_inconsistent_shapes_before_writing() {
    let mut data = [3.0; 6];
    let mut diagonal = [1.0; 3];
    assert!(arrays::array_qr_pivots((3, 2), &mut data, &mut diagonal).is_none());
    assert!(arrays::array_qr_pivots((usize::MAX, 2), &mut data, &mut diagonal).is_none());
    assert!(arrays::array_dot_from(3, &diagonal, &data, 1).is_none());
    assert!(products::array_multiply((3, 2), &data, &[2.0], &mut diagonal).is_none());
    assert_eq!(data, [3.0; 6]);
    assert_eq!(diagonal, [1.0; 3]);
}

#[test]
fn generated_column_views_check_each_axis_and_preserve_empty_iterations() {
    let data = [1., 2., 3., 4., 5., 6.];
    for col in [i64::MIN, -1, 0, 4, i64::MAX] {
        assert_eq!(
            arrays::array_direction((2, 3), &data, col, &mut [0.; 2]),
            None
        );
    }
    let mut last = [0.; 2];
    arrays::array_direction((2, 3), &data, 3, &mut last).unwrap();
    assert_eq!(last, [5., 6.]);
    assert_eq!(
        products::array_multiply((0, 2), &[], &[1., 2.], &mut []),
        Some(())
    );
    products::array_multiply((2, 0), &[], &[], &mut last).unwrap();
    assert_eq!(last, [0.; 2]);
}

#[test]
fn generated_column_lu_refuses_bad_lengths_and_out_of_bounds_pivots() {
    assert_eq!(
        lu::kernels::array_factor(usize::MAX, &mut [], &mut []),
        None
    );
    assert_eq!(
        lu::kernels::array_factor(2, &mut [0.; 3], &mut [0; 2]),
        None
    );
    for invalid in [i64::MIN, -1, 0, 2, i64::MAX] {
        assert_eq!(
            lu::kernels::array_solve(1, &[1.], &[invalid], &mut [1.]),
            None
        );
    }
    let mut empty = DenseMatrix::zeros(0, 0).lu();
    assert!(empty.solve_mut(&mut []));
    assert!(!empty.refactor(&[1.]));
    assert!(!empty.solve_mut(&mut []));
    assert!(empty.refactor(&[]));
}

#[test]
fn pivoted_lu_replaces_a_rejected_factor_without_reusing_it() {
    let matrix = DenseMatrix::from_row_slice(3, 3, &[0., 2., 0., 0., 0., 3., 1., 4., 2.]);
    let mut factor = matrix.clone().lu();
    assert_eq!(factor.solve(&[4., 9., 15.]).unwrap(), [1., 2., 3.]);
    for bad in [[0.; 9], [f64::NAN; 9], [f64::INFINITY; 9]] {
        assert!(!factor.refactor(&bad));
        let mut rhs = [4., 9., 15.];
        assert!(!factor.solve_mut(&mut rhs));
        assert_eq!(rhs, [4., 9., 15.]);
        assert!(factor.refactor(matrix.as_slice()));
        assert_eq!(factor.solve(&[4., 9., 15.]).unwrap(), [1., 2., 3.]);
    }
    assert!(!factor.solve_mut(&mut [1.0, 2.0]));
}

#[test]
fn dependent_rows_with_a_null_column_after_rotations_converge() {
    // The first equation is repeated at twice the scale. A late rotation
    // used to alternate the sign of a single subnormal entry forever.
    let a = DenseMatrix::from_row_slice(3, 3, &[0., -2., -2., -2., -2., -2., 0., -4., -4.]);
    let solved = a.least_squares(&[1., 2., 2.], 1e-14).unwrap();
    for (&entry, expected) in solved.iter().zip([-0.5, -0.25, -0.25]) {
        assert!((entry - expected).abs() < 1e-13);
    }
}

#[test]
fn wide_projection_checks_the_residual_shape_and_uses_the_issued_cutoff() {
    let a = DenseMatrix::from_row_slice(2, 3, &[0., 0.125, 0., 2., 0., 0.]);
    let full = ThinSvd::new(a.clone()).unwrap();
    for limit in [0.125, 0.125_f64.next_down()] {
        let projected = ThinSvd::solve_once(&a, &mut [1., 4.], |singular| {
            assert_eq!(singular, full.singular_values());
            Some(limit)
        });
        assert_eq!(projected, full.solve(&[1., 4.], limit));
    }
    assert!(ThinSvd::solve_once(&a, &mut [1.], |_| Some(0.)).is_none());
    assert!(ThinSvd::solve_once(&a, &mut [f64::INFINITY, 1.], |_| Some(0.)).is_none());
    assert!(ThinSvd::solve_once(&a, &mut [1., 4.], |_| None).is_none());
}

#[test]
fn thin_svd_keeps_the_callers_strict_singular_threshold() {
    let matrix = DenseMatrix::from_row_slice(2, 2, &[0., 0.125, 2., 0.]);
    let svd = ThinSvd::new(matrix).unwrap();
    assert_eq!(svd.solve(&[1., 4.], 0.125).unwrap(), [2., 0.]);
    assert_eq!(
        svd.solve(&[1., 4.], 0.125_f64.next_down()).unwrap(),
        [2., 8.]
    );
    assert!(svd.solve(&[1.], 0.).is_none());
    assert!(svd.solve(&[1., 4.], f64::NAN).is_none());
}

#[test]
fn singular_diagnostics_recover_both_null_directions() {
    let a = DenseMatrix::from_row_slice(2, 3, &[1., 2., 3., 1., 2., 3.]);
    let svd = ThinSvd::new(a.clone()).unwrap();
    let (left, right) = svd.weakest_directions().unwrap();
    for column in 0..3 {
        assert!(
            arrays::array_dot_from(left.len(), &left, a.column(column), 1)
                .unwrap()
                .abs()
                < 1e-12
        );
    }
    for row in 0..2 {
        assert!(
            a.row(row)
                .zip(&right)
                .map(|(x, y)| x * y)
                .sum::<f64>()
                .abs()
                < 1e-12
        );
    }
    for vector in [left, right] {
        assert!((arrays::array_norm_from(vector.len(), &vector, 1).unwrap() - 1.).abs() < 1e-12);
    }
}

#[test]
fn tall_and_wide_solutions_survive_uniform_scaling() {
    for scale in [1.0e-240, 1., 1.0e240] {
        let coefficients = [3., 4., 0., -4., 3., 0.].map(|x| x * scale);
        let a = DenseMatrix::from_row_slice(2, 3, &coefficients);
        let at = DenseMatrix::from_column_major(3, 2, coefficients.to_vec());
        let wide = a.least_squares(&[5. * scale, 10. * scale], 0.).unwrap();
        let tall = at
            .least_squares(&[-5. * scale, 10. * scale, 9. * scale], 0.)
            .unwrap();
        for (actual, expected) in wide.iter().chain(&tall).zip([-1., 2., 0., 1., 2.]) {
            assert!((actual - expected).abs() < 1e-12);
        }
    }
}
