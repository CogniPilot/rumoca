use super::*;

#[test]
fn singular_trial_correction_is_minimum_norm_but_cannot_certify_a_basis() {
    let matrix = DenseStageMatrix::new(2, 3, &[1., 1., 0., 2., 2., 0.]).unwrap();
    let step = matrix.correction(&[2., 4.]).unwrap();
    assert!((step[0] + 1.).abs() < 1e-13);
    assert!((step[1] + 1.).abs() < 1e-13);
    assert_eq!(step[2], 0.);
    assert_eq!(
        matrix.independent_columns(&[ColumnChoice::Eligible(0); 3]),
        Err(DenseBasisError::Rank)
    );
}

#[test]
fn required_states_and_preference_groups_precede_numerical_pivoting() {
    let matrix = DenseStageMatrix::new(2, 4, &[1., 100., 1., 0., 0., 0., 0., 1.]).unwrap();
    let choices = [
        ColumnChoice::Eligible(0),
        ColumnChoice::Independent,
        ColumnChoice::Eligible(1),
        ColumnChoice::Dependent,
    ];
    assert_eq!(matrix.independent_columns(&choices).unwrap(), [1, 2]);
    assert_eq!(
        matrix.independent_columns(&[ColumnChoice::Independent; 4]),
        Err(DenseBasisError::Rank)
    );
}

#[test]
fn dependent_columns_must_be_independent_and_all_inputs_finite() {
    let matrix = DenseStageMatrix::new(2, 3, &[1., 2., 0., 0., 0., 1.]).unwrap();
    assert_eq!(
        matrix.independent_columns(&[
            ColumnChoice::Dependent,
            ColumnChoice::Dependent,
            ColumnChoice::Eligible(0)
        ]),
        Err(DenseBasisError::Rank)
    );
    assert!(matches!(
        DenseStageMatrix::new(1, 1, &[f64::NAN]),
        Err(DenseBasisError::NonFinite)
    ));
    assert_eq!(
        matrix.correction(&[0., f64::INFINITY]),
        Err(DenseBasisError::NonFinite)
    );
    assert!(matches!(
        DenseStageMatrix::new(usize::MAX, 2, &[]),
        Err(DenseBasisError::Shape)
    ));
}

/// The nalgebra SVD pseudo-inverse step the faer thin SVD replaced, with the
/// same relative truncation.
fn nalgebra_reference(matrix: &DenseStageMatrix, residual: &[f64]) -> DVector<f64> {
    let svd = nalgebra::linalg::SVD::try_new(matrix.0.clone(), true, true, f64::EPSILON, 4096)
        .expect("reference SVD converges");
    let threshold = matrix.threshold(svd.singular_values.amax());
    svd.solve(&(-DVector::from_column_slice(residual)), threshold)
        .expect("reference solve")
}

/// A deterministic dense stage with a rank deficiency: its last two rows
/// are combinations of the others.
fn deficient_stage() -> (DenseStageMatrix, Vec<f64>) {
    let (rows, columns) = (7, 9);
    let mut values = vec![0.0; rows * columns];
    for r in 0..rows - 2 {
        for c in 0..columns {
            values[r * columns + c] = ((r * 7 + c * 3) % 11) as f64 - 5.0 + 0.25 * (r + c) as f64;
        }
    }
    for c in 0..columns {
        values[5 * columns + c] = values[c] - 2.0 * values[columns + c];
        values[6 * columns + c] = 0.5 * values[2 * columns + c] + values[4 * columns + c];
    }
    let residual = (0..rows).map(|r| (r as f64 - 3.0) * 0.7).collect();
    (
        DenseStageMatrix::new(rows, columns, &values).unwrap(),
        residual,
    )
}

#[test]
fn thin_svd_correction_matches_the_nalgebra_pseudo_inverse_and_repeats_exactly() {
    let fixtures = [
        (
            DenseStageMatrix::new(2, 3, &[1., 1., 0., 2., 2., 0.]).unwrap(),
            vec![2., 4.],
        ),
        (
            DenseStageMatrix::new(2, 4, &[1., 100., 1., 0., 0., 0., 0., 1.]).unwrap(),
            vec![1., -3.],
        ),
        (
            DenseStageMatrix::new(2, 3, &[1., 2., 0., 0., 0., 1.]).unwrap(),
            vec![0.5, 2.],
        ),
        deficient_stage(),
    ];
    for (matrix, residual) in &fixtures {
        let step = matrix.correction(residual).unwrap();
        let reference = nalgebra_reference(matrix, residual);
        // Both are the minimum-norm least-squares solution on the same
        // numerical range; they agree to roundoff scaled by the step.
        let scale = reference.amax().max(1.0);
        for (value, expected) in step.iter().zip(reference.iter()) {
            assert!(
                (value - expected).abs() <= 1e-10 * scale,
                "{step:?} vs {reference:?}"
            );
        }
        assert_eq!(
            step,
            matrix.correction(residual).unwrap(),
            "run-to-run determinism"
        );
    }
}

/// Rows {0, 1} and row 2 couple only through the second group. Picking
/// column 5 makes column 2 exactly dependent and leaves column 1 (disjoint
/// rows) untouched; the next pick, column 1, leaves both block-{0, 1} columns
/// untouched. Column 2's norm must be refreshed after the first pick and kept
/// after the second, or it would outrank column 0 and fail the basis.
#[test]
fn pivoting_refreshes_only_the_columns_a_direction_meets() {
    let matrix = DenseStageMatrix::new(
        3,
        6,
        &[
            1., 0., 2., 1., 0., 3., //
            0., 0., 2., 1., 5., 3., //
            0., 3., 0., 1., 0., 0.,
        ],
    )
    .unwrap();
    let choices = [
        ColumnChoice::Eligible(0),
        ColumnChoice::Eligible(0),
        ColumnChoice::Eligible(0),
        ColumnChoice::Eligible(1),
        ColumnChoice::Eligible(1),
        ColumnChoice::Eligible(0),
    ];
    assert_eq!(matrix.independent_columns(&choices).unwrap(), [2, 3, 4]);
}

/// A vector's support grows with each direction projected out of it. Here
/// `(1, 0, 0)` first meets `d1` on row 0, which makes row 1 nonzero, and only
/// then meets `d2`, whose support is rows {1, 2}. A support that did not grow
/// would skip `d2` though their dot product is no longer zero. The skipping
/// remainder must equal plain Gram-Schmidt bit for bit, and its support must
/// cover every nonzero entry.
#[test]
fn a_remainder_support_grows_with_each_direction_it_meets() {
    let half = std::f64::consts::FRAC_1_SQRT_2;
    let directions = [
        DVector::from_vec(vec![half, half, 0.]),
        DVector::from_vec(vec![0., half, half]),
    ];
    let basis = Basis {
        supports: directions.iter().map(Support::of).collect(),
        directions: directions.to_vec(),
    };
    let start = DVector::from_vec(vec![1., 0., 0.]);
    let mut plain = start.clone();
    for _ in 0..2 {
        for direction in &directions {
            plain.axpy(-direction.dot(&plain), direction, 1.);
        }
    }
    let skipping = Remainder::of(start).against(&basis);
    let bits = |vector: &DVector<f64>| vector.iter().map(|v| v.to_bits()).collect::<Vec<_>>();
    assert_eq!(bits(&skipping.vector), bits(&plain));
    assert!(plain[2] != 0., "d2 changed the remainder");
    for (row, value) in plain.iter().enumerate() {
        if *value != 0. {
            assert!(
                skipping.support.0[row / 64] & (1 << (row % 64)) != 0,
                "row {row} is nonzero but outside the support"
            );
        }
    }
}
