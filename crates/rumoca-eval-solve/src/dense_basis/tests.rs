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
fn thin_svd_correction_matches_exact_minimum_norm_steps_and_repeats() {
    // For the last matrix A = BC, C is the first five rows and B adds
    // the two dependent rows. Evaluate -Cᵀ(CCᵀ)⁻¹(BᵀB)⁻¹Bᵀr over rationals.
    let fixtures = [
        (
            (
                DenseStageMatrix::new(2, 3, &[1., 1., 0., 2., 2., 0.]).unwrap(),
                vec![2., 4.],
            ),
            vec![-1., -1., 0.],
        ),
        (
            (
                DenseStageMatrix::new(2, 4, &[1., 100., 1., 0., 0., 0., 0., 1.]).unwrap(),
                vec![1., -3.],
            ),
            vec![-1. / 10002., -100. / 10002., -1. / 10002., 3.],
        ),
        (
            (
                DenseStageMatrix::new(2, 3, &[1., 2., 0., 0., 0., 1.]).unwrap(),
                vec![0.5, 2.],
            ),
            vec![-0.1, -0.2, -2.],
        ),
        (
            deficient_stage(),
            vec![
                -74041849. / 410239170.,
                3650003. / 68373195.,
                2353267. / 45582130.,
                25338523. / 546985560.,
                7328713. / 410239170.,
                -25800383. / 91164260.,
                44493491. / 410239170.,
                169271921. / 1640956680.,
                10214267. / 136746390.,
            ],
        ),
    ];
    for ((matrix, residual), reference) in &fixtures {
        let step = matrix.correction(residual).unwrap();
        assert_eq!(step.len(), reference.len());
        let scale = reference.iter().copied().map(f64::abs).fold(1.0, f64::max);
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
    let directions = [vec![half, half, 0.], vec![0., half, half]];
    let basis = Basis {
        supports: directions.iter().map(|x| Support::of(x)).collect(),
        directions: directions.to_vec(),
    };
    let start = vec![1., 0., 0.];
    let mut plain = start.clone();
    for _ in 0..2 {
        for direction in &directions {
            let weight = dot(direction, &plain);
            for (entry, x) in plain.iter_mut().zip(direction) {
                *entry -= weight * x;
            }
        }
    }
    let skipping = Remainder::of(start).against(&basis);
    let bits = |vector: &[f64]| vector.iter().map(|v| v.to_bits()).collect::<Vec<_>>();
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

/// Two constraints over three columns beside one of size `whole`, with `row`
/// the second of them.
fn beside(whole: f64, row: [f64; 3]) -> DenseStageMatrix {
    let [a, b, c] = row;
    DenseStageMatrix::new(2, 3, &[whole, 0., 0., a, b, c]).unwrap()
}

#[test]
fn a_low_row_counts_once_its_rounding_error_is_bounded() {
    let mut matrix = beside(1e17, [0., 1., -1.]);
    let choices = [ColumnChoice::Eligible(0); 3];
    assert!(matrix.has_low_lines());
    assert_eq!(
        matrix.independent_columns(&choices),
        Err(DenseBasisError::Rank)
    );
    assert_eq!(matrix.correction(&[0., 2.]).unwrap(), [0., 0., 0.]);

    let error = ROUNDING_UNIT;
    matrix.weigh(&[10., 0., 0., 0., error, error]).unwrap();
    assert_eq!(matrix.independent_columns(&choices).unwrap(), [1]);
    let step = matrix.correction(&[0., 2.]).unwrap();
    assert!((step[1] + 1.).abs() < 1e-13 && (step[2] - 1.).abs() < 1e-13);
}

#[test]
fn replacing_error_evidence_revokes_previously_supported_scaling() {
    let mut matrix = beside(1e17, [0., 1., -1.]);
    let choices = [ColumnChoice::Eligible(0); 3];
    matrix.weigh(&[0.; 6]).unwrap();
    assert!(matrix.independent_columns(&choices).is_ok());
    matrix.weigh(&[f64::INFINITY; 6]).unwrap();
    assert!(!matrix.is_weighed());
    assert_eq!(
        matrix.independent_columns(&choices),
        Err(DenseBasisError::Rank)
    );
}

#[test]
fn what_cancellation_leaves_is_no_constraint() {
    let choices = [ColumnChoice::Eligible(0); 3];
    // 1e-7 left of terms near 1e9, once with its bound and once with none.
    for error in [1.2e-7, f64::INFINITY] {
        let mut matrix = beside(1e9, [0., 1e-7, 0.]);
        assert!(matrix.has_low_lines());
        matrix.weigh(&[1e-7, 0., 0., 0., error, 0.]).unwrap();
        assert_eq!(
            matrix.independent_columns(&choices),
            Err(DenseBasisError::Rank),
            "error {error}"
        );
    }
}

#[test]
fn dependent_low_rows_stay_dependent_when_half_their_size_is_rounding() {
    let values = [1e9, 0., 0., 0., 1e-8, 1e-8, 0., 1e-8, 1.5e-8];
    let mut matrix = DenseStageMatrix::new(3, 3, &values).unwrap();
    let errors = [1e-7, 0., 0., 0., 5e-9, 5e-9, 0., 5e-9, 5e-9];
    matrix.weigh(&errors).unwrap();
    assert_eq!(
        matrix.independent_columns(&[ColumnChoice::Eligible(0); 3]),
        Err(DenseBasisError::Rank)
    );
}

/// `x = l`, `g = 2e-5 x` and `v + 3e13 g = p` for `x`, `g` and `v`: `v` has the
/// coefficient one in a row whose other coefficient is `3e13`.
fn beside_in_one_row() -> [f64; 9] {
    [1., 0., 0., -2e-5, 1., 0., 0., 3e13, 1.]
}

#[test]
fn a_low_column_counts_once_its_rounding_error_is_bounded() {
    let values = beside_in_one_row();
    let choices = [ColumnChoice::Dependent; 3];
    let mut matrix = DenseStageMatrix::new(3, 3, &values).unwrap();
    assert_eq!(
        matrix.independent_columns(&choices),
        Err(DenseBasisError::Rank)
    );
    // The coefficient of `x` has lost half its digits.
    let mut errors = values.map(|value| ROUNDING_UNIT * value.abs());
    errors[3] = 1e-13;
    matrix.weigh(&errors).unwrap();
    assert!(matrix.independent_columns(&choices).unwrap().is_empty());
    let eligible = [ColumnChoice::Eligible(0); 3];
    assert!(matrix.independent_columns(&eligible).unwrap().is_empty());
}

/// A pendulum beside its turning point: `x vx + y vy = 0` with `x = 1e-9` and
/// the preferred `vx`, next to a force of size `1e8`. The coefficient of `vx` is
/// proven nonzero, but it is small because of where the pendulum is.
#[test]
fn a_low_column_waits_until_no_other_completes_the_basis() {
    let mut values = [1e8, 0., 0., 0., 1e-9, 1.];
    let choices = [
        ColumnChoice::Eligible(0),
        ColumnChoice::Eligible(1),
        ColumnChoice::Eligible(2),
    ];
    let errors = values.map(|value| ROUNDING_UNIT * f64::abs(value));
    let mut matrix = DenseStageMatrix::new(2, 3, &values).unwrap();
    let today = matrix.independent_columns(&choices).unwrap();
    assert_eq!(today, [1]);
    matrix.weigh(&errors).unwrap();
    assert!(matrix.is_weighed());
    assert_eq!(matrix.independent_columns(&choices).unwrap(), today);
    // Without the other one, the low column is the constraint.
    values[5] = 0.;
    let mut matrix = DenseStageMatrix::new(2, 3, &values).unwrap();
    matrix.weigh(&errors).unwrap();
    assert_eq!(matrix.independent_columns(&choices).unwrap(), [2]);
}

#[test]
fn what_cancellation_leaves_in_a_column_is_no_coefficient() {
    for error in [2e-3, f64::INFINITY] {
        let mut values = beside_in_one_row();
        values[8] = 1e-3;
        let mut errors = values.map(|value| ROUNDING_UNIT * value.abs());
        errors[8] = error;
        let mut matrix = DenseStageMatrix::new(3, 3, &values).unwrap();
        matrix.weigh(&errors).unwrap();
        assert_eq!(
            matrix.independent_columns(&[ColumnChoice::Dependent; 3]),
            Err(DenseBasisError::Rank),
            "error {error}"
        );
    }
}

#[test]
fn a_matrix_without_low_lines_is_used_as_it_is() {
    let matrix = beside(1e7, [0., 1., 1.]);
    assert!(!matrix.has_low_lines());
    // A zero row constrains nothing at any scale.
    let zero = beside(1e17, [0.; 3]);
    assert!(!zero.has_low_lines());
    for mut matrix in [matrix, zero] {
        matrix.weigh(&[0.; 6]).unwrap();
        assert!(!matrix.is_weighed());
        assert_eq!(matrix.weigh(&[0.; 5]), Err(DenseBasisError::Shape));
    }
}

#[test]
fn of_equal_columns_the_one_declared_first_stays_independent() {
    let choices = [ColumnChoice::Eligible(0); 3];
    let independent = |values: [f64; 3]| {
        let matrix = DenseStageMatrix::new(1, 3, &values).unwrap();
        matrix.independent_columns(&choices).unwrap()
    };
    for rounding in [-1e-15, 0., 1e-15] {
        assert_eq!(independent([1. + rounding, 1., 1. - rounding]), [0, 1]);
        assert_eq!(independent([1. - rounding, 1., 1. + rounding]), [0, 1]);
    }
    assert_eq!(independent([1. + 1e-5, 1., 1.]), [1, 2], "the largest");
}

/// Taking a column moves the last candidate into its place; the declaration
/// order still decides between equal ones.
#[test]
fn a_taken_column_does_not_reorder_the_equal_ones_left() {
    let mut values = vec![0.; 2 * 5];
    values[0] = 2.;
    for column in 1..5 {
        values[5 + column] = 1.;
    }
    let matrix = DenseStageMatrix::new(2, 5, &values).unwrap();
    assert_eq!(
        matrix
            .independent_columns(&[ColumnChoice::Eligible(0); 5])
            .unwrap(),
        [1, 2, 3]
    );
}
