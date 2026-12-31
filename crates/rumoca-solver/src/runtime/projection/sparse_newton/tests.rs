use rumoca_core::{SourceId, Span};
use rumoca_eval_solve::linalg::DenseMatrix;
use rumoca_ir_solve::{PatternDerivation, PatternProvenance};

use super::*;

fn pattern(dimension: usize, upper: bool) -> StructuralPattern {
    let rows = (0..dimension)
        .map(|row| {
            let neighbor = if upper {
                (row + 1) % dimension
            } else {
                (row + dimension - 1) % dimension
            };
            vec![row, neighbor]
        })
        .collect::<Vec<_>>();
    StructuralPattern::from_row_dependencies(
        dimension,
        dimension,
        &rows,
        PatternProvenance::derived(
            PatternDerivation::DependencyPropagation,
            Span::from_offsets(SourceId::from_source_name("SparseProjection.mo"), 0, 1),
        )
        .unwrap(),
    )
    .unwrap()
}

fn matrix(pattern: &StructuralPattern, diagonal: f64) -> DenseMatrix {
    let mut matrix = DenseMatrix::zeros(pattern.rows() as usize, pattern.columns() as usize);
    for (row, column) in pattern.nonzero_coordinates() {
        matrix[(row, column)] = if row == column { diagonal } else { -0.5 };
    }
    matrix
}

fn fresh_solution(
    matrix: &DenseMatrix,
    rhs: &[f64],
    row_scales: &[f64],
    variable_scales: &[f64],
    pattern: &StructuralPattern,
) -> Vec<f64> {
    try_fresh_solution(matrix, rhs, row_scales, variable_scales, pattern).unwrap()
}

fn try_fresh_solution(
    matrix: &DenseMatrix,
    rhs: &[f64],
    row_scales: &[f64],
    variable_scales: &[f64],
    pattern: &StructuralPattern,
) -> Option<Vec<f64>> {
    let mut fresh = SparseLuSystem::new(matrix.nrows(), pattern.nonzero_coordinates())?;
    fresh.fill(|_, row, column| {
        matrix[(row, column)] * valid_variable_scale(variable_scales[column])
            / valid_variable_scale(row_scales[row])
    });
    fresh.refactor_if_changed().then(|| fresh.solve(rhs))?
}

fn assert_same_bits(actual: &[f64], expected: &[f64]) {
    assert_eq!(actual.len(), expected.len());
    for (actual, expected) in actual.iter().zip(expected.iter()) {
        assert_eq!(actual.to_bits(), expected.to_bits());
    }
}

#[test]
fn retained_sparse_storage_matches_fresh_factors_with_changing_coefficients_and_rhs() {
    let pattern = pattern(24, false);
    let mut cache = SparseNewtonCache::default();
    let mut workspace_address = None;
    for iteration in 0..40 {
        let matrix = matrix(&pattern, if iteration % 4 < 2 { 4.0 } else { 0.125 });
        let rhs = (0..24)
            .map(|row| (row + iteration) as f64 - 3.25)
            .collect::<Vec<_>>();
        let row_scales = vec![if iteration % 7 == 0 { 2.0 } else { 1.0 }; 24];
        let variable_scales = vec![if iteration % 9 == 0 { 0.25 } else { 1.0 }; 24];
        let actual = cache
            .solve_scaled(
                &super::super::BlockJacobian::dense(matrix.clone()),
                &rhs,
                &row_scales,
                &variable_scales,
                &pattern,
            )
            .unwrap();
        let expected = fresh_solution(&matrix, &rhs, &row_scales, &variable_scales, &pattern);
        assert_same_bits(&actual, &expected);
        let address = cache.system.as_ref().unwrap().system.workspace_address();
        assert_eq!(*workspace_address.get_or_insert(address), address);
    }
}

#[test]
fn singular_refactor_never_reuses_successful_factors_and_recovers() {
    let pattern = pattern(24, false);
    let matrix = matrix(&pattern, 4.0);
    let mut cache = SparseNewtonCache::default();
    let rhs = vec![1.0; 24];
    let scales = vec![1.0; 24];
    let expected = fresh_solution(&matrix, &rhs, &scales, &scales, &pattern);
    assert_same_bits(
        &cache
            .solve_scaled(
                &super::super::BlockJacobian::dense(matrix.clone()),
                &rhs,
                &scales,
                &scales,
                &pattern,
            )
            .unwrap(),
        &expected,
    );
    let zero = DenseMatrix::zeros(24, 24);
    for _ in 0..2 {
        assert!(
            cache
                .solve_scaled(
                    &super::super::BlockJacobian::dense(zero.clone()),
                    &rhs,
                    &scales,
                    &scales,
                    &pattern
                )
                .is_none()
        );
    }
    let mut rejected_clone = cache.clone();
    assert!(
        rejected_clone
            .solve_scaled(
                &super::super::BlockJacobian::dense(zero.clone()),
                &rhs,
                &scales,
                &scales,
                &pattern
            )
            .is_none()
    );
    for recovered in [&mut cache, &mut rejected_clone] {
        assert_same_bits(
            &recovered
                .solve_scaled(
                    &super::super::BlockJacobian::dense(matrix.clone()),
                    &rhs,
                    &scales,
                    &scales,
                    &pattern,
                )
                .unwrap(),
            &expected,
        );
    }
}

#[test]
fn changed_pattern_and_dimension_reconstruct_the_sparse_owner() {
    let mut cache = SparseNewtonCache::default();
    for pattern in [pattern(24, false), pattern(24, true), pattern(19, true)] {
        let matrix = matrix(&pattern, 3.0);
        let dimension = matrix.nrows();
        let rhs = (0..dimension)
            .map(|row| row as f64 - 2.75)
            .collect::<Vec<_>>();
        let scales = vec![1.0; dimension];
        let actual = cache
            .solve_scaled(
                &super::super::BlockJacobian::dense(matrix.clone()),
                &rhs,
                &scales,
                &scales,
                &pattern,
            )
            .unwrap();
        let expected = fresh_solution(&matrix, &rhs, &scales, &scales, &pattern);
        assert_same_bits(&actual, &expected);
    }
}

#[test]
fn nonfinite_rhs_or_matrix_does_not_poison_later_finite_solves() {
    let pattern = pattern(24, false);
    let matrix = matrix(&pattern, 4.0);
    let rhs = vec![1.0; 24];
    let scales = vec![1.0; 24];
    let expected = fresh_solution(&matrix, &rhs, &scales, &scales, &pattern);
    let mut cache = SparseNewtonCache::default();
    for invalid in [f64::NAN, f64::INFINITY] {
        let mut bad_rhs = rhs.clone();
        bad_rhs[4] = invalid;
        assert!(
            cache
                .solve_scaled(
                    &super::super::BlockJacobian::dense(matrix.clone()),
                    &bad_rhs,
                    &scales,
                    &scales,
                    &pattern
                )
                .is_none()
        );
        assert_same_bits(
            &cache
                .solve_scaled(
                    &super::super::BlockJacobian::dense(matrix.clone()),
                    &rhs,
                    &scales,
                    &scales,
                    &pattern,
                )
                .unwrap(),
            &expected,
        );
        let mut bad_matrix = matrix.clone();
        bad_matrix[(4, 4)] = invalid;
        let actual = cache.solve_scaled(
            &super::super::BlockJacobian::dense(bad_matrix.clone()),
            &rhs,
            &scales,
            &scales,
            &pattern,
        );
        let fresh = try_fresh_solution(&bad_matrix, &rhs, &scales, &scales, &pattern);
        assert_eq!(actual.is_some(), fresh.is_some());
        if let (Some(actual), Some(fresh)) = (actual, fresh) {
            assert_same_bits(&actual, &fresh);
        }
        assert_same_bits(
            &cache
                .solve_scaled(
                    &super::super::BlockJacobian::dense(matrix.clone()),
                    &rhs,
                    &scales,
                    &scales,
                    &pattern,
                )
                .unwrap(),
            &expected,
        );
    }
}

#[test]
fn cloned_successful_cache_owns_independent_numeric_storage() {
    let pattern = pattern(24, false);
    let original = matrix(&pattern, 4.0);
    let changed = matrix(&pattern, 0.125);
    let rhs = vec![1.0; 24];
    let scales = vec![1.0; 24];
    let mut cache = SparseNewtonCache::default();
    let expected = cache
        .solve_scaled(
            &super::super::BlockJacobian::dense(original.clone()),
            &rhs,
            &scales,
            &scales,
            &pattern,
        )
        .unwrap();
    let mut cloned = cache.clone();
    assert_ne!(
        cache.system.as_ref().unwrap().system.workspace_address(),
        cloned.system.as_ref().unwrap().system.workspace_address(),
    );
    let actual = cloned
        .solve_scaled(
            &super::super::BlockJacobian::dense(changed.clone()),
            &rhs,
            &scales,
            &scales,
            &pattern,
        )
        .unwrap();
    assert_same_bits(
        &actual,
        &fresh_solution(&changed, &rhs, &scales, &scales, &pattern),
    );
    assert_same_bits(
        &cache
            .solve_scaled(
                &super::super::BlockJacobian::dense(original.clone()),
                &rhs,
                &scales,
                &scales,
                &pattern,
            )
            .unwrap(),
        &expected,
    );
}

/// Deterministic pseudo-random entries in `[-1, 1)`.
fn pseudo_random(seed: &mut u64) -> f64 {
    *seed = seed
        .wrapping_mul(6_364_136_223_846_793_005)
        .wrapping_add(1_442_695_040_888_963_407);
    ((*seed >> 11) as f64 / (1u64 << 53) as f64) * 2.0 - 1.0
}

fn dense_system(dimension: usize, seed: &mut u64) -> (DenseMatrix, Vec<f64>, Vec<f64>) {
    let jacobian = DenseMatrix::from_fn(dimension, dimension, |row, column| {
        pseudo_random(seed) + if row == column { 4.0 } else { 0.0 }
    });
    let row_scales = (0..dimension)
        .map(|_| 1.0 + pseudo_random(seed).abs())
        .collect();
    let variable_scales = (0..dimension)
        .map(|_| 0.5 + pseudo_random(seed).abs())
        .collect();
    (jacobian, row_scales, variable_scales)
}

fn dense_delta(
    jacobian: &DenseMatrix,
    residual: &[f64],
    scales: (&[f64], &[f64]),
    cache: Option<&std::cell::RefCell<SparseNewtonCache>>,
) -> Option<Vec<f64>> {
    let jacobian = super::super::BlockJacobian::dense(jacobian.clone());
    let system = crate::runtime::projection::ScaledNewtonSystem {
        revision: None,
        jacobian: &jacobian,
        residual,
        row_scales: scales.0,
        variable_scales: scales.1,
        structure: None,
        tolerance: 1.0e-10,
    };
    let mut delta = Vec::new();
    system.solve_into(cache, &mut delta)?;
    Some(delta)
}

fn assert_same_option_bits(actual: Option<Vec<f64>>, expected: Option<Vec<f64>>) {
    match (actual, expected) {
        (Some(actual), Some(expected)) => assert_same_bits(&actual, &expected),
        (None, None) => {}
        (actual, expected) => panic!("cached {actual:?} but fresh {expected:?}"),
    }
}

#[test]
fn dense_correction_reuses_the_callers_storage_across_shape_and_value_changes() {
    let cache = std::cell::RefCell::default();
    let mut delta = vec![f64::NAN; 16];
    let storage = delta.as_ptr();
    let mut seed = 0x5eed_u64;
    for n in [16, 16, 1, 3, 1, 16] {
        let (matrix, rows, variables) = dense_system(n, &mut seed);
        let jacobian = super::super::BlockJacobian::dense(matrix.clone());
        for residual in [vec![-0.0; n], vec![3.0; n]] {
            let expected = dense_delta(&matrix, &residual, (&rows, &variables), None).unwrap();
            let system = super::super::ScaledNewtonSystem {
                jacobian: &jacobian,
                residual: &residual,
                row_scales: &rows,
                variable_scales: &variables,
                structure: None,
                tolerance: 1.0e-10,
                revision: None,
            };
            system.solve_into(Some(&cache), &mut delta).unwrap();
            assert_same_bits(&delta, &expected);
            assert_eq!(delta.as_ptr(), storage);
        }
    }
}

#[test]
fn singular_fallback_uses_the_original_scaled_residual_after_a_direct_solve() {
    let cache = std::cell::RefCell::default();
    let mut result = Vec::new();
    for (diagonal, expected) in [(2.0, -3.0), (0.0, 0.0), (3.0, -2.0)] {
        let matrix = DenseMatrix::from_row_slice(2, 2, &[2.0, 0.0, 0.0, diagonal]);
        let jacobian = super::super::BlockJacobian::dense(matrix);
        let system = super::super::ScaledNewtonSystem {
            jacobian: &jacobian,
            residual: &[-8.0, 6.0],
            row_scales: &[4.0, 2.0],
            variable_scales: &[2.0, 1.0],
            structure: None,
            tolerance: 1.0e-10,
            revision: None,
        };
        system.solve_into(Some(&cache), &mut result).unwrap();
        assert_eq!(result, [4.0, expected]);
        assert!(
            super::super::ScaledNewtonSystem {
                residual: &[0.0],
                ..system
            }
            .solve_into(Some(&cache), &mut result)
            .is_none()
        );
    }
}

#[test]
fn dense_factor_reuse_is_bit_identical_across_repeated_right_hand_sides() {
    let mut seed = 0x5eed_u64;
    let (jacobian, row_scales, variable_scales) = dense_system(16, &mut seed);
    let scales = (row_scales.as_slice(), variable_scales.as_slice());
    let cache = std::cell::RefCell::default();
    // The affine solve factors once and then refines against several
    // residuals with the same matrix; every solve must equal a fresh one.
    for _ in 0..4 {
        let residual = (0..16)
            .map(|_| pseudo_random(&mut seed))
            .collect::<Vec<_>>();
        assert_same_option_bits(
            dense_delta(&jacobian, &residual, scales, Some(&cache)),
            dense_delta(&jacobian, &residual, scales, None),
        );
    }
    // A changed coefficient or scale refactors instead of reusing.
    let mut changed = jacobian.clone();
    changed[(3, 5)] += 0.25;
    let residual = vec![1.0; 16];
    assert_same_option_bits(
        dense_delta(&changed, &residual, scales, Some(&cache)),
        dense_delta(&changed, &residual, scales, None),
    );
    let mut rescaled = row_scales.clone();
    rescaled[7] *= 2.0;
    let scales = (rescaled.as_slice(), variable_scales.as_slice());
    assert_same_option_bits(
        dense_delta(&changed, &residual, scales, Some(&cache)),
        dense_delta(&changed, &residual, scales, None),
    );
}

#[test]
fn dense_factor_guards_match_fresh_rectangular_singular_and_nonfinite_systems() {
    let cache = std::cell::RefCell::default();
    let rectangular = DenseMatrix::filled(4, 3, 1.0);
    assert_same_option_bits(
        dense_delta(
            &rectangular,
            &[1.0; 4],
            (&[1.0; 4], &[1.0; 3]),
            Some(&cache),
        ),
        dense_delta(&rectangular, &[1.0; 4], (&[1.0; 4], &[1.0; 3]), None),
    );
    let zero = DenseMatrix::zeros(4, 4);
    for _ in 0..2 {
        assert_same_option_bits(
            dense_delta(
                &zero,
                &[1.0, 0.0, -1.0, 2.0],
                (&[1.0; 4], &[1.0; 4]),
                Some(&cache),
            ),
            dense_delta(&zero, &[1.0, 0.0, -1.0, 2.0], (&[1.0; 4], &[1.0; 4]), None),
        );
    }
    let mut nonfinite = DenseMatrix::identity(4);
    nonfinite[(1, 2)] = f64::NAN;
    assert_same_option_bits(
        dense_delta(&nonfinite, &[1.0; 4], (&[1.0; 4], &[1.0; 4]), Some(&cache)),
        dense_delta(&nonfinite, &[1.0; 4], (&[1.0; 4], &[1.0; 4]), None),
    );
    let identity = DenseMatrix::identity(4);
    assert_same_option_bits(
        dense_delta(&identity, &[1.0; 4], (&[1.0; 4], &[1.0; 4]), Some(&cache)),
        dense_delta(&identity, &[1.0; 4], (&[1.0; 4], &[1.0; 4]), None),
    );
}

#[test]
fn structurally_singular_factor_is_rejected_and_new_pattern_recovers() {
    let at = PatternProvenance::derived(
        PatternDerivation::DependencyPropagation,
        Span::from_offsets(SourceId::from_source_name("RejectedProjection.mo"), 0, 1),
    )
    .unwrap();
    let singular = StructuralPattern::from_row_dependencies(2, 2, &[vec![0], vec![0]], at).unwrap();
    let mut cache = SparseNewtonCache::default();
    let source = super::super::BlockJacobian::dense(DenseMatrix::from_row_slice(
        2,
        2,
        &[1.0, 0.0, 2.0, 0.0],
    ));
    let rhs = [1.0, 2.0];
    for _ in 0..2 {
        assert!(
            cache
                .solve_scaled(&source, &rhs, &[1.0; 2], &[1.0; 2], &singular)
                .is_none()
        );
        assert!(
            cache.system.is_some(),
            "symbolic construction must reach numeric factorization"
        );
    }
    let regular = pattern(2, false);
    let matrix = matrix(&regular, 4.0);
    let expected = fresh_solution(&matrix, &rhs, &[1.0; 2], &[1.0; 2], &regular);
    let actual = cache
        .solve_scaled(
            &super::super::BlockJacobian::dense(matrix),
            &rhs,
            &[1.0; 2],
            &[1.0; 2],
            &regular,
        )
        .unwrap();
    assert_same_bits(&actual, &expected);
}

#[test]
fn scalar_pivot_matches_column_lu_acceptance_and_substitution() {
    for value in [
        0.0,
        -0.0,
        f64::INFINITY,
        f64::NEG_INFINITY,
        f64::NAN,
        f64::from_bits(1),
        f64::MIN_POSITIVE,
        -2.5,
        f64::MAX,
    ] {
        let lu = DenseMatrix::filled(1, 1, value).lu();
        let pivot = ScalarPivot::new(value);
        assert_eq!(pivot.is_some(), lu.is_invertible());
        if let Some(pivot) = pivot {
            for rhs in [0.0, -0.0, 0.125, -2.5, f64::MAX] {
                let mut expected = [rhs];
                let mut actual = [rhs];
                assert!(lu.solve_mut(&mut expected));
                assert!(pivot.solve_mut(&mut actual));
                assert_eq!(actual.map(f64::to_bits), expected.map(f64::to_bits));
            }
            assert!(!pivot.solve_mut(&mut []));
            assert!(!pivot.solve_mut(&mut [1.0, 2.0]));
        }
    }
}
