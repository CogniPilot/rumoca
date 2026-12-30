use super::*;

#[test]
fn sparse_row_scaling_preserves_finite_maxima_and_zero_or_nonfinite_fallbacks() {
    let provenance = solve::PatternProvenance::derived(
        solve::PatternDerivation::DependencyPropagation,
        rumoca_core::Span::from_offsets(
            rumoca_core::SourceId::from_source_name("row_scales.mo"),
            0,
            1,
        ),
    )
    .unwrap();
    let pattern = solve::StructuralPattern::from_row_dependencies(
        4,
        4,
        &[vec![0, 2], vec![1], vec![1], vec![3]],
        provenance,
    )
    .unwrap();
    let mut matrix = DenseMatrix::zeros(4, 4);
    matrix[(0, 0)] = 2e-9;
    matrix[(0, 2)] = -3.0;
    matrix[(1, 1)] = f64::INFINITY;
    matrix[(2, 1)] = f64::NAN;
    let variables = [1e12, 7.0, 11.0, 0.0];
    let fallback = [4.0, 5.0, 6.0, 7.0];
    for structure in [None, Some(&pattern)] {
        let result = jacobian_row_scales(
            &BlockJacobian::dense(matrix.clone()),
            &variables,
            &fallback,
            structure,
        );
        assert!((result[0] - 2000.0).abs() < 1e-12);
        assert_eq!(&result[1..], &[5.0, 6.0, 7.0]);
    }
}

struct NominalScaledProjectionModel {
    plan: solve::AlgebraicProjectionPlan,
    coefficient: f64,
    rhs: f64,
    variable_scale: f64,
}

impl ImplicitProjectionModel for NominalScaledProjectionModel {
    fn eval_residual(
        &self,
        y: &[f64],
        _p: &[f64],
        _t: f64,
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        out[0] = self.coefficient * y[0] - self.rhs;
        Ok(())
    }

    fn eval_jacobian_v(
        &self,
        _y: &[f64],
        _p: &[f64],
        _t: f64,
        v: &[f64],
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        out[0] = self.coefficient * v[0];
        Ok(())
    }

    fn implicit_target(&self, row_idx: usize) -> Option<solve::ScalarSlot> {
        Some(solve::scalar_slot_y(row_idx))
    }

    fn algebraic_projection_plan(&self) -> &solve::AlgebraicProjectionPlan {
        &self.plan
    }

    fn variable_scale_for_y_index(&self, _y_index: usize) -> f64 {
        self.variable_scale
    }
}

#[test]
fn nominal_scaled_projection_corrects_small_physical_residual() {
    let model = NominalScaledProjectionModel {
        plan: solve::AlgebraicProjectionPlan {
            blocks: (vec![solve::AlgebraicProjectionBlock {
                rows: vec![0],
                y_indices: vec![0],
                tearing: None,
                alternate_charts: Vec::new(),
            }])
            .into(),
        },
        coefficient: 1.0,
        rhs: 0.0,
        variable_scale: 1.0e-9,
    };
    let mut y = vec![5.0e-13];

    project_algebraics(&model, &mut y, &[], 0.0, 0, 1.0e-6)
        .expect("nominal-scaled tolerance should require the small residual correction");

    assert!(
        y[0].abs() <= 1.0e-15,
        "scaled residual was not corrected: {y:?}"
    );
}

#[test]
fn projection_row_scale_includes_jacobian_coefficient() {
    let model = NominalScaledProjectionModel {
        plan: solve::AlgebraicProjectionPlan {
            blocks: (vec![solve::AlgebraicProjectionBlock {
                rows: vec![0],
                y_indices: vec![0],
                tearing: None,
                alternate_charts: Vec::new(),
            }])
            .into(),
        },
        coefficient: 1.0e-12,
        rhs: 1.0e-3,
        variable_scale: 1.0e12,
    };
    let mut y = vec![0.0];

    project_algebraics(&model, &mut y, &[], 0.0, 0, 1.0e-6)
        .expect("Jacobian-scaled residual should not accept the unprojected initial value");

    assert!(
        (y[0] - 1.0e9).abs() <= 1.0e-6,
        "unexpected projection: {y:?}"
    );
}

#[test]
fn projection_scale_expands_to_the_current_coordinate_magnitude() {
    let block = solve::AlgebraicProjectionBlock {
        rows: vec![0],
        y_indices: vec![0],
        tearing: None,
        alternate_charts: Vec::new(),
    };
    let model = NominalScaledProjectionModel {
        plan: solve::AlgebraicProjectionPlan {
            blocks: (vec![block.clone()]).into(),
        },
        coefficient: 1.0e-5,
        rhs: 50.0,
        variable_scale: 1.0,
    };
    let jacobian = DenseMatrix::filled(1, 1, 1.0e-5);

    let mut scales = scaling::BlockScales::default();
    let (row_scales, variable_scales) = scales.evaluate(
        &model,
        &[5.0e6],
        (&block, None),
        &BlockJacobian::dense(jacobian),
        None,
    );

    assert_eq!(variable_scales, vec![5.0e6]);
    assert!((row_scales[0] - 50.0).abs() <= 1.0e-12);
}

#[test]
fn a_reused_scale_buffer_follows_each_blocks_targets_and_derivations() {
    let model = NominalScaledProjectionModel {
        plan: solve::AlgebraicProjectionPlan::default(),
        coefficient: 1.0,
        rhs: 0.0,
        variable_scale: 1.0,
    };
    let mut block = solve::AlgebraicProjectionBlock {
        rows: vec![1, 0],
        y_indices: vec![0, 1],
        tearing: None,
        alternate_charts: Vec::new(),
    };
    let mut scales = scaling::BlockScales::default();
    let mut jacobian = BlockJacobian::zeros(2, 2);
    jacobian[(0, 0)] = 2.0;
    let y = &[3.0, 13.0];
    let (rows, vars) = scales.evaluate(&model, y, (&block, None), &jacobian, None);
    assert_eq!(rows, [6.0, 3.0]);
    assert_eq!(vars, [3.0, 13.0]);
    jacobian.clear();
    jacobian[(1, 1)] = 2.0;
    let (rows, _) = scales.evaluate(&model, y, (&block, None), &jacobian, None);
    assert_eq!(rows, [13.0, 26.0]);
    block.rows = vec![0];
    block.y_indices = vec![1];
    let (rows, vars) = scales.evaluate(
        &model,
        &[5.0, 7.0],
        (&block, None),
        &BlockJacobian::zeros(1, 1),
        None,
    );
    assert_eq!(rows, [5.0]);
    assert_eq!(vars, [7.0]);
}

#[test]
fn scaled_newton_system_normalizes_mixed_magnitude_columns() {
    let jacobian = DenseMatrix::from_row_slice(2, 2, &[1.0e-12, 0.0, 0.0, 1.0e12]);
    let jacobian = BlockJacobian::dense(jacobian);
    let delta = scaled_newton_delta(ScaledNewtonSystem {
        revision: None,
        jacobian: &jacobian,
        residual: &[-1.0, -1.0],
        row_scales: &[1.0, 1.0],
        variable_scales: &[1.0e12, 1.0e-12],
        structure: None,
        tolerance: 1.0e-12,
    })
    .expect("scaled diagonal system should solve");

    assert!((delta[0] - 1.0e12).abs() <= 1.0e-4);
    assert!((delta[1] - 1.0e-12).abs() <= f64::EPSILON);
}

#[test]
fn sparse_newton_system_matches_dense_solution() {
    let dimension = 32;
    let jacobian = DenseMatrix::from_fn(dimension, dimension, |row, column| {
        if row == column {
            4.0
        } else if row.abs_diff(column) == 1 {
            -1.0
        } else {
            0.0
        }
    });
    let rhs = vec![1.0; dimension];
    let dependencies = (0..dimension)
        .map(|row| {
            (0..dimension)
                .filter(|column| row.abs_diff(*column) <= 1)
                .collect::<Vec<_>>()
        })
        .collect::<Vec<_>>();
    let provenance = solve::PatternProvenance::derived(
        solve::PatternDerivation::DependencyPropagation,
        rumoca_core::Span::from_offsets(
            rumoca_core::SourceId::from_source_name("SparseNewton.mo"),
            0,
            1,
        ),
    )
    .expect("fixture provenance");
    let structure = solve::StructuralPattern::from_row_dependencies(
        dimension,
        dimension,
        &dependencies,
        provenance,
    )
    .expect("fixture structure");
    let sparse = scaling::sparse_newton_delta(&jacobian, &rhs, &structure)
        .expect("sparse system should solve");
    let dense = jacobian
        .lu()
        .solve(&rhs)
        .expect("dense system should solve");

    assert!(
        sparse
            .iter()
            .zip(dense)
            .all(|(s, d)| (s - d).abs() <= 1.0e-12)
    );
}

/// `eps = 100*Modelica.Constants.eps` feeding a guarded division, the shape
/// `Modelica.Magnetic.FluxTubes.Basic.ElectroMagneticConverter` uses for
/// `L_stat = noEvent(if abs(i) > eps then abs(Psi/i) else abs(Psi/eps))`.
///
/// Row 0 assigns the tiny constant; its residual at the `0.0` seed is already
/// far below any usable tolerance, so a "must strictly improve the residual"
/// rule rejects the assignment and leaves the divisor at zero. Row 1 then
/// evaluates `0/0`.
struct TinyConstantDivisorInitialModel {
    divisor: f64,
    plan: solve::AlgebraicProjectionPlan,
}

impl TinyConstantDivisorInitialModel {
    fn residual_row(&self, row_idx: usize, y: &[f64]) -> Option<f64> {
        match row_idx {
            0 => Some(y[0] - self.divisor),
            1 => Some(y[1] - 0.0 / y[0]),
            _ => None,
        }
    }
}

impl ImplicitProjectionModel for TinyConstantDivisorInitialModel {
    fn eval_residual(
        &self,
        y: &[f64],
        _p: &[f64],
        _t: f64,
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        for (row, slot) in out.iter_mut().enumerate() {
            *slot = self.residual_row(row, y).unwrap_or(0.0);
        }
        Ok(())
    }

    fn eval_jacobian_v(
        &self,
        _y: &[f64],
        _p: &[f64],
        _t: f64,
        v: &[f64],
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        out.copy_from_slice(v);
        Ok(())
    }

    fn implicit_target(&self, row_idx: usize) -> Option<solve::ScalarSlot> {
        Some(solve::scalar_slot_y(row_idx))
    }

    fn algebraic_projection_plan(&self) -> &solve::AlgebraicProjectionPlan {
        &self.plan
    }
}

impl AlgebraicProjectionModel for TinyConstantDivisorInitialModel {
    fn eval_initial_residual(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        _rows: Option<&[usize]>,
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        self.eval_residual(y, p, t, out)
    }

    fn eval_initial_jacobian_v(
        &self,
        y: &[f64],
        p: &[f64],
        t: f64,
        v: &[f64],
        _rows: Option<&[usize]>,
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        self.eval_jacobian_v(y, p, t, v, out)
    }

    fn initial_residual_len(&self) -> usize {
        2
    }

    fn initial_target(&self, row_idx: usize) -> Option<solve::ScalarSlot> {
        Some(solve::scalar_slot_y(row_idx))
    }

    fn eval_initial_target_value(
        &self,
        row_idx: usize,
        _target_y_index: usize,
        y: &[f64],
        _p: &[f64],
        _t: f64,
    ) -> Result<Option<f64>, RuntimeSolveError> {
        Ok(match row_idx {
            0 => Some(self.divisor),
            1 => Some(0.0 / y[0]),
            _ => None,
        })
    }

    fn eval_initial_residual_row(
        &self,
        row_idx: usize,
        y: &[f64],
        _p: &[f64],
        _t: f64,
    ) -> Result<Option<f64>, RuntimeSolveError> {
        Ok(self.residual_row(row_idx, y))
    }
}

#[test]
fn initial_singleton_assignment_writes_sub_tolerance_constant_divisor() {
    let model = TinyConstantDivisorInitialModel {
        divisor: 2.220_446_049_250_313e-14,
        plan: solve::AlgebraicProjectionPlan {
            blocks: (vec![
                solve::AlgebraicProjectionBlock {
                    rows: vec![0],
                    y_indices: vec![0],
                    tearing: None,
                    alternate_charts: Vec::new(),
                },
                solve::AlgebraicProjectionBlock {
                    rows: vec![1],
                    y_indices: vec![1],
                    tearing: None,
                    alternate_charts: Vec::new(),
                },
            ])
            .into(),
        },
    };
    let mut y = vec![0.0, 0.0];

    project_initial_y_plan(&model, &mut y, &[], 0.0, &model.plan, 1.0e-6)
        .expect("a sub-tolerance constant assignment must still be written");

    assert!(
        (y[0] - model.divisor).abs() <= f64::EPSILON * model.divisor,
        "divisor left at its seed: {y:?}"
    );
    assert!(
        y[1].is_finite(),
        "guarded quotient stayed non-finite: {y:?}"
    );
}
