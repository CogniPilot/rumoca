use super::*;

struct LinearSensitivity {
    plan: solve::AlgebraicProjectionPlan,
    corrupt_pair: Option<(usize, usize)>,
}

impl ImplicitProjectionModel for LinearSensitivity {
    fn eval_residual(
        &self,
        y: &[f64],
        _: &[f64],
        _: f64,
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        out[0] = 17.0 * y[1] + 19.0 * y[2] - 23.0 * y[0];
        out[1] = 31.0 * y[1] + 7.0 * y[2] - 37.0 * y[0];
        Ok(())
    }

    fn eval_jacobian_v(
        &self,
        _: &[f64],
        p: &[f64],
        t: f64,
        v: &[f64],
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        self.eval_residual(v, p, t, out)?;
        if let Some((a, b)) = self.corrupt_pair
            && v[a] != 0.0
            && v[b] != 0.0
        {
            out[0] += 1e-5 * v[a];
        }
        Ok(())
    }

    fn implicit_target(&self, row: usize) -> Option<solve::ScalarSlot> {
        Some(solve::scalar_slot_y(row + 1))
    }
    fn algebraic_projection_plan(&self) -> &solve::AlgebraicProjectionPlan {
        &self.plan
    }
}

fn model() -> LinearSensitivity {
    LinearSensitivity {
        corrupt_pair: None,
        plan: solve::AlgebraicProjectionPlan {
            blocks: (vec![solve::AlgebraicProjectionBlock {
                rows: vec![0, 1],
                y_indices: vec![1, 2],
                tearing: None,
                alternate_charts: Vec::new(),
            }])
            .into(),
        },
    }
}

fn project_seed(
    model: &impl ImplicitProjectionModel,
    seed: &mut [f64],
) -> Result<(), RuntimeSolveError> {
    project_algebraic_seed_with_plan(
        model,
        model.algebraic_projection_plan(),
        &[1.0, 271.0 / 235.0, 42.0 / 235.0],
        (
            AlgebraicProjectionArgs {
                parameters: &[],
                time: 0.0,
                state_count: 1,
                tolerance: 1e-10,
            },
            &unnamed_singular_mode,
        ),
        seed,
        None,
    )
}

#[test]
fn directional_projection_accuracy_is_homogeneous_in_the_seed() {
    let model = model();
    for scale in [1.0, 1e8, 1e12, -1e12] {
        let mut seed = [scale, 0.0, 0.0];
        project_seed(&model, &mut seed).unwrap();
        assert!((seed[1] / scale - 271.0 / 235.0).abs() < 1e-14);
        assert!((seed[2] / scale - 42.0 / 235.0).abs() < 1e-14);
    }
}

#[test]
fn overflowing_direction_restores_the_incoming_unknown_seeds() {
    let model = model();
    let mut seed = [1e308, 4.0, 5.0];
    assert!(project_seed(&model, &mut seed).is_err());
    assert_eq!(seed, [1e308, 4.0, 5.0]);
}

#[test]
fn inconsistent_jvp_is_rejected_at_both_seed_scales() {
    let mut model = model();
    for pair in [(0, 1), (1, 2)] {
        model.corrupt_pair = Some(pair);
        for scale in [1.0, 1e12] {
            let mut seed = [scale, 4.0, 5.0];
            assert!(project_seed(&model, &mut seed).is_err());
            assert_eq!(seed, [scale, 4.0, 5.0]);
        }
    }
}

struct CancellingProducts(solve::AlgebraicProjectionPlan);

impl ImplicitProjectionModel for CancellingProducts {
    fn eval_residual(
        &self,
        y: &[f64],
        _: &[f64],
        _: f64,
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        out[0] = y[1] - 0.1 * y[0];
        out[1] = y[2] - (100_000_000.0 * y[1] - 99_999_999.0 * y[1]);
        Ok(())
    }

    fn eval_jacobian_v(
        &self,
        _: &[f64],
        p: &[f64],
        t: f64,
        v: &[f64],
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        self.eval_residual(v, p, t, out)
    }

    fn implicit_target(&self, row: usize) -> Option<solve::ScalarSlot> {
        Some(solve::scalar_slot_y(row + 1))
    }

    fn algebraic_projection_plan(&self) -> &solve::AlgebraicProjectionPlan {
        &self.0
    }
}

#[test]
fn sensitivity_refinement_evaluates_the_columns_at_the_requested_magnitude() {
    let model = CancellingProducts(model().plan);
    for scale in [-1.0, 1.0] {
        // The unit column subtracts to exactly one. Scaling it after the
        // subtraction loses the roundoff in the two products at 0.1.
        let mut seed = [scale, 0.1 * scale, 0.1 * scale];
        let mut residual = [0.0; 2];
        model.eval_residual(&seed, &[], 0.0, &mut residual).unwrap();
        assert!(residual[1].abs() > 1e-10);
        project_seed(&model, &mut seed).unwrap();
        assert_eq!(seed[..2], [scale, 0.1 * scale]);
        model.eval_residual(&seed, &[], 0.0, &mut residual).unwrap();
        assert_eq!(residual, [0.0, 0.0]);
    }
}
