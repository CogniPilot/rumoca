//! A nearly parallel pair of residuals, with a well-defined isolated root.

use super::super::*;

struct Coupled {
    plan: solve::AlgebraicProjectionPlan,
    sweeps: std::cell::Cell<usize>,
}

// Subtracting the two rows gives x = 1. Substitution gives y = -9/8.
const EPS: f64 = 1.0 / 65536.0;

impl ImplicitProjectionModel for Coupled {
    fn eval_residual(
        &self,
        y: &[f64],
        _: &[f64],
        _: f64,
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        out[0] = y[0] + y[1] + y[0] * y[0] / 8.0;
        out[1] = out[0] + EPS * (y[0] - 1.0);
        Ok(())
    }

    fn eval_implicit_residual_row(
        &self,
        row: usize,
        y: &[f64],
        p: &[f64],
        t: f64,
    ) -> Result<Option<f64>, RuntimeSolveError> {
        let mut residual = [0.0; 2];
        self.eval_residual(y, p, t, &mut residual)?;
        Ok(residual.get(row).copied())
    }

    fn eval_jacobian_v(
        &self,
        y: &[f64],
        _: &[f64],
        _: f64,
        seed: &[f64],
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        out[0] = (1.0 + y[0] / 4.0) * seed[0] + seed[1];
        out[1] = out[0] + EPS * seed[0];
        Ok(())
    }

    fn torn_block_sweep(
        &self,
        tearing: &solve::BlockTearing,
        y: &mut [f64],
        p: &[f64],
        t: f64,
        out: &mut Vec<f64>,
    ) -> Result<bool, RuntimeSolveError> {
        self.sweeps.set(self.sweeps.get() + 1);
        tearing::per_row_torn_block_sweep(self, tearing, y, p, t, out)
    }

    fn implicit_target(&self, row: usize) -> Option<solve::ScalarSlot> {
        Some(solve::scalar_slot_y(row))
    }

    fn algebraic_projection_plan(&self) -> &solve::AlgebraicProjectionPlan {
        &self.plan
    }
}

/// The first full trial (1, -1) increases the row norm from EPS to 1/8.
/// In the original Newton coordinates the remaining correction is (0, -1/8).
/// Advancing is justified, accepting that trial as a solution is not.
#[test]
fn a_decreasing_correction_advances_the_iteration_and_the_new_point_is_certified() {
    let tearing = solve::BlockTearing {
        tear_y_indices: vec![0, 1],
        residual_rows: vec![0, 1],
        causal_steps: vec![],
    };
    let model = Coupled {
        plan: solve::AlgebraicProjectionPlan {
            blocks: vec![solve::AlgebraicProjectionBlock {
                rows: vec![0, 1],
                y_indices: vec![0, 1],
                tearing: Some(tearing.clone()),
                alternate_charts: Vec::new(),
            }]
            .into(),
        },
        sweeps: std::cell::Cell::new(0),
    };
    let mut y = [0.0; 2];
    let update = tearing::project_torn_algebraic_block(
        &model,
        &mut y,
        &[],
        0.0,
        TornBlock {
            index: 0,
            tearing: &tearing,
        },
        1.0e-10,
        true,
    )
    .expect("the coupled rows evaluate")
    .expect("the torn solve completes");
    assert!(update.settled && update.changed);
    assert!(
        (y[0] - 1.0).abs() < 1.0e-10 && (y[1] + 1.125).abs() < 1.0e-10,
        "{y:?}"
    );
    assert!(model.sweeps.get() <= 5, "the two full steps suffice");
}
