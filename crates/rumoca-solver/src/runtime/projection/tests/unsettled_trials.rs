//! A trial point of an initialization line search where the settled view's
//! value projection does not converge is a rejected trial, never an error;
//! the same failure at the accepted iterate, or any other error at a trial,
//! still stands.
//!
//! `(x - 1)(x + 1)(x - 2) = 0` from `x = 1.5`, with `y = x`: the full Newton
//! step lands on `x = -1`, and the view below cannot be settled for `x < 0`.
//! Backtracking from the rejected trial reaches the root `x = 1`.

use super::*;

#[derive(Clone, Copy)]
enum Failure {
    /// The settled view does not converge.
    Unsettled,
    /// Any other evaluation error.
    Other,
}

struct UnsettledBelowZero {
    failure: Failure,
}

impl UnsettledBelowZero {
    fn residual(&self, y: &[f64], out: &mut [f64]) -> Result<(), RuntimeSolveError> {
        if y[0] < 0.0 {
            return Err(match self.failure {
                Failure::Unsettled => RuntimeSolveError::ProjectionNotConverged {
                    message: "the view does not settle below zero".to_owned(),
                },
                Failure::Other => RuntimeSolveError::solve_ir("evaluation fault below zero"),
            });
        }
        out[0] = (y[0] - 1.0) * (y[0] + 1.0) * (y[0] - 2.0);
        out[1] = y[1] - y[0];
        Ok(())
    }
}

impl ImplicitProjectionModel for UnsettledBelowZero {
    fn eval_residual(
        &self,
        y: &[f64],
        _p: &[f64],
        _t: f64,
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        self.residual(y, out)
    }

    fn eval_jacobian_v(
        &self,
        y: &[f64],
        _p: &[f64],
        _t: f64,
        v: &[f64],
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        out[0] = (3.0 * y[0] * y[0] - 4.0 * y[0] - 1.0) * v[0];
        out[1] = v[1] - v[0];
        Ok(())
    }

    fn implicit_target(&self, row_idx: usize) -> Option<solve::ScalarSlot> {
        Some(solve::scalar_slot_y(row_idx))
    }

    fn algebraic_projection_plan(&self) -> &solve::AlgebraicProjectionPlan {
        static PLAN: std::sync::OnceLock<solve::AlgebraicProjectionPlan> =
            std::sync::OnceLock::new();
        PLAN.get_or_init(|| solve::AlgebraicProjectionPlan {
            blocks: (vec![solve::AlgebraicProjectionBlock {
                rows: vec![0, 1],
                y_indices: vec![0, 1],
                tearing: None,
                alternate_charts: Vec::new(),
            }])
            .into(),
        })
    }
}

impl AlgebraicProjectionModel for UnsettledBelowZero {
    fn eval_initial_residual(
        &self,
        y: &[f64],
        _p: &[f64],
        _t: f64,
        _rows: Option<&[usize]>,
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        self.residual(y, out)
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

    fn initial_target(&self, _row_idx: usize) -> Option<solve::ScalarSlot> {
        None
    }
}

fn project(failure: Failure, start: f64) -> (Result<(), RuntimeSolveError>, Vec<f64>) {
    let model = UnsettledBelowZero { failure };
    let mut y = vec![start, start];
    let result = project_initial_y_plan(
        &model,
        &mut y,
        &[],
        0.0,
        model.algebraic_projection_plan(),
        1.0e-12,
    );
    (result, y)
}

#[test]
fn an_unsettled_trial_is_rejected_and_the_search_backtracks() {
    let (result, y) = project(Failure::Unsettled, 1.5);
    result.expect("the rejected trial backtracks to a settled point");
    assert!((y[0] - 1.0).abs() < 1.0e-9, "{y:?}");
    assert!((y[1] - 1.0).abs() < 1.0e-9, "{y:?}");
}

#[test]
fn another_error_at_a_trial_still_stands() {
    let (result, _) = project(Failure::Other, 1.5);
    let error = result.expect_err("only a non-converged view is an infeasible trial");
    assert!(
        matches!(error, RuntimeSolveError::SolveIr { .. }),
        "{error:?}"
    );
}

#[test]
fn an_unsettled_accepted_iterate_is_still_an_error() {
    let (result, _) = project(Failure::Unsettled, -0.5);
    let error = result.expect_err("the start itself cannot be settled");
    assert!(
        matches!(error, RuntimeSolveError::ProjectionNotConverged { .. }),
        "{error:?}"
    );
}

/// One row, `(x - 1)(x + 1)(x - 2) = 0` from `x = 1.5`, unsettled for
/// `x < 0`, shaped to reach one of the two one-row trial sites first.
#[derive(Clone, Copy)]
enum OneRowSite {
    /// The full-residual singleton assignment, offered `x = -1` as its target
    /// value.
    SingletonAssignment,
    /// The one-row relaxation, whose Newton step from `1.5` lands on `-1`.
    Relaxation,
}

struct OneRowUnsettledBelowZero {
    site: OneRowSite,
}

impl OneRowUnsettledBelowZero {
    fn residual(y: &[f64], out: &mut [f64]) -> Result<(), RuntimeSolveError> {
        if y[0] < 0.0 {
            return Err(RuntimeSolveError::ProjectionNotConverged {
                message: "the view does not settle below zero".to_owned(),
            });
        }
        out[0] = (y[0] - 1.0) * (y[0] + 1.0) * (y[0] - 2.0);
        Ok(())
    }
}

impl ImplicitProjectionModel for OneRowUnsettledBelowZero {
    fn eval_residual(
        &self,
        y: &[f64],
        _p: &[f64],
        _t: f64,
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        Self::residual(y, out)
    }

    fn eval_jacobian_v(
        &self,
        y: &[f64],
        _p: &[f64],
        _t: f64,
        v: &[f64],
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        out[0] = (3.0 * y[0] * y[0] - 4.0 * y[0] - 1.0) * v[0];
        Ok(())
    }

    fn implicit_target(&self, row_idx: usize) -> Option<solve::ScalarSlot> {
        Some(solve::scalar_slot_y(row_idx))
    }

    fn algebraic_projection_plan(&self) -> &solve::AlgebraicProjectionPlan {
        static PLAN: std::sync::OnceLock<solve::AlgebraicProjectionPlan> =
            std::sync::OnceLock::new();
        PLAN.get_or_init(|| solve::AlgebraicProjectionPlan {
            blocks: (vec![solve::AlgebraicProjectionBlock {
                rows: vec![0],
                y_indices: vec![0],
                tearing: None,
                alternate_charts: Vec::new(),
            }])
            .into(),
        })
    }
}

impl AlgebraicProjectionModel for OneRowUnsettledBelowZero {
    fn eval_initial_residual(
        &self,
        y: &[f64],
        _p: &[f64],
        _t: f64,
        _rows: Option<&[usize]>,
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError> {
        Self::residual(y, out)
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
        1
    }

    fn initial_target(&self, row_idx: usize) -> Option<solve::ScalarSlot> {
        matches!(self.site, OneRowSite::Relaxation).then(|| solve::scalar_slot_y(row_idx))
    }

    fn eval_initial_target_value(
        &self,
        _row_idx: usize,
        _target_y_index: usize,
        _y: &[f64],
        _p: &[f64],
        _t: f64,
    ) -> Result<Option<f64>, RuntimeSolveError> {
        Ok(matches!(self.site, OneRowSite::SingletonAssignment).then_some(-1.0))
    }
}

/// Each one-row site rejects its unsettled trial, restores the unknown, and
/// leaves the block to the coupled solve, which backtracks to `x = 1`. Left at
/// the rejected value, the next evaluation would fail at a non-trial point.
#[test]
fn a_one_row_site_restores_its_unknown_after_an_unsettled_trial() {
    for site in [OneRowSite::SingletonAssignment, OneRowSite::Relaxation] {
        let model = OneRowUnsettledBelowZero { site };
        let mut y = vec![1.5];
        project_initial_y_plan(
            &model,
            &mut y,
            &[],
            0.0,
            model.algebraic_projection_plan(),
            1.0e-12,
        )
        .unwrap_or_else(|error| panic!("{error:?}"));
        assert!((y[0] - 1.0).abs() < 1.0e-9, "{y:?}");
    }
}
