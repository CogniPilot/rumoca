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

/// The cubic row alone, shaped to reach one of the two one-row trial sites
/// first.
#[derive(Clone, Copy, Debug)]
enum OneRowSite {
    /// The row evaluator can validate the proposed assignment directly.
    DirectAssignment,
    /// The full-residual singleton assignment, offered `x = -1` as its target
    /// value.
    SingletonAssignment,
    /// The one-row relaxation, whose Newton step from `1.5` lands on `-1`.
    Relaxation,
}

/// The cubic row, and `y = x` unless `site` names a one-row view.
struct UnsettledBelowZero {
    failure: Failure,
    site: Option<OneRowSite>,
}

impl UnsettledBelowZero {
    fn two_rows(failure: Failure) -> Self {
        Self {
            failure,
            site: None,
        }
    }

    fn one_row(site: OneRowSite) -> Self {
        Self {
            failure: Failure::Unsettled,
            site: Some(site),
        }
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
        if y[0] < 0.0 {
            return Err(match self.failure {
                Failure::Unsettled => RuntimeSolveError::ProjectionNotConverged {
                    message: "the view does not settle below zero".to_owned(),
                    non_finite: false,
                },
                Failure::Other => RuntimeSolveError::solve_ir("evaluation fault below zero"),
            });
        }
        out[0] = (y[0] - 1.0) * (y[0] + 1.0) * (y[0] - 2.0);
        if self.site.is_none() {
            out[1] = y[1] - y[0];
        }
        Ok(())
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
        if self.site.is_none() {
            out[1] = v[1] - v[0];
        }
        Ok(())
    }

    fn implicit_target(&self, row_idx: usize) -> Option<solve::ScalarSlot> {
        Some(solve::scalar_slot_y(row_idx))
    }

    fn algebraic_projection_plan(&self) -> &solve::AlgebraicProjectionPlan {
        static TWO_ROWS: std::sync::OnceLock<solve::AlgebraicProjectionPlan> =
            std::sync::OnceLock::new();
        static ONE_ROW: std::sync::OnceLock<solve::AlgebraicProjectionPlan> =
            std::sync::OnceLock::new();
        let plan = if self.site.is_none() {
            &TWO_ROWS
        } else {
            &ONE_ROW
        };
        plan.get_or_init(|| solve::AlgebraicProjectionPlan {
            blocks: (vec![solve::AlgebraicProjectionBlock {
                rows: (0..self.initial_residual_len()).collect(),
                y_indices: (0..self.initial_residual_len()).collect(),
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
        if self.site.is_none() { 2 } else { 1 }
    }

    /// Only the relaxation site targets its row's unknown.
    fn initial_target(&self, row_idx: usize) -> Option<solve::ScalarSlot> {
        self.implicit_target(row_idx)
            .filter(|_| matches!(self.site, Some(OneRowSite::Relaxation)))
    }

    fn eval_initial_target_value(
        &self,
        _row_idx: usize,
        _target_y_index: usize,
        _y: &[f64],
        _p: &[f64],
        _t: f64,
    ) -> Result<Option<f64>, RuntimeSolveError> {
        Ok(matches!(
            self.site,
            Some(OneRowSite::SingletonAssignment | OneRowSite::DirectAssignment)
        )
        .then_some(-1.0))
    }

    fn eval_initial_residual_row(
        &self,
        _row: usize,
        y: &[f64],
        p: &[f64],
        t: f64,
    ) -> Result<Option<f64>, RuntimeSolveError> {
        if !matches!(self.site, Some(OneRowSite::DirectAssignment)) {
            return Ok(None);
        }
        let mut out = [0.0];
        self.eval_residual(y, p, t, &mut out)?;
        Ok(Some(out[0]))
    }
}

fn project(model: &UnsettledBelowZero, start: f64) -> (Result<(), RuntimeSolveError>, Vec<f64>) {
    let mut y = vec![start; model.initial_residual_len()];
    let plan = model.algebraic_projection_plan();
    let result = project_initial_y_plan(model, &mut y, &[], 0.0, plan, 1.0e-12);
    (result, y)
}

#[test]
fn an_unsettled_trial_is_rejected_and_the_search_backtracks() {
    let (result, y) = project(&UnsettledBelowZero::two_rows(Failure::Unsettled), 1.5);
    result.expect("the rejected trial backtracks to a settled point");
    assert!((y[0] - 1.0).abs() < 1.0e-9, "{y:?}");
    assert!((y[1] - 1.0).abs() < 1.0e-9, "{y:?}");
}

#[test]
fn another_error_at_a_trial_still_stands() {
    let (result, _) = project(&UnsettledBelowZero::two_rows(Failure::Other), 1.5);
    let error = result.expect_err("only a non-converged view is an infeasible trial");
    assert!(
        matches!(error, RuntimeSolveError::SolveIr { .. }),
        "{error:?}"
    );
}

#[test]
fn failed_initial_trials_restore_the_block_before_propagating_the_error() {
    for site in [
        None,
        Some(OneRowSite::DirectAssignment),
        Some(OneRowSite::SingletonAssignment),
        Some(OneRowSite::Relaxation),
    ] {
        let model = UnsettledBelowZero {
            failure: Failure::Other,
            site,
        };
        let block = &model.algebraic_projection_plan().blocks.scalar_blocks()[0];
        let start = [1.5, 1.5, -0.0, f64::from_bits(0x7ff8_0000_0000_0001)];
        let mut y = start;
        let error = project_initial_block(&model, &mut y, &[], 0.0, (0, block), None, 1.0e-12)
            .expect_err("a trial evaluation fault must propagate");
        assert!(matches!(error, RuntimeSolveError::SolveIr { .. }));
        assert_eq!(y.map(f64::to_bits), start.map(f64::to_bits), "{site:?}");
    }
}

#[test]
fn an_unsettled_accepted_iterate_is_still_an_error() {
    let (result, _) = project(&UnsettledBelowZero::two_rows(Failure::Unsettled), -0.5);
    let error = result.expect_err("the start itself cannot be settled");
    assert!(
        matches!(error, RuntimeSolveError::ProjectionNotConverged { .. }),
        "{error:?}"
    );
}

/// Each one-row site rejects its unsettled trial, restores the unknown, and
/// leaves the block to the coupled solve, which backtracks to `x = 1`. Left at
/// the rejected value, the next evaluation would fail at a non-trial point.
#[test]
fn a_one_row_site_restores_its_unknown_after_an_unsettled_trial() {
    for site in [
        OneRowSite::DirectAssignment,
        OneRowSite::SingletonAssignment,
        OneRowSite::Relaxation,
    ] {
        let (result, y) = project(&UnsettledBelowZero::one_row(site), 1.5);
        result.unwrap_or_else(|error| panic!("{error:?}"));
        assert!((y[0] - 1.0).abs() < 1.0e-9, "{y:?}");
    }
}
