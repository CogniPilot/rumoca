use rumoca_eval_solve::linalg::DenseMatrix;

use super::projection::{
    BlockJacobian, ScaledNewtonSystem, halve, jacobian_row_scales, scaled_newton_delta,
    scaled_residual_norm, trial_coordinate, trial_progress, valid_variable_scale,
};
use super::solve_ops::RuntimeSolveError;

/// Backend-neutral residual interface for a discrete-frozen event solve.
///
/// The adapter owns the mapping between this dense unknown vector and its
/// runtime `y`/`p` slots. Discrete-valued modes are intentionally absent from
/// the vector, so each Newton solve operates on one fixed event mode.
pub trait CoupledEventNewtonModel {
    fn eval_residual(
        &self,
        unknowns: &[f64],
        residual: &mut [f64],
    ) -> Result<(), RuntimeSolveError>;

    /// The residual's directional derivative at `unknowns` along `direction`.
    fn eval_jacobian_v(
        &self,
        unknowns: &[f64],
        direction: &[f64],
        out: &mut [f64],
    ) -> Result<(), RuntimeSolveError>;

    fn variable_scale(&self, _index: usize) -> f64 {
        1.0
    }

    fn residual_scale(&self, _index: usize) -> f64 {
        1.0
    }
}

/// Solve a square event residual system by scaled Newton iteration.
///
/// This is a recovery path after ordinary event fixed-point iteration stalls.
/// Its Jacobian is the model's directional derivative, one unit direction per
/// column. The incoming unknown vector is restored on failure.
pub fn solve_coupled_event_newton<M: CoupledEventNewtonModel>(
    model: &M,
    unknowns: &mut [f64],
    tolerance: f64,
    policy: &rumoca_ir_solve::CoupledNewtonPolicy,
) -> Result<(), RuntimeSolveError> {
    if unknowns.is_empty() {
        return Ok(());
    }
    validate_newton_options(tolerance)?;
    let incoming = unknowns.to_vec();
    let result = solve_coupled_event_newton_inner(model, unknowns, tolerance, policy);
    if result.is_err() {
        unknowns.copy_from_slice(&incoming);
    }
    result
}

fn solve_coupled_event_newton_inner<M: CoupledEventNewtonModel>(
    model: &M,
    unknowns: &mut [f64],
    tolerance: f64,
    policy: &rumoca_ir_solve::CoupledNewtonPolicy,
) -> Result<(), RuntimeSolveError> {
    let max_iters = policy.iteration_cap();
    let count = unknowns.len();
    let variable_scales = (0..count)
        .map(|index| valid_variable_scale(model.variable_scale(index)))
        .collect::<Vec<_>>();
    let fallback_scales = (0..count)
        .map(|index| valid_variable_scale(model.residual_scale(index)))
        .collect::<Vec<_>>();
    let mut residual = vec![0.0; count];
    let mut iteration = 0;
    loop {
        eval_finite_residual(model, unknowns, &mut residual)?;
        let jacobian = BlockJacobian::dense(exact_jacobian(model, unknowns)?);
        let row_scales = jacobian_row_scales(&jacobian, &variable_scales, &fallback_scales, None);
        let before_norm = scaled_residual_norm(&residual, &row_scales);
        if before_norm <= tolerance {
            tracing::debug!(
                target: "rumoca_solver::event_newton",
                iteration,
                "coupled event Newton solve converged"
            );
            return Ok(());
        }
        if iteration == max_iters {
            return Err(coupled_event_error(&format!(
                "iteration limit {max_iters} was reached with scaled residual norm {before_norm}"
            )));
        }
        let delta = scaled_newton_delta(ScaledNewtonSystem {
            jacobian: &jacobian,
            residual: &residual,
            row_scales: &row_scales,
            variable_scales: &variable_scales,
            tolerance,
            structure: None,
            revision: None,
        })
        .ok_or_else(|| coupled_event_error("Jacobian is singular"))?;
        if !accept_newton_delta(
            model,
            unknowns,
            &delta,
            &row_scales,
            before_norm,
            tolerance,
            policy.line_search_halvings(),
        ) {
            return Err(coupled_event_error(
                "line search could not reduce the residual",
            ));
        }
        iteration += 1;
    }
}

fn validate_newton_options(tolerance: f64) -> Result<(), RuntimeSolveError> {
    if tolerance.is_finite() && tolerance > 0.0 {
        return Ok(());
    }
    Err(coupled_event_error("tolerance must be finite and positive"))
}

fn eval_finite_residual<M: CoupledEventNewtonModel>(
    model: &M,
    unknowns: &[f64],
    residual: &mut [f64],
) -> Result<(), RuntimeSolveError> {
    model.eval_residual(unknowns, residual)?;
    if residual.iter().all(|value| value.is_finite()) {
        return Ok(());
    }
    Err(coupled_event_error(
        "residual evaluation produced a non-finite value",
    ))
}

fn exact_jacobian<M: CoupledEventNewtonModel>(
    model: &M,
    unknowns: &[f64],
) -> Result<DenseMatrix, RuntimeSolveError> {
    let count = unknowns.len();
    let mut jacobian = DenseMatrix::zeros(count, count);
    let mut direction = vec![0.0; count];
    let mut column_values = vec![0.0; count];
    for column in 0..count {
        direction[column] = 1.0;
        model.eval_jacobian_v(unknowns, &direction, &mut column_values)?;
        direction[column] = 0.0;
        if column_values.iter().any(|value| !value.is_finite()) {
            return Err(coupled_event_error(
                "Jacobian evaluation produced a non-finite value",
            ));
        }
        jacobian.column_mut(column).copy_from_slice(&column_values);
    }
    Ok(jacobian)
}

fn accept_newton_delta<M: CoupledEventNewtonModel>(
    model: &M,
    unknowns: &mut [f64],
    delta: &[f64],
    row_scales: &[f64],
    before_norm: f64,
    tolerance: f64,
    line_search_halvings: usize,
) -> bool {
    let mut candidate = vec![0.0; unknowns.len()];
    let mut trial_residual = vec![0.0; unknowns.len()];
    let mut fraction = 1.0;
    for _ in 0..line_search_halvings {
        let mut finite = true;
        for ((slot, &base), &update) in candidate.iter_mut().zip(unknowns.iter()).zip(delta) {
            let (value, valid, _) = trial_coordinate(base, fraction, update);
            *slot = value;
            finite &= valid;
        }
        if finite && eval_finite_residual(model, &candidate, &mut trial_residual).is_ok() {
            let after_norm = scaled_residual_norm(&trial_residual, row_scales);
            if trial_progress(before_norm, after_norm, tolerance, false).0 {
                unknowns.copy_from_slice(&candidate);
                return true;
            }
        }
        fraction = halve(fraction);
    }
    false
}

fn coupled_event_error(reason: &str) -> RuntimeSolveError {
    RuntimeSolveError::solve_ir(format!("coupled event Newton solve failed: {reason}"))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn policy(iteration_cap: usize) -> rumoca_ir_solve::CoupledNewtonPolicy {
        rumoca_ir_solve::CoupledNewtonPolicy::new(iteration_cap, 16).expect("a positive cap")
    }

    struct OscillatingEventModel;

    impl CoupledEventNewtonModel for OscillatingEventModel {
        fn eval_residual(
            &self,
            unknowns: &[f64],
            residual: &mut [f64],
        ) -> Result<(), RuntimeSolveError> {
            let z = unknowns[0];
            let d = unknowns[1];
            residual[0] = z - d;
            residual[1] = d - (2.0 - z);
            Ok(())
        }

        fn eval_jacobian_v(
            &self,
            _unknowns: &[f64],
            direction: &[f64],
            out: &mut [f64],
        ) -> Result<(), RuntimeSolveError> {
            out[0] = direction[0] - direction[1];
            out[1] = direction[1] + direction[0];
            Ok(())
        }
    }

    #[test]
    fn coupled_event_newton_recovers_oscillating_fixed_point() {
        let mut unknowns = [0.0, 0.0];

        solve_coupled_event_newton(&OscillatingEventModel, &mut unknowns, 1.0e-12, &policy(1))
            .expect("the square coupled system should converge");

        assert!((unknowns[0] - 1.0).abs() < 1.0e-10);
        assert!((unknowns[1] - 1.0).abs() < 1.0e-10);
    }

    #[test]
    fn a_subnormal_row_scale_does_not_require_its_reciprocal() {
        struct Tiny;
        impl CoupledEventNewtonModel for Tiny {
            fn eval_residual(
                &self,
                state: &[f64],
                residual: &mut [f64],
            ) -> Result<(), RuntimeSolveError> {
                residual[0] = (state[0] - 1.0) * 1e-310;
                Ok(())
            }

            fn eval_jacobian_v(
                &self,
                _state: &[f64],
                direction: &[f64],
                out: &mut [f64],
            ) -> Result<(), RuntimeSolveError> {
                out[0] = 1e-310 * direction[0];
                Ok(())
            }
        }
        let mut state = [0.0];
        solve_coupled_event_newton(&Tiny, &mut state, 1e-12, &policy(1)).unwrap();
        assert_eq!(state, [1.0]);
    }

    struct SingularEventModel;

    impl CoupledEventNewtonModel for SingularEventModel {
        fn eval_residual(
            &self,
            _unknowns: &[f64],
            residual: &mut [f64],
        ) -> Result<(), RuntimeSolveError> {
            residual.fill(1.0);
            Ok(())
        }

        fn eval_jacobian_v(
            &self,
            _unknowns: &[f64],
            _direction: &[f64],
            out: &mut [f64],
        ) -> Result<(), RuntimeSolveError> {
            out.fill(0.0);
            Ok(())
        }
    }

    #[test]
    fn coupled_event_newton_restores_unknowns_on_failure() {
        let mut unknowns = [3.0, 4.0];

        let error =
            solve_coupled_event_newton(&SingularEventModel, &mut unknowns, 1.0e-12, &policy(4))
                .expect_err("a singular residual system must fail loudly");

        assert!(
            error
                .to_string()
                .contains("coupled event Newton solve failed")
        );
        assert_eq!(unknowns, [3.0, 4.0]);
    }
}
