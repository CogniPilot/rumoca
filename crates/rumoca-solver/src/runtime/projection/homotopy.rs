//! Continuation for the `homotopy` initialization operator.
//!
//! The operator's semantics are MLS 3.6 section 3.7.4.3; the numerical method
//! that follows the path from the simplified system to the actual one is
//! ordinary predictor-free natural-parameter continuation with adaptive step
//! control. E. L. Allgower and K. Georg, "Introduction to Numerical
//! Continuation Methods", SIAM Classics in Applied Mathematics 45, 2003,
//! chapters 1 to 3, is the reference for the method and for why a step that
//! fails is retried at a smaller lambda increment rather than abandoned. The
//! Modelica-specific use of it, and the reliability evidence for it on large
//! initialization systems, is M. Sielemann, F. Casella, M. Otter, C. Clauss,
//! J. Eborn, S. E. Mattsson and H. Olsson, "Robust Initialization of
//! Differential-Algebraic Equations Using Homotopy", Proceedings of the 8th
//! International Modelica Conference, 2011, pp. 75-85,
//! doi:10.3384/ecp1106375.

use super::{AlgebraicProjectionModel, RuntimeSolveError, project_initial_variables_with_plan};

const INITIAL_CONTINUATION_STEP: f64 = 0.125;
const MIN_CONTINUATION_STEP: f64 = 1.0 / 16_384.0;
const MAX_CONTINUATION_ATTEMPTS: usize = 256;

/// Solve the initialization system while advancing `homotopy(actual,
/// simplified)` from the simplified system (λ = 0) to the actual one (λ = 1).
///
/// `continuation_dependents` re-solves every *other* system the sweep must
/// carry along with `plan` — in the runtime that is the algebraic refresh, whose
/// rows are where a model like `IdealizedOpAmpLimited` actually parks its
/// homotopy expression. Passing a step that does not cover a λ-reading solve
/// makes the sweep steer nothing: it walks λ to one, reports success, and leaves
/// that solve to find whichever root its cold guess happens to sit on. The
/// caller therefore states the covered solves explicitly; `SolveRuntime` derives
/// them from the same `InitialContinuationCoverage` that its acceptance check
/// validates the model against.
///
/// Start with the simplified equations so a feasible homotopy still selects
/// its intended root. If that endpoint cannot be projected, a certified
/// equilibrium also admits continuation in the actual dynamics' pseudo-time.
/// The seed value of `p[λ]` has no bearing on this choice.
pub(super) fn project_initial_variables_with_homotopy<M, F>(
    system: super::InitialHomotopySystem<'_, M>,
    y: &mut [f64],
    p: &mut [f64],
    mut continuation_dependents: F,
) -> Result<(), RuntimeSolveError>
where
    M: AlgebraicProjectionModel,
    F: FnMut(&mut [f64], &mut [f64]) -> Result<(), RuntimeSolveError>,
{
    let super::InitialHomotopySystem {
        model,
        t,
        plan,
        homotopy_parameter_index,
        tol,
        max_iters,
    } = system;
    let Some(lambda_index) = homotopy_parameter_index else {
        if !plan.iterates_discretes {
            // MLS 3.6 §8.6: ordinary runtime definitions still hold at
            // initialization. This path has no coupled discrete iteration,
            // but its dependents must set those definitions before projection
            // or a later algebraic read can observe declaration seeds (#468).
            continuation_dependents(y, p)?;
            project_initial_variables_with_plan(model, y, p, t, plan, tol, None)?;
            // A definition can read a state that projection just determined
            // without the initial rows depending on that definition in turn.
            return continuation_dependents(y, p);
        }
        // A planned row holds a discrete at its current value, so the
        // projection and the discrete assignments alternate to their fixed
        // point, exactly as each continuation step below does.
        return project_with_discrete_iteration(
            |y, p| project_initial_variables_with_plan(model, y, p, t, plan, tol, None),
            &mut continuation_dependents,
            (y, p),
            max_iters,
        );
    };
    let parameter_count = p.len();
    if lambda_index >= parameter_count {
        return Err(RuntimeSolveError::solve_ir(format!(
            "initial homotopy parameter index {lambda_index} is outside {parameter_count} parameters"
        )));
    }

    let mut solve_at_lambda = |y: &mut [f64], p: &mut [f64], steady| {
        project_with_discrete_iteration(
            |y, p| project_initial_variables_with_plan(model, y, p, t, plan, tol, steady),
            &mut continuation_dependents,
            (y, p),
            max_iters,
        )
    };

    let original_y = y.to_vec();
    let original_p = p.to_vec();
    p[lambda_index] = 0.0;
    if let Err(source) = solve_at_lambda(y, p, None) {
        y.copy_from_slice(&original_y);
        p.copy_from_slice(&original_p);
        if matches!(&source, RuntimeSolveError::CompiledExecution { .. }) {
            return Err(source);
        }
        if let RuntimeSolveError::ProjectionNotConverged { .. } = &source
            && let Some(steady) = model.steady_state_projection()
        {
            tracing::debug!(target: "rumoca_solver::projection", %source,
                "simplified endpoint rejected, continuing in actual pseudo-time");
            p[lambda_index] = 1.0;
            return solve_at_lambda(y, p, Some(steady)).inspect_err(|_| {
                y.copy_from_slice(&original_y);
                p.copy_from_slice(&original_p);
            });
        }
        return Err(continuation_error(0.0, INITIAL_CONTINUATION_STEP, source));
    }

    let mut accepted_lambda = 0.0;
    let mut step = INITIAL_CONTINUATION_STEP;
    let mut endpoint_rejected = false;
    for _ in 0..MAX_CONTINUATION_ATTEMPTS {
        if accepted_lambda == 1.0 {
            p[lambda_index] = 1.0;
            return Ok(());
        }
        let candidate_lambda = f64::min(1.0, accepted_lambda + step);
        let checkpoint = y.to_vec();
        let checkpoint_p = p.to_vec();
        p[lambda_index] = candidate_lambda;
        match solve_at_lambda(y, p, None) {
            Ok(()) => {
                accepted_lambda = candidate_lambda;
                step = next_step(accepted_lambda, step, endpoint_rejected);
            }
            Err(source) => {
                if matches!(&source, RuntimeSolveError::CompiledExecution { .. }) {
                    y.copy_from_slice(&original_y);
                    p.copy_from_slice(&original_p);
                    return Err(source);
                }
                y.copy_from_slice(&checkpoint);
                p.copy_from_slice(&checkpoint_p);
                endpoint_rejected |= candidate_lambda == 1.0;
                step *= 0.5;
                if step < MIN_CONTINUATION_STEP {
                    y.copy_from_slice(&original_y);
                    p.copy_from_slice(&original_p);
                    return Err(continuation_error(candidate_lambda, step, source));
                }
            }
        }
    }

    y.copy_from_slice(&original_y);
    p.copy_from_slice(&original_p);
    Err(RuntimeSolveError::solve_ir(format!(
        "initial homotopy continuation exceeded {MAX_CONTINUATION_ATTEMPTS} attempts at \
         lambda={accepted_lambda:.9} step={step:.3e}"
    )))
}

/// Following a rejected endpoint, grow the successful step from at most
/// half the remaining interval. The usual 1.5 growth then leaves at least
/// a quarter for the next solve. Reserve a full minimum step whenever two
/// still fit, and always solve the actual system at λ = 1.
fn next_step(accepted: f64, step: f64, endpoint_rejected: bool) -> f64 {
    let remaining = 1.0 - accepted;
    let (base, limit) = if endpoint_rejected && remaining >= 2.0 * MIN_CONTINUATION_STEP {
        (step.min(remaining * 0.5), remaining - MIN_CONTINUATION_STEP)
    } else {
        (step, remaining)
    };
    (base * 1.5).max(MIN_CONTINUATION_STEP).min(limit)
}

/// Alternate `project` with the discrete assignments `dependents` until the
/// parameter vector, which holds every discrete value, stops changing.
fn project_with_discrete_iteration<P, F>(
    mut project: P,
    dependents: &mut F,
    (y, p): (&mut [f64], &mut [f64]),
    max_iters: usize,
) -> Result<(), RuntimeSolveError>
where
    P: FnMut(&mut [f64], &mut [f64]) -> Result<(), RuntimeSolveError>,
    F: FnMut(&mut [f64], &mut [f64]) -> Result<(), RuntimeSolveError>,
{
    for _ in 0..max_iters {
        project(y, p)?;
        let before_discrete = p.to_vec();
        dependents(y, p)?;
        if *p == before_discrete {
            return Ok(());
        }
    }
    Err(RuntimeSolveError::solve_ir(
        "initial discrete iteration did not converge",
    ))
}

fn continuation_error(lambda: f64, step: f64, source: RuntimeSolveError) -> RuntimeSolveError {
    let span = source.source_span();
    RuntimeSolveError::solve_ir_with_span(
        format!(
            "initial homotopy continuation failed at lambda={lambda:.9} step={step:.3e}: {source}"
        ),
        span,
    )
}

#[cfg(test)]
mod tests {
    use std::cell::{Cell, RefCell};

    use rumoca_ir_solve as solve;

    use super::*;
    use crate::runtime::projection::{AlgebraicProjectionModel, ImplicitProjectionModel};

    struct StepLimitedModel {
        plan: solve::AlgebraicProjectionPlan,
        accepted_lambda: Cell<f64>,
        attempted_lambdas: RefCell<Vec<f64>>,
    }

    impl StepLimitedModel {
        fn new() -> Self {
            Self {
                plan: solve::AlgebraicProjectionPlan {
                    blocks: (vec![solve::AlgebraicProjectionBlock {
                        rows: vec![0],
                        y_indices: vec![0],
                        tearing: None,
                        alternate_charts: Vec::new(),
                    }])
                    .into(),
                },
                accepted_lambda: Cell::new(0.0),
                attempted_lambdas: RefCell::new(Vec::new()),
            }
        }

        fn accept_lambda(&self, p: &[f64]) -> Result<f64, RuntimeSolveError> {
            let lambda = p[0];
            self.attempted_lambdas.borrow_mut().push(lambda);
            if lambda - self.accepted_lambda.get() > 0.2 {
                return Err(RuntimeSolveError::solve_ir(
                    "continuation step exceeds model convergence radius".to_string(),
                ));
            }
            self.accepted_lambda.set(lambda);
            Ok(lambda)
        }
    }

    impl ImplicitProjectionModel for StepLimitedModel {
        fn eval_residual(
            &self,
            y: &[f64],
            p: &[f64],
            _t: f64,
            out: &mut [f64],
        ) -> Result<(), RuntimeSolveError> {
            out[0] = y[0] - p[0];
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
            out[0] = v[0];
            Ok(())
        }

        fn implicit_target(&self, _row_idx: usize) -> Option<solve::ScalarSlot> {
            Some(solve::scalar_slot_y(0))
        }

        fn algebraic_projection_plan(&self) -> &solve::AlgebraicProjectionPlan {
            &self.plan
        }
    }

    impl AlgebraicProjectionModel for StepLimitedModel {
        fn eval_initial_residual(
            &self,
            y: &[f64],
            p: &[f64],
            _t: f64,
            _rows: Option<&[usize]>,
            out: &mut [f64],
        ) -> Result<(), RuntimeSolveError> {
            let lambda = self.accept_lambda(p)?;
            out[0] = y[0] - lambda;
            Ok(())
        }

        fn initial_residual_len(&self) -> usize {
            1
        }

        fn initial_target(&self, _row_idx: usize) -> Option<solve::ScalarSlot> {
            Some(solve::scalar_slot_y(0))
        }

        fn eval_initial_jacobian_v(
            &self,
            _y: &[f64],
            _p: &[f64],
            _t: f64,
            v: &[f64],
            _rows: Option<&[usize]>,
            out: &mut [f64],
        ) -> Result<(), RuntimeSolveError> {
            out[0] = v[0];
            Ok(())
        }
    }

    fn initial_plan(iterates_discretes: bool) -> solve::InitializationProjectionPlan {
        solve::InitializationProjectionPlan {
            iterates_discretes,
            blocks: vec![solve::InitializationProjectionBlock {
                rows: vec![0],
                unknowns: vec![solve::scalar_slot_y(0)],
                scales: vec![solve::InitializationUnknownScale::Solver],
            }],
        }
    }

    #[test]
    fn no_homotopy_projection_applies_runtime_dependents_before_initial_rows() {
        let model = StepLimitedModel::new();
        model.accepted_lambda.set(3.0);
        let plan = initial_plan(false);
        let mut y = [0.0];
        let mut p = [0.0];
        let mut calls = 0;
        project_initial_variables_with_homotopy(
            super::super::InitialHomotopySystem {
                model: &model,
                t: 0.0,
                plan: &plan,
                homotopy_parameter_index: None,
                tol: 1e-10,
                max_iters: 4,
            },
            &mut y,
            &mut p,
            |_, p| {
                calls += 1;
                p[0] = 3.0;
                Ok(())
            },
        )
        .unwrap();
        assert_eq!(calls, 2);
        assert_eq!(p, [3.0]);
        assert!((y[0] - 3.0).abs() < 1e-10);
        assert_eq!(model.attempted_lambdas.borrow()[0], 3.0);
    }

    #[test]
    fn no_homotopy_projection_reapplies_dependents_to_projected_coordinates() {
        let model = StepLimitedModel::new();
        let plan = initial_plan(false);
        let mut y = [0.0];
        let mut p = [0.05, 0.0];
        let mut calls = 0;
        project_initial_variables_with_homotopy(
            super::super::InitialHomotopySystem {
                model: &model,
                t: 0.0,
                plan: &plan,
                homotopy_parameter_index: None,
                tol: 1e-10,
                max_iters: 4,
            },
            &mut y,
            &mut p,
            |y, p| {
                calls += 1;
                p[1] = y[0];
                Ok(())
            },
        )
        .unwrap();
        assert_eq!(calls, 2);
        assert!((y[0] - 0.05).abs() < 1e-10);
        assert!((p[1] - 0.05).abs() < 1e-10);
    }

    #[test]
    fn no_homotopy_projection_preserves_first_dependent_fault() {
        let model = StepLimitedModel::new();
        let plan = initial_plan(false);
        let mut y = [-0.0_f64];
        let mut p = [0.0];
        let error = project_initial_variables_with_homotopy(
            super::super::InitialHomotopySystem {
                model: &model,
                t: 0.0,
                plan: &plan,
                homotopy_parameter_index: None,
                tol: 1e-10,
                max_iters: 4,
            },
            &mut y,
            &mut p,
            |_, _| Err("first no-homotopy dependent fault".into()),
        )
        .unwrap_err();
        assert!(matches!(
            &error,
            RuntimeSolveError::CompiledExecution { .. }
        ));
        assert!(
            error
                .to_string()
                .contains("first no-homotopy dependent fault")
        );
        assert!(model.attempted_lambdas.borrow().is_empty());
        assert_eq!(y[0].to_bits(), (-0.0_f64).to_bits());
    }

    #[test]
    fn no_homotopy_mixed_projection_still_settles_algebraic_dependent_discretes() {
        let model = StepLimitedModel::new();
        let plan = initial_plan(true);
        let mut y = [0.0];
        let mut p = [0.05, 0.0];
        let mut calls = 0;
        project_initial_variables_with_homotopy(
            super::super::InitialHomotopySystem {
                model: &model,
                t: 0.0,
                plan: &plan,
                homotopy_parameter_index: None,
                tol: 1e-10,
                max_iters: 4,
            },
            &mut y,
            &mut p,
            |y, p| {
                calls += 1;
                p[1] = y[0];
                Ok(())
            },
        )
        .unwrap();
        assert_eq!(calls, 2);
        assert!((y[0] - 0.05).abs() < 1e-10);
        assert!((p[1] - 0.05).abs() < 1e-10);
    }

    #[test]
    fn no_homotopy_mixed_projection_still_refuses_discrete_cycles() {
        let model = StepLimitedModel::new();
        let plan = initial_plan(true);
        let mut y = [0.0];
        let mut p = [0.05, 0.0];
        let error = project_initial_variables_with_homotopy(
            super::super::InitialHomotopySystem {
                model: &model,
                t: 0.0,
                plan: &plan,
                homotopy_parameter_index: None,
                tol: 1e-10,
                max_iters: 4,
            },
            &mut y,
            &mut p,
            |_, p| {
                p[1] = 1.0 - p[1];
                Ok(())
            },
        )
        .unwrap_err();
        assert!(
            error
                .to_string()
                .contains("discrete iteration did not converge")
        );
    }

    #[test]
    fn continuation_halves_rejected_steps_and_reaches_actual_system() {
        let model = StepLimitedModel::new();
        let mut y = vec![0.0];
        let mut p = vec![0.0];
        let plan = initial_plan(false);

        project_initial_variables_with_homotopy(
            super::super::InitialHomotopySystem {
                model: &model,
                t: 0.0,
                plan: &plan,
                homotopy_parameter_index: Some(0),
                tol: 1.0e-10,
                max_iters: 32,
            },
            &mut y,
            &mut p,
            |_, _| Ok(()),
        )
        .expect("adaptive continuation should stay within the convergence radius");

        assert_eq!(p, vec![1.0]);
        assert!((y[0] - 1.0).abs() <= 1.0e-10);
        assert!(
            model
                .attempted_lambdas
                .borrow()
                .windows(2)
                .any(|pair| pair[1] > pair[0] + 0.2),
            "the regression must exercise a rejected oversized continuation step"
        );
    }

    #[test]
    fn guarded_growth_reserves_a_final_step_and_preserves_small_steps() {
        let min = MIN_CONTINUATION_STEP;
        assert_eq!(next_step(0.5, 0.5, true), 0.375);
        assert_eq!(next_step(0.5, 0.125, true), 0.1875);
        assert_eq!(next_step(1.0 - 2.0 * min, 0.125, true), min);
        assert_eq!(next_step(1.0 - min, 0.125, true), min);
        assert_eq!(next_step(0.5, 0.5, false), 0.5);
    }

    #[test]
    fn a_rejected_endpoint_is_approached_from_the_interior_and_solved() {
        let model = StepLimitedModel::new();
        let mut y = [0.0];
        let mut p = [1.0];
        let mut accepted = 0.0;
        let mut attempts = 0;
        project_initial_variables_with_homotopy(
            super::super::InitialHomotopySystem {
                model: &model,
                t: 0.0,
                plan: &initial_plan(false),
                homotopy_parameter_index: Some(0),
                tol: 1e-10,
                max_iters: 32,
            },
            &mut y,
            &mut p,
            |_, p| {
                let endpoint = p[0] == 1.0;
                attempts += usize::from(endpoint);
                if endpoint && 1.0 - accepted > 2.0 * MIN_CONTINUATION_STEP {
                    return Err(RuntimeSolveError::solve_ir(
                        "endpoint outside convergence radius",
                    ));
                }
                accepted = p[0];
                Ok(())
            },
        )
        .unwrap();
        assert_eq!(attempts, 2);
        assert_eq!(accepted, 1.0);
        assert_eq!(p, [1.0]);
        assert!((y[0] - 1.0).abs() <= 1e-10);
    }

    #[test]
    fn continuation_restores_discrete_coordinates_before_retry() {
        let model = StepLimitedModel::new();
        let plan = initial_plan(false);
        let mut y = [0.0];
        let mut p = [1.0, 0.0];
        let mut accepted = 0.0;
        let mut rejected = false;
        project_initial_variables_with_homotopy(
            super::super::InitialHomotopySystem {
                model: &model,
                t: 0.0,
                plan: &plan,
                homotopy_parameter_index: Some(0),
                tol: 1e-10,
                max_iters: 32,
            },
            &mut y,
            &mut p,
            |_, p| {
                assert_ne!(
                    p[1], 123.0,
                    "a rejected discrete iterate leaked into its retry"
                );
                if p[0] - accepted > 0.1 {
                    p[1] = 123.0;
                    rejected = true;
                    return Err(RuntimeSolveError::solve_ir("dependent step refused"));
                }
                p[1] = f64::from(p[0] >= 0.4);
                accepted = p[0];
                Ok(())
            },
        )
        .unwrap();
        assert!(rejected);
        assert_eq!(p, [1.0, 1.0]);
        assert!((y[0] - 1.0).abs() < 1e-10);
    }

    #[test]
    fn continuation_refuses_a_nonconverging_discrete_iteration_atomically() {
        let model = StepLimitedModel::new();
        let plan = initial_plan(false);
        let mut y = [7.0];
        let mut p = [1.0, 0.0];
        let error = project_initial_variables_with_homotopy(
            super::super::InitialHomotopySystem {
                model: &model,
                t: 0.0,
                plan: &plan,
                homotopy_parameter_index: Some(0),
                tol: 1e-10,
                max_iters: 4,
            },
            &mut y,
            &mut p,
            |y, p| {
                y[0] = 2.0;
                p[1] = 1.0 - p[1];
                Ok(())
            },
        )
        .unwrap_err();
        assert!(
            error
                .to_string()
                .contains("discrete iteration did not converge"),
            "{error}"
        );
        assert_eq!(y, [7.0]);
        assert_eq!(p, [1.0, 0.0]);
    }

    /// The combined initialization model issues no linked-kernel artifacts: it
    /// declines every request, so initialization projects without them.
    #[test]
    fn the_combined_initialization_model_declines_linked_kernel_requests() {
        let model = StepLimitedModel::new();
        let combined = super::super::CombinedInitializationProjectionModel {
            model: &model,
            y_len: 1,
            parameter_scales: vec![1.0],
        };
        let answer = combined
            .linked_kernel(super::super::KernelRequest::EndBlock)
            .expect("the request is answered");
        assert!(matches!(answer, super::super::KernelAnswer::Declined));
    }

    #[test]
    fn a_discrete_iteration_that_never_settles_is_refused() {
        let mut y = [0.0];
        let mut p = [0.0];
        let mut toggle = |_: &mut [f64], p: &mut [f64]| {
            p[0] = 1.0 - p[0];
            Ok(())
        };
        let result = super::project_with_discrete_iteration(
            |_: &mut [f64], _: &mut [f64]| Ok(()),
            &mut toggle,
            (&mut y, &mut p),
            4,
        );
        assert!(result.is_err());
        let mut settles = |_: &mut [f64], _: &mut [f64]| Ok(());
        assert!(
            super::project_with_discrete_iteration(
                |_: &mut [f64], _: &mut [f64]| Ok(()),
                &mut settles,
                (&mut y, &mut p),
                4,
            )
            .is_ok()
        );
    }
    #[test]
    fn admitted_backend_fault_aborts_continuation_without_losing_first_error() {
        let model = StepLimitedModel::new();
        let plan = initial_plan(false);
        let mut y = [-0.0_f64];
        // The initial discrete fixed point compares values: a NaN here would
        // fail convergence before continuation reaches the injected fault.
        let mut p = [1.0, -0.0_f64];
        let y_before = y.map(f64::to_bits);
        let p_before = p.map(f64::to_bits);
        let positive_model = StepLimitedModel::new();
        let mut positive_y = y;
        let mut positive_p = p;
        let mut positive_calls = 0;
        project_initial_variables_with_homotopy(
            super::super::InitialHomotopySystem {
                model: &positive_model,
                t: 0.0,
                plan: &plan,
                homotopy_parameter_index: Some(0),
                tol: 1e-10,
                max_iters: 32,
            },
            &mut positive_y,
            &mut positive_p,
            |_, _| {
                positive_calls += 1;
                Ok(())
            },
        )
        .unwrap();
        assert!(positive_calls > 1);
        assert_eq!(positive_p[0], 1.0);
        let mut calls = 0;
        let error = project_initial_variables_with_homotopy(
            super::super::InitialHomotopySystem {
                model: &model,
                t: 0.0,
                plan: &plan,
                homotopy_parameter_index: Some(0),
                tol: 1e-10,
                max_iters: 32,
            },
            &mut y,
            &mut p,
            |y, p| {
                calls += 1;
                if p[0] > 0.0 {
                    y[0] = 777.0;
                    p[1] = 888.0;
                    return Err("first continuation backend fault".into());
                }
                Ok(())
            },
        )
        .unwrap_err();
        assert!(calls > 0, "injected callback must be reached: {error:?}");
        assert!(
            matches!(&error, RuntimeSolveError::CompiledExecution { .. }),
            "{error:?}"
        );
        assert!(
            error
                .to_string()
                .contains("first continuation backend fault")
        );
        assert_eq!(calls, 2);
        assert_eq!(y.map(f64::to_bits), y_before);
        assert_eq!(p.map(f64::to_bits), p_before);
    }
}
