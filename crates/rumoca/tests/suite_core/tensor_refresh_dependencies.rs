//! SPEC_0007 / SOLVE-C56: refresh follows the issued assignment projection.
use rumoca::Compiler;
use rumoca_eval_solve::PreparedComputeBlock;
use rumoca_ir_solve::ProjectionStage;
use rumoca_sim::{SimOptions, lower_dae_for_simulation};
use rumoca_solver::{AlgebraicLinearization, AlgebraicSettle, RuntimeSolveError, SolveRuntime};

fn lower(equations: &str) -> rumoca_ir_solve::SolveModel {
    let source = format!(
        "model SelectedTensor Real x(start=2,fixed=true), a[3], y(start=1); equation {equations} end SelectedTensor;"
    );
    let compiled = Compiler::new()
        .model("SelectedTensor")
        .compile_str(&source, "SelectedTensor.mo")
        .unwrap();
    lower_dae_for_simulation(&compiled.dae, &SimOptions::default()).unwrap()
}

fn projects(plan: &rumoca_ir_solve::RefreshPlan, index: usize) -> bool {
    plan.simultaneous_plan
        .blocks
        .scalar_blocks()
        .iter()
        .any(|block| block.y_indices.contains(&index))
}

#[test]
fn selected_tensor_assignment_does_not_refresh_unrelated_nonlinear_sibling() {
    for (member, values) in [(2, "{y,-x,0}"), (1, "{-x,y,0}")] {
        let model = lower(&format!("der(x)=a[{member}]; a={values}; y*y*y=x;"));
        let names = model
            .problem
            .solver_named_report(0..model.solver_scalar_count())
            .unwrap();
        let y = names.iter().position(|name| name == "y").unwrap();
        let owners = &model.problem.continuous.refresh_owners;
        assert!(projects(owners.algebraic(), y));
        assert!(
            !projects(owners.derivative(), y),
            "the exact a[{member}] assignment must not require its sibling's solve: {values}"
        );
        let runtime = SolveRuntime::new(&model).unwrap();
        let mut guess = vec![-10.; model.solver_scalar_count()];
        let mut output = [0.];
        runtime
            .eval_state_derivatives_with_guess_into(
                0.,
                &[2.],
                &model.parameters,
                &mut guess,
                1e-10,
                20,
                &mut output,
            )
            .unwrap();
        assert_eq!(output, [-2.]);
        assert_eq!(guess[y], -10., "the unused observation is deferred");
        runtime
            .eval_state_jacobian_v_ad_with_guess_into(
                AlgebraicLinearization {
                    t: 0.,
                    params: &model.parameters,
                    settle: AlgebraicSettle {
                        tol: 1e-10,
                        max_iters: 20,
                    },
                },
                &[2.],
                &[1.],
                &mut guess,
                &mut output,
            )
            .unwrap();
        assert_eq!(output, [-1.]);
        guess[y] = 1.;
        runtime
            .refresh_algebraic_and_output_slots(0., &mut guess, &model.parameters, 1e-10, 20)
            .unwrap();
        assert!((guess[y] - 2_f64.cbrt()).abs() < 1e-10);
    }
}

#[test]
fn assignment_coefficients_and_coupled_blocks_retain_their_dependencies() {
    for equations in [
        "der(x)=a[1]; a={y,-x,0}; y*y*y=x;",
        "der(x)=a[2]; a={1,y*x,0}; y*y*y=x;",
        "der(x)=a[2]; a={1,y*a[2]+x,0}; y*y*y=x;",
        "der(x)=a[2]; a={y,a[1]+x,0}; y*y*y=a[2];",
    ] {
        let model = lower(equations);
        let y = model.problem.solver_index("y").unwrap();
        assert!(projects(
            model.problem.continuous.refresh_owners.derivative(),
            y
        ));
    }
}

#[test]
fn full_refresh_reports_the_first_nonfinite_lane_outside_derivative_demand() {
    let source = "
model RefreshFault
  Real x(start = 0, fixed = true);
  output Real f[5];
equation
  for i in 1:4 loop
    f[i] = sqrt(x + 5 - i);
  end for;
  f[5] = exp(x);
  der(x) = -f[1];
end RefreshFault;
";
    let compiled = Compiler::new()
        .model("RefreshFault")
        .compile_str(source, "RefreshFault.mo")
        .unwrap();
    let model = lower_dae_for_simulation(&compiled.dae, &SimOptions::default()).unwrap();
    let problem = &model.problem;
    let continuous = &problem.continuous;
    let affine = continuous
        .algebraic_projection_plan
        .blocks
        .stages()
        .iter()
        .find(|stage| matches!(stage, ProjectionStage::SingletonAffineRun { .. }))
        .unwrap();
    let assignment = affine
        .checked_native_run(&continuous.residual, &problem.solve_layout, &problem.layout)
        .unwrap()
        .unwrap();
    assert_eq!(assignment.target_count(), 4);

    let runtime = SolveRuntime::new(&model).unwrap();
    let mut guess = model.initial_y.to_vec();
    let mut output = [0.0];
    let undemanded = model.problem.solver_index("f[3]").unwrap();
    let untouched = guess[undemanded];
    runtime
        .eval_state_derivatives_with_guess_into(
            0.0,
            &[-2.5],
            &model.parameters,
            &mut guess,
            1e-10,
            20,
            &mut output,
        )
        .unwrap();
    assert_eq!(output, [-1.5_f64.sqrt()]);
    runtime
        .eval_state_jacobian_v_ad_with_guess_into(
            AlgebraicLinearization {
                t: 0.0,
                params: &model.parameters,
                settle: AlgebraicSettle {
                    tol: 1e-10,
                    max_iters: 20,
                },
            },
            &[-2.5],
            &[1.0],
            &mut guess,
            &mut output,
        )
        .unwrap();
    assert_eq!(output, [-0.5 / 1.5_f64.sqrt()]);
    assert_eq!(guess[undemanded], untouched);

    let kernel = PreparedComputeBlock::new(assignment.value_kernel()).unwrap();
    let mut values = [0.0; 4];
    kernel
        .eval_with_context(
            &guess,
            &model.parameters,
            0.0,
            runtime.row_eval_context(),
            &mut values,
        )
        .unwrap();
    assert_eq!(values[..2], [1.5_f64.sqrt(), 0.5_f64.sqrt()]);
    assert!(values[2..].iter().all(|value| value.is_nan()));

    let before = guess.clone();
    let fault = runtime
        .refresh_algebraic_and_output_slots(0.0, &mut guess, &model.parameters, 1e-10, 20)
        .unwrap_err();
    let visible = model.visible_projection();
    let expected_span = visible
        .metadata(visible.index("f[3]").unwrap())
        .unwrap()
        .source_span;
    assert!(
        matches!(
            fault,
            RuntimeSolveError::NonFiniteValue { ref name, kind: "NaN", span: Some(span) }
                if name == "f[3]" && span == expected_span
        ),
        "{fault:?}"
    );
    assert_eq!(guess, before);
}
