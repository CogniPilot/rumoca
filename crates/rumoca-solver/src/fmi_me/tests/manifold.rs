use super::*;

fn constrained_state_with_nonlinear_output(target: f64) -> solve::SolveModel {
    use solve::LinearOp::{Binary, Const, LoadSeed, LoadY, StoreOutput};
    let mut model = nonlinear_right_limit_seed_model();
    model.problem.continuous.derivative_rhs = solve::ComputeBlock::from_scalar_program_block(
        zero_derivative("fmi_me_constrained_stationary_state.mo"),
    );
    model.artifacts.continuous.full_jacobian_v =
        zero_derivative("fmi_me_constrained_stationary_jacobian.mo");
    model.problem.continuous.manifold_residual =
        solve::ComputeBlock::from_scalar_program_block(block(
            vec![vec![
                LoadY { dst: 0, index: 0 },
                Const {
                    dst: 1,
                    value: target,
                },
                Binary {
                    dst: 2,
                    op: solve::BinaryOp::Sub,
                    lhs: 0,
                    rhs: 1,
                },
                StoreOutput { src: 2 },
            ]],
            "fmi_me_constrained_state.mo",
        ));
    model.artifacts.continuous.manifold_jacobian_v =
        solve::ComputeBlock::from_scalar_program_block(block(
            vec![vec![LoadSeed { dst: 0, index: 0 }, StoreOutput { src: 0 }]],
            "fmi_me_constrained_state_jacobian.mo",
        ))
        .into();
    model.problem.continuous.manifold_projection_plan = solve::AlgebraicProjectionPlan {
        blocks: (vec![solve::AlgebraicProjectionBlock {
            rows: vec![0],
            y_indices: vec![0],
            tearing: None,
            alternate_charts: Vec::new(),
        }])
        .into(),
    };
    crate::test_fixtures::derive_structural_artifacts(&mut model);
    model
}

#[test]
fn state_constraint_is_projected_before_evaluating_its_algebraic_output() {
    // x = 4, der(x) = 0, a*a = x. An off-manifold x = -1 has no real a,
    // although the projected state and its output are well-defined.
    let mut kernel = instantiate(&constrained_state_with_nonlinear_output(4.0));
    let mut state = [-1.0];
    assert!(
        kernel
            .project_continuous_states(&mut state)
            .expect("state-only projection")
    );
    assert!((state[0] - 4.0).abs() < 1e-10);
    kernel
        .set_continuous_states(&state)
        .expect("projected state");
    let observation = kernel.observe().expect("output at the corrected state");
    assert!((observation.solver_y[1] - 2.0).abs() < 1e-10);
}

#[test]
fn state_projection_does_not_hide_an_invalid_algebraic_output() {
    let mut kernel = instantiate(&constrained_state_with_nonlinear_output(-1.0));
    let mut state = [4.0];
    assert!(
        kernel
            .project_continuous_states(&mut state)
            .expect("state-only projection")
    );
    assert!((state[0] + 1.0).abs() < 1e-10);
    kernel
        .set_continuous_states(&state)
        .expect("projected state");
    assert!(
        kernel.observe().is_err(),
        "a*a = -1 remains an invalid observation"
    );
}

#[test]
fn a_manifold_program_cannot_consume_an_algebraic_warm_start() {
    let mut model = constrained_state_with_nonlinear_output(4.0);
    model.problem.continuous.manifold_residual =
        solve::ComputeBlock::from_scalar_program_block(block(
            vec![vec![
                solve::LinearOp::LoadY { dst: 0, index: 1 },
                solve::LinearOp::StoreOutput { src: 0 },
            ]],
            "fmi_me_invalid_algebraic_manifold.mo",
        ));
    let mut kernel = instantiate(&model);
    let mut state = [4.0];
    let error = kernel
        .project_continuous_states(&mut state)
        .expect_err("non-state dependency");
    assert_eq!(error.stage(), Some(MeStage::ManifoldProjection));
    let expected = rumoca_eval_solve::EvalSolveError::MissingInput {
        vector: "y",
        index: 1,
        len: 1,
        span: None,
    }
    .to_string();
    assert!(matches!(error.into_kind(), MeError::Evaluation { message } if message == expected));
    assert_eq!(state, [4.0], "failed projection preserves the input state");
}

/// `x` drifts off its manifold `x = 4` by more than the projection residual
/// tolerance (1e-10) but less than the component's runtime
/// tolerance (1e-6), so every accepted endpoint keeps its native state while an
/// off-point projection would still move it. The indicator
/// `x - 4 - 2e-9` crosses once on that native trajectory (near t = 0.04).
fn sub_tolerance_drift_across_a_manifold_root() -> solve::SolveModel {
    use solve::LinearOp::{Binary, Const, LoadY, StoreOutput};
    let mut model = constrained_state_with_nonlinear_output(4.0);
    model.problem.continuous.derivative_rhs =
        solve::ComputeBlock::from_scalar_program_block(block(
            vec![vec![
                Const {
                    dst: 0,
                    value: 5.0e-8,
                },
                StoreOutput { src: 0 },
            ]],
            "fmi_me_sub_tolerance_drift.mo",
        ));
    model.problem.events.root_conditions = block(
        vec![vec![
            LoadY { dst: 0, index: 0 },
            Const {
                dst: 1,
                value: 4.0 + 2.0e-9,
            },
            Binary {
                dst: 2,
                op: solve::BinaryOp::Sub,
                lhs: 0,
                rhs: 1,
            },
            StoreOutput { src: 2 },
        ]],
        "fmi_me_manifold_root.mo",
    );
    crate::test_fixtures::derive_structural_artifacts(&mut model);
    refresh_owned(model)
}

#[test]
fn retained_indicators_are_judged_at_the_point_the_scan_reads() {
    use super::super::integrator::conformance::{HermiteStepIntegrator, SamplerQuality};
    use super::super::session::{MeOutputCursor, MeSessionOptions, MeSessionOptionsInput};
    use crate::runtime::hotpath_stats;

    let model = sub_tolerance_drift_across_a_manifold_root();
    // A simulation-sized runtime tolerance, as an rtol of 1e-6 gives the component.
    let config = MeInstanceConfig::new("fmi-me-session", 1.0e-6, 0.0, 1.0)
        .expect("fixture instance configuration constructs");
    let mut retained =
        MeRetainedComponent::instantiate(MeModelSource::fixture(&model), &config, None)
            .expect("the drifting fixture instantiates");
    let options = MeSessionOptions::new(MeSessionOptionsInput {
        start_time: 0.0,
        stop_time: Some(0.5),
        relative_tolerance: 1.0e-8,
        absolute_tolerance: 1.0e-8,
        output_interval: 0.1,
        root_scan_resolution: 0.05,
        root_location_tolerance: 1.0e-10,
        max_wall_seconds: None,
        records_trace: false,
    })
    .expect("the fixture options are admissible");
    let host = retained.lease(options).expect("the sole lease is granted");
    let state_count = host.state_count();
    let mut session = host
        .into_session(Some(Box::new(HermiteStepIntegrator::new(
            state_count,
            SamplerQuality::Native,
        ))))
        .expect("a state-carrying plugin is admitted");
    let mut cursor = MeOutputCursor::new(
        (0..=5)
            .map(|tenth| f64::from(tenth) / 10.0)
            .collect::<Vec<_>>(),
    )
    .expect("the output schedule is sorted and unique");

    hotpath_stats::reset();
    for tenth in 1..=5 {
        session
            .advance_to(f64::from(tenth) / 10.0, &mut cursor)
            .expect("the session reaches each boundary");
    }
    // The native trajectory crosses once. A retained left value judged at a
    // re-projected point (x = 4, indicator -2e-9) disagrees with the native
    // point every scan starts from, which would report a crossing per step.
    assert_eq!(hotpath_stats::snapshot().root_hits, 1);
}
