/// End-to-end test: compile an ODE via MLIR, integrate with a simple
/// fixed-step Euler loop, and verify numerics against the analytical solution.
///
/// Model: der(x) = -x   with   x(0) = 1
/// Analytical: x(t) = exp(-t)
use rumoca_exec_mlir::{MlirError, build_ode_model};

use super::super::fixture as integrate_fixture;
use super::super::fixture::spb;
use super::super::support;

fn decay_solve_layout() -> rumoca_ir_solve::SolveLayout {
    use rumoca_ir_solve::SolveLayout;

    SolveLayout {
        variable_declarations: Vec::new(),
        variable_storage_runs: Vec::new(),
        state_scalar_count: 1,
        algebraic_scalar_count: 0,
        output_scalar_count: 0,
        parameter_count: 0,
        compiled_parameter_len: 0,
        input_scalar_names: Default::default(),
        discrete_real_scalar_names: Vec::new(),
        discrete_valued_scalar_names: Vec::new(),
        relation_memory_parameter_indices: Vec::new(),
        initial_event_parameter_index: None,
        initial_homotopy_parameter_index: None,
        terminal_event_parameter_index: None,
        pre_param_bindings: Vec::new(),
    }
}

/// Build a `SolveModel` for `xdot = -y[0]` (exponential decay) directly
/// from solve-IR rows, mirroring the rk45 test helper pattern.
fn decay_model() -> rumoca_ir_solve::SolveModel {
    use rumoca_ir_solve::{
        ComputeBlock, ContinuousSolveSystem, DiscreteSolveSystem, InitializationSolveSystem,
        LinearOp, ScalarProgramBlock, SolveClockPartition, SolveEventPartition, SolveProblem,
        UnaryOp,
    };

    // xdot = -y[0]
    let rhs_rows = vec![vec![
        LinearOp::LoadY { dst: 0, index: 0 },
        LinearOp::Unary {
            dst: 1,
            op: UnaryOp::Neg,
            arg: 0,
        },
        LinearOp::StoreOutput { src: 1 },
    ]];

    let zero_block = ComputeBlock::from_scalar_program_block(spb(
        vec![vec![
            LinearOp::Const { dst: 0, value: 0.0 },
            LinearOp::StoreOutput { src: 0 },
        ]],
        "integrate_zero_block.mo",
    ));
    let zero_rb = spb(
        vec![vec![
            LinearOp::Const { dst: 0, value: 0.0 },
            LinearOp::StoreOutput { src: 0 },
        ]],
        "integrate_zero_row.mo",
    );

    let implicit_rhs_cb =
        ComputeBlock::from_scalar_program_block(spb(rhs_rows.clone(), "integrate_implicit.mo"));
    let derivative_rhs_cb =
        ComputeBlock::from_scalar_program_block(spb(rhs_rows.clone(), "integrate_derivative.mo"));

    let mut model = integrate_fixture::with_visible_expressions(
        rumoca_ir_solve::SolveModel {
            problem: SolveProblem {
                schema_version: rumoca_ir_solve::SOLVE_SCHEMA_VERSION,
                cartesian_pairs: None,
                mechanical_step: None,
                layout: integrate_fixture::named_y_layout(
                    rumoca_ir_solve::VarLayout::from_parts(Default::default(), 1, 1),
                    vec!["x".into()],
                ),
                continuous: ContinuousSolveSystem {
                    implicit_rhs: implicit_rhs_cb,
                    implicit_row_targets: (vec![Some(rumoca_ir_solve::scalar_slot_y(0))]).into(),
                    residual: ComputeBlock::from_scalar_program_block(spb(
                        rhs_rows,
                        "integrate_residual.mo",
                    )),
                    derivative_rhs: derivative_rhs_cb,
                    algebraic_projection_plan: rumoca_ir_solve::AlgebraicProjectionPlan::default(),
                    manifold_residual: ComputeBlock::default(),
                    manifold_projection_plan: rumoca_ir_solve::AlgebraicProjectionPlan::default(),
                    // Not an authored field: the refresh owners are derived from
                    // the finished problem below, so the literal only reserves the
                    // slot Solve lowering fills.
                    refresh_owners: rumoca_ir_solve::ContinuousRefreshOwners::default(),
                    reduced_chart_set: rumoca_ir_solve::ReducedChartSet::default(),
                    unlocalizable_guards: Vec::new(),
                },
                initialization: InitializationSolveSystem::construct(
                    rumoca_ir_solve::InitializationSystemInput {
                        residual: ComputeBlock::from_scalar_program_block(zero_rb.clone()),
                        row_roles: vec![
                            rumoca_ir_solve::InitializationRowRole::SurplusCheck;
                            zero_rb.len()
                        ],
                        ..Default::default()
                    },
                )
                .expect("initialization fixture has one checked owner per coordinate"),
                // `der(x) = -x` owns no discrete variable, so the discrete system
                // is empty. A one-row RHS with no update target would claim a
                // discrete program that assigns nothing.
                discrete: DiscreteSolveSystem::default(),
                events: SolveEventPartition::default(),
                clocks: SolveClockPartition::default(),
                solve_layout: decay_solve_layout(),
            },
            pure_calls: rumoca_ir_solve::SolvePureCallTable::default(),
            artifacts: rumoca_ir_solve::SolveArtifacts {
                discrete: Default::default(),
                continuous: rumoca_ir_solve::ContinuousSolveArtifacts {
                    structural: rumoca_ir_solve::ContinuousStructuralArtifacts::default(),
                    mass_matrix: rumoca_ir_solve::MassMatrix::Identity,
                    implicit_jacobian_v: zero_block,
                    implicit_jacobian_v_scalar: zero_rb.clone(),
                    manifold_jacobian_v: ComputeBlock::default(),
                    full_jacobian_v: zero_rb.clone(),
                },
                ..Default::default()
            },
            visible_projection: Default::default(),
            initial_y: vec![1.0].into(),
            solver_nominals: vec![1.0],
            parameters: Default::default(),
            external_tables: rumoca_ir_solve::ExternalTables::default(),
        },
        vec!["x".to_string()],
        ScalarProgramBlock::default(),
        Vec::new(),
    );
    issue_refresh_owners(&mut model);
    model
}

/// Issue the checked continuous refresh owners of a finished fixture problem.
///
/// Solve lowering issues them from the whole problem once it is complete
/// (`rumoca-phase-solve/src/lower.rs`), and every runtime fixture in the
/// workspace re-derives them the same way rather than hand-writing plans, so a
/// fixture can never carry a refresh inventory the real pipeline would not
/// produce for the same problem.
fn issue_refresh_owners(model: &mut rumoca_ir_solve::SolveModel) {
    model.problem.continuous.refresh_owners =
        rumoca_eval_solve::refresh_plan::build_continuous_refresh_owners(&mut model.problem)
            .expect("fixture problem issues checked continuous refresh owners");
}

#[test]
fn mlir_euler_decay_matches_analytical() {
    let model = decay_model();

    let compiled = match build_ode_model(&model, "decay") {
        Ok(c) => c,
        Err(MlirError::ToolNotFound { tool, .. }) => {
            support::missing_cpu_tool(tool);
            return;
        }
        Err(e) => panic!("compile failed: {e}"),
    };

    // Fixed-step forward Euler: x += dt * xdot
    let dt = 1e-3f64;
    let t_end = 1.0f64;
    let steps = (t_end / dt).round() as usize;

    let mut y = compiled.initial_y.to_vec();
    let mut t = 0.0f64;

    for _ in 0..steps {
        let xdot = compiled.eval_state_derivatives(t, &y).expect("eval failed");
        for (yi, di) in y.iter_mut().zip(&xdot) {
            *yi += dt * di;
        }
        t += dt;
    }

    let analytical = (-t_end).exp(); // x(1) = exp(-1) ≈ 0.3679
    let error = (y[0] - analytical).abs();

    // Forward Euler with dt=1e-3 gives ~O(dt) error ≈ 5e-4
    assert!(
        error < 1e-3,
        "MLIR Euler decay: got x(1)={:.6}, expected {:.6}, error={:.2e}",
        y[0],
        analytical,
        error
    );
}

#[test]
fn mlir_derivatives_match_analytical_at_multiple_points() {
    let model = decay_model();

    let compiled = match build_ode_model(&model, "decay_pts") {
        Ok(c) => c,
        Err(MlirError::ToolNotFound { tool, .. }) => {
            support::missing_cpu_tool(tool);
            return;
        }
        Err(e) => panic!("compile failed: {e}"),
    };

    // For der(x) = -x: xdot should equal -x at each point
    for &x_val in &[0.0, 0.5, 1.0, -1.5, 2.75] {
        let y = [x_val];
        let xdot = compiled
            .eval_state_derivatives(0.0, &y)
            .expect("eval failed");
        let expected = -x_val;
        assert!(
            (xdot[0] - expected).abs() < 1e-12,
            "at x={x_val}: xdot={} expected {expected}",
            xdot[0]
        );
    }
}

#[test]
fn cuda_models_reuse_parameters_across_state_and_time_changes() {
    use rumoca_exec_mlir::{
        MlirBackendOptions, MlirTarget, build_cuda_ode_model, compile_to_gpu_blob,
    };
    use rumoca_ir_solve::{
        BinaryOp, ComputeBlock, LinearOp, SolveProblem, VarLayout, scalar_slot_p, scalar_slot_y,
    };
    let mut model = decay_model();
    let row = vec![
        LinearOp::LoadY { dst: 0, index: 0 },
        LinearOp::LoadP { dst: 1, index: 0 },
        LinearOp::Binary {
            dst: 2,
            op: BinaryOp::Mul,
            lhs: 0,
            rhs: 1,
        },
        LinearOp::LoadTime { dst: 3 },
        LinearOp::Binary {
            dst: 4,
            op: BinaryOp::Add,
            lhs: 2,
            rhs: 3,
        },
        LinearOp::StoreOutput { src: 4 },
    ];
    model.problem = SolveProblem::with_derivative_rhs(
        ComputeBlock::from_scalar_program_block(spb(vec![row], "scalar_gain.mo")),
        VarLayout::from_parts(
            [
                ("x".into(), scalar_slot_y(0)),
                ("gain".into(), scalar_slot_p(0)),
            ]
            .into_iter()
            .collect(),
            1,
            1,
        ),
    )
    .unwrap();
    model.artifacts = rumoca_eval_solve::artifacts::lower_solve_artifacts(&model.problem).unwrap();
    let opts = MlirBackendOptions {
        target: MlirTarget::GpuCuda,
        ..Default::default()
    };
    let mut make = |gain| {
        model.parameters = vec![gain].into();
        let blob = compile_to_gpu_blob(&model.problem, &model.artifacts, "gain", &opts)?;
        build_cuda_ode_model(blob, &model)
    };
    let a = match make(2.0) {
        Ok(a) => a,
        Err(MlirError::ToolNotFound { tool, .. }) => {
            eprintln!("SKIP: {tool} unavailable");
            return;
        }
        Err(MlirError::ToolFailed {
            tool: "cuInit",
            code: 100,
            ..
        }) => {
            eprintln!("SKIP: no CUDA device");
            return;
        }
        Err(err) => panic!("{err}"),
    };
    let b = make(-3.0).unwrap();
    for i in 1..=8 {
        let t = i as f64 * 0.25;
        let y = [i as f64 + 1.0];
        assert_eq!(a.eval_state_derivatives(t, &y).unwrap(), [2.0 * y[0] + t]);
        assert_eq!(b.eval_state_derivatives(t, &y).unwrap(), [-3.0 * y[0] + t]);
    }
    drop(b);
    assert!(a.eval_state_derivatives(0.0, &[]).is_err());
    assert_eq!(a.eval_state_derivatives(1.0, &[2.0]).unwrap(), [5.0]);
}
