//! The decay ODE `der(x) = -x`, `x(0) = 1` as a Solve model, shared by the
//! CPU integration tests and the CUDA model tests.

use super::fixture as integrate_fixture;
use super::fixture::spb;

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
pub(crate) fn decay_model() -> rumoca_ir_solve::SolveModel {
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
                row_arithmetic: rumoca_ir_solve::SolveArithmeticProfile::BINARY64,
                solve_layout: decay_solve_layout(),
            },
            pure_calls: rumoca_ir_solve::SolvePureCallTable::default(),
            artifacts: rumoca_ir_solve::SolveArtifacts {
                discrete: Default::default(),
                continuous: rumoca_ir_solve::ContinuousSolveArtifacts {
                    structural: rumoca_ir_solve::ContinuousStructuralArtifacts::default(),
                    mass_matrix: rumoca_ir_solve::MassMatrix::Identity,
                    implicit_jacobian_v: zero_block.into(),
                    implicit_jacobian_v_scalar: zero_rb.clone(),
                    manifold_jacobian_v: ComputeBlock::default().into(),
                    compact_full_jacobian_v: None,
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
