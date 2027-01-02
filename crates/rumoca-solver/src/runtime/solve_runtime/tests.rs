//! Runtime projection and event regression tests.
mod fixture_owners;
pub(super) use fixture_owners::{
    install_mock_initial_jacobian, install_mock_initial_primal, install_mock_jacobian,
    install_mock_primal, prepare_mock_jacobian, prepare_mock_primal, reset_mock_jacobian,
};

mod admitted_errors;
mod backend_capabilities;
mod compact_owner_preparation;
mod complete_derivative;
mod execution_owner_queries;
mod lifecycle_preparation;
mod mixed_seed_schedules;
mod native_manifold;
mod native_projection_residual;
mod reverse_preparation;
mod root_remainders;
mod seed_linearization;
mod selected_preparation;
mod state_jacobian_memo;
mod state_jacobian_pattern;
mod target_queries;
mod torn_preparation;
mod torn_tangent_failures;

use super::*;
use rumoca_eval_solve::refresh_plan::{
    build_algebraic_refresh_plan, build_derivative_refresh_plan,
};

fn valid_algebraic_refresh_plan(
    model: &solve::SolveModel,
    block: &PreparedScalarProgramBlock,
) -> solve::RefreshPlan {
    match build_algebraic_refresh_plan(&model.problem, block) {
        Ok(plan) => plan,
        Err(error) => panic!("valid algebraic refresh plan should build: {error}"),
    }
}

fn test_span(name: &'static str) -> rumoca_core::Span {
    rumoca_core::Span::from_offsets(rumoca_core::SourceId::from_source_name(name), 1, 2)
}

fn spanned_block(rows: Vec<Vec<solve::LinearOp>>, name: &'static str) -> solve::ScalarProgramBlock {
    solve::ScalarProgramBlock::with_source_span(
        rows,
        test_span(name)
            .require_provenance("solve-runtime fixture")
            .expect("fixture span is source-backed"),
    )
    .expect("fixture program is computable")
}

fn mirror_scalar_implicit_jvp(model: &mut solve::SolveModel) {
    model.artifacts.continuous.implicit_jacobian_v =
        solve::ComputeBlock::from_scalar_program_block(
            model
                .artifacts
                .continuous
                .implicit_jacobian_v_scalar
                .clone(),
        )
        .into();
}

/// A fixture's explicitly declared affine derivative; this does not inspect
/// or differentiate a primal program.
pub(super) fn affine_seed_row(terms: &[(usize, f64)]) -> Vec<solve::LinearOp> {
    use solve::LinearOp::{Binary, Const, LoadSeed, StoreOutput};
    let mut ops = vec![Const { dst: 0, value: 0.0 }];
    for &(index, coefficient) in terms {
        ops.extend([
            LoadSeed { dst: 1, index },
            Const {
                dst: 2,
                value: coefficient,
            },
            Binary {
                dst: 3,
                op: solve::BinaryOp::Mul,
                lhs: 1,
                rhs: 2,
            },
            Binary {
                dst: 0,
                op: solve::BinaryOp::Add,
                lhs: 0,
                rhs: 3,
            },
        ]);
    }
    ops.push(StoreOutput { src: 0 });
    ops
}

pub(super) fn set_test_implicit_jvp(
    model: &mut solve::SolveModel,
    rows: Vec<Vec<solve::LinearOp>>,
    name: &'static str,
) {
    model.artifacts.continuous.implicit_jacobian_v_scalar = spanned_block(rows, name);
    mirror_scalar_implicit_jvp(model);
}

use crate::test_fixtures::derive_structural_artifacts as derive_test_structural_artifacts;

fn set_complete_test_projection_plan(model: &mut solve::SolveModel) {
    let state_count = model.state_scalar_count();
    let solver_count = model.solver_scalar_count();
    let rows = (state_count..solver_count).collect::<Vec<_>>();
    model.problem.continuous.algebraic_projection_plan = if rows.is_empty() {
        solve::AlgebraicProjectionPlan::default()
    } else {
        solve::AlgebraicProjectionPlan {
            blocks: (vec![solve::AlgebraicProjectionBlock {
                y_indices: rows.clone(),
                rows,
                tearing: None,
                alternate_charts: Vec::new(),
            }])
            .into(),
        }
    };
}

fn set_causal_test_projection_plan(model: &mut solve::SolveModel) {
    let state_count = model.state_scalar_count();
    let solver_count = model.solver_scalar_count();
    model.problem.continuous.algebraic_projection_plan = solve::AlgebraicProjectionPlan {
        blocks: ((state_count..solver_count)
            .map(|index| solve::AlgebraicProjectionBlock {
                rows: vec![index],
                y_indices: vec![index],
                tearing: None,
                alternate_charts: Vec::new(),
            })
            .collect::<Vec<_>>())
        .into(),
    };
}

pub(super) fn warm_start_test_model() -> solve::SolveModel {
    let mut model = solve::SolveModel {
        problem: solve::SolveProblem {
            layout: crate::fixture_layout::named_y_layout(
                rumoca_ir_solve::VarLayout::from_parts(Default::default(), 0, 0),
                vec!["x".to_string(), "z".to_string()],
            ),
            solve_layout: solve::SolveLayout {
                state_scalar_count: 1,
                algebraic_scalar_count: 1,
                ..Default::default()
            },
            continuous: solve::ContinuousSolveSystem {
                implicit_rhs: solve::ComputeBlock::from_scalar_program_block(spanned_block(
                    vec![
                        derivative_placeholder_row(0),
                        shifted_variable_residual_row(1, 0.0),
                    ],
                    "solver_y_warm_start.mo",
                )),
                implicit_row_targets: (vec![
                    Some(solve::scalar_slot_y(0)),
                    Some(solve::scalar_slot_y(1)),
                ])
                .into(),
                derivative_rhs: solve::ComputeBlock::from_scalar_program_block(spanned_block(
                    vec![derivative_placeholder_row(0)],
                    "solver_y_warm_start_derivative.mo",
                )),
                ..Default::default()
            },
            ..Default::default()
        },
        initial_y: vec![1.0, 2.0].into(),
        ..Default::default()
    };
    set_test_implicit_jvp(
        &mut model,
        vec![
            vec![
                solve::LinearOp::LoadSeed { dst: 0, index: 0 },
                solve::LinearOp::StoreOutput { src: 0 },
            ],
            vec![
                solve::LinearOp::LoadSeed { dst: 0, index: 1 },
                solve::LinearOp::StoreOutput { src: 0 },
            ],
        ],
        "solver_y_warm_start_jvp.mo",
    );
    model.artifacts.continuous.full_jacobian_v = spanned_block(
        vec![affine_seed_row(&[(0, 1.0)])],
        "solver_y_warm_start_derivative_jvp.mo",
    );
    set_complete_test_projection_plan(&mut model);
    derive_test_structural_artifacts(&mut model);
    model
}

#[test]
fn solver_y_warm_start_preserves_algebraic_guess() {
    let model = warm_start_test_model();
    let runtime = SolveRuntime::new_fixture(&model).expect("valid runtime should prepare");
    let mut solver_y = vec![10.0, 42.0];

    runtime
        .scalar_execution()
        .unwrap()
        .update_solver_y_guess_from_state(&mut solver_y, &[3.0])
        .expect("state update should preserve a compatible algebraic guess");

    assert_eq!(solver_y, vec![3.0, 42.0]);
}

#[test]
fn row_eval_context_carries_the_model_pure_call_table() {
    let model = warm_start_test_model();
    let runtime = SolveRuntime::new_fixture(&model).expect("valid runtime should prepare");

    let context = runtime.row_eval_context();
    let table = context
        .pure_calls
        .expect("every runtime row must inherit its model-owned pure-call table");

    assert!(std::ptr::eq(table, &runtime.model.pure_calls));
}

#[test]
fn solver_y_warm_start_rejects_layout_mismatch() {
    let model = warm_start_test_model();
    let runtime = SolveRuntime::new_fixture(&model).expect("valid runtime should prepare");
    let mut solver_y = vec![9.0];

    let error = runtime
        .scalar_execution()
        .unwrap()
        .update_solver_y_guess_from_state(&mut solver_y, &[3.0])
        .expect_err("an established warm start must match the Solve-IR layout");

    assert!(error.to_string().contains("expected 2, got 1"));
    assert_eq!(solver_y, vec![9.0]);
}

#[test]
fn runtime_new_reports_invalid_native_stride_metadata() {
    let span =
        rumoca_core::Span::from_offsets(rumoca_core::SourceId::from_source_name("bad.mo"), 3, 8);
    let domain = rumoca_core::StructuredIndexDomain {
        binders: vec![rumoca_core::StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "i".to_string(),
            lower: 1,
            upper: 1,
            step: 1,
        }],
    };
    let block = solve::ComputeBlock {
        nodes: vec![solve::ComputeNode::Map {
            domain: domain.clone(),
            output_map: solve::TensorOutputMap::dense_contiguous(0, &domain)
                .expect("valid dense output map"),
            base_ops: vec![
                solve::LinearOp::Const { dst: 0, value: 1.0 },
                solve::LinearOp::StoreOutput { src: 0 },
            ],
            load_strides: vec![solve::AffineStencilLoadStride {
                op_position: 99,
                terms: Vec::new(),
            }],
            const_strides: Vec::new(),
            metadata: solve::TensorNodeMetadata::default(),
            span,
        }],
    };
    let model = solve::SolveModel {
        problem: solve::SolveProblem {
            continuous: solve::ContinuousSolveSystem {
                implicit_rhs: block,
                ..Default::default()
            },
            ..Default::default()
        },
        ..Default::default()
    };

    let error = match SolveRuntime::new_fixture(&model) {
        Ok(_) => panic!("invalid native stride metadata should fail runtime preparation"),
        Err(error) => error,
    };
    assert!(
        error
            .to_string()
            .contains("load stride at op 99 of 2 targets missing op"),
        "error should explain invalid native metadata: {error}"
    );
    assert_eq!(error.source_span(), Some(span));
}

mod coupled_event_newton;
mod event_iteration;
#[test]
fn derivative_refresh_keeps_coupled_dependency_block_but_drops_unrelated_output() {
    let model = solve::SolveModel {
        problem: solve::SolveProblem {
            layout: crate::fixture_layout::named_y_layout(
                rumoca_ir_solve::VarLayout::from_parts(Default::default(), 0, 0),
                vec![
                    "x".to_string(),
                    "a".to_string(),
                    "b".to_string(),
                    "unrelated".to_string(),
                ],
            ),
            solve_layout: solve::SolveLayout {
                state_scalar_count: 1,
                algebraic_scalar_count: 2,
                output_scalar_count: 1,
                ..Default::default()
            },
            continuous: solve::ContinuousSolveSystem {
                implicit_rhs: solve::ComputeBlock::from_scalar_program_block(spanned_block(
                    vec![
                        derivative_placeholder_row(0),
                        add_assignment_residual_row(1, 2, 1.0),
                        scale_assignment_residual_row(2, 0, 2.0),
                        scale_assignment_residual_row(3, 0, 3.0),
                    ],
                    "derivative_dependency_slice.mo",
                )),
                implicit_row_targets: (0..4)
                    .map(|index| Some(solve::scalar_slot_y(index)))
                    .collect::<Vec<_>>()
                    .into(),
                algebraic_projection_plan: solve::AlgebraicProjectionPlan {
                    blocks: (vec![
                        solve::AlgebraicProjectionBlock {
                            rows: vec![1, 2],
                            y_indices: vec![1, 2],
                            tearing: None,
                            alternate_charts: Vec::new(),
                        },
                        solve::AlgebraicProjectionBlock {
                            rows: vec![3],
                            y_indices: vec![3],
                            tearing: None,
                            alternate_charts: Vec::new(),
                        },
                    ])
                    .into(),
                },
                ..Default::default()
            },
            ..Default::default()
        },
        initial_y: vec![0.0; 4].into(),
        ..Default::default()
    };
    let implicit =
        PreparedScalarProgramBlock::from_compute_block(&model.problem.continuous.implicit_rhs)
            .expect("implicit block should prepare");
    let full = valid_algebraic_refresh_plan(&model, &implicit);
    let derivative = spanned_block(
        vec![derivative_placeholder_row(1)],
        "derivative_dependency_slice_rhs.mo",
    );

    let plan = build_derivative_refresh_plan(&model.problem, &derivative, &implicit, &full)
        .expect("dependency refresh should retain complete coupled blocks");

    assert_eq!(
        plan.rows
            .iter()
            .map(|row| row.target_index())
            .collect::<Vec<_>>(),
        vec![2, 1]
    );
    assert!(!plan.causal_solution_certified);
    assert_eq!(plan.simultaneous_plan.blocks.len(), 1);
    assert_eq!(plan.simultaneous_block_indices, vec![0]);
    assert_eq!(
        plan.simultaneous_plan.blocks.scalar_blocks()[0].rows,
        vec![1, 2]
    );
    assert_eq!(
        plan.simultaneous_plan.blocks.scalar_blocks()[0].y_indices,
        vec![1, 2]
    );
}

#[test]
fn refresh_plan_owners_bind_the_continuous_row_targets() {
    let blocks: solve::ProjectionBlocks = vec![solve::AlgebraicProjectionBlock {
        rows: vec![1],
        y_indices: vec![1],
        tearing: None,
        alternate_charts: Vec::new(),
    }]
    .into();
    let model = solve::SolveModel {
        problem: solve::SolveProblem {
            layout: crate::fixture_layout::named_y_layout(
                rumoca_ir_solve::VarLayout::from_parts(Default::default(), 0, 0),
                vec!["x".to_string(), "a".to_string()],
            ),
            solve_layout: solve::SolveLayout {
                state_scalar_count: 1,
                algebraic_scalar_count: 1,
                ..Default::default()
            },
            continuous: solve::ContinuousSolveSystem {
                implicit_rhs: solve::ComputeBlock::from_scalar_program_block(spanned_block(
                    vec![
                        derivative_placeholder_row(0),
                        nonlinear_target_residual_row(1, 0),
                    ],
                    "refresh_owner_targets.mo",
                )),
                implicit_row_targets: solve::ImplicitRowTargets::from_projection(&blocks),
                algebraic_projection_plan: solve::AlgebraicProjectionPlan { blocks },
                ..Default::default()
            },
            ..Default::default()
        },
        initial_y: vec![1.0, 1.0].into(),
        ..Default::default()
    };
    let implicit =
        PreparedScalarProgramBlock::from_compute_block(&model.problem.continuous.implicit_rhs)
            .expect("implicit block should prepare");
    let full = valid_algebraic_refresh_plan(&model, &implicit);
    let derivative = spanned_block(vec![derivative_placeholder_row(1)], "refresh_owner_rhs.mo");
    let plan = build_derivative_refresh_plan(&model.problem, &derivative, &implicit, &full)
        .expect("an unproved owner retains residual projection");
    let targets = &model.problem.continuous.implicit_row_targets;
    assert!(!plan.causal_solution_certified);
    // Uncertified, the value owner is the simultaneous owner itself.
    assert!(
        plan.value_projection_plan
            .blocks
            .shares_stage_owner(&plan.simultaneous_plan.blocks)
    );
    let stage_plans = projection_stage_plans(&plan);
    assert!(
        !stage_plans.is_empty(),
        "the unproved owner retains a projection stage"
    );
    for owner in [&plan.value_projection_plan, &plan.simultaneous_plan]
        .into_iter()
        .chain(stage_plans)
        .chain([&full.value_projection_plan, &full.simultaneous_plan])
    {
        assert_owner_binds_continuous_targets(owner, targets);
    }
    // A decoded plan rebinds against decoded targets, never the originals' receipts.
    let decoded: solve::RefreshPlan =
        serde_json::from_str(&serde_json::to_string(&plan).unwrap()).unwrap();
    let block = &decoded.value_projection_plan.blocks.scalar_blocks()[0];
    assert!(
        plan.value_projection_plan
            .blocks
            .bound_row_targets(block, targets)
            .is_none()
    );
    assert_eq!(
        decoded
            .value_projection_plan
            .blocks
            .bound_row_targets(block, targets)
            .unwrap(),
        [targets.target_at(1)]
    );
}

fn projection_stage_plans(plan: &solve::RefreshPlan) -> Vec<&solve::AlgebraicProjectionPlan> {
    plan.value_stages
        .iter()
        .filter_map(|stage| match stage {
            solve::RefreshStage::ProjectionBlock { plan, .. } => Some(plan),
            _ => None,
        })
        .collect()
}

/// Every block of a nonempty `owner` binds the targets `target_at` gives.
fn assert_owner_binds_continuous_targets(
    owner: &solve::AlgebraicProjectionPlan,
    targets: &solve::ImplicitRowTargets,
) {
    let blocks = owner.blocks.scalar_blocks();
    assert!(!blocks.is_empty(), "the owner holds blocks to bind");
    for block in blocks {
        let bound = owner
            .blocks
            .bound_row_targets(block, targets)
            .expect("every refresh-plan owner binds the continuous targets");
        let per_row: Vec<_> = block
            .rows
            .iter()
            .map(|&row| targets.target_at(row))
            .collect();
        assert_eq!(bound, per_row.as_slice());
    }
}

#[test]
fn certified_refresh_plan_owners_bind_the_continuous_row_targets() {
    let mut model = solve::SolveModel {
        problem: solve::SolveProblem {
            layout: crate::fixture_layout::named_y_layout(
                rumoca_ir_solve::VarLayout::from_parts(Default::default(), 0, 0),
                vec!["x".to_string(), "a".to_string(), "b".to_string()],
            ),
            solve_layout: solve::SolveLayout {
                state_scalar_count: 1,
                algebraic_scalar_count: 1,
                output_scalar_count: 1,
                ..Default::default()
            },
            continuous: solve::ContinuousSolveSystem {
                implicit_rhs: solve::ComputeBlock::from_scalar_program_block(spanned_block(
                    vec![
                        derivative_placeholder_row(0),
                        add_assignment_residual_row(1, 0, 2.0),
                        scale_assignment_residual_row(2, 1, 3.0),
                    ],
                    "certified_refresh_owner_targets.mo",
                )),
                ..Default::default()
            },
            ..Default::default()
        },
        initial_y: vec![1.0, 0.0, 0.0].into(),
        ..Default::default()
    };
    set_causal_test_projection_plan(&mut model);
    let continuous = &mut model.problem.continuous;
    continuous.implicit_row_targets =
        solve::ImplicitRowTargets::from_projection(&continuous.algebraic_projection_plan.blocks);
    let implicit =
        PreparedScalarProgramBlock::from_compute_block(&model.problem.continuous.implicit_rhs)
            .expect("implicit block should prepare");
    let plan = valid_algebraic_refresh_plan(&model, &implicit);
    let targets = &model.problem.continuous.implicit_row_targets;
    assert!(plan.causal_solution_certified);
    // The simultaneous owner shares the continuous plan's owner.
    assert!(
        plan.simultaneous_plan
            .blocks
            .shares_stage_owner(&model.problem.continuous.algebraic_projection_plan.blocks)
    );
    assert_owner_binds_continuous_targets(&plan.simultaneous_plan, targets);
    // Certified, the value owner is a fresh filtered copy. A complete causal
    // certificate seeds every singleton block exactly, so the copy is empty
    // and no projection stage is issued.
    assert!(
        !plan
            .value_projection_plan
            .blocks
            .shares_stage_owner(&plan.simultaneous_plan.blocks)
    );
    assert!(plan.value_projection_plan.blocks.scalar_blocks().is_empty());
    assert!(projection_stage_plans(&plan).is_empty());
}

#[test]
fn derivative_refresh_rejects_missing_owner_without_exact_isolation() {
    let model = solve::SolveModel {
        problem: solve::SolveProblem {
            layout: crate::fixture_layout::named_y_layout(
                rumoca_ir_solve::VarLayout::from_parts(Default::default(), 0, 0),
                vec!["x".to_string(), "a".to_string()],
            ),
            solve_layout: solve::SolveLayout {
                state_scalar_count: 1,
                algebraic_scalar_count: 1,
                ..Default::default()
            },
            continuous: solve::ContinuousSolveSystem {
                implicit_rhs: solve::ComputeBlock::from_scalar_program_block(spanned_block(
                    vec![
                        derivative_placeholder_row(0),
                        nonlinear_target_residual_row(1, 0),
                    ],
                    "missing_exact_dependency_owner.mo",
                )),
                implicit_row_targets: (vec![Some(solve::scalar_slot_y(0)), None]).into(),
                algebraic_projection_plan: solve::AlgebraicProjectionPlan {
                    blocks: (vec![solve::AlgebraicProjectionBlock {
                        rows: vec![1],
                        y_indices: vec![1],
                        tearing: None,
                        alternate_charts: Vec::new(),
                    }])
                    .into(),
                },
                ..Default::default()
            },
            ..Default::default()
        },
        initial_y: vec![1.0, 1.0].into(),
        ..Default::default()
    };
    let implicit =
        PreparedScalarProgramBlock::from_compute_block(&model.problem.continuous.implicit_rhs)
            .expect("implicit block should prepare");
    let full = valid_algebraic_refresh_plan(&model, &implicit);
    let derivative = spanned_block(
        vec![derivative_placeholder_row(1)],
        "missing_exact_dependency_owner_rhs.mo",
    );

    let plan = build_derivative_refresh_plan(&model.problem, &derivative, &implicit, &full)
        .expect("an unproved owner must retain residual projection");

    assert!(plan.rows.is_empty());
    assert!(!plan.causal_solution_certified);
    assert_eq!(plan.value_projection_plan.blocks.len(), 1);
    assert_eq!(
        plan.value_projection_plan.blocks.scalar_blocks()[0].rows,
        vec![1]
    );
    assert_eq!(
        plan.value_projection_plan.blocks.scalar_blocks()[0].y_indices,
        vec![1]
    );
}

#[test]
fn refresh_plan_accepts_scaled_affine_residual_target() {
    let model = solve::SolveModel {
        problem: solve::SolveProblem {
            layout: crate::fixture_layout::named_y_layout(
                rumoca_ir_solve::VarLayout::from_parts(Default::default(), 0, 2),
                vec!["x".to_string(), "a".to_string()],
            ),
            solve_layout: solve::SolveLayout {
                state_scalar_count: 1,
                algebraic_scalar_count: 1,
                parameter_count: 2,
                compiled_parameter_len: 2,
                ..Default::default()
            },
            continuous: solve::ContinuousSolveSystem {
                implicit_rhs: solve::ComputeBlock::from_scalar_program_block(spanned_block(
                    vec![
                        derivative_placeholder_row(0),
                        scaled_assignment_residual_row(),
                    ],
                    "scaled_affine_residual.mo",
                )),
                implicit_row_targets: (vec![
                    Some(solve::scalar_slot_y(0)),
                    Some(solve::scalar_slot_y(1)),
                ])
                .into(),
                ..Default::default()
            },
            ..Default::default()
        },
        ..Default::default()
    };
    let block =
        PreparedScalarProgramBlock::from_compute_block(&model.problem.continuous.implicit_rhs)
            .expect("valid implicit RHS should prepare");

    let plan = valid_algebraic_refresh_plan(&model, &block);
    let value = block
        .eval_target_assignment_row_with_context(
            1,
            1,
            &[0.0, 0.0],
            &[6.0, 2.0],
            0.0,
            RowEvalContext::default(),
        )
        .expect("scaled residual should evaluate");

    assert_eq!(plan.rows.len(), 1);
    assert_eq!(plan.rows[0].source().program(), 1);
    assert_eq!(plan.rows[0].target_index(), 1);
    assert_eq!(value, Some(3.0));
}

#[test]
fn causal_certificate_keeps_equation_rows_distinct_from_solver_y_indices() {
    let model = solve::SolveModel {
        problem: solve::SolveProblem {
            layout: crate::fixture_layout::named_y_layout(
                rumoca_ir_solve::VarLayout::from_parts(Default::default(), 0, 0),
                vec!["state".to_string(), "algebraic".to_string()],
            ),
            solve_layout: solve::SolveLayout {
                state_scalar_count: 1,
                algebraic_scalar_count: 1,
                ..Default::default()
            },
            continuous: solve::ContinuousSolveSystem {
                implicit_rhs: solve::ComputeBlock::from_scalar_program_block(spanned_block(
                    vec![shifted_variable_residual_row(1, 3.0)],
                    "distinct_equation_and_y_namespaces.mo",
                )),
                implicit_row_targets: (vec![Some(solve::scalar_slot_y(1))]).into(),
                algebraic_projection_plan: solve::AlgebraicProjectionPlan {
                    blocks: (vec![solve::AlgebraicProjectionBlock {
                        rows: vec![0],
                        y_indices: vec![1],
                        tearing: None,
                        alternate_charts: Vec::new(),
                    }])
                    .into(),
                },
                ..Default::default()
            },
            ..Default::default()
        },
        initial_y: vec![0.0; 2].into(),
        ..Default::default()
    };
    let implicit =
        PreparedScalarProgramBlock::from_compute_block(&model.problem.continuous.implicit_rhs)
            .expect("implicit block should prepare");

    let plan = valid_algebraic_refresh_plan(&model, &implicit);

    assert!(plan.causal_solution_certified);
    assert_eq!(plan.rows.len(), 1);
    assert_eq!(plan.rows[0].equation_index(), 0);
    assert_eq!(plan.rows[0].target_index(), 1);
}

#[test]
fn batched_assignment_refresh_preserves_row_order_dependencies() {
    let mut model = solve::SolveModel {
        problem: solve::SolveProblem {
            layout: crate::fixture_layout::named_y_layout(
                rumoca_ir_solve::VarLayout::from_parts(Default::default(), 0, 0),
                vec!["x".to_string(), "a".to_string(), "b".to_string()],
            ),
            solve_layout: solve::SolveLayout {
                state_scalar_count: 1,
                algebraic_scalar_count: 1,
                output_scalar_count: 1,
                ..Default::default()
            },
            continuous: solve::ContinuousSolveSystem {
                implicit_rhs: solve::ComputeBlock::from_scalar_program_block(spanned_block(
                    vec![
                        derivative_placeholder_row(0),
                        add_assignment_residual_row(1, 0, 2.0),
                        scale_assignment_residual_row(2, 1, 3.0),
                    ],
                    "batched_assignment_refresh.mo",
                )),
                implicit_row_targets: (vec![
                    Some(solve::scalar_slot_y(0)),
                    Some(solve::scalar_slot_y(1)),
                    Some(solve::scalar_slot_y(2)),
                ])
                .into(),
                ..Default::default()
            },
            ..Default::default()
        },
        initial_y: vec![1.0, 0.0, 0.0].into(),
        ..Default::default()
    };
    set_causal_test_projection_plan(&mut model);
    let runtime = SolveRuntime::new_fixture(&model).expect("runtime should prepare");
    assert!(
        runtime
            .scalar_execution()
            .unwrap()
            .scalar
            .algebraic_refresh
            .causal_solution_certified
    );
    let mut solver_y = model.initial_y.to_vec();

    runtime
        .refresh_algebraic_and_output_slots(0.0, &mut solver_y, &[], 1.0e-12, 4)
        .expect("batched assignment refresh should evaluate");

    assert_eq!(solver_y, vec![1.0, 3.0, 9.0]);
}

#[test]
fn certified_assignment_refresh_rejects_nonfinite_value_and_restores_input() {
    let mut model = solve::SolveModel {
        problem: solve::SolveProblem {
            layout: crate::fixture_layout::named_y_layout(
                rumoca_ir_solve::VarLayout::from_parts(Default::default(), 0, 0),
                vec!["x".to_string()],
            ),
            solve_layout: solve::SolveLayout {
                algebraic_scalar_count: 1,
                ..Default::default()
            },
            continuous: solve::ContinuousSolveSystem {
                implicit_rhs: solve::ComputeBlock::from_scalar_program_block(spanned_block(
                    vec![nonfinite_assignment_residual_row(0)],
                    "nonfinite_certified_assignment.mo",
                )),
                implicit_row_targets: (vec![Some(solve::scalar_slot_y(0))]).into(),
                ..Default::default()
            },
            ..Default::default()
        },
        initial_y: vec![7.0].into(),
        ..Default::default()
    };
    set_causal_test_projection_plan(&mut model);
    let runtime = SolveRuntime::new_fixture(&model).expect("runtime should prepare");
    assert!(
        runtime
            .scalar_execution()
            .unwrap()
            .scalar
            .algebraic_refresh
            .causal_solution_certified
    );
    let mut solver_y = model.initial_y.to_vec();

    let error = runtime
        .refresh_algebraic_and_output_slots(0.0, &mut solver_y, &[], 1.0e-12, 4)
        .expect_err("nonfinite direct assignment must not take the certified fast exit");

    assert!(
        error.to_string().contains("inf"),
        "unexpected error: {error}"
    );
    assert_eq!(solver_y, vec![7.0]);
}

#[test]
fn causal_certificate_rejects_swapped_blt_equation_target_pairs() {
    let mut model = solve::SolveModel {
        problem: solve::SolveProblem {
            layout: crate::fixture_layout::named_y_layout(
                rumoca_ir_solve::VarLayout::from_parts(Default::default(), 0, 0),
                vec!["x".to_string(), "y".to_string()],
            ),
            solve_layout: solve::SolveLayout {
                algebraic_scalar_count: 2,
                ..Default::default()
            },
            continuous: solve::ContinuousSolveSystem {
                implicit_rhs: solve::ComputeBlock::from_scalar_program_block(spanned_block(
                    vec![
                        shifted_variable_residual_row(0, 1.0),
                        shifted_variable_residual_row(1, 2.0),
                    ],
                    "swapped_blt_pairs.mo",
                )),
                implicit_row_targets: (vec![
                    Some(solve::scalar_slot_y(0)),
                    Some(solve::scalar_slot_y(1)),
                ])
                .into(),
                algebraic_projection_plan: solve::AlgebraicProjectionPlan {
                    blocks: (vec![
                        solve::AlgebraicProjectionBlock {
                            rows: vec![0],
                            y_indices: vec![1],
                            tearing: None,
                            alternate_charts: Vec::new(),
                        },
                        solve::AlgebraicProjectionBlock {
                            rows: vec![1],
                            y_indices: vec![0],
                            tearing: None,
                            alternate_charts: Vec::new(),
                        },
                    ])
                    .into(),
                },
                ..Default::default()
            },
            ..Default::default()
        },
        initial_y: vec![0.0; 2].into(),
        ..Default::default()
    };

    set_test_implicit_jvp(
        &mut model,
        vec![affine_seed_row(&[(0, 1.0)]), affine_seed_row(&[(1, 1.0)])],
        "swapped_blt_pairs_jvp.mo",
    );
    derive_test_structural_artifacts(&mut model);
    let runtime = SolveRuntime::new_fixture(&model).expect("runtime should prepare");
    assert!(
        !runtime
            .scalar_execution()
            .unwrap()
            .scalar
            .algebraic_refresh
            .causal_solution_certified
    );
}

fn uncertified_seed_residual_block(span: rumoca_core::Span) -> solve::ComputeBlock {
    solve::ComputeBlock::from_scalar_program_block(
        solve::ScalarProgramBlock::with_output_indices(
            vec![
                vec![
                    solve::LinearOp::LoadP { dst: 0, index: 0 },
                    solve::LinearOp::LoadY { dst: 1, index: 0 },
                    solve::LinearOp::Binary {
                        dst: 2,
                        op: solve::BinaryOp::Sub,
                        lhs: 0,
                        rhs: 1,
                    },
                    solve::LinearOp::StoreOutput { src: 2 },
                ],
                vec![
                    solve::LinearOp::LoadY { dst: 0, index: 0 },
                    solve::LinearOp::Const { dst: 1, value: 2.0 },
                    solve::LinearOp::Binary {
                        dst: 2,
                        op: solve::BinaryOp::Mul,
                        lhs: 0,
                        rhs: 1,
                    },
                    solve::LinearOp::LoadY { dst: 3, index: 1 },
                    solve::LinearOp::Binary {
                        dst: 4,
                        op: solve::BinaryOp::Sub,
                        lhs: 2,
                        rhs: 3,
                    },
                    solve::LinearOp::StoreOutput { src: 4 },
                ],
            ],
            vec![span, span],
            vec![0, 1],
        )
        .expect("fixture scalar programs satisfy register flow"),
    )
}

#[test]
fn uncertified_seed_keeps_its_projection_block_after_dependency_projection() {
    let span = test_span("uncertified_seed_projection.mo");
    let mut model = solve::SolveModel {
        problem: solve::SolveProblem {
            layout: crate::fixture_layout::named_y_layout(
                rumoca_ir_solve::VarLayout::from_parts(Default::default(), 0, 1),
                vec!["a".to_string(), "b".to_string()],
            ),
            solve_layout: solve::SolveLayout {
                algebraic_scalar_count: 2,
                parameter_count: 1,
                compiled_parameter_len: 1,
                ..Default::default()
            },
            continuous: solve::ContinuousSolveSystem {
                implicit_rhs: uncertified_seed_residual_block(span),
                implicit_row_targets: (vec![None, Some(solve::scalar_slot_y(1))]).into(),
                algebraic_projection_plan: solve::AlgebraicProjectionPlan {
                    blocks: (vec![
                        solve::AlgebraicProjectionBlock {
                            rows: vec![0],
                            y_indices: vec![0],
                            tearing: None,
                            alternate_charts: Vec::new(),
                        },
                        solve::AlgebraicProjectionBlock {
                            rows: vec![1],
                            y_indices: vec![1],
                            tearing: None,
                            alternate_charts: Vec::new(),
                        },
                    ])
                    .into(),
                },
                ..Default::default()
            },
            ..Default::default()
        },
        initial_y: vec![0.0, 0.0].into(),
        parameters: vec![3.0].into(),
        ..Default::default()
    };
    set_test_implicit_jvp(
        &mut model,
        vec![
            affine_seed_row(&[(0, -1.0)]),
            affine_seed_row(&[(0, 2.0), (1, -1.0)]),
        ],
        "uncertified_seed_projection_jvp.mo",
    );
    derive_test_structural_artifacts(&mut model);
    let runtime = SolveRuntime::new_fixture(&model).expect("runtime should prepare");
    assert!(
        !runtime
            .scalar_execution()
            .unwrap()
            .scalar
            .algebraic_refresh
            .causal_solution_certified
    );
    assert_eq!(
        runtime
            .scalar_execution()
            .unwrap()
            .scalar
            .algebraic_refresh
            .value_projection_plan
            .blocks
            .len(),
        2
    );
    let mut solver_y = model.initial_y.to_vec();

    runtime
        .refresh_algebraic_and_output_slots(0.0, &mut solver_y, &model.parameters, 1.0e-12, 4)
        .expect("uncertified seeds should be followed by the complete projection");

    assert!((solver_y[0] - 3.0).abs() <= 1.0e-12);
    assert!((solver_y[1] - 6.0).abs() <= 1.0e-12);
}

#[test]
fn refresh_plan_accepts_direct_affine_residual_target() {
    let model = solve::SolveModel {
        problem: solve::SolveProblem {
            layout: crate::fixture_layout::named_y_layout(
                rumoca_ir_solve::VarLayout::from_parts(Default::default(), 0, 1),
                vec!["T1".to_string(), "T2".to_string(), "q".to_string()],
            ),
            solve_layout: solve::SolveLayout {
                state_scalar_count: 2,
                algebraic_scalar_count: 1,
                parameter_count: 1,
                compiled_parameter_len: 1,
                ..Default::default()
            },
            continuous: solve::ContinuousSolveSystem {
                implicit_rhs: solve::ComputeBlock::from_scalar_program_block(spanned_block(
                    vec![
                        derivative_placeholder_row(2),
                        derivative_placeholder_row(3),
                        direct_assignment_residual_row(),
                    ],
                    "direct_affine_residual.mo",
                )),
                implicit_row_targets: (vec![
                    Some(solve::scalar_slot_y(0)),
                    Some(solve::scalar_slot_y(1)),
                    Some(solve::scalar_slot_y(2)),
                ])
                .into(),
                ..Default::default()
            },
            ..Default::default()
        },
        ..Default::default()
    };
    let block =
        PreparedScalarProgramBlock::from_compute_block(&model.problem.continuous.implicit_rhs)
            .expect("valid implicit RHS should prepare");

    let plan = valid_algebraic_refresh_plan(&model, &block);
    let value = block
        .eval_target_assignment_row_with_context(
            2,
            2,
            &[373.15, 273.15, 0.0],
            &[10.0],
            0.0,
            RowEvalContext::default(),
        )
        .expect("direct affine residual should evaluate");

    assert_eq!(plan.rows.len(), 1);
    assert_eq!(plan.rows[0].source().program(), 2);
    assert_eq!(plan.rows[0].target_index(), 2);
    assert_eq!(value, Some(-1000.0));
}

#[test]
fn refresh_residual_fallback_solves_positive_unit_coefficient() {
    let mut model = solve::SolveModel {
        problem: solve::SolveProblem {
            layout: crate::fixture_layout::named_y_layout(
                rumoca_ir_solve::VarLayout::from_parts(Default::default(), 0, 1),
                vec!["x".to_string()],
            ),
            solve_layout: solve::SolveLayout {
                algebraic_scalar_count: 1,
                parameter_count: 1,
                compiled_parameter_len: 1,
                ..Default::default()
            },
            continuous: solve::ContinuousSolveSystem {
                implicit_rhs: solve::ComputeBlock::from_scalar_program_block(spanned_block(
                    vec![vec![
                        solve::LinearOp::LoadY { dst: 0, index: 0 },
                        solve::LinearOp::LoadP { dst: 1, index: 0 },
                        solve::LinearOp::Binary {
                            dst: 2,
                            op: solve::BinaryOp::Add,
                            lhs: 0,
                            rhs: 1,
                        },
                        solve::LinearOp::StoreOutput { src: 2 },
                    ]],
                    "positive_residual.mo",
                )),
                algebraic_projection_plan: solve::AlgebraicProjectionPlan {
                    blocks: (vec![solve::AlgebraicProjectionBlock {
                        rows: vec![0],
                        y_indices: vec![0],
                        tearing: None,
                        alternate_charts: Vec::new(),
                    }])
                    .into(),
                },
                ..Default::default()
            },
            ..Default::default()
        },
        initial_y: vec![10.0].into(),
        ..Default::default()
    };
    set_test_implicit_jvp(
        &mut model,
        vec![vec![
            solve::LinearOp::LoadSeed { dst: 0, index: 0 },
            solve::LinearOp::StoreOutput { src: 0 },
        ]],
        "positive_residual_jvp.mo",
    );
    derive_test_structural_artifacts(&mut model);
    let runtime = SolveRuntime::new_fixture(&model).expect("valid runtime should prepare");
    let mut solver_y = model.initial_y.to_vec();

    runtime
        .refresh_algebraic_and_output_slots(0.0, &mut solver_y, &[4.0], 1.0e-12, 1)
        .expect("positive-coefficient residual should refresh");

    assert_eq!(solver_y[0], -4.0);
}

fn mode_dependent_repivot_residual_rows() -> Vec<Vec<solve::LinearOp>> {
    vec![
        vec![
            solve::LinearOp::LoadY { dst: 0, index: 1 },
            solve::LinearOp::LoadY { dst: 1, index: 0 },
            solve::LinearOp::LoadP { dst: 2, index: 0 },
            solve::LinearOp::Binary {
                dst: 3,
                op: solve::BinaryOp::Mul,
                lhs: 1,
                rhs: 2,
            },
            solve::LinearOp::Binary {
                dst: 4,
                op: solve::BinaryOp::Sub,
                lhs: 0,
                rhs: 3,
            },
            solve::LinearOp::Const { dst: 5, value: 1.0 },
            solve::LinearOp::Binary {
                dst: 6,
                op: solve::BinaryOp::Sub,
                lhs: 4,
                rhs: 5,
            },
            solve::LinearOp::StoreOutput { src: 6 },
        ],
        vec![
            solve::LinearOp::LoadY { dst: 0, index: 0 },
            solve::LinearOp::LoadY { dst: 1, index: 1 },
            solve::LinearOp::Binary {
                dst: 2,
                op: solve::BinaryOp::Add,
                lhs: 0,
                rhs: 1,
            },
            solve::LinearOp::Const { dst: 3, value: 3.0 },
            solve::LinearOp::Binary {
                dst: 4,
                op: solve::BinaryOp::Sub,
                lhs: 2,
                rhs: 3,
            },
            solve::LinearOp::StoreOutput { src: 4 },
        ],
    ]
}

fn mode_dependent_repivot_jvp_rows() -> Vec<Vec<solve::LinearOp>> {
    vec![
        vec![
            solve::LinearOp::LoadSeed { dst: 0, index: 1 },
            solve::LinearOp::LoadSeed { dst: 1, index: 0 },
            solve::LinearOp::LoadP { dst: 2, index: 0 },
            solve::LinearOp::Binary {
                dst: 3,
                op: solve::BinaryOp::Mul,
                lhs: 1,
                rhs: 2,
            },
            solve::LinearOp::Binary {
                dst: 4,
                op: solve::BinaryOp::Sub,
                lhs: 0,
                rhs: 3,
            },
            solve::LinearOp::StoreOutput { src: 4 },
        ],
        vec![
            solve::LinearOp::LoadSeed { dst: 0, index: 0 },
            solve::LinearOp::LoadSeed { dst: 1, index: 1 },
            solve::LinearOp::Binary {
                dst: 2,
                op: solve::BinaryOp::Add,
                lhs: 0,
                rhs: 1,
            },
            solve::LinearOp::StoreOutput { src: 2 },
        ],
    ]
}

fn mode_dependent_repivot_model() -> solve::SolveModel {
    let mut model = solve::SolveModel {
        problem: solve::SolveProblem {
            layout: crate::fixture_layout::named_y_layout(
                rumoca_ir_solve::VarLayout::from_parts(Default::default(), 0, 1),
                vec!["x".to_string(), "y".to_string()],
            ),
            solve_layout: solve::SolveLayout {
                algebraic_scalar_count: 2,
                parameter_count: 1,
                compiled_parameter_len: 1,
                ..Default::default()
            },
            continuous: solve::ContinuousSolveSystem {
                implicit_rhs: solve::ComputeBlock::from_scalar_program_block(spanned_block(
                    mode_dependent_repivot_residual_rows(),
                    "mode_dependent_repivot.mo",
                )),
                implicit_row_targets: (vec![None, Some(solve::scalar_slot_y(1))]).into(),
                algebraic_projection_plan: solve::AlgebraicProjectionPlan {
                    blocks: (vec![solve::AlgebraicProjectionBlock {
                        rows: vec![0, 1],
                        y_indices: vec![0, 1],
                        tearing: None,
                        alternate_charts: Vec::new(),
                    }])
                    .into(),
                },
                ..Default::default()
            },
            ..Default::default()
        },
        initial_y: vec![0.0, 0.0].into(),
        ..Default::default()
    };
    set_test_implicit_jvp(
        &mut model,
        mode_dependent_repivot_jvp_rows(),
        "mode_dependent_repivot_jvp.mo",
    );
    model
}

#[test]
fn refresh_newton_repivots_mode_dependent_coupled_residuals() {
    // At k=0, row 0 is structurally incident on x but numerically independent
    // of it. The complete Jacobian remains nonsingular.
    let mut model = mode_dependent_repivot_model();
    derive_test_structural_artifacts(&mut model);
    let runtime = SolveRuntime::new_fixture(&model).expect("valid runtime should prepare");
    // The second row now exposes y = 3 - x, but x still has no causal seed.
    // The stage owns both residuals and unknowns, so its Newton solve does
    // not need an isolatable assignment for every initial guess.
    assert_eq!(
        runtime
            .scalar_execution()
            .unwrap()
            .scalar
            .algebraic_refresh
            .rows
            .len(),
        1
    );
    assert_eq!(
        runtime
            .scalar_execution()
            .unwrap()
            .scalar
            .algebraic_refresh
            .rows[0]
            .target_index(),
        1
    );
    assert!(matches!(
        runtime
            .scalar_execution()
            .unwrap()
            .scalar
            .algebraic_refresh
            .rows[0]
            .assignment_shape(),
        Some(solve::TargetAssignmentShape::Additive { .. })
    ));
    assert!(
        runtime
            .scalar_execution()
            .unwrap()
            .value_stage_schedule_is_certified(
                &runtime.scalar_execution().unwrap().scalar.algebraic_refresh
            )
    );
    assert_eq!(
        runtime
            .scalar_execution()
            .unwrap()
            .scalar
            .algebraic_refresh
            .simultaneous_plan
            .blocks
            .len(),
        1
    );

    let mut solver_y = model.initial_y.to_vec();
    for k in [0.0, 1.0, 3.0, 0.0] {
        runtime
            .refresh_algebraic_and_output_slots_certified(0.0, &mut solver_y, &[k], 1.0e-10, 4)
            .expect("the prepared coupled stage should repivot at the current parameters");
        assert!((solver_y[0] - 2.0 / (1.0 + k)).abs() <= 1.0e-9);
        assert!((solver_y[1] - (3.0 - solver_y[0])).abs() <= 1.0e-9);
    }
}

fn refresh_with_value_stages(
    runtime: &SolveRuntime,
    solver_y: &mut [f64],
) -> Result<(), RuntimeSolveError> {
    let incoming = solver_y.to_vec();
    runtime
        .scalar_execution()
        .unwrap()
        .refresh_slots_with_stages(
            &runtime.scalar_execution().unwrap().scalar.algebraic_refresh,
            &mut RefreshSlotArgs {
                t: 0.0,
                solver_y,
                params: &[],
                tol: 1.0e-10,
                max_iters: 8,
                certify_coordinates: false,
            },
            &incoming,
        )
}

fn causal_newton_seed_jvp_rows() -> Vec<Vec<solve::LinearOp>> {
    vec![
        vec![
            solve::LinearOp::LoadSeed { dst: 0, index: 0 },
            solve::LinearOp::StoreOutput { src: 0 },
        ],
        vec![
            solve::LinearOp::LoadSeed { dst: 0, index: 1 },
            solve::LinearOp::LoadSeed { dst: 1, index: 2 },
            solve::LinearOp::Binary {
                dst: 2,
                op: solve::BinaryOp::Sub,
                lhs: 0,
                rhs: 1,
            },
            solve::LinearOp::LoadSeed { dst: 3, index: 0 },
            solve::LinearOp::LoadY { dst: 4, index: 0 },
            solve::LinearOp::Binary {
                dst: 5,
                op: solve::BinaryOp::Mul,
                lhs: 4,
                rhs: 4,
            },
            solve::LinearOp::Binary {
                dst: 6,
                op: solve::BinaryOp::Div,
                lhs: 3,
                rhs: 5,
            },
            solve::LinearOp::Binary {
                dst: 7,
                op: solve::BinaryOp::Add,
                lhs: 2,
                rhs: 6,
            },
            solve::LinearOp::StoreOutput { src: 7 },
        ],
        vec![
            solve::LinearOp::LoadSeed { dst: 0, index: 2 },
            solve::LinearOp::Const { dst: 1, value: 2.0 },
            solve::LinearOp::LoadSeed { dst: 2, index: 1 },
            solve::LinearOp::Binary {
                dst: 3,
                op: solve::BinaryOp::Mul,
                lhs: 1,
                rhs: 2,
            },
            solve::LinearOp::Binary {
                dst: 4,
                op: solve::BinaryOp::Sub,
                lhs: 0,
                rhs: 3,
            },
            solve::LinearOp::StoreOutput { src: 4 },
        ],
    ]
}

#[test]
fn refresh_newton_keeps_finite_causal_values_from_first_sweep() {
    // The coupled x/y sweep diverges and must fall back to Newton. The x row
    // also divides by the independently assigned epsilon, so restarting from
    // the original all-zero vector would make the simultaneous residual
    // non-finite even though the first ordered sweep established epsilon = 1.
    let mut model = solve::SolveModel {
        problem: solve::SolveProblem {
            layout: crate::fixture_layout::named_y_layout(
                rumoca_ir_solve::VarLayout::from_parts(Default::default(), 0, 0),
                vec!["eps".to_string(), "x".to_string(), "y".to_string()],
            ),
            solve_layout: solve::SolveLayout {
                algebraic_scalar_count: 3,
                ..Default::default()
            },
            continuous: solve::ContinuousSolveSystem {
                implicit_rhs: solve::ComputeBlock::from_scalar_program_block(spanned_block(
                    vec![
                        assignment_residual_for_constant(0, 1.0),
                        assignment_residual_with_reciprocal(1, 2, 0),
                        scale_and_offset_assignment_residual_row(2, 1, 2.0, 1.0),
                    ],
                    "causal_newton_seed.mo",
                )),
                implicit_row_targets: (vec![
                    Some(solve::scalar_slot_y(0)),
                    Some(solve::scalar_slot_y(1)),
                    Some(solve::scalar_slot_y(2)),
                ])
                .into(),
                ..Default::default()
            },
            ..Default::default()
        },
        initial_y: vec![0.0, 0.0, 0.0].into(),
        ..Default::default()
    };
    set_test_implicit_jvp(
        &mut model,
        causal_newton_seed_jvp_rows(),
        "causal_newton_seed_jvp.mo",
    );
    set_complete_test_projection_plan(&mut model);
    derive_test_structural_artifacts(&mut model);
    let runtime = SolveRuntime::new_fixture(&model).expect("valid runtime should prepare");
    assert!(
        !runtime
            .scalar_execution()
            .unwrap()
            .scalar
            .algebraic_refresh
            .causal_solution_certified
    );
    let mut solver_y = model.initial_y.to_vec();
    refresh_with_value_stages(&runtime, &mut solver_y)
        .expect("a numerical stage should retain its finite causal epsilon seed");

    assert!((solver_y[0] - 1.0).abs() <= 1.0e-9);
    assert!((solver_y[1] + 2.0).abs() <= 1.0e-9);
    assert!((solver_y[2] + 3.0).abs() <= 1.0e-9);
}

mod affine_stage_seeds;
mod condition_memory_seed;
mod refresh_projection_cases;
mod visibility;

fn non_assignment_targeted_residual_row() -> Vec<solve::LinearOp> {
    vec![
        solve::LinearOp::LoadY { dst: 0, index: 1 },
        solve::LinearOp::Binary {
            dst: 1,
            op: solve::BinaryOp::Mul,
            lhs: 0,
            rhs: 0,
        },
        solve::LinearOp::Const { dst: 2, value: 1.0 },
        solve::LinearOp::Binary {
            dst: 3,
            op: solve::BinaryOp::Add,
            lhs: 1,
            rhs: 2,
        },
        solve::LinearOp::StoreOutput { src: 3 },
    ]
}

fn assignment_residual_row() -> Vec<solve::LinearOp> {
    vec![
        solve::LinearOp::LoadY { dst: 0, index: 1 },
        solve::LinearOp::Const { dst: 1, value: 2.0 },
        solve::LinearOp::Binary {
            dst: 2,
            op: solve::BinaryOp::Sub,
            lhs: 0,
            rhs: 1,
        },
        solve::LinearOp::StoreOutput { src: 2 },
    ]
}

fn parameter_assignment_residual_row(target: usize, parameter: usize) -> Vec<solve::LinearOp> {
    vec![
        solve::LinearOp::LoadY {
            dst: 0,
            index: target,
        },
        solve::LinearOp::LoadP {
            dst: 1,
            index: parameter,
        },
        solve::LinearOp::Binary {
            dst: 2,
            op: solve::BinaryOp::Sub,
            lhs: 0,
            rhs: 1,
        },
        solve::LinearOp::StoreOutput { src: 2 },
    ]
}

fn assignment_residual_for_constant(target: usize, value: f64) -> Vec<solve::LinearOp> {
    vec![
        solve::LinearOp::LoadY {
            dst: 0,
            index: target,
        },
        solve::LinearOp::Const { dst: 1, value },
        solve::LinearOp::Binary {
            dst: 2,
            op: solve::BinaryOp::Sub,
            lhs: 0,
            rhs: 1,
        },
        solve::LinearOp::StoreOutput { src: 2 },
    ]
}

fn assignment_residual_with_reciprocal(
    target: usize,
    source: usize,
    denominator: usize,
) -> Vec<solve::LinearOp> {
    vec![
        solve::LinearOp::LoadY {
            dst: 0,
            index: target,
        },
        solve::LinearOp::LoadY {
            dst: 1,
            index: source,
        },
        solve::LinearOp::Const { dst: 2, value: 1.0 },
        solve::LinearOp::LoadY {
            dst: 3,
            index: denominator,
        },
        solve::LinearOp::Binary {
            dst: 4,
            op: solve::BinaryOp::Div,
            lhs: 2,
            rhs: 3,
        },
        solve::LinearOp::Binary {
            dst: 5,
            op: solve::BinaryOp::Add,
            lhs: 1,
            rhs: 4,
        },
        solve::LinearOp::Binary {
            dst: 6,
            op: solve::BinaryOp::Sub,
            lhs: 0,
            rhs: 5,
        },
        solve::LinearOp::StoreOutput { src: 6 },
    ]
}

fn sqrt_assignment_residual_row(target: usize, source: usize) -> Vec<solve::LinearOp> {
    vec![
        solve::LinearOp::LoadY {
            dst: 0,
            index: target,
        },
        solve::LinearOp::LoadY {
            dst: 1,
            index: source,
        },
        solve::LinearOp::Unary {
            dst: 2,
            op: solve::UnaryOp::Sqrt,
            arg: 1,
        },
        solve::LinearOp::Binary {
            dst: 3,
            op: solve::BinaryOp::Sub,
            lhs: 0,
            rhs: 2,
        },
        solve::LinearOp::StoreOutput { src: 3 },
    ]
}

fn scale_and_offset_assignment_residual_row(
    target: usize,
    source: usize,
    scale: f64,
    offset: f64,
) -> Vec<solve::LinearOp> {
    vec![
        solve::LinearOp::LoadY {
            dst: 0,
            index: target,
        },
        solve::LinearOp::LoadY {
            dst: 1,
            index: source,
        },
        solve::LinearOp::Const {
            dst: 2,
            value: scale,
        },
        solve::LinearOp::Binary {
            dst: 3,
            op: solve::BinaryOp::Mul,
            lhs: 1,
            rhs: 2,
        },
        solve::LinearOp::Const {
            dst: 4,
            value: offset,
        },
        solve::LinearOp::Binary {
            dst: 5,
            op: solve::BinaryOp::Add,
            lhs: 3,
            rhs: 4,
        },
        solve::LinearOp::Binary {
            dst: 6,
            op: solve::BinaryOp::Sub,
            lhs: 0,
            rhs: 5,
        },
        solve::LinearOp::StoreOutput { src: 6 },
    ]
}

fn add_assignment_residual_row(target: usize, source: usize, offset: f64) -> Vec<solve::LinearOp> {
    vec![
        solve::LinearOp::LoadY {
            dst: 0,
            index: target,
        },
        solve::LinearOp::LoadY {
            dst: 1,
            index: source,
        },
        solve::LinearOp::Const {
            dst: 2,
            value: offset,
        },
        solve::LinearOp::Binary {
            dst: 3,
            op: solve::BinaryOp::Add,
            lhs: 1,
            rhs: 2,
        },
        solve::LinearOp::Binary {
            dst: 4,
            op: solve::BinaryOp::Sub,
            lhs: 0,
            rhs: 3,
        },
        solve::LinearOp::StoreOutput { src: 4 },
    ]
}

fn scale_assignment_residual_row(target: usize, source: usize, scale: f64) -> Vec<solve::LinearOp> {
    vec![
        solve::LinearOp::LoadY {
            dst: 0,
            index: target,
        },
        solve::LinearOp::LoadY {
            dst: 1,
            index: source,
        },
        solve::LinearOp::Const {
            dst: 2,
            value: scale,
        },
        solve::LinearOp::Binary {
            dst: 3,
            op: solve::BinaryOp::Mul,
            lhs: 1,
            rhs: 2,
        },
        solve::LinearOp::Binary {
            dst: 4,
            op: solve::BinaryOp::Sub,
            lhs: 0,
            rhs: 3,
        },
        solve::LinearOp::StoreOutput { src: 4 },
    ]
}

fn nonfinite_assignment_residual_row(target: usize) -> Vec<solve::LinearOp> {
    vec![
        solve::LinearOp::LoadY {
            dst: 0,
            index: target,
        },
        solve::LinearOp::Const { dst: 1, value: 1.0 },
        solve::LinearOp::Const { dst: 2, value: 0.0 },
        solve::LinearOp::Binary {
            dst: 3,
            op: solve::BinaryOp::Div,
            lhs: 1,
            rhs: 2,
        },
        solve::LinearOp::Binary {
            dst: 4,
            op: solve::BinaryOp::Sub,
            lhs: 0,
            rhs: 3,
        },
        solve::LinearOp::StoreOutput { src: 4 },
    ]
}

pub(super) fn shifted_variable_residual_row(index: usize, value: f64) -> Vec<solve::LinearOp> {
    vec![
        solve::LinearOp::LoadY { dst: 0, index },
        solve::LinearOp::Const { dst: 1, value },
        solve::LinearOp::Binary {
            dst: 2,
            op: solve::BinaryOp::Sub,
            lhs: 0,
            rhs: 1,
        },
        solve::LinearOp::StoreOutput { src: 2 },
    ]
}

fn bilinear_residual_row() -> Vec<solve::LinearOp> {
    vec![
        solve::LinearOp::LoadY { dst: 0, index: 0 },
        solve::LinearOp::LoadY { dst: 1, index: 1 },
        solve::LinearOp::Binary {
            dst: 2,
            op: solve::BinaryOp::Mul,
            lhs: 0,
            rhs: 1,
        },
        solve::LinearOp::LoadY { dst: 3, index: 2 },
        solve::LinearOp::Binary {
            dst: 4,
            op: solve::BinaryOp::Sub,
            lhs: 2,
            rhs: 3,
        },
        solve::LinearOp::StoreOutput { src: 4 },
    ]
}

fn scaled_assignment_residual_row() -> Vec<solve::LinearOp> {
    vec![
        solve::LinearOp::LoadP { dst: 0, index: 0 },
        solve::LinearOp::Unary {
            dst: 1,
            op: solve::UnaryOp::Neg,
            arg: 0,
        },
        solve::LinearOp::LoadP { dst: 2, index: 1 },
        solve::LinearOp::LoadY { dst: 3, index: 1 },
        solve::LinearOp::Binary {
            dst: 4,
            op: solve::BinaryOp::Mul,
            lhs: 2,
            rhs: 3,
        },
        solve::LinearOp::Binary {
            dst: 5,
            op: solve::BinaryOp::Add,
            lhs: 1,
            rhs: 4,
        },
        solve::LinearOp::StoreOutput { src: 5 },
    ]
}

fn const_visible_value_row(value: f64) -> Vec<solve::LinearOp> {
    vec![
        solve::LinearOp::Const { dst: 0, value },
        solve::LinearOp::StoreOutput { src: 0 },
    ]
}

fn direct_y_visible_value_row(index: usize) -> Vec<solve::LinearOp> {
    vec![
        solve::LinearOp::LoadY { dst: 0, index },
        solve::LinearOp::StoreOutput { src: 0 },
    ]
}

fn direct_param_visible_value_row(index: usize) -> Vec<solve::LinearOp> {
    vec![
        solve::LinearOp::LoadP { dst: 0, index },
        solve::LinearOp::StoreOutput { src: 0 },
    ]
}

fn indexed_param_root_row() -> Vec<solve::LinearOp> {
    vec![
        solve::LinearOp::Const { dst: 0, value: 1.0 },
        solve::LinearOp::LoadIndexedP {
            dst: 1,
            base: 0,
            count: 2,
            index: 0,
        },
        solve::LinearOp::StoreOutput { src: 1 },
    ]
}

fn direct_time_visible_value_row() -> Vec<solve::LinearOp> {
    vec![
        solve::LinearOp::LoadTime { dst: 0 },
        solve::LinearOp::StoreOutput { src: 0 },
    ]
}

fn param_minus_time_root_row(index: usize) -> Vec<solve::LinearOp> {
    vec![
        solve::LinearOp::LoadP { dst: 0, index },
        solve::LinearOp::LoadTime { dst: 1 },
        solve::LinearOp::Binary {
            dst: 2,
            op: solve::BinaryOp::Sub,
            lhs: 0,
            rhs: 1,
        },
        solve::LinearOp::StoreOutput { src: 2 },
    ]
}

fn constant_expression_root_row() -> Vec<solve::LinearOp> {
    vec![
        solve::LinearOp::Const { dst: 0, value: 2.0 },
        solve::LinearOp::Const { dst: 1, value: 3.0 },
        solve::LinearOp::Binary {
            dst: 2,
            op: solve::BinaryOp::Add,
            lhs: 0,
            rhs: 1,
        },
        solve::LinearOp::StoreOutput { src: 2 },
    ]
}

fn time_plus_one_root_row() -> Vec<solve::LinearOp> {
    vec![
        solve::LinearOp::LoadTime { dst: 0 },
        solve::LinearOp::Const { dst: 1, value: 1.0 },
        solve::LinearOp::Binary {
            dst: 2,
            op: solve::BinaryOp::Add,
            lhs: 0,
            rhs: 1,
        },
        solve::LinearOp::StoreOutput { src: 2 },
    ]
}

fn positive_sum_residual_row() -> Vec<solve::LinearOp> {
    vec![
        solve::LinearOp::LoadY { dst: 0, index: 0 },
        solve::LinearOp::LoadY { dst: 1, index: 1 },
        solve::LinearOp::Binary {
            dst: 2,
            op: solve::BinaryOp::Add,
            lhs: 0,
            rhs: 1,
        },
        solve::LinearOp::StoreOutput { src: 2 },
    ]
}

fn nonlinear_target_residual_row(target: usize, source: usize) -> Vec<solve::LinearOp> {
    vec![
        solve::LinearOp::LoadY {
            dst: 0,
            index: target,
        },
        solve::LinearOp::LoadY {
            dst: 1,
            index: target,
        },
        solve::LinearOp::Binary {
            dst: 2,
            op: solve::BinaryOp::Mul,
            lhs: 0,
            rhs: 1,
        },
        solve::LinearOp::LoadY {
            dst: 3,
            index: source,
        },
        solve::LinearOp::Binary {
            dst: 4,
            op: solve::BinaryOp::Sub,
            lhs: 2,
            rhs: 3,
        },
        solve::LinearOp::StoreOutput { src: 4 },
    ]
}

pub(super) fn derivative_placeholder_row(y_index: usize) -> Vec<solve::LinearOp> {
    vec![
        solve::LinearOp::LoadY {
            dst: 0,
            index: y_index,
        },
        solve::LinearOp::StoreOutput { src: 0 },
    ]
}

fn direct_assignment_residual_row() -> Vec<solve::LinearOp> {
    vec![
        solve::LinearOp::LoadY { dst: 0, index: 2 },
        solve::LinearOp::LoadP { dst: 1, index: 0 },
        solve::LinearOp::LoadY { dst: 2, index: 0 },
        solve::LinearOp::LoadY { dst: 3, index: 1 },
        solve::LinearOp::Binary {
            dst: 4,
            op: solve::BinaryOp::Sub,
            lhs: 2,
            rhs: 3,
        },
        solve::LinearOp::Binary {
            dst: 5,
            op: solve::BinaryOp::Mul,
            lhs: 1,
            rhs: 4,
        },
        solve::LinearOp::Binary {
            dst: 6,
            op: solve::BinaryOp::Add,
            lhs: 0,
            rhs: 5,
        },
        solve::LinearOp::StoreOutput { src: 6 },
    ]
}

// Build a state-only-eligible model: state x (slot 0), algebraic a (slot 1),
// with der(x) = a and the projection a = k*x. The exact reduced state
// Jacobian is d(der)/dx = d(a)/dx = k, which a states-only seed would miss
// (it would yield 0) — so this pins the projection forward-sensitivity.

mod chart_composite_fault;
mod chart_sharing;
mod fused_residual;
mod grouped_projection_jvp;
mod native_projection_assignments;
pub(super) mod native_projection_jvp;
mod precompiled_declines;
mod prepared_projection_jacobian;
mod projection_output_mapping;
mod projection_sensitivity;
pub(super) mod scalar_dispatch;
mod slot_updates;
mod split_sweep;
