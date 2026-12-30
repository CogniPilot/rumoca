//! Straight-line reading of refresh plans under each evaluator dispatch.

use super::*;

/// Each step as the coordinates it settles: the targets of an assignment
/// schedule, the block of a projection, or the complete plan.
fn settled(owners: &ContinuousRefreshOwners, steps: &[StagedRefreshStep<'_>]) -> Vec<String> {
    steps
        .iter()
        .map(|step| match step {
            StagedRefreshStep::Assignments(schedule) => {
                let targets = schedule
                    .program_ids()
                    .iter()
                    .flat_map(|id| {
                        owners
                            .exact_assignment_program(*id)
                            .expect("a schedule names issued programs")
                            .target_indices()
                            .iter()
                            .copied()
                    })
                    .collect::<Vec<_>>();
                format!("assign {targets:?}")
            }
            StagedRefreshStep::Project {
                block_index,
                seeds,
                seed_rows,
            } => format!(
                "project {block_index} seeds={} seed_rows={}",
                seeds.is_some(),
                seed_rows.len()
            ),
            StagedRefreshStep::ProjectComplete => "complete".to_string(),
        })
        .collect()
}

fn mixed_owners() -> ContinuousRefreshOwners {
    ContinuousRefreshOwners::checked_for_source(
        &two_output_source(true),
        mixed_projection_exact_plan(true),
        RefreshPlan::default(),
        RefreshPlan::default(),
        RefreshPlan::default(),
        RefreshPlan::default(),
        Vec::new(),
    )
    .expect("the projection settles the following exact assignment")
}

#[test]
fn certified_schedule_replays_every_value_stage_in_order() {
    let owners = mixed_owners();
    let plan = owners.algebraic();
    assert_eq!(
        plan.possible_stage_schedules(),
        &[
            RefreshStageSchedule::Certified,
            RefreshStageSchedule::Uncertified
        ]
    );
    let steps = owners
        .staged_refresh_steps(plan, RefreshStageSchedule::Certified)
        .expect("every certified stage is exact");
    // The affine projection block carries no seed schedule, so its stage
    // projects from the coordinate the causal seed sweep left.
    assert_eq!(
        settled(&owners, &steps),
        [
            "assign [0, 1]",
            "project 0 seeds=false seed_rows=0",
            "assign [1]"
        ]
    );
}

#[test]
fn derivative_projection_reuse_requires_every_issued_block_and_assignment() {
    use crate::{
        ContinuousStructuralArtifacts, PatternDerivation, PatternProvenance, StructuralPattern,
    };
    use rumoca_core::{SourceId, Span};

    let source = two_output_source(true);
    let crate::ComputeNode::ScalarPrograms(rows) = &source.nodes[0] else {
        unreachable!()
    };
    let plan = mixed_projection_exact_plan(true);
    let provenance = PatternProvenance::derived(
        PatternDerivation::DependencyPropagation,
        Span::from_offsets(SourceId::from_source_name("refresh_group_test.mo"), 0, 1),
    )
    .unwrap();
    let single = StructuralPattern::from_row_dependencies(1, 1, &[vec![0]], provenance).unwrap();
    let bare = ContinuousStructuralArtifacts::derived(
        None,
        vec![single.clone(), single],
        vec![false, false],
        None,
        Vec::new(),
        None,
    );
    let structural =
        bare.clone()
            .with_algebraic_output_evaluations(&plan.simultaneous_plan, rows, rows, rows);
    let issue = |algebraic| {
        ContinuousRefreshOwners::checked_for_source(
            &source,
            algebraic,
            plan.clone(),
            RefreshPlan::default(),
            RefreshPlan::default(),
            RefreshPlan::default(),
            Vec::new(),
        )
        .unwrap()
    };
    let owners = issue(plan.clone());
    assert!(owners.algebraic_covers_derivative_projection(&structural));
    assert!(!owners.algebraic_covers_derivative_projection(&bare));
    // A warm-start sweep still lists both targets after either final stage
    // disappears. It cannot establish either value on its own.
    for index in [1, 2] {
        let mut missing = owners.clone();
        missing.algebraic.value_stages.remove(index);
        assert!(!missing.algebraic_covers_derivative_projection(&structural));
    }
    // Here both coordinates do settle, but a seed and a different block
    // together still do not establish the exact assignment's identity.
    let mut other = plan.clone();
    other.value_stages[2] = RefreshStage::ProjectionBlock {
        block_index: 1,
        plan: AlgebraicProjectionPlan {
            blocks: vec![plan.simultaneous_plan.blocks.scalar_blocks()[1].clone()].into(),
        },
        seed_sequence: Default::default(),
        seed_rows: RefreshRowSelection::default(),
    };
    let different = issue(other);
    assert!(
        different
            .staged_refresh_steps(different.algebraic(), RefreshStageSchedule::Certified)
            .is_ok()
    );
    assert!(!different.algebraic_covers_derivative_projection(&structural));
    let mut unrelated = owners;
    let RefreshStage::ProjectionBlock { block_index, .. } =
        &mut unrelated.derivative.value_stages[1]
    else {
        unreachable!()
    };
    *block_index = 1;
    assert!(!unrelated.algebraic_covers_derivative_projection(&structural));
}

#[test]
fn uncertified_schedule_warm_starts_the_complete_projection() {
    let owners = mixed_owners();
    let steps = owners
        .staged_refresh_steps(owners.algebraic(), RefreshStageSchedule::Uncertified)
        .expect("the uncertified dispatch is always executable");
    assert_eq!(settled(&owners, &steps), ["complete"]);

    let causal = ContinuousRefreshOwners::checked_for_source(
        &two_output_source(false),
        two_row_dynamic_plan(),
        RefreshPlan::default(),
        RefreshPlan::default(),
        RefreshPlan::default(),
        RefreshPlan::default(),
        Vec::new(),
    )
    .expect("independent outputs form one causal schedule");
    let plan = causal.algebraic();
    assert_eq!(
        plan.possible_stage_schedules(),
        &[RefreshStageSchedule::Uncertified],
        "a plan without value stages has only the uncertified dispatch"
    );
    let steps = causal
        .staged_refresh_steps(plan, RefreshStageSchedule::Uncertified)
        .expect("the causal seed rows replay one issued schedule");
    assert_eq!(settled(&causal, &steps), ["assign [0, 1]", "complete"]);

    assert!(
        causal
            .staged_refresh_steps(&RefreshPlan::default(), RefreshStageSchedule::Uncertified)
            .expect("an empty plan is executable")
            .is_empty(),
        "an empty plan executes nothing"
    );
}

#[test]
fn staged_reading_refuses_incomplete_and_non_exact_stages() {
    let owners = mixed_owners();
    let mut truncated = owners.algebraic().clone();
    truncated.value_stages.truncate(2);
    assert_eq!(
        owners
            .staged_refresh_steps(&truncated, RefreshStageSchedule::Certified)
            .unwrap_err(),
        StagedRefreshRefusal::IncompleteCoverage
    );

    let mut widened = owners.algebraic().clone();
    for stage in &mut widened.value_stages {
        if let RefreshStage::ProjectionBlock { plan, .. } = stage {
            let mut blocks = plan.blocks.scalar_blocks().to_vec();
            blocks.push(blocks[0].clone());
            plan.blocks = blocks.into();
        }
    }
    assert_eq!(
        owners
            .staged_refresh_steps(&widened, RefreshStageSchedule::Certified)
            .unwrap_err(),
        StagedRefreshRefusal::NonExactStage,
        "a projection stage owns exactly one block"
    );

    let mut reselected = owners.algebraic().clone();
    for stage in &mut reselected.value_stages {
        if let RefreshStage::ExactAssignments { dynamic_rows, .. } = stage {
            *dynamic_rows = selection(2, [0]);
        }
    }
    assert!(
        owners
            .staged_refresh_steps(&reselected, RefreshStageSchedule::Certified)
            .is_err(),
        "a stage whose rows no issued schedule replays is refused"
    );
}

#[test]
fn seed_rescue_restores_seed_targets_and_block_unknowns_once() {
    let plan = mixed_projection_exact_plan(true);
    let block = crate::AlgebraicProjectionBlock {
        rows: vec![0],
        y_indices: vec![3, 1],
        tearing: None,
        alternate_charts: Vec::new(),
    };
    let seeds = selection(plan.rows.len(), [0, 1]);
    assert_eq!(
        projection_seed_rescue_targets(plan.selected_rows(&seeds), &block),
        [0, 1, 3]
    );
    let none = RefreshRowSelection::default();
    assert_eq!(
        projection_seed_rescue_targets(plan.selected_rows(&none), &block),
        [1, 3]
    );
}

#[test]
fn grouped_rows_report_their_source_output_offsets() {
    let offsets = two_row_dynamic_plan()
        .rows
        .iter()
        .map(AlgebraicRefreshRow::output_offset)
        .collect::<Vec<_>>();
    assert_eq!(offsets, [0, 1]);
}

fn derivative_component(plan: RefreshPlan) -> crate::fmi::FmiComponent {
    let mut model = crate::SolveModel::default();
    model.problem.layout = crate::VarLayout::from_parts(Default::default(), 2, 0);
    model.problem.solve_layout.algebraic_scalar_count = 2;
    model.initial_y = crate::SolveInitialValues::repeat(0.0, 2).unwrap();
    model.problem.continuous.implicit_rhs = two_output_source(false);
    model.problem.continuous.implicit_row_targets =
        vec![Some(crate::scalar_slot_y(0)), Some(crate::scalar_slot_y(1))].into();
    model.problem.continuous.algebraic_projection_plan.blocks = (0..2)
        .map(|row| crate::AlgebraicProjectionBlock {
            rows: vec![row],
            y_indices: vec![row],
            ..Default::default()
        })
        .collect::<Vec<_>>()
        .into();
    model.problem.continuous.refresh_owners = ContinuousRefreshOwners::checked_for_source(
        &model.problem.continuous.implicit_rhs,
        RefreshPlan::default(),
        plan,
        RefreshPlan::default(),
        RefreshPlan::default(),
        RefreshPlan::default(),
        Vec::new(),
    )
    .unwrap();
    crate::fmi::FmiComponent::construct(model, Vec::new()).unwrap()
}

#[test]
fn derivative_operation_keeps_the_uncertified_complete_projection_step() {
    let component = derivative_component(two_row_dynamic_plan());
    let source = component.runtime_view().try_derivative_operation().unwrap();
    let owners = &source.problem().continuous.refresh_owners;
    let steps = source.staged_dependencies().unwrap();
    assert_eq!(settled(owners, &steps), ["assign [0, 1]", "complete"]);
    let StagedRefreshStep::Assignments(schedule) = steps[0] else {
        panic!("the canonical causal warm start must precede projection")
    };
    assert!(std::ptr::eq(
        schedule,
        owners
            .exact_assignment_schedule(source.dependencies().dynamic_causal_sequence)
            .unwrap()
    ));
}

#[test]
fn derivative_operation_reads_its_own_causal_certificate_without_projection() {
    let mut plan = two_row_dynamic_plan();
    plan.causal_solution_certified = true;
    let component = derivative_component(plan);
    let source = component.runtime_view().try_derivative_operation().unwrap();
    let owners = &source.problem().continuous.refresh_owners;
    assert_eq!(
        settled(owners, &source.staged_dependencies().unwrap()),
        ["assign [0, 1]"]
    );
}

#[test]
fn repeated_history_needs_disjoint_parameter_sources() {
    use crate as solve;

    let bind = |dest_p_index, source| solve::PreParamBinding {
        dest_p_index,
        source,
        clock_schedule: None,
    };
    let mut layout = solve::SolveLayout::default();
    assert!(!layout.repeatable_parameter_history());
    layout
        .pre_param_bindings
        .push(bind(4, solve::PreParamSource::P { index: 0 }));
    assert!(layout.repeatable_parameter_history());
    layout
        .pre_param_bindings
        .push(bind(5, solve::PreParamSource::P { index: 4 }));
    assert!(!layout.repeatable_parameter_history());
    layout.pre_param_bindings[1] = bind(5, solve::PreParamSource::Y { index: 0 });
    assert!(!layout.repeatable_parameter_history());
}

#[test]
fn only_a_complete_direct_refresh_has_a_compact_rollback_set() {
    for certified in [false, true] {
        let mut plan = two_row_dynamic_plan();
        plan.causal_solution_certified = certified;
        let component = derivative_component(plan);
        let view = component.runtime_view();
        let problem = view.model();
        let effects = problem.problem.direct_refresh_effects(
            problem.problem.continuous.refresh_owners.derivative(),
            &problem.artifacts.continuous.structural,
        );
        assert_eq!(
            effects.as_ref().map(|effects| effects.rollback_runs()),
            certified.then_some(&[[0, 2]][..])
        );
    }
}

#[test]
fn rollback_size_and_rescue_indices_require_an_owned_plan() {
    let component = derivative_component(two_row_dynamic_plan());
    let view = component.runtime_view();
    let model = view.model();
    let owners = &model.problem.continuous.refresh_owners;
    let structural = &model.artifacts.continuous.structural;
    let layout = model
        .problem
        .refresh_rollback(owners.derivative(), structural)
        .unwrap();
    assert_eq!(layout.scalar_count(), 2);
    assert_eq!(layout.snapshot_index(0), Some(0));
    assert_eq!(layout.snapshot_index(1), Some(1));
    assert_eq!(layout.snapshot_index(2), None);
    assert_eq!(
        model
            .problem
            .refresh_rollback(owners.algebraic(), structural)
            .unwrap()
            .scalar_count(),
        0
    );
    assert!(
        model
            .problem
            .refresh_rollback(&owners.derivative().clone(), structural)
            .is_none()
    );
}

/// The two-row source of `two_output_source`, its second row reading the
/// parameter `p[1]` in place of a constant.
fn parameter_reading_source() -> ComputeBlock {
    let span = rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("refresh_history_test.mo"),
        0,
        1,
    );
    ComputeBlock::from_scalar_program_block(
        crate::ScalarProgramBlock::with_source_span(
            vec![vec![
                crate::LinearOp::LoadY { dst: 0, index: 0 },
                crate::LinearOp::Const { dst: 1, value: 1.0 },
                crate::LinearOp::Binary {
                    dst: 2,
                    op: crate::BinaryOp::Sub,
                    lhs: 0,
                    rhs: 1,
                },
                crate::LinearOp::StoreOutput { src: 2 },
                crate::LinearOp::LoadY { dst: 3, index: 1 },
                crate::LinearOp::LoadP { dst: 4, index: 1 },
                crate::LinearOp::Binary {
                    dst: 5,
                    op: crate::BinaryOp::Sub,
                    lhs: 3,
                    rhs: 4,
                },
                crate::LinearOp::StoreOutput { src: 5 },
            ]],
            rumoca_core::ProvenanceSpan::new(span, "refresh history test").unwrap(),
        )
        .unwrap(),
    )
}

/// A certified two-row algebraic refresh reading `p[1]`, with one pre() history
/// binding that copies `y[0]` into `p[history_destination]`.
fn algebraic_component_with_history(history_destination: usize) -> crate::fmi::FmiComponent {
    let mut plan = two_row_dynamic_plan();
    plan.causal_solution_certified = true;
    let mut model = crate::SolveModel::default();
    model.problem.layout = crate::VarLayout::from_parts(Default::default(), 2, 2);
    model.problem.solve_layout.algebraic_scalar_count = 2;
    model
        .problem
        .solve_layout
        .pre_param_bindings
        .push(crate::PreParamBinding {
            dest_p_index: history_destination,
            source: crate::PreParamSource::Y { index: 0 },
            clock_schedule: None,
        });
    model.initial_y = crate::SolveInitialValues::repeat(0.0, 2).unwrap();
    model.problem.continuous.implicit_rhs = parameter_reading_source();
    model.problem.continuous.implicit_row_targets =
        vec![Some(crate::scalar_slot_y(0)), Some(crate::scalar_slot_y(1))].into();
    model.problem.continuous.algebraic_projection_plan.blocks = (0..2)
        .map(|row| crate::AlgebraicProjectionBlock {
            rows: vec![row],
            y_indices: vec![row],
            ..Default::default()
        })
        .collect::<Vec<_>>()
        .into();
    model.problem.continuous.refresh_owners = ContinuousRefreshOwners::checked_for_source(
        &model.problem.continuous.implicit_rhs,
        plan,
        RefreshPlan::default(),
        RefreshPlan::default(),
        RefreshPlan::default(),
        RefreshPlan::default(),
        Vec::new(),
    )
    .unwrap();
    crate::fmi::FmiComponent::construct(model, Vec::new()).unwrap()
}

/// A settled projection survives a pre() history copy only while the refresh
/// reads no history destination: a copy into the unread `p[0]` keeps it, a
/// copy into the `p[1]` the second row reads does not.
#[test]
fn a_history_copy_keeps_the_projection_only_while_the_refresh_reads_no_history() {
    for (history_destination, valid) in [(0, true), (1, false)] {
        let component = algebraic_component_with_history(history_destination);
        let view = component.runtime_view();
        let problem = view.model();
        assert_eq!(
            problem
                .problem
                .projection_valid_after_history_copy(&problem.artifacts.continuous.structural),
            valid,
            "history copied into p[{history_destination}]"
        );
    }
}

#[test]
fn event_scope_requires_coverage_of_each_history_source_and_loses_it_with_delays() {
    let component = algebraic_component_with_history(0);
    let model = component.runtime_view().model();
    let structural = &model.artifacts.continuous.structural;
    let mut problem = model.problem.clone();
    let full = problem.continuous.refresh_owners.algebraic().clone();
    let event = RefreshPlan {
        rows: vec![grouped_row(0, 0, 1)],
        causal_seed_rows: selection(1, [0]),
        dynamic_causal_seed_rows: selection(1, [0]),
        causal_solution_certified: true,
        ..RefreshPlan::default()
    };
    problem.continuous.refresh_owners = ContinuousRefreshOwners::checked_for_source(
        &problem.continuous.implicit_rhs,
        full,
        RefreshPlan::default(),
        RefreshPlan::default(),
        event,
        RefreshPlan::default(),
        vec![],
    )
    .unwrap();
    assert!(problem.event_covers_history(structural));
    let mut omitted = problem.clone();
    omitted.solve_layout.pre_param_bindings[0].source = crate::PreParamSource::Y { index: 1 };
    assert!(!omitted.event_covers_history(structural));
    problem.events.delays.value_parameter_indices.push(0);
    assert!(!problem.event_covers_history(structural));
}

#[test]
fn disjoint_public_observations_keep_the_direct_algebraic_refresh() {
    let component = algebraic_component_with_history(0);
    let model = component.runtime_view().model();
    let artifacts = &model.artifacts.continuous.structural;
    let mut problem = model.problem.clone();
    problem.discrete.observation_refresh = vec![true];
    problem.discrete.update_targets = vec![crate::scalar_slot_p(0)];
    assert!(problem.reuses_public_observation_refresh(artifacts));

    problem.discrete.update_targets[0] = crate::scalar_slot_p(1);
    assert!(!problem.reuses_public_observation_refresh(artifacts));

    problem.discrete.update_targets[0] = crate::scalar_slot_p(0);
    problem.discrete.observation_refresh_reads_y = true;
    assert!(!problem.reuses_public_observation_refresh(artifacts));
}

#[test]
fn endpoint_remainder_requires_the_predecessors_own_dependencies_to_be_settled() {
    let proof_for = |first: usize| {
        let mut full = two_row_dynamic_plan();
        full.causal_seed_rows = full.dynamic_causal_seed_rows.clone();
        full.causal_solution_certified = true;
        let mut derivative = full.clone();
        derivative.causal_seed_rows = selection(2, [first]);
        derivative.dynamic_causal_seed_rows = selection(2, [first]);
        ContinuousRefreshOwners::checked_for_source(
            &two_output_source(true),
            full,
            derivative,
            RefreshPlan::default(),
            RefreshPlan::default(),
            RefreshPlan::default(),
            Vec::new(),
        )
        .unwrap()
    };
    let structural = crate::ContinuousStructuralArtifacts::default();
    let ordered = proof_for(0);
    let steps = ordered
        .algebraic_remainder_steps(&structural)
        .expect("first coordinate already settled");
    assert_eq!(settled(&ordered, &steps), ["assign [1]"]);
    let reversed = proof_for(1);
    assert!(
        reversed.algebraic_remainder_steps(&structural).is_none(),
        "the second output reads the first one, which a derivative-only refresh has not settled"
    );
}
