use super::*;
use crate::{
    Reg, ScalarProgramBlock, SolveArithmeticProfile, SolveAssertionActionProjection,
    SolveAssertionObservationSite, SolveEventAction, SolveEventMessage, SolveEventMessagePart,
    SolveIntegerDomain, SolvePureCallIdentity, SolvePureCallOutput, SolvePureCallTable,
    SolveRealFormat, SolveScalarType, SolveValue, SolveValueType, SolveVariableDeclaration,
    SolveVariableStorageRun, SolveVariableValueKind, VarLayout, scalar_slot_p,
};
use rumoca_core::{SourceId, Span};
use std::num::NonZeroU64;

fn fixture(
    input: LinearOp,
    role: SolveVariableStorageRole,
    level: SolveAssertionLevel,
) -> SolveModel {
    let span = Span::from_offsets(SourceId::from_source_name("parameter_checks.mo"), 3, 5);
    let profile =
        SolveArithmeticProfile::construct(SolveRealFormat::Binary64, SolveIntegerDomain::FULL);
    let mut calls = SolvePureCallTable::builder(profile);
    calls
        .add_owner(
            SolvePureCallIdentity::issued(NonZeroU64::new(1).unwrap()),
            vec![SolveValueType::scalar(SolveScalarType::real(profile))],
            vec![SolvePureCallOutput::assertion_predicate_at_level(level)],
            span,
            |body, _inputs, outputs| {
                let predicate = body.constant(SolveValue::boolean(true), span)?;
                let assertion = body.assertion_output(0, span)?;
                body.check_assertion(assertion, predicate, &[], span, |_, _, _| Ok(()))?;
                body.store(outputs[0], predicate, span)
            },
        )
        .unwrap();
    let pure_calls = calls.finish();
    let site = pure_calls.owners()[0].call_site();
    let observation = SolveAssertionObservationSite::new(site.clone()).unwrap();
    let mut model = SolveModel {
        pure_calls,
        ..SolveModel::default()
    };
    model.problem.layout = VarLayout::from_parts(Default::default(), 0, 2);
    model
        .problem
        .solve_layout
        .variable_storage_runs
        .push(SolveVariableStorageRun {
            base: scalar_slot_p(0),
            scalar_count: 1,
            role,
            value_kind: SolveVariableValueKind::Real,
        });
    model
        .problem
        .solve_layout
        .variable_declarations
        .push(SolveVariableDeclaration::new(
            role,
            SolveVariableValueKind::Real,
        ));
    model.problem.events.action_conditions = ScalarProgramBlock::with_program_spans(
        vec![vec![
            input,
            LinearOp::PureCallObservation {
                dst_start: 1,
                input_starts: vec![0].into(),
                site: observation,
            },
            LinearOp::Unary {
                dst: 2,
                op: UnaryOp::Not,
                arg: 1,
            },
            LinearOp::StoreOutput { src: 2 },
        ]],
        vec![span],
    )
    .unwrap();
    model.problem.events.actions.push(SolveEventAction {
        kind: match level {
            SolveAssertionLevel::Error => SolveEventActionKind::Assert,
            SolveAssertionLevel::Warning => SolveEventActionKind::Warning,
        },
        message: SolveEventMessage {
            parts: vec![SolveEventMessagePart::Text("invalid calibration".into())],
        },
        span,
        origin: "authored assertion".into(),
        clock_owner: None,
        assertion_projection: SolveAssertionActionProjection::new(site, 0),
    });
    model
}

#[test]
fn only_complete_success_can_reuse_the_exact_parameter_bits() {
    let model = fixture(
        LinearOp::LoadP { dst: 0, index: 0 },
        SolveVariableStorageRole::Parameter,
        SolveAssertionLevel::Error,
    );
    let mut cache = ParameterAssertionReceipts::new(&model);
    let parameters = [0.0, 4.0];
    assert!(!cache.is_empty());
    assert!(!cache.reuse(0, &parameters));
    cache.record(0, &parameters, &[], &[0.0]);
    cache.record(0, &parameters, &[(0, 0)], &[1.0]);
    assert!(!cache.reuse(0, &parameters));
    cache.record(0, &parameters, &[(0, 0)], &[0.0]);
    assert!(cache.reuse(0, &parameters));
    assert!(cache.reuse(0, &[0.0, 8.0]));
    assert!(!cache.reuse(0, &[-0.0, 4.0]));
    assert!(!cache.reuse(0, &parameters));
    cache.record(0, &parameters, &[(0, 0)], &[0.0]);
    assert!(!cache.reuse(0, &[1.0, 4.0]));
    cache.record(0, &parameters, &[(0, 0)], &[0.0]);
    assert!(!cache.reuse(0, &[]));
}

#[test]
fn owned_epochs_require_the_complete_parameter_read_set_to_be_unwritten() {
    let mut model = fixture(
        LinearOp::LoadP { dst: 0, index: 0 },
        SolveVariableStorageRole::Parameter,
        SolveAssertionLevel::Error,
    );
    model.problem.discrete.update_targets.push(scalar_slot_p(1));
    let plan = ParameterAssertionReuse::derive(&model);
    assert!(!plan.can_track_external_writes(0));
    let plan = ParameterAssertionReuse::derive_for_owned_coordinates(&model);
    assert!(plan.can_track_external_writes(0));
    assert!(!plan.tracked_external_write_overlaps(1..2));
    assert!(plan.tracked_external_write_overlaps(0..2));
    assert!(!plan.tracked_external_write_overlaps(0..0));

    // A lagged or clock-partition intermediate may change P without any
    // importer call. Such a coordinate must stay on the exact-key path.
    model
        .problem
        .discrete
        .clock_partition_intermediate_targets
        .push(scalar_slot_p(0));
    let plan = ParameterAssertionReuse::derive_for_owned_coordinates(&model);
    assert!(!plan.can_track_external_writes(0));
}

#[test]
fn observed_bindings_require_closed_and_acyclic_parameter_predecessors() {
    let load = |index| LinearOp::LoadP { dst: 0, index };
    let mut model = fixture(
        load(2),
        SolveVariableStorageRole::Parameter,
        SolveAssertionLevel::Error,
    );
    model.problem.layout = VarLayout::from_parts(Default::default(), 0, 3);
    model.problem.solve_layout.variable_storage_runs[0].scalar_count = 3;
    // Store p[2] from p[1] first in source order, where p[1] can only become
    // a settled predecessor after resolving its own input.
    let span = model
        .problem
        .events
        .action_conditions
        .program_span(0)
        .unwrap();
    let set_bindings = |model: &mut SolveModel, predecessor: LinearOp| {
        model.problem.initialization =
            crate::InitializationSolveSystem::construct(crate::InitializationSystemInput {
                update_rhs: ScalarProgramBlock::with_program_spans(
                    vec![
                        vec![load(1), LinearOp::StoreOutput { src: 0 }],
                        vec![predecessor, LinearOp::StoreOutput { src: 0 }],
                    ],
                    vec![span; 2],
                )
                .unwrap(),
                update_targets: vec![scalar_slot_p(2), scalar_slot_p(1)],
                ..Default::default()
            })
            .unwrap();
    };
    set_bindings(&mut model, load(0));
    let tracked = ParameterAssertionReuse::derive_for_observed_binding_commits(&model);
    assert!(tracked.can_track_external_writes(0));
    assert!(tracked.observes_binding_commit(2));
    assert!(!tracked.observes_binding_commit(1));
    assert!(
        !ParameterAssertionReuse::derive_for_owned_coordinates(&model).can_track_external_writes(0)
    );

    // A cycle, a time read, or a writer outside the binding schedule all
    // require the existing exact-key path.
    for predecessor in [load(2), LinearOp::LoadTime { dst: 0 }] {
        set_bindings(&mut model, predecessor);
        let plan = ParameterAssertionReuse::derive_for_observed_binding_commits(&model);
        assert!(!plan.can_track_external_writes(0));
        assert!(!plan.observes_binding_commit(2));
    }
    set_bindings(&mut model, load(0));
    model.problem.discrete.update_targets.push(scalar_slot_p(0));
    let plan = ParameterAssertionReuse::derive_for_observed_binding_commits(&model);
    assert!(!plan.can_track_external_writes(0));
    assert!(!plan.observes_binding_commit(2));
}

#[test]
fn live_inputs_time_discrete_memory_and_warnings_keep_their_observations() {
    for (operation, role, level) in [
        (
            LinearOp::LoadP { dst: 0, index: 0 },
            SolveVariableStorageRole::ExternalInput,
            SolveAssertionLevel::Error,
        ),
        (
            LinearOp::LoadP { dst: 0, index: 0 },
            SolveVariableStorageRole::DiscreteReal,
            SolveAssertionLevel::Error,
        ),
        (
            LinearOp::LoadTime { dst: 0 },
            SolveVariableStorageRole::Parameter,
            SolveAssertionLevel::Error,
        ),
        (
            LinearOp::LoadP { dst: 0, index: 0 },
            SolveVariableStorageRole::Parameter,
            SolveAssertionLevel::Warning,
        ),
    ] {
        let model = fixture(operation, role, level);
        assert!(ParameterAssertionReceipts::new(&model).is_empty());
    }
}

fn add_root(model: &mut SolveModel, root_input: LinearOp, root_on_success: Reg) {
    let actions = &model.problem.events.action_conditions;
    let root = vec![
        root_input,
        actions.programs()[0][1].clone(),
        LinearOp::Const {
            dst: 2,
            value: -1.0,
        },
        LinearOp::Const { dst: 3, value: 1.0 },
        LinearOp::Select {
            dst: 4,
            cond: 1,
            if_true: root_on_success,
            if_false: 3,
        },
        LinearOp::StoreOutput { src: 4 },
    ];
    let span = actions.program_span(0).unwrap();
    model.problem.events.root_conditions =
        ScalarProgramBlock::with_program_spans(vec![root], vec![span]).unwrap();
}

#[test]
fn roots_can_only_read_the_matching_successful_action_at_identical_bits() {
    let load = |index| LinearOp::LoadP { dst: 0, index };
    let mut model = fixture(
        load(0),
        SolveVariableStorageRole::Parameter,
        SolveAssertionLevel::Error,
    );
    add_root(&mut model, load(0), 2);
    let mut cache = ParameterAssertionReceipts::new(&model);
    let parameters = [2.0, 4.0];
    assert!(cache.root_outputs(0, &parameters).is_none());
    cache.record(0, &parameters, &[(0, 0)], &[1.0]);
    assert!(cache.root_outputs(0, &parameters).is_none());
    cache.record(0, &parameters, &[(0, 0)], &[0.0]);
    assert_eq!(cache.root_outputs(0, &parameters), Some(&[-1.0][..]));
    assert!(cache.root_outputs(0, &[3.0, 4.0]).is_none());

    for (root_input, root_on_success) in [
        (load(1), 2),
        (load(0), 0),
        (LinearOp::LoadTime { dst: 0 }, 2),
    ] {
        add_root(&mut model, root_input, root_on_success);
        let mut cache = ParameterAssertionReceipts::new(&model);
        cache.record(0, &parameters, &[(0, 0)], &[0.0]);
        assert!(cache.root_outputs(0, &parameters).is_none());
    }
}
