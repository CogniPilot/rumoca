use super::*;
use solve::*;

fn parameter_observation_layout() -> SolveLayout {
    let roles = [
        SolveVariableStorageRole::Parameter,
        SolveVariableStorageRole::ExternalInput,
    ];
    let value_kind = SolveVariableValueKind::Real;
    SolveLayout {
        parameter_count: 1,
        compiled_parameter_len: 2,
        input_scalar_names: ["drive".to_owned()].into_iter().collect(),
        variable_storage_runs: roles
            .into_iter()
            .enumerate()
            .map(|(index, role)| SolveVariableStorageRun {
                base: scalar_slot_p(index),
                scalar_count: 1,
                role,
                value_kind,
            })
            .collect(),
        variable_declarations: roles
            .into_iter()
            .map(|role| SolveVariableDeclaration::new(role, value_kind))
            .collect(),
        ..Default::default()
    }
}

/// A checked error predicate on a calibration parameter, with a separate writable input.
fn parameter_observation_fixture() -> solve::SolveModel {
    let span = rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("parameter_observation.mo"),
        1,
        2,
    );
    let arithmetic =
        SolveArithmeticProfile::construct(SolveRealFormat::Binary64, SolveIntegerDomain::FULL);
    let mut calls = SolvePureCallTable::builder(arithmetic);
    calls
        .add_owner(
            SolvePureCallIdentity::issued(std::num::NonZeroU64::new(1).unwrap()),
            vec![SolveValueType::scalar(SolveScalarType::real(arithmetic))],
            vec![SolvePureCallOutput::assertion_predicate_at_level(
                SolveAssertionLevel::Error,
            )],
            span,
            |body, inputs, outputs| {
                let calibration = body.load(inputs[0], span)?;
                let zero = body.constant(SolveValue::real(arithmetic, 0.0), span)?;
                let valid =
                    body.compare(SolveCompareOperator::GreaterEqual, calibration, zero, span)?;
                let assertion = body.assertion_output(0, span)?;
                body.check_assertion(assertion, valid, &[], span, |_, _, _| Ok(()))?;
                body.store(outputs[0], valid, span)
            },
        )
        .unwrap();
    let pure_calls = calls.finish();
    let site = pure_calls.owners()[0].call_site();
    let observation = SolveAssertionObservationSite::new(site.clone()).unwrap();
    SolveModel {
        parameters: vec![1.0, 0.0].into(),
        problem: SolveProblem {
            layout: VarLayout::from_parts(Default::default(), 0, 2),
            solve_layout: parameter_observation_layout(),
            events: SolveEventPartition {
                action_conditions: ScalarProgramBlock::with_program_spans(
                    vec![vec![
                        LinearOp::LoadP { dst: 0, index: 0 },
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
                .unwrap(),
                actions: vec![SolveEventAction {
                    kind: SolveEventActionKind::Assert,
                    message: SolveEventMessage {
                        parts: vec![SolveEventMessagePart::Text("invalid calibration".into())],
                    },
                    span,
                    origin: "authored assertion".into(),
                    clock_owner: None,
                    assertion_projection: SolveAssertionActionProjection::new(site, 0),
                }],
                ..Default::default()
            },
            ..Default::default()
        },
        pure_calls,
        ..Default::default()
    }
}

fn initialized_parameter_observation_kernel(model: &solve::SolveModel) -> SolveMeKernel {
    let mut kernel = instantiate(model);
    kernel.enter_initialization_mode().unwrap();
    assert!(kernel.observe().unwrap().parameter_stamp.is_none());
    kernel.exit_initialization_mode().unwrap();
    kernel.update_discrete_states().unwrap();
    kernel.enter_continuous_time_mode().unwrap();
    kernel
}

#[test]
fn owned_parameter_observations_are_isolated_from_other_instances_and_raw_coordinates() {
    let model = parameter_observation_fixture();
    let kernel = initialized_parameter_observation_kernel(&model);
    let initial = kernel.observe().unwrap();
    let initial_revision = initial.parameter_stamp.expect("proved parameter inputs");
    assert_eq!(
        kernel
            .parameter_observations
            .test_passed(Some(initial_revision), 0),
        Some(false),
    );
    kernel.report_warnings(&initial).unwrap();
    assert_eq!(
        kernel
            .parameter_observations
            .test_passed(Some(initial_revision), 0),
        Some(true),
    );
    kernel.report_warnings(&initial).unwrap();

    let other = initialized_parameter_observation_kernel(&model);
    assert_eq!(
        other.observe().unwrap().parameter_stamp,
        Some(initial_revision)
    );
    assert!(
        other
            .report_warnings(&initial)
            .unwrap_err()
            .to_string()
            .contains("different ME instance")
    );
    assert_eq!(
        other
            .parameter_observations
            .test_passed(Some(initial_revision), 0),
        Some(false),
    );
    assert!(matches!(
        kernel.runtime.observe_assertions(&[], &[-2.0, 0.0], initial.time),
        Ok(EventActionOutcome::AssertionFailed { message, .. }) if message == "invalid calibration"
    ));
    assert_eq!(
        kernel
            .parameter_observations
            .test_passed(Some(initial_revision), 0),
        Some(true),
    );
}

#[test]
fn owned_parameter_observations_follow_same_time_writes_and_restore() {
    let mut kernel = initialized_parameter_observation_kernel(&parameter_observation_fixture());
    let initial = kernel.observe().unwrap();
    assert!(initial.parameter_stamp.is_some());
    kernel.report_warnings(&initial).unwrap();
    let saved = kernel.fmu_state().unwrap();
    let drive = kernel.value_reference("drive").unwrap();
    kernel.set_float64(&[drive], &[4.0]).unwrap();
    let disjoint = kernel.observe().unwrap();
    assert_eq!(disjoint.time, initial.time);
    assert_eq!(disjoint.parameter_stamp, initial.parameter_stamp);
    kernel.report_warnings(&disjoint).unwrap();

    // Exercise the validated write boundary with a resolved internal reference
    // to the tracked lane. Public reference lookup still exposes only inputs.
    let calibration = MeValueRef {
        backing: MeFloat64Backing::InputParameter(0),
        instance_brand: Rc::clone(&initial.instance_brand),
    };
    assert!(
        kernel
            .set_float64(std::slice::from_ref(&calibration), &[f64::NAN])
            .is_err()
    );
    assert_eq!(
        kernel.observe().unwrap().parameter_stamp,
        initial.parameter_stamp
    );
    kernel.set_float64(&[calibration], &[-1.0]).unwrap();
    let invalid = kernel.observe().unwrap();
    assert_eq!(invalid.time, initial.time);
    assert_ne!(invalid.parameter_stamp, initial.parameter_stamp);
    kernel.report_warnings(&initial).unwrap();
    assert!(
        kernel
            .report_warnings(&invalid)
            .unwrap_err()
            .to_string()
            .contains("invalid calibration")
    );
    assert_eq!(
        kernel
            .parameter_observations
            .test_passed(invalid.parameter_stamp, 0),
        Some(false),
    );

    kernel.reset_to_fmu_state(&saved).unwrap();
    let restored = kernel.observe().unwrap();
    assert_eq!(restored.time, initial.time);
    assert_ne!(restored.parameter_stamp, initial.parameter_stamp);
    assert_ne!(restored.parameter_stamp, invalid.parameter_stamp);
    assert!(
        kernel
            .report_warnings(&invalid)
            .unwrap_err()
            .to_string()
            .contains("invalid calibration")
    );
    assert_eq!(
        kernel
            .parameter_observations
            .test_passed(restored.parameter_stamp, 0),
        Some(false),
    );
    kernel.report_warnings(&restored).unwrap();
    assert_eq!(
        kernel
            .parameter_observations
            .test_passed(restored.parameter_stamp, 0),
        Some(true),
    );
}

fn add_calibration_root(model: &mut SolveModel) {
    let events = &mut model.problem.events;
    let action = &events.action_conditions.programs()[0];
    let span = events.actions[0].span;
    events.root_conditions = ScalarProgramBlock::with_program_spans(
        vec![vec![
            action[0].clone(),
            action[1].clone(),
            LinearOp::Const { dst: 2, value: 1.0 },
            LinearOp::Const {
                dst: 3,
                value: -1.0,
            },
            LinearOp::Select {
                dst: 4,
                cond: 1,
                if_true: 2,
                if_false: 3,
            },
            LinearOp::StoreOutput { src: 4 },
        ]],
        vec![span],
    )
    .unwrap();
    events.root_relation_memory_targets = vec![None];
}

#[test]
fn owned_event_actions_supply_the_root_projection_until_the_next_write() {
    let mut model = parameter_observation_fixture();
    add_calibration_root(&mut model);
    let mut kernel = initialized_parameter_observation_kernel(&model);
    let entry = MeEventEntry {
        cause: MeEventCause::InputEvent,
        event_time: 0.0,
        horizon: 0.0,
    };
    let stamp = kernel.parameter_observation_stamp();
    assert_eq!(
        kernel.parameter_observations.test_passed(stamp, 0),
        Some(false)
    );
    kernel.enter_event_mode(entry).unwrap();
    kernel.update_discrete_states().unwrap();
    kernel.enter_continuous_time_mode().unwrap();
    let stamp = kernel.parameter_observation_stamp();
    // The ordinary native event action, without a public output check, owns the receipt.
    assert_eq!(
        kernel.parameter_observations.test_passed(stamp, 0),
        Some(true)
    );
    assert_eq!(
        kernel.parameter_observations.test_root_outputs(stamp, 0),
        Some(&[1.0][..])
    );
    assert_eq!(
        kernel
            .runtime
            .eval_root_conditions_from_solver_y(0.0, &[], &[-1.0, 0.0])
            .unwrap(),
        [-1.0],
    );
    let execution = kernel
        .runtime
        .scalar_instance_execution(&kernel.parameter_observations, stamp)
        .unwrap();
    assert_eq!(
        execution
            .eval_root_conditions_from_solver_y(0.0, &[], &kernel.params)
            .unwrap(),
        [1.0]
    );
    let calibration = MeValueRef {
        backing: MeFloat64Backing::InputParameter(0),
        instance_brand: Rc::clone(&kernel.instance_brand),
    };
    kernel.enter_event_mode(entry).unwrap();
    kernel.set_float64(&[calibration], &[-1.0]).unwrap();
    assert_eq!(
        kernel.parameter_observations.test_root_outputs(stamp, 0),
        None
    );
    let error = kernel.update_discrete_states().unwrap_err();
    assert!(error.to_string().contains("invalid calibration"));
}

#[test]
fn a_raw_event_projection_checks_parameter_changes_made_by_its_callback() {
    let kernel = initialized_parameter_observation_kernel(&parameter_observation_fixture());
    let observation = kernel.observe().unwrap();
    kernel.report_warnings(&observation).unwrap();
    let stamp = observation.parameter_stamp;
    assert_eq!(
        kernel.parameter_observations.test_passed(stamp, 0),
        Some(true)
    );

    let pre = kernel.params.clone();
    let mut params = pre.clone();
    let outcome = kernel
        .runtime
        .apply_projected_event_update(
            ProjectedEventUpdateInput {
                y: &mut [],
                p: &mut params,
                t: 0.0,
                tol: kernel.tolerance,
                event_pre_y: &[],
                event_pre_p: &pre,
                max_iters: 1,
                row_filter: EventUpdateRowFilter::Hold,
                root_relation_overrides: &mut Vec::new(),
            },
            |_, values| {
                values[0] = -1.0;
                Ok(false)
            },
        )
        .unwrap();
    assert!(
        matches!(outcome, EventActionOutcome::AssertionFailed { message, .. } if message == "invalid calibration")
    );
    assert_eq!(
        kernel.parameter_observations.test_passed(stamp, 0),
        Some(true)
    );
}
