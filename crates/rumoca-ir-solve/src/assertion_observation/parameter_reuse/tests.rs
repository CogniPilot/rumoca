use super::*;
use crate::{
    ScalarProgramBlock, SolveArithmeticProfile, SolveAssertionActionProjection,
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
