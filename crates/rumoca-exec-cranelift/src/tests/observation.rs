//! Assertion observations execute in the native expression program: the
//! predicates they publish match the typed interpreter's checked event-action
//! observation, on a passing and on a failing assertion.

use super::*;
use rumoca_eval_solve::{CheckedEventObservationContext, RowEvalContext};
use rumoca_ir_solve::{
    SolveArithmeticProfile, SolveAssertionActionProjection, SolveAssertionLevel,
    SolveAssertionObservationSite, SolveBinaryOperator, SolveCompareOperator, SolveEventAction,
    SolveEventActionKind, SolveEventMessage, SolveEventMessagePart, SolveIntegerDomain,
    SolvePureCallIdentity, SolvePureCallOutput, SolvePureCallSite, SolvePureCallTable,
    SolveRealFormat, SolveScalarType, SolveStringConversionFormat, SolveStringConversionSource,
    SolveValue, SolveValueType,
};

fn arithmetic() -> SolveArithmeticProfile {
    SolveArithmeticProfile::construct(SolveRealFormat::Binary64, SolveIntegerDomain::FULL)
}

fn real_type() -> SolveValueType {
    SolveValueType::scalar(SolveScalarType::real(arithmetic()))
}

fn boolean_type() -> SolveValueType {
    SolveValueType::scalar(SolveScalarType::Boolean)
}

/// One owner: result `2 x`, an assertion on `ok` capturing `x`, the predicate
/// and the failed-only message value, in that output order.
fn observed_table() -> SolvePureCallTable {
    let span = fixture_span();
    SolvePureCallTable::construct(arithmetic(), |table| {
        table.add_owner(
            SolvePureCallIdentity::issued(NonZeroU64::new(1).unwrap()),
            vec![real_type(), boolean_type()],
            vec![
                SolvePureCallOutput::result(real_type()),
                SolvePureCallOutput::assertion_predicate_at_level(SolveAssertionLevel::Error),
                SolvePureCallOutput::assertion_message_value(real_type(), 1),
            ],
            span,
            |b, inputs, outputs| {
                let x = b.load(inputs[0], span)?;
                let ok = b.load(inputs[1], span)?;
                let predicate = b.assertion_output(1, span)?;
                let message =
                    b.check_assertion(predicate, ok, &[x], span, |m, captures, out| {
                        let value = m.load(captures[0], span)?;
                        m.store(out[0], value, span)
                    })?;
                let two = b.constant(SolveValue::real(arithmetic(), 2.0), span)?;
                let doubled = b.binary(SolveBinaryOperator::Multiply, x, two, span)?;
                b.store(outputs[0], doubled, span)?;
                b.store(outputs[1], ok, span)?;
                b.store(outputs[2], message[0], span)
            },
        )?;
        Ok(())
    })
    .unwrap()
}

/// Loads `x` into register 0 and `ok` from parameter 0 into register 1, runs
/// `call`, and stores register `output`.
fn invocation(call: LinearOp, output: u32) -> Vec<LinearOp> {
    vec![
        LinearOp::Const { dst: 0, value: 3.5 },
        LinearOp::LoadP { dst: 1, index: 0 },
        call,
        LinearOp::StoreOutput { src: output },
    ]
}

fn pure_call(site: &SolvePureCallSite) -> LinearOp {
    LinearOp::PureCall {
        dst_start: 2,
        input_starts: Box::new([0, 1]),
        site: site.clone(),
    }
}

fn observation(site: &SolvePureCallSite) -> LinearOp {
    LinearOp::PureCallObservation {
        dst_start: 2,
        input_starts: Box::new([0, 1]),
        site: SolveAssertionObservationSite::new(site.clone()).unwrap(),
    }
}

/// The scheduled assertion: its message formats the captured `x`.
fn action(site: &SolvePureCallSite) -> SolveEventAction {
    SolveEventAction {
        kind: SolveEventActionKind::Assert,
        message: SolveEventMessage {
            parts: vec![
                SolveEventMessagePart::Text("captured ".to_owned()),
                SolveEventMessagePart::Conversion {
                    value: invocation(pure_call(site), 4),
                    source: SolveStringConversionSource::Real,
                    format: SolveStringConversionFormat::Options {
                        minimum_length: None,
                        left_justified: None,
                        significant_digits: None,
                    },
                },
            ],
        },
        span: fixture_span(),
        origin: "authored assertion".to_owned(),
        clock_owner: None,
        assertion_projection: SolveAssertionActionProjection::new(site.clone(), 1),
    }
}

fn interpreted(
    table: &SolvePureCallTable,
    block: &ScalarProgramBlock,
    actions: &[SolveEventAction],
    ok: f64,
) -> (f64, Vec<String>) {
    let observations = CheckedEventObservationContext::construct(table, block, actions).unwrap();
    let context = RowEvalContext {
        pure_calls: Some(table),
        event_observations: Some(&observations),
        ..Default::default()
    };
    let mut out = [f64::NAN];
    rumoca_eval_solve::eval_scalar_program_block_with_context(
        block,
        &[],
        &[ok],
        0.0,
        context,
        &mut out,
    )
    .unwrap();
    let messages = observations
        .take_reports()
        .into_iter()
        .map(|report| report.message)
        .collect();
    (out[0], messages)
}

#[test]
fn native_observation_publishes_the_interpreter_predicates_on_pass_and_fail() {
    let table = observed_table();
    let site = table.owners()[0].call_site();
    let actions = [action(&site)];
    let block = ScalarProgramBlock::with_program_spans(
        vec![invocation(observation(&site), 2)],
        vec![fixture_span()],
    )
    .unwrap();
    let pure_calls = compile_pure_call_table(&table).unwrap();
    assert!(
        pure_calls
            .owner_support(site.owner())
            .unwrap()
            .primal()
            .is_native()
    );
    let compiled =
        compile_expression_scalar_program_block_with_pure_calls(&block, &pure_calls).unwrap();
    for ok in [1.0, 0.0] {
        let (expected, messages) = interpreted(&table, &block, &actions, ok);
        let mut native = [f64::NAN];
        compiled.call(&[], &[ok], 0.0, &mut native).unwrap();
        assert_eq!(native, [expected], "ok {ok}");
        // The interpreter reports the authored message exactly when the
        // predicate is zero; the native row owns the predicate alone.
        assert_eq!(messages.len(), usize::from(ok == 0.0), "ok {ok}");
        if ok == 0.0 {
            assert_eq!(messages, ["captured 3.5"]);
        }
    }
}

#[test]
fn native_observation_and_an_ordinary_call_of_one_owner_publish_independently() {
    let table = observed_table();
    let site = table.owners()[0].call_site();
    let program = vec![
        LinearOp::Const { dst: 0, value: 3.5 },
        LinearOp::LoadP { dst: 1, index: 0 },
        pure_call(&site),
        LinearOp::PureCallObservation {
            dst_start: 5,
            input_starts: Box::new([0, 1]),
            site: SolveAssertionObservationSite::new(site.clone()).unwrap(),
        },
        LinearOp::Binary {
            dst: 6,
            op: rumoca_ir_solve::BinaryOp::Add,
            lhs: 2,
            rhs: 5,
        },
        LinearOp::StoreOutput { src: 6 },
    ];
    let block =
        ScalarProgramBlock::with_program_spans(vec![program], vec![fixture_span()]).unwrap();
    let pure_calls = compile_pure_call_table(&table).unwrap();
    let compiled =
        compile_expression_scalar_program_block_with_pure_calls(&block, &pure_calls).unwrap();
    for (ok, expected) in [(1.0, 8.0), (0.0, 7.0)] {
        let mut native = [f64::NAN];
        compiled.call(&[], &[ok], 0.0, &mut native).unwrap();
        assert_eq!(native, [expected], "ok {ok}");
    }
}

/// Two Error-level assertions on Boolean inputs `a` and `b`, then an Integer
/// quotient by zero: a value row faults after either assertion fails, while an
/// observation stops at the first failed one and evaluates nothing after it.
/// Outputs: result, predicate `a` (1), its message (2), predicate `b` (3), its
/// message (4).
fn two_assertions_then_fault_table() -> SolvePureCallTable {
    let span = fixture_span();
    let integer = SolveValueType::scalar(SolveScalarType::integer(arithmetic()));
    SolvePureCallTable::construct(arithmetic(), |table| {
        table.add_owner(
            SolvePureCallIdentity::issued(NonZeroU64::new(1).unwrap()),
            vec![boolean_type(), boolean_type()],
            vec![
                SolvePureCallOutput::result(integer.clone()),
                SolvePureCallOutput::assertion_predicate_at_level(SolveAssertionLevel::Error),
                SolvePureCallOutput::assertion_message_value(integer.clone(), 1),
                SolvePureCallOutput::assertion_predicate_at_level(SolveAssertionLevel::Error),
                SolvePureCallOutput::assertion_message_value(integer.clone(), 1),
            ],
            span,
            |b, inputs, outputs| {
                let a = b.load(inputs[0], span)?;
                let second = b.load(inputs[1], span)?;
                let mut messages = Vec::new();
                for (predicate, condition) in [(1, a), (3, second)] {
                    messages.push(seventeen_on_failure(b, predicate, condition)?);
                }
                let one = b.constant(SolveValue::integer(arithmetic(), 1).unwrap(), span)?;
                let zero = b.constant(SolveValue::integer(arithmetic(), 0).unwrap(), span)?;
                let quotient = b.binary(SolveBinaryOperator::IntegerQuotient, one, zero, span)?;
                b.store(outputs[0], quotient, span)?;
                b.store(outputs[1], a, span)?;
                b.store(outputs[2], messages[0], span)?;
                b.store(outputs[3], second, span)?;
                b.store(outputs[4], messages[1], span)
            },
        )?;
        Ok(())
    })
    .unwrap()
}

fn integer_message_action(site: &SolvePureCallSite, predicate: usize) -> SolveEventAction {
    let message = LinearOp::StoreOutput {
        src: 2 + predicate as u32 + 1,
    };
    SolveEventAction {
        kind: SolveEventActionKind::Assert,
        message: SolveEventMessage {
            parts: vec![SolveEventMessagePart::Conversion {
                value: vec![
                    LinearOp::LoadP { dst: 0, index: 0 },
                    LinearOp::LoadP { dst: 1, index: 1 },
                    LinearOp::PureCall {
                        dst_start: 2,
                        input_starts: Box::new([0, 1]),
                        site: site.clone(),
                    },
                    message,
                ],
                source: SolveStringConversionSource::Integer,
                format: SolveStringConversionFormat::Options {
                    minimum_length: None,
                    left_justified: None,
                    significant_digits: None,
                },
            }],
        },
        span: fixture_span(),
        origin: "authored assertion".to_owned(),
        clock_owner: None,
        assertion_projection: SolveAssertionActionProjection::new(site.clone(), predicate),
    }
}

/// The observation program of one call over parameters `a` and `b`, storing
/// each predicate in order.
fn two_predicate_block(site: &SolvePureCallSite) -> ScalarProgramBlock {
    let program = |which: u32| {
        vec![
            LinearOp::LoadP { dst: 0, index: 0 },
            LinearOp::LoadP { dst: 1, index: 1 },
            LinearOp::PureCallObservation {
                dst_start: 2,
                input_starts: Box::new([0, 1]),
                site: SolveAssertionObservationSite::new(site.clone()).unwrap(),
            },
            LinearOp::StoreOutput { src: 2 + which },
        ]
    };
    ScalarProgramBlock::with_program_spans(
        vec![program(0), program(1)],
        vec![fixture_span(), fixture_span()],
    )
    .unwrap()
}

#[test]
fn a_native_observation_stops_at_the_first_failed_error_assertion_like_the_interpreter() {
    let table = two_assertions_then_fault_table();
    let site = table.owners()[0].call_site();
    let actions = [
        integer_message_action(&site, 1),
        integer_message_action(&site, 3),
    ];
    let block = two_predicate_block(&site);
    let observations = CheckedEventObservationContext::construct(&table, &block, &actions).unwrap();
    let context = RowEvalContext {
        pure_calls: Some(&table),
        event_observations: Some(&observations),
        ..Default::default()
    };
    let pure_calls = compile_pure_call_table(&table).unwrap();
    assert!(
        pure_calls
            .owner_support(site.owner())
            .unwrap()
            .observation()
            .is_native()
    );
    let compiled =
        compile_expression_scalar_program_block_with_pure_calls(&block, &pure_calls).unwrap();
    // Both assertions failing publishes only the first: the second is never
    // evaluated. Whatever the inputs, the Integer quotient after them is never
    // evaluated when an assertion fails, and faults when none does.
    for (a, b) in [(0.0, 0.0), (0.0, 1.0), (1.0, 0.0), (1.0, 1.0)] {
        let mut interpreted = [f64::NAN; 2];
        let expected = rumoca_eval_solve::eval_scalar_program_block_with_context(
            &block,
            &[],
            &[a, b],
            0.0,
            context,
            &mut interpreted,
        );
        let _ = observations.take_reports();
        let mut native = [f64::NAN; 2];
        let outcome = compiled.call(&[], &[a, b], 0.0, &mut native);
        assert_eq!(outcome.is_ok(), expected.is_ok(), "a {a} b {b}");
        if expected.is_ok() {
            assert_eq!(native, interpreted, "a {a} b {b}");
        }
    }
    let mut first_only = [f64::NAN; 2];
    compiled
        .call(&[], &[0.0, 0.0], 0.0, &mut first_only)
        .unwrap();
    assert_eq!(first_only, [0.0, 1.0]);
}

#[test]
fn a_native_observation_cannot_have_its_outcome_replaced_by_a_later_fault() {
    let table = two_assertions_then_fault_table();
    let site = table.owners()[0].call_site();
    let block = two_predicate_block(&site);
    let pure_calls = compile_pure_call_table(&table).unwrap();
    let compiled =
        compile_expression_scalar_program_block_with_pure_calls(&block, &pure_calls).unwrap();
    let mut out = [f64::NAN; 2];
    compiled
        .call(&[], &[1.0, 0.0], 0.0, &mut out)
        .expect("the failed assertion is the outcome; the later quotient never runs");
    assert_eq!(out, [1.0, 0.0]);
    compiled
        .call(&[], &[1.0, 1.0], 0.0, &mut out)
        .expect_err("with every assertion holding the later fault is the outcome");
}

/// An Error-level check of `condition` on predicate output `predicate`, whose
/// failed message is the Integer 17.
fn seventeen_on_failure<'program>(
    b: &mut rumoca_ir_solve::TypedProgramBuilder<'program>,
    predicate: usize,
    condition: rumoca_ir_solve::ProgramRegister<'program>,
) -> Result<
    rumoca_ir_solve::ProgramRegister<'program>,
    rumoca_ir_solve::SolveProgramConstructionError,
> {
    let span = fixture_span();
    let predicate = b.assertion_output(predicate, span)?;
    let message = b.check_assertion(predicate, condition, &[], span, |m, _, out| {
        let value = m.constant(SolveValue::integer(arithmetic(), 17).unwrap(), span)?;
        m.store(out[0], value, span)
    })?;
    Ok(message[0])
}

#[test]
fn checked_native_messages_keep_the_source_binding_across_repeated_invocations() {
    let table = observed_table();
    let site = table.owners()[0].call_site();
    let block = ScalarProgramBlock::with_program_spans(
        vec![invocation(observation(&site), 2)],
        vec![fixture_span()],
    )
    .unwrap();
    let mut model = rumoca_ir_solve::SolveModel {
        pure_calls: table.clone(),
        ..Default::default()
    };
    model.problem.layout = rumoca_ir_solve::VarLayout::from_parts(Default::default(), 0, 1);
    model.parameters = rumoca_ir_solve::SolveInitialValues::repeat(0., 1).unwrap();
    model.problem.events.action_conditions = block;
    model.problem.events.actions = vec![action(&site)];
    let source = rumoca_ir_solve::SolveExecutionSource::new(model).unwrap();
    let calls = compile_pure_call_table(&table).unwrap();
    let compiled = crate::compile_event_observation(
        source
            .event_program(
                rumoca_ir_solve::RetainedAssertionSource::ActionConditions,
                0,
            )
            .unwrap(),
        &calls,
    )
    .unwrap();
    let foreign_calls = compile_pure_call_table(&observed_table()).unwrap();
    let foreign_binding = source
        .event_program(
            rumoca_ir_solve::RetainedAssertionSource::ActionConditions,
            0,
        )
        .unwrap();
    let rejected = crate::compile_event_observation(foreign_binding, &foreign_calls)
        .err()
        .expect("an equivalent detached table cannot issue native observation authority");
    assert!(rejected.to_string().contains("different native call table"));
    let action = &source.model().problem.events.actions[0];
    let copied_action = action.clone();
    for ok in [1.0, 0.0, 0.0, 1.0, 0.0] {
        let mut out = [f64::NAN];
        compiled.call(&[], &[ok], 0.0, &[], &mut out).unwrap();
        assert_eq!(out, [ok]);
        assert_eq!(
            compiled.message_for_action(action),
            (ok == 0.0).then(|| "captured 3.5".to_owned())
        );
        assert!(compiled.message_for_action(&copied_action).is_none());
    }
    let mut unchanged = [123.0];
    assert!(compiled.call(&[], &[], 0.0, &[], &mut unchanged).is_err());
    assert_eq!(unchanged, [123.0]);
    assert!(
        compiled.message_for_action(action).is_none(),
        "failed input guards cannot expose an earlier invocation"
    );
    drop(source);
    drop(calls);
    let mut retained = [f64::NAN];
    compiled.call(&[], &[0.0], 0.0, &[], &mut retained).unwrap();
    assert_eq!(
        retained,
        [0.0],
        "compiled observation retains its source after the caller drops it"
    );
    assert!(compiled.message_for_action(&copied_action).is_none());
}

fn repeated_assertion_transition<'program>(
    body: &mut rumoca_ir_solve::TypedProgramBuilder<'program>,
    carried: &[rumoca_ir_solve::ProgramSlot<'program>],
    _: &[rumoca_ir_solve::ProgramSlot<'program>],
    _: &[rumoca_ir_solve::ProgramSlot<'program>],
    outputs: &[rumoca_ir_solve::ProgramSlot<'program>],
) -> Result<(), rumoca_ir_solve::SolveProgramConstructionError> {
    let span = fixture_span();
    let condition = body.load(carried[0], span)?;
    for index in 0..3 {
        let assertion = body.assertion_output(index, span)?;
        body.check_assertion(assertion, condition, &[], span, |_, _, _| Ok(()))?;
    }
    body.store(outputs[0], condition, span)
}

fn overflowing_observation_table() -> SolvePureCallTable {
    observation_table_with_passes(i64::MAX)
}

/// One owner whose fold makes `passes` passes of three assertions each.
fn observation_table_with_passes(passes: i64) -> SolvePureCallTable {
    let span = fixture_span();
    SolvePureCallTable::construct(arithmetic(), |table| {
        table.add_owner(
            SolvePureCallIdentity::issued(NonZeroU64::new(1).unwrap()),
            vec![],
            vec![SolvePureCallOutput::assertion_predicate(); 3],
            span,
            |b, _, outputs| {
                let domain = rumoca_core::StructuredIndexDomain {
                    binders: vec![rumoca_core::StructuredIndexBinder {
                        provenance: rumoca_core::IndexBinderProvenance::Generated,
                        id: 0,
                        display_name: "i".into(),
                        lower: 1,
                        upper: passes,
                        step: 1,
                    }],
                };
                let initial = b.constant(SolveValue::boolean(true), span)?;
                b.fold(domain, &[initial], &[], span, repeated_assertion_transition)?;
                for output in outputs {
                    b.store(*output, initial, span)?;
                }
                Ok(())
            },
        )?;
        Ok(())
    })
    .unwrap()
}

fn compile_observation_of(table: &SolvePureCallTable) -> Result<(), CompileError> {
    let site = table.owners()[0].call_site();
    let mut model = rumoca_ir_solve::SolveModel {
        pure_calls: table.clone(),
        ..Default::default()
    };
    model.problem.events.action_conditions = ScalarProgramBlock::with_program_spans(
        vec![vec![
            LinearOp::PureCallObservation {
                dst_start: 0,
                input_starts: Box::new([]),
                site: SolveAssertionObservationSite::new(site.clone()).unwrap(),
            },
            LinearOp::StoreOutputRange {
                start: 0,
                count: 3,
                stride: 1,
            },
        ]],
        vec![fixture_span()],
    )
    .unwrap();
    model.problem.events.actions = (0..3)
        .map(|predicate| SolveEventAction {
            kind: SolveEventActionKind::Assert,
            message: SolveEventMessage {
                parts: vec![SolveEventMessagePart::Text("compact loop assertion".into())],
            },
            span: fixture_span(),
            origin: "authored assertion".into(),
            clock_owner: None,
            assertion_projection: SolveAssertionActionProjection::new(site.clone(), predicate),
        })
        .collect();
    model
        .validate()
        .expect("the compact observation model is valid");
    let source = rumoca_ir_solve::SolveExecutionSource::new(model).unwrap();
    let calls = compile_pure_call_table(table).unwrap();
    assert!(
        calls
            .owner_support(site.owner())
            .unwrap()
            .primal()
            .is_native()
    );
    let program = source
        .event_program(
            rumoca_ir_solve::RetainedAssertionSource::ActionConditions,
            0,
        )
        .unwrap();
    crate::compile_event_observation(program, &calls).map(|_| ())
}

#[test]
fn checked_native_observation_refuses_overflowing_compact_capacity_before_execution() {
    let error = compile_observation_of(&overflowing_observation_table())
        .expect_err("three records per pass cannot fit in the observation address space");
    assert!(
        matches!(error, CompileError::Backend(ref message) if message == "observation bound overflows")
    );
}

/// A finite bound far beyond memory (2^40 passes of three records) still
/// compiles: records are kept as a run makes them, not reserved for the bound.
#[test]
fn an_observation_bound_beyond_memory_is_not_reserved_before_execution() {
    compile_observation_of(&observation_table_with_passes(1 << 40))
        .expect("a finite observation bound compiles whatever its size");
}

/// A root that calls a child checking nothing (P) and a child checking `ok`
/// (C), forwarding C's predicate as its own.
fn two_children_table() -> SolvePureCallTable {
    let span = fixture_span();
    SolvePureCallTable::construct(arithmetic(), |table| {
        let plain = table.add_owner(
            SolvePureCallIdentity::issued(NonZeroU64::new(21).unwrap()),
            vec![real_type()],
            vec![SolvePureCallOutput::result(real_type())],
            span,
            |b, inputs, outputs| {
                let x = b.load(inputs[0], span)?;
                let two = b.constant(SolveValue::real(arithmetic(), 2.0), span)?;
                let doubled = b.binary(SolveBinaryOperator::Multiply, x, two, span)?;
                b.store(outputs[0], doubled, span)
            },
        )?;
        let checking = table.add_owner(
            SolvePureCallIdentity::issued(NonZeroU64::new(22).unwrap()),
            vec![real_type(), boolean_type()],
            vec![
                SolvePureCallOutput::result(real_type()),
                SolvePureCallOutput::assertion_predicate_at_level(SolveAssertionLevel::Error),
            ],
            span,
            |b, inputs, outputs| {
                let x = b.load(inputs[0], span)?;
                let ok = b.load(inputs[1], span)?;
                let predicate = b.assertion_output(1, span)?;
                b.check_assertion(predicate, ok, &[], span, |_, _, _| Ok(()))?;
                b.store(outputs[0], x, span)?;
                b.store(outputs[1], ok, span)
            },
        )?;
        table.add_owner(
            SolvePureCallIdentity::issued(NonZeroU64::new(23).unwrap()),
            vec![real_type(), boolean_type()],
            vec![
                SolvePureCallOutput::result(real_type()),
                SolvePureCallOutput::assertion_predicate_at_level(SolveAssertionLevel::Error),
            ],
            span,
            |b, inputs, outputs| {
                let x = b.load(inputs[0], span)?;
                let ok = b.load(inputs[1], span)?;
                let p = b.emit_call(plain, &[x], span)?;
                let c = b.emit_call(checking, &[x, ok], span)?;
                let predicate = b.assertion_output(1, span)?;
                b.forward_assertion(&c, 1, predicate, span)?;
                let sum = b.binary(
                    SolveBinaryOperator::Add,
                    p.registers()[0],
                    c.registers()[0],
                    span,
                )?;
                b.store(outputs[0], sum, span)?;
                b.store(outputs[1], c.registers()[1], span)
            },
        )?;
        Ok(())
    })
    .unwrap()
}

/// An observation form announces a call only when the callee can record an
/// assertion (Solve IR's `observation_may_record`): the root's call to P,
/// which checks nothing, carries no enter/exit bookkeeping, while its call to
/// C still does, and the published predicate is unchanged.
#[test]
fn an_observation_announces_only_calls_that_can_record() {
    let table = two_children_table();
    let site = table.owners()[2].call_site();
    let block = ScalarProgramBlock::with_program_spans(
        vec![invocation(observation(&site), 2)],
        vec![fixture_span()],
    )
    .unwrap();
    let pure_calls = compile_pure_call_table(&table).unwrap();
    let compiled =
        compile_expression_scalar_program_block_with_pure_calls(&block, &pure_calls).unwrap();
    for (ok, predicate) in [(1.0, 1.0), (0.0, 0.0)] {
        let before = crate::emit::observation_carrier::call_enters_on_this_thread();
        let mut native = [f64::NAN];
        compiled.call(&[], &[ok], 0.0, &mut native).unwrap();
        let announced = crate::emit::observation_carrier::call_enters_on_this_thread() - before;
        assert_eq!(announced, 1, "ok {ok}: only the call to C is announced");
        assert_eq!(native, [predicate], "ok {ok}");
    }
}

/// The arm that sets element `index` of the captured vector to one.
fn set_element<'p>(
    c: &mut rumoca_ir_solve::TypedProgramBuilder<'p>,
    captures: &[rumoca_ir_solve::ProgramSlot<'p>],
    out: &[rumoca_ir_solve::ProgramSlot<'p>],
) -> Result<(), rumoca_ir_solve::SolveProgramConstructionError> {
    let span = fixture_span();
    let old = c.load(captures[0], span)?;
    let index = c.load(captures[1], span)?;
    let one = c.load(captures[2], span)?;
    let value = c.update_element(old, one, &[index], span)?;
    c.store(out[0], value, span)
}

/// The arm that keeps the captured vector.
fn keep_vector<'p>(
    c: &mut rumoca_ir_solve::TypedProgramBuilder<'p>,
    captures: &[rumoca_ir_solve::ProgramSlot<'p>],
    out: &[rumoca_ir_solve::ProgramSlot<'p>],
) -> Result<(), rumoca_ir_solve::SolveProgramConstructionError> {
    let old = c.load(captures[0], fixture_span())?;
    c.store(out[0], old, fixture_span())
}

/// One owner: an Error-level assertion on `ok`, then a 256-pass fold over a
/// vector filled with `x` whose body, a conditional element update, asserts
/// nothing. The result is the running sum of the updated first cell.
fn asserting_fold_table() -> SolvePureCallTable {
    let span = fixture_span();
    let real = SolveScalarType::real(arithmetic());
    let vector_type = SolveValueType::tensor(real, vec![256]).unwrap();
    let passes = rumoca_core::StructuredIndexDomain {
        binders: vec![rumoca_core::StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "i".into(),
            lower: 1,
            upper: 256,
            step: 1,
        }],
    };
    SolvePureCallTable::construct(arithmetic(), |table| {
        table.add_owner(
            SolvePureCallIdentity::issued(NonZeroU64::new(31).unwrap()),
            vec![real_type(), boolean_type()],
            vec![
                SolvePureCallOutput::result(real_type()),
                SolvePureCallOutput::assertion_predicate_at_level(SolveAssertionLevel::Error),
            ],
            span,
            |b, inputs, outputs| {
                let x = b.load(inputs[0], span)?;
                let ok = b.load(inputs[1], span)?;
                let predicate = b.assertion_output(1, span)?;
                b.check_assertion(predicate, ok, &[], span, |_, _, _| Ok(()))?;
                let vector = b.fill(x, vec![256], span)?;
                let zero = b.constant(SolveValue::real(arithmetic(), 0.0), span)?;
                let result = b.fold(
                    passes,
                    &[vector, zero],
                    &[],
                    span,
                    |r, carried, _, binders, next| {
                        let old = r.load(carried[0], span)?;
                        let index = r.load(binders[0], span)?;
                        let one = r.constant(SolveValue::real(arithmetic(), 1.0), span)?;
                        let half =
                            r.constant(SolveValue::integer(arithmetic(), 128).unwrap(), span)?;
                        let lower =
                            r.compare(SolveCompareOperator::LessEqual, index, half, span)?;
                        let updated = r.conditional(
                            lower,
                            &[old, index, one],
                            vec![vector_type.clone()],
                            span,
                            set_element,
                            keep_vector,
                        )?[0];
                        let first = r.project_element(updated, vec![0], span)?;
                        let sum = r.load(carried[1], span)?;
                        let sum = r.binary(SolveBinaryOperator::Add, sum, first, span)?;
                        r.store(next[0], updated, span)?;
                        r.store(next[1], sum, span)
                    },
                )?;
                b.store(outputs[0], result[1], span)?;
                b.store(outputs[1], ok, span)
            },
        )?;
        Ok(())
    })
    .unwrap()
}

/// An assertion outside a fold leaves the fold's body unable to record, so
/// the observation form lowers the fold in place as the primal form does, instead of copying the carried vector
/// in and out of every pass. Both forms still compute what the typed
/// interpreter does.
#[test]
fn an_observation_updates_a_fold_that_cannot_record_in_place() {
    let table = asserting_fold_table();
    let site = table.owners()[0].call_site();
    crate::emit::typed_program::take_fold_lowerings();
    let pure_calls = compile_pure_call_table(&table).unwrap();
    let lowerings = crate::emit::typed_program::take_fold_lowerings();
    assert_eq!(
        lowerings.copying, 0,
        "no form copies the fold: {lowerings:?}"
    );
    assert!(
        lowerings.in_place >= 2,
        "the primal and the observation form both lower the fold: {lowerings:?}"
    );
    let primal = ScalarProgramBlock::with_program_spans(
        vec![invocation(pure_call(&site), 2)],
        vec![fixture_span()],
    )
    .unwrap();
    let observed = ScalarProgramBlock::with_program_spans(
        vec![invocation(observation(&site), 2)],
        vec![fixture_span()],
    )
    .unwrap();
    let native_primal =
        compile_expression_scalar_program_block_with_pure_calls(&primal, &pure_calls).unwrap();
    let native_observed =
        compile_expression_scalar_program_block_with_pure_calls(&observed, &pure_calls).unwrap();
    for ok in [1.0, 0.0] {
        let mut expected = [f64::NAN];
        rumoca_eval_solve::eval_scalar_program_block_with_context(
            &primal,
            &[],
            &[ok],
            0.0,
            RowEvalContext {
                pure_calls: Some(&table),
                ..Default::default()
            },
            &mut expected,
        )
        .unwrap();
        let mut value = [f64::NAN];
        native_primal.call(&[], &[ok], 0.0, &mut value).unwrap();
        assert_eq!(value, expected, "ok {ok}: the primal value");
        let mut predicate = [f64::NAN];
        native_observed
            .call(&[], &[ok], 0.0, &mut predicate)
            .unwrap();
        assert_eq!(predicate, [ok], "ok {ok}: the published predicate");
    }
}
