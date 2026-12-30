//! Value products and observed invocations execute different issued contracts.
mod fixtures;
use super::*;
use crate::TypedCallFaultKind;
use fixtures::*;
use solve::LinearOp;

fn block(site: solve::SolvePureCallSite) -> solve::ScalarProgramBlock {
    let count = site.output_scalar_count().unwrap();
    let mut operations = vec![
        LinearOp::Const {
            dst: 0,
            value: -0.0,
        },
        LinearOp::StoreOutput { src: 0 },
    ];
    operations.extend((0..site.inputs().len()).map(|index| LinearOp::LoadY {
        dst: 1 + index as u32,
        index,
    }));
    operations.push(LinearOp::PureCall {
        dst_start: 1 + site.inputs().len() as u32,
        input_starts: (1..=site.inputs().len() as u32).collect::<Vec<_>>().into(),
        site: site.clone(),
    });
    operations.push(LinearOp::StoreOutputRange {
        start: 1 + site.inputs().len() as u32,
        count,
        stride: 1,
    });
    solve::ScalarProgramBlock::with_program_spans(vec![operations], vec![span(70)]).unwrap()
}

fn compiled(
    source: &solve::ScalarProgramBlock,
    table: &solve::SolvePureCallTable,
    inputs: usize,
    directional: bool,
) -> crate::CompiledPrivateProgramWasm {
    let layout = solve::VarLayout::from_parts(Default::default(), inputs, 0);
    if directional {
        crate::compile_private_directional_program_wasm(source, &layout, table, 1).unwrap()
    } else {
        crate::compile_private_program_wasm(source, &layout, table).unwrap()
    }
}

fn reference(
    source: &solve::ScalarProgramBlock,
    table: &solve::SolvePureCallTable,
    y: &[f64],
    seed: Option<&[f64]>,
) -> Vec<f64> {
    let mut expected = vec![0.0; source.output_count()];
    rumoca_eval_solve::PreparedScalarProgramBlock::new(source.clone())
        .unwrap()
        .eval_with_context(
            y,
            &[],
            0.0,
            rumoca_eval_solve::RowEvalContext {
                seed,
                pure_calls: Some(table),
                ..Default::default()
            },
            &mut expected,
        )
        .unwrap();
    expected
}

fn bits(values: &[f64]) -> Vec<u64> {
    values.iter().map(|value| value.to_bits()).collect()
}

#[test]
fn value_rows_publish_failed_only_messages_at_both_levels_and_keep_standalone_refusal() {
    for level in [
        solve::SolveAssertionLevel::Error,
        solve::SolveAssertionLevel::Warning,
    ] {
        let table = real_table(level);
        let site = table.owners()[0].call_site();
        assert!(matches!(
            crate::compile_pure_call_wasm(&table, &site),
            Err(TypedCallCompileError::UnsupportedOutputKind { .. })
        ));
        let source = block(site.clone());
        let code = compiled(&source, &table, 2, false);
        let native = rumoca_exec_cranelift::compile_pure_call_table(&table).unwrap();
        let invocation = rumoca_eval_solve::PureCallInvocation::Primal(&site);
        assert!(native.executes(invocation));
        let mut cells = vec![19.0; code.scratch_bytes() as usize / 8];
        for condition in [0.0, 1.0, 0.0] {
            let y = [1.25, condition];
            let expected = reference(&source, &table, &y, None);
            code.call(&y, &[], 0.0, &mut cells).unwrap();
            assert_eq!(bits(&cells[..expected.len()]), bits(&expected));
            let mut actual = vec![0.0; 3];
            native
                .call_scalar_payload(
                    invocation,
                    &y,
                    &mut actual,
                    &mut Vec::new(),
                    &mut Vec::new(),
                )
                .unwrap();
            assert_eq!(bits(&actual), bits(&expected[1..]));
        }
    }
}

#[test]
fn nonrepresentable_integer_message_refuses_scalar_projection_without_rounding_or_commit() {
    let table = simple_table(solve::SolveAssertionLevel::Error, false, false);
    let source = block(table.owners()[0].call_site());
    let code = compiled(&source, &table, 1, false);
    let mut expected = vec![0.0; source.output_count()];
    let error = rumoca_eval_solve::PreparedScalarProgramBlock::new(source.clone())
        .unwrap()
        .eval_with_context(
            &[0.0],
            &[],
            0.0,
            rumoca_eval_solve::RowEvalContext {
                pure_calls: Some(&table),
                ..Default::default()
            },
            &mut expected,
        )
        .unwrap_err();
    assert!(
        error
            .to_string()
            .contains("Integer result is not exactly representable in the scalar ABI")
    );
    let mut cells = vec![19.0; code.scratch_bytes() as usize / 8];
    assert!(code.call(&[0.0], &[], 0.0, &mut cells).is_err());
    assert_eq!(
        cells[..source.output_count()],
        vec![19.0; source.output_count()]
    );
    let native = rumoca_exec_cranelift::compile_pure_call_table(&table).unwrap();
    let site = table.owners()[0].call_site();
    let invocation = rumoca_eval_solve::PureCallInvocation::Primal(&site);
    assert!(native.executes(invocation));
    let mut native_output = [19.0; 3];
    assert!(
        native
            .call_scalar_payload(
                invocation,
                &[0.0],
                &mut native_output,
                &mut Vec::new(),
                &mut Vec::new()
            )
            .is_err()
    );
    assert_eq!(native_output, [19.0; 3]);
    code.call(&[1.0], &[], 0.0, &mut cells).unwrap();
    assert_eq!(
        bits(&cells[..source.output_count()]),
        bits(&reference(&source, &table, &[1.0], None))
    );
}

#[test]
fn value_message_fault_is_lazy_source_bound_and_publishes_no_partial_tuple() {
    let table = simple_table(solve::SolveAssertionLevel::Error, true, false);
    let source = block(table.owners()[0].call_site());
    let code = compiled(&source, &table, 1, false);
    let mut cells = vec![19.0; code.scratch_bytes() as usize / 8];
    code.call(&[1.0], &[], 0.0, &mut cells).unwrap();
    assert_eq!(
        bits(&cells[..source.output_count()]),
        bits(&reference(&source, &table, &[1.0], None))
    );
    let before = bits(&cells[..source.output_count()]);
    let error = code.call(&[0.0], &[], 0.0, &mut cells).unwrap_err();
    assert!(
        matches!(error, WasmCompileError::TypedSource(ref fault)
        if fault.kind == TypedCallFaultKind::IntegerArithmetic && fault.provenance == span(6)),
        "{error}"
    );
    assert_eq!(bits(&cells[..source.output_count()]), before);
}

#[test]
fn ordinary_value_continues_to_later_fault_but_checked_observation_stops_first() {
    let table = simple_table(solve::SolveAssertionLevel::Error, false, true);
    let site = table.owners()[0].call_site();
    let source = block(site.clone());
    let code = compiled(&source, &table, 1, false);
    let mut cells = vec![19.0; code.scratch_bytes() as usize / 8];
    let error = code.call(&[0.0], &[], 0.0, &mut cells).unwrap_err();
    assert!(
        matches!(error, WasmCompileError::TypedSource(ref fault)
        if fault.kind == TypedCallFaultKind::IntegerArithmetic && fault.provenance == span(10)),
        "{error}"
    );
    assert_eq!(
        cells[..source.output_count()],
        vec![19.0; source.output_count()]
    );
    let program = invocation_program(site.clone());
    let actions = [action(site, solve::SolveAssertionLevel::Error)];
    let checked = solve::CheckedAssertionInvocation::new(&table, &program, 1, &actions).unwrap();
    let observed = compile_checked_assertion_wasm(checked).unwrap();
    let mut runner = IssuedExecution::new(&observed);
    let CheckedAssertionWasmOutcome::Stopped { observations } = runner.call(&observed, &[0]) else {
        panic!("checked error assertion must stop before the later integer fault");
    };
    assert_eq!(observations.len(), 1);
    assert_eq!(observations[0].source_span(), span(4));
}

#[test]
fn absent_assigned_value_reads_publish_neutral_payload_without_reading_old_scratch() {
    let table = absent_table();
    let owner = &table.owners()[0];
    assert_eq!(
        owner.assertion_flow().unwrap().assigned_read_predicates(),
        [1]
    );
    let source = block(owner.call_site());
    let code = compiled(&source, &table, 0, false);
    let expected = reference(&source, &table, &[], None);
    let mut cells = vec![19.0; code.scratch_bytes() as usize / 8];
    for _ in 0..2 {
        code.call(&[], &[], 0.0, &mut cells).unwrap();
        assert_eq!(bits(&cells[..expected.len()]), bits(&expected));
        assert_eq!(cells[1].to_bits(), 0.0f64.to_bits());
    }
}

/// The wasm value form records the trial fault Solve IR names for a failed
/// presence check, as the Cranelift form does, so a host's trial-fault scope
/// sees it (here through the wasmi host engine).
#[test]
fn absent_assigned_value_reads_record_their_trial_fault_in_wasm() {
    let table = absent_table();
    let owner = &table.owners()[0];
    let expected = table.trial_fault_code(owner.id(), 1);
    assert!(expected.is_some(), "Solve IR names it");
    let source = block(owner.call_site());
    let code = compiled(&source, &table, 0, false);
    let mut cells = vec![19.0; code.scratch_bytes() as usize / 8];
    let (called, fault) =
        rumoca_eval_solve::with_trial_fault_scope(|| code.call(&[], &[], 0.0, &mut cells));
    called.unwrap();
    assert_eq!(fault, expected);
}

/// Two presence checks fail in one call: the module keeps the first check's
/// code (Solve IR's rule, the cell is written only while empty), so the scope
/// sees predicate 1's code and never predicate 3's.
#[test]
fn the_first_failed_presence_check_of_a_call_wins_in_wasm() {
    let table = two_absent_table();
    let codes = table.trial_fault_codes(&table.owners()[0]);
    let first = codes[1].and_then(solve::SolveTrialFaultCode::from_bits);
    let second = codes[3].and_then(solve::SolveTrialFaultCode::from_bits);
    assert!(first.is_some() && second.is_some() && first != second);
    let code = compiled(&block(table.owners()[0].call_site()), &table, 0, false);
    let mut cells = vec![19.0; code.scratch_bytes() as usize / 8];
    let (called, fault) =
        rumoca_eval_solve::with_trial_fault_scope(|| code.call(&[], &[], 0.0, &mut cells));
    called.unwrap();
    assert_eq!(fault, first);
}

/// The global the helper bodies write is the one the module exports: a
/// mutable i64 the module itself defines, read and written by every global
/// access in its code and by nothing else.
#[test]
fn the_exported_trial_fault_global_is_the_one_the_bodies_write() {
    use wasmparser::{Parser, Payload};
    let table = two_absent_table();
    let code = compiled(&block(table.owners()[0].call_site()), &table, 0, false);
    let payloads = Parser::new(0)
        .parse_all(code.module_bytes())
        .collect::<Result<Vec<_>, _>>()
        .unwrap();
    let mut imported_globals = 0;
    let mut defined = Vec::new();
    let mut exported = None;
    let mut accesses = Vec::new();
    for payload in payloads {
        match payload {
            Payload::ImportSection(imports) => imported_globals += global_imports(imports),
            Payload::GlobalSection(globals) => {
                defined.extend(globals.into_iter().map(|global| global.unwrap().ty));
            }
            Payload::ExportSection(exports) => exported = exported.or(trial_fault_export(exports)),
            Payload::CodeSectionEntry(body) => accesses.extend(global_accesses(&body)),
            _ => {}
        }
    }
    let exported = exported.expect("the module exports its trial-fault global");
    assert_eq!(exported, crate::typed_call::TRIAL_FAULT_GLOBAL);
    let local = exported
        .checked_sub(imported_globals)
        .expect("the trial-fault global is defined, not imported") as usize;
    let ty = defined[local];
    assert!(ty.mutable && ty.content_type == wasmparser::ValType::I64);
    assert!(accesses.iter().any(|(set, _)| *set) && accesses.iter().any(|(set, _)| !*set));
    assert!(accesses.iter().all(|(_, index)| *index == exported));
}

fn global_imports(imports: wasmparser::ImportSectionReader<'_>) -> u32 {
    let globals = imports
        .into_iter()
        .filter(|import| matches!(import.as_ref().unwrap().ty, wasmparser::TypeRef::Global(_)))
        .count();
    u32::try_from(globals).unwrap()
}

fn trial_fault_export(exports: wasmparser::ExportSectionReader<'_>) -> Option<u32> {
    let export = exports
        .into_iter()
        .map(Result::unwrap)
        .find(|export| export.name == crate::typed_call::TRIAL_FAULT_EXPORT)?;
    assert_eq!(export.kind, wasmparser::ExternalKind::Global);
    Some(export.index)
}

/// Every `global.get` (false) and `global.set` (true) in `body`, by index.
fn global_accesses(body: &wasmparser::FunctionBody<'_>) -> Vec<(bool, u32)> {
    let mut operators = body.get_operators_reader().unwrap();
    let mut accesses = Vec::new();
    while !operators.eof() {
        match operators.read().unwrap() {
            wasmparser::Operator::GlobalGet { global_index } => {
                accesses.push((false, global_index))
            }
            wasmparser::Operator::GlobalSet { global_index } => accesses.push((true, global_index)),
            _ => {}
        }
    }
    accesses
}

/// A passing call records nothing, a call made with no scope open (a Jacobian
/// evaluation) leaves nothing for a later scope, and a nested scope keeps its
/// own fault: the module's trial-fault global is cleared after every call.
#[test]
fn a_failed_presence_check_reaches_only_the_open_evaluation_scope_in_wasm() {
    let table = presence_table();
    let owner = &table.owners()[0];
    let expected = table.trial_fault_code(owner.id(), 1);
    assert!(expected.is_some(), "Solve IR names it");
    let code = compiled(&block(owner.call_site()), &table, 1, false);
    let call = |assigned: f64| {
        let mut cells = vec![19.0; code.scratch_bytes() as usize / 8];
        code.call(&[assigned], &[], 0.0, &mut cells).unwrap();
        cells[1]
    };
    let scoped = |assigned: f64| rumoca_eval_solve::with_trial_fault_scope(|| call(assigned));
    assert_eq!(scoped(1.0), (7.0, None));
    assert_eq!(scoped(0.0).1, expected);
    call(0.0);
    assert_eq!(scoped(1.0).1, None, "no residue");
    let ((_, inner), outer) = rumoca_eval_solve::with_trial_fault_scope(|| {
        let inner = scoped(0.0);
        call(1.0);
        inner
    });
    assert_eq!((inner, outer), (expected, None));
}

#[test]
fn nested_directional_value_assertions_keep_source_output_roles_and_changed_seeds() {
    let table = real_table(solve::SolveAssertionLevel::Error);
    let source = directional_block(table.owners()[1].call_site());
    let code = compiled(&source, &table, 2, true);
    let native_calls = rumoca_exec_cranelift::compile_pure_call_table(&table).unwrap();
    let site = table.owners()[1].call_site();
    assert!(native_calls.executes(rumoca_eval_solve::PureCallInvocation::Primal(&site)));
    assert!(
        native_calls.executes(rumoca_eval_solve::PureCallInvocation::Directional(
            site.directional().unwrap(),
        ))
    );
    let native = rumoca_exec_cranelift::compile_jacobian_scalar_program_block_with_pure_calls(
        &source,
        &native_calls,
    )
    .unwrap();
    let mut cells = vec![19.0; code.scratch_bytes() as usize / 8];
    for y in [[-3.5, 0.0], [2.75, 1.0], [-0.0, 0.0]] {
        for seed in [-2.5, 0.0, -0.0, 7.25] {
            let seed = [seed];
            let expected = reference(&source, &table, &y, Some(&seed));
            code.call_directional(&y, &[], 0.0, &seed, &mut cells)
                .unwrap();
            assert_eq!(bits(&cells[..expected.len()]), bits(&expected));
            let mut actual = vec![19.0; expected.len()];
            native.call(&y, &[], 0.0, &seed, &mut actual).unwrap();
            assert_eq!(bits(&actual), bits(&expected));
        }
    }
}

#[test]
fn checked_transaction_returns_predicate_and_failure_capture_with_the_result() {
    let level = solve::SolveAssertionLevel::Error;
    let table = simple_table(level, false, false);
    let site = table.owners()[0].call_site();
    assert!(matches!(
        crate::PreparedTypedCallWasm::compile(&table, &site),
        Err(crate::WasmCompileError::TypedAdmission(
            TypedCallCompileError::UnsupportedOutputKind { .. }
        ))
    ));
    let program = transaction(site, level);
    let compiled =
        crate::PreparedTypedCallWasm::compile_event_transaction(&table, &program).unwrap();
    let mut scratch = vec![0; compiled.artifact().layout().scratch_bytes as usize / 8];
    let mut out = [0; 3];
    for (condition, message) in [(0, 9_007_199_254_740_993), (1, 0)] {
        compiled.call(&[condition], &mut out, &mut scratch).unwrap();
        assert_eq!(out, [42, condition, message]);
    }
}

fn transaction(
    site: solve::SolvePureCallSite,
    level: solve::SolveAssertionLevel,
) -> solve::EventTransactionProgram {
    solve::EventTransactionProgram::checked(
        solve::EventTransactionConstruction {
            inputs: site
                .inputs()
                .iter()
                .cloned()
                .enumerate()
                .map(|(i, ty)| (solve::scalar_slot_p(i), ty))
                .collect(),
            targets: vec![(
                solve::scalar_slot_p(1),
                site.outputs()[0].value_type().clone(),
                solve::EventTransactionActivation::Unclocked,
            )],
            producer_owners: vec![solve::EventTransactionProducerOwner::ScalarRows {
                start_row: 0,
            }],
            assertions: vec![action(site.clone(), level)],
            assertion_action_indices: vec![vec![0]],
            statement_count: 1,
            clock_owners: Vec::new(),
            site,
        },
        span(1)
            .require_provenance("asserting event transaction")
            .unwrap(),
    )
    .unwrap()
}

fn expected_loop_result(
    level: solve::SolveAssertionLevel,
    sentinel: u64,
) -> (rumoca_eval_solve::EventTransactionOutcome, [u64; 3]) {
    use rumoca_eval_solve::EventTransactionOutcome::{Returned, Stopped};
    use solve::SolveAssertionLevel::{Error, Warning};
    match level {
        Error => (
            Stopped {
                failed_predicates: vec![1],
            },
            [sentinel; 3],
        ),
        Warning => (Returned(()), [3, 0, 3]),
    }
}

#[test]
fn solver_transaction_projects_the_executed_loop_checks_only() {
    use solve::SolveAssertionLevel::{Error, Warning};
    for level in [Error, Warning] {
        let table = loop_table(level);
        let program = transaction(table.owners()[1].call_site(), level);
        let interpreted =
            rumoca_eval_solve::PreparedEventTransactionProgram::new(&program, &table).unwrap();
        let native = rumoca_exec_cranelift::compile_pure_call_table(&table)
            .unwrap()
            .prepare_event_transaction(&program)
            .unwrap();
        let code = crate::PreparedEventTransactionWasm::compile(&table, &program).unwrap();
        #[cfg(feature = "precompiled-programs")]
        let loaded = round_trip_transaction(&table, &program, &code);
        for code in [
            code,
            #[cfg(feature = "precompiled-programs")]
            loaded,
        ] {
            let mut scratch = vec![99; code.artifact().layout().scratch_bytes as usize / 8];
            for sentinel in [27, 68] {
                let mut out = [sentinel; 3];
                let outcome = code.call(&[], &mut out, &mut scratch).unwrap();
                let mut reference = vec![sentinel as f64; 3];
                let expected = interpreted
                    .eval_payload(&table, &[], &mut reference)
                    .unwrap();
                assert_eq!(outcome, expected);
                assert_eq!(out.map(|cell| cell as f64).as_slice(), reference);
                let mut compiled = [sentinel as f64; 3];
                assert_eq!(native.call(&[], &mut compiled).unwrap(), expected);
                assert_eq!(compiled.as_slice(), reference);
                assert_eq!((outcome, out), expected_loop_result(level, sentinel));
            }
        }
    }
}

#[cfg(feature = "precompiled-programs")]
fn round_trip_transaction(
    table: &solve::SolvePureCallTable,
    program: &solve::EventTransactionProgram,
    compiled: &crate::PreparedEventTransactionWasm,
) -> crate::PreparedEventTransactionWasm {
    let layout = solve::VarLayout::default();
    let key = solve::PreparedKernelSource::new(&layout, table).unwrap();
    let (_, wire) = crate::PrecompiledEventTransaction::capture(&key, table, program).unwrap();
    let encoded = serde_json::to_vec(&wire).unwrap();
    let wire: crate::PrecompiledEventTransaction = serde_json::from_slice(&encoded).unwrap();
    let foreign =
        solve::PreparedKernelSource::new(&layout, &solve::SolvePureCallTable::default()).unwrap();
    assert!(wire.clone().bind(&foreign, table, program).is_err());
    let loaded = wire.bind(&key, table, program).unwrap();
    assert_eq!(loaded.artifact().layout(), compiled.artifact().layout());
    assert_eq!(loaded.artifact().faults(), compiled.artifact().faults());
    loaded
}
