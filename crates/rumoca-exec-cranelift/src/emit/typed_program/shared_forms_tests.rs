use super::*;
use crate::emit::host_runtime::take_sin_calls;
use crate::emit::{
    compile_jacobian_rows_with_pure_calls, compile_selectable_residual_rows,
    lowered_program_bodies_on_this_thread,
};
use solve::LinearOp;
use std::rc::Rc;

fn at(start: usize) -> rumoca_core::Span {
    rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("shared_forms.mo"),
        start,
        start + 1,
    )
}

fn arithmetic() -> solve::SolveArithmeticProfile {
    solve::SolveArithmeticProfile::construct(
        solve::SolveRealFormat::Binary64,
        solve::SolveIntegerDomain::FULL,
    )
}

fn real() -> solve::SolveValueType {
    solve::SolveValueType::scalar(solve::SolveScalarType::real(arithmetic()))
}

fn identity(value: u64) -> solve::SolvePureCallIdentity {
    solve::SolvePureCallIdentity::issued(std::num::NonZeroU64::new(value).unwrap())
}

/// A declared body and one independent invocation of it, in `forms`.
fn declared_and_invoked(
    forms: solve::SolvePureCallForms,
    outputs: Vec<solve::SolvePureCallOutput>,
    body: impl for<'program> FnOnce(
        &mut solve::TypedProgramBuilder<'program>,
        &[solve::ProgramSlot<'program>],
        &[solve::ProgramSlot<'program>],
    ) -> Result<(), solve::SolveProgramConstructionError>,
) -> solve::SolvePureCallTable {
    solve::SolvePureCallTable::construct_with_forms(arithmetic(), forms, |table| {
        let declared = table.add_owner(
            identity(1),
            vec![real()],
            outputs,
            solve::SolvePureCallProvenance::declared(at(0), at(1)),
            body,
        )?;
        let declared = table.call_site(declared).unwrap();
        table.add_invocation_of(&declared, identity(2), at(2))?;
        Ok(())
    })
    .unwrap()
}

/// [`declared_and_invoked`] with a sine body.
fn sine_table(forms: solve::SolvePureCallForms) -> solve::SolvePureCallTable {
    declared_and_invoked(
        forms,
        vec![solve::SolvePureCallOutput::result(real())],
        |builder, inputs, outputs| {
            let x = builder.load(inputs[0], at(1))?;
            let sine = builder.unary(solve::SolveUnaryOperator::Sin, x, at(1))?;
            builder.store(outputs[0], sine, at(1))
        },
    )
}

fn addresses_of(symbols: &[Option<PureCallSymbol>]) -> Vec<Option<*const u8>> {
    symbols
        .iter()
        .map(|symbol| symbol.as_ref().map(|symbol| symbol.address))
        .collect()
}

fn addresses(compiled: &CompiledPureCallTable) -> Vec<Option<*const u8>> {
    addresses_of(&compiled.symbols)
}

/// Both owners' directional and observation forms are one function each.
fn assert_derived_forms_shared(compiled: &CompiledPureCallTable) {
    for (form, symbols) in [
        ("directional", &compiled.directional_symbols),
        ("observation", &compiled.observation_symbols),
    ] {
        let [Some(source), Some(reused)] = addresses_of(symbols)[..] else {
            panic!("both owners have a native {form} form");
        };
        assert_eq!(source, reused, "{form}");
    }
}

fn sine(compiled: &CompiledPureCallTable, site: &solve::SolvePureCallSite, x: f64) -> u64 {
    let mut output = [0];
    compiled
        .call_cells(
            rumoca_eval_solve::PureCallInvocation::Primal(site),
            &[x.to_bits()],
            &mut output,
        )
        .unwrap();
    output[0]
}

#[test]
fn an_invocation_of_the_same_body_allocation_reuses_its_source_code() {
    let table = sine_table(solve::SolvePureCallForms::PrimalAndDirectional);
    let [declared, invoked] = table.owners() else {
        panic!("expected a declaration and one invocation");
    };
    assert_eq!(table.shared_body_source(invoked.id()), Some(declared.id()));
    let compiled = CompiledPureCallTable::compile(&table).unwrap();
    let [Some(source), Some(reused)] = addresses(&compiled)[..] else {
        panic!("both owners are native");
    };
    assert_eq!(source, reused);
    let names: Vec<_> = compiled.symbols.iter().flatten().map(|s| &s.name).collect();
    assert_ne!(names[0], names[1], "each owner keeps its own symbol");
    take_sin_calls();
    for site in [declared.call_site(), invoked.call_site()] {
        assert_eq!(sine(&compiled, &site, 0.7), 0.7_f64.sin().to_bits());
    }
    assert_eq!(
        take_sin_calls(),
        1,
        "one form, one memo: the same input is a hit"
    );
    for site in [declared.call_site(), invoked.call_site()] {
        assert_eq!(sine(&compiled, &site, -0.3), (-0.3_f64).sin().to_bits());
    }
}

#[test]
fn row_templates_use_the_same_value_and_directional_entries_across_invocations() {
    let table = sine_table(solve::SolvePureCallForms::PrimalAndDirectional);
    let calls = Rc::new(CompiledPureCallTable::compile(&table).unwrap());
    let sites = [0, 1].map(|i| table.owners()[i].call_site());
    let rows = [0, 1].map(|i| {
        vec![
            LinearOp::LoadY { dst: 0, index: i },
            LinearOp::PureCall {
                dst_start: 1,
                input_starts: Box::new([0]),
                site: sites[i].clone(),
            },
            LinearOp::TensorFill {
                dst_start: 2,
                value_start: 1,
                count: 2,
                lanes: 1,
            },
            LinearOp::StoreOutput { src: 3 },
        ]
    });
    let before = lowered_program_bodies_on_this_thread();
    let value = compile_selectable_residual_rows(&rows, Some(calls.clone())).unwrap();
    assert_eq!(lowered_program_bodies_on_this_thread() - before, 1);
    let mut out = [0.; 2];
    value.call(&[0.2, 0.7], &[], 0., &mut out).unwrap();
    assert_eq!(out, [0.2_f64.sin(), 0.7_f64.sin()]);

    let directions = [0, 1].map(|i| {
        vec![
            LinearOp::LoadY { dst: 0, index: i },
            LinearOp::LoadSeed {
                dst: 1,
                index: 1 - i,
            },
            LinearOp::PureCallDirectional {
                dst_start: 2,
                input_starts: Box::new([0, 1]),
                site: sites[i].directional().unwrap().clone(),
            },
            LinearOp::StoreOutput { src: 3 },
        ]
    });
    let before = lowered_program_bodies_on_this_thread();
    let tangent = compile_jacobian_rows_with_pure_calls(&directions, calls).unwrap();
    assert_eq!(lowered_program_bodies_on_this_thread() - before, 1);
    tangent
        .call(&[0., 0.], &[], 0., &[1.5, -2.], &mut out)
        .unwrap();
    assert_eq!(out, [-2., 1.5]);
}

/// Replay issues an invocation as a clone of its source, so a replayed table
/// reuses forms exactly as the constructed one does, in a primal table (no
/// directional bodies) and with directional forms.
#[test]
fn a_replayed_invocation_reuses_its_source_code() {
    for forms in [
        solve::SolvePureCallForms::Primal,
        solve::SolvePureCallForms::PrimalAndDirectional,
    ] {
        let table = sine_table(forms);
        let replayed = solve::SolvePureCallTable::from_wire(
            serde_json::from_value(serde_json::to_value(table.to_wire()).unwrap()).unwrap(),
        );
        let [declared, invoked] = replayed.owners() else {
            panic!("expected a declaration and one invocation");
        };
        assert_eq!(replayed, table);
        assert_eq!(
            declared.directional().is_some(),
            forms == solve::SolvePureCallForms::PrimalAndDirectional
        );
        assert!(std::ptr::eq(declared.body(), invoked.body()));
        let compiled = CompiledPureCallTable::compile(&replayed).unwrap();
        let [Some(source), Some(reused)] = addresses(&compiled)[..] else {
            panic!("both owners are native");
        };
        assert_eq!(source, reused, "{forms:?}");
        for site in [declared.call_site(), invoked.call_site()] {
            assert_eq!(sine(&compiled, &site, 0.7), 0.7_f64.sin().to_bits());
        }
    }
}

/// Two declarations of equal bodies are two owners, not an invocation, so
/// each compiles its own forms: reuse follows the table's body source, not
/// equality of bodies.
#[test]
fn equal_declared_bodies_compile_separately() {
    let table = solve::SolvePureCallTable::construct(arithmetic(), |table| {
        for (value, start) in [(1, 0), (2, 3)] {
            table.add_owner(
                identity(value),
                vec![real()],
                vec![solve::SolvePureCallOutput::result(real())],
                solve::SolvePureCallProvenance::declared(at(start), at(1)),
                |builder, inputs, outputs| {
                    let x = builder.load(inputs[0], at(1))?;
                    let sine = builder.unary(solve::SolveUnaryOperator::Sin, x, at(1))?;
                    builder.store(outputs[0], sine, at(1))
                },
            )?;
        }
        Ok(())
    })
    .unwrap();
    let [first, second] = table.owners() else {
        panic!("expected two declarations");
    };
    assert_eq!(first.body(), second.body());
    assert_eq!(table.shared_body_source(second.id()), None);
    let compiled = CompiledPureCallTable::compile(&table).unwrap();
    let [Some(one), Some(other)] = addresses(&compiled)[..] else {
        panic!("both owners are native");
    };
    assert_ne!(one, other);
}

/// A body whose presence check always fails.
fn recording_table() -> solve::SolvePureCallTable {
    declared_and_invoked(
        solve::SolvePureCallForms::PrimalAndDirectional,
        vec![
            solve::SolvePureCallOutput::result(real()),
            solve::SolvePureCallOutput::assertion_predicate(),
        ],
        |builder, _, outputs| {
            let absent = builder.absent_assigned_state(real(), at(3))?;
            let assertion = builder.assertion_output(1, at(4))?;
            let read = builder.require_assigned_state(assertion, absent, at(5))?;
            let inactive = builder.constant(solve::SolveValue::boolean(true), at(6))?;
            builder.store(outputs[0], read, at(7))?;
            builder.store(outputs[1], inactive, at(8))
        },
    )
}

/// A failed presence check records a code that names its owner. The body is
/// compiled once, and each owner's own entry gives it the owner's part of the
/// code, so an invocation's failure names the invocation, not the declaration.
/// Both owners are called with the same input: neither may take the other's
/// last result, which would skip the check.
#[test]
fn a_shared_recording_body_names_the_owner_that_was_called() {
    let table = recording_table();
    let [declared, invoked] = table.owners() else {
        panic!("expected a declaration and one invocation");
    };
    assert!(std::ptr::eq(declared.body(), invoked.body()));
    let codes = [declared, invoked].map(|owner| table.trial_fault_code(owner.id(), 1));
    assert!(codes[0].is_some() && codes[1].is_some() && codes[0] != codes[1]);
    let compiled = crate::compile_pure_call_table(&table).unwrap();
    let [Some(source), Some(own)] = addresses(&compiled.jit)[..] else {
        panic!("both owners are native");
    };
    assert_ne!(source, own);
    assert_ne!(
        compiled
            .jit
            .row_entry(PureCallInvocation::Primal(&declared.call_site())),
        compiled
            .jit
            .row_entry(PureCallInvocation::Primal(&invoked.call_site())),
    );
    assert_derived_forms_shared(&compiled.jit);
    let owners = [(invoked, codes[1]), (declared, codes[0])];
    for (owner, code) in owners {
        let site = owner.call_site();
        let mut output = vec![f64::NAN; site.output_scalar_count().unwrap()];
        let ((), fault) = rumoca_eval_solve::with_trial_fault_scope(|| {
            compiled
                .call_scalar_payload(
                    rumoca_eval_solve::PureCallInvocation::Primal(&site),
                    &[0.0],
                    &mut output,
                    &mut Vec::new(),
                    &mut Vec::new(),
                )
                .unwrap();
        });
        assert_eq!(fault, code);
    }
}

#[test]
fn owners_that_record_from_one_body_compile_it_once() {
    let table = recording_table();
    let reused = shared_forms::reused_forms(&table);
    assert_eq!(
        reused
            .iter()
            .map(|forms| forms.recording_body)
            .collect::<Vec<_>>(),
        [Some(0), Some(0)],
        "the source and its invocation enter the source's body"
    );
    assert!(reused.iter().all(|forms| forms.primal.is_none()));
    let support = support::decide(0, &table).unwrap();
    let mut compiler = TableCompiler::new(0, &table, Emission::Define, &support).unwrap();
    compiler.compile_all(&table, &support).unwrap();
    assert_eq!(compiler.recording_bodies.iter().flatten().count(), 1);

    let alone = sine_table(solve::SolvePureCallForms::Primal);
    assert!(
        shared_forms::reused_forms(&alone)
            .iter()
            .all(|forms| forms.recording_body.is_none()),
        "a body that records nothing needs no entries"
    );
}

/// A failed check is reported by every call that fails it: a result whose
/// evaluation recorded a fault is not kept, because returning it again would
/// skip the check.
#[test]
fn a_repeated_call_records_its_fault_again() {
    let table = recording_table();
    let compiled = crate::compile_pure_call_table(&table).unwrap();
    for owner in table.owners() {
        let site = owner.call_site();
        let mut output = vec![f64::NAN; site.output_scalar_count().unwrap()];
        for call in 1..=2 {
            let ((), fault) = rumoca_eval_solve::with_trial_fault_scope(|| {
                compiled
                    .call_scalar_payload(
                        rumoca_eval_solve::PureCallInvocation::Primal(&site),
                        &[0.0],
                        &mut output,
                        &mut Vec::new(),
                        &mut Vec::new(),
                    )
                    .unwrap();
            });
            assert_eq!(fault, table.trial_fault_code(owner.id(), 1), "call {call}");
        }
    }
}
