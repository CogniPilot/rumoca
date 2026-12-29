use super::*;
use crate::SolveRegisterHome;

fn vector(extent: u32) -> SolveValueType {
    SolveValueType::tensor(SolveScalarType::real(profile()), vec![extent]).unwrap()
}

fn slot<'p>(
    builder: &mut TypedProgramBuilder<'p>,
    storage: SolveStorageClass,
    access: SolveSlotAccess,
    at: usize,
) -> Result<ProgramSlot<'p>, SolveProgramConstructionError> {
    builder.declare_slot(vector(3), storage, access, span(at))
}

/// Every `Register` home names a register whose own home is `Own`: applying
/// the rules in issue order resolves each chain to its root, with no cycle.
fn assert_resolved(homes: &[SolveRegisterHome]) {
    for (register, home) in homes.iter().enumerate() {
        if let SolveRegisterHome::Register { register: root } = home {
            assert_ne!(*root, register, "register {register} aliases itself");
            assert_eq!(
                homes[*root],
                SolveRegisterHome::Own,
                "register {register}'s root {root} is not its own home"
            );
        }
    }
}

/// `input` (read-only Input) → negate → `update` at its last read → store
/// into `output`; operation 5 stores.
fn update_chain(storage: SolveStorageClass) -> TypedProgram {
    TypedProgram::construct(profile(), |builder| {
        let input = slot(builder, storage, SolveSlotAccess::ReadOnly, 0)?;
        let output = slot(
            builder,
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            1,
        )?;
        let loaded = builder.load(input, span(2))?;
        let negated = builder.unary(SolveUnaryOperator::Negate, loaded, span(3))?;
        let index = builder.constant(SolveValue::integer(profile(), 2).unwrap(), span(4))?;
        let value = builder.constant(SolveValue::real(profile(), 1.0), span(5))?;
        let updated = builder.update_element(negated, value, &[index], span(6))?;
        builder.store(output, updated, span(7))
    })
    .unwrap()
}

/// A read-only input load views the input; a value whose final store is its
/// last read lives in the output slot; a consumed update takes the
/// aggregate's cells.
#[test]
fn the_alias_rules_resolve_each_register_home() {
    let program = update_chain(SolveStorageClass::Input);
    let homes = program.storage_plan().aliases().registers();
    assert_eq!(homes[0], SolveRegisterHome::InputSlot { slot: 0 });
    assert_eq!(homes[1], SolveRegisterHome::Own);
    // The update's destination is stored last, so it lives in the output
    // slot; the consumed-update rule then refuses it, because the
    // destination no longer lives in the body's own cells.
    assert_eq!(homes[4], SolveRegisterHome::OutputSlot { slot: 1 });
    assert_resolved(homes);
}

/// A constant slot is read-only but lives in the body's own cells: a load of
/// it is never an input view.
#[test]
fn a_read_only_constant_slot_is_never_aliased() {
    let program = update_chain(SolveStorageClass::Constant);
    let homes = program.storage_plan().aliases().registers();
    assert_eq!(homes[0], SolveRegisterHome::Own);
    assert!(
        !homes
            .iter()
            .any(|home| matches!(home, SolveRegisterHome::InputSlot { .. }))
    );
    assert_resolved(homes);
}

/// With the output slot unaliased, the stored update keeps the body's own
/// cells, so the consumed-update rule now gives it the aggregate's cells.
#[test]
fn an_unaliased_output_slot_frees_its_store_for_a_consumed_update() {
    let program = update_chain(SolveStorageClass::Input);
    let freed = SolveAliasPlan::of(
        program.slots(),
        program.register_types(),
        program.operations(),
        program.storage_plan().fusion(),
        &[1],
    );
    let homes = freed.registers();
    assert!(
        !homes.contains(&SolveRegisterHome::OutputSlot { slot: 1 }),
        "no register may take an unaliased slot"
    );
    assert_eq!(homes[4], SolveRegisterHome::Register { register: 1 });
    assert_resolved(homes);
    let ordinary = program.storage_plan().aliases().registers();
    assert_eq!(observation_cascades(ordinary, homes, &[1]), Ok(vec![4]));

    // A change that no freed register explains is refused, as is a home in
    // the unaliased slot.
    let mut drifted = homes.to_vec();
    drifted[0] = SolveRegisterHome::Register { register: 1 };
    assert!(observation_cascades(ordinary, &drifted, &[1]).is_err());
    let mut kept = homes.to_vec();
    kept[4] = SolveRegisterHome::OutputSlot { slot: 1 };
    assert!(observation_cascades(ordinary, &kept, &[1]).is_err());
}

/// A value read after its store, or a slot loaded between the value's
/// definition and its store, keeps its own cells.
#[test]
fn an_observed_or_later_read_store_is_not_aliased() {
    let read_after = TypedProgram::construct(profile(), |builder| {
        let input = slot(
            builder,
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            0,
        )?;
        let output = slot(
            builder,
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            1,
        )?;
        let loaded = builder.load(input, span(2))?;
        let negated = builder.unary(SolveUnaryOperator::Negate, loaded, span(3))?;
        builder.store(output, negated, span(4))?;
        // Not a second negation, which the builder folds back to `loaded`.
        let again = builder.binary(SolveBinaryOperator::Add, negated, loaded, span(5))?;
        builder.store(output, again, span(6))
    })
    .unwrap();
    let homes = read_after.storage_plan().aliases().registers();
    assert_eq!(homes[1], SolveRegisterHome::Own, "read after its store");
    // The last value is defined after the first store and is the slot's
    // final store at its last read.
    assert_eq!(homes[2], SolveRegisterHome::OutputSlot { slot: 1 });

    let observed = TypedProgram::construct(profile(), |builder| {
        let input = slot(
            builder,
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            0,
        )?;
        let output = slot(
            builder,
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            1,
        )?;
        let loaded = builder.load(input, span(2))?;
        let negated = builder.unary(SolveUnaryOperator::Negate, loaded, span(3))?;
        builder.store(output, loaded, span(4))?;
        builder.store(output, negated, span(5))
    })
    .unwrap();
    let homes = observed.storage_plan().aliases().registers();
    assert_eq!(
        homes[1],
        SolveRegisterHome::Own,
        "the slot is stored between definition and store"
    );
}

fn one_pass() -> StructuredIndexDomain {
    StructuredIndexDomain {
        binders: vec![StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "i".to_string(),
            lower: 1,
            upper: 2,
            step: 1,
        }],
    }
}

/// A fold whose entry value is read once, by the fold, at its last read,
/// leaves its result in that value's cells; an entry the fold also captures
/// is read twice and keeps its own.
fn fold_program(capture_entry: bool, publish_fold: bool) -> TypedProgram {
    TypedProgram::construct(profile(), |builder| {
        let input = slot(
            builder,
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            0,
        )?;
        let output = slot(
            builder,
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            1,
        )?;
        let loaded = builder.load(input, span(2))?;
        let entry = builder.unary(SolveUnaryOperator::Negate, loaded, span(3))?;
        let captures = if capture_entry { vec![entry] } else { vec![] };
        let result = builder.fold(
            one_pass(),
            &[entry],
            &captures,
            span(4),
            |region, carried, _, _, outputs| {
                let value = region.load(carried[0], span(5))?;
                let next = region.unary(SolveUnaryOperator::Negate, value, span(6))?;
                region.store(outputs[0], next, span(7))
            },
        )?[0];
        if publish_fold {
            return builder.store(output, result, span(8));
        }
        // Read after the fold, so the result is not the output's final store.
        let doubled = builder.binary(SolveBinaryOperator::Add, result, result, span(8))?;
        builder.store(output, doubled, span(9))
    })
    .unwrap()
}

#[test]
fn a_consumed_fold_entry_lends_its_cells_to_the_result() {
    let consumed = fold_program(false, false);
    let homes = consumed.storage_plan().aliases().registers();
    assert_eq!(homes[2], SolveRegisterHome::Register { register: 1 });
    assert_resolved(homes);
    let captured = fold_program(true, false);
    let homes = captured.storage_plan().aliases().registers();
    assert_eq!(homes[2], SolveRegisterHome::Own, "the entry is read twice");
    assert_resolved(homes);
}

#[test]
fn a_final_fold_reuses_its_private_entry_without_rewriting_a_capture() {
    let consumed = fold_program(false, true);
    let homes = consumed.storage_plan().aliases().registers();
    assert_eq!(homes[2], SolveRegisterHome::Register { register: 1 });
    assert_resolved(homes);
    let printed = serde_json::to_value(consumed.print_plan()).unwrap();
    assert_eq!(printed["tensor_publications"][0]["source"], 2);
    let captured = fold_program(true, true);
    let homes = captured.storage_plan().aliases().registers();
    assert_eq!(homes[2], SolveRegisterHome::OutputSlot { slot: 1 });
    assert_resolved(homes);
}

#[test]
fn host_frames_isolate_only_edited_transitions_and_their_branch_arms() {
    let ordinary = fold_program(false, true);
    let edited = TypedProgram::construct(profile(), |builder| {
        let input = slot(
            builder,
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            0,
        )?;
        let flag = builder.declare_slot(
            SolveValueType::scalar(SolveScalarType::Boolean),
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            span(1),
        )?;
        let output = slot(
            builder,
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            2,
        )?;
        let entry = builder.load(input, span(3))?;
        let test = builder.load(flag, span(4))?;
        let result = builder.fold(
            one_pass(),
            &[entry],
            &[test],
            span(5),
            |region, carried, captures, _, outputs| {
                let value = region.load(carried[0], span(6))?;
                let condition = region.load(captures[0], span(7))?;
                let next = region.conditional(
                    condition,
                    &[value],
                    vec![vector(3)],
                    span(8),
                    |arm, inputs, outputs| {
                        let source = arm.load(inputs[0], span(9))?;
                        let index =
                            arm.constant(SolveValue::integer(profile(), 2).unwrap(), span(10))?;
                        let replacement =
                            arm.constant(SolveValue::real(profile(), 1.0), span(11))?;
                        let update = arm.update_element(source, replacement, &[index], span(12))?;
                        arm.store(outputs[0], update, span(13))
                    },
                    |arm, inputs, outputs| {
                        let source = arm.load(inputs[0], span(14))?;
                        arm.store(outputs[0], source, span(15))
                    },
                )?[0];
                region.store(outputs[0], next, span(16))
            },
        )?[0];
        builder.store(output, result, span(17))
    })
    .unwrap();
    let frames = |program: &TypedProgram| {
        program
            .prepare_host_workspace(
                |ranges| Some(crate::workspace_ranges::fixture_first_fit(ranges)),
                0,
            )
            .unwrap();
        let mut isolated = Vec::new();
        program
            .visit_host_frames(&mut |body, edited| {
                body.host_frame_bytes()?;
                isolated.push(edited);
                Some(())
            })
            .unwrap();
        isolated
    };
    assert_eq!(frames(&ordinary), [false, false]);
    assert_eq!(frames(&edited), [false, true, true, true]);
}

/// A region storing its first input unchanged.
fn pass_region<'r>(
    region: &mut TypedProgramBuilder<'r>,
    inputs: &[ProgramSlot<'r>],
    outputs: &[ProgramSlot<'r>],
) -> Result<(), SolveProgramConstructionError> {
    let source = region.load(inputs[0], span(5))?;
    region.store(outputs[0], source, span(5))
}

/// A transparent guard testing its second input.
fn flag_guard<'r>(
    region: &mut TypedProgramBuilder<'r>,
    inputs: &[ProgramSlot<'r>],
    outputs: &mut crate::SolveGuardOutputs<'r>,
) -> Result<(), SolveProgramConstructionError> {
    let taken = region.load(inputs[1], span(5))?;
    outputs.decide(region, taken, span(5))
}

/// Host frame placement reaches every region of a conditional with `elseif`
/// arms: its true region, each arm's guard and body, and `otherwise`, none of
/// them edited, after the program's own frame.
#[test]
fn host_frames_visit_every_region_of_an_arm_chain() {
    let program = TypedProgram::construct(profile(), |builder| {
        let input = slot(
            builder,
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            0,
        )?;
        let flag = builder.declare_slot(
            SolveValueType::scalar(SolveScalarType::Boolean),
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            span(1),
        )?;
        let output = slot(
            builder,
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            2,
        )?;
        let value = builder.load(input, span(3))?;
        let test = builder.load(flag, span(4))?;
        let arms = (0..2)
            .map(|_| {
                builder.conditional_arm(
                    &[value, test],
                    &[],
                    vec![vector(3)],
                    span(5),
                    flag_guard,
                    pass_region,
                )
            })
            .collect::<Result<Vec<_>, _>>()?;
        let result = builder.conditional_chain(
            test,
            &[value, test],
            (arms, vec![vector(3)]),
            span(5),
            pass_region,
            pass_region,
        )?[0];
        builder.store(output, result, span(6))
    })
    .unwrap();
    program
        .prepare_host_workspace(
            |ranges| Some(crate::workspace_ranges::fixture_first_fit(ranges)),
            0,
        )
        .unwrap();
    let mut visited = Vec::new();
    program
        .visit_host_frames(&mut |body, edited| {
            body.host_frame_bytes()?;
            visited.push(edited);
            Some(())
        })
        .unwrap();
    // The program, then the true region, two guards and two bodies, and
    // `otherwise`.
    assert_eq!(visited, [false; 7]);
}

/// `output = -(if flag then other else -input)`: operation 4 is the
/// conditional, register 2 its consumed capture and register 4 its result.
/// The true arm returns `other`, after negating it when `reads_capture`
/// also has it load the capture.
fn carried_conditional(reads_capture: bool) -> TypedProgram {
    TypedProgram::construct(profile(), |builder| {
        let input = slot(
            builder,
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            0,
        )?;
        let flag = builder.declare_slot(
            SolveValueType::scalar(SolveScalarType::Boolean),
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            span(1),
        )?;
        let output = slot(
            builder,
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            2,
        )?;
        let loaded = builder.load(input, span(3))?;
        let test = builder.load(flag, span(4))?;
        let negated = builder.unary(SolveUnaryOperator::Negate, loaded, span(5))?;
        let other = builder.load(input, span(6))?;
        let result = builder.conditional(
            test,
            &[negated, other],
            vec![vector(3)],
            span(7),
            |arm, inputs, outputs| {
                let value = if reads_capture {
                    arm.load(inputs[0], span(8))?
                } else {
                    arm.load(inputs[1], span(8))?
                };
                let fresh = arm.unary(SolveUnaryOperator::Negate, value, span(9))?;
                arm.store(outputs[0], fresh, span(10))
            },
            |arm, inputs, outputs| {
                let value = arm.load(inputs[0], span(11))?;
                arm.store(outputs[0], value, span(12))
            },
        )?[0];
        let back = builder.unary(SolveUnaryOperator::Negate, result, span(13))?;
        builder.store(output, back, span(14))
    })
    .unwrap()
}

/// SOLVE-C149: a result that one arm returns as its consumed capture, which
/// no other arm loads, lives in the capture's cells; the returning arm's
/// publication is marked as an input view.
#[test]
fn a_conditional_result_carries_a_capture_only_one_arm_reads() {
    let program = carried_conditional(false);
    let homes = program.storage_plan().aliases().registers();
    assert_resolved(homes);
    assert_eq!(homes[2], SolveRegisterHome::Own);
    assert_eq!(homes[4], SolveRegisterHome::Register { register: 2 });
    let SolveOperation::Conditional { otherwise, .. } = program.operations()[4].operation() else {
        panic!("operation 4 is the conditional");
    };
    let publications = serde_json::to_value(otherwise.body().print_plan()).unwrap();
    assert_eq!(
        publications["tensor_publications"][0]["input_view"],
        serde_json::Value::Bool(true),
        "{publications}"
    );
}

/// An arm that writes the result after loading the capture refuses the alias.
#[test]
fn a_conditional_result_keeps_its_cells_when_another_arm_reads_the_capture() {
    let program = carried_conditional(true);
    let homes = program.storage_plan().aliases().registers();
    assert_resolved(homes);
    assert_eq!(homes[4], SolveRegisterHome::Own);
}

#[test]
fn consumed_updates_follow_a_relocated_fold_result_to_its_private_root() {
    let program = TypedProgram::construct(profile(), |builder| {
        let src = slot(
            builder,
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            0,
        )?;
        let out = slot(
            builder,
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            1,
        )?;
        let input = builder.load(src, span(2))?;
        let entry = builder.unary(SolveUnaryOperator::Negate, input, span(3))?;
        let folded = builder.fold(
            one_pass(),
            &[entry],
            &[],
            span(4),
            |region, carried, _, _, outputs| {
                let old = region.load(carried[0], span(5))?;
                let next = region.unary(SolveUnaryOperator::Negate, old, span(6))?;
                region.store(outputs[0], next, span(7))
            },
        )?[0];
        let index = builder.constant(SolveValue::integer(profile(), 2).unwrap(), span(8))?;
        let value = builder.constant(SolveValue::real(profile(), 9.0), span(9))?;
        let updated = builder.update_element(folded, value, &[index], span(10))?;
        let doubled = builder.binary(SolveBinaryOperator::Add, updated, updated, span(11))?;
        builder.store(out, doubled, span(12))
    })
    .unwrap();
    let homes = program.storage_plan().aliases().registers();
    assert_resolved(homes);
    assert_eq!(homes[2], SolveRegisterHome::Register { register: 1 });
    assert_eq!(homes[5], homes[2]);
}

/// The register whose own cells `register` lives in, or `None` for a slot
/// view.
fn storage_root(homes: &[SolveRegisterHome], register: usize) -> Option<usize> {
    match homes[register] {
        SolveRegisterHome::Own => Some(register),
        SolveRegisterHome::Register { register: root } => Some(root),
        _ => None,
    }
}

/// Registers sharing one root's cells hold them one after another: each
/// takes them at the operation that reads the previous holder for the last
/// time, so no two of them are live at once (SOLVE-C78). A fold or
/// conditional region is a body with its own registers and plan, so this
/// checks the top-level body's registers only.
fn assert_private(program: &TypedProgram) {
    let homes = program.storage_plan().aliases().registers();
    let last_reads = program.register_last_reads();
    let mut definitions = vec![0; homes.len()];
    for (index, issued) in program.operations().iter().enumerate() {
        issued
            .operation()
            .visit_output_registers(|register| definitions[register.index()] = index);
    }
    let root = |register: usize| storage_root(homes, register);
    let live = |register: usize| {
        let first = definitions[register];
        (first, last_reads[register].unwrap_or(first))
    };
    for a in 0..homes.len() {
        for b in a + 1..homes.len() {
            if root(a).is_none() || root(a) != root(b) {
                continue;
            }
            let ((first_a, last_a), (first_b, last_b)) = (live(a), live(b));
            assert!(
                last_a <= first_b || last_b <= first_a,
                "registers {a} and {b} share root {:?} while both are live",
                root(a)
            );
        }
    }
}

/// An arm that returns its first input as both results.
fn both_results<'r>(
    arm: &mut TypedProgramBuilder<'r>,
    inputs: &[ProgramSlot<'r>],
    outputs: &[ProgramSlot<'r>],
) -> Result<(), SolveProgramConstructionError> {
    let value = arm.load(inputs[0], span(6))?;
    arm.store(outputs[0], value, span(7))?;
    arm.store(outputs[1], value, span(8))
}

/// Both arms return the capture as both results, and a fold rewrites carry
/// 0 while it passes carry 1 on; the shape of SOLVE-C78's `(x, x)` row.
fn twice_returned_capture() -> TypedProgram {
    TypedProgram::construct(profile(), |builder| {
        let input = slot(
            builder,
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            0,
        )?;
        let flag = builder.declare_slot(
            SolveValueType::scalar(SolveScalarType::Boolean),
            SolveStorageClass::Input,
            SolveSlotAccess::ReadOnly,
            span(1),
        )?;
        let output = slot(
            builder,
            SolveStorageClass::Output,
            SolveSlotAccess::ReadWrite,
            2,
        )?;
        let loaded = builder.load(input, span(3))?;
        let test = builder.load(flag, span(4))?;
        let capture = builder.unary(SolveUnaryOperator::Negate, loaded, span(5))?;
        let results = builder.conditional(
            test,
            &[capture],
            vec![vector(3); 2],
            span(9),
            both_results,
            both_results,
        )?;
        let folded = builder.fold(
            one_pass(),
            &[results[0], results[1]],
            &[],
            span(10),
            |region, carried, _, _, outputs| {
                let first = region.load(carried[0], span(11))?;
                let index =
                    region.constant(SolveValue::integer(profile(), 1).unwrap(), span(12))?;
                let value = region.constant(SolveValue::real(profile(), 7.0), span(13))?;
                let set = region.update_element(first, value, &[index], span(14))?;
                region.store(outputs[0], set, span(15))?;
                let second = region.load(carried[1], span(16))?;
                region.store(outputs[1], second, span(17))
            },
        )?;
        let sum = builder.binary(SolveBinaryOperator::Add, folded[0], folded[1], span(18))?;
        builder.store(output, sum, span(19))
    })
    .unwrap()
}

/// SOLVE-C78: a capture's cells go to one of the results that return it;
/// the other keeps its own, so the fold rewriting carry 0 in place leaves
/// carry 1 alone.
#[test]
fn a_capture_returned_as_two_results_lends_its_cells_to_one() {
    let program = twice_returned_capture();
    let homes = program.storage_plan().aliases().registers();
    assert_resolved(homes);
    let SolveOperation::Fold {
        initial,
        destinations,
        ..
    } = program.operations()[4].operation()
    else {
        panic!("operation 4 is the fold");
    };
    let roots = |registers: &[SolveRegisterId]| {
        (
            storage_root(homes, registers[0].index()),
            storage_root(homes, registers[1].index()),
        )
    };
    let (first, second) = roots(initial);
    assert_ne!(first, second, "the fold's entries share cells");
    let (first, second) = roots(destinations);
    assert_ne!(first, second, "the fold's results share cells");
    assert_private(&program);
}

/// The rows above keep every root private too.
#[test]
fn every_alias_rule_keeps_a_root_private() {
    for program in [
        update_chain(SolveStorageClass::Input),
        fold_program(false, false),
        fold_program(true, false),
        fold_program(false, true),
        carried_conditional(false),
        carried_conditional(true),
    ] {
        assert_private(&program);
    }
}
