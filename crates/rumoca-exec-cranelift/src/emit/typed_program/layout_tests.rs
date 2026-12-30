use super::*;
use rumoca_core::{SourceId, Span};

fn span(offset: usize) -> Span {
    Span::from_offsets(
        SourceId::from_source_name("typed_storage.modelica"),
        offset,
        offset + 1,
    )
}

fn arithmetic() -> solve::SolveArithmeticProfile {
    solve::SolveArithmeticProfile::construct(
        solve::SolveRealFormat::Binary64,
        solve::SolveIntegerDomain::construct(i32::MIN.into(), i32::MAX.into()).unwrap(),
    )
}

#[test]
fn checked_storage_forwards_one_functional_update_without_mutating_input() {
    let arithmetic = arithmetic();
    let tensor =
        solve::SolveValueType::tensor(solve::SolveScalarType::real(arithmetic), vec![4]).unwrap();
    let program = solve::TypedProgram::construct(arithmetic, |builder| {
        let input = builder.declare_slot(
            tensor.clone(),
            solve::SolveStorageClass::Input,
            solve::SolveSlotAccess::ReadOnly,
            span(0),
        )?;
        let output = builder.declare_slot(
            tensor.clone(),
            solve::SolveStorageClass::Output,
            solve::SolveSlotAccess::ReadWrite,
            span(1),
        )?;
        let aggregate = builder.load(input, span(2))?;
        let index =
            builder.constant(solve::SolveValue::integer(arithmetic, 2).unwrap(), span(3))?;
        let value = builder.constant(solve::SolveValue::real(arithmetic, 9.0), span(4))?;
        let updated = builder.update_element(aggregate, value, &[index], span(5))?;
        builder.store(output, updated, span(6))
    })
    .unwrap();

    let layout = ProgramLayout::new(&program, (1, 1), IssuedHomes::of(&program)).unwrap();
    let solve::SolveOperation::Load {
        destination: aggregate,
        ..
    } = program.operations()[0].operation()
    else {
        panic!("first operation is the aggregate load")
    };
    let solve::SolveOperation::UpdateElement {
        destination: updated,
        ..
    } = program.operations()[3].operation()
    else {
        panic!("fourth operation is the functional update")
    };
    let aggregate = &layout.registers[aggregate.index()];
    let updated = &layout.registers[updated.index()];
    assert_eq!(aggregate.base, StorageBase::Input);
    assert_eq!(aggregate.cell, 0);
    assert_eq!(updated.base, StorageBase::Output);
    assert_eq!(updated.cell, 0);
}

#[test]
fn checked_storage_never_aliases_a_read_only_constant_tape_slot() {
    let arithmetic = arithmetic();
    let tensor =
        solve::SolveValueType::tensor(solve::SolveScalarType::real(arithmetic), vec![4]).unwrap();
    let program = solve::TypedProgram::construct(arithmetic, |builder| {
        let constant = builder.declare_slot(
            tensor,
            solve::SolveStorageClass::Constant,
            solve::SolveSlotAccess::ReadOnly,
            span(10),
        )?;
        let aggregate = builder.load(constant, span(11))?;
        let index =
            builder.constant(solve::SolveValue::integer(arithmetic, 2).unwrap(), span(12))?;
        let value = builder.constant(solve::SolveValue::real(arithmetic, 9.0), span(13))?;
        let _updated = builder.update_element(aggregate, value, &[index], span(14))?;
        Ok(())
    })
    .unwrap();

    let layout = ProgramLayout::new(&program, (0, 0), IssuedHomes::of(&program)).unwrap();
    let solve::SolveOperation::Load {
        destination: aggregate,
        slot,
    } = program.operations()[0].operation()
    else {
        panic!("first operation is the constant-slot load")
    };
    let slot = &layout.slots[slot.index()];
    let aggregate = &layout.registers[aggregate.index()];
    assert_eq!(slot.base, StorageBase::Tape);
    assert_eq!(aggregate.base, StorageBase::Tape);
    assert_ne!(aggregate.cell, slot.cell);
}

#[test]
fn checked_storage_keeps_address_free_scalars_out_of_the_tape() {
    let arithmetic = arithmetic();
    let program = solve::TypedProgram::construct(arithmetic, |builder| {
        // The slot value is unknown to the arithmetic constructor, so this
        // fixture retains the dependency whose storage lifetime it checks.
        let source = builder.declare_slot(
            solve::SolveValueType::scalar(solve::SolveScalarType::real(arithmetic)),
            solve::SolveStorageClass::Constant,
            solve::SolveSlotAccess::ReadOnly,
            span(20),
        )?;
        let first = builder.load(source, span(20))?;
        let live = builder.unary(solve::SolveUnaryOperator::Negate, first, span(21))?;
        let reused = builder.constant(solve::SolveValue::real(arithmetic, 3.0), span(22))?;
        let _result = builder.binary(solve::SolveBinaryOperator::Add, live, reused, span(23))?;
        Ok(())
    })
    .unwrap();

    let layout = ProgramLayout::new(&program, (0, 0), IssuedHomes::of(&program)).unwrap();
    assert_eq!(layout.tape_cells, 1, "only the constant slot needs a cell");
    for (ordinal, location) in layout.registers.iter().enumerate() {
        assert_eq!(location.base, StorageBase::Scalar);
        assert_eq!(location.cell as usize, ordinal);
    }
}

#[test]
fn checked_storage_keeps_same_operation_inputs_and_output_disjoint() {
    let arithmetic = arithmetic();
    let program = solve::TypedProgram::construct(arithmetic, |builder| {
        let scalar = solve::SolveValueType::scalar(solve::SolveScalarType::real(arithmetic));
        let lhs = builder.declare_slot(
            scalar.clone(),
            solve::SolveStorageClass::Constant,
            solve::SolveSlotAccess::ReadOnly,
            span(30),
        )?;
        let rhs = builder.declare_slot(
            scalar,
            solve::SolveStorageClass::Constant,
            solve::SolveSlotAccess::ReadOnly,
            span(31),
        )?;
        let lhs = builder.load(lhs, span(30))?;
        let rhs = builder.load(rhs, span(31))?;
        let _result = builder.binary(solve::SolveBinaryOperator::Add, lhs, rhs, span(32))?;
        Ok(())
    })
    .unwrap();

    let layout = ProgramLayout::new(&program, (0, 0), IssuedHomes::of(&program)).unwrap();
    assert!(
        layout
            .registers
            .iter()
            .all(|location| location.base == StorageBase::Scalar)
    );
    let cells = layout
        .registers
        .iter()
        .map(|location| location.cell)
        .collect::<std::collections::HashSet<_>>();
    assert_eq!(cells.len(), 3);
}

#[test]
fn runtime_tensor_lowering_refuses_a_missing_result_descriptor() {
    let arithmetic = arithmetic();
    let tensor_type = solve::SolveRuntimeTensorType::construct(
        solve::SolveScalarType::real(arithmetic),
        Box::new([rumoca_core::ExtentConstraint::Flexible]),
    )
    .unwrap();
    let program = solve::TypedProgram::construct(arithmetic, |builder| {
        let element = builder.constant(solve::SolveValue::real(arithmetic, 1.0), span(40))?;
        let length =
            builder.constant(solve::SolveValue::integer(arithmetic, 2).unwrap(), span(41))?;
        let tensor = builder.runtime_fill(tensor_type, element, &[length], span(42))?;
        builder.publish_runtime_tensor(tensor, span(43))?;
        Ok(())
    })
    .unwrap();
    let mut layout = ProgramLayout::new(&program, (0, 0), IssuedHomes::of(&program)).unwrap();
    lower_with_layout(&program, &layout).unwrap();

    // Damage only the backend layout. The checked Solve program still
    // publishes its valid tensor at the first result ordinal.
    layout.runtime_results.end = layout.runtime_results.start;
    let error = lower_with_layout(&program, &layout).unwrap_err();
    assert!(matches!(
        error,
        CompileError::Backend(message) if message == "native runtime tensor descriptor layout is invalid"
    ));
}

fn lower_with_layout(
    program: &solve::TypedProgram,
    layout: &ProgramLayout,
) -> Result<(), CompileError> {
    let mut module = JITModule::new(host_jit_builder()?);
    let pointer_type = module.target_config().pointer_type();
    let mut context = module.make_context();
    program_signature(&mut context.func.signature, pointer_type, false);
    let mut builder_context = FunctionBuilderContext::new();
    let mut builder = FunctionBuilder::new(&mut context.func, &mut builder_context);
    let entry = builder.create_block();
    builder.append_block_params_for_function_params(entry);
    builder.switch_to_block(entry);
    builder.seal_block(entry);
    let [input, output, _] = builder.block_params(entry) else {
        panic!("typed entry has input, output, and scratch parameters");
    };
    let (input, output) = (*input, *output);
    let _frame = scratch::enter(&mut builder);
    let tape = create_tape(&mut builder, pointer_type, layout.tape_cells)?;
    ProgramLowerer {
        scalar_values: vec![None; layout.registers.len()],
        scalar_forwarding: None,
        emission: Emission::Probe,
        builder: &mut builder,
        module: &mut module,
        math: &mut MathImports::default(),
        pointer_type,
        input,
        output,
        tape,
        layout,
        outputs: &[],
        functions: &[],
        recursive_calls: None,
        flags: MemFlags::new(),
        observation: None,
        intervals: program.integer_intervals(),
        ordinal: 0,
        table: None,
        trial_faults: &[],
        trial_fault_owner: None,
        observation_records: &[],
        inline_depth: 0,
        bound_bodies: &mut BoundBodies::new(),
        input_placement: None,
        output_placement: None,
        issued_fold_carry: Vec::new(),
    }
    .lower()?;
    status::succeed(&mut builder);
    scratch::finalize(builder);
    Ok(())
}
