use super::super::*;
use cranelift_codegen::ir::{Function, InstructionData, Opcode};
use rumoca_core::table_runtime::TableQuantity;

fn interleaved_chains(width: u32, depth: u32) -> Vec<LinearOp> {
    let mut row = vec![LinearOp::LoadP {
        dst: width,
        index: 0,
    }];
    for dst in 0..width {
        let index = dst as usize;
        row.push(LinearOp::LoadY { dst, index });
        row.push(LinearOp::LoadSeed {
            dst: width + 1,
            index,
        });
        row.push(LinearOp::Binary {
            dst,
            op: BinaryOp::Mul,
            lhs: dst,
            rhs: width + 1,
        });
    }
    for _ in 0..depth {
        for dst in 0..width {
            row.push(LinearOp::Binary {
                dst,
                op: BinaryOp::Add,
                lhs: dst,
                rhs: width,
            });
            row.push(LinearOp::StoreOutput { src: dst });
        }
    }
    row
}

fn store_slots(function: &Function) -> Vec<usize> {
    let block = function.layout.entry_block().unwrap();
    let params = function.dfg.block_params(block);
    let [.., output, _offsets, _scratch] = *params else {
        panic!("missing scalar program arguments");
    };
    function
        .layout
        .blocks()
        .flat_map(|block| function.layout.block_insts(block))
        .filter_map(|inst| match function.dfg.insts[inst] {
            InstructionData::Store {
                opcode: Opcode::Store,
                args: [_, base],
                offset,
                ..
            } if base == output => Some(i32::from(offset) as usize / 8),
            _ => None,
        })
        .collect()
}

fn input_flags(function: &Function) -> Vec<MemFlags> {
    let params = function
        .dfg
        .block_params(function.layout.entry_block().unwrap());
    let [inputs @ .., _output, _offsets, _scratch] = params else {
        panic!("missing scalar program arguments");
    };
    function
        .layout
        .blocks()
        .flat_map(|block| function.layout.block_insts(block))
        .filter_map(|inst| match function.dfg.insts[inst] {
            InstructionData::Load {
                opcode: Opcode::Load,
                arg,
                flags,
                ..
            } if inputs.contains(&arg) => Some(flags),
            _ => None,
        })
        .collect()
}

#[test]
fn large_jacobian_groups_stores_by_chain_without_changing_slots() {
    let (width, depth) = (64, 32);
    let row = interleaved_chains(width, depth);
    let mut emitter = CraneliftEmitter::new(None).unwrap();
    let id = emitter
        .compile_row(
            &row,
            &plan_row(&row).unwrap(),
            RowKind::JacobianV,
            "chains",
            false,
        )
        .unwrap();
    let function = emitter.module.queued_body(id);
    let loads = input_flags(function);
    assert_eq!(loads.len(), 2 * width as usize + 1);
    assert!(
        loads
            .iter()
            .all(|flags| flags.readonly() && flags.notrap() && flags.can_move())
    );
    let slots = store_slots(function);
    assert_eq!(slots.len(), (width * depth) as usize);
    for (i, &slot) in slots.iter().enumerate() {
        let expected = (i as u32 % depth) * width + i as u32 / depth;
        assert_eq!(slot, expected as usize, "store {i}");
    }
}

#[test]
fn grouped_jacobian_rechecks_input_lengths_and_preserves_duplicate_range_outputs() {
    let mut row = interleaved_chains(64, 32);
    row.push(LinearOp::StoreOutputRange {
        start: 0,
        count: 64,
        stride: 1,
    });
    let compiled = compile_jacobian_rows(&[row]).unwrap();
    let y = std::array::from_fn::<_, 64, _>(|i| i as f64 - 11.0);
    let mut out = vec![71.0; 64 * 33];
    let short = &y[..63];
    for (state, params, seed) in [
        (short, &[1.0][..], &y[..]),
        (&y[..], &[], &y[..]),
        (&y[..], &[1.0], short),
    ] {
        assert!(matches!(
            compiled.call(state, params, 0.0, seed, &mut out),
            Err(CompileError::Input(_))
        ));
    }
    assert_eq!(compiled.jit_call_count(), 0);
    assert!(out.iter().all(|&v| v == 71.0));
    for (scale, step) in [(0.5, 0.125), (-1.25, -0.25)] {
        let seed = y.map(|v| v * scale);
        compiled.call(&y, &[step], 0.0, &seed, &mut out).unwrap();
        for (i, value) in out.iter().enumerate() {
            let expected = y[i % 64] * seed[i % 64] + ((i / 64 + 1).min(32) as f64) * step;
            assert_eq!(value.to_bits(), expected.to_bits(), "output {i}");
        }
    }
}

#[test]
fn missing_input_proof_or_output_mismatch_preserves_the_original_emission() {
    let row = interleaved_chains(64, 32);
    let mut missing_seed = row.clone();
    missing_seed.retain(|op| !matches!(op, LinearOp::LoadSeed { index: 63, .. }));
    let mut wrong_width = row.clone();
    wrong_width.pop();
    for source in [missing_seed, wrong_width] {
        let mut emitter = CraneliftEmitter::new(None).unwrap();
        let other = plan_row(&source).unwrap();
        let id = emitter
            .compile_row(&row, &other, RowKind::JacobianV, "unproven", false)
            .unwrap();
        // Inspect only. The deliberately inconsistent plans cannot authorize a call.
        let function = emitter.module.queued_body(id);
        assert!(
            input_flags(function)
                .iter()
                .all(|flags| !flags.readonly() && !flags.can_move())
        );
        assert_eq!(store_slots(function), (0..2048).collect::<Vec<_>>());
    }
}

#[test]
fn late_fault_keeps_even_the_first_input_load_ordered_and_the_public_buffer_untouched() {
    let mut row = interleaved_chains(64, 32);
    row.push(LinearOp::TableLookup {
        clock: None,
        quantity: TableQuantity::Value,
        dst: 0,
        table_id: 0,
        column: 1,
        input: 0,
    });
    row.push(LinearOp::StoreOutput { src: 0 });
    let mut emitter = CraneliftEmitter::new(None).unwrap();
    let id = emitter
        .compile_row(
            &row,
            &plan_row(&row).unwrap(),
            RowKind::JacobianV,
            "fault",
            false,
        )
        .unwrap();
    let function = emitter.module.queued_body(id);
    assert!(!input_flags(function)[0].readonly());
    assert_eq!(&store_slots(function)[..2], &[0, 1]);
    let compiled = compile_jacobian_rows(&[row]).unwrap();
    let mut out = vec![42.0; 2049];
    let error = compiled
        .call(&[1.0; 64], &[2.0], 0.0, &[3.0; 64], &mut out)
        .unwrap_err();
    assert!(
        matches!(
            error,
            CompileError::SourceOperation {
                kind: crate::NativeSourceFault::ExternalTable,
                ..
            }
        ),
        "{error}"
    );
    assert!(out.iter().all(|&v| v == 42.0));
}

#[test]
fn residual_batch_keeps_each_programs_dense_offset_after_ranges() {
    let mut row = interleaved_chains(64, 32);
    for op in &mut row {
        if let LinearOp::LoadSeed { dst, .. } = op {
            *op = LinearOp::LoadTime { dst: *dst };
        }
    }
    let prefix = vec![
        LinearOp::LoadP { dst: 0, index: 1 },
        LinearOp::StoreOutputRange {
            start: 0,
            count: 3,
            stride: 0,
        },
    ];
    let compiled = compile_residual_rows(&[prefix.clone(), row, prefix]).unwrap();
    let y = std::array::from_fn::<_, 64, _>(|i| i as f64);
    let mut out = vec![0.0; 2054];
    compiled.call(&y, &[0.25, -3.0], 2.0, &mut out).unwrap();
    assert_eq!(compiled.jit_call_count(), 1);
    assert_eq!(&out[..3], &[-3.0; 3]);
    for (i, value) in out[3..2051].iter().enumerate() {
        assert_eq!(*value, y[i % 64] * 2.0 + (i / 64 + 1) as f64 * 0.25);
    }
    assert_eq!(&out[2051..], &[-3.0; 3]);
}

#[test]
fn only_distinct_full_width_output_cells_and_checked_input_reads_are_independent() {
    let accepted = |load_offset: i32, store_offset: i32, alias: bool| {
        let mut function = Function::new();
        let mut frontend = FunctionBuilderContext::new();
        let mut builder = FunctionBuilder::new(&mut function, &mut frontend);
        let block = builder.create_block();
        let source = builder.append_block_param(block, types::I64);
        let target = builder.append_block_param(block, types::I64);
        builder.switch_to_block(block);
        let output = if alias { source } else { target };
        let flags = MemFlags::new();
        let value = builder.ins().load(types::F64, flags, source, load_offset);
        builder.ins().store(flags, value, output, 0);
        builder.ins().store(flags, value, output, store_offset);
        super::IndependentStores::check(builder.func, block, &[(Some(source), 2)], output, 2)
            .is_some()
    };
    assert!(accepted(8, 8, false));
    assert!(!accepted(8, 8, true));
    for invalid in [-8, 1, 7, 16] {
        assert!(!accepted(invalid, 8, false));
        assert!(!accepted(0, invalid, false));
    }
    assert!(!accepted(0, 0, false));
}
