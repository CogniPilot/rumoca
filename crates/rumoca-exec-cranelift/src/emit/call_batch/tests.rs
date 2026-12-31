use crate::emit::register_allocation::DIRECT_LOWERING_MIN_CALLS;
use crate::emit::{
    CompileError, CraneliftEmitter, LinearOp, RowEntry, RowKind, compile_jacobian_rows,
    compile_selectable_residual_rows, plan_row,
};
use cranelift_codegen::ir::Opcode;
use rumoca_ir_solve::TensorIndex;

#[test]
fn large_jacobian_call_preserves_seed_offsets_and_selected_entries() {
    let count = DIRECT_LOWERING_MIN_CALLS + 1;
    let mut rows = Vec::new();
    let mut expected = Vec::new();
    let seed: Vec<_> = (0..count).map(|i| -(i as f64)).collect();
    for (index, &value) in seed.iter().enumerate() {
        let mut row = vec![LinearOp::LoadSeed { dst: 0, index }];
        if index % 3 == 0 {
            row.push(LinearOp::LoadP { dst: 1, index: 0 });
            row.push(LinearOp::StoreOutputRange {
                start: 0,
                count: 2,
                stride: 1,
            });
            expected.extend([value, 8.5]);
        } else {
            row.push(LinearOp::StoreOutput { src: 0 });
            expected.push(value);
        }
        rows.push(row);
    }
    let compiled = compile_jacobian_rows(&rows).unwrap();
    let mut out = vec![f64::NAN; expected.len()];
    compiled.call(&[], &[8.5], 0.0, &seed, &mut out).unwrap();
    // The test build also evaluates each program separately to check the result.
    assert_eq!(compiled.program_call_count(), 1 + count);
    for (actual, value) in out.iter().zip(expected) {
        assert_eq!(actual.to_bits(), value.to_bits());
    }
    for index in [DIRECT_LOWERING_MIN_CALLS - 1, DIRECT_LOWERING_MIN_CALLS] {
        let selected = compiled
            .call_program_output((index, 0), &[], &[8.5], 0.0, &seed, &[])
            .unwrap();
        assert_eq!(selected.to_bits(), seed[index].to_bits());
    }
}

fn indexed_output(index: usize) -> Vec<LinearOp> {
    vec![
        LinearOp::Const { dst: 0, value: 7.0 },
        LinearOp::LoadP { dst: 1, index },
        LinearOp::LoadIndexedRegister {
            dst: 2,
            base: 0,
            stride: 1,
            dimensions: Box::new([1]),
            indices: Box::new([TensorIndex::Runtime(1)]),
        },
        LinearOp::StoreOutput { src: 2 },
    ]
}

#[test]
fn large_residual_call_stops_at_the_first_failure_and_keeps_outputs_atomic() {
    let count = DIRECT_LOWERING_MIN_CALLS + 2;
    let mut rows = vec![
        vec![
            LinearOp::Const { dst: 0, value: 7.0 },
            LinearOp::StoreOutput { src: 0 },
        ];
        count
    ];
    rows[DIRECT_LOWERING_MIN_CALLS - 1] = indexed_output(0);
    rows[DIRECT_LOWERING_MIN_CALLS] = indexed_output(1);
    let compiled = compile_selectable_residual_rows(&rows, None).unwrap();
    let mut out = vec![1.5; count];
    for (parameters, first) in [([2.0, 3.0], 2), ([1.0, 3.0], 3)] {
        let err = compiled.call(&[], &parameters, 0.0, &mut out).unwrap_err();
        let CompileError::SourceOperation {
            kind: crate::NativeSourceFault::TensorIndex,
            message,
            ..
        } = err
        else {
            panic!("expected an index fault, got {err:?}");
        };
        assert_eq!(message, format!("index {first} is outside 1..=1"));
        assert_eq!(out, vec![1.5; count]);
    }
    compiled.call(&[], &[1.0, 1.0], 0.0, &mut out).unwrap();
    assert_eq!(out, vec![7.0; count]);
    assert_eq!(compiled.jit_call_count(), 3);
}

#[test]
fn batch_checks_only_calls_that_can_return_a_fault_after_queue_flush() {
    let load = vec![
        LinearOp::LoadP { dst: 0, index: 0 },
        LinearOp::StoreOutput { src: 0 },
    ];
    let rows = [load.clone(), indexed_output(0), load];
    let mut emitter = CraneliftEmitter::new(None).unwrap();
    let kind = RowKind::Residual;
    let functions = rows
        .iter()
        .enumerate()
        .map(|(i, row)| {
            emitter
                .compile_row(
                    row,
                    &plan_row(row).unwrap(),
                    kind,
                    &format!("entry_{i}"),
                    false,
                )
                .map(RowEntry::plain)
                .unwrap()
        })
        .collect::<Vec<_>>();
    emitter.module.define_queued().unwrap();
    let batch = emitter.compile_call_batch(&rows, &functions, kind).unwrap();
    let body = emitter.module.queued_body(batch.function);
    let opcodes = body
        .layout
        .blocks()
        .flat_map(|block| body.layout.block_insts(block))
        .map(|inst| body.dfg.insts[inst].opcode())
        .filter(|op| matches!(op, Opcode::Call | Opcode::Brif))
        .collect::<Vec<_>>();
    assert_eq!(
        opcodes,
        [Opcode::Call, Opcode::Call, Opcode::Brif, Opcode::Call]
    );
}
