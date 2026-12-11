//! A selected operation already in a row is kept, with its arms lowered to
//! the scalar forms the templates print.

use super::*;
use rumoca_ir_solve::{CompareOp, FunctionConditionalProgram, ScalarProgramBlock};
use std::sync::Arc;

fn span() -> rumoca_core::Span {
    rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("scalar_selected.mo"),
        0,
        1,
    )
}

/// Selects `{10, 20}` where `p[0] > 1` and otherwise its two captures,
/// `{p[0], p[1]}`, which the fallback loads as one range of two. The row
/// stores element `element` of the result.
fn program(element: Reg) -> Vec<LinearOp> {
    let condition = vec![
        LinearOp::LoadFunctionConditionalCapture { dst: 0, index: 0 },
        LinearOp::Const { dst: 1, value: 1.0 },
        LinearOp::Compare {
            dst: 2,
            op: CompareOp::Gt,
            lhs: 0,
            rhs: 1,
        },
        LinearOp::StoreOutput { src: 2 },
    ];
    let result = vec![
        LinearOp::Const {
            dst: 0,
            value: 10.0,
        },
        LinearOp::Const {
            dst: 1,
            value: 20.0,
        },
        LinearOp::StoreOutputRange {
            start: 0,
            count: 2,
            stride: 1,
        },
    ];
    let fallback = vec![
        LinearOp::LoadFunctionConditionalCaptureRange {
            dst_start: 0,
            index_start: 0,
            count: 2,
        },
        LinearOp::StoreOutputRange {
            start: 0,
            count: 2,
            stride: 1,
        },
    ];
    let selected = FunctionConditionalProgram::checked(2, vec![2], [(condition, result)], fallback)
        .expect("a checked selection over two captures");
    vec![
        LinearOp::LoadP { dst: 0, index: 0 },
        LinearOp::LoadP { dst: 1, index: 1 },
        LinearOp::FunctionConditional {
            dst_start: 2,
            capture_start: 0,
            program: Arc::new(selected),
        },
        LinearOp::StoreOutput { src: 2 + element },
    ]
}

fn run(ops: &[LinearOp], p: &[f64]) -> f64 {
    let block =
        ScalarProgramBlock::with_output_indices(vec![ops.to_vec()], vec![span()], vec![0]).unwrap();
    let mut out = [f64::NAN];
    crate::eval_scalar_program_block(&block, &[], p, 0.0, None, &mut out).unwrap();
    out[0]
}

fn range_loads(ops: &[LinearOp]) -> usize {
    ops.iter()
        .map(|op| match op {
            LinearOp::FunctionConditional { program, .. } => {
                let arms = program
                    .arms
                    .iter()
                    .flat_map(|arm| [&arm.condition, &arm.result]);
                arms.chain(std::iter::once(&program.fallback))
                    .map(|region| range_loads(region))
                    .sum()
            }
            LinearOp::LoadFunctionConditionalCaptureRange { .. } => 1,
            _ => 0,
        })
        .sum()
}

#[test]
fn a_selection_in_the_row_keeps_every_capture_of_a_range() {
    for element in [0, 1] {
        let canonical = program(element);
        let lowered = lower_scalar_ops(&canonical, None, AssertionLowering::TypedCall)
            .expect("the selection is lowered");
        assert_eq!(range_loads(&canonical), 1);
        assert_eq!(range_loads(&lowered), 0, "{lowered:?}");
        for (p, expected) in [
            ([0.5, 7.0], [0.5, 7.0]),
            ([1.0, -3.0], [1.0, -3.0]),
            ([2.0, 7.0], [10.0, 20.0]),
        ] {
            assert_eq!(run(&canonical, &p), expected[element as usize]);
            assert_eq!(run(&lowered, &p), expected[element as usize]);
        }
    }
}

#[test]
fn a_selection_whose_arm_holds_a_tensor_operation_stays_unlowerable() {
    let mut canonical = program(0);
    let LinearOp::FunctionConditional { program, .. } = &mut canonical[2] else {
        unreachable!();
    };
    let mut selected = (**program).clone();
    selected.fallback.insert(
        0,
        LinearOp::TensorLoad {
            dst_start: 0,
            input: TensorInputKind::P,
            input_start: 0,
            count: 2,
            seed_start: None,
            lanes: 1,
        },
    );
    *program = Arc::new(selected);
    assert!(lower_scalar_ops(&canonical, None, AssertionLowering::TypedCall).is_err());
}
