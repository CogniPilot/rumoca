//! Dense two-dimensional operands with independent buffer offsets.
use super::benchmark_matmul::{fixture_span, full_pattern};
use crate::support;
use rumoca_exec_mlir::{MlirError, compile_derivative_rhs};
use rumoca_ir_solve::{ComputeBlock, ComputeNode, LinearOp, SolveProblem, VarLayout};
use rumoca_phase_codegen::{render_solve_template_with_name, templates};

#[test]
fn compiled_register_product_respects_explicit_output_placement() {
    check_placed_product(false);
    check_placed_product(true);
}

fn check_placed_product(transpose: bool) {
    use rumoca_ir_solve::{ScalarProgramBlock, TensorInputKind};
    let load = |dst_start, input| LinearOp::TensorLoad {
        dst_start,
        input,
        input_start: 0,
        count: 6,
        seed_start: None,
        lanes: 1,
    };
    let mut program = vec![load(0, TensorInputKind::P), load(6, TensorInputKind::Y)];
    if transpose {
        program.push(LinearOp::TensorTranspose {
            dst_start: 16,
            src_start: 6,
            rows: 3,
            columns: 2,
            element_width: 1,
            lanes: 1,
        });
    }
    program.extend([
        LinearOp::MatrixMultiply {
            dst_start: 12,
            lhs_start: 0,
            rhs_start: if transpose { 16 } else { 6 },
            rows: 2,
            inner: 3,
            columns: 2,
            lanes: 1,
        },
        LinearOp::StoreOutputRange {
            start: 12,
            stride: 1,
            count: 4,
        },
    ]);
    let span = fixture_span("placed_product.mo");
    let rhs = ScalarProgramBlock::with_output_indices(vec![program], vec![span], vec![2, 3, 4, 5])
        .unwrap();
    let bindings = (0..6)
        .flat_map(|i| {
            [
                (format!("x{i}"), rumoca_ir_solve::scalar_slot_y(i)),
                (format!("p{i}"), rumoca_ir_solve::scalar_slot_p(i)),
            ]
        })
        .collect();
    let problem = SolveProblem::with_derivative_rhs(
        ComputeBlock::from_scalar_program_block(rhs),
        VarLayout::from_parts(bindings, 6, 6),
    )
    .unwrap();
    let artifacts = rumoca_eval_solve::artifacts::lower_solve_artifacts(&problem).unwrap();
    let template = templates::builtin_target("mlir")
        .unwrap()
        .template_source("mlir.mlir.jinja")
        .unwrap();
    let rendered =
        render_solve_template_with_name(&problem, &artifacts, template, "placed").unwrap();
    assert_eq!(rendered.contains("memref.transpose"), transpose);
    let compiled = match compile_derivative_rhs(&problem, &artifacts, None, "placed") {
        Ok(compiled) => compiled,
        Err(MlirError::ToolNotFound { tool, .. }) => return support::missing_cpu_tool(tool),
        Err(error) => panic!("{error}"),
    };
    let mut out = [99.0; 6];
    compiled
        .call(
            &[1., 0., 0., 1., 2., -1.],
            &[1., 2., 3., 4., 5., 6.],
            0.,
            &mut out,
        )
        .unwrap();
    let expected = if transpose {
        [0., 0., 1., 2., 4., 8.]
    } else {
        [0., 0., 7., -1., 16., -1.]
    };
    assert_eq!(out, expected);
}

fn rhs_index(index: usize, swap: bool) -> usize {
    1 + if swap && index < 2 { 1 - index } else { index }
}

fn product(rows: usize, inner: usize, columns: usize, swap: bool) -> SolveProblem {
    let count = 2 * rows * columns;
    let span = fixture_span("borrowed_product.mo");
    let parameters = rows * inner + 2;
    let bindings = (0..count)
        .map(|i| (format!("x{i}"), rumoca_ir_solve::scalar_slot_y(i)))
        .chain((0..parameters).map(|i| (format!("p{i}"), rumoca_ir_solve::scalar_slot_p(i))))
        .collect();
    let lhs_ops = if rows == 5 {
        vec![LinearOp::TensorLoad {
            dst_start: 0,
            input: rumoca_ir_solve::TensorInputKind::P,
            input_start: 2,
            count: rows * inner,
            lanes: 1,
            seed_start: None,
        }]
    } else {
        (0..rows * inner)
            .map(|i| LinearOp::LoadP {
                dst: i as u32,
                index: 2 + i,
            })
            .collect()
    };
    let rhs_ops = (0..inner * columns)
        .map(|i| LinearOp::LoadY {
            dst: (rows * inner + i) as u32,
            index: rhs_index(i, swap),
        })
        .collect();
    let node = ComputeNode::MatMul {
        lhs_ops,
        rhs_ops,
        lhs_start: 0,
        rhs_start: (rows * inner) as u32,
        m: rows,
        k: inner,
        n: columns,
        lhs_pattern: full_pattern(rows, inner, span),
        rhs_pattern: full_pattern(inner, columns, span),
        metadata: Default::default(),
        span,
    };
    SolveProblem::with_derivative_rhs(
        ComputeBlock {
            nodes: vec![node.clone(), node],
        },
        VarLayout::from_parts(bindings, count, parameters),
    )
    .unwrap()
}

#[test]
fn borrow_only_contiguous_dense_operands() {
    for (rows, inner, columns, swap) in [(4, 2, 3, false), (5, 3, 2, false), (4, 2, 3, true)] {
        let problem = product(rows, inner, columns, swap);
        let artifacts = rumoca_eval_solve::artifacts::lower_solve_artifacts(&problem).unwrap();
        let template = templates::builtin_target("mlir")
            .unwrap()
            .template_source("mlir.mlir.jinja")
            .unwrap();
        let mlir =
            render_solve_template_with_name(&problem, &artifacts, template, "projection").unwrap();
        assert_eq!(mlir.contains("memref.subview %p[2]"), !swap);
        assert_eq!(mlir.contains("memref.subview %y[1]"), !swap);
        assert_eq!(mlir.contains("_A = memref.alloc()"), swap);
        assert!(mlir.contains(&format!("memref.subview %out[{}]", rows * columns)));
        let compiled = match compile_derivative_rhs(&problem, &artifacts, None, "projection") {
            Ok(c) => c,
            Err(MlirError::ToolNotFound { tool, .. }) => {
                support::missing_cpu_tool(tool);
                continue;
            }
            Err(error) => panic!("{error}"),
        };
        let p: Vec<_> = (0..2 + rows * inner)
            .map(|i| (i as f64 - 4.0) * 0.25)
            .collect();
        let y: Vec<_> = (0..2 * rows * columns)
            .map(|i| (i as f64 - 1.0) * 2.0)
            .collect();
        let mut out = vec![0.0; 2 * rows * columns];
        compiled.call(&y, &p, 0.0, &mut out).unwrap();
        for (i, value) in out.iter().enumerate() {
            let expected = (0..inner)
                .map(|k| {
                    let j = k * columns + i % columns;
                    p[2 + (i / columns % rows) * inner + k] * y[rhs_index(j, swap)]
                })
                .sum::<f64>();
            assert_eq!(*value, expected);
        }
    }
}
