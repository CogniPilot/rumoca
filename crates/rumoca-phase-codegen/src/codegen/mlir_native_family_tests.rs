//! The MLIR target's native-family loop, pinned op by op: one family whose
//! base program reaches every operation the target lowers, over a
//! three-binder domain (one binder of extent 1), in binary64 and binary32.

use super::*;
use rumoca_ir_solve as solve;

use super::codegen_test_support::builtin_template;

fn fixture_span() -> rumoca_core::Span {
    rumoca_core::Span::from_offsets(
        rumoca_core::SourceId::from_source_name("mlir_native_family_fixture.mo"),
        1,
        2,
    )
}

fn binder(id: usize, name: &str, upper: i64) -> rumoca_core::StructuredIndexBinder {
    rumoca_core::StructuredIndexBinder {
        provenance: rumoca_core::IndexBinderProvenance::Generated,
        id,
        display_name: name.to_string(),
        lower: 1,
        upper,
        step: 1,
    }
}

const UNARY: [solve::UnaryOp; 20] = [
    solve::UnaryOp::Neg,
    solve::UnaryOp::Abs,
    solve::UnaryOp::Sqrt,
    solve::UnaryOp::Floor,
    solve::UnaryOp::Ceil,
    solve::UnaryOp::Trunc,
    solve::UnaryOp::Sin,
    solve::UnaryOp::Cos,
    solve::UnaryOp::Tan,
    solve::UnaryOp::Asin,
    solve::UnaryOp::Acos,
    solve::UnaryOp::Atan,
    solve::UnaryOp::Sinh,
    solve::UnaryOp::Cosh,
    solve::UnaryOp::Tanh,
    solve::UnaryOp::Exp,
    solve::UnaryOp::Log,
    solve::UnaryOp::Log10,
    solve::UnaryOp::Not,
    solve::UnaryOp::Sign,
];

const BINARY: [solve::BinaryOp; 10] = [
    solve::BinaryOp::Add,
    solve::BinaryOp::Sub,
    solve::BinaryOp::Mul,
    solve::BinaryOp::Div,
    solve::BinaryOp::Pow,
    solve::BinaryOp::Atan2,
    solve::BinaryOp::Min,
    solve::BinaryOp::Max,
    solve::BinaryOp::And,
    solve::BinaryOp::Or,
];

const COMPARE: [solve::CompareOp; 6] = [
    solve::CompareOp::Lt,
    solve::CompareOp::Le,
    solve::CompareOp::Gt,
    solve::CompareOp::Ge,
    solve::CompareOp::Eq,
    solve::CompareOp::Ne,
];

/// Registers 0..=6 hold a strided constant, time, a strided state, a
/// parameter, an indexed parameter with no range and one with four entries,
/// and a move; then one register per unary, binary and comparison operation,
/// a select on the last comparison, and the store.
fn every_op_problem(format: solve::SolveRealFormat) -> solve::SolveProblem {
    let domain = rumoca_core::StructuredIndexDomain {
        binders: vec![binder(0, "i", 2), binder(1, "j", 3), binder(2, "k", 1)],
    };
    let mut ops = vec![
        solve::LinearOp::Const { dst: 0, value: 0.5 },
        solve::LinearOp::LoadTime { dst: 1 },
        solve::LinearOp::LoadY { dst: 2, index: 0 },
        solve::LinearOp::LoadP { dst: 3, index: 1 },
        solve::LinearOp::LoadIndexedP {
            dst: 4,
            base: 2,
            count: 0,
            index: 0,
        },
        solve::LinearOp::LoadIndexedP {
            dst: 5,
            base: 2,
            count: 4,
            index: 3,
        },
        solve::LinearOp::Move { dst: 6, src: 2 },
    ];
    let mut dst = 7;
    for op in UNARY {
        ops.push(solve::LinearOp::Unary { dst, op, arg: 2 });
        dst += 1;
    }
    for op in BINARY {
        ops.push(solve::LinearOp::Binary {
            dst,
            op,
            lhs: 2,
            rhs: 3,
        });
        dst += 1;
    }
    for op in COMPARE {
        ops.push(solve::LinearOp::Compare {
            dst,
            op,
            lhs: 2,
            rhs: 3,
        });
        dst += 1;
    }
    ops.push(solve::LinearOp::Select {
        dst,
        cond: dst - 1,
        if_true: 2,
        if_false: 0,
    });
    ops.push(solve::LinearOp::StoreOutput { src: dst });
    let mut problem = solve::SolveProblem::default();
    problem.continuous.derivative_rhs = solve::ComputeBlock {
        nodes: vec![solve::ComputeNode::AffineStencil {
            output_map: solve::TensorOutputMap::dense_contiguous(0, &domain)
                .expect("valid dense output map"),
            domain,
            base_ops: ops,
            load_strides: vec![solve::AffineStencilLoadStride {
                op_position: 2,
                terms: vec![
                    solve::AffineStencilIndexStrideTerm {
                        dimension: 0,
                        stride: 3,
                    },
                    solve::AffineStencilIndexStrideTerm {
                        dimension: 1,
                        stride: 1,
                    },
                ],
            }],
            const_strides: vec![solve::AffineStencilConstStride {
                op_position: 0,
                terms: vec![
                    solve::AffineStencilConstStrideTerm {
                        dimension: 0,
                        stride: 1.0,
                    },
                    solve::AffineStencilConstStrideTerm {
                        dimension: 1,
                        stride: 0.25,
                    },
                ],
            }],
            metadata: solve::TensorNodeMetadata::default(),
            span: fixture_span(),
        }],
    };
    problem.row_arithmetic =
        solve::SolveArithmeticProfile::construct(format, solve::SolveIntegerDomain::FULL);
    problem
}

fn render(format: solve::SolveRealFormat) -> String {
    render_solve_template_with_name(
        &every_op_problem(format),
        &solve::SolveArtifacts::default(),
        builtin_template("mlir", "mlir.mlir.jinja"),
        "EveryOpFamily",
    )
    .expect("the every-op family renders")
}

#[test]
fn every_native_family_operation_lowers_in_binary64() {
    let mlir = render(solve::SolveRealFormat::Binary64);
    for line in [
        "scf.for %drv_nf0_row = %drv_nf0_begin to %drv_nf0_end step %drv_nf0_step {",
        "%drv_nf0_quot0 = arith.divui %drv_nf0_row_i64, %drv_nf0_stride0 : i64",
        "%drv_nf0_coord2 = arith.constant 0 : i64",
        "%drv_nf0_r0_base = arith.constant 0.5 : f64",
        "%drv_nf0_r0_scale1 = arith.constant 0.25 : f64",
        "%drv_nf0_r2_load_scale0 = arith.constant 3 : i64",
        "%drv_nf0_r4_indexed_base = arith.constant 2 : index",
        "%drv_nf0_r5_indexed_high = arith.constant 3.0 : f64",
        "%drv_nf0_r6_move_one = arith.constant 1.0 : f64",
        "= math.log10 ",
        "%drv_nf0_r26_neg = arith.constant -1.0 : f64",
        "= math.atan2 ",
        "arith.andi %drv_nf0_r35_lhs_bool, %drv_nf0_r35_rhs_bool : i1",
        "arith.cmpf une, %drv_nf0_r2, %drv_nf0_r3 : f64",
        "memref.store %drv_nf0_r43, %out[%drv_nf0_output_index] : memref<?xf64>",
    ] {
        assert!(mlir.contains(line), "missing `{line}`:\n{mlir}");
    }
}

#[test]
fn every_native_family_operation_lowers_in_binary32() {
    let mlir = render(solve::SolveRealFormat::Binary32);
    for line in [
        "%drv_nf0_r0_base = arith.constant 0x3F000000 : f32",
        "%drv_nf0_r0_scale1 = arith.constant 0x3E800000 : f32",
        "%drv_nf0_r1 = arith.truncf %t : f64 to f32",
        "memref.store %drv_nf0_r43, %out[%drv_nf0_output_index] : memref<?xf32>",
    ] {
        assert!(mlir.contains(line), "missing `{line}`:\n{mlir}");
    }
}

/// binary64 prints its value as is; binary32 prints the exact bit pattern of
/// a value Solve IR issued as binary32 and refuses one that is not.
#[test]
fn a_literal_is_printed_in_the_issued_type_or_refused() {
    let mut env = create_environment();
    env.add_template("target", builtin_template("mlir", "mlir.mlir.jinja"))
        .unwrap();
    let template = env.get_template("target").unwrap();
    let capture = template
        .render_captured(minijinja::context! {
            real => minijinja::context!{bits => 64}, model_name => "Literal"
        })
        .unwrap();
    let literal = |value: f64, bits: u32| {
        capture
            .state()
            .call_macro("real_constant", &[value.into(), bits.into()])
    };
    let binary64 = |value| literal(value, 64);
    assert_eq!(binary64(0.1).unwrap(), "0.1");
    // MLIR float literals need a `.`; Rust's shortest text for these has none.
    assert_eq!(binary64(1e-7).unwrap(), "0.0000001");
    assert_eq!(binary64(1e20).unwrap(), "100000000000000000000.0");
    assert_eq!(binary64(2.0).unwrap(), "2.0");
    let binary32 = |value| literal(value, 32);
    assert_eq!(binary32(f64::from(0.1_f32)).unwrap(), "0x3DCCCCCD");
    assert_eq!(binary32(-2.0).unwrap(), "0xC0000000");
    assert!(binary32(f64::NAN).unwrap().starts_with("0x7F"));
    let error = binary32(0.1).expect_err("0.1 is not a binary32 value");
    assert!(
        error
            .to_string()
            .contains("real-constant: 0.1 is not a binary32 value"),
        "{error}"
    );
}

#[test]
fn extremum_helpers_keep_nan_and_tie_semantics_in_the_issued_format() {
    for (format, ty) in [
        (solve::SolveRealFormat::Binary32, "f32"),
        (solve::SolveRealFormat::Binary64, "f64"),
    ] {
        let mlir = render(format);
        for (name, predicate) in [("min", "olt"), ("max", "ogt")] {
            let signature = format!("func.func private @rumoca_real_{name}(%a: {ty}, %b: {ty})");
            let body = mlir
                .split_once(&signature)
                .unwrap()
                .1
                .split_once('}')
                .unwrap()
                .0;
            assert!(body.contains(&format!("arith.cmpf {predicate}, %a, %b : {ty}")));
            assert!(body.contains("arith.ori %bn, %strict"));
            assert!(body.contains("arith.select %keep, %a, %b"));
            assert!(body.contains("arith.addf %a, %b"));
            assert!(body.contains("arith.select %both, %quiet, %chosen"));
            assert!(mlir.contains(&format!("func.call @rumoca_real_{name}(")));
        }
    }
}
