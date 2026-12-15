//! A native-familmap(|y| 1e-7 * y + 0.5) loop compiles and evaluates in both Real formats:
//! `xdot[i] = c * x[i] + t` over three states, with time read from the
//! binary64 host argument. In binary64, `c = 1e-7`, whose shortest Rust text
//! has an exponent and no `.`, which MLIR float literals require.

use rumoca_core::{SourceId, Span, StructuredIndexBinder, StructuredIndexDomain};
use rumoca_exec_mlir::{CompiledMlirResidual, MlirError, compile_derivative_rhs};
use rumoca_ir_solve::{
    AffineStencilIndexStrideTerm, AffineStencilLoadStride, BinaryOp, ComputeBlock, ComputeNode,
    LinearOp, SolveArithmeticProfile, SolveIntegerDomain, SolveProblem, SolveRealFormat,
    TensorNodeMetadata, TensorOutputMap, VarLayout,
};

use super::super::support;

/// The binary32 value nearest 1e-7: a binary32 problem's constants are
/// binary32 values.
const C32: f64 = 1.000_000_011_686_097_4e-7;

fn constant(format: SolveRealFormat) -> f64 {
    match format {
        SolveRealFormat::Binary32 => C32,
        SolveRealFormat::Binary64 => 1e-7,
    }
}

fn family_problem(format: SolveRealFormat) -> SolveProblem {
    let label = "compile_native_family.mo";
    let span = Span::from_offsets(SourceId::from_source_name(label), 0, label.len());
    let domain = StructuredIndexDomain {
        binders: vec![StructuredIndexBinder {
            provenance: rumoca_core::IndexBinderProvenance::Generated,
            id: 0,
            display_name: "i".to_string(),
            lower: 1,
            upper: 3,
            step: 1,
        }],
    };
    let node = ComputeNode::Map {
        output_map: TensorOutputMap::dense_contiguous(0, &domain).expect("dense output map"),
        domain,
        base_ops: vec![
            LinearOp::Const {
                dst: 0,
                value: constant(format),
            },
            LinearOp::LoadY { dst: 1, index: 0 },
            LinearOp::Binary {
                dst: 2,
                op: BinaryOp::Mul,
                lhs: 0,
                rhs: 1,
            },
            LinearOp::LoadTime { dst: 3 },
            LinearOp::Binary {
                dst: 4,
                op: BinaryOp::Add,
                lhs: 2,
                rhs: 3,
            },
            LinearOp::StoreOutput { src: 4 },
        ],
        load_strides: vec![AffineStencilLoadStride {
            op_position: 1,
            terms: vec![AffineStencilIndexStrideTerm {
                dimension: 0,
                stride: 1,
            }],
        }],
        const_strides: Vec::new(),
        metadata: TensorNodeMetadata::default(),
        span,
    };
    let layout = VarLayout::from_parts(
        (0..3)
            .map(|i| (format!("x{i}"), rumoca_ir_solve::scalar_slot_y(i)))
            .collect(),
        3,
        0,
    );
    let mut solve = SolveProblem::with_derivative_rhs(ComputeBlock { nodes: vec![node] }, layout)
        .expect("fixture derivative problem is valid by construction");
    solve.row_arithmetic = SolveArithmeticProfile::construct(format, SolveIntegerDomain::FULL);
    solve
}

fn compiled(format: SolveRealFormat) -> Option<CompiledMlirResidual> {
    let solve = family_problem(format);
    let artifacts = rumoca_eval_solve::artifacts::lower_solve_artifacts(&solve)
        .expect("test solve artifacts lower");
    match compile_derivative_rhs(&solve, &artifacts, None, "native_family") {
        Ok(compiled) => Some(compiled),
        Err(MlirError::ToolNotFound { tool, .. }) => {
            support::missing_cpu_tool(tool);
            None
        }
        Err(error) => panic!("compile failed: {error}"),
    }
}

fn evaluate(compiled: &CompiledMlirResidual) -> Vec<f64> {
    let mut out = vec![0.0; compiled.rows()];
    compiled
        .call(&[1.0, 2.0, 3.0], &[], 0.5, &mut out)
        .expect("evaluation succeeds");
    out
}

#[test]
fn a_native_family_evaluates_in_binary64() {
    let Some(compiled) = compiled(SolveRealFormat::Binary64) else {
        return;
    };
    let expected: Vec<f64> = [1.0, 2.0, 3.0].iter().map(|y| 1e-7 * y + 0.5).collect();
    assert_eq!(evaluate(&compiled), expected);
}

#[test]
fn a_native_family_evaluates_in_binary32() {
    let Some(compiled) = compiled(SolveRealFormat::Binary32) else {
        return;
    };
    let expected: Vec<f64> = [1.0_f32, 2.0, 3.0]
        .iter()
        .map(|y| f64::from(C32 as f32 * y + 0.5_f32))
        .collect();
    assert_eq!(evaluate(&compiled), expected);
}
