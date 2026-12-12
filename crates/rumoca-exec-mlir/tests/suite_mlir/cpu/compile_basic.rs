use rumoca_core::{SourceId, Span};
use rumoca_exec_mlir::{
    CompiledMlirResidual, MlirError, compile_derivative_rhs as exec_compile_derivative_rhs,
};
use rumoca_ir_solve::{
    BinaryOp, CompareOp, ComputeBlock, FunctionConditionalProgram, LinearOp, ScalarProgramBlock,
    SolveProblem, TensorInputKind, UnaryOp, VarLayout,
};

use super::super::support;

fn compile_derivative_rhs(
    solve: &SolveProblem,
    name: &str,
) -> Result<CompiledMlirResidual, MlirError> {
    let artifacts = rumoca_eval_solve::artifacts::lower_solve_artifacts(solve)
        .expect("test solve artifacts lower");
    exec_compile_derivative_rhs(solve, &artifacts, None, name)
}

/// The storage each fixture program addresses.
///
/// Forward-mode AD seeds the parameters after the states, so the derivative
/// Jacobian column space is `y_scalars + p_scalars` wide. Understating either
/// extent aliases parameter columns onto state columns, so every fixture
/// declares exactly the storage its own `LoadY`/`LoadP` ops read.
/// A derivative-only problem's solver coordinates are its states, so each
/// state owns one named `Y` slot even when the program never loads it.
fn fixture_layout(states: usize, p_scalars: usize) -> VarLayout {
    let bindings = (0..states)
        .map(|index| (format!("x{index}"), rumoca_ir_solve::scalar_slot_y(index)))
        .collect();
    VarLayout::from_parts(bindings, states, p_scalars)
}

fn derivative_problem(derivative_rhs: ComputeBlock, layout: VarLayout) -> SolveProblem {
    SolveProblem::with_derivative_rhs(derivative_rhs, layout)
        .expect("fixture derivative problem is valid by construction")
}

fn scalar_program_block(rows: Vec<Vec<LinearOp>>, label: &str) -> ScalarProgramBlock {
    ScalarProgramBlock::with_source_span(
        rows,
        Span::from_offsets(SourceId::from_source_name(label), 0, label.len())
            .require_provenance("MLIR compile fixture")
            .expect("fixture span is source-backed"),
    )
    .expect("fixture program is computable")
}

/// Build a SolveProblem whose derivative_rhs computes:
///   xdot = -y[0] + p[0]   (single state, single parameter)
fn simple_decay_solve() -> SolveProblem {
    let row: Vec<LinearOp> = vec![
        LinearOp::LoadY { dst: 0, index: 0 },
        LinearOp::Unary {
            dst: 1,
            op: UnaryOp::Neg,
            arg: 0,
        },
        LinearOp::LoadP { dst: 2, index: 0 },
        LinearOp::Binary {
            dst: 3,
            op: BinaryOp::Add,
            lhs: 1,
            rhs: 2,
        },
        LinearOp::StoreOutput { src: 3 },
    ];
    derivative_problem(
        ComputeBlock::from_scalar_program_block(scalar_program_block(
            vec![row],
            "compile_basic_decay.mo",
        )),
        fixture_layout(1, 1),
    )
}

#[test]
fn mlir_derivative_rhs_matches_expected() {
    let solve = simple_decay_solve();
    let result = compile_derivative_rhs(&solve, "decay");

    let compiled = match result {
        Ok(c) => c,
        Err(MlirError::ToolNotFound { tool, .. }) => {
            support::missing_cpu_tool(tool);
            return;
        }
        Err(e) => panic!("compile failed: {e}"),
    };

    assert_eq!(compiled.rows(), 1);

    // xdot = -y[0] + p[0] = -1.0 + 2.0 = 1.0
    let y = [1.0f64];
    let p = [2.0f64];
    let mut out = [0.0f64];
    compiled.call(&y, &p, 0.0, &mut out).expect("call failed");
    assert!((out[0] - 1.0).abs() < 1e-12, "expected 1.0 got {}", out[0]);
}

#[test]
fn mlir_derivative_rhs_time_dependency() {
    // xdot = t  (LoadTime)
    let row: Vec<LinearOp> = vec![
        LinearOp::LoadTime { dst: 0 },
        LinearOp::StoreOutput { src: 0 },
    ];
    // xdot = t reads neither state nor parameter storage, but its one state
    // still owns a Y slot.
    let solve = derivative_problem(
        ComputeBlock::from_scalar_program_block(scalar_program_block(
            vec![row],
            "compile_basic_time.mo",
        )),
        fixture_layout(1, 0),
    );

    let result = compile_derivative_rhs(&solve, "time_dep");
    let compiled = match result {
        Ok(c) => c,
        Err(MlirError::ToolNotFound { tool, .. }) => {
            support::missing_cpu_tool(tool);
            return;
        }
        Err(e) => panic!("compile failed: {e}"),
    };

    let y = [0.0f64];
    let p: [f64; 0] = [];
    let mut out = [0.0f64];
    let t = 3.125;
    compiled.call(&y, &p, t, &mut out).expect("call failed");
    assert!((out[0] - t).abs() < 1e-12, "expected {t} got {}", out[0]);
}

#[test]
fn mlir_derivative_rhs_trig() {
    // xdot = sin(y[0])  (Unary::Sin)
    let row: Vec<LinearOp> = vec![
        LinearOp::LoadY { dst: 0, index: 0 },
        LinearOp::Unary {
            dst: 1,
            op: UnaryOp::Sin,
            arg: 0,
        },
        LinearOp::StoreOutput { src: 1 },
    ];
    let solve = derivative_problem(
        ComputeBlock::from_scalar_program_block(scalar_program_block(
            vec![row],
            "compile_basic_trig.mo",
        )),
        fixture_layout(1, 0),
    );

    let result = compile_derivative_rhs(&solve, "trig");
    let compiled = match result {
        Ok(c) => c,
        Err(MlirError::ToolNotFound { tool, .. }) => {
            support::missing_cpu_tool(tool);
            return;
        }
        Err(e) => panic!("compile failed: {e}"),
    };

    let y = [std::f64::consts::FRAC_PI_2]; // sin(pi/2) = 1.0
    let p: [f64; 0] = [];
    let mut out = [0.0f64];
    compiled.call(&y, &p, 0.0, &mut out).expect("call failed");
    assert!((out[0] - 1.0).abs() < 1e-10, "expected 1.0 got {}", out[0]);
}

/// `xdot = (Aᵀ y) ⊙ y`, written with the tensor register ops Solve IR issues
/// for array equations: loads of `y` and of the row-major matrix `A` in `p`,
/// a transpose, a matrix product and an elementwise product. The MLIR target
/// prints scalar ops only, so it receives these rows through the shared
/// scalar lowering; before that it refused them (`mlir.op.TensorLoad`).
fn tensor_rows_solve() -> SolveProblem {
    let row = vec![
        LinearOp::TensorLoad {
            dst_start: 0,
            input: TensorInputKind::Y,
            input_start: 0,
            count: 2,
            seed_start: None,
            lanes: 1,
        },
        LinearOp::TensorLoad {
            dst_start: 2,
            input: TensorInputKind::P,
            input_start: 0,
            count: 4,
            seed_start: None,
            lanes: 1,
        },
        LinearOp::TensorTranspose {
            dst_start: 6,
            src_start: 2,
            rows: 2,
            columns: 2,
            element_width: 1,
            lanes: 1,
        },
        LinearOp::MatrixMultiply {
            dst_start: 10,
            lhs_start: 6,
            rhs_start: 0,
            rows: 2,
            inner: 2,
            columns: 1,
            lanes: 1,
        },
        LinearOp::TensorBinary {
            dst_start: 12,
            op: BinaryOp::Mul,
            lhs_start: 10,
            rhs_start: 0,
            count: 2,
            lhs_stride: 1,
            rhs_stride: 1,
            lanes: 1,
        },
        LinearOp::StoreOutputRange {
            start: 12,
            count: 2,
            stride: 1,
        },
    ];
    derivative_problem(
        ComputeBlock::from_scalar_program_block(scalar_program_block(
            vec![row],
            "compile_basic_tensor_rows.mo",
        )),
        fixture_layout(2, 4),
    )
}

#[test]
fn tensor_register_rows_compile_and_match_the_cpu_evaluator() {
    let solve = tensor_rows_solve();
    let compiled = match compile_derivative_rhs(&solve, "tensor_rows") {
        Ok(c) => c,
        Err(MlirError::ToolNotFound { tool, .. }) => {
            support::missing_cpu_tool(tool);
            return;
        }
        Err(e) => panic!("compile failed: {e}"),
    };
    assert_eq!(compiled.rows(), 2);

    // Dyadic inputs keep every product and sum exact, so the comparison is
    // bit for bit whatever the backend fuses.
    let p = [1.5, -2.0, 0.25, 3.0];
    let ComputeBlock { nodes } = &solve.continuous.derivative_rhs;
    let [rumoca_ir_solve::ComputeNode::ScalarPrograms(block)] = nodes.as_slice() else {
        panic!("the fixture is one scalar program block");
    };
    for y in [[0.5, -1.25], [-3.0, 0.75], [0.0, 2.0]] {
        let mut mlir = [0.0; 2];
        compiled.call(&y, &p, 0.0, &mut mlir).expect("call failed");
        let mut cpu = [0.0; 2];
        rumoca_eval_solve::eval_scalar_program_block(block, &y, &p, 0.0, None, &mut cpu)
            .expect("CPU evaluation");
        assert_eq!(mlir.map(f64::to_bits), cpu.map(f64::to_bits), "y = {y:?}");
        // Aᵀ y with A = [[1.5, -2], [0.25, 3]], then times y.
        let expected = [
            (1.5 * y[0] + 0.25 * y[1]) * y[0],
            (-2.0 * y[0] + 3.0 * y[1]) * y[1],
        ];
        assert_eq!(mlir, expected, "y = {y:?}");
    }
}

/// One arm of `if u > 1 then (1, u) elseif u < -1 then (-1, -u) else (u, 0)`
/// over the captured `u`: the condition compares the capture with `bound`.
fn clip_arm(
    compare: CompareOp,
    bound: f64,
    first: f64,
    negate: bool,
) -> (Vec<LinearOp>, Vec<LinearOp>) {
    let condition = vec![
        LinearOp::LoadFunctionConditionalCapture { dst: 0, index: 0 },
        LinearOp::Const {
            dst: 1,
            value: bound,
        },
        LinearOp::Compare {
            dst: 2,
            op: compare,
            lhs: 0,
            rhs: 1,
        },
        LinearOp::StoreOutput { src: 2 },
    ];
    let second = if negate {
        LinearOp::Unary {
            dst: 2,
            op: UnaryOp::Neg,
            arg: 1,
        }
    } else {
        LinearOp::Move { dst: 2, src: 1 }
    };
    let result = vec![
        LinearOp::Const {
            dst: 0,
            value: first,
        },
        LinearOp::LoadFunctionConditionalCapture { dst: 1, index: 0 },
        second,
        LinearOp::StoreOutput { src: 0 },
        LinearOp::StoreOutput { src: 2 },
    ];
    (condition, result)
}

/// `(xdot₁, xdot₂)` is the two-valued conditional above with `u = 2 y₁`: the
/// row Solve lowering issues for a function that assigns its outputs in an
/// if/elseif/else on its inputs. The MLIR target prints it as nested
/// `scf.if`, each arm's condition evaluated only when the earlier ones fail.
fn function_conditional_solve() -> SolveProblem {
    let program = FunctionConditionalProgram::checked(
        1,
        [1, 1],
        [
            clip_arm(CompareOp::Gt, 1.0, 1.0, false),
            clip_arm(CompareOp::Lt, -1.0, -1.0, true),
        ],
        vec![
            LinearOp::LoadFunctionConditionalCapture { dst: 0, index: 0 },
            LinearOp::Const { dst: 1, value: 0.0 },
            // Solve lowering stores a run of results as one range.
            LinearOp::StoreOutputRange {
                start: 0,
                count: 2,
                stride: 1,
            },
        ],
    )
    .expect("a well-formed conditional");
    let row = vec![
        LinearOp::LoadY { dst: 0, index: 0 },
        LinearOp::Const { dst: 1, value: 2.0 },
        LinearOp::Binary {
            dst: 2,
            op: BinaryOp::Mul,
            lhs: 0,
            rhs: 1,
        },
        LinearOp::FunctionConditional {
            dst_start: 3,
            capture_start: 2,
            program: std::sync::Arc::new(program),
        },
        LinearOp::StoreOutput { src: 3 },
        LinearOp::StoreOutput { src: 4 },
    ];
    derivative_problem(
        ComputeBlock::from_scalar_program_block(scalar_program_block(
            vec![row],
            "compile_basic_function_conditional.mo",
        )),
        fixture_layout(2, 0),
    )
}

#[test]
fn a_function_conditional_prints_as_nested_regions_and_matches_the_cpu_evaluator() {
    let solve = function_conditional_solve();
    let compiled = match compile_derivative_rhs(&solve, "function_conditional") {
        Ok(c) => c,
        Err(MlirError::ToolNotFound { tool, .. }) => {
            support::missing_cpu_tool(tool);
            return;
        }
        Err(e) => panic!("compile failed: {e}"),
    };
    let ComputeBlock { nodes } = &solve.continuous.derivative_rhs;
    let [rumoca_ir_solve::ComputeNode::ScalarPrograms(block)] = nodes.as_slice() else {
        panic!("the fixture is one scalar program block");
    };
    // One point per arm, the fallback, and each boundary (u = ±1 takes the
    // fallback, since both comparisons are strict).
    for (y0, expected) in [
        (0.75, [1.0, 1.5]),
        (-2.0, [-1.0, 4.0]),
        (0.25, [0.5, 0.0]),
        (0.5, [1.0, 0.0]),
        (-0.5, [-1.0, 0.0]),
    ] {
        let y = [y0, 0.0];
        let mut mlir = [0.0; 2];
        compiled.call(&y, &[], 0.0, &mut mlir).expect("call failed");
        let mut cpu = [0.0; 2];
        rumoca_eval_solve::eval_scalar_program_block(block, &y, &[], 0.0, None, &mut cpu)
            .expect("CPU evaluation");
        assert_eq!(mlir.map(f64::to_bits), cpu.map(f64::to_bits), "y = {y:?}");
        assert_eq!(mlir, expected, "y = {y:?}");
    }
}
