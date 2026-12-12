use rumoca_core::{SourceId, Span};
use rumoca_ir_solve::{
    BinaryOp, ComputeBlock, LinearOp, ScalarProgramBlock, SolveProblem, UnaryOp, VarLayout,
};
use rumoca_phase_codegen::{
    render_solve_template_with_name as render_solve_template_with_artifacts, templates,
};

fn render_solve_template_with_name(
    solve: &SolveProblem,
    model_name: &str,
) -> Result<String, rumoca_phase_codegen::CodegenError> {
    let artifacts = rumoca_eval_solve::artifacts::lower_solve_artifacts(solve)
        .expect("test solve artifacts lower");
    render_solve_template_with_artifacts(solve, &artifacts, mlir_template(), model_name)
}

fn mlir_template() -> &'static str {
    templates::builtin_target("mlir")
        .and_then(|target| target.template_source("mlir.mlir.jinja"))
        .expect("built-in mlir target must provide mlir.mlir.jinja")
}

/// The storage each fixture program addresses.
///
/// Forward-mode AD seeds the parameters after the states, so the derivative
/// Jacobian column space is `y_scalars + p_scalars` wide. Every fixture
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
            .require_provenance("MLIR renderer fixture")
            .expect("fixture span is source-backed"),
    )
    .expect("fixture program is computable")
}

fn decay_solve() -> SolveProblem {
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
            "render_mlir_decay.mo",
        )),
        fixture_layout(1, 1),
    )
}

#[test]
fn mlir_template_renders_eval_derivative() {
    let solve = decay_solve();
    let mlir = render_solve_template_with_name(&solve, "decay").expect("template should render");

    assert!(
        mlir.contains("func.func @eval_derivative"),
        "missing eval_derivative function"
    );
    assert!(mlir.contains("memref<?xf64>"), "missing memref type");
    assert!(mlir.contains("arith.negf"), "missing negf for Unary::Neg");
    assert!(mlir.contains("arith.addf"), "missing addf for Binary::Add");
    assert!(
        mlir.contains("memref.load"),
        "missing memref.load for LoadY"
    );
    assert!(
        mlir.contains("memref.store"),
        "missing memref.store for StoreOutput"
    );
    assert!(mlir.contains("module @decay"), "missing module name");
}

#[test]
fn mlir_template_renders_loadtime() {
    let row: Vec<LinearOp> = vec![
        LinearOp::LoadTime { dst: 0 },
        LinearOp::StoreOutput { src: 0 },
    ];
    // xdot = t reads neither state nor parameter storage, but its one state
    // still owns a Y slot.
    let solve = derivative_problem(
        ComputeBlock::from_scalar_program_block(scalar_program_block(
            vec![row],
            "render_mlir_time.mo",
        )),
        fixture_layout(1, 0),
    );

    let mlir = render_solve_template_with_name(&solve, "time_dep").expect("template should render");

    // LoadTime uses a distinct SSA definition while preserving signed zero.
    assert!(
        mlir.contains("arith.mulf %t"),
        "LoadTime should multiply %t by one"
    );
}

#[test]
fn mlir_template_no_root_conditions_when_empty() {
    let solve = decay_solve();
    let mlir = render_solve_template_with_name(&solve, "decay").expect("template should render");

    assert!(
        !mlir.contains("eval_root_conditions"),
        "should not emit eval_root_conditions when empty"
    );
}

#[test]
fn mlir_template_emits_root_conditions_when_present() {
    let root_row: Vec<LinearOp> = vec![
        LinearOp::LoadY { dst: 0, index: 0 },
        LinearOp::StoreOutput { src: 0 },
    ];
    let mut solve = decay_solve();
    solve.events.root_conditions = scalar_program_block(vec![root_row], "render_mlir_root.mo");

    let mlir = render_solve_template_with_name(&solve, "decay").expect("template should render");

    assert!(
        mlir.contains("eval_root_conditions"),
        "should emit eval_root_conditions when non-empty"
    );
}

/// `xdot = A * x` as one `MatMul` derivative node over two states.
///
/// `diagonal` selects the checked pattern the MLIR emitter dispatches on:
/// a rectangular-diagonal `A` lowers to element-wise multiplies, anything
/// else lowers to `linalg.matmul`.
fn matmul_solve(diagonal: bool) -> SolveProblem {
    let label = "render_mlir_matmul.mo";
    let span = Span::from_offsets(SourceId::from_source_name(label), 0, label.len());
    let provenance = rumoca_ir_solve::PatternProvenance::derived(
        rumoca_ir_solve::PatternDerivation::TensorOperand,
        span,
    )
    .expect("fixture provenance is source-backed");
    let dependencies: Vec<Vec<usize>> = if diagonal {
        vec![vec![0], vec![1]]
    } else {
        vec![vec![0, 1], vec![0, 1]]
    };
    let lhs_pattern =
        rumoca_ir_solve::StructuralPattern::from_row_dependencies(2, 2, &dependencies, provenance)
            .expect("fixture lhs pattern");
    let rhs_pattern = rumoca_ir_solve::StructuralPattern::from_row_dependencies(
        2,
        1,
        &[vec![0], vec![0]],
        provenance,
    )
    .expect("fixture rhs pattern");
    let block = ComputeBlock {
        nodes: vec![rumoca_ir_solve::ComputeNode::MatMul {
            lhs_ops: vec![
                LinearOp::Const {
                    dst: 0,
                    value: -1.0,
                },
                LinearOp::Const { dst: 1, value: 0.0 },
                LinearOp::Const { dst: 2, value: 0.0 },
                LinearOp::Const {
                    dst: 3,
                    value: -2.0,
                },
            ],
            lhs_start: 0,
            rhs_ops: vec![
                LinearOp::LoadY { dst: 4, index: 0 },
                LinearOp::LoadY { dst: 5, index: 1 },
            ],
            rhs_start: 4,
            m: 2,
            k: 2,
            n: 1,
            lhs_pattern,
            rhs_pattern,
            metadata: rumoca_ir_solve::TensorNodeMetadata::default(),
            span,
        }],
    };
    derivative_problem(block, fixture_layout(2, 0))
}

#[test]
fn mlir_template_renders_dense_matmul_node() {
    let mlir =
        render_solve_template_with_name(&matmul_solve(false), "matmul_dense").expect("renders");

    assert!(
        mlir.contains("linalg.matmul"),
        "a dense MatMul node must reach the native GEMM emitter:\n{mlir}"
    );
}

#[test]
fn mlir_template_renders_diagonal_matmul_as_elementwise_multiplies() {
    let mlir =
        render_solve_template_with_name(&matmul_solve(true), "matmul_diagonal").expect("renders");

    // The emitter selects the fast path from the node's derived pattern kind;
    // losing that projection silently demoted every MatMul to the dense path.
    assert!(
        !mlir.contains("linalg.matmul"),
        "a diagonal MatMul node must not emit a GEMM:\n{mlir}"
    );
    assert!(
        mlir.contains("_diag0 = arith.mulf"),
        "a diagonal MatMul node must emit element-wise multiplies:\n{mlir}"
    );
}

fn binary32_problem(rows: Vec<Vec<LinearOp>>) -> SolveProblem {
    let mut solve = derivative_problem(
        ComputeBlock::from_scalar_program_block(scalar_program_block(
            rows,
            "render_mlir_binary32.mo",
        )),
        fixture_layout(1, 1),
    );
    solve.row_arithmetic = rumoca_ir_solve::SolveArithmeticProfile::construct(
        rumoca_ir_solve::SolveRealFormat::Binary32,
        rumoca_ir_solve::SolveIntegerDomain::FULL,
    );
    solve
}

/// A binary32 problem renders every row value in f32: constants as exact bit
/// patterns, the state, parameter and output buffers as f32, and time read in
/// f32 from the host's binary64 `%t`. Only the host time argument and the
/// binary64 linear-solve runtime declaration stay f64.
#[test]
fn a_binary32_problem_renders_its_rows_in_f32() {
    let row = vec![
        LinearOp::LoadY { dst: 0, index: 0 },
        LinearOp::Const {
            dst: 1,
            value: f64::from(0.1_f32),
        },
        LinearOp::Binary {
            dst: 2,
            op: BinaryOp::Mul,
            lhs: 0,
            rhs: 1,
        },
        LinearOp::LoadTime { dst: 3 },
        LinearOp::Binary {
            dst: 4,
            op: BinaryOp::Max,
            lhs: 2,
            rhs: 3,
        },
        LinearOp::StoreOutput { src: 4 },
    ];
    let mlir = render_solve_template_with_name(&binary32_problem(vec![row]), "binary32")
        .expect("a binary32 problem renders");
    assert!(mlir.contains("arith.constant 0x3DCCCCCD : f32"), "{mlir}");
    assert!(mlir.contains("arith.truncf %t : f64 to f32"), "{mlir}");
    assert!(mlir.contains("memref<?xf32>"), "{mlir}");
    assert!(
        mlir.contains("func.func private @rumoca_real_max(%a: f32, %b: f32) -> f32"),
        "{mlir}"
    );
    for line in mlir.lines().filter(|line| line.contains("f64")) {
        assert!(
            line.contains("%t ")
                || line.contains("%t:")
                || line.contains("truncf %t")
                || line.contains("rumoca_solve_linear_component"),
            "only host time and the linear-solve runtime stay f64: {line}"
        );
    }
}

/// A binary32 problem holding a constant binary32 cannot hold is refused by
/// Solve IR before any text is printed.
#[test]
fn a_binary32_problem_with_a_binary64_constant_is_refused() {
    let row = vec![
        LinearOp::Const { dst: 0, value: 0.1 },
        LinearOp::StoreOutput { src: 0 },
    ];
    let solve = binary32_problem(vec![row]);
    let error = solve
        .validate_shape_contract()
        .expect_err("0.1 is not a binary32 value");
    assert!(
        error.to_string().contains("is not a Binary32 value"),
        "{error}"
    );
}
