//! A module compiled from a binary32 problem evaluates its rows in binary32:
//! the host API stays binary64, inputs are rounded once at the boundary and
//! outputs widened exactly. Time stays binary64 on the host.

use rumoca_core::{SourceId, Span};
use rumoca_exec_mlir::{CompiledMlirResidual, MlirError, compile_derivative_rhs};
use rumoca_ir_solve::{
    BinaryOp, ComputeBlock, LinearOp, ScalarProgramBlock, SolveArithmeticProfile,
    SolveIntegerDomain, SolveProblem, SolveRealFormat, VarLayout,
};

use super::super::support;

/// `xdot = c * y + p + t`, with `c` the binary32 value nearest 0.1.
fn scaled_problem(format: SolveRealFormat) -> SolveProblem {
    let row = vec![
        LinearOp::Const {
            dst: 0,
            value: f64::from(0.1_f32),
        },
        LinearOp::LoadY { dst: 1, index: 0 },
        LinearOp::Binary {
            dst: 2,
            op: BinaryOp::Mul,
            lhs: 0,
            rhs: 1,
        },
        LinearOp::LoadP { dst: 3, index: 0 },
        LinearOp::Binary {
            dst: 4,
            op: BinaryOp::Add,
            lhs: 2,
            rhs: 3,
        },
        LinearOp::LoadTime { dst: 5 },
        LinearOp::Binary {
            dst: 6,
            op: BinaryOp::Add,
            lhs: 4,
            rhs: 5,
        },
        LinearOp::StoreOutput { src: 6 },
    ];
    let label = "compile_binary32.mo";
    let block = ScalarProgramBlock::with_source_span(
        vec![row],
        Span::from_offsets(SourceId::from_source_name(label), 0, label.len())
            .require_provenance("MLIR binary32 fixture")
            .expect("fixture span is source-backed"),
    )
    .expect("fixture program is computable");
    let layout = VarLayout::from_parts(
        vec![("x0".to_string(), rumoca_ir_solve::scalar_slot_y(0))]
            .into_iter()
            .collect(),
        1,
        1,
    );
    let mut solve =
        SolveProblem::with_derivative_rhs(ComputeBlock::from_scalar_program_block(block), layout)
            .expect("fixture derivative problem is valid by construction");
    solve.row_arithmetic = SolveArithmeticProfile::construct(format, SolveIntegerDomain::FULL);
    solve
}

fn compiled(format: SolveRealFormat) -> Option<CompiledMlirResidual> {
    let solve = scaled_problem(format);
    let artifacts = rumoca_eval_solve::artifacts::lower_solve_artifacts(&solve)
        .expect("test solve artifacts lower");
    match compile_derivative_rhs(&solve, &artifacts, None, "scaled") {
        Ok(compiled) => Some(compiled),
        Err(MlirError::ToolNotFound { tool, .. }) => {
            support::missing_cpu_tool(tool);
            None
        }
        Err(error) => panic!("compile failed: {error}"),
    }
}

/// The module reports the format it was compiled in, and its arithmetic is
/// that format's: 0.1 * 3 + 0.25 + 0 in binary32 is the binary32 result,
/// widened exactly, and differs from the binary64 one.
#[test]
fn a_binary32_module_evaluates_its_rows_in_binary32() {
    let (Some(binary32), Some(binary64)) = (
        compiled(SolveRealFormat::Binary32),
        compiled(SolveRealFormat::Binary64),
    ) else {
        return;
    };
    assert_eq!(binary32.real_format(), SolveRealFormat::Binary32);
    assert_eq!(binary64.real_format(), SolveRealFormat::Binary64);

    let mut out = [0.0];
    binary32
        .call(&[3.0], &[0.25], 0.0, &mut out)
        .expect("binary32 call");
    let expected = f64::from(0.1_f32 * 3.0_f32 + 0.25_f32);
    assert_eq!(
        out[0].to_bits(),
        expected.to_bits(),
        "{} vs {expected}",
        out[0]
    );

    binary64
        .call(&[3.0], &[0.25], 0.0, &mut out)
        .expect("binary64 call");
    assert_eq!(out[0], f64::from(0.1_f32) * 3.0 + 0.25);
    assert_ne!(out[0].to_bits(), expected.to_bits());
}

/// Time stays binary64 on the host and is converted once per evaluation.
#[test]
fn a_binary32_module_reads_time_converted_from_the_host() {
    let Some(binary32) = compiled(SolveRealFormat::Binary32) else {
        return;
    };
    let mut out = [0.0];
    let t = 1000.1_f64;
    binary32
        .call(&[0.0], &[0.0], t, &mut out)
        .expect("binary32 call");
    #[allow(clippy::cast_possible_truncation)]
    let expected = f64::from(0.0_f32 + t as f32);
    assert_eq!(
        out[0].to_bits(),
        expected.to_bits(),
        "{} vs {expected}",
        out[0]
    );
}

/// A host value binary32 cannot hold is refused by name at the boundary, never
/// stored as an infinity.
#[test]
fn a_binary32_module_refuses_a_host_value_it_cannot_hold() {
    let Some(binary32) = compiled(SolveRealFormat::Binary32) else {
        return;
    };
    let mut out = [0.0];
    let error = binary32
        .call(&[1e39], &[0.0], 0.0, &mut out)
        .expect_err("1e39 overflows binary32");
    assert!(
        error
            .to_string()
            .contains("overflows the Binary32 row arithmetic"),
        "{error}"
    );
}

/// The scaled problem with its parameter declared as `parameter Integer n`,
/// the way lowering declares an Integer slot.
fn integer_parameter_problem() -> SolveProblem {
    let mut solve = scaled_problem(SolveRealFormat::Binary32);
    let mut bindings: Vec<(String, rumoca_ir_solve::ScalarSlot)> = solve
        .layout
        .bindings()
        .iter()
        .map(|(name, slot)| (name.to_string(), *slot))
        .collect();
    bindings.push(("n".to_string(), rumoca_ir_solve::scalar_slot_p(0)));
    solve.layout = VarLayout::from_parts(bindings.into_iter().collect(), 1, 1);
    solve.solve_layout.variable_storage_runs = vec![
        rumoca_ir_solve::SolveVariableStorageRun {
            base: rumoca_ir_solve::scalar_slot_y(0),
            scalar_count: 1,
            role: rumoca_ir_solve::SolveVariableStorageRole::State,
            value_kind: rumoca_ir_solve::SolveVariableValueKind::Real,
        },
        rumoca_ir_solve::SolveVariableStorageRun {
            base: rumoca_ir_solve::scalar_slot_p(0),
            scalar_count: 1,
            role: rumoca_ir_solve::SolveVariableStorageRole::Parameter,
            value_kind: rumoca_ir_solve::SolveVariableValueKind::Integer,
        },
    ];
    solve
}

/// Every Integer value a binary32 module receives (a binding, a start value or
/// one computed at initialization, all of which reach it through the host's
/// parameter buffer) is exact in binary32 or refused by name, never rounded to
/// a different Integer.
#[test]
fn a_binary32_module_refuses_an_integer_it_cannot_hold_exactly() {
    let solve = integer_parameter_problem();
    let artifacts = rumoca_eval_solve::artifacts::lower_solve_artifacts(&solve)
        .expect("test solve artifacts lower");
    let compiled = match compile_derivative_rhs(&solve, &artifacts, None, "integer_parameter") {
        Ok(compiled) => compiled,
        Err(MlirError::ToolNotFound { tool, .. }) => {
            support::missing_cpu_tool(tool);
            return;
        }
        Err(error) => panic!("compile failed: {error}"),
    };
    let mut out = [0.0];
    compiled
        .call(&[0.0], &[16_777_216.0], 0.0, &mut out)
        .expect("2^24 is exact in binary32");
    assert_eq!(out[0], 16_777_216.0);
    let error = compiled
        .call(&[0.0], &[16_777_217.0], 0.0, &mut out)
        .expect_err("2^24 + 1 is not a binary32 value");
    assert!(
        error.to_string().contains("Integer variable n = 16777217"),
        "{error}"
    );
    // A Real slot holding the same value rounds, as Real arithmetic does.
    compiled
        .call(&[16_777_217.0], &[0.0], 0.0, &mut out)
        .expect("a Real state rounds");
}
