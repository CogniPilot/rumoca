//! A Solve problem carries the arithmetic its rows are evaluated in: the
//! profile the compile request issued for its calls, binary64 by default.

use rumoca::Compiler;
use rumoca_ir_solve::{SolveArithmeticProfile, SolveIntegerDomain, SolveRealFormat};

const DECAY: &str = "model Decay
  parameter Real k = 0.1;
  Real x(start = 1, fixed = true);
equation
  der(x) = -k * x;
end Decay;
";

fn lowered_format(call_arithmetic: Option<SolveArithmeticProfile>) -> SolveRealFormat {
    let dae = Compiler::new()
        .model("Decay")
        .compile_str(DECAY, "Decay.mo")
        .expect("compile Decay")
        .dae;
    let overrides = std::collections::HashMap::new();
    let lowered = match call_arithmetic {
        None => rumoca_phase_solve::lower_solve_model(&dae, &overrides, |_| {}),
        Some(arithmetic) => rumoca_phase_solve::lower_solve_model_with_call_arithmetic(
            &dae,
            &overrides,
            rumoca_ir_dae::InputInitializationPolicy::default(),
            rumoca_ir_solve::RefreshProfile::default(),
            arithmetic,
            |_| {},
        ),
    }
    .expect("lower Decay");
    lowered.model().problem.row_arithmetic.real_format()
}

#[test]
fn a_problem_issues_the_requested_row_arithmetic() {
    assert_eq!(lowered_format(None), SolveRealFormat::Binary64);
    let binary32 =
        SolveArithmeticProfile::construct(SolveRealFormat::Binary32, SolveIntegerDomain::FULL);
    assert_eq!(lowered_format(Some(binary32)), SolveRealFormat::Binary32);
}

/// Every row constant a lowered problem holds.
fn row_constants(problem: &rumoca_ir_solve::SolveProblem) -> Vec<f64> {
    struct Constants(Vec<f64>);
    impl rumoca_ir_solve::SolveVisitor for Constants {
        type Error = std::convert::Infallible;
        fn visit_linear_op(
            &mut self,
            _kind: rumoca_ir_solve::LinearOpSliceKind,
            _op_index: usize,
            op: &rumoca_ir_solve::LinearOp,
        ) -> Result<(), Self::Error> {
            if let rumoca_ir_solve::LinearOp::Const { value, .. } = op {
                self.0.push(*value);
            }
            Ok(())
        }
    }
    let mut constants = Constants(Vec::new());
    let Ok(()) = rumoca_ir_solve::SolveVisitor::visit_solve_problem(&mut constants, problem);
    constants.0
}

fn lower_at(
    source: &str,
    format: SolveRealFormat,
) -> Result<rumoca_ir_solve::SolveProblem, String> {
    let dae = Compiler::new()
        .model("Scaled")
        .compile_str(source, "Scaled.mo")
        .expect("compile Scaled")
        .dae;
    rumoca_phase_solve::lower_solve_model_with_call_arithmetic(
        &dae,
        &std::collections::HashMap::new(),
        rumoca_ir_dae::InputInitializationPolicy::default(),
        rumoca_ir_solve::RefreshProfile::default(),
        SolveArithmeticProfile::construct(format, SolveIntegerDomain::FULL),
        |_| {},
    )
    .map(|lowered| lowered.model().problem.clone())
    .map_err(|error| format!("{error:?}"))
}

fn scaled(factor: &str) -> String {
    format!(
        "model Scaled
  Real x(start = 1, fixed = true);
equation
  der(x) = -{factor} * x;
end Scaled;
"
    )
}

/// A binary32 problem holds each literal as binary32 rounds it, and refuses a
/// literal binary32 cannot hold, at its source.
#[test]
fn binary32_rows_hold_constants_as_binary32_values() {
    let binary32 = lower_at(&scaled("0.1"), SolveRealFormat::Binary32).expect("lower at binary32");
    let constants = row_constants(&binary32);
    assert!(constants.contains(&f64::from(0.1_f32)), "{constants:?}");
    assert!(!constants.contains(&0.1), "{constants:?}");
    let binary64 = lower_at(&scaled("0.1"), SolveRealFormat::Binary64).expect("lower at binary64");
    assert!(row_constants(&binary64).contains(&0.1));

    let error =
        lower_at(&scaled("1e39"), SolveRealFormat::Binary32).expect_err("1e39 is beyond binary32");
    assert!(
        error.contains("overflows the Binary32 row arithmetic"),
        "{error}"
    );
    lower_at(&scaled("1e39"), SolveRealFormat::Binary64).expect("1e39 fits binary64");
}

/// Row-format bounds (the finiteness clamp of an affine derivative) are the
/// format's own largest finite value, so binary32 rows lower.
#[test]
fn binary32_rows_bound_by_their_own_largest_finite_value() {
    let source = "model Scaled
  Real x(start = 1, fixed = true);
  Real y(start = 0, fixed = true);
equation
  der(x) = -x;
  2 * der(y) = x;
end Scaled;
";
    let binary32 = lower_at(source, SolveRealFormat::Binary32).expect("lower at binary32");
    assert!(!row_constants(&binary32).contains(&f64::MAX));
}

/// A Real constant rounds to binary32 even when it is a whole number: the
/// speed of light issues as 299792448, not refused.
#[test]
fn binary32_rows_round_a_whole_real_constant() {
    let binary32 =
        lower_at(&scaled("299792458.0"), SolveRealFormat::Binary32).expect("a Real rounds");
    let constants = row_constants(&binary32);
    assert!(constants.contains(&299_792_448.0), "{constants:?}");
    assert!(!constants.contains(&299_792_458.0), "{constants:?}");
}

/// An Integer literal bound to a Real (MSL writes `c = 299792458`) is a Real
/// constant where it is used, after the implicit Integer-to-Real conversion,
/// so binary32 rounds it rather than refusing it.
#[test]
fn binary32_rows_round_an_integer_literal_used_as_a_real() {
    let source = "model Scaled
  constant Real c = 299792458;
  Real x(start = 1, fixed = true);
equation
  der(x) = -x / c;
end Scaled;
";
    let binary32 = lower_at(source, SolveRealFormat::Binary32).expect("a Real use rounds");
    let constants = row_constants(&binary32);
    assert_eq!(constants, vec![299_792_448.0], "{constants:?}");
}

/// An Integer literal in Real arithmetic is a Real where it is used (the
/// implicit Integer-to-Real conversion), so binary32 rounds it.
#[test]
fn binary32_rows_round_an_integer_literal_in_real_arithmetic() {
    let binary32 =
        lower_at(&scaled("16777217"), SolveRealFormat::Binary32).expect("a Real use rounds");
    let constants = row_constants(&binary32);
    assert!(constants.contains(&16_777_216.0), "{constants:?}");
    assert!(!constants.contains(&16_777_217.0), "{constants:?}");
}

/// An Integer used as an Integer (a function's Integer input) is never rounded
/// to a different Integer: binary32 holds it exactly or refuses it.
#[test]
fn binary32_rows_refuse_an_integer_use_they_cannot_hold() {
    let source = |n: &str| {
        format!(
            "function f
  input Integer n;
  input Real x;
  output Real y;
algorithm
  y := x * n;
end f;
model Scaled
  Real x(start = 1, fixed = true);
equation
  der(x) = -1e-8 * f({n}, x);
end Scaled;
"
        )
    };
    lower_at(&source("16777216"), SolveRealFormat::Binary32).expect("2^24 is exact");
    let error = lower_at(&source("16777217"), SolveRealFormat::Binary32)
        .expect_err("2^24 + 1 is not a binary32 value");
    assert!(error.contains("Integer constant 16777217"), "{error}");
    lower_at(&source("16777217"), SolveRealFormat::Binary64).expect("binary64 holds 2^24 + 1");
}

/// Until binary32 rows declare an Integer domain within ±2^24, a binary32
/// problem whose rows compute an Integer is refused by name, at the variable:
/// `k = j + 16777217` would otherwise silently change an Integer value.
#[test]
fn binary32_rows_refuse_an_integer_row_target() {
    let source = "model Scaled
  parameter Integer j = 0;
  Integer k;
  Real x(start = 1, fixed = true);
equation
  k = j + 16777217;
  der(x) = -x;
end Scaled;
";
    let error = lower_at(source, SolveRealFormat::Binary32)
        .expect_err("binary32 rows have no declared Integer domain");
    assert!(
        error.contains("Integer arithmetic in Binary32 rows needs a declared domain"),
        "{error}"
    );
    assert!(error.contains("Integer variable k"), "{error}");
    let binary64 = lower_at(source, SolveRealFormat::Binary64).expect("binary64 holds 2^24 + 1");
    assert!(
        row_constants(&binary64).contains(&16_777_217.0),
        "{:?}",
        row_constants(&binary64)
    );
}

/// A parameter with `fixed = false` is computed by initial rows, so an Integer
/// one is a row target despite its role, and binary32 refuses it the same way.
#[test]
fn binary32_rows_refuse_an_integer_parameter_computed_at_initialization() {
    let source = "model Scaled
  parameter Integer j = 0;
  parameter Integer n(fixed = false);
  Real x(start = 1, fixed = true);
initial equation
  n = j + 16777217;
equation
  der(x) = -x;
end Scaled;
";
    let error = lower_at(source, SolveRealFormat::Binary32)
        .expect_err("binary32 rows have no declared Integer domain");
    assert!(error.contains("Integer variable n"), "{error}");
    lower_at(source, SolveRealFormat::Binary64).expect("binary64 holds 2^24 + 1");
}

#[test]
fn binary32_typed_calls_keep_integer_results_exact_in_binary64_rows() {
    let source = "function choose
  input Real x;
  output Integer n;
algorithm
  n := if x < 1.00000001 then 16777217 else 16777219;
end choose;

model MixedArithmetic
  input Real x(start = 1.0);
  output Integer result;
equation
  result = choose(x);
end MixedArithmetic;
";
    let dae = Compiler::new()
        .model("MixedArithmetic")
        .compile_str(source, "MixedArithmetic.mo")
        .expect("compile MixedArithmetic")
        .dae;
    let calls =
        SolveArithmeticProfile::construct(SolveRealFormat::Binary32, SolveIntegerDomain::FULL);
    let lowered = rumoca_phase_solve::lower_solve_model_with_call_arithmetic(
        &dae,
        &std::collections::HashMap::new(),
        rumoca_ir_dae::InputInitializationPolicy::FmiExportDefaults,
        rumoca_ir_solve::RefreshProfile::Scalar,
        rumoca_phase_solve::SolveModelArithmetic {
            rows: SolveArithmeticProfile::BINARY64,
            calls,
        },
        |_| {},
    )
    .expect("lower an exact Integer result with binary32 typed calls");
    let model = lowered.model();
    assert_eq!(
        model.problem.row_arithmetic,
        SolveArithmeticProfile::BINARY64
    );
    assert_eq!(model.pure_calls.arithmetic(), calls);
    assert!(!model.pure_calls.owners().is_empty());
}
