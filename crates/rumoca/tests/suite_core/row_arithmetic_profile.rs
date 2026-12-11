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
