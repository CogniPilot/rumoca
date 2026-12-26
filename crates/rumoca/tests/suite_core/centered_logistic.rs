//! A smooth saturated force must have a finite tangent in both directions.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, SimSolverMode, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"
function exponential
  input Real u;
  output Real y;
algorithm
  y := exp(u);
  annotation(Inline=true);
end exponential;

function shifted
  input Real u;
  output Real y;
algorithm
  y := exp(u + 1);
  annotation(Inline=true);
end shifted;

model Saturation
  Real x(start = 1000, fixed = true);
  Real v(start = -1000, fixed = true);
  Real direct = 2 / (exp(x) + 1) - 1;
  Real wrapped = 2.0 / (1.0 + exponential(v)) - 1.0;
equation
  der(x) = direct;
  der(v) = wrapped;
end Saturation;

model DifferentShape
  parameter Real weight = 3;
  Real a = 2 / (1 + shifted(time)) - 1;
  Real b = weight / (1 + exp(time)) - 1;
  Real c = 2 / (2 + exp(time)) - 1;
  Real d = 2 / (1 + exp(time)) - 2;
  Real e = 2 / (1 + exp(time)) - 1;
end DifferentShape;
"#;

fn check(model: &str, probes: &[(&str, f64)]) {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(SOURCE, "Saturation.mo")
        .unwrap();
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            solver_mode: SimSolverMode::Bdf,
            t_end: 1.0,
            dt: Some(0.25),
            ..SimOptions::default()
        },
    )
    .unwrap();
    for &(name, expected) in probes {
        let index = result.names.iter().position(|n| n == name).unwrap();
        let actual = *result.data[index].last().unwrap();
        assert!(
            (actual - expected).abs() < 1e-9,
            "{name}: {actual} != {expected}"
        );
    }
}

#[test]
fn both_tails_have_finite_force_and_sensitivity() {
    check(
        "Saturation",
        &[
            ("x", 999.0),
            ("v", -999.0),
            ("direct", -1.0),
            ("wrapped", 1.0),
        ],
    );
}

#[test]
fn a_different_exponential_argument_or_coefficient_is_preserved() {
    let e = std::f64::consts::E;
    check(
        "DifferentShape",
        &[
            ("a", 2.0 / (1.0 + e * e) - 1.0),
            ("b", 3.0 / (1.0 + e) - 1.0),
            ("c", 2.0 / (2.0 + e) - 1.0),
            ("d", 2.0 / (1.0 + e) - 2.0),
            ("e", 2.0 / (1.0 + e) - 1.0),
        ],
    );
}
