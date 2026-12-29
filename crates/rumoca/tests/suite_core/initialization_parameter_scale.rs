//! Newton scale of `fixed = false` parameter unknowns (MLS 3.7 §4.8.1, §8.6).
//!
//! The double-exponential impulse of
//! `Modelica.Electrical.Analog.Sources.LightningImpulse` determines five
//! parameters of very different magnitude (a 1e-5 s time constant, an
//! amplitude factor near 1) from its initial equations. The system also has a
//! degenerate root, `tau1 = tau2` with `eta = 0`, which satisfies every row.
//! Scaled by a floor of 1, one Newton step moved `tau2` from its 1e-5 s guess
//! onto that manifold; scaled by its start guess, or by a declared `nominal`,
//! the projection stays on the branch the guesses name, which is OMC's.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae};

const MODELS: &str = r#"
package Impulse
  model Guessed
    parameter Real T1 = 10e-6;
    parameter Real T2 = 350e-6;
    parameter Real T0 = T2*T1/(T2 - T1)*log(T2/T1);
    parameter Real eta(fixed = false, start = 1);
    parameter Real T(fixed = false, start = T0);
    parameter Real T10(fixed = false, start = 0.01*T0);
    parameter Real tau1(fixed = false, start = T2);
    parameter Real tau2(fixed = false, start = T1);
    Real e = eta;
    Real a = tau1;
    Real b = tau2;
  initial equation
    exp(-T/tau1)/tau1 = exp(-T/tau2)/tau2;
    eta = exp(-T/tau1) - exp(-T/tau2);
    0.1*eta = exp(-T10/tau1) - exp(-T10/tau2);
    0.9*eta = exp(-(T10 + 0.8*T1)/tau1) - exp(-(T10 + 0.8*T1)/tau2);
    0.5*eta = exp(-(T10 - 0.1*T1 + T2)/tau1) - exp(-(T10 - 0.1*T1 + T2)/tau2);
  end Guessed;
  model Nominal
    extends Guessed(
      T(nominal = 1e-5),
      T10(nominal = 1e-7),
      tau1(nominal = 1e-4),
      tau2(nominal = 1e-5));
  end Nominal;
end Impulse;
"#;

fn initial(model: &str, name: &str) -> f64 {
    let compiled = match Compiler::new()
        .model(model)
        .compile_str(MODELS, "Impulse.mo")
    {
        Ok(compiled) => compiled,
        Err(error) => panic!("{model} should compile: {error:?}"),
    };
    let options = SimOptions {
        t_end: 1e-4,
        ..SimOptions::default()
    };
    let result = match simulate_dae(&compiled.dae, &options) {
        Ok(result) => result,
        Err(error) => panic!("{model} should simulate: {error:?}"),
    };
    let Some(column) = result.names.iter().position(|candidate| candidate == name) else {
        panic!("{name} is recorded");
    };
    result.data[column][0]
}

fn assert_relative(actual: f64, expected: f64, what: &str) {
    assert!(
        ((actual - expected) / expected).abs() < 1e-5,
        "{what} = {actual}, expected {expected}"
    );
}

/// OMC 2026-07-21 from the same guesses: eta 0.95112484909122,
/// tau1 4.70106611735245e-4, tau2 4.063951610206661e-6.
fn assert_non_degenerate(model: &str) {
    assert_relative(initial(model, "e"), 0.951_124_849_091_22, "eta");
    assert_relative(initial(model, "a"), 4.701_066_117_352_45e-4, "tau1");
    assert_relative(initial(model, "b"), 4.063_951_610_206_661e-6, "tau2");
}

#[test]
fn a_parameter_unknown_is_scaled_by_its_start_guess() {
    assert_non_degenerate("Impulse.Guessed");
}

#[test]
fn a_declared_nominal_scales_a_parameter_unknown() {
    assert_non_degenerate("Impulse.Nominal");
}

/// A full Newton correction moves T10 by more than eleven times its start
/// and decreases the residual on the way to a vanishing amplitude. All
/// five coordinates of the nearby root are positive (MLS §§4.9.1, 8.6).
#[test]
fn coupled_parameter_steps_follow_the_root_near_the_start_guesses() {
    let source = r#"
model Pulse
  constant Real small = 1e-60;
  parameter Integer m = 5;
  parameter Real T1 = 1;
  parameter Real T2 = 5;
  parameter Real T0 = T1*(m*T2/T1)^(1/(m + 1));
  parameter Real eta(min = small, fixed = false, start = 1);
  parameter Real T(min = small, fixed = false, start = T0);
  parameter Real T10(min = small, fixed = false, start = 0.1*T0);
  parameter Real tau1(min = small, fixed = false, start = T1);
  parameter Real tau2(min = small, fixed = false, start = T2);
  Real y = (time/tau1)^m/(1 + (time/tau1)^m)*exp(-time/tau2)/eta;
  Real solution[5] = {eta, T, T10, tau1, tau2};
initial equation
  tau2/T*m = 1 + (T/tau1)^m;
  eta = (T/tau1)^m/(1 + (T/tau1)^m)*exp(-T/tau2);
  0.1*eta = (T10/tau1)^m/(1 + (T10/tau1)^m)*exp(-T10/tau2);
  0.9*eta = ((T10 + 0.8*T1)/tau1)^m/(1 + ((T10 + 0.8*T1)/tau1)^m)*exp(-(T10 + 0.8*T1)/tau2);
  0.5*eta = ((T10 - 0.1*T1 + T2)/tau1)^m/(1 + ((T10 - 0.1*T1 + T2)/tau1)^m)*exp(-(T10 - 0.1*T1 + T2)/tau2);
end Pulse;
"#;
    // OMC 2026-07-21 on the same five equations and guesses.
    assert_solution(
        "Pulse",
        source,
        &[
            ("solution[1]", 0.597_075_052_778_894_2),
            ("solution[2]", 1.990_217_085_606_1),
            ("solution[3]", 0.738_052_320_746_056_3),
            ("solution[4]", 1.238_352_433_299_297),
            ("solution[5]", 4.665_915_437_732_441),
            ("y", 0.345_518_937_566_153_3),
        ],
    );
}

fn assert_solution(model: &str, source: &str, expected: &[(&str, f64)]) {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(source, &format!("{model}.mo"))
        .expect("coupled parameters compile");
    let result = simulate_dae(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            dt: Some(0.25),
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("the admissible root is reachable: {error:?}"));
    for &(name, expected) in expected {
        let Some(column) = result.names.iter().position(|candidate| candidate == name) else {
            panic!("{name} is recorded");
        };
        let value = result.data[column].last().expect("final sample");
        assert_relative(*value, expected, name);
    }
}

/// A full step solves an affine system even when the start guesses are
/// many orders of magnitude below the solution.
#[test]
fn a_full_step_can_solve_coupled_parameters_far_from_their_guesses() {
    let source = r#"
model Linear
  parameter Real p(start=1e-18, fixed=false);
  parameter Real q(start=1e-18, fixed=false);
  Real x = p;
  Real y = q;
initial equation
  3*p + q = 7;
  p + 2*q = 9;
end Linear;
"#;
    assert_solution("Linear", source, &[("x", 1.0), ("y", 4.0)]);
}
