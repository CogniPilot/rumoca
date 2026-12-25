//! Independent state selection solves each lower differential level at a trial
//! point (SPEC_0053). A level counts a constraint whose coefficients are known
//! to their last digits whatever the size of the terms beside it, and guesses a
//! value from its definition only once the levels below have settled what that
//! reads.

use std::collections::HashMap;

use rumoca::Compiler;
use rumoca_ir_solve::SolveModel;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

fn dae(source: &str, model: &str) -> std::sync::Arc<rumoca_ir_dae::Dae> {
    Compiler::new()
        .model(model)
        .compile_str(source, "trial_point_levels.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error}"))
        .dae
}

fn lowered(source: &str, model: &str) -> Result<SolveModel, String> {
    rumoca_phase_solve::lower_solve_model(&dae(source, model), &HashMap::new(), |_| {})
        .map(|lowered| lowered.model().clone())
        .map_err(|error| error.to_string())
}

/// Checks `expected`, of time, against the column of `name` at every output.
fn assert_simulates(source: &str, model: &str, name: &str, expected: impl Fn(f64) -> f64) {
    let options = SimOptions {
        t_end: 1.0,
        ..SimOptions::default()
    };
    let result = simulate_dae_with_diagnostics(&dae(source, model), &options)
        .unwrap_or_else(|error| panic!("{model} simulates: {error}"));
    let column = result.names.iter().position(|n| n == name).unwrap();
    for (row, &time) in result.times.iter().enumerate() {
        let (actual, expected) = (result.data[column][row], expected(time));
        assert!(
            (actual - expected).abs() <= 1e-4 * expected.abs().max(1.0),
            "{name}({time}) = {actual}, expected {expected}"
        );
    }
}

/// `y = 2 x` beside a force of `1e17 x`, whose rate puts it on the same level.
/// The rank threshold follows the force and is above `2`.
const STIFF: &str = r#"
model Stiff
  Real x(stateSelect = StateSelect.prefer);
  Real v(stateSelect = StateSelect.prefer);
  Real y(start = 1, fixed = true);
  Real w(start = 0, fixed = true);
  Real f, g;
equation
  y = 2*x;
  w = 2*v;
  der(y) = w;
  der(w) = -y;
  f = 1e17*x;
  g = der(f);
end Stiff;
"#;

#[test]
fn a_constraint_counts_beside_one_with_far_larger_terms() {
    assert_eq!(lowered(STIFF, "Stiff").unwrap().state_scalar_count(), 2);
    assert_simulates(STIFF, "Stiff", "x", |time| 0.5 * time.cos());
}

/// The flux of a coil, `V_m = N i`: the coefficient is a parameter.
#[test]
fn a_constraint_with_a_parameter_coefficient_counts() {
    let source = STIFF
        .replace("Real f, g;", "Real f, g;\n  parameter Real p = 4;")
        .replace("y = 2*x", "y = p*x")
        .replace("w = 2*v", "w = p*v");
    assert_eq!(lowered(&source, "Stiff").unwrap().state_scalar_count(), 2);
    assert_simulates(&source, "Stiff", "x", |time| 0.25 * time.cos());
}

/// `0.1 + 0.2 - 0.3` is zero, and rounding leaves `5.6e-17` of it: that is no
/// coefficient, however small the other terms of its row are.
#[test]
fn a_coefficient_that_is_only_rounding_is_no_constraint() {
    let source = STIFF
        .replace(
            "Real f, g;",
            "Real f, g;\n  parameter Real a = 0.1;\n  parameter Real b = 0.2;\n  parameter Real c = 0.3;",
        )
        .replace("y = 2*x", "(a + b - c)*y = 2*(a + b - c)*x");
    let refusal = lowered(&source, "Stiff").unwrap_err();
    assert!(refusal.contains("structurally singular"), "{refusal}");
}

/// The same zero, computed before the equation reads it: a parameter carries
/// the rounding of its binding.
#[test]
fn a_derived_parameter_that_is_only_rounding_is_no_constraint() {
    let source = STIFF
        .replace(
            "Real f, g;",
            "Real f, g;\n  parameter Real a = 0.1;\n  parameter Real b = 0.2;\n  parameter Real c = 0.3;\n  parameter Real d = a + b - c;\n  parameter Real e = 2*d;",
        )
        .replace("y = 2*x", "d*y = e*x");
    let refusal = lowered(&source, "Stiff").unwrap_err();
    assert!(refusal.contains("structurally singular"), "{refusal}");
}

/// `p` and `q` are the same three tenths of `z`, so the coefficient `p - q` is
/// zero. The equation of `p` balances terms so small that the level below
/// settles with `p` still far from its value.
#[test]
fn a_coefficient_an_earlier_level_makes_zero_is_no_constraint() {
    let source = STIFF
        .replace(
            "Real f, g;",
            "Real f, g, p, q, k, h, l, m;\n  Real z(start = 0.7, fixed = true, stateSelect = StateSelect.prefer);",
        )
        .replace(
            "y = 2*x;",
            "der(z) = 1;\n  1e-12*p = 1e-13*z + 2e-13*z;\n  q = 0.1*z + 0.2*z;\n  (p - q)*y = 2*(p - q)*x;\n  k = der(p);\n  l = der(k);\n  h = der(q);\n  m = der(h);",
        );
    let refusal = lowered(&source, "Stiff").unwrap_err();
    assert!(refusal.contains("stage -1"), "{refusal}");
}

/// The permeance of an air gap that `z` widens: the coefficient reads values
/// the levels solve for, and they are known well enough to count it.
#[test]
fn a_coefficient_that_reads_solved_values_counts() {
    let source = STIFF
        .replace(
            "Real f, g;",
            "Real f, g, gap;\n  Real z(start = 0.7, fixed = true, stateSelect = StateSelect.prefer);",
        )
        .replace("y = 2*x;", "der(z) = 0.5;\n  gap = z + 1.3;\n  y = gap*x;");
    assert_simulates(&source, "Stiff", "x", |time| {
        time.cos() / (2.0 + 0.5 * time)
    });
}

/// `STIFF` with the conductance `G` of an air gap whose length moves with `x`.
fn with_gap(gap: &str) -> String {
    STIFF
        .replace(
            "Real f, g;",
            "Real f, g, G, r;\n  parameter Real ro = 3;\n  parameter Real ri = 2;",
        )
        .replace(
            "g = der(f);",
            &format!("g = der(f);\n  G = {gap};\n  r = der(G);"),
        )
}

/// A gap between two cylinders: pi, a logarithm and a quotient make up the
/// coefficient of `x`.
#[test]
fn a_constraint_through_elementary_functions_counts() {
    let source = with_gap("4*asin(1.0)*x/log(ro/ri)");
    assert_eq!(lowered(&source, "Stiff").unwrap().state_scalar_count(), 2);
    let rate = 2.0 * std::f64::consts::PI / 1.5_f64.ln();
    assert_simulates(&source, "Stiff", "r", |time| -0.5 * time.sin() * rate);
}

/// A gap along the axis: the coefficient of `x` changes with it.
#[test]
fn a_nonlinear_constraint_with_a_division_counts() {
    let source = with_gap("ro/(x + 1)");
    assert_eq!(lowered(&source, "Stiff").unwrap().state_scalar_count(), 2);
}

/// `k = 1/x` has no value at the start `x = 0`. The deepest level reads `x`
/// alone and settles it from `y = 2 x`; only the next one reads `k`.
const LATER_GUESS: &str = r#"
model LaterGuess
  Real x(stateSelect = StateSelect.prefer);
  Real v(stateSelect = StateSelect.prefer);
  Real y(start = 1, fixed = true);
  Real w(start = 0, fixed = true);
  Real k, q, g;
equation
  y = 2*x;
  der(x) = v;
  der(y) = w;
  der(w) = -y;
  k = 1/x;
  q = k*w;
  g = der(q);
end LaterGuess;
"#;

#[test]
fn a_definition_is_guessed_once_the_levels_it_reads_have_settled() {
    let withheld =
        rumoca_phase_solve::withheld_state_preferences(&dae(LATER_GUESS, "LaterGuess")).unwrap();
    assert!(withheld.is_empty(), "{withheld:?}");
    assert_simulates(LATER_GUESS, "LaterGuess", "q", |time| -2.0 * time.tan());
}

/// Two shafts joined with an offset: either angle is as good a state as the
/// other. The preferred `v` has the basis selected at the trial point.
fn joined(first: &str, second: &str) -> String {
    format!(
        "model Joined
  Real {first};
  Real {second};
  Real w;
  Real u;
  Real v(stateSelect = StateSelect.prefer);
equation
  a = b + 1;
  w = der(a) + der(b);
  der(w) = -a;
  der(u) = -u;
  v = 2 * u;
end Joined;"
    )
}

#[test]
fn of_two_equal_choices_the_value_declared_first_is_the_state() {
    for (first, second) in [("a", "b"), ("b", "a")] {
        let names =
            rumoca_phase_solve::integrated_state_names(&dae(&joined(first, second), "Joined"))
                .unwrap();
        let states = [first, "w", "v"];
        assert_eq!(names.len(), states.len(), "{names:?}");
        assert!(
            states.iter().all(|state| names.iter().any(|n| n == state)),
            "{first} before {second}: {names:?}"
        );
    }
}
