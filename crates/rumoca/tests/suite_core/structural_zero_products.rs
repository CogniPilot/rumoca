//! A product with a zero factor in a constraint that index reduction must
//! differentiate. `i * 0 = b - s` constrains `s` exactly as `0 = b - s` does:
//! the zero term needs no value for `i`, which the remaining equations
//! determine. The holonomic proof reads that zero through one predicate in its
//! differentiability walk, its value preflight and its reconstruction, so the
//! constraint is admitted and differentiated. (The MSL Spice3 MOS model has
//! this shape: `irs * p.m_sourceResistance = S.v - Sinternal`, where the
//! default modelcard gives a source resistance of 0.)
//!
//! A factor that is zero only for the current parameter values (a tunable
//! parameter, a non-final parameter record's default, or `a - a`) is not read
//! as zero: the equation keeps `i`, and the model is left to fail numerically
//! when the value really is zero. A `final` record's default is fixed at
//! translation, so its zero is read as one; the MSL MOS model reaches its zero
//! that way (`final parameter Mos1ModelLineParams p`, from a modelcard
//! annotated `Evaluate=true`).

use rumoca::Compiler;

/// A not-given resistance (`RS = -1e40`) reads as 0, as Spice3's
/// `mos1RenameParameters` does with a default modelcard.
const CARD: &str = "function rename
    input Real rs;
    output Real r;
  algorithm
    r := if rs > -1e40 then rs else 0;
  end rename;
  record Card
    Real RS = -1e40;
  end Card;";
use rumoca_sim::{SimOptions, SimResult, simulate_dae_with_diagnostics};

/// `g` is driven, `b` is pinned, `s` is constrained by the zero-product
/// equation `CONSTRAINT`, and two capacitances couple `s` to `g` and `b`.
fn source(model: &str, parameters: &str, constraint: &str) -> String {
    format!(
        "model {model}
  {parameters}
  Real g;
  Real b;
  Real s;
  Real i;
  Real i1;
  Real i2;
equation
  g = 2 + sin(time);
  b = 0;
  {constraint};
  i1 = 3 * (der(g) - der(s));
  i2 = 5 * (der(b) - der(s));
  0 = -i - i1 - i2;
end {model};
"
    )
}

fn simulate(model: &str, parameters: &str, constraint: &str) -> Result<SimResult, String> {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(
            &source(model, parameters, constraint),
            &format!("{model}.mo"),
        )
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .map_err(|error| format!("{error:?}"))
}

fn final_value(result: &SimResult, name: &str) -> f64 {
    let column = result
        .names
        .iter()
        .position(|candidate| candidate == name)
        .unwrap_or_else(|| panic!("{name} is recorded"));
    *result.data[column].last().expect("a sample is recorded")
}

/// At t = 1, `s` follows `b = 0`, and the node current is `-3 cos(1)`.
fn assert_reduced(result: &SimResult) {
    for (name, expected) in [
        ("s", 0.0),
        ("i", -3.0 * 1.0_f64.cos()),
        ("i1", 3.0 * 1.0_f64.cos()),
        ("i2", 0.0),
    ] {
        let value = final_value(result, name);
        assert!(
            (value - expected).abs() < 1e-6,
            "{name} = {value}, expected {expected}"
        );
    }
}

#[test]
fn a_constraint_with_a_literal_zero_product_is_differentiated() {
    let result = simulate("ZeroProduct", "", "i * 0 = b - s")
        .unwrap_or_else(|error| panic!("i * 0 = b - s reduces and simulates: {error}"));
    assert_reduced(&result);
}

#[test]
fn a_zero_factor_on_the_left_is_read_the_same_way() {
    let result = simulate("LeadingZero", "", "0 * i = b - s")
        .unwrap_or_else(|error| panic!("0 * i = b - s reduces and simulates: {error}"));
    assert_reduced(&result);
}

#[test]
fn a_tunable_zero_coefficient_keeps_the_generic_structure() {
    for (model, parameters, constraint) in [
        ("TunableZero", "parameter Real R = 0;", "i * R = b - s"),
        (
            "CancellingFactor",
            "parameter Real a = 1.5;",
            "i * (a - a) = b - s",
        ),
    ] {
        let error = simulate(model, parameters, constraint)
            .err()
            .unwrap_or_else(|| panic!("{model}: a zero coefficient left in place is singular"));
        assert!(
            !error.contains("structurally singular"),
            "{model} keeps a regular generic structure: {error}"
        );
    }
}

#[test]
fn a_non_final_record_default_zero_keeps_the_generic_structure() {
    let error = simulate(
        "RecordDefault",
        &format!("{CARD}\n  parameter Card card;"),
        "i * rename(card.RS) = b - s",
    )
    .err()
    .unwrap_or_else(|| panic!("RecordDefault: a zero coefficient left in place is singular"));
    assert!(
        !error.contains("structurally singular"),
        "RecordDefault keeps a regular generic structure: {error}"
    );
}

#[test]
fn a_final_record_default_zero_is_differentiated() {
    let result = simulate(
        "FinalRecordDefault",
        &format!("{CARD}\n  final parameter Card card;"),
        "i * rename(card.RS) = b - s",
    )
    .unwrap_or_else(|error| panic!("a final record's zero default reduces and simulates: {error}"));
    assert_reduced(&result);
}
