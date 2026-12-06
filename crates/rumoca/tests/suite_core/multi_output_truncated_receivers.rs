//! MLS §12.4.3: the receiving list of a multi-result call may be truncated to
//! discard trailing results, so `(x, y) = f(u)` with a three-result `f` keeps
//! the first two results in order. A list longer than the results is still
//! refused.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, SimResult, simulate_dae_with_diagnostics};

const FUNCTION: &str = r#"
function threeResults
  input Real u;
  output Real a;
  output Real b;
  output Real c;
algorithm
  a := u;
  b := 2*u;
  c := 3*u;
end threeResults;
"#;

fn compile(model: &str, body: &str) -> Result<rumoca::CompilationResult, String> {
    Compiler::new()
        .model(model)
        .compile_str(&format!("{FUNCTION}\n{body}"), &format!("{model}.mo"))
        .map_err(|error| format!("{error:?}"))
}

fn simulate(model: &str, body: &str) -> SimResult {
    let compiled = compile(model, body).unwrap_or_else(|error| panic!("{model} compiles: {error}"));
    simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("{model} simulates: {error:?}"))
}

/// The value of `name` at the last sample.
fn final_value(result: &SimResult, name: &str) -> f64 {
    let column = result
        .names
        .iter()
        .position(|candidate| candidate == name)
        .unwrap_or_else(|| panic!("{name} is recorded"));
    *result.data[column].last().expect("a sample is recorded")
}

#[test]
fn a_truncated_receiving_list_keeps_the_leading_results() {
    let result = simulate(
        "TruncatedReceivers",
        r#"
model TruncatedReceivers
  Real x;
  Real y;
  Real p;
  Real q;
equation
  (x, y) = threeResults(time);
algorithm
  (p, q) := threeResults(time + 1);
end TruncatedReceivers;
"#,
    );
    for (name, expected) in [("x", 1.0), ("y", 2.0), ("p", 2.0), ("q", 4.0)] {
        let value = final_value(&result, name);
        assert!(
            (value - expected).abs() < 1e-9,
            "{name} = {value}, expected {expected}"
        );
    }
}

#[test]
fn a_receiving_list_longer_than_the_results_is_refused() {
    let error = compile(
        "TooManyReceivers",
        r#"
model TooManyReceivers
  Real w;
  Real x;
  Real y;
  Real z;
equation
  (w, x, y, z) = threeResults(time);
end TooManyReceivers;
"#,
    )
    .map(|_| ())
    .expect_err("four receivers for three results");
    assert!(
        error.contains("returns 3 values but the receiving tuple has 4 slots"),
        "{error}"
    );
}
