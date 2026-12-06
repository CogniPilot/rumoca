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

/// The truncated equation form compiled to the FMI 3 C target reads the same
/// leading results: at t = 0.5, x = 0.5 and y = 1, as the simulator gives.
/// The model carries a state, as the other C rows do: the C rendered for a
/// model without one has zero-trip `k < 0` loops that `-Wextra` rejects, a
/// generator issue unrelated to the receiving list.
#[test]
fn a_truncated_receiving_list_compiles_to_c_with_the_leading_results() {
    let compiled = compile(
        "TruncatedInC",
        r#"
model TruncatedInC
  Real s(start = 1, fixed = true);
  Real x;
  Real y;
equation
  der(s) = -s;
  (x, y) = threeResults(time);
end TruncatedInC;
"#,
    )
    .unwrap_or_else(|error| panic!("TruncatedInC compiles: {error}"));
    let files = rumoca::render_target_files(&compiled, "TruncatedInC", "fmi3", None)
        .unwrap_or_else(|error| panic!("fmi3: {error:#}"));
    let work = tempfile::tempdir().expect("work directory");
    let mut units = Vec::new();
    for file in &files {
        let path = work.path().join(&file.path);
        std::fs::create_dir_all(path.parent().expect("rendered file directory")).unwrap();
        std::fs::write(&path, &file.content).unwrap();
        if file.path.ends_with(".c") {
            units.push(path);
        }
    }
    let description = &files
        .iter()
        .find(|file| file.path == "modelDescription.xml")
        .expect("metadata")
        .content;
    let attribute = |text: &str, key: &str| -> String {
        text.split(&format!("{key}=\""))
            .nth(1)
            .and_then(|rest| rest.split('"').next())
            .unwrap_or_else(|| panic!("{key} in {text}"))
            .to_string()
    };
    let reference = |name: &str| {
        let variable = description
            .split('<')
            .find(|element| element.contains(&format!("name=\"{name}\"")))
            .unwrap_or_else(|| panic!("{name} is exported"));
        attribute(variable, "valueReference")
    };
    let driver = TRUNCATED_FMI3
        .replace("@TOKEN@", &attribute(description, "instantiationToken"))
        .replace("@X@", &reference("x"))
        .replace("@Y@", &reference("y"));
    let model_c = units
        .iter()
        .find(|path| path.ends_with("model.c"))
        .expect("rendered model.c");
    let sources = model_c.parent().expect("sources directory").to_path_buf();
    let headers = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../rumoca-phase-codegen/src/templates/fmi-ls-wasm/fmi3-headers");
    let input = work.path().join("truncated.c");
    let binary = work.path().join("truncated");
    std::fs::write(&input, driver).unwrap();
    let compilation = std::process::Command::new("cc")
        .args([
            "-std=c11",
            "-ffp-contract=off",
            "-Wall",
            "-Wextra",
            "-Werror",
        ])
        .arg(format!("-I{}", sources.display()))
        .arg(format!("-I{}", headers.display()))
        .arg(&input)
        .args(&units)
        .args(["-lm", "-o"])
        .arg(&binary)
        .output()
        .expect("run cc");
    assert!(
        compilation.status.success(),
        "{}",
        String::from_utf8_lossy(&compilation.stderr)
    );
    let run = std::process::Command::new(&binary)
        .output()
        .expect("run the driver");
    assert!(run.status.success(), "{run:?}");
    // Windows writes stdout in text mode, so a line ends in CRLF there.
    assert_eq!(
        String::from_utf8_lossy(&run.stdout).replace("\r\n", "\n"),
        "x=0.5 y=1\n"
    );
}

/// Reads `x` and `y` at t = 0.5 in model exchange.
const TRUNCATED_FMI3: &str = r#"
#include <stdio.h>
#include "model.h"
#include "fmi3Functions.h"
int main(void) {
    fmi3Instance m = fmi3InstantiateModelExchange("truncated", "@TOKEN@", NULL, fmi3False, fmi3False, NULL, NULL);
    if (!m || fmi3EnterInitializationMode(m, fmi3False, 0, 0, fmi3False, 0) != fmi3OK || fmi3ExitInitializationMode(m) != fmi3OK) return 2;
    fmi3Boolean b1, b2, b3, b4, b5;
    double next;
    if (fmi3UpdateDiscreteStates(m, &b1, &b2, &b3, &b4, &b5, &next) != fmi3OK || fmi3EnterContinuousTimeMode(m) != fmi3OK) return 3;
    if (fmi3SetTime(m, 0.5) != fmi3OK) return 4;
    const fmi3ValueReference refs[2] = {@X@, @Y@};
    double values[2] = {-9.0, -9.0};
    if (fmi3GetFloat64(m, refs, 2, values, 2) != fmi3OK) return 5;
    printf("x=%g y=%g\n", values[0], values[1]);
    return 0;
}
"#;
