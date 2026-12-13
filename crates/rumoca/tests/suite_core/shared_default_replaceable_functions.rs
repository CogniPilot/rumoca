//! Two replaceable functions of one class that share a default implementation
//! are two elements (MLS 3.7 §7.3, §12.4): a call through either names its own
//! declaration, so sharing the default does not make the call ambiguous, and
//! redeclaring one leaves the other on the default (rumoca #980).

use std::process::Command;

use tempfile::tempdir;

const SOURCE: &str = r#"
package Shared
  partial function VectorField
    input Real r[3];
    input Real t;
    output Real v[3];
  end VectorField;
  function NoField
    extends VectorField;
  algorithm
    assert(false, "this world provides no such field");
    v := zeros(3);
  end NoField;
  function Uniform
    extends VectorField;
  algorithm
    v := {1, 2, 0};
  end Uniform;
  function Half
    extends VectorField;
  algorithm
    v := 0.5 * r;
  end Half;
  model World
    replaceable function water = NoField constrainedby VectorField;
    replaceable function air = NoField constrainedby VectorField;
  end World;
  model Reader
    outer World world;
    Real a[3] = world.air({0, 0, 0}, time);
    Real w[3] = if false then world.water({0, 0, 0}, time) else zeros(3);
  end Reader;
  model Test "the issue's model: air is redeclared, water keeps the shared default"
    inner World world(redeclare function air = Uniform);
    Reader reader;
  end Test;
  model HalfWorld
    replaceable function water = Half constrainedby VectorField;
    replaceable function air = Half constrainedby VectorField;
  end HalfWorld;
  model OneRedeclared "both called; only water is redeclared"
    HalfWorld world(redeclare function water = Uniform);
    Real a[3] = world.air({2, 4, 6}, time);
    Real w[3] = world.water({2, 4, 6}, time);
  end OneRedeclared;
end Shared;
"#;

/// Simulate `model` for zero time and return its last CSV row by column name.
fn simulated(model: &str) -> Vec<(String, f64)> {
    let dir = tempdir().unwrap();
    let file = dir.path().join("Shared.mo");
    std::fs::write(&file, SOURCE).unwrap();
    let csv = dir.path().join("result.csv");
    let output = Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .env_remove("MODELICAPATH")
        .arg("sim")
        .arg(&file)
        .args(["--model", model, "--t-end", "0", "--output"])
        .arg(&csv)
        .arg("--cache-dir")
        .arg(dir.path().join("cache"))
        .output()
        .unwrap_or_else(|err| panic!("run rumoca sim: {err}"));
    assert!(output.status.success(), "{model}: {output:?}");
    let table = std::fs::read_to_string(&csv).unwrap();
    let mut rows = table.lines();
    let header = rows
        .next()
        .expect("a header")
        .split(',')
        .map(str::to_string);
    let last = rows
        .next_back()
        .expect("a sample")
        .split(',')
        .map(|value| value.parse().unwrap());
    header
        .zip(last)
        .filter(|(name, _)| name != "time")
        .collect()
}

fn assert_values(model: &str, expected: &[(&str, f64)]) {
    let values = simulated(model);
    for (name, value) in expected {
        let actual = values
            .iter()
            .find(|(column, _)| column.trim_matches('"') == *name)
            .unwrap_or_else(|| panic!("{model}: no column {name} in {values:?}"))
            .1;
        assert!(
            (actual - value).abs() <= 1.0e-12 * value.abs().max(1.0),
            "{model}.{name}: {actual}, expected {value}"
        );
    }
}

#[test]
fn a_call_through_one_of_two_functions_sharing_a_default_names_its_own() {
    // OpenModelica: reader.a = {1, 2, 0}; water is never evaluated.
    assert_values(
        "Shared.Test",
        &[
            ("reader.a[1]", 1.0),
            ("reader.a[2]", 2.0),
            ("reader.a[3]", 0.0),
            ("reader.w[1]", 0.0),
        ],
    );
}

#[test]
fn redeclaring_one_of_two_functions_sharing_a_default_leaves_the_other_on_it() {
    assert_values(
        "Shared.OneRedeclared",
        &[
            ("a[1]", 1.0),
            ("a[2]", 2.0),
            ("a[3]", 3.0),
            ("w[1]", 1.0),
            ("w[2]", 2.0),
            ("w[3]", 0.0),
        ],
    );
}
