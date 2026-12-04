//! A function of a package calls the function its extending package
//! redeclares (MLS §7.3, §12.4.2): through an inherited function, as a tuple
//! call, and directly. Expected values are OpenModelica's.

use std::process::Command;

use tempfile::tempdir;

/// Simulate `model` from `source` for zero time and return its last CSV row
/// by column name.
fn simulated(source: &str, model: &str) -> Vec<(String, f64)> {
    let dir = tempdir().unwrap();
    let file = dir.path().join("P.mo");
    std::fs::write(&file, source).unwrap();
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

fn assert_values(source: &str, model: &str, expected: &[(&str, f64)]) {
    let values = simulated(source, model);
    for (name, value) in expected {
        let actual = values
            .iter()
            .find(|(column, _)| column.trim_matches('"') == *name)
            .unwrap_or_else(|| panic!("{model}: no column {name} in {values:?}"))
            .1;
        assert!(
            (actual - value).abs() <= 1.0e-12 * value.abs().max(1.0),
            "{model}.{name}: {actual}, OpenModelica {value}"
        );
    }
}

/// A Heun step whose right-hand side the extending package redeclares.
const HEUN: &str = "package P
  package Method
    replaceable function f
      input Real t;
      input Real x[:];
      output Real dx[size(x, 1)];
    algorithm
      dx := 0.0 * x;
    end f;
    function step
      input Real t;
      input Real x[:];
      input Real h;
      output Real y[size(x, 1)];
    protected
      Real k1[size(x, 1)];
      Real k2[size(x, 1)];
    algorithm
      k1 := f(t, x);
      k2 := f(t + h, x + h * k1);
      y := x + h / 2 * (k1 + k2);
    end step;
    function twoOut
      input Real x[:];
      output Real y[size(x, 1)];
      output Integer n;
    algorithm
      y := f(0.0, x);
      n := size(x, 1);
    end twoOut;
    function tupleCaller
      input Real x[:];
      output Real y[size(x, 1)];
    protected
      Integer n;
    algorithm
      (y, n) := twoOut(x);
    end tupleCaller;
  end Method;
  function decay
    input Real t;
    input Real x[:];
    output Real dx[size(x, 1)];
  algorithm
    dx := -x;
  end decay;
  package Decay
    extends Method(redeclare function f = decay);
  end Decay;
  model Inherited
    Real y[2] = Decay.step(0.0, {1.0, 2.0}, 0.1);
  end Inherited;
  model Tuple
    Real y[2] = Decay.tupleCaller({1.0, 2.0});
  end Tuple;
  model Direct
    Real y[2] = Decay.f(0.0, {1.0, 2.0});
  end Direct;
end P;
";

#[test]
fn an_inherited_function_calls_the_redeclared_function() {
    assert_values(HEUN, "P.Inherited", &[("y[1]", 0.905), ("y[2]", 1.81)]);
}

#[test]
fn an_inherited_function_called_as_a_tuple_calls_the_redeclared_function() {
    assert_values(HEUN, "P.Tuple", &[("y[1]", -1.0), ("y[2]", -2.0)]);
}

#[test]
fn the_redeclared_function_called_through_its_package() {
    assert_values(HEUN, "P.Direct", &[("y[1]", -1.0), ("y[2]", -2.0)]);
}
