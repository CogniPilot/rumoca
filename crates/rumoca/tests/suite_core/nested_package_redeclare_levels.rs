//! Functions of a package that an extending package reaches, through its own
//! nested packages and through further extends levels (MLS 3.7 §7.3,
//! §12.4.2). Each row's model and expected values are OpenModelica's (the
//! values are its simulation at t = 0). A wrong value here was silent.

use std::process::Command;

use tempfile::tempdir;

const SOURCE: &str = r#"
package Q2
  partial function Shape
    input Real x[:];
    output Real y[size(x, 1)];
  end Shape;
  partial package Holder
    replaceable function h = Shape;
    function run
      input Real x[:];
      output Real y[size(x, 1)];
    algorithm
      y := h(x);
    end run;
  end Holder;
  function twice
    extends Shape;
  algorithm
    y := 2.0 * x;
  end twice;
  package Method
    replaceable function f
      input Real x[:];
      output Real dx[size(x, 1)];
    algorithm
      dx := 0.0 * x;
    end f;
    function sibling
      extends Shape;
    algorithm
      y := f(x);
    end sibling;
    package Inner
      extends Holder(redeclare function h = sibling);
    end Inner;
    package Outside "its redeclaration names a function outside the method package"
      extends Holder(redeclare function h = twice);
    end Outside;
    package Deep "a nested package of a nested package"
      package Inner2
        extends Holder(redeclare function h = sibling);
      end Inner2;
    end Deep;
    function nested
      input Real x[:];
      output Real y[size(x, 1)];
    algorithm
      y := Inner.run(x);
    end nested;
    function outside
      input Real x[:];
      output Real y[size(x, 1)];
    algorithm
      y := Outside.run(x);
    end outside;
    function deep
      input Real x[:];
      output Real y[size(x, 1)];
    algorithm
      y := Deep.Inner2.run(x);
    end deep;
  end Method;
  function decay
    input Real x[:];
    output Real dx[size(x, 1)];
  algorithm
    dx := -x;
  end decay;
  function grow
    input Real x[:];
    output Real dx[size(x, 1)];
  algorithm
    dx := 3.0 * x;
  end grow;
  package Decay
    extends Method(redeclare function f = decay);
  end Decay;
  package Second "extends the extending package and leaves f as Decay set it"
    extends Decay;
  end Second;
  package Third "extends the extending package and redeclares f again"
    extends Decay(redeclare function f = grow);
  end Third;
  model Direct "the nested package's function called from a model through the extending package"
    Real y[2] = Decay.Inner.run({1.0, 2.0});
  end Direct;
  model OutsideTarget
    Real y[2] = Decay.outside({1.0, 2.0});
  end OutsideTarget;
  model DeepNested
    Real y[2] = Decay.deep({1.0, 2.0});
  end DeepNested;
  model SecondLevel
    Real y[2] = Second.nested({1.0, 2.0});
  end SecondLevel;
  model ThirdLevel
    Real y[2] = Third.nested({1.0, 2.0});
  end ThirdLevel;
  model SecondSibling "an inherited function through two extends levels, no nested package"
    Real y[2] = Second.sibling({1.0, 2.0});
  end SecondSibling;
  model DecaySibling
    Real y[2] = Decay.sibling({1.0, 2.0});
  end DecaySibling;
  model BaseDirect
    Real y[2] = Method.Inner.run({1.0, 2.0});
  end BaseDirect;
end Q2;
"#;

/// Simulate `model` for zero time and return its last CSV row by column name.
fn simulated(model: &str) -> Vec<(String, f64)> {
    let dir = tempdir().unwrap();
    let file = dir.path().join("Q2.mo");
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

/// `model`'s y equals OpenModelica's.
fn assert_y(model: &str, expected: [f64; 2]) {
    let values = simulated(model);
    for (index, value) in expected.iter().enumerate() {
        let name = format!("y[{}]", index + 1);
        let actual = values
            .iter()
            .find(|(column, _)| column.trim_matches('"') == name)
            .unwrap_or_else(|| panic!("{model}: no column {name} in {values:?}"))
            .1;
        assert!(
            (actual - value).abs() <= 1.0e-12 * value.abs().max(1.0),
            "{model}.{name}: {actual}, OpenModelica {value}"
        );
    }
}

#[test]
fn a_nested_package_function_called_through_the_extending_package() {
    assert_y("Q2.Direct", [-1.0, -2.0]);
}

#[test]
fn a_nested_package_two_levels_down_calls_the_redeclared_function() {
    assert_y("Q2.DeepNested", [-1.0, -2.0]);
}

#[test]
fn a_package_extending_the_extending_package_keeps_its_redeclaration() {
    assert_y("Q2.SecondLevel", [-1.0, -2.0]);
    assert_y("Q2.SecondSibling", [-1.0, -2.0]);
}

#[test]
fn a_package_redeclaring_again_one_level_further_wins() {
    assert_y("Q2.ThirdLevel", [3.0, 6.0]);
}

#[test]
fn an_inherited_sibling_calls_the_redeclared_function() {
    assert_y("Q2.DecaySibling", [-1.0, -2.0]);
}

#[test]
fn an_outside_function_and_the_base_package_keep_their_own() {
    assert_y("Q2.OutsideTarget", [2.0, 4.0]);
    assert_y("Q2.BaseDirect", [0.0, 0.0]);
}
