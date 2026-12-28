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

/// The nested package inherits its provider through the package used
/// to name it. Both the short class and the body call the same member.
const PROVIDERS: &str = r#"
partial package Provider
  replaceable partial function read
    input Real x;
    output Real y;
  end read;
end Provider;
package First
  extends Provider;
  redeclare function extends read
  algorithm
    y := x + 1;
  end read;
end First;
package Second
  extends Provider;
  redeclare function extends read
  algorithm
    y := x + 2;
  end read;
end Second;
package Library
  replaceable package Backend = First constrainedby Provider;
  package Reader
    function read = Backend.read;
    function wrapped
      input Real x;
      output Real y;
    algorithm
      y := Backend.read(x);
    end wrapped;
    function again
      input Real x;
      output Real y;
    algorithm
      y := read(x) + wrapped(x);
    end again;
  end Reader;
  package Writer
    function cross
      input Real x;
      output Real y;
    algorithm
      y := Reader.read(x) + Reader.wrapped(x);
    end cross;
  end Writer;
end Library;
package Selected = Library(redeclare package Backend = Second);
model Members
  package Local = Library(redeclare package Backend = Second);
  Real a, b, c, d, e, f;
equation
  a = Library.Reader.read(time);
  b = Local.Reader.read(time);
  c = Selected.Reader.read(time);
  d = Library.Reader.wrapped(time);
  e = Local.Reader.wrapped(time);
  f = Selected.Reader.wrapped(time);
end Members;
model Transit
  package Local = Library(redeclare package Backend = Second);
  Real a, b, c, d;
equation
  a = Local.Reader.again(time);
  b = Local.Writer.cross(time);
  c = Library.Reader.again(time);
  d = Library.Writer.cross(time);
end Transit;
model InAlgorithm
  package Local = Library(redeclare package Backend = Second);
  Real a;
algorithm
  a := time;
  when initial() then
    assert(Local.Reader.read(time) > 1.5, "Wrong redeclared package");
    assert(Library.Reader.read(time) < 1.5, "Changed default package");
    assert(Local.Reader.wrapped(time) > 1.5, "Wrong provider in wrapper");
  end when;
end InAlgorithm;
"#;

#[test]
fn nested_functions_select_the_provider_of_each_exposing_package() {
    assert_values(
        PROVIDERS,
        "Members",
        &[
            ("a", 1.0),
            ("b", 2.0),
            ("c", 2.0),
            ("d", 1.0),
            ("e", 2.0),
            ("f", 2.0),
        ],
    );
}

#[test]
fn a_call_in_the_same_or_a_sibling_package_keeps_the_selected_provider() {
    assert_values(
        PROVIDERS,
        "Transit",
        &[("a", 4.0), ("b", 4.0), ("c", 2.0), ("d", 2.0)],
    );
}

#[test]
fn an_algorithm_calls_the_same_redeclared_package_as_an_equation() {
    assert_values(PROVIDERS, "InAlgorithm", &[("a", 0.0)]);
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

/// A sibling function passed as a function argument (MLS §12.4.2) inside the
/// method package must be the sibling the extending package exposes, whose
/// call of `f` runs the redeclared function, never the base default.
const VALUES: &str = "package P
  partial function Shape
    input Real x[:];
    output Real y[size(x, 1)];
  end Shape;
  function apply
    input Shape g;
    input Real x[:];
    output Real y[size(x, 1)];
  algorithm
    y := g(x);
  end apply;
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
    function passes
      input Real x[:];
      output Real y[size(x, 1)];
    algorithm
      y := apply(sibling, x);
    end passes;
  end Method;
  function decay
    input Real x[:];
    output Real dx[size(x, 1)];
  algorithm
    dx := -x;
  end decay;
  package Decay
    extends Method(redeclare function f = decay);
  end Decay;
  model Passed
    Real y[2] = Decay.passes({1.0, 2.0});
  end Passed;
end P;
";

#[test]
fn a_sibling_passed_as_a_function_argument_calls_the_redeclared_function() {
    assert_values(VALUES, "P.Passed", &[("y[1]", -1.0), ("y[2]", -2.0)]);
}

/// The same value use where no package redeclares the partial `f`: there is
/// no function to select, so the model is refused and the refusal names `f`.
const UNREDECLARED: &str = "package P
  partial function Shape
    input Real x[:];
    output Real y[size(x, 1)];
  end Shape;
  function apply
    input Shape g;
    input Real x[:];
    output Real y[size(x, 1)];
  algorithm
    y := g(x);
  end apply;
  package Method
    replaceable partial function f = Shape;
    function sibling
      extends Shape;
    algorithm
      y := f(x);
    end sibling;
    function passes
      input Real x[:];
      output Real y[size(x, 1)];
    algorithm
      y := apply(sibling, x);
    end passes;
  end Method;
  package Bare
    extends Method;
  end Bare;
  model Passed
    Real y[2] = Bare.passes({1.0, 2.0});
  end Passed;
end P;
";

#[test]
fn a_sibling_value_whose_f_is_never_redeclared_is_refused_by_name() {
    let dir = tempdir().unwrap();
    let file = dir.path().join("P.mo");
    std::fs::write(&file, UNREDECLARED).unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .env_remove("MODELICAPATH")
        .arg("sim")
        .arg(&file)
        .args(["--model", "P.Passed", "--t-end", "0", "--output"])
        .arg(dir.path().join("result.csv"))
        .arg("--cache-dir")
        .arg(dir.path().join("cache"))
        .output()
        .unwrap_or_else(|err| panic!("run rumoca sim: {err}"));
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(!output.status.success(), "P.Passed ran: {output:?}");
    assert!(
        stderr.contains(".f`"),
        "the refusal does not name f: {stderr}"
    );
}

/// A sibling passed as a value in a call statement (a tuple call), and a
/// partial application of a sibling (MLS §12.4.2.1) passed as a value, both
/// inside the inherited function. The tuple call took the base `f` before
/// the value was selected through the extending package; the partial
/// application is a call expression and was already selected.
const VALUE_FORMS: &str = "package P
  partial function Shape
    input Real x[:];
    output Real y[size(x, 1)];
  end Shape;
  function apply2
    input Shape g;
    input Real x[:];
    output Real y[size(x, 1)];
    output Integer n;
  algorithm
    y := g(x);
    n := size(x, 1);
  end apply2;
  function apply
    input Shape g;
    input Real x[:];
    output Real y[size(x, 1)];
  algorithm
    y := g(x);
  end apply;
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
    function scaled
      extends Shape;
      input Real k = 1.0;
    algorithm
      y := k * f(x);
    end scaled;
    function tuple
      input Real x[:];
      output Real y[size(x, 1)];
    protected
      Integer n;
    algorithm
      (y, n) := apply2(sibling, x);
    end tuple;
    function partial2
      input Real x[:];
      output Real y[size(x, 1)];
    algorithm
      y := apply(function scaled(k = 2.0), x);
    end partial2;
  end Method;
  function decay
    input Real x[:];
    output Real dx[size(x, 1)];
  algorithm
    dx := -x;
  end decay;
  package Decay
    extends Method(redeclare function f = decay);
  end Decay;
  model Tuple
    Real y[2] = Decay.tuple({1.0, 2.0});
  end Tuple;
  model PartialApplication
    Real y[2] = Decay.partial2({1.0, 2.0});
  end PartialApplication;
end P;
";

#[test]
fn a_sibling_passed_as_a_value_in_a_tuple_call_calls_the_redeclared_function() {
    assert_values(VALUE_FORMS, "P.Tuple", &[("y[1]", -1.0), ("y[2]", -2.0)]);
}

#[test]
fn a_partially_applied_sibling_calls_the_redeclared_function() {
    assert_values(
        VALUE_FORMS,
        "P.PartialApplication",
        &[("y[1]", -2.0), ("y[2]", -4.0)],
    );
}

#[test]
fn a_qualified_sibling_can_implement_a_redeclared_function() {
    let source = r#"
package Algorithms
  partial package Method
    replaceable partial function evaluate
      input Real x;
      output Real y;
    end evaluate;

    function solve
      input Real x;
      output Real y;
    algorithm
      y := evaluate(x);
    end solve;
  end Method;

  package Selected
    extends Method(redeclare function evaluate = Selected.twice);

    function twice
      input Real x;
      output Real y;
    algorithm
      y := 2*x;
    end twice;

    function step
      input Real x;
      output Real y;
    algorithm
      y := twice(x) + solve(x);
    end step;
  end Selected;
end Algorithms;

model QualifiedLocalRedeclare
  Real y = Algorithms.Selected.step(time + 3);
end QualifiedLocalRedeclare;
"#;
    assert_values(source, "QualifiedLocalRedeclare", &[("y", 12.0)]);
}

/// A nested package of the method package redeclares its own function to a
/// sibling (`Inner extends Holder(redeclare function h = sibling)`). Reached
/// through an extending package, that sibling is the extending package's
/// member, so its call of `f` runs the function that package redeclares,
/// never the base default.
const NESTED: &str = "package P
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
    package Outside
      extends Holder(redeclare function h = twice);
    end Outside;
    package Deep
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
  package Grow
    extends Decay(redeclare function f = grow);
  end Grow;
  model Nested
    Real y[2] = Decay.nested({1.0, 2.0});
  end Nested;
  model Direct
    Real y[2] = Decay.Inner.run({1.0, 2.0});
  end Direct;
  model RedeclaredAgain
    Real y[2] = Grow.nested({1.0, 2.0});
  end RedeclaredAgain;
  model OutsideTarget
    Real y[2] = Decay.outside({1.0, 2.0});
  end OutsideTarget;
  model TwoLevels
    Real y[2] = Decay.deep({1.0, 2.0});
  end TwoLevels;
  model Base
    Real y[2] = Method.nested({1.0, 2.0});
  end Base;
  model BaseDirect
    Real y[2] = Method.Inner.run({1.0, 2.0});
  end BaseDirect;
end P;
";

#[test]
fn a_sibling_named_in_a_nested_redeclaration_calls_the_redeclared_function() {
    assert_values(NESTED, "P.Nested", &[("y[1]", -1.0), ("y[2]", -2.0)]);
}

/// The nested package's own function, called from a model through the
/// extending package.
#[test]
fn a_nested_package_function_called_through_the_extending_package() {
    assert_values(NESTED, "P.Direct", &[("y[1]", -1.0), ("y[2]", -2.0)]);
}

/// A package that extends the extending package and redeclares `f` again
/// decides what the nested redeclaration's sibling calls.
#[test]
fn a_nested_redeclaration_follows_the_last_redeclaration() {
    assert_values(NESTED, "P.RedeclaredAgain", &[("y[1]", 3.0), ("y[2]", 6.0)]);
}

/// A nested redeclaration that names a function outside the method package
/// names the same function through every extending package.
#[test]
fn a_nested_redeclaration_of_an_outside_function_keeps_that_function() {
    assert_values(NESTED, "P.OutsideTarget", &[("y[1]", 2.0), ("y[2]", 4.0)]);
}

/// The same through a nested package of a nested package.
#[test]
fn a_redeclaration_two_nested_packages_down_calls_the_redeclared_function() {
    assert_values(NESTED, "P.TwoLevels", &[("y[1]", -1.0), ("y[2]", -2.0)]);
}

/// The method package used on its own still runs its own default `f`.
#[test]
fn the_nested_redeclaration_in_the_base_package_keeps_the_base_function() {
    assert_values(NESTED, "P.Base", &[("y[1]", 0.0), ("y[2]", 0.0)]);
    assert_values(NESTED, "P.BaseDirect", &[("y[1]", 0.0), ("y[2]", 0.0)]);
}

/// The nested form where no package redeclares the partial `f`: there is no
/// function to select, so the model is refused and the refusal names `f`.
const NESTED_UNREDECLARED: &str = "package P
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
  package Method
    replaceable partial function f = Shape;
    function sibling
      extends Shape;
    algorithm
      y := f(x);
    end sibling;
    package Inner
      extends Holder(redeclare function h = sibling);
    end Inner;
    function nested
      input Real x[:];
      output Real y[size(x, 1)];
    algorithm
      y := Inner.run(x);
    end nested;
  end Method;
  package Bare
    extends Method;
  end Bare;
  model Nested
    Real y[2] = Bare.nested({1.0, 2.0});
  end Nested;
end P;
";

#[test]
fn a_nested_redeclaration_whose_f_is_never_redeclared_is_refused_by_name() {
    let dir = tempdir().unwrap();
    let file = dir.path().join("P.mo");
    std::fs::write(&file, NESTED_UNREDECLARED).unwrap();
    let output = Command::new(env!("CARGO_BIN_EXE_rumoca"))
        .env_remove("MODELICAPATH")
        .arg("sim")
        .arg(&file)
        .args(["--model", "P.Nested", "--t-end", "0", "--output"])
        .arg(dir.path().join("result.csv"))
        .arg("--cache-dir")
        .arg(dir.path().join("cache"))
        .output()
        .unwrap_or_else(|err| panic!("run rumoca sim: {err}"));
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(!output.status.success(), "P.Nested ran: {output:?}");
    assert!(
        stderr.contains(".f`"),
        "the refusal does not name f: {stderr}"
    );
}

/// A replaceable package between the method package and the nested one
/// (`Method.Deep.Inner2`, with `Deep` replaceable and never redeclared). The
/// nested function is selected through the extending package all the same.
/// Each part of the selected name carries its own class, which the selection
/// proof checks part by part.
const REPLACEABLE_MIDDLE: &str = r#"package R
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
    replaceable package Deep "a replaceable package between Method and the nested package"
      package Inner2
        extends Holder(redeclare function h = sibling);
      end Inner2;
    end Deep;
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
  package Decay
    extends Method(redeclare function f = decay);
  end Decay;
  model ReplaceableMiddle "the nested function called from a function of the extending package"
    Real y[2] = Decay.deep({1.0, 2.0});
  end ReplaceableMiddle;
  model ReplaceableMiddleDirect "the nested function called from the model"
    Real y[2] = Decay.Deep.Inner2.run({1.0, 2.0});
  end ReplaceableMiddleDirect;
  model BaseMiddle
    Real y[2] = Method.deep({1.0, 2.0});
  end BaseMiddle;
end R;
"#;

#[test]
fn a_replaceable_package_between_the_packages_keeps_the_redeclared_function() {
    assert_values(
        REPLACEABLE_MIDDLE,
        "R.ReplaceableMiddle",
        &[("y[1]", -1.0), ("y[2]", -2.0)],
    );
    assert_values(
        REPLACEABLE_MIDDLE,
        "R.BaseMiddle",
        &[("y[1]", 0.0), ("y[2]", 0.0)],
    );
}
