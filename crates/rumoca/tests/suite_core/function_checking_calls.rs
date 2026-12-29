//! MLS §12.3 zero-output call statements inside function bodies whose only
//! effect is checking (#687). MSL 4.1.0's `Modelica.Utilities.Streams.error`
//! is `assert(false, message, AssertionLevel.error)`; a function that calls it
//! as a statement raises that assertion where the call stands.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"
package Checked
  pure function error
    input String string;
  algorithm
    assert(false, string, AssertionLevel.error);
  end error;
  function checked
    input Real x;
    output Real y;
  algorithm
    if x > 1 then
      error("x exceeds one");
    end if;
    y := 2*x;
  end checked;
  model Within
    Real y = checked(0.5*time);
  end Within;
  model Beyond
    Real y = checked(2*time);
  end Beyond;
  function delegated
    input Real x;
    output Real y;
  algorithm
    if x > 0 then
      requireLimit(x, "nested limit exceeded");
    end if;
    y := x;
  end delegated;
  function requireLimit
    input Real x;
    input String message;
    input Real limit=1;
  algorithm
    if abs(x) > limit then
      error(message);
    end if;
  end requireLimit;
  model NestedWithin
    Real y = delegated(time);
  end NestedWithin;
  model NestedBeyond
    Real y = delegated(2*time);
  end NestedBeyond;
  model Inactive
    Real y = delegated(-2*time);
  end Inactive;
  function checkRegion
    input Real x;
  protected
    Real edge;
    Real sign=1;
  algorithm
    if x < 0 then
      edge := 2;
      sign := -1;
    elseif x < 1 then
      edge := 1;
    else
      edge := 3;
    end if;
    if x > 2 then
      edge := edge - 0.5;
    end if;
    assert(sign*x <= edge, "outside selected region");
  end checkRegion;
  function bounded
    input Real x;
    output Real y;
  algorithm
    checkRegion(x);
    y := x;
  end bounded;
  model Regions
    Real y = bounded(4.5*time - 2);
  end Regions;
  model PastUpper
    Real y = bounded(2.75*time);
  end PastUpper;
  model PastLower
    Real y = bounded(-2.25*time);
  end PastLower;
  function checkedArgument
    input Real x;
    output Real y;
  algorithm
    requireMapped(x);
    y := x;
  end checkedArgument;
  function requireMapped
    input Real x;
  protected
    Real mapped = magnitude(x);
  algorithm
    assert(mapped <= magnitude(2), "mapped argument out of bounds");
  end requireMapped;
  function magnitude
    input Real x;
    output Real y;
  algorithm
    y := x*x;
  end magnitude;
  model Positive
    Real y = checkedArgument(2*time);
  end Positive;
  model Negative
    Real y = checkedArgument(-3*time);
  end Negative;
end Checked;
"#;

fn simulate(model: &str) -> Result<rumoca_sim::SimResult, String> {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(SOURCE, "Checked.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:#}"));
    simulate_dae_with_diagnostics(&compiled.dae, &SimOptions::default())
        .map_err(|error| format!("{error:#}"))
}

#[test]
fn a_replayed_check_preserves_resolved_calls_in_a_local_and_a_condition() {
    simulate("Checked.Positive").expect("all checked arguments are in bounds");
    let error = simulate("Checked.Negative").expect_err("the selected check must run");
    assert!(error.contains("mapped argument out of bounds"), "{error}");
}

#[test]
fn a_replayed_check_cannot_duplicate_an_indirect_external_effect() {
    let source = SOURCE.replace("y := x*x;", "y := readValue(x);").replace(
        "end magnitude;",
        r#"end magnitude;
           function readValue
             input Real x;
             output Real y;
             external "C" y = readValue(x);
           end readValue;"#,
    );
    let error = Compiler::new()
        .model("Checked.Positive")
        .compile_str(&source, "Checked.mo")
        .expect_err("bare external calls cannot be substituted");
    let message = format!("{error:#}");
    assert!(
        message.contains("calls `Checked.requireMapped` as a statement without reading a result"),
        "{message}"
    );
}

#[test]
fn a_checking_call_in_a_function_body_computes_while_its_check_holds() {
    let result = simulate("Checked.Within").expect("the check holds for the whole run");
    let index = result.names.iter().position(|name| name == "y").unwrap();
    let y = *result.data[index].last().unwrap();
    assert!((y - 1.0).abs() < 1e-12, "y(1) = {y}");
}

#[test]
fn a_checking_call_in_a_function_body_fails_with_its_message() {
    let error = simulate("Checked.Beyond").expect_err("the check fails from t = 0.5");
    assert!(error.contains("x exceeds one"), "{error}");
}

#[test]
fn nested_checks_retain_their_arguments_defaults_and_activation() {
    let result = simulate("Checked.NestedWithin").expect("the default limit includes one");
    let y = result.names.iter().position(|name| name == "y").unwrap();
    assert_eq!(result.data[y].last(), Some(&1.));
    simulate("Checked.Inactive").expect("the outer guard disables the inner failure");
    let error = simulate("Checked.NestedBeyond").expect_err("the inner condition becomes true");
    assert!(error.contains("nested limit exceeded"), "{error}");
}

#[test]
fn a_recursive_check_remains_a_call() {
    let source = SOURCE.replace("error(message);", "requireLimit(x - 1, message);");
    let error = Compiler::new()
        .model("Checked.NestedBeyond")
        .compile_str(&source, "Checked.mo")
        .expect_err("a recursive call is not a finite sequence of assertions");
    let message = format!("{error:#}");
    assert!(
        message.contains("calls `Checked.requireLimit` as a statement without reading a result"),
        "{message}"
    );
}

#[test]
fn a_checked_local_keeps_the_value_of_the_branch_taken() {
    simulate("Checked.Regions").expect("every region includes the sampled points");
    for model in ["Checked.PastUpper", "Checked.PastLower"] {
        let error = simulate(model).expect_err("the selected bound must be observed");
        assert!(error.contains("outside selected region"), "{error}");
    }
}

#[test]
fn a_checked_local_must_be_defined_on_every_path_that_reaches_its_read() {
    let source = SOURCE.replace("edge := 3;", "sign := 1;");
    let error = Compiler::new()
        .model("Checked.Regions")
        .compile_str(&source, "Checked.mo")
        .expect_err("one arm leaves edge unbound");
    let message = format!("{error:#}");
    assert!(
        message.contains("calls `Checked.checkRegion` as a statement without reading a result"),
        "{message}"
    );
}

/// A callee outside the checking contract (its body loops) is left as the
/// call statement it is, refused by name as before.
#[test]
fn a_call_to_a_function_that_does_more_than_check_keeps_its_refusal() {
    let source = r#"
package Busy
  pure function spin
    input Real x;
  protected
    Real y = x;
  algorithm
    while y > 1 loop
      y := y / 2;
    end while;
  end spin;
  function caller
    input Real x;
    output Real z;
  algorithm
    spin(x);
    z := x;
  end caller;
  model M
    Real z = caller(time);
  end M;
end Busy;
"#;
    let error = Compiler::new()
        .model("Busy.M")
        .compile_str(source, "Busy.mo")
        .expect_err("a call statement that loops has no owner");
    let message = format!("{error:#}");
    assert!(
        message.contains("calls `Busy.spin` as a statement without reading a result"),
        "{message}"
    );
}
