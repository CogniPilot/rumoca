//! A function called as an equation for its effect alone (MLS 3.7 §8.3) is
//! evaluated, so the assertions in it are checked (rumoca #753). It used to be
//! dropped without a word: the run went to its end although the function's
//! assertion failed on the way. A function whose body is outside what rumoca
//! can evaluate yet (a `for` loop, as in
//! `Modelica.Fluid.Utilities.checkBoundary`) is reported by name instead, and
//! the model still runs.

use rumoca::Compiler;
use rumoca_compile::compile::{Session, SessionConfig};
use rumoca_sim::{SimOptions, SimResult, simulate_dae_with_diagnostics};

/// `check(x)` asserts `x < 0.5`; `MODEL` and `EQUATIONS` complete the source.
fn source(model: &str, declarations: &str, equations: &str) -> String {
    format!(
        "package Calls
  function check
    input Real x;
  algorithm
    assert(x < 0.5, \"x passed 0.5\");
  end check;
  model {model}
    Real x = time;
    {declarations}
  {equations}
  end {model};
end Calls;
"
    )
}

fn simulate(model: &str, declarations: &str, equations: &str) -> Result<SimResult, String> {
    let source = source(model, declarations, equations);
    let compiled = Compiler::new()
        .model(&format!("Calls.{model}"))
        .compile_str(&source, "Calls.mo")
        .unwrap_or_else(|error| panic!("Calls.{model} compiles: {error:?}"));
    simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .map_err(|error| error.to_string())
}

fn assert_stops_at(error: &str, time: &str) {
    assert!(
        error.contains(&format!("Modelica assert failed at t={time}"))
            && error.contains("x passed 0.5"),
        "the run stops at t = {time} with the function's own message: {error}"
    );
}

#[test]
fn a_function_called_as_an_equation_runs_its_assertions() {
    let error = simulate("Called", "", "equation\n    check(time);")
        .expect_err("check(time) fails once time passes 0.5");
    assert_stops_at(&error, "0.5");
}

#[test]
fn a_call_in_an_initial_equation_is_checked_at_initialization() {
    let error = simulate("Initial", "", "initial equation\n    check(1.0);")
        .expect_err("check(1.0) fails at initialization");
    assert_stops_at(&error, "0.0");
}

#[test]
fn a_call_with_parameter_arguments_is_checked() {
    let error = simulate(
        "Parameter",
        "parameter Real p = 1;",
        "equation\n    check(p);",
    )
    .expect_err("check(p) with p = 1 fails");
    assert_stops_at(&error, "0.0");
}

#[test]
fn a_call_whose_assertions_hold_leaves_the_run_unchanged() {
    let result = simulate("Holds", "", "equation\n    check(time - 2);")
        .unwrap_or_else(|error| panic!("check(time - 2) holds throughout: {error}"));
    let x = result
        .names
        .iter()
        .position(|name| name == "x")
        .map(|index| &result.data[index])
        .expect("x is recorded");
    assert!(
        (x.last().copied().unwrap_or(f64::NAN) - 1.0).abs() < 1e-9,
        "x reaches 1: {x:?}"
    );
}

/// A checked item in an if-equation branch is handled the same way for a call
/// as for an assert: the call is lowered to an assertion, so it gets exactly
/// what an assert in that branch gets.
#[test]
fn a_call_in_an_if_branch_gets_what_an_assert_there_gets() {
    let call = simulate(
        "CallInBranch",
        "",
        "equation\n    if time > 0.8 then\n      check(time);\n    end if;",
    );
    let assertion = simulate(
        "AssertInBranch",
        "",
        "equation\n    if time > 0.8 then\n      assert(time < 0.5, \"x passed 0.5\");\n    end if;",
    );
    assert_eq!(
        call.as_ref()
            .map(|_| ())
            .map_err(|error| error.contains("x passed 0.5")),
        assertion
            .as_ref()
            .map(|_| ())
            .map_err(|error| error.contains("x passed 0.5")),
        "call: {call:?}\nassert: {assertion:?}"
    );
}

/// A function with an empty body and no output has nothing to evaluate, so
/// calling it as an equation is a no-op.
#[test]
fn a_function_with_nothing_to_evaluate_is_a_no_op() {
    let source = "package Noop
  function nothing
    input Real x;
  algorithm
  end nothing;
  model Called
    Real x = time;
  equation
    nothing(time);
  end Called;
end Noop;
";
    let compiled = Compiler::new()
        .model("Noop.Called")
        .compile_str(source, "Noop.mo")
        .unwrap_or_else(|error| panic!("Noop.Called compiles: {error:?}"));
    simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("calling an empty function changes nothing: {error}"));
}

/// `checkAll` loops over its argument, which the checks rumoca replays do not
/// cover yet: the call is reported (WD002) by name, not refused, and the
/// model runs to its end.
#[test]
fn a_call_rumoca_cannot_evaluate_yet_is_reported_and_the_model_runs() {
    let source = "package Looped
  function checkAll
    input Real x[:];
  algorithm
    for i in 1:size(x, 1) loop
      assert(x[i] < 0.5, \"x passed 0.5\");
    end for;
  end checkAll;
  model Called
    Real x[2] = {time, 0};
  equation
    checkAll(x);
  end Called;
end Looped;
";
    let mut session = Session::new(SessionConfig::default());
    session
        .add_document("Looped.mo", source)
        .expect("Looped.mo parses");
    let diagnostics = session
        .compile_model_diagnostics("Looped.Called")
        .diagnostics;
    assert!(
        diagnostics.iter().any(|diagnostic| {
            diagnostic.code.as_deref() == Some("WD002")
                && diagnostic.message.contains("checkAll")
                && diagnostic.message.contains("is not evaluated")
        }),
        "the call is reported by name: {diagnostics:?}"
    );
    let compiled = Compiler::new()
        .model("Looped.Called")
        .compile_str(source, "Looped.mo")
        .unwrap_or_else(|error| panic!("Looped.Called compiles: {error:?}"));
    simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("the model runs to its end: {error}"));
}
