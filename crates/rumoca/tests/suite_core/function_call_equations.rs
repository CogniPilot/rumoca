//! A function called as an equation for its effect alone (MLS 3.7 §8.3) is
//! evaluated, so the assertions in it are checked (rumoca #753). It used to be
//! dropped without a word: the run went to its end although the function's
//! assertion failed on the way. A loop over the call's arguments, as in
//! `Modelica.Fluid.Utilities.checkBoundary`, unrolls at the call, where the
//! arguments' sizes are known. A function whose body is outside what rumoca
//! can evaluate yet (a `while` loop) is reported by name instead, and the
//! model still runs.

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

/// A call in an if-equation branch whose condition is not known at
/// translation is checked while its branch is taken, as an assert there is:
/// both stop the run once the branch is taken and the check fails.
#[test]
fn a_call_in_an_if_branch_gets_what_an_assert_there_gets() {
    let call = simulate(
        "CallInBranch",
        "",
        "equation\n    if time > 0.8 then\n      check(time);\n    end if;",
    )
    .expect_err("check(time) fails once its branch is taken");
    let assertion = simulate(
        "AssertInBranch",
        "",
        "equation\n    if time > 0.8 then\n      assert(time < 0.5, \"x passed 0.5\");\n    end if;",
    )
    .expect_err("the assert fails once its branch is taken");
    for error in [&call, &assertion] {
        assert!(error.contains("x passed 0.5"), "{error}");
    }
}

/// A call in a branch that is never taken is never evaluated: check(time)
/// would fail once time passes 0.5, but its branch needs time > 2, so the
/// run goes to its end. The guard holds for the call's replayed checks, not
/// only for an assert written in the branch.
#[test]
fn a_call_in_an_if_branch_never_taken_is_not_evaluated() {
    simulate(
        "CallNeverTaken",
        "",
        "equation\n    if time > 2 then\n      check(time);\n    end if;",
    )
    .expect("the branch is never taken, so check(time) never runs");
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

/// The diagnostics of compiling `model` from `source` in a session.
fn session_diagnostics(source: &str, file: &str, model: &str) -> Vec<String> {
    let mut session = Session::new(SessionConfig::default());
    session
        .add_document(file, source)
        .expect("the source parses");
    session
        .compile_model_diagnostics(model)
        .diagnostics
        .iter()
        .map(|diagnostic| {
            format!(
                "{}: {}",
                diagnostic.code.as_deref().unwrap_or("-"),
                diagnostic.message
            )
        })
        .collect()
}

fn run(source: &str, file: &str, model: &str) -> Result<SimResult, String> {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(source, file)
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .map_err(|error| error.to_string())
}

/// `checkAll` loops over its argument, as `Modelica.Fluid.Utilities.checkBoundary`
/// does. Inside a function the loop's range is unknown, but at the call the
/// argument is the model's `x[2]`, so the loop unrolls and each element's
/// check runs: the run stops at t = 0.5, and nothing is reported as unchecked.
#[test]
fn a_loop_over_the_arguments_is_evaluated_at_the_call() {
    let source = "package Looped
  function checkAll
    input Real x[:];
  algorithm
    for i in 1:size(x, 1) loop
      assert(x[i] < 0.5, \"x passed 0.5\");
    end for;
  end checkAll;
  model Called
    Real x[2] = {0, time};
  equation
    checkAll(x);
  end Called;
end Looped;
";
    let diagnostics = session_diagnostics(source, "Looped.mo", "Looped.Called");
    assert!(
        !diagnostics.iter().any(|line| line.starts_with("WD002")),
        "the call is evaluated, not reported: {diagnostics:?}"
    );
    let error = run(source, "Looped.mo", "Looped.Called")
        .expect_err("checkAll(x) fails once x[2] = time passes 0.5");
    assert_stops_at(&error, "0.5");
}

/// `spin` loops with `while`, which the checks rumoca replays do not cover
/// yet: the call is reported (WD002) by name, not refused, and the model runs
/// to its end.
#[test]
fn a_call_rumoca_cannot_evaluate_yet_is_reported_and_the_model_runs() {
    let source = "package Spun
  function spin
    input Real x;
  protected
    Real y = x;
  algorithm
    while y > 1 loop
      y := y / 2;
    end while;
    assert(y < 2, \"y stayed large\");
  end spin;
  model Called
    Real x = time;
  equation
    spin(x);
  end Called;
end Spun;
";
    let diagnostics = session_diagnostics(source, "Spun.mo", "Spun.Called");
    assert!(
        diagnostics.iter().any(|line| {
            line.starts_with("WD002") && line.contains("spin") && line.contains("is not evaluated")
        }),
        "the call is reported by name: {diagnostics:?}"
    );
    run(source, "Spun.mo", "Spun.Called")
        .unwrap_or_else(|error| panic!("the model runs to its end: {error}"));
}

/// A replayed message may name an element of a constant String array, as
/// checkBoundary's names `substanceNames[i]`. The element is folded into the
/// message, so the run stops with the element's own text.
#[test]
fn a_message_naming_a_constant_string_element_keeps_its_text() {
    let source = "package Named
  function checkNamed
    input Real x[:];
    input String names[:];
  algorithm
    for i in 1:size(x, 1) loop
      assert(x[i] < 0.5, names[i] + \" passed 0.5\");
    end for;
  end checkNamed;
  model Called
    constant String n[2] = {\"first\", \"second\"};
    Real x[2] = {0, time};
  equation
    checkNamed(x, n);
  end Called;
end Named;
";
    let error = run(source, "Named.mo", "Named.Called")
        .expect_err("checkNamed fails once x[2] = time passes 0.5");
    assert!(
        error.contains("Modelica assert failed at t=0.5") && error.contains("second passed 0.5"),
        "the run stops at t = 0.5 with the element's text: {error}"
    );
}
