//! A record binding's call is evaluated once and each field reads it
//! (MLS §7.2.3); sharing must not change where or when the call is evaluated.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, SimResult, simulate_dae_with_diagnostics};

/// Each arm of the `if` calls `f`; the call in the first arm compares
/// `sqrt(u)`, which is defined only while that arm is selected (`u > 0`).
const CALL_IN_A_BRANCH: &str = "
model CallInABranch
  record R
    Real x;
    Real y;
  end R;
  function f
    input Real a;
    output R r;
  algorithm
    r.x := a;
    r.y := 2*a;
  end f;
  Real u = 1 - time;
  R r = if u > 0 then f(if sqrt(u) > 0.5 then 1 else 2) else f(0);
end CallInABranch;
";

/// One call binds a parameter field and a variable field; `k` is tunable, so
/// the variable field must follow the arm `k` selects at run time.
const PARAMETER_AND_VARIABLE_FIELD: &str = "
model ParameterAndVariableField
  record R
    parameter Real p;
    Real v;
  end R;
  function h1
    input Real u;
    output Real y;
  algorithm
    y := u + 1;
  end h1;
  function h2
    input Real u;
    output Real y;
  algorithm
    y := u + 2;
  end h2;
  function f
    input Real a;
    output R r;
  algorithm
    r.p := a;
    r.v := 10*a;
  end f;
  parameter Real k = 1 annotation(Evaluate = false);
  parameter Real u = 3;
  R r = f(if k > 0 then h1(u) else h2(u));
end ParameterAndVariableField;
";

fn simulate(model: &str, source: &str, t_end: f64, overrides: &[(&str, f64)]) -> SimResult {
    let compiled = match Compiler::new()
        .model(model)
        .compile_str(source, &format!("{model}.mo"))
    {
        Ok(compiled) => compiled,
        Err(error) => panic!("compile {model}: {error:#}"),
    };
    let options = SimOptions {
        t_end,
        dt: Some(0.125),
        param_overrides: overrides
            .iter()
            .map(|(name, value)| ((*name).to_string(), *value))
            .collect(),
        ..Default::default()
    };
    match simulate_dae_with_diagnostics(&compiled.dae, &options) {
        Ok(result) => result,
        Err(error) => panic!("simulate {model}: {error:#}"),
    }
}

fn column<'a>(result: &'a SimResult, name: &str) -> &'a [f64] {
    let index = result
        .names
        .iter()
        .position(|candidate| candidate == name)
        .unwrap_or_else(|| panic!("the trace records {name}"));
    &result.data[index]
}

/// The call in the selected arm runs only while that arm is selected, so its
/// comparison never reads `sqrt` of a negative `u`, and `r.x` follows the arms.
#[test]
fn a_shared_call_in_an_if_arm_keeps_the_arm_guard() {
    let result = simulate("CallInABranch", CALL_IN_A_BRANCH, 2.0, &[]);
    let x = column(&result, "r.x");
    let y = column(&result, "r.y");
    for ((time, x), y) in result.times.iter().zip(x).zip(y) {
        let expected = if *time < 0.75 {
            1.0
        } else if *time < 1.0 {
            2.0
        } else {
            0.0
        };
        // Samples on an event instant may hold either side.
        if (*time - 0.75).abs() < 1e-9 || (*time - 1.0).abs() < 1e-9 {
            continue;
        }
        assert_eq!(*x, expected, "r.x at t = {time}");
        assert_eq!(*y, 2.0 * expected, "r.y at t = {time}");
    }
}

/// The variable field reads the arm the tunable `k` selects, whichever field
/// of the record is lowered first.
#[test]
fn a_shared_call_read_by_a_parameter_and_a_variable_field_follows_a_tunable_arm() {
    let result = simulate(
        "ParameterAndVariableField",
        PARAMETER_AND_VARIABLE_FIELD,
        0.25,
        &[("k", -1.0)],
    );
    for v in column(&result, "r.v") {
        assert_eq!(*v, 50.0, "r.v reads h2(u) when k <= 0");
    }
}
