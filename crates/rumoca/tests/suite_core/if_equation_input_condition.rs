//! An if-equation may be decided at translation only by a parameter
//! expression (MLS 3.7 section 8.3.4). A condition that reads an input or a
//! variable is not a translation-time value: a top-level input's binding is
//! only a default the caller may replace (an FMU input is set at run time),
//! and a variable's binding is an equation. Such an if-equation stays a
//! run-time branch when its branches have equal size, and is refused
//! otherwise; it is never silently decided by a binding. The same holds for a
//! member reached through a record or model instance: its own declaration, and
//! the prefixes on the path to it, give its variability.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

fn compile(source: &str, model: &str) -> Result<rumoca::CompilationResult, rumoca::CompilerError> {
    Compiler::new()
        .model(model)
        .compile_str(source, &format!("{model}.mo"))
}

/// The last sample of each of `names`, with the inputs set to `inputs`.
fn final_values(
    compiled: &rumoca::CompilationResult,
    inputs: Vec<(String, f64)>,
    names: &[&str],
) -> Vec<f64> {
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            initial_inputs: inputs,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("the model runs: {error}"));
    names
        .iter()
        .map(|name| {
            let index = result
                .names
                .iter()
                .position(|candidate| candidate == name)
                .unwrap_or_else(|| panic!("{name} is recorded"));
            *result.data[index].last().expect("samples")
        })
        .collect()
}

/// Branches of 2 equations and of 1 array equation of size 2, under
/// `condition_decl`'s `u > 0.5`.
fn branches(condition_decl: &str) -> String {
    format!(
        "model Branches
  {condition_decl}
  Real y, z;
equation
  if u > 0.5 then
    y = 1;
    z = 2;
  else
    {{y, z}} = {{0, 0}};
  end if;
end Branches;
"
    )
}

#[test]
fn an_input_set_at_run_time_selects_the_branch() {
    let compiled = compile(&branches("input Real u = 0;"), "Branches")
        .unwrap_or_else(|error| panic!("equal scalar sizes compile: {error:#}"));
    assert_eq!(
        final_values(&compiled, vec![("u".into(), 1.0)], &["y", "z"]),
        vec![1.0, 2.0],
        "u = 1 takes the then-branch: the binding u = 0 is only a default"
    );
    assert_eq!(
        final_values(&compiled, Vec::new(), &["y", "z"]),
        vec![0.0, 0.0]
    );
}

#[test]
fn a_parameter_still_decides_branches_at_translation() {
    let compiled = compile(&branches("parameter Real u = 1;"), "Branches")
        .unwrap_or_else(|error| panic!("a parameter condition selects: {error:#}"));
    assert_eq!(
        final_values(&compiled, Vec::new(), &["y", "z"]),
        vec![1.0, 2.0]
    );
}

#[test]
fn a_variable_does_not_decide_branches_of_different_sizes() {
    let source = "model VariableBranches
  Real u = 0;
  Real y, z;
equation
  if u > 0.5 then
    y = 1;
    z = 2;
  else
    y = 0;
  end if;
  z = 3;
end VariableBranches;
";
    let Err(error) = compile(source, "VariableBranches") else {
        panic!("a variable's binding is not a translation-time value");
    };
    assert!(format!("{error:#}").contains("mismatched equation counts"));
}

#[test]
fn an_input_never_decides_a_multi_output_call_branch() {
    // (a, b) = pair(0) is two equations (MLS 3.7 definition 4.4), so these
    // branches have equal size and become a run-time branch (#1017). Decided
    // by u's default (0), the else branch would win and the call would be
    // gone; the lowered residual keeps it behind the run-time selection.
    let source = "model TupleBranch
  function pair
    input Real x;
    output Real a, b;
  algorithm
    a := x + 1;
    b := x + 2;
  end pair;
  input Real u = 0;
  Real a, b;
equation
  if u > 0.5 then
    (a, b) = pair(0);
  else
    a = 0;
    b = 0;
  end if;
end TupleBranch;
";
    let compiled = compile(source, "TupleBranch").expect("balanced branches compile");
    let lowered = rumoca_sim::lower_dae_for_simulation(
        &compiled.dae,
        &SimOptions {
            t_end: 0.0,
            ..SimOptions::default()
        },
    )
    .expect("TupleBranch lowers");
    let residual = serde_json::to_string(&lowered.problem.continuous.residual)
        .expect("the lowered residual serializes");
    assert_eq!(
        residual.matches("\"PureCall\"").count(),
        1,
        "the then-branch's call stays behind the run-time selection"
    );
}

#[test]
fn a_time_varying_variable_never_decides_branches_of_different_sizes() {
    let source = "model TimeBranches
  Real u = if time < 0.5 then 0 else 1;
  Real y, z;
equation
  if u > 0.5 then
    y = 1;
    z = 2;
  else
    y = 0;
  end if;
  z = 3;
end TimeBranches;
";
    let Err(error) = compile(source, "TimeBranches") else {
        panic!("a time-varying condition cannot choose between branches of different sizes");
    };
    assert!(format!("{error:#}").contains("mismatched equation counts"));
}

/// A record `R` and a model `Sub` (an input and a parameter), `decls`, and
/// branches of 2 equations and of 1 array equation of size 2 under
/// `condition > 0.5`.
fn member_branches(decls: &str, condition: &str) -> String {
    format!(
        "model MemberBranches
  record R
    Real x;
  end R;
  model Sub
    input Real n = 0;
    parameter Real p = 1;
  end Sub;
  input Real u = 0;
  {decls}
  Real y, z;
equation
  if {condition} > 0.5 then
    y = 1;
    z = 2;
  else
    {{y, z}} = {{0, 0}};
  end if;
end MemberBranches;
"
    )
}

/// The same declarations, with branches of different sizes (2 equations
/// against 1) under `condition > 0.5`: only the then-branch balances.
fn member_sizes(decls: &str, condition: &str) -> String {
    format!(
        "model MemberSizes
  record R
    Real x;
  end R;
  model Sub
    input Real n = 0;
    parameter Real p = 1;
  end Sub;
  {decls}
  Real y, z;
equation
  if {condition} > 0.5 then
    y = 1;
    z = 2;
  else
    y = 0;
  end if;
end MemberSizes;
"
    )
}

#[test]
fn a_record_member_bound_to_an_input_selects_the_branch_at_run_time() {
    let compiled = compile(&member_branches("R r(x = u);", "r.x"), "MemberBranches")
        .unwrap_or_else(|error| panic!("equal scalar sizes compile: {error:#}"));
    assert_eq!(
        final_values(&compiled, vec![("u".into(), 1.0)], &["y", "z"]),
        vec![1.0, 2.0],
        "u = 1 through r.x takes the then-branch"
    );
}

#[test]
fn a_submodel_input_bound_to_an_input_selects_the_branch_at_run_time() {
    let compiled = compile(
        &member_branches("Sub sub(n = u);", "sub.n"),
        "MemberBranches",
    )
    .unwrap_or_else(|error| panic!("equal scalar sizes compile: {error:#}"));
    assert_eq!(
        final_values(&compiled, vec![("u".into(), 1.0)], &["y", "z"]),
        vec![1.0, 2.0],
        "u = 1 through sub.n takes the then-branch"
    );
}

#[test]
fn a_record_variable_does_not_decide_branches_of_different_sizes() {
    let Err(error) = compile(&member_sizes("R r(x = 1);", "r.x"), "MemberSizes") else {
        panic!("a record variable's binding is not a translation-time value");
    };
    assert!(format!("{error:#}").contains("mismatched equation counts"));
}

#[test]
fn a_parameter_of_a_submodel_still_decides_branches_at_translation() {
    let compiled = compile(&member_sizes("Sub sub;", "sub.p"), "MemberSizes")
        .unwrap_or_else(|error| panic!("a parameter member selects: {error:#}"));
    assert_eq!(
        final_values(&compiled, Vec::new(), &["y", "z"]),
        vec![1.0, 2.0]
    );
}

#[test]
fn a_member_of_a_parameter_record_still_decides_branches_at_translation() {
    let compiled = compile(
        &member_sizes("parameter R pr(x = 1);", "pr.x"),
        "MemberSizes",
    )
    .unwrap_or_else(|error| panic!("a parameter record's member selects: {error:#}"));
    assert_eq!(
        final_values(&compiled, Vec::new(), &["y", "z"]),
        vec![1.0, 2.0]
    );
}

#[test]
fn a_parameter_of_a_submodel_selects_branches_that_connect() {
    // Connections under an if-equation need its condition known at
    // translation; a parameter member of a submodel is, so the connects are
    // kept. The branches differ in length (2 connects against 1 array
    // equation) and balance either way.
    let source = "model ConnectBranches
  connector RealOutput = output Real;
  connector RealInput = input Real;
  block Source
    RealOutput y;
  equation
    y = 3;
  end Source;
  block Sink
    RealInput u;
  end Sink;
  model Sub
    parameter Real p = 1;
  end Sub;
  Sub sub;
  Source a, c;
  Sink b, d;
equation
  if sub.p > 0.5 then
    connect(a.y, b.u);
    connect(c.y, d.u);
  else
    {b.u, d.u} = {0, 0};
  end if;
end ConnectBranches;
";
    let compiled = compile(source, "ConnectBranches")
        .unwrap_or_else(|error| panic!("a parameter member decides the connects: {error:#}"));
    assert_eq!(
        final_values(&compiled, Vec::new(), &["b.u", "d.u"]),
        vec![3.0, 3.0]
    );
}
