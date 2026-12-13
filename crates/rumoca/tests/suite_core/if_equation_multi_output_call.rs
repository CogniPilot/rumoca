//! MLS 3.7 §8.3.4, §8.4 and §12.4.3: an if-equation branch may hold a
//! multi-output call `(a, b) = f(x)`. It counts as one equation per output,
//! so it balances a branch of scalar equations; each branch keeps its
//! equations whole, and the call runs only while its branch is active
//! (#1017). Every simulated value is also OpenModelica's.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"package T
  function pair
    input Real x;
    output Real a, b;
  algorithm
    a := x + 1;
    b := x + 2;
  end pair;
  function guarded
    input Real x;
    output Real a, b;
  algorithm
    assert(x > 0, "the inactive branch's call was evaluated");
    a := 1 / x;
    b := 2 / x;
  end guarded;
  model ThenCall
    Real u = if time < 0.5 then 0 else 1;
    Real a, b;
  equation
    if u > 0.5 then
      (a, b) = pair(0);
    else
      a = 0;
      b = 0;
    end if;
  end ThenCall;
  model ElseCall
    Real u = if time < 0.5 then 0 else 1;
    Real a, b;
  equation
    if u > 0.5 then
      a = 0;
      b = 0;
    else
      (a, b) = pair(1);
    end if;
  end ElseCall;
  model BranchOnly
    Real x = time - 0.5;
    Real a, b;
  equation
    if x > 0 then
      (a, b) = guarded(x);
    else
      a = 0;
      b = 0;
    end if;
  end BranchOnly;
  model Unbalanced
    Real u = if time < 0.5 then 0 else 1;
    Real a, b;
  equation
    if u > 0.5 then
      (a, b) = pair(0);
    else
      a = 0;
    end if;
    b = 1;
  end Unbalanced;
  function split
    input Real x;
    output Real a;
    output Real v[2];
  algorithm
    a := x + 1;
    v := {x + 2, x + 3};
  end split;
  model ScalarAndVector
    Real u = if time < 0.5 then 0 else 1;
    Real a;
    Real v[2];
  equation
    if u > 0.5 then
      (a, v) = split(0);
    else
      a = 0;
      v = {5, 6};
    end if;
  end ScalarAndVector;
  function counted
    input Real x;
    output Integer n;
    output Real y;
  algorithm
    n := 1;
    y := x + 1;
  end counted;
  model MixedTypes
    Real u = if time < 0.5 then 0 else 1;
    Integer n;
    Real y;
  equation
    if u > 0.5 then
      (n, y) = counted(0);
    else
      n = 0;
      y = 0;
    end if;
  end MixedTypes;
  model PlainSplit
    Real a;
    Real v[2];
  equation
    (a, v) = split(time);
  end PlainSplit;
  model OversizedValue
    parameter Integer n = 3;
    Real u = if time < 0.5 then 0 else 1;
    Real a;
    Real v[2];
  equation
    if u > 0.5 then
      (a, v) = split(0);
    else
      a = 0;
      v = fill(5.0, n);
    end if;
  end OversizedValue;
  function splitEmpty
    input Real x;
    output Real a;
    output Real v[0];
  algorithm
    a := x + 1;
    v := fill(0.0, 0);
  end splitEmpty;
  model EmptyReceiver
    Real u = if time < 0.5 then 0 else 1;
    Real a;
    Real v[0];
  equation
    if u > 0.5 then
      (a, v) = splitEmpty(0);
    else
      a = 0;
      v = fill(0.0, 0);
    end if;
  end EmptyReceiver;
end T;
"#;

fn compile(model: &str) -> Result<rumoca::CompilationResult, String> {
    Compiler::new()
        .model(&format!("T.{model}"))
        .compile_str(SOURCE, "T.mo")
        .map_err(|error| format!("{error:?}"))
}

/// The values of `names` at time `t` in a run of `T.<model>` to t = 1.
fn values_at(model: &str, t: f64, names: &[&str]) -> Vec<f64> {
    let compiled = compile(model).unwrap_or_else(|error| panic!("{model} compiles: {error}"));
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            dt: Some(0.05),
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("{model} simulates: {error:?}"));
    let row = result
        .times
        .iter()
        .position(|time| (time - t).abs() < 1e-9)
        .unwrap_or_else(|| panic!("{model} has a sample at t = {t}: {:?}", result.times));
    names
        .iter()
        .map(|name| {
            let column = result
                .names
                .iter()
                .position(|recorded| recorded == name)
                .unwrap_or_else(|| panic!("{model} records {name}"));
            result.data[column][row]
        })
        .collect()
}

#[test]
fn a_multi_output_call_balances_a_branch_of_scalar_equations() {
    assert_eq!(values_at("ThenCall", 0.25, &["a", "b"]), [0.0, 0.0]);
    assert_eq!(values_at("ThenCall", 0.75, &["a", "b"]), [1.0, 2.0]);
    assert_eq!(values_at("ElseCall", 0.25, &["a", "b"]), [2.0, 3.0]);
    assert_eq!(values_at("ElseCall", 0.75, &["a", "b"]), [0.0, 0.0]);
}

#[test]
fn the_call_runs_only_while_its_branch_is_active() {
    // `guarded` asserts x > 0: evaluated in the else branch, the run fails.
    assert_eq!(values_at("BranchOnly", 0.25, &["a", "b"]), [0.0, 0.0]);
    assert_eq!(values_at("BranchOnly", 1.0, &["a", "b"]), [2.0, 4.0]);
}

#[test]
fn branches_that_define_different_counts_are_still_refused() {
    // MLS 3.7 §8.3.4: with a non-parameter condition, every branch has the
    // same number of equations after scalar expansion. (OpenModelica's
    // checkModel accepts this one, counting by the then branch.)
    let error = compile("Unbalanced")
        .err()
        .map(|error| error.contains("EF004"));
    assert_eq!(error, Some(true), "two outputs against one scalar equation");
}

#[test]
fn each_branch_call_is_one_call_site_for_all_its_receivers() {
    // Every receiver reads one packed selected arm: one call site in the
    // lowered residual, as for a plain `(a, b) = f(x)`, whatever the
    // receivers' shapes.
    for model in ["PlainSplit", "ThenCall", "ScalarAndVector"] {
        let compiled = compile(model).unwrap_or_else(|error| panic!("{error}"));
        let lowered = rumoca_sim::lower_dae_for_simulation(
            &compiled.dae,
            &SimOptions {
                t_end: 0.0,
                ..SimOptions::default()
            },
        )
        .unwrap_or_else(|error| panic!("{model} lowers: {error:?}"));
        let residual = serde_json::to_string(&lowered.problem.continuous.residual)
            .expect("the lowered residual serializes");
        // (The selected arm's condition region observes `u > 0.5` with a
        // conditional of its own, so conditionals are not counted here.)
        assert_eq!(
            residual.matches("\"PureCall\"").count(),
            1,
            "{model}: one call site for every receiver"
        );
    }
}

#[test]
fn a_scalar_and_a_vector_receiver_keep_their_shapes() {
    // One selected arm packs a's scalar and v's two elements; each receiver
    // reads its own back (OpenModelica: 0, 5, 6 then 1, 2, 3).
    assert_eq!(
        values_at("ScalarAndVector", 0.25, &["a", "v[1]", "v[2]"]),
        [0.0, 5.0, 6.0]
    );
    assert_eq!(
        values_at("ScalarAndVector", 0.75, &["a", "v[1]", "v[2]"]),
        [1.0, 2.0, 3.0]
    );
}

#[test]
fn receivers_of_different_scalar_types_are_refused_not_coerced() {
    // The packed selection holds Real scalars only; an Integer receiver is
    // refused before anything is constructed.
    let error = compile("MixedTypes").expect_err("an Integer receiver is refused");
    assert!(
        error.contains("can only select Real receivers"),
        "refused by the packed selection's eligibility: {error}"
    );
}

#[test]
fn a_branch_value_of_another_shape_is_refused_not_truncated() {
    // v is Real[2], so fill(5.0, n) with n = 3 in the else branch is refused
    // rather than packed as its first two elements. The type check refuses
    // it (as it does a literal {5, 6, 7}); the DAE analysis also checks every
    // branch value's shape before packing.
    let error = compile("OversizedValue").expect_err("a Real[3] value for v is refused");
    assert!(
        !error.contains("panicked"),
        "refused with a diagnostic, not a crash: {error}"
    );
    assert!(
        error.contains("array dimension mismatch: expected `[2]`, found `[3]`"),
        "refused for the value's shape: {error}"
    );
}

#[test]
fn an_empty_receiver_is_refused_explicitly() {
    let error = compile("EmptyReceiver").expect_err("an empty receiver is refused");
    assert!(
        error.contains("cannot yet select the empty receiver"),
        "refused at analysis with its reason: {error}"
    );
}
