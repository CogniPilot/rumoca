//! A model algorithm that is one tuple call receiving a continuous and a
//! discrete value means the multi-output equation with the same receivers
//! (MLS 3.7 §11.1, §12.4.3). The values are OpenModelica's at t = 1.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

fn simulate(source: &str) -> rumoca_sim::SimResult {
    let compiled = Compiler::new()
        .model("M")
        .compile_str(source, "M.mo")
        .unwrap_or_else(|error| panic!("the model compiles: {error:?}"));
    simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            dt: Some(0.25),
            ..SimOptions::default()
        },
    )
    .expect("the model simulates")
}

fn final_values(source: &str, names: &[&str]) -> Vec<f64> {
    let compiled = Compiler::new()
        .model("M")
        .compile_str(source, "M.mo")
        .unwrap_or_else(|error| panic!("the model compiles: {error:?}"));
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .expect("the model simulates");
    names
        .iter()
        .map(|name| {
            let column = result
                .names
                .iter()
                .position(|candidate| candidate == name)
                .unwrap_or_else(|| panic!("no column {name} in {:?}", result.names));
            *result.data[column].last().expect("a sample")
        })
        .collect()
}

#[test]
fn a_tuple_call_receiving_a_real_and_an_integer() {
    let source = "model M
  function g
    input Real t;
    output Real y;
    output Integer n;
  algorithm
    y := t;
    n := 3;
  end g;
  Real y;
  Integer n;
algorithm
  (y, n) := g(time);
end M;";
    assert_eq!(final_values(source, &["y", "n"]), [1.0, 3.0]);
}

#[test]
fn a_tuple_call_receiving_an_array_and_an_integer() {
    let source = "model M
  function f
    input Real x0[:];
    input Real t;
    output Real x[size(x0, 1)];
    output Integer n;
  algorithm
    x := x0 * t;
    n := size(x0, 1);
  end f;
  Real x[2];
  Integer n;
algorithm
  (x, n) := f({1.0, 2.0}, time);
end M;";
    assert_eq!(
        final_values(source, &["x[1]", "x[2]", "n"]),
        [1.0, 2.0, 2.0]
    );
}

/// The Integer receiver changes inside the interval: the call is evaluated
/// where the equation would be, so `n` follows `t` as OpenModelica gives it
/// (1 at t = 0.25, 2 at t = 1), not only at the start.
#[test]
fn a_tuple_call_whose_integer_receiver_changes_with_time() {
    let source = "model M
  function g
    input Real t;
    output Real y;
    output Integer n;
  algorithm
    y := t;
    n := if t > 0.5 then 2 else 1;
  end g;
  Real y;
  Integer n;
algorithm
  (y, n) := g(time);
end M;";
    let result = simulate(source);
    let at = |name: &str, time: f64| {
        let column = result
            .names
            .iter()
            .position(|candidate| candidate == name)
            .unwrap_or_else(|| panic!("no column {name} in {:?}", result.names));
        let sample = result
            .times
            .iter()
            .position(|t| (t - time).abs() < 1e-9)
            .unwrap_or_else(|| panic!("no sample at {time} in {:?}", result.times));
        result.data[column][sample]
    };
    assert_eq!([at("y", 0.25), at("n", 0.25)], [0.25, 1.0]);
    assert_eq!([at("y", 1.0), at("n", 1.0)], [1.0, 2.0]);
}

/// The relation inside the called function drives only the Real receiver:
/// the algorithm form follows it as OpenModelica does (y = t up to 0.5, then
/// 2t), so the relation is evaluated where the call is.
#[test]
fn a_tuple_call_whose_relation_drives_the_real_receiver() {
    let source = "model M
  function g
    input Real t;
    output Real y;
    output Integer n;
  algorithm
    y := if t > 0.5 then 2*t else t;
    n := 3;
  end g;
  Real y;
  Integer n;
algorithm
  (y, n) := g(time);
end M;";
    let result = simulate(source);
    let at = |name: &str, time: f64| {
        let column = result
            .names
            .iter()
            .position(|candidate| candidate == name)
            .unwrap_or_else(|| panic!("no column {name} in {:?}", result.names));
        let sample = result
            .times
            .iter()
            .position(|t| (t - time).abs() < 1e-9)
            .unwrap_or_else(|| panic!("no sample at {time} in {:?}", result.times));
        result.data[column][sample]
    };
    assert_eq!([at("y", 0.25), at("n", 0.25)], [0.25, 3.0]);
    assert!((at("y", 1.0) - 2.0).abs() < 1e-9, "y(1) = {}", at("y", 1.0));
    assert_eq!(at("n", 1.0), 3.0);
}

const RECORD_CALLS: &str = "
model M
  record R
    Real a;
    Real b;
    Real c;
    Real d;
  end R;
  function seed
    input Real t;
    output R r;
  algorithm
    r.a := t + 1;
    r.b := 20;
    r.c := 30;
    r.d := 4*t;
  end seed;
  function pair
    input Real u;
    output Real v;
    output Real w;
  algorithm
    v := 3*u;
    w := u+5;
  end pair;
  R r;
  Real y;
algorithm
  r := seed(time);
  (r.b, r.c) := pair(r.a);
  y := r.a + r.b + r.c + r.d;
end M;";

#[test]
fn record_call_and_later_tuple_call_own_disjoint_final_fields() {
    assert_eq!(
        final_values(RECORD_CALLS, &["r.a", "r.b", "r.c", "r.d", "y"]),
        [2.0, 6.0, 7.0, 4.0, 19.0]
    );
}

#[test]
fn an_intermediate_record_field_must_not_be_replaced_by_its_final_value() {
    let source = RECORD_CALLS.replace("pair(r.a)", "pair(r.b)");
    let failure = Compiler::new()
        .model("M")
        .compile_str(&source, "M.mo")
        .expect_err("the intermediate value needs sequential lowering");
    assert!(format!("{failure:?}").contains("ED013"), "{failure:?}");
}

#[test]
fn surviving_fields_share_one_checked_record_call() {
    use rumoca_ir_dae::ExpressionOperation::{Call, Field};

    let compiled = Compiler::new()
        .model("M")
        .compile_str(RECORD_CALLS, "M.mo")
        .unwrap();
    compiled.dae.inspect(|view| {
        let bases = (0..view.expression_count())
            .filter_map(|index| view.expression(view.expression_id(index)?))
            .filter(|node| node.function_scope().is_none())
            .filter_map(|node| match node.operation() {
                Field { base, .. } if matches!(view.expression(base)?.operation(), Call { .. }) => {
                    Some(base)
                }
                _ => None,
            })
            .collect::<Vec<_>>();
        assert_eq!(bases.len(), 2, "only a and d survive the later call");
        assert_eq!(bases[0], bases[1]);
    });
}
