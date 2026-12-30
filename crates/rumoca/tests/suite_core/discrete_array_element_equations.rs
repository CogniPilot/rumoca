//! An array equation is its element equations (MLS 3.7 §10.6.1). A slice
//! over a component array, `split.set = fill(inPort.set, n)` in
//! `Modelica.StateGraph.Parallel`, flattens to `{split[1].set, ...} = e`;
//! each discrete-valued element is defined by its own element equation
//! `split[i].set = e[i]`.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, lower_dae_for_simulation, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"
connector C
  output Boolean set;
  output Integer k;
end C;
model Split
  parameter Integer n = 3;
  C split[n];
  Boolean inSet = time > 0.5;
equation
  split.set = fill(inSet, n);
  split.k = {1, 2, 3}*(if inSet then 2 else 1);
end Split;
"#;

#[test]
fn a_discrete_component_array_slice_equation_defines_each_element() {
    let compiled = Compiler::new()
        .model("Split")
        .compile_str(SOURCE, "Split.mo")
        .unwrap_or_else(|error| panic!("Split compiles: {error:?}"));
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("Split simulates: {error}"));
    let last = |name: &str| {
        let index = result
            .names
            .iter()
            .position(|candidate| candidate == name)
            .unwrap_or_else(|| panic!("{name} is recorded"));
        *result.data[index].last().expect("samples")
    };
    for element in 1..=3 {
        assert_eq!(last(&format!("split[{element}].set")), 1.0);
        assert_eq!(last(&format!("split[{element}].k")), 2.0 * element as f64);
    }
}

/// A for-equation over the fields of a component array
/// (`inPort[i].occupied = if i == 1 then localActive else ...` in
/// `Modelica.StateGraph.Step`) materializes one discrete-value assignment per
/// element field; those rows are the definitions, and the loop template that
/// groups them names no declared coordinate of its own.
const FIELD_LOOP: &str = r#"
connector In
  output Boolean occupied;
  input Boolean set;
end In;
model StepLike
  parameter Integer nIn = 2;
  In inPort[nIn];
  Boolean localActive = time > 0.5;
equation
  for i in 1:nIn loop
    inPort[i].occupied = if i == 1 then localActive else inPort[i-1].occupied or inPort[i-1].set;
  end for;
end StepLike;
model FieldLoop
  StepLike s(nIn = 2);
  StepLike single(nIn = 1);
equation
  s.inPort[1].set = time > 0.2;
  s.inPort[2].set = time > 0.8;
  single.inPort[1].set = time > 0.7;
end FieldLoop;
"#;

#[test]
fn a_for_equation_over_component_array_fields_defines_each_field() {
    let compiled = Compiler::new()
        .model("FieldLoop")
        .compile_str(FIELD_LOOP, "FieldLoop.mo")
        .unwrap_or_else(|error| panic!("FieldLoop compiles: {error:?}"));
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("FieldLoop simulates: {error}"));
    let at = |name: &str, sample: usize| {
        let index = result
            .names
            .iter()
            .position(|candidate| candidate == name)
            .unwrap_or_else(|| panic!("{name} is recorded"));
        result.data[index][sample]
    };
    let last = result.times.len() - 1;
    // s.inPort[2].occupied = s.inPort[1].occupied or s.inPort[1].set.
    assert_eq!(at("s.inPort[2].occupied", 0), 0.0);
    assert_eq!(at("s.inPort[2].occupied", last), 1.0);
    assert_eq!(at("single.inPort[1].occupied", last), 1.0);
}

#[test]
fn explicit_discrete_vectors_keep_their_distinct_element_expressions() {
    let source = r#"
model Bus
  type L = enumeration(low, high, floating);
  L pins[2];
  Integer digits[3];
  Boolean enabled[2];
equation
  pins = {if time < 0.25 then L.low elseif time < 0.75 then L.high else L.floating,
          if time < 0.5 then L.low else L.high};
  digits = {10, 20, if pins[1] == L.floating then 30 else 40};
  for i in 1:2 loop
    enabled[i] = pins[i] == L.high;
  end for;
end Bus;
"#;
    let model = Compiler::new()
        .model("Bus")
        .compile_str(source, "Bus.mo")
        .unwrap();
    assert_eq!(
        model.flat.structured_equations.len(),
        1,
        "only the for-loop"
    );
    let result = simulate_dae_with_diagnostics(
        &model.dae,
        &SimOptions {
            t_end: 1.0,
            dt: Some(0.125),
            ..SimOptions::default()
        },
    )
    .unwrap();
    for (t, expected) in [
        (0.125, [1., 1., 40., 0., 0.]),
        (0.375, [2., 1., 40., 1., 0.]),
        (0.625, [2., 2., 40., 1., 1.]),
        (0.875, [3., 2., 30., 0., 1.]),
    ] {
        let row = result.times.iter().position(|&time| time == t).unwrap();
        for (name, value) in [
            "pins[1]",
            "pins[2]",
            "digits[3]",
            "enabled[1]",
            "enabled[2]",
        ]
        .into_iter()
        .zip(expected)
        {
            let column = result.names.iter().position(|n| n == name).unwrap();
            assert_eq!(result.data[column][row], value, "{name} at t={t}");
        }
    }
}

#[test]
fn explicit_literals_keep_their_shape_alongside_mapped_equations() {
    let source = r#"
model Aggregate
  Integer literal[3];
  Integer table[2,2];
  Integer seq[4];
  Integer copy[4];
  Integer filled[6];
  Real live[2];
equation
  literal = array(10, 20, 10);
  table = [1, 2; 3, 9];
  seq = {i for i in 1:4};
  copy = seq;
  filled = fill(if time < 0.25 then 1 else 2, 6);
  live = {time, 2 * time};
end Aggregate;
"#;
    let model = Compiler::new()
        .model("Aggregate")
        .compile_str(source, "Aggregate.mo")
        .unwrap();
    let opts = SimOptions {
        t_end: 0.5,
        dt: Some(0.125),
        ..SimOptions::default()
    };
    // The comprehension, copy, fill and continuous equation retain domains.
    assert_eq!(model.flat.structured_equations.len(), 4);
    let solved = lower_dae_for_simulation(&model.dae, &opts).unwrap();
    assert_eq!(solved.problem.discrete.structured_updates.len(), 3);
    let result = simulate_dae_with_diagnostics(&model.dae, &opts).unwrap();
    for (name, expected) in [
        ("literal[2]", 20.),
        ("literal[3]", 10.),
        ("table[1,2]", 2.),
        ("table[2,1]", 3.),
        ("table[2,2]", 9.),
        ("seq[4]", 4.),
        ("copy[4]", 4.),
        ("filled[6]", 2.),
        ("live[2]", 1.),
    ] {
        let column = result.names.iter().position(|n| n == name).unwrap();
        assert_eq!(result.data[column].last(), Some(&expected), "{name}");
    }
}
