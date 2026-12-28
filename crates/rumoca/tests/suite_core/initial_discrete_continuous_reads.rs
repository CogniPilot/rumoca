//! Discrete initial definitions that read continuous coordinates.
//!
//! MLS 3.7 §8.6 solves the initial equations together with the model
//! equations, so `pre(m) = f(x)` determines `m` from the value `x` takes in
//! that solution. Solve applies the definition after the initialization
//! projection once the definition's reads are proven independent of every
//! discrete value; a definition whose reads lead back to a discrete value has
//! no such proof and is rejected rather than iterated.

use rumoca::Compiler;

const SOURCE: &str = r#"
connector RealInput = input Real;

model ParameterThroughConnection
  parameter Integer n = 2;
  parameter Real h[n] = {0.5, 1.5};
  parameter Real l0 = 1;
  Real level(start = l0, fixed = true);
  Boolean above[n];
protected
  RealInput hIn[n] = h;
  RealInput hIn2[n];
equation
  connect(hIn, hIn2);
  der(level) = -0.1;
  for i in 1:n loop
    above[i] = level >= hIn2[i] + 0.1 or pre(above[i]) and level >= hIn2[i] - 0.1;
  end for;
initial equation
  for i in 1:n loop
    pre(above[i]) = l0 >= hIn2[i];
  end for;
end ParameterThroughConnection;

model StateRead
  Real level(start = 1, fixed = true);
  Boolean above;
equation
  der(level) = -0.1;
  above = level >= 0.6 or pre(above) and level >= 0.4;
initial equation
  pre(above) = level >= 0.5;
end StateRead;

model EnumerationRead
  type Mode = enumeration(Off, Up, On);
  Mode mode;
  Real level(start = 0, fixed = true);
initial equation
  mode = if level < 1 then Mode.Up else Mode.On;
equation
  der(level) = 1;
  when time >= 0.5 then
    mode = Mode.Off;
  end when;
end EnumerationRead;

model ReadsItsOwnValue
  Boolean b;
  Real x;
equation
  x = if b then 1 else -1;
  b = pre(b) and time < 1;
initial equation
  pre(b) = x > 0;
end ReadsItsOwnValue;

model SettledDiscreteReads
  parameter Real period = 0.5;
  discrete Integer count;
  discrete Real yMin;
  Real u;
  Real x;
initial equation
  count = integer((time + 1.2) / period);
  x = u;
  yMin = u;
equation
  u = 1 + count + time;
  der(x) = u - x;
  when time > 0.75 then
    count = pre(count) + 1;
    yMin = min(pre(yMin), u);
  end when;
end SettledDiscreteReads;

model InitialChain
  parameter Integer seed = 4;
  Integer data[2];
  discrete Real raw;
  discrete Real value;
  Real x(start=0, fixed=true);
  function sampleValues
    input Integer state[2];
    output Real draw;
    output Integer nextState[2];
  algorithm
    draw := state[1] + 2*state[2];
    nextState := state + {1,2};
  end sampleValues;
initial equation
  value = 2*raw + 1;
  raw = sampleValues(pre(data));
  pre(data) = {seed, seed + 1};
equation
  when time >= 0.5 then
    (raw,data) = sampleValues(pre(data));
    value = 2*raw + 10;
  end when;
  der(x) = value;
end InitialChain;

model BooleanBindingRead
  type Mode = enumeration(A, B, C);
  Boolean enabled = time < 0.5;
  Mode mode;
  Real y(start=0, fixed=true);
initial equation
  mode = if enabled then Mode.A else Mode.C;
equation
  der(y) = if mode == Mode.A then 1 else -1;
  when time >= 0.5 then
    mode = Mode.B;
  end when;
end BooleanBindingRead;

model ConnectedMode
  connector Inlet = input Boolean;
  connector Outlet = output Boolean;
  type Mode = enumeration(Off, On);
  block Threshold
    input Real u;
    Outlet y;
  equation
    y = u >= 0.5;
  end Threshold;
  block Source
    Threshold threshold;
    Outlet enabled;
  equation
    threshold.u = 1 - time;
    connect(threshold.y, enabled);
  end Source;
  block Latch
    Inlet signal;
    Mode mode(fixed = false);
  initial equation
    mode = if signal then Mode.On else Mode.Off;
  equation
    when time > 0.75 then
      mode = Mode.Off;
    end when;
  end Latch;
  Source source;
  Latch latch;
  Real x(start = 0, fixed = true);
equation
  connect(source.enabled, latch.signal);
  der(x) = if latch.mode == Mode.On then 1 else 0;
end ConnectedMode;
"#;

fn simulate(model: &str, t_end: f64) -> rumoca_sim::SimResult {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(SOURCE, "InitialDiscreteContinuousReads.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    rumoca_sim::simulate_dae_with_diagnostics(
        &compiled.dae,
        &rumoca_sim::SimOptions {
            t_end,
            ..Default::default()
        },
    )
    .unwrap_or_else(|error| panic!("{model} simulates: {error:?}"))
}

fn value_at(result: &rumoca_sim::SimResult, name: &str, time: f64) -> f64 {
    let column = result
        .names
        .iter()
        .position(|candidate| candidate == name)
        .unwrap_or_else(|| panic!("{name} in {:?}", result.names));
    let row = result
        .times
        .iter()
        .rposition(|t| *t <= time)
        .expect("a sample at or before the time");
    result.data[column][row]
}

#[test]
fn initial_pre_definition_reads_a_connected_parameter_value() {
    let result = simulate("ParameterThroughConnection", 10.0);
    // above[1] starts true (1 >= 0.5) and holds through the hysteresis band
    // until level falls below 0.4 at t = 6; above[2] starts and stays false.
    assert_eq!(value_at(&result, "above[1]", 0.0), 1.0);
    assert_eq!(value_at(&result, "above[2]", 0.0), 0.0);
    assert_eq!(value_at(&result, "above[1]", 5.5), 1.0);
    assert_eq!(value_at(&result, "above[1]", 6.5), 0.0);
    assert_eq!(value_at(&result, "above[2]", 9.0), 0.0);
}

#[test]
fn initial_pre_definition_reads_the_initialized_state() {
    let result = simulate("StateRead", 10.0);
    assert_eq!(value_at(&result, "above", 0.0), 1.0);
    assert_eq!(value_at(&result, "above", 5.5), 1.0);
    assert_eq!(value_at(&result, "above", 6.5), 0.0);
}

#[test]
fn initial_discrete_definition_reads_enumeration_literals_and_a_state() {
    let result = simulate("EnumerationRead", 1.0);
    assert_eq!(value_at(&result, "mode", 0.0), 2.0);
    assert_eq!(value_at(&result, "mode", 0.75), 1.0);
}

#[test]
fn discrete_definitions_follow_values_in_reverse_declaration_order() {
    let result = simulate("InitialChain", 1.0);
    // The initial state [4, 5] gives raw = 4 + 2*5. The event still owns
    // both the subsequent draw and its different transform.
    assert_eq!(value_at(&result, "raw", 0.0), 14.0);
    assert_eq!(value_at(&result, "value", 0.0), 29.0);
    assert_eq!(value_at(&result, "value", 0.75), 38.0);
}

#[test]
fn a_boolean_binding_can_supply_a_discrete_initial_condition() {
    let result = simulate("BooleanBindingRead", 1.0);
    assert_eq!(value_at(&result, "mode", 0.0), 1.0);
    assert_eq!(value_at(&result, "mode", 0.75), 2.0);
}

#[test]
fn a_connected_boolean_equation_supplies_the_initial_mode_only() {
    let result = simulate("ConnectedMode", 1.0);
    assert_eq!(value_at(&result, "latch.mode", 0.0), 2.0);
    // The source crosses its threshold before the latch changes mode.
    assert_eq!(value_at(&result, "latch.signal", 0.625), 0.0);
    assert_eq!(value_at(&result, "latch.mode", 0.625), 2.0);
    assert_eq!(value_at(&result, "latch.mode", 1.0), 1.0);
    assert!((value_at(&result, "x", 1.0) - 0.75).abs() < 1e-8);
}

#[test]
fn a_previous_value_is_not_a_current_equation() {
    let source = SOURCE.replace("if signal then", "if pre(signal) then");
    let result = Compiler::new()
        .model("ConnectedMode")
        .compile_str(&source, "PreviousMode.mo");
    assert!(
        result.is_err(),
        "the source defines only the current signal"
    );
}

#[test]
fn initial_pre_definition_that_reads_its_own_value_is_rejected() {
    let compiled = Compiler::new()
        .model("ReadsItsOwnValue")
        .compile_str(SOURCE, "InitialDiscreteContinuousReads.mo")
        .expect("the DAE accepts the definition; Solve proves its order");
    let error = rumoca_sim::simulate_dae_with_diagnostics(
        &compiled.dae,
        &rumoca_sim::SimOptions {
            t_end: 2.0,
            ..Default::default()
        },
    )
    .expect_err("a definition that reads its own value has no proven order");
    let message = format!("{error:?}");
    assert!(
        message.contains("not proven independent of discrete values"),
        "{message}"
    );
}

/// `count` is defined from `time` and a parameter, so it is settled before the
/// projection: the state row `x = u` and the discrete Real definition
/// `yMin = u` read it through `u` as a known value.
#[test]
fn initial_rows_read_a_discrete_settled_before_the_projection() {
    let result = simulate("SettledDiscreteReads", 1.0);
    assert_eq!(value_at(&result, "count", 0.0), 2.0);
    assert_eq!(value_at(&result, "x", 0.0), 3.0);
    assert_eq!(value_at(&result, "yMin", 0.0), 3.0);
    assert_eq!(value_at(&result, "count", 1.0), 3.0);
    assert_eq!(value_at(&result, "yMin", 1.0), 3.0);
}
