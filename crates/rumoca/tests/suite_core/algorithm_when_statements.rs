//! Unclocked `when` statements in model algorithm sections (MLS 3.7 §11.2.7,
//! §8.3.5, §11.1.2; SPEC_0040 DAE-C25).
//!
//! An algorithm section runs its statements in order every time it runs; a
//! `when` statement assigns only at the instant its condition rises, and a
//! later statement overrides an earlier one. These shapes are pervasive in
//! the MSL (`Modelica.Blocks.Sources.RadioButtonSource` resets on the vector
//! `pre(reset)` it assigns just before its `when`).

use rumoca::Compiler;
use rumoca_sim::{SimOptions, SimResult, simulate_dae_with_diagnostics};

fn simulate(model: &str, source: &str) -> Result<SimResult, String> {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(source, &format!("{model}.mo"))
        .map_err(|error| format!("{error:?}"))?;
    simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .map_err(|error| format!("{error:?}"))
}

/// The value of `name` at the last sample at or before `time`.
fn value_at(result: &SimResult, name: &str, time: f64) -> f64 {
    let column = result
        .names
        .iter()
        .position(|candidate| candidate == name)
        .unwrap_or_else(|| panic!("{name} is recorded"));
    let sample = result
        .times
        .iter()
        .rposition(|sample| *sample <= time)
        .expect("a sample precedes the probe");
    result.data[column][sample]
}

#[test]
fn a_counter_increments_once_per_rising_condition() {
    let source = r#"
model Counter
  Integer n(start = 0, fixed = true);
algorithm
  when {time > 0.25, time > 0.5} then
    n := pre(n) + 1;
  end when;
end Counter;
"#;
    let result = simulate("Counter", source).expect("Counter simulates");
    assert_eq!(value_at(&result, "n", 0.2), 0.0);
    assert_eq!(value_at(&result, "n", 0.4), 1.0);
    assert_eq!(value_at(&result, "n", 0.9), 2.0);
}

#[test]
fn a_when_condition_reads_the_value_an_earlier_statement_assigned() {
    let source = r#"
model ResetButton
  Boolean reset[1] = {time > 0.5};
  Boolean pre_reset[1];
  Boolean on(start = false, fixed = true);
initial equation
  pre(pre_reset) = {false};
algorithm
  pre_reset := pre(reset);
  when pre_reset then
    on := false;
  end when;
  when time > 0.25 then
    on := true;
  end when;
end ResetButton;
"#;
    let result = simulate("ResetButton", source).expect("ResetButton simulates");
    assert_eq!(value_at(&result, "on", 0.2), 0.0);
    assert_eq!(value_at(&result, "on", 0.4), 1.0);
    assert_eq!(value_at(&result, "pre_reset[1]", 0.9), 1.0);
    assert_eq!(value_at(&result, "on", 0.9), 0.0);
}

#[test]
fn a_later_when_statement_overrides_an_earlier_one_at_the_same_instant() {
    let source = r#"
model LaterWins
  Boolean on(start = false, fixed = true);
algorithm
  when time > 0.5 then
    on := false;
  end when;
  when time > 0.5 then
    on := true;
  end when;
end LaterWins;
"#;
    let result = simulate("LaterWins", source).expect("LaterWins simulates");
    assert_eq!(value_at(&result, "on", 0.4), 0.0);
    assert_eq!(value_at(&result, "on", 0.9), 1.0);
}

#[test]
fn a_continuous_assignment_and_an_event_section_share_one_algorithm() {
    let source = r#"
model Mixed
  Real x(start = 0, fixed = true);
  Real y;
  Integer n(start = 0, fixed = true);
equation
  der(x) = 1;
algorithm
  y := 2*x;
  when y > 0.6 then
    n := pre(n) + 1;
  end when;
end Mixed;
"#;
    let result = simulate("Mixed", source).expect("Mixed simulates");
    let y = value_at(&result, "y", 0.5);
    assert!((y - 1.0).abs() < 1e-6, "y(0.5) = {y}");
    assert_eq!(value_at(&result, "n", 0.25), 0.0);
    assert_eq!(value_at(&result, "n", 0.9), 1.0);
}

/// Simultaneous statements that write different targets each define their
/// own: the first keeps `n`, the later one overrides `b` (MLS 3.7 §11.1.2).
#[test]
fn simultaneous_statements_writing_disjoint_targets_each_define_them() {
    let source = r#"
model Disjoint
  Boolean b(start = false, fixed = true);
  Integer n(start = 0, fixed = true);
algorithm
  when time > 0.5 then
    n := pre(n) + 1;
    b := true;
  end when;
  when time > 0.5 then
    b := false;
  end when;
end Disjoint;
"#;
    let result = simulate("Disjoint", source).expect("Disjoint simulates");
    assert_eq!(value_at(&result, "n", 0.4), 0.0);
    assert_eq!(value_at(&result, "n", 0.9), 1.0);
    assert_eq!(value_at(&result, "b", 0.9), 0.0);
}

#[test]
fn sampled_component_instances_keep_their_own_event_updates() {
    let compiled = Compiler::new()
        .model("SampledCounters.Network")
        .compile_str(
            include_str!("../fixtures/solve/SampledCounters.mo"),
            "SampledCounters.mo",
        )
        .unwrap();
    compiled
        .dae
        .inspect(|view| assert_eq!(view.model_event_transaction_count(), 2));
    for execution_policy in [
        rumoca_solver::SimExecutionPolicy::Interpreter,
        rumoca_solver::SimExecutionPolicy::Auto,
    ] {
        let result = simulate_dae_with_diagnostics(
            &compiled.dae,
            &SimOptions {
                t_end: 30.0,
                dt: Some(5.0),
                solver_mode: rumoca_sim::SimSolverMode::RkLike,
                execution_policy,
                ..Default::default()
            },
        )
        .unwrap();
        assert_eq!(value_at(&result, "first.state", 30.0), 3.0);
        assert_eq!(value_at(&result, "second.state", 30.0), 3.0);
        assert_eq!(value_at(&result, "aliasState", 30.0), 3.0);
        assert_eq!(value_at(&result, "first.timer", 30.0), 30.0);
        assert_eq!(value_at(&result, "second.timer", 30.0), 30.0);
    }
}

#[test]
fn a_mixed_loop_updates_the_scalar_before_the_next_element() {
    let source = r#"
model SplitWord
  parameter Integer width = 4;
  Integer bits[width](each start=0, each fixed=true);
  Integer word(start=0, fixed=true);
algorithm
  when time >= 0.25 then
    word := 13;
    for i in 1:width loop
      bits[i] := mod(word, 2);
      word := div(word, 2);
    end for;
  end when;
end SplitWord;
"#;
    let result = simulate("SplitWord", source).expect("the event has one ordered assignment list");
    for (i, value) in [1.0, 0.0, 1.0, 1.0].into_iter().enumerate() {
        let name = format!("bits[{}]", i + 1);
        assert_eq!(value_at(&result, &name, 0.0), 0.0);
        assert_eq!(value_at(&result, &name, 1.0), value);
    }
    assert_eq!(value_at(&result, "word", 1.0), 0.0);
}
