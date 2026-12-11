//! A live session yields at points the caller picks, between its own steps.
//! When a root's location window holds the yield, the session decides by the
//! indicators at the yield whether the switch is before, at or after it
//! (MLS §3.7.2, §8.5): a switch reached exactly at the yield is applied there,
//! and one just after it is served after the yield, whatever the location
//! tolerance and the horizon.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, SimulationSession};

/// `k` and the time of its last change, at t = 0.05 i, i = 0..=20, from a
/// live session with horizon `t_end`.
fn trace(model: &str, source: &str, t_end: f64) -> Vec<(f64, f64, f64)> {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(source, &format!("{model}.mo"))
        .unwrap_or_else(|error| panic!("{model} compiles: {error:#}"));
    let mut session = SimulationSession::new(
        &compiled.dae,
        SimOptions {
            t_end,
            ..SimOptions::default()
        },
    )
    .unwrap();
    let read = |session: &SimulationSession, name: &str| session.get(name).unwrap().unwrap();
    let mut trace = vec![(0.0, read(&session, "k"), read(&session, "changed"))];
    for i in 1..=20 {
        let t = 0.05 * i as f64;
        session.advance_to(t).unwrap();
        trace.push((t, read(&session, "k"), read(&session, "changed")));
    }
    trace
}

fn source(model: &str, ratio: &str) -> String {
    format!(
        "model {model}
  Real x(start = 0, fixed = true);
  Integer k;
  discrete Real changed(start = -1, fixed = true);
equation
  der(x) = 1;
  k = integer({ratio});
  when change(k) then
    changed = time;
  end when;
end {model};"
    )
}

fn assert_exact(model: &str, trace: &[(f64, f64, f64)], step: impl Fn(f64) -> f64) {
    let wrong = trace
        .iter()
        .filter(|(t, k, _)| *k != step(*t))
        .map(|(t, k, _)| format!("t = {t:?}: {k}, exact {}", step(*t)))
        .collect::<Vec<_>>();
    assert!(wrong.is_empty(), "{model}:\n{}", wrong.join("\n"));
}

#[test]
fn a_rising_floor_switches_at_the_yield_it_reaches_exactly() {
    let model = "RisingAtYield";
    let rows = trace(model, &source(model, "10 * time + 0.5"), 1.0);
    assert_exact(model, &rows, |t| (10.0 * t + 0.5).floor());
    // Every yield t = 0.05 (2 i + 1) is a switch, applied at the yield itself.
    for (t, _, changed) in rows.iter().skip(1).step_by(2) {
        assert_eq!(changed, t, "{model}: the event at the yield {t:?}");
    }
}

#[test]
fn a_falling_floor_keeps_its_value_at_the_yield_and_switches_after_it() {
    let model = "FallingAtYield";
    let rows = trace(model, &source(model, "10.5 - 10 * time"), 1.0);
    assert_exact(model, &rows, |t| (10.5 - 10.0 * t).floor());
    // The switch at ratio n comes just after the yield where the ratio is n.
    for pair in rows.windows(2).skip(1).step_by(2) {
        let [(at, _, _), (_, _, changed)] = pair else {
            unreachable!()
        };
        assert!(
            *changed > *at,
            "{model}: the switch after {at:?} is at {changed:?}"
        );
    }
}

/// The location tolerance grows with the horizon; the decision at the yield
/// does not depend on it.
#[test]
fn the_switch_at_a_yield_does_not_depend_on_the_horizon() {
    let model = "LongHorizon";
    let rows = trace(model, &source(model, "10 * time + 0.5"), 10.0);
    assert_exact(model, &rows, |t| (10.0 * t + 0.5).floor());
}

/// A state event that is not a quotient, landing on a yield: its value at the
/// yield agrees with the state the session reports there.
#[test]
fn a_state_relation_at_a_yield_agrees_with_the_state_there() {
    let source = "model StateAtYield
  Real x(start = 0, fixed = true);
  Boolean reached;
equation
  der(x) = 1;
  reached = x >= 0.15;
end StateAtYield;";
    let compiled = Compiler::new()
        .model("StateAtYield")
        .compile_str(source, "StateAtYield.mo")
        .unwrap();
    let mut session = SimulationSession::new(
        &compiled.dae,
        SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .unwrap();
    for i in 1..=20 {
        session.advance_to(0.05 * i as f64).unwrap();
        let x = session.get("x").unwrap().unwrap();
        let reached = session.get("reached").unwrap().unwrap();
        assert_eq!(reached == 1.0, x >= 0.15, "at x = {x:?}");
    }
}

/// `div` truncates: a rising ratio below zero keeps its value at the integer
/// it reaches exactly, and zero is no switch.
#[test]
fn a_truncated_quotient_takes_its_exact_value_at_each_yield() {
    let source = "model DivAtYield
  Real x(start = 0, fixed = true);
  Real q;
equation
  der(x) = 1;
  q = div(10 * time - 4.5, 1.0);
end DivAtYield;";
    let compiled = Compiler::new()
        .model("DivAtYield")
        .compile_str(source, "DivAtYield.mo")
        .unwrap();
    let mut session = SimulationSession::new(
        &compiled.dae,
        SimOptions {
            t_end: 1.0,
            ..SimOptions::default()
        },
    )
    .unwrap();
    let mut wrong = Vec::new();
    for i in 1..=20 {
        let t = 0.05 * i as f64;
        session.advance_to(t).unwrap();
        let q = session.get("q").unwrap().unwrap();
        let exact = (10.0 * t - 4.5).trunc();
        if q != exact {
            wrong.push(format!("t = {t:?}: {q}, exact {exact}"));
        }
    }
    assert!(wrong.is_empty(), "DivAtYield:\n{}", wrong.join("\n"));
}
