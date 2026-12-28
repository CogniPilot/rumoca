//! A relation over a value held between `sample` ticks is still a relation of
//! the continuous-time partition (MLS §8.5).
//!
//! `t_i` changes only on the ticks of `when sample(0, period)`, but `time >=
//! t_i + t_width` also reads `time` and the algebraic `t_width`, so its truth
//! changes between ticks and the crossing is an event of its own. The digital
//! clock source of `Modelica.Electrical.Digital.Sources.DigitalClock` has this
//! shape.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae};

const SOURCE: &str = r#"
model HeldPulse
  parameter Real period = 0.2;
  Integer y;
  Real t_i(start = 0, fixed = true);
  Real t_width = 0.1;
equation
  when sample(0, period) then
    t_i = time;
  end when;
  y = if time >= t_i + t_width then 0 else 1;
end HeldPulse;
"#;

#[test]
fn a_relation_over_a_held_sample_value_owns_its_crossing() {
    let compiled = Compiler::new()
        .model("HeldPulse")
        .compile_str(SOURCE, "HeldSampleRelations.mo")
        .unwrap_or_else(|error| panic!("HeldPulse compiles: {error:?}"));
    let result = simulate_dae(
        &compiled.dae,
        &SimOptions {
            t_end: 0.5,
            ..SimOptions::default()
        },
    )
    .expect("HeldPulse simulates");
    let index = result
        .names
        .iter()
        .position(|name| name == "y")
        .expect("HeldPulse exposes y");
    let falls = result
        .times
        .iter()
        .skip(1)
        .zip(result.data[index].windows(2))
        .filter(|(_, pair)| pair[0] == 1.0 && pair[1] == 0.0)
        .map(|(time, _)| *time)
        .collect::<Vec<_>>();
    assert_eq!(falls.len(), 3, "y falls once per period: {falls:?}");
    for (fall, expected) in falls.iter().zip([0.1, 0.3, 0.5]) {
        assert!(
            (fall - expected).abs() < 1.0e-6,
            "y falls at the located crossing {expected}, not at {fall}"
        );
    }
}

#[test]
fn a_buffered_time_guard_holds_only_event_valued_branches() {
    let source = r#"
model GatedSample
  parameter Real startTime(fixed=false);
  parameter Boolean enabled = true;
  discrete Real r(start=0, fixed=true);
  Real gated;
  Real copy;
  Real ramp;
  Real literalGuard;
  Real drift;
initial equation
  startTime = 0.25;
equation
  when sample(0, 0.1) then
    r = time;
  end when;
  gated = if not enabled or time < startTime then 0 else r;
  copy = gated;
  ramp = if time < startTime then 0 else time;
  literalGuard = if noEvent(time > startTime + 0.1) then r else 0;
  drift = gated + time;
end GatedSample;
"#;
    let compiled = Compiler::new()
        .model("GatedSample")
        .compile_str(source, "GatedSample.mo")
        .unwrap();
    let names = ["gated", "copy", "ramp", "literalGuard", "drift"].map(String::from);
    let meta = rumoca_sim::build_variable_meta(&compiled.dae, &names).unwrap();
    for (entry, expected) in meta.iter().zip([
        "event-discontinuous",
        "event-discontinuous",
        "continuous-time",
        "continuous-time",
        "continuous-time",
    ]) {
        assert_eq!(
            entry.time_domain.as_deref(),
            Some(expected),
            "{}",
            entry.name
        );
    }
}

#[test]
fn a_held_relation_cannot_reactivate_an_unrelated_slow_clock() {
    verify_slow_pulse("1e20");
    verify_slow_pulse("1e60");
}

fn verify_slow_pulse(interval: &str) {
    let source = format!(
        r#"
model SlowPulse
  parameter Real period = {interval};
  Real stamped(start=-1,fixed=true);
  Integer count(start=0,fixed=true);
  Real y;
equation
  when pre(count) < 4 and sample(0, period) then
    stamped = time;
    count = pre(count) + 1;
  end when;
  y = if time < stamped + 0.1 then 1 else 0;
end SlowPulse;
"#
    );
    let compiled = Compiler::new()
        .model("SlowPulse")
        .compile_str(&source, "SlowPulse.mo")
        .unwrap();
    let result = simulate_dae(
        &compiled.dae,
        &SimOptions {
            t_end: 0.5,
            ..SimOptions::default()
        },
    )
    .unwrap();
    for (name, expected) in [("stamped", 0.0), ("count", 1.0), ("y", 0.0)] {
        let index = result.names.iter().position(|key| key == name).unwrap();
        assert_eq!(result.data[index].last(), Some(&expected), "{name}");
    }
}

#[test]
fn a_held_boolean_controls_which_relation_crossings_are_observable() {
    for operator in ["or", "and"] {
        let source = format!(
            "model HeldComparison
               Real x(start=-0.5, fixed=true);
               Boolean b(start=false, fixed=true);
             equation
               der(x) = 1;
               b = (x >= 0) {operator} pre(b);
             end HeldComparison;"
        );
        let compiled = Compiler::new()
            .model("HeldComparison")
            .compile_str(&source, "HeldComparison.mo")
            .unwrap();
        compiled.dae.inspect(|view| {
            let mut roots = view.roots();
            let (_, root) = roots.next().expect("the state relation is retained");
            let comparison = view.relation(root.relation()).unwrap().expression();
            assert!(view.model_activation_guard(comparison).is_some());
            assert!(roots.next().is_none());
        });
        let model =
            rumoca_sim::lower_dae_for_simulation(&compiled.dae, &SimOptions::default()).unwrap();
        let runtime = rumoca_solver::SolveRuntime::new(&model).unwrap();
        let [held] = model.problem.solve_layout.pre_param_bindings.as_slice() else {
            panic!("one pre-value for b")
        };
        for previous in [false, true] {
            let mut params = model.parameters.to_vec();
            params[held.dest_p_index] = f64::from(previous);
            let indicators = [-0.5, 0.5].map(|x| {
                let roots = runtime
                    .eval_root_conditions(0.0, &[x], &params, 1e-10, 64)
                    .unwrap();
                assert_eq!(roots.len(), 1);
                roots[0]
            });
            assert_eq!(
                indicators[0].is_sign_positive() != indicators[1].is_sign_positive(),
                previous == (operator == "and"),
                "{operator} pre({previous}) gave {indicators:?}"
            );
        }
    }
}

#[test]
fn primitive_logical_comparisons_keep_their_own_crossings() {
    for (expression, crosses) in [
        ("pre(mode) == 1 and x > 0", true),
        ("pre(mode) == 0 or x > 0", true),
        ("pre(mode) == 1 and x / unit > 0", true),
        ("pre(mode) == 1 and x / scale > 0", false),
        ("pre(mode) == 1 and x / (x - 0.5) > 0", false),
        ("pre(mode) == 1 and x > sqrt(x)", false),
        ("if pre(mode) == 1 then x > 0 else false", false),
        ("if pre(mode) == 0 then true else x > 0", false),
        (
            "if pre(mode) == 1 then pre(mode) == 2 or x > 0 else false",
            false,
        ),
    ] {
        let source = format!(
            "model Switch
               constant Real unit = 1;
               parameter Real scale = 1;
               Real x(start=-0.5, fixed=true);
               Integer mode(start=0, fixed=true);
               Boolean b;
             equation
               der(x) = 1;
               mode = if b then 1 else 0;
               b = {expression};
             end Switch;"
        );
        let compiled = Compiler::new()
            .model("Switch")
            .compile_str(&source, "Switch.mo")
            .unwrap();
        let model =
            rumoca_sim::lower_dae_for_simulation(&compiled.dae, &SimOptions::default()).unwrap();
        let runtime = rumoca_solver::SolveRuntime::new(&model).unwrap();
        let [before, after] = [-0.5, 0.5].map(|x| {
            runtime
                .eval_root_conditions(0.0, &[x], &model.parameters, 1e-10, 64)
                .unwrap()
        });
        assert_eq!(
            before
                .iter()
                .zip(&after)
                .filter(|(a, b)| a.is_sign_positive() != b.is_sign_positive())
                .count(),
            usize::from(crosses),
            "{expression} gave {before:?} then {after:?}"
        );
    }
}

#[test]
fn a_latch_rearms_after_reset_without_losing_the_next_crossing() {
    let source = r#"
        model Rearmed
          Real x(start=-0.5, fixed=true);
          Boolean b(start=false, fixed=true);
        equation
          der(x) = 1;
          b = (time < 1 or time >= 2) and (x*(x-1)*(x-2) >= 0 or pre(b));
        end Rearmed;
    "#;
    let compiled = Compiler::new()
        .model("Rearmed")
        .compile_str(source, "Rearmed.mo")
        .unwrap();
    let result = simulate_dae(
        &compiled.dae,
        &SimOptions {
            t_end: 3.0,
            dt: Some(0.1),
            ..SimOptions::default()
        },
    )
    .unwrap();
    let b = result.names.iter().position(|name| name == "b").unwrap();
    let edges = result.data[b]
        .windows(2)
        .zip(&result.times[1..])
        .filter(|(pair, _)| pair[0] != pair[1])
        .map(|(pair, &time)| (time, pair[1]))
        .collect::<Vec<_>>();
    assert_eq!(edges.len(), 3, "{edges:?}");
    for ((time, value), (expected, side)) in
        edges.into_iter().zip([(0.5, 1.0), (1.0, 0.0), (2.5, 1.0)])
    {
        assert!((time - expected).abs() < 1e-6, "event at {time}");
        assert_eq!(value, side);
    }
}
