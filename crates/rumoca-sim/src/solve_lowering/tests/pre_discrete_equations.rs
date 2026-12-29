use super::{column, compile};
use crate::{SimOptions, simulate_dae};
use rumoca_ir_solve as solve;

/// Discrete variables defined by equations outside a `when` that read `pre()`
/// of a sampled variable. Between events `pre(v) = v` (MLS 3.7 §3.7.5), so after
/// each tick every one of them must equal the counter. Event iteration (MLS 3.7
/// §8.6) has to re-evaluate them once `pre` takes the post-event values.
#[test]
fn equations_reading_pre_settle_after_each_sample() {
    let dae = compile(
        concat!(
            "model PreRead\n",
            "  discrete Real c(start=0, fixed=true);\n",
            "  discrete Integer n(start=0, fixed=true);\n",
            "  Real e;\n",
            "  Integer f;\n",
            "  Real g;\n",
            "  Boolean b;\n",
            "equation\n",
            "  e = pre(c);\n",
            "  f = pre(n);\n",
            "  g = pre(n) + 0.5;\n",
            "  b = pre(n) >= 2;\n",
            "algorithm\n",
            "  when sample(1, 1) then\n",
            "    c := pre(c) + 1;\n",
            "    n := pre(n) + 1;\n",
            "  end when;\n",
            "end PreRead;\n",
        ),
        "PreRead",
    );
    let result = simulate_dae(
        &dae,
        &SimOptions {
            t_end: 3.5,
            dt: Some(0.5),
            max_wall_seconds: Some(10.0),
            ..SimOptions::default()
        },
    )
    .expect("the sampled counter should simulate");
    let n = column(&result, "n");
    for name in ["e", "f", "g", "b"] {
        let v = column(&result, name);
        let off = if name == "g" { 0.5 } else { 0.0 };
        for (k, time) in result.times.iter().enumerate() {
            let want = if name == "b" {
                f64::from(u8::from(n[k] >= 2.0))
            } else {
                n[k] + off
            };
            assert!(
                (v[k] - want).abs() < 1e-12,
                "{name} at t={time} is {} but pre() of the counter is {} between events; {name}={v:?} n={n:?}",
                v[k],
                n[k]
            );
        }
    }
}

#[test]
fn folding_parameter_starts_keeps_one_sampled_call_and_its_assertion() {
    let dae = compile(
        r#"
        function advance
          input Real x[2];
          output Real y[2];
        algorithm
          y := x + {1,2};
          assert(y[1] > 0, "positive");
        end advance;

        model Sampled
          final parameter Real seed[2] = zeros(2);
          discrete Real state[2](start=seed, each fixed=true);
          discrete Real entry[2](start=seed, each fixed=true);
          discrete Boolean ready(start=false, fixed=true);
        algorithm
          when sample(0, 0.04) then
            entry := pre(state);
            state := advance(entry);
            ready := state[1] > 0;
          end when;
        end Sampled;
        "#,
        "Sampled",
    );
    dae.inspect(|view| assert_eq!(view.model_event_transaction_count(), 1));
    let solve = super::lower_dae_for_simulation(&dae, &SimOptions::default()).unwrap();
    let [transaction] = solve.problem.discrete.event_transactions.as_slice() else {
        panic!("a structural rebuild split the sampled algorithm");
    };
    assert_eq!(transaction.clock_owners().len(), 1);
    assert_eq!(transaction.statement_count(), 3);
    assert_eq!(transaction.targets().len(), 3);
    assert_eq!(transaction.assertion_count(), 1);
}

const SAMPLED_SUMMARY: &str = r#"
model Probe
  function finish
    input Real data[2];
    output Real result[2];
  algorithm
    assert(data[1] > 0, "missing previous sample");
    result := 2*data;
  end finish;
  Real samples[2](each start=0,each fixed=true);
  Real summary[2](each start=0,each fixed=true);
algorithm
  when sample(0,0.1875) then
    samples := {pre(samples[2]), time+1};
  end when;
  when terminal() then
    summary := finish(samples);
  end when;
end Probe;
"#;

#[test]
fn final_call_uses_the_completed_sample_and_checks_its_assertion_once() {
    let dae = compile(SAMPLED_SUMMARY, "Probe");
    let options = SimOptions {
        t_end: 0.5625,
        dt: Some(0.0625),
        ..Default::default()
    };
    let result = simulate_dae(&dae, &options).unwrap();
    for (name, expected) in [("summary[1]", 2.75), ("summary[2]", 3.125)] {
        let (last, held) = column(&result, name).split_last().unwrap();
        assert!(held.iter().all(|&sample| sample == 0.0));
        assert_eq!(*last, expected);
    }
    let too_short = SimOptions {
        t_end: 0.125,
        ..options
    };
    let error = simulate_dae(&dae, &too_short).unwrap_err();
    assert!(
        error.to_string().contains("missing previous sample"),
        "{error}"
    );
}

#[test]
fn transaction_activation_inputs_cannot_be_swapped_between_events() {
    let dae = compile(
        r#"
model Probe
  Integer seed(start=0, fixed=true);
  Integer a(start=0, fixed=true);
  Integer b(start=0, fixed=true);
  Integer value(start=0, fixed=true);
algorithm
  when terminal() then value := a+b; end when;
  when sample(0,0.125) then a := pre(a)+seed; end when;
  when initial() then seed := 3; end when;
  when sample(0.125,0.25) then b := pre(b)+1; end when;
end Probe;
"#,
        "Probe",
    );
    let model = super::lower_dae_for_simulation(&dae, &SimOptions::default()).unwrap();
    let [owner] = model.problem.discrete.event_transactions.as_slice() else {
        panic!("expected one owner for the entire section");
    };
    assert_eq!(owner.clock_owners().len(), 2);
    let layout = &model.problem.solve_layout;
    assert_eq!(
        owner.initial_parameter_index(),
        layout.initial_event_parameter_index
    );
    assert_eq!(
        owner.terminal_parameter_index(),
        layout.terminal_event_parameter_index
    );
    let _scope = model.pure_calls.enter_wire_scope();
    let original = serde_json::to_value(&model.problem).unwrap();
    serde_json::from_value::<solve::SolveProblem>(original.clone()).unwrap();
    for (pair, expected) in [
        (0, "periodic activation does not use the clock's parameter"),
        (1, "initial activation requires its Boolean input"),
        (2, "activation requires its Boolean input"),
    ] {
        let mut wire = original.clone();
        let inputs = wire["discrete"]["event_transactions"][0]["inputs"]
            .as_array_mut()
            .unwrap();
        let left = inputs.len() - 4 + pair;
        inputs.swap(left, left + 1);
        let error = serde_json::from_value::<solve::SolveProblem>(wire).unwrap_err();
        assert!(error.to_string().contains(expected), "{error}");
    }
}

#[test]
fn terminal_transaction_wire_requires_the_issued_activation_parameter() {
    let dae = compile(SAMPLED_SUMMARY, "Probe");
    dae.inspect(|view| assert_eq!(view.model_event_transaction_count(), 1));
    let model = super::lower_dae_for_simulation(&dae, &SimOptions::default()).unwrap();
    let [owner] = model.problem.discrete.event_transactions.as_slice() else {
        panic!("one algorithm must retain one atomic owner");
    };
    let slot = model
        .problem
        .solve_layout
        .terminal_event_parameter_index
        .unwrap();
    assert_eq!(owner.terminal_parameter_index(), Some(slot));
    assert_eq!(owner.clock_owners().len(), 1);
    assert_eq!(owner.targets().len(), 2);
    assert_eq!(owner.assertion_count(), 1);

    let _scope = model.pure_calls.enter_wire_scope();
    let mut wire = serde_json::to_value(&model.problem).unwrap();
    serde_json::from_value::<solve::SolveProblem>(wire.clone()).unwrap();
    let other = model.problem.clocks.activation_parameter_indices[0];
    assert_ne!(slot, other);
    let transaction = &mut wire["discrete"]["event_transactions"][0];
    let target = transaction["targets"]
        .as_array_mut()
        .unwrap()
        .iter_mut()
        .find(|target| target["activation"].get("Terminal").is_some())
        .unwrap();
    target["activation"]["Terminal"]["parameter_index"] = other.into();
    let error = serde_json::from_value::<solve::SolveProblem>(wire.clone()).unwrap_err();
    assert!(
        error
            .to_string()
            .contains("terminal activation requires its Boolean input"),
        "{error}"
    );

    let inputs = wire["discrete"]["event_transactions"][0]["inputs"]
        .as_array_mut()
        .unwrap();
    inputs.last_mut().unwrap()["source"] =
        serde_json::to_value(solve::scalar_slot_p(other)).unwrap();
    let error = serde_json::from_value::<solve::SolveProblem>(wire).unwrap_err();
    assert!(
        error
            .to_string()
            .contains("terminal activation does not use the terminal event parameter"),
        "{error}"
    );
}
