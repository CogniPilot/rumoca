use super::{column, compile};
use crate::{SimOptions, simulate_dae};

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
