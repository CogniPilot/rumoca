//! MLS 3.7 §7.3: a package redeclared with a modifier and handed on with
//! `redeclare package M = M` keeps its modifier. The source is the example of
//! the report, word for word; OpenModelica gives `y = 30` at time 1 for all
//! three models.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, SimResult, simulate_dae_with_diagnostics};

const SOURCE: &str = r#"
package R3
  package A constant Real c=10; end A;
  model Inner replaceable package M=A; Real y=M.c*time; end Inner;
  model Mid replaceable package M=A; Inner i(redeclare package M=M); end Mid;
  model T1 "one level" Inner i(redeclare package M=A(c=30)); end T1;
  model T2 "two levels" Mid m(redeclare package M=A(c=30)); end T2;
  package B=A(c=30);
  model T3 "two levels, named package" Mid m(redeclare package M=B); end T3;
end R3;
"#;

fn simulate(source: &str, model: &str) -> SimResult {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(source, "Forwarded.mo")
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"));
    simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            dt: Some(0.5),
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("{model} simulates: {error:?}"))
}

#[test]
fn a_package_modifier_reaches_the_component_it_is_handed_on_to() {
    for (model, y) in [("R3.T1", "i.y"), ("R3.T2", "m.i.y"), ("R3.T3", "m.i.y")] {
        let result = simulate(SOURCE, model);
        let column = result
            .names
            .iter()
            .position(|name| name == y)
            .unwrap_or_else(|| panic!("{model} records {y}: {:?}", result.names));
        let (time, value) = result
            .times
            .iter()
            .zip(&result.data[column])
            .next_back()
            .expect("the result has samples");
        assert!(
            (*time - 1.0).abs() < 1e-12 && (value - 30.0).abs() < 1e-9,
            "{model}: {y}({time}) = {value}, expected 30 at time 1"
        );
    }
}

// MLS §§7.2.3, 7.3. An inherited component replacement and an enclosing
// package modifier must reach the same instance on both path spellings.
#[test]
fn redeclared_siblings_keep_their_own_package_and_value_modifiers() {
    let source = r#"
package Channels
  package P constant Real gain = 10; end P;
  partial model Channel
    replaceable package Config = P;
    parameter Real bias = 0;
    Real y;
  end Channel;
  model Flat extends Channel; equation y = bias; end Flat;
  model Slope extends Channel; equation y = bias + Config.gain*time; end Slope;
  model Stage replaceable Flat ch constrainedby Channel; end Stage;
  model Holder Stage stage; end Holder;
  model Bank replaceable package Config = P; Holder holder; end Bank;
  model First
    extends Bank(redeclare package Config = P(gain=30),
                 holder(stage(redeclare Slope ch(bias=7, redeclare package Config=Config))));
  end First;
  model Second
    extends Bank(redeclare package Config = P(gain=20),
                 holder.stage(redeclare Slope ch(bias=1, redeclare package Config=Config)));
  end Second;
  model Pair Bank ordinary; First first; Second second; end Pair;
end Channels;
"#;
    let result = simulate(source, "Channels.Pair");
    assert!(result.times.len() >= 3);
    for (owner, bias, gain) in [
        ("ordinary", 0.0, 0.0),
        ("first", 7.0, 30.0),
        ("second", 1.0, 20.0),
    ] {
        let name = format!("{owner}.holder.stage.ch.y");
        let column = result
            .names
            .iter()
            .position(|n| n == &name)
            .expect("channel output");
        let values = &result.data[column];
        assert_eq!(values.len(), result.times.len());
        for (&t, &actual) in result.times.iter().zip(values) {
            assert!(
                (actual - (bias + gain * t)).abs() <= 1e-12,
                "{name} at {t} was {actual}"
            );
        }
    }
}
