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

fn simulate(model: &str) -> SimResult {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(SOURCE, "R3.mo")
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
        let result = simulate(model);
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
