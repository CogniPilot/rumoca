//! A condition of an if-equation inside a `when` clause guards only the
//! targets that if-equation assigns (MLS 3.7 §8.3.4, §8.3.5). It may read the
//! current value of another target of the same clause, whatever the source
//! order: that target is solved first, and the if-equation's targets after it.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, simulate_dae_with_diagnostics};

fn compile(source: &str, model: &str) -> rumoca::CompilationResult {
    Compiler::new()
        .model(model)
        .compile_str(source, &format!("{model}.mo"))
        .unwrap_or_else(|error| panic!("{model} compiles: {error:?}"))
}

#[test]
fn an_if_condition_in_a_when_reads_the_current_value_of_another_target() {
    let source = "model Counter
  Integer n(start = 0);
  Integer a(start = 0);
equation
  when sample(0, 0.1) then
    if n > 3 then
      a = 1;
    else
      a = 2;
    end if;
    n = pre(n) + 1;
  end when;
end Counter;";
    let compiled = compile(source, "Counter");
    let result = simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 0.55,
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("Counter simulates: {error}"));
    let trace = |name: &str| {
        let index = result
            .names
            .iter()
            .position(|candidate| candidate == name)
            .unwrap_or_else(|| panic!("{name} is recorded"));
        result.data[index].clone()
    };
    let samples = trace("n").into_iter().zip(trace("a")).collect::<Vec<_>>();
    assert_eq!(samples.last().map(|&(n, _)| n), Some(6.0), "six ticks");
    for (n, a) in samples.into_iter().filter(|&(n, _)| n > 0.0) {
        assert_eq!(a, if n > 3.0 { 1.0 } else { 2.0 }, "`a` at n = {n}");
    }
}

/// The same for an element target. Simulating it is refused later, in Solve
/// lowering (EL005, one array written by more than one same-tick owner),
/// exactly as `v[2] = 2*v[1]` without an if-equation is.
#[test]
fn an_if_condition_in_a_when_reads_the_current_value_of_another_element() {
    let source = "model Elements
  Integer v[2](each start = 0);
equation
  when sample(0, 0.1) then
    if v[1] > 2 then
      v[2] = 10;
    else
      v[2] = 20;
    end if;
    v[1] = pre(v[1]) + 1;
  end when;
end Elements;";
    compile(source, "Elements");
}

/// An if-equation whose condition reads the target it assigns is a genuine
/// current-value cycle, and stays refused.
#[test]
fn an_if_condition_that_reads_its_own_target_stays_a_cycle() {
    let source = "model SelfGuard
  Integer n(start = 0);
equation
  when sample(0, 0.1) then
    if n > 3 then
      n = pre(n) + 2;
    else
      n = pre(n) + 1;
    end if;
  end when;
end SelfGuard;";
    let error = Compiler::new()
        .model("SelfGuard")
        .compile_str(source, "SelfGuard.mo")
        .expect_err("a guard that reads its own target is cyclic");
    assert!(
        format!("{error:?}").contains("internal current-value dependency cycle"),
        "{error:?}"
    );
}
