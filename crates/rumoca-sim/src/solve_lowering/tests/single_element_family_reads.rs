use super::{column, compile};
use crate::{SimOptions, simulate_dae};

/// An input of each component of `W w[n]`, set by an equation-section `for`
/// loop through a function call and read on the same tick by that component's
/// clocked body. The loop is one structured family whatever `n` is; with
/// `n = 1` its single element still defines the whole coordinate exactly, so
/// the read is refreshed in order exactly as it is for `n = 2` (MLS 8.6;
/// SPEC_0046 SDO-001/SDO-002).
fn worker_model(n: usize) -> String {
    format!(
        concat!(
            "model Workers\n",
            "  model W\n",
            "    input Real toX;\n",
            "    discrete Real tx(start=0, fixed=true);\n",
            "  algorithm\n",
            "    when sample(1, 1) then\n",
            "      tx := toX;\n",
            "    end when;\n",
            "  end W;\n",
            "  function g\n",
            "    input Real a;\n",
            "    output Real y;\n",
            "  algorithm\n",
            "    y := 2 * a;\n",
            "  end g;\n",
            "  parameter Integer n = {n} annotation(Evaluate=true);\n",
            "  discrete Real p[n](each start=0, each fixed=true);\n",
            "  W w[n];\n",
            "equation\n",
            "  for k in 1:n loop\n",
            "    w[k].toX = g(p[k]);\n",
            "  end for;\n",
            "algorithm\n",
            "  when sample(1, 1) then\n",
            "    for k in 1:n loop\n",
            "      p[k] := pre(p[k]) + 1;\n",
            "    end for;\n",
            "  end when;\n",
            "end Workers;\n",
        ),
        n = n
    )
}

/// Each tick at time `t = m` sets `p[k] = m` and the worker reads the same
/// tick's `toX = 2 m`; OpenModelica gives `w[k].tx = 2 floor(t)` for t >= 1
/// (0, 2, 4, 6 at t = 0.5, 1.5, 2.5, 3.5).
fn assert_workers_read_the_current_tick(n: usize) {
    let dae = compile(&worker_model(n), "Workers");
    let result = simulate_dae(
        &dae,
        &SimOptions {
            t_end: 3.5,
            dt: Some(0.5),
            max_wall_seconds: Some(10.0),
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("n = {n}: the model simulates: {error:#}"));
    for k in 1..=n {
        let tx = column(&result, &format!("w[{k}].tx"));
        let p = column(&result, &format!("p[{k}]"));
        for (index, time) in result.times.iter().enumerate() {
            let ticks = time.floor();
            assert!(
                (p[index] - ticks).abs() < 1e-12,
                "n = {n}: p[{k}] at t={time} is {} but {ticks} ticks ran: {p:?}",
                p[index]
            );
            assert!(
                (tx[index] - 2.0 * ticks).abs() < 1e-12,
                "n = {n}: w[{k}].tx at t={time} is {} but this tick's toX is {}: {tx:?}",
                tx[index],
                2.0 * ticks
            );
        }
    }
}

#[test]
fn single_element_family_input_is_read_on_the_current_tick() {
    assert_workers_read_the_current_tick(1);
}

#[test]
fn two_element_family_input_is_read_on_the_current_tick() {
    assert_workers_read_the_current_tick(2);
}
