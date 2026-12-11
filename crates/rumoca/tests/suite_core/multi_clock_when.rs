//! A `when`/`elsewhen` whose branches are guarded by different `sample`
//! schedules.
//!
//! MLS §8.6 makes the equations of one event instant hold together, so a
//! branch that reads a variable defined from a same-tick producer reads the
//! value of this instant. Each branch's schedule owns the target: it is issued
//! in the clock-partition schedule after the producers it reads, and runs when
//! any of its schedules ticks. MLS §8.3.5 keeps the first true branch in
//! declaration order, so at an instant where both schedules tick, the `when`
//! branch wins.

use rumoca_sim::{SimOptions, simulate_dae};

const ELSEWHEN_OVER_TWO_SCHEDULES: &str = r#"
model ElseWhen
  discrete Real a(start = 0, fixed = true);
  discrete Real r(start = 0, fixed = true);
  Integer k;
equation
  when sample(0, 0.1) then a = pre(a) + 1; end when;
  k = integer(a) + 1;
  when sample(0, 0.4) then r = -k; elsewhen sample(0, 0.2) then r = k; end when;
end ElseWhen;
"#;

fn simulate(source: &str, model: &str) -> rumoca_sim::SimResult {
    let compiled = rumoca::Compiler::new()
        .model(model)
        .compile_str(source, &format!("{model}.mo"))
        .expect("model compiles");
    simulate_dae(
        &compiled.dae,
        &SimOptions {
            t_end: 1.0,
            dt: Some(0.05),
            ..SimOptions::default()
        },
    )
    .expect("model simulates")
}

/// The value recorded last at or before `t` (the right limit at an event).
fn value_at(sim: &rumoca_sim::SimResult, name: &str, t: f64) -> f64 {
    let column = sim
        .names
        .iter()
        .position(|candidate| candidate == name)
        .unwrap_or_else(|| panic!("trace contains `{name}`; names={:?}", sim.names));
    let mut value = sim.data[column][0];
    for (index, &time) in sim.times.iter().enumerate() {
        if time > t + 1.0e-9 {
            break;
        }
        value = sim.data[column][index];
    }
    value
}

fn assert_values(sim: &rumoca_sim::SimResult, name: &str, expected: &[(f64, f64)]) {
    for &(time, want) in expected {
        let value = value_at(sim, name, time);
        assert!(
            (value - want).abs() < 1.0e-9,
            "`{name}` at t = {time} is {value}, expected {want}"
        );
    }
}

#[test]
fn an_elsewhen_over_two_schedules_reads_the_intermediate_of_its_instant() {
    let sim = simulate(ELSEWHEN_OVER_TWO_SCHEDULES, "ElseWhen");
    // k = integer(a) + 1 with a advanced at the same tick: at t = 0, a = 1 and
    // k = 2; at 0.2, k = 4; at 1.0 (a 0.2 tick only), k = 12.
    assert_values(&sim, "k", &[(0.0, 2.0), (0.2, 4.0), (1.0, 12.0)]);
    assert_values(&sim, "r", &[(0.0, -2.0), (0.2, 4.0), (1.0, 12.0)]);
}

#[test]
fn at_a_tick_of_both_schedules_the_when_branch_wins() {
    let sim = simulate(ELSEWHEN_OVER_TWO_SCHEDULES, "ElseWhen");
    // 0, 0.4 and 0.8 are ticks of both schedules: the first branch is taken.
    assert_values(&sim, "r", &[(0.0, -2.0), (0.4, -6.0), (0.8, -10.0)]);
}

const ELSEWHEN_WITH_AN_UNCLOCKED_BRANCH: &str = r#"
model MixedElseWhen
  discrete Real a(start = 0, fixed = true);
  discrete Real r(start = 0, fixed = true);
  Integer k;
  Real x(start = 0, fixed = true);
equation
  der(x) = 1;
  when sample(0, 0.1) then a = pre(a) + 1; end when;
  k = integer(a) + 1;
  when sample(0, 0.2) then r = k; elsewhen x > 0.55 then r = -k; end when;
end MixedElseWhen;
"#;

fn lowering_warnings(source: &str, model: &str) -> Vec<rumoca_phase_solve::SolveLoweringWarning> {
    let compiled = rumoca::Compiler::new()
        .model(model)
        .compile_str(source, &format!("{model}.mo"))
        .expect("model compiles");
    rumoca_sim::lower_solve_package(&compiled.dae)
        .expect("model lowers")
        .warnings
}

/// A sampled branch beside an unclocked one still reads a same-tick value as
/// it was before the tick, so lowering says so (WL001) rather than staying
/// silent. A target whose branches are all periodic is issued correctly and
/// gets no warning.
#[test]
fn a_sampled_branch_beside_an_unclocked_one_is_reported() {
    let warnings = lowering_warnings(ELSEWHEN_WITH_AN_UNCLOCKED_BRANCH, "MixedElseWhen");
    assert_eq!(warnings.len(), 1, "{warnings:?}");
    assert_eq!(warnings[0].code, "WL001");
    assert!(
        warnings[0].message.contains("`r`"),
        "{}",
        warnings[0].message
    );
    assert!(lowering_warnings(ELSEWHEN_OVER_TWO_SCHEDULES, "ElseWhen").is_empty());
}
