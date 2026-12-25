//! MLS Appendix B solves relations together with the unknowns of an event.
//! After `pre` advances, the coordinate an event pass projects was solved with
//! the discrete values of the previous `pre`; a friction start condition that
//! has just come alive must not be judged from it. The schedule refreshes only
//! frozen relations then, and the others after the discrete settle under the
//! new `pre` (SPEC_0044 ME-EVENT-006).
//!
//! The fixture slides backward until it stops at t = 1/150 (or 1/300). Judged
//! from the sliding coordinate, the start conditions alternated forward and
//! backward until the iteration was refused as a cycle.

use rumoca::Compiler;
use rumoca_sim::{SimOptions, SimResult, simulate_dae_with_diagnostics};

const SOURCE: &str = include_str!("../fixtures/FrictionStop.mo");

fn simulate(model: &str) -> SimResult {
    let compiled = Compiler::new()
        .model(model)
        .compile_str(SOURCE, "FrictionStop.mo")
        .unwrap_or_else(|error| panic!("compile {model}: {error:?}"));
    simulate_dae_with_diagnostics(
        &compiled.dae,
        &SimOptions {
            t_end: 0.05,
            dt: Some(0.001),
            max_wall_seconds: Some(30.0),
            ..SimOptions::default()
        },
    )
    .unwrap_or_else(|error| panic!("{model}: {error:?}"))
}

fn channel<'a>(result: &'a SimResult, name: &str) -> &'a [f64] {
    let index = result
        .names
        .iter()
        .position(|candidate| candidate == name)
        .unwrap_or_else(|| panic!("missing `{name}` in {:?}", result.names));
    &result.data[index]
}

/// The applied torque 0.5 is below the breakaway torque 1: once stopped, the
/// element stays stuck, carrying the applied torque as its friction torque.
#[test]
fn an_element_that_stops_below_breakaway_stays_stuck() {
    let result = simulate("FrictionStop");
    let stop = 1.0 / 150.0;
    assert!(result.times.last().is_some_and(|&t| t >= 0.05));
    let (w, sa, mode) = (
        channel(&result, "w"),
        channel(&result, "sa"),
        channel(&result, "mode"),
    );
    for (k, &t) in result.times.iter().enumerate() {
        if t < stop - 1e-9 {
            assert!(
                (w[k] - (-1.0 + 150.0 * t)).abs() < 1e-9,
                "t = {t}: w = {}",
                w[k]
            );
        } else if t > stop + 1e-9 {
            assert!(w[k].abs() < 1e-9, "t = {t}: w = {}", w[k]);
            assert!((sa[k] - 0.5).abs() < 1e-9, "t = {t}: sa = {}", sa[k]);
            assert_eq!(mode[k], 0.0, "t = {t}: stuck");
        }
    }
}

/// The applied torque 2 is above the breakaway torque 1: the element starts
/// forward at the event where it stops; the start is judged one solve later
/// than before, at the same event.
#[test]
fn an_element_that_stops_above_breakaway_starts_forward_at_the_same_event() {
    let result = simulate("FrictionBreakaway");
    let stop = 1.0 / 300.0;
    let (w, mode) = (channel(&result, "w"), channel(&result, "mode"));
    for (k, &t) in result.times.iter().enumerate() {
        let exact = if t <= stop {
            -1.0 + 300.0 * t
        } else {
            100.0 * (t - stop)
        };
        assert!(
            (w[k] - exact).abs() < 1e-9,
            "t = {t}: w = {}, exact {exact}",
            w[k]
        );
        if t > stop + 1e-9 {
            assert_eq!(mode[k], 1.0, "t = {t}: forward");
        }
    }
}
