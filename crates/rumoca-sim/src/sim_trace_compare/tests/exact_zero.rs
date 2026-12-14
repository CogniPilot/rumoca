//! A channel one tool computes as exactly zero has no error (SPEC_0050).
//!
//! Each tool leaves a quantity whose true value is zero either as an exact
//! `0.0` or as roundoff of its operands, and the two tools do not agree on
//! which. `QuasiStatic.Polyphase.Examples.UnsymmetricalLoad`: OpenModelica
//! holds `resistor1_2.Q` at `0.0` where Rumoca holds `1.42e-14`, and holds
//! `inductor1_2.P` at `1.42e-14` where Rumoca holds `0.0`.

use super::*;

/// One ulp of a number in `[64, 128)`: the roundoff both tools leave.
const NOISE: f64 = 1.421_085_471_520_200_4e-14;

fn constant(value: f64) -> (Vec<f64>, Vec<Option<f64>>) {
    ramp_series(11, |_| value)
}

fn compared(
    ours: &[Option<f64>],
    reference: &[Option<f64>],
    step_hold: bool,
) -> ChannelDeviationMetric {
    let (times, _) = constant(0.0);
    compare_lone_channel(
        "p",
        ChannelSeries::new(&times, ours),
        ChannelSeries::new(&times, reference),
        ChannelRule::pointwise(step_hold),
    )
    .expect("the channel compares")
}

fn score(ours: f64, reference: f64) -> f64 {
    compared(&constant(ours).1, &constant(reference).1, false).bounded_normalized_l1_error
}

#[test]
fn roundoff_against_a_reference_that_is_exactly_zero_is_no_error() {
    assert_eq!(score(NOISE, 0.0), 0.0);
    assert_eq!(score(-NOISE, 0.0), 0.0);
}

#[test]
fn reference_roundoff_against_our_exact_zero_is_no_error() {
    assert_eq!(score(0.0, NOISE), 0.0);
}

/// The model score must not move when only the last bit of that roundoff
/// does: the ratchet reads the score as deterministic.
#[test]
fn the_last_bit_of_roundoff_on_an_exact_zero_does_not_move_the_model_score() {
    let times = (0..11).map(|i| f64::from(i) / 10.0).collect::<Vec<_>>();
    let ramp = times.clone();
    let off = times.iter().map(|t| t + 0.01).collect::<Vec<_>>();
    let model_score = |noise: f64| {
        let ours = trace(
            "M",
            times.clone(),
            vec!["x", "p"],
            vec![off.clone(), vec![noise; 11]],
        );
        let reference = trace(
            "M",
            times.clone(),
            vec!["x", "p"],
            vec![ramp.clone(), vec![0.0; 11]],
        );
        compare_model_traces("M", &ours, &reference, None)
            .expect("the model compares")
            .mean_channel_bounded_normalized_l1
    };
    assert!(
        model_score(NOISE) > 0.0,
        "the ramp's offset is a real error"
    );
    assert_eq!(model_score(NOISE), model_score(2.0 * NOISE));
    assert_eq!(model_score(NOISE), model_score(0.0));
}

/// The rule is not an amnesty: a real value where the other tool says zero
/// is still a full disagreement, whichever tool says zero.
#[test]
fn a_real_value_against_an_exact_zero_is_still_a_full_disagreement() {
    for value in [0.5, std::f64::consts::PI, -std::f64::consts::PI, 1.0e-3] {
        assert!(score(value, 0.0) > 0.99, "ours {value} against zero");
        // A constant reference is normalized by 5% of its own level, so the
        // same disagreement scores 20 / 21 from this side.
        assert!(
            score(0.0, value) > 0.95,
            "zero against a reference at {value}"
        );
    }
}

/// The other tool's value counts as roundoff only up to a fraction of the
/// channel's own scale; past that it is scored exactly as before.
#[test]
fn a_value_past_the_roundoff_bound_is_scored_as_before() {
    assert_eq!(score(0.5e-9, 0.0), 0.0, "under the bound of the 1e-6 floor");
    let above = compared(&constant(2.0e-9).1, &constant(0.0).1, false);
    assert!((above.normalized_l1_error - 2.0e-3).abs() < 1.0e-9);
}

/// Where neither tool emits an exact zero there is no evidence that the true
/// value is zero, and the channel is scored exactly as before.
#[test]
fn roundoff_on_both_sides_is_scored_as_before() {
    let both = compared(&constant(NOISE).1, &constant(2.0 * NOISE).1, false);
    assert!((both.normalized_l1_error - NOISE / 1.0e-6).abs() < 1.0e-15);
}

#[test]
fn a_reference_that_is_zero_at_all_but_one_sample_is_not_an_exact_zero() {
    let mut reference = constant(0.0).1;
    reference[5] = Some(NOISE);
    let metric = compared(&constant(NOISE).1, &reference, false);
    assert!(metric.bounded_normalized_l1_error > 0.0);
}

/// A discrete channel has a level scale of one and no roundoff to forgive.
#[test]
fn a_discrete_channel_is_scored_as_before() {
    let metric = compared(&constant(NOISE).1, &constant(0.0).1, true);
    assert!(metric.normalized_l1_error > 0.0);
}

/// The metric says which channels the rule decided, so triage can list them.
#[test]
fn the_metric_records_an_exact_zero() {
    assert!(compared(&constant(NOISE).1, &constant(0.0).1, false).exact_zero);
    assert!(!compared(&constant(0.5).1, &constant(0.0).1, false).exact_zero);
    assert!(!compared(&constant(NOISE).1, &constant(2.0 * NOISE).1, false).exact_zero);
    // Both exactly zero: there is no error to remove, and the rule holds.
    assert!(compared(&constant(0.0).1, &constant(0.0).1, false).exact_zero);
}
