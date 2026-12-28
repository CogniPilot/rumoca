//! Unit tests for trace comparison and reference-scale normalization.

mod event_pulses;
mod exact_zero;
mod excursion_scale;
mod json_loading;
mod json_roundtrip;
mod percentiles;
mod phasor;
mod reference_spikes;
mod shared_grid;
mod trace_coverage;

use super::normalization::{
    CONTINUOUS_ABSOLUTE_SCALE_FLOOR, DISCRETE_SCALE_FLOOR, MAGNITUDE_SCALE_FRACTION,
    reference_scale,
};
use super::*;
use proptest::prelude::*;
use std::path::PathBuf;

impl ChannelRule<'_> {
    /// The pointwise rule with no array-group floor.
    pub(super) fn pointwise(use_step_hold: bool) -> Self {
        Self {
            use_step_hold,
            array_group_floor: None,
            phasor: None,
            omc_tight: None,
        }
    }
}

/// One channel compared on its own: on the grid of the two series' times
/// alone, over their overlap.
pub(super) fn compare_lone_channel(
    name: &str,
    rumoca: ChannelSeries<'_>,
    omc: ChannelSeries<'_>,
    rule: ChannelRule<'_>,
) -> Option<ChannelDeviationMetric> {
    compare_channel(
        name,
        (rumoca.values, omc.values),
        rule,
        &GridCell::new(rumoca.times, omc.times, None),
    )
}

fn ramp_series(len: usize, f: impl Fn(f64) -> f64) -> (Vec<f64>, Vec<Option<f64>>) {
    let times = (0..len)
        .map(|i| i as f64 / (len - 1) as f64)
        .collect::<Vec<_>>();
    let values = times.iter().map(|&t| Some(f(t))).collect::<Vec<_>>();
    (times, values)
}

fn trace(model_name: &str, times: Vec<f64>, names: Vec<&str>, data: Vec<Vec<f64>>) -> SimTrace {
    SimTrace {
        required_channels: Vec::new(),
        experiment: None,
        model_name: Some(model_name.to_string()),
        times,
        names: names.into_iter().map(ToOwned::to_owned).collect(),
        data: data
            .into_iter()
            .map(|col| col.into_iter().map(Some).collect())
            .collect(),
        variable_meta: None,
        certification_profile: None,
        termination: None,
    }
}

#[test]
fn stochastic_profile_is_typed_sorted_and_uncertified() {
    let profile = TraceCertificationProfile::stochastic(vec![
        TraceRandomOpKind::RandomResult,
        TraceRandomOpKind::RandomInitialState,
        TraceRandomOpKind::RandomResult,
    ]);
    assert_eq!(profile.reason(), TraceNonidentifiabilityReason::Stochastic);
    assert_eq!(
        profile.evidence,
        TraceNonidentifiabilityEvidence::Stochastic {
            random_op_kinds: vec![
                TraceRandomOpKind::RandomInitialState,
                TraceRandomOpKind::RandomResult,
            ],
        }
    );
    profile
        .validate()
        .expect("compiler-derived profile validates");
    assert!(
        profile
            .outstanding_proof_obligations
            .contains(&TraceProofObligation::StatisticalRefinement),
        "non-identifiability records missing proof work; it is not certification"
    );
}

#[test]
fn malformed_chaos_profile_fails_closed() {
    let profile = TraceCertificationProfile {
        evidence: TraceNonidentifiabilityEvidence::DeterministicChaotic {
            maximum_lyapunov_exponent_lower_bound: 0.0,
            analysis_sha256: "0".repeat(64),
            analysis_samples: 100,
        },
        outstanding_proof_obligations: vec![
            TraceProofObligation::InvariantRefinement,
            TraceProofObligation::StatisticalRefinement,
        ],
    };
    assert!(profile.validate().is_err());
}

#[test]
fn channel_normalized_l1_matches_expected_value() {
    let metric = compare_lone_channel(
        "x",
        ChannelSeries::new(&[0.0, 0.5, 1.0], &[Some(0.0), Some(1.0), Some(2.0)]),
        ChannelSeries::new(&[0.0, 0.5, 1.0], &[Some(0.0), Some(1.1), Some(2.1)]),
        ChannelRule::pointwise(false),
    )
    .expect("channel should compare");

    // integral_abs_error = 0.075, duration = 1.0
    // reference range uses P95-P05 over sampled reference values.
    let scale = reference_scale(&[0.0, 1.1, 1.1, 2.1], &[0.0, 1.1, 2.1], false, None);
    assert_eq!(scale.normalization_scale, scale.range);
    let expected = 0.075 / scale.range;
    assert!((metric.normalized_l1_error - expected).abs() < 1.0e-12);
    assert_eq!(metric.reference_range, scale.range);
    assert_eq!(metric.reference_magnitude, scale.magnitude);
}

/// `Modelica.Media.Examples.SolveOneNonlinearEquation.Inverse_sine` has
/// `experiment(StopTime=0)`: OMC writes its one instant twice, Rumoca once.
#[test]
fn a_single_instant_experiment_compares_at_its_instant() {
    let x_zero = 0.5235987755982987;
    let rumoca = trace(
        "Inverse_sine",
        vec![0.0],
        vec!["x_zero"],
        vec![vec![x_zero]],
    );
    let omc = trace(
        "Inverse_sine",
        vec![0.0, 0.0],
        vec!["x_zero"],
        vec![vec![x_zero, x_zero]],
    );
    let metric = compare_model_traces("Inverse_sine", &rumoca, &omc, None).expect("comparable");
    assert_eq!(metric.compared_variables, 1);
    assert_eq!(metric.samples_compared, 1);
    assert_eq!(metric.max_channel_bounded_normalized_l1, 0.0);
    assert_eq!(metric.channel_high_count, 1);

    let wrong = trace(
        "Inverse_sine",
        vec![0.0],
        vec!["x_zero"],
        vec![vec![2.0 * x_zero]],
    );
    let metric = compare_model_traces("Inverse_sine", &wrong, &omc, None).expect("comparable");
    assert_eq!(metric.channel_high_count, 0);
    assert!(metric.max_channel_bounded_normalized_l1 > 0.4);
}

#[test]
fn single_instants_at_different_times_are_not_compared() {
    let metric = compare_lone_channel(
        "x",
        ChannelSeries::new(&[0.0], &[Some(1.0)]),
        ChannelSeries::new(&[1.0, 1.0], &[Some(1.0), Some(1.0)]),
        ChannelRule::pointwise(false),
    );
    assert!(metric.is_none());
}

#[test]
fn channel_normalized_l1_is_finite_when_reference_is_near_zero() {
    let metric = compare_lone_channel(
        "u",
        ChannelSeries::new(&[0.0, 1.0], &[Some(1.0), Some(1.0)]),
        ChannelSeries::new(&[0.0, 1.0], &[Some(0.0), Some(0.0)]),
        ChannelRule::pointwise(false),
    )
    .expect("channel should compare");
    // A unit-size residual against an all-zero reference is still a full
    // disagreement, but it is now normalized against the absolute floor rather
    // than machine epsilon, so the reported error stays interpretable.
    assert!(metric.normalized_l1_error.is_finite());
    assert_eq!(metric.normalization_scale, CONTINUOUS_ABSOLUTE_SCALE_FLOOR);
    assert!((metric.normalized_l1_error - 1.0e6).abs() < 1.0);
    assert!(metric.bounded_normalized_l1_error > 0.99);
}

#[test]
fn channel_mean_abs_error_uses_time_weighted_integration() {
    let metric = compare_lone_channel(
        "x",
        ChannelSeries::new(&[0.0, 0.001, 1.0], &[Some(200.0), Some(100.0), Some(100.0)]),
        ChannelSeries::new(&[0.0, 0.001, 1.0], &[Some(100.0), Some(100.0), Some(100.0)]),
        ChannelRule::pointwise(false),
    )
    .expect("channel should compare");

    // Error is concentrated in [0, 0.001], so the time-weighted mean absolute error is:
    // integral_abs_error = 0.5*(100 + 0)*0.001 = 0.05
    let expected = 0.05;
    assert!((metric.mean_abs_error - expected).abs() < 1.0e-12);
}

#[test]
fn channel_shape_labels_constant_offset() {
    let metric = compare_lone_channel(
        "x",
        ChannelSeries::new(&[0.0, 0.5, 1.0], &[Some(1.0), Some(2.0), Some(3.0)]),
        ChannelSeries::new(&[0.0, 0.5, 1.0], &[Some(0.0), Some(1.0), Some(2.0)]),
        ChannelRule::pointwise(false),
    )
    .expect("channel should compare");

    assert_eq!(metric.shape, TraceDeviationShape::ConstantOffset);
}

#[test]
fn channel_shape_labels_scale_error() {
    let metric = compare_lone_channel(
        "x",
        ChannelSeries::new(&[0.0, 0.5, 1.0], &[Some(0.0), Some(2.0), Some(4.0)]),
        ChannelSeries::new(&[0.0, 0.5, 1.0], &[Some(0.0), Some(1.0), Some(2.0)]),
        ChannelRule::pointwise(false),
    )
    .expect("channel should compare");

    assert_eq!(metric.shape, TraceDeviationShape::ScaleError);
}

#[test]
fn channel_shape_labels_discrete_event_time_mismatch() {
    let metric = compare_lone_channel(
        "q",
        ChannelSeries::new(&[0.0, 0.6, 1.0], &[Some(0.0), Some(1.0), Some(1.0)]),
        ChannelSeries::new(&[0.0, 0.4, 1.0], &[Some(0.0), Some(1.0), Some(1.0)]),
        ChannelRule::pointwise(true),
    )
    .expect("channel should compare");

    assert_eq!(metric.shape, TraceDeviationShape::EventTimeMismatch);
}

/// Clocked sampler fixture: a 20 ms clock over `[0, 0.2]` whose sampled step
/// rises one tick earlier in the candidate than in the reference. Only the
/// switch instant moves, so this is the shape `EventTimeMismatch` names.
fn one_tick_shifted_step(lead_ticks: usize) -> (Vec<f64>, Vec<Option<f64>>) {
    let times = (0..=10).map(|k| k as f64 * 0.02).collect::<Vec<_>>();
    let rise = 5 - lead_ticks;
    let values = (0..=10)
        .map(|k| Some(if k >= rise { 1.0 } else { 0.0 }))
        .collect::<Vec<_>>();
    (times, values)
}

#[test]
fn one_tick_clock_lead_is_labelled_event_time_mismatch() {
    let (rumoca_times, rumoca_values) = one_tick_shifted_step(1);
    let (omc_times, omc_values) = one_tick_shifted_step(0);

    let metric = compare_lone_channel(
        "sample1.y",
        ChannelSeries::new(&rumoca_times, &rumoca_values),
        ChannelSeries::new(&omc_times, &omc_values),
        ChannelRule::pointwise(true),
    )
    .expect("channel should compare");

    assert!(
        metric.bounded_normalized_l1_error > HIGH_AGREEMENT_CHANNEL_THRESHOLD,
        "the fixture must clear the high-agreement threshold to reach shape classification"
    );
    assert_eq!(metric.shape, TraceDeviationShape::EventTimeMismatch);
}

/// The hole this ordering closes: a clocked channel that settles on a level the
/// reference never reaches — the signature of a clocked partition solved as an
/// algebraic loop instead of a per-tick recurrence — is a real value
/// disagreement, not a sampling convention, and must not be labelled
/// `EventTimeMismatch`.
#[test]
fn discrete_value_disagreement_is_not_labelled_event_time_mismatch() {
    let times = (0..=10).map(|k| k as f64 * 0.02).collect::<Vec<_>>();
    // Reference: the clocked recurrence 0, 0, 1.2, -0.24, 1.488, ...
    let reference = [
        0.0,
        0.0,
        1.2,
        -0.24,
        1.488,
        -0.5856,
        1.90272,
        -1.083264,
        2.4999168,
        -1.79990016,
        3.359880192,
    ];
    let omc_values = reference.iter().copied().map(Some).collect::<Vec<_>>();
    // Candidate: the algebraic-loop steady state held for the whole run.
    let rumoca_values = times
        .iter()
        .map(|&t| {
            Some(if t < 0.04 {
                0.0
            } else {
                0.545_454_545_454_545_5
            })
        })
        .collect::<Vec<_>>();

    let metric = compare_lone_channel(
        "feedback.u2",
        ChannelSeries::new(&times, &rumoca_values),
        ChannelSeries::new(&times, &omc_values),
        ChannelRule::pointwise(true),
    )
    .expect("channel should compare");

    assert!(
        metric.bounded_normalized_l1_error > HIGH_AGREEMENT_CHANNEL_THRESHOLD,
        "the fixture must clear the high-agreement threshold to reach shape classification"
    );
    assert_ne!(
        metric.shape,
        TraceDeviationShape::EventTimeMismatch,
        "a discrete channel holding a level the reference never reaches is a value disagreement"
    );
}

/// A step-hold channel whose levels are simply inverted visits the same level
/// set as the reference, so only the *confinement* condition separates it from
/// a timing shift.
#[test]
fn discrete_inversion_over_the_whole_horizon_is_not_labelled_event_time_mismatch() {
    let times = (0..=10).map(|k| k as f64 * 0.02).collect::<Vec<_>>();
    let rumoca_values = (0..=10)
        .map(|k| Some(if k % 2 == 0 { 1.0 } else { 0.0 }))
        .collect::<Vec<_>>();
    let omc_values = (0..=10)
        .map(|k| Some(if k % 2 == 0 { 0.0 } else { 1.0 }))
        .collect::<Vec<_>>();

    let metric = compare_lone_channel(
        "q",
        ChannelSeries::new(&times, &rumoca_values),
        ChannelSeries::new(&times, &omc_values),
        ChannelRule::pointwise(true),
    )
    .expect("channel should compare");

    assert_ne!(metric.shape, TraceDeviationShape::EventTimeMismatch);
}

#[test]
fn numerically_coincident_discrete_events_compare_on_the_right_limit() {
    let rumoca_times = [0.0, 0.5, 1.0];
    let rumoca_values = [Some(0.0), Some(1.0), Some(1.0)];
    let omc_times = [0.0, 0.5 + 1.6e-13, 1.0];
    let omc_values = [Some(0.0), Some(1.0), Some(1.0)];

    let metric = compare_lone_channel(
        "q",
        ChannelSeries::new(&rumoca_times, &rumoca_values),
        ChannelSeries::new(&omc_times, &omc_values),
        ChannelRule::pointwise(true),
    )
    .expect("channel should compare");

    assert!(
        metric.bounded_normalized_l1_error < 1.0e-12,
        "a sub-grid-epsilon event shift must compare at its settled right limit, got {}",
        metric.bounded_normalized_l1_error
    );
}

#[test]
fn continuous_event_left_limit_is_not_coalesced_with_the_settled_coordinate() {
    let event = 0.5_f64;
    let rumoca_times = [0.0, event.next_down(), event, 1.0];
    let rumoca_values = [Some(0.0), Some(0.0), Some(100.0), Some(0.0)];
    // A reference tool may publish the same semantic event a few ulps later.
    // The narrow transition interval is material; it must not smear the
    // candidate's settled value backward over the preceding half second.
    let omc_times = [0.0, event, event + 2.0e-10, 1.0];
    let omc_values = [Some(0.0), Some(0.0), Some(100.0), Some(0.0)];

    let metric = compare_lone_channel(
        "continuous_jump",
        ChannelSeries::new(&rumoca_times, &rumoca_values),
        ChannelSeries::new(&omc_times, &omc_values),
        ChannelRule::pointwise(false),
    )
    .expect("continuous event channel should compare");

    assert!(
        metric.bounded_normalized_l1_error < HIGH_AGREEMENT_CHANNEL_THRESHOLD,
        "preserving the left limit should confine error to the event interval, got {}",
        metric.bounded_normalized_l1_error
    );
}

#[test]
fn interpolating_the_reference_at_extra_candidate_times_cannot_reweight_its_range() {
    let reference_times = [0.0, 0.5, 0.5, 1.0];
    let reference = [0.0, 0.0, 10.0, 0.0].map(Some);
    let compare = |times: &[f64], values: &[Option<f64>]| {
        compare_lone_channel(
            "jump",
            ChannelSeries::new(times, values),
            ChannelSeries::new(&reference_times, &reference),
            ChannelRule::pointwise(false),
        )
        .expect("common trajectory")
    };
    let original = compare(&reference_times, &[0.0, 0.0, 12.0, 0.0].map(Some));
    for dense_side in [false, true] {
        let t = (0..=32).map(|n| f64::from(n) / 64.0);
        let times: Vec<_> = if dense_side {
            [0.0, 0.5].into_iter().chain(t.map(|x| 0.5 + x)).collect()
        } else {
            t.chain([0.5, 1.0]).collect()
        };
        let right = times.iter().rposition(|&t| t == 0.5).unwrap();
        let values: Vec<_> = times
            .iter()
            .enumerate()
            .map(|(i, &t)| Some(if i < right { 0.0 } else { 24.0 * (1.0 - t) }))
            .collect();
        let refined = compare(&times, &values);
        assert!(refined.samples > original.samples);
        assert_eq!(refined.integral_abs_error, 0.5);
        assert_eq!(refined.reference_range, original.reference_range);
        assert_eq!(refined.normalized_l1_error, original.normalized_l1_error);
    }
}

#[test]
fn reference_scale_counts_clipped_intervals_and_keeps_gaps_unscored() {
    let rumoca_times = [0.125, 0.25, 0.375, 0.5, 0.625, 0.75, 0.875, 0.875];
    let mut values = rumoca_times.map(Some);
    values[3] = None;
    // This settled value has no outgoing interval within the scored window.
    values[7] = Some(100.0);
    let metric = compare_lone_channel(
        "cut",
        ChannelSeries::new(&rumoca_times, &values),
        ChannelSeries::new(&[0.0, 1.0], &[Some(0.0), Some(1.0)]),
        ChannelRule::pointwise(false),
    )
    .unwrap();
    let endpoints = [0.125, 0.375, 0.625, 0.875];
    let scale = reference_scale(&endpoints, &endpoints, false, None);
    assert_eq!(metric.reference_range, scale.range);
    assert_eq!(metric.integral_duration, 0.5);
    assert_eq!(metric.integral_abs_error, 0.0);
    assert_eq!(metric.samples, 8);
}

#[test]
fn extra_candidate_events_cannot_hide_a_missing_reference_excursion() {
    let times = [0.0, 0.5, 0.5, 0.75, 0.75, 1.0];
    let reference = [0.0, 0.0, 10.0, 10.0, 0.0, 0.0].map(Some);
    let candidate_times: Vec<_> = (0..=128).flat_map(|n| [f64::from(n) / 128.0; 2]).collect();
    let metric = compare_lone_channel(
        "missed",
        ChannelSeries::new(&candidate_times, &vec![Some(0.0); candidate_times.len()]),
        ChannelSeries::new(&times, &reference),
        ChannelRule::pointwise(false),
    )
    .unwrap();
    assert_eq!(metric.integral_abs_error, 2.5);
    assert_eq!(metric.reference_range, 10.0);
    assert!(metric.bounded_normalized_l1_error > HIGH_AGREEMENT_CHANNEL_THRESHOLD);
}

#[test]
fn continuous_jump_error_has_only_the_duration_between_events() {
    // Repeated times record the left limit and settled value. The internal
    // event iteration in the first trace occupies no physical time.
    let early_times = [0.0, 0.5, 0.5, 0.5, 1.0];
    let early_values = [0.0, 0.0, 99.0, 2.0, 2.0].map(Some);
    let late_times = [0.0, 0.515, 0.515, 1.0];
    let late_values = [0.0, 0.0, 2.0, 2.0].map(Some);
    let early = ChannelSeries::new(&early_times, &early_values);
    let late = ChannelSeries::new(&late_times, &late_values);
    for (a, b) in [(early, late), (late, early)] {
        let metric = compare_lone_channel("jump", a, b, ChannelRule::pointwise(false)).unwrap();
        assert!(
            (metric.integral_abs_error - 0.03).abs() < 1e-12,
            "{metric:?}"
        );
    }
}

#[test]
fn agreement_after_a_jump_cannot_erase_its_incoming_error() {
    let times = [0.0, 0.5, 0.5, 1.0];
    let rising = [0.0, 2.0, 0.0, 0.0].map(Some);
    let flat = [Some(0.0); 4];
    let metric = compare_lone_channel(
        "ramp",
        ChannelSeries::new(&times, &rising),
        ChannelSeries::new(&times, &flat),
        ChannelRule::pointwise(false),
    )
    .unwrap();
    assert_eq!(metric.integral_abs_error, 0.5);
}

#[test]
fn the_limit_before_an_event_does_not_change_the_reference_scale() {
    // A current that is zero except in the settled sample of each event, as in
    // a switched-capacitor filter. Events are 8 % of the grid times, so the
    // spikes belong to the 5 % to 95 % band the scale is read from.
    let (mut times, mut reference) = (Vec::new(), Vec::new());
    for step in 0..100 {
        let time = f64::from(step);
        times.push(time);
        reference.push(Some(0.0));
        if step % 12 == 6 {
            times.push(time);
            reference.push(Some(1.0));
        }
    }
    let rumoca = reference
        .iter()
        .map(|value| value.map(|value| value * 1.001))
        .collect::<Vec<_>>();
    let metric = compare_lone_channel(
        "spikes",
        ChannelSeries::new(&times, &rumoca),
        ChannelSeries::new(&times, &reference),
        ChannelRule::pointwise(false),
    )
    .unwrap();
    assert_eq!(metric.reference_range, 1.0, "{metric:?}");
    assert!(metric.bounded_normalized_l1_error < 1e-3, "{metric:?}");
}

#[test]
fn discrete_event_shift_integrates_only_the_different_hold_interval() {
    let rumoca_times = [0.0, 0.5, 1.0];
    let rumoca_values = [Some(0.0), Some(1.0), Some(1.0)];
    let omc_times = [0.0, 0.51, 1.0];
    let omc_values = [Some(0.0), Some(1.0), Some(1.0)];

    let metric = compare_lone_channel(
        "q",
        ChannelSeries::new(&rumoca_times, &rumoca_values),
        ChannelSeries::new(&omc_times, &omc_values),
        ChannelRule::pointwise(true),
    )
    .expect("channel should compare");

    assert!(
        (metric.integral_abs_error - 0.01).abs() < 1.0e-12,
        "step-hold L1 must equal the event-time shift, got {}",
        metric.integral_abs_error
    );
}

/// A two-level step-hold trace on a uniform tick grid; `level(k)` is the level
/// the trace holds from tick `k` onwards.
fn step_hold_series(
    ticks: usize,
    tick: f64,
    level: impl Fn(usize) -> bool,
) -> (Vec<f64>, Vec<Option<f64>>) {
    let times = (0..=ticks).map(|k| k as f64 * tick).collect::<Vec<_>>();
    let values = (0..=ticks)
        .map(|k| Some(if level(k) { 1.0 } else { 0.0 }))
        .collect::<Vec<_>>();
    (times, values)
}

fn discrete_channel_metric(
    rumoca: &(Vec<f64>, Vec<Option<f64>>),
    omc: &(Vec<f64>, Vec<Option<f64>>),
) -> ChannelDeviationMetric {
    let metric = compare_lone_channel(
        "q",
        ChannelSeries::new(&rumoca.0, &rumoca.1),
        ChannelSeries::new(&omc.0, &omc.1),
        ChannelRule::pointwise(true),
    )
    .expect("channel should compare");
    assert!(
        metric.bounded_normalized_l1_error > HIGH_AGREEMENT_CHANNEL_THRESHOLD,
        "the fixture must clear the high-agreement threshold to reach shape classification"
    );
    metric
}

/// A genuine event-time shift, and a *large* one: a five-tick square wave whose
/// candidate switches two ticks early spends 40% of the horizon disagreeing.
/// Every mismatched sample still sits within two ticks of a transition and no
/// level hold loses its majority, so the shape stays `EventTimeMismatch`. The
/// share is not what decides this.
#[test]
fn event_shift_confined_to_transitions_stays_event_time_mismatch() {
    let square = |lead: usize| step_hold_series(103, 0.01, move |k| ((k + lead) / 5) % 2 == 1);
    let metric = discrete_channel_metric(&square(2), &square(0));

    assert!(
        (metric.mean_abs_error - 0.4).abs() < 0.02,
        "fixture must disagree over ~40% of the horizon, got {}",
        metric.mean_abs_error
    );
    assert_eq!(metric.shape, TraceDeviationShape::EventTimeMismatch);
}

/// The hole the per-hold rule closes. The candidate tracks the reference for the
/// first half of the run and then holds the opposite level across four whole
/// ten-tick plateaus. That is 45% of the horizon — under the horizon-level cap
/// the old rule applied, and it visits only levels the reference also reaches,
/// so the old rule called it `EventTimeMismatch`. No event instant can move a
/// level the reference holds for a whole plateau, so it is a value
/// disagreement.
#[test]
fn sustained_level_disagreement_across_whole_holds_is_not_event_time_mismatch() {
    let reference = step_hold_series(100, 0.01, |k| (k / 10) % 2 == 1);
    let candidate = step_hold_series(100, 0.01, |k| ((k / 10) % 2 == 1) != (k >= 55));
    let metric = discrete_channel_metric(&candidate, &reference);

    assert!(
        metric.mean_abs_error < EVENT_MISMATCH_MAX_HOLD_DISAGREEMENT_SHARE,
        "fixture must stay under the share the old horizon-level cap allowed, got {}",
        metric.mean_abs_error
    );
    assert_eq!(metric.shape, TraceDeviationShape::DiscreteLevelDisagreement);
}

/// Boundary: a displacement that eats exactly half of the hold it moves into is
/// still a displacement. Switching at 0.75 against a reference that switches at
/// 0.5 consumes 0.25 of the reference's 0.5-long second hold.
#[test]
fn a_hold_disagreeing_for_exactly_half_its_span_is_still_event_time_mismatch() {
    let reference = step_hold_series(8, 0.125, |k| k >= 4);
    let candidate = step_hold_series(8, 0.125, |k| k >= 6);
    let metric = discrete_channel_metric(&candidate, &reference);

    assert_eq!(metric.shape, TraceDeviationShape::EventTimeMismatch);
}

/// One tick past that boundary the same fixture is a level disagreement, and it
/// gets there while still disagreeing over only 37.5% of the horizon — the
/// horizon-level cap cannot see the difference between this and the case above.
#[test]
fn a_hold_disagreeing_for_more_than_half_its_span_is_a_level_disagreement() {
    let reference = step_hold_series(8, 0.125, |k| k >= 4);
    let candidate = step_hold_series(8, 0.125, |k| k >= 7);
    let metric = discrete_channel_metric(&candidate, &reference);

    assert!(
        metric.mean_abs_error < EVENT_MISMATCH_MAX_HOLD_DISAGREEMENT_SHARE,
        "fixture must stay under the share the old horizon-level cap allowed, got {}",
        metric.mean_abs_error
    );
    assert_eq!(metric.shape, TraceDeviationShape::DiscreteLevelDisagreement);
}

/// The corpus case, at the shape the landed traces have.
/// `Modelica.Electrical.Analog.Examples.CharacteristicIdealDiodes` switches
/// `Ideal.off` at mid-horizon in OpenModelica and holds it; our trace holds the
/// opposite level until the final sample. That is 0.498 of the horizon — under
/// the old 0.50 cap by 0.002, which is why a diode that conducts for the entire
/// second half of the run reported as an event-timing artifact. Measured against
/// the hold it lands in it is 0.996.
///
/// The label also has to be the level disagreement it is: the numeric ladder
/// below the timing gate would have claimed it as a `ScaleError`, fitting a
/// least-squares gain of 0.002 to a Boolean.
#[test]
fn a_discrete_level_held_past_the_reference_switch_is_a_level_disagreement() {
    let reference = step_hold_series(500, 0.002, |k| k >= 250);
    let candidate = step_hold_series(500, 0.002, |k| k >= 499);
    let metric = discrete_channel_metric(&candidate, &reference);

    assert!(
        (metric.mean_abs_error - 0.498).abs() < 1.0e-9,
        "fixture must reproduce the landed 0.498 disagreement share, got {}",
        metric.mean_abs_error
    );
    assert!(
        metric.mean_abs_error < EVENT_MISMATCH_MAX_HOLD_DISAGREEMENT_SHARE,
        "the landed channel cleared the old horizon-level cap; the fixture must too"
    );
    assert_eq!(metric.shape, TraceDeviationShape::DiscreteLevelDisagreement);
}

#[test]
fn model_score_uses_median_bounded_l1() {
    let rumoca = trace(
        "M",
        vec![0.0, 0.5, 1.0],
        vec!["x", "y", "z"],
        vec![
            vec![0.0, 1.0, 2.0],
            vec![0.05, 1.05, 2.05],
            vec![0.5, 1.5, 2.5],
        ],
    );
    let omc = trace(
        "M",
        vec![0.0, 0.5, 1.0],
        vec!["x", "y", "z"],
        vec![
            vec![0.0, 1.0, 2.0],
            vec![0.0, 1.0, 2.0],
            vec![0.0, 1.0, 2.0],
        ],
    );

    let metric = compare_model_traces("M", &rumoca, &omc, None).expect("model compare");
    assert_eq!(metric.compared_variables, 3);
    let mut channel_scores = metric
        .worst_variables
        .iter()
        .map(|channel| channel.bounded_normalized_l1_error)
        .collect::<Vec<_>>();
    channel_scores.sort_by(|a, b| a.partial_cmp(b).unwrap_or(std::cmp::Ordering::Equal));
    let expected_median = median_of_sorted(&channel_scores).expect("median");
    assert!((metric.bounded_normalized_l1_score - expected_median).abs() < 1.0e-15);
    assert!(metric.bounded_normalized_l1_score > 0.0);
    assert!(!metric.worst_variables.is_empty());
    assert_eq!(
        metric.channel_high_count + metric.channel_minor_count + metric.channel_deviation_count,
        metric.compared_variables
    );
    assert!(metric.channel_violation_mass >= 0.0);
}

#[test]
fn compare_model_requires_common_variables() {
    let rumoca = trace("M", vec![0.0, 1.0], vec!["x"], vec![vec![0.0, 1.0]]);
    let omc = trace("M", vec![0.0, 1.0], vec!["z"], vec![vec![0.0, 1.0]]);
    let err = compare_model_traces("M", &rumoca, &omc, None).expect_err("no common vars");
    assert!(matches!(err, TraceCompareError::NoCommonVariables));
}

fn assert_malformed_trace(error: TraceCompareError, expected_reason: &str) {
    match error {
        TraceCompareError::MalformedTrace { reason, .. } => assert!(
            reason.contains(expected_reason),
            "malformed-trace reason `{reason}` did not contain `{expected_reason}`"
        ),
        other => panic!("expected malformed trace, got {other}"),
    }
}

#[test]
fn compare_model_rejects_nonfinite_and_decreasing_time_axes() {
    let valid = trace("M", vec![0.0, 1.0], vec!["x"], vec![vec![0.0, 1.0]]);
    let nonfinite = trace("M", vec![0.0, f64::NAN], vec!["x"], vec![vec![0.0, 1.0]]);
    assert_malformed_trace(
        compare_model_traces("M", &nonfinite, &valid, None)
            .expect_err("non-finite time axis must fail closed"),
        "not finite",
    );

    let decreasing = trace("M", vec![1.0, 0.0], vec!["x"], vec![vec![1.0, 0.0]]);
    assert_malformed_trace(
        compare_model_traces("M", &decreasing, &valid, None)
            .expect_err("decreasing time axis must fail closed"),
        "regressed",
    );
}

#[test]
fn compare_model_rejects_nonrectangular_channel_data() {
    let valid = trace("M", vec![0.0, 1.0], vec!["x"], vec![vec![0.0, 1.0]]);
    let width_mismatch = trace("M", vec![0.0, 1.0], vec!["x", "y"], vec![vec![0.0, 1.0]]);
    assert_malformed_trace(
        compare_model_traces("M", &width_mismatch, &valid, None)
            .expect_err("channel width mismatch must fail closed"),
        "channel names do not match",
    );

    let length_mismatch = trace("M", vec![0.0, 1.0], vec!["x"], vec![vec![0.0]]);
    assert_malformed_trace(
        compare_model_traces("M", &length_mismatch, &valid, None)
            .expect_err("channel length mismatch must fail closed"),
        "values for 2 time rows",
    );
}

#[test]
fn compare_model_rejects_duplicate_channel_names() {
    let valid = trace("M", vec![0.0, 1.0], vec!["x"], vec![vec![0.0, 1.0]]);
    let duplicate = trace(
        "M",
        vec![0.0, 1.0],
        vec!["x", "x"],
        vec![vec![0.0, 1.0], vec![0.0, 1.0]],
    );
    assert_malformed_trace(
        compare_model_traces("M", &duplicate, &valid, None)
            .expect_err("duplicate channel names must fail closed"),
        "duplicate channel name",
    );
}

#[test]
fn trajectory_and_initial_metric_use_settled_exact_start_time_value() {
    let rumoca = trace("M", vec![0.0, 0.1], vec!["x"], vec![vec![1.0, 1.0]]);
    let omc = trace(
        "M",
        vec![0.0, 0.0, 0.1],
        vec!["x"],
        vec![vec![0.0, 1.0, 1.0]],
    );
    let metric = compare_model_traces("M", &rumoca, &omc, None).expect("model compare");
    assert!(
        metric.bounded_normalized_l1_score < 1.0e-12,
        "trajectory comparison should use the settled event value"
    );
    assert_eq!(metric.initial_condition.deviation_count, 0);
    assert_eq!(metric.initial_condition.high_count, 1);
}

#[test]
fn common_left_limit_is_not_replaced_by_different_start_event_grids() {
    let rumoca = trace(
        "M",
        vec![0.0, 2.0e-11, 0.1],
        vec!["off"],
        vec![vec![0.0, 1.0, 1.0]],
    );
    let omc = trace(
        "M",
        vec![0.0, 6.0e-21, 6.0e-21, 0.1],
        vec!["off"],
        vec![vec![0.0, 0.0, 1.0, 1.0]],
    );

    let metric = compare_model_traces("M", &rumoca, &omc, None).expect("model compare");

    assert_eq!(metric.initial_condition.channels_compared, 1);
    assert_eq!(metric.initial_condition.high_count, 1);
    assert_eq!(metric.initial_condition.deviation_count, 0);
    assert_eq!(metric.worst_variables[0].initial_abs_error, Some(0.0));
}

#[test]
fn exact_start_time_event_rows_settle_before_initial_comparison() {
    let rumoca = trace("M", vec![0.0, 0.1], vec!["step.y"], vec![vec![1.0, 1.0]]);
    let omc = trace(
        "M",
        vec![0.0, 0.0, 0.0, 0.1],
        vec!["step.y"],
        vec![vec![0.0, 0.0, 1.0, 1.0]],
    );

    let metric = compare_model_traces("M", &rumoca, &omc, None).expect("model compare");

    assert_eq!(metric.initial_condition.channels_compared, 1);
    assert_eq!(metric.initial_condition.high_count, 1);
    assert_eq!(metric.initial_condition.deviation_count, 0);
    assert_eq!(metric.worst_variables[0].initial_abs_error, Some(0.0));
}

#[test]
fn discrete_channel_uses_step_hold_interpolation() {
    let metric = compare_lone_channel(
        "q",
        ChannelSeries::new(&[0.0, 1.0], &[Some(0.0), Some(1.0)]),
        ChannelSeries::new(&[0.0, 0.5, 1.0], &[Some(0.0), Some(0.0), Some(1.0)]),
        ChannelRule::pointwise(true),
    )
    .expect("channel compare");
    assert!(
        metric.bounded_normalized_l1_error < 1.0e-12,
        "step-hold should avoid synthetic mid-step interpolation error for discrete channels"
    );
}

#[test]
fn event_discontinuous_real_channel_uses_step_hold_interpolation() {
    let rumoca = SimTrace {
        required_channels: Vec::new(),
        experiment: None,
        model_name: Some("M".to_string()),
        times: vec![0.0, 1.0],
        names: vec!["y".to_string()],
        data: vec![vec![Some(0.0), Some(1.0)]],
        variable_meta: Some(vec![SimTraceVariableMeta {
            name: "y".to_string(),
            role: Some("output".to_string()),
            value_type: Some("Real".to_string()),
            variability: Some("continuous".to_string()),
            time_domain: Some("event-discontinuous".to_string()),
            state_coordinate: None,
            phasor: None,
        }]),
        certification_profile: None,
        termination: None,
    };
    let omc = SimTrace {
        required_channels: Vec::new(),
        experiment: None,
        model_name: Some("M".to_string()),
        times: vec![0.0, 0.5, 1.0],
        names: vec!["y".to_string()],
        data: vec![vec![Some(0.0), Some(0.0), Some(1.0)]],
        variable_meta: None,
        certification_profile: None,
        termination: None,
    };

    let metric = compare_model_traces("M", &rumoca, &omc, None)
        .expect("event-discontinuous Real trace should compare");
    assert!(
        metric.bounded_normalized_l1_score < 1.0e-12,
        "event-discontinuous Real channels should avoid synthetic linear ramp error"
    );
}

#[test]
fn discrete_only_model_traces_contribute_to_metrics() {
    let rumoca = SimTrace {
        required_channels: Vec::new(),
        experiment: None,
        model_name: Some("M".to_string()),
        times: vec![0.0, 1.0],
        names: vec!["q".to_string()],
        data: vec![vec![Some(0.0), Some(1.0)]],
        variable_meta: Some(vec![SimTraceVariableMeta {
            name: "q".to_string(),
            role: Some("algebraic".to_string()),
            value_type: Some("Boolean".to_string()),
            variability: Some("discrete".to_string()),
            time_domain: Some("event-discrete".to_string()),
            state_coordinate: None,
            phasor: None,
        }]),
        certification_profile: None,
        termination: None,
    };
    let omc = SimTrace {
        required_channels: Vec::new(),
        experiment: None,
        model_name: Some("M".to_string()),
        times: vec![0.0, 0.5, 1.0],
        names: vec!["q".to_string()],
        data: vec![vec![Some(0.0), Some(0.0), Some(1.0)]],
        variable_meta: Some(vec![SimTraceVariableMeta {
            name: "q".to_string(),
            role: Some("algebraic".to_string()),
            value_type: Some("Boolean".to_string()),
            variability: Some("discrete".to_string()),
            time_domain: Some("event-discrete".to_string()),
            state_coordinate: None,
            phasor: None,
        }]),
        certification_profile: None,
        termination: None,
    };

    let metric = compare_model_traces("M", &rumoca, &omc, None)
        .expect("discrete-only traces should still produce comparison metrics");
    assert_eq!(metric.compared_variables, 1);
    assert_eq!(metric.samples_compared, 4);
    assert!(metric.bounded_normalized_l1_score < 1.0e-12);
}

#[test]
fn initial_condition_stats_use_first_comparable_sample() {
    let rumoca = trace(
        "M",
        vec![0.0, 0.5, 1.0],
        vec!["x", "y"],
        vec![vec![1.0, 1.0, 1.0], vec![2.0, 2.0, 2.0]],
    );
    let omc = trace(
        "M",
        vec![0.0, 0.5, 1.0],
        vec!["x", "y"],
        vec![vec![0.0, 1.0, 1.0], vec![2.0, 2.0, 2.0]],
    );

    let metric = compare_model_traces("M", &rumoca, &omc, None).expect("model compare");

    assert_eq!(metric.initial_condition.channels_compared, 2);
    assert_eq!(metric.initial_condition.high_count, 1);
    assert_eq!(metric.initial_condition.deviation_count, 1);
    assert!(metric.initial_condition.violation_mass_total > 0.0);
    assert!(
        metric
            .worst_variables
            .iter()
            .any(|channel| channel.initial_bounded_normalized_error.is_some())
    );
}

#[test]
fn agreement_band_thresholds_classify_score_as_expected() {
    assert_eq!(
        classify_trace_score(0.01, 0.02, 0.05),
        AgreementBand::HighAgreement
    );
    assert_eq!(
        classify_trace_score(0.03, 0.02, 0.05),
        AgreementBand::MinorAgreement
    );
    assert_eq!(
        classify_trace_score(0.2, 0.02, 0.05),
        AgreementBand::Deviation
    );
}

#[test]
fn agreement_band_thresholds_classify_model_rollups_as_expected() {
    let high_metric = ModelDeviationMetric {
        model_name: "high".to_string(),
        compared_variables: 1,
        samples_compared: 2,
        bounded_normalized_l1_score: 0.01,
        mean_channel_bounded_normalized_l1: 0.009,
        max_channel_bounded_normalized_l1: 0.04,
        channel_high_count: 1,
        channel_minor_count: 0,
        channel_deviation_count: 0,
        channel_severe_count: 0,
        channel_high_percent: 1.0,
        channel_minor_percent: 0.0,
        channel_deviation_percent: 0.0,
        channel_severe_percent: 0.0,
        channel_violation_mass: 0.0,
        initial_condition: InitialConditionStats::default(),
        worst_variables: Vec::new(),
        ..ModelDeviationMetric::default()
    };
    assert_eq!(
        classify_trace_metric(
            &high_metric,
            HIGH_AGREEMENT_MAX_CHANNEL_THRESHOLD,
            HIGH_AGREEMENT_MEAN_CHANNEL_THRESHOLD,
            MINOR_AGREEMENT_MAX_CHANNEL_THRESHOLD,
            MINOR_AGREEMENT_MEAN_CHANNEL_THRESHOLD
        ),
        AgreementBand::HighAgreement
    );

    let near_metric = ModelDeviationMetric {
        model_name: "near".to_string(),
        compared_variables: 1,
        samples_compared: 2,
        bounded_normalized_l1_score: 0.01,
        mean_channel_bounded_normalized_l1: 0.03,
        max_channel_bounded_normalized_l1: 0.12,
        channel_high_count: 0,
        channel_minor_count: 1,
        channel_deviation_count: 0,
        channel_severe_count: 0,
        channel_high_percent: 0.0,
        channel_minor_percent: 1.0,
        channel_deviation_percent: 0.0,
        channel_severe_percent: 0.0,
        channel_violation_mass: 0.0,
        initial_condition: InitialConditionStats::default(),
        worst_variables: Vec::new(),
        ..ModelDeviationMetric::default()
    };
    assert_eq!(
        classify_trace_metric(
            &near_metric,
            HIGH_AGREEMENT_MAX_CHANNEL_THRESHOLD,
            HIGH_AGREEMENT_MEAN_CHANNEL_THRESHOLD,
            MINOR_AGREEMENT_MAX_CHANNEL_THRESHOLD,
            MINOR_AGREEMENT_MEAN_CHANNEL_THRESHOLD
        ),
        AgreementBand::MinorAgreement
    );

    let deviation_metric = ModelDeviationMetric {
        model_name: "deviation".to_string(),
        compared_variables: 1,
        samples_compared: 2,
        bounded_normalized_l1_score: 0.01,
        mean_channel_bounded_normalized_l1: 0.01,
        max_channel_bounded_normalized_l1: 0.30,
        channel_high_count: 0,
        channel_minor_count: 0,
        channel_deviation_count: 1,
        channel_severe_count: 0,
        channel_high_percent: 0.0,
        channel_minor_percent: 0.0,
        channel_deviation_percent: 1.0,
        channel_severe_percent: 0.0,
        channel_violation_mass: 0.1,
        initial_condition: InitialConditionStats::default(),
        worst_variables: Vec::new(),
        ..ModelDeviationMetric::default()
    };
    assert_eq!(
        classify_trace_metric(
            &deviation_metric,
            HIGH_AGREEMENT_MAX_CHANNEL_THRESHOLD,
            HIGH_AGREEMENT_MEAN_CHANNEL_THRESHOLD,
            MINOR_AGREEMENT_MAX_CHANNEL_THRESHOLD,
            MINOR_AGREEMENT_MEAN_CHANNEL_THRESHOLD
        ),
        AgreementBand::Deviation
    );
}

#[test]
fn synthetic_metrics_produce_expected_agreement_counts() {
    let high_rumoca = trace(
        "high",
        vec![0.0, 0.5, 1.0],
        vec!["x"],
        vec![vec![1.0, 1.0, 1.0]],
    );
    let high_omc = trace(
        "high",
        vec![0.0, 0.5, 1.0],
        vec!["x"],
        vec![vec![1.0, 1.0, 1.0]],
    );
    let high = compare_model_traces("high", &high_rumoca, &high_omc, None).expect("high compare");

    let minor_rumoca = trace(
        "minor",
        vec![0.0, 0.5, 1.0],
        vec!["x", "y", "z"],
        vec![
            vec![0.2, 1.2, 2.2],
            vec![1.0, 1.0, 1.0],
            vec![2.0, 2.0, 2.0],
        ],
    );
    let minor_omc = trace(
        "minor",
        vec![0.0, 0.5, 1.0],
        vec!["x", "y", "z"],
        vec![
            vec![0.0, 1.0, 2.0],
            vec![1.0, 1.0, 1.0],
            vec![2.0, 2.0, 2.0],
        ],
    );
    let minor =
        compare_model_traces("minor", &minor_rumoca, &minor_omc, None).expect("minor compare");
    assert!(minor.max_channel_bounded_normalized_l1 <= MINOR_AGREEMENT_MAX_CHANNEL_THRESHOLD);
    assert!(minor.max_channel_bounded_normalized_l1 > HIGH_AGREEMENT_MAX_CHANNEL_THRESHOLD);
    assert!(minor.mean_channel_bounded_normalized_l1 <= MINOR_AGREEMENT_MEAN_CHANNEL_THRESHOLD);

    let dev_rumoca = trace(
        "dev",
        vec![0.0, 0.5, 1.0],
        vec!["x"],
        vec![vec![1.0, 2.0, 3.0]],
    );
    let dev_omc = trace(
        "dev",
        vec![0.0, 0.5, 1.0],
        vec!["x"],
        vec![vec![0.0, 1.0, 2.0]],
    );
    let dev = compare_model_traces("dev", &dev_rumoca, &dev_omc, None).expect("dev compare");
    assert!(dev.max_channel_bounded_normalized_l1 > MINOR_AGREEMENT_MAX_CHANNEL_THRESHOLD);

    let metrics = [high, minor, dev];
    let counts = count_agreement_bands_default(metrics.iter());
    assert_eq!(counts.high_agreement, 1);
    assert_eq!(counts.minor_agreement, 1);
    assert_eq!(counts.deviation, 1);
}

#[test]
fn channel_distribution_thresholds_classify_model_as_expected() {
    let high = channel_distribution_metric("high", 9, 1, 0, 0);
    assert_eq!(
        classify_trace_metric_channel_distribution(
            &high,
            MODEL_HIGH_MIN_HIGH_CHANNEL_SHARE,
            MODEL_HIGH_MAX_DEVIATION_CHANNEL_SHARE,
            MODEL_MINOR_MIN_HIGH_PLUS_MINOR_CHANNEL_SHARE,
            MODEL_MINOR_MAX_DEVIATION_CHANNEL_SHARE
        ),
        AgreementBand::HighAgreement
    );

    let near = channel_distribution_metric("near", 4, 5, 1, 0);
    assert_eq!(
        classify_trace_metric_channel_distribution(
            &near,
            MODEL_HIGH_MIN_HIGH_CHANNEL_SHARE,
            MODEL_HIGH_MAX_DEVIATION_CHANNEL_SHARE,
            MODEL_MINOR_MIN_HIGH_PLUS_MINOR_CHANNEL_SHARE,
            MODEL_MINOR_MAX_DEVIATION_CHANNEL_SHARE
        ),
        AgreementBand::MinorAgreement
    );

    let near_exact_boundary = channel_distribution_metric("near-exact-boundary", 2, 7, 1, 0);
    assert_eq!(
        classify_trace_metric_channel_distribution(
            &near_exact_boundary,
            MODEL_HIGH_MIN_HIGH_CHANNEL_SHARE,
            MODEL_HIGH_MAX_DEVIATION_CHANNEL_SHARE,
            MODEL_MINOR_MIN_HIGH_PLUS_MINOR_CHANNEL_SHARE,
            MODEL_MINOR_MAX_DEVIATION_CHANNEL_SHARE
        ),
        AgreementBand::MinorAgreement
    );

    let deviation = channel_distribution_metric("deviation", 2, 5, 3, 1);
    assert_eq!(
        classify_trace_metric_channel_distribution(
            &deviation,
            MODEL_HIGH_MIN_HIGH_CHANNEL_SHARE,
            MODEL_HIGH_MAX_DEVIATION_CHANNEL_SHARE,
            MODEL_MINOR_MIN_HIGH_PLUS_MINOR_CHANNEL_SHARE,
            MODEL_MINOR_MAX_DEVIATION_CHANNEL_SHARE
        ),
        AgreementBand::Deviation
    );

    let one_hidden_deviation = channel_distribution_metric("one-hidden-deviation", 1000, 0, 1, 0);
    assert_eq!(
        classify_trace_metric_channel_distribution(
            &one_hidden_deviation,
            MODEL_HIGH_MIN_HIGH_CHANNEL_SHARE,
            MODEL_HIGH_MAX_DEVIATION_CHANNEL_SHARE,
            MODEL_MINOR_MIN_HIGH_PLUS_MINOR_CHANNEL_SHARE,
            MODEL_MINOR_MAX_DEVIATION_CHANNEL_SHARE
        ),
        AgreementBand::MinorAgreement,
        "one wrong observable cannot be strict-high, however many aliases surround it"
    );
}

fn channel_distribution_metric(
    name: &str,
    high: usize,
    minor: usize,
    deviation: usize,
    severe: usize,
) -> ModelDeviationMetric {
    let total = high + minor + deviation;
    let total = total.max(1) as f64;
    ModelDeviationMetric {
        model_name: name.to_string(),
        compared_variables: total as usize,
        samples_compared: total as usize,
        bounded_normalized_l1_score: 0.0,
        mean_channel_bounded_normalized_l1: 0.0,
        max_channel_bounded_normalized_l1: 0.0,
        channel_high_count: high,
        channel_minor_count: minor,
        channel_deviation_count: deviation,
        channel_severe_count: severe,
        channel_high_percent: high as f64 / total,
        channel_minor_percent: minor as f64 / total,
        channel_deviation_percent: deviation as f64 / total,
        channel_severe_percent: severe as f64 / total,
        channel_violation_mass: deviation as f64,
        initial_condition: InitialConditionStats::default(),
        worst_variables: Vec::new(),
        ..ModelDeviationMetric::default()
    }
}

fn fixture_path(rel: &str) -> PathBuf {
    let local = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests")
        .join("fixtures")
        .join("sim_traces")
        .join(rel);
    if local.is_file() {
        return local;
    }
    let shared = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("..")
        .join("rumoca")
        .join("tests")
        .join("fixtures")
        .join("sim_traces")
        .join(rel);
    if shared.is_file() {
        return shared;
    }
    local
}

#[test]
fn curated_fixture_traces_produce_expected_agreement_counts() {
    let pairs = vec![
        ("high_agreement", "Modelica.Fixture.HighAgreement"),
        ("minor_agreement", "Modelica.Fixture.MinorAgreement"),
        ("deviation", "Modelica.Fixture.Deviation"),
    ];
    let mut metrics = Vec::new();
    for (slug, model_name) in pairs {
        let rumoca = load_trace_json(&fixture_path(&format!("rumoca/{slug}.json")))
            .expect("load rumoca curated fixture trace");
        let omc = load_trace_json(&fixture_path(&format!("omc/{slug}.json")))
            .expect("load omc curated fixture trace");
        let metric = compare_model_traces(model_name, &rumoca, &omc, None)
            .expect("compare curated fixture traces should succeed");
        metrics.push(metric);
    }

    let counts = count_agreement_bands_default(metrics.iter());
    assert_eq!(counts.high_agreement, 1);
    assert_eq!(counts.minor_agreement, 0);
    assert_eq!(counts.deviation, 2);
}

/// Constant-zero reference channels (a grounded current, a disabled actuator)
/// used to divide solver noise by the old `1e-12` floor and report a *severe*
/// deviation. They must now normalize against the absolute tolerance floor.
#[test]
fn constant_zero_reference_channel_is_not_severe() {
    let len = 101;
    let (times, rumoca_values) = ramp_series(len, |t| 1.0e-9 * (t * 37.0).sin());
    let omc_values = vec![Some(0.0); len];

    let metric = compare_lone_channel(
        "ground.p.i",
        ChannelSeries::new(&times, &rumoca_values),
        ChannelSeries::new(&times, &omc_values),
        ChannelRule::pointwise(false),
    )
    .expect("channel should compare");

    assert!(metric.normalization_scale >= CONTINUOUS_ABSOLUTE_SCALE_FLOOR);
    assert!(
        metric.bounded_normalized_l1_error < HIGH_AGREEMENT_CHANNEL_THRESHOLD,
        "1e-9 noise against a zero reference must not read as a deviation, got {}",
        metric.bounded_normalized_l1_error
    );
    assert_eq!(metric.shape, TraceDeviationShape::WithinTolerance);
}

/// A small but non-zero constant reference normalizes against its own
/// magnitude, not the absolute floor, so real relative error stays visible.
#[test]
fn small_constant_reference_uses_magnitude_floor() {
    let len = 21;
    let times = (0..len)
        .map(|i| i as f64 / (len - 1) as f64)
        .collect::<Vec<_>>();
    let omc_values = vec![Some(1.0e-3); len];
    let rumoca_values = vec![Some(1.1e-3); len];

    let metric = compare_lone_channel(
        "leakage.i",
        ChannelSeries::new(&times, &rumoca_values),
        ChannelSeries::new(&times, &omc_values),
        ChannelRule::pointwise(false),
    )
    .expect("channel should compare");

    let expected_scale = MAGNITUDE_SCALE_FRACTION * 1.0e-3;
    assert!((metric.normalization_scale - expected_scale).abs() < 1.0e-15);
    assert!(metric.normalization_scale > CONTINUOUS_ABSOLUTE_SCALE_FLOOR);
    assert!(
        metric.bounded_normalized_l1_error > MINOR_AGREEMENT_CHANNEL_THRESHOLD,
        "a 10% relative error must still be reported, got {}",
        metric.bounded_normalized_l1_error
    );
}

/// Well-scaled channels keep the historical range-based normalization exactly.
#[test]
fn genuine_deviation_on_large_signal_is_unchanged() {
    let len = 11;
    let (times, omc_values) = ramp_series(len, |t| 10.0 * t);
    let rumoca_values = omc_values
        .iter()
        .map(|value| value.map(|v| v + 4.0))
        .collect::<Vec<_>>();

    let metric = compare_lone_channel(
        "x",
        ChannelSeries::new(&times, &rumoca_values),
        ChannelSeries::new(&times, &omc_values),
        ChannelRule::pointwise(false),
    )
    .expect("channel should compare");

    assert_eq!(metric.normalization_scale, metric.reference_range);
    assert!(metric.reference_range > 1.0);
    let expected_normalized = metric.mean_abs_error / metric.reference_range;
    assert!(
        (metric.normalized_l1_error - expected_normalized).abs() < 1.0e-15,
        "range-normalized channels must be bit-for-bit unchanged"
    );
}

/// The degenerate-reference taxonomy bucket must survive the higher floor: it
/// is now keyed on the raw reference statistics instead of the flooring value.
#[test]
fn missing_channel_mapping_shape_still_reachable() {
    let times = vec![0.0, 0.25, 0.5, 0.75, 1.0];
    let rumoca_values = vec![Some(5.0), Some(-5.0), Some(5.0), Some(-5.0), Some(5.0)];
    let omc_values = vec![Some(0.0); 5];

    let metric = compare_lone_channel(
        "unmapped",
        ChannelSeries::new(&times, &rumoca_values),
        ChannelSeries::new(&times, &omc_values),
        ChannelRule::pointwise(false),
    )
    .expect("channel should compare");

    assert_eq!(
        metric.shape,
        TraceDeviationShape::MissingOrWrongChannelMapping
    );
}

/// A *flat but non-zero* reference is just as unable to explain a large
/// residual as a flat zero one, so it belongs in the same bucket. Requiring the
/// magnitude to also be near zero silently demoted these channels to `Unknown`
/// and lost the mapping diagnosis that the pre-normalization implementation
/// (`normalization_scale <= 1e-11`) produced.
#[test]
fn flat_non_zero_reference_still_reports_channel_mapping() {
    let times = vec![0.0, 0.25, 0.5, 0.75, 1.0];
    // The reference never moves but sits at a non-zero level: the range is
    // degenerate, the magnitude is comfortably above the absolute floor.
    let omc_values = vec![Some(0.5); 5];
    let rumoca_values = vec![Some(5.0), Some(-5.0), Some(5.0), Some(-5.0), Some(5.0)];

    let metric = compare_lone_channel(
        "unmapped.level",
        ChannelSeries::new(&times, &rumoca_values),
        ChannelSeries::new(&times, &omc_values),
        ChannelRule::pointwise(false),
    )
    .expect("channel should compare");

    assert!(metric.reference_range < CONTINUOUS_ABSOLUTE_SCALE_FLOOR);
    assert!(
        metric.reference_magnitude > CONTINUOUS_ABSOLUTE_SCALE_FLOOR,
        "fixture must have a non-degenerate magnitude, got {}",
        metric.reference_magnitude
    );
    assert_eq!(
        metric.shape,
        TraceDeviationShape::MissingOrWrongChannelMapping,
        "a flat non-zero reference must stay in the mapping bucket"
    );
}

/// A DC-offset channel — level far above its p95-p05 spread, e.g. an absolute
/// temperature — must keep being normalized by its real dynamic range. Applying
/// the `0.05 * magnitude` term unconditionally divides by 5% of the *level*
/// instead, which hides genuine deviations.
#[test]
fn large_dc_offset_channel_still_reports_a_real_deviation() {
    let len = 41;
    // Reference: a 300 K baseline with a 1 K swing. magnitude/range is ~150,
    // far past the 20x point at which `0.05 * magnitude` overtakes the range.
    let (times, omc_values) = ramp_series(len, |t| 300.0 + (t * std::f64::consts::TAU).sin());
    // rumoca reproduces the baseline but gets 60% of the dynamics wrong.
    let (_, rumoca_values) = ramp_series(len, |t| 300.0 + 0.4 * (t * std::f64::consts::TAU).sin());

    let metric = compare_lone_channel(
        "wall.T",
        ChannelSeries::new(&times, &rumoca_values),
        ChannelSeries::new(&times, &omc_values),
        ChannelRule::pointwise(false),
    )
    .expect("channel should compare");

    assert!(
        metric.reference_magnitude > 20.0 * metric.reference_range,
        "fixture must actually be DC dominated: magnitude={}, range={}",
        metric.reference_magnitude,
        metric.reference_range
    );
    assert_eq!(
        metric.normalization_scale, metric.reference_range,
        "a channel with a usable range must normalize against that range, not \
         against 5% of its DC level"
    );
    // Against the range (~2 K) the 0.6 K mean error is a real deviation.
    // Against 5% of the 300 K level (15 K) it would score ~0.025 and be
    // silently filed as high agreement.
    assert!(
        metric.bounded_normalized_l1_error > HIGH_AGREEMENT_CHANNEL_THRESHOLD,
        "a 60% dynamic-range error on a DC-offset channel must still be reported, got {}",
        metric.bounded_normalized_l1_error
    );
}

fn channel_metric<'a>(metric: &'a ModelDeviationMetric, name: &str) -> &'a ChannelDeviationMetric {
    metric
        .worst_variables
        .iter()
        .find(|channel| channel.name == name)
        .unwrap_or_else(|| panic!("fixture must report channel {name}"))
}

#[test]
fn array_element_base_accepts_only_literal_subscripts() {
    assert_eq!(array_element_base("boxBody2.r_0[3]"), Some("boxBody2.r_0"));
    assert_eq!(array_element_base("frame_a.R.T[1,2]"), Some("frame_a.R.T"));
    assert_eq!(array_element_base("frame_a.R.T[1, 2]"), Some("frame_a.R.T"));
    assert_eq!(array_element_base("scalar"), None);
    assert_eq!(array_element_base("[1]"), None);
    assert_eq!(array_element_base("y[i]"), None);
    assert_eq!(array_element_base("y[]"), None);
    assert_eq!(array_element_base("y[1"), None);
}

/// A vector component whose reference is identically zero has neither a range
/// nor a level, so the metric used to divide its residual by a unit-free
/// `1e-6`. The same absolute residual then scored high agreement on one
/// component of a force and near-total disagreement on another. The scale of
/// such a component comes from its siblings, which Modelica guarantees share
/// its type and unit.
#[test]
fn information_free_array_element_normalizes_against_its_siblings() {
    let len = 21;
    let times = (0..len)
        .map(|i| i as f64 / (len - 1) as f64)
        .collect::<Vec<_>>();
    let big = times.iter().map(|t| 800.0 * t).collect::<Vec<_>>();
    let small = times.iter().map(|t| 400.0 * t).collect::<Vec<_>>();
    let omc = trace(
        "M",
        times.clone(),
        vec!["frame_b.f[1]", "frame_b.f[2]", "frame_b.f[3]", "loose"],
        vec![big.clone(), small.clone(), vec![0.0; len], vec![0.0; len]],
    );
    let rumoca = trace(
        "M",
        times.clone(),
        vec!["frame_b.f[1]", "frame_b.f[2]", "frame_b.f[3]", "loose"],
        vec![big, small, vec![2.9e-5; len], vec![2.9e-5; len]],
    );

    let metric = compare_model_traces("M", &rumoca, &omc, None).expect("model compare");
    let component = channel_metric(&metric, "frame_b.f[3]");
    let sibling_floor = component
        .reference_array_group_floor
        .expect("an array element with informative siblings must carry a group floor");
    assert_eq!(component.normalization_scale, sibling_floor);
    assert!(
        (sibling_floor - 360.0).abs() < 1.0,
        "the floor must be the *smallest* usable sibling range, got {sibling_floor}"
    );
    assert!(
        component.bounded_normalized_l1_error < HIGH_AGREEMENT_CHANNEL_THRESHOLD,
        "a 2.9e-5 N residual on a force whose siblings carry hundreds of newtons \
         is not a disagreement, got {}",
        component.bounded_normalized_l1_error
    );

    // The identical residual on a *scalar* zero channel has no measured scale
    // to fall back on and keeps the absolute floor: nothing is granted for
    // free, only what a sibling of the same quantity already earned.
    let scalar = channel_metric(&metric, "loose");
    assert_eq!(scalar.reference_array_group_floor, None);
    assert_eq!(scalar.normalization_scale, CONTINUOUS_ABSOLUTE_SCALE_FLOOR);
    assert!(scalar.bounded_normalized_l1_error > MINOR_AGREEMENT_CHANNEL_THRESHOLD);
}

/// The sibling floor is a scale, not an amnesty: an error that is large against
/// that scale is still reported. This is what stops the rule from crediting
/// agreement we have not earned.
#[test]
fn real_error_on_information_free_array_element_is_still_reported() {
    let len = 21;
    let times = (0..len)
        .map(|i| i as f64 / (len - 1) as f64)
        .collect::<Vec<_>>();
    let sibling = times.iter().map(|t| 400.0 * t).collect::<Vec<_>>();
    let omc = trace(
        "M",
        times.clone(),
        vec!["frame_b.f[1]", "frame_b.f[2]"],
        vec![sibling.clone(), vec![0.0; len]],
    );
    let rumoca = trace(
        "M",
        times.clone(),
        vec!["frame_b.f[1]", "frame_b.f[2]"],
        vec![sibling, vec![200.0; len]],
    );

    let metric = compare_model_traces("M", &rumoca, &omc, None).expect("model compare");
    let component = channel_metric(&metric, "frame_b.f[2]");
    assert!(
        component.bounded_normalized_l1_error > MINOR_AGREEMENT_CHANNEL_THRESHOLD,
        "a 200 N residual against a 360 N sibling scale must stay a deviation, got {}",
        component.bounded_normalized_l1_error
    );
}

/// The smallest usable sibling range wins, so a degenerate component is never
/// granted more tolerance than the least tolerant component of its own array.
#[test]
fn array_group_floor_takes_the_smallest_usable_sibling_range() {
    let len = 21;
    let times = (0..len)
        .map(|i| i as f64 / (len - 1) as f64)
        .collect::<Vec<_>>();
    let loud = times.iter().map(|t| 1000.0 * t).collect::<Vec<_>>();
    let quiet = times.iter().map(|t| 0.01 * t).collect::<Vec<_>>();
    let omc = trace(
        "M",
        times.clone(),
        vec!["s.v[1]", "s.v[2]", "s.v[3]"],
        vec![loud.clone(), quiet.clone(), vec![0.0; len]],
    );
    let rumoca = trace(
        "M",
        times.clone(),
        vec!["s.v[1]", "s.v[2]", "s.v[3]"],
        vec![loud, quiet, vec![5.0e-3; len]],
    );

    let metric = compare_model_traces("M", &rumoca, &omc, None).expect("model compare");
    let component = channel_metric(&metric, "s.v[3]");
    assert!(
        component.normalization_scale < 0.02,
        "the quiet sibling must set the floor, got {}",
        component.normalization_scale
    );
    assert!(
        component.bounded_normalized_l1_error > MINOR_AGREEMENT_CHANNEL_THRESHOLD,
        "a 5e-3 residual against a 0.009 sibling scale is a deviation, got {}",
        component.bounded_normalized_l1_error
    );
}

/// An array element that *does* carry a level keeps normalizing against its own
/// magnitude: the sibling floor only replaces the unit-free constant, it never
/// displaces a scale measured from the channel itself.
#[test]
fn array_element_with_a_level_keeps_its_own_magnitude_scale() {
    let len = 21;
    let times = (0..len)
        .map(|i| i as f64 / (len - 1) as f64)
        .collect::<Vec<_>>();
    let sibling = times.iter().map(|t| 100.0 * t).collect::<Vec<_>>();
    let omc = trace(
        "M",
        times.clone(),
        vec!["s.v[1]", "s.v[2]"],
        vec![sibling.clone(), vec![0.5; len]],
    );
    let rumoca = trace(
        "M",
        times.clone(),
        vec!["s.v[1]", "s.v[2]"],
        vec![sibling, vec![5.0; len]],
    );

    let metric = compare_model_traces("M", &rumoca, &omc, None).expect("model compare");
    let component = channel_metric(&metric, "s.v[2]");
    let expected_scale = MAGNITUDE_SCALE_FRACTION * 0.5;
    assert!(
        (component.normalization_scale - expected_scale).abs() < 1.0e-15,
        "a flat non-zero element must keep 5% of its own level, got {}",
        component.normalization_scale
    );
    assert!(component.bounded_normalized_l1_error > MINOR_AGREEMENT_CHANNEL_THRESHOLD);
}

/// When no sibling carries a usable range either, there is still nothing to
/// measure and the absolute floor stands.
#[test]
fn array_without_a_usable_sibling_keeps_the_absolute_floor() {
    let len = 21;
    let times = (0..len)
        .map(|i| i as f64 / (len - 1) as f64)
        .collect::<Vec<_>>();
    let omc = trace(
        "M",
        times.clone(),
        vec!["s.v[1]", "s.v[2]"],
        vec![vec![0.0; len], vec![0.0; len]],
    );
    let rumoca = trace(
        "M",
        times.clone(),
        vec!["s.v[1]", "s.v[2]"],
        vec![vec![2.9e-5; len], vec![0.0; len]],
    );

    let metric = compare_model_traces("M", &rumoca, &omc, None).expect("model compare");
    let component = channel_metric(&metric, "s.v[1]");
    assert_eq!(component.reference_array_group_floor, None);
    assert_eq!(
        component.normalization_scale,
        CONTINUOUS_ABSOLUTE_SCALE_FLOOR
    );
    assert!(component.bounded_normalized_l1_error > MINOR_AGREEMENT_CHANNEL_THRESHOLD);
}

/// Discrete channels are scored in level units and neither feed nor consume the
/// continuous array floor.
#[test]
fn discrete_array_elements_ignore_the_group_floor() {
    let len = 3;
    let times = vec![0.0, 0.5, 1.0];
    let meta = |name: &str| SimTraceVariableMeta {
        name: name.to_string(),
        role: Some("algebraic".to_string()),
        value_type: Some("Real".to_string()),
        variability: Some("discrete".to_string()),
        time_domain: Some("event-discrete".to_string()),
        state_coordinate: None,
        phasor: None,
    };
    let names = vec!["q[1]".to_string(), "q[2]".to_string()];
    let omc = SimTrace {
        required_channels: Vec::new(),
        experiment: None,
        model_name: Some("M".to_string()),
        times: times.clone(),
        names: names.clone(),
        data: vec![
            vec![Some(0.0), Some(400.0), Some(800.0)],
            vec![Some(0.0); len],
        ],
        variable_meta: Some(vec![meta("q[1]"), meta("q[2]")]),
        certification_profile: None,
        termination: None,
    };
    let rumoca = SimTrace {
        required_channels: Vec::new(),
        experiment: None,
        model_name: Some("M".to_string()),
        times,
        names,
        data: vec![
            vec![Some(0.0), Some(400.0), Some(800.0)],
            vec![Some(0.5); len],
        ],
        variable_meta: Some(vec![meta("q[1]"), meta("q[2]")]),
        certification_profile: None,
        termination: None,
    };

    let metric = compare_model_traces("M", &rumoca, &omc, None).expect("model compare");
    let component = channel_metric(&metric, "q[2]");
    assert_eq!(component.reference_array_group_floor, None);
    assert_eq!(component.normalization_scale, DISCRETE_SCALE_FLOOR);
}

proptest! {
    /// The bounded score is a squashed ratio and must stay a probability-like
    /// number no matter how degenerate the inputs are.
    #[test]
    fn bounded_normalized_l1_error_is_always_in_unit_interval(
        rumoca_values in prop::collection::vec(-1.0e6_f64..1.0e6, 2..40),
        offset in -1.0e6_f64..1.0e6,
    ) {
        let len = rumoca_values.len();
        let times = (0..len).map(|i| i as f64 / (len - 1) as f64).collect::<Vec<_>>();
        let rumoca = rumoca_values.iter().map(|&v| Some(v)).collect::<Vec<_>>();
        let omc = rumoca_values.iter().map(|&v| Some(v + offset)).collect::<Vec<_>>();

        let metric = compare_lone_channel(
            "x",
            ChannelSeries::new(&times, &rumoca),
            ChannelSeries::new(&times, &omc),
            ChannelRule::pointwise(false),
        )
        .expect("channel should compare");

        prop_assert!(metric.normalization_scale.is_finite());
        prop_assert!(metric.normalization_scale > 0.0);
        prop_assert!((0.0..1.0).contains(&metric.bounded_normalized_l1_error));
        prop_assert!(metric.normalized_l1_error.is_finite());
    }

    /// Comparing a linear channel against itself on a refined grid must not
    /// manufacture error: the grid merge and interpolation have to be stable.
    #[test]
    fn channel_metric_is_invariant_under_grid_refinement(
        slope in -1.0e3_f64..1.0e3,
        intercept in -1.0e3_f64..1.0e3,
        refinement in 2usize..9,
    ) {
        let coarse_len = 5;
        let (coarse_times, coarse_values) =
            ramp_series(coarse_len, |t| slope * t + intercept);
        let fine_len = (coarse_len - 1) * refinement + 1;
        let (fine_times, fine_values) = ramp_series(fine_len, |t| slope * t + intercept);

        let metric = compare_lone_channel(
            "x",
            ChannelSeries::new(&coarse_times, &coarse_values),
            ChannelSeries::new(&fine_times, &fine_values),
            ChannelRule::pointwise(false),
        )
        .expect("channel should compare");

        prop_assert!(
            metric.bounded_normalized_l1_error < HIGH_AGREEMENT_CHANNEL_THRESHOLD,
            "grid refinement produced error {}",
            metric.bounded_normalized_l1_error
        );
    }

    /// Discrete channels keep their one-level floor: a level mismatch of one is
    /// a full disagreement, and a tiny reference spread must not inflate it.
    #[test]
    fn discrete_channel_scale_never_below_one(
        levels in prop::collection::vec(-4.0_f64..4.0, 2..30),
    ) {
        let scale = reference_scale(&levels, &levels, true, None);
        prop_assert!(scale.normalization_scale >= DISCRETE_SCALE_FLOOR);
        prop_assert!(scale.normalization_scale >= scale.range);
    }
}

#[test]
fn trace_metadata_carries_the_state_coordinate_source_of_a_simulated_variable() {
    let simulated = crate::SimVariableMeta {
        name: "$state_coordinates[2]".to_string(),
        role: "state".to_string(),
        is_state: true,
        value_type: Some("Real".to_string()),
        variability: Some("Continuous".to_string()),
        time_domain: Some("continuous-time".to_string()),
        unit: None,
        start: None,
        min: None,
        max: None,
        nominal: None,
        fixed: None,
        description: None,
        state_coordinate: Some(rumoca_ir_solve::SolveStateCoordinate {
            variable: "mass.s".to_string(),
            derivative_order: 1,
        }),
        phasor: None,
    };
    let meta = SimTraceVariableMeta::of(&simulated);
    assert_eq!(meta.name, "$state_coordinates[2]");
    assert_eq!(meta.role.as_deref(), Some("state"));
    let json = serde_json::to_value(&meta).expect("trace metadata serializes");
    assert_eq!(
        json["state_coordinate"],
        serde_json::json!({ "variable": "mass.s", "derivative_order": 1 })
    );
    let back: SimTraceVariableMeta = serde_json::from_value(json).expect("trace metadata decodes");
    assert_eq!(
        back.state_coordinate.map(|source| source.source_name()),
        Some("der(mass.s)".to_string())
    );

    let plain = SimTraceVariableMeta::of(&crate::SimVariableMeta {
        name: "y".to_string(),
        role: "algebraic".to_string(),
        is_state: false,
        state_coordinate: None,
        phasor: None,
        ..simulated
    });
    let json = serde_json::to_value(&plain).expect("plain metadata serializes");
    assert!(json.get("state_coordinate").is_none());
}
