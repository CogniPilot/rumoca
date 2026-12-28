//! Paired two-sided pulses on a moving background.

use super::*;

#[derive(Clone)]
struct Signal {
    times: Vec<f64>,
    values: Vec<Option<f64>>,
}

impl Signal {
    fn background() -> Self {
        let (times, values) = ramp_series(101, |t| 1.0 + t);
        Self { times, values }
    }

    fn pulse(&mut self, index: usize, offset: f64, peak: f64) {
        self.times[index] += offset;
        self.times.insert(index + 1, self.times[index]);
        self.values.insert(index + 1, Some(peak));
    }

    fn series(&self) -> ChannelSeries<'_> {
        ChannelSeries::new(&self.times, &self.values)
    }

    fn compare(&self, candidate: &Self) -> ChannelDeviationMetric {
        compare_lone_channel(
            "loss",
            candidate.series(),
            self.series(),
            ChannelRule::pointwise(false),
        )
        .expect("compared")
    }
}

fn opening(offset: f64, peak: f64) -> Signal {
    let mut signal = Signal::background();
    signal.pulse(50, offset, peak);
    signal
}

#[test]
fn localized_timing_error_keeps_the_full_integral_and_peak() {
    let reference = opening(0.0, 1e8);
    let metric = reference.compare(&opening(1e-8, 1e8));
    let [pulse] = metric.event_pulses.as_slice() else {
        panic!("expected one paired jump");
    };
    assert!((pulse.timing_error - 1e-6).abs() < 1e-12);
    assert_eq!(pulse.height_error, 0.0);
    assert!(pulse.integral_abs_error > 0.9);
    assert!(metric.integral_abs_error >= pulse.integral_abs_error);
    assert!(metric.normalized_max_abs_error > 1e7);
    assert_eq!(pulse.reference_time, 0.5);
    assert_eq!(pulse.return_time, 0.51);
    assert!(metric.normalized_l1_error >= pulse.timing_error);
    assert!(metric.normalized_l1_error < 3e-6);
    assert!(metric.normalization_scale < 1.0);
    let bytes = serde_json::to_vec(&metric).unwrap();
    let copy: ChannelDeviationMetric = serde_json::from_slice(&bytes).unwrap();
    assert_eq!(
        copy.event_pulses[0].reference_height,
        pulse.reference_height
    );
}

#[test]
fn timing_height_and_polarity_errors_cannot_be_diluted() {
    let reference = opening(0.0, 1e8);
    for (offset, peak) in [(0.005, 1e8), (-0.005, 1e8), (0.0, 5e7), (0.0, -1e8)] {
        let metric = reference.compare(&opening(offset, peak));
        assert_eq!(metric.event_pulses.len(), 1);
        assert!(metric.normalized_l1_error >= 0.49);
    }
}

#[test]
fn the_worst_event_is_visible_on_a_multi_pulse_signal() {
    let mut reference = opening(0.0, 1e8);
    let mut candidate = opening(1e-8, 1e8);
    reference.pulse(80, 0.0, -2e7);
    candidate.pulse(80, 0.0, -3e7);
    let metric = reference.compare(&candidate);
    assert_eq!(metric.event_pulses.len(), 2);
    assert!(metric.normalized_l1_error >= 0.49);
}

#[test]
fn errors_before_after_and_far_from_the_event_keep_the_background_scale() {
    let reference = opening(0.0, 1e8);
    for index in [50, 52] {
        let mut candidate = reference.clone();
        candidate.values[index] = Some(2.5);
        let metric = reference.compare(&candidate);
        assert_eq!(metric.event_pulses.len(), 1);
        assert!(metric.normalized_l1_error > 0.9);
    }
    let mut candidate = reference.clone();
    candidate.values[..40].fill(Some(-1.0));
    let metric = reference.compare(&candidate);
    assert_eq!(metric.event_pulses.len(), 1);
    assert!(metric.normalized_l1_error > 0.8);
}

#[test]
fn an_unpaired_event_cannot_receive_a_local_normalization() {
    let reference = opening(0.0, 1e8);
    let mut extra = reference.clone();
    extra.pulse(80, 0.0, 1e8);
    for candidate in [Signal::background(), extra] {
        for metric in [reference.compare(&candidate), candidate.compare(&reference)] {
            assert!(metric.event_pulses.is_empty());
            assert!(metric.bounded_normalized_l1_error > 0.9);
        }
    }
}

#[test]
fn one_sided_samples_different_returns_and_discrete_values_are_ineligible() {
    let reference = opening(0.0, 1e8);
    let mut candidate = reference.clone();
    candidate.times[52] += 1e-5;
    assert!(reference.compare(&candidate).event_pulses.is_empty());
    candidate = reference.clone();
    candidate.times[50] -= 0.005;
    assert!(reference.compare(&candidate).event_pulses.is_empty());
    let metric = compare_lone_channel(
        "held",
        reference.series(),
        reference.series(),
        ChannelRule::pointwise(true),
    )
    .expect("compared");
    assert!(metric.event_pulses.is_empty());
}

#[test]
fn a_candidate_observation_between_openings_cannot_use_the_pulse_scale() {
    let reference = opening(0.0, 1e8);
    let mut candidate = opening(1e-6, 1e8);
    candidate.times.insert(50, 0.5000005);
    candidate.values.insert(50, Some(100.0));
    let metric = reference.compare(&candidate);
    assert!(metric.event_pulses.is_empty());
    assert!(metric.bounded_normalized_l1_error > 0.9);
}

#[test]
fn an_ordinary_reference_sample_adjacent_to_a_jump_is_not_a_second_event_side() {
    let mut reference = opening(0.0, 1e8);
    reference.times[50] = 0.5_f64.next_down();
    let candidate = opening(0.0, 1e8);
    assert!(reference.compare(&candidate).event_pulses.is_empty());
}

#[test]
fn pulse_evidence_survives_ranking_and_batch_reassembly() {
    fn many_channels(signal: &Signal, offset: f64) -> SimTrace {
        let mut model = trace(
            "Pulse",
            signal.times.clone(),
            vec!["power"],
            vec![signal.values.iter().map(|v| v.unwrap()).collect()],
        );
        for i in 0..12 {
            model.names.push(format!("x{i}"));
            model
                .data
                .push(model.times.iter().map(|t| Some(t + offset)).collect());
        }
        model
    }
    let candidate = many_channels(&opening(1e-8, 1e8), 0.01);
    let reference = many_channels(&opening(0.0, 1e8), 0.0);
    let metric = compare_model_traces("Pulse", &candidate, &reference, None).unwrap();
    assert_eq!(metric.compared_variables, 13);
    assert!(metric.worst_variables.iter().all(|v| v.name != "power"));
    let bytes = serde_json::to_vec(&metric).unwrap();
    let copy: ModelDeviationMetric = serde_json::from_slice(&bytes).unwrap();
    let [channel] = copy.event_pulse_channels.as_slice() else {
        panic!("expected a named pulse channel");
    };
    assert_eq!(channel.name, "power");
    assert!(channel.integral_abs_error > 0.9);
    assert_eq!(channel.event_pulses.len(), 1);
    assert!(channel.normalized_l1_error < 3e-6);
}
