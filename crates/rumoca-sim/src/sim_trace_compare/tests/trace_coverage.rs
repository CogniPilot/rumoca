//! The review's controls for #1002: an incomplete candidate is never scored
//! high agreement, and an incomplete reference is named, not blamed on Rumoca.

use super::*;

/// The model's band under the MSL gate's thresholds.
fn band(metric: &ModelDeviationMetric) -> AgreementBand {
    classify_trace_metric_channel_distribution(
        metric,
        MODEL_HIGH_MIN_HIGH_CHANNEL_SHARE,
        MODEL_HIGH_MAX_DEVIATION_CHANNEL_SHARE,
        MODEL_MINOR_MIN_HIGH_PLUS_MINOR_CHANNEL_SHARE,
        MODEL_MINOR_MAX_DEVIATION_CHANNEL_SHARE,
    )
}

/// The reference: on t = 0..3, `x` is constant and `y` rises from 0 to 1 at
/// t = 2.
fn reference() -> SimTrace {
    trace(
        "M",
        vec![0.0, 1.0, 2.0, 3.0],
        vec!["x", "y"],
        vec![vec![1.0; 4], vec![0.0, 0.0, 1.0, 1.0]],
    )
}

#[test]
fn a_full_candidate_that_misses_the_rise_deviates() {
    // The positive control: complete, but wrong where y rises.
    let candidate = trace(
        "M",
        vec![0.0, 1.0, 2.0, 3.0],
        vec!["x", "y"],
        vec![vec![1.0; 4], vec![0.0; 4]],
    );
    let metric = compare_model_traces("M", &candidate, &reference(), None).expect("compare");
    assert_eq!(band(&metric), AgreementBand::Deviation);
    assert!(metric.candidate_coverage_gaps.is_empty());
}

#[test]
fn a_candidate_that_stops_early_fails_instead_of_agreeing() {
    // It agrees everywhere it ran, which used to score strict-high.
    let candidate = trace(
        "M",
        vec![0.0, 1.0],
        vec!["x", "y"],
        vec![vec![1.0; 2], vec![0.0; 2]],
    );
    let metric = compare_model_traces("M", &candidate, &reference(), None).expect("compare");
    assert_eq!(
        metric.candidate_coverage_gaps,
        vec![CoverageGap::Truncated {
            last_time: 1.0,
            expected_end: 3.0,
        }]
    );
    assert_eq!(band(&metric), AgreementBand::Deviation);
}

#[test]
fn a_candidate_channel_with_a_null_tail_fails_instead_of_agreeing() {
    let mut candidate = reference();
    candidate.data[1][2] = None;
    candidate.data[1][3] = None;
    let metric = compare_model_traces("M", &candidate, &reference(), None).expect("compare");
    assert_eq!(
        metric.candidate_coverage_gaps,
        vec![CoverageGap::NullTail {
            channel: "y".to_string(),
            last_value_time: 1.0,
            trace_end: 3.0,
        }]
    );
    assert_eq!(band(&metric), AgreementBand::Deviation);
}

#[test]
fn a_reference_that_stops_early_is_a_named_reference_defect() {
    let short_reference = trace(
        "M",
        vec![0.0, 1.0],
        vec!["x", "y"],
        vec![vec![1.0; 2], vec![0.0; 2]],
    );
    let candidate = reference();
    let metric = compare_model_traces("M", &candidate, &short_reference, None).expect("compare");
    assert!(
        metric.candidate_coverage_gaps.is_empty(),
        "not Rumoca's failure"
    );
    assert_eq!(
        metric.reference_defects,
        vec![ReferenceDefect::Coverage {
            gap: CoverageGap::Truncated {
                last_time: 1.0,
                expected_end: 3.0,
            },
        }]
    );
}

#[test]
fn a_candidate_that_starts_late_fails_instead_of_agreeing() {
    // It agrees everywhere it ran (from t = 2, after the rise), which would
    // score strict-high on the overlap alone.
    let candidate = trace(
        "M",
        vec![2.0, 3.0],
        vec!["x", "y"],
        vec![vec![1.0; 2], vec![1.0; 2]],
    );
    let metric = compare_model_traces("M", &candidate, &reference(), None).expect("compare");
    assert_eq!(
        metric.candidate_coverage_gaps,
        vec![CoverageGap::LateStart {
            first_time: 2.0,
            expected_start: 0.0,
        }]
    );
    assert_eq!(band(&metric), AgreementBand::Deviation);
}

#[test]
fn a_candidate_that_omits_a_required_channel_fails_instead_of_agreeing() {
    // The review's "omit y" control: x agrees everywhere and y, which the
    // model requires, is not recorded at all, so only x would be scored.
    let mut candidate = trace("M", vec![0.0, 1.0, 2.0, 3.0], vec!["x"], vec![vec![1.0; 4]]);
    candidate.required_channels = vec!["x".to_string(), "y".to_string()];
    let metric = compare_model_traces("M", &candidate, &reference(), None).expect("compare");
    assert_eq!(
        metric.candidate_coverage_gaps,
        vec![CoverageGap::MissingChannel {
            channel: "y".to_string(),
        }]
    );
    assert_eq!(band(&metric), AgreementBand::Deviation);
    // The control: recording every required channel leaves no gap.
    let mut complete = reference();
    complete.required_channels = vec!["x".to_string(), "y".to_string()];
    let metric = compare_model_traces("M", &complete, &reference(), None).expect("compare");
    assert!(metric.candidate_coverage_gaps.is_empty());
}

#[test]
fn samples_past_the_stop_time_are_never_scored() {
    // Both traces run to t = 3 under an experiment that stops at t = 2, and
    // they disagree only after it: the one range that judges coverage also
    // bounds the scored window, so they agree and no gap is named.
    let experiment = Some(TraceExperiment {
        start_time: 0.0,
        stop_time: 2.0,
    });
    let times = vec![0.0, 1.0, 2.0, 2.5, 3.0];
    let mut candidate = trace(
        "M",
        times.clone(),
        vec!["x", "y"],
        vec![vec![1.0; 5], vec![0.0, 0.5, 1.0, 1.0, 1.0]],
    );
    let mut reference = trace(
        "M",
        times,
        vec!["x", "y"],
        vec![vec![1.0; 5], vec![0.0, 0.5, 1.0, 9.0, -9.0]],
    );
    candidate.experiment = experiment;
    reference.experiment = experiment;
    let metric = compare_model_traces("M", &candidate, &reference, None).expect("compare");
    assert!(metric.candidate_coverage_gaps.is_empty());
    assert_eq!(band(&metric), AgreementBand::HighAgreement);
}

/// `trace`, ended at its last sample by the model's own `terminate`.
fn ended_by_the_model(mut trace: SimTrace) -> SimTrace {
    trace.termination = Some(TraceTermination {
        time: *trace.times.last().expect("a sample"),
        message: "End condition reached".to_string(),
    });
    trace
}

/// A run asked to reach t = 3 that stops at t = 2, agreeing with the
/// reference wherever it ran.
fn stops_at_two() -> SimTrace {
    let mut candidate = trace(
        "M",
        vec![0.0, 1.0, 2.0],
        vec!["x", "y"],
        vec![vec![1.0; 3], vec![0.0, 0.0, 1.0]],
    );
    candidate.experiment = Some(TraceExperiment {
        start_time: 0.0,
        stop_time: 3.0,
    });
    candidate
}

#[test]
fn two_runs_the_model_ended_together_are_compared_as_complete() {
    let mut reference = stops_at_two();
    reference.experiment = None;
    let metric = compare_model_traces(
        "M",
        &ended_by_the_model(stops_at_two()),
        &ended_by_the_model(reference),
        None,
    )
    .expect("compare");
    assert!(metric.candidate_coverage_gaps.is_empty());
    assert!(metric.reference_defects.is_empty());
    assert_eq!(band(&metric), AgreementBand::HighAgreement);
}

#[test]
fn a_run_that_merely_stops_where_the_reference_was_ended_still_fails() {
    let mut reference = stops_at_two();
    reference.experiment = None;
    let cut_off = vec![CoverageGap::Truncated {
        last_time: 2.0,
        expected_end: 3.0,
    }];
    // Rumoca stopped without the model ending the run.
    let metric = compare_model_traces(
        "M",
        &stops_at_two(),
        &ended_by_the_model(reference.clone()),
        None,
    )
    .expect("compare");
    assert_eq!(metric.candidate_coverage_gaps, cut_off);
    assert_eq!(band(&metric), AgreementBand::Deviation);
    // Rumoca's model ended the run, and the reference's did not.
    let metric = compare_model_traces("M", &ended_by_the_model(stops_at_two()), &reference, None)
        .expect("compare");
    assert_eq!(metric.candidate_coverage_gaps, cut_off);
    assert_eq!(band(&metric), AgreementBand::Deviation);
}
