//! Whether each trace covers what is compared, before any band is assigned
//! (#1002).
//!
//! The comparator scores common channels over the overlap of the two time
//! ranges and skips intervals with missing values. On its own that rewards an
//! incomplete trace: a candidate that stops at t = 1 of a 0..3 run, or whose
//! last samples are null, is scored only where it agrees. So each side is
//! checked first:
//!
//! - **Truncated:** a trace ends before the expected end (by more than a
//!   roundoff tolerance of the end time).
//! - **Late start:** a trace starts after the expected start, by the same
//!   tolerance.
//! - **Null tail:** a common channel has no value after some time, while its
//!   trace runs on.
//!
//! The expected start and end are the experiment's, when either trace
//! carries it ([`TraceExperiment`]), so a reference
//! that runs past the stop time never marks Rumoca truncated; otherwise each
//! trace is held to the other's range.
//!
//! A model may end its own run with `terminate`. When both runs record that
//! ([`TraceTermination`]) at the same time, the expected end is that time:
//! both traces are complete, though neither reaches the stop time. A run that
//! ends early for any other reason, or whose `terminate` the other run does
//! not share, is still truncated.
//!
//! A gap on Rumoca's side is Rumoca's failure: it fails the model, and is
//! never excused. A gap on the reference side is a named
//! [`ReferenceDefect`](super::ReferenceDefect). A channel missing from one
//! side entirely needs the model's required observable set, which a trace
//! does not carry; that check belongs to the runner that knows the model.

use serde::{Deserialize, Serialize};

use super::SimTrace;

/// Which trace a coverage gap is in.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum TraceSide {
    Rumoca,
    Reference,
}

/// The time range a simulation run was asked to cover. When either trace
/// carries it, the coverage check takes both edges from it, and falls back to
/// the other trace's range only when neither does.
#[derive(Debug, Clone, Copy, PartialEq, Deserialize, Serialize)]
pub struct TraceExperiment {
    pub start_time: f64,
    pub stop_time: f64,
}

/// The model's own end of a run: its `terminate` call at `time`, with the
/// message the model gave. A trace without one was not ended by the model.
#[derive(Debug, Clone, PartialEq, Deserialize, Serialize)]
pub struct TraceTermination {
    pub time: f64,
    pub message: String,
}

impl TraceTermination {
    /// The trace record of a simulation result's termination.
    pub fn of(termination: &rumoca_solver::SimTermination) -> Self {
        Self {
            time: termination.time,
            message: termination.message.clone(),
        }
    }
}

/// How far apart two runs may place the same `terminate`: this fraction of
/// its time, and this many seconds for a time below one second. The fraction
/// is the relative tolerance both tools integrate at by default; each solver
/// locates the event that fires the call to it. The floor is there because
/// OpenModelica's log states the time to six decimals, so a reference time
/// is only known to half a microsecond.
const TERMINATE_TIME_TOLERANCE: f64 = 1e-6;

/// The time both runs were ended at by the model's `terminate`, when each
/// records one and the two agree: the earlier of the two.
fn shared_termination(rumoca: &SimTrace, reference: &SimTrace) -> Option<f64> {
    let (rumoca, reference) = (
        rumoca.termination.as_ref()?.time,
        reference.termination.as_ref()?.time,
    );
    let tolerance = TERMINATE_TIME_TOLERANCE * rumoca.abs().max(reference.abs()).max(1.0);
    ((rumoca - reference).abs() <= tolerance).then_some(rumoca.min(reference))
}

/// Part of the compared range that one trace does not cover.
#[derive(Debug, Clone, PartialEq, Deserialize, Serialize)]
#[serde(tag = "gap", rename_all = "snake_case")]
pub enum CoverageGap {
    /// The trace ends at `last_time`, before the other trace's `expected_end`.
    Truncated { last_time: f64, expected_end: f64 },
    /// The trace starts at `first_time`, after the other trace's
    /// `expected_start`.
    LateStart {
        first_time: f64,
        expected_start: f64,
    },
    /// `channel` has no value after `last_value_time`, though its trace runs
    /// to `trace_end`.
    NullTail {
        channel: String,
        last_value_time: f64,
        trace_end: f64,
    },
    /// A channel the model requires (a source state or output, by the model's
    /// own scalar naming) that the trace does not record at all.
    MissingChannel { channel: String },
    /// Both traces name the experiment they ran, and the two differ: they are
    /// runs of different experiments, so neither range is compared. Recorded
    /// on Rumoca's side, so the model cannot pass on it.
    ExperimentMismatch {
        rumoca: TraceExperiment,
        reference: TraceExperiment,
    },
}

/// The tolerance on an end time: roundoff, not a missing output interval.
fn end_tolerance(end: f64) -> f64 {
    1e-6 * end.abs().max(1.0)
}

impl TraceExperiment {
    /// Whether two experiments cover the same interval, up to endpoint roundoff.
    pub fn matches(self, other: Self) -> bool {
        let close = |x: f64, y: f64| (x - y).abs() <= end_tolerance(x.abs().max(y.abs()));
        close(self.start_time, other.start_time) && close(self.stop_time, other.stop_time)
    }
}

/// One trace's sample times and the experiment it says it ran, if any.
pub(super) type TraceRange<'a> = (&'a [f64], Option<TraceExperiment>);

/// The range two traces are judged against.
enum ExpectedRange {
    /// From `start` to `end`.
    Span(f64, f64),
    /// The two traces name different experiments.
    Mismatch(TraceExperiment, TraceExperiment),
}

/// The one rule for the expected range, used by both the coverage check and
/// the scoring window: the experiment's, when either trace carries one; two
/// different experiments are named, never resolved by picking one; only a
/// pair that carries none is held to the span of both traces.
fn expected_range(rumoca: TraceRange<'_>, reference: TraceRange<'_>) -> Option<ExpectedRange> {
    let span = |times: &[f64]| Some((*times.first()?, *times.last()?));
    let ((rumoca_start, rumoca_end), (reference_start, reference_end)) =
        (span(rumoca.0)?, span(reference.0)?);
    Some(match (rumoca.1, reference.1) {
        (Some(rumoca), Some(reference)) if !rumoca.matches(reference) => {
            ExpectedRange::Mismatch(rumoca, reference)
        }
        (Some(experiment), _) | (None, Some(experiment)) => {
            ExpectedRange::Span(experiment.start_time, experiment.stop_time)
        }
        (None, None) => ExpectedRange::Span(
            rumoca_start.min(reference_start),
            rumoca_end.max(reference_end),
        ),
    })
}

/// The window a comparison scores: the overlap of the two traces, clipped to
/// the expected range, so no sample outside the experiment is ever scored.
/// Without an experiment it is exactly the overlap.
pub fn scoring_window(rumoca: TraceRange<'_>, reference: TraceRange<'_>) -> Option<(f64, f64)> {
    let start = rumoca.0.first()?.max(*reference.0.first()?);
    let end = rumoca.0.last()?.min(*reference.0.last()?);
    let (start, end) = match expected_range(rumoca, reference)? {
        ExpectedRange::Span(expected_start, expected_end) => {
            (start.max(expected_start), end.min(expected_end))
        }
        ExpectedRange::Mismatch(..) => (start, end),
    };
    (end > start).then_some((start, end))
}

/// [`scoring_window`] of two whole traces.
pub(super) fn scoring_window_of(rumoca: &SimTrace, reference: &SimTrace) -> Option<(f64, f64)> {
    scoring_window(
        (&rumoca.times, rumoca.experiment),
        (&reference.times, reference.experiment),
    )
}

/// The time-range gaps of two traces: two experiments that differ, or each
/// trace that starts after the expected start or ends before the expected end.
pub(super) fn range_gaps(rumoca: &SimTrace, reference: &SimTrace) -> Vec<(TraceSide, CoverageGap)> {
    let ((Some(&rumoca_start), Some(&rumoca_end)), (Some(&reference_start), Some(&reference_end))) = (
        (rumoca.times.first(), rumoca.times.last()),
        (reference.times.first(), reference.times.last()),
    ) else {
        return Vec::new();
    };
    let expected = expected_range(
        (&rumoca.times, rumoca.experiment),
        (&reference.times, reference.experiment),
    );
    let (expected_start, expected_end) = match expected {
        Some(ExpectedRange::Span(start, end)) => (start, end),
        Some(ExpectedRange::Mismatch(rumoca, reference)) => {
            return vec![(
                TraceSide::Rumoca,
                CoverageGap::ExperimentMismatch { rumoca, reference },
            )];
        }
        None => return Vec::new(),
    };
    let expected_end = shared_termination(rumoca, reference)
        .map_or(expected_end, |terminated| expected_end.min(terminated));
    let mut gaps = Vec::new();
    for (side, first_time, last_time) in [
        (TraceSide::Rumoca, rumoca_start, rumoca_end),
        (TraceSide::Reference, reference_start, reference_end),
    ] {
        if first_time > expected_start + end_tolerance(expected_start) {
            gaps.push((
                side,
                CoverageGap::LateStart {
                    first_time,
                    expected_start,
                },
            ));
        }
        if last_time < expected_end - end_tolerance(expected_end) {
            gaps.push((
                side,
                CoverageGap::Truncated {
                    last_time,
                    expected_end,
                },
            ));
        }
    }
    gaps
}

/// The `required` channels that `recorded` lacks, in order. A projection of a
/// trace keeps exactly these, so every batch of one trace names the same
/// missing channels as the whole trace does.
pub fn missing_required_channels(required: &[String], recorded: &[String]) -> Vec<String> {
    let recorded = recorded.iter().collect::<std::collections::HashSet<_>>();
    required
        .iter()
        .filter(|channel| !recorded.contains(channel))
        .cloned()
        .collect()
}

/// Rumoca's missing required channels: each one fails the model. (The
/// reference side is not checked: a reference omits non-public variables, and
/// the model does not yet say which those are.)
pub(super) fn missing_channel_gaps(rumoca: &SimTrace) -> Vec<(TraceSide, CoverageGap)> {
    missing_required_channels(&rumoca.required_channels, &rumoca.names)
        .into_iter()
        .map(|channel| (TraceSide::Rumoca, CoverageGap::MissingChannel { channel }))
        .collect()
}

/// `channel`'s null tail in one trace (`times`, `values`), if it has one: no
/// value after some time while the trace runs on. A channel with no value at
/// all is a null tail from the trace's start.
pub(super) fn null_tail(
    channel: &str,
    times: &[f64],
    values: &[Option<f64>],
) -> Option<CoverageGap> {
    let (&trace_end, &trace_start) = (times.last()?, times.first()?);
    let last_value_time = values
        .iter()
        .zip(times)
        .rev()
        .find_map(|(value, time)| value.map(|_| *time))
        .unwrap_or(trace_start);
    let covered = values.iter().any(Option::is_some)
        && last_value_time >= trace_end - end_tolerance(trace_end);
    (!covered).then(|| CoverageGap::NullTail {
        channel: channel.to_string(),
        last_value_time,
        trace_end,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    fn trace(times: &[f64]) -> SimTrace {
        SimTrace {
            required_channels: Vec::new(),
            experiment: None,
            termination: None,
            model_name: None,
            times: times.to_vec(),
            names: Vec::new(),
            data: Vec::new(),
            variable_meta: None,
            certification_profile: None,
        }
    }

    #[test]
    fn the_trace_that_ends_early_is_the_truncated_one() {
        let full = trace(&[0.0, 1.0, 2.0, 3.0]);
        let short = trace(&[0.0, 1.0]);
        assert_eq!(
            range_gaps(&short, &full),
            vec![(
                TraceSide::Rumoca,
                CoverageGap::Truncated {
                    last_time: 1.0,
                    expected_end: 3.0,
                }
            )]
        );
        assert_eq!(range_gaps(&full, &short)[0].0, TraceSide::Reference);
        // Ends that differ only by roundoff are not truncated.
        assert!(range_gaps(&full, &trace(&[0.0, 1.5, 3.0 - 1e-9])).is_empty());
    }

    /// `trace(times)` run under an experiment from `start_time` to `stop_time`.
    fn run(times: &[f64], start_time: f64, stop_time: f64) -> SimTrace {
        SimTrace {
            experiment: Some(crate::sim_trace_compare::TraceExperiment {
                start_time,
                stop_time,
            }),
            ..trace(times)
        }
    }

    /// `trace`, ended by the model's `terminate` at `time`.
    fn terminated(trace: SimTrace, time: f64) -> SimTrace {
        SimTrace {
            termination: Some(TraceTermination {
                time,
                message: "End condition reached".to_string(),
            }),
            ..trace
        }
    }

    fn truncated(side: TraceSide, last_time: f64) -> (TraceSide, CoverageGap) {
        (
            side,
            CoverageGap::Truncated {
                last_time,
                expected_end: 1.6,
            },
        )
    }

    #[test]
    fn two_runs_the_model_ended_at_the_same_time_are_complete() {
        // Both stop at t = 1.498 of a run asked to reach 1.6, each by the
        // model's own terminate, a few digits apart as two solvers place it.
        let rumoca = || terminated(run(&[0.0, 1.0, 1.498_131_700], 0.0, 1.6), 1.498_131_700);
        let reference = || terminated(trace(&[0.0, 1.0, 1.498_131_701]), 1.498_131_701);
        assert!(range_gaps(&rumoca(), &reference()).is_empty());
        // The same two traces without the record are both cut off.
        assert_eq!(
            range_gaps(
                &run(&[0.0, 1.0, 1.498_131_700], 0.0, 1.6),
                &trace(&[0.0, 1.0, 1.498_131_701])
            ),
            vec![
                truncated(TraceSide::Rumoca, 1.498_131_700),
                truncated(TraceSide::Reference, 1.498_131_701),
            ]
        );
    }

    #[test]
    fn a_terminate_only_one_run_made_excuses_neither() {
        let stopped = || run(&[0.0, 1.0, 1.498], 0.0, 1.6);
        let ended = |time| terminated(trace(&[0.0, 1.0, time]), time);
        // Rumoca merely stopped where the reference's model ended the run.
        assert_eq!(
            range_gaps(&stopped(), &ended(1.498)),
            vec![
                truncated(TraceSide::Rumoca, 1.498),
                truncated(TraceSide::Reference, 1.498),
            ]
        );
        // Rumoca's model ended the run; the reference ran on to the stop time.
        assert_eq!(
            range_gaps(&terminated(stopped(), 1.498), &trace(&[0.0, 1.0, 1.6])),
            vec![truncated(TraceSide::Rumoca, 1.498)]
        );
        // Both models ended their runs, at different times.
        assert_eq!(
            range_gaps(&terminated(stopped(), 1.498), &ended(1.2)),
            vec![
                truncated(TraceSide::Rumoca, 1.498),
                truncated(TraceSide::Reference, 1.2),
            ]
        );
    }

    #[test]
    fn two_terminates_further_apart_than_the_solver_tolerance_excuse_neither() {
        // 1.5e-5 apart at t = 1.498: ten times the tolerance.
        let rumoca = terminated(run(&[0.0, 1.0, 1.498_000], 0.0, 1.6), 1.498_000);
        let reference = terminated(trace(&[0.0, 1.0, 1.498_015]), 1.498_015);
        assert_eq!(
            range_gaps(&rumoca, &reference),
            vec![
                truncated(TraceSide::Rumoca, 1.498_000),
                truncated(TraceSide::Reference, 1.498_015),
            ]
        );
    }

    #[test]
    fn a_trace_that_stops_before_its_own_terminate_is_cut_off() {
        // The record says 1.498, but the samples end at 1.0.
        let short = terminated(run(&[0.0, 1.0], 0.0, 1.6), 1.498);
        let reference = terminated(trace(&[0.0, 1.0, 1.498]), 1.498);
        assert_eq!(
            range_gaps(&short, &reference),
            vec![(
                TraceSide::Rumoca,
                CoverageGap::Truncated {
                    last_time: 1.0,
                    expected_end: 1.498,
                },
            )]
        );
    }

    #[test]
    fn both_edges_come_from_the_experiment_when_a_trace_carries_it() {
        // A reference written past the stop time does not mark a candidate
        // that reached it truncated, and is no gap itself.
        let candidate = run(&[0.0, 1.0, 2.0], 0.0, 2.0);
        assert!(range_gaps(&candidate, &trace(&[0.0, 1.0, 2.0, 3.0])).is_empty());
        // Two traces that both stop before the stop time are both truncated,
        // though they agree with each other.
        let short = run(&[0.0, 1.0], 0.0, 2.0);
        assert_eq!(
            range_gaps(&short, &trace(&[0.0, 1.0])),
            vec![
                (
                    TraceSide::Rumoca,
                    CoverageGap::Truncated {
                        last_time: 1.0,
                        expected_end: 2.0,
                    }
                ),
                (
                    TraceSide::Reference,
                    CoverageGap::Truncated {
                        last_time: 1.0,
                        expected_end: 2.0,
                    }
                ),
            ]
        );
        // The start time is the experiment's too.
        assert_eq!(
            range_gaps(&run(&[0.5, 2.0], 0.5, 2.0), &trace(&[0.0, 1.0, 2.0])),
            Vec::new()
        );
    }

    #[test]
    fn two_different_experiments_are_named_not_resolved() {
        let candidate = run(&[0.0, 1.0, 2.0], 0.0, 2.0);
        let reference = run(&[0.0, 1.0, 2.0, 3.0], 0.0, 3.0);
        assert_eq!(
            range_gaps(&candidate, &reference),
            vec![(
                TraceSide::Rumoca,
                CoverageGap::ExperimentMismatch {
                    rumoca: crate::sim_trace_compare::TraceExperiment {
                        start_time: 0.0,
                        stop_time: 2.0,
                    },
                    reference: crate::sim_trace_compare::TraceExperiment {
                        start_time: 0.0,
                        stop_time: 3.0,
                    },
                },
            )]
        );
        // The same request up to roundoff is one experiment.
        let same = run(&[0.0, 1.0, 2.0], 0.0, 2.0 + 1e-9);
        assert!(range_gaps(&candidate, &same).is_empty());
    }

    #[test]
    fn a_required_channel_the_trace_does_not_record_is_missing() {
        let names = |list: &[&str]| list.iter().map(ToString::to_string).collect::<Vec<_>>();
        assert_eq!(
            missing_required_channels(&names(&["x", "y[1]", "y[2]"]), &names(&["y[2]", "x"])),
            names(&["y[1]"])
        );
        assert!(missing_required_channels(&names(&["x"]), &names(&["x", "z"])).is_empty());
        let mut candidate = trace(&[0.0, 1.0]);
        candidate.names = names(&["x"]);
        candidate.required_channels = names(&["x", "y"]);
        assert_eq!(
            missing_channel_gaps(&candidate),
            vec![(
                TraceSide::Rumoca,
                CoverageGap::MissingChannel {
                    channel: "y".to_string(),
                }
            )]
        );
    }

    #[test]
    fn the_trace_that_starts_late_has_a_late_start() {
        let full = trace(&[0.0, 1.0, 2.0, 3.0]);
        let late = trace(&[1.0, 2.0, 3.0]);
        assert_eq!(
            range_gaps(&late, &full),
            vec![(
                TraceSide::Rumoca,
                CoverageGap::LateStart {
                    first_time: 1.0,
                    expected_start: 0.0,
                }
            )]
        );
        assert_eq!(range_gaps(&full, &late)[0].0, TraceSide::Reference);
        // Starts that differ only by roundoff are not late.
        assert!(range_gaps(&full, &trace(&[1e-9, 1.5, 3.0])).is_empty());
        // A trace that starts late and stops early has both gaps.
        assert_eq!(range_gaps(&trace(&[1.0, 2.0]), &full).len(), 2);
    }

    #[test]
    fn a_channel_without_values_to_the_end_has_a_null_tail() {
        let times = [0.0, 1.0, 2.0, 3.0];
        assert_eq!(
            null_tail("y", &times, &[Some(0.0), Some(0.0), Some(1.0), Some(1.0)]),
            None
        );
        assert_eq!(
            null_tail("y", &times, &[Some(0.0), Some(0.0), None, None]),
            Some(CoverageGap::NullTail {
                channel: "y".to_string(),
                last_value_time: 1.0,
                trace_end: 3.0,
            })
        );
        assert!(null_tail("y", &times, &[None, None, None, None]).is_some());
        // An interior gap with a value at the end is not a tail.
        assert_eq!(
            null_tail("y", &times, &[Some(0.0), None, None, Some(1.0)]),
            None
        );
    }
}
