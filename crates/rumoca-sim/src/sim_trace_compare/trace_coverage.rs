//! Whether each trace covers what is compared, before any band is assigned
//! (#1002).
//!
//! The comparator scores common channels over the overlap of the two time
//! ranges and skips intervals with missing values. On its own that rewards an
//! incomplete trace: a candidate that stops at t = 1 of a 0..3 run, or whose
//! last samples are null, is scored only where it agrees. So each side is
//! checked first:
//!
//! - **Truncated:** a trace ends before the other one does (by more than a
//!   roundoff tolerance of the end time).
//! - **Null tail:** a common channel has no value after some time, while its
//!   trace runs on.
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

/// Part of the compared range that one trace does not cover.
#[derive(Debug, Clone, PartialEq, Deserialize, Serialize)]
#[serde(tag = "gap", rename_all = "snake_case")]
pub enum CoverageGap {
    /// The trace ends at `last_time`, before the other trace's `expected_end`.
    Truncated { last_time: f64, expected_end: f64 },
    /// `channel` has no value after `last_value_time`, though its trace runs
    /// to `trace_end`.
    NullTail {
        channel: String,
        last_value_time: f64,
        trace_end: f64,
    },
}

/// The tolerance on an end time: roundoff, not a missing output interval.
fn end_tolerance(end: f64) -> f64 {
    1e-6 * end.abs().max(1.0)
}

/// The truncation gaps of two traces: each one that ends before the other.
pub(super) fn truncation_gaps(
    rumoca: &SimTrace,
    reference: &SimTrace,
) -> Vec<(TraceSide, CoverageGap)> {
    let (Some(&rumoca_end), Some(&reference_end)) = (rumoca.times.last(), reference.times.last())
    else {
        return Vec::new();
    };
    let expected_end = rumoca_end.max(reference_end);
    let tolerance = end_tolerance(expected_end);
    [
        (TraceSide::Rumoca, rumoca_end),
        (TraceSide::Reference, reference_end),
    ]
    .into_iter()
    .filter(|(_, last_time)| *last_time < expected_end - tolerance)
    .map(|(side, last_time)| {
        (
            side,
            CoverageGap::Truncated {
                last_time,
                expected_end,
            },
        )
    })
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
            truncation_gaps(&short, &full),
            vec![(
                TraceSide::Rumoca,
                CoverageGap::Truncated {
                    last_time: 1.0,
                    expected_end: 3.0,
                }
            )]
        );
        assert_eq!(truncation_gaps(&full, &short)[0].0, TraceSide::Reference);
        // Ends that differ only by roundoff are not truncated.
        assert!(truncation_gaps(&full, &trace(&[0.0, 1.5, 3.0 - 1e-9])).is_empty());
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
