//! Isolated single-sample spikes in a reference trace: reference defects, not
//! Rumoca error.
//!
//! An OMC output sample can be wrong on its own: in MSL 4.1.0's
//! QuasiStatic SMEE_Generator, the transient machine's stator loss reads
//! 1203, 871, then 2.5e14 W at t = 7.5, then 128 and 0.001 W (a smooth 100 Hz
//! oscillation either side), and the excitation voltage reads 1.3e9 V at the
//! same instant. Integrated as error, one such sample outweighs the whole run
//! (a mean error of 1e10 W on a channel whose reference magnitude is 1.76 kW).
//!
//! A reference sample is such a spike when it leaves both its neighbours in
//! the same direction by more than [`SPIKE_RATIO`] times the local scale: the
//! larger of the neighbours' magnitudes, their difference, and the channel's
//! robust magnitude. A step, a fast transient or a real event keeps its new
//! level on at least one side, so it is never one. The comparator scores no
//! reference value within one sample of a spike, and records each spike on
//! its channel and on the model as a named [`ReferenceDefect`].

use serde::{Deserialize, Serialize};

use super::robust_reference_percentiles;

/// How far beyond the local scale a lone reference sample must jump, on both
/// sides, to be a defect rather than signal.
pub(super) const SPIKE_RATIO: f64 = 1e3;

/// Something wrong with the reference itself, named so that a report shows it
/// rather than scoring it as Rumoca error.
#[derive(Debug, Clone, PartialEq, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum ReferenceDefect {
    /// One reference sample far outside both its neighbours.
    IsolatedSpike { channel: String, time: f64 },
    /// The reference does not cover part of the compared range (see the
    /// `trace_coverage` module).
    Coverage { gap: super::CoverageGap },
    /// The reference's angle channel scores high against the `atan2` of the
    /// reference's own components under no choice of signs, while the
    /// components agree with Rumoca's (see the `phasor` module).
    PhasorAngle { channel: String },
}

/// The indices of `values`' isolated spikes (see the module documentation).
/// Only interior samples with both neighbours present, at strictly
/// increasing times, can be one.
pub(super) fn isolated_spikes(times: &[f64], values: &[Option<f64>]) -> Vec<usize> {
    if times.len() != values.len() || values.len() < 3 {
        return Vec::new();
    }
    let ordered = values
        .iter()
        .map(|value| value.unwrap_or(f64::NAN))
        .collect::<Vec<_>>();
    let magnitude =
        robust_reference_percentiles(&ordered).map_or(0.0, |(p05, p95)| p05.abs().max(p95.abs()));
    (1..values.len() - 1)
        .filter(|&k| {
            let (Some(prev), Some(here), Some(next)) = (values[k - 1], values[k], values[k + 1])
            else {
                return false;
            };
            if !(times[k - 1] < times[k] && times[k] < times[k + 1]) {
                return false;
            }
            isolated_peak(prev, here, next, magnitude)
        })
        .collect()
}

/// A value separated from both neighbours and the bulk of the reference.
/// Its time coordinates distinguish a lone sample from a two-sided event.
pub(super) fn isolated_peak(prev: f64, here: f64, next: f64, magnitude: f64) -> bool {
    let (from_prev, from_next) = (here - prev, here - next);
    if from_prev.signum() != from_next.signum() {
        return false;
    }
    let scale = prev
        .abs()
        .max(next.abs())
        .max((next - prev).abs())
        .max(magnitude);
    scale > 0.0 && from_prev.abs().min(from_next.abs()) > SPIKE_RATIO * scale
}

/// Whether time `t` lies within one sample of any of `spikes` (open on the
/// outer neighbours), where interpolating the reference would read the spike.
pub(super) fn near_spike(times: &[f64], spikes: &[usize], t: f64) -> bool {
    spikes.iter().any(|&k| times[k - 1] < t && t < times[k + 1])
}

#[cfg(test)]
mod tests {
    use super::*;

    fn wave(n: usize) -> (Vec<f64>, Vec<Option<f64>>) {
        let times = (0..n).map(|k| k as f64 * 1e-3).collect::<Vec<_>>();
        let values = times
            .iter()
            .map(|t| Some(1000.0 * (2.0 * std::f64::consts::PI * 100.0 * t).sin().powi(2)))
            .collect();
        (times, values)
    }

    #[test]
    fn a_lone_sample_far_outside_both_neighbours_is_a_spike() {
        let (times, mut values) = wave(200);
        values[50] = Some(2.5e14);
        values[120] = Some(-1.3e9);
        assert_eq!(isolated_spikes(&times, &values), vec![50, 120]);
        assert!(near_spike(&times, &[50], times[50]));
        assert!(near_spike(&times, &[50], 0.5 * (times[49] + times[50])));
        assert!(!near_spike(&times, &[50], times[49]));
        assert!(!near_spike(&times, &[50], times[51]));
    }

    #[test]
    fn signal_steps_fast_transients_and_small_outliers_are_not_spikes() {
        let (times, values) = wave(200);
        assert!(isolated_spikes(&times, &values).is_empty(), "a smooth wave");
        // A step keeps its new level: the sample after it agrees.
        let mut step = values.clone();
        for value in step.iter_mut().skip(100) {
            *value = Some(5.0e6);
        }
        assert!(isolated_spikes(&times, &step).is_empty(), "a step");
        // An outlier under the ratio, as OMC's tighter trace has at t = 7.5
        // (7.2e5 W on a 1.76 kW channel), is left to the scoring.
        let mut small = values.clone();
        small[60] = Some(7.2e5);
        assert!(
            isolated_spikes(&times, &small).is_empty(),
            "under the ratio"
        );
        // A duplicated event time is never an interior spike.
        let mut event_times = times.clone();
        event_times[80] = event_times[79];
        let mut at_event = values;
        at_event[80] = Some(1e15);
        assert!(
            isolated_spikes(&event_times, &at_event).is_empty(),
            "an event instant"
        );
    }
}
