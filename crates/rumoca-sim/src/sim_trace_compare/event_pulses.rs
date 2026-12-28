//! A two-sided jump followed by an immediate return has two observable
//! scales. Normalizing its timing error by the much smaller background
//! amplitude measures neither the timing nor the height of the pulse.
//!
//! Require both sides in each trace and the same next observation. Split
//! the original error integral at those boundaries, without moving a sample.
//! Score the background at its original scale and each pulse against its
//! own reference height and duration. Charge timing and height separately
//! too, so a narrow or misplaced pulse cannot be averaged away.

use super::{
    ChannelErrorAccumulator, ChannelRule, ChannelSeries, ReferenceScale, continuous_interval_error,
    reference_spikes::isolated_peak, saturate,
};
use rumoca_solver::timeline::sample_time_match_with_tol;
use serde::{Deserialize, Serialize};

#[derive(Debug, Clone, Deserialize, Serialize)]
pub struct EventPulseEvidence {
    pub reference_time: f64,
    pub candidate_time: f64,
    pub return_time: f64,
    pub reference_height: f64,
    pub reference_peak: f64,
    pub candidate_peak: f64,
    pub boundary_error: f64,
    pub timing_error: f64,
    pub height_error: f64,
    pub integral_abs_error: f64,
}

struct Pulse {
    previous: Option<f64>,
    incoming: f64,
    time: f64,
    end: f64,
    before: f64,
    peak: f64,
    after: f64,
}

fn pulses(trace: ChannelSeries<'_>, magnitude: f64) -> impl Iterator<Item = Pulse> + '_ {
    trace
        .times
        .array_windows::<3>()
        .zip(trace.values.array_windows::<3>())
        .enumerate()
        .filter_map(
            move |(i, (&[incoming, time, end], &[before, peak, after]))| {
                let (before, peak, after) = (before?, peak?, after?);
                (isolated_peak(before, peak, after, magnitude)
                    && sample_time_match_with_tol(incoming, time)
                    && !sample_time_match_with_tol(time, end))
                .then(|| Pulse {
                    previous: i.checked_sub(1).map(|p| trace.times[p]),
                    incoming,
                    time,
                    end,
                    before,
                    peak,
                    after,
                })
            },
        )
}

impl EventPulseEvidence {
    fn paired(candidate: &Pulse, reference: &Pulse) -> Option<Self> {
        // The reference must have explicit left and settled values.
        // Candidate event-left and settled rows may differ by the host's
        // location roundoff. No intervening observation may be swallowed
        // into the opening displacement.
        let start = candidate.incoming.min(reference.incoming);
        if reference.incoming != reference.time
            || candidate.end != reference.end
            || [candidate.previous, reference.previous]
                .into_iter()
                .flatten()
                .any(|t| t > start)
        {
            return None;
        }
        let height = (reference.peak - reference.before).abs();
        let duration = reference.end - reference.time;
        let timing_error = (candidate.time - reference.time).abs() / duration;
        let height_error = (candidate.peak - reference.peak).abs() / height;
        (height.is_finite()
            && duration.is_finite()
            && timing_error.is_finite()
            && height_error.is_finite())
        .then_some(Self {
            candidate_time: candidate.time,
            reference_time: reference.time,
            return_time: reference.end,
            reference_height: height,
            reference_peak: reference.peak,
            candidate_peak: candidate.peak,
            boundary_error: saturate(
                (reference.before - candidate.before)
                    .abs()
                    .max((reference.after - candidate.after).abs()),
            ),
            timing_error,
            height_error,
            integral_abs_error: 0.0,
        })
    }

    fn score(&self, scale: f64) -> f64 {
        let width = self.return_time - self.reference_time;
        (self.integral_abs_error / width / self.reference_height)
            .max(self.timing_error)
            .max(self.height_error)
            .max(self.boundary_error / scale)
    }
}

#[derive(Default)]
struct Integral {
    error: f64,
    duration: f64,
}

impl Integral {
    fn add(&mut self, interval: &[(f64, f64, f64); 2]) {
        let (t0, r0, o0) = interval[0];
        let (t1, r1, o1) = interval[1];
        self.error += continuous_interval_error((r0 - o0).abs(), (r1 - o1).abs(), t1 - t0);
        self.duration += t1 - t0;
    }
}

pub(super) fn compare(
    candidate: ChannelSeries<'_>,
    reference: ChannelSeries<'_>,
    acc: &ChannelErrorAccumulator,
    scale: ReferenceScale,
    rule: ChannelRule<'_>,
) -> Option<(f64, Vec<EventPulseEvidence>)> {
    if rule.use_step_hold || rule.phasor.is_some() || scale.excursion.is_some() {
        return None;
    }
    let mut expected = pulses(reference, scale.magnitude).peekable();
    expected.peek()?;
    let mut observed = pulses(candidate, scale.magnitude);
    let (pairs, []) = acc.paired_samples.as_chunks::<2>() else {
        return None;
    };
    let mut intervals = pairs.iter().peekable();
    let mut background = Integral::default();
    let mut evidence = Vec::new();
    let mut worst = 0.0_f64;
    for event in expected {
        let actual = observed.next()?;
        let mut record = EventPulseEvidence::paired(&actual, &event)?;
        let start = event.incoming.min(actual.incoming);
        while intervals.peek().is_some_and(|p| p[1].0 <= start) {
            background.add(intervals.next()?);
        }
        let mut pulse = Integral::default();
        let mut cursor = start;
        while cursor < event.end {
            let pair = intervals.next()?;
            if pair[0].0 != cursor || pair[1].0 > event.end {
                return None;
            }
            pulse.add(pair);
            cursor = pair[1].0;
        }
        record.integral_abs_error = saturate(pulse.error);
        worst = worst.max(record.score(scale.normalization_scale));
        evidence.push(record);
    }
    if observed.next().is_some() {
        return None;
    }
    for pair in intervals {
        background.add(pair);
    }
    if background.duration <= 0.0 {
        return None;
    }
    let base = background.error / background.duration / scale.normalization_scale;
    Some((saturate(worst.max(base)), evidence))
}
