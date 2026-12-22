//! Comparison of a channel the Rumoca trace records as a function of a
//! phasor (SPEC_0050).
//!
//! Solve lowering records, from the channel's defining equation, that it is
//! the angle `atan2(im, re)` of two component channels or the cosine of that
//! angle (`SolveVariableMeta::phasor`). Two facts follow, and the comparator
//! uses nothing else:
//!
//! - An angle is meaningful only modulo `2*pi`, so an angle channel compares
//!   by the shortest signed difference on the circle and interpolates along
//!   the shortest arc; `pi` and `-pi` across the `atan2` branch cut agree, and
//!   a real phase error at any nonzero magnitude is still its full arc.
//! - Neither function is defined where the phasor is zero. The test needs the
//!   phasor's component channels, so an angle recorded without components
//!   (its `atan2` operands are not both visible scalars) never drops a
//!   sample. A grid sample
//!   carries no angle evidence when the phasor is zero at the comparator's
//!   own resolution in both traces: `|(re, im)| <= n_h * min(S_re, S_im)`,
//!   where `S` is a component channel's normalization scale and `n_h` the
//!   largest normalized error a high-agreement channel may carry, so every
//!   angle is the angle of a phasor the component comparison cannot tell
//!   from this one. Such a sample is dropped only when both component
//!   channels are themselves compared in both traces and each is high, so
//!   the components carry the verdict there. A sample is never dropped on the
//!   angle alone.
//!
//! A channel the dropped samples leave without a comparable sample pair is
//! reported among the model's undefined phasor channels instead of as a
//! compared channel.
//!
//! A reference angle can also contradict the reference's own components: OMC
//! records `arg(V_m) = 0` where its `V_m` is a negative real number, whose
//! `atan2` angle is `pi` (MSL `ComplexMath.arg` is `atan2` for `phi0 = 0`).
//! The record keeps each component only up to sign, so the angle is `atan2`
//! of its components under one of four choices of signs, fixed by the model.
//! The rule applies only when both component channels are compared and high.
//!
//! - Rumoca's side is held to every sample: some choice must fit each one,
//!   where a sample fits when its angle is the angle of a phasor the
//!   component comparison accepts around its components (each within its
//!   own resolution `n_h * S`), and every angle fits where that box of
//!   phasors reaches zero.
//! - The reference's side is judged by the channel metric: under each
//!   choice, the reference's recorded angle is scored, by the angle rule,
//!   against the `atan2` of the reference's own components (no sample where
//!   the box reaches zero). A few wrong samples leave a choice high.
//!
//! When Rumoca's angle fits a choice and the reference's angle is high under
//! none, the reference channel is no `atan2` of its own components: it is
//! reported as a reference defect instead of a compared channel, and its
//! components carry the verdict. A reference that evaluates any one choice,
//! up to a few bad samples, scores high under it, so a Rumoca angle of the
//! wrong signs keeps its error.
//!
//! The limit is the channel metric's own: a reference wrong on enough of its
//! samples to fail the high bar under its true signs (about a fifth of them
//! stuck at a constant, in a uniform sweep) scores high under no choice, and
//! a Rumoca angle of the wrong signs against it is then not scored. The
//! channel is still named as a `PhasorAngle` reference defect, so the report
//! shows it rather than passing it silently.

use std::collections::BTreeMap;

use rumoca_ir_solve::{SolvePhasor, SolvePhasorComponents, SolvePhasorFunction};
use serde::{Deserialize, Serialize};

use super::{
    AgreementBand, ChannelDeviationMetric, ChannelSeries, HIGH_AGREEMENT_CHANNEL_THRESHOLD,
    MINOR_AGREEMENT_CHANNEL_THRESHOLD, SimTrace, TracePair, classify_channel_error,
    grid::{Bracket, Interp, Probe, eval},
};

/// How one channel was compared as a function of a phasor.
#[derive(Debug, Clone, PartialEq, Eq, Deserialize, Serialize)]
pub struct PhasorChannelEvidence {
    pub function: SolvePhasorFunction,
    /// The phasor's component channels, when the trace records them.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub components: Option<SolvePhasorComponents>,
    /// Grid samples dropped because the phasor is zero at the comparator's
    /// resolution in both traces and its components agree.
    pub undefined_samples: usize,
}

/// Every channel the Rumoca trace records as a function of a phasor.
pub(super) fn recorded_phasors(trace: &SimTrace) -> impl Iterator<Item = (&String, &SolvePhasor)> {
    trace
        .variable_meta
        .iter()
        .flatten()
        .filter_map(|meta| Some((&meta.name, meta.phasor.as_ref()?)))
}

/// The comparison rule of one phasor channel.
pub(super) struct PhasorRule<'a> {
    phasor: &'a SolvePhasor,
    zero: Option<ZeroPhasor<'a>>,
}

/// Both traces' component channels of a phasor whose components agree, and
/// the radius below which the comparator cannot tell the phasor from zero.
struct ZeroPhasor<'a> {
    rumoca: [ChannelSeries<'a>; 2],
    omc: [ChannelSeries<'a>; 2],
    use_step_hold: [bool; 2],
    resolution: f64,
    /// The radius of the box of phasors the component comparison accepts
    /// around a sample: each component within its own resolution.
    acceptance_radius: f64,
}

/// An angle recorded without components.
static ANGLE_ONLY: SolvePhasor = SolvePhasor {
    function: SolvePhasorFunction::Angle,
    components: None,
};

/// The signs of `(re, im)` under which an angle can be `atan2(im, re)`.
const COMPONENT_SIGNS: [[f64; 2]; 4] = [[1.0, 1.0], [1.0, -1.0], [-1.0, 1.0], [-1.0, -1.0]];

impl<'a> PhasorRule<'a> {
    /// The rule for `phasor`, given the pointwise metrics of every compared
    /// channel; the zero test applies only when both components are compared
    /// and high.
    pub(super) fn new(
        phasor: &'a SolvePhasor,
        pair: &'a TracePair<'a>,
        pointwise: &BTreeMap<String, ChannelDeviationMetric>,
    ) -> Self {
        Self {
            phasor,
            zero: ZeroPhasor::of(phasor, pair, pointwise),
        }
    }

    /// True when the phasor is zero at the comparator's resolution in both
    /// traces at the probe's time and its components agree.
    pub(super) fn undefined_at(&self, probe: Probe) -> bool {
        self.zero
            .as_ref()
            .is_some_and(|zero| zero.is_zero_at(probe))
    }

    /// How the channel is read between samples: an angle along the shortest
    /// arc, anything else by the channel's own rule.
    pub(super) fn interp(&self, use_step_hold: bool) -> Interp {
        match self.phasor.function {
            SolvePhasorFunction::Angle if !use_step_hold => Interp::Arc,
            _ => Interp::of(use_step_hold),
        }
    }

    /// The Rumoca value `rumoca` as compared with the OMC value `omc`: an
    /// angle is moved to the branch nearest `omc`, so the two differ by their
    /// shortest signed arc.
    pub(super) fn align(&self, rumoca: f64, omc: f64) -> f64 {
        match self.phasor.function {
            SolvePhasorFunction::Angle => omc + shortest_arc(rumoca - omc),
            SolvePhasorFunction::CosineOfAngle => rumoca,
        }
    }

    /// The angle rule alone, for an angle whose components are not compared:
    /// shortest-arc alignment and interpolation, no dropped sample.
    pub(super) fn angle_only() -> PhasorRule<'static> {
        PhasorRule {
            phasor: &ANGLE_ONLY,
            zero: None,
        }
    }

    /// True when the reference of the angle channel `name` contradicts its
    /// own components while Rumoca's agrees with its own (see the module
    /// documentation).
    pub(super) fn reference_contradicts_components(
        &self,
        pair: &TracePair<'_>,
        name: &str,
    ) -> bool {
        let (SolvePhasorFunction::Angle, Some(components)) = (self.phasor.function, &self.zero)
        else {
            return false;
        };
        let Some((rumoca, omc)) = pair.series(name) else {
            return false;
        };
        components.rumoca_fits_some_signs(rumoca)
            && COMPONENT_SIGNS.into_iter().all(|signs| {
                components
                    .reference_angles(omc.times, signs)
                    .and_then(|expected| pair.reference_angle_against(name, &expected))
                    .is_some_and(|metric| !is_high(&metric))
            })
    }

    pub(super) fn evidence(&self, undefined_samples: usize) -> PhasorChannelEvidence {
        PhasorChannelEvidence {
            function: self.phasor.function,
            components: self.phasor.components.clone(),
            undefined_samples,
        }
    }
}

impl<'a> ZeroPhasor<'a> {
    /// The zero test of `phasor`, when it records its components and both
    /// are compared and high.
    fn of(
        phasor: &SolvePhasor,
        pair: &'a TracePair<'a>,
        pointwise: &BTreeMap<String, ChannelDeviationMetric>,
    ) -> Option<Self> {
        let recorded = phasor.components.as_ref()?;
        let components = [recorded.re.as_str(), recorded.im.as_str()];
        let metrics = components.map(|component| pointwise.get(component));
        let scales = metrics
            .into_iter()
            .map(|metric| {
                metric
                    .filter(|metric| is_high(metric))
                    .map(|metric| metric.normalization_scale)
            })
            .collect::<Option<Vec<_>>>()?;
        let scale = scales.iter().copied().fold(f64::INFINITY, f64::min);
        let acceptance_radius = high_agreement_normalized_error() * scales[0].hypot(scales[1]);
        let (rumoca_re, omc_re) = pair.series(components[0])?;
        let (rumoca_im, omc_im) = pair.series(components[1])?;
        Some(Self {
            rumoca: [rumoca_re, rumoca_im],
            omc: [omc_re, omc_im],
            use_step_hold: components.map(|component| pair.is_discrete(component)),
            resolution: high_agreement_normalized_error() * scale,
            acceptance_radius,
        })
    }

    /// True when some choice of signs fits every sample of Rumoca's angle
    /// `rumoca`; false when its components are not sampled at its times.
    fn rumoca_fits_some_signs(&self, rumoca: ChannelSeries<'_>) -> bool {
        let Some(rows) = rows(&self.rumoca, rumoca) else {
            return false;
        };
        COMPONENT_SIGNS.into_iter().any(|signs| {
            rows.iter().all(|&row| {
                self.arc_excess(row, signs)
                    .is_none_or(|excess| excess <= 0.0)
            })
        })
    }

    /// The angle of the reference's components under `signs` on each of the
    /// reference's samples at `times`, none where the box of phasors the
    /// component comparison accepts reaches zero (every angle fits there);
    /// `None` when the components are not sampled at `times`.
    fn reference_angles(&self, times: &[f64], signs: [f64; 2]) -> Option<Vec<Option<f64>>> {
        let [re, im] = &self.omc;
        if re.times != times || im.times != times {
            return None;
        }
        Some(
            re.values
                .iter()
                .zip(im.values)
                .map(|(&re, &im)| {
                    let (re, im) = (re?, im?);
                    (re.hypot(im) > self.acceptance_radius)
                        .then(|| (signs[1] * im).atan2(signs[0] * re))
                })
                .collect(),
        )
    }

    /// How far the angle of `[angle, re, im]` lies outside the arc of angles
    /// of the phasors the component comparison accepts around
    /// `(signs[0] * re, signs[1] * im)`: positive when outside. `None` when
    /// that box reaches zero, where every angle is accepted.
    fn arc_excess(&self, [angle, re, im]: [f64; 3], signs: [f64; 2]) -> Option<f64> {
        let magnitude = re.hypot(im);
        if magnitude <= self.acceptance_radius {
            return None;
        }
        let expected = (signs[1] * im).atan2(signs[0] * re);
        let tolerance = (self.acceptance_radius / magnitude).asin();
        Some(shortest_arc(angle - expected).abs() - tolerance)
    }

    /// Each component is read at the probe's bracket in its own trace, by
    /// its own rule: the bracket is where the time falls, whatever the rule.
    fn is_zero_at(&self, probe: Probe) -> bool {
        [(&self.rumoca, probe.rumoca), (&self.omc, probe.omc)]
            .into_iter()
            .all(|(series, at)| {
                self.magnitude(series, probe.t, at)
                    .is_some_and(|magnitude| magnitude <= self.resolution)
            })
    }

    /// One trace's phasor magnitude at `t`, which falls at `at` in its times.
    fn magnitude(&self, series: &[ChannelSeries<'_>; 2], t: f64, at: Bracket) -> Option<f64> {
        let component = |k: usize| {
            eval(
                series[k].times,
                series[k].values,
                t,
                at,
                Interp::of(self.use_step_hold[k]),
            )
        };
        Some(component(0)?.hypot(component(1)?))
    }
}

/// One trace's samples of `angle` with its components' values on the same
/// sample, each finite; `None` when the components are not sampled at the
/// angle's times.
fn rows(components: &[ChannelSeries<'_>; 2], angle: ChannelSeries<'_>) -> Option<Vec<[f64; 3]>> {
    if angle.times.len() != angle.values.len()
        || components.iter().any(|component| {
            component.times != angle.times || component.values.len() != angle.values.len()
        })
    {
        return None;
    }
    Some(
        (0..angle.values.len())
            .filter_map(|k| {
                let row = [
                    angle.values[k]?,
                    components[0].values[k]?,
                    components[1].values[k]?,
                ];
                row.iter().all(|value| value.is_finite()).then_some(row)
            })
            .collect(),
    )
}

fn is_high(metric: &ChannelDeviationMetric) -> bool {
    classify_channel_error(
        metric.bounded_normalized_l1_error,
        HIGH_AGREEMENT_CHANNEL_THRESHOLD,
        MINOR_AGREEMENT_CHANNEL_THRESHOLD,
    ) == AgreementBand::HighAgreement
}

/// The largest normalized L1 error a high-agreement channel may carry: a
/// channel is high when `e / (1 + e)` is below the high threshold.
fn high_agreement_normalized_error() -> f64 {
    HIGH_AGREEMENT_CHANNEL_THRESHOLD / (1.0 - HIGH_AGREEMENT_CHANNEL_THRESHOLD)
}

/// `difference` moved by a whole number of turns into `[-pi, pi]`.
pub(super) fn shortest_arc(difference: f64) -> f64 {
    difference - std::f64::consts::TAU * (difference / std::f64::consts::TAU).round()
}
