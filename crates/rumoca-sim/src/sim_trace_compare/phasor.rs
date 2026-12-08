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

use std::collections::BTreeMap;

use rumoca_ir_solve::{SolvePhasor, SolvePhasorComponents, SolvePhasorFunction};
use serde::{Deserialize, Serialize};

use super::{
    AgreementBand, ChannelDeviationMetric, ChannelRule, ChannelSeries,
    HIGH_AGREEMENT_CHANNEL_THRESHOLD, MINOR_AGREEMENT_CHANNEL_THRESHOLD, SimTrace, TracePair,
    array_element_base, classify_channel_error, compare_channel, interp_channel, interp_linear_by,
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
}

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
    /// traces at `t` and its components agree.
    pub(super) fn undefined_at(&self, t: f64) -> bool {
        self.zero.as_ref().is_some_and(|zero| zero.is_zero_at(t))
    }

    /// One trace's channel value at `t`: an angle interpolates along the
    /// shortest arc.
    pub(super) fn interp(
        &self,
        series: ChannelSeries<'_>,
        t: f64,
        use_step_hold: bool,
    ) -> Option<f64> {
        match self.phasor.function {
            SolvePhasorFunction::Angle if !use_step_hold => {
                interp_linear_by(series.times, series.values, t, |v0, v1| {
                    shortest_arc(v1 - v0)
                })
            }
            _ => interp_channel(series.times, series.values, t, use_step_hold),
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

    /// The channel `name` compared under this rule. If the OMC reference
    /// exhibits the zero-angle fold, compare against its component angle and
    /// record it in `self_inconsistent`.
    pub(super) fn compare(
        &self,
        name: &str,
        pair: &TracePair<'_>,
        self_inconsistent: &mut Vec<String>,
    ) -> Option<ChannelDeviationMetric> {
        let from_components = self
            .folded_reference_angle(name, pair)
            .filter(|angle| !self.reference_agrees(name, pair, angle));
        let Some(angle) = from_components else {
            return pair.compare(name, Some(self));
        };
        self_inconsistent.push(name.to_string());
        let (rumoca, _) = pair.series(name)?;
        let reference = ChannelSeries::new(&pair.omc.times, &angle);
        compare_channel(name, rumoca, reference, self.channel_rule(name, pair))
    }

    /// Whether the OMC reference of the angle `name` agrees with
    /// `from_components`, the angle of the reference's own components:
    /// compared as an angle channel, the reported reference would be high.
    fn reference_agrees(
        &self,
        name: &str,
        pair: &TracePair<'_>,
        from_components: &[Option<f64>],
    ) -> bool {
        let Some((_, reported)) = pair.series(name) else {
            return true;
        };
        let recomputed = ChannelSeries::new(&pair.omc.times, from_components);
        compare_channel(name, recomputed, reported, self.channel_rule(name, pair))
            .is_none_or(|metric| is_high(&metric))
    }

    /// How the angle `name` is compared with a reference recomputed from
    /// components: as an angle under this rule, with no tight-tolerance
    /// reference to classify an excursion.
    fn channel_rule<'r>(&'r self, name: &str, pair: &TracePair<'_>) -> ChannelRule<'r> {
        let use_step_hold = pair.is_discrete(name);
        ChannelRule {
            use_step_hold,
            array_group_floor: array_element_base(name)
                .filter(|_| !use_step_hold)
                .and_then(|base| pair.array_group_floors.get(base))
                .copied(),
            phasor: Some(self),
            omc_tight: None,
        }
    }

    /// OMC can fold `atan2(0, re)` to zero even where `re` is negative.
    /// Reconstruct only that pattern. An observed negative real value must
    /// have both a reported angle and an imaginary value at the same sample.
    /// Keep the reported angle wherever either component is missing.
    fn folded_reference_angle(&self, name: &str, pair: &TracePair<'_>) -> Option<Vec<Option<f64>>> {
        if self.phasor.function != SolvePhasorFunction::Angle {
            return None;
        }
        let components = self.phasor.components.as_ref()?;
        let (_, re) = pair.series(&components.re)?;
        let (_, im) = pair.series(&components.im)?;
        let (_, reported) = pair.series(name)?;
        if reported.values.iter().flatten().any(|&angle| angle != 0.0)
            || im.values.iter().flatten().any(|&value| value != 0.0)
        {
            return None;
        }
        let samples = re.values.iter().zip(im.values).zip(reported.values);
        if !samples.clone().any(|((re, im), reported)| {
            re.is_some_and(|re| re.is_finite() && re < 0.0) && im.is_some() && reported.is_some()
        }) {
            return None;
        }
        Some(
            samples
                .map(|((re, im), &reported)| match (re, im, reported) {
                    (Some(re), Some(im), Some(_)) if re.is_finite() => Some(im.atan2(*re)),
                    _ => reported,
                })
                .collect(),
        )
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
        let scale = metrics
            .into_iter()
            .map(|metric| {
                metric
                    .filter(|metric| is_high(metric))
                    .map(|metric| metric.normalization_scale)
            })
            .collect::<Option<Vec<_>>>()?
            .into_iter()
            .fold(f64::INFINITY, f64::min);
        let (rumoca_re, omc_re) = pair.series(components[0])?;
        let (rumoca_im, omc_im) = pair.series(components[1])?;
        Some(Self {
            rumoca: [rumoca_re, rumoca_im],
            omc: [omc_re, omc_im],
            use_step_hold: components.map(|component| pair.is_discrete(component)),
            resolution: high_agreement_normalized_error() * scale,
        })
    }

    fn is_zero_at(&self, t: f64) -> bool {
        [self.rumoca, self.omc].iter().all(|series| {
            self.magnitude(series, t)
                .is_some_and(|magnitude| magnitude <= self.resolution)
        })
    }

    /// One trace's phasor magnitude at `t`.
    fn magnitude(&self, series: &[ChannelSeries<'_>; 2], t: f64) -> Option<f64> {
        let component =
            |k: usize| interp_channel(series[k].times, series[k].values, t, self.use_step_hold[k]);
        Some(component(0)?.hypot(component(1)?))
    }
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
fn shortest_arc(difference: f64) -> f64 {
    difference - std::f64::consts::TAU * (difference / std::f64::consts::TAU).round()
}
