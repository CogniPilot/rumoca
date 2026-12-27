//! Comparing two traces one closed batch of channels at a time.
//!
//! A trace with a fine output grid can hold billions of samples. Comparing
//! it whole means holding every channel of both traces at once, which on
//! the MSL gate's runners swaps until the job is cancelled. The comparison
//! is channel by channel except for three rules that read sibling channels.
//! The discrete-channel sets are per name, from the metadata, which every
//! batch carries. The array-group normalization floor reads every element of
//! an array; it is computed once, one reference channel at a time, by
//! [`array_group_floors`], and handed to every batch, so an array of any size
//! never has to be in memory whole. The phasor rule reads a phasor's two
//! components, so a batch holds whole phasor closures (at most three
//! channels each). Every channel of a batch is therefore scored exactly as
//! the whole-trace comparison scores it; [`finish_model_comparison`] then
//! merges the batches and aggregates once, in the whole comparison's order.
//! [`compare_model_traces`](super::compare_model_traces) is this with a
//! single batch holding everything and computing its own floors.

use super::{
    ArrayGroupFloors, BAD_CHANNEL_MAX_THRESHOLD, ChannelDeviationMetric, CommonChannels,
    CoverageGap, ExcursionChannel, ModelDeviationMetric, ReferenceDefect,
    SEVERE_CHANNEL_MAX_THRESHOLD, SimTrace, SimTraceVariableMeta, TraceCompareError, TraceSide,
    add_reference_floor, compare_common_channels, count_channel_agreement_bands_default,
    discrete_channel_names, initial_condition_stats, median_of_sorted, reference_floor_channels,
    validate_trace,
};
use std::collections::{BTreeMap, BTreeSet};

/// The comparison of one batch of channels: what the whole-trace comparison
/// gives for exactly those channels.
#[derive(Debug)]
pub struct PartialComparison(CommonChannels, Vec<(TraceSide, CoverageGap)>);

/// Compare the channels two traces have in common, as one batch.
///
/// `floors` are the whole traces' array-group floors ([`array_group_floors`])
/// when the batch is part of them; `None` computes them from the batch,
/// which is right only when the batch is the whole trace.
///
/// The traces are validated as the whole comparison validates them. A batch
/// with no comparable sample is not an error here: whether the model has
/// any is decided by [`finish_model_comparison`], over every batch.
pub fn compare_trace_batch(
    rumoca: &SimTrace,
    omc: &SimTrace,
    omc_tight: Option<&SimTrace>,
    floors: Option<&ArrayGroupFloors>,
) -> Result<PartialComparison, TraceCompareError> {
    if rumoca.times.is_empty() || omc.times.is_empty() {
        return Err(TraceCompareError::MissingTimes);
    }
    validate_trace("Rumoca", rumoca)?;
    validate_trace("OMC", omc)?;
    if let Some(tight) = omc_tight {
        validate_trace("OMC (tight tolerance)", tight)?;
    }
    let coverage = batch_coverage_gaps(rumoca, omc);
    compare_common_channels(rumoca, omc, omc_tight, floors)
        .map(|channels| PartialComparison(channels, coverage))
}

/// The array-group floors of two whole traces, reading the reference one
/// channel at a time through `omc_channel` (by name; `None` when the
/// reference has no such channel). These are exactly the floors the whole
/// comparison computes, given the window it scores (`scoring_window`).
pub fn array_group_floors<E>(
    rumoca: (&[f64], &[String], Option<&[SimTraceVariableMeta]>),
    omc: (&[f64], &[String], Option<&[SimTraceVariableMeta]>),
    window: Option<(f64, f64)>,
    mut omc_channel: impl FnMut(&str) -> Result<Option<Vec<Option<f64>>>, E>,
) -> Result<ArrayGroupFloors, E> {
    let (_, rumoca_names, rumoca_meta) = rumoca;
    let (omc_times, omc_names, omc_meta) = omc;
    let omc_names = omc_names.iter().collect::<BTreeSet<_>>();
    let common = rumoca_names
        .iter()
        .filter(|name| omc_names.contains(name))
        .cloned()
        .collect::<BTreeSet<_>>();
    let rumoca_discrete = discrete_channel_names(rumoca_meta);
    let omc_discrete = discrete_channel_names(omc_meta);
    let mut floors = ArrayGroupFloors::new();
    for name in reference_floor_channels(&common, &rumoca_discrete, &omc_discrete, window) {
        if let Some(values) = omc_channel(name)? {
            add_reference_floor(&mut floors, name, omc_times, &values, window);
        }
    }
    Ok(floors)
}

fn named_excursions(channels: &[ChannelDeviationMetric]) -> Vec<ExcursionChannel> {
    channels
        .iter()
        .filter_map(|channel| {
            Some(ExcursionChannel {
                name: channel.name.clone(),
                class: channel.reference_excursion?.class,
            })
        })
        .collect()
}

/// The model's metric from the comparisons of its batches.
///
/// The batches' channels are merged in name order, the order a single
/// whole-trace batch lists them in, so every sum and every tie in the
/// aggregate below falls exactly as it does for the whole comparison.
pub fn finish_model_comparison(
    model_name: &str,
    parts: Vec<PartialComparison>,
) -> Result<ModelDeviationMetric, TraceCompareError> {
    let mut channels = Vec::new();
    let mut undefined_phasor_channels = Vec::new();
    let mut contradicted_reference_angles = Vec::new();
    let mut unbounded_channels = Vec::new();
    let mut coverage = Vec::new();
    for PartialComparison(part, gaps) in parts {
        for gap in gaps {
            if !coverage.contains(&gap) {
                coverage.push(gap);
            }
        }
        channels.extend(part.channels);
        undefined_phasor_channels.extend(part.undefined_phasor_channels);
        contradicted_reference_angles.extend(part.contradicted_reference_angles);
        unbounded_channels.extend(part.unbounded_channels);
    }
    if channels.is_empty() {
        return Err(TraceCompareError::NoComparableSamples);
    }
    channels.sort_by(|a, b| a.name.cmp(&b.name));
    undefined_phasor_channels.sort();
    unbounded_channels.sort();
    let excursion_channels = named_excursions(&channels);
    contradicted_reference_angles.sort();
    let (reference_defects, candidate_coverage_gaps) =
        split_verdicts(&channels, contradicted_reference_angles, coverage);
    channels.sort_by(|a, b| {
        b.bounded_normalized_l1_error
            .partial_cmp(&a.bounded_normalized_l1_error)
            .unwrap_or(std::cmp::Ordering::Equal)
    });

    let compared_variables = channels.len();
    let samples_compared = channels.iter().map(|m| m.samples).sum::<usize>();
    let mean_channel_bounded_l1 = channels
        .iter()
        .map(|m| m.bounded_normalized_l1_error)
        .sum::<f64>()
        / compared_variables as f64;
    let max_channel_bounded_l1 = channels
        .iter()
        .map(|m| m.bounded_normalized_l1_error)
        .fold(0.0_f64, f64::max);
    let mut channel_scores = channels
        .iter()
        .map(|m| m.bounded_normalized_l1_error)
        .collect::<Vec<_>>();
    channel_scores.sort_by(|a, b| a.partial_cmp(b).unwrap_or(std::cmp::Ordering::Equal));
    let bounded_normalized_l1_score = median_of_sorted(&channel_scores).unwrap_or(0.0);
    let channel_counts = count_channel_agreement_bands_default(
        channels
            .iter()
            .map(|channel| channel.bounded_normalized_l1_error),
    );
    let channel_severe_count = channels
        .iter()
        .filter(|channel| channel.bounded_normalized_l1_error >= SEVERE_CHANNEL_MAX_THRESHOLD)
        .count();
    let channel_violation_mass = channels
        .iter()
        .map(|channel| (channel.bounded_normalized_l1_error - BAD_CHANNEL_MAX_THRESHOLD).max(0.0))
        .sum::<f64>();
    let initial_condition = initial_condition_stats(&channels);
    let channel_total = compared_variables.max(1) as f64;
    let event_pulse_channels = channels
        .iter()
        .filter(|m| !m.event_pulses.is_empty())
        .cloned()
        .collect();
    let worst_variables = channels.into_iter().take(10).collect();

    Ok(ModelDeviationMetric {
        model_name: model_name.to_string(),
        compared_variables,
        samples_compared,
        bounded_normalized_l1_score,
        mean_channel_bounded_normalized_l1: mean_channel_bounded_l1,
        max_channel_bounded_normalized_l1: max_channel_bounded_l1,
        channel_high_count: channel_counts.high_agreement,
        channel_minor_count: channel_counts.minor_agreement,
        channel_deviation_count: channel_counts.deviation,
        channel_severe_count,
        channel_high_percent: channel_counts.high_agreement as f64 / channel_total,
        channel_minor_percent: channel_counts.minor_agreement as f64 / channel_total,
        channel_deviation_percent: channel_counts.deviation as f64 / channel_total,
        channel_severe_percent: channel_severe_count as f64 / channel_total,
        channel_violation_mass,
        initial_condition,
        worst_variables,
        undefined_phasor_channels,
        unbounded_channels,
        excursion_channels,
        event_pulse_channels,
        reference_defects,
        candidate_coverage_gaps,
    })
}

/// The channels two traces have in common, in batches each costing at most
/// `budget` by `cost` unless a single closure costs more (it is then a
/// batch alone). Compare them with the whole traces' [`array_group_floors`].
///
/// Two channels are in one closure when one is a phasor the Rumoca metadata
/// records and the other one of its components. Batches list their channels
/// in name order; the batches are in the order of their first channel.
pub fn comparison_batches(
    rumoca_names: &[String],
    rumoca_meta: Option<&[SimTraceVariableMeta]>,
    omc_names: &[String],
    cost: impl Fn(&str) -> u64,
    budget: u64,
) -> Result<Vec<Vec<String>>, TraceCompareError> {
    let omc_names = omc_names.iter().collect::<BTreeSet<_>>();
    let common = rumoca_names
        .iter()
        .filter(|name| omc_names.contains(name))
        .cloned()
        .collect::<BTreeSet<_>>();
    if common.is_empty() {
        return Err(TraceCompareError::NoCommonVariables);
    }
    let index = common
        .iter()
        .enumerate()
        .map(|(position, name)| (name.as_str(), position))
        .collect::<BTreeMap<_, _>>();
    let mut closures = Closures::new(common.len());
    for meta in rumoca_meta.into_iter().flatten() {
        let Some(components) = meta.phasor.as_ref().and_then(|p| p.components.as_ref()) else {
            continue;
        };
        let Some(&phasor) = index.get(meta.name.as_str()) else {
            continue;
        };
        for component in [&components.re, &components.im] {
            if let Some(&component) = index.get(component.as_str()) {
                closures.join(phasor, component);
            }
        }
    }
    let mut members: BTreeMap<usize, Vec<usize>> = BTreeMap::new();
    for position in 0..common.len() {
        members
            .entry(closures.root(position))
            .or_default()
            .push(position);
    }
    let names = common.into_iter().collect::<Vec<_>>();
    let mut closures = members.into_values().collect::<Vec<_>>();
    closures.sort_by_key(|closure| closure[0]);
    let mut batches: Vec<Vec<String>> = Vec::new();
    let mut batch_cost = 0;
    for closure in closures {
        let closure_cost = closure.iter().map(|&p| cost(&names[p])).sum::<u64>();
        if batches.is_empty() || batch_cost + closure_cost > budget {
            batches.push(Vec::new());
            batch_cost = 0;
        }
        batch_cost += closure_cost;
        let batch = batches.last_mut().expect("a batch was just ensured");
        batch.extend(closure.into_iter().map(|p| names[p].clone()));
    }
    for batch in &mut batches {
        batch.sort();
    }
    Ok(batches)
}

/// Disjoint sets of channel positions (union by smaller root).
struct Closures(Vec<usize>);

impl Closures {
    fn new(len: usize) -> Self {
        Self((0..len).collect())
    }

    fn root(&mut self, mut position: usize) -> usize {
        while self.0[position] != position {
            self.0[position] = self.0[self.0[position]];
            position = self.0[position];
        }
        position
    }

    fn join(&mut self, a: usize, b: usize) {
        let (a, b) = (self.root(a), self.root(b));
        let (low, high) = (a.min(b), a.max(b));
        self.0[high] = low;
    }
}

/// Every comparison a test makes is also made in batches, at every budget
/// from one closure per batch to one batch for everything, and must give the
/// whole comparison's result exactly: the same metric to the last bit (its
/// JSON, which prints each float's shortest round-trip form) or the same
/// error. Each comparator test's own traces are thereby an equivalence test.
#[cfg(test)]
pub(super) fn assert_every_batching_agrees(
    model_name: &str,
    rumoca: &SimTrace,
    omc: &SimTrace,
    omc_tight: Option<&SimTrace>,
    whole: &Result<ModelDeviationMetric, TraceCompareError>,
) {
    let render = |result: &Result<ModelDeviationMetric, TraceCompareError>| match result {
        Ok(metric) => serde_json::to_string(metric).expect("metric serializes"),
        Err(error) => format!("error: {error:?}"),
    };
    let expected = render(whole);
    for budget in [0, 1, 2, 3, 5, u64::MAX] {
        let batched = batched_comparison(model_name, rumoca, omc, omc_tight, budget);
        assert_eq!(
            render(&batched),
            expected,
            "batch budget {budget} (one per channel)"
        );
    }
}

/// The batched comparison of in-memory traces, a channel costing 1.
#[cfg(test)]
fn batched_comparison(
    model_name: &str,
    rumoca: &SimTrace,
    omc: &SimTrace,
    omc_tight: Option<&SimTrace>,
    budget: u64,
) -> Result<ModelDeviationMetric, TraceCompareError> {
    if rumoca.times.is_empty() || omc.times.is_empty() {
        return Err(TraceCompareError::MissingTimes);
    }
    validate_trace("Rumoca", rumoca)?;
    validate_trace("OMC", omc)?;
    if let Some(tight) = omc_tight {
        validate_trace("OMC (tight tolerance)", tight)?;
    }
    let batches = comparison_batches(
        &rumoca.names,
        rumoca.variable_meta.as_deref(),
        &omc.names,
        |_| 1,
        budget,
    )?;
    let floors = array_group_floors::<std::convert::Infallible>(
        (
            &rumoca.times,
            &rumoca.names,
            rumoca.variable_meta.as_deref(),
        ),
        (&omc.times, &omc.names, omc.variable_meta.as_deref()),
        super::trace_coverage::scoring_window_of(rumoca, omc),
        |name| {
            Ok(omc
                .names
                .iter()
                .position(|candidate| candidate == name)
                .map(|index| omc.data[index].clone()))
        },
    )
    .unwrap_or_else(|never| match never {});
    let mut parts = Vec::new();
    for batch in batches {
        let tight = omc_tight.map(|tight| project(tight, &batch));
        parts.push(compare_trace_batch(
            &project(rumoca, &batch),
            &project(omc, &batch),
            tight.as_ref(),
            Some(&floors),
        )?);
    }
    finish_model_comparison(model_name, parts)
}

/// The channels of `trace` named in `names` (those it has), with their
/// metadata in the trace's order: what a trace store's projection reads back.
#[cfg(test)]
fn project(trace: &SimTrace, names: &[String]) -> SimTrace {
    let wanted = names.iter().collect::<BTreeSet<_>>();
    let (names, data) = trace
        .names
        .iter()
        .zip(&trace.data)
        .filter(|(name, _)| wanted.contains(name))
        .map(|(name, column)| (name.clone(), column.clone()))
        .unzip();
    SimTrace {
        experiment: trace.experiment,
        required_channels: super::missing_required_channels(&trace.required_channels, &trace.names),
        model_name: trace.model_name.clone(),
        times: trace.times.clone(),
        names,
        data,
        variable_meta: trace.variable_meta.as_ref().map(|meta| {
            meta.iter()
                .filter(|entry| wanted.contains(&entry.name))
                .cloned()
                .collect()
        }),
        certification_profile: trace.certification_profile.clone(),
        termination: trace.termination.clone(),
    }
}

/// The coverage gaps of one batch (see the `trace_coverage` module): each
/// trace's truncation, and the null tail of every channel the two traces have
/// in common, on either side. A whole-trace gap repeats in every batch;
/// [`finish_model_comparison`] keeps one.
fn batch_coverage_gaps(rumoca: &SimTrace, omc: &SimTrace) -> Vec<(TraceSide, CoverageGap)> {
    let mut gaps = super::trace_coverage::range_gaps(rumoca, omc);
    gaps.extend(super::trace_coverage::missing_channel_gaps(rumoca));
    let reference = omc.names.iter().zip(&omc.data).collect::<BTreeMap<_, _>>();
    for (name, rumoca_values) in rumoca.names.iter().zip(&rumoca.data) {
        let Some(reference_values) = reference.get(name) else {
            continue;
        };
        for (side, times, values) in [
            (TraceSide::Rumoca, &rumoca.times, rumoca_values),
            (TraceSide::Reference, &omc.times, *reference_values),
        ] {
            if let Some(gap) = super::trace_coverage::null_tail(name, times, values) {
                gaps.push((side, gap));
            }
        }
    }
    gaps
}

/// The model's reference defects (each channel's isolated spikes, the angle
/// channels whose reference contradicts its own components, then the
/// reference side's coverage gaps) and Rumoca's own coverage gaps, which fail
/// the model. The one place the comparator sorts verdicts by side.
fn split_verdicts(
    channels: &[ChannelDeviationMetric],
    contradicted_reference_angles: Vec<String>,
    coverage: Vec<(TraceSide, CoverageGap)>,
) -> (Vec<ReferenceDefect>, Vec<CoverageGap>) {
    let mut reference_defects = channels
        .iter()
        .flat_map(|channel| {
            channel
                .reference_spike_times
                .iter()
                .map(|&time| ReferenceDefect::IsolatedSpike {
                    channel: channel.name.clone(),
                    time,
                })
        })
        .chain(
            contradicted_reference_angles
                .into_iter()
                .map(|channel| ReferenceDefect::PhasorAngle { channel }),
        )
        .collect::<Vec<_>>();
    let mut candidate_coverage_gaps = Vec::new();
    for (side, gap) in coverage {
        match side {
            TraceSide::Reference => reference_defects.push(ReferenceDefect::Coverage { gap }),
            TraceSide::Rumoca => candidate_coverage_gaps.push(gap),
        }
    }
    (reference_defects, candidate_coverage_gaps)
}
