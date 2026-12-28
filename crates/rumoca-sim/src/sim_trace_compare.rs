mod batched;
mod event_pulses;
mod exact_zero;
mod excursion;
mod grid;
mod normalization;
mod phasor;
mod reference_spikes;
#[cfg(test)]
mod tests;
mod trace_coverage;

use excursion::{channel_reference_scale, excursion_normalized_error};
use grid::{GridCell, Interp, Probe, eval};
use normalization::{
    ReferenceScale, array_element_base, range_is_degenerate, reference_scale,
    robust_reference_percentiles, sample_range,
};
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};
use std::path::Path;

pub use batched::{
    PartialComparison, array_group_floors, compare_trace_batch, comparison_batches,
    finish_model_comparison,
};
pub use event_pulses::EventPulseEvidence;
pub use excursion::{
    ExcursionChannel, ExcursionClass, ExcursionEvidence, reference_excursion_channels,
};
pub use phasor::PhasorChannelEvidence;
pub use reference_spikes::ReferenceDefect;
pub use trace_coverage::{
    CoverageGap, TraceExperiment, TraceSide, TraceTermination, missing_required_channels,
    scoring_window,
};

const GRID_DEDUP_EPS: f64 = 1.0e-12;
const THRESHOLD_COMPARE_EPS: f64 = 1.0e-12;
const RANGE_LOW_QUANTILE: f64 = 0.05;
const RANGE_HIGH_QUANTILE: f64 = 0.95;
const NORMALIZATION_SCALE_EPS: f64 = 1.0e-12;
pub const HIGH_AGREEMENT_CHANNEL_THRESHOLD: f64 = 0.05;
pub const MINOR_AGREEMENT_CHANNEL_THRESHOLD: f64 = 0.20;
pub const MODEL_HIGH_MIN_HIGH_CHANNEL_SHARE: f64 = 0.80;
pub const MODEL_HIGH_MAX_DEVIATION_CHANNEL_SHARE: f64 = 0.0;
pub const MODEL_MINOR_MIN_HIGH_PLUS_MINOR_CHANNEL_SHARE: f64 = 0.90;
pub const MODEL_MINOR_MAX_DEVIATION_CHANNEL_SHARE: f64 = 0.10;
pub const HIGH_AGREEMENT_MAX_CHANNEL_THRESHOLD: f64 = 0.05;
pub const HIGH_AGREEMENT_MEAN_CHANNEL_THRESHOLD: f64 = 0.01;
pub const MINOR_AGREEMENT_MAX_CHANNEL_THRESHOLD: f64 = 0.20;
pub const MINOR_AGREEMENT_MEAN_CHANNEL_THRESHOLD: f64 = 0.05;
/// Level agreement tolerance for the event-timing predicate, as a fraction of
/// the channel's own normalization scale.
const EVENT_MISMATCH_LEVEL_TOLERANCE_FRACTION: f64 = 0.02;
/// Largest share of *one level hold* a timing-shifted step-hold channel may
/// spend disagreeing before the deviation is treated as a value disagreement.
///
/// Applied per hold rather than per horizon. Level holds partition the compared
/// window, so bounding every hold also bounds the total: a channel that keeps
/// the majority of every hold in agreement necessarily keeps the majority of
/// the horizon in agreement. The converse does not hold, and that gap is the
/// hole this constant used to leave open — see
/// [`event_time_mismatch_dominates`].
const EVENT_MISMATCH_MAX_HOLD_DISAGREEMENT_SHARE: f64 = 0.50;
/// Share of the disagreeing samples whose value must be a level the other trace
/// also reaches for the deviation to be a shift rather than a wrong value.
const EVENT_MISMATCH_MIN_LEVEL_MATCH_SHARE: f64 = 0.90;
pub const BAD_CHANNEL_MAX_THRESHOLD: f64 = 0.20;
pub const SEVERE_CHANNEL_MAX_THRESHOLD: f64 = 0.80;

#[derive(Debug, Clone, Deserialize, Serialize)]
pub struct SimTrace {
    #[serde(default)]
    pub model_name: Option<String>,
    pub times: Vec<f64>,
    pub names: Vec<String>,
    pub data: Vec<Vec<Option<f64>>>,
    #[serde(default)]
    pub variable_meta: Option<Vec<SimTraceVariableMeta>>,
    /// Typed evidence that pointwise comparison cannot certify this trace.
    ///
    /// Absence means the trace remains a normal pointwise-comparison candidate;
    /// it does not mean the trace has been certified.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub certification_profile: Option<TraceCertificationProfile>,
    /// The time range the run was asked to cover (see `trace_coverage`).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub experiment: Option<TraceExperiment>,
    /// The model's own `terminate`, when it ended the run (see
    /// `trace_coverage`).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub termination: Option<TraceTermination>,
    /// The model's required channels, from the model (see `trace_coverage`).
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub required_channels: Vec<String>,
}

/// Why a trace is not identifiable by pointwise comparison against one OMC run.
#[derive(Debug, Clone, Copy, Deserialize, Serialize, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub enum TraceNonidentifiabilityReason {
    /// A random operation makes one unaligned realization non-identifying.
    Stochastic,
    /// Exponential sensitivity makes a long pointwise trajectory non-identifying.
    DeterministicChaotic,
}

/// Proof work that must replace pointwise comparison before the trace is certified.
#[derive(Debug, Clone, Copy, Deserialize, Serialize, PartialEq, Eq, PartialOrd, Ord)]
#[serde(rename_all = "snake_case")]
pub enum TraceProofObligation {
    GeneratorAndSeedParity,
    InvariantRefinement,
    StatisticalRefinement,
}

/// Solve operations whose result depends on a random stream or seed.
#[derive(Debug, Clone, Copy, Deserialize, Serialize, PartialEq, Eq, PartialOrd, Ord)]
pub enum TraceRandomOpKind {
    RandomInitialState,
    RandomResult,
    RandomState,
    ImpureRandomInit,
    ImpureRandom,
    ImpureRandomInteger,
}

/// Machine-readable evidence for a non-identifiability classification.
#[derive(Debug, Clone, Deserialize, Serialize, PartialEq)]
#[serde(tag = "reason", rename_all = "snake_case")]
pub enum TraceNonidentifiabilityEvidence {
    Stochastic {
        /// Random Solve op kinds found by typed IR traversal.
        random_op_kinds: Vec<TraceRandomOpKind>,
    },
    DeterministicChaotic {
        /// A strictly positive lower bound supplied by an analysis artifact.
        maximum_lyapunov_exponent_lower_bound: f64,
        /// Lower-case SHA-256 digest of that analysis artifact.
        analysis_sha256: String,
        analysis_samples: usize,
    },
}

/// A non-identifiable trace is explicitly uncertified until its obligations exist.
#[derive(Debug, Clone, Deserialize, Serialize, PartialEq)]
pub struct TraceCertificationProfile {
    pub evidence: TraceNonidentifiabilityEvidence,
    pub outstanding_proof_obligations: Vec<TraceProofObligation>,
}

impl TraceCertificationProfile {
    #[must_use]
    pub fn stochastic(mut random_op_kinds: Vec<TraceRandomOpKind>) -> Self {
        random_op_kinds.sort();
        random_op_kinds.dedup();
        Self {
            evidence: TraceNonidentifiabilityEvidence::Stochastic { random_op_kinds },
            outstanding_proof_obligations: vec![
                TraceProofObligation::GeneratorAndSeedParity,
                TraceProofObligation::StatisticalRefinement,
            ],
        }
    }

    #[must_use]
    pub fn reason(&self) -> TraceNonidentifiabilityReason {
        match &self.evidence {
            TraceNonidentifiabilityEvidence::Stochastic { .. } => {
                TraceNonidentifiabilityReason::Stochastic
            }
            TraceNonidentifiabilityEvidence::DeterministicChaotic { .. } => {
                TraceNonidentifiabilityReason::DeterministicChaotic
            }
        }
    }

    /// Fail closed: malformed or incomplete evidence cannot remove a trace from
    /// pointwise certification.
    pub fn validate(&self) -> Result<(), String> {
        match &self.evidence {
            TraceNonidentifiabilityEvidence::Stochastic { random_op_kinds } => {
                if random_op_kinds.is_empty() {
                    return Err("stochastic evidence names no random Solve operation".to_string());
                }
                if !random_op_kinds.windows(2).all(|pair| pair[0] < pair[1]) {
                    return Err(
                        "stochastic random Solve operations must be sorted and unique".to_string(),
                    );
                }
                require_obligations(
                    &self.outstanding_proof_obligations,
                    &[
                        TraceProofObligation::GeneratorAndSeedParity,
                        TraceProofObligation::StatisticalRefinement,
                    ],
                )
            }
            TraceNonidentifiabilityEvidence::DeterministicChaotic {
                maximum_lyapunov_exponent_lower_bound,
                analysis_sha256,
                analysis_samples,
            } => {
                if !maximum_lyapunov_exponent_lower_bound.is_finite()
                    || *maximum_lyapunov_exponent_lower_bound <= 0.0
                {
                    return Err(
                        "deterministic-chaotic evidence requires a positive finite Lyapunov lower bound"
                            .to_string(),
                    );
                }
                if *analysis_samples < 2 {
                    return Err(
                        "deterministic-chaotic evidence requires at least two analysis samples"
                            .to_string(),
                    );
                }
                if analysis_sha256.len() != 64
                    || !analysis_sha256
                        .bytes()
                        .all(|byte| byte.is_ascii_digit() || (b'a'..=b'f').contains(&byte))
                {
                    return Err(
                        "deterministic-chaotic evidence requires a lower-case SHA-256 digest"
                            .to_string(),
                    );
                }
                require_obligations(
                    &self.outstanding_proof_obligations,
                    &[
                        TraceProofObligation::InvariantRefinement,
                        TraceProofObligation::StatisticalRefinement,
                    ],
                )
            }
        }
    }
}

fn require_obligations(
    actual: &[TraceProofObligation],
    required: &[TraceProofObligation],
) -> Result<(), String> {
    if required
        .iter()
        .all(|obligation| actual.contains(obligation))
    {
        Ok(())
    } else {
        Err("trace-nonidentifiable evidence omits a required proof obligation".to_string())
    }
}

#[derive(Debug, Clone, Deserialize, Serialize)]
pub struct SimTraceVariableMeta {
    pub name: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub role: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub value_type: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub variability: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub time_domain: Option<String>,
    /// For a generated state a reduced state selection integrates, the source
    /// scalar it equals (Solve IR `SolveVariableMeta::state_coordinate`).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub state_coordinate: Option<rumoca_ir_solve::SolveStateCoordinate>,
    /// For an angle or power-factor channel, the phasor it is a function of
    /// (Solve IR `SolveVariableMeta::phasor`).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub phasor: Option<rumoca_ir_solve::SolvePhasor>,
}

impl SimTraceVariableMeta {
    /// The trace record of one simulated variable's metadata.
    pub fn of(meta: &crate::SimVariableMeta) -> Self {
        Self {
            name: meta.name.clone(),
            role: Some(meta.role.clone()),
            value_type: meta.value_type.clone(),
            variability: meta.variability.clone(),
            time_domain: meta.time_domain.clone(),
            state_coordinate: meta.state_coordinate.clone(),
            phasor: meta.phasor.clone(),
        }
    }
}

#[derive(Debug, Clone, Deserialize, Serialize)]
pub struct ChannelDeviationMetric {
    pub name: String,
    #[serde(default)]
    pub shape: TraceDeviationShape,
    pub samples: usize,
    pub integral_duration: f64,
    pub integral_abs_error: f64,
    pub mean_abs_error: f64,
    pub normalization_scale: f64,
    /// Robust (p95 - p05) spread of the reference channel before flooring.
    #[serde(default)]
    pub reference_range: f64,
    /// Robust `max(|p05|, |p95|)` magnitude of the reference channel.
    #[serde(default)]
    pub reference_magnitude: f64,
    /// Sibling-derived scale of the array this channel belongs to, recorded
    /// whenever one was available so triage can see why an information-free
    /// channel was normalized the way it was.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub reference_array_group_floor: Option<f64>,
    pub normalized_l1_error: f64,
    pub bounded_normalized_l1_error: f64,
    pub normalized_max_abs_error: f64,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub initial_abs_error: Option<f64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub initial_bounded_normalized_error: Option<f64>,
    /// One tool computed this channel as exactly zero and the other holds
    /// only roundoff, so it has no error (see the `exact_zero` module).
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub exact_zero: bool,
    /// How this channel was compared as a function of a phasor, when the
    /// Rumoca trace records one for it (see the `phasor` module).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub phasor: Option<PhasorChannelEvidence>,
    /// The supported excursion an information-free reference has outside its
    /// robust band, with its class, when it has one (see the `excursion`
    /// module).
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub reference_excursion: Option<ExcursionEvidence>,
    /// The local scores of resolved two-sided pulses. The full integral
    /// and the unmodified reference percentiles remain on the channel.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub event_pulses: Vec<EventPulseEvidence>,
    /// The times of the reference's isolated spikes on this channel, which
    /// were not scored (see the `reference_spikes` module).
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub reference_spike_times: Vec<f64>,
}

#[derive(Debug, Clone, Default, Deserialize, Serialize)]
pub struct InitialConditionStats {
    pub channels_compared: usize,
    pub high_count: usize,
    pub minor_count: usize,
    pub deviation_count: usize,
    pub severe_count: usize,
    pub high_percent: f64,
    pub minor_percent: f64,
    pub deviation_percent: f64,
    pub severe_percent: f64,
    pub violation_mass_total: f64,
    pub violation_mass_mean_per_channel: f64,
    pub mean_channel_bounded_normalized_error: f64,
    pub max_channel_bounded_normalized_error: f64,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum TraceDeviationShape {
    #[default]
    Unknown,
    WithinTolerance,
    ConstantOffset,
    WrongInitialValueOnly,
    SignInversion,
    ScaleError,
    PhaseTimeShift,
    EventTimeMismatch,
    DiscreteLevelDisagreement,
    MonotonicDrift,
    StepSizeIntegrationError,
    MissingOrWrongChannelMapping,
}

impl TraceDeviationShape {
    pub fn as_str(self) -> &'static str {
        match self {
            Self::Unknown => "unknown",
            Self::WithinTolerance => "within_tolerance",
            Self::ConstantOffset => "constant_offset",
            Self::WrongInitialValueOnly => "wrong_initial_value_only",
            Self::SignInversion => "sign_inversion",
            Self::ScaleError => "scale_error",
            Self::PhaseTimeShift => "phase_time_shift",
            Self::EventTimeMismatch => "event_time_mismatch",
            Self::DiscreteLevelDisagreement => "discrete_level_disagreement",
            Self::MonotonicDrift => "monotonic_drift",
            Self::StepSizeIntegrationError => "step_size_integration_error",
            Self::MissingOrWrongChannelMapping => "missing_or_wrong_channel_mapping",
        }
    }
}

#[derive(Debug, Clone, Default, Deserialize, Serialize)]
pub struct ModelDeviationMetric {
    pub model_name: String,
    pub compared_variables: usize,
    pub samples_compared: usize,
    pub bounded_normalized_l1_score: f64,
    pub mean_channel_bounded_normalized_l1: f64,
    pub max_channel_bounded_normalized_l1: f64,
    #[serde(default)]
    pub channel_high_count: usize,
    #[serde(default)]
    pub channel_minor_count: usize,
    #[serde(default)]
    pub channel_deviation_count: usize,
    #[serde(default)]
    pub channel_severe_count: usize,
    #[serde(default)]
    pub channel_high_percent: f64,
    #[serde(default)]
    pub channel_minor_percent: f64,
    #[serde(default)]
    pub channel_deviation_percent: f64,
    #[serde(default)]
    pub channel_severe_percent: f64,
    #[serde(default)]
    pub channel_violation_mass: f64,
    #[serde(default)]
    pub initial_condition: InitialConditionStats,
    pub worst_variables: Vec<ChannelDeviationMetric>,
    /// Common phasor channels left without a comparable sample pair once the
    /// samples where the phasor is zero at the comparator's resolution in both
    /// traces are dropped; their agreeing component channels carry the
    /// verdict (see the `phasor` module).
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub undefined_phasor_channels: Vec<String>,
    /// Common channels whose every sample is at or above
    /// [`UNBOUNDED_MAGNITUDE`] in both traces: each tool's `inf` constant
    /// (MSL's ModelicaServices 1.8e308, OpenModelica's 1e60), which is
    /// unbounded on both sides and has no finite error to score. They
    /// are recorded here and kept out of the channel bands.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub unbounded_channels: Vec<String>,
    /// Every channel whose information-free reference has a supported
    /// excursion, with its class (see the `excursion` module). An
    /// `Unclassified` channel is scored exactly as before; a runner that wants
    /// it classified simulates the reference again at a tighter tolerance and
    /// compares with it.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub excursion_channels: Vec<ExcursionChannel>,
    /// Keep the full channel, including its original integral and reference
    /// scale, even when the localized error puts it outside the worst ten.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub event_pulse_channels: Vec<ChannelDeviationMetric>,
    /// Defects found in the reference itself, each named: they are not
    /// scored as Rumoca error (see the `reference_spikes` module).
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub reference_defects: Vec<ReferenceDefect>,
    /// Coverage gaps on Rumoca's side: a failure that fails the model, never
    /// excused (see the `trace_coverage` module).
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub candidate_coverage_gaps: Vec<CoverageGap>,
}

/// The magnitude at and above which a sample stands for an unbounded value:
/// OpenModelica's ModelicaServices `Machine.inf` (1e60), the smaller of the
/// two `inf` constants the comparator meets.
pub const UNBOUNDED_MAGNITUDE: f64 = 1e60;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Deserialize, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum AgreementBand {
    HighAgreement,
    MinorAgreement,
    Deviation,
}

#[derive(Debug, Clone, Copy, Default, Deserialize, Serialize)]
pub struct AgreementCounts {
    pub high_agreement: usize,
    pub minor_agreement: usize,
    pub deviation: usize,
}

#[derive(Debug, thiserror::Error)]
pub enum TraceCompareError {
    #[error("failed to read trace JSON '{path}': {source}")]
    Read {
        path: String,
        #[source]
        source: std::io::Error,
    },
    #[error("failed to parse trace JSON '{path}': {source}")]
    Parse {
        path: String,
        #[source]
        source: serde_json::Error,
    },
    #[error("trace has no valid time samples")]
    MissingTimes,
    #[error("{trace} trace is malformed: {reason}")]
    MalformedTrace { trace: &'static str, reason: String },
    #[error("trace has no common variables")]
    NoCommonVariables,
    #[error("trace has no comparable variable samples")]
    NoComparableSamples,
}

pub fn load_trace_json(path: &Path) -> Result<SimTrace, TraceCompareError> {
    let file = std::fs::File::open(path).map_err(|source| TraceCompareError::Read {
        path: path.display().to_string(),
        source,
    })?;
    // Large traces already need their decoded channel storage. Do not retain
    // another complete copy of the JSON while constructing those arrays.
    serde_json::from_reader(std::io::BufReader::new(file)).map_err(|source| {
        if source.is_io() {
            TraceCompareError::Read {
                path: path.display().to_string(),
                source: source.into(),
            }
        } else {
            TraceCompareError::Parse {
                path: path.display().to_string(),
                source,
            }
        }
    })
}

/// Compare a Rumoca trace with its OMC reference.
///
/// `omc_tight` is the same OMC reference simulated at a tighter tolerance,
/// used to classify the excursions of information-free channels as events or
/// noise (see the `excursion` module). Without it, such channels are scored exactly as before and listed in
/// [`ModelDeviationMetric::excursion_channels`] as `Unclassified`.
pub fn compare_model_traces(
    model_name: &str,
    rumoca: &SimTrace,
    omc: &SimTrace,
    omc_tight: Option<&SimTrace>,
) -> Result<ModelDeviationMetric, TraceCompareError> {
    let metric = compare_trace_batch(rumoca, omc, omc_tight, None)
        .and_then(|whole| finish_model_comparison(model_name, vec![whole]));
    #[cfg(test)]
    batched::assert_every_batching_agrees(model_name, rumoca, omc, omc_tight, &metric);
    metric
}

/// Per-channel metrics for every variable the two traces have in common, and
/// the common phasor channels left without a comparable sample pair.
///
/// Every channel is compared pointwise first. A channel the Rumoca trace
/// records as a function of a phasor is then compared again under the
/// `phasor` rule, which reads the pointwise verdicts of the phasor's own
/// component channels.
fn compare_common_channels(
    rumoca: &SimTrace,
    omc: &SimTrace,
    omc_tight: Option<&SimTrace>,
    floors: Option<&ArrayGroupFloors>,
) -> Result<CommonChannels, TraceCompareError> {
    let pair = TracePair::new(rumoca, omc, omc_tight, floors)?;
    let (unbounded_channels, bounded): (Vec<&String>, Vec<&String>) = pair
        .common
        .iter()
        .partition(|name| pair.is_unbounded_in_both(name));
    let mut channels = bounded
        .into_iter()
        .filter_map(|name| Some((name.clone(), pair.compare(name, None)?)))
        .collect::<BTreeMap<_, _>>();
    let mut undefined_phasor_channels = Vec::new();
    let mut contradicted_reference_angles = Vec::new();
    for (name, recorded) in phasor::recorded_phasors(rumoca) {
        if !channels.contains_key(name) {
            continue;
        }
        let rule = phasor::PhasorRule::new(recorded, &pair, &channels);
        if rule.reference_contradicts_components(&pair, name) {
            channels.remove(name);
            contradicted_reference_angles.push(name.clone());
            continue;
        }
        match pair.compare(name, Some(&rule)) {
            Some(metric) => {
                channels.insert(name.clone(), metric);
            }
            None => {
                channels.remove(name);
                undefined_phasor_channels.push(name.clone());
            }
        }
    }
    undefined_phasor_channels.sort();
    contradicted_reference_angles.sort();
    Ok(CommonChannels {
        channels: channels.into_values().collect(),
        undefined_phasor_channels,
        contradicted_reference_angles,
        unbounded_channels: unbounded_channels.into_iter().cloned().collect(),
    })
}

/// What comparing the common channels of two traces gives: the scored
/// channels, and the common channels left out of the bands with the reason.
/// Each array's normalization floor, by the array's base name: the smallest
/// usable reference range among its compared elements.
pub type ArrayGroupFloors = HashMap<String, f64>;

#[derive(Debug)]
struct CommonChannels {
    channels: Vec<ChannelDeviationMetric>,
    undefined_phasor_channels: Vec<String>,
    /// Angle channels whose reference contradicts its own components (see
    /// the `phasor` module).
    contradicted_reference_angles: Vec<String>,
    unbounded_channels: Vec<String>,
}

/// Each channel's samples in one trace, by name.
type SeriesMap<'a> = HashMap<String, &'a [Option<f64>]>;

/// The two traces' channels, keyed by name, with what comparing one of their
/// common channels needs.
struct TracePair<'a> {
    rumoca: &'a SimTrace,
    omc: &'a SimTrace,
    /// The OMC reference simulated at a tighter tolerance, with its series.
    omc_tight: Option<(&'a SimTrace, SeriesMap<'a>)>,
    rumoca_series: SeriesMap<'a>,
    omc_series: SeriesMap<'a>,
    rumoca_discrete_channels: HashSet<String>,
    omc_discrete_channels: HashSet<String>,
    common: BTreeSet<String>,
    array_group_floors: ArrayGroupFloors,
    /// The comparison grid every channel of the pair is read on.
    grid: GridCell<'a>,
    /// The window the grid scores, kept for the reference's self-check.
    window: Option<(f64, f64)>,
}

impl<'a> TracePair<'a> {
    fn new(
        rumoca: &'a SimTrace,
        omc: &'a SimTrace,
        omc_tight: Option<&'a SimTrace>,
        floors: Option<&ArrayGroupFloors>,
    ) -> Result<Self, TraceCompareError> {
        let rumoca_series = series_map(rumoca);
        let omc_series = series_map(omc);
        let common = rumoca_series
            .keys()
            .filter(|name| omc_series.contains_key(*name))
            .cloned()
            .collect::<BTreeSet<_>>();
        if common.is_empty() {
            return Err(TraceCompareError::NoCommonVariables);
        }
        let rumoca_discrete_channels = discrete_channel_names(rumoca.variable_meta.as_deref());
        let omc_discrete_channels = discrete_channel_names(omc.variable_meta.as_deref());
        let window = trace_coverage::scoring_window_of(rumoca, omc);
        let array_group_floors = match floors {
            Some(floors) => floors.clone(),
            None => reference_array_group_floors(
                &common,
                &rumoca_discrete_channels,
                &omc_discrete_channels,
                window,
                |name| {
                    omc_series
                        .get(name)
                        .map(|values| (omc.times.as_slice(), *values))
                },
            ),
        };
        Ok(Self {
            rumoca,
            omc,
            omc_tight: omc_tight.map(|tight| (tight, series_map(tight))),
            rumoca_series,
            omc_series,
            rumoca_discrete_channels,
            omc_discrete_channels,
            common,
            array_group_floors,
            grid: GridCell::new(&rumoca.times, &omc.times, window),
            window,
        })
    }

    /// The reference's own angle channel `name` scored against `expected`,
    /// an angle on the reference's samples, by the angle rule of the channel
    /// metric: how far the reference's recorded angle is from `expected`.
    fn reference_angle_against(
        &self,
        name: &str,
        expected: &[Option<f64>],
    ) -> Option<ChannelDeviationMetric> {
        let recorded = *self.omc_series.get(name)?;
        let angle = phasor::PhasorRule::angle_only();
        compare_channel(
            name,
            (recorded, expected),
            ChannelRule {
                use_step_hold: false,
                array_group_floor: None,
                phasor: Some(&angle),
                omc_tight: None,
            },
            &GridCell::new(&self.omc.times, &self.omc.times, self.window),
        )
    }

    /// Both traces' samples of one channel.
    fn series(&self, name: &str) -> Option<(ChannelSeries<'_>, ChannelSeries<'_>)> {
        Some((
            ChannelSeries::new(&self.rumoca.times, self.rumoca_series.get(name)?),
            ChannelSeries::new(&self.omc.times, self.omc_series.get(name)?),
        ))
    }

    /// Whether every sample of the channel, in both traces, is at or above
    /// [`UNBOUNDED_MAGNITUDE`]: each tool's `inf` constant, with no finite
    /// difference to score. A channel with no sample on either side is not,
    /// and neither is one unbounded in opposite directions (`+inf` against
    /// `-inf`), which is a disagreement and is scored.
    fn is_unbounded_in_both(&self, name: &str) -> bool {
        // The direction of a channel all of whose samples are unbounded the
        // same way.
        let unbounded_sign = |values: Option<&&[Option<f64>]>| -> Option<bool> {
            let mut present = values?.iter().flatten().peekable();
            let positive = **present.peek()? > 0.0;
            present
                .all(|value| value.abs() >= UNBOUNDED_MAGNITUDE && (*value > 0.0) == positive)
                .then_some(positive)
        };
        match (
            unbounded_sign(self.rumoca_series.get(name)),
            unbounded_sign(self.omc_series.get(name)),
        ) {
            (Some(rumoca), Some(omc)) => rumoca == omc,
            _ => false,
        }
    }

    fn is_discrete(&self, name: &str) -> bool {
        self.rumoca_discrete_channels.contains(name) || self.omc_discrete_channels.contains(name)
    }

    fn compare(
        &self,
        name: &str,
        phasor: Option<&phasor::PhasorRule<'_>>,
    ) -> Option<ChannelDeviationMetric> {
        let is_discrete_channel = self.is_discrete(name);
        let array_group_floor = if is_discrete_channel {
            None
        } else {
            array_element_base(name)
                .and_then(|base| self.array_group_floors.get(base))
                .copied()
        };
        let values = (*self.rumoca_series.get(name)?, *self.omc_series.get(name)?);
        let omc_tight = self
            .omc_tight
            .as_ref()
            .and_then(|(trace, series)| Some(ChannelSeries::new(&trace.times, series.get(name)?)));
        compare_channel(
            name,
            values,
            ChannelRule {
                use_step_hold: is_discrete_channel,
                array_group_floor,
                phasor,
                omc_tight,
            },
            &self.grid,
        )
    }
}

/// How one channel's samples are compared.
#[derive(Clone, Copy)]
struct ChannelRule<'a> {
    use_step_hold: bool,
    array_group_floor: Option<f64>,
    phasor: Option<&'a phasor::PhasorRule<'a>>,
    /// This channel in the OMC reference simulated at a tighter tolerance,
    /// used only to classify an excursion (see the `excursion` module).
    omc_tight: Option<ChannelSeries<'a>>,
}

fn validate_trace(trace_label: &'static str, trace: &SimTrace) -> Result<(), TraceCompareError> {
    let column_lens = trace.data.iter().map(Vec::len).collect::<Vec<_>>();
    validate_trace_shape(trace_label, &trace.times, &trace.names, &column_lens)
}

/// The comparator's trace validation for a trace known by its time grid, its channel names
/// and the length of each data column, for a store that keeps the samples
/// themselves elsewhere: the same checks, in the same order, with the same
/// errors.
pub fn validate_trace_shape(
    trace_label: &'static str,
    times: &[f64],
    names: &[String],
    column_lens: &[usize],
) -> Result<(), TraceCompareError> {
    for (index, time) in times.iter().copied().enumerate() {
        if !time.is_finite() {
            return Err(TraceCompareError::MalformedTrace {
                trace: trace_label,
                reason: format!("time at row {index} is not finite"),
            });
        }
        if index > 0 && time < times[index - 1] {
            return Err(TraceCompareError::MalformedTrace {
                trace: trace_label,
                reason: format!(
                    "time regressed at row {index} from {} to {time}",
                    times[index - 1]
                ),
            });
        }
    }
    if names.len() != column_lens.len() {
        return Err(TraceCompareError::MalformedTrace {
            trace: trace_label,
            reason: format!(
                "{} channel names do not match {} data columns",
                names.len(),
                column_lens.len()
            ),
        });
    }
    let mut unique_names = HashSet::with_capacity(names.len());
    for name in names {
        if !unique_names.insert(name) {
            return Err(TraceCompareError::MalformedTrace {
                trace: trace_label,
                reason: format!("duplicate channel name `{name}`"),
            });
        }
    }
    for (index, (name, len)) in names.iter().zip(column_lens).enumerate() {
        if *len != times.len() {
            return Err(TraceCompareError::MalformedTrace {
                trace: trace_label,
                reason: format!(
                    "channel {index} `{name}` has {len} values for {} time rows",
                    times.len()
                ),
            });
        }
    }
    Ok(())
}

/// Smallest usable robust reference range among the elements of each
/// array-valued reference quantity.
///
/// This is measured on the *reference* trace alone — never on our own output —
/// so the normalization of an information-free channel stays a property of what
/// we are being compared against. See the `normalization` module docs for why
/// the sibling elements of an array are the right estimate and why the smallest
/// of them is the conservative choice.
///
/// Only elements that are themselves compared contribute, and only when their
/// range is non-degenerate — which is exactly what an information-free channel's
/// own range is not, so a channel cannot set its own floor. The floor is
/// therefore always at least `CONTINUOUS_ABSOLUTE_SCALE_FLOOR`, the value it
/// replaces.
fn reference_array_group_floors<'v>(
    names: &BTreeSet<String>,
    rumoca_discrete_channels: &HashSet<String>,
    omc_discrete_channels: &HashSet<String>,
    window: Option<(f64, f64)>,
    mut omc_channel: impl FnMut(&str) -> Option<(&'v [f64], &'v [Option<f64>])>,
) -> ArrayGroupFloors {
    let mut floors = ArrayGroupFloors::new();
    for name in reference_floor_channels(
        names,
        rumoca_discrete_channels,
        omc_discrete_channels,
        window,
    ) {
        if let Some((times, values)) = omc_channel(name) {
            add_reference_floor(&mut floors, name, times, values, window);
        }
    }
    floors
}

/// The channels whose reference range sets an array-group floor: the common,
/// non-discrete array elements, when the traces overlap at all.
fn reference_floor_channels<'n>(
    names: &'n BTreeSet<String>,
    rumoca_discrete_channels: &'n HashSet<String>,
    omc_discrete_channels: &'n HashSet<String>,
    window: Option<(f64, f64)>,
) -> impl Iterator<Item = &'n String> {
    names.iter().filter(move |name| {
        window.is_some()
            && !rumoca_discrete_channels.contains(*name)
            && !omc_discrete_channels.contains(*name)
            && array_element_base(name).is_some()
    })
}

/// Lower `floors` to the reference range of array element `name` (its OMC
/// samples `values` on `times`) when that range is usable.
fn add_reference_floor(
    floors: &mut ArrayGroupFloors,
    name: &str,
    times: &[f64],
    values: &[Option<f64>],
    window: Option<(f64, f64)>,
) {
    let (Some((start, end)), Some(base)) = (window, array_element_base(name)) else {
        return;
    };
    let samples = times
        .iter()
        .zip(values.iter())
        .filter(|(time, _)| **time >= start && **time <= end)
        .filter_map(|(_, value)| value.filter(|value| value.is_finite()))
        .collect::<Vec<_>>();
    if samples.len() < 2 {
        return;
    }
    let Some((p05, p95)) = robust_reference_percentiles(&samples) else {
        return;
    };
    let range = (p95 - p05).abs();
    if range_is_degenerate(range) {
        return;
    }
    floors
        .entry(base.to_string())
        .and_modify(|floor| *floor = floor.min(range))
        .or_insert(range);
}

fn initial_condition_stats(channels: &[ChannelDeviationMetric]) -> InitialConditionStats {
    let errors = channels
        .iter()
        .filter_map(|channel| channel.initial_bounded_normalized_error)
        .filter(|value| value.is_finite())
        .collect::<Vec<_>>();
    let channels_compared = errors.len();
    if channels_compared == 0 {
        return InitialConditionStats::default();
    }

    let counts = count_channel_agreement_bands_default(errors.iter().copied());
    let severe_count = errors
        .iter()
        .filter(|error| **error >= SEVERE_CHANNEL_MAX_THRESHOLD)
        .count();
    let violation_mass_total = errors
        .iter()
        .map(|error| (*error - BAD_CHANNEL_MAX_THRESHOLD).max(0.0))
        .sum::<f64>();
    let total = channels_compared as f64;
    InitialConditionStats {
        channels_compared,
        high_count: counts.high_agreement,
        minor_count: counts.minor_agreement,
        deviation_count: counts.deviation,
        severe_count,
        high_percent: counts.high_agreement as f64 / total,
        minor_percent: counts.minor_agreement as f64 / total,
        deviation_percent: counts.deviation as f64 / total,
        severe_percent: severe_count as f64 / total,
        violation_mass_total,
        violation_mass_mean_per_channel: violation_mass_total / total,
        mean_channel_bounded_normalized_error: errors.iter().sum::<f64>() / total,
        max_channel_bounded_normalized_error: errors.into_iter().fold(0.0_f64, f64::max),
    }
}

pub fn classify_trace_score(
    score: f64,
    high_agreement_threshold: f64,
    minor_agreement_threshold: f64,
) -> AgreementBand {
    if score < high_agreement_threshold {
        return AgreementBand::HighAgreement;
    }
    if score < minor_agreement_threshold {
        return AgreementBand::MinorAgreement;
    }
    AgreementBand::Deviation
}

pub fn classify_trace_metric(
    metric: &ModelDeviationMetric,
    high_max_channel_threshold: f64,
    high_mean_channel_threshold: f64,
    minor_max_channel_threshold: f64,
    minor_mean_channel_threshold: f64,
) -> AgreementBand {
    if metric.max_channel_bounded_normalized_l1 <= high_max_channel_threshold
        && metric.mean_channel_bounded_normalized_l1 <= high_mean_channel_threshold
    {
        return AgreementBand::HighAgreement;
    }
    if metric.max_channel_bounded_normalized_l1 <= minor_max_channel_threshold
        && metric.mean_channel_bounded_normalized_l1 <= minor_mean_channel_threshold
    {
        return AgreementBand::MinorAgreement;
    }
    AgreementBand::Deviation
}

pub fn classify_channel_error(
    bounded_normalized_l1_error: f64,
    high_agreement_threshold: f64,
    minor_agreement_threshold: f64,
) -> AgreementBand {
    classify_trace_score(
        bounded_normalized_l1_error,
        high_agreement_threshold,
        minor_agreement_threshold,
    )
}

fn channel_share_triplet(metric: &ModelDeviationMetric) -> Option<(f64, f64, f64)> {
    let counted_total =
        metric.channel_high_count + metric.channel_minor_count + metric.channel_deviation_count;
    if counted_total > 0 {
        let total = counted_total as f64;
        return Some((
            metric.channel_high_count as f64 / total,
            metric.channel_minor_count as f64 / total,
            metric.channel_deviation_count as f64 / total,
        ));
    }
    let sum = metric.channel_high_percent
        + metric.channel_minor_percent
        + metric.channel_deviation_percent;
    if sum > 0.0 {
        return Some((
            metric.channel_high_percent / sum,
            metric.channel_minor_percent / sum,
            metric.channel_deviation_percent / sum,
        ));
    }
    None
}

fn channel_count_share_at_least(count: usize, total: usize, threshold: f64) -> bool {
    (count as f64) + THRESHOLD_COMPARE_EPS >= threshold * total as f64
}

fn channel_count_share_at_most(count: usize, total: usize, threshold: f64) -> bool {
    count as f64 <= threshold * total as f64 + THRESHOLD_COMPARE_EPS
}

pub fn classify_trace_metric_channel_distribution(
    metric: &ModelDeviationMetric,
    high_min_high_channel_share: f64,
    high_max_deviation_channel_share: f64,
    minor_min_high_plus_minor_channel_share: f64,
    minor_max_deviation_channel_share: f64,
) -> AgreementBand {
    if !metric.candidate_coverage_gaps.is_empty() {
        return AgreementBand::Deviation;
    }
    let counted_total =
        metric.channel_high_count + metric.channel_minor_count + metric.channel_deviation_count;
    if counted_total > 0 {
        if channel_count_share_at_least(
            metric.channel_high_count,
            counted_total,
            high_min_high_channel_share,
        ) && channel_count_share_at_most(
            metric.channel_deviation_count,
            counted_total,
            high_max_deviation_channel_share,
        ) {
            return AgreementBand::HighAgreement;
        }
        if channel_count_share_at_least(
            metric.channel_high_count + metric.channel_minor_count,
            counted_total,
            minor_min_high_plus_minor_channel_share,
        ) && channel_count_share_at_most(
            metric.channel_deviation_count,
            counted_total,
            minor_max_deviation_channel_share,
        ) {
            return AgreementBand::MinorAgreement;
        }
        return AgreementBand::Deviation;
    }

    let Some((high_share, minor_share, deviation_share)) = channel_share_triplet(metric) else {
        return classify_trace_metric(
            metric,
            HIGH_AGREEMENT_MAX_CHANNEL_THRESHOLD,
            HIGH_AGREEMENT_MEAN_CHANNEL_THRESHOLD,
            MINOR_AGREEMENT_MAX_CHANNEL_THRESHOLD,
            MINOR_AGREEMENT_MEAN_CHANNEL_THRESHOLD,
        );
    };
    if high_share >= high_min_high_channel_share
        && deviation_share <= high_max_deviation_channel_share
    {
        return AgreementBand::HighAgreement;
    }
    if high_share + minor_share >= minor_min_high_plus_minor_channel_share
        && deviation_share <= minor_max_deviation_channel_share
    {
        return AgreementBand::MinorAgreement;
    }
    AgreementBand::Deviation
}

pub fn count_agreement_bands_default<'a>(
    metrics: impl IntoIterator<Item = &'a ModelDeviationMetric>,
) -> AgreementCounts {
    let mut counts = AgreementCounts::default();
    for metric in metrics {
        match classify_trace_metric_channel_distribution(
            metric,
            MODEL_HIGH_MIN_HIGH_CHANNEL_SHARE,
            MODEL_HIGH_MAX_DEVIATION_CHANNEL_SHARE,
            MODEL_MINOR_MIN_HIGH_PLUS_MINOR_CHANNEL_SHARE,
            MODEL_MINOR_MAX_DEVIATION_CHANNEL_SHARE,
        ) {
            AgreementBand::HighAgreement => counts.high_agreement += 1,
            AgreementBand::MinorAgreement => counts.minor_agreement += 1,
            AgreementBand::Deviation => counts.deviation += 1,
        }
    }
    counts
}

pub fn count_channel_agreement_bands(
    channel_errors: impl IntoIterator<Item = f64>,
    high_agreement_threshold: f64,
    minor_agreement_threshold: f64,
) -> AgreementCounts {
    let mut counts = AgreementCounts::default();
    for channel_error in channel_errors {
        match classify_channel_error(
            channel_error,
            high_agreement_threshold,
            minor_agreement_threshold,
        ) {
            AgreementBand::HighAgreement => counts.high_agreement += 1,
            AgreementBand::MinorAgreement => counts.minor_agreement += 1,
            AgreementBand::Deviation => counts.deviation += 1,
        }
    }
    counts
}

pub fn count_channel_agreement_bands_default(
    channel_errors: impl IntoIterator<Item = f64>,
) -> AgreementCounts {
    count_channel_agreement_bands(
        channel_errors,
        HIGH_AGREEMENT_CHANNEL_THRESHOLD,
        MINOR_AGREEMENT_CHANNEL_THRESHOLD,
    )
}

fn series_map(trace: &SimTrace) -> SeriesMap<'_> {
    trace
        .names
        .iter()
        .cloned()
        .zip(trace.data.iter().map(Vec::as_slice))
        .collect()
}

/// One tool's samples for a single channel: a time grid and the aligned values.
#[derive(Debug, Clone, Copy)]
pub(crate) struct ChannelSeries<'a> {
    pub times: &'a [f64],
    pub values: &'a [Option<f64>],
}

impl<'a> ChannelSeries<'a> {
    pub(crate) fn new(times: &'a [f64], values: &'a [Option<f64>]) -> Self {
        Self { times, values }
    }

    fn is_comparable(&self) -> bool {
        self.times.len() >= 2 && self.times.len() == self.values.len()
    }
}

#[derive(Clone, Copy)]
struct ChannelSample {
    t: f64,
    rumoca: f64,
    omc: f64,
    observes_reference: bool,
}

impl ChannelSample {
    fn interval(pair: &[Option<Self>; 2]) -> Option<(Self, Self)> {
        let (start, end) = (pair[0]?, pair[1]?);
        (start.t < end.t).then_some((start, end))
    }
}

/// Accumulated per-window error statistics for a single channel.
struct ChannelErrorAccumulator {
    /// Settled values at the ends of scored reference intervals.
    ref_samples: Vec<f64>,
    paired_samples: Vec<(f64, f64, f64)>,
    integral_abs_error: f64,
    integral_duration: f64,
    max_abs_error: f64,
}

fn continuous_interval_error(e0: f64, e1: f64, dt: f64) -> f64 {
    0.5 * (e0 + e1) * dt
}

fn accumulate_channel_error(
    samples: &[Option<ChannelSample>],
    use_step_hold: bool,
) -> ChannelErrorAccumulator {
    let mut acc = ChannelErrorAccumulator {
        ref_samples: Vec::with_capacity(samples.len() * 2),
        paired_samples: Vec::with_capacity(samples.len() * 2),
        integral_abs_error: 0.0,
        integral_duration: 0.0,
        max_abs_error: 0.0,
    };
    let mut intervals = samples
        .array_windows()
        .enumerate()
        .filter_map(|(index, pair)| Some((index, ChannelSample::interval(pair)?)))
        .peekable();
    let mut previous_end = None;
    while let Some((index, (start, end))) = intervals.next() {
        let (t0, r0, o0) = (start.t, start.rumoca, start.omc);
        let (t1, r1, o1) = (end.t, end.rumoca, end.omc);
        let dt = t1 - t0;
        let e0 = (r0 - o0).abs();
        let e1 = (r1 - o1).abs();

        acc.integral_abs_error += if use_step_hold {
            // Discrete traces are right-continuous and constant on [t0, t1),
            // so their exact L1 contribution is the left-endpoint rectangle.
            // A trapezoid would smear an event-instant mismatch backward over
            // the preceding hold and manufacture output-grid-sized error.
            e0 * dt
        } else {
            continuous_interval_error(e0, e1, dt)
        };
        acc.integral_duration += dt;
        acc.max_abs_error = acc.max_abs_error.max(e0).max(e1);
        // Candidate subdivisions refine the error integral. Only the reference
        // intervals and clipped boundaries contribute to the scale.
        if start.observes_reference || previous_end != Some(t0) {
            acc.ref_samples.push(o0);
        }
        if end.observes_reference || intervals.peek().is_none_or(|(_, (next, _))| next.t != t1) {
            // The integral used the incoming limit. The percentile sample at
            // this coordinate belongs to the settled side of a jump.
            let settled = samples
                .get(index + 2)
                .copied()
                .flatten()
                .filter(|next| next.t == t1);
            acc.ref_samples.push(settled.map_or(o1, |next| next.omc));
        }
        previous_end = Some(t1);
        acc.paired_samples.push((t0, r0, o0));
        acc.paired_samples.push((t1, r1, o1));
    }
    acc
}

fn sample_channel(
    probes: &[Probe],
    rumoca: ChannelSeries<'_>,
    omc: ChannelSeries<'_>,
    rule: ChannelRule<'_>,
    spikes: &[usize],
) -> (Vec<Option<ChannelSample>>, usize) {
    let use_step_hold = rule.use_step_hold;
    let interp = rule.phasor.map_or(Interp::of(use_step_hold), |phasor| {
        phasor.interp(use_step_hold)
    });
    let mut undefined_samples = 0;
    let samples = probes
        .iter()
        .map(|&probe| {
            let t = probe.t;
            let r = eval(rumoca.times, rumoca.values, t, probe.rumoca, interp);
            let o = eval(omc.times, omc.values, t, probe.omc, interp)
                .filter(|_| !reference_spikes::near_spike(omc.times, spikes, t));
            let values = match rule.phasor {
                None => r.zip(o),
                Some(phasor) if phasor.undefined_at(probe) => {
                    undefined_samples += 1;
                    None
                }
                Some(phasor) => r.zip(o).map(|(r, o)| (phasor.align(r, o), o)),
            };
            let (rumoca, reference) = values?;
            Some(ChannelSample {
                t,
                rumoca,
                omc: reference,
                observes_reference: probe.observes_reference(omc.times, rule.use_step_hold),
            })
        })
        .collect::<Vec<_>>();

    (samples, undefined_samples)
}

/// One channel's metric from its `(rumoca, omc)` sample values, which are
/// sampled at the times of `grid`, the pair's shared comparison grid.
fn compare_channel(
    name: &str,
    (rumoca_values, omc_values): (&[Option<f64>], &[Option<f64>]),
    rule: ChannelRule<'_>,
    grid: &GridCell<'_>,
) -> Option<ChannelDeviationMetric> {
    let rumoca = ChannelSeries::new(grid.rumoca_times, rumoca_values);
    let omc = ChannelSeries::new(grid.omc_times, omc_values);
    if let Some(instant) = single_instant(rumoca, omc) {
        return compare_single_instant(name, rumoca, omc, rule, instant);
    }
    if !rumoca.is_comparable() || !omc.is_comparable() {
        return None;
    }
    let use_step_hold = rule.use_step_hold;
    let probes = grid.grid(use_step_hold)?.probes();
    if probes.len() < 2 {
        return None;
    }

    // A reference value that reads an isolated spike is a reference defect,
    // not Rumoca error (see the `reference_spikes` module). A discrete
    // channel can genuinely hold a level for one sample, so it is exempt.
    let spikes = if use_step_hold {
        Vec::new()
    } else {
        reference_spikes::isolated_spikes(omc.times, omc.values)
    };
    let (samples, undefined_samples) = sample_channel(probes, rumoca, omc, rule, &spikes);
    let acc = accumulate_channel_error(&samples, use_step_hold);
    if acc.ref_samples.len() < 2 || acc.integral_duration <= 0.0 {
        return None;
    }

    // Finite samples can still overflow here: two libraries' `inf` constants
    // (MSL's ModelicaServices 1.8e308 against OpenModelica's 1e60) differ by
    // about f64::MAX, and integrating that over the run is infinite. Each
    // derived error saturates at f64::MAX, so the channel scores a full
    // deviation (bounded 1.0) and the metric stays finite.
    let ordered = collapse_repeated_sample_times(&acc.paired_samples);
    let (scale, events) = channel_reference_scale(&acc.ref_samples, &ordered, rule);
    let normalization_scale = scale.normalization_scale;
    // Roundoff against the other tool's exact zero is no error.
    let exact_zero = exact_zero::holds(&acc.paired_samples, rule, normalization_scale);
    let measured = |error: f64| if exact_zero { 0.0 } else { saturate(error) };
    let (integral_abs_error, max_abs_error) = (
        measured(acc.integral_abs_error),
        measured(acc.max_abs_error),
    );
    let mean_abs_error = saturate(integral_abs_error / acc.integral_duration);
    // A channel scaled by events is also scored over every event window, either
    // trace's: its information is the events, and a whole-run mean would dilute
    // a missed or spurious event to nothing (see the `excursion` module).
    let whole_run = saturate(mean_abs_error / normalization_scale);
    let normalized_l1_error = excursion_normalized_error(&ordered, &events, &scale)
        .map_or(whole_run, |windowed| measured(windowed).max(whole_run));
    let (normalized_l1_error, event_pulses) = if exact_zero || !spikes.is_empty() {
        (normalized_l1_error, Vec::new())
    } else {
        event_pulses::compare(rumoca, omc, &acc, scale, rule)
            .unwrap_or_else(|| (normalized_l1_error, Vec::new()))
    };
    let bounded_normalized_l1_error = bounded_error(normalized_l1_error);
    let initial_abs_error = initial_abs_error(rumoca, omc, rule.phasor).map(measured);
    let initial_bounded_normalized_error =
        initial_abs_error.map(|error| bounded_error(saturate(error / normalization_scale)));
    let shape = classify_channel_deviation_shape(
        &acc.paired_samples,
        ChannelErrorSummary {
            mean_abs_error,
            max_abs_error,
            bounded_normalized_l1_error,
        },
        scale,
    );

    Some(ChannelDeviationMetric {
        name: name.to_string(),
        shape,
        samples: acc.paired_samples.len(),
        integral_duration: acc.integral_duration,
        integral_abs_error,
        mean_abs_error,
        normalization_scale,
        reference_range: scale.range,
        reference_magnitude: scale.magnitude,
        reference_array_group_floor: scale.array_group_floor,
        normalized_l1_error,
        bounded_normalized_l1_error,
        normalized_max_abs_error: saturate(max_abs_error / normalization_scale),
        initial_abs_error,
        initial_bounded_normalized_error,
        exact_zero,
        phasor: rule.phasor.map(|phasor| phasor.evidence(undefined_samples)),
        event_pulses,
        reference_excursion: scale.excursion.map(|excursion| ExcursionEvidence {
            class: excursion.class,
            amplitude: excursion.run.amplitude,
            window_start: ordered[excursion.run.first].0,
            window_end: ordered[excursion.run.last].0,
            samples: excursion.run.last - excursion.run.first + 1,
        }),
        reference_spike_times: spikes.iter().map(|&k| omc.times[k]).collect(),
    })
}

/// An error that overflowed to infinity, held at the largest finite value.
fn saturate(value: f64) -> f64 {
    if value.is_infinite() {
        f64::MAX.copysign(value)
    } else {
        value
    }
}

/// Map a non-negative normalized error onto `[0, 1]`; the largest finite
/// error maps to 1, where `n / (1 + n)` would be `inf / inf`.
fn bounded_error(normalized: f64) -> f64 {
    if normalized >= f64::MAX {
        1.0
    } else {
        normalized / (1.0 + normalized)
    }
}

/// The one instant both traces cover, when each has every sample at it: an
/// experiment with `StartTime = StopTime` (MSL
/// `Media.Examples.SolveOneNonlinearEquation.Inverse_sine`) has no interval
/// to integrate over.
fn single_instant(rumoca: ChannelSeries<'_>, omc: ChannelSeries<'_>) -> Option<f64> {
    let instant = *rumoca.times.first()?;
    let only_at = |series: ChannelSeries<'_>| {
        !series.times.is_empty()
            && series.times.len() == series.values.len()
            && series.times.iter().all(|time| *time == instant)
    };
    (instant.is_finite() && only_at(rumoca) && only_at(omc)).then_some(instant)
}

/// A channel of a single-instant experiment, compared pointwise at its
/// instant: the settled values, normalized by the reference value's scale.
/// A phasor channel is left uncompared.
fn compare_single_instant(
    name: &str,
    rumoca: ChannelSeries<'_>,
    omc: ChannelSeries<'_>,
    rule: ChannelRule<'_>,
    instant: f64,
) -> Option<ChannelDeviationMetric> {
    if rule.phasor.is_some() {
        return None;
    }
    let rumoca_value = settled_value_at_exact_start(rumoca)?;
    let omc_value = settled_value_at_exact_start(omc)?;
    // Both values are finite, so their difference overflows only between
    // values at the edge of the finite range, of opposite sign. As on the
    // trace path, that saturates instead of leaving the channel uncompared.
    let error = saturate((rumoca_value - omc_value).abs());
    // One sample has no run, so a single-instant channel has no excursion.
    let scale = reference_scale(
        &[omc_value],
        &[],
        rule.use_step_hold,
        rule.array_group_floor,
    );
    let normalization_scale = scale.normalization_scale;
    let normalized_l1_error = saturate(error / normalization_scale);
    let bounded_normalized_l1_error = bounded_error(normalized_l1_error);
    // The instant is the start, and its initial error is read as the trace
    // path reads it.
    let initial_abs_error = initial_abs_error(rumoca, omc, None);
    let initial_bounded_normalized_error =
        initial_abs_error.map(|error| bounded_error(saturate(error / normalization_scale)));
    let shape = classify_channel_deviation_shape(
        &[(instant, rumoca_value, omc_value)],
        ChannelErrorSummary {
            mean_abs_error: error,
            max_abs_error: error,
            bounded_normalized_l1_error,
        },
        scale,
    );
    Some(ChannelDeviationMetric {
        name: name.to_string(),
        shape,
        samples: 1,
        integral_duration: 0.0,
        integral_abs_error: 0.0,
        mean_abs_error: error,
        normalization_scale,
        reference_range: scale.range,
        reference_magnitude: scale.magnitude,
        reference_array_group_floor: scale.array_group_floor,
        normalized_l1_error,
        bounded_normalized_l1_error,
        normalized_max_abs_error: normalized_l1_error,
        initial_abs_error,
        initial_bounded_normalized_error,
        exact_zero: false,
        phasor: None,
        reference_excursion: None,
        event_pulses: Vec::new(),
        reference_spike_times: Vec::new(),
    })
}

/// The absolute difference of the two traces' settled values at their common
/// exact start time; for a phasor channel, as its rule aligns them, and none
/// where the rule leaves the start undefined.
fn initial_abs_error(
    rumoca: ChannelSeries<'_>,
    omc: ChannelSeries<'_>,
    phasor: Option<&phasor::PhasorRule<'_>>,
) -> Option<f64> {
    let rumoca_time = *rumoca.times.first()?;
    let omc_time = *omc.times.first()?;
    if !rumoca_time.is_finite() || !omc_time.is_finite() || rumoca_time != omc_time {
        return None;
    }

    let mut rumoca_value = settled_value_at_exact_start(rumoca)?;
    let omc_value = settled_value_at_exact_start(omc)?;
    if let Some(phasor) = phasor {
        if phasor.undefined_at(Probe::new(rumoca.times, omc.times, rumoca_time)) {
            return None;
        }
        rumoca_value = phasor.align(rumoca_value, omc_value);
    }
    let error = (rumoca_value - omc_value).abs();
    error.is_finite().then_some(error)
}

fn settled_value_at_exact_start(series: ChannelSeries<'_>) -> Option<f64> {
    let start = *series.times.first()?;
    series
        .times
        .iter()
        .zip(series.values)
        .take_while(|(time, _)| **time == start)
        .filter_map(|(_, value)| value.filter(|value| value.is_finite()))
        .last()
}

/// Scalar error summary handed to shape classification.
#[derive(Debug, Clone, Copy)]
struct ChannelErrorSummary {
    mean_abs_error: f64,
    max_abs_error: f64,
    bounded_normalized_l1_error: f64,
}

fn classify_channel_deviation_shape(
    samples: &[(f64, f64, f64)],
    error: ChannelErrorSummary,
    scale: ReferenceScale,
) -> TraceDeviationShape {
    if error.bounded_normalized_l1_error <= HIGH_AGREEMENT_CHANNEL_THRESHOLD {
        return TraceDeviationShape::WithinTolerance;
    }
    if samples.len() < 3 || error.max_abs_error <= NORMALIZATION_SCALE_EPS {
        return TraceDeviationShape::Unknown;
    }
    if initial_error_dominates(samples) {
        return TraceDeviationShape::WrongInitialValueOnly;
    }
    // A step-hold channel is only an *event-timing* disagreement once the
    // timing predicate says so. Labelling every over-threshold discrete channel
    // `EventTimeMismatch` before testing anything would make a real discrete
    // value disagreement read as a sampling convention, so this branch is
    // gated, not unconditional.
    //
    // What the gate rejects is a *level* disagreement, and it is named that
    // way rather than dropped into the ladder below. Every hypothesis that
    // follows — a gain, an offset, a drift, a phase, an uninformative
    // reference range — is a statement about a signal that varies
    // continuously. A discrete-time variable "keeps its value until explicitly
    // changed" (MLS §8.4, SPEC_0022 EQN-034) and "changes only at event
    // instants" (MLS §3.8.3 variability), so between events there is nothing
    // for a gain or a drift to describe, and a reference that holds one level
    // for the whole run is that variable behaving normally rather than a
    // channel that failed to map. Letting a level disagreement borrow one of
    // those labels reports a Boolean as a scale error: on
    // `Modelica.Electrical.Analog.Examples.CharacteristicIdealDiodes`,
    // `Ideal.off` is off for the whole run against a reference that switches
    // at mid-horizon, and a least-squares gain of 0.002 "explains" it with a
    // residual of 0.002 against a mean error of 0.498.
    if scale.use_step_hold {
        return if event_time_mismatch_dominates(samples, scale) {
            TraceDeviationShape::EventTimeMismatch
        } else {
            TraceDeviationShape::DiscreteLevelDisagreement
        };
    }
    if sign_inversion_dominates(samples) {
        return TraceDeviationShape::SignInversion;
    }
    if scale_error_dominates(samples, error.mean_abs_error) {
        return TraceDeviationShape::ScaleError;
    }
    if constant_offset_dominates(samples) {
        return TraceDeviationShape::ConstantOffset;
    }
    if monotonic_drift_dominates(samples) {
        return TraceDeviationShape::MonotonicDrift;
    }
    if phase_shift_likely(samples, error.mean_abs_error, error.max_abs_error) {
        return TraceDeviationShape::PhaseTimeShift;
    }
    // A flat-zero reference with a large absolute residual is almost always a
    // channel mapping problem rather than a numeric deviation. This is keyed on
    // the *raw* reference statistics, not on `normalization_scale`, which now
    // has an absolute floor and would otherwise make this branch unreachable.
    if scale.reference_is_degenerate() && error.mean_abs_error > 0.1 {
        return TraceDeviationShape::MissingOrWrongChannelMapping;
    }
    if error.bounded_normalized_l1_error <= MINOR_AGREEMENT_CHANNEL_THRESHOLD {
        return TraceDeviationShape::StepSizeIntegrationError;
    }
    TraceDeviationShape::Unknown
}

/// Does a step-hold channel disagree about *when* it switches rather than about
/// *what* it holds?
///
/// Two independent conditions have to hold, and both are about the shape of the
/// disagreement rather than its size:
///
/// 1. **Both traces only ever hold levels the other one also reaches.** A
///    shifted signal replays the same levels early or late; a channel that
///    settles on a level the reference never visits — the signature of a
///    clocked partition solved as an algebraic loop instead of a recurrence —
///    fails this.
/// 2. **The disagreement is confined to event neighbourhoods.** A discrete-time
///    variable "keeps its value until explicitly changed" (MLS §8.4,
///    SPEC_0022 EQN-034), so the only thing a disagreement about an event
///    *instant* can move is the boundary of a hold: it eats into a hold from
///    one end and leaves the middle of it agreeing. The test is therefore
///    applied per hold — for every maximal interval over which *either* trace
///    holds a level, the two traces must agree over the majority of that
///    interval.
///
/// Condition 2 used to be a single cap on the total disagreeing share of the
/// horizon, and that cap cannot see the difference. Holds partition the
/// compared window, so bounding each of them bounds the total, but the total
/// says nothing about any individual hold: a channel can disagree for 49.8% of
/// the run by disagreeing across *one whole hold* and agreeing everywhere else,
/// which is a sustained level disagreement wearing a timing label.
///
/// That is not hypothetical. In
/// `Modelica.Electrical.Analog.Examples.CharacteristicIdealDiodes`, the
/// reference switches `Ideal.off` at t = 0.5 of a unit horizon and holds it for
/// the rest of the run, while our trace holds the opposite level from 0.5 until
/// the final sample: 0.498 of the horizon (under the old cap, so labelled
/// `EventTimeMismatch`) but 0.996 of the hold the reference is in (a level
/// disagreement over essentially the whole second half of the simulation). The
/// per-hold form separates that from the genuine article by a wide margin — the
/// clocked-sampler channels that this shape exists to name spend 0.20 of a hold
/// disagreeing, and `With_Ron_Goff.off` in the same model 0.398.
///
/// Level comparison uses a fraction of the channel's own normalization scale so
/// the predicate is unit-free, and interval weighting is left-endpoint because
/// that is exactly the step-hold reconstruction the samples were built with.
fn event_time_mismatch_dominates(samples: &[(f64, f64, f64)], scale: ReferenceScale) -> bool {
    let tolerance = EVENT_MISMATCH_LEVEL_TOLERANCE_FRACTION * scale.normalization_scale;
    let samples = collapse_repeated_sample_times(samples);
    let (Some(first), Some(last)) = (samples.first(), samples.last()) else {
        return false;
    };
    let horizon = last.0 - first.0;
    // A NaN horizon (incomparable) must bail out exactly like a non-positive one.
    if horizon.partial_cmp(&0.0) != Some(std::cmp::Ordering::Greater) {
        return false;
    }
    if !traces_only_replay_each_others_levels(&samples, tolerance) {
        return false;
    }
    let disagreements = disagreement_intervals(&samples, tolerance);
    if disagreements.is_empty() {
        return false;
    }
    [rumoca_level as fn(&(f64, f64, f64)) -> f64, omc_level]
        .into_iter()
        .all(|level| {
            every_hold_keeps_majority_agreement(
                &level_hold_intervals(&samples, level, tolerance),
                &disagreements,
            )
        })
}

fn rumoca_level(sample: &(f64, f64, f64)) -> f64 {
    sample.1
}

fn omc_level(sample: &(f64, f64, f64)) -> f64 {
    sample.2
}

/// `accumulate_channel_error` records both endpoints of every integration
/// window, so every interior sample appears twice. Timing analysis measures
/// intervals between samples, so the repeats are collapsed back into the
/// step-hold sequence first; a repeated timestamp would otherwise contribute a
/// zero-length interval that no plateau or run should be built from.
fn collapse_repeated_sample_times(samples: &[(f64, f64, f64)]) -> Vec<(f64, f64, f64)> {
    let mut collapsed: Vec<(f64, f64, f64)> = Vec::with_capacity(samples.len().div_ceil(2) + 1);
    for &sample in samples {
        match collapsed.last_mut() {
            Some(last) if last.0 == sample.0 => *last = sample,
            _ => collapsed.push(sample),
        }
    }
    collapsed
}

/// Does neither trace ever settle on a level the other one never reaches?
fn traces_only_replay_each_others_levels(samples: &[(f64, f64, f64)], tolerance: f64) -> bool {
    let rumoca_levels = sorted_channel_values(samples.iter().map(|(_, rumoca, _)| *rumoca));
    let omc_levels = sorted_channel_values(samples.iter().map(|(_, _, omc)| *omc));
    let mut disagreeing = 0usize;
    let mut level_matched = 0usize;
    for &(_, rumoca, omc) in samples {
        if (rumoca - omc).abs() <= tolerance {
            continue;
        }
        disagreeing += 1;
        if channel_holds_level(&omc_levels, rumoca, tolerance)
            && channel_holds_level(&rumoca_levels, omc, tolerance)
        {
            level_matched += 1;
        }
    }
    disagreeing > 0
        && level_matched as f64 >= EVENT_MISMATCH_MIN_LEVEL_MATCH_SHARE * disagreeing as f64
}

/// Maximal intervals over which the two traces disagree, in time order.
///
/// An interval belongs to the disagreement when the sample that *opens* it
/// disagrees, which is the step-hold reading of the samples.
fn disagreement_intervals(samples: &[(f64, f64, f64)], tolerance: f64) -> Vec<(f64, f64)> {
    let mut intervals: Vec<(f64, f64)> = Vec::new();
    for window in samples.windows(2) {
        let (start, rumoca, omc) = window[0];
        if (rumoca - omc).abs() <= tolerance {
            continue;
        }
        let end = window[1].0;
        match intervals.last_mut() {
            Some(last) if last.1 >= start => last.1 = end,
            _ => intervals.push((start, end)),
        }
    }
    intervals
}

/// Maximal intervals over which one trace holds a single level, in time order.
///
/// These partition the compared window: a hold ends exactly where the next one
/// begins, so the disagreement measured across all of them is the disagreement
/// measured across the horizon.
fn level_hold_intervals(
    samples: &[(f64, f64, f64)],
    level: fn(&(f64, f64, f64)) -> f64,
    tolerance: f64,
) -> Vec<(f64, f64)> {
    let mut holds: Vec<(f64, f64)> = Vec::new();
    let (Some(first), Some(last)) = (samples.first(), samples.last()) else {
        return holds;
    };
    let mut start = first.0;
    let mut held = level(first);
    for sample in &samples[1..] {
        let value = level(sample);
        if (value - held).abs() > tolerance {
            holds.push((start, sample.0));
            start = sample.0;
            held = value;
        }
    }
    holds.push((start, last.0));
    holds
}

/// Does every level hold keep the majority of its own span in agreement?
///
/// Both lists are sorted and non-overlapping, so the scan walks them once.
fn every_hold_keeps_majority_agreement(holds: &[(f64, f64)], disagreements: &[(f64, f64)]) -> bool {
    let mut first_reachable = 0usize;
    for &(start, end) in holds {
        let span = end - start;
        if span <= 0.0 {
            continue;
        }
        while disagreements
            .get(first_reachable)
            .is_some_and(|(_, run_end)| *run_end <= start)
        {
            first_reachable += 1;
        }
        let disagreeing = disagreements[first_reachable..]
            .iter()
            .take_while(|(run_start, _)| *run_start < end)
            .map(|(run_start, run_end)| (run_end.min(end) - run_start.max(start)).max(0.0))
            .sum::<f64>();
        if disagreeing > EVENT_MISMATCH_MAX_HOLD_DISAGREEMENT_SHARE * span {
            return false;
        }
    }
    true
}

fn sorted_channel_values(values: impl Iterator<Item = f64>) -> Vec<f64> {
    let mut sorted = values.collect::<Vec<_>>();
    sorted.sort_by(f64::total_cmp);
    sorted
}

/// True when `value` is a level the sorted channel actually reaches.
fn channel_holds_level(sorted: &[f64], value: f64, tolerance: f64) -> bool {
    match sorted.binary_search_by(|level| level.total_cmp(&value)) {
        Ok(_) => true,
        Err(index) => [index.checked_sub(1), Some(index)]
            .into_iter()
            .flatten()
            .filter_map(|index| sorted.get(index))
            .any(|level| (level - value).abs() <= tolerance),
    }
}

fn initial_error_dominates(samples: &[(f64, f64, f64)]) -> bool {
    let Some((_, first_r, first_o)) = samples.first().copied() else {
        return false;
    };
    let first_error = (first_r - first_o).abs();
    let tail = &samples[1..];
    if tail.is_empty() {
        return false;
    }
    let tail_mean = tail.iter().map(|(_, r, o)| (r - o).abs()).sum::<f64>() / tail.len() as f64;
    first_error > 0.1 && tail_mean <= 0.1 * first_error
}

fn sign_inversion_dominates(samples: &[(f64, f64, f64)]) -> bool {
    let (dot, rumoca_energy, omc_energy) = samples
        .iter()
        .fold((0.0, 0.0, 0.0), |(dot, re, oe), (_, r, o)| {
            (dot + r * o, re + r * r, oe + o * o)
        });
    if rumoca_energy <= NORMALIZATION_SCALE_EPS || omc_energy <= NORMALIZATION_SCALE_EPS {
        return false;
    }
    let correlation = dot / (rumoca_energy.sqrt() * omc_energy.sqrt());
    correlation < -0.90
}

fn scale_error_dominates(samples: &[(f64, f64, f64)], mean_abs_error: f64) -> bool {
    let (dot, omc_energy) = samples
        .iter()
        .fold((0.0, 0.0), |(dot, oe), (_, r, o)| (dot + r * o, oe + o * o));
    if omc_energy <= NORMALIZATION_SCALE_EPS {
        return false;
    }
    let scale = dot / omc_energy;
    if !(scale.is_finite() && (scale - 1.0).abs() >= 0.20) {
        return false;
    }
    let scaled_residual = samples
        .iter()
        .map(|(_, r, o)| (r - scale * o).abs())
        .sum::<f64>()
        / samples.len() as f64;
    scaled_residual <= 0.35 * mean_abs_error.max(NORMALIZATION_SCALE_EPS)
}

fn constant_offset_dominates(samples: &[(f64, f64, f64)]) -> bool {
    let offsets = samples.iter().map(|(_, r, o)| r - o).collect::<Vec<_>>();
    let mean = offsets.iter().sum::<f64>() / offsets.len() as f64;
    if mean.abs() <= 0.1 {
        return false;
    }
    let variance = offsets
        .iter()
        .map(|offset| {
            let residual = offset - mean;
            residual * residual
        })
        .sum::<f64>()
        / offsets.len() as f64;
    variance.sqrt() <= 0.20 * mean.abs()
}

fn monotonic_drift_dominates(samples: &[(f64, f64, f64)]) -> bool {
    let errors = samples.iter().map(|(_, r, o)| r - o).collect::<Vec<_>>();
    let Some(first) = errors.first().copied() else {
        return false;
    };
    let Some(last) = errors.last().copied() else {
        return false;
    };
    if last.abs() < 0.2 || last.abs() <= 2.0 * first.abs().max(0.05) {
        return false;
    }
    let increasing_steps = errors
        .windows(2)
        .filter(|window| window[1].abs() + 1.0e-9 >= window[0].abs())
        .count();
    increasing_steps as f64 >= 0.80 * (errors.len().saturating_sub(1)).max(1) as f64
}

fn phase_shift_likely(
    samples: &[(f64, f64, f64)],
    mean_abs_error: f64,
    max_abs_error: f64,
) -> bool {
    if max_abs_error <= 1.5 * mean_abs_error.max(NORMALIZATION_SCALE_EPS) {
        return false;
    }
    let rumoca_range = sample_range(samples.iter().map(|(_, r, _)| *r));
    let omc_range = sample_range(samples.iter().map(|(_, _, o)| *o));
    let similar_range =
        (rumoca_range - omc_range).abs() <= 0.25 * rumoca_range.max(omc_range).max(1.0);
    similar_range && rumoca_range.max(omc_range) > 0.1
}

fn median_of_sorted(sorted: &[f64]) -> Option<f64> {
    if sorted.is_empty() {
        return None;
    }
    let len = sorted.len();
    let median = if len.is_multiple_of(2) {
        (sorted[len / 2 - 1] + sorted[len / 2]) / 2.0
    } else {
        sorted[len / 2]
    };
    Some(median)
}

fn discrete_channel_names(meta: Option<&[SimTraceVariableMeta]>) -> HashSet<String> {
    let mut names = HashSet::new();
    let Some(meta) = meta else {
        return names;
    };
    for entry in meta {
        let is_discrete = entry
            .variability
            .as_deref()
            .is_some_and(|v| v.eq_ignore_ascii_case("discrete"))
            || entry.time_domain.as_deref().is_some_and(|d| {
                d.eq_ignore_ascii_case("event-discrete")
                    || d.eq_ignore_ascii_case("event-discontinuous")
            })
            || entry
                .role
                .as_deref()
                .is_some_and(|r| r.starts_with("discrete"));
        if is_discrete {
            names.insert(entry.name.clone());
        }
    }
    names
}
