//! Compile-time ceiling, shared by the MSL quality gate and the Rumoca
//! library compile-times step: a model's source-to-first-step time is at most
//! [`CompileCeilings::line_seconds`] (10 s), or it is listed.
//!
//! Source to first step is the front end through the DAE plus Solve lowering
//! and the JIT, divided by the runner speed the caller measured (the MSL gate
//! uses rule B's shard gauge), so a slow runner fails no model and a fast one
//! hides no regression. Any trusted speed is used, not only the certifying
//! frame: that window guards certifications near a margin, while the line is
//! far from the noise. When the speed cannot be trusted, a model still fails
//! if its raw time is over its limit on even the slowest runner the gauge
//! trusts ([`SPEED_BOUNDS`]), so no gauge failure lets a minutes-long compile
//! pass; otherwise it is reported as inconclusive, naming why.
//!
//! The list only shrinks. A model over the line that is not listed fails; a
//! listed model fails beyond [`CompileCeilings::regression_factor`] times its
//! recorded time. A listed model never fails for being fast: one within
//! [`CompileCeilings::removable_fraction`] of the line is reported as a
//! warning that its entry can come out. Any fixed cut that failed the run
//! would flip between passing and failing on runner noise.
//!
//! A model Rumoca cannot yet bring to its first step is listed apart, under
//! [`CompileCeilings::cannot_finish`], with the reason. Its stop before the
//! first step is reported with that reason instead of failing; every other
//! ending is judged as for any model, and a run that reaches its first step
//! fails until the entry is removed, so the list cannot outlive its reason.

use serde::de::{Deserializer, Error as _, MapAccess, Visitor};
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;
use std::fmt;
use std::marker::PhantomData;
use std::path::Path;

use crate::speed::{SPEED_BOUNDS, SpeedGauge};
use crate::{ModelStage, stage_at_kill, stage_of_row};

/// The one committed exception list, relative to the repository root.
pub const COMPILE_CEILINGS_FILE_REL: &str = "crates/rumoca-msl-quality/compile_ceilings.json";

/// The committed compile-time line and the models still above it.
#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct CompileCeilings {
    /// Runner-normalized source-to-first-step seconds every unlisted model
    /// must stay within.
    pub line_seconds: f64,
    /// A listed model fails beyond this multiple of its recorded time. CI's
    /// same-tree spread per model reached a 90th percentile of 1.36 and a
    /// maximum of 1.73 (see `timing_margin`).
    pub regression_factor: f64,
    /// A listed model that compiles within this fraction of the line is
    /// reported as removable from the list: a warning, never a failure.
    pub removable_fraction: f64,
    /// Each model over the line: its recorded runner-normalized seconds. A
    /// model listed twice is refused, not silently given its last value.
    #[serde(deserialize_with = "models_listed_once")]
    pub models: BTreeMap<String, f64>,
    /// Each model Rumoca cannot yet run to its first step: why. It has no
    /// measured time, so it is never in `models` as well.
    #[serde(default, deserialize_with = "reasons_listed_once")]
    pub cannot_finish: BTreeMap<String, String>,
}

/// One model's source-to-first-step time and its runner's speed.
#[derive(Debug, Clone, PartialEq)]
pub struct CompileObservation {
    pub model: String,
    pub seconds: f64,
    pub speed: Result<f64, String>,
    /// How the run ended without a measured time, when it did: then
    /// `seconds` is a lower bound and never a time.
    pub ended: Option<Ending>,
}

/// How a run ended without a measured time: before its first step, or after
/// it with no simulation build time recorded.
#[derive(Debug, Clone, PartialEq)]
pub enum Ending {
    /// The watchdog stopped it in this phase, before its first step.
    Stopped(String),
    /// It failed: at this compile phase, building the simulation, or
    /// initializing.
    Failed(String),
    /// It reached its first step, but its simulation build time was not
    /// recorded, so only its compile is known.
    Unrecorded,
}

impl std::fmt::Display for Ending {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Stopped(phase) => write!(f, "stopped in {phase}"),
            Self::Failed(how) => write!(f, "failed {how}"),
            Self::Unrecorded => {
                write!(
                    f,
                    "reached its first step with no simulation build time recorded"
                )
            }
        }
    }
}

/// One model's timings as an MSL run records them (`model_results`): the
/// front end through the DAE, the simulation build when it ran, how far it
/// got (`phase_reached`, the initialization and simulation statuses), and the
/// phase and budget of a watchdog stop.
#[derive(Debug, Clone, Deserialize)]
pub struct CompileTiming {
    pub model_name: String,
    /// Runner recorded at fan-in. Older reports only identify OMC runners.
    pub compile_shard: Option<u32>,
    pub phase_reached: String,
    pub compile_seconds: Option<f64>,
    pub sim_build_seconds: Option<f64>,
    pub ic_status: Option<String>,
    pub sim_status: Option<String>,
    pub timeout_phase: Option<String>,
    pub timeout_seconds: Option<f64>,
}

/// The worker phases between the DAE and the first step. A run stopped in one
/// spent at least its budget there, beyond its compile.
const BUILD_PHASES: [&str; 2] = ["Solve", "SimBuild"];

/// Each timed model's source-to-first-step time and its shard's speed. An
/// unknown `phase_reached`, or a stop in a build phase with no budget
/// recorded, is an error, never a guess.
pub fn compile_observations(
    timings: &[CompileTiming],
    gauge: Result<&SpeedGauge, &str>,
    omc_shards: &BTreeMap<String, u32>,
) -> Result<Vec<CompileObservation>, String> {
    let mut observations = Vec::new();
    for timing in timings {
        let Some((seconds, ended)) = source_to_first_step(timing)? else {
            continue;
        };
        let omc_shard = omc_shards.get(&timing.model_name).copied();
        if let (Some(compiler), Some(omc)) = (timing.compile_shard, omc_shard)
            && compiler != omc
        {
            return Err(format!(
                "{}: compiler shard {compiler} disagrees with OMC shard {omc}",
                timing.model_name
            ));
        }
        let speed = match (gauge, timing.compile_shard.or(omc_shard)) {
            (Err(why), _) => Err(why.to_string()),
            (Ok(gauge), None) if gauge.is_unsharded() => gauge.speed_for(&timing.model_name, 0),
            (Ok(_), None) => Err("no shard recorded for this model".to_string()),
            (Ok(gauge), Some(shard)) => gauge.speed_for(&timing.model_name, shard),
        };
        observations.push(CompileObservation {
            model: timing.model_name.clone(),
            seconds,
            speed,
            ended,
        });
    }
    Ok(observations)
}

/// A model's source-to-first-step seconds: a measurement only when the run
/// reached its first step (initialized), or when no simulation was attempted
/// (its compile is then the whole time asked of it). Otherwise how it ended,
/// with a lower bound. `None` when it has no time.
fn source_to_first_step(timing: &CompileTiming) -> Result<Option<(f64, Option<Ending>)>, String> {
    let model = &timing.model_name;
    let stage = stage_of_row(
        &timing.phase_reached,
        timing.ic_status.as_deref(),
        timing.sim_status.as_deref(),
    )
    .map_err(|why| format!("{model}: {why}"))?;
    let Some(compile) = timing.compile_seconds else {
        return Ok(None);
    };
    // A stop while simulating came after the first step (`stage_at_kill`):
    // the run initialized, whatever statuses the killed run left behind.
    let stopped_after_first_step =
        timing.timeout_phase.as_deref().and_then(stage_at_kill) >= Some(ModelStage::Initialized);
    let stage = if stopped_after_first_step {
        stage.max(ModelStage::Initialized)
    } else {
        stage
    };
    let build = timing.sim_build_seconds;
    let stopped = timing.timeout_phase.clone().map(Ending::Stopped);
    // Any trace of a simulation attempt: a status, a stop or a build time.
    let attempted = timing.ic_status.is_some()
        || timing.sim_status.is_some()
        || stopped.is_some()
        || build.is_some();
    Ok(Some(match stage {
        ModelStage::FailedAt(phase) => (
            compile,
            Some(stopped.unwrap_or_else(|| Ending::Failed(format!("in {}", phase.as_str())))),
        ),
        ModelStage::Initialized | ModelStage::Simulated => match build {
            Some(build) => (compile + build, None),
            // Reached its first step with no build time recorded.
            None => (compile, Some(Ending::Unrecorded)),
        },
        ModelStage::Compiled if !attempted => (compile, None),
        ModelStage::Compiled => match (&timing.timeout_phase, build) {
            (Some(phase), None) if BUILD_PHASES.contains(&phase.as_str()) => {
                let budget = timing.timeout_seconds.ok_or_else(|| {
                    format!("{model}: stopped in {phase} with no budget recorded")
                })?;
                (compile + budget, stopped)
            }
            (_, build) => {
                let how = if timing.ic_status.is_some() {
                    "to initialize"
                } else {
                    "to build its simulation"
                };
                (
                    compile + build.unwrap_or(0.0),
                    Some(stopped.unwrap_or_else(|| Ending::Failed(how.to_string()))),
                )
            }
        },
    }))
}

/// The gate's reasons to fail, and the models it could not judge.
#[derive(Debug, Default, PartialEq)]
pub struct CompileCeilingOutcome {
    pub failures: Vec<String>,
    pub inconclusive: Vec<String>,
    /// Runs under their limit with no time: failed before their first step,
    /// or reached it with no simulation build time recorded.
    /// to judge. Never within; their stage drop is the per-model judge's.
    pub unjudged: Vec<String>,
    /// Listed models within the removable fraction of the line: warnings.
    pub removable: Vec<String>,
    /// Stops before the first step of models listed as unable to finish,
    /// each with its reason: shown, never a pass on time.
    pub cannot_finish: Vec<String>,
}

impl CompileCeilingOutcome {
    /// The gate's log for `observed` models: the count judged on time, apart
    /// from those it could not judge and those with no time, then each of
    /// those and each removable entry. Failures are the caller's to report.
    pub fn report(&self, ceilings: &CompileCeilings, observed: usize) -> Vec<String> {
        let judged =
            observed - self.inconclusive.len() - self.unjudged.len() - self.cannot_finish.len();
        let mut lines = vec![format!(
            "MSL compile ceiling: {judged} models judged against the {} s line, {} on the \
             exception list, {} inconclusive, {} listed as unable to finish, {} with no time (failed before their first step, or no build time recorded)",
            ceilings.line_seconds,
            ceilings.models.len(),
            self.inconclusive.len(),
            self.cannot_finish.len(),
            self.unjudged.len()
        )];
        let listed = [
            ("inconclusive", &self.inconclusive),
            ("no time", &self.unjudged),
            ("warning", &self.removable),
            ("cannot finish", &self.cannot_finish),
        ];
        for (kind, entries) in listed {
            lines.extend(
                entries
                    .iter()
                    .map(|line| format!("MSL compile ceiling {kind}: {line}")),
            );
        }
        lines
    }
}

impl CompileCeilings {
    /// Refuse a table that could make the gate pass by construction.
    /// Read, parse and validate the committed table.
    pub fn load(path: &Path) -> Result<Self, String> {
        let text = std::fs::read_to_string(path)
            .map_err(|error| format!("read {}: {error}", path.display()))?;
        let table: Self = serde_json::from_str(&text)
            .map_err(|error| format!("parse {}: {error}", path.display()))?;
        table.validate()?;
        Ok(table)
    }

    pub fn validate(&self) -> Result<(), String> {
        if !(self.line_seconds.is_finite() && self.line_seconds > 0.0) {
            return Err(format!(
                "line_seconds {} must be positive",
                self.line_seconds
            ));
        }
        if !(self.regression_factor.is_finite() && self.regression_factor >= 1.0) {
            return Err(format!(
                "regression_factor {} must be at least 1",
                self.regression_factor
            ));
        }
        if !(self.removable_fraction.is_finite()
            && self.removable_fraction > 0.0
            && self.removable_fraction <= 1.0)
        {
            return Err(format!(
                "removable_fraction {} must be in (0, 1]",
                self.removable_fraction
            ));
        }
        if let Some((model, seconds)) = self
            .models
            .iter()
            .find(|(_, seconds)| !(seconds.is_finite() && **seconds > self.line_seconds))
        {
            return Err(format!(
                "{model} is listed at {seconds} s, not above the {} s line: remove it",
                self.line_seconds
            ));
        }
        if let Some(model) = self
            .cannot_finish
            .keys()
            .find(|model| self.models.contains_key(*model))
        {
            return Err(format!(
                "{model} is listed both with a time and as unable to finish: keep one"
            ));
        }
        match self
            .cannot_finish
            .iter()
            .find(|(_, reason)| reason.trim().is_empty())
        {
            Some((model, _)) => Err(format!(
                "{model} is listed as unable to finish with no reason"
            )),
            None => Ok(()),
        }
    }

    /// The models listed as unable to finish that `observations` do not
    /// contain, among those `in_scope` covers: a misspelt or retired name
    /// would otherwise excuse nothing and never come out.
    #[must_use]
    pub fn unknown_cannot_finish(
        &self,
        observations: &[CompileObservation],
        in_scope: impl Fn(&str) -> bool,
    ) -> Vec<String> {
        self.cannot_finish
            .keys()
            .filter(|model| in_scope(model))
            .filter(|model| !observations.iter().any(|seen| &seen.model == *model))
            .map(|model| {
                format!(
                    "{model}: listed as unable to finish in {COMPILE_CEILINGS_FILE_REL}, but this \
                     run has no such model; remove the entry"
                )
            })
            .collect()
    }

    /// The table this run's observations would record: every judged model
    /// over the line at its normalized time, with this table's line and factor.
    /// Used once to seed the list, and to show what a run would hold.
    #[must_use]
    pub fn recorded_from(&self, observations: &[CompileObservation]) -> Self {
        let models = observations
            .iter()
            // A stopped run's seconds are a lower bound: a ceiling recorded
            // from one would let a run that gets further fail as slower.
            .filter(|observation| observation.ended.is_none())
            .filter_map(|observation| {
                let speed = *observation.speed.as_ref().ok()?;
                let normalized = observation.seconds / speed;
                (normalized > self.line_seconds).then(|| (observation.model.clone(), normalized))
            })
            .collect();
        Self {
            models,
            ..self.clone()
        }
    }

    /// The most a model may take, in seconds of the reference frame: its
    /// listed ceiling (recorded time x factor), else the line.
    pub fn limit(&self, model: &str) -> f64 {
        self.models
            .get(model)
            .map_or(self.line_seconds, |recorded| {
                recorded * self.regression_factor
            })
    }

    /// Judge every observation against the line and the listed ceilings.
    pub fn judge(&self, observations: &[CompileObservation]) -> CompileCeilingOutcome {
        let mut outcome = CompileCeilingOutcome::default();
        for observation in observations {
            match self.verdict(observation) {
                Verdict::Within => {}
                Verdict::Fails(reason) => outcome.failures.push(reason),
                Verdict::Inconclusive(reason) => outcome.inconclusive.push(reason),
                Verdict::Unjudged(reason) => outcome.unjudged.push(reason),
                Verdict::Removable(reason) => outcome.removable.push(reason),
                Verdict::CannotFinish(reason) => outcome.cannot_finish.push(reason),
            }
        }
        outcome
    }

    fn verdict(&self, observation: &CompileObservation) -> Verdict {
        let model = &observation.model;
        let raw = observation.seconds;
        let line = self.line_seconds;
        let recorded = self.models.get(model).copied();
        let limit = self.limit(model);
        if let Some(reason) = self.cannot_finish.get(model) {
            match &observation.ended {
                Some(ended @ Ending::Stopped(_)) => {
                    return Verdict::CannotFinish(format!(
                        "{model}: {ended} before its first step after at least {raw:.2} s raw; \
                         Rumoca cannot run it yet: {reason}"
                    ));
                }
                None | Some(Ending::Unrecorded) => {
                    return Verdict::Fails(format!(
                        "{model}: reached its first step, but is listed as unable to finish in \
                         {COMPILE_CEILINGS_FILE_REL}; remove the entry"
                    ));
                }
                Some(Ending::Failed(_)) => {}
            }
        }
        if let Some(ended) = &observation.ended {
            return self.ended_verdict(observation, ended, recorded, limit);
        }
        let speed = match &observation.speed {
            Ok(speed) => *speed,
            Err(why) => {
                let slowest = SPEED_BOUNDS.1;
                return if raw > limit * slowest {
                    Verdict::Fails(format!(
                        "{model}: source to first step {raw:.2} s raw is over {:.2} s, its limit \
                         on even a {slowest}x slower runner ({why})",
                        limit * slowest
                    ))
                } else {
                    Verdict::Inconclusive(format!("{model}: {why}"))
                };
            }
        };
        let normalized = raw / speed;
        let removable = line * self.removable_fraction;
        match recorded {
            Some(recorded) if normalized > limit => Verdict::Fails(format!(
                "{model}: source to first step {normalized:.2} s (raw {raw:.2} s at runner speed \
                 {speed:.2}) exceeds its ceiling {limit:.2} s ({recorded:.2} s recorded x {})",
                self.regression_factor
            )),
            Some(recorded) if normalized <= removable => Verdict::Removable(format!(
                "{model}: now {normalized:.2} s, within {removable} s ({} of the {line} s \
                 line); its entry ({recorded:.2} s) can come out of {COMPILE_CEILINGS_FILE_REL}",
                self.removable_fraction
            )),
            None if normalized > line => Verdict::Fails(format!(
                "{model}: source to first step {normalized:.2} s (raw {raw:.2} s at runner speed \
                 {speed:.2}) exceeds the {line} s line"
            )),
            _ => Verdict::Within,
        }
    }

    /// A run that ended before its first step took at least `seconds`: over
    /// its limit even on the fastest trusted runner, it is provably over.
    /// Under, a stop fails as unfinished, and a failure has no time to judge.
    fn ended_verdict(
        &self,
        observation: &CompileObservation,
        ended: &Ending,
        recorded: Option<f64>,
        limit: f64,
    ) -> Verdict {
        let model = &observation.model;
        let raw = observation.seconds;
        let over = recorded.map_or_else(
            || format!("the {} s line", self.line_seconds),
            |recorded| {
                format!(
                    "its ceiling {limit:.2} s ({recorded:.2} s recorded x {})",
                    self.regression_factor
                )
            },
        );
        let (bound, runner) = match &observation.speed {
            Ok(speed) => (
                raw / speed,
                format!("raw {raw:.2} s at runner speed {speed:.2}"),
            ),
            // Unknown speed: judge it as if on the slowest trusted runner.
            Err(why) => (raw / SPEED_BOUNDS.1, format!("raw {raw:.2} s; {why}")),
        };
        if bound > limit {
            return Verdict::Fails(format!(
                "{model}: {ended} after at least {bound:.2} s ({runner}), already over {over}"
            ));
        }
        let when = match ended {
            Ending::Unrecorded => "",
            Ending::Stopped(_) | Ending::Failed(_) => " before its first step",
        };
        let under =
            format!("{model}: {ended}{when}; lower bound {bound:.2} s ({runner}), under {over}");
        match ended {
            Ending::Stopped(_) => Verdict::Fails(format!("{under}: did not finish")),
            Ending::Failed(_) | Ending::Unrecorded => Verdict::Unjudged(under),
        }
    }
}

/// One model's standing against the table.
enum Verdict {
    Within,
    Fails(String),
    Inconclusive(String),
    /// Failed before its first step, under its limit.
    Unjudged(String),
    /// Listed, and far enough under the line that its entry can come out.
    Removable(String),
    /// Listed as unable to finish, and stopped before its first step.
    CannotFinish(String),
}

/// The `models` map, refusing a model named twice: JSON allows a repeated
/// key, and a map would keep only its last value.
fn models_listed_once<'de, D: Deserializer<'de>>(
    deserializer: D,
) -> Result<BTreeMap<String, f64>, D::Error> {
    deserializer.deserialize_map(ListedOnce::new("a map from model names to seconds"))
}

/// The `cannot_finish` map, refusing a model named twice, as `models` does.
fn reasons_listed_once<'de, D: Deserializer<'de>>(
    deserializer: D,
) -> Result<BTreeMap<String, String>, D::Error> {
    deserializer.deserialize_map(ListedOnce::new("a map from model names to reasons"))
}

struct ListedOnce<V> {
    expecting: &'static str,
    value: PhantomData<V>,
}

impl<V> ListedOnce<V> {
    const fn new(expecting: &'static str) -> Self {
        Self {
            expecting,
            value: PhantomData,
        }
    }
}

impl<'de, V: Deserialize<'de>> Visitor<'de> for ListedOnce<V> {
    type Value = BTreeMap<String, V>;

    fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
        formatter.write_str(self.expecting)
    }

    fn visit_map<M: MapAccess<'de>>(self, mut map: M) -> Result<Self::Value, M::Error> {
        let mut models = BTreeMap::new();
        while let Some((model, value)) = map.next_entry::<String, V>()? {
            if models.insert(model.clone(), value).is_some() {
                return Err(M::Error::custom(format!("{model} is listed twice")));
            }
        }
        Ok(models)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_model_listed_twice_is_refused() {
        let twice = r#"{"line_seconds": 10, "regression_factor": 1.5, "removable_fraction": 0.5,
            "models": {"A": 12.0, "B": 14.0, "A": 30.0}}"#;
        let error = serde_json::from_str::<CompileCeilings>(twice).unwrap_err();
        assert!(error.to_string().contains("A is listed twice"), "{error}");
        let once = r#"{"line_seconds": 10, "regression_factor": 1.5, "removable_fraction": 0.5, "models": {"A": 12.0}}"#;
        assert_eq!(
            serde_json::from_str::<CompileCeilings>(once).unwrap(),
            table(&[("A", 12.0)])
        );
    }

    #[test]
    fn a_models_field_that_is_not_a_map_says_what_it_expects() {
        let listed = r#"{"line_seconds": 10, "regression_factor": 1.5, "removable_fraction": 0.5, "models": ["A"]}"#;
        let error = serde_json::from_str::<CompileCeilings>(listed).unwrap_err();
        assert!(
            error
                .to_string()
                .contains("expected a map from model names to seconds"),
            "{error}"
        );
    }

    /// Shard 1's runner, timed at twice the frame on the whole calibration set.
    fn twice_as_slow() -> SpeedGauge {
        runner_at(1, 6.0)
    }

    /// One runner, timing the calibration set at `wall` seconds against
    /// a 3 s frame.
    fn runner_at(shard: u32, wall: f64) -> SpeedGauge {
        use crate::speed::{CALIBRATION_MODELS, OmcTiming};
        let timings: Vec<_> = CALIBRATION_MODELS
            .iter()
            .map(|model| OmcTiming {
                shard,
                model: (*model).to_string(),
                wall_seconds: wall,
                fresh: true,
            })
            .collect();
        let references = CALIBRATION_MODELS
            .iter()
            .map(|model| ((*model).to_string(), 3.0))
            .collect();
        SpeedGauge::new(&timings, &references)
    }

    /// A compiled model: simulated when it has a build time, otherwise not
    /// selected for simulation.
    fn timing(model: &str, compile: Option<f64>, sim_build: Option<f64>) -> CompileTiming {
        let simulated = sim_build.map(|_| "ok");
        CompileTiming {
            model_name: model.to_string(),
            compile_shard: None,
            phase_reached: crate::COMPILE_SUCCESS.to_string(),
            compile_seconds: compile,
            sim_build_seconds: sim_build,
            ic_status: simulated.map(|_| "ic_ok".to_string()),
            sim_status: simulated.map(|_| "sim_ok".to_string()),
            timeout_phase: None,
            timeout_seconds: None,
        }
    }

    /// A run the watchdog stopped in `phase`, whose budget was `budget`.
    fn stopped(
        timing: CompileTiming,
        phase_reached: &str,
        phase: &str,
        budget: f64,
    ) -> CompileTiming {
        CompileTiming {
            phase_reached: phase_reached.to_string(),
            timeout_phase: Some(phase.to_string()),
            timeout_seconds: Some(budget),
            ..timing
        }
    }

    /// Observe `timings` on one runner at the frame's speed.
    fn observe(timings: &[CompileTiming]) -> Result<Vec<CompileObservation>, String> {
        let shards = timings
            .iter()
            .map(|timing| (timing.model_name.clone(), 1))
            .collect();
        compile_observations(timings, Ok(&runner_at(1, 3.0)), &shards)
    }

    #[test]
    fn compiler_only_rows_use_their_own_runner_without_an_omc_model() {
        let mut row = timing("Component", Some(24.0), None);
        let empty = BTreeMap::new();
        let observe = |row: &CompileTiming, gauge: &SpeedGauge| {
            compile_observations(std::slice::from_ref(row), Ok(gauge), &empty).unwrap()
        };
        assert_eq!(observe(&row, &runner_at(0, 6.0))[0].speed, Ok(2.0));
        let gauge = twice_as_slow();
        assert!(observe(&row, &gauge)[0].speed.is_err());
        row.compile_shard = Some(1);
        let observed = observe(&row, &gauge);
        assert_eq!(observed[0].speed, Ok(2.0));
        assert_eq!(table(&[]).judge(&observed).failures.len(), 1);
        let other_runner = BTreeMap::from([(row.model_name.clone(), 2)]);
        let error = compile_observations(&[row], Ok(&gauge), &other_runner).unwrap_err();
        assert!(
            error.contains("compiler shard 1 disagrees with OMC shard 2"),
            "{error}"
        );
    }

    #[test]
    fn an_observation_is_the_front_end_plus_the_simulation_build_on_its_shard() {
        let timings = [
            timing("Built", Some(4.0), Some(2.0)),
            timing("FrontEndOnly", Some(3.0), None),
            timing("Stray", Some(1.0), Some(1.0)),
            timing("Failed", None, Some(5.0)),
        ];
        let shards = [("Built", 1), ("FrontEndOnly", 1), ("Failed", 1)]
            .into_iter()
            .map(|(model, shard)| (model.to_string(), shard))
            .collect();
        let gauge = twice_as_slow();
        let observed = compile_observations(&timings, Ok(&gauge), &shards).unwrap();
        let observation =
            |model: &str, seconds: f64, speed: Result<f64, &str>| CompileObservation {
                model: model.to_string(),
                seconds,
                speed: speed.map_err(str::to_string),
                ended: None,
            };
        assert_eq!(
            observed,
            [
                observation("Built", 6.0, Ok(2.0)),
                // Not selected for simulation: its compile is its time.
                observation("FrontEndOnly", 3.0, Ok(2.0)),
                observation("Stray", 2.0, Err("no shard recorded for this model")),
            ]
        );

        let untrusted = compile_observations(&timings, Err("no frame"), &shards).unwrap();
        assert_eq!(untrusted.len(), 3);
        assert!(
            untrusted
                .iter()
                .all(|observation| observation.speed == Err("no frame".to_string())),
            "{untrusted:?}"
        );
    }

    #[test]
    fn a_recorded_table_holds_each_judged_model_over_the_line_at_its_normalized_time() {
        let untrusted = CompileObservation {
            model: "Untrusted".to_string(),
            seconds: 500.0,
            speed: Err("no frame".to_string()),
            ended: None,
        };
        let observations = [seen("Over", 30.0, 2.0), seen("Under", 19.0, 2.0), untrusted];
        let ceilings = CompileCeilings {
            regression_factor: 1.25,
            removable_fraction: 0.5,
            ..table(&[("Retired", 40.0)])
        };
        assert_eq!(
            ceilings.recorded_from(&observations),
            CompileCeilings {
                regression_factor: 1.25,
                removable_fraction: 0.5,
                ..table(&[("Over", 15.0)])
            }
        );
    }

    #[test]
    fn the_committed_table_loads() {
        let path = Path::new(env!("CARGO_MANIFEST_DIR")).join("compile_ceilings.json");
        CompileCeilings::load(&path).unwrap();
    }

    fn table(models: &[(&str, f64)]) -> CompileCeilings {
        CompileCeilings {
            line_seconds: 10.0,
            regression_factor: 1.5,
            removable_fraction: 0.5,
            models: models
                .iter()
                .map(|(model, seconds)| ((*model).to_string(), *seconds))
                .collect(),
            cannot_finish: BTreeMap::new(),
        }
    }

    fn seen(model: &str, seconds: f64, speed: f64) -> CompileObservation {
        CompileObservation {
            model: model.to_string(),
            seconds,
            speed: Ok(speed),
            ended: None,
        }
    }

    #[test]
    fn a_run_stopped_in_the_simulation_build_counts_at_least_its_budget() {
        // HeatExchangerSimulation on main: compiled in 10.3 s, then stopped
        // in the simulation build at its 20 s budget, so it never reached its
        // first step. It took at least 30.3 s, not the 10.3 s of its compile.
        let hx = stopped(timing("HX", Some(10.3), None), "Success", "SimBuild", 20.0);
        let observed = observe(&[hx]).unwrap();
        assert_eq!(observed[0].seconds, 30.3);
        assert_eq!(
            observed[0].ended,
            Some(Ending::Stopped("SimBuild".to_string()))
        );
        let outcome = table(&[]).judge(&observed);
        assert_eq!(outcome.failures.len(), 1, "{outcome:?}");
        assert!(
            outcome.failures[0].contains("stopped in SimBuild after at least 30.30 s")
                && outcome.failures[0].contains("over the 10 s line"),
            "{outcome:?}"
        );
    }

    #[test]
    fn a_run_stopped_in_a_compile_phase_fails_a_ceiling_it_is_provably_over() {
        // Spice3BenchmarkFourBitBinaryAdder: stopped in Flatten 34.48 s in,
        // against a ceiling of 17.2 s x 1.5.
        let adder = stopped(
            timing("Adder", Some(34.48), None),
            "Flatten",
            "Flatten",
            20.0,
        );
        let observed = observe(&[adder]).unwrap();
        assert_eq!(observed[0].seconds, 34.48);
        let outcome = table(&[("Adder", 17.2)]).judge(&observed);
        assert_eq!(outcome.failures.len(), 1, "{outcome:?}");
        assert!(
            outcome.failures[0].contains("stopped in Flatten")
                && outcome.failures[0].contains("over its ceiling 25.80 s"),
            "{outcome:?}"
        );
    }

    /// `table(models)` with `cannot_finish` listing each model with its reason.
    fn unable(models: &[(&str, f64)], cannot_finish: &[(&str, &str)]) -> CompileCeilings {
        CompileCeilings {
            cannot_finish: cannot_finish
                .iter()
                .map(|(model, reason)| ((*model).to_string(), (*reason).to_string()))
                .collect(),
            ..table(models)
        }
    }

    #[test]
    fn a_model_listed_as_unable_to_finish_is_shown_with_its_reason_when_it_stops() {
        // The adder on main: stopped in Solve before its first step.
        let adder = stopped(timing("Adder", Some(22.9), None), "Success", "Solve", 0.5);
        let observed = observe(&[adder]).unwrap();
        let ceilings = unable(&[], &[("Adder", "Rumoca can't do this yet")]);
        let outcome = ceilings.judge(&observed);
        assert!(outcome.failures.is_empty(), "{outcome:?}");
        assert_eq!(outcome.cannot_finish.len(), 1, "{outcome:?}");
        assert!(
            outcome.cannot_finish[0].starts_with("Adder: stopped in Solve before its first step")
                && outcome.cannot_finish[0]
                    .ends_with("Rumoca cannot run it yet: Rumoca can't do this yet"),
            "{outcome:?}"
        );
        let report = outcome.report(&ceilings, observed.len());
        assert!(
            report[0].contains("0 models judged")
                && report[0].contains("1 listed as unable to finish"),
            "{report:?}"
        );
        assert!(
            report[1].starts_with("MSL compile ceiling cannot finish: Adder: "),
            "{report:?}"
        );
    }

    #[test]
    fn an_entry_for_a_model_that_reaches_its_first_step_fails_as_outdated() {
        let ceilings = unable(&[], &[("Adder", "Rumoca can't do this yet")]);
        let fast = observe(&[timing("Adder", Some(2.0), Some(1.0))]).unwrap();
        // Initialized and simulated, but with no build time recorded.
        let unrecorded = observe(&[CompileTiming {
            ic_status: Some("ic_ok".to_string()),
            sim_status: Some("sim_ok".to_string()),
            ..timing("Adder", Some(2.0), None)
        }])
        .unwrap();
        assert_eq!(unrecorded[0].ended, Some(Ending::Unrecorded));
        for observed in [fast, unrecorded] {
            let outcome = ceilings.judge(&observed);
            assert_eq!(outcome.failures.len(), 1, "{outcome:?}");
            assert!(
                outcome.failures[0].starts_with("Adder: reached its first step")
                    && outcome.failures[0].ends_with("remove the entry"),
                "{outcome:?}"
            );
            assert!(outcome.cannot_finish.is_empty(), "{outcome:?}");
        }
    }

    #[test]
    fn another_model_that_stops_stays_red_beside_an_excused_one() {
        let adder = stopped(timing("Adder", Some(22.9), None), "Success", "Solve", 0.5);
        let other = stopped(timing("Other", Some(22.9), None), "Success", "Solve", 0.5);
        let early = stopped(
            timing("Early", Some(4.0), None),
            "Typecheck",
            "Typecheck",
            3.0,
        );
        let observed = observe(&[adder, other, early]).unwrap();
        let outcome = unable(&[], &[("Adder", "Rumoca can't do this yet")]).judge(&observed);
        assert_eq!(outcome.cannot_finish.len(), 1, "{outcome:?}");
        assert_eq!(outcome.failures.len(), 2, "{outcome:?}");
        assert!(
            outcome.failures[0].starts_with("Other: stopped in Solve")
                && outcome.failures[0].contains("already over the 10 s line"),
            "{outcome:?}"
        );
        assert!(
            outcome.failures[1].starts_with("Early: ")
                && outcome.failures[1].ends_with("did not finish"),
            "{outcome:?}"
        );
    }

    #[test]
    fn a_model_unable_to_finish_that_fails_otherwise_is_judged_as_any_model() {
        let failed = CompileTiming {
            phase_reached: "Flatten".to_string(),
            ..timing("Adder", Some(30.0), None)
        };
        let observed = observe(&[failed]).unwrap();
        assert!(
            matches!(observed[0].ended, Some(Ending::Failed(_))),
            "{observed:?}"
        );
        let outcome = unable(&[], &[("Adder", "Rumoca can't do this yet")]).judge(&observed);
        assert!(outcome.cannot_finish.is_empty(), "{outcome:?}");
        assert_eq!(outcome.failures.len(), 1, "{outcome:?}");
        assert!(
            outcome.failures[0].contains("already over the 10 s line"),
            "{outcome:?}"
        );
    }

    #[test]
    fn an_unable_to_finish_entry_needs_a_reason_one_list_and_a_known_model() {
        assert!(
            unable(&[], &[("Adder", "Rumoca can't do this yet")])
                .validate()
                .is_ok()
        );
        let empty = unable(&[], &[("Adder", " ")]).validate().unwrap_err();
        assert!(
            empty.contains("Adder is listed as unable to finish with no reason"),
            "{empty}"
        );
        let both = unable(&[("Adder", 17.2)], &[("Adder", "Rumoca can't do this yet")])
            .validate()
            .unwrap_err();
        assert!(
            both.contains("Adder is listed both with a time and as unable to finish"),
            "{both}"
        );
        let twice = r#"{"line_seconds": 10, "regression_factor": 1.5, "removable_fraction": 0.5,
            "models": {}, "cannot_finish": {"A": "why", "A": "again"}}"#;
        let error = serde_json::from_str::<CompileCeilings>(twice).unwrap_err();
        assert!(error.to_string().contains("A is listed twice"), "{error}");

        let ceilings = unable(
            &[],
            &[("M.Adder", "why"), ("M.Gone", "why"), ("Lib.Gone", "why")],
        );
        let adder = stopped(timing("M.Adder", Some(22.9), None), "Success", "Solve", 0.5);
        let observed = observe(&[adder]).unwrap();
        let unknown = ceilings.unknown_cannot_finish(&observed, |model| model.starts_with("M."));
        assert_eq!(unknown.len(), 1, "{unknown:?}");
        assert!(
            unknown[0].starts_with("M.Gone: listed as unable to finish"),
            "{unknown:?}"
        );
    }

    #[test]
    fn a_stopped_run_under_its_limit_is_never_a_pass() {
        let early = stopped(
            timing("Early", Some(4.0), None),
            "Typecheck",
            "Typecheck",
            3.0,
        );
        let listed = stopped(timing("Listed", Some(4.0), None), "Success", "Solve", 0.5);
        let observed = observe(&[early, listed]).unwrap();
        assert_eq!(observed[1].seconds, 4.5);
        let outcome = table(&[("Listed", 20.0)]).judge(&observed);
        // A stop under its limit fails as unfinished, listed or not.
        assert_eq!(outcome.failures.len(), 2, "{outcome:?}");
        assert!(
            outcome
                .failures
                .iter()
                .all(|line| line.ends_with("did not finish")),
            "{outcome:?}"
        );
        assert!(outcome.removable.is_empty(), "{outcome:?}");
        assert!(outcome.inconclusive.is_empty(), "{outcome:?}");
    }

    #[test]
    fn a_stop_while_simulating_came_after_the_first_step() {
        // SMPM_FieldWeakening on #1092: initialized, then stopped in Sim, with
        // no simulation build time recorded. IMC_YDarc: the same stop, with
        // its build time. A killed run may leave no statuses behind.
        let in_sim = |model: &str, compile: f64, build: Option<f64>| {
            stopped(timing(model, Some(compile), build), "Success", "Sim", 45.0)
        };
        let initialized = |timing: CompileTiming| CompileTiming {
            ic_status: Some("ic_ok".to_string()),
            sim_status: Some("sim_timeout".to_string()),
            ..timing
        };
        let observed = observe(&[
            initialized(in_sim("Weakening", 2.26, None)),
            in_sim("NoStatuses", 2.26, None),
            initialized(in_sim("Built", 2.0, Some(1.4))),
            initialized(in_sim("Slow", 40.0, None)),
        ])
        .unwrap();
        assert_eq!(
            observed.iter().map(|o| o.ended.clone()).collect::<Vec<_>>(),
            [
                Some(Ending::Unrecorded),
                Some(Ending::Unrecorded),
                None,
                Some(Ending::Unrecorded),
            ]
        );
        assert_eq!(observed[2].seconds, 3.4);
        let outcome = table(&[]).judge(&observed);
        assert_eq!(outcome.unjudged.len(), 2, "{outcome:?}");
        assert!(
            outcome.unjudged[0].starts_with(
                "Weakening: reached its first step with no simulation build time recorded; \
                 lower bound"
            ),
            "{outcome:?}"
        );
        // Over the line on its compile alone: provably over.
        assert_eq!(outcome.failures.len(), 1, "{outcome:?}");
        assert!(
            outcome.failures[0].starts_with("Slow: reached its first step")
                && !outcome.failures[0].contains("did not finish"),
            "{outcome:?}"
        );
    }

    #[test]
    fn the_ci_row_of_smpm_field_weakening_is_not_a_stop_before_its_first_step() {
        // r5c shard 2, msl_results.json, verbatim in the fields the ceiling reads.
        let row: CompileTiming = serde_json::from_str(
            r#"{"model_name":"Modelica.Magnetic.QuasiStatic.FundamentalWave.Examples.BasicMachines.SynchronousMachines.SMPM_FieldWeakening","phase_reached":"Success","compile_seconds":2.256118838,"sim_status":"sim_timeout","ic_status":"ic_ok","timeout_phase":"Sim","timeout_seconds":47}"#,
        )
        .unwrap();
        let observed = observe(&[row]).unwrap();
        assert_eq!(observed[0].ended, Some(Ending::Unrecorded));
        let outcome = table(&[]).judge(&observed);
        assert!(outcome.failures.is_empty(), "{outcome:?}");
        assert_eq!(outcome.unjudged.len(), 1, "{outcome:?}");
    }

    #[test]
    fn a_run_that_failed_before_its_first_step_is_never_a_pass_either() {
        let failed = |model: &str, seconds: f64| CompileTiming {
            phase_reached: "Typecheck".to_string(),
            ..timing(model, Some(seconds), None)
        };
        let observed = observe(&[failed("Quick", 4.0), failed("Slow", 40.0)]).unwrap();
        let outcome = table(&[]).judge(&observed);
        assert_eq!(outcome.failures.len(), 1, "{outcome:?}");
        assert!(
            outcome.failures[0].starts_with("Slow: failed in Typecheck after at least 40.00 s"),
            "{outcome:?}"
        );
        assert!(outcome.inconclusive.is_empty(), "{outcome:?}");
        assert_eq!(outcome.unjudged.len(), 1, "{outcome:?}");
        assert!(
            outcome.unjudged[0].starts_with("Quick: failed in Typecheck before its first step"),
            "{outcome:?}"
        );
    }

    #[test]
    fn a_run_with_no_time_is_listed_apart_and_never_counted_as_judged() {
        let errored = CompileTiming {
            ic_status: Some("ic_solver_fail".to_string()),
            sim_status: Some("sim_solver_fail".to_string()),
            ..timing("Errored", Some(1.0), Some(2.0))
        };
        let observed = observe(&[errored, timing("Fine", Some(1.0), Some(2.0))]).unwrap();
        let ceilings = table(&[]);
        let outcome = ceilings.judge(&observed);
        assert!(outcome.failures.is_empty(), "{outcome:?}");
        assert!(outcome.inconclusive.is_empty(), "{outcome:?}");
        assert!(outcome.removable.is_empty(), "{outcome:?}");
        assert_eq!(outcome.unjudged.len(), 1, "{outcome:?}");
        let report = outcome.report(&ceilings, observed.len());
        assert!(
            report[0].starts_with("MSL compile ceiling: 1 models judged")
                && report[0].ends_with(
                    "1 with no time (failed before their first step, or no build time recorded)"
                ),
            "{report:?}"
        );
        assert_eq!(report.len(), 2, "{report:?}");
        assert!(
            report[1].starts_with("MSL compile ceiling no time: Errored: failed to initialize"),
            "{report:?}"
        );
    }

    #[test]
    fn a_run_that_errors_after_compiling_has_only_a_lower_bound() {
        // The worker records a build time on every simulation error path.
        let errored = |model: &str, ic_status: Option<&str>| CompileTiming {
            ic_status: ic_status.map(str::to_string),
            sim_status: Some("sim_solver_fail".to_string()),
            ..timing(model, Some(1.0), Some(2.0))
        };
        let observed = observe(&[
            errored("InitFails", Some("ic_solver_fail")),
            errored("SolveFails", None),
            CompileTiming {
                compile_seconds: Some(9.0),
                ..errored("SlowInitFails", Some("ic_solver_fail"))
            },
            // A build time with no status: the attempt did not finish.
            CompileTiming {
                ic_status: None,
                sim_status: None,
                ..timing("Unfinished", Some(1.0), Some(2.0))
            },
        ])
        .unwrap();
        assert_eq!(
            observed.iter().map(|o| o.ended.clone()).collect::<Vec<_>>(),
            [
                Some(Ending::Failed("to initialize".to_string())),
                Some(Ending::Failed("to build its simulation".to_string())),
                Some(Ending::Failed("to initialize".to_string())),
                Some(Ending::Failed("to build its simulation".to_string())),
            ]
        );
        let outcome = table(&[]).judge(&observed);
        // 3 s under the line: not within, and not judged on time.
        assert_eq!(outcome.unjudged.len(), 3, "{outcome:?}");
        // 11 s, at least: provably over the line.
        assert_eq!(outcome.failures.len(), 1, "{outcome:?}");
        assert!(
            outcome.failures[0]
                .starts_with("SlowInitFails: failed to initialize after at least 11.00 s"),
            "{outcome:?}"
        );
    }

    #[test]
    fn a_compiled_model_under_its_ceiling_passes_and_over_it_fails() {
        let observed = observe(&[
            timing("Under", Some(20.0), Some(9.0)),
            timing("Over", Some(20.0), Some(11.0)),
        ])
        .unwrap();
        let outcome = table(&[("Under", 20.0), ("Over", 20.0)]).judge(&observed);
        assert_eq!(outcome.failures.len(), 1, "{outcome:?}");
        assert!(outcome.failures[0].starts_with("Over: "), "{outcome:?}");
        assert!(outcome.inconclusive.is_empty(), "{outcome:?}");
    }

    #[test]
    fn an_unknown_phase_or_a_build_stop_without_its_budget_is_refused() {
        let renamed = CompileTiming {
            phase_reached: "Lowering".to_string(),
            ..timing("Renamed", Some(3.0), None)
        };
        assert_eq!(
            observe(&[renamed]).unwrap_err(),
            "Renamed: unknown compile phase `Lowering`"
        );
        let unbudgeted = CompileTiming {
            timeout_seconds: None,
            ..stopped(
                timing("Unbudgeted", Some(3.0), None),
                "Success",
                "SimBuild",
                1.0,
            )
        };
        assert_eq!(
            observe(&[unbudgeted]).unwrap_err(),
            "Unbudgeted: stopped in SimBuild with no budget recorded"
        );
    }

    #[test]
    fn a_ceiling_is_never_recorded_from_a_stopped_run() {
        let observed = observe(&[
            stopped(
                timing("Stopped", Some(34.48), None),
                "Flatten",
                "Flatten",
                20.0,
            ),
            timing("Slow", Some(12.0), Some(3.0)),
        ])
        .unwrap();
        let recorded = table(&[]).recorded_from(&observed);
        assert_eq!(
            recorded.models,
            BTreeMap::from([("Slow".to_string(), 15.0)])
        );
    }

    #[test]
    fn an_unlisted_model_over_the_line_fails_after_normalizing() {
        let outcome = table(&[]).judge(&[seen("A", 11.0, 1.0), seen("B", 11.0, 1.2)]);
        assert_eq!(outcome.failures.len(), 1, "{outcome:?}");
        assert!(outcome.failures[0].starts_with("A: "), "{outcome:?}");
    }

    #[test]
    fn a_listed_model_fails_only_beyond_its_ceiling() {
        let ceilings = table(&[("A", 20.0)]);
        assert!(ceilings.judge(&[seen("A", 29.0, 1.0)]).failures.is_empty());
        let outcome = ceilings.judge(&[seen("A", 31.0, 1.0)]);
        assert!(
            outcome.failures[0].contains("exceeds its ceiling 30.00 s"),
            "{outcome:?}"
        );
    }

    #[test]
    fn a_listed_model_within_half_the_line_is_a_warning_not_a_failure() {
        let outcome = table(&[("A", 20.0)]).judge(&[seen("A", 5.0, 1.0)]);
        assert!(outcome.failures.is_empty(), "{outcome:?}");
        assert_eq!(outcome.removable.len(), 1, "{outcome:?}");
        assert!(outcome.removable[0].contains("can come out"), "{outcome:?}");
    }

    #[test]
    fn a_listed_model_just_under_the_line_is_within() {
        let outcome = table(&[("A", 20.0)]).judge(&[seen("A", 9.0, 1.0), seen("A", 5.01, 1.0)]);
        assert!(outcome.failures.is_empty(), "{outcome:?}");
        assert!(outcome.removable.is_empty(), "{outcome:?}");
    }

    #[test]
    fn a_slow_trusted_runner_is_normalized_not_skipped() {
        let outcome = table(&[]).judge(&[seen("Slow", 18.0, 1.8), seen("Slower", 19.0, 1.8)]);
        assert_eq!(outcome.failures.len(), 1, "{outcome:?}");
        assert!(outcome.failures[0].starts_with("Slower: "), "{outcome:?}");
        assert!(outcome.inconclusive.is_empty(), "{outcome:?}");
    }

    #[test]
    fn without_a_gauge_only_a_compile_over_any_trusted_runner_fails() {
        let untrusted = |model: &str, seconds: f64| CompileObservation {
            model: model.to_string(),
            seconds,
            speed: Err("shard 3 has no fresh calibration".to_string()),
            ended: None,
        };
        let outcome = table(&[]).judge(&[untrusted("Maybe", 25.0), untrusted("MicroDuck", 480.0)]);
        assert_eq!(outcome.inconclusive.len(), 1, "{outcome:?}");
        assert!(
            outcome.inconclusive[0].starts_with("Maybe: "),
            "{outcome:?}"
        );
        assert_eq!(outcome.failures.len(), 1, "{outcome:?}");
        assert!(
            outcome.failures[0].starts_with("MicroDuck: "),
            "{outcome:?}"
        );
    }

    #[test]
    fn a_table_that_would_pass_by_construction_is_refused() {
        assert!(table(&[("A", 9.0)]).validate().is_err());
        assert!(
            CompileCeilings {
                regression_factor: 0.5,
                ..table(&[])
            }
            .validate()
            .is_err()
        );
        for removable_fraction in [0.0, 1.5, f64::NAN] {
            assert!(
                CompileCeilings {
                    removable_fraction,
                    ..table(&[])
                }
                .validate()
                .is_err()
            );
        }
        assert!(table(&[("A", 20.0)]).validate().is_ok());
    }
}
