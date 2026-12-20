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

use serde::de::{Deserializer, Error as _, MapAccess, Visitor};
use serde::{Deserialize, Serialize};
use std::collections::BTreeMap;
use std::fmt;
use std::path::Path;

use crate::speed::{SPEED_BOUNDS, SpeedGauge};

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
}

/// One model's measured source-to-first-step time and its runner's speed.
#[derive(Debug, Clone, PartialEq)]
pub struct CompileObservation {
    pub model: String,
    pub seconds: f64,
    pub speed: Result<f64, String>,
}

/// One model's timings as an MSL run records them (`model_results`): the
/// front end through the DAE, and the simulation build when it ran.
#[derive(Debug, Clone, Deserialize)]
pub struct CompileTiming {
    pub model_name: String,
    pub compile_seconds: Option<f64>,
    pub sim_build_seconds: Option<f64>,
}

/// Each measured model's source-to-first-step time and its shard's speed.
pub fn compile_observations(
    timings: &[CompileTiming],
    gauge: Result<&SpeedGauge, &str>,
    shards: &BTreeMap<String, u32>,
) -> Vec<CompileObservation> {
    timings
        .iter()
        .filter_map(|timing| {
            let compile = timing.compile_seconds?;
            let seconds = compile + timing.sim_build_seconds.unwrap_or(0.0);
            let speed = match (gauge, shards.get(&timing.model_name)) {
                (Err(why), _) => Err(why.to_string()),
                (Ok(_), None) => Err("no shard recorded for this model".to_string()),
                (Ok(gauge), Some(&shard)) => gauge.speed_for(&timing.model_name, shard),
            };
            Some(CompileObservation {
                model: timing.model_name.clone(),
                seconds,
                speed,
            })
        })
        .collect()
}

/// The gate's reasons to fail, and the models it could not judge.
#[derive(Debug, Default, PartialEq)]
pub struct CompileCeilingOutcome {
    pub failures: Vec<String>,
    pub inconclusive: Vec<String>,
    /// Listed models within the removable fraction of the line: warnings.
    pub removable: Vec<String>,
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
        match self
            .models
            .iter()
            .find(|(_, seconds)| !(seconds.is_finite() && **seconds > self.line_seconds))
        {
            Some((model, seconds)) => Err(format!(
                "{model} is listed at {seconds} s, not above the {} s line: remove it",
                self.line_seconds
            )),
            None => Ok(()),
        }
    }

    /// The table this run's observations would record: every judged model
    /// over the line at its normalized time, with this table's line and factor.
    /// Used once to seed the list, and to show what a run would hold.
    #[must_use]
    pub fn recorded_from(&self, observations: &[CompileObservation]) -> Self {
        let models = observations
            .iter()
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
                Verdict::Removable(reason) => outcome.removable.push(reason),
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
}

/// One model's standing against the table.
enum Verdict {
    Within,
    Fails(String),
    Inconclusive(String),
    /// Listed, and far enough under the line that its entry can come out.
    Removable(String),
}

/// The `models` map, refusing a model named twice: JSON allows a repeated
/// key, and a map would keep only its last value.
fn models_listed_once<'de, D: Deserializer<'de>>(
    deserializer: D,
) -> Result<BTreeMap<String, f64>, D::Error> {
    deserializer.deserialize_map(ListedOnce)
}

struct ListedOnce;

impl<'de> Visitor<'de> for ListedOnce {
    type Value = BTreeMap<String, f64>;

    fn expecting(&self, formatter: &mut fmt::Formatter) -> fmt::Result {
        formatter.write_str("a map from model names to seconds")
    }

    fn visit_map<M: MapAccess<'de>>(self, mut map: M) -> Result<Self::Value, M::Error> {
        let mut models = BTreeMap::new();
        while let Some((model, seconds)) = map.next_entry::<String, f64>()? {
            if models.insert(model.clone(), seconds).is_some() {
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
        use crate::speed::{CALIBRATION_MODELS, OmcTiming};
        let timings: Vec<_> = CALIBRATION_MODELS
            .iter()
            .map(|model| OmcTiming {
                shard: 1,
                model: (*model).to_string(),
                wall_seconds: 6.0,
                fresh: true,
            })
            .collect();
        let references = CALIBRATION_MODELS
            .iter()
            .map(|model| ((*model).to_string(), 3.0))
            .collect();
        SpeedGauge::new(&timings, &references)
    }

    fn timing(model: &str, compile: Option<f64>, sim_build: Option<f64>) -> CompileTiming {
        CompileTiming {
            model_name: model.to_string(),
            compile_seconds: compile,
            sim_build_seconds: sim_build,
        }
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
        let observed = compile_observations(&timings, Ok(&gauge), &shards);
        let observation =
            |model: &str, seconds: f64, speed: Result<f64, &str>| CompileObservation {
                model: model.to_string(),
                seconds,
                speed: speed.map_err(str::to_string),
            };
        assert_eq!(
            observed,
            [
                observation("Built", 6.0, Ok(2.0)),
                observation("FrontEndOnly", 3.0, Ok(2.0)),
                observation("Stray", 2.0, Err("no shard recorded for this model")),
            ]
        );

        let untrusted = compile_observations(&timings, Err("no frame"), &shards);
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
        }
    }

    fn seen(model: &str, seconds: f64, speed: f64) -> CompileObservation {
        CompileObservation {
            model: model.to_string(),
            seconds,
            speed: Ok(speed),
        }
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
