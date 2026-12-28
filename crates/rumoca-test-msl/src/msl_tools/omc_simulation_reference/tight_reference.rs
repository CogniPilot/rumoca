//! The OMC reference simulated again at a tighter tolerance, for the models
//! whose reference has an excursion: a run outside the flat bulk of a channel
//! whose robust statistics see no scale.
//!
//! The comparator needs it to tell an event (a property of the model, which
//! survives a tighter tolerance) from OMC's own integration noise (which
//! shrinks or vanishes); see `rumoca_sim::sim_trace_compare`'s `excursion`
//! module. Only flagged models are simulated again, with the same horizon and
//! output grid and only the tolerance changed, in a pass of their own after
//! every timed run of the shard has finished: no rerun overlaps a timed run,
//! and none is counted in the speed report.
//!
//! The tight reference is part of the model's declared OMC reference: a trace
//! artifact beside the normal one, named in the model's entry with the
//! tolerance it was simulated at ([`ReferenceTrace`]). Whether a model is
//! flagged is read from its declared normal trace, so a reference restored
//! from a cache is flagged exactly like a fresh one, and the declaration
//! travels with every other OMC artifact. A flagged model without a usable
//! declaration is not scored: the comparator reports it as a missing reference
//! rather than score its excursion without the evidence the rule requires.

use super::omc_session::OutputFormat;
use super::reference_rerun::{self, Purpose, Request};
use super::trace_store::{self, TraceStore};
use super::{Args, MslPaths, SimModelResult};
use anyhow::Result;
use serde_json::Value;
use std::collections::BTreeMap;
use std::path::PathBuf;

/// How many times tighter than the model's own the tight reference's tolerance is.
///
/// Measured on the two models this rule exists for: at a hundredth of the
/// tolerance `SpeedControlledDCPM`'s 19.6 V saturation is reproduced exactly,
/// while every noise run on `RoomCO2WithControls` vanishes or shrinks to at
/// most 0.26 of its amplitude.
pub(super) const TIGHT_TOLERANCE_DIVISOR: f64 = 100.0;

pub(super) fn tight_tolerance(result: &SimModelResult) -> Option<f64> {
    Some(result.comparison_tolerance()? / TIGHT_TOLERANCE_DIVISOR)
}

pub(super) fn tight_request(result: &SimModelResult) -> Option<Request> {
    Request::tighter(
        result.reference_settings()?,
        tight_tolerance(result)?,
        result.rerun_control(),
    )
}

/// Whether `reference`, a model's declared normal trace, needs a tight
/// reference: it has an excursion channel.
fn needs_tight_reference(reference: &TraceStore) -> Result<bool, String> {
    trace_store::stored_reference_has_excursion(reference, trace_store::BATCH_BYTES)
        .map_err(|error| format!("failed to read the reference for excursions: {error:#}"))
}

/// The declared tight trace of `result` when it is usable: a trace at the
/// tolerance this rule requires for the model's normal run, whose file exists.
pub(super) fn declared_tight_trace(
    paths: &MslPaths,
    result: &SimModelResult,
) -> Result<PathBuf, String> {
    let expected =
        tight_tolerance(result).ok_or("the reference reported no tolerance to tighten")?;
    let declared = result
        .tight_reference
        .as_ref()
        .ok_or("no tight reference is declared")?;
    if let Some(selected) = &result.comparison_reference
        && result.requires_confirmation()
    {
        return declared.profile_path(
            paths,
            Purpose::Tight,
            &selected.target.model_name,
            expected,
            result.rerun_control(),
        );
    }
    declared.path(paths, expected)
}

/// The tight rerun's options for a model that needs one: a successful normal
/// run that reported its tolerance, whose declared normal trace has an
/// excursion channel, that declares no usable tight reference yet, and whose
/// rerun was not already attempted in this CI run (`current`).
fn tight_rerun_options(
    paths: &MslPaths,
    model: &str,
    result: &SimModelResult,
    current: &Value,
    audit: bool,
) -> Option<Request> {
    if result.check_comparison_source(model).is_err() {
        return None;
    }
    if result
        .tight_reference
        .as_ref()
        .is_some_and(|prior| prior.attempted(current))
    {
        println!("OMC tight reference for {model} was already attempted in this run; not retried");
        return None;
    }
    let options = tight_request(result)?;
    let trace_path = result.comparison_path(paths, model).ok()?;
    if declared_tight_trace(paths, result).is_ok() {
        return None;
    }
    if (audit || result.requires_confirmation()) && options.output_format() == OutputFormat::Csv {
        return Some(options);
    }
    let candidate = TraceStore::from_trace_json(&trace_path, &trace_store::spill_dir(paths))
        .map_err(|error| format!("{error:#}"))
        .and_then(|reference| {
            Ok((audit || needs_tight_reference(&reference)?).then_some(reference.names))
        });
    match candidate {
        Ok(Some(names)) if options.output_format() == OutputFormat::Mat => {
            Some(options.with_channels(names))
        }
        Ok(Some(_)) => Some(options),
        Ok(None) => None,
        Err(error) => {
            println!("OMC tight reference flagging skipped for {model}: {error}");
            None
        }
    }
}

/// The flagged models and their tight rerun options. A model whose comparison
/// a typed exception decides needs no rerun for scoring. The explicit
/// convergence audit also checks selected references on those models,
/// without admitting them to scoring.
fn tight_rerun_candidates(
    paths: &MslPaths,
    results: &BTreeMap<String, SimModelResult>,
    excepted: &BTreeMap<String, String>,
    current: &Value,
    audit: bool,
) -> BTreeMap<String, Request> {
    results
        .iter()
        .filter_map(|(model, result)| {
            let investigate = audit && result.comparison_reference.is_some();
            if !investigate && excepted.contains_key(model) {
                return None;
            }
            let options = tight_rerun_options(paths, model, result, current, investigate)?;
            Some((model.clone(), options))
        })
        .collect()
}

pub(super) fn simulate_tight_references(
    args: &Args,
    workers: usize,
    paths: &MslPaths,
    results: &mut BTreeMap<String, SimModelResult>,
    excepted: &BTreeMap<String, String>,
) -> Result<()> {
    let run = super::output::run_provenance();
    let options = tight_rerun_candidates(
        paths,
        results,
        excepted,
        &run,
        args.reference_policy.audit_reference_tolerances,
    );
    for (model, reference) in
        reference_rerun::simulate(args, workers, paths, Purpose::Tight, options)?
    {
        if let Some(result) = results.get_mut(&model) {
            result.tight_reference = Some(reference);
        }
    }
    Ok(())
}

/// The tight reference the comparator scores `model` with: none when its
/// declared normal trace `reference` has no excursion channel, the declared
/// tight trace when it has one, or why that evidence is missing.
pub(super) fn required_tight_reference(
    paths: &MslPaths,
    result: &SimModelResult,
    reference: &TraceStore,
) -> Result<Option<TraceStore>, String> {
    let required = result.requires_confirmation();
    if !required && !needs_tight_reference(reference)? {
        return Ok(None);
    }
    let reason = if required {
        "the replacement must be confirmed"
    } else {
        "the reference has an excursion channel"
    };
    let path = declared_tight_trace(paths, result).map_err(|why| format!("{reason} but {why}"))?;
    TraceStore::from_trace_json(&path, &trace_store::spill_dir(paths))
        .map(Some)
        .map_err(|error| format!("failed to load the declared tight reference: {error:#}"))
}

#[cfg(test)]
mod tests {
    use super::super::omc_session::OmcSimSettings;
    use super::super::reference_rerun::ReferenceTrace;
    use super::super::write_pretty_json;
    use super::*;
    use rumoca_sim::sim_trace_compare::SimTrace;

    fn paths_in(root: &std::path::Path) -> MslPaths {
        let results_dir = root.join("results");
        MslPaths {
            repo_root: root.to_path_buf(),
            msl_dir: root.join("msl"),
            results_dir: results_dir.clone(),
            flat_dir: results_dir.join("omc_flat"),
            work_dir: results_dir.join("omc_work"),
            sim_work_dir: results_dir.join("omc_sim_work"),
            omc_trace_dir: results_dir.join("sim_traces/omc"),
            rumoca_trace_dir: results_dir.join("sim_traces/rumoca"),
        }
    }

    /// A trace on [0, 1] whose channel `u` is flat zero, or flat with a
    /// 31-sample event when `event` is set.
    fn trace(event: bool) -> SimTrace {
        let times = (0..=1000)
            .map(|i| f64::from(i) / 1000.0)
            .collect::<Vec<_>>();
        let u = (0..=1000)
            .map(|i| {
                Some(if event && (500..=530).contains(&i) {
                    20.0
                } else {
                    0.0
                })
            })
            .collect();
        SimTrace {
            required_channels: Vec::new(),
            experiment: None,
            model_name: None,
            times,
            names: vec!["u".to_string()],
            data: vec![u],
            variable_meta: None,
            certification_profile: None,
            termination: None,
        }
    }

    /// A successful entry as the OMC cache restores it: a declared normal
    /// trace, a reported tolerance of 1e-6, and no result file.
    fn cached_entry(paths: &MslPaths, model: &str, event: bool) -> SimModelResult {
        let relative = format!("sim_traces/omc/{model}.json");
        write_pretty_json(&paths.results_dir.join(&relative), &trace(event)).expect("write trace");
        SimModelResult {
            status: "success".to_string(),
            trace_file: Some(relative),
            omc_settings: Some(OmcSimSettings {
                tolerance: Some(1e-6),
                start_time: Some(0.0),
                stop_time: Some(1.0),
                number_of_intervals: Some(2),
                ..OmcSimSettings::default()
            }),
            ..super::super::empty_omc_result()
        }
    }

    /// Declare `model`'s tight trace at `tolerance`, writing it when `write`.
    fn declare(
        paths: &MslPaths,
        entry: &mut SimModelResult,
        model: &str,
        tolerance: f64,
        write: bool,
    ) {
        let relative = Purpose::Tight.relative(model, tolerance, None);
        if write {
            write_pretty_json(&paths.results_dir.join(&relative), &trace(true))
                .expect("write tight trace");
        }
        entry.tight_reference = Some(ReferenceTrace::Trace {
            diagnostics: None,
            file: relative.to_string_lossy().into_owned(),
            tolerance,
        });
    }

    /// The regression: a reference restored from the OMC cache has no result
    /// file, and its excursion must still be flagged for a tight rerun.
    #[test]
    fn a_cached_reference_is_flagged_from_its_declared_trace() {
        let temp = tempfile::tempdir().expect("tempdir");
        let paths = paths_in(temp.path());
        let event = cached_entry(&paths, "Event", true);
        assert!(event.result_file.is_none());
        assert!(tight_rerun_options(&paths, "Event", &event, &Value::Null, false).is_some());
        assert!(
            tight_rerun_options(
                &paths,
                "Flat",
                &cached_entry(&paths, "Flat", false),
                &Value::Null,
                false
            )
            .is_none()
        );
        let failed = SimModelResult {
            status: "error".to_string(),
            ..cached_entry(&paths, "Failed", true)
        };
        assert!(tight_rerun_options(&paths, "Failed", &failed, &Value::Null, false).is_none());
    }

    /// A model whose comparison a typed exception decides gets no tight rerun,
    /// even when its reference has an excursion; a flagged model without one
    /// still gets its rerun.
    #[test]
    fn an_excepted_model_gets_no_tight_rerun_and_a_flagged_one_still_does() {
        let temp = tempfile::tempdir().expect("tempdir");
        let paths = paths_in(temp.path());
        let results = BTreeMap::from([
            (
                "Excepted".to_string(),
                cached_entry(&paths, "Excepted", true),
            ),
            ("Flagged".to_string(), cached_entry(&paths, "Flagged", true)),
            ("Flat".to_string(), cached_entry(&paths, "Flat", false)),
        ]);
        let excepted = BTreeMap::from([("Excepted".to_string(), "reference_failure".to_string())]);
        let candidates = tight_rerun_candidates(&paths, &results, &excepted, &Value::Null, false);
        assert_eq!(
            candidates.keys().collect::<Vec<_>>(),
            vec![&"Flagged".to_string()]
        );
        // Without the exception, the same reference is flagged.
        let candidates =
            tight_rerun_candidates(&paths, &results, &BTreeMap::new(), &Value::Null, false);
        let mut flagged = candidates.keys().collect::<Vec<_>>();
        flagged.sort();
        assert_eq!(flagged, vec!["Excepted", "Flagged"]);
    }

    /// Only a declaration at the required tolerance whose trace exists is
    /// reused; any other leaves the model flagged for a rerun.
    #[test]
    fn only_a_usable_declared_tight_reference_is_reused() {
        let temp = tempfile::tempdir().expect("tempdir");
        let paths = paths_in(temp.path());
        let mut entry = cached_entry(&paths, "Event", true);
        declare(&paths, &mut entry, "Event", 1e-8, true);
        assert!(tight_rerun_options(&paths, "Event", &entry, &Value::Null, false).is_none());

        let mut other_tolerance = entry.clone();
        declare(&paths, &mut other_tolerance, "Event", 1e-7, false);
        assert!(
            tight_rerun_options(&paths, "Event", &other_tolerance, &Value::Null, false).is_some()
        );

        let mut missing_file = cached_entry(&paths, "Gone", true);
        declare(&paths, &mut missing_file, "Gone", 1e-8, false);
        assert!(tight_rerun_options(&paths, "Gone", &missing_file, &Value::Null, false).is_some());

        let unavailable = SimModelResult {
            tight_reference: Some(ReferenceTrace::Unavailable {
                reason: "timed out".to_string(),
                attempted_in: Value::Null,
            }),
            ..entry.clone()
        };
        assert!(tight_rerun_options(&paths, "Event", &unavailable, &Value::Null, false).is_some());
    }

    /// A tight rerun that produced no reference is not attempted again in the
    /// same CI run, attempt and runner; in another run, or outside CI, it is.
    #[test]
    fn an_unavailable_tight_reference_is_not_retried_in_the_same_run() {
        let temp = tempfile::tempdir().expect("tempdir");
        let paths = paths_in(temp.path());
        let here = serde_json::json!({ "run_id": "7", "run_attempt": "1", "runner": "r" });
        let attempted = SimModelResult {
            tight_reference: Some(ReferenceTrace::Unavailable {
                reason: "Timeout".to_string(),
                attempted_in: here.clone(),
            }),
            ..cached_entry(&paths, "Event", true)
        };
        assert!(tight_rerun_options(&paths, "Event", &attempted, &here, false).is_none());
        let elsewhere = serde_json::json!({ "run_id": "8", "run_attempt": "1", "runner": "r" });
        assert!(tight_rerun_options(&paths, "Event", &attempted, &elsewhere, false).is_some());
        assert!(tight_rerun_options(&paths, "Event", &attempted, &Value::Null, false).is_some());
    }

    /// A flagged reference is scored with its declared tight trace, and
    /// without one it is not scored at all; an unflagged one needs none.
    #[test]
    fn a_flagged_reference_without_its_tight_trace_is_not_scored() {
        let temp = tempfile::tempdir().expect("tempdir");
        let paths = paths_in(temp.path());
        let flat = cached_entry(&paths, "Flat", false);
        assert!(matches!(
            required_tight_reference(&paths, &flat, &stored(&paths, &trace(false))),
            Ok(None)
        ));

        let mut event = cached_entry(&paths, "Event", true);
        let missing = required_tight_reference(&paths, &event, &stored(&paths, &trace(true)))
            .err()
            .expect("a flagged reference without its tight trace is refused");
        assert!(
            missing.contains("no tight reference is declared"),
            "{missing}"
        );

        let unavailable = SimModelResult {
            tight_reference: Some(ReferenceTrace::Unavailable {
                reason: "timed out".to_string(),
                attempted_in: Value::Null,
            }),
            ..event.clone()
        };
        let why = required_tight_reference(&paths, &unavailable, &stored(&paths, &trace(true)))
            .err()
            .expect("an unavailable tight reference is refused");
        assert!(why.contains("timed out"), "{why}");

        declare(&paths, &mut event, "Event", 1e-8, true);
        let tight = required_tight_reference(&paths, &event, &stored(&paths, &trace(true)))
            .expect("a declared tight trace loads")
            .expect("a flagged reference has one");
        assert_eq!(
            tight.project(&tight.names).expect("read tight").data,
            trace(true).data
        );
    }

    /// `trace` as the store a run reads it through.
    fn stored(paths: &MslPaths, trace: &SimTrace) -> TraceStore {
        let path = paths.results_dir.join("stored-reference.json");
        write_pretty_json(&path, trace).expect("write reference");
        TraceStore::from_trace_json(&path, &trace_store::spill_dir(paths)).expect("store reference")
    }

    #[test]
    fn the_tight_pass_declares_an_outcome_for_every_flagged_model() {
        let temp = tempfile::tempdir().expect("tempdir");
        let paths = super::super::test_support::unspawnable_paths(temp.path());
        let mut results = BTreeMap::from([
            ("Event".to_string(), cached_entry(&paths, "Event", true)),
            ("Flat".to_string(), cached_entry(&paths, "Flat", false)),
        ]);
        simulate_tight_references(
            &super::super::test_support::test_args(),
            1,
            &paths,
            &mut results,
            &BTreeMap::new(),
        )
        .expect("tight pass");
        assert!(
            matches!(
                &results["Event"].tight_reference,
                Some(ReferenceTrace::Unavailable { reason, .. })
                    if reason.starts_with("omc session spawn failed")
            ),
            "{:?}",
            results["Event"].tight_reference
        );
        assert_eq!(results["Flat"].tight_reference, None);
    }

    /// A model's declared tight trace is read from its entry's serialized
    /// declaration wherever OMC artifacts are stored or restored.
    #[test]
    fn a_serialized_declaration_names_its_tight_trace() {
        let entry = |reference: ReferenceTrace| serde_json::json!({ "tight_reference": serde_json::to_value(reference).unwrap() });
        let trace = entry(ReferenceTrace::Trace {
            diagnostics: None,
            file: "sim_traces/omc/M.tight.json".to_string(),
            tolerance: 1e-8,
        });
        assert_eq!(
            super::super::super::common::declared_rerun_files(&trace).next(),
            Some("sim_traces/omc/M.tight.json")
        );
        let unavailable = entry(ReferenceTrace::Unavailable {
            reason: "timed out".to_string(),
            attempted_in: Value::Null,
        });
        assert_eq!(
            super::super::super::common::declared_rerun_files(&unavailable).next(),
            None
        );
        assert_eq!(
            super::super::super::common::declared_rerun_files(&serde_json::json!({})).next(),
            None
        );
    }
}
