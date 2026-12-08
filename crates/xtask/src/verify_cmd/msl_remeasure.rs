//! `verify msl-remeasure`: rule B's re-measure pass on one shard.
//!
//! A watchdog kill has no completion time for its stage, so a model the
//! watchdog killed in a stage it completed on the old side is inconclusive,
//! not a regression. This pass re-runs each such model on the same runner,
//! with only the killed stage's budget raised (a Sim stage by 3x; any other
//! by the runner's speed, at least 1x and at most 3x) and every other stage
//! at its own budget, then replaces
//! the killed row with the re-measured one and records the re-measurement in
//! `msl_remeasured.json`. A stage killed again is then final. A shard whose
//! speed gauge cannot be trusted re-runs nothing: its kills stay inconclusive,
//! never re-judged on absolute time. After rows changed, the shard's
//! comparator tail runs again (`verify msl-parity --refresh-parity`).

use anyhow::{Context, Result, bail};
use clap::Args;
use rumoca_msl_quality::snapshot::{crossed_links, previous_states};
use rumoca_msl_quality::speed::{SpeedGauge, calibration_timings, frame_references};
use rumoca_msl_quality::{ModelStage, ModelStates, Remeasurement, stage_at_kill, stage_of_row};
use serde_json::{Map, Value, json};
use std::collections::BTreeMap;
use std::ffi::OsString;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

mod flushed_control;

/// The file a shard's re-measurements are recorded in.
pub(crate) const REMEASURED_FILE: &str = "msl_remeasured.json";
/// The largest factor a stage budget is raised by.
const MAX_FACTOR: f64 = 3.0;

/// Arguments of `verify msl-remeasure`.
#[derive(Debug, Args, Clone, PartialEq, Eq)]
pub(crate) struct VerifyMslRemeasureArgs {
    /// The shard's results directory (msl_results.json and its OMC reference)
    #[arg(long)]
    results_dir: PathBuf,
    /// The baseline the run is judged against: in CI the promoted asset the
    /// run fetched once, which every shard and the merge use (required there);
    /// elsewhere the default is the raw promoted asset, downloaded
    #[arg(long)]
    baseline: Option<PathBuf>,
    /// The tested-main run's msl_results.json the PR-vs-main check compares
    /// with: a stage it completed is a candidate too
    #[arg(
        long,
        conflicts_with = "tested_main_unavailable",
        requires_all = ["tested_main_sha", "tested_main_run_id"]
    )]
    tested_main_results: Option<PathBuf>,
    /// The tested-main commit those results must be from (their
    /// `git_commit`), recorded with the re-measurement
    #[arg(long, requires = "tested_main_results", value_parser = parse_commit_sha)]
    tested_main_sha: Option<String>,
    /// The CI run the tested-main results were downloaded from, recorded with
    /// the re-measurement
    #[arg(long, requires = "tested_main_results")]
    tested_main_run_id: Option<u64>,
    /// Why tested main has no results (its CI completed without a usable
    /// snapshot): candidates then come from the promoted baseline alone, and
    /// the reason is recorded
    #[arg(long, value_parser = clap::builder::NonEmptyStringValueParser::new())]
    tested_main_unavailable: Option<String>,
    /// Re-measure at most this many models; the rest stay inconclusive
    #[arg(long, default_value_t = 4)]
    max_models: usize,
    /// Start no re-measurement after this time (Unix seconds); the models left
    /// stay inconclusive and say why. CI passes the shard job's start plus the
    /// share of its hour the re-measure may use, so a slow tail is named in
    /// the record instead of being cancelled with the job.
    #[arg(long, value_name = "UNIX_SECS")]
    stop_starting_after: Option<u64>,
    /// Arguments every focused re-run of `verify msl-parity` takes (budget
    /// profile, prebuilt binaries), after `--`
    #[arg(last = true)]
    parity_args: Vec<String>,
}

/// Parse `PHASE=FACTOR` for `--raise-stage`: a phase name and a factor in
/// 1..=3.
pub(crate) fn parse_raised_stage(raw: &str) -> std::result::Result<String, String> {
    raised_stage_parts(raw).map(|_| raw.to_string())
}

pub(crate) fn raised_stage_parts(raw: &str) -> std::result::Result<(String, f64), String> {
    let (phase, factor) = raw
        .split_once('=')
        .ok_or_else(|| format!("expected PHASE=FACTOR, got {raw:?}"))?;
    let factor: f64 = factor
        .parse()
        .map_err(|error| format!("{raw:?}: factor: {error}"))?;
    if phase.is_empty() || !(1.0..=MAX_FACTOR).contains(&factor) {
        return Err(format!(
            "{raw:?}: need a phase name and a factor in 1..={MAX_FACTOR}"
        ));
    }
    Ok((phase.to_string(), factor))
}

/// The key of a shard's `msl_remeasured.json` naming, by its SHA-256, the
/// promoted asset the shard was judged against.
pub(crate) const PROMOTED_ASSET_DIGEST_KEY: &str = "promoted_baseline_sha256";

/// The SHA-256 of the file at `path`, as lowercase hex.
pub(crate) fn file_sha256(path: &Path) -> Result<String> {
    use sha2::{Digest, Sha256};
    let data = fs::read(path).with_context(|| format!("read {}", path.display()))?;
    Ok(format!("{:x}", Sha256::digest(&data)))
}

/// Refuse a merge unless every `shard-*` directory under `merge_dir` records
/// that its shard was judged against `pinned`, the promoted asset this run
/// fetched once: one run never judges against two baselines.
pub(crate) fn check_shards_used_pinned_asset(merge_dir: &Path, pinned: &Path) -> Result<()> {
    let expected = file_sha256(pinned)?;
    let mut shards = fs::read_dir(merge_dir)
        .with_context(|| format!("read {}", merge_dir.display()))?
        .map(|entry| entry.map(|entry| entry.path()))
        .collect::<std::io::Result<Vec<_>>>()?;
    shards.retain(|path| {
        path.is_dir()
            && path
                .file_name()
                .and_then(|name| name.to_str())
                .is_some_and(|name| name.starts_with("shard-"))
    });
    shards.sort();
    if shards.is_empty() {
        bail!("{}: no shard-* directories to merge", merge_dir.display());
    }
    for shard in &shards {
        let record = read_json(&shard.join(REMEASURED_FILE))?;
        let used = record
            .get(PROMOTED_ASSET_DIGEST_KEY)
            .and_then(Value::as_str);
        if used != Some(expected.as_str()) {
            bail!(
                "{} was judged against promoted asset {}, but this run pinned {}; a run judges \
                 against one baseline, so re-run the whole workflow, not one job",
                shard.display(),
                used.unwrap_or("(not recorded)"),
                expected
            );
        }
    }
    Ok(())
}

fn read_json(path: &Path) -> Result<Value> {
    let raw = fs::read(path).with_context(|| format!("read {}", path.display()))?;
    serde_json::from_slice(&raw).with_context(|| format!("parse {}", path.display()))
}

/// A model to re-measure: its killed stage and the factor to raise it by.
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct Candidate {
    pub(crate) model: String,
    pub(crate) remeasurement: Remeasurement,
}

/// The killed stage of a result row, by the worker's name for it.
fn killed_stage(row: &Value) -> Option<String> {
    if let Some(phase) = row.get("timeout_phase").and_then(Value::as_str) {
        return Some(phase.to_string());
    }
    (row.get("sim_status").and_then(Value::as_str) == Some("sim_timeout"))
        .then(|| "Sim".to_string())
}

/// Each model's stage in a run's msl_results.json rows.
pub(crate) fn row_stages(results: &Value) -> Result<BTreeMap<String, ModelStage>> {
    let rows = results
        .get("model_results")
        .and_then(Value::as_array)
        .context("msl_results.json has no model_results")?;
    rows.iter()
        .map(|row| {
            let model = row
                .get("model_name")
                .and_then(Value::as_str)
                .context("a result row has no model_name")?;
            let text = |key: &str| row.get(key).and_then(Value::as_str);
            let stage = stage_of_row(
                text("phase_reached").unwrap_or(""),
                text("ic_status"),
                text("sim_status"),
            )
            .map_err(|error| anyhow::anyhow!("{model}: {error}"))?;
            Ok((model.to_string(), stage))
        })
        .collect()
}
/// The furthest stage each model reached on either old side: the promoted
/// baseline's states (each one's
/// [`rumoca_msl_quality::ModelState::completed_stage`], so a model whose Sim
/// completed only on its re-measurement counts as simulated), and the
/// tested-main run the PR-vs-main check compares with. A kill is re-measured
/// when either completed its stage, so both checks judge the same re-measured
/// evidence.
/// evidence.
pub(crate) fn old_side_stages(
    baseline: &ModelStates,
    tested_main: Option<&BTreeMap<String, ModelStage>>,
) -> BTreeMap<String, ModelStage> {
    let mut stages = baseline
        .iter()
        .map(|(model, state)| (model.clone(), state.completed_stage()))
        .collect::<BTreeMap<_, _>>();
    for (model, stage) in tested_main.into_iter().flatten() {
        let entry = stages.entry(model.clone()).or_insert(*stage);
        *entry = (*entry).max(*stage);
    }
    stages
}

/// The models to re-measure, and the kills that cannot be (with why). A
/// candidate is killed in a stage an old side completed. A Sim kill is
/// raised by the cap (3x) whatever the runner's speed, so a second kill
/// means the model does not complete in three times its budget; any other
/// stage's factor is the shard's speed clamped to 1..=3. With no stored
/// frame (the first crossing, whose frame is set only at the merge) every
/// factor is the cap.
pub(crate) fn candidates(
    results: &Value,
    old: &BTreeMap<String, ModelStage>,
    gauge: Option<&Result<SpeedGauge, String>>,
) -> (Vec<Candidate>, Vec<String>) {
    let mut chosen = Vec::new();
    let mut skipped = Vec::new();
    let rows = results.get("model_results").and_then(Value::as_array);
    for row in rows.into_iter().flatten() {
        let (Some(model), Some(stage)) = (
            row.get("model_name").and_then(Value::as_str),
            killed_stage(row),
        ) else {
            continue;
        };
        let (Some(reached), Some(previous)) = (stage_at_kill(&stage), old.get(model)) else {
            continue;
        };
        if *previous <= reached {
            continue;
        }
        let (factor, speed) = match gauge {
            None => (MAX_FACTOR, None),
            Some(Ok(gauge)) => match gauge.speed_for(model, 0) {
                // Whether a Sim stage completes at all is asked at the cap on
                // every runner: a model's run-to-run spread can exceed what
                // the gauge corrects, and its speed is judged elsewhere.
                Ok(speed) if reached == ModelStage::Initialized => (MAX_FACTOR, Some(speed)),
                Ok(speed) => (speed.clamp(1.0, MAX_FACTOR), Some(speed)),
                Err(why) => {
                    skipped.push(format!("{model}: {why}; re-run the shard job"));
                    continue;
                }
            },
            Some(Err(why)) => {
                skipped.push(format!("{model}: {why}; re-run the shard job"));
                continue;
            }
        };
        chosen.push(Candidate {
            model: model.to_string(),
            remeasurement: Remeasurement {
                stage,
                factor,
                speed,
                control: None,
                control_missing: None,
            },
        });
    }
    chosen.sort_by(|a, b| a.model.cmp(&b.model));
    (chosen, skipped)
}

/// Replace `model`'s row in `results` with `row`.
fn replace_row(results: &mut Value, model: &str, row: Value) -> Result<()> {
    let rows = results
        .get_mut("model_results")
        .and_then(Value::as_array_mut)
        .context("msl_results.json has no model_results")?;
    let slot = rows
        .iter_mut()
        .find(|existing| existing.get("model_name").and_then(Value::as_str) == Some(model))
        .with_context(|| format!("{model} is not in the shard's results"))?;
    *slot = row;
    Ok(())
}

/// Re-run `candidate` alone into `dir`, and return its result row with the
/// rumoca trace copied into the shard, or why it produced none.
/// `focused_parity` runs the given `xtask` arguments (a focused
/// `verify msl-parity`) and says how the run exited.
/// Why the `index`th chosen re-measurement is not started at `now`: over the
/// cap, or past the time after which none starts.
fn not_started(
    index: usize,
    max_models: usize,
    stop_starting_after: Option<u64>,
    now: u64,
) -> Option<String> {
    if index >= max_models {
        return Some(format!("over the cap of {max_models} re-measurements"));
    }
    match stop_starting_after {
        Some(deadline) if now > deadline => Some(format!(
            "past the shard's re-measure deadline by {} s",
            now - deadline
        )),
        _ => None,
    }
}

fn remeasure_one(
    candidate: &Candidate,
    dir: &Path,
    shard_dir: &Path,
    parity_args: &[String],
    focused_parity: &mut dyn FnMut(&[OsString]) -> Result<String>,
) -> Result<Option<Value>> {
    let Remeasurement { stage, factor, .. } = &candidate.remeasurement;
    let raised = format!("{stage}={factor}");
    let mut focused: Vec<OsString> = vec!["verify".into(), "msl-parity".into()];
    focused.extend(["--results-dir".into(), dir.as_os_str().to_owned()]);
    focused.extend(
        [
            "--sim-match-exact",
            "--sim-match",
            candidate.model.as_str(),
            "--raise-stage",
            raised.as_str(),
            "--no-remote-quality-baseline",
            "--allow-unmeasured-parity",
            "--no-omc-reference",
        ]
        .into_iter()
        .map(OsString::from),
    );
    focused.extend(parity_args.iter().map(OsString::from));
    let status = focused_parity(&focused).context("run a focused msl-parity")?;
    println!(
        "msl-remeasure: {} with {stage} x{factor:.2}: exit {status}",
        candidate.model
    );
    let path = dir.join("msl_results.json");
    if !path.is_file() {
        return Ok(None);
    }
    let results = read_json(&path)?;
    let Some(row) = results
        .get("model_results")
        .and_then(Value::as_array)
        .and_then(|rows| {
            rows.iter()
                .find(|row| row.get("model_name").and_then(Value::as_str) == Some(&candidate.model))
        })
        .cloned()
    else {
        return Ok(None);
    };
    if let Some(trace) = row.get("sim_trace_file").and_then(Value::as_str)
        && !Path::new(trace).is_absolute()
    {
        let target = shard_dir.join(trace);
        if let Some(parent) = target.parent() {
            fs::create_dir_all(parent)?;
        }
        fs::copy(dir.join(trace), &target)
            .with_context(|| format!("copy {trace} into the shard"))?;
    }
    Ok(Some(row))
}

/// A full, lowercase 40-hex-digit commit SHA.
fn parse_commit_sha(raw: &str) -> std::result::Result<String, String> {
    let hex = raw
        .bytes()
        .all(|b| b.is_ascii_digit() || (b'a'..=b'f').contains(&b));
    if raw.len() == 40 && hex {
        Ok(raw.to_string())
    } else {
        Err(format!("'{raw}' is not a full lowercase commit SHA"))
    }
}

/// Tested main's results, refused unless they are from the commit given.
fn tested_main_results(path: &Path, sha: Option<&str>) -> Result<Value> {
    let results = read_json(path)?;
    let expected = sha.context("--tested-main-results requires --tested-main-sha")?;
    let actual = results.get("git_commit").and_then(Value::as_str);
    if actual != Some(expected) {
        bail!(
            "{} is from commit {}, not tested main {expected}",
            path.display(),
            actual.unwrap_or("<none>")
        );
    }
    Ok(results)
}

/// Which old sides the candidates came from: the promoted baseline always,
/// tested main (its commit and CI run) when its results were given, and why
/// not when it had none.
fn tested_main_source(args: &VerifyMslRemeasureArgs) -> Value {
    match (&args.tested_main_results, &args.tested_main_unavailable) {
        (Some(_), _) => json!({
            "state": "results",
            "sha": args.tested_main_sha,
            "run_id": args.tested_main_run_id,
        }),
        (None, Some(reason)) => json!({ "state": "unavailable", "reason": reason }),
        (None, None) => json!({ "state": "not_given" }),
    }
}

fn remeasured_record(
    remeasured: &Map<String, Value>,
    skipped: &[String],
    args: &VerifyMslRemeasureArgs,
    promoted_digest: &str,
) -> Value {
    json!({
        "schema_version": 1,
        "models": remeasured,
        "not_remeasured": skipped,
        "tested_main": tested_main_source(args),
        PROMOTED_ASSET_DIGEST_KEY: promoted_digest,
    })
}

pub(crate) fn run(root: &Path, args: &VerifyMslRemeasureArgs) -> Result<()> {
    let source = super::msl_quality_baseline::AssetSource::live();
    let baseline_path = match &args.baseline {
        Some(path) => path.clone(),
        None if source.in_ci => bail!(
            "in CI a shard is judged against the promoted asset its run fetched once: pass it \
             with --baseline"
        ),
        None => super::msl_quality_baseline::promoted_baseline_or_offline_fallback(root, &source)?,
    };
    let baseline = read_json(&baseline_path)?;
    // The reviewed chain of this commit, from the version it reaches down to
    // the baseline's: the crossing's pinned evidence and reviewed changes.
    let reviewed = super::msl_quality_baseline::reference_boundary::reviewed_chain_snapshot()?;
    let crossed = crossed_links(&reviewed, &baseline).map_err(anyhow::Error::msg)?;
    let promoted = previous_states(&baseline, &crossed, root).map_err(anyhow::Error::msg)?;
    let tested_main = args
        .tested_main_results
        .as_deref()
        .map(|path| {
            tested_main_results(path, args.tested_main_sha.as_deref())
                .and_then(|results| row_stages(&results))
        })
        .transpose()?;
    let old = old_side_stages(&promoted, tested_main.as_ref());
    let results_path = args.results_dir.join("msl_results.json");
    let mut results = read_json(&results_path)?;
    let reference = read_json(&args.results_dir.join("omc_simulation_reference.json"))?;
    let timings = calibration_timings(&reference);
    // With a stored frame, the shard's own speed scales the budget; before
    // the frame exists (the first crossing) it is set only at the merge.
    let gauge = baseline
        .get("omc_calibration_references")
        .map(|_| {
            frame_references(&baseline, &timings)
                .map_err(anyhow::Error::msg)
                .map(|references| {
                    references.map(|references| SpeedGauge::new(&timings, &references))
                })
        })
        .transpose()?;
    let (chosen, mut skipped) = candidates(&results, &old, gauge.as_ref());
    let controls = flushed_control::Controls::new(&results, args);
    let mut remeasured = Map::new();
    let mut focused_parity = |focused: &[OsString]| -> Result<String> {
        let status = Command::new(std::env::current_exe().context("locate xtask")?)
            .args(focused)
            .status()?;
        Ok(status.to_string())
    };
    for (index, candidate) in chosen.iter().enumerate() {
        let now = std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .context("read the clock")?
            .as_secs();
        if let Some(why) = not_started(index, args.max_models, args.stop_starting_after, now) {
            skipped.push(format!("{}: {why}; re-run the shard job", candidate.model));
            continue;
        }
        let dir = args.results_dir.join("remeasure").join(index.to_string());
        if dir.exists() {
            bail!(
                "{} exists; a re-measurement never reuses a directory",
                dir.display()
            );
        }
        fs::create_dir_all(&dir)?;
        match remeasure_one(
            candidate,
            &dir,
            &args.results_dir,
            &args.parity_args,
            &mut focused_parity,
        )? {
            Some(row) => {
                let measured =
                    controls.remeasurement(candidate, index, &row, &mut focused_parity)?;
                replace_row(&mut results, &candidate.model, row)?;
                remeasured.insert(candidate.model.clone(), serde_json::to_value(&measured)?);
            }
            None => skipped.push(format!(
                "{}: the re-measurement produced no result; re-run the shard job",
                candidate.model
            )),
        }
    }
    for line in &skipped {
        println!("msl-remeasure: not re-measured: {line}");
    }
    if !remeasured.is_empty() {
        fs::write(&results_path, serde_json::to_vec_pretty(&results)?)
            .with_context(|| format!("write {}", results_path.display()))?;
    }
    let record = remeasured_record(&remeasured, &skipped, args, &file_sha256(&baseline_path)?);
    fs::write(
        args.results_dir.join(REMEASURED_FILE),
        serde_json::to_vec_pretty(&record)?,
    )?;
    println!(
        "msl-remeasure: {} re-measured, {} not",
        remeasured.len(),
        skipped.len()
    );
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use rumoca_msl_quality::speed::{CALIBRATION_MODELS, OmcTiming, bootstrap_references};
    use rumoca_msl_quality::{
        BandLabel, ModelStage, ModelState, StageSeconds, TraceState, UnscoredCause,
    };

    fn state(stage: ModelStage) -> ModelState {
        ModelState {
            stage,
            outcome: None,
            trace: TraceState::Scored(BandLabel::High),
            compared_channels: 2,
            trace_violation_mass: Some(0.0),
            mean_channel_bounded_l1: Some(0.0),
            certified: true,
            certified_at: None,
            ranked_mean_channel_bounded_l1: None,
            ranked_trace_violation_mass: None,
            roster: false,
            stage_seconds: StageSeconds::default(),
        }
    }

    /// A model that has never simulated: its trace was never scored.
    fn never_simulated() -> ModelState {
        ModelState {
            trace: TraceState::Unscored(UnscoredCause::NotSimulated),
            certified: false,
            ..state(ModelStage::Initialized)
        }
    }

    fn gauge(speed: f64) -> SpeedGauge {
        let timings = CALIBRATION_MODELS
            .iter()
            .enumerate()
            .map(|(i, model)| OmcTiming {
                shard: 0,
                model: (*model).to_string(),
                wall_seconds: (2.0 + i as f64) * speed,
                fresh: true,
            })
            .collect::<Vec<_>>();
        let nominal = timings
            .iter()
            .map(|timing| OmcTiming {
                wall_seconds: timing.wall_seconds / speed,
                ..timing.clone()
            })
            .collect::<Vec<_>>();
        SpeedGauge::new(&timings, &bootstrap_references(&nominal).unwrap())
    }

    fn results() -> Value {
        json!({ "model_results": [
            { "model_name": "Killed", "sim_status": "sim_timeout" },
            { "model_name": "KilledCompiling", "timeout_phase": "Flatten" },
            { "model_name": "NewlyKilled", "timeout_phase": "Sim" },
            { "model_name": "WasKilledToo", "timeout_phase": "Sim" },
            { "model_name": "Fine", "sim_status": "sim_ok" },
        ] })
    }

    fn promoted() -> ModelStates {
        ModelStates::from([
            ("Killed".to_string(), state(ModelStage::Simulated)),
            ("KilledCompiling".to_string(), state(ModelStage::Simulated)),
            // It never got past initialization before: not a lost stage.
            ("WasKilledToo".to_string(), never_simulated()),
            ("Fine".to_string(), state(ModelStage::Simulated)),
        ])
    }

    fn old() -> BTreeMap<String, ModelStage> {
        old_side_stages(&promoted(), None)
    }

    #[test]
    fn a_stage_tested_main_completed_is_re_measured_too() {
        // Tested main simulated WasKilledToo, which the promoted baseline only
        // initialized: progress since the promotion, re-measured all the same.
        let tested_main = row_stages(&json!({ "model_results": [
            { "model_name": "WasKilledToo", "phase_reached": "Success", "ic_status": "ic_ok", "sim_status": "sim_ok" },
            { "model_name": "NewlyKilled", "phase_reached": "Flatten" },
        ] }))
        .unwrap();
        let old = old_side_stages(&promoted(), Some(&tested_main));
        let slow = Ok(gauge(2.46));
        let (chosen, _) = candidates(&results(), &old, Some(&slow));
        let names = chosen.iter().map(|c| c.model.as_str()).collect::<Vec<_>>();
        assert_eq!(names, ["Killed", "KilledCompiling", "WasKilledToo"]);
        // A model tested main never got as far is still not a candidate.
        assert!(!names.contains(&"NewlyKilled"));
        // A row with an unknown phase is refused, not read as anything.
        let bad = json!({ "model_results": [{ "model_name": "X", "phase_reached": "Teleport" }] });
        assert!(row_stages(&bad).is_err());
    }

    #[test]
    fn only_stages_the_old_side_completed_are_re_measured_at_the_shard_speed() {
        let slow = Ok(gauge(2.46));
        let (chosen, skipped) = candidates(&results(), &old(), Some(&slow));
        assert!(skipped.is_empty(), "{skipped:?}");
        let names = chosen.iter().map(|c| c.model.as_str()).collect::<Vec<_>>();
        assert_eq!(names, ["Killed", "KilledCompiling"]);
        let compiling = &chosen[1].remeasurement;
        assert_eq!(compiling.stage, "Flatten");
        assert!((compiling.factor - 2.46).abs() < 1e-9);
        // A fast runner never lowers a budget; a very slow one is capped.
        let (fast, _) = candidates(&results(), &old(), Some(&Ok(gauge(0.4))));
        assert_eq!(fast[1].remeasurement.factor, 1.0);
        let (capped, _) = candidates(&results(), &old(), Some(&Ok(gauge(2.99))));
        assert!(capped[1].remeasurement.factor <= MAX_FACTOR);
    }

    /// Main's run 46778762398, attempt 2: RoomCO2WithControls was killed in
    /// Sim at 45 s on a runner gauged at 0.995, re-measured at 1x (the same
    /// 45 s) and killed again, so its stage dropped; on the run its promoted
    /// state came from, the same code completed Sim in 31.8 s. Whether a Sim
    /// stage completes is asked at a fixed 3x however fast the runner is;
    /// the measured speed is still recorded.
    #[test]
    fn a_sim_kill_is_re_measured_at_three_times_its_budget_on_any_runner() {
        for speed in [0.4, 0.995, 2.46] {
            let (chosen, skipped) = candidates(&results(), &old(), Some(&Ok(gauge(speed))));
            assert!(skipped.is_empty(), "{skipped:?}");
            let sim = &chosen[0].remeasurement;
            assert_eq!(
                (chosen[0].model.as_str(), sim.stage.as_str()),
                ("Killed", "Sim")
            );
            assert_eq!(sim.factor, MAX_FACTOR, "speed {speed}");
            assert!((sim.speed.unwrap() - speed).abs() < 1e-9);
        }
    }

    /// Main 9e020e4b2's MSL gate, shard 2: LightningSegmentedTransmissionLine
    /// was killed in Sim at 65.9 s against a 47 s budget, and 'msl-remeasure:
    /// 0 re-measured'. Its promoted state records Initialized (the stage of the
    /// killed run whose 3x re-measurement completed) beside a strict-high trace,
    /// so a stage comparison alone saw nothing lost. Its scored trace shows a
    /// completed Sim: the kill is re-measured at the cap like any Sim kill.
    #[test]
    fn a_sim_kill_of_a_model_whose_trace_was_scored_is_re_measured() {
        let held = ModelStates::from([("Held".to_string(), state(ModelStage::Initialized))]);
        let killed = json!({ "model_results": [{ "model_name": "Held", "timeout_phase": "Sim" }] });
        let (chosen, skipped) = candidates(
            &killed,
            &old_side_stages(&held, None),
            Some(&Ok(gauge(2.46))),
        );
        assert!(skipped.is_empty(), "{skipped:?}");
        assert_eq!(chosen.len(), 1);
        assert_eq!(chosen[0].model, "Held");
        assert_eq!(chosen[0].remeasurement.stage, "Sim");
        assert_eq!(chosen[0].remeasurement.factor, MAX_FACTOR);
        // The same record without a scored trace never simulated: no lost stage.
        let never = ModelStates::from([("Held".to_string(), never_simulated())]);
        let (chosen, _) = candidates(
            &killed,
            &old_side_stages(&never, None),
            Some(&Ok(gauge(2.46))),
        );
        assert!(chosen.is_empty());
    }

    /// Shards under `shard-1` and `shard-2` whose records name `digests`
    /// (`None`: no digest recorded), and the pinned asset.
    fn merge_dir(digests: [Option<&str>; 2]) -> (tempfile::TempDir, PathBuf) {
        let dir = tempfile::tempdir().unwrap();
        let pinned = dir.path().join("promoted.json");
        fs::write(&pinned, b"{\"quality_gate_version\": 16}").unwrap();
        for (index, digest) in digests.into_iter().enumerate() {
            let shard = dir.path().join(format!("shard-{}", index + 1));
            fs::create_dir_all(&shard).unwrap();
            let mut record = json!({ "schema_version": 1, "models": {} });
            if let Some(digest) = digest {
                record[PROMOTED_ASSET_DIGEST_KEY] = json!(digest);
            }
            fs::write(shard.join(REMEASURED_FILE), record.to_string()).unwrap();
        }
        (dir, pinned)
    }

    /// Main's run 46778762398, attempt 1: shard 1 finished at 8:11 PM EST
    /// against the promoted asset of that moment; fdbc7c1f8's run promoted a
    /// new one at 8:18 PM EST, and the merge judged against that one. A merge
    /// whose shards did not all use the run's pinned asset is refused.
    #[test]
    fn a_merge_refuses_a_shard_judged_against_another_promoted_asset() {
        let (dir, pinned) = merge_dir([None, None]);
        let digest = file_sha256(&pinned).unwrap();
        let (same, same_pinned) = merge_dir([Some(&digest), Some(&digest)]);
        check_shards_used_pinned_asset(same.path(), &same_pinned).unwrap();
        let (other, other_pinned) = merge_dir([Some(&digest), Some(&"0".repeat(64))]);
        let error = check_shards_used_pinned_asset(other.path(), &other_pinned)
            .unwrap_err()
            .to_string();
        assert!(error.contains("shard-2"), "{error}");
        assert!(error.contains("re-run the whole workflow"), "{error}");
        // A shard that recorded no digest is refused the same way.
        let error = check_shards_used_pinned_asset(dir.path(), &pinned)
            .unwrap_err()
            .to_string();
        assert!(
            error.contains("shard-1") && error.contains("not recorded"),
            "{error}"
        );
    }

    #[test]
    fn an_untrusted_gauge_re_measures_nothing_and_says_what_to_do() {
        let untrusted = Err("cannot set the frame: 3 calibration timings are missing".to_string());
        let (chosen, skipped) = candidates(&results(), &old(), Some(&untrusted));
        assert!(chosen.is_empty());
        assert_eq!(skipped.len(), 2);
        assert!(
            skipped
                .iter()
                .all(|line| line.ends_with("re-run the shard job"))
        );
        // Before the frame exists, the first crossing raises by the cap.
        let (first, _) = candidates(&results(), &old(), None);
        assert!(first.iter().all(|c| c.remeasurement.factor == MAX_FACTOR));
        assert!(first.iter().all(|c| c.remeasurement.speed.is_none()));
    }

    #[test]
    fn a_raised_stage_is_a_phase_and_a_factor_from_one_to_three() {
        assert_eq!(
            raised_stage_parts("Sim=2.46"),
            Ok(("Sim".to_string(), 2.46))
        );
        for bad in ["Sim", "=2", "Sim=0.5", "Sim=3.5", "Sim=x"] {
            assert!(raised_stage_parts(bad).is_err(), "{bad}");
        }
    }

    #[test]
    fn a_re_measured_row_replaces_the_killed_one() {
        let mut results = results();
        replace_row(
            &mut results,
            "Killed",
            json!({ "model_name": "Killed", "sim_status": "sim_ok" }),
        )
        .unwrap();
        assert_eq!(results["model_results"][0]["sim_status"], "sim_ok");
        assert!(replace_row(&mut results, "Absent", json!({})).is_err());
    }

    #[derive(clap::Parser)]
    struct Cli {
        #[command(flatten)]
        args: VerifyMslRemeasureArgs,
    }

    fn parse(extra: &[&str]) -> std::result::Result<VerifyMslRemeasureArgs, clap::Error> {
        use clap::Parser;
        let argv = ["remeasure", "--results-dir", "r"].iter().chain(extra);
        Cli::try_parse_from(argv).map(|cli| cli.args)
    }

    #[test]
    fn a_tested_main_without_a_snapshot_is_recorded_with_its_reason() {
        let reason = "main baseline unavailable for abc: main CI produced no MSL snapshot";
        let args = parse(&["--tested-main-unavailable", reason]).unwrap();
        let record = remeasured_record(&Map::new(), &[], &args, "");
        assert_eq!(
            record["tested_main"],
            json!({ "state": "unavailable", "reason": reason })
        );
        let args = parse(&[]).unwrap();
        assert_eq!(
            remeasured_record(&Map::new(), &[], &args, "")["tested_main"],
            json!({ "state": "not_given" })
        );
    }

    #[test]
    fn tested_main_results_and_unavailable_are_mutually_exclusive() {
        let mut both = with_main("main.json", MAIN_SHA, "7");
        both.extend(["--tested-main-unavailable".to_string(), "none".to_string()]);
        let error = parse_owned(&both).expect_err("both old-side inputs refuse");
        assert_eq!(error.kind(), clap::error::ErrorKind::ArgumentConflict);
    }

    const MAIN_SHA: &str = "0123456789abcdef0123456789abcdef01234567";

    fn with_main(path: &str, sha: &str, run_id: &str) -> Vec<String> {
        [
            "--tested-main-results",
            path,
            "--tested-main-sha",
            sha,
            "--tested-main-run-id",
            run_id,
        ]
        .map(String::from)
        .to_vec()
    }

    fn parse_owned(extra: &[String]) -> std::result::Result<VerifyMslRemeasureArgs, clap::Error> {
        parse(&extra.iter().map(String::as_str).collect::<Vec<_>>())
    }

    #[test]
    fn tested_main_results_are_recorded_with_their_commit_and_run() {
        let args = parse_owned(&with_main("main.json", MAIN_SHA, "123456789")).unwrap();
        assert_eq!(
            remeasured_record(&Map::new(), &[], &args, "")["tested_main"],
            json!({ "state": "results", "sha": MAIN_SHA, "run_id": 123_456_789_u64 })
        );
    }

    #[test]
    fn tested_main_results_need_their_commit_and_run() {
        for missing in [
            vec!["--tested-main-results", "main.json"],
            vec![
                "--tested-main-results",
                "main.json",
                "--tested-main-sha",
                MAIN_SHA,
            ],
            vec![
                "--tested-main-results",
                "main.json",
                "--tested-main-run-id",
                "7",
            ],
            vec!["--tested-main-sha", MAIN_SHA],
            vec!["--tested-main-run-id", "7"],
        ] {
            let error = parse(&missing).expect_err("provenance travels with the results");
            assert_eq!(
                error.kind(),
                clap::error::ErrorKind::MissingRequiredArgument,
                "{missing:?}"
            );
        }
        for sha in [
            "0123456",
            &MAIN_SHA.to_uppercase(),
            &format!("{}g", &MAIN_SHA[..39]),
        ] {
            let error = parse_owned(&with_main("main.json", sha, "7")).expect_err(sha);
            assert_eq!(
                error.kind(),
                clap::error::ErrorKind::ValueValidation,
                "{sha}"
            );
        }
    }

    #[test]
    fn tested_main_results_from_another_commit_are_refused() {
        let dir = std::env::temp_dir().join(format!("msl-remeasure-main-{}", std::process::id()));
        fs::create_dir_all(&dir).unwrap();
        let path = dir.join("msl_results.json");
        fs::write(
            &path,
            json!({ "git_commit": MAIN_SHA, "model_results": [] }).to_string(),
        )
        .unwrap();
        assert!(tested_main_results(&path, Some(MAIN_SHA)).is_ok());
        let other = "f".repeat(40);
        let error = tested_main_results(&path, Some(&other))
            .unwrap_err()
            .to_string();
        assert!(error.contains("not tested main"), "{error}");
        fs::write(&path, json!({ "model_results": [] }).to_string()).unwrap();
        assert!(tested_main_results(&path, Some(MAIN_SHA)).is_err());
        fs::remove_dir_all(&dir).unwrap();
    }

    #[test]
    fn an_empty_unavailable_reason_is_refused() {
        let error = parse(&["--tested-main-unavailable", ""])
            .expect_err("an unavailable main must say why");
        assert_eq!(error.kind(), clap::error::ErrorKind::InvalidValue);
    }

    #[test]
    fn a_raise_stage_argument_is_kept_as_given_when_it_parses() {
        assert_eq!(parse_raised_stage("Sim=2.46"), Ok("Sim=2.46".to_string()));
        assert!(parse_raised_stage("Sim=4").is_err());
        let args = parse(&["--", "--raise-stage", "Sim=2"]).unwrap();
        assert_eq!(args.parity_args, ["--raise-stage", "Sim=2"]);
    }

    fn killed() -> Candidate {
        Candidate {
            model: "Killed".to_string(),
            remeasurement: Remeasurement {
                stage: "Sim".to_string(),
                factor: 2.46,
                speed: Some(2.46),
                control: None,
                control_missing: None,
            },
        }
    }

    /// A re-measurement runs one focused parity of the model alone, with only
    /// the killed stage raised, and takes its row with the rumoca trace copied
    /// into the shard.
    #[test]
    fn a_re_measurement_runs_the_model_alone_and_takes_its_row_and_trace() {
        let shard = tempfile::tempdir().unwrap();
        let dir = shard.path().join("remeasure/0");
        fs::create_dir_all(&dir).unwrap();
        let mut seen = Vec::new();
        let mut focused_parity = |focused: &[OsString]| -> Result<String> {
            seen = focused.to_vec();
            let trace = dir.join("sim_traces/rumoca/Killed.json");
            fs::create_dir_all(trace.parent().unwrap())?;
            fs::write(&trace, "{}")?;
            let row = json!({
                "model_name": "Killed",
                "sim_status": "sim_ok",
                "sim_trace_file": "sim_traces/rumoca/Killed.json",
            });
            fs::write(
                dir.join("msl_results.json"),
                json!({ "model_results": [row] }).to_string(),
            )?;
            Ok("exit status: 0".to_string())
        };
        let parity_args = ["--budget-profile".to_string(), "ci".to_string()];
        let row = remeasure_one(
            &killed(),
            &dir,
            shard.path(),
            &parity_args,
            &mut focused_parity,
        )
        .unwrap()
        .expect("the focused run wrote the model's row");
        assert_eq!(row["sim_status"], "sim_ok");
        assert!(shard.path().join("sim_traces/rumoca/Killed.json").is_file());
        let seen = seen
            .iter()
            .map(|arg| arg.to_string_lossy().into_owned())
            .collect::<Vec<_>>();
        assert_eq!(seen[..3], ["verify", "msl-parity", "--results-dir"]);
        assert_eq!(seen[3], dir.to_string_lossy());
        assert_eq!(
            seen[4..],
            [
                "--sim-match-exact",
                "--sim-match",
                "Killed",
                "--raise-stage",
                "Sim=2.46",
                "--no-remote-quality-baseline",
                "--allow-unmeasured-parity",
                "--no-omc-reference",
                "--budget-profile",
                "ci",
            ]
        );
    }

    /// A re-measurement starts only under the cap and before the deadline;
    /// either refusal names itself.
    #[test]
    fn a_re_measurement_starts_only_under_the_cap_and_before_the_deadline() {
        assert_eq!(not_started(0, 4, None, 1_000), None);
        assert_eq!(not_started(3, 4, Some(1_000), 1_000), None);
        assert_eq!(
            not_started(4, 4, None, 0).as_deref(),
            Some("over the cap of 4 re-measurements")
        );
        assert_eq!(
            not_started(0, 4, Some(1_000), 1_090).as_deref(),
            Some("past the shard's re-measure deadline by 90 s")
        );
    }

    /// A focused run that leaves no results, or none for the model, gives no
    /// row: the model stays not re-measured.
    #[test]
    fn a_re_measurement_without_the_models_row_gives_none() {
        let shard = tempfile::tempdir().unwrap();
        let dir = shard.path().join("remeasure/0");
        fs::create_dir_all(&dir).unwrap();
        let mut nothing = |_: &[OsString]| -> Result<String> { Ok("exit status: 1".into()) };
        assert_eq!(
            remeasure_one(&killed(), &dir, shard.path(), &[], &mut nothing).unwrap(),
            None
        );
        let mut another = |_: &[OsString]| -> Result<String> {
            let results = json!({ "model_results": [{ "model_name": "Other" }] });
            fs::write(dir.join("msl_results.json"), results.to_string())?;
            Ok("exit status: 0".into())
        };
        assert_eq!(
            remeasure_one(&killed(), &dir, shard.path(), &[], &mut another).unwrap(),
            None
        );
        let mut failed = |_: &[OsString]| -> Result<String> { bail!("no xtask") };
        let error = remeasure_one(&killed(), &dir, shard.path(), &[], &mut failed)
            .unwrap_err()
            .to_string();
        assert_eq!(error, "run a focused msl-parity");
    }

    /// The pass over a shard: a lost stage over the re-measurement cap is
    /// recorded as not re-measured, with what to do, and the shard's results
    /// are left as they were.
    #[test]
    fn the_pass_records_what_it_did_not_re_measure() {
        let shard = tempfile::tempdir().unwrap();
        let mut baseline = json!({ "model_states": serde_json::to_value(promoted()).unwrap() });
        baseline["quality_gate_version"] =
            super::super::msl_quality_baseline::reference_boundary::reviewed_chain_snapshot()
                .unwrap()["quality_gate_version"]
                .clone();
        let baseline_path = shard.path().join("baseline.json");
        fs::write(&baseline_path, baseline.to_string()).unwrap();
        let results = results().to_string();
        fs::write(shard.path().join("msl_results.json"), &results).unwrap();
        fs::write(shard.path().join("omc_simulation_reference.json"), "{}").unwrap();
        let baseline_arg = baseline_path.to_string_lossy().into_owned();
        let mut args = parse(&["--baseline", &baseline_arg, "--max-models", "0"]).unwrap();
        args.results_dir = shard.path().to_path_buf();

        run(shard.path(), &args).unwrap();

        let record = read_json(&shard.path().join(REMEASURED_FILE)).unwrap();
        assert_eq!(record["models"], json!({}));
        let skipped = record["not_remeasured"].as_array().unwrap();
        assert_eq!(skipped.len(), 2, "{record}");
        assert!(
            skipped
                .iter()
                .all(|line| line.as_str().is_some_and(|line| line
                    .ends_with("over the cap of 0 re-measurements; re-run the shard job"))),
            "{record}"
        );
        assert_eq!(record["tested_main"], json!({ "state": "not_given" }));
        assert_eq!(
            fs::read_to_string(shard.path().join("msl_results.json")).unwrap(),
            results
        );
        assert!(!shard.path().join("remeasure").exists());
    }
}
