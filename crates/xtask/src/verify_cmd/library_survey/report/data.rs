//! Validate a shard before joining it to its roster. Missing work is a
//! separate category from a model that ran and failed.
use super::*;
use serde_json::Value;
use std::collections::{BTreeMap, BTreeSet};

#[derive(Default, Serialize)]
pub(super) struct Summary {
    pub(super) received: usize,
    pub(super) compiled: usize,
    pub(super) balanced: usize,
    pub(super) rumoca_completed: usize,
    pub(super) omc_completed: usize,
    pub(super) candidates: usize,
    pub(super) compared: usize,
    pub(super) high: usize,
    pub(super) near: usize,
    pub(super) deviation: usize,
    pub(super) fallback: usize,
    pub(super) skipped: usize,
    pub(super) missing_trace: usize,
}

/// Each stage is measured on exactly the names that reached it upstream.
/// Missing jobs and unsuccessful local OMC replays stay in the denominator.
#[derive(Default, Serialize)]
pub(super) struct Cohort {
    pub(super) compile_targets: usize,
    pub(super) compiled: usize,
    pub(super) simulation_targets: usize,
    pub(super) simulated: usize,
    pub(super) references: usize,
    pub(super) compared: usize,
    pub(super) high: usize,
    pub(super) high_target: usize,
}

impl Cohort {
    pub(super) fn measure(roster: &Roster, models: &[Model]) -> Self {
        let mut counts = Self::default();
        for model in models {
            let stopped = roster.upstream.excluded.get(&model.name);
            if stopped.is_some_and(|stage| stage == "compilation") {
                continue;
            }
            counts.compile_targets += 1;
            counts.compiled += usize::from(model.phase == "Success");
            if stopped.is_some() {
                continue;
            }
            counts.simulation_targets += 1;
            counts.simulated += usize::from(model.rumoca == "sim_ok");
            counts.references += usize::from(model.omc == "success");
            counts.compared += usize::from(model.compared_variables.is_some());
            counts.high += usize::from(model.band == "high");
        }
        counts.high_target = (95 * counts.simulation_targets).div_ceil(100);
        counts
    }

    pub(super) fn summary(&self) -> String {
        let Self {
            compile_targets,
            compiled,
            simulation_targets,
            simulated,
            references,
            compared,
            high,
            high_target,
        } = self;
        format!(
            "On the same models as upstream, Rumoca compiled **{compiled}/{compile_targets}** and completed **{simulated}/{simulation_targets}** simulations. \
            Local OMC completed {references}/{simulation_targets}. We compared {compared} traces. \
            **{high}/{simulation_targets} strict-high**. The 95% target is {high_target}."
        )
    }
}

#[derive(Serialize)]
pub(super) struct Model {
    pub(super) name: String,
    pub(super) phase: String,
    pub(super) balanced: Option<bool>,
    pub(super) rumoca: String,
    pub(super) omc: String,
    pub(super) band: String,
    pub(super) reason: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub(super) detail: Option<String>,
    pub(super) compared_variables: Option<u64>,
    pub(super) max_channel_bounded_normalized_l1: Option<f64>,
}

#[derive(Default, Serialize)]
pub(super) struct Results {
    pub(super) totals: Summary,
    pub(super) cohort: Cohort,
    pub(super) models: Vec<Model>,
    pub(super) problems: Vec<String>,
    pub(super) omc_versions: BTreeSet<String>,
    pub(super) packages: BTreeMap<String, stage::Package>,
}

fn field<'a>(row: &'a Value, key: &str) -> Result<&'a str> {
    row[key].as_str().with_context(|| format!("missing {key}"))
}

fn number(row: &Value, key: &str) -> Result<usize> {
    let count = row[key]
        .as_u64()
        .with_context(|| format!("missing {key}"))?;
    Ok(usize::try_from(count)?)
}

fn rows(value: &Value) -> Result<BTreeMap<&str, &Value>> {
    let mut by_name = BTreeMap::new();
    for row in value.as_array().context("missing model rows")? {
        let name = field(row, "model_name")?;
        ensure!(
            by_name.insert(name, row).is_none(),
            "duplicate result for {name}"
        );
    }
    Ok(by_name)
}

pub(super) struct Shard {
    pub(super) models: Vec<Model>,
    pub(super) omc: String,
    packages: BTreeMap<String, stage::Package>,
    candidates: usize,
    pub(super) skipped: usize,
    pub(super) missing: usize,
}

fn detail(name: &str, result: &Value, band: &Value) -> Option<String> {
    let message = [&result["error"], &result["sim_error"], &band["exit_detail"]]
        .into_iter()
        .filter_map(Value::as_str)
        .find(|s| !s.is_empty())?;
    let first = message.lines().next()?.trim();
    let diagnostic = first
        .strip_prefix(name)
        .and_then(|s| s.split_once(": "))
        .map_or(first, |(_, s)| s);
    // Keep diagnostics useful without publishing local paths or process logs.
    let public = diagnostic
        .split_whitespace()
        .take(80)
        .map(|word| {
            if word.contains(['/', '\\']) {
                "[path]"
            } else {
                word
            }
        })
        .collect::<Vec<_>>()
        .join(" ");
    Some(
        public
            .chars()
            .filter(|c| !c.is_control())
            .take(360)
            .collect(),
    )
}

fn model(name: &str, result: &Value, reference: &Value, band: &Value) -> Result<Model> {
    let phase = field(result, "phase_reached")?;
    let label = field(band, "band")?;
    ensure!(
        matches!(label, "high" | "near" | "deviation" | "fallback" | "absent"),
        "unknown comparison band"
    );
    let status = field(reference, "status")?;
    let sim = result["sim_status"].as_str().unwrap_or("unattempted");
    ensure!(
        sim != "sim_ok" || phase == "Success",
        "a failed compilation reported a simulation for {name}"
    );
    if label != "absent" {
        ensure!(
            sim == "sim_ok" && status == "success",
            "non-simulated model {name} had a comparison"
        );
        ensure!(
            number(band, "compared_variables")? > 0,
            "empty comparison for {name}"
        );
    } else {
        ensure!(
            number(band, "compared_variables")? == 0,
            "absent comparison has channels for {name}"
        );
    }
    let reason = ["error_code", "sim_error_code"]
        .into_iter()
        .find_map(|k| result[k].as_str())
        .or_else(|| band["exit_reason"].as_str());
    Ok(Model {
        name: name.to_string(),
        phase: phase.to_owned(),
        balanced: result["is_balanced"].as_bool(),
        rumoca: sim.to_owned(),
        omc: status.to_owned(),
        compared_variables: band["compared_variables"].as_u64().filter(|n| *n > 0),
        max_channel_bounded_normalized_l1: band["max_channel_bounded_normalized_l1"].as_f64(),
        band: label.to_owned(),
        reason: reason.unwrap_or("").to_owned(),
        detail: detail(name, result, band),
    })
}

fn payload(dir: &Path, file: &str, commit: &str) -> Result<Value> {
    let value: Value = serde_json::from_slice(&read(&dir.join(file))?)?;
    ensure!(
        field(&value, "git_commit")? == commit,
        "wrong commit in {file}"
    );
    Ok(value)
}

fn trace_models<'a>(
    trace: &'a Value,
    reference: &Value,
) -> Result<&'a serde_json::Map<String, Value>> {
    for key in ["models_compared", "skipped_models", "missing_trace_models"] {
        ensure!(
            number(trace, key)? == number(&reference["trace_comparison"], key)?,
            "reference and trace disagree about {key}"
        );
    }
    let compared = trace["models"]
        .as_object()
        .context("missing comparator rows")?;
    let count = number(trace, "models_compared")?;
    ensure!(
        compared.len() == count,
        "comparison count differs from trace"
    );
    if count > 0 {
        let initial = &trace["summary"]["initial_condition"];
        ensure!(
            number(initial, "models_with_unmeasured_initial_conditions")? == 0,
            "some initial conditions were not compared"
        );
    }
    Ok(compared)
}

fn checked_packages(
    plan: &Plan,
    id: usize,
    dir: &Path,
) -> Result<BTreeMap<String, stage::Package>> {
    let task = &plan.tasks[id];
    let lib = &plan.libraries[task.library];
    let roster = lib.roster.as_ref().context("missing OMC roster")?;
    let inputs: stage::Inputs = serde_json::from_slice(&read(&dir.join("inputs.json"))?)?;
    ensure!(
        inputs.task == id
            && inputs.roster_sha256 == roster.digest
            && inputs.index_sha256 == plan.index_sha256,
        "wrong survey inputs"
    );
    let source = inputs
        .packages
        .get(&lib.package)
        .context("missing package")?;
    ensure!(
        source.sha == roster.sha && source.version == roster.version,
        "wrong library revision"
    );
    let mut packages = inputs.packages;
    if let Some(services) = inputs.rumoca_services {
        packages.insert("ModelicaServices for Rumoca".into(), services);
    } else if packages
        .get("ModelicaServices")
        .is_some_and(|p| p.version.ends_with("+maint.om"))
    {
        anyhow::bail!("missing Rumoca version of ModelicaServices");
    }
    Ok(packages)
}

fn validate_agreement(
    rows: &[Model],
    trace: &Value,
    reference: &Value,
    table: &Value,
) -> Result<()> {
    let high = rows.iter().filter(|row| row.band == "high").count();
    ensure!(
        number(&trace["agreement_bands"], "high_agreement")? == high
            && number(&reference["trace_comparison"], "agreement_high")? == high
            && number(&table["counts"], "high")? == high,
        "reported high matches disagree with model bands"
    );
    Ok(())
}

fn validate_measurement(name: &str, entry: &Value, band: &Value) -> Result<()> {
    ensure!(
        field(entry, "model_name")? == name && number(entry, "samples_compared")? > 0,
        "missing samples for {name}"
    );
    let error = &entry["max_channel_bounded_normalized_l1"];
    ensure!(
        entry["compared_variables"] == band["compared_variables"]
            && error.as_f64().is_some_and(|x| x >= 0.0)
            && error == &band["max_channel_bounded_normalized_l1"],
        "channel count or trace error mismatch for {name}"
    );
    Ok(())
}

pub(super) fn shard(plan: &Plan, id: usize, dir: &Path, commit: &str) -> Result<Shard> {
    let task = &plan.tasks[id];
    let lib = &plan.libraries[task.library];
    let roster = lib.roster.as_ref().context("missing OMC roster")?;
    let packages = checked_packages(plan, id, dir)?;
    let compiled = payload(dir, "msl_results.json", commit)?;
    let reference = payload(dir, "omc_simulation_reference.json", commit)?;
    let trace = payload(dir, "sim_trace_comparison.json", commit)?;
    let version = field(&reference, "omc_version")?;
    ensure!(
        !version.is_empty() && version != "unknown",
        "unknown OMC version"
    );
    ensure!(
        compiled["msl_version"] == "external" && reference["msl_version"] == "external",
        "expected library survey outputs"
    );
    let actual = rows(&compiled["model_results"])?;
    let omc = reference["models"]
        .as_object()
        .context("missing OMC results")?;
    let targets = &roster.models[task.start..task.end];
    ensure!(
        actual.len() == targets.len() && omc.len() == targets.len(),
        "result count differs from roster"
    );
    let compared = trace_models(&trace, &reference)?;
    let count = compared.len();
    let mut table = Value::Null;
    let bands = if count > 0 {
        table = payload(dir, "msl_band_table.json", commit)?;
        ensure!(
            field(&table, "omc_version")? == version,
            "OMC version mismatch"
        );
        let bands = rows(&table["rows"])?;
        ensure!(
            bands.len() == targets.len() && number(&table["counts"], "compared_models")? == count,
            "band table differs from comparison"
        );
        Some(bands)
    } else {
        ensure!(
            !dir.join("msl_band_table.json").exists(),
            "unexpected table for unmeasured run"
        );
        None
    };
    let absent =
        serde_json::json!({"band":"absent","exit_reason":"unmeasured","compared_variables":0});
    let mut models = Vec::new();
    for name in targets {
        let r = actual.get(name.as_str()).context("missing Rumoca result")?;
        let o = omc.get(name).context("missing OMC result")?;
        let b = match &bands {
            Some(rows) => *rows.get(name.as_str()).context("missing comparison")?,
            None => &absent,
        };
        let row = model(name, r, o, b)?;
        ensure!(
            compared.contains_key(name) == (row.band != "absent"),
            "comparison mismatch for {name}"
        );
        if let Some(entry) = compared.get(name) {
            validate_measurement(name, entry, b)?;
        }
        models.push(row);
    }
    ensure!(
        models.iter().filter(|m| m.band != "absent").count() == count,
        "unexpected comparator model"
    );
    if count > 0 {
        validate_agreement(&models, &trace, &reference, &table)?;
    }
    Ok(Shard {
        models,
        omc: version.to_owned(),
        packages,
        candidates: number(&trace, "models_candidate")?,
        skipped: number(&trace, "skipped_models")?,
        missing: number(&trace, "missing_trace_models")?,
    })
}

impl Results {
    pub(super) fn record(&mut self, shard: Shard) -> Result<()> {
        ensure!(
            self.packages.is_empty() || self.packages == shard.packages,
            "inconsistent installed dependency versions"
        );
        ensure!(
            self.omc_versions.is_empty() || self.omc_versions.contains(&shard.omc),
            "mixed reference compiler versions"
        );
        self.packages = shard.packages;
        self.omc_versions.insert(shard.omc);
        let t = &mut self.totals;
        t.candidates += shard.candidates;
        t.skipped += shard.skipped;
        t.missing_trace += shard.missing;
        for m in &shard.models {
            t.received += 1;
            t.compiled += usize::from(m.phase == "Success");
            t.balanced += usize::from(m.balanced == Some(true));
            t.rumoca_completed += usize::from(m.rumoca == "sim_ok");
            t.omc_completed += usize::from(m.omc == "success");
            t.compared += usize::from(m.band != "absent");
            t.high += usize::from(m.band == "high");
            t.near += usize::from(m.band == "near");
            t.deviation += usize::from(m.band == "deviation");
            t.fallback += usize::from(m.band == "fallback");
        }
        self.models.extend(shard.models);
        Ok(())
    }

    pub(super) fn unavailable(&mut self, names: &[String]) {
        self.models.extend(names.iter().map(|name| Model {
            name: name.clone(),
            phase: "unreported".into(),
            balanced: None,
            rumoca: String::new(),
            omc: String::new(),
            band: "unmeasured".into(),
            reason: "incomplete job".into(),
            detail: None,
            compared_variables: None,
            max_channel_bounded_normalized_l1: None,
        }));
    }
}
