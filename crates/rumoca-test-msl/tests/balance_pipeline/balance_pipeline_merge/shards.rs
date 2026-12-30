//! Read shard inputs and preserve the source shard of each compile and OMC timing.

use super::MslSummary;
use serde_json::Value;
use std::fs;
use std::path::{Path, PathBuf};

pub(super) fn shard_index(shard_dir: &Path) -> Result<u32, String> {
    shard_dir
        .file_name()
        .and_then(|name| name.to_str())
        .and_then(|name| name.strip_prefix("shard-"))
        .and_then(|index| index.parse::<u32>().ok())
        .filter(|&index| index != 0)
        .ok_or_else(|| format!("merge-shards: {} is not shard-<n>", shard_dir.display()))
}

/// Discover shard directories in deterministic name order.
pub(super) fn list_shard_dirs(dir: &Path) -> Result<Vec<PathBuf>, String> {
    let mut shard_dirs: Vec<PathBuf> = fs::read_dir(dir)
        .map_err(|e| format!("merge-shards: cannot read {}: {e}", dir.display()))?
        .filter_map(|entry| entry.ok().map(|entry| entry.path()))
        .filter(|path| {
            path.is_dir()
                && path
                    .file_name()
                    .and_then(|name| name.to_str())
                    .is_some_and(|name| name.starts_with("shard-"))
        })
        .collect();
    shard_dirs.sort();
    if shard_dirs.is_empty() {
        return Err(format!(
            "merge-shards: no shard-*/ directories under {}",
            dir.display()
        ));
    }
    Ok(shard_dirs)
}

/// Load every `<dir>/shard-*/msl_results.json` into an [`MslSummary`], ordered by
/// shard directory name for determinism.
pub(super) fn load_shard_summaries(dir: &Path) -> Result<Vec<MslSummary>, String> {
    let shard_dirs = list_shard_dirs(dir)?;
    let mut summaries = Vec::with_capacity(shard_dirs.len());
    for shard_dir in shard_dirs {
        let file = shard_dir.join("msl_results.json");
        let raw = fs::read_to_string(&file)
            .map_err(|e| format!("merge-shards: cannot read {}: {e}", file.display()))?;
        let mut summary: MslSummary = serde_json::from_str(&raw)
            .map_err(|e| format!("merge-shards: invalid {}: {e}", file.display()))?;
        let shard = shard_index(&shard_dir)?;
        for row in &mut summary.model_results {
            if let Some(recorded) = row.compile_shard
                && recorded != shard
            {
                return Err(format!(
                    "merge-shards: {} records shard {recorded} in {}",
                    row.model_name,
                    file.display()
                ));
            }
            row.compile_shard = Some(shard);
        }
        println!(
            "Loaded {} ({} model results)",
            shard_dir.display(),
            summary.model_results.len()
        );
        summaries.push(summary);
    }
    Ok(summaries)
}

pub(super) fn read_shard_json(shard_dir: &Path, file_name: &str) -> Result<Value, String> {
    let file = shard_dir.join(file_name);
    let raw = fs::read_to_string(&file)
        .map_err(|e| format!("merge-shards: cannot read {}: {e}", file.display()))?;
    serde_json::from_str(&raw).map_err(|e| format!("merge-shards: invalid {}: {e}", file.display()))
}

pub(super) fn load_shard_json_payloads(
    shard_dirs: &[PathBuf],
    file_name: &str,
) -> Result<Vec<Value>, String> {
    let mut payloads = Vec::with_capacity(shard_dirs.len());
    for shard_dir in shard_dirs {
        let payload = read_shard_json(shard_dir, file_name)?;
        println!("Loaded {}", shard_dir.join(file_name).display());
        payloads.push(payload);
    }
    Ok(payloads)
}

/// Mark each OMC model of a shard's reference with its `shard` index (the
/// merged file no longer says which shard a model ran on, and rule B judges a
/// model by its own shard's speed), and return the shard's calibration
/// section, marked `fresh` when its timings carry the shard's own run.
pub(super) fn annotate_omc_timings(
    shard_dir: &Path,
    payload: &mut Value,
) -> Result<Option<Value>, String> {
    let shard = shard_index(shard_dir)?;
    let own_run = payload.get("timing_run").cloned().unwrap_or_default();
    let calibration = payload
        .get("calibration_timings")
        .filter(|section| !section.is_null())
        .map(|section| {
            let mut section = section.clone();
            let fresh = rumoca_msl_quality::speed::timing_run_of(&section) == own_run;
            section["fresh"] = fresh.into();
            section
        });
    if let Some(models) = payload.get_mut("models").and_then(Value::as_object_mut) {
        for entry in models.values_mut().filter_map(Value::as_object_mut) {
            entry.insert("shard".to_string(), shard.into());
        }
    }
    Ok(calibration)
}
