//! Baseline paths and the existing typed historical-reference read boundary.

use super::*;

/// The checked-in baseline, resolved at run time from the checkout the harness
/// runs in (never the compile-time crate path, which a prebuilt binary cannot
/// rely on), unless the parity config names one.
pub(in super::super) fn msl_quality_baseline_path() -> PathBuf {
    if let Some(path) = quality_baseline_file_override() {
        return path;
    }
    msl_crate_manifest_dir().join(MSL_QUALITY_BASELINE_FILE_REL)
}

pub(in super::super) fn msl_quality_current_path() -> PathBuf {
    msl_results_dir().join(MSL_QUALITY_CURRENT_FILE_REL)
}

pub(in super::super) fn omc_parity_cache_dir() -> PathBuf {
    // Results directories are intentionally disposable and often unique per
    // diagnostic run. Keep the content-keyed OMC cache at the relocatable MSL
    // cache root so a fresh results directory can reuse the same verified
    // reference without coupling it to a machine-specific path.
    msl_cache_dir().join(OMC_PARITY_CACHE_DIR_REL)
}

pub(in super::super) fn load_msl_quality_baseline(path: &Path) -> io::Result<MslQualityBaseline> {
    let raw = fs::read(path)?;
    // Strict historical runtime-evidence validation is activated separately,
    // with an eligible baseline. Preserve the existing typed reader here.
    let snapshot = serde_json::from_slice(&raw)?;
    let targets = rumoca_msl_quality::standalone::snapshot_targets(&snapshot)?;
    let mut baseline: MslQualityBaseline = serde_json::from_value(snapshot)
        .map_err(|error| io::Error::other(format!("invalid MSL quality baseline JSON: {error}")))?;
    if let Some(targets) = targets {
        baseline.sim_target_models = targets.model_names.len();
        baseline.sim_success_rate = sim_success_rate(baseline.sim_ok, baseline.sim_target_models)
            .ok_or_else(|| io::Error::other("empty standalone roster"))?;
    }
    validate_certified_strict_high_roster(&baseline)?;
    validate_unexcepted_non_high_roster(&baseline)?;
    Ok(baseline)
}

pub(in super::super) fn omc_simulation_reference_path() -> PathBuf {
    msl_results_dir().join(OMC_SIM_REFERENCE_FILE_REL)
}

pub(in super::super) fn json_usize_field(root: &serde_json::Value, key: &str) -> Option<usize> {
    root.get(key)?
        .as_u64()
        .and_then(|value| usize::try_from(value).ok())
}

pub(in super::super) fn json_f64_field(root: &serde_json::Value, key: &str) -> Option<f64> {
    root.get(key)?.as_f64()
}

pub(super) fn json_f64_field_any(root: &serde_json::Value, keys: &[&str]) -> Option<f64> {
    keys.iter().find_map(|key| json_f64_field(root, key))
}
