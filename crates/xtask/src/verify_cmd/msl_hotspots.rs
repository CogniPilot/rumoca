//! Flamegraphs of the hottest MSL models: the latest full-MSL results name the
//! model with the longest compile and the one with the longest simulation, and
//! each is profiled by the `rumoca-msl-tools flamegraph` bin.

use anyhow::{Context, Result};
use std::fs;
use std::path::{Path, PathBuf};

use super::cached_msl_source_root;
use crate::run_forwarded_tool;

#[derive(Debug, serde::Deserialize)]
pub(super) struct MslHotspotSummary {
    pub(super) model_results: Vec<MslHotspotModelResult>,
}

#[derive(Debug, serde::Deserialize)]
pub(super) struct MslHotspotModelResult {
    pub(super) model_name: String,
    #[serde(default)]
    pub(super) compile_seconds: Option<f64>,
    #[serde(default)]
    pub(super) sim_wall_seconds: Option<f64>,
}

pub(super) fn hottest_compile_model(summary: &MslHotspotSummary) -> Option<(&str, f64)> {
    summary
        .model_results
        .iter()
        .filter_map(|result| {
            result
                .compile_seconds
                .map(|seconds| (result.model_name.as_str(), seconds))
        })
        .max_by(|(_, lhs), (_, rhs)| lhs.total_cmp(rhs))
}

pub(super) fn hottest_sim_model(summary: &MslHotspotSummary) -> Option<(&str, f64)> {
    summary
        .model_results
        .iter()
        .filter_map(|result| {
            result
                .sim_wall_seconds
                .map(|seconds| (result.model_name.as_str(), seconds))
        })
        .max_by(|(_, lhs), (_, rhs)| lhs.total_cmp(rhs))
}

fn latest_msl_results_path(root: &Path) -> PathBuf {
    root.join("target/msl/results/msl_results.json")
}

fn load_latest_msl_hotspot_summary(root: &Path) -> Result<MslHotspotSummary> {
    let results_path = latest_msl_results_path(root);
    let raw = fs::read_to_string(&results_path)
        .with_context(|| format!("failed to read {}", results_path.display()))?;
    serde_json::from_str(&raw)
        .with_context(|| format!("failed to parse {}", results_path.display()))
}

/// Coverage exemption: this runs the external `rumoca-msl-tools flamegraph`
/// profiler on full-MSL results, which no workspace test can drive; the
/// hotspot choice and summary loading it relies on are tested.
#[cfg_attr(coverage_nightly, coverage(off))]
pub(super) fn run_msl_hotspot_flamegraphs(root: &Path) -> Result<()> {
    let summary = load_latest_msl_hotspot_summary(root).with_context(|| {
        format!(
            "missing hotspot source data. Run the full MSL parity test first so {} exists.",
            latest_msl_results_path(root).display()
        )
    })?;
    let source_root = cached_msl_source_root(root)?;

    let Some((compile_model, compile_seconds)) = hottest_compile_model(&summary) else {
        anyhow::bail!("latest MSL results did not contain per-model compile timings");
    };
    println!(
        "Generating compile flamegraph for hottest model: {} ({:.2}s)",
        compile_model, compile_seconds
    );
    run_flamegraph(compile_model, "compile", &source_root)?;

    let Some((sim_model, sim_seconds)) = hottest_sim_model(&summary) else {
        anyhow::bail!("latest MSL results did not contain per-model simulation timings");
    };
    println!(
        "Generating simulation flamegraph for hottest model: {} ({:.2}s)",
        sim_model, sim_seconds
    );
    run_flamegraph(sim_model, "simulate", &source_root)
}

/// Shell out to the moved `rumoca-msl-tools flamegraph` bin. The hotspot
/// selection above stays light in `xtask`; only the compiler-linked flamegraph
/// generation runs in `rumoca-test-msl`.
///
/// Coverage exemption: it launches that external profiler, which no workspace
/// test can run.
#[cfg_attr(coverage_nightly, coverage(off))]
fn run_flamegraph(model: &str, mode: &str, source_root: &Path) -> Result<()> {
    run_forwarded_tool(
        "rumoca-test-msl",
        "rumoca-msl-tools",
        &[
            "flamegraph".to_string(),
            "--model".to_string(),
            model.to_string(),
            "--mode".to_string(),
            mode.to_string(),
            "--source-root".to_string(),
            source_root.to_string_lossy().into_owned(),
            "--freq".to_string(),
            "99".to_string(),
        ],
    )
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_latest_results_are_read_from_the_msl_results_directory() {
        let root = Path::new("/workspace");
        assert_eq!(
            latest_msl_results_path(root),
            PathBuf::from("/workspace/target/msl/results/msl_results.json")
        );
    }

    #[test]
    fn a_results_summary_loads_its_model_timings_and_a_missing_one_names_the_file() {
        let root = tempfile::tempdir().expect("tempdir");
        let missing = load_latest_msl_hotspot_summary(root.path()).unwrap_err();
        assert!(
            format!("{missing:#}").contains("msl_results.json"),
            "{missing:#}"
        );
        let path = latest_msl_results_path(root.path());
        fs::create_dir_all(path.parent().expect("parent")).expect("mkdir");
        fs::write(
            &path,
            r#"{"model_results": [{"model_name": "A", "compile_seconds": 2.0, "sim_wall_seconds": 5.0},
                {"model_name": "B", "compile_seconds": 3.0}]}"#,
        )
        .expect("write");
        let summary = load_latest_msl_hotspot_summary(root.path()).expect("loads");
        assert_eq!(hottest_compile_model(&summary), Some(("B", 3.0)));
        assert_eq!(hottest_sim_model(&summary), Some(("A", 5.0)));
    }
}
