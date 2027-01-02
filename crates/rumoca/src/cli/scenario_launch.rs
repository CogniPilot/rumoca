//! Shared launch checks for `sim check` and `sim --config`.
use anyhow::{Context, Result, bail};
use rumoca_compile::scenario::ScenarioViewerMode;
use rumoca_sim::scenario_config::SimulationConfig;
use serde::Deserialize;
use serde::de::value::{Error, StrDeserializer};
use std::path::Path;

pub(super) fn load(path: &str) -> Result<SimulationConfig> {
    let config = SimulationConfig::load(Path::new(path))
        .with_context(|| format!("Load simulation config: {path}"))?;
    // The scheduled runner stores the mode as text. Decode it with the editor's
    // wire type without reopening the file or maintaining a second vocabulary.
    if let Some(mode) = config.viewer.as_ref().and_then(|v| v.mode.as_deref()) {
        let mode = ScenarioViewerMode::deserialize(StrDeserializer::<Error>::new(mode))
            .with_context(|| format!("Invalid [viewer].mode in {path}"))?;
        // Only the scheduled path can announce a viewer. Never silently run a
        // batch job when the selected scenario explicitly requires that surface.
        if mode == ScenarioViewerMode::ExternalWeb && !config.requires_scheduled_loop() {
            bail!(
                "{path}: [viewer].mode = \"external_web\" requires a scheduled simulation. \
                 Configure scenario I/O or use \"results_panel\" for a batch run."
            );
        }
    }
    Ok(config)
}

#[cfg(test)]
mod tests {
    use crate::cli::{Cli, run};
    use clap::Parser;

    #[test]
    fn viewer_launch_is_checked_before_model_loading() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("rumoca-scenario.toml");
        let file = path.to_str().unwrap();
        let base = "[rumoca]\nversion='1'\ntask='simulate'\n[model]\nfile='missing.mo'\nname='M'\n[sim]\ndt=0.1\nt_end=1.0\n";
        let check = || run(Cli::try_parse_from(["rumoca", "sim", "check", "-c", file]).unwrap());
        for mode in ["typo", "external_web"] {
            std::fs::write(&path, format!("{base}[viewer]\nmode='{mode}'\n")).unwrap();
            let launch = run(Cli::try_parse_from(["rumoca", "sim", "-c", file]).unwrap());
            for result in [check(), launch] {
                let error = result.unwrap_err();
                assert!(error.to_string().contains("[viewer].mode"), "{error:#}");
            }
        }
        for suffix in [
            "",
            "[viewer]\nmode='results_panel'\nprefer_external=true\n",
            "[viewer]\nmode='external_web'\n[input]\nmode='keyboard'\n[signals]\n",
        ] {
            std::fs::write(&path, format!("{base}{suffix}")).unwrap();
            check().unwrap();
        }
    }
}
