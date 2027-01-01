//! External comparisons use an upstream roster, without modifying the MSL
//! quality baseline or interpreting a compile failure as an absent target.
use super::*;
use rumoca_test_msl::msl_tools::band_table::{self, BandTableRunScope};

pub(super) fn sources(root: &Path) -> io::Result<Vec<PathBuf>> {
    let mut files = Vec::new();
    for entry in fs::read_dir(root)? {
        let path = entry?.path();
        if path.is_dir() {
            let package = path.join("package.mo");
            files.extend(
                rumoca_compile::parsing::collect_compile_unit_source_files(&package)
                    .map_err(io::Error::other)?,
            );
        }
    }
    files.sort();
    Ok(files)
}

pub(super) fn targets() -> Result<Vec<String>, String> {
    let path = sim_targets_file_override().ok_or("missing library target file")?;
    let names = load_target_model_names(&path)?;
    if names.is_empty()
        || names
            .iter()
            .any(|name| !rumoca_core::is_plain_class_path(name))
    {
        return Err("expected a list of qualified Modelica identifiers".into());
    }
    Ok(names)
}

pub(super) fn compare(summary: &MslSummary) -> io::Result<()> {
    require_measurable_msl_run(summary)?;
    let dir = msl_results_dir();
    fs::create_dir_all(&dir)?;
    fs::write(dir.join("msl_results.json"), serde_json::to_vec(summary)?)?;
    let targets = dir.join(GENERATED_SIM_TARGETS_FILE_REL);
    fs::write(&targets, serde_json::to_vec(&summary.sim_target_models)?)?;
    run_library_reference(&targets)?;
    let trace: serde_json::Value =
        serde_json::from_slice(&fs::read(dir.join("sim_trace_comparison.json"))?)?;
    if trace["models_compared"] == 0
        && trace["models"]
            .as_object()
            .is_some_and(|rows| rows.is_empty())
    {
        println!("No comparable traces. Library parity is unmeasured.");
        return Ok(());
    }
    let saved = band_table::persist_band_table(&dir, BandTableRunScope::Partial)
        .map_err(io::Error::other)?;
    if let Some(reason) = saved.not_persisted_reason {
        return Err(io::Error::other(reason));
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn installed_sources_include_opt_in_packages_and_skip_non_package_resources() {
        let dir = tempfile::tempdir().unwrap();
        let package = dir.path().join("Buildings 13");
        let resources = package.join("Resources");
        fs::create_dir_all(&resources).unwrap();
        fs::write(
            package.join("package.mo"),
            "package Buildings end Buildings;",
        )
        .unwrap();
        fs::write(
            package.join("Obsolete.mo"),
            "within Buildings; model Obsolete end Obsolete;",
        )
        .unwrap();
        fs::write(resources.join("broken.mo"), "not a source file").unwrap();
        let files = sources(dir.path()).unwrap();
        assert_eq!(files.len(), 2);
        assert!(files.iter().all(|p| !p.starts_with(&resources)));
    }
}
