#[cfg(test)]
mod tests;

use std::process::Command;

use super::*;

/// The parts of the full-MSL editor gate. They share no build, so CI runs
/// them as parallel jobs.
#[derive(Debug, Clone, Copy, PartialEq, Eq, clap::ValueEnum)]
pub(crate) enum LspMslGatePart {
    /// The LSP completion probes and API validation, the VS Code extension
    /// host smoke, and the VS Code surface scan.
    Editor,
    /// The headless browser smoke of the WASM package and the WASM surface
    /// scan.
    WasmBrowser,
}

/// Options of `verify lsp-msl-completion-timings`.
#[derive(Debug, clap::Args, Clone, Copy, PartialEq, Eq, Default)]
pub(crate) struct LspMslTimingsArgs {
    #[command(flatten)]
    pub(crate) runtime: crate::verify_cmd::VerifyEditorRuntimeArgs,
    /// Run one part of the gate; both run when omitted
    #[arg(long, value_enum)]
    pub(crate) part: Option<LspMslGatePart>,
    /// Serve the release full-web package already in `packages/rumoca/dist`
    /// to the browser smoke instead of building it; CI unpacks the npm
    /// package job's
    #[arg(long)]
    pub(crate) skip_wasm_build: bool,
}

pub(crate) fn run_lsp_msl_completion_timings(root: &Path, args: LspMslTimingsArgs) -> Result<()> {
    publication::run(root, |dir| {
        let msl_root = crate::verify_cmd::cached_msl_source_root(root)?;
        collect_report(root, &msl_root, args, dir)
    })
}

fn collect_report(
    root: &Path,
    msl_archive_root: &Path,
    args: LspMslTimingsArgs,
    report_dir: &Path,
) -> Result<LspMslCompletionBenchmarkReport> {
    let runs = |selected| args.part.is_none_or(|part| part == selected);
    let wasm_package = if args.skip_wasm_build {
        wasm_smoke::WasmSmokePackage::Built
    } else {
        wasm_smoke::WasmSmokePackage::Build
    };
    let mut report = initial_report(msl_source_root_paths(msl_archive_root)?);
    if runs(LspMslGatePart::Editor) {
        let lsp_binary = build_lsp_binary(root)?;
        report.lsp_binary = lsp_binary.display().to_string();
        for probe in FULL_MSL_COMPLETION_PROBES {
            report.probe_results.push(run_completion_probe(
                root,
                &lsp_binary,
                &report.modelica_paths,
                msl_archive_root,
                report_dir,
                *probe,
            )?);
        }
        report.lsp_api_validation = match run_lsp_api_validation(
            root,
            &lsp_binary,
            &report.modelica_paths,
            msl_archive_root,
            report_dir,
        ) {
            Ok(validation) => validation,
            Err(error) => {
                println!("{}", render_lsp_completion_table(&report));
                eprintln!("Partial completion report only: LSP API validation failed: {error}");
                return Err(error);
            }
        };
        report.vscode_runtime_smoke = run_vscode_runtime_smoke(
            root,
            msl_archive_root,
            report_dir,
            args.runtime.install_prereqs,
            args.runtime.require_runtimes,
        )?;
        report.vscode_surface_validation =
            build_surface_coverage_report(root, "VS Code", VSCODE_SURFACE_SPECS)?;
    }
    if runs(LspMslGatePart::WasmBrowser) {
        report.wasm_runtime_smoke = run_wasm_runtime_smoke(
            root,
            msl_archive_root,
            report_dir,
            args.runtime.require_runtimes,
            wasm_package,
        )?;
        report.wasm_surface_validation =
            build_surface_coverage_report(root, "WASM", WASM_SURFACE_SPECS)?;
    }

    Ok(report)
}

fn initial_report(modelica_paths: Vec<String>) -> LspMslCompletionBenchmarkReport {
    LspMslCompletionBenchmarkReport {
        lsp_binary: String::new(),
        modelica_paths,
        probe_results: Vec::new(),
        lsp_api_validation: empty_lsp_api_validation_report(),
        vscode_runtime_smoke: empty_runtime_smoke_report("VS Code"),
        wasm_runtime_smoke: empty_runtime_smoke_report("WASM"),
        wasm_surface_validation: empty_surface_coverage_report("WASM"),
        vscode_surface_validation: empty_surface_coverage_report("VS Code"),
    }
}

fn empty_lsp_api_validation_report() -> LspApiValidationReport {
    LspApiValidationReport {
        operations: Vec::new(),
        warm_latency_snapshot: WarmLatencySnapshot {
            measurements: Vec::new(),
        },
    }
}

fn empty_runtime_smoke_report(area: &str) -> RuntimeSmokeReport {
    RuntimeSmokeReport {
        area: area.to_string(),
        status: "not-run".to_string(),
        note: "not run".to_string(),
        entries: Vec::new(),
    }
}

fn empty_surface_coverage_report(area: &str) -> SurfaceCoverageReport {
    SurfaceCoverageReport {
        area: area.to_string(),
        entries: Vec::new(),
    }
}

fn build_lsp_binary(root: &Path) -> Result<PathBuf> {
    println!("Building rumoca-lsp (debug)...");
    let mut cargo_build = Command::new("cargo");
    cargo_build
        .arg("build")
        .arg("--bin")
        .arg("rumoca-lsp")
        .current_dir(root);
    run_status_quiet(cargo_build)?;
    built_lsp_binary(root)
}

fn built_lsp_binary(root: &Path) -> Result<PathBuf> {
    let lsp_binary = crate::verify_cmd::cargo_target_dir(root)
        .join("debug")
        .join(exe_name("rumoca-lsp"));
    ensure!(
        lsp_binary.is_file(),
        "missing rumoca-lsp binary at {}",
        lsp_binary.display()
    );
    Ok(lsp_binary)
}

fn msl_source_root_paths(msl_archive_root: &Path) -> Result<Vec<String>> {
    let mut paths = Vec::new();
    for path in [
        msl_archive_root.join("Modelica 4.1.0"),
        msl_archive_root.join("ModelicaServices 4.1.0"),
        msl_archive_root.join("Complex.mo"),
    ] {
        ensure!(
            path.exists(),
            "missing required MSL path {}",
            path.display()
        );
        paths.push(canonicalize_string(&path)?);
    }
    Ok(paths)
}
