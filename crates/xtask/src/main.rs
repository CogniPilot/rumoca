#![cfg_attr(coverage_nightly, feature(coverage_attribute))]

mod benchmark_cmd;
mod ci_cmd;
mod compile_ceilings;
mod compile_cost;
mod completion_cmd;
mod coverage_analysis;
mod coverage_gate;
mod coverage_profile_check;
mod coverage_run_cmd;
mod crate_dag_cmd;
mod docs_cmd;
mod http_fetch;
mod library_compile_times;
mod licenses_cmd;
mod lsp_benchmark_cmd;
#[cfg(test)]
mod main_tests;
mod modelica_dependency_cache;
mod playground_cmd;
mod python_cmd;
mod release_cmd;
mod repo_cli_cmd;
mod resource_budget;
mod review_packet_cmd;
mod review_scan_cmd;
mod static_server;
mod test_cmd;
mod util;
mod verify_cmd;
mod vscode_cmd;
mod vscode_python_env;
mod wasm_smoke;
mod wasm_tooling;

use anyhow::{Context, Result, bail, ensure};
use clap::{Args, CommandFactory, Parser, Subcommand, ValueEnum};
use completion_cmd::CompletionsArgs;
use coverage_analysis::{
    CallsiteIndex, build_workspace_callsite_index, count_callsites_same_file,
    cov_function_identity, cov_function_start_line, demangle_cov_function_name,
    extract_symbol_name, is_opaque_symbol_name, owner_decision_for_label, package_for_filename,
    relativize_path, render_coverage_trim_report,
};
use coverage_gate::CoverageGateArgs;
use crate_dag_cmd::CrateDagArgs;
use docs_cmd::DocsArgs;
use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};
use std::env;
use std::ffi::OsStr;
use std::fs;
use std::io::{BufRead, BufReader};
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};
use verify_cmd::VerifyArgs;

use xtask::web_assets;

#[derive(Debug, Parser)]
#[command(name = "xtask")]
#[command(about = "Rumoca developer command (run via `cargo xtask <SUBCOMMAND>`)")]
#[command(version)]
struct Cli {
    #[command(subcommand)]
    command: Commands,
}

#[derive(Debug, Subcommand)]
enum Commands {
    /// Identify and evaluate a target machine's execution costs
    Compute(benchmark_cmd::compute::Args),
    /// Run verification jobs used locally and in CI
    Verify(VerifyArgs),
    /// VS Code extension workflows
    Vscode(VscodeArgs),
    /// Shared browser asset workflows
    Web(WebArgs),
    /// Playground workflows
    Playground(PlaygroundArgs),
    /// Python binding workflows
    Python(PythonArgs),
    /// Coverage generation, reporting, and policy gates
    Coverage(CoverageArgs),
    /// Documentation book and rustdoc workflows
    Docs(DocsArgs),
    /// Repository maintenance, packaging, and release workflows
    Repo(RepoArgs),
    /// Read-only views of the hosted CI (through the `gh` CLI)
    Ci(ci_cmd::CiArgs),
    /// Regenerate or check infra/licenses/THIRD_PARTY_NOTICES.md with cargo-about
    Licenses(licenses_cmd::LicensesArgs),
}

#[derive(Debug, Args, Clone)]
struct CheckRustFileLinesArgs {
    /// Maximum allowed lines in a Rust source file
    #[arg(long, default_value_t = 2000)]
    max_lines: usize,
    /// Check all tracked Rust files instead of only staged files
    #[arg(long)]
    all_files: bool,
}

#[derive(Debug, Args, Clone)]
struct BuildPythonArgs {
    /// Build release wheel and install it
    #[arg(long)]
    release: bool,
}

#[derive(Debug, Args, Clone)]
struct VscodeBuildArgs {
    /// Package only; do not install the extension locally
    #[arg(long)]
    no_install: bool,
    /// Use system rumoca-lsp; skip cargo build/copy
    #[arg(long, short = 's')]
    system: bool,
}

#[derive(Debug, Args, Clone)]
struct VscodePackageArgs {
    /// Release package target
    #[arg(long, value_enum)]
    target: vscode_cmd::VscodePackageTarget,
    /// On Debian/Ubuntu, install musl-tools automatically when required
    #[arg(long)]
    install_musl_tools: bool,
}

#[derive(Debug, Args, Clone)]
struct VscodeInstallCheckArgs {
    /// Reuse the latest existing VSIX instead of rebuilding/packaging
    #[arg(long)]
    no_build: bool,
    /// Use system rumoca-lsp when rebuilding the VSIX
    #[arg(long, short = 's')]
    system: bool,
    /// Root directory for the isolated VS Code profile
    #[arg(long, value_name = "DIR")]
    profile_root: Option<PathBuf>,
    /// Modelica file to open after installing the VSIX
    #[arg(long, value_name = "FILE")]
    document: Option<PathBuf>,
    /// Install the VSIX into the isolated profile without opening VS Code
    #[arg(long)]
    no_open: bool,
}

#[derive(Debug, Args, Clone)]
struct VscodeHostArgs {
    /// Skip rebuilding/copying rumoca-lsp into packages/vscode/bin
    #[arg(long)]
    skip_lsp_build: bool,
    /// Skip TypeScript esbuild watch process
    #[arg(long)]
    no_ts_watch: bool,
    /// Directory to open in the Extension Development Host (defaults to examples/)
    #[arg(long, short = 'w', value_name = "DIR")]
    workspace_dir: Option<PathBuf>,
}

#[derive(Debug, Args, Clone)]
struct VscodeArgs {
    #[command(subcommand)]
    command: VscodeCommand,
}

#[derive(Debug, Subcommand, Clone)]
enum VscodeCommand {
    /// Build/package/install the VS Code extension
    Build(VscodeBuildArgs),
    /// Package a platform-specific VSIX with bundled release binaries
    Package(VscodePackageArgs),
    /// Build/package the VSIX if needed, install it into an isolated profile, and open a .mo file
    InstallCheck(VscodeInstallCheckArgs),
    /// VS Code extension verification gate
    Test,
    /// Watch Rust/TypeScript and launch the Extension Development Host
    Edit(VscodeHostArgs),
}

#[derive(Debug, Args, Clone)]
struct WebArgs {
    #[command(subcommand)]
    command: WebCommand,
}

#[derive(Debug, Subcommand, Clone)]
enum WebCommand {
    /// Install npm dependencies if needed and rebuild packages/rumoca-web/vendor
    Build,
}

#[derive(Debug, Args, Clone)]
struct PlaygroundArgs {
    #[command(subcommand)]
    command: PlaygroundCommand,
}

#[derive(Debug, Args, Clone)]
struct PlaygroundBuildArgs {
    /// Build with wasm-pack --dev for faster local iteration
    #[arg(long)]
    dev: bool,
    /// Feature preset for the wasm package
    #[arg(long, value_enum, default_value_t = WasmVariant::FullWeb)]
    variant: WasmVariant,
    /// Enable wasm-rayon
    #[arg(long)]
    rayon: bool,
    /// Also create an npm tarball in addition to building
    #[arg(long)]
    pack: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, ValueEnum)]
enum WasmVariant {
    Core,
    SimDiffsol,
    SimRk45,
    FullWeb,
}

#[derive(Debug, Subcommand, Clone)]
enum PlaygroundCommand {
    /// Build the playground WASM bundle
    Build(PlaygroundBuildArgs),
    /// Playground verification gate
    Test(playground_cmd::PlaygroundTestArgs),
    /// Build and serve the playground
    Edit(PlaygroundEditArgs),
    /// Clean generated WASM artifacts
    Clean,
}

#[derive(Debug, Args, Clone)]
struct PlaygroundEditArgs {
    /// Override serve port (default: PORT env or 8080)
    #[arg(long)]
    port: Option<u16>,
    /// Build and serve the threaded wasm-rayon package
    #[arg(long)]
    rayon: bool,
    /// Serve an already-built bundle without rebuilding it. Requires a prior
    /// `cargo xtask playground build` for the matching variant. Used by the
    /// browser-smoke harness, which pre-builds and only needs a server.
    #[arg(long)]
    skip_build: bool,
}

#[derive(Debug, Args, Clone)]
struct PythonArgs {
    #[command(subcommand)]
    command: PythonCommand,
}

#[derive(Debug, Subcommand, Clone)]
enum PythonCommand {
    /// Build/install Python bindings via maturin
    Build(BuildPythonArgs),
    /// Verify the public API through an isolated installed wheel
    Test(python_cmd::PythonTestArgs),
}

#[derive(Debug, Args, Clone)]
struct CoverageArgs {
    #[command(subcommand)]
    command: CoverageCommand,
}

#[derive(Debug, Subcommand, Clone)]
enum CoverageCommand {
    /// Generate standardized unified workspace coverage artifacts in target/llvm-cov
    Run(CoverageRunArgs),
    /// Generate per-package inventory and trim candidates from unified workspace llvm-cov JSON
    Report(CoverageReportArgs),
    /// Fail on new functions no test executes and on a workspace line-coverage drop
    Gate(CoverageGateArgs),
}

#[derive(Debug, Args, Clone)]
struct CoverageRunArgs {
    /// Reuse llvm-cov artifacts between runs for faster iteration.
    #[arg(long)]
    no_clean: bool,
    /// Restrict coverage run to selected workspace package(s).
    #[arg(long = "package", short = 'p')]
    packages: Vec<String>,
    /// Have Cargo report how long each crate of the instrumented build
    /// took, in `target/llvm-cov-target/cargo-timings`.
    #[arg(long)]
    timings: bool,
}

#[derive(Debug, Args, Clone)]
struct CoverageReportArgs {
    /// Workspace package(s) to report. If omitted, all workspace packages are shown.
    #[arg(long = "package", short = 'p')]
    packages: Vec<String>,
    /// Number of lowest-coverage files to include per package.
    #[arg(long, default_value_t = 10)]
    top_files: usize,
    /// "Near-zero" callsite threshold for dead helper detection.
    #[arg(long, default_value_t = 1)]
    near_zero_callsites: usize,
}

#[derive(Debug, Args, Clone)]
struct ReleaseArgs {
    /// Release version (X.Y.Z)
    version: String,
    /// Dry-run: print actions without writing files
    #[arg(long)]
    dry_run: bool,
    /// Allow dirty working tree
    #[arg(long)]
    allow_dirty: bool,
    /// Create commit after version bump
    #[arg(long)]
    commit: bool,
    /// Create git tag vX.Y.Z
    #[arg(long)]
    tag: bool,
    /// Push main and tag in one git push (implies --commit --tag). Heavy build
    /// jobs and deploy are gated to the tag ref, so the release builds once.
    #[arg(long)]
    push: bool,
}

#[derive(Debug, Args, Clone)]
struct RepoArgs {
    #[command(subcommand)]
    command: RepoCommand,
}

#[derive(Debug, Subcommand, Clone)]
enum RepoCommand {
    /// Install/update the xtask CLI (cargo xtask) and shell completions
    Cli(RepoCliArgs),
    /// Ubuntu/Debian helper commands for local developer prerequisites
    Ubuntu(RepoUbuntuArgs),
    /// Repository git hook workflows
    Hooks(RepoHooksArgs),
    /// Workspace graphing utilities
    Graph(RepoGraphArgs),
    /// MSL/OMC reference, baseline, and parity-maintenance tooling
    Msl(RepoMslArgs),
    /// Download and validate CMM package caches used by examples
    Cmm(modelica_dependency_cache::CmmArgs),
    /// Download and validate Modelica dependency caches used by examples
    ModelicaDeps(modelica_dependency_cache::ModelicaDepsArgs),
    /// Shell completion workflows
    Completions(RepoCompletionsArgs),
    /// Release version bump, optional commit/tag/push
    Release(ReleaseArgs),
    /// Repository policy helpers
    Policy(RepoPolicyArgs),
    /// Run automated review scanners over a git diff
    ReviewScan(review_scan_cmd::ReviewScanArgs),
    /// Generate a Markdown review packet for a git diff
    ReviewPacket(review_packet_cmd::ReviewPacketArgs),
    /// Hold models to the one compile-time line, and record its exception list
    CompileCeilings(compile_ceilings::CompileCeilingsArgs),
}

#[derive(Debug, Args, Clone)]
struct RepoCliArgs {
    #[command(subcommand)]
    command: RepoCliCommand,
}

#[derive(Debug, Subcommand, Clone)]
enum RepoCliCommand {
    /// Install/update the xtask launcher AND its shell completions (superset of
    /// `repo completions install`)
    Install(RepoCliInstallArgs),
}

#[derive(Debug, Args, Clone)]
struct RepoCliInstallArgs {
    /// Also persist the cargo bin directory into your shell PATH configuration
    #[arg(long)]
    path: bool,
}

#[derive(Debug, Args, Clone)]
struct RepoCompletionsArgs {
    #[command(subcommand)]
    command: RepoCompletionsCommand,
}

#[derive(Debug, Subcommand, Clone)]
enum RepoCompletionsCommand {
    /// Print a shell completion script to stdout
    Print(CompletionsArgs),
    /// Install completions only (the subset of `repo cli install` that skips the
    /// launcher)
    Install(RepoCompletionsInstallArgs),
}

#[derive(Debug, Args, Clone)]
struct RepoCompletionsInstallArgs {
    /// Shell to install for; defaults to the current shell when omitted
    #[arg(value_enum)]
    shell: Option<completion_cmd::ShellKind>,
}

#[derive(Debug, Args, Clone)]
struct RepoHooksArgs {
    #[command(subcommand)]
    command: RepoHooksCommand,
}

#[derive(Debug, Args, Clone)]
struct RepoUbuntuArgs {
    #[command(subcommand)]
    command: RepoUbuntuCommand,
}

#[derive(Debug, Subcommand, Clone)]
enum RepoUbuntuCommand {
    /// Install headless VS Code smoke prerequisites (`xvfb`, `xauth`) via apt
    InstallVscodeSmokePrereqs(RepoUbuntuInstallArgs),
}

#[derive(Debug, Args, Clone)]
struct RepoUbuntuInstallArgs {
    /// Skip `apt-get update` before installing packages
    #[arg(long)]
    no_update: bool,
}

#[derive(Debug, Subcommand, Clone)]
enum RepoHooksCommand {
    /// Configure repository git hooks
    Install,
}

#[derive(Debug, Args, Clone)]
struct RepoGraphArgs {
    #[command(subcommand)]
    command: RepoGraphCommand,
}

#[derive(Debug, Subcommand, Clone)]
enum RepoGraphCommand {
    /// Generate workspace crate dependency DAG plots (html/dot/svg/png)
    Crates(CrateDagArgs),
}

#[derive(Debug, Args, Clone)]
struct RepoMslArgs {
    /// Subcommand + arguments forwarded verbatim to the `rumoca-msl-tools` bin
    /// (in `rumoca-test-msl`, which links the compiler). Run
    /// `cargo xtask repo msl -- --help` to list its subcommands.
    #[arg(trailing_var_arg = true, allow_hyphen_values = true)]
    forwarded: Vec<String>,
}

#[derive(Debug, Args, Clone)]
struct RepoPolicyArgs {
    #[command(subcommand)]
    command: RepoPolicyCommand,
}

#[derive(Debug, Subcommand, Clone)]
enum RepoPolicyCommand {
    /// Check max line count for Rust files (SPEC_0021)
    RustFileLines(CheckRustFileLinesArgs),
}

fn main() -> Result<()> {
    let cli = Cli::parse();
    match cli.command {
        Commands::Compute(args) => benchmark_cmd::compute::run(&repo_root(), &args),
        Commands::Verify(args) => verify_cmd::run(args, &repo_root()),
        Commands::Vscode(args) => cmd_vscode(args),
        Commands::Web(args) => cmd_web(args),
        Commands::Playground(args) => cmd_playground(args),
        Commands::Python(args) => cmd_python(args),
        Commands::Coverage(args) => cmd_coverage(args),
        Commands::Docs(args) => docs_cmd::run(args, &repo_root()),
        Commands::Repo(args) => cmd_repo(args),
        Commands::Ci(args) => ci_cmd::run(args, &mut ci_cmd::gh),
        Commands::Licenses(args) => {
            licenses_cmd::run(&repo_root(), &args, &mut licenses_cmd::render)
        }
    }
}

fn cmd_vscode(args: VscodeArgs) -> Result<()> {
    match args.command {
        VscodeCommand::Build(args) => vscode_cmd::build_vscode_ext(args),
        VscodeCommand::Package(args) => vscode_cmd::package_vscode_ext(args),
        VscodeCommand::InstallCheck(args) => vscode_cmd::install_check_vscode_ext(args),
        VscodeCommand::Test => vscode_cmd::run_vscode_ci(&repo_root()),
        VscodeCommand::Edit(args) => vscode_cmd::vscode_dev(args),
    }
}

fn cmd_web(args: WebArgs) -> Result<()> {
    match args.command {
        WebCommand::Build => {
            let vendor_dir = web_assets::build_web_vendor_assets(&repo_root())?;
            println!("Built web vendor assets: {}", vendor_dir.display());
            Ok(())
        }
    }
}

fn cmd_playground(args: PlaygroundArgs) -> Result<()> {
    match args.command {
        PlaygroundCommand::Build(args) => cmd_build_playground(args),
        PlaygroundCommand::Test(args) => playground_cmd::run_test_gate(&repo_root(), args),
        PlaygroundCommand::Edit(args) => {
            let root = repo_root();
            let rayon = args.rayon;
            playground_cmd::stage_playground_vendor_assets(&root)?;
            modelica_dependency_cache::ensure_cmm_library(&root, false)?;
            let pkg_subdir =
                wasm_build_subdir_name(WasmBuildProfile::Release, WasmVariant::FullWeb, rayon);
            if args.skip_build {
                // Serve the pre-built bundle as-is. Rebuilding here would repeat
                // wasm-bindgen/wasm-opt on the full-web bundle (~2 min) and blow
                // the browser-smoke server's readiness window; that caller has
                // built the dist first, or serves the npm package CI unpacked.
                playground_cmd::ensure_built_playground_bundle(&root, &pkg_subdir)?;
            } else {
                ensure_wasm_deps(&root)?;
                build_wasm(
                    &root,
                    WasmBuildProfile::Release,
                    WasmVariant::FullWeb,
                    rayon,
                    false,
                    false,
                )?;
            }
            serve_wasm(&root, args.port, &pkg_subdir)
        }
        PlaygroundCommand::Clean => clean_wasm(&repo_root()),
    }
}

fn cmd_python(args: PythonArgs) -> Result<()> {
    match args.command {
        PythonCommand::Build(args) => cmd_build_python(args),
        PythonCommand::Test(args) => python_cmd::run(args),
    }
}

fn cmd_coverage(args: CoverageArgs) -> Result<()> {
    match args.command {
        CoverageCommand::Run(args) => cmd_coverage_run(args),
        CoverageCommand::Report(args) => cmd_coverage_report(args),
        CoverageCommand::Gate(args) => cmd_coverage_gate(args),
    }
}

fn cmd_repo(args: RepoArgs) -> Result<()> {
    match args.command {
        RepoCommand::Cli(args) => match args.command {
            RepoCliCommand::Install(args) => repo_cli_cmd::cmd_install_xtask_cli(args),
        },
        RepoCommand::Ubuntu(args) => match args.command {
            RepoUbuntuCommand::InstallVscodeSmokePrereqs(args) => {
                repo_cli_cmd::cmd_install_ubuntu_vscode_smoke_prereqs(args)
            }
        },
        RepoCommand::Hooks(args) => match args.command {
            RepoHooksCommand::Install => cmd_install_git_hooks(),
        },
        RepoCommand::Graph(args) => match args.command {
            RepoGraphCommand::Crates(args) => crate_dag_cmd::run(&repo_root(), args),
        },
        RepoCommand::Msl(args) => {
            run_forwarded_tool("rumoca-test-msl", "rumoca-msl-tools", &args.forwarded)
        }
        RepoCommand::Cmm(args) => modelica_dependency_cache::run_cmm_command(args, &repo_root()),
        RepoCommand::ModelicaDeps(args) => {
            modelica_dependency_cache::run_modelica_deps_command(args, &repo_root())
        }
        RepoCommand::Completions(args) => match args.command {
            RepoCompletionsCommand::Print(args) => {
                let mut command = Cli::command();
                completion_cmd::run(args, &mut command)
            }
            RepoCompletionsCommand::Install(args) => {
                repo_cli_cmd::cmd_install_shell_completions(args)
            }
        },
        RepoCommand::Release(args) => release_cmd::cmd_release(args),
        RepoCommand::Policy(args) => match args.command {
            RepoPolicyCommand::RustFileLines(args) => cmd_check_rust_file_lines(args),
        },
        RepoCommand::ReviewScan(args) => review_scan_cmd::run(args, &repo_root()),
        RepoCommand::ReviewPacket(args) => review_packet_cmd::run(args, &repo_root()),
        RepoCommand::CompileCeilings(args) => compile_ceilings::run(args, &repo_root()),
    }
}

fn repo_root() -> PathBuf {
    // Relocatable: a prebuilt (Nix/crane) xtask bakes the build-sandbox manifest
    // dir, which is gone at runtime, so resolve the workspace root by walking up
    // from the CWD to the `[workspace]` Cargo.toml. This also covers a normal
    // `cargo xtask` (CWD is at/under the workspace root); it falls back to the
    // compile-time manifest dir if the CWD isn't inside a rumoca workspace.
    fn workspace_root_from_cwd() -> Option<PathBuf> {
        let cwd = std::env::current_dir().ok()?;
        cwd.ancestors()
            .find(|dir| {
                let manifest = dir.join("Cargo.toml");
                manifest.is_file()
                    && std::fs::read_to_string(&manifest)
                        .map(|s| s.contains("[workspace]"))
                        .unwrap_or(false)
            })
            .map(std::path::Path::to_path_buf)
    }
    let root = workspace_root_from_cwd()
        .unwrap_or_else(|| util::workspace_root_from_manifest_dir(env!("CARGO_MANIFEST_DIR")));
    root.canonicalize().unwrap_or(root)
}

/// Shell out to a bin in a compiler-linked crate, forwarding args + stdio + exit
/// status. This is how `xtask` stays free of any `rumoca-*` dependency: the heavy
/// stack such a bin links compiles only when that bin is actually invoked, not on
/// every `cargo xtask`. Runs `cargo run` from the workspace root; the profile
/// matches a plain `cargo xtask` (debug), preserving the prior in-process behavior.
pub(crate) fn run_forwarded_tool(package: &str, bin: &str, forwarded: &[String]) -> Result<()> {
    // No `--quiet`: the first invocation compiles the heavy compiler stack this
    // bin links (~minutes), and cargo's progress on stderr is what keeps that from
    // looking like a hang. The tool's own stdout stays clean for piping.
    let mut cmd = Command::new("cargo");
    cmd.current_dir(repo_root())
        .arg("run")
        .arg("--package")
        .arg(package)
        .arg("--bin")
        .arg(bin)
        .arg("--")
        .args(forwarded);
    run_status(cmd)
}

fn is_windows() -> bool {
    cfg!(windows)
}

pub(crate) fn exe_name(base: &str) -> String {
    if is_windows() {
        format!("{base}.exe")
    } else {
        base.to_string()
    }
}

pub(crate) fn run_status(mut command: Command) -> Result<()> {
    resource_budget::apply_to_child(&mut command);
    let rendered = format!("{command:?}");
    let status = command
        .status()
        .with_context(|| format!("failed to run command: {rendered}"))?;
    if !status.success() {
        bail!("command failed (status={status}): {rendered}");
    }
    Ok(())
}

pub(crate) fn run_status_quiet(mut command: Command) -> Result<()> {
    resource_budget::apply_to_child(&mut command);
    let rendered = format!("{command:?}");
    let output = command
        .output()
        .with_context(|| format!("failed to run command: {rendered}"))?;
    if !output.status.success() {
        let stdout = String::from_utf8_lossy(&output.stdout);
        let stderr = String::from_utf8_lossy(&output.stderr);
        bail!(
            "command failed (status={}): {}\nstdout:\n{}\nstderr:\n{}",
            output.status,
            rendered,
            stdout,
            stderr
        );
    }
    Ok(())
}

fn run_capture(mut command: Command) -> Result<String> {
    resource_budget::apply_to_child(&mut command);
    let rendered = format!("{command:?}");
    let output = command
        .output()
        .with_context(|| format!("failed to run command: {rendered}"))?;
    if !output.status.success() {
        bail!(
            "command failed (status={}): {}\n{}",
            output.status,
            rendered,
            String::from_utf8_lossy(&output.stderr)
        );
    }
    Ok(String::from_utf8_lossy(&output.stdout).into_owned())
}

pub(crate) fn command_exists(program: &str) -> bool {
    Command::new(program)
        .arg("--version")
        .stdout(Stdio::null())
        .stderr(Stdio::null())
        .status()
        .is_ok_and(|status| status.success())
}

fn cmd_check_rust_file_lines(args: CheckRustFileLinesArgs) -> Result<()> {
    let root = repo_root();
    let mut cmd = Command::new("git");
    if args.all_files {
        cmd.arg("ls-files")
            .arg("-z")
            .arg("--")
            .arg("*.rs")
            .current_dir(&root);
    } else {
        cmd.arg("diff")
            .arg("--cached")
            .arg("--name-only")
            .arg("--diff-filter=ACMR")
            .arg("-z")
            .arg("--")
            .arg("*.rs")
            .current_dir(&root);
    }
    let output = cmd.output().context("failed to query Rust files")?;
    ensure!(
        output.status.success(),
        "git diff failed: {}",
        String::from_utf8_lossy(&output.stderr)
    );

    let mut rust_files = output
        .stdout
        .split(|byte| *byte == 0)
        .filter(|chunk| !chunk.is_empty())
        .filter_map(|chunk| std::str::from_utf8(chunk).ok())
        .collect::<Vec<_>>();
    rust_files.sort_unstable();

    if rust_files.is_empty() {
        if args.all_files {
            println!("Rust file line-count check: no tracked Rust files.");
        } else {
            println!("Rust file line-count check: no staged Rust files.");
        }
        return Ok(());
    }

    let mut violations = Vec::new();
    for rel in rust_files {
        if is_line_count_excluded_rust_file(rel) {
            continue;
        }
        let path = root.join(rel);
        if !path.is_file() {
            continue;
        }
        let file =
            fs::File::open(&path).with_context(|| format!("failed to open {}", path.display()))?;
        let line_count = BufReader::new(file).lines().count();
        let max_allowed = args.max_lines;
        if line_count > max_allowed {
            violations.push((rel.to_string(), line_count, max_allowed));
        }
    }

    if violations.is_empty() {
        println!(
            "Rust file line-count check passed (max {} lines).",
            args.max_lines
        );
        return Ok(());
    }

    for (file, line_count, max_allowed) in &violations {
        eprintln!("ERROR: {file} has {line_count} lines (max allowed: {max_allowed}).");
    }
    bail!("Rust file line-count check failed. Split oversized Rust files before committing.");
}

fn is_line_count_excluded_rust_file(rel: &str) -> bool {
    let normalized = rel.replace('\\', "/");
    normalized.contains("/generated/")
}

fn cmd_install_git_hooks() -> Result<()> {
    let root = repo_root();
    for hook in ["pre-commit", "pre-push"] {
        let hook_path = root.join(".githooks").join(hook);
        ensure!(hook_path.is_file(), "missing hook: {}", hook_path.display());
        make_executable(&hook_path)?;
    }

    let mut cmd = Command::new("git");
    cmd.arg("config")
        .arg("core.hooksPath")
        .arg(root.join(".githooks"))
        .current_dir(&root);
    run_status(cmd)?;

    println!("Git hooks installed.");
    println!(
        "Configured core.hooksPath={}",
        root.join(".githooks").display()
    );
    println!("Installed hooks:\n  - pre-commit\n  - pre-push");
    Ok(())
}

fn cmd_build_python(args: BuildPythonArgs) -> Result<()> {
    let root = repo_root();
    let python_dir = root.join("crates/rumoca-bind-python");
    ensure!(
        python_dir.is_dir(),
        "missing python bindings dir: {}",
        python_dir.display()
    );
    ensure!(
        command_exists("maturin"),
        "maturin not found. Install with: pip install maturin"
    );

    if args.release {
        println!("Building release Python wheel...");
        let mut build = Command::new("maturin");
        let wheels_dir = verify_cmd::cargo_target_dir(&root).join("wheels");
        build
            .arg("build")
            .arg("--release")
            .arg("--out")
            .arg(&wheels_dir)
            .current_dir(&python_dir);
        run_status(build)?;

        let wheel = newest_file_with_ext(&wheels_dir, "whl")?.with_context(|| {
            format!(
                "no wheel found in {} after maturin build --release",
                wheels_dir.display()
            )
        })?;
        println!("Installing wheel {}...", wheel.display());
        let mut pip = Command::new("pip");
        pip.arg("install")
            .arg("--force-reinstall")
            .arg(&wheel)
            .current_dir(&root);
        run_status(pip)?;
    } else {
        println!("Building and installing Python package in development mode...");
        let mut develop = Command::new("maturin");
        develop.arg("develop").current_dir(&python_dir);
        run_status(develop)?;
    }

    let mut verify = Command::new("python");
    verify
        .arg("-c")
        .arg("import rumoca; print(rumoca.__version__)")
        .current_dir(&root);
    match verify.output() {
        Ok(output) if output.status.success() => {
            println!(
                "Installed rumoca Python version: {}",
                String::from_utf8_lossy(&output.stdout).trim()
            );
        }
        _ => {
            println!("Warning: could not verify installed Python package version.");
        }
    }

    Ok(())
}

fn cmd_coverage_run(args: CoverageRunArgs) -> Result<()> {
    let root = repo_root();
    ensure_cargo_llvm_cov_available(&root)?;
    let llvm_profdata = ensure_llvm_tools_preview_available(&root)?;

    let output_dir = root.join("target/llvm-cov");
    fs::create_dir_all(&output_dir)
        .with_context(|| format!("failed to create {}", output_dir.display()))?;

    // The feature-gated bind-wasm rows compile models against the pinned MSL
    // and CMM, the same libraries the workspace test lane ensures.
    modelica_dependency_cache::ensure_example_libraries(&root, false)?;
    let cargo_args = coverage_run_cmd::cargo_args(&args);
    let mut runbook = String::new();
    runbook.push_str("# rumoca coverage runbook\n");
    runbook.push_str("# generated by cargo xtask coverage run\n\n");
    let mut run_step = |label: &str, step_args: &[String]| -> Result<()> {
        println!("coverage: workspace ({label})");
        runbook.push_str("cargo ");
        runbook.push_str(&step_args.join(" "));
        runbook.push('\n');
        run_cargo_with_args(&root, step_args)
    };

    if let Some(clean) = &cargo_args.clean {
        run_step("clean", clean)?;
    }
    run_step("tests", &cargo_args.test)?;
    let profile_dir = coverage_profile_check::profile_dir(&root);
    let profiles = coverage_profile_check::check_profiles(
        &profile_dir,
        coverage_profile_check::llvm_profdata_reader(llvm_profdata),
    )?;
    println!("coverage: {profiles} raw profiles readable");
    run_step("report", &cargo_args.full_report)?;
    run_step("summary", &cargo_args.summary_report)?;

    let runbook_path = output_dir.join("coverage-commands.txt");
    fs::write(&runbook_path, runbook)
        .with_context(|| format!("failed to write {}", runbook_path.display()))?;

    println!("Coverage artifacts generated in {}", output_dir.display());
    println!("Runbook: {}", runbook_path.display());
    Ok(())
}

fn cmd_coverage_gate(args: CoverageGateArgs) -> Result<()> {
    coverage_gate::run(&repo_root(), &args)
}

#[derive(Debug, Clone)]
struct CoverageFileSummary {
    file: String,
    line_percent: f64,
    line_count: u64,
    line_covered: u64,
}

#[derive(Debug, Clone)]
struct CoverageCandidate {
    package: String,
    file: String,
    line: usize,
    demangled_function: String,
    symbol: Option<String>,
    visibility: String,
    has_cfg_attr: bool,
    callsites_same_file: Option<usize>,
    callsites_workspace: Option<usize>,
    callsites_other_crates: Option<usize>,
    triage_label: String,
    owner_decision: String,
}

#[derive(Debug, Clone)]
struct PackageCoverageInventory {
    package: String,
    lowest_files: Vec<CoverageFileSummary>,
    zero_count_functions_total: usize,
    candidates: Vec<CoverageCandidate>,
    triage_counts: BTreeMap<String, usize>,
}

#[derive(Debug, Clone)]
struct WorkspacePackageInfo {
    name: String,
    root_prefix: String,
}

type ZeroCoverageTotalsByPackage = HashMap<String, usize>;
type CandidateListsByPackage = HashMap<String, Vec<CoverageCandidate>>;

fn cmd_coverage_report(args: CoverageReportArgs) -> Result<()> {
    let root = repo_root();
    let output_dir = root.join("target/llvm-cov");
    ensure!(
        output_dir.is_dir(),
        "coverage output directory not found: {}. Run `cargo xtask coverage run` first.",
        output_dir.display()
    );
    let summary_path = output_dir.join("workspace-summary.json");
    let full_path = output_dir.join("workspace-full.json");
    ensure!(
        summary_path.is_file() && full_path.is_file(),
        "missing workspace coverage artifacts (expected {} and {}). Run `cargo xtask coverage run` first.",
        summary_path.display(),
        full_path.display()
    );

    let package_infos = workspace_package_infos(&root)?;
    let selected_packages = if args.packages.is_empty() {
        package_infos.clone()
    } else {
        let requested = args.packages.into_iter().collect::<BTreeSet<_>>();
        let package_map = package_infos
            .iter()
            .map(|info| (info.name.clone(), info.clone()))
            .collect::<BTreeMap<_, _>>();
        let mut selected = Vec::new();
        for package in requested {
            let Some(info) = package_map.get(&package) else {
                bail!("unknown workspace package in --package filter: {package}");
            };
            selected.push(info.clone());
        }
        selected
    };
    ensure!(
        !selected_packages.is_empty(),
        "no workspace packages available for coverage report"
    );
    let summary_json = read_json_file(&summary_path)?;
    let full_json = read_json_file(&full_path)?;

    let (inventories, all_candidates) = collect_coverage_inventories(
        &root,
        &selected_packages,
        &summary_json,
        &full_json,
        args.top_files,
        args.near_zero_callsites,
    )?;
    ensure!(
        all_candidates
            .iter()
            .all(|candidate| !candidate.owner_decision.is_empty()),
        "coverage report candidate generation produced empty owner decisions"
    );
    ensure!(
        all_candidates
            .iter()
            .all(|candidate| candidate.owner_decision != "untriaged"),
        "coverage report candidate generation produced untriaged owner decisions"
    );
    let (report_path, candidates_path) =
        write_coverage_report_artifacts(&output_dir, &inventories, &all_candidates)?;

    println!("Coverage inventory report: {}", report_path.display());
    println!("Trim candidates JSON: {}", candidates_path.display());
    Ok(())
}

fn collect_coverage_inventories(
    root: &Path,
    package_infos: &[WorkspacePackageInfo],
    summary_json: &serde_json::Value,
    full_json: &serde_json::Value,
    top_files: usize,
    near_zero_callsites: usize,
) -> Result<(Vec<PackageCoverageInventory>, Vec<CoverageCandidate>)> {
    let mut source_cache = HashMap::new();
    let callsite_index = build_workspace_callsite_index(root, package_infos)?;
    let mut inventories = Vec::new();
    let mut all_candidates = Vec::new();
    let mut files_by_package = summary_file_entries_by_package(root, package_infos, summary_json)?;
    let (zero_totals_by_package, mut candidates_by_package) = zero_count_candidates_by_package(
        root,
        package_infos,
        full_json,
        near_zero_callsites,
        &mut source_cache,
        &callsite_index,
    )?;

    for package in package_infos {
        let mut lowest_files = files_by_package.remove(&package.name).unwrap_or_default();
        lowest_files.sort_by(|a, b| {
            a.line_percent
                .total_cmp(&b.line_percent)
                .then(a.file.cmp(&b.file))
        });
        lowest_files.truncate(top_files);

        let mut candidates = candidates_by_package
            .remove(&package.name)
            .unwrap_or_default();
        candidates.sort_by(|a, b| {
            a.file
                .cmp(&b.file)
                .then(a.line.cmp(&b.line))
                .then(a.demangled_function.cmp(&b.demangled_function))
        });
        candidates.dedup_by(|a, b| {
            a.file == b.file
                && a.line == b.line
                && a.symbol == b.symbol
                && a.triage_label == b.triage_label
        });
        all_candidates.extend(candidates.clone());

        let mut triage_counts = BTreeMap::new();
        for candidate in &candidates {
            *triage_counts
                .entry(candidate.triage_label.clone())
                .or_insert(0) += 1;
        }

        inventories.push(PackageCoverageInventory {
            package: package.name.clone(),
            lowest_files,
            zero_count_functions_total: zero_totals_by_package
                .get(&package.name)
                .copied()
                .unwrap_or(0),
            candidates,
            triage_counts,
        });
    }

    inventories.sort_by(|a, b| a.package.cmp(&b.package));
    all_candidates.sort_by(|a, b| {
        a.package
            .cmp(&b.package)
            .then(a.file.cmp(&b.file))
            .then(a.line.cmp(&b.line))
            .then(a.demangled_function.cmp(&b.demangled_function))
    });
    Ok((inventories, all_candidates))
}

fn write_coverage_report_artifacts(
    output_dir: &Path,
    inventories: &[PackageCoverageInventory],
    all_candidates: &[CoverageCandidate],
) -> Result<(PathBuf, PathBuf)> {
    let report_md = render_coverage_trim_report(inventories);
    let report_path = output_dir.join("coverage-trim-report.md");
    fs::write(&report_path, report_md)
        .with_context(|| format!("failed to write {}", report_path.display()))?;

    let candidates_json = build_trim_candidates_json(inventories, all_candidates);
    let candidates_path = output_dir.join("trim-candidates.json");
    let candidates_serialized =
        serde_json::to_string_pretty(&candidates_json).context("failed to serialize candidates")?;
    fs::write(&candidates_path, candidates_serialized)
        .with_context(|| format!("failed to write {}", candidates_path.display()))?;
    Ok((report_path, candidates_path))
}

fn build_trim_candidates_json(
    inventories: &[PackageCoverageInventory],
    all_candidates: &[CoverageCandidate],
) -> serde_json::Value {
    serde_json::json!({
        "generated_by": "cargo xtask coverage report",
        "generated_at_unix_secs": unix_timestamp_seconds(),
        "report_version": 1,
        "packages": inventories.iter().map(|inventory| {
            serde_json::json!({
                "package": inventory.package,
                "zero_count_functions_total": inventory.zero_count_functions_total,
                "lowest_coverage_files": inventory.lowest_files.iter().map(|file| {
                    serde_json::json!({
                        "file": file.file,
                        "line_percent": file.line_percent,
                        "line_count": file.line_count,
                        "line_covered": file.line_covered,
                    })
                }).collect::<Vec<_>>(),
                "triage_counts": inventory.triage_counts,
            })
        }).collect::<Vec<_>>(),
        "candidates": all_candidates.iter().map(|candidate| {
            serde_json::json!({
                "package": candidate.package,
                "file": candidate.file,
                "line": candidate.line,
                "demangled_function": candidate.demangled_function,
                "symbol": candidate.symbol,
                "visibility": candidate.visibility,
                "has_cfg_attr": candidate.has_cfg_attr,
                "callsites_same_file": candidate.callsites_same_file,
                "callsites_workspace": candidate.callsites_workspace,
                "callsites_other_crates": candidate.callsites_other_crates,
                "triage_label": candidate.triage_label,
                "owner_decision": candidate.owner_decision,
            })
        }).collect::<Vec<_>>(),
    })
}

fn read_json_file(path: &Path) -> Result<serde_json::Value> {
    let raw =
        fs::read_to_string(path).with_context(|| format!("failed to read {}", path.display()))?;
    serde_json::from_str(&raw).with_context(|| format!("failed to parse JSON {}", path.display()))
}

fn summary_file_entries_by_package(
    root: &Path,
    package_infos: &[WorkspacePackageInfo],
    summary_json: &serde_json::Value,
) -> Result<HashMap<String, Vec<CoverageFileSummary>>> {
    let files = summary_json
        .get("data")
        .and_then(serde_json::Value::as_array)
        .and_then(|data| data.first())
        .and_then(|first| first.get("files"))
        .and_then(serde_json::Value::as_array)
        .context("summary JSON missing data[0].files")?;

    let mut entries_by_package: HashMap<String, Vec<CoverageFileSummary>> = HashMap::new();
    for file in files {
        let filename = match file.get("filename").and_then(serde_json::Value::as_str) {
            Some(value) => value,
            None => continue,
        };
        let Some(package) = package_for_filename(root, package_infos, filename) else {
            continue;
        };

        let line_summary = match file
            .get("summary")
            .and_then(|summary| summary.get("lines"))
            .and_then(serde_json::Value::as_object)
        {
            Some(value) => value,
            None => continue,
        };

        let line_percent = line_summary
            .get("percent")
            .and_then(serde_json::Value::as_f64)
            .unwrap_or(0.0);
        let line_count = line_summary
            .get("count")
            .and_then(serde_json::Value::as_u64)
            .unwrap_or(0);
        let line_covered = line_summary
            .get("covered")
            .and_then(serde_json::Value::as_u64)
            .unwrap_or(0);
        entries_by_package
            .entry(package.name.clone())
            .or_default()
            .push(CoverageFileSummary {
                file: relativize_path(root, filename),
                line_percent,
                line_count,
                line_covered,
            });
    }
    Ok(entries_by_package)
}

fn zero_count_candidates_by_package(
    root: &Path,
    package_infos: &[WorkspacePackageInfo],
    full_json: &serde_json::Value,
    near_zero_callsites: usize,
    source_cache: &mut HashMap<PathBuf, String>,
    callsite_index: &CallsiteIndex,
) -> Result<(ZeroCoverageTotalsByPackage, CandidateListsByPackage)> {
    let functions = full_json
        .get("data")
        .and_then(serde_json::Value::as_array)
        .and_then(|data| data.first())
        .and_then(|first| first.get("functions"))
        .and_then(serde_json::Value::as_array)
        .context("full JSON missing data[0].functions")?;

    let mut zero_totals_by_package: ZeroCoverageTotalsByPackage = HashMap::new();
    let mut candidates_by_package: CandidateListsByPackage = HashMap::new();
    for function in uncovered_functions(functions) {
        let Some((package_name, candidate)) = zero_count_candidate_for_function(
            root,
            package_infos,
            function,
            near_zero_callsites,
            source_cache,
            callsite_index,
        ) else {
            continue;
        };
        *zero_totals_by_package
            .entry(package_name.clone())
            .or_insert(0) += 1;
        candidates_by_package
            .entry(package_name)
            .or_default()
            .push(candidate);
    }

    Ok((zero_totals_by_package, candidates_by_package))
}

/// One entry per function no copy of which executed. Each library function is
/// instrumented once per binary that links it (the lib copy and the crate's
/// own test harness at least), and a generic function once per instantiation
/// plus a never-run `::<_>` copy; the copies differ only in hash and generic
/// arguments. A default trait method body is instrumented once per
/// implementing type plus a never-run `<_ as Tr>::m` copy; those copies share
/// files and start line and differ only in the self type, so they are one
/// function whatever the self type. A function counts as uncovered only when
/// EVERY copy sharing its identity is zero, and then once.
fn uncovered_functions(functions: &[serde_json::Value]) -> Vec<&serde_json::Value> {
    let executed = |function: &serde_json::Value| {
        function
            .get("count")
            .and_then(serde_json::Value::as_u64)
            .unwrap_or(0)
            != 0
    };
    // `<T as Tr>::m` reads `<_ as Tr>::m`; files and start line stay.
    let identity = |function: &serde_json::Value| {
        let (name, files, line) = cov_function_identity(function)?;
        let name = match name
            .strip_prefix('<')
            .and_then(|path| path.split_once(" as "))
        {
            Some((_, method)) => format!("<_ as {method}"),
            None => name,
        };
        Some((name, files, line))
    };
    let covered_identities: HashSet<_> = functions
        .iter()
        .filter(|function| executed(function))
        .filter_map(identity)
        .collect();
    let mut counted_zero_identities = HashSet::new();
    functions
        .iter()
        .filter(|function| !executed(function))
        .filter(|function| match identity(function) {
            Some(identity) => {
                !covered_identities.contains(&identity) && counted_zero_identities.insert(identity)
            }
            None => true,
        })
        .collect()
}

fn zero_count_candidate_for_function(
    root: &Path,
    package_infos: &[WorkspacePackageInfo],
    function: &serde_json::Value,
    near_zero_callsites: usize,
    source_cache: &mut HashMap<PathBuf, String>,
    callsite_index: &CallsiteIndex,
) -> Option<(String, CoverageCandidate)> {
    let file = function
        .get("filenames")
        .and_then(serde_json::Value::as_array)
        .into_iter()
        .flatten()
        .filter_map(serde_json::Value::as_str)
        .find(|filename| package_for_filename(root, package_infos, filename).is_some())?;
    let package = package_for_filename(root, package_infos, file)?;
    let line = cov_function_start_line(function);
    let raw_function = function
        .get("name")
        .and_then(serde_json::Value::as_str)
        .unwrap_or("<unknown>")
        .to_string();
    let demangled_function = demangle_cov_function_name(&raw_function);
    let symbol = extract_symbol_name(&demangled_function);
    let (declaration_name, has_cfg_attr, visibility, callsites_same_file) =
        candidate_symbol_metadata(root, file, line, symbol, source_cache)?;
    if declaration_name
        .as_deref()
        .is_some_and(is_opaque_symbol_name)
    {
        return None;
    }
    let callsites_workspace = declaration_name
        .as_deref()
        .and_then(|name| callsite_index.workspace_callsites(name));
    let callsites_other_crates = declaration_name
        .as_deref()
        .and_then(|name| callsite_index.other_crate_callsites(&package.name, name));
    let triage_label = classify_candidate(
        visibility.as_str(),
        has_cfg_attr,
        callsites_workspace,
        near_zero_callsites,
    )
    .to_string();
    let owner_decision = owner_decision_for_label(&triage_label).to_string();
    Some((
        package.name.clone(),
        CoverageCandidate {
            package: package.name.clone(),
            file: relativize_path(root, file),
            line,
            demangled_function,
            symbol: declaration_name,
            visibility,
            has_cfg_attr,
            callsites_same_file,
            callsites_workspace,
            callsites_other_crates,
            triage_label,
            owner_decision,
        },
    ))
}

fn candidate_symbol_metadata(
    root: &Path,
    filename: &str,
    line: usize,
    symbol: Option<String>,
    source_cache: &mut HashMap<PathBuf, String>,
) -> Option<(Option<String>, bool, String, Option<usize>)> {
    let source_file = {
        let path = Path::new(filename);
        if path.is_absolute() {
            path.to_path_buf()
        } else {
            root.join(path)
        }
    };
    if !source_cache.contains_key(&source_file) {
        let text = fs::read_to_string(&source_file).ok()?;
        source_cache.insert(source_file.clone(), text);
    }
    let source_text = source_cache.get(&source_file).map(String::as_str)?;
    let declaration = parse_fn_declaration(source_text, line);
    let has_cfg_attr = declaration_has_cfg_attr(source_text, line);
    let declaration_name = declaration
        .as_ref()
        .map(|decl| decl.name.clone())
        .or(symbol);
    let visibility = declaration
        .as_ref()
        .map(|decl| {
            if decl.is_public {
                "public".to_string()
            } else {
                "private".to_string()
            }
        })
        .unwrap_or_else(|| "unknown".to_string());
    let callsites_same_file = declaration_name
        .as_deref()
        .and_then(|name| count_callsites_same_file(source_text, name));
    Some((
        declaration_name,
        has_cfg_attr,
        visibility,
        callsites_same_file,
    ))
}

#[derive(Debug, Clone)]
struct FnDeclaration {
    name: String,
    is_public: bool,
}

fn parse_fn_declaration(source: &str, line: usize) -> Option<FnDeclaration> {
    if line == 0 {
        return None;
    }
    let line_text = source.lines().nth(line - 1)?;
    let trimmed = line_text.trim_start();
    if trimmed.starts_with("//") {
        return None;
    }
    let fn_index = trimmed.find("fn ")?;
    let prefix = &trimmed[..fn_index];
    let is_public = prefix.contains("pub");
    let after_fn = &trimmed[(fn_index + 3)..];
    let name = after_fn
        .chars()
        .take_while(|ch| ch.is_ascii_alphanumeric() || *ch == '_')
        .collect::<String>();
    if name.is_empty() {
        return None;
    }
    Some(FnDeclaration { name, is_public })
}

fn declaration_has_cfg_attr(source: &str, line: usize) -> bool {
    if line == 0 {
        return false;
    }
    let start = line.saturating_sub(4);
    let end = line.saturating_sub(1);
    for (index, line_text) in source.lines().enumerate() {
        let line_no = index + 1;
        if line_no < start || line_no > end {
            continue;
        }
        if line_text.contains("#[cfg(") || line_text.contains("#[cfg_attr(") {
            return true;
        }
    }
    false
}

fn classify_candidate(
    visibility: &str,
    has_cfg_attr: bool,
    callsites_workspace: Option<usize>,
    near_zero_callsites: usize,
) -> &'static str {
    if visibility == "public" {
        return "public_api_review";
    }
    if has_cfg_attr {
        return "rare_path_keep";
    }
    // Keep explicit single-use private helpers: we intentionally use these to
    // keep complex flows readable and avoid deep nesting.
    if callsites_workspace == Some(2) {
        return "single_use_helper_keep";
    }
    if callsites_workspace.is_some_and(|count| count <= near_zero_callsites) {
        return "dead_likely";
    }
    "needs_targeted_test"
}

fn unix_timestamp_seconds() -> u64 {
    std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|duration| duration.as_secs())
        .unwrap_or(0)
}

fn ensure_cargo_llvm_cov_available(root: &Path) -> Result<()> {
    let mut cmd = Command::new("cargo");
    cmd.arg("llvm-cov").arg("--version").current_dir(root);
    let _ = run_capture(cmd)
        .context("cargo-llvm-cov is required. Install with: cargo install cargo-llvm-cov")?;
    Ok(())
}

/// Checks that `llvm-cov` and `llvm-profdata` are installed for the active
/// toolchain and returns the path of `llvm-profdata`.
fn ensure_llvm_tools_preview_available(root: &Path) -> Result<PathBuf> {
    let mut rustc_info = Command::new("rustc");
    rustc_info.arg("-vV").current_dir(root);
    let rustc_info =
        run_capture(rustc_info).context("failed to run `rustc -vV` for coverage preflight")?;
    let host = parse_rustc_host(&rustc_info)
        .context("failed to parse host triple from `rustc -vV` output")?;

    let mut rustc_sysroot = Command::new("rustc");
    rustc_sysroot
        .arg("--print")
        .arg("sysroot")
        .current_dir(root);
    let sysroot = run_capture(rustc_sysroot)
        .context("failed to run `rustc --print sysroot` for coverage preflight")?;
    let rustlib_bin = Path::new(sysroot.trim())
        .join("lib")
        .join("rustlib")
        .join(host)
        .join("bin");
    let llvm_cov = rustlib_bin.join(exe_name("llvm-cov"));
    let llvm_profdata = rustlib_bin.join(exe_name("llvm-profdata"));
    if llvm_cov.is_file() && llvm_profdata.is_file() {
        return Ok(llvm_profdata);
    }

    let install_cmd = active_toolchain(root)
        .map(|toolchain| format!("rustup component add llvm-tools-preview --toolchain {toolchain}"))
        .unwrap_or_else(|| "rustup component add llvm-tools-preview".to_string());
    bail!(
        "missing rustup component `llvm-tools-preview` for the active toolchain.\n\
expected tools:\n  {}\n  {}\n\
install with:\n  {}\n\
then re-run:\n  cargo xtask coverage run",
        llvm_cov.display(),
        llvm_profdata.display(),
        install_cmd
    );
}

fn parse_rustc_host(rustc_info: &str) -> Option<&str> {
    rustc_info
        .lines()
        .find_map(|line| line.strip_prefix("host: "))
        .map(str::trim)
        .filter(|host| !host.is_empty())
}

fn active_toolchain(root: &Path) -> Option<String> {
    let mut cmd = Command::new("rustup");
    cmd.arg("show").arg("active-toolchain").current_dir(root);
    let output = run_capture(cmd).ok()?;
    output
        .split_whitespace()
        .next()
        .map(str::to_string)
        .filter(|toolchain| !toolchain.is_empty())
}

fn workspace_package_infos(root: &Path) -> Result<Vec<WorkspacePackageInfo>> {
    let mut cmd = Command::new("cargo");
    cmd.arg("metadata")
        .arg("--no-deps")
        .arg("--format-version=1")
        .current_dir(root);
    let metadata_json = run_capture(cmd).context("failed to run cargo metadata")?;
    let metadata: serde_json::Value =
        serde_json::from_str(&metadata_json).context("failed to parse cargo metadata JSON")?;

    let workspace_members = metadata
        .get("workspace_members")
        .and_then(serde_json::Value::as_array)
        .context("cargo metadata missing workspace_members")?
        .iter()
        .filter_map(serde_json::Value::as_str)
        .map(str::to_string)
        .collect::<BTreeSet<_>>();

    let mut package_infos = metadata
        .get("packages")
        .and_then(serde_json::Value::as_array)
        .context("cargo metadata missing packages")?
        .iter()
        .filter_map(|pkg| {
            let id = pkg.get("id").and_then(serde_json::Value::as_str)?;
            if !workspace_members.contains(id) {
                return None;
            }
            let name = pkg.get("name").and_then(serde_json::Value::as_str)?;
            let manifest_path = pkg
                .get("manifest_path")
                .and_then(serde_json::Value::as_str)?;
            let manifest_path = Path::new(manifest_path);
            let package_root = manifest_path.parent()?;
            let root_prefix = package_root
                .strip_prefix(root)
                .unwrap_or(package_root)
                .to_string_lossy()
                .replace('\\', "/");
            Some(WorkspacePackageInfo {
                name: name.to_string(),
                root_prefix: format!("{root_prefix}/"),
            })
        })
        .collect::<Vec<_>>();

    package_infos.sort_by(|a, b| {
        b.root_prefix
            .len()
            .cmp(&a.root_prefix.len())
            .then(a.name.cmp(&b.name))
    });
    package_infos.dedup_by(|a, b| a.name == b.name && a.root_prefix == b.root_prefix);
    Ok(package_infos)
}

fn run_cargo_with_args(root: &Path, args: &[String]) -> Result<()> {
    let mut command = Command::new("cargo");
    for arg in args {
        command.arg(arg);
    }
    command.current_dir(root);
    run_status(command)
}

fn cmd_build_playground(args: PlaygroundBuildArgs) -> Result<()> {
    let root = repo_root();
    playground_cmd::stage_playground_vendor_assets(&root)?;
    ensure_wasm_deps(&root)?;
    let profile = if args.dev {
        WasmBuildProfile::Dev
    } else {
        WasmBuildProfile::Release
    };
    build_wasm(
        &root,
        profile,
        args.variant,
        args.rayon,
        args.pack,
        args.pack,
    )
}

fn newest_file_with_ext(dir: &Path, ext: &str) -> Result<Option<PathBuf>> {
    if !dir.is_dir() {
        return Ok(None);
    }
    let mut newest: Option<(std::time::SystemTime, PathBuf)> = None;
    for entry in fs::read_dir(dir).with_context(|| format!("failed to read {}", dir.display()))? {
        let entry = entry?;
        let path = entry.path();
        if path.extension().and_then(OsStr::to_str) != Some(ext) {
            continue;
        }
        let modified = entry
            .metadata()
            .and_then(|metadata| metadata.modified())
            .unwrap_or(std::time::SystemTime::UNIX_EPOCH);
        match &newest {
            None => newest = Some((modified, path)),
            Some((current, _)) if modified > *current => newest = Some((modified, path)),
            _ => {}
        }
    }
    Ok(newest.map(|(_, path)| path))
}

fn newest_prefixed_file(dir: &Path, prefix: &str, ext: &str) -> Result<Option<PathBuf>> {
    if !dir.is_dir() {
        return Ok(None);
    }
    let mut newest: Option<(std::time::SystemTime, PathBuf)> = None;
    for entry in fs::read_dir(dir).with_context(|| format!("failed to read {}", dir.display()))? {
        let entry = entry?;
        let path = entry.path();
        let file_name = path.file_name().and_then(OsStr::to_str).unwrap_or_default();
        let ext_match = path.extension().and_then(OsStr::to_str) == Some(ext);
        if !ext_match || !file_name.starts_with(prefix) {
            continue;
        }
        let modified = entry
            .metadata()
            .and_then(|metadata| metadata.modified())
            .unwrap_or(std::time::SystemTime::UNIX_EPOCH);
        match &newest {
            None => newest = Some((modified, path)),
            Some((current, _)) if modified > *current => newest = Some((modified, path)),
            _ => {}
        }
    }
    Ok(newest.map(|(_, path)| path))
}

fn ensure_wasm_deps(root: &Path) -> Result<()> {
    let wasm_bindgen_version = wasm_tooling::ensure_wasm_bindgen_cli(root)?;
    let wasm_pack_version = wasm_tooling::ensure_wasm_pack(root)?;
    println!(
        "WASM tooling ready: wasm-bindgen-cli {wasm_bindgen_version}, wasm-pack {wasm_pack_version}"
    );

    let mut sysroot = Command::new("rustc");
    sysroot.arg("--print").arg("sysroot").current_dir(root);
    let sysroot = run_capture(sysroot)?;
    if rust_target_is_installed(Path::new(sysroot.trim()), "wasm32-unknown-unknown") {
        return Ok(());
    }
    ensure!(
        command_exists("rustup"),
        "the active Rust toolchain does not include wasm32-unknown-unknown and rustup is unavailable"
    );

    let mut list = Command::new("rustup");
    list.arg("target")
        .arg("list")
        .arg("--installed")
        .current_dir(root);
    let installed = run_capture(list)?;
    if !installed.contains("wasm32-unknown-unknown") {
        println!("Adding wasm32-unknown-unknown target...");
        let mut add = Command::new("rustup");
        add.arg("target")
            .arg("add")
            .arg("wasm32-unknown-unknown")
            .current_dir(root);
        run_status(add)?;
    }
    Ok(())
}

fn rust_target_is_installed(sysroot: &Path, target: &str) -> bool {
    sysroot
        .join("lib")
        .join("rustlib")
        .join(target)
        .join("lib")
        .is_dir()
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum WasmBuildProfile {
    Dev,
    Release,
}

fn wasm_variant_arg(variant: WasmVariant) -> &'static str {
    match variant {
        WasmVariant::Core => "core",
        WasmVariant::SimDiffsol => "sim-diffsol",
        WasmVariant::SimRk45 => "sim-rk45",
        WasmVariant::FullWeb => "full-web",
    }
}

fn wasm_build_subdir_name(profile: WasmBuildProfile, variant: WasmVariant, rayon: bool) -> String {
    let profile_name = match profile {
        WasmBuildProfile::Dev => "dev",
        WasmBuildProfile::Release => "release",
    };
    let variant_name = wasm_variant_arg(variant);
    if rayon {
        format!("{profile_name}-{variant_name}-rayon")
    } else {
        format!("{profile_name}-{variant_name}")
    }
}

fn wasm_package_dist_dir(root: &Path) -> PathBuf {
    root.join("packages/rumoca/dist")
}

fn build_wasm(
    root: &Path,
    profile: WasmBuildProfile,
    variant: WasmVariant,
    rayon: bool,
    pack: bool,
    patch_package_json: bool,
) -> Result<()> {
    let mut command = Command::new("node");
    command
        .arg("packages/rumoca/build.mjs")
        .arg("--profile")
        .arg(match profile {
            WasmBuildProfile::Dev => "dev",
            WasmBuildProfile::Release => "release",
        })
        .arg("--variant")
        .arg(wasm_variant_arg(variant))
        .current_dir(root);
    if rayon {
        command.arg("--rayon");
    }
    if pack {
        command.arg("--pack");
    }
    if !patch_package_json {
        command.arg("--no-patch");
    }
    run_status(command)?;
    println!(
        "WASM build complete: {}",
        wasm_package_dist_dir(root).display()
    );
    Ok(())
}

pub(crate) fn ensure_docs_wasm_package(root: &Path) -> Result<()> {
    let package_dir = wasm_package_dist_dir(root).join(wasm_build_subdir_name(
        WasmBuildProfile::Release,
        WasmVariant::FullWeb,
        false,
    ));
    if docs_wasm_package_supports_live_examples(&package_dir)?
        && docs_wasm_package_is_up_to_date(root, &package_dir)?
    {
        println!(
            "WASM package up to date for docs live examples: {}",
            package_dir.display()
        );
        return Ok(());
    }

    ensure_wasm_deps(root)?;
    build_wasm(
        root,
        WasmBuildProfile::Release,
        WasmVariant::FullWeb,
        false,
        false,
        false,
    )
}

fn docs_wasm_package_supports_live_examples(package_dir: &Path) -> Result<bool> {
    if !package_dir.join("rumoca_bind_wasm.js").is_file() {
        return Ok(false);
    }
    let types_path = package_dir.join("rumoca_bind_wasm.d.ts");
    let types = match fs::read_to_string(&types_path) {
        Ok(types) => types,
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(false),
        Err(error) => {
            return Err(error).with_context(|| format!("failed to read {}", types_path.display()));
        }
    };
    Ok(types.contains("export class WasmSimulationSession"))
}

/// Freshness gate for the docs WASM package. The capability check alone (does the
/// package exist and expose `WasmSimulationSession`) silently serves a bundle built before
/// the latest source edit -- so `docs serve` would keep shipping stale wasm until
/// the dist is hand-cleaned. The package is up to date only when every compiled
/// `.wasm` output postdates every input that feeds the Rust->WASM build (crate
/// sources, embedded templates, manifests, the lockfile, and the build recipe).
/// Returns `false` (rebuild) when the artifact mtime can't be read; a missing or
/// unreadable *input* is skipped rather than forcing a rebuild, so a transient
/// stat failure can't wedge the gate into rebuilding on every invocation.
fn docs_wasm_package_is_up_to_date(root: &Path, package_dir: &Path) -> Result<bool> {
    let Some(artifact_mtime) = oldest_wasm_artifact_mtime(package_dir)? else {
        return Ok(false);
    };
    Ok(newest_wasm_input_mtime(root) <= artifact_mtime)
}

/// Oldest modification time among the package's compiled `.wasm` outputs, or
/// `None` when it has none. The oldest output is the conservative reference: the
/// package is current only if *every* output postdates the newest input, so a
/// single lagging output (e.g. a partially-rebuilt variant) forces a rebuild.
fn oldest_wasm_artifact_mtime(package_dir: &Path) -> Result<Option<std::time::SystemTime>> {
    let mut oldest: Option<std::time::SystemTime> = None;
    for entry in fs::read_dir(package_dir)
        .with_context(|| format!("failed to read {}", package_dir.display()))?
    {
        let entry = entry?;
        let path = entry.path();
        if path.extension().and_then(OsStr::to_str) != Some("wasm") {
            continue;
        }
        let modified = entry
            .metadata()
            .and_then(|metadata| metadata.modified())
            .with_context(|| format!("failed to read mtime of {}", path.display()))?;
        oldest = Some(match oldest {
            Some(current) if current < modified => current,
            _ => modified,
        });
    }
    Ok(oldest)
}

/// Newest modification time among inputs that feed the Rust->WASM build: every
/// file under `crates/` (sources, embedded `.jinja` templates, per-crate
/// manifests), the workspace manifest and lockfile, and the WASM build recipe.
/// Every regular file under `crates/` is considered so an embedded-asset edit
/// (e.g. the `dae-modelica` template) is not missed by an extension filter; the
/// cost is only the occasional rebuild after touching a non-compiled file there.
fn newest_wasm_input_mtime(root: &Path) -> std::time::SystemTime {
    let mut newest = std::time::SystemTime::UNIX_EPOCH;
    for entry in walkdir::WalkDir::new(root.join("crates"))
        .into_iter()
        .filter_map(Result::ok)
    {
        if entry.file_type().is_file() {
            consider_newer_mtime(entry.path(), &mut newest);
        }
    }
    for extra in [
        root.join("Cargo.toml"),
        root.join("Cargo.lock"),
        root.join("packages/rumoca/build.mjs"),
        root.join("packages/rumoca/Cargo.toml"),
    ] {
        consider_newer_mtime(&extra, &mut newest);
    }
    newest
}

/// Advance `newest` to `path`'s mtime when it is later. Unreadable paths are
/// skipped so a vanished or permission-denied input never forces a rebuild.
fn consider_newer_mtime(path: &Path, newest: &mut std::time::SystemTime) {
    if let Ok(modified) = fs::metadata(path).and_then(|metadata| metadata.modified())
        && modified > *newest
    {
        *newest = modified;
    }
}

fn clean_wasm(root: &Path) -> Result<()> {
    let pkg = wasm_package_dist_dir(root);
    if pkg.exists() {
        fs::remove_dir_all(&pkg).with_context(|| format!("failed to remove {}", pkg.display()))?;
    }
    let target = root.join("target/wasm32-unknown-unknown");
    if target.exists() {
        fs::remove_dir_all(&target)
            .with_context(|| format!("failed to remove {}", target.display()))?;
    }
    println!("WASM artifacts cleaned.");
    Ok(())
}

fn serve_wasm(root: &Path, explicit_port: Option<u16>, pkg_subdir: &str) -> Result<()> {
    static_server::serve(root, explicit_port, Some(pkg_subdir))
}

#[cfg(unix)]
fn make_executable(path: &Path) -> Result<()> {
    use std::os::unix::fs::PermissionsExt;
    let metadata =
        fs::metadata(path).with_context(|| format!("failed to stat {}", path.display()))?;
    let mut perms = metadata.permissions();
    perms.set_mode(perms.mode() | 0o111);
    fs::set_permissions(path, perms)
        .with_context(|| format!("failed to chmod +x {}", path.display()))?;
    Ok(())
}

#[cfg(not(unix))]
fn make_executable(_path: &Path) -> Result<()> {
    Ok(())
}
