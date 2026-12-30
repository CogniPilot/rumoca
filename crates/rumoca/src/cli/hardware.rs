//! The compiler owns source resolution and lowering. Hand the checked Solve
//! representation to the installed runtime over stdin, without temporary files.
mod probe;

use super::{ModelInputArgs, ModelOptions, compile_with_inferred_model};
use anyhow::{Context, Result, ensure};
use std::io::Write;
use std::path::{Path, PathBuf};
use std::process::{Command, Stdio};

#[derive(clap::Args, Debug)]
pub struct HardwareArgs {
    /// Optional Modelica source for a Solve IR timing prediction.
    #[arg(value_name = "MODELICA_FILE", conflicts_with = "solve_json")]
    model_file: Option<String>,
    #[command(flatten)]
    options: ModelOptions,
    /// Use Solve IR emitted by `rumoca compile --emit solve-json` (or - for stdin).
    #[arg(long, value_name = "PATH")]
    solve_json: Option<PathBuf>,
    /// Read an exported hardware profile instead of measuring this host.
    #[arg(long, value_name = "PATH")]
    profile: Option<PathBuf>,
    /// Save the reusable calibration profile as JSON, independently of the model.
    #[arg(long, value_name = "PATH")]
    save_profile: Option<PathBuf>,
    /// Choose derivative, implicit, residual, manifold, initial or discrete.
    #[arg(long)]
    block: Option<String>,
    /// Slice a checked block at a zero-based output.
    #[arg(long)]
    output_index: Option<usize>,
    /// Select this node and its dependencies for a CPU consumer. Repeatable.
    #[arg(long)]
    node: Vec<usize>,
    /// Select this node and its dependencies for a GPU consumer. Repeatable.
    /// Use the same ID with --node to request the result on both devices.
    #[arg(long, value_name = "N")]
    gpu_node: Vec<usize>,
    /// Treat this intermediate as a CPU-resident input to a selected expression. Repeatable.
    #[arg(long)]
    input_node: Vec<usize>,
    /// Treat this intermediate as a GPU-resident input to a selected expression. Repeatable.
    #[arg(long, value_name = "N")]
    gpu_input_node: Vec<usize>,
    /// Independent evaluations of the selected graph per batch.
    #[arg(long)]
    instances: Option<u64>,
    /// Price a hypothetical 32- or 64-bit implementation without changing the model.
    #[arg(long)]
    estimate_bits: Option<u32>,
    /// Compare hypothetical widths at or above this minimum using ordered reductions.
    #[arg(long, value_parser = ["32","64"], conflicts_with_all=["estimate_bits", "observed_ns"])]
    min_bits: Option<String>,
    /// Repeated warmed durations of the same selected batch, in nanoseconds.
    #[arg(long, value_delimiter = ',', value_name = "NS,...")]
    observed_ns: Vec<u64>,
    /// Selected placement to check (defaults to ordered reductions).
    #[arg(long, value_parser=["ordered","fixed-tree","atomic"], requires="observed_ns")]
    order: Option<String>,
    /// Emit a machine-readable report with raw timings and fitted curves.
    #[arg(long)]
    json: bool,
    /// Path to rumoca-lab. By default, look beside rumoca and then on PATH.
    #[arg(long, value_name = "PATH")]
    lab: Option<PathBuf>,
}

fn host(path: Option<&Path>, compiler: Option<&Path>) -> Result<Command> {
    let name = format!("rumoca-lab{}", std::env::consts::EXE_SUFFIX);
    let program = match path {
        Some(path) => std::path::absolute(path)?,
        None => compiler
            .map(|exe| exe.with_file_name(&name))
            .filter(|path| path.is_file())
            .unwrap_or_else(|| name.into()),
    };
    let mut cmd = Command::new(program);
    cmd.arg("hardware");
    Ok(cmd)
}

fn command(args: &HardwareArgs, compiler: Option<&Path>) -> Result<Command> {
    let mut cmd = host(args.lab.as_deref(), compiler)?;
    if args.json {
        cmd.arg("--json");
    }
    if let Some(path) = &args.profile {
        cmd.arg("--profile").arg(path);
    }
    if let Some(path) = &args.save_profile {
        cmd.arg("--save-profile").arg(path);
    }
    if let Some(path) = &args.solve_json {
        cmd.arg("--solve-json").arg(path);
    }
    if let Some(block) = &args.block {
        cmd.arg("--block").arg(block);
    }
    if let Some(i) = args.output_index {
        cmd.arg("--output-index").arg(i.to_string());
    }
    if let Some(n) = args.instances {
        cmd.arg("--instances").arg(n.to_string());
    }
    if let Some(width) = args.estimate_bits {
        cmd.arg("--estimate-bits").arg(width.to_string());
    }
    if let Some(width) = &args.min_bits {
        cmd.arg("--min-bits").arg(width);
    }
    for ns in &args.observed_ns {
        cmd.arg("--observed-ns").arg(ns.to_string());
    }
    if let Some(order) = &args.order {
        cmd.arg("--order").arg(order);
    }
    for (flag, nodes) in [
        ("--node", &args.node),
        ("--gpu-node", &args.gpu_node),
        ("--input-node", &args.input_node),
        ("--gpu-input-node", &args.gpu_input_node),
    ] {
        for node in nodes {
            cmd.arg(flag).arg(node.to_string());
        }
    }
    Ok(cmd)
}

fn solve_wire(dae: &super::Dae) -> Result<String> {
    let package = rumoca_sim::lower_solve_package(dae)
        .map_err(|e| anyhow::anyhow!("Lower timing model: {e}"))?;
    if package.pure_calls.owners().is_empty() {
        return Ok(serde_json::to_string(&package.problem)?);
    }
    // Checked pure-call sites resolve only after their owning table has been read.
    Ok(serde_json::to_string(&(
        package.pure_calls.to_wire(),
        &package.problem,
    ))?)
}

fn source(args: HardwareArgs) -> Result<Option<(String, String)>> {
    if let Some(model_file) = args.model_file {
        let input = ModelInputArgs {
            model_file,
            options: args.options,
        };
        let (result, class) = compile_with_inferred_model(&input, false)?;
        let solve = solve_wire(result.dae.as_ref())?;
        return Ok(Some((class, solve)));
    }
    ensure!(
        args.options.model.is_none()
            && args.options.source_roots.is_empty()
            && !args.options.retain_parameter_guards
            && !args.options.numerics,
        "Model selection and compiler options require a Modelica source file"
    );
    Ok(None)
}

pub(super) fn run(args: HardwareArgs) -> Result<()> {
    let mut cmd = command(&args, std::env::current_exe().ok().as_deref())?;
    if args.profile.is_none() {
        match probe::measure() {
            Ok(rows) => {
                cmd.arg("--runtime-probes").arg(rows);
            }
            Err(error) => eprintln!("warning: CPU derivative probes unavailable: {error}"),
        }
    }
    launch(cmd, source(args)?)
}

fn launch(mut cmd: Command, source: Option<(String, String)>) -> Result<()> {
    if let Some((class, _)) = &source {
        cmd.args(["--solve-json", "-", "--source-model", class])
            .stdin(Stdio::piped());
    }
    let mut child = cmd.spawn().with_context(|| {
        format!(
            "Could not start {}. Install rumoca-lab beside rumoca, put it on PATH or pass --lab PATH.\n\
             From a Rumoca source checkout, run `cargo install --locked --path crates/rumoca-lab \
             --no-default-features --features hardware --bin rumoca-lab`",
            Path::new(cmd.get_program()).display()
        )
    })?;
    let sent = child
        .stdin
        .take()
        .zip(source)
        .map(|(mut input, (_, solve))| input.write_all(solve.as_bytes()))
        .transpose();
    let status = child.wait()?;
    ensure!(status.success(), "rumoca-lab hardware failed with {status}");
    sent.context("Could not send the model's Solve IR to rumoca-lab")?;
    Ok(())
}

pub(super) fn direct(
    run: super::SimulationRun<'_>,
    profile: Option<PathBuf>,
    lab: Option<PathBuf>,
) -> Result<()> {
    let Some(path) = profile else {
        ensure!(lab.is_none(), "--lab requires a hardware profile");
        return super::run_simulation(run);
    };
    std::fs::File::open(&path)
        .with_context(|| format!("Read hardware profile {}", path.display()))?;
    let model = run.model;
    let dae = run.dae;
    let measured_rk = run.solver_mode == rumoca_sim::SimSolverMode::RkLike;
    let (result, timing) = rumoca_sim::measure_derivative_rhs(|| super::run_simulation(run));
    result?;
    let samples = warmed(&timing);
    if samples.len() < 5 {
        let reason = format!(
            "Only {} warm isolated derivative calls, plus {} fused calls. At least five isolated calls are required.",
            samples.len(),
            timing.fused_calls
        );
        eprintln!(
            "hardware-check {}",
            serde_json::json!({"unavailable":reason})
        );
        return Ok(());
    }
    let wire = solve_wire(dae)?;
    let mut cmd = host(lab.as_deref(), std::env::current_exe().ok().as_deref())?;
    cmd.arg("--profile")
        .arg(path)
        .args(["--block", "derivative", "--direct-check"]);
    if measured_rk {
        cmd.arg("--runtime-rk");
    }
    for ns in samples {
        cmd.arg("--observed-ns").arg(ns.to_string());
    }
    launch(cmd, Some((model.to_owned(), wire)))
}

/// Only use positive, isolated CPU derivative calls. The observer retains the
/// newest windows, so its bounded history may already exclude the first calls.
fn warmed(timing: &rumoca_sim::DerivativeRhsTiming) -> &[u64] {
    let rows = &timing.samples_ns;
    let omitted = timing.calls.saturating_sub(rows.len() as u64);
    rows.get(3u64.saturating_sub(omitted) as usize..)
        .unwrap_or_default()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::cli::{Cli, Commands, SimSubcommand};
    use clap::Parser;

    fn arguments(extra: &[&str]) -> HardwareArgs {
        let cli = Cli::try_parse_from(
            ["rumoca", "sim", "hardware"]
                .into_iter()
                .chain(extra.iter().copied()),
        )
        .unwrap();
        let Commands::Sim(args) = cli.command else {
            panic!("expected sim")
        };
        let Some(SimSubcommand::Hardware(args)) = args.command else {
            panic!("expected hardware")
        };
        args
    }

    #[test]
    fn hardware_needs_no_model_and_forwards_only_the_requested_format() {
        let cmd = command(&arguments(&["--lab", "my lab", "--json"]), None).unwrap();
        assert_eq!(cmd.get_program(), std::path::absolute("my lab").unwrap());
        assert!(cmd.get_args().eq(["hardware", "--json"]));
    }

    #[test]
    fn default_probe_uses_the_installed_sibling_then_path() {
        let home = tempfile::tempdir().unwrap();
        let compiler = home.path().join("rumoca");
        let name = format!("rumoca-lab{}", std::env::consts::EXE_SUFFIX);
        let args = arguments(&[]);
        let cmd = command(&args, Some(&compiler)).unwrap();
        assert_eq!(cmd.get_program(), Path::new(&name));
        assert!(cmd.get_args().eq(["hardware"]));
        let sibling = home.path().join(&name);
        std::fs::write(&sibling, []).unwrap();
        assert_eq!(
            command(&args, Some(&compiler)).unwrap().get_program(),
            sibling
        );
    }

    #[test]
    fn hardware_forwards_a_precision_floor_without_overriding_the_model() {
        let args = arguments(&["--solve-json", "input.json", "--min-bits", "32"]);
        let cmd = command(&args, None).unwrap();
        assert!(
            cmd.get_args()
                .eq(["hardware", "--solve-json", "input.json", "--min-bits", "32"])
        );
    }

    #[test]
    fn hardware_forwards_both_consumers_and_leaves_input_conflicts_to_lab() {
        let selection = [
            "--solve-json",
            "input.json",
            "--node",
            "9",
            "--gpu-node",
            "9",
            "--gpu-node",
            "13",
            "--input-node",
            "1",
            "--gpu-input-node",
            "4",
            "--gpu-input-node",
            "1",
        ];
        let cmd = command(&arguments(&selection), None).unwrap();
        assert!(cmd.get_args().eq(["hardware"].into_iter().chain(selection)));
    }

    #[test]
    fn comparison_forwards_repeated_windows_and_policy() {
        let args = arguments(&[
            "--solve-json",
            "input.json",
            "--observed-ns",
            "500,520,510,530,521",
            "--order",
            "atomic",
        ]);
        let cmd = command(&args, None).unwrap();
        let args: Vec<_> = cmd.get_args().collect();
        assert_eq!(args.iter().filter(|s| **s == "--observed-ns").count(), 5);
        assert!(args.ends_with(&[
            std::ffi::OsStr::new("--order"),
            std::ffi::OsStr::new("atomic")
        ]));
    }

    #[test]
    fn isolated_samples_exclude_initial_calls_and_all_fused_measurements() {
        let mut timing = rumoca_sim::DerivativeRhsTiming {
            calls: 8,
            fused_calls: 100,
            samples_ns: vec![800, 600, 300, 4, 3, 8, 6, 7],
            ..Default::default()
        };
        assert_eq!(warmed(&timing), [4, 3, 8, 6, 7]);
        timing.calls = 200;
        assert_eq!(warmed(&timing), timing.samples_ns);
    }

    #[test]
    fn hardware_lowers_source_and_keeps_calibration_independent() {
        let home = tempfile::tempdir().unwrap();
        let model = home.path().join("Example.mo");
        std::fs::write(
            &model,
            "model Example Real x(start=1); equation der(x) = -x; end Example;",
        )
        .unwrap();
        let args = arguments(&[
            "--model",
            "Example",
            model.to_str().unwrap(),
            "--profile",
            "record.json",
            "--node",
            "2",
        ]);
        assert!(command(&args, None).unwrap().get_args().eq([
            "hardware",
            "--profile",
            "record.json",
            "--node",
            "2"
        ]));
        let (name, wire) = source(args).unwrap().unwrap();
        assert_eq!(name, "Example");
        let solve: rumoca_ir_solve::SolveProblem = serde_json::from_str(&wire).unwrap();
        assert!(!solve.continuous.derivative_rhs.nodes.is_empty());
    }
}
