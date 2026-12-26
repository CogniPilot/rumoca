//! Build and verify the CUDA deployment of the shared hosted policy action.

use super::{
    Args, CallPrecision, checked, compile_model, create_build, nvcc, prepare_resident_target,
    prepare_target,
};
use anyhow::{Context, Result};
use std::{fs, path::Path, process::Command};

pub(super) fn run(root: &Path, args: &Args) -> Result<()> {
    let fixture = root.join("examples/benchmarks/agibot_speed");
    let output = create_build(args)?;
    prepare_resident_target(
        root,
        &fixture,
        &output.join("target"),
        CallPrecision::Binary64,
        "policy_actor_owners.cuh",
        &["policy_actor.cu"],
    )?;
    compile_model(root, args, &output, &fixture, "HostedPolicyAction")?;
    let generated = output.join("generated");
    let cubin = output.join("policy_actor.cubin");
    checked(
        nvcc(args, &generated, None)
            .args(["--fmad=false", "--ftz=false", "--cubin"])
            .arg(generated.join("policy_actor.cu"))
            .arg("-o")
            .arg(&cubin),
    )?;
    let signals = output.join("signals");
    build_signals(root, args, &signals, CallPrecision::Binary64)?;
    super::policy_update::build(root, args, &output)?;
    super::microduck_policy::build(root, args, &output)?;
    if args.check {
        let generated = signals.join("generated");
        let layout: toml::Table =
            fs::read_to_string(generated.join("policy_signals_layout.toml"))?.parse()?;
        checked(
            Command::new("cargo")
                .current_dir(root)
                .args([
                    "run",
                    "--locked",
                    "--profile",
                    "msl-fast",
                    "-p",
                    "rumoca-exec-cuda",
                    "--example",
                    "hosted_policy_actor",
                    "--",
                ])
                .arg(&cubin)
                .arg(signals.join("policy_signals.cubin"))
                .args(layout_arguments(&layout)?),
        )?;
    }
    Ok(())
}

fn layout_arguments(layout: &toml::Table) -> Result<Vec<String>> {
    layout_argument_values(
        layout,
        &[
            "y_stride",
            "p_stride",
            "workspace",
            "observation",
            "action",
            "motorEffort",
        ],
    )
}

pub(super) fn layout_argument_values(layout: &toml::Table, fields: &[&str]) -> Result<Vec<String>> {
    fields
        .iter()
        .map(|&field| {
            let value = layout
                .get(field)
                .and_then(toml::Value::as_integer)
                .with_context(|| format!("missing policy signal layout field {field}"))?;
            Ok(u32::try_from(value)?.to_string())
        })
        .collect()
}

pub(super) fn build_signals(
    root: &Path,
    args: &Args,
    output: &Path,
    precision: CallPrecision,
) -> Result<()> {
    let fixture = root.join("examples/benchmarks/agibot_speed");
    fs::create_dir(output)?;
    let target = output.join("target");
    prepare_target(
        root,
        &fixture,
        &target,
        &["policy_signals_layout.toml", "policy_signals_bridge.cu"],
        precision,
    )?;
    let generated = output.join("generated");
    checked(
        Command::new(&args.compiler)
            .arg("--cache-dir")
            .arg(output.join("cache"))
            .arg("compile")
            .arg(fixture.join("Agibot089PolicySignals.mo"))
            .args(["--model", "Agibot089PolicySignals", "--source-root"])
            .arg(root.join("modelica/Rumoca"))
            .arg("--source-root")
            .arg(root.join("modelica/packs"))
            .arg("--source-root")
            .arg(&args.msl)
            .arg("--target")
            .arg(&target)
            .arg("-o")
            .arg(&generated),
    )?;
    checked(
        nvcc(args, &generated, None)
            .args(["--fmad=false", "--ftz=false", "--cubin"])
            .arg(generated.join("Agibot089PolicySignals_ode.cu"))
            .arg("-o")
            .arg(output.join("policy_signals.cubin")),
    )?;
    checked(
        nvcc(args, &generated, None)
            .args(["--fmad=false", "--ftz=false", "--cubin"])
            .arg(generated.join("policy_signals_bridge.cu"))
            .arg("-o")
            .arg(output.join("policy_signals_bridge.cubin")),
    )
}
