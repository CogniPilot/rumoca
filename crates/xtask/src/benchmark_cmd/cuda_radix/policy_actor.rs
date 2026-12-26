//! Build and verify the CUDA deployment of the shared hosted policy action.

use super::{
    Args, CallPrecision, checked, compile_model, compile_with_roots, create_build, nvcc,
    prepare_resident_target, prepare_target, resident_sources,
};
use crate::benchmark_cmd::cuda_builds::{BuildOptions, Builds, Job};
use anyhow::{Context, Result};
use std::{fs, path::Path, process::Command, time::Instant};

fn build_actor(root: &Path, args: &Args, output: &Path) -> Result<()> {
    let fixture = root.join("examples/benchmarks/agibot_speed");
    prepare_resident_target(
        root,
        &fixture,
        &output.join("target"),
        CallPrecision::Binary64,
        "policy_actor_owners.cuh",
        &["policy_actor.cu"],
    )?;
    if args.full_source_roots {
        compile_model(root, args, output, &fixture, "HostedPolicyAction")?;
    } else {
        let package = resident_sources::hosted(&root.join("modelica/Rumoca"), output, true)?;
        compile_with_roots(
            &args.compiler,
            output,
            &fixture,
            "HostedPolicyAction",
            &[&package],
        )?;
    }
    let generated = output.join("generated");
    checked(
        nvcc(args, &generated, None)
            .args(["--fmad=false", "--ftz=false", "--cubin"])
            .arg(generated.join("policy_actor.cu"))
            .arg("-o")
            .arg(output.join("policy_actor.cubin")),
    )
}

pub(in crate::benchmark_cmd) fn submit_walking<'a>(
    builds: &mut Builds<'a>,
    root: &'a Path,
    args: &'a Args,
    output: &'a Path,
) -> [Job<()>; 3] {
    [
        builds.submit(move || build_actor(root, args, output)),
        builds.submit(move || super::policy_update::build(root, args, output)),
        builds.submit(move || super::microduck_policy::build(root, args, output)),
    ]
}

pub(super) fn run(root: &Path, args: &Args) -> Result<()> {
    let start = Instant::now();
    let output = create_build(args)?;
    let signals = output.join("signals");
    let mut builds = Builds::default();
    let agibot = builds.submit(|| build_signals(root, args, &signals, CallPrecision::Binary64));
    let walking = submit_walking(&mut builds, root, args, &output);
    let update24 = builds.submit(|| super::policy_update::build24(root, args, &output));
    builds.run(&BuildOptions::default(), args.full_source_roots);
    agibot.finish()?;
    for job in walking {
        job.finish()?;
    }
    update24.finish()?;
    println!(
        "Policy CUDA build {:.3} s (excludes replay)",
        start.elapsed().as_secs_f64()
    );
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
                .arg(output.join("policy_actor.cubin"))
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
    let roots = super::resident_sources::signals(
        &root.join("modelica"),
        output,
        &args.msl,
        args.full_source_roots,
    )?;
    super::compile_with_roots(
        &args.compiler,
        output,
        &fixture,
        "Agibot089PolicySignals",
        &roots.iter().map(|root| root.as_path()).collect::<Vec<_>>(),
    )?;
    let mut signals = nvcc(args, &generated, None);
    super::super::cuda_builds::split_compile(&mut signals);
    checked(
        signals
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
