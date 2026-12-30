//! Compile the first resident SONIC 089 free-motion stages directly from Modelica.

use super::{
    Args, CallPrecision, checked, compile_model, create_build, machine_code, nvcc,
    prepare_resident_target,
};
use crate::benchmark_cmd::cuda_builds::{BuildOptions, Builds};
use anyhow::{Context, Result};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};
use toml::{Table, Value};

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(crate) struct FreePrefixArgs {
    #[command(flatten)]
    device: Args,
    #[command(flatten)]
    build: BuildOptions,
    /// Frozen SONIC 089 free-motion stage inputs and reference outputs.
    #[arg(long, required_if_eq("check", "true"), requires = "check")]
    reference: Option<PathBuf>,
}

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(crate) struct ReplayArgs {
    cubins: PathBuf,
    reference: PathBuf,
    /// Time both broadphase cubins on the same captured poses and validate both queues.
    #[arg(long)]
    warp_broadphase: Option<PathBuf>,
    /// Also require identical executable bytes in the stock and generated broadphase cubins.
    #[arg(long, requires = "warp_broadphase")]
    require_broadphase_machine_code: bool,
    /// Use the generated policy bridge to gather state and publish the archived motor efforts.
    #[arg(long, conflicts_with = "warp_broadphase")]
    policy_bridge: Option<PathBuf>,
}

pub(crate) fn run_replay(root: &Path, args: &ReplayArgs) -> Result<()> {
    if let Some(warp) = &args.warp_broadphase {
        machine_code::compare(
            "Broadphase",
            warp,
            &args.cubins.join("broadphase.cubin"),
            false,
        )?;
    }
    replay(
        root,
        &args.cubins,
        &args.reference,
        args.warp_broadphase.as_deref(),
        args.policy_bridge.as_deref(),
    )?;
    if args.require_broadphase_machine_code {
        let warp = args
            .warp_broadphase
            .as_deref()
            .context("expected the stock broadphase cubin")?;
        machine_code::compare(
            "Broadphase",
            warp,
            &args.cubins.join("broadphase.cubin"),
            true,
        )?;
    }
    Ok(())
}

fn replay(
    root: &Path,
    cubins: &Path,
    reference: &Path,
    warp_broadphase: Option<&Path>,
    policy_bridge: Option<&Path>,
) -> Result<()> {
    let mut command = Command::new("cargo");
    command.current_dir(root).args([
        "run",
        "--locked",
        "--profile",
        "msl-fast",
        "-p",
        "rumoca-exec-cuda",
        "--example",
        "sonic_free_prefix",
        "--",
    ]);
    if warp_broadphase.is_some() {
        command.arg("--compare-broadphase");
    }
    if policy_bridge.is_some() {
        command.arg("--policy-bridge");
    }
    command
        .arg(cubins.canonicalize()?)
        .arg(reference.canonicalize()?);
    if let Some(warp) = warp_broadphase {
        command.arg(warp.canonicalize()?);
    }
    if let Some(directory) = policy_bridge {
        let bridge = directory.join("signals/policy_signals_bridge.cubin");
        let layout = directory.join("signals/generated/policy_signals_layout.toml");
        let layout: Table = fs::read_to_string(layout)?.parse()?;
        command
            .arg(bridge.canonicalize()?)
            .args(super::policy_actor::layout_argument_values(
                &layout,
                &[
                    "y_stride",
                    "p_stride",
                    "motorEffort",
                    "rootQuat",
                    "worldVelocity",
                    "rootAngularVelocity",
                    "jointPosition",
                    "jointVelocity",
                    "gaitTime",
                    "rootHeight",
                ],
            )?);
    }
    checked(&mut command)
}

fn stage_schedule(target: &Path, source: &Path) -> Result<()> {
    const HEADER: &str = "free_prefix_schedule.cuh";
    let template = format!("{HEADER}.jinja");
    fs::copy(source, target.join(&template))?;
    let manifest = target.join("target.toml");
    let mut profile: Table = fs::read_to_string(&manifest)?.parse()?;
    profile["files"]
        .as_array_mut()
        .context("resident CUDA target files")?
        .push(Value::Table(Table::from_iter([
            ("path".into(), Value::String(HEADER.into())),
            ("template".into(), Value::String(template)),
        ])));
    fs::write(manifest, toml::to_string(&profile)?)?;
    Ok(())
}

const STAGES: [(&str, &str, &str); 10] = [
    (
        "kinematics",
        "Agibot089ResidentKinematics",
        "kinematic_branches_warp.cu",
    ),
    (
        "inertial",
        "ResidentInertialFrame",
        "inertial_frames_resident.cu",
    ),
    (
        "geometry",
        "Agibot089AttachmentFrames",
        "geometry_resident.cu.jinja",
    ),
    ("broadphase", "Agibot089Broadphase", "broadphase_warp.cu"),
    ("center", "Agibot089CenterOfMass", "center_of_mass_warp.cu"),
    ("mass", "Agibot089MassAssembly", "mass_assembly_warp.cu"),
    (
        "body",
        "Agibot089BodyForces",
        "body_force_resident.cu.jinja",
    ),
    (
        "actuation",
        "Agibot089Actuation",
        "actuation_resident.cu.jinja",
    ),
    ("euler", "Agibot089EulerKinematics", "euler_warp.cu"),
    (
        "inertia",
        "Agibot089ResidentInertia",
        "inertia_resident.cu.jinja",
    ),
];

fn build_stage(
    root: &Path,
    device: &Args,
    output: &Path,
    (name, model, schedule): (&str, &str, &str),
) -> Result<()> {
    let fixture = root.join("examples/benchmarks/agibot_speed");
    let directory = output.join(name);
    fs::create_dir(&directory)?;
    let target = directory.join("target");
    prepare_resident_target(
        root,
        &fixture,
        &target,
        CallPrecision::Binary32Wide,
        "free_prefix_owners.cuh",
        &["free_prefix.cu", "warp_launch_abi.cuh"],
    )?;
    stage_schedule(&target, &fixture.join(schedule))?;
    compile_model(root, device, &directory, &fixture, model)?;
    let generated = directory.join("generated");
    checked(
        nvcc(device, &generated, None)
            .args(["--fmad=false", "--ftz=false", "--cubin"])
            .arg(generated.join("free_prefix.cu"))
            .arg("-o")
            .arg(output.join(format!("{name}.cubin"))),
    )
}

pub(crate) fn run(root: &Path, args: &FreePrefixArgs) -> Result<()> {
    let device = &args.device;
    let output = create_build(device)?;
    let mut builds = Builds::default();
    builds.prefetch_toolkit(&args.build, &device.nvcc);
    let directory = output.as_path();
    let jobs =
        STAGES.map(|stage| builds.submit(move || build_stage(root, device, directory, stage)));
    builds.run(&args.build, device.full_source_roots);
    for job in jobs {
        job.finish()?;
    }
    if device.check {
        let reference = args
            .reference
            .as_deref()
            .context("free prefix replay needs --reference")?;
        replay(root, &output, reference, None, None)?;
    }
    println!("{}", output.display());
    Ok(())
}
