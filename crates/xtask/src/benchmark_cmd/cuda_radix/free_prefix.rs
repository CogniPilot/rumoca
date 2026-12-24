//! Compile the first resident SONIC 089 free-motion stages directly from Modelica.

use super::{
    Args, CallPrecision, checked, compile_model, create_build, nvcc, prepare_resident_target,
};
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
    /// Frozen SONIC 089 free-motion stage inputs and reference outputs.
    #[arg(long, required_if_eq("check", "true"), requires = "check")]
    reference: Option<PathBuf>,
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

pub(crate) fn run(root: &Path, args: &FreePrefixArgs) -> Result<()> {
    let fixture = root.join("examples/benchmarks/agibot_speed");
    let device = &args.device;
    let output = create_build(device)?;
    for (name, model, schedule) in [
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
        ("center", "Agibot089CenterOfMass", "center_of_mass_warp.cu"),
        ("mass", "Agibot089MassAssembly", "mass_assembly_warp.cu"),
    ] {
        let directory = output.join(name);
        fs::create_dir(&directory)?;
        let target = directory.join("target");
        prepare_resident_target(
            root,
            &fixture,
            &target,
            CallPrecision::Binary32Wide,
            "free_prefix_owners.cuh",
            &["free_prefix.cu"],
        )?;
        stage_schedule(&target, &fixture.join(schedule))?;
        compile_model(root, device, &directory, &fixture, model)?;
        let generated = directory.join("generated");
        checked(
            nvcc(device, &generated, None)
                .args(["--fmad=false", "--cubin"])
                .arg(generated.join("free_prefix.cu"))
                .arg("-o")
                .arg(output.join(format!("{name}.cubin"))),
        )?;
    }
    if device.check {
        let reference = args
            .reference
            .as_deref()
            .context("free prefix replay needs --reference")?;
        let reference = reference.canonicalize()?;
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
                    "sonic_free_prefix",
                    "--",
                ])
                .arg(&output)
                .arg(reference),
        )?;
    }
    println!("{}", output.display());
    Ok(())
}
