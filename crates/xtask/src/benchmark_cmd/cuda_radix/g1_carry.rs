// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Check the G1 and its second free body against recorded contact-start intervals.
use super::{
    CallPrecision, checked, compile_entry, compile_with_roots, g1,
    g1_deployment::{self, Policy, Program},
    prepare_resident_target, resident_sources,
};
use crate::benchmark_cmd::{cuda_builds::ModuleBuild, microduck_cuda::hash};
use anyhow::{Context, Result, ensure};
use serde::Deserialize;
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
    time::Instant,
};

#[derive(clap::Args, Clone, Debug, PartialEq, Eq)]
pub(crate) struct Args {
    /// A new build directory or a previous build with --replay.
    output: PathBuf,
    /// Output of verify nabla ... hoi --capture-dynamics, or an A3 carry profile.
    /// A G1 compile-only build for training needs no recorded capture.
    #[arg(
        required_unless_present = "compile_only",
        required_if_eq("agibot", "true")
    )]
    reference: Option<PathBuf>,
    /// Compile the imported AgiBot model. G1 captures are inapplicable to this rig.
    #[arg(long,requires_all=["compile_only","pullback"])]
    agibot: bool,
    #[arg(long, required_unless_present = "replay")]
    compiler: Option<PathBuf>,
    #[arg(long, required_unless_present = "replay", requires = "compiler")]
    msl: Option<PathBuf>,
    #[arg(long, default_value = "nvcc")]
    nvcc: PathBuf,
    #[command(flatten)]
    build: ModuleBuild,
    #[arg(long, default_value = "sm_86")]
    arch: String,
    #[arg(long)]
    deployment: Option<PathBuf>,
    #[arg(long, conflicts_with_all = ["compiler","deployment","compile_only","build_cache","split_compile"])]
    replay: bool,
    #[arg(long)]
    compile_only: bool,
    /// Compile and check the held-command pullback alongside the forward rollout.
    #[arg(long)]
    pullback: bool,
    /// Save all contact witnesses to trade checkpoint memory for less rematerialization.
    #[arg(long, requires = "pullback", conflicts_with = "replay")]
    retain_contacts: bool,
    /// Cache this many witnesses per tick (default 8). Rebuild overflow in solver order.
    #[arg(long, requires = "pullback", conflicts_with_all = ["retain_contacts", "replay"],
        value_parser = clap::value_parser!(u32).range(1..=64))]
    contact_cache: Option<u32>,
    /// Store the implicit factor by independent free roots. Keep the contact Hessian whole.
    #[arg(long, requires = "pullback", conflicts_with = "replay")]
    pack_root_q: bool,
    /// Probe the saved physics step at fixed warm starts with symmetric perturbations.
    #[arg(long, requires = "pullback", conflicts_with = "compile_only")]
    finite_difference: bool,
    /// Measure foot–floor guard costs on the verified poses without changing solver steps.
    #[arg(long, conflicts_with = "agibot")]
    time_guards: bool,
    /// Compare 10, 5, 2.5 and 1.25 ms physics and foot guards over a held command.
    #[arg(long, requires_all = ["time_guards","pullback"])]
    step_study: bool,
}

const PAIRS: &str = "4c598ca8244f196a2ea1368eac6be0e1b2c8f7b52deb8a57796a192db9a85195";
const PROTOCOL: &str = "66822979b8dee91664497fe9f86826240ba8fbabf197ac90d8d7198b427dfa42";

#[derive(Deserialize)]
struct Metadata {
    worlds: usize,
    iterations: usize,
    order: String,
    engine: String,
    version: String,
    key: String,
    actor: String,
    protocol: String,
    pairs: String,
    input: String,
    contacts: String,
    implicit: String,
    constraint: String,
    step1: String,
    step4: String,
}

impl Metadata {
    fn check(&self, dir: &Path) -> Result<()> {
        ensure!(
            self.worlds == 4 * 656
                && self.iterations == 5
                && matches!(self.order.as_str(), "ordered" | "default")
                && self.engine == "forest"
                && self.version == "1.0.5"
                && self.protocol == PROTOCOL
                && self.pairs == PAIRS,
            "expected the nominal five-iteration G1 box scene and contact table"
        );
        ensure!(
            !self.key.is_empty()
                && self.actor.len() == 64
                && self.actor.bytes().all(|b| b.is_ascii_hexdigit()),
            "missing engine or checkpoint identity"
        );
        for (name, expected, count) in [
            ("pairs", &self.pairs, 536 * 4),
            ("input", &self.input, self.worlds * 238),
            ("contacts", &self.contacts, self.worlds * 64 * 9),
            ("implicit", &self.implicit, self.worlds * 902),
            ("constraint", &self.constraint, self.worlds * 1181),
            ("step1", &self.step1, self.worlds * 242),
            ("step4", &self.step4, self.worlds * 254),
        ] {
            let path = dir.join(format!("{name}.bin"));
            ensure!(
                fs::metadata(&path)?.len() == (count * 4) as u64 && hash(&path)? == *expected,
                "wrong length or digest for {name}.bin"
            );
        }
        println!(
            "NablaEngine {} {} model {}, actor {}",
            self.version, self.order, self.key, self.actor
        );
        Ok(())
    }
}

pub(super) fn sources(
    root: &Path,
    out: &Path,
    msl: &Path,
    profile: Option<&Path>,
) -> Result<(PathBuf, Vec<PathBuf>)> {
    use super::resident_sources::subset;
    let fixture = root.join("examples/benchmarks/unitree_g1");
    let roots = g1::sources(root, out, msl, false)?;
    let Some(profile) = profile else {
        return Ok((fixture, roots));
    };
    ensure!(
        roots[0] == out.join("sources/Rumoca"),
        "expected a supported MSL directory"
    );
    subset(
        &root.join("modelica/Rumoca"),
        &roots[0],
        &[
            "Actuators/package.mo",
            "Actuators/ParallelTransmission.mo",
            "Actuators/sampleDelay.mo",
        ],
    )?;
    subset(
        &root.join("modelica/packs/RumPakStd"),
        &roots[1],
        &[
            "Entities/AgibotA3Ultra/package.mo",
            "Entities/AgibotA3Ultra/SonicActuators.mo",
            "Entities/AgibotA3Ultra/AnkleJacobianTables.mo",
        ],
    )?;
    let local = out.join("profile");
    subset(
        &fixture,
        &local,
        &[
            "G1Carry.mo",
            "G1CarryTask.mo",
            "G1Sensitivity.mo",
            "G1Tree.mo",
            "G1Tiles.mo",
            "G1Split.mo",
            "DeviceRounding.mo",
            "CarryPayload.mo",
        ],
    )?;
    subset(
        &fixture.join("first_order/hoi/agibot"),
        &local,
        &["HingeRig.mo", "G1CarryData.mo"],
    )?;
    subset(profile, &local, &["A3CarryPlant.mo"])?;
    Ok((local, roots))
}

fn compile(root: &Path, args: &Args, cubin: &Path) -> Result<()> {
    compile_step(root, args, cubin, None)
}

fn compile_step(root: &Path, args: &Args, cubin: &Path, ticks: Option<u32>) -> Result<()> {
    args.build
        .run(&args.nvcc, || build_step(root, args, cubin, ticks))
}

fn build_step(root: &Path, args: &Args, cubin: &Path, ticks: Option<u32>) -> Result<()> {
    let fixture = root.join("examples/benchmarks/unitree_g1");
    let policy = fixture.join(if args.pullback {
        "deployments/rtx3090-carry.toml"
    } else {
        "deployments/rtx3090-adjoint.toml"
    });
    ensure!(
        args.arch == "sm_86" || args.deployment.is_some(),
        "supply --deployment for {}",
        args.arch
    );
    let start = Instant::now();
    fs::create_dir(&args.output)?;
    let binding = "g1_tree.cuh";
    g1_deployment::stage(
        root,
        &fixture,
        &args.output.join("target"),
        binding,
        Policy {
            program: if args.pullback {
                Program::CarryAdjoint
            } else {
                Program::Carry
            },
            integer: None,
            deployment: Some(args.deployment.as_deref().unwrap_or(&policy)),
            warp_maps: false,
        },
    )?;
    let msl = args.msl.as_deref().context("missing MSL root")?;
    let (fixture, sources) = sources(
        root,
        &args.output,
        msl,
        args.reference.as_deref().filter(|_| args.agibot),
    )?;
    let entry = resident_sources::local_entry(
        &fixture.join("G1Carry.mo"),
        &args.output,
        sources.first().map(PathBuf::as_path),
    )?;
    if let Some(count) = ticks {
        stage_rig(&args.output, &entry, count)?;
    }
    compile_entry(
        args.compiler.as_deref().context("missing compiler")?,
        &args.output,
        &entry,
        "G1Carry",
        &sources.iter().map(PathBuf::as_path).collect::<Vec<_>>(),
    )?;
    let generated = start.elapsed().as_secs_f64();
    checked(
        args.build
            .cubin(&args.nvcc, &args.arch)
            .arg("-Xptxas=-v")
            .args(args.retain_contacts.then_some("-DRMC_RETAIN_CONTACTS=1"))
            .args(args.pack_root_q.then_some("-DRMC_PACK_ROOT_Q=1"))
            .args(
                args.contact_cache
                    .map(|n| format!("-DRMC_CONTACT_CACHE={n}")),
            )
            .arg(args.output.join("generated").join(binding))
            .arg("-o")
            .arg(cubin),
    )?;
    println!(
        "Carry Modelica to CUDA {generated:.3} s, through cubin {:.3} s",
        start.elapsed().as_secs_f64()
    );
    Ok(())
}

// Only the local alias changes. Full library mode returns the original
// entry and must never write a sibling of that file.
fn stage_rig(out: &Path, entry: &Path, ticks: u32) -> Result<()> {
    let local = out.join("local");
    ensure!(
        entry == local.join("G1Carry.mo"),
        "step study needs staged Modelica sources"
    );
    ensure!(matches!(ticks, 2 | 8 | 16), "invalid step refinement");
    let dt = 0.02 / f64::from(ticks);
    fs::write(
        local.join("HingeRig.mo"),
        format!("package HingeRig = RumPakStd.Entities.UnitreeG1.Data(stepSize = {dt});\n"),
    )?;
    Ok(())
}

fn study_modules(root: &Path, args: &Args, study: &Path) -> Result<()> {
    if !args.replay {
        fs::create_dir(study)?;
    }
    for ticks in [2, 8, 16] {
        let mut trial = args.clone();
        trial.output = study.join(format!("{ticks}-ticks"));
        let cubin = trial.output.join("carry.cubin");
        if !args.replay {
            compile_step(root, &trial, &cubin, Some(ticks))?;
        }
        ensure!(
            cubin.is_file(),
            "missing {}. Build with --step-study first",
            cubin.display()
        );
    }
    Ok(())
}

fn compile_guards(root: &Path, args: &Args, out: &Path, cubin: &Path) -> Result<()> {
    const BINDING: &str = "g1_floor_guards.cuh";
    fs::create_dir(out)?;
    let msl = args.msl.as_deref().context("missing MSL root")?;
    let (fixture, roots) = sources(root, out, msl, None)?;
    if roots.first() == Some(&out.join("sources/Rumoca")) {
        resident_sources::subset(
            &root.join("modelica/Rumoca"),
            &roots[0],
            &[
                "DifferentialEquations/package.mo",
                "DifferentialEquations/DenseOutput.mo",
                "DifferentialEquations/EventSensitivity.mo",
            ],
        )?;
    }
    let target = out.join("target");
    prepare_resident_target(
        root,
        &fixture,
        &target,
        CallPrecision::Binary32Wide,
        BINDING,
        &[],
    )?;
    let entry = target.join(format!("{BINDING}.jinja"));
    let body = fs::read_to_string(&entry)?;
    let ports = fs::read_to_string(fixture.join("first_order/hoi/floor_ports.cuh.jinja"))?;
    fs::write(
        entry,
        format!("{{% set project_primal_calls = true %}}\n{body}\n{ports}"),
    )?;
    compile_with_roots(
        args.compiler.as_deref().context("missing compiler")?,
        out,
        &fixture,
        "G1FootGuards",
        &roots.iter().map(PathBuf::as_path).collect::<Vec<_>>(),
    )?;
    checked(
        args.build
            .cubin(&args.nvcc, &args.arch)
            .arg(out.join("generated").join(BINDING))
            .arg("-o")
            .arg(cubin),
    )
}

pub(super) fn check_task(dir: &Path) -> Result<()> {
    let metadata: Metadata = toml::from_str(&fs::read_to_string(dir.join("capture.toml"))?)?;
    metadata.check(dir)?;
    ensure!(
        metadata.order == "ordered",
        "expected the ordered carry capture"
    );
    check_task_files(dir)
}

pub(super) fn check_task_files(dir: &Path) -> Result<()> {
    let hashes: std::collections::BTreeMap<String, String> =
        toml::from_str(&fs::read_to_string(dir.join("task.toml"))?)?;
    ensure!(
        hashes.get("input") == Some(&hash(&dir.join("input.bin"))?),
        "task input mismatch"
    );
    for field in [
        "data", "values", "force", "obs", "seed", "dr", "ds", "smooth", "markers", "gap64",
    ] {
        let digest = hash(&dir.join(format!("{field}.f32")))?;
        ensure!(
            hashes.get(field) == Some(&digest),
            "task capture mismatch in {field}"
        );
    }
    Ok(())
}

pub(super) fn run(root: &Path, args: &Args) -> Result<()> {
    if args.agibot {
        ensure!(args.reference.is_some(), "missing A3 carry profile");
        return compile(root, args, &args.output.join("carry.cubin"));
    }
    let Some(reference) = args.reference.as_deref() else {
        ensure!(
            args.compile_only && !args.time_guards,
            "replay and guard measurements require a capture"
        );
        return compile(root, args, &args.output.join("carry.cubin"));
    };
    let metadata: Metadata = toml::from_str(&fs::read_to_string(reference.join("capture.toml"))?)?;
    metadata.check(reference)?;
    let companion = reference.join("ordered");
    let compare_orders = metadata.order == "default" && companion.exists();
    if compare_orders {
        let ordered: Metadata =
            toml::from_str(&fs::read_to_string(companion.join("capture.toml"))?)?;
        ordered.check(&companion)?;
        ensure!(
            ordered.order == "ordered"
                && ordered.input == metadata.input
                && ordered.actor == metadata.actor
                && ordered.key != metadata.key,
            "expected distinct deployments on the same actor, states and adjoint seeds"
        );
    }
    ensure!(
        !(args.pullback || args.time_guards)
            || args.compile_only
            || metadata.order == "ordered"
            || compare_orders,
        "pullback and floor timing require a matching ordered capture"
    );
    let cubin = args.output.join("carry.cubin");
    let guards = args.output.join("guards");
    let module = guards.join("floor.cubin");
    if !args.replay {
        compile(root, args, &cubin)?;
        if args.time_guards {
            args.build
                .run(&args.nvcc, || compile_guards(root, args, &guards, &module))?;
        }
    }
    let mut options = Vec::new();
    let study = args.output.join("step-study");
    if args.step_study {
        study_modules(root, args, &study)?;
        options.extend([Path::new("--step-study"), study.as_path()]);
    }
    if args.time_guards {
        ensure!(
            module.is_file(),
            "build the carry module with --time-guards before replay"
        );
        options.extend([Path::new("--time-guards"), module.as_path()]);
    }
    if args.compile_only {
        return Ok(());
    }
    checked(
        Command::new("cargo")
            .args([
                "run",
                "--quiet",
                "--locked",
                "--profile",
                "msl-fast",
                "-p",
                "rumoca-exec-cuda",
                "--example",
                "g1_adjoint",
                "--",
            ])
            .arg(&cubin)
            .arg("--carry")
            .arg(reference)
            .args((metadata.order == "ordered").then_some("--ordered"))
            .args(compare_orders.then_some("--compare-orders"))
            .args(options)
            .args(args.pullback.then_some("--pullback"))
            .args(args.finite_difference.then_some("--finite-difference")),
    )
}

#[cfg(test)]
mod tests {
    use super::Args;
    use clap::Parser;

    #[derive(Parser)]
    struct Cli {
        #[command(flatten)]
        run: Args,
    }

    fn parse(flags: &str) -> Result<Args, clap::Error> {
        let base = "test out ref";
        Cli::try_parse_from(base.split_whitespace().chain(flags.split_whitespace()))
            .map(|cli| cli.run)
    }

    #[test]
    fn standalone_g1_training_build_needs_no_reference() {
        let base = [
            "carry",
            "out",
            "--compiler",
            "rumoca",
            "--msl",
            "msl",
            "--pullback",
        ];
        assert!(Cli::try_parse_from(base).is_err());
        let build = base.into_iter().chain(["--compile-only"]);
        assert!(Cli::try_parse_from(build.clone()).is_ok());
        assert!(Cli::try_parse_from(build.chain(["--agibot"])).is_err());
    }

    #[test]
    fn step_study_uses_only_local_rig_modifications() -> anyhow::Result<()> {
        let out = tempfile::tempdir()?;
        let local = out.path().join("local");
        std::fs::create_dir(&local)?;
        let entry = local.join("G1Carry.mo");
        let original = out.path().join("HingeRig.mo");
        std::fs::write(&original, "untouched")?;
        assert!(super::stage_rig(out.path(), &out.path().join("G1Carry.mo"), 2).is_err());
        assert!(super::stage_rig(out.path(), &entry, 0).is_err());
        for (count, dt) in [(2, "0.01"), (8, "0.0025"), (16, "0.00125")] {
            super::stage_rig(out.path(), &entry, count)?;
            assert_eq!(
                std::fs::read_to_string(local.join("HingeRig.mo"))?,
                format!("package HingeRig = RumPakStd.Entities.UnitreeG1.Data(stepSize = {dt});\n")
            );
        }
        assert_eq!(std::fs::read_to_string(original)?, "untouched");
        assert!(parse("--replay --step-study").is_err());
        assert!(parse("--replay --time-guards --step-study").is_err());
        assert!(parse("--replay --time-guards --pullback --step-study")?.step_study);
        Ok(())
    }

    #[test]
    fn root_packing_is_an_independent_pullback_build_choice() -> Result<(), clap::Error> {
        let build = "--compiler rumoca --msl msl --pullback";
        assert!(!parse(build)?.pack_root_q);
        for mode in ["", "--contact-cache 7", "--retain-contacts"] {
            assert!(parse(&format!("{build} --pack-root-q {mode}"))?.pack_root_q);
        }
        assert!(parse("--compiler rumoca --msl msl --pack-root-q").is_err());
        assert!(parse("--replay --pullback --pack-root-q").is_err());
        Ok(())
    }

    #[test]
    fn contact_cache_is_a_bounded_pullback_build_choice() -> Result<(), clap::Error> {
        let build = "--compiler rumoca --msl msl --pullback";
        assert_eq!(parse(build)?.contact_cache, None);
        assert!(parse(&format!("{build} --retain-contacts"))?.retain_contacts);
        for n in [1, 8, 24, 32, 64] {
            let args = parse(&format!("{build} --contact-cache {n}"))?;
            assert_eq!(args.contact_cache, Some(n));
            assert!(!args.retain_contacts);
        }
        for extra in ["0", "65", "32 --retain-contacts"] {
            assert!(parse(&format!("{build} --contact-cache {extra}")).is_err());
        }
        assert!(parse("--compiler rumoca --msl msl --contact-cache 32").is_err());
        assert!(parse("--replay --pullback --contact-cache 32").is_err());
        Ok(())
    }
}
