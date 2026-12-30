// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Verify Pollen's Velocity2 release inputs for training or checkpoint replay.

use super::{
    cuda_builds::checked,
    git, is_checkout_root,
    microduck_cuda::{backlash_modules, cuda_runtime, hash},
};
use anyhow::{Context, Result, ensure};
use std::{
    collections::BTreeMap,
    env, fs,
    path::{Path, PathBuf, absolute},
    process::Command,
};

const REVISION: &str = "2f1f76bc6abb4df32ebf46510215b3d2c497c2b9";
// pollen-robotics/microduck-training, bundles/velocity2/441tzs6d_3750.
const RELEASE: &[(&str, &str)] = &[
    (
        "bundle.json",
        "603199affa8937ff765e63e64c4dbba3fd94df1b0917bac1193ffdb02cffdb36",
    ),
    (
        "wandb_config.yaml",
        "439bfc0d149574a8c72a3cf49e7459ee9459622f2e5f674854cfcc43db5c459a",
    ),
    (
        "model_3750.pt",
        "702c01bd02aeda1d7869390342e00298193e7071d475f3776e0a6eedfc5c8209",
    ),
];

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(crate) struct Args {
    /// Clean checkout of pollen-robotics/microduck_rl at the release revision.
    pollen: PathBuf,
    /// Release directory containing bundle.json, wandb_config.yaml and model_3750.pt.
    bundle: PathBuf,
    /// Fresh directory for the reference run.
    output: PathBuf,
    /// Interpreter in the Pollen training environment.
    #[arg(long)]
    python: PathBuf,
    /// Python overlay containing MJLab, MuJoCo and MuJoCo Warp 4.1.
    #[arg(long)]
    libraries: PathBuf,
    /// Parallel training environments.
    #[arg(long, default_value_t = 4096, value_parser = clap::value_parser!(u32).range(1..))]
    worlds: u32,
    /// Complete PPO updates.
    #[arg(long, default_value_t = 2, value_parser = clap::value_parser!(u32).range(1..))]
    updates: u32,
    /// Record one untimed reference update with 4 to 32 worlds.
    #[arg(long)]
    capture: bool,
}

fn verify_release(bundle: &Path) -> Result<()> {
    for &(name, expected) in RELEASE {
        let file = bundle.join(name);
        let actual = hash(&file).with_context(|| format!("read {}", file.display()))?;
        ensure!(
            actual == expected,
            "Pollen release SHA-256 mismatch for {}",
            file.display()
        );
    }
    Ok(())
}

fn command(root: &Path, args: &Args) -> Result<Command> {
    ensure!(
        !args.capture || (args.updates == 1 && (4..=32).contains(&args.worlds)),
        "Pollen capture requires --updates 1 and --worlds 4 through 32"
    );
    let output = absolute(&args.output)?;
    ensure!(
        fs::symlink_metadata(&output).is_err_and(|e| e.kind() == std::io::ErrorKind::NotFound),
        "expected a fresh Pollen output directory at {}",
        output.display()
    );
    let pollen = args.pollen.canonicalize()?;
    let libraries = args.libraries.canonicalize()?;
    for package in ["mjlab", "warp", "mujoco", "mujoco_warp"] {
        ensure!(
            libraries.join(package).join("__init__.py").is_file(),
            "missing {package} in {}",
            libraries.display()
        );
    }
    // Preserve the virtual environment's interpreter symlink when changing cwd.
    let mut run = Command::new(absolute(&args.python)?);
    // Keep the simulator's warning log out of the pinned source checkout.
    run.current_dir(&output)
        .env("POLLEN_SRC", pollen.join("src"))
        .env(
            "PYTHONPATH",
            env::join_paths([
                pollen.join("src"),
                libraries,
                absolute(root)?.join("examples/benchmarks/agibot_speed"),
            ])?,
        )
        .env("MUJOCO_GL", "disable")
        .arg("-u")
        .arg(absolute(root)?.join("examples/benchmarks/microduck_training/pollen_reference.py"))
        .arg("--bundle")
        .arg(args.bundle.canonicalize()?)
        .arg("--output")
        .arg(output)
        .arg("--worlds")
        .arg(args.worlds.to_string())
        .arg("--updates")
        .arg(args.updates.to_string())
        .args(args.capture.then_some("--capture"));
    Ok(run)
}

fn verify_inputs(pollen: &Path, bundle: &Path) -> Result<()> {
    ensure!(
        pollen.join("src/mjlab_microduck/__init__.py").is_file()
            && is_checkout_root(pollen)?
            && git(pollen, &["rev-parse", "HEAD"])? == REVISION
            && git(pollen, &["status", "--porcelain", "--untracked-files=all"])?.is_empty(),
        "expected a clean Pollen microduck_rl checkout at {REVISION}"
    );
    verify_release(bundle)
}

pub(crate) fn run(root: &Path, args: &Args) -> Result<()> {
    verify_inputs(&args.pollen, &args.bundle)?;
    let mut reference = command(root, args)?;
    let reference = cuda_runtime(&mut reference)?;
    fs::create_dir_all(
        absolute(&args.output)?
            .parent()
            .context("output has no parent")?,
    )?;
    fs::create_dir(&args.output)?;
    checked(reference)
}

#[derive(clap::Args, Clone, Debug, PartialEq, Eq)]
pub(crate) struct TeacherArgs {
    /// Unmodified training checkout from the walking teacher release.
    pollen: PathBuf,
    /// Original 441tzs6d_3750 bundle, used as evidence, never as initial weights.
    bundle: PathBuf,
    /// New run directory.
    output: PathBuf,
    /// Interpreter with the dependencies in the original uv.lock.
    #[arg(long)]
    python: PathBuf,
    /// Last zero-based checkpoint to compute. The published policy is 3750.
    #[arg(long, default_value_t = 3750, value_parser = clap::value_parser!(u32).range(0..10000))]
    through: u32,
    /// Smaller diagnostic batches are separate from the 4096-world reproduction.
    #[arg(long, default_value_t = 4096, value_parser = clap::value_parser!(u32).range(1..=4096))]
    worlds: u32,
    /// Number of trajectories recorded for the Lab monitor.
    #[arg(long, default_value_t = 0)]
    record_worlds: u32,
    /// Use the compiled Rumoca learner. Defaults to the shared MJLab simulator.
    #[arg(long, num_args = 3, value_names = ["MODULES", "BRIDGE", "CUBLAS_LT"])]
    rumoca_ppo: Vec<PathBuf>,
    /// Advance the teacher with the complete Rumoca Backlash CUDA graph.
    #[arg(long, requires = "rumoca_ppo", value_name = "STAGES")]
    rumoca_physics: Option<PathBuf>,
    /// Reuse native contacts only for bit-identical geometry in the immutable teacher scene.
    #[arg(long, requires = "rumoca_physics")]
    reuse_contacts: bool,
    /// Batch rest-pose inverse inertia projections after domain randomization.
    #[arg(long, requires = "rumoca_physics")]
    reset_weights: bool,
    /// Train both backends, then score their final policies on the same 128 held-out Warp worlds.
    #[arg(long, requires = "rumoca_physics", conflicts_with_all = ["capture", "evaluate", "record_worlds"])]
    paired: bool,
    /// Reverse the paired training order to check for warm-up and clock drift.
    #[arg(long, requires = "paired")]
    native_first: bool,
    /// Run a frozen teacher checkpoint on fresh resets with no PPO updates.
    #[arg(long, conflicts_with_all = ["rumoca_ppo", "through", "capture", "record_worlds"])]
    evaluate: Option<PathBuf>,
    /// Use Rumoca dynamics for the frozen policy. Defaults to MuJoCo Warp.
    #[arg(long, requires = "evaluate", num_args = 2, value_names = ["BRIDGE", "STAGES"])]
    evaluation_plant: Vec<PathBuf>,
    #[arg(long, requires = "evaluate", default_value_t = 250, value_parser = clap::value_parser!(u32).range(1..=1000))]
    evaluation_steps: u32,
    /// Score a fixed 0.25 m/s forward command with neutral head and body targets.
    #[arg(long, requires = "evaluate")]
    straight_walk: bool,
    /// Start frozen evaluation at this curriculum step per world instead of the checkpoint's.
    #[arg(long, requires = "evaluate", value_parser = clap::value_parser!(u32).range(0..=240000))]
    curriculum_step: Option<u32>,
    /// Capture one fresh RSL-RL update for a CUDA replay check.
    #[arg(long, conflicts_with = "rumoca_ppo")]
    capture: bool,
}

pub(crate) fn teacher(root: &Path, args: &TeacherArgs) -> Result<()> {
    ensure!(
        args.record_worlds <= args.worlds,
        "too many recorded worlds"
    );
    ensure!(
        !args.capture
            || (args.through == 0 && (4..=32).contains(&args.worlds) && args.record_worlds == 0),
        "capture requires --through 0, 4 to 32 worlds and no recording"
    );
    verify_inputs(&args.pollen, &args.bundle)?;
    if args.paired {
        return paired_teacher(root, args);
    }
    run_teacher(root, args, None)
}

fn run_teacher(root: &Path, args: &TeacherArgs, gpu: Option<&str>) -> Result<()> {
    let src = args.pollen.canonicalize()?.join("src");
    let bench = absolute(root)?.join("examples/benchmarks");
    let script = absolute(root)?.join("examples/benchmarks/microduck/teacher.py");
    let output = absolute(&args.output)?;
    let mut run = Command::new(absolute(&args.python)?);
    run.current_dir(&output)
        .env("POLLEN_SRC", &src)
        .env(
            "PYTHONPATH",
            env::join_paths([src, bench.join("microduck_training")])?,
        )
        .env("WANDB_MODE", "disabled")
        .env("PYTHONNOUSERSITE", "1")
        .env("MUJOCO_GL", "disable")
        .arg("-u")
        .arg(script)
        .arg("--bundle")
        .arg(args.bundle.canonicalize()?)
        .arg("--through")
        .arg(args.through.to_string())
        .arg("--worlds")
        .arg(args.worlds.to_string())
        .arg("--record-worlds")
        .arg(args.record_worlds.to_string())
        .args(args.capture.then_some("--capture"));
    if !args.rumoca_ppo.is_empty() {
        run.arg("--rumoca-ppo");
        for path in &args.rumoca_ppo {
            run.arg(path.canonicalize()?);
        }
    }
    if let Some(build) = &args.rumoca_physics {
        run.arg("--rumoca-physics").arg(build.canonicalize()?);
        if args.reuse_contacts {
            run.arg("--reuse-contacts");
        }
        if args.reset_weights {
            run.arg("--reset-weights");
        }
    }
    if let Some(checkpoint) = &args.evaluate {
        run.arg("--evaluate")
            .arg(checkpoint.canonicalize()?)
            .arg("--evaluation-steps")
            .arg(args.evaluation_steps.to_string());
        if args.straight_walk {
            run.arg("--straight-walk");
        }
        if let Some(step) = args.curriculum_step {
            run.arg("--curriculum-step").arg(step.to_string());
        }
        if !args.evaluation_plant.is_empty() {
            run.arg("--evaluation-plant");
            for path in &args.evaluation_plant {
                run.arg(path.canonicalize()?);
            }
        }
    }
    let run = cuda_runtime(&mut run)?;
    fs::create_dir_all(output.parent().context("output has no parent")?)?;
    fs::create_dir(&output)?;
    let Some(uuid) = gpu else {
        return checked(run);
    };
    run.env("CUDA_VISIBLE_DEVICES", uuid);
    super::robot_study::telemetry::with_gpu_samples(
        uuid.to_owned(),
        &output.join("gpu.tsv"),
        || checked(run),
    )
}

fn matched_runs(args: &TeacherArgs) -> Result<[TeacherArgs; 4]> {
    ensure!(
        args.through >= 1,
        "paired timing requires at least two updates"
    );
    let mut native = args.clone();
    native.paired = false;
    native.native_first = false;
    native.output = args.output.join("native");
    let mut stock = native.clone();
    stock.output = args.output.join("stock");
    stock.rumoca_physics = None;
    stock.reuse_contacts = false;
    stock.reset_weights = false;
    stock.rumoca_ppo.clear();
    let evaluation = |arm: &str| TeacherArgs {
        output: args.output.join(format!("score-{arm}")),
        worlds: 128,
        evaluate: Some(
            args.output
                .join(arm)
                .join(format!("model_{}.pt", args.through)),
        ),
        ..stock.clone()
    };
    let score_native = evaluation("native");
    let score_stock = evaluation("stock");
    Ok([stock, native, score_native, score_stock])
}

const PPO_MODULES: &[&str] = &[
    "actor/mlp.cubin",
    "critic/mlp.cubin",
    "gradient/mlp_gradient.cubin",
    "mlp_sampling.cubin",
    "returns/mlp_returns.cubin",
    "schedule/mlp_schedule.cubin",
];

fn deployment(args: &TeacherArgs) -> Result<BTreeMap<PathBuf, String>> {
    let [learner, bridge, blas] = args.rumoca_ppo.as_slice() else {
        anyhow::bail!("missing paired learner");
    };
    let stages = args
        .rumoca_physics
        .as_ref()
        .context("missing paired plant")?;
    let mut binaries = BTreeMap::new();
    binaries.insert(PathBuf::from("bridge"), hash(bridge)?);
    binaries.insert(PathBuf::from("cublasLt"), hash(blas)?);
    for name in backlash_modules() {
        let file = stages.join(&name);
        let digest = hash(&file).with_context(|| file.display().to_string())?;
        binaries.insert(Path::new("plant").join(name), digest);
    }
    for name in PPO_MODULES {
        let file = learner.join(name);
        let digest = hash(&file).with_context(|| file.display().to_string())?;
        binaries.insert(Path::new("learner").join(name), digest);
    }
    Ok(binaries)
}

fn paired_teacher(root: &Path, args: &TeacherArgs) -> Result<()> {
    let [stock, native, score_native, score_stock] = matched_runs(args)?;
    let binaries = deployment(args)?;
    let uuid = super::robot_study::machine::device_uuid()?;
    let output = absolute(&args.output)?;
    fs::create_dir_all(output.parent().context("output has no parent")?)?;
    fs::create_dir(&output)?;
    fs::write(output.join("gpu.uuid"), &uuid)?;
    fs::write(
        output.join("deployment.json"),
        serde_json::to_vec_pretty(&binaries)?,
    )?;
    let (first, second) = if args.native_first {
        (&native, &stock)
    } else {
        (&stock, &native)
    };
    for run in [first, second, &score_native, &score_stock] {
        eprintln!("Velocity2 run in {}", run.output.display());
        run_teacher(root, run, Some(&uuid))?;
    }
    ensure!(
        binaries == deployment(args)?,
        "Velocity2 deployment changed during the paired comparison"
    );
    let report = Command::new(absolute(&args.python)?)
        .arg("-I")
        .arg(absolute(root)?.join("examples/benchmarks/microduck/teacher_report.py"))
        .arg(native.output)
        .arg(stock.output)
        .arg("--scores")
        .arg(score_native.output)
        .arg(score_stock.output)
        .stderr(std::process::Stdio::inherit())
        .output()?;
    ensure!(
        report.status.success(),
        "Velocity2 paired validation failed"
    );
    let path = output.join("report.json");
    fs::write(&path, report.stdout)?;
    println!("Verified Velocity2 comparison in {}", path.display());
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::verify_cmd::{VerifyArgs, VerifyCommand};
    use clap::Parser;

    fn parse(extra: &[&str]) -> Result<Args> {
        let base = [
            "xtask",
            "verify",
            "microduck-pollen",
            "repo",
            "bundle",
            "out",
            "--python",
            "venv/bin/python",
            "--libraries",
            "libs",
        ];
        let cli = crate::Cli::try_parse_from(base.into_iter().chain(extra.iter().copied()))?;
        let crate::Commands::Verify(VerifyArgs {
            command: VerifyCommand::MicroduckPollen(options),
        }) = cli.command
        else {
            panic!("expected the Pollen reference verifier");
        };
        Ok(options)
    }

    #[test]
    fn native_teacher_requires_the_learner() {
        let base = [
            "xtask",
            "verify",
            "microduck-teacher",
            "repo",
            "bundle",
            "out",
            "--python",
            "python",
            "--rumoca-physics",
            "stages",
        ];
        assert!(crate::Cli::try_parse_from(base).is_err());
        let both = base
            .into_iter()
            .chain(["--rumoca-ppo", "learner", "bridge", "blas"]);
        assert!(crate::Cli::try_parse_from(both.clone()).is_ok());
        assert!(crate::Cli::try_parse_from(both.chain(["--capture"])).is_err());
        let frozen = base[..8].iter().copied().chain(["--evaluate", "model.pt"]);
        let native = ["--evaluation-plant", "bridge", "stages"];
        assert!(crate::Cli::try_parse_from(frozen.clone()).is_ok());
        let straight = ["--straight-walk"];
        let stage = ["--curriculum-step", "6024"];
        assert!(crate::Cli::try_parse_from(frozen.clone().chain(stage)).is_ok());
        assert!(crate::Cli::try_parse_from(base[..8].iter().copied().chain(stage)).is_err());
        assert!(crate::Cli::try_parse_from(frozen.clone().chain(straight)).is_ok());
        assert!(crate::Cli::try_parse_from(base[..8].iter().copied().chain(straight)).is_err());
        assert!(crate::Cli::try_parse_from(frozen.clone().chain(native)).is_ok());
        assert!(crate::Cli::try_parse_from(frozen.chain(["--through", "3"])).is_err());
        assert!(crate::Cli::try_parse_from(base[..8].iter().copied().chain(native)).is_err());
    }

    #[test]
    fn teacher_deployment_detects_changed_modules() -> Result<()> {
        let cli = crate::Cli::try_parse_from([
            "xtask",
            "verify",
            "microduck-teacher",
            "repo",
            "bundle",
            "out",
            "--python",
            "python",
            "--paired",
            "--rumoca-ppo",
            "learner",
            "bridge",
            "blas",
            "--rumoca-physics",
            "plant",
        ])?;
        let crate::Commands::Verify(VerifyArgs {
            command: VerifyCommand::MicroduckTeacher(mut args),
        }) = cli.command
        else {
            anyhow::bail!("expected a teacher");
        };
        let tmp = tempfile::tempdir()?;
        for path in &mut args.rumoca_ppo {
            *path = tmp.path().join(&*path);
        }
        let plant = tmp.path().join("plant");
        args.rumoca_physics = Some(plant.clone());
        let modules = backlash_modules().map(|p| plant.join(p));
        let learner = PPO_MODULES.iter().map(|p| args.rumoca_ppo[0].join(p));
        for file in modules
            .chain(learner)
            .chain(args.rumoca_ppo[1..].iter().cloned())
        {
            fs::create_dir_all(file.parent().context("parent")?)?;
            fs::write(file, b"original")?;
        }
        let before = deployment(&args)?;
        assert_eq!(before.len(), 18);
        let changed = plant.join("newton/newton.cubin");
        fs::write(&changed, b"changed")?;
        assert_ne!(before, deployment(&args)?);
        fs::remove_file(changed)?;
        assert!(deployment(&args).is_err());
        Ok(())
    }

    #[test]
    fn teacher_pairs_trainers_and_uses_shared_final_evaluation() -> Result<()> {
        let base = [
            "xtask",
            "verify",
            "microduck-teacher",
            "repo",
            "bundle",
            "out",
            "--python",
            "python",
            "--through",
            "99",
            "--worlds",
            "512",
            "--paired",
        ];
        assert!(crate::Cli::try_parse_from(base).is_err());
        let both = base.into_iter().chain([
            "--rumoca-ppo",
            "learner",
            "bridge",
            "blas",
            "--rumoca-physics",
            "stages",
        ]);
        assert!(crate::Cli::try_parse_from(both.clone().chain(["--record-worlds", "1"])).is_err());
        let cli = crate::Cli::try_parse_from(both.chain([
            "--reuse-contacts",
            "--reset-weights",
            "--native-first",
        ]))?;
        let crate::Commands::Verify(VerifyArgs {
            command: VerifyCommand::MicroduckTeacher(mut options),
        }) = cli.command
        else {
            anyhow::bail!("expected a teacher");
        };
        let [stock, native, ours, theirs] = matched_runs(&options)?;
        assert!(options.native_first);
        assert!(!native.native_first && !stock.native_first);
        assert_eq!((stock.worlds, native.worlds), (512, 512));
        assert_eq!((stock.through, native.through), (99, 99));
        assert_eq!(native.rumoca_ppo.len(), 3);
        assert!(native.rumoca_physics.is_some());
        assert!(native.reuse_contacts);
        assert!(native.reset_weights);
        for run in [&stock, &ours, &theirs] {
            assert!(!run.reuse_contacts);
            assert!(!run.reset_weights);
            assert!(run.rumoca_ppo.is_empty() && run.rumoca_physics.is_none());
            assert!(run.evaluation_plant.is_empty());
        }
        assert_eq!((ours.worlds, theirs.worlds), (128, 128));
        assert_eq!(ours.evaluate, Some(native.output.join("model_99.pt")));
        assert_eq!(theirs.evaluate, Some(stock.output.join("model_99.pt")));
        options.through = 0;
        assert!(matched_runs(&options).is_err());
        Ok(())
    }

    #[test]
    fn release_defaults_and_nonempty_training() -> Result<()> {
        let args = parse(&[])?;
        assert_eq!((args.worlds, args.updates, args.capture), (4096, 2, false));
        assert!(parse(&["--updates", "0"]).is_err());
        assert!(parse(&["--worlds", "0"]).is_err());
        Ok(())
    }

    #[test]
    fn release_digest_is_pinned_independently_of_bundle_contents() -> Result<()> {
        let bundle = tempfile::tempdir()?;
        fs::write(bundle.path().join("bundle.json"), b"{}")?;
        let error = verify_release(bundle.path()).unwrap_err();
        assert!(error.to_string().contains("SHA-256 mismatch"));
        Ok(())
    }

    #[test]
    fn capture_uses_pinned_paths_and_rejects_existing_output() -> Result<()> {
        let temp = tempfile::tempdir()?;
        let root = temp.path().canonicalize()?;
        let mut args = parse(&["--capture", "--worlds", "8", "--updates", "1"])?;
        args.pollen = root.join("checkout");
        args.bundle = root.join("bundle");
        args.libraries = root.join("libraries");
        args.output = root.join("output");
        fs::create_dir(&args.pollen)?;
        fs::create_dir(&args.bundle)?;
        for package in ["mjlab", "warp", "mujoco", "mujoco_warp"] {
            let dir = args.libraries.join(package);
            fs::create_dir_all(&dir)?;
            fs::write(dir.join("__init__.py"), b"")?;
        }
        let run = command(&root, &args)?;
        assert_eq!(run.get_current_dir(), Some(args.output.as_path()));
        assert_eq!(run.get_program(), absolute(&args.python)?.as_os_str());
        let pythonpath = run
            .get_envs()
            .find(|(k, _)| *k == "PYTHONPATH")
            .unwrap()
            .1
            .unwrap();
        assert_eq!(
            env::split_paths(pythonpath).collect::<Vec<_>>(),
            [
                args.pollen.join("src"),
                args.libraries.clone(),
                root.join("examples/benchmarks/agibot_speed")
            ]
        );
        let argv = run.get_args().collect::<Vec<_>>();
        assert_eq!(argv[3], args.bundle.as_os_str());
        assert_eq!(argv[5], args.output.as_os_str());
        assert_eq!(&argv[6..], ["--worlds", "8", "--updates", "1", "--capture"]);
        args.updates = 2;
        assert!(command(&root, &args).is_err());
        args.updates = 1;
        args.worlds = 4096;
        assert!(command(&root, &args).is_err());
        args.worlds = 8;
        fs::create_dir(&args.output)?;
        assert!(command(&root, &args).is_err());
        Ok(())
    }
}
