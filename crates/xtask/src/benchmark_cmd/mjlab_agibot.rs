use super::training_samples::{record_task, time_arm};
use anyhow::{Context, Result, ensure};
use std::{
    env,
    path::{Path, PathBuf},
    process::Command,
};

const MJLAB_REVISION: &str = "ee7df0329cac999e9dec69415ee2346151fc9be9";

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(crate) struct Args {
    mjlab: PathBuf,
    assets: PathBuf,
    policy_signals: PathBuf,
    /// Interpreter in the locked MJLab reference environment.
    #[arg(long)]
    python: PathBuf,
    /// Compare MuJoCo and MuJoCo Warp 4.1.0 from this overlay with the pinned MJLab learner.
    #[arg(long)]
    warp41_libraries: Option<PathBuf>,
    #[arg(long, num_args = 1.., required = true, value_parser = clap::value_parser!(u32).range(1..))]
    worlds: Vec<u32>,
    #[arg(long, default_value_t = 3, value_parser = clap::value_parser!(u32).range(1..))]
    updates: u32,
    #[arg(long, default_value_t = 3, value_parser = clap::value_parser!(u32).range(1..))]
    repeats: u32,
    /// Override the reference PPO seed for a paired default-Warp trial.
    #[arg(long, conflicts_with_all = ["deterministic", "capture_policy", "rollout_steps"])]
    seed: Option<u32>,
    /// Measure a short policy rollout without updating the learner.
    #[arg(long, conflicts_with = "updates", value_parser = clap::value_parser!(u32).range(1..))]
    rollout_steps: Option<u32>,
    /// Measure inference, environment, physics and PPO CUDA stream intervals.
    #[arg(long, conflicts_with = "rollout_steps")]
    profile: bool,
    /// Allocate the reference Adam state before timing, as in the native learner.
    #[arg(long, conflicts_with_all = ["capture", "rollout_steps", "profile"])]
    preallocate_adam: bool,
    /// Record actor and critic tensors for one complete update outside timing.
    #[arg(long, group = "capture", conflicts_with_all = ["profile", "rollout_steps"])]
    capture_policy: Option<PathBuf>,
    /// Record CUDA sampling state and PPO permutations across consecutive updates without timing.
    #[arg(long, group = "capture", conflicts_with_all = ["profile", "rollout_steps"])]
    capture_sampling: Option<PathBuf>,
    /// Include per-tick states, forces and solver diagnostics in an untimed default-mode capture.
    #[arg(long, requires = "capture_sampling", conflicts_with = "deterministic")]
    capture_physics: bool,
    /// Isolate one class of Warp ordering guarantees in a diagnostic trace.
    #[arg(long, requires = "capture_physics", value_parser = [
        "contacts-and-rows", "atomics", "atomics-and-contacts", "atomics-and-rows"
    ])]
    order_control: Option<String>,
    /// Enable all MuJoCo Warp determinism options during capture.
    #[arg(long, requires = "capture")]
    deterministic: bool,
    /// Run independent groups of worlds on a smaller Warp graph during untimed checks.
    #[arg(long, requires_all = ["capture_sampling", "deterministic"], value_parser = clap::value_parser!(u32).range(1..))]
    physics_batch: Option<u32>,
}

fn validate_capture(args: &Args) -> Result<()> {
    if let Some(dir) = &args.capture_policy {
        ensure!(
            matches!(args.worlds.as_slice(), [4..=32]) && args.updates == 1 && args.repeats == 1,
            "policy capture requires --updates 1 --repeats 1 and one world count from 4 to 32"
        );
        ensure!(!dir.try_exists()?, "policy capture needs a fresh directory");
    }
    if let Some(dir) = &args.capture_sampling {
        ensure!(
            matches!(args.worlds.as_slice(), [1..=8192])
                && (1..=41).contains(&args.updates)
                && args.repeats == 1,
            "sampling capture requires --updates 1..=41 --repeats 1 and one world count from 1 to 8192"
        );
        ensure!(
            !dir.try_exists()?,
            "sampling capture needs a fresh directory"
        );
        if let Some(batch) = args.physics_batch {
            let worlds = args.worlds[0];
            ensure!(
                batch < worlds && worlds.is_multiple_of(batch),
                "--physics-batch must be a positive proper divisor of the world count"
            );
        }
    }
    Ok(())
}

fn reference_command(fixture: &Path, args: &Args) -> Result<Command> {
    // An overlay can also contain an older MJLab. Keep the checked source
    // ahead of it, and let the reference check the imported physics modules.
    let source = args.mjlab.join("src");
    let paths = std::iter::once(&source).chain(args.warp41_libraries.iter());
    let mut command = Command::new(&args.python);
    command
        .env("MUJOCO_GL", "disable")
        .env("PYTHONPATH", env::join_paths(paths)?)
        .arg("-u")
        .arg(fixture.join("mjlab_reference.py"))
        .arg(args.assets.join("a3_089_rigid_foot_loop.xml"))
        .arg(&args.policy_signals)
        .arg("--mjlab-source")
        .arg(&source)
        .arg("--repeats")
        .arg(args.repeats.to_string());
    if let Some(seed) = args.seed {
        command.arg("--seed").arg(seed.to_string());
    }
    if let Some(libraries) = &args.warp41_libraries {
        for package in ["mujoco", "mujoco_warp"] {
            ensure!(
                libraries.join(package).join("__init__.py").is_file(),
                "missing {package} in 4.1 overlay {}",
                libraries.display()
            );
        }
        command.arg("--warp41-libraries").arg(libraries);
    }
    if let Some(steps) = args.rollout_steps {
        command.arg("--rollout-steps").arg(steps.to_string());
    } else {
        command.arg("--updates").arg(args.updates.to_string());
    }
    if args.profile {
        command.arg("--profile");
    }
    if args.preallocate_adam {
        command.arg("--preallocate-adam");
    }
    if let Some(dir) = &args.capture_policy {
        command.arg("--capture-policy").arg(dir);
    }
    if let Some(dir) = &args.capture_sampling {
        command.arg("--capture-sampling").arg(dir);
    }
    if args.deterministic {
        command.arg("--deterministic");
    }
    if args.capture_physics {
        command.arg("--capture-physics");
    }
    if let Some(control) = &args.order_control {
        command.arg("--order-control").arg(control);
    }
    if let Some(batch) = args.physics_batch {
        command.arg("--physics-batch").arg(batch.to_string());
    }
    command
        .arg("--worlds")
        .args(args.worlds.iter().map(u32::to_string));
    Ok(command)
}

pub(crate) fn run(root: &Path, args: &Args) -> Result<()> {
    validate_capture(args)?;
    ensure!(
        super::is_checkout_root(&args.mjlab)?
            && super::git(&args.mjlab, &["rev-parse", "HEAD"])? == MJLAB_REVISION
            && super::git(
                &args.mjlab,
                &["status", "--porcelain", "--untracked-files=no"]
            )?
            .is_empty(),
        "expected a clean MJLab checkout at {MJLAB_REVISION}"
    );
    let fixture = root.join("examples/benchmarks/agibot_speed");
    super::agibot_speed::verify_mjlab_assets(&fixture, &args.assets)?;
    let measure = || {
        let status = reference_command(&fixture, args)?
            .status()
            .context("start the MJLab CUDA training reference")?;
        ensure!(
            status.success(),
            "MJLab training reference exited with {status}"
        );
        Ok(())
    };
    if args.preallocate_adam {
        if args.seed.is_some() {
            record_task(&args.policy_signals)?;
        }
        time_arm("warp", measure)
    } else {
        measure()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use clap::Parser;
    use std::{ffi::OsStr, fs};

    #[derive(Parser)]
    struct Cli {
        #[command(flatten)]
        args: Args,
    }

    fn parse(arguments: &[&str]) -> Result<Args> {
        let base = [
            "verify", "mjlab", "assets", "signals", "--python", "python", "--worlds", "4",
        ];
        let cli = Cli::try_parse_from(base.into_iter().chain(arguments.iter().copied()))?;
        validate_capture(&cli.args)?;
        Ok(cli.args)
    }

    fn search_path(command: &Command) -> Vec<PathBuf> {
        command
            .get_envs()
            .find(|(key, _)| *key == "PYTHONPATH")
            .and_then(|(_, value)| value)
            .map(|value| env::split_paths(value).collect())
            .unwrap_or_default()
    }

    #[test]
    fn comparison_seeds_are_explicit_for_sampling_and_measurement() -> Result<()> {
        let args = parse(&["--preallocate-adam", "--seed", "101"])?;
        let command = reference_command(Path::new("fixture"), &args)?;
        assert!(
            command
                .get_args()
                .collect::<Vec<_>>()
                .windows(2)
                .any(|pair| pair == [OsStr::new("--seed"), OsStr::new("101")])
        );
        assert!(
            parse(&[
                "--seed",
                "101",
                "--capture-sampling",
                "out",
                "--repeats",
                "1"
            ])
            .is_ok()
        );
        assert!(
            parse(&[
                "--seed",
                "101",
                "--capture-sampling",
                "out",
                "--repeats",
                "1",
                "--deterministic"
            ])
            .is_err()
        );
        assert!(parse(&["--seed", "4294967296"]).is_err());
        Ok(())
    }

    #[test]
    fn adam_allocation_control_applies_only_to_unprofiled_training() -> Result<()> {
        let args = parse(&["--preallocate-adam"])?;
        let command = reference_command(Path::new("fixture"), &args)?;
        assert!(command.get_args().any(|v| v == "--preallocate-adam"));
        assert!(parse(&["--preallocate-adam", "--rollout-steps", "24"]).is_err());
        assert!(parse(&["--preallocate-adam", "--profile"]).is_err());
        assert!(parse(&["--preallocate-adam", "--capture-sampling", "trace"]).is_err());
        Ok(())
    }

    #[test]
    fn warp_overlay_preserves_the_pinned_mjlab_checkout() -> Result<()> {
        let fixture = Path::new("fixture");
        let source = Path::new("mjlab").join("src");
        let default = reference_command(fixture, &parse(&[])?)?;
        assert_eq!(search_path(&default), std::slice::from_ref(&source));
        assert!(!default.get_args().any(|arg| arg == "--warp41-libraries"));
        let overlay = tempfile::tempdir()?;
        let path = overlay.path();
        let args = parse(&["--warp41-libraries", &path.to_string_lossy()])?;
        for name in ["mujoco", "mujoco_warp"] {
            assert!(reference_command(fixture, &args).is_err());
            fs::create_dir(path.join(name))?;
            fs::write(path.join(name).join("__init__.py"), "")?;
        }
        let command = reference_command(fixture, &args)?;
        assert_eq!(search_path(&command), [source, path.to_path_buf()]);
        let argv: Vec<_> = command.get_args().collect();
        assert!(
            argv.windows(2)
                .any(|pair| pair == [OsStr::new("--warp41-libraries"), path.as_os_str()])
        );
        Ok(())
    }

    #[test]
    fn sampling_preserves_one_continuous_run() -> Result<()> {
        let temp = tempfile::tempdir()?;
        let target = temp.path().join("samples");
        let path = target.to_string_lossy();
        let capture = ["--capture-sampling", path.as_ref(), "--repeats", "1"];
        let sample = |options: &[&str]| parse(&[capture.as_slice(), options].concat());
        sample(&["--updates", "1"])?;
        let args = sample(&["--updates", "41", "--deterministic"])?;
        assert_eq!(args.capture_sampling.as_deref(), Some(target.as_path()));
        assert!(args.deterministic);
        assert!(sample(&["--updates", "42"]).is_err());
        let mut wide = args;
        wide.worlds = vec![1];
        validate_capture(&wide)?;
        wide.worlds = vec![0];
        assert!(validate_capture(&wide).is_err());
        wide.worlds = vec![8192];
        validate_capture(&wide)?;
        wide.worlds = vec![8193];
        assert!(validate_capture(&wide).is_err());
        assert!(parse(&["--capture-sampling", &path]).is_err());
        assert!(parse(&[&["8"][..], &capture].concat()).is_err());
        std::fs::create_dir(&target)?;
        assert!(parse(&capture).is_err());
        Ok(())
    }

    #[test]
    fn default_physics_traces_require_an_untimed_learner_capture() -> Result<()> {
        let temp = tempfile::tempdir()?;
        let path = temp.path().join("samples");
        let trace = [
            "--capture-sampling",
            path.to_str().unwrap(),
            "--repeats",
            "1",
            "--capture-physics",
        ];
        let command = reference_command(Path::new("fixture"), &parse(&trace)?)?;
        assert!(command.get_args().any(|arg| arg == "--capture-physics"));
        assert!(parse(&["--capture-physics"]).is_err());
        let control = ["--order-control", "atomics"];
        let ordered = parse(&[&trace[..], &control].concat())?;
        let command = reference_command(Path::new("fixture"), &ordered)?;
        assert!(command.get_args().any(|arg| arg == "atomics"));
        assert!(parse(&control).is_err());
        assert!(parse(&[&trace[..], &["--order-control", "all"]].concat()).is_err());
        for extra in ["--profile", "--deterministic", "--preallocate-adam"] {
            assert!(parse(&[&trace[..], &[extra]].concat()).is_err());
        }
        Ok(())
    }

    #[test]
    fn physics_batches_only_partition_untimed_ordered_captures() -> Result<()> {
        let temp = tempfile::tempdir()?;
        let path = temp.path().join("samples");
        let capture = [
            "--capture-sampling",
            path.to_str().unwrap(),
            "--repeats",
            "1",
        ];
        let ordered = [&capture[..], &["--deterministic", "--physics-batch"]].concat();
        let args = parse(&[&ordered[..], &["2"]].concat())?;
        let command = reference_command(Path::new("fixture"), &args)?;
        assert!(
            command
                .get_args()
                .collect::<Vec<_>>()
                .windows(2)
                .any(|pair| pair == [OsStr::new("--physics-batch"), OsStr::new("2")])
        );
        for batch in ["0", "3", "4", "8"] {
            assert!(parse(&[&ordered[..], &[batch]].concat()).is_err());
        }
        assert!(parse(&["--physics-batch", "2"]).is_err());
        assert!(parse(&[&capture[..], &["--physics-batch", "2"]].concat()).is_err());
        Ok(())
    }

    #[test]
    fn sampling_excludes_profiling_and_policy_capture() -> Result<()> {
        let temp = tempfile::tempdir()?;
        let target = temp.path().join("samples");
        let path = target.to_string_lossy();
        let capture = ["--capture-sampling", path.as_ref(), "--repeats", "1"];
        parse(&[
            "--capture-policy",
            &path,
            "--updates",
            "1",
            "--repeats",
            "1",
            "--deterministic",
        ])?;
        for option in [
            &["--profile"][..],
            &["--rollout-steps", "1"],
            &["--capture-policy", &path, "--updates", "1"],
        ] {
            assert!(parse(&[&capture[..], option].concat()).is_err());
        }
        assert!(parse(&["--deterministic"]).is_err());
        Ok(())
    }
}
