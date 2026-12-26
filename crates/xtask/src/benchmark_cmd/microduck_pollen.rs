// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Run the Pollen velocity2 release checkpoint against a MuJoCo Warp 4.1 overlay.

use super::{
    cuda_builds::checked,
    git, is_checkout_root,
    microduck_cuda::{cuda_runtime, hash},
};
use anyhow::{Context, Result, ensure};
use std::{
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

pub(crate) fn run(root: &Path, args: &Args) -> Result<()> {
    ensure!(
        args.pollen
            .join("src/mjlab_microduck/__init__.py")
            .is_file()
            && is_checkout_root(&args.pollen)?
            && git(&args.pollen, &["rev-parse", "HEAD"])? == REVISION
            && git(
                &args.pollen,
                &["status", "--porcelain", "--untracked-files=all"]
            )?
            .is_empty(),
        "expected a clean Pollen microduck_rl checkout at {REVISION}"
    );
    verify_release(&args.bundle)?;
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
