// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Fresh engine processes in both orders on one pinned device.
use super::Args;
use anyhow::{Context, Result, ensure};
use std::{
    fs::{self, File},
    io::Write,
    path::{Path, PathBuf},
    process::Command,
    time::{SystemTime, UNIX_EPOCH},
};

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(crate) struct Acquire {
    /// Pinned NablaEngine checkout.
    #[arg(long)]
    checkout: PathBuf,
    /// Interpreter in the external comparison environment.
    #[arg(long)]
    python: PathBuf,
    /// Frozen trajectory build containing g1.cubin.
    #[arg(long)]
    trace_build: PathBuf,
    /// Frozen final-output build containing control.cubin.
    #[arg(long)]
    control_build: PathBuf,
    /// Replay the cooperative pair on the same frozen inputs and timed graph.
    #[arg(long)]
    split: bool,
    /// Use the two reserved corpora instead of the development inputs.
    #[arg(long)]
    held_out: bool,
}

fn now() -> Result<u128> {
    Ok(SystemTime::now().duration_since(UNIX_EPOCH)?.as_nanos())
}

fn arm(
    root: &Path,
    dir: &Path,
    order: &mut File,
    engine: &str,
    args: &[&std::ffi::OsStr],
) -> Result<()> {
    let output = File::create_new(dir.join(format!("{engine}.log")))?;
    let mut command = Command::new(std::env::current_exe().context("locate xtask")?);
    command
        .current_dir(root)
        .arg("verify")
        .args(args)
        .stderr(output.try_clone()?)
        .stdout(output);
    let start = now()?;
    let result = command.status()?;
    writeln!(
        order,
        "{engine}\t{start}\t{}\t{}",
        now()?,
        result.code().unwrap_or(-1)
    )?;
    ensure!(
        result.success(),
        "failed {engine} arm, see {}",
        dir.display()
    );
    Ok(())
}

impl Acquire {
    fn reference(&self, root: &Path, dir: &Path, order: &mut File, worlds: u32) -> Result<()> {
        let out = dir.join("nabla");
        let n = worlds.to_string();
        let mut args: Vec<&std::ffi::OsStr> = vec![
            "nabla".as_ref(),
            self.checkout.as_ref(),
            out.as_ref(),
            "--python".as_ref(),
            self.python.as_ref(),
            "g1".as_ref(),
            "--worlds".as_ref(),
            n.as_ref(),
        ];
        if self.held_out {
            args.push("--held-out".as_ref());
        }
        arm(root, dir, order, "nabla", &args)
    }

    fn native(&self, root: &Path, dir: &Path, order: &mut File, states: &Path) -> Result<()> {
        let out = dir.join("rumoca");
        let mut args: Vec<&std::ffi::OsStr> = vec![
            "cuda-g1".as_ref(),
            self.control_build.as_ref(),
            states.as_ref(),
            "--replay".as_ref(),
            "--trace-build".as_ref(),
            self.trace_build.as_ref(),
            "--capture".as_ref(),
            out.as_ref(),
        ];
        if self.split {
            args.push("--split".as_ref());
        }
        arm(root, dir, order, "rumoca", &args)
    }

    pub(super) fn run(&self, root: &Path, args: &Args) -> Result<()> {
        let base = std::path::absolute(&args.directory)?;
        fs::create_dir(&base)?;
        let states = base.join("block-1/nabla");
        for i in 1..=2 {
            let dir = base.join(format!("block-{i}"));
            fs::create_dir(&dir)?;
            let mut order = File::create_new(dir.join("order.tsv"))?;
            writeln!(order, "arm\tstart_ns\tend_ns\texit")?;
            if i == 1 {
                self.reference(root, &dir, &mut order, args.worlds)?;
                self.native(root, &dir, &mut order, &states)?;
            } else {
                // Reuse only the first block's inputs. Reduction checks both
                // trajectories against the freshly timed second reference.
                self.native(root, &dir, &mut order, &states)?;
                self.reference(root, &dir, &mut order, args.worlds)?;
            }
        }
        Ok(())
    }
}
