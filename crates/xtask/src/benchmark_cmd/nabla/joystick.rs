// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A pinned upstream first-order policy optimization task. The optional
//! comparison changes only the storage used for overlapping histories.

mod report;
mod trial;

use super::checked;
use anyhow::{Result, ensure};
use sha2::{Digest, Sha256};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(super) struct Run {
    /// Gradient windows in one learner update, 64 control decisions each.
    #[arg(long, default_value_t = 4096, value_parser = clap::value_parser!(u32).range(1..))]
    pub(super) worlds: u32,
    /// Parallel environments generating the 1,000-step FIFO, independent of learner width.
    #[arg(long, default_value_t = 4096, value_parser = clap::value_parser!(u32).range(1..))]
    collectors: u32,
    #[arg(long, default_value_t = 12, value_parser = clap::value_parser!(u32).range(3..))]
    pub(super) updates: u32,
    #[arg(long, default_value_t = 0)]
    seed: u32,
    #[arg(long, value_enum, default_value_t = Replay::Original)]
    replay: Replay,
    /// Local compiler used only for the shared-history and witness runs.
    #[arg(long, default_value = "rumoca")]
    compiler: PathBuf,
    #[command(flatten)]
    trial: trial::Trial,
}

#[derive(clap::ValueEnum, Clone, Copy, Debug, Eq, PartialEq)]
enum Replay {
    /// Original NablaPO trainer with full replay snapshots.
    Original,
    /// Keep both layouts, checking all sampled history values. Exclude from timing.
    Check,
    /// Reuse overlapping frames with compiled Rumoca.ReinforcementLearning indices.
    Shared,
}

impl Run {
    pub(super) fn invoke(&self, mut cmd: Command, dir: &Path, out: &Path) -> Result<()> {
        let stage = tempfile::tempdir()?;
        cmd.env("PYTHONPATH", dir.join("src"))
            .env("NABLAPO_CONFIGS", dir.join("configs"))
            .env_remove("DK_ENGINE")
            .env("XLA_PYTHON_CLIENT_PREALLOCATE", "false");
        let mode = if self.replay == Replay::Check {
            "check"
        } else {
            "shared"
        };
        let plan = stage.path().join("history.bin");
        if self.replay == Replay::Original {
            cmd.args(["-m", "nablapo.cli.train"]);
        } else {
            let source = crate::repo_root().join("examples/benchmarks/unitree_g1/first_order");
            compile(&self.compiler, &source, stage.path())?;
            cmd.arg(source.join("nablapo_reference.py"))
                .arg(&plan)
                .arg(mode);
        }
        cmd.args(["configs/demos/joystick_early.toml", "--out"])
            .arg(out)
            .args(["--set", "run.log_every=1"])
            .arg(format!("run.seed={}", self.seed))
            .arg(format!("run.updates={}", self.updates))
            .arg(format!("learner.num_envs={}", self.worlds))
            .arg(format!("learner.collector.envs={}", self.collectors));
        self.trial.configure(&mut cmd);
        checked(&mut cmd)?;
        if self.replay == Replay::Check {
            fs::copy(plan.with_extension("checks"), out.join("history.checks"))?;
        }
        if self.replay != Replay::Original {
            fs::copy(plan, out.join("history.bin"))?;
            fs::write(out.join("history-mode"), mode)?;
        }
        Ok(())
    }

    pub(super) fn metadata(&self, out: &Path, log: &str) -> Result<bool> {
        let title = match self.replay {
            Replay::Original if self.trial.modified() => "NablaPO policy experiment",
            Replay::Original => "NablaPO reference",
            Replay::Shared => "NablaPO with Rumoca replay",
            Replay::Check => "NablaPO with replay checks (diagnostic only)",
        };
        let layout = fs::read_to_string(out.join("history-mode"));
        ensure!(
            match self.replay {
                Replay::Original =>
                    !out.join("history-mode").try_exists()?
                        && !out.join("history.bin").try_exists()?,
                Replay::Check => layout? == "check",
                Replay::Shared => layout? == "shared",
            },
            "wrong history storage"
        );
        let record = out.join("history.checks");
        if self.replay == Replay::Check {
            let checks: u32 = fs::read_to_string(record)?.parse()?;
            ensure!(checks == self.updates, "incomplete replay witness");
            println!(
                "{} bit-exact sampled history pairs",
                u64::from(checks) * u64::from(self.worlds)
            );
        } else {
            ensure!(!record.try_exists()?, "diagnostic callback in a timed run");
        }
        if self.replay != Replay::Original {
            let tables = fs::read(out.join("history.bin"))?;
            ensure!(
                format!("{:x}", Sha256::digest(tables))
                    == "7d0450410242501c67b359967968972729f14ae98ab25b7c59ad762ff37ef87d",
                "unexpected history plan"
            );
        }
        println!(
            "{title}, {} collectors, seed {}",
            self.collectors, self.seed
        );
        self.trial.describe();
        report::verify(self, out, log)?;
        Ok(self.replay != Replay::Check)
    }
}

fn compile(compiler: &Path, source: &Path, stage: &Path) -> Result<()> {
    let root = crate::repo_root();
    let src = stage.join("src");
    let target = stage.join("target");
    fs::create_dir(&src)?;
    fs::create_dir(&target)?;
    let replay = "ReplayHistory.mo";
    let address = "HistoryAddress.mo";
    fs::copy(
        root.join("modelica/Rumoca/ReinforcementLearning")
            .join(replay),
        src.join(replay),
    )?;
    fs::copy(source.join(address), src.join(address))?;
    let functions = root.join("examples/benchmarks/compute_identification/functions");
    for name in ["target.toml", "model_ode.rs.jinja"] {
        fs::copy(functions.join(name), target.join(name))?;
    }
    let owners = "typed_owners.rs.jinja";
    fs::copy(
        root.join("crates/rumoca-phase-codegen/src/templates/rust-ode")
            .join(owners),
        target.join(owners),
    )?;
    checked(
        Command::new(compiler)
            .arg("compile")
            .arg(src.join(address))
            .arg("--source-root")
            .arg(&src)
            .args([
                "--model",
                "Rumoca.ReinforcementLearning.HistoryAddress",
                "--target",
            ])
            .arg(target)
            .arg("--output")
            .arg(stage),
    )?;
    fs::rename(
        stage.join("Rumoca_ReinforcementLearning_HistoryAddress_ode.rs"),
        stage.join("address.rs"),
    )?;
    fs::copy(source.join("plan.rs"), stage.join("plan.rs"))?;
    checked(Command::new("rustc").current_dir(stage).args([
        "--edition=2024",
        "-O",
        "plan.rs",
        "-o",
        "plan",
    ]))?;
    checked(Command::new(stage.join("plan")).current_dir(stage).args([
        "history.bin",
        "1000",
        "10/asc",
        "96/desc",
    ]))
}
