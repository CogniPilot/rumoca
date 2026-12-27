// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A pinned upstream first-order policy optimization task. The optional
//! comparison changes only the storage used for overlapping histories.

mod generate;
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
    /// Local compiler used for shared histories and action-target diagnostics.
    #[arg(long, default_value = "rumoca")]
    compiler: PathBuf,
    /// Capture the first action-target operation for native replay. Exclude from timing.
    #[arg(long)]
    capture_targets: bool,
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
        ensure!(
            !self.capture_targets || self.replay == Replay::Original,
            "capture target inputs with the original replay"
        );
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
        let source = generate::fixtures();
        if self.capture_targets {
            cmd.arg(source.join("nablapo_targets.py"))
                .arg(out.join("targets"));
        } else if self.replay == Replay::Original {
            cmd.args(["-m", "nablapo.cli.train"]);
        } else {
            generate::plan(&self.compiler, stage.path())?;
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
        report::capture(self, &out.join("targets"))?;
        if self.capture_targets {
            generate::targets(&self.compiler, &out.join("targets"), self.worlds)?;
        }
        Ok(self.replay != Replay::Check && !self.capture_targets)
    }
}
