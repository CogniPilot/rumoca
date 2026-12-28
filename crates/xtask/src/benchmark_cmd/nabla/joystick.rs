// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A pinned upstream first-order policy optimization task, with separate
//! experiments for replay layout, policy cost and surrogate gradients.

mod fit;
mod generate;
mod native;
mod report;
mod trial;

use super::checked;
use anyhow::{Result, ensure};
pub(super) use fit::regression_timing;
use sha2::{Digest, Sha256};
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};

#[derive(clap::Args, Clone, Debug, Default, Eq, PartialEq)]
pub(super) struct NativeFit {
    /// Experiment only. Directory with matching fit.cubin and libactor_update.so.
    #[arg(long, requires = "cublas")]
    native_fit: Option<PathBuf>,
    /// Trusted absolute path of the device matrix library for --native-fit.
    #[arg(long, requires = "native_fit")]
    cublas: Option<PathBuf>,
}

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
    /// Reserve only FIFO rows reachable by this fresh run. Requires the original recipe.
    #[arg(long)]
    reachable_replay: bool,
    /// Verify a native learner window against the reference's initial actor.
    #[arg(long, value_name = "DIRECTORY")]
    check_window: Option<PathBuf>,
    /// Local compiler used for shared histories and action-target diagnostics.
    #[arg(long, default_value = "rumoca")]
    compiler: PathBuf,
    /// Capture the first action-target operation for native replay. Exclude from timing.
    #[arg(long)]
    capture_targets: bool,
    /// Also record the policy fit, including the optimizer state and all sampled rows.
    #[arg(long, requires = "capture_targets")]
    capture_fit: bool,
    /// Experiment only. Add Modelica tracking guidance to the actor gradient.
    #[arg(long, conflicts_with = "capture_targets")]
    tracking_guidance: bool,
    #[command(flatten)]
    trial: trial::Trial,
    #[command(flatten)]
    native: NativeFit,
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

pub(super) fn compare_regression(
    mut cmd: Command,
    dir: &Path,
    trace: &Path,
    output: &Path,
    native: &NativeFit,
) -> Result<()> {
    let script = if native.enabled() {
        "nablapo_native.py"
    } else {
        "compare_regression.py"
    };
    cmd.env("PYTHONPATH", dir.join("src"))
        .env("NABLAPO_CONFIGS", dir.join("configs"))
        .arg(generate::fixtures().join(script))
        .arg(trace.canonicalize()?)
        .arg(output);
    if native.enabled() {
        native.configure(&mut cmd)?;
    }
    checked(&mut cmd)?;
    native.seal(output)
}

// The pinned collector starts with a filled row and alternates two and
// three writes before each update. Once filled, the 1,000-row ring wraps.
fn filled_rows(completed: u64) -> u64 {
    const CAPACITY: u64 = 1000;
    (1 + 5 * completed.min(CAPACITY) / 2).min(CAPACITY)
}

impl Run {
    fn replay_override(&self) -> Result<Option<u64>> {
        if !self.reachable_replay && self.check_window.is_none() {
            return Ok(None);
        }
        ensure!(
            self.replay == Replay::Original
                && !self.capture_targets
                && !self.tracking_guidance
                && !self.native.enabled()
                && !self.trial.modified(),
            "paired benchmarks require the unmodified joystick trainer and original snapshot layout"
        );
        Ok(self
            .reachable_replay
            .then(|| filled_rows(self.updates.into())))
    }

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
        let mode = match self.replay {
            Replay::Check => "check",
            Replay::Shared => "shared",
            Replay::Original => "original",
        };
        let plan = stage.path().join("history.bin");
        let source = generate::fixtures();
        let guidance = self
            .tracking_guidance
            .then(|| generate::guidance(&self.compiler, stage.path()))
            .transpose()?;
        ensure!(
            !self.native.enabled() || !self.capture_targets,
            "actor substitution cannot generate its own reference"
        );
        if self.capture_targets {
            cmd.arg(source.join("nablapo_targets.py"))
                .arg(out.join("targets"))
                .arg(if self.capture_fit {
                    "fit"
                } else {
                    "projection"
                });
        } else if self.replay == Replay::Original && guidance.is_none() && !self.native.enabled() {
            cmd.args(["-m", "nablapo.cli.train"]);
        } else {
            if self.replay != Replay::Original {
                generate::plan(&self.compiler, stage.path())?;
            }
            cmd.arg(source.join("nablapo_reference.py"))
                .arg(&plan)
                .arg(mode)
                .arg(guidance.as_deref().unwrap_or(Path::new("-")));
            self.native.configure(&mut cmd)?;
        }
        cmd.args(["configs/demos/joystick_early.toml", "--out"])
            .arg(out)
            .args(["--set", "run.log_every=1"])
            .arg(format!("run.seed={}", self.seed))
            .arg(format!("run.updates={}", self.updates))
            .arg(format!("learner.num_envs={}", self.worlds))
            .arg(format!("learner.collector.envs={}", self.collectors));
        if let Some(rows) = self.replay_override()? {
            cmd.arg(format!("learner.collector.replay_steps={rows}"));
        }
        self.trial.configure(&mut cmd);
        checked(&mut cmd)?;
        self.native.seal(out)?;
        if let Some(module) = guidance {
            fs::copy(module, out.join("tracking.py"))?;
        }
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
        self.native.verify(out, self.updates)?;
        let title = match self.replay {
            _ if self.native.enabled() => "NablaPO with native Rumoca actor fitting",
            Replay::Original if self.trial.modified() || self.tracking_guidance => {
                "NablaPO policy experiment"
            }
            Replay::Original if self.reachable_replay => "NablaPO with reachable replay allocation",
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
        if let Some(rows) = self.replay_override()? {
            println!(
                "Reserved {rows} of 1000 FIFO rows for {} updates",
                self.updates
            );
        }
        self.trial.describe();
        let guide = out.join("tracking.py");
        if self.tracking_guidance {
            let digest = format!("{:x}", Sha256::digest(fs::read(guide)?));
            ensure!(
                digest == "a6ad0769af09f517f9a24dd93d2775ab7df4e9e6192256ec7b3c34c12c98b43b",
                "unrecognized tracking score"
            );
            println!("Gradient experiment with Modelica velocity tracking guidance");
        } else {
            ensure!(!guide.try_exists()?, "unexpected gradient experiment");
        }
        report::verify(self, out, log)?;
        report::capture(self, &out.join("targets"))?;
        fit::verify(self, &out.join("fit"))?;
        if self.capture_targets {
            generate::targets(&self.compiler, &out.join("targets"), self.worlds)?;
        }
        Ok(self.replay != Replay::Check && !self.capture_targets)
    }
}
