// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Run the published LAFAN1 recipe with a shared learner and evaluator.

mod comparison;

use super::measured_rate;
use crate::benchmark_cmd::training_samples::median;
use anyhow::{Context, Result, ensure};
pub(super) use comparison::compare;
use std::{
    fs,
    path::{Path, PathBuf},
    process::Command,
};

const SCHEDULE: u32 = 24000;
const PULLBACK_PAIRS: usize = 20;

fn pullback_medians(samples: &str) -> Result<[f64; 3]> {
    let mut lines = samples.lines();
    ensure!(
        lines.next() == Some("pair\tfirst\tnabla_ns\trumoca_ns"),
        "invalid pullback timing header"
    );
    let mut reference = Vec::new();
    let mut candidate = Vec::new();
    let mut ratios = Vec::new();
    for (index, line) in lines.enumerate() {
        let mut fields = line.split('\t');
        let order = ["nabla", "rumoca"][index % 2];
        ensure!(
            fields
                .next()
                .context("missing pullback index")?
                .parse::<usize>()?
                == index
                && fields.next() == Some(order),
            "pullback samples must alternate in order"
        );
        let n = fields
            .next()
            .context("missing reference time")?
            .parse::<u64>()?;
        let r = fields
            .next()
            .context("missing candidate time")?
            .parse::<u64>()?;
        ensure!(
            n > 0 && r > 0 && fields.next().is_none(),
            "invalid pullback timing"
        );
        reference.push(n as f64);
        candidate.push(r as f64);
        ratios.push(r as f64 / n as f64);
    }
    ensure!(ratios.len() == PULLBACK_PAIRS, "incomplete pullback pairs");
    Ok([median(&reference), median(&candidate), median(&ratios)])
}

fn check_submissions(calls: &str, worlds: u32, count: u32) -> Result<(&str, &str)> {
    let mut matches = calls.lines().skip(1).filter(|row| {
        row.split_once('\t')
            .and_then(|(n, _)| n.parse::<u32>().ok())
            == Some(worlds)
    });
    let fields = matches
        .next()
        .context("no submissions for this batch")?
        .split('\t')
        .collect::<Vec<_>>();
    let ticks = 64 * u64::from(count);
    ensure!(
        matches.next().is_none()
            && fields.len() == 5
            && fields[1].parse::<u64>()? >= ticks
            && fields[2].parse::<u64>()? == ticks,
        "expected one pullback per control step and matching forward calls"
    );
    Ok((fields[3], fields[4]))
}

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(super) struct Run {
    #[arg(long, default_value_t = 512, value_parser = clap::value_parser!(u32).range(1..))]
    worlds: u32,
    #[arg(long, default_value_t = 12, value_parser = clap::value_parser!(u32).range(3..))]
    updates: u32,
    #[arg(long, default_value_t = 0)]
    seed: u32,
    /// Use the recipe's 24000-update schedule and score the EMA policy every 250
    /// updates. Stop at this training-time budget or the end of the schedule.
    #[arg(long, conflicts_with = "updates", value_parser = clap::value_parser!(u32).range(1..))]
    curve_minutes: Option<u32>,
    /// Compiled Rumoca G1 interval. Leave unset for upstream tree physics.
    #[arg(long, requires = "bridge")]
    interval: Option<PathBuf>,
    /// libg1_tracking.so built by the rumoca-exec-cuda example.
    #[arg(long, requires = "interval")]
    bridge: Option<PathBuf>,
    /// Compare forward state, kinematics and VJP, then time paired pullbacks on matched LAFAN1 frames.
    #[arg(long, requires = "interval", conflicts_with_all = ["updates","curve_minutes"])]
    probe: bool,
    /// Score an existing run on MuJoCo Warp without allocating a second
    /// copy of the motion library in the trainer.
    #[arg(long, requires = "curve_minutes", conflicts_with = "probe")]
    pub(super) evaluate: bool,
    /// Compare this scored Rumoca run with a scored NablaEngine run.
    /// Both runs carry their actual batch, seed and budget.
    #[arg(long, conflicts_with_all = ["probe", "evaluate", "worlds", "updates", "seed", "curve_minutes", "interval", "bridge"])]
    pub(super) against: Option<PathBuf>,
}

impl Run {
    pub(super) fn score(&self, mut cmd: Command, output: &Path) -> Result<()> {
        self.report(output)?;
        let mut updates = Vec::new();
        for entry in fs::read_dir(output.join("ckpt"))? {
            let path = entry?.path();
            if let Some(value) = path
                .file_name()
                .and_then(|s| s.to_str())
                .and_then(|s| s.strip_prefix("actor_"))
                .and_then(|s| s.strip_suffix(".npz"))
            {
                updates.push(value.parse::<u32>()?);
            }
        }
        ensure!(!updates.is_empty(), "missing actor checkpoints");
        updates.sort_unstable();
        cmd.args(["-m", "nablapo.cli.eval"])
            .arg(output)
            .args(["--protocol", "lafan1_nominal_origin", "--updates"])
            .args(updates.iter().map(ToString::to_string));
        super::checked(&mut cmd)
    }

    pub(super) fn invoke(&self, cmd: &mut Command, output: &Path) -> Result<()> {
        if let (Some(interval), Some(bridge)) = (&self.interval, &self.bridge) {
            cmd.arg(
                crate::repo_root()
                    .join("examples/benchmarks/unitree_g1/first_order/nablapo_tracking.py"),
            )
            .arg(bridge.canonicalize()?)
            .arg(interval.canonicalize()?);
            if self.probe {
                cmd.arg("--probe")
                    .arg(output)
                    .arg(self.worlds.to_string())
                    .arg(self.seed.to_string())
                    .arg(PULLBACK_PAIRS.to_string());
                return Ok(());
            }
        } else {
            cmd.args(["-m", "nablapo.cli.train"]);
        }
        cmd.args(["configs/lafan1_tracking.toml", "--out"])
            .arg(output)
            .args(["--set", "run.log_every=1"])
            .arg(format!("run.seed={}", self.seed))
            .arg(format!("learner.num_envs={}", self.worlds));
        match self.curve_minutes {
            Some(minutes) => {
                cmd.arg(format!("run.hours={}", f64::from(minutes) / 60.0));
            }
            None => {
                cmd.arg(format!("run.updates={}", self.updates));
            }
        }
        Ok(())
    }

    pub(super) fn report(&self, output: &Path) -> Result<()> {
        if self.probe {
            let report = fs::read_to_string(output.join("probe.tsv"))?;
            ensure!(report.lines().count() == 15, "incomplete motion probe");
            println!(
                "LAFAN1 numerical diagnostics in {}",
                output.join("probe.tsv").display()
            );
            let samples = fs::read_to_string(output.join("pullbacks.tsv"))?;
            let [n, r, ratio] = pullback_medians(&samples)?;
            println!(
                "{PULLBACK_PAIRS} paired JAX pullbacks, median elapsed time including dispatch and completion, NablaEngine {n:.0} ns, Rumoca {r:.0} ns, median paired Rumoca/NablaEngine {ratio:.3}x"
            );
            return Ok(());
        }
        let done = fs::read_to_string(output.join("DONE")).context("tracking did not finish")?;
        let count = done.trim().parse::<u32>()?;
        match self.curve_minutes {
            Some(_) => ensure!((3..=SCHEDULE).contains(&count), "invalid LAFAN1 run length"),
            None => ensure!(count == self.updates, "incomplete training run"),
        }
        let log = fs::read_to_string(output.join("log.jsonl"))?;
        if self.interval.is_some() {
            let calls = fs::read_to_string(output.join("rumoca-submissions.tsv"))
                .context("missing final status checks")?;
            check_submissions(&calls, self.worlds, count)?;
        }
        let rate = measured_rate(&log, self.worlds, count, self.interval.is_some())?;
        println!(
            "{} G1 worlds, {} measured updates, {rate:.1} environment steps/s (2 warmups)",
            self.worlds,
            count - 2
        );
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn pullbacks_use_the_median_of_paired_ratios() -> Result<()> {
        let mut rows = String::from("pair\tfirst\tnabla_ns\trumoca_ns\n");
        for i in 0..PULLBACK_PAIRS {
            let arm = ["nabla", "rumoca"][i % 2];
            let (n, r) = [(100, 200), (10, 10)][i % 2];
            rows.push_str(&format!("{i}\t{arm}\t{n}\t{r}\n"));
        }
        assert_eq!(pullback_medians(&rows)?, [55.0, 105.0, 1.5]);
        assert!(pullback_medians(&rows.replacen("nabla\t", "rumoca\t", 1)).is_err());
        assert!(pullback_medians(&rows.replacen("100", "0", 1)).is_err());
        let truncated = rows.trim_end().rsplit_once('\n').context("missing row")?.0;
        assert!(pullback_medians(truncated).is_err());
        Ok(())
    }
}
