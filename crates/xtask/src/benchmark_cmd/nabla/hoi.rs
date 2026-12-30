// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Fixed-clip control for the G1 pick-up and carry benchmark.

use super::checked;
use crate::benchmark_cmd::g1_motion::{self, CLIP, INPUT_SHA};
use anyhow::{Context, Result, ensure};
use serde::Deserialize;
use std::{
    collections::BTreeMap,
    fs,
    path::{Path, PathBuf},
    process::Command,
};

const PROTOCOL: &str = "hoi_box_nominal";

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(super) struct Run {
    /// Directory containing the OmniRetarget clip distributed with robot-object.zip.
    #[arg(long)]
    clips: PathBuf,
    /// BPTT windows per update. Count only learner transitions in throughput.
    #[arg(long, default_value_t = 2048, value_parser = clap::value_parser!(u32).range(1..))]
    learners: u32,
    /// Parallel collector lanes. The published setting is 4096.
    #[arg(long, default_value_t = 4096, value_parser = clap::value_parser!(u32).range(1..))]
    collectors: u32,
    #[command(flatten)]
    actor: g1_motion::Actor,
    #[arg(long, default_value_t = 3000, value_parser = clap::value_parser!(u32).range(100..))]
    updates: u32,
    #[arg(long, default_value_t = 0)]
    seed: u32,
    /// Replay the final actor from a completed run. Supply the Rumoca CLI executable.
    #[arg(long, value_name = "RUMOCA")]
    pub(super) replay_with: Option<PathBuf>,
    /// Compare native flat EMA weights with the same upstream full-clip evaluator.
    #[arg(long, num_args=1.., conflicts_with="replay_with", value_name="EMA_F32")]
    pub(super) score_native: Vec<PathBuf>,
    /// Save held control inputs and the per-tick dynamics and gradients of four evaluation lanes.
    #[arg(long, requires = "replay_with", value_name = "DIR")]
    capture_dynamics: Option<PathBuf>,
    /// Also run the same held inputs through NablaEngine’s sorted box-contact deployment.
    #[arg(long, requires = "capture_dynamics")]
    also_ordered: bool,
}

#[derive(Deserialize)]
struct Evaluation {
    clips: Vec<String>,
    results: BTreeMap<u32, Score>,
}

#[derive(Deserialize)]
struct Score {
    update: u32,
    actor: String,
    seconds: f64,
    wall_s: f64,
    success: f64,
    no_fall: f64,
    object_err: f64,
    ori_max_deg: f64,
}

impl Evaluation {
    fn validate(&self, updates: u32) -> Result<()> {
        let expected = (100..updates).step_by(100).chain([updates]);
        ensure!(
            self.clips == [CLIP] && self.results.keys().copied().eq(expected),
            "unexpected clip or evaluation cadence"
        );
        let mut elapsed = 0.0;
        for (&k, s) in &self.results {
            ensure!(
                s.update == k
                    && s.actor == "ema"
                    && s.wall_s > elapsed
                    && s.seconds >= 0.0
                    && (0.0..=s.no_fall).contains(&s.success)
                    && s.no_fall <= 1.0
                    && s.object_err >= 0.0
                    && (0.0..=180.0).contains(&s.ori_max_deg),
                "invalid score at {k}"
            );
            elapsed = s.wall_s;
        }
        Ok(())
    }
}

impl Run {
    fn prepare(&self, cmd: &mut Command, dir: &Path) -> Result<()> {
        let clips = self.clips.canonicalize()?;
        g1_motion::open(&clips)?;
        cmd.env("PYTHONPATH", dir.join("src"))
            .env("OMNIRETARGET_DIR", clips)
            .env("DK_ENGINE", "forest")
            .env("DK_DEFER_BOX", "0");
        Ok(())
    }

    pub(super) fn score(&self, mut cmd: Command, dir: &Path, out: &Path) -> Result<()> {
        self.report(out)?;
        self.prepare(&mut cmd, dir)?;
        cmd.env("PYTHONDONTWRITEBYTECODE", "1")
            .arg(
                crate::repo_root()
                    .join("examples/benchmarks/unitree_g1/first_order/hoi/score_native.py"),
            )
            .arg(out);
        for path in &self.score_native {
            cmd.arg(path.canonicalize()?);
        }
        checked(&mut cmd)
    }

    pub(super) fn replay(
        &self,
        mut cmd: Command,
        dir: &Path,
        out: &Path,
        compiler: &Path,
    ) -> Result<()> {
        self.report(out)?;
        self.prepare(&mut cmd, dir)?;
        let fixture = crate::repo_root().join("examples/benchmarks/unitree_g1/first_order/hoi");
        let temp = tempfile::tempdir()?;
        let build = temp.path();
        checked(
            Command::new(compiler.canonicalize()?)
                .arg("compile")
                .arg(fixture.join("BoxCarry.mo"))
                .args(["--model", "BoxCarry", "--target", "rust-ode", "--output"])
                .arg(build),
        )?;
        fs::rename(build.join("BoxCarry_ode.rs"), build.join("model.rs"))?;
        fs::copy(fixture.join("compare.rs"), build.join("compare.rs"))?;
        let binary = build.join("compare");
        checked(
            Command::new("rustc")
                .args(["--edition=2024", "-O"])
                .arg(build.join("compare.rs"))
                .arg("-o")
                .arg(&binary),
        )?;
        cmd.arg(fixture.join("capture.py"))
            .arg(out)
            .arg(self.updates.to_string())
            .arg(binary);
        if let Some(dest) = &self.capture_dynamics {
            ensure!(
                !dest.try_exists()?,
                "expected a fresh dynamics capture directory"
            );
            cmd.env("PYTHONDONTWRITEBYTECODE", "1")
                .arg(std::path::absolute(dest)?);
        }
        checked(&mut cmd)?;
        if let Some(dest) = self.capture_dynamics.as_ref().filter(|_| self.also_ordered) {
            let mut second = Command::new(cmd.get_program());
            self.prepare(&mut second, dir)?;
            second
                .current_dir(dir)
                .envs(
                    cmd.get_envs()
                        .filter_map(|(key, value)| value.map(|v| (key, v))),
                )
                .env("DK_DEFER_BOX", "1")
                .arg(fixture.join("interval.py"))
                .arg(dest.canonicalize()?);
            checked(&mut second)?;
            let mut task = Command::new(cmd.get_program());
            self.prepare(&mut task, dir)?;
            task.current_dir(dir)
                .envs(
                    second
                        .get_envs()
                        .filter_map(|(key, value)| value.map(|v| (key, v))),
                )
                .arg(fixture.join("task_reference.py"))
                .arg(out.canonicalize()?)
                .arg(dest.canonicalize()?.join("ordered"));
            checked(&mut task)?;
        }
        Ok(())
    }

    pub(super) fn invoke(&self, mut cmd: Command, dir: &Path, out: &Path) -> Result<()> {
        self.prepare(&mut cmd, dir)?;
        cmd.args([
            "-m",
            "nablapo.cli.train",
            "configs/demos/hoi_box.toml",
            "--out",
        ])
        .arg(out)
        .arg("--set")
        .arg(format!("run.seed={}", self.seed))
        .arg(format!("run.updates={}", self.updates))
        .arg(format!("learner.num_envs={}", self.learners))
        .arg(format!("learner.collector.envs={}", self.collectors));
        if !self.actor.is_reference() {
            cmd.arg(format!("learner.actor.hidden=[{}]", self.actor.csv()));
        }
        checked(&mut cmd)
    }

    fn validate_recipe(&self, out: &Path) -> Result<()> {
        let config: serde_json::Value =
            serde_json::from_slice(&fs::read(out.join("config.json"))?)?;
        let cfg = &config["values"];
        ensure!(
            cfg["task.family"] == "hoi"
                && cfg["task.object_mass"] == 2.0
                && cfg["task.solver_iterations"] == 5
                && cfg["task.engine_clamp_kv"] == 1
                && cfg["task.engine_normal"] == 0
                && cfg["task.contact_starts.enabled"] == true
                && cfg["task.success.object_pos"] == serde_json::json!([0.2])
                && cfg["task.success.object_ori_deg"] == serde_json::json!([30.0])
                && cfg["eval.protocol"] == PROTOCOL
                && cfg["eval.actor"] == "ema"
                && cfg["eval.every"] == 100
                && cfg["learner.actor.hidden"] == serde_json::json!(self.actor.widths())
                && cfg["learner.actor.latent"] == 32
                && cfg["learner.actor.precision"] == "bf16x"
                && cfg["learner.actor.activation"] == "silu"
                && cfg["learner.actor.norm"] == "ln1p"
                && cfg["learner.num_envs"] == self.learners
                && cfg["learner.collector.replay_steps"] == 1000
                && cfg["learner.targets.steps"] == 8
                && cfg["learner.targets.batch"] == 16384
                && cfg["learner.targets.windows"] == 1
                && cfg["learner.window.horizon"] == 64
                && cfg["learner.collector.envs"] == self.collectors
                && cfg["run.seed"] == self.seed
                && cfg["run.updates"] == self.updates,
            "unexpected carry recipe, policy, seed, learner or collector width"
        );
        let raw = fs::read_to_string(out.join("run.jsonl"))?;
        let metadata: serde_json::Value = serde_json::from_str(&raw)?;
        let task = &metadata["task"];
        ensure!(
            metadata["resume"].is_null()
                && task["data_sha256"][CLIP] == INPUT_SHA
                && task["start_frames"] == 545
                && task["frames"] == 657
                && task["physics"]["engine"] == "forest"
                && task["physics"]["version"] == "1.0.5",
            "unexpected engine, clip or reset population"
        );
        Ok(())
    }

    pub(super) fn report(&self, out: &Path) -> Result<()> {
        let done = fs::read_to_string(out.join("DONE")).context("incomplete box training run")?;
        ensure!(
            done.trim().parse::<u32>()? == self.updates,
            "update budget mismatch"
        );
        self.validate_recipe(out)?;
        let eval: Evaluation =
            serde_json::from_slice(&fs::read(out.join(format!("eval_{PROTOCOL}.json")))?)?;
        eval.validate(self.updates)?;
        println!(
            "update\ttrain_s\teval_s\tsuccess\tno_fall\tmean_pos_m\tmean_max_deg\tlearner_steps_per_s"
        );
        for (k, s) in eval.results {
            let rate = learner_rate(k, self.learners, s.wall_s);
            println!(
                "{k}\t{:.3}\t{:.1}\t{:.6}\t{:.6}\t{:.6}\t{:.3}\t{rate:.1}",
                s.wall_s, s.seconds, s.success, s.no_fall, s.object_err, s.ori_max_deg
            );
        }
        Ok(())
    }
}

fn learner_rate(update: u32, learners: u32, seconds: f64) -> f64 {
    f64::from(update) * f64::from(learners) * 64.0 / seconds
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn learner_throughput_tracks_requested_width() {
        assert_eq!(learner_rate(600, 2048, 768.0), 102400.0);
        assert_eq!(learner_rate(600, 3072, 768.0), 153600.0);
    }

    #[test]
    fn report_checks_all_milestones_before_printing_a_rate() {
        let score = |update: u32| Score {
            update,
            actor: "ema".to_owned(),
            seconds: 1.2,
            wall_s: f64::from(update),
            success: 0.5,
            no_fall: 0.6,
            object_err: 0.1,
            ori_max_deg: 25.0,
        };
        let mut eval = Evaluation {
            clips: vec![CLIP.to_owned()],
            results: BTreeMap::from([(100, score(100)), (250, score(250))]),
        };
        assert!(eval.validate(250).is_err());
        eval.results.insert(200, score(200));
        eval.validate(250).unwrap();
        eval.results.get_mut(&200).unwrap().no_fall = 0.25;
        assert!(eval.validate(250).is_err());
    }
}
