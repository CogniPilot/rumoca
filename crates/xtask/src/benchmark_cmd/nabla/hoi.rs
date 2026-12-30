// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Fixed-clip control for the G1 pick-up and carry benchmark.

mod agibot;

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
    /// Adapt the reference HOI task to a validated A3 carry plant and retargeted clip.
    #[arg(
        long,
        group = "probe_task",
        conflicts_with = "replay_with",
        value_name = "DIR"
    )]
    agibot_task: Option<PathBuf>,
    /// Check the unmodified G1 reference against the given native task directory.
    #[arg(
        long,
        group = "probe_task",
        requires = "capture_controls",
        value_name = "DIR"
    )]
    g1_task: Option<PathBuf>,
    /// Probe the carry physics and pullback at noisy controls and both sides of each command limit.
    #[arg(long, requires = "probe_task", conflicts_with_all = ["replay_with", "score_native"])]
    pub(super) capture_controls: bool,
    /// Check the native physics and task modules on the independent control corpus.
    #[arg(long, requires = "capture_controls", value_name = "PHYSICS_CUBIN")]
    assess_native: Option<PathBuf>,
    /// BPTT windows per update. Count only learner transitions in throughput.
    #[arg(long, default_value_t = 2048, value_parser = clap::value_parser!(u32).range(1..))]
    learners: u32,
    /// Parallel collector lanes. The published setting is 4096.
    #[arg(long, default_value_t = 4096, value_parser = clap::value_parser!(u32).range(1..))]
    collectors: u32,
    #[command(flatten)]
    actor: g1_motion::Actor,
    #[arg(long, default_value_t = 3000, value_parser = clap::value_parser!(u32).range(1..))]
    updates: u32,
    #[arg(long, default_value_t = 0)]
    seed: u32,
    /// Train with uniform valid-frame resets or verify this recipe when scoring an EMA.
    #[arg(long, conflicts_with_all = ["capture_controls", "replay_with"])]
    uniform_frame_resets: bool,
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

    pub(super) fn controls(
        &self,
        reference: impl Fn() -> Command,
        dir: &Path,
        out: &Path,
    ) -> Result<()> {
        ensure!(!out.try_exists()?, "expected a fresh controls directory");
        let task = self
            .agibot_task
            .as_ref()
            .or(self.g1_task.as_ref())
            .context("missing carry task")?
            .canonicalize()?;
        let stock = self.g1_task.is_some();
        let scripts =
            crate::repo_root().join("examples/benchmarks/unitree_g1/first_order/hoi/reference");
        let configure = |cmd: &mut Command| {
            self.prepare(cmd, dir)?;
            cmd.env("PYTHONDONTWRITEBYTECODE", "1");
            Ok::<(), anyhow::Error>(())
        };
        // Each contact ordering needs its own JAX FFI initialization.
        for (order, defer) in [("default", "0"), ("ordered", "1")] {
            let mut cmd = reference();
            configure(&mut cmd)?;
            if stock {
                cmd.arg(scripts.join("controls.py")).arg(&task);
            } else {
                agibot::adapt(&mut cmd, &task, "capture")?;
            }
            checked(cmd.env("DK_DEFER_BOX", defer).arg(out).arg(order))?;
        }
        let flag = stock.then_some("--g1");
        let mut cpu = reference();
        configure(&mut cpu)?;
        checked(
            cpu.env("CUDA_VISIBLE_DEVICES", "")
                .env("JAX_PLATFORMS", "cpu")
                .arg(scripts.join("check_controls.py"))
                .arg(out)
                .arg("--task")
                .arg(&task)
                .args(flag),
        )?;
        if let Some(physics) = &self.assess_native {
            let mut cmd = reference();
            configure(&mut cmd)?;
            checked(
                cmd.env("DK_DEFER_BOX", "1")
                    .arg(scripts.join("assess.py"))
                    .arg(&task)
                    .arg(out.join("perturbed/ordered"))
                    .args(flag),
            )?;
            crate::benchmark_cmd::cuda_radix::assess_carry(&task, physics, out, !stock)?;
        }
        Ok(())
    }

    pub(super) fn score(&self, mut cmd: Command, dir: &Path, out: &Path) -> Result<()> {
        self.report(out)?;
        self.prepare(&mut cmd, dir)?;
        cmd.env("PYTHONDONTWRITEBYTECODE", "1");
        if let Some(task) = &self.agibot_task {
            agibot::adapt(&mut cmd, task, "score")?;
        } else {
            cmd.arg(
                crate::repo_root()
                    .join("examples/benchmarks/unitree_g1/first_order/hoi/score_native.py"),
            );
        }
        cmd.arg(out);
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

    fn reset_settings(&self) -> [(&'static str, &'static str); 3] {
        let (reset, uniform_over) = if self.uniform_frame_resets {
            ("uniform", "frames")
        } else {
            ("std", "bins")
        };
        [
            ("sampler.reset", reset),
            ("sampler.uniform_over", uniform_over),
            ("sampler.draw", "frames"),
        ]
    }

    fn validate_resets(&self, cfg: &serde_json::Value) -> Result<()> {
        for (key, expected) in self.reset_settings() {
            ensure!(cfg[key] == expected, "expected {key}={expected}");
        }
        ensure!(
            cfg["sampler.start"] == "uniform"
                && cfg["sampler.probe_share"] == 0.0
                && cfg["sampler.exams.frac"] == serde_json::json!([]),
            "unexpected window starts or additional reset curriculum"
        );
        Ok(())
    }

    pub(super) fn invoke(&self, mut cmd: Command, dir: &Path, out: &Path) -> Result<()> {
        self.prepare(&mut cmd, dir)?;
        if let Some(task) = &self.agibot_task {
            agibot::adapt(&mut cmd, task, "train")?;
        } else {
            cmd.args(["-m", "nablapo.cli.train"]);
        }
        cmd.args(["configs/demos/hoi_box.toml", "--out"])
            .arg(out)
            .arg("--set")
            .arg(format!("run.seed={}", self.seed))
            .arg(format!("run.updates={}", self.updates))
            .arg(format!("learner.num_envs={}", self.learners))
            .arg(format!("learner.collector.envs={}", self.collectors));
        if !self.actor.is_reference() {
            cmd.arg(format!("learner.actor.hidden=[{}]", self.actor.csv()));
        }
        if self.uniform_frame_resets {
            for (key, value) in self.reset_settings() {
                cmd.arg(format!("{key}={value}"));
            }
        }
        checked(&mut cmd)
    }

    fn validate_recipe(&self, out: &Path) -> Result<()> {
        let config: serde_json::Value =
            serde_json::from_slice(&fs::read(out.join("config.json"))?)?;
        let cfg = &config["values"];
        self.validate_resets(cfg)?;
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
        let (motion, starts) = if let Some(dir) = &self.agibot_task {
            agibot::validate(out, dir, &task["start_stats"])?;
            (agibot::RETARGET_SHA, 627)
        } else {
            ensure!(
                !out.join("agibot.json").try_exists()?,
                "unexpected adapted run"
            );
            (INPUT_SHA, 545)
        };
        ensure!(
            metadata["resume"].is_null()
                && task["data_sha256"][CLIP] == motion
                && task["start_frames"] == starts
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
    fn uniform_frames_excludes_the_adaptive_curriculum() {
        use clap::Parser;

        #[derive(clap::Parser)]
        struct Options {
            #[command(flatten)]
            run: Run,
        }

        let parse = |extra: &[&str]| {
            Options::try_parse_from(
                ["hoi", "--clips", "."]
                    .into_iter()
                    .chain(extra.iter().copied()),
            )
        };
        let legacy = parse(&[]).unwrap().run;
        let matched = parse(&["--uniform-frame-resets"]).unwrap().run;
        let scoring = parse(&["--uniform-frame-resets", "--score-native", "ema"])
            .unwrap()
            .run;
        let mut cfg = serde_json::json!({
            "sampler.reset": "std", "sampler.uniform_over": "bins", "sampler.draw": "frames",
            "sampler.start": "uniform", "sampler.probe_share": 0.0, "sampler.exams.frac": []
        });
        legacy.validate_resets(&cfg).unwrap();
        assert!(scoring.validate_resets(&cfg).is_err());
        assert!(matched.validate_resets(&cfg).is_err());
        cfg["sampler.reset"] = "uniform".into();
        assert!(scoring.validate_resets(&cfg).is_err());
        assert!(matched.validate_resets(&cfg).is_err());
        cfg["sampler.uniform_over"] = "frames".into();
        matched.validate_resets(&cfg).unwrap();
        scoring.validate_resets(&cfg).unwrap();
        assert!(legacy.validate_resets(&cfg).is_err());
        cfg["sampler.probe_share"] = 0.1.into();
        assert!(matched.validate_resets(&cfg).is_err());
    }

    #[test]
    fn smoke_keeps_a_final_evaluation_and_rejects_zero_updates() {
        use clap::Parser;

        #[derive(clap::Parser)]
        struct Options {
            #[command(flatten)]
            run: Run,
        }

        let parse = |updates| {
            Options::try_parse_from([
                "hoi",
                "--clips",
                ".",
                "--learners",
                "1",
                "--collectors",
                "1",
                "--updates",
                updates,
            ])
        };
        assert!(parse("0").is_err());
        let run = parse("3").unwrap().run;
        let mut eval: Evaluation = serde_json::from_value(serde_json::json!({
            "clips": [CLIP], "results": { "3": {
                "update": 3, "actor": "ema", "seconds": 1.2, "wall_s": 8.0,
                "success": 0.0, "no_fall": 0.5, "object_err": 0.1, "ori_max_deg": 25.0
            }}
        }))
        .unwrap();
        eval.validate(run.updates).unwrap();
        eval.results.clear();
        assert!(eval.validate(run.updates).is_err());
    }

    #[test]
    fn control_probe_is_explicit_and_distinct_from_scoring() {
        use clap::Parser;
        #[derive(clap::Parser)]
        struct Options {
            #[command(flatten)]
            run: Run,
        }
        let parse = |args: &[&str]| {
            Options::try_parse_from(
                ["hoi", "--clips", ".", "--capture-controls"]
                    .into_iter()
                    .chain(args.iter().copied()),
            )
        };
        assert!(parse(&[]).is_err());
        assert!(parse(&["--g1-task", "t", "--assess-native", "p"]).is_ok());
        assert!(parse(&["--g1-task", "t", "--agibot-task", "a"]).is_err());
        assert!(parse(&["--agibot-task", "t"]).unwrap().run.capture_controls);
        assert!(parse(&["--agibot-task", "t", "--assess-native", "p"]).is_ok());
        assert!(parse(&["--agibot-task", "t", "--score-native", "ema"]).is_err());
        assert!(parse(&["--agibot-task", "t", "--replay-with", "c"]).is_err());
    }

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
