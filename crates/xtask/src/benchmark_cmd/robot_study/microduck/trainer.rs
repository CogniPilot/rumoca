// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Build and validate the Modelica plant separately from the timed native trainer.

use super::super::native;
use super::{Engine, HORIZON, Sample, Trial, artifacts};
use anyhow::{Result, ensure};
use serde::Deserialize;
use std::{
    collections::BTreeMap,
    fs,
    path::{Path, PathBuf},
    process::Command,
};

#[derive(Deserialize)]
struct Training {
    seed: u64,
    worlds: u32,
    updates: u32,
    horizon: u64,
    checkpoints: Vec<u32>,
    first_update_s: f64,
    elapsed_s: f64,
    steps_per_second: f64,
    mean_reward: f64,
    terminations: u64,
    device: String,
    learner: String,
    draws: String,
    verification: Option<Verification>,
}

#[derive(Deserialize)]
struct Verification {
    passed: bool,
    max_abs_and_limit: BTreeMap<String, [f64; 2]>,
}

impl Verification {
    const REQUIRED: [&str; 15] = [
        "action",
        "action_gradient",
        "actor",
        "age",
        "critic",
        "loss",
        "next_obs",
        "next_value",
        "norm",
        "policy_loss",
        "pre_obs",
        "reward",
        "targets",
        "value_loss",
        "value_target",
    ];

    fn valid(&self) -> bool {
        self.passed
            && self.max_abs_and_limit.get("age") == Some(&[0., 0.])
            && Self::REQUIRED
                .iter()
                .all(|&field| self.max_abs_and_limit.contains_key(field))
            && self.max_abs_and_limit.values().all(|&[error, limit]| {
                limit.is_finite() && limit >= 0. && (0. ..=limit).contains(&error)
            })
    }
}

fn receipt(trial: &Trial<'_>, evidence: &Path) -> Result<Training> {
    let t: Training = serde_json::from_slice(&fs::read(evidence)?)?;
    let expected = trial.transitions() as f64 / t.elapsed_s;
    ensure!(
        t.seed == trial.seed
            && t.worlds == trial.worlds
            && t.updates == trial.updates
            && t.horizon == HORIZON
            && t.checkpoints
                .iter()
                .copied()
                .eq((0..t.updates).step_by(100).chain([t.updates]))
            && t.elapsed_s.is_finite()
            && t.elapsed_s > 0.
            && t.mean_reward.is_finite()
            && t.terminations <= trial.transitions()
            && t.device == "cuda"
            && t.learner == "cuda"
            && t.draws
                == if t.verification.is_some() {
                    "upstream replay"
                } else {
                    "native counter draws"
                }
            && (t.steps_per_second - expected).abs() <= expected * 1e-5,
        "invalid native walking timing"
    );
    Ok(t)
}

fn command(trial: &Trial<'_>, action: &str, bundle: &Path) -> Command {
    let mut cmd = trial.ctx.command("cargo");
    cmd.args([
        "run",
        "--locked",
        "--profile",
        "msl-fast",
        "-p",
        "rumoca-exec-cuda",
        "--example",
        "microduck_first_order",
        "--",
        action,
    ]);
    if action == "build" {
        cmd.arg("--compiler")
            .arg(&trial.ctx.compiler)
            .arg("--out")
            .arg(bundle)
            .arg("--arch")
            .arg(&trial.ctx.machine.arch)
            .arg("--nvcc")
            .arg(&trial.ctx.nvcc);
    } else {
        cmd.arg("--bundle").arg(bundle).args(["--device", "cuda"]);
    }
    cmd
}

fn verify_one(probe: &Trial<'_>, bundle: &Path, trace: &Path) -> Result<()> {
    let ctx = probe.ctx;
    let expected = ctx.out.join("verified");
    ctx.exec(&mut probe.adapter("update", &expected), "verified.log")?;
    artifacts::same_engine(trace, &expected)?;
    artifacts::training(
        probe,
        &expected.join("ckpt/actor_000001.npz"),
        &expected.join("training.json"),
    )?;
    ctx.exec(
        command(probe, "train", bundle)
            .arg("--initial")
            .arg(expected.join("initial.json"))
            .args(["--updates", "1", "--verify-one"])
            .arg(expected.join("update.json"))
            .arg("--out")
            .arg(ctx.out.join("validation")),
        "validation.log",
    )?;
    let t = receipt(probe, &ctx.out.join("validation/result.json"))?;
    ensure!(
        t.verification.is_some_and(|v| v.valid()),
        "missing or inconsistent MicroDuck update check"
    );
    Ok(())
}

fn validate(trial: &Trial<'_>, bundle: &Path) -> Result<PathBuf> {
    let ctx = trial.ctx;
    let trace = ctx.out.join("projection");
    let probe = Trial {
        seed: 0,
        worlds: 4,
        updates: 1,
        ..*trial
    };
    ctx.exec(&mut probe.adapter("projection", &trace), "projection.log")?;
    ctx.exec(
        command(trial, "check", bundle)
            .arg("--projection")
            .arg(trace.join("projection.json"))
            .arg("--out")
            .arg(ctx.out.join("check.json")),
        "check.log",
    )?;
    let report: serde_json::Value = serde_json::from_slice(&fs::read(ctx.out.join("check.json"))?)?;
    ensure!(
        report["passed"] == true,
        "MicroDuck projection check failed"
    );
    verify_one(&probe, bundle, &trace)?;
    let init = ctx.out.join("initial");
    ctx.exec(&mut trial.adapter("initial", &init), "initial.log")?;
    Ok(init.join("initial.json"))
}

pub(super) fn run(trial: &Trial<'_>) -> Result<Sample> {
    let ctx = trial.ctx;
    ensure!(
        !ctx.native_only,
        "walking currently requires common JAX initialization and evaluation"
    );
    ensure!(
        ctx.seeds.len() == 1,
        "expected a single walking seed per process"
    );
    let bundle = native::artifacts(
        ctx,
        "microduck",
        &["walk.so", "walk.cubin", "build.json"],
        |dir| ctx.exec(&mut command(trial, "build", dir), "build-microduck.log"),
    )?;
    fs::copy(
        bundle.join("build.json"),
        ctx.out.join("microduck-build.json"),
    )?;
    let initial = validate(trial, &bundle)?;
    let out = ctx.out.join("trained");
    ctx.exec(
        command(trial, "train", &bundle)
            .arg("--initial")
            .arg(initial)
            .arg("--updates")
            .arg(trial.updates.to_string())
            .arg("--out")
            .arg(&out),
        "training.log",
    )?;
    let evidence = out.join("result.json");
    let t = receipt(trial, &evidence)?;
    ensure!(
        t.verification.is_none(),
        "timed run includes one-update validation"
    );
    trial
        .sample(
            Engine::Rumoca,
            &out.join("policy.json"),
            t.elapsed_s,
            &evidence,
        )?
        .first_clock(t.first_update_s, trial.updates)
}

#[cfg(test)]
mod tests {
    use super::Verification;

    #[test]
    fn reject_incomplete_or_inconsistent_update_receipt() {
        let mut report = Verification {
            passed: true,
            max_abs_and_limit: Verification::REQUIRED
                .map(|key| (key.to_owned(), [0., 0.]))
                .into(),
        };
        assert!(report.valid());
        report.max_abs_and_limit.insert("age".into(), [1., 1.]);
        assert!(!report.valid());
        report.max_abs_and_limit.insert("age".into(), [0., 0.]);
        report.max_abs_and_limit.insert("loss".into(), [0.01, 1e-5]);
        assert!(!report.valid());
        report.max_abs_and_limit.insert("loss".into(), [1e-5, 1e-5]);
        assert!(report.valid());
        report.max_abs_and_limit.remove("action_gradient");
        assert!(!report.valid());
    }
}
