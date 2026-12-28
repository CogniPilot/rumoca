// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Audit the recorded training configuration and both published walking tests.

use super::Run;
use crate::benchmark_cmd::nabla::g1::window::actor;
use anyhow::{Context, Result, ensure};
use serde::Deserialize;
use serde_json::Value;
use sha2::{Digest, Sha256};
use std::{collections::BTreeMap, fs, path::Path};

// Pinned config.resolved.toml (NablaPO 0.1.1, joystick_early, log_every=1).
// Remove the four launch arguments checked below and restore the defaults
// of any explicitly requested policy experiment after checking its values.
const RECIPE: &str = "d2d38053c05eec7c4c58892003d2504ed9f9235554217576a4d5a21cd3163e7a";
const PHYSICS: &str = "2621b0e51e7c3ea3e1c7dcb05bcc9ffbbf816f7c76fe68c7f2ea676d95e6f7b0";

fn recipe(run: &Run, text: &str) -> Result<()> {
    let mut keys = BTreeMap::from([
        (("[learner]", "num_envs"), run.worlds),
        (("[learner.collector]", "envs"), run.collectors),
        (("[run]", "updates"), run.updates),
        (("[run]", "seed"), run.seed),
    ]);
    let mut fields = run.trial.fields();
    if let Some(rows) = run.replay_override()? {
        fields.insert(
            ("[learner.collector]", "replay_steps"),
            (rows.to_string(), "1000"),
        );
    }
    let mut section = "";
    let mut hash = Sha256::new();
    for line in text.lines() {
        if line.starts_with('[') {
            section = line;
        }
        if let Some((key, value)) = line.split_once(" = ")
            && let Some(expected) = keys.remove(&(section, key))
        {
            ensure!(value == expected.to_string(), "unexpected {section} {key}");
            continue;
        }
        if let Some((key, value)) = line.split_once(" = ")
            && let Some((wanted, reference)) = fields.remove(&(section, key))
        {
            ensure!(value == wanted, "unexpected {section} {key}");
            hash.update(format!("{key} = {reference}"));
        } else {
            hash.update(line.as_bytes());
        }
        hash.update(b"\n");
    }
    ensure!(
        keys.is_empty() && fields.is_empty() && format!("{:x}", hash.finalize()) == RECIPE,
        "expected the pinned NablaPO joystick task and learner"
    );
    Ok(())
}

fn backend(run: &Run, metadata: &str) -> Result<String> {
    let job: Value = serde_json::from_str(metadata)?;
    let physics = &job["task"]["physics"];
    ensure!(
        job.get("resume").is_some_and(Value::is_null)
            && job["budget"]["updates"] == run.updates
            && job["budget"]["hours"] == 0.0
            && physics["backend"] == "engine"
            && physics["engine"] == "forest"
            && physics["consts_sha256"] == PHYSICS
            && physics["version"] == "1.0.5",
        "expected a fresh G1 forest run with the pinned model and engine"
    );
    let arch = physics["arch"]
        .as_str()
        .context("missing CUDA architecture")?;
    let gpu = job["gpu"].as_str().context("missing GPU")?;
    ensure!(
        gpu.contains("NVIDIA") && arch.starts_with("sm_"),
        "expected CUDA training"
    );
    println!("{gpu} ({arch}), NablaEngine 1.0.5 forest, NablaPO 0.1.1");
    Ok(gpu.to_owned())
}

#[derive(Deserialize)]
struct Step {
    update_s: f64,
    grad_norm: f64,
    term_rate: f64,
    rew_mean: f64,
    replay_fill: u64,
    physics_diag: Adjoint,
}

#[derive(Deserialize)]
struct Adjoint {
    bwd_rows: u64,
    fwd_iteration_limit_worlds: u64,
}

fn gradients(run: &Run, log: &str) -> Result<()> {
    let mut limits = 0_u64;
    let mut rows = 0_u64;
    for (i, line) in log.lines().enumerate() {
        let step: Step = serde_json::from_str(line)?;
        let fill = super::filled_rows(i as u64 + 1) * u64::from(run.collectors);
        ensure!(
            step.update_s > 0.0
                && step.grad_norm.is_finite()
                && step.grad_norm >= 0.
                && step.rew_mean.is_finite()
                && (0.0..=1.).contains(&step.term_rate)
                && step.physics_diag.bwd_rows == 64 * u64::from(run.worlds)
                && step.replay_fill == fill,
            "invalid first-order update or replay fill at update {i}"
        );
        rows = rows
            .checked_add(step.physics_diag.bwd_rows)
            .context("adjoint row overflow")?;
        limits = limits
            .checked_add(step.physics_diag.fwd_iteration_limit_worlds)
            .context("iteration count overflow")?;
    }
    println!("{rows} adjoint rows, {limits} forward solver iteration-limit events");
    Ok(())
}

#[derive(Deserialize)]
struct Evaluation {
    protocol: Value,
    results: BTreeMap<u32, Score>,
}

#[derive(Deserialize)]
struct Score {
    update: u32,
    actor: String,
    wall_s: f64,
    lin_err: Option<f64>,
    yaw_err: Option<f64>,
    falls: u32,
    episodes: u32,
    per_case: Vec<Case>,
}

#[derive(Deserialize)]
struct Case {
    cmd: [f64; 3],
    lin_err: Option<f64>,
    yaw_err: Option<f64>,
    falls: u32,
}

fn same_mean(measured: Option<f64>, errors: impl Iterator<Item = f64>) -> bool {
    let (sum, count) = errors.fold((0., 0_u32), |(s, n), e| (s + e, n + 1));
    match (measured, count) {
        (None, 0) => true,
        (Some(value), n) if n > 0 => (value - sum / f64::from(n)).abs() < 1e-10,
        _ => false,
    }
}

impl Score {
    fn check_cases(&self, cases: &Value, reps: u32) -> Result<()> {
        let mut falls = 0;
        for (i, sample) in self.per_case.iter().enumerate() {
            let cmd: [f64; 3] = serde_json::from_value(cases[i].clone())?;
            ensure!(
                sample
                    .cmd
                    .iter()
                    .zip(cmd)
                    .all(|(a, b)| (a - b).abs() < 1e-6)
                    && sample.falls <= reps
                    && (sample.falls == reps
                        || (sample.lin_err.is_some() && sample.yaw_err.is_some())),
                "invalid command or falls at case {i}"
            );
            falls += sample.falls;
        }
        ensure!(
            falls == self.falls
                && same_mean(self.lin_err, self.per_case.iter().filter_map(|s| s.lin_err))
                && same_mean(self.yaw_err, self.per_case.iter().filter_map(|s| s.yaw_err)),
            "summary disagrees with per-command outcomes"
        );
        Ok(())
    }
}

fn evaluations(updates: u32) -> impl Iterator<Item = u32> {
    (250..updates.min(2000))
        .step_by(250)
        .chain((2000..updates).step_by(500))
        .chain(std::iter::once(updates))
}

impl Evaluation {
    fn read(out: &Path, name: &str, dr: &str, reps: u32) -> Result<Self> {
        let text = fs::read_to_string(out.join(format!("eval_{name}.json")))?;
        // The upstream evaluator writes bare NaN for tracking errors when
        // no rollout survived. Missing errors can never establish success.
        let scores: Self = serde_json::from_str(&text.replace("NaN", "null"))?;
        let p = &scores.protocol;
        let expected = if dr == "off" {
            "8aa5ecad12b7db82ffa80c4fa4f319af4d97189eda5e3134fb3c29bc45438b92"
        } else {
            "39cc5dc1644902090bbdba3d889631e4ca1cda6cb83e4abb03c05ad87708b2a1"
        };
        ensure!(p["sha256"] == expected, "wrong {name} revision");
        ensure!(
            p["name"] == name
                && p["reps"] == reps
                && p["dr"] == dr
                && p["precision"] == "fp32"
                && p["physics"] == "engine"
                && p["solver_iterations"] == 10
                && p["steps"] == 500
                && p["settle"] == 100
                && p["seed"] == 1
                && p["cases"].as_array().is_some_and(|a| a.len() == 15),
            "unexpected {name} protocol"
        );
        for (&i, s) in &scores.results {
            ensure!(
                s.update == i
                    && s.actor == "ema"
                    && s.wall_s > 0.
                    && s.episodes == 15 * reps
                    && s.falls <= s.episodes
                    && s.per_case.len() == 15
                    && (s.falls == s.episodes
                        || (s.lin_err.is_some_and(|e| e >= 0.)
                            && s.yaw_err.is_some_and(|e| e >= 0.))),
                "invalid {name} evaluation at update {i}"
            );
            s.check_cases(&p["cases"], reps)?;
        }
        Ok(scores)
    }
}

fn passed(planar: Option<f64>, falls: u32, disturbed: u32) -> bool {
    planar.is_some_and(|e| (0.0..=0.10).contains(&e)) && falls == 0 && disturbed <= 12
}

fn quality(run: &Run, out: &Path) -> Result<()> {
    let grid = Evaluation::read(out, "joystick_grid", "off", 1)?;
    let dr = Evaluation::read(out, "joystick_grid_dr", "train", 16)?;
    ensure!(
        grid.protocol["cases"] == dr.protocol["cases"]
            && grid.results.keys().eq(dr.results.keys())
            && grid.results.keys().copied().eq(evaluations(run.updates)),
        "incomplete G1 evaluation"
    );
    let mut first = None;
    for (&i, clean) in &grid.results {
        let disturbed = &dr.results[&i];
        ensure!(
            clean.wall_s == disturbed.wall_s,
            "different training clocks at update {i}"
        );
        let planar = clean
            .lin_err
            .map_or_else(|| "unavailable".to_owned(), |e| format!("{e:.5} m/s"));
        println!(
            "Update {i}, {planar} planar error, {} of 15 falls, {} of 240 randomized falls",
            clean.falls, disturbed.falls
        );
        if first.is_none() && passed(clean.lin_err, clean.falls, disturbed.falls) {
            first = Some((i, clean.wall_s));
        }
    }
    if let Some((i, t)) = first {
        println!("First walking threshold at update {i} after {t:.3} training seconds");
    } else {
        println!("Walking threshold not reached");
    }
    Ok(())
}

pub(super) fn capture(run: &Run, directory: &Path) -> Result<()> {
    ensure!(
        directory.try_exists()? == run.capture_targets,
        "a target capture must be reported separately from timed training"
    );
    if !run.capture_targets {
        return Ok(());
    }
    ensure!(
        run.replay == super::Replay::Original,
        "expected original replay"
    );
    let rows = u64::from(run.worlds) * 64;
    for (name, elements) in [
        ("action", rows * 29),
        ("loss_gradient", rows * 29),
        ("scale", 29),
        ("target", rows * 29),
        ("weights", rows),
    ] {
        let size = fs::metadata(directory.join(format!("{name}.f32")))?.len();
        ensure!(size == elements * 4, "wrong {name} capture size");
    }
    println!("Captured {rows} action targets for native replay (diagnostic only)");
    Ok(())
}

pub(super) fn verify(run: &Run, out: &Path, log: &str) -> Result<()> {
    recipe(run, &fs::read_to_string(out.join("config.resolved.toml"))?)?;
    let gpu = backend(run, &fs::read_to_string(out.join("run.jsonl"))?)?;
    if let Some(capture) = &run.check_window {
        actor::verify(capture, out, run.worlds, run.seed, &gpu)?;
    }
    run.trial
        .verify_policy(&fs::read_to_string(out.join("policy_spec.json"))?)?;
    gradients(run, log)?;
    quality(run, out)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn tracking_and_both_fall_budgets_must_hold_at_the_same_checkpoint() {
        assert!(passed(Some(0.1), 0, 12));
        assert!(!passed(Some(0.11), 0, 12));
        assert!(!passed(Some(0.01), 1, 0));
        assert!(!passed(Some(0.01), 0, 13));
        assert!(!passed(None, 0, 0));
    }

    #[test]
    fn reachable_replay_keeps_all_drawable_states_through_wraparound() {
        let mut run = baseline();
        run.reachable_replay = true;
        for updates in [3, 4, 9, 10, 398, 399, 400, 401, 800] {
            run.updates = updates;
            let capacity = run.replay_override().unwrap().unwrap() as usize;
            assert_replay_prefix(updates, capacity);
        }
    }

    fn assert_replay_prefix(updates: u32, capacity: usize) {
        // One collector batch per write. A draw is a row and a lane in
        // that batch. The row must contain the same batch in both rings.
        let mut full = [0; 1000];
        let mut short = vec![0; capacity];
        let mut writes = 1;
        for i in 0..updates {
            for _ in 0..(2 + i % 2) {
                full[writes % 1000] = writes;
                short[writes % capacity] = writes;
                writes += 1;
            }
            assert_eq!(short[..writes.min(capacity)], full[..writes.min(1000)]);
        }
        assert_eq!(capacity, writes.min(1000));
    }

    #[test]
    fn reachable_replay_is_explicit_and_requires_original_recipe() {
        let mut run = baseline();
        assert_eq!(run.replay_override().unwrap(), None);
        run.reachable_replay = true;
        run.updates = u32::MAX;
        assert_eq!(run.replay_override().unwrap(), Some(1000));
        run.updates = 10;
        assert_eq!(run.replay_override().unwrap(), Some(26));
        run.replay = super::super::Replay::Shared;
        assert!(run.replay_override().is_err());
        run.replay = super::super::Replay::Original;
        run.tracking_guidance = true;
        assert!(run.replay_override().is_err());
    }

    fn baseline() -> Run {
        Run {
            worlds: 4,
            collectors: 5,
            updates: 12,
            seed: 0,
            replay: super::super::Replay::Original,
            reachable_replay: false,
            check_window: None,
            compiler: "rumoca".into(),
            trial: Default::default(),
            capture_targets: false,
            capture_fit: false,
            tracking_guidance: false,
            native: Default::default(),
        }
    }

    #[test]
    fn wrong_engine_or_resume_is_not_a_fresh_reference() {
        let mut stamp = serde_json::json!({
            "gpu":"NVIDIA test GPU", "resume":null, "budget":{"updates":12,"hours":0.0},
            "task":{"physics":{"arch":"sm_86", "engine":"forest", "backend":"engine",
                     "version":"1.0.5","consts_sha256":PHYSICS}}
        });
        assert!(backend(&baseline(), &stamp.to_string()).is_ok());
        stamp["resume"] = "checkpoint".into();
        assert!(backend(&baseline(), &stamp.to_string()).is_err());
        stamp["resume"] = Value::Null;
        stamp["task"]["physics"]["engine"] = "tree".into();
        assert!(backend(&baseline(), &stamp.to_string()).is_err());
    }

    #[test]
    fn full_adjoint_and_collector_work_is_required() {
        let row = serde_json::json!({
            "update_s":0.3, "grad_norm":1.0, "term_rate":0.4, "rew_mean":-0.5,
            "replay_fill":15, "physics_diag":{"bwd_rows":256, "fwd_iteration_limit_worlds":1}
        });
        let mut a = row.clone();
        assert!(gradients(&baseline(), &a.to_string()).is_ok());
        a["physics_diag"]["bwd_rows"] = 255.into();
        assert!(gradients(&baseline(), &a.to_string()).is_err());
        a = row;
        a["replay_fill"] = 16.into();
        assert!(gradients(&baseline(), &a.to_string()).is_err());
    }

    #[test]
    fn checkpoint_schedule_includes_an_off_grid_last_update() {
        assert_eq!(evaluations(15).collect::<Vec<_>>(), [15]);
        assert_eq!(evaluations(500).collect::<Vec<_>>(), [250, 500]);
        assert_eq!(
            evaluations(2520).collect::<Vec<_>>(),
            [250, 500, 750, 1000, 1250, 1500, 1750, 2000, 2500, 2520]
        );
    }
}
