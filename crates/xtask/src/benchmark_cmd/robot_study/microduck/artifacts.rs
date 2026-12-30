// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Check the upstream training receipt, exported policy identity and fixed common evaluation.

use super::{HORIZON, Trial};
use crate::benchmark_cmd::{
    microduck_cuda::hash,
    nabla::{ENGINE, NABLAPO},
};
use anyhow::{Result, ensure};
use serde::Deserialize;
use std::{collections::BTreeMap, fs, path::Path};

#[derive(Deserialize)]
struct Training {
    seed: u64,
    worlds: u32,
    updates: u32,
    horizon: u64,
    transitions: u64,
    wall_s: f64,
    policy_sha256: String,
}

pub(super) fn training(trial: &Trial<'_>, policy: &Path, evidence: &Path) -> Result<f64> {
    let sample: Training = serde_json::from_slice(&fs::read(evidence)?)?;
    ensure!(
        sample.seed == trial.seed
            && sample.worlds == trial.worlds
            && sample.updates == trial.updates
            && sample.horizon == HORIZON
            && sample.transitions == trial.transitions()
            && sample.wall_s.is_finite()
            && sample.wall_s > 0.
            && sample.policy_sha256 == hash(policy)?,
        "inconsistent MicroDuck training receipt"
    );
    Ok(sample.wall_s)
}

#[derive(Deserialize)]
struct Evaluation {
    results: [Point; 5],
    resets: [Reset; 8],
    policy: Policy,
    policy_sha256: String,
}

#[derive(Deserialize)]
struct Policy {
    update: u32,
    seed: Option<u64>,
    worlds: Option<u32>,
    env_steps: Option<u64>,
}

#[derive(Deserialize)]
struct Point {
    command: [f64; 3],
    held_out: bool,
    decisions: u32,
    fell: bool,
    displacement_m: [f64; 2],
    forward_speed_m_s: f64,
    forward_rmse_m_s: f64,
    lateral_rmse_m_s: f64,
    yaw_rmse_rad_s: f64,
    mean_up_while_live: f64,
    integrated_reward: f64,
    support: Option<Support>,
}

#[derive(Clone, Copy, Deserialize)]
struct Support {
    threshold_m: f64,
    peak_clearance_m: f64,
    single_support_decisions: u32,
    support_switches: u32,
}

#[derive(Deserialize)]
struct Reset {
    initial_qvel: [f32; 20],
    result: Point,
}

const COMMANDS: [[f64; 3]; 5] = [
    [0.25, 0., 0.],
    [0.15, 0., 0.],
    [0.30, 0., 0.],
    [0.25, 0., 0.5],
    [0.25, 0., -0.5],
];

fn validate_point(p: &Point, command: [f64; 3], held_out: bool) -> Result<()> {
    ensure!(
        p.command == command
            && p.held_out == held_out
            && (1..=250).contains(&p.decisions)
            && (p.fell || p.decisions == 250)
            && p.forward_rmse_m_s >= 0.
            && p.lateral_rmse_m_s >= 0.
            && p.yaw_rmse_rad_s >= 0.
            && p.forward_rmse_m_s + 1e-6 >= (p.forward_speed_m_s - command[0]).abs()
            && (-1.00001..=1.00001).contains(&p.mean_up_while_live)
            && p.integrated_reward <= f64::from(p.decisions) * 0.12 + 1e-4,
        "invalid walking evaluation point"
    );
    Ok(())
}

fn support_metrics(
    rows: &[Point; 5],
    resets: &[Reset; 8],
    scores: &mut BTreeMap<String, f64>,
) -> Result<()> {
    let points = rows.iter().chain(resets.iter().map(|reset| &reset.result));
    // Older studies contain no support measurements. Never average a partial set.
    if points.clone().all(|p| p.support.is_none()) {
        return Ok(());
    }
    for (i, point) in points.enumerate() {
        let Some(s) = point.support else {
            anyhow::bail!("missing foot support for walking lane {i}");
        };
        let single = s.single_support_decisions;
        ensure!(
            s.threshold_m == 0.001
                && s.peak_clearance_m >= 0.
                && (single == 0 || s.peak_clearance_m > s.threshold_m)
                && single <= point.decisions.saturating_sub(u32::from(point.fell))
                && s.support_switches <= single.saturating_sub(1),
            "invalid foot support for walking lane {i}"
        );
        let (prefix, count) = match i {
            0 => ("", 1.),
            1..=4 => ("held_out_", 4.),
            _ => ("reset_", 8.),
        };
        for (name, value) in [
            ("peak_clearance_m", s.peak_clearance_m),
            ("single_support_s", f64::from(single) * 0.02),
            ("support_switches", f64::from(s.support_switches)),
        ] {
            *scores.entry(format!("{prefix}{name}")).or_default() += value / count;
        }
    }
    Ok(())
}

fn metrics(rows: &[Point; 5]) -> Result<BTreeMap<String, f64>> {
    for (i, p) in rows.iter().enumerate() {
        validate_point(p, COMMANDS[i], i != 0)?;
    }
    let r = &rows[0];
    let mean = |f: fn(&Point) -> f64| rows[1..].iter().map(f).sum::<f64>() / 4.;
    Ok(BTreeMap::from([
        ("distance_x_m".into(), r.displacement_m[0]),
        ("distance_y_m".into(), r.displacement_m[1]),
        ("forward_speed_m_s".into(), r.forward_speed_m_s),
        ("forward_rmse_m_s".into(), r.forward_rmse_m_s),
        ("lateral_rmse_m_s".into(), r.lateral_rmse_m_s),
        ("yaw_rmse_rad_s".into(), r.yaw_rmse_rad_s),
        ("tracking_return".into(), r.integrated_reward),
        ("survived".into(), f64::from(!r.fell)),
        ("mean_up".into(), r.mean_up_while_live),
        ("held_out_survival".into(), mean(|p| f64::from(!p.fell))),
        (
            "held_out_forward_rmse_m_s".into(),
            mean(|p| p.forward_rmse_m_s),
        ),
        ("held_out_yaw_rmse_rad_s".into(), mean(|p| p.yaw_rmse_rad_s)),
    ]))
}

fn reset_velocity(lane: usize) -> [f32; 20] {
    let mut velocity = [0.; 20];
    let (axis, speed) = [(0, 0.03), (1, 0.03), (3, 0.25), (4, 0.25)][lane / 2];
    velocity[axis] = if lane.is_multiple_of(2) {
        -speed
    } else {
        speed
    };
    velocity
}

fn reset_metrics(rows: &[Reset; 8]) -> Result<BTreeMap<String, f64>> {
    for (i, sample) in rows.iter().enumerate() {
        let p = &sample.result;
        validate_point(p, COMMANDS[0], true)?;
        // Dead frames contribute zero velocity for the rest of the fixed horizon.
        let dead = f64::from(250 - p.decisions) / 250.;
        ensure!(
            sample.initial_qvel == reset_velocity(i)
                && p.forward_rmse_m_s.powi(2) + 1e-6 >= dead * p.command[0].powi(2),
            "invalid held-out velocity reset {i}"
        );
    }
    let mean = |f: fn(&Point) -> f64| {
        rows.iter().map(|row| f(&row.result)).sum::<f64>() / rows.len() as f64
    };
    Ok(BTreeMap::from([
        ("reset_survival".into(), mean(|p| f64::from(!p.fell))),
        (
            "reset_mean_decisions".into(),
            mean(|p| f64::from(p.decisions)),
        ),
        ("reset_distance_x_m".into(), mean(|p| p.displacement_m[0])),
        (
            "reset_forward_rmse_m_s".into(),
            mean(|p| p.forward_rmse_m_s),
        ),
        (
            "reset_lateral_rmse_m_s".into(),
            mean(|p| p.lateral_rmse_m_s),
        ),
        ("reset_yaw_rmse_rad_s".into(), mean(|p| p.yaw_rmse_rad_s)),
        (
            "reset_tracking_return".into(),
            mean(|p| p.integrated_reward),
        ),
    ]))
}

pub(super) fn same_engine(source: &Path, target: &Path) -> Result<()> {
    let read = |dir: &Path| -> Result<serde_json::Value> {
        Ok(serde_json::from_slice(&fs::read(dir.join("engine.json"))?)?)
    };
    let engine = read(source)?;
    ensure!(
        engine["binary_sha256"]
            .as_str()
            .is_some_and(|x| x.len() == 64 && x.bytes().all(|c| c.is_ascii_hexdigit()))
            && engine == read(target)?,
        "MicroDuck engine changed between training, validation or evaluation"
    );
    Ok(())
}

pub(super) fn score(trial: &Trial<'_>, dir: &Path, policy: &Path) -> Result<BTreeMap<String, f64>> {
    let meta: serde_json::Value = serde_json::from_slice(&fs::read(dir.join("provenance.json"))?)?;
    ensure!(
        meta["po"] == NABLAPO && meta["engine"] == ENGINE && meta["mode"] == "evaluate",
        "unexpected MicroDuck evaluator"
    );
    let eval: Evaluation = serde_json::from_slice(&fs::read(dir.join("evaluation.json"))?)?;
    ensure!(
        eval.policy_sha256 == hash(policy)?
            && eval.policy.update == trial.updates
            && match policy.extension().and_then(|x| x.to_str()) {
                Some("npz") => eval.policy.env_steps == Some(trial.transitions()),
                Some("json") =>
                    eval.policy.worlds == Some(trial.worlds) && eval.policy.seed == Some(trial.seed),
                _ => false,
            },
        "wrong walking policy evaluated"
    );
    let mut scores = metrics(&eval.results)?;
    scores.extend(reset_metrics(&eval.resets)?);
    support_metrics(&eval.results, &eval.resets, &mut scores)?;
    Ok(scores)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn nominal() -> [Point; 5] {
        std::array::from_fn(|i| Point {
            command: COMMANDS[i],
            held_out: i > 0,
            decisions: 250,
            fell: false,
            displacement_m: [5. * COMMANDS[i][0], 0.],
            forward_speed_m_s: COMMANDS[i][0],
            forward_rmse_m_s: 0.,
            lateral_rmse_m_s: 0.,
            yaw_rmse_rad_s: 0.,
            mean_up_while_live: 1.,
            integrated_reward: 27.,
            support: None,
        })
    }

    #[test]
    fn distinguish_unseen_commands_from_training() -> Result<()> {
        let mut rows = nominal();
        rows[4].fell = true;
        rows[4].forward_rmse_m_s = 0.2;
        let scores = metrics(&rows)?;
        assert_eq!(scores["forward_rmse_m_s"], 0.);
        assert_eq!(scores["held_out_forward_rmse_m_s"], 0.05);
        assert_eq!(scores["survived"], 1.);
        assert_eq!(scores["held_out_survival"], 0.75);
        rows.swap(1, 2);
        assert!(metrics(&rows).is_err());
        Ok(())
    }

    #[test]
    fn reject_truncated_or_inconsistent_scores() {
        let mut rows = nominal();
        rows[0].decisions = 249;
        assert!(metrics(&rows).is_err());
        rows[0].decisions = 250;
        rows[1].forward_speed_m_s = 0.;
        assert!(metrics(&rows).is_err());
        rows[1].forward_rmse_m_s = 0.15;
        rows[4].integrated_reward = 30.1;
        assert!(metrics(&rows).is_err());
    }

    fn probes() -> [Reset; 8] {
        std::array::from_fn(|i| {
            let [mut result, ..] = nominal();
            result.held_out = true;
            Reset {
                initial_qvel: reset_velocity(i),
                result,
            }
        })
    }

    #[test]
    fn count_reset_failures_over_the_full_episode() -> Result<()> {
        let mut rows = probes();
        let first = &mut rows[0].result;
        first.fell = true;
        first.decisions = 50;
        first.integrated_reward = 0.;
        first.forward_speed_m_s = 0.05;
        first.forward_rmse_m_s = 0.2;
        assert!(reset_metrics(&rows).is_err());
        rows[0].result.forward_rmse_m_s = 0.25;
        let scores = reset_metrics(&rows)?;
        assert_eq!(scores["reset_survival"], 0.875);
        assert_eq!(scores["reset_mean_decisions"], 225.);
        assert_eq!(scores["reset_forward_rmse_m_s"], 0.03125);
        Ok(())
    }

    #[test]
    fn resets_validate_the_signed_disturbance_and_unchanged_command() {
        let mut rows = probes();
        assert_eq!(rows[0].initial_qvel[0], -0.03);
        assert_eq!(rows[7].initial_qvel[4], 0.25);
        rows.swap(0, 1);
        assert!(reset_metrics(&rows).is_err());
        rows.swap(0, 1);
        rows[0].initial_qvel[6] = 1e-6;
        assert!(reset_metrics(&rows).is_err());
        rows[0].initial_qvel[6] = 0.;
        rows[0].result.command[0] = 0.15;
        assert!(reset_metrics(&rows).is_err());
    }

    #[test]
    fn report_complete_support_sets_and_accept_legacy_evaluations() -> Result<()> {
        let (mut rows, mut resets) = (nominal(), probes());
        let mut scores = BTreeMap::new();
        support_metrics(&rows, &resets, &mut scores)?;
        assert!(scores.is_empty());
        let stance = Support {
            threshold_m: 0.001,
            peak_clearance_m: 0.0004,
            single_support_decisions: 0,
            support_switches: 0,
        };
        let step = Support {
            peak_clearance_m: 0.007,
            single_support_decisions: 10,
            support_switches: 2,
            ..stance
        };
        rows[0].support = Some(stance);
        assert!(support_metrics(&rows, &resets, &mut BTreeMap::new()).is_err());
        for p in rows
            .iter_mut()
            .chain(resets.iter_mut().map(|r| &mut r.result))
        {
            p.support = Some(stance);
        }
        rows[1].support = Some(step);
        resets[0].result.support = Some(step);
        support_metrics(&rows, &resets, &mut scores)?;
        assert_eq!(scores["support_switches"], 0.);
        assert_eq!(scores["held_out_single_support_s"], 0.05);
        assert_eq!(scores["reset_support_switches"], 0.25);
        rows[1].support = Some(Support {
            support_switches: 10,
            ..step
        });
        assert!(support_metrics(&rows, &resets, &mut scores).is_err());
        rows[1].support = Some(step);
        rows[1].decisions = 10;
        rows[1].fell = true;
        assert!(support_metrics(&rows, &resets, &mut scores).is_err());
        Ok(())
    }

    #[test]
    fn require_matching_solver_and_identity() -> Result<()> {
        let reference = tempfile::tempdir()?;
        let evaluator = tempfile::tempdir()?;
        let fp = |digest: char, arch: &str| {
            serde_json::json!({"binary_sha256": digest.to_string().repeat(64), "arch": arch})
                .to_string()
        };
        fs::write(reference.path().join("engine.json"), fp('0', "sm_86"))?;
        let path = evaluator.path().join("engine.json");
        for receipt in [fp('0', "sm_86"), fp('1', "sm_86"), fp('0', "sm_120")] {
            fs::write(&path, &receipt)?;
            assert_eq!(
                same_engine(reference.path(), evaluator.path()).is_ok(),
                receipt == fp('0', "sm_86")
            );
        }
        Ok(())
    }
}
