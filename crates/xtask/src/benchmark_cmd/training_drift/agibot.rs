// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! SONIC 089, default MJLab RSL-RL actor and critic. The first observation
//! and action precede any live physics, so mismatches there invalidate a pair.

use super::{Pair, Report, data, word};
use anyhow::{Result, ensure};
use sha2::{Digest, Sha256};
use std::path::Path;

const STEPS: usize = 24;
const ACTIONS: usize = 29;
const FEATURES: usize = 32;

pub(super) fn mode(dir: &Path) -> Result<&'static str> {
    if dir.join("warp_control.bin").try_exists()? {
        ensure!(
            data(dir, "deterministic", 1)? == [0],
            "conflicting Warp control flags"
        );
        return match data(dir, "warp_control", 1)?[0] {
            3 => Ok("warp-contacts-and-rows"),
            4 => Ok("warp-atomics"),
            5 => Ok("warp-atomics-and-contacts"),
            6 => Ok("warp-atomics-and-rows"),
            _ => anyhow::bail!("invalid Warp ordering control"),
        };
    }
    match data(dir, "deterministic", 1)?[0] {
        0 => Ok("nondeterministic"),
        1 => Ok("deterministic"),
        _ => anyhow::bail!("invalid reduction mode"),
    }
}

fn parameters(name: &str) -> Vec<(String, usize)> {
    let width = if name == "actor" { ACTIONS } else { 1 };
    let mut fields = vec![];
    for (index, pair) in [FEATURES, 512, 256, 128, width].windows(2).enumerate() {
        fields.push((format!("w{index}"), pair[0] * pair[1]));
        fields.push((format!("b{index}"), pair[1]));
    }
    if name == "actor" {
        fields.push(("std_param".to_string(), ACTIONS));
    }
    fields
}

pub(super) fn initial_digest(root: &Path, name: &str) -> Result<String> {
    let mut fields = parameters(name);
    // RSL-RL lists the action scale before the first weight matrix.
    if name == "actor" {
        fields.rotate_right(1);
    }
    let mut digest = Sha256::new();
    for (field, size) in fields {
        digest.update(data(root, &format!("initial/{name}/{field}"), size * 4)?);
    }
    Ok(format!("{:x}", digest.finalize()))
}

pub(in crate::benchmark_cmd) fn record_initial_policy(root: &Path) -> Result<()> {
    let seed = word(root, "seed")?;
    let worlds = word(root, "worlds")?;
    let actor = initial_digest(root, "actor")?;
    let critic = initial_digest(root, "critic")?;
    println!("rumoca_mjlab_inputs_v1 seed={seed} worlds={worlds} actor={actor} critic={critic}");
    Ok(())
}

fn common_inputs(pair: Pair<'_>, worlds: usize, updates: usize) -> Result<()> {
    ensure!(
        (1..=8192).contains(&worlds) && (1..=41).contains(&updates),
        "invalid shape"
    );
    pair.identical("worlds", 4)?;
    pair.identical("updates", 4)?;
    let rows = worlds * STEPS * updates;
    pair.identical("noise", rows * ACTIONS * 4)?;
    pair.identical("permutation", rows * 4)?;
    for name in ["actor", "critic"] {
        for (param, size) in parameters(name) {
            let path = format!("initial/{name}/{param}");
            pair.identical(&path, size * 4)?;
            pair.floats(&path, size, false)?;
        }
    }
    Ok(())
}

fn optimizer(pair: Pair<'_>, report: &mut Report, update: usize) -> Result<()> {
    for name in ["actor", "critic"] {
        for stage in ["updated", "first", "second"] {
            let mut values = Vec::new();
            for (param, size) in parameters(name) {
                let field = format!("{name}/{stage}_{param}");
                values.extend(pair.floats(&field, size, false)?);
            }
            report.row(update, &format!("{name}_{stage}"), "all", &values)?;
        }
        let lr = pair.floats(&format!("{name}/lr"), 1, true)?;
        report.row(update, &format!("{name}_lr"), "all", &lr)?;
    }
    let losses = pair.floats("losses", 3, true)?;
    for (name, value) in ["value", "surrogate", "entropy"].into_iter().zip(losses) {
        report.row(update, name, "all", &[value])?;
    }
    Ok(())
}

fn rollout(pair: Pair<'_>, report: &mut Report, worlds: usize, update: usize) -> Result<()> {
    for (field, frames, columns) in [
        ("observations", STEPS + 1, FEATURES),
        ("actions", STEPS, ACTIONS),
        ("old_log_prob", STEPS, 1),
        ("advantages", STEPS, 1),
        ("returns", STEPS, 1),
    ] {
        let row = worlds * columns;
        let values = pair.floats(field, frames * row, false)?;
        if update == 1 && matches!(field, "observations" | "actions") {
            ensure!(
                values[..row]
                    .iter()
                    .all(|(x, y)| x.to_bits() == y.to_bits()),
                "different first {field} before physics"
            );
        }
        report.sequence(update, field, frames, &values)?;
    }
    optimizer(pair, report, update)
}

pub(super) fn collect(pair: Pair<'_>, report: &mut Report) -> Result<()> {
    let worlds = word(pair.first, "worlds")?;
    let updates = word(pair.first, "updates")?;
    common_inputs(pair, worlds, updates)?;
    report.header = format!("{worlds}\t{}\t{}", mode(pair.first)?, mode(pair.second)?);
    let rows = worlds * STEPS;
    let rewards = pair.floats("rewards", rows * updates, false)?;
    let dones = pair.floats("dones", rows * updates, false)?;
    let flag = |x: f64| x == 0. || x == 1.;
    ensure!(
        dones.iter().all(|&(a, b)| flag(a) && flag(b)),
        "invalid termination flags"
    );
    for index in 0..updates {
        let bounds = index * rows..(index + 1) * rows;
        report.sequence(index + 1, "rewards", STEPS, &rewards[bounds.clone()])?;
        report.sequence(index + 1, "dones", STEPS, &dones[bounds])?;
        let dir = format!("update-{:03}", index + 1);
        rollout(
            Pair {
                first: &pair.first.join(&dir),
                second: &pair.second.join(&dir),
            },
            report,
            worlds,
            index + 1,
        )?;
    }
    Ok(())
}
