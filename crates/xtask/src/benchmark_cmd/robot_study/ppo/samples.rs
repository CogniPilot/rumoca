// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Read only fresh, already checked arms. One observation per seed, order
//! and engine retains all five repeats in its linked evidence file.

use super::{Engine, Fixture, Pair, Sample};
use crate::benchmark_cmd::training_samples::{append, median, number, record};
use anyhow::{Context as _, Result, ensure};
use std::{collections::BTreeMap, fs, path::PathBuf};

type Quality = BTreeMap<String, f64>;

fn value(text: &str) -> Result<f64> {
    let v = text.parse::<f64>()?;
    ensure!(v.is_finite(), "nonfinite PPO metric");
    Ok(v)
}

fn duration(times: &[f64]) -> Result<f64> {
    ensure!(times.len() == 5, "incomplete PPO block");
    Ok(median(times))
}

fn shared(
    raw: &str,
    block: &str,
    mode: &str,
    seed: u64,
    transitions: u64,
    metrics: &mut Quality,
) -> Result<f64> {
    let mut times = Vec::new();
    let mut reward = 0.;
    let mut falls = 0.;
    let mut flags = 0f64;
    let mut health = 0;
    for line in raw.lines().skip(1) {
        let row = line.split('\t').collect::<Vec<_>>();
        ensure!(row.len() == 11, "invalid paired PPO row");
        if row[3] != block || row[4] != mode {
            continue;
        }
        ensure!(
            row[1].parse::<u64>()? == seed && row[6].parse::<u64>()? == transitions,
            "unexpected PPO seed or transition count"
        );
        append(&mut times, row[5].parse()?, row[7].parse()?)?;
        if row[8] != "NA" {
            reward += value(row[8])?;
            falls += value(row[9])?;
            flags = flags.max(value(row[10])?);
            health += 1;
        }
    }
    ensure!(matches!(health, 0 | 5), "incomplete PPO health data");
    if health == 5 {
        metrics.insert("mean_reward".into(), reward / 5.);
        metrics.insert("falls".into(), falls / 5.);
        metrics.insert("max_worlds_with_iteration_flags".into(), flags);
    }
    duration(&times)
}

fn replay(raw: &str, block: &str, engine: Engine, transitions: u64) -> Result<Quality> {
    let mut count = 0;
    let mut total = 0.;
    let mut squared = 0.;
    let mut peak = 0f64;
    for line in raw.lines().skip(1) {
        let row = line.split('\t').collect::<Vec<_>>();
        ensure!(row.len() == 17, "invalid replay check row");
        if row[2] != block || row[7] != "rewards" || row[8] != "all" {
            continue;
        }
        let n: u64 = row[9].parse()?;
        // The replay checker records Warp first in both acquisition orders.
        total += n as f64 * value(row[if engine == Engine::Warp { 11 } else { 12 }])?;
        squared += n as f64 * value(row[13])?.powi(2);
        peak = peak.max(value(row[15])?);
        count += n;
    }
    ensure!(
        count == transitions && count > 0,
        "incomplete reward comparison"
    );
    Ok(BTreeMap::from([
        ("mean_reward".into(), total / count as f64),
        (
            "replay_reward_rms_error".into(),
            (squared / count as f64).sqrt(),
        ),
        ("replay_reward_max_error".into(), peak),
    ]))
}

pub(super) fn paired(f: &Fixture<'_>, task: &str, pair: &Pair) -> Result<Vec<Sample>> {
    let dir = PathBuf::from(&pair.logs);
    let evidence = dir.join("samples.tsv");
    let raw = fs::read_to_string(f.ctx.out.join(&evidence))?;
    let errors = fs::read_to_string(f.ctx.out.join(dir).join("errors.tsv"))?;
    let transitions = (if task == "agibot" { 48 } else { 6 }) * f.worlds as u64;
    let mut result = Vec::new();
    for block in ["warp-first", "rumoca-first"] {
        for (engine, mode) in [
            (Engine::Warp, "warp_default"),
            (Engine::Rumoca, "rumoca_nondeterministic"),
        ] {
            let mut quality = replay(&errors, block, engine, transitions)?;
            let seconds = shared(&raw, block, mode, pair.seed, transitions, &mut quality)?;
            result.push(Sample {
                engine,
                seed: pair.seed,
                block: block.into(),
                transitions,
                seconds,
                evidence: evidence.clone(),
                quality,
                curve: Default::default(),
            });
        }
    }
    Ok(result)
}

fn g1_arm(log: &str, transitions: u64) -> Result<(f64, Quality)> {
    let mut times = Vec::new();
    let mut reward = 0.;
    let mut falls = 0.;
    let mut delta = 0.;
    for line in log
        .lines()
        .filter(|s| s.starts_with("rumoca_mjlab_sample "))
    {
        let row = record(line)?;
        ensure!(
            number(&row, "updates")? == 6 && number(&row, "transitions")? == transitions,
            "unexpected G1 PPO horizon"
        );
        let field = |key| value(row.get(key).context("missing G1 measurement")?);
        append(&mut times, number(&row, "sample")?, field("wall_seconds")?)?;
        reward += field("mean_reward")?;
        falls += field("falls")?;
        delta += field("max_change")?;
    }
    Ok((
        duration(&times)?,
        BTreeMap::from([
            ("mean_reward".into(), reward / 5.),
            ("falls".into(), falls / 5.),
            ("mean_max_parameter_change".into(), delta / 5.),
        ]),
    ))
}

pub(super) fn g1(f: &Fixture<'_>) -> Result<Vec<Sample>> {
    let transitions = 6 * 24 * f.worlds as u64;
    let mut result = Vec::new();
    for (i, &seed) in f.ctx.seeds.iter().enumerate() {
        for pass in 0..2 {
            let first = (pass + i) % 2;
            let block = ["nabla-first", "rumoca-first"][first];
            for position in 0..2 {
                let (engine, name) =
                    [(Engine::Nabla, "nabla"), (Engine::Rumoca, "rumoca")][first ^ position];
                let evidence =
                    PathBuf::from(format!("study/{seed}/block-{pass}-{position}-{name}.log"));
                let text = fs::read_to_string(f.ctx.out.join(&evidence))?;
                let (seconds, quality) = g1_arm(&text, transitions)?;
                result.push(Sample {
                    engine,
                    seed,
                    block: block.into(),
                    transitions,
                    seconds,
                    evidence,
                    quality,
                    curve: Default::default(),
                });
            }
        }
    }
    Ok(result)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn retain_the_five_complete_updates_in_each_arm() {
        let raw = [0.2,0.4,0.3,0.1,9.].into_iter().enumerate()
            .map(|(i,t)| format!("rumoca_mjlab_sample sample={} updates=6 transitions=144 wall_seconds={t} mean_reward=0.4 falls=2 max_change=0.1\n", i+1))
            .collect::<String>();
        let (seconds, metrics) = g1_arm(&raw, 144).unwrap();
        assert_eq!(seconds, 0.3);
        assert_eq!(metrics["falls"], 2.);
        assert!(g1_arm(&raw, 144 * 4096).is_err());
        assert!(g1_arm(&raw.replace("sample=3", "sample=4"), 144).is_err());
        assert!(g1_arm(&raw.replace("mean_reward=0.4", "mean_reward=NaN"), 144).is_err());
    }

    #[test]
    fn reverse_order_does_not_swap_replay_roles() {
        let raw = "header\nmicroduck\t0\trumoca-first\t1\ta\tb\t1\trewards\tall\t6\t5\t0.1\t0.2\t0.3\t0.4\t0.5\t1\n";
        let row = |engine| replay(raw, "rumoca-first", engine, 6).unwrap();
        assert!((row(Engine::Warp)["mean_reward"] - 0.1).abs() < 1e-10);
        assert!((row(Engine::Rumoca)["mean_reward"] - 0.2).abs() < 1e-10);
        assert!(replay(raw, "rumoca-first", Engine::Warp, 12).is_err());
    }
}
