// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Independent offline check of the archived benchmark tables. The digest also protects
//! repetitions outside the median and columns not used in the estimates.

use anyhow::{Context as _, Result, ensure};
use serde::Deserialize;
use sha2::{Digest, Sha256};
use std::{collections::BTreeMap, fs, path::Path};

const SEEDS: [u32; 8] = [101, 203, 307, 409, 503, 607, 709, 811];
const SAMPLE_DIGEST: &str = "45db96278598e5eab6c9a09b46333cfe8d8ec92784c1878f5744c3431a2ad207";

fn read(path: &Path) -> Result<String> {
    Ok(fs::read_to_string(path)
        .with_context(|| path.display().to_string())?
        .replace("\r\n", "\n"))
}

fn rows<const N: usize>(data: &str) -> Result<Vec<[&str; N]>> {
    data.lines()
        .enumerate()
        .skip(1)
        .map(|(i, line)| {
            line.split('\t')
                .collect::<Vec<_>>()
                .try_into()
                .map_err(|_| anyhow::anyhow!("expected {N} fields on line {}", i + 1))
        })
        .collect()
}

fn positive(text: &str) -> Result<f64> {
    let x: f64 = text.parse()?;
    ensure!(x.is_finite() && x > 0., "invalid measurement {text:?}");
    Ok(x)
}

// Worlds, seed, Rumoca first, Rumoca arm. Each slot is a distinct repeat.
type Trials = BTreeMap<(u32, u32, bool, bool), [f64; 5]>;

fn collect(data: &str, task: &str, span: u32) -> Result<Trials> {
    let mut trials = Trials::new();
    for row in rows::<11>(data)? {
        let (width, seed, first, ours, sample, work, time) = if task == "g1-ppo" {
            let [series, w, s, _, position, engine, k, updates, steps, t, _] = row;
            if series != "J" {
                continue;
            }
            ensure!(
                matches!(position, "0" | "1")
                    && updates == "6"
                    && matches!(engine, "nabla" | "rumoca"),
                "bad series J arm"
            );
            let ours = engine == "rumoca";
            (w, s, ours == (position == "0"), ours, k, steps, t)
        } else {
            let [name, s, w, order, mode, k, steps, t, ..] = row;
            ensure!(name == task, "unexpected task {name}");
            if !matches!(mode, "warp_default" | "rumoca_nondeterministic") {
                continue;
            }
            ensure!(
                matches!(order, "rumoca-first" | "warp-first"),
                "unknown PPO order"
            );
            let ours = mode == "rumoca_nondeterministic";
            (w, s, order == "rumoca-first", ours, k, steps, t)
        };
        let n = width.parse::<u32>()?;
        ensure!(
            n.checked_mul(span) == Some(work.parse()?),
            "wrong transition count"
        );
        let key = (n, seed.parse()?, first, ours);
        let slot: usize = sample.parse()?;
        ensure!((1..=5).contains(&slot), "invalid repeat {slot}");
        let elapsed = &mut trials.entry(key).or_default()[slot - 1];
        ensure!(*elapsed == 0., "duplicate repeat {slot} for {key:?}");
        *elapsed = positive(time)?;
    }
    ensure!(trials.len() == 2 * SEEDS.len() * 4, "incomplete PPO table");
    Ok(trials)
}

fn median(block: &[f64; 5]) -> Result<f64> {
    let mut times = *block;
    ensure!(times.iter().all(|t| *t > 0.), "missing PPO repeat");
    times.sort_by(f64::total_cmp);
    Ok(times[2])
}

fn reported(actual: f64, text: &str, digits: usize) -> Result<()> {
    let rounded = format!("{actual:.digits$}");
    ensure!(
        rounded == text,
        "recomputed {rounded}, table reports {text}"
    );
    Ok(())
}

struct Paired {
    rates: [f64; 2],
    orders: [f64; 2],
    ratio: f64,
    wins: usize,
}

// A seed contributes two equally weighted log ratios, one for each order.
// The five repeats estimate one duration per arm.
fn paired(trials: &Trials, worlds: u32, span: u32) -> Result<Paired> {
    let mut logs = [0.; 2];
    let mut order = [0.; 2];
    let mut wins = 0usize;
    for seed in SEEDS {
        let mut paired = 0.;
        for (i, first) in [false, true].into_iter().enumerate() {
            let duration = |ours| {
                let arm = trials.get(&(worlds, seed, first, ours));
                median(arm.context(format!("missing PPO arm for {worlds} worlds, seed {seed}"))?)
            };
            let reference = duration(false)?;
            let native = duration(true)?;
            let ratio = (reference / native).ln();
            order[i] += ratio;
            paired += ratio;
            logs[0] += (f64::from(worlds * span) / reference).ln();
            logs[1] += (f64::from(worlds * span) / native).ln();
        }
        wins += usize::from(paired > 0.);
    }
    let seeds = SEEDS.len() as f64;
    Ok(Paired {
        ratio: ((order[0] + order[1]) / (2. * seeds)).exp(),
        rates: logs.map(|x| (x / (2. * seeds)).exp()),
        orders: order.map(|x| (x / seeds).exp()),
        wins,
    })
}

fn ppo(dir: &Path, task: &str, batch: u32, span: u32, hash: &mut Sha256) -> Result<()> {
    let data = read(&dir.join(format!("{task}-samples.tsv")))?;
    hash.update(data.as_bytes());
    let trials = collect(&data, task, span)?;
    let g1 = task == "g1-ppo";
    let label = if g1 { "J" } else { task };
    let table = read(&dir.join(format!("{task}-rates.tsv")))?;
    let rates: Vec<_> = table
        .lines()
        .skip(1)
        .map(|s| s.split('\t').collect::<Vec<_>>())
        .filter(|row| row[0] == label)
        .collect();
    ensure!(rates.len() == 2, "expected both scales for {label}");
    for worlds in [1, batch] {
        let width = worlds.to_string();
        let row = rates
            .iter()
            .find(|row| row.get(1) == Some(&width.as_str()))
            .with_context(|| format!("missing rate for {worlds} worlds"))?;
        ensure!(row.len() == if g1 { 8 } else { 11 }, "wrong rate columns");
        ensure!(row[2].parse::<usize>()? == SEEDS.len(), "wrong seed count");
        let summary = paired(&trials, worlds, span)?;
        let [reference, native] = summary.rates;
        let ratio = summary.ratio;
        if g1 {
            reported(reference, row[3], 6)?;
            reported(native, row[4], 6)?;
            reported(ratio, row[5], 8)?;
        } else {
            ensure!(row[3] == summary.wins.to_string(), "wrong paired win count");
            reported(native, row[4], 4)?;
            reported(reference, row[5], 4)?;
            reported(summary.orders[0], row[6], 6)?;
            reported(summary.orders[1], row[7], 6)?;
            reported(ratio, row[8], 6)?;
        }
        println!(
            "{} PPO, {worlds} {}, {native:.2} vs {reference:.2} steps/s, {ratio:.3}×",
            if g1 { "G1 (J)" } else { task },
            if worlds == 1 { "world" } else { "worlds" }
        );
    }
    Ok(())
}

fn checkpoints(
    rows: &[[&str; 12]],
    cell: &str,
    worlds: u32,
    seconds: f64,
    expected: Option<&str>,
    successes: u32,
) -> Result<()> {
    let mut first = None;
    let mut last = 0.;
    let mut count = 0;
    let mut final_hits = 0.;
    for row in rows.iter().filter(|row| row[1] == cell) {
        count += 1;
        let update = row[5].parse::<u32>()?;
        ensure!(
            row[4].parse::<u32>()? == worlds && update == count * 100,
            "wrong checkpoint"
        );
        let t = positive(row[6])?;
        ensure!(t > last && t <= seconds, "invalid checkpoint clock");
        last = t;
        let hits = row[7].parse::<f64>()? * 256.;
        ensure!(
            (0.0..=256.).contains(&hits) && hits.fract() == 0.,
            "invalid success count"
        );
        if hits >= 0.90 * 256. && first.is_none() {
            first = Some(format!("{update} at {t:.1}s"));
        }
        final_hits = hits;
    }
    ensure!(
        count == 6 && final_hits == f64::from(successes),
        "bad final checkpoint for {cell}"
    );
    ensure!(
        first.as_deref() == expected,
        "unexpected 90% checkpoint for {cell}: {first:?}"
    );
    println!(
        "{cell}, {successes}/256, first 90% {}",
        first.as_deref().unwrap_or("never")
    );
    Ok(())
}

fn carry(
    dir: &Path,
    robot: &str,
    worlds: u32,
    ratio: &str,
    counts: [u32; 2],
    threshold: [Option<&str>; 2],
    hash: &mut Sha256,
) -> Result<()> {
    let samples = read(&dir.join(format!("{robot}-samples.tsv")))?;
    let saved = read(&dir.join(format!("{robot}-checkpoints.tsv")))?;
    hash.update(samples.as_bytes());
    hash.update(saved.as_bytes());
    let runs = rows::<9>(&samples)?;
    let history = rows::<12>(&saved)?;
    ensure!(
        runs.len() == 2 && history.len() == 12,
        "incomplete carry data"
    );
    let mut rates = [0.; 2];
    for (i, engine) in ["NablaEngine", "Rumoca"].into_iter().enumerate() {
        let row = runs
            .iter()
            .find(|r| r[2] == engine)
            .context("missing carry arm")?;
        ensure!(row[3] == "0" && row[4] == "full", "wrong carry scope");
        let work = worlds * 600 * 64;
        ensure!(row[5].parse::<u32>()? == work, "wrong decision count");
        let seconds = positive(row[6])?;
        rates[i] = f64::from(work) / seconds;
        ensure!(
            (rates[i] - positive(row[7])?).abs() < 1e-6,
            "wrong carry throughput"
        );
        checkpoints(&history, row[1], worlds, seconds, threshold[i], counts[i])?;
    }
    let speedup = rates[1] / rates[0];
    reported(speedup, ratio, 6)?;
    println!("{robot} ∇PO, {worlds} worlds, {speedup:.3}×");
    Ok(())
}

#[derive(Deserialize)]
struct Pass {
    wall_seconds: f64,
    stage_seconds: Vec<f64>,
}

#[derive(Deserialize)]
struct Measurement {
    stages: Vec<Stage>,
    passes: [Pass; 3],
    median_seconds: f64,
    max_seconds: f64,
}

#[derive(Deserialize)]
struct Stage {
    stage: String,
}

#[derive(Deserialize)]
struct Compilation {
    metric: String,
    cases: BTreeMap<String, Measurement>,
}

fn compilation(text: &str) -> Result<()> {
    let report: Compilation = serde_json::from_str(text)?;
    ensure!(
        report.metric == "Cold Modelica to CUDA source, wall seconds per prepared workload",
        "unexpected compile clock"
    );
    ensure!(report.cases.len() == 13, "incomplete compile table");
    let mut slowest = 0.0_f64;
    let mut worst = 0.0_f64;
    for (name, case) in report.cases {
        let count = case.stages.len();
        ensure!(
            count > 0 && case.stages.iter().all(|s| !s.stage.is_empty()),
            "missing stages for {name}"
        );
        let mut times = [0.; 3];
        for (slot, pass) in times.iter_mut().zip(case.passes) {
            ensure!(
                pass.stage_seconds.len() == count
                    && pass
                        .stage_seconds
                        .iter()
                        .all(|&s| s > 0. && s <= pass.wall_seconds),
                "invalid compile pass for {name}"
            );
            *slot = pass.wall_seconds;
        }
        // Stages run concurrently. Only wall time measures the full prepared workload.
        times.sort_by(f64::total_cmp);
        ensure!(
            times[1] == case.median_seconds && times[2] == case.max_seconds,
            "inconsistent compile summary for {name}"
        );
        slowest = slowest.max(times[1]);
        worst = worst.max(times[2]);
    }
    ensure!(
        worst < 10.,
        "archived CUDA source generation exceeded budget"
    );
    println!(
        "Cold CUDA source generation across 13 workloads, largest median {slowest:.3}s, max {worst:.3}s"
    );
    Ok(())
}

pub(super) fn verify(root: &Path) -> Result<()> {
    println!("Archived RTX 3090 runs. Ratios divide Rumoca throughput by the reference.");
    println!(
        "Carry used one seed and different reset distributions. Fresh runs match reset sampling."
    );
    let benchmark = root.join("examples/benchmarks/robot-training");
    let history = benchmark.join("data/rtx3090");
    let mut hash = Sha256::new();
    for (task, worlds, span) in [
        ("g1-ppo", 4096, 144),
        ("agibot", 8192, 48),
        ("microduck", 8192, 6),
    ] {
        ppo(&benchmark.join("data"), task, worlds, span, &mut hash)
            .with_context(|| format!("{task} PPO"))?;
    }
    // Reference first, Rumoca second. The carry checkpoints and full training
    // timers have separate clocks, including at the final update.
    carry(
        &history,
        "g1",
        2048,
        "1.895283",
        [255, 256],
        [Some("400 at 548.6s"), Some("400 at 288.3s")],
        &mut hash,
    )?;
    carry(
        &history,
        "agibot",
        2560,
        "2.024535",
        [42, 107],
        [None, None],
        &mut hash,
    )?;
    ensure!(
        format!("{:x}", hash.finalize()) == SAMPLE_DIGEST,
        "archived samples or checkpoints changed"
    );
    compilation(&read(&history.join("compile.json"))?)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn archived_tables_recompute() -> Result<()> {
        verify(&Path::new(env!("CARGO_MANIFEST_DIR")).join("../.."))
    }

    #[test]
    fn a_duplicate_cannot_fill_a_missing_repeat() -> Result<()> {
        let row = "J\t1\t101\t0\t0\tnabla\t1\t6\t144\t0.2\th";
        let duplicate = format!("header\n{row}\n{row}");
        assert!(
            collect(&duplicate, "g1-ppo", 144)
                .unwrap_err()
                .to_string()
                .contains("duplicate")
        );
        assert!(median(&[0., 3., 1., 7., 2.]).is_err());
        assert_eq!(median(&[5., 9., 1., 7., 2.])?, 5.);
        Ok(())
    }
}
