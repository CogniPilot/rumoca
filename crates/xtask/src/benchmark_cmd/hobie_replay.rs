//! Inspect the retained renderer-free Hobie paired replay and optional shore approach.

use anyhow::{Context, Result, ensure};
use clap::Args as ClapArgs;
use serde::Deserialize;
use serde_json::{Value, json};
use std::{
    collections::BTreeMap,
    fs,
    path::{Path, PathBuf},
};

const TARGET_RATE: f64 = 20.;
const SUSTAINED_SECONDS: f64 = 90.;

#[derive(Clone, Debug, Eq, PartialEq, ClapArgs)]
pub(crate) struct Args {
    /// Raw 90-second renderer-free paired run with the subsequent 12-second profile.
    replay: PathBuf,
    /// Paired 11-second heeled shore replay, using the same model and execution builds.
    #[arg(long)]
    heel: Option<PathBuf>,
    /// Require at least 20 times real time and a matching shore replay.
    #[arg(long)]
    require_target: bool,
}

#[derive(Deserialize)]
struct Pair<T> {
    before: T,
    after: T,
}

#[derive(Deserialize)]
struct Checkpoint {
    t: f64,
    values: Vec<f64>,
}

#[derive(Deserialize)]
struct TimedReplay {
    receipt: Value,
    init: f64,
    duration: f64,
    rate: f64,
    trace: Vec<Checkpoint>,
    windows: Vec<Window>,
    blocks: Vec<Block>,
}

#[derive(Deserialize)]
struct Window {
    t: f64,
    rate: f64,
}

#[derive(Deserialize)]
struct Block {
    duration: f64,
    stepped: usize,
}

#[derive(Deserialize)]
struct Profile {
    trace: Vec<Checkpoint>,
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct Observations {
    time: f64,
    count: usize,
    matching_values: usize,
    errors: BTreeMap<String, [f64; 2]>,
}

#[derive(Deserialize)]
struct SustainedReplay {
    runs: Pair<TimedReplay>,
    profiles: Pair<Profile>,
    probes: Pair<Value>,
    observation: Observations,
}

#[derive(Deserialize)]
struct ShoreReplay {
    receipt: Value,
    trace: Vec<Checkpoint>,
}

pub(crate) fn run(args: &Args) -> Result<()> {
    let replay: SustainedReplay = read(&args.replay)?;
    check_receipts(&replay.runs.before.receipt, &replay.runs.after.receipt)?;
    ensure!(
        replay.probes.before == replay.probes.after
            && replay.probes.before["values"][1] == 2
            && replay.probes.before["failedTime"] == 0.02,
        "clock or rollback probe differs"
    );
    check_trace(
        &replay.runs.before.trace,
        &replay.runs.after.trace,
        450,
        0.,
        0.2,
    )?;
    check_trace(
        &replay.profiles.before.trace,
        &replay.profiles.after.trace,
        60,
        90.,
        0.2,
    )?;
    let observations = &replay.observation;
    ensure!(
        (observations.time - 102.).abs() < 1e-8
            && observations.count >= 70_000
            && observations.count == observations.matching_values
            && observations.errors.is_empty(),
        "final observation inventory differs"
    );
    let before = metrics(&replay.runs.before)?;
    let after = metrics(&replay.runs.after)?;
    let shore = args.heel.as_deref().map(check_shore).transpose()?;
    let meets_target = replay.runs.after.rate >= TARGET_RATE && shore.is_some();
    println!(
        "{}",
        serde_json::to_string_pretty(&json!({
            "before": before, "after": after,
            "relative_change": replay.runs.after.rate/replay.runs.before.rate-1.,
            "exact_checkpoints": replay.runs.after.trace.len()+replay.profiles.after.trace.len(),
            "exact_observations": observations.matching_values,
            "shore": shore, "meets_rate_and_replay_target": meets_target,
        }))?
    );
    ensure!(
        !args.require_target || meets_target,
        "the checked replay has not met the 20× target"
    );
    Ok(())
}

fn read<T: serde::de::DeserializeOwned>(path: &Path) -> Result<T> {
    let content = fs::read_to_string(path).with_context(|| format!("read {}", path.display()))?;
    serde_json::from_str(&content).with_context(|| format!("parse {}", path.display()))
}

fn check_receipts(before: &Value, after: &Value) -> Result<()> {
    ensure!(
        before == after
            && before["engine"] == "wasm_program"
            && before["refusal"].is_null()
            && before["programs"]
                .as_array()
                .is_some_and(|programs| programs
                    .iter()
                    .any(|entry| entry["program"] == "fmi_derivative_operation"
                        && entry["bound"] == true)),
        "direct Wasm execution receipts differ or omit the derivative program"
    );
    Ok(())
}

fn check_trace(
    before: &[Checkpoint],
    after: &[Checkpoint],
    count: usize,
    offset: f64,
    step: f64,
) -> Result<()> {
    ensure!(
        before.len() == count && after.len() == count,
        "unexpected checkpoint count"
    );
    let width = before[0].values.len();
    ensure!(width >= 4, "checkpoint omits state observations");
    for (index, (a, b)) in before.iter().zip(after).enumerate() {
        ensure!(
            (a.t - offset - step * (index + 1) as f64).abs() < 1e-8
                && a.t == b.t
                && a.values.len() == width
                && b.values.len() == width,
            "invalid checkpoint {index}"
        );
        ensure!(
            a.values
                .iter()
                .zip(&b.values)
                .all(|(x, y)| x.is_finite() && x.to_bits() == y.to_bits()),
            "trajectory differs at {} s",
            a.t
        );
    }
    Ok(())
}

fn metrics(run: &TimedReplay) -> Result<Value> {
    ensure!(
        run.windows.len() == 90 && run.blocks.len() == 18,
        "expected a complete 90-second run"
    );
    let mut rates = Vec::new();
    for (index, window) in run.windows.iter().enumerate() {
        ensure!(
            (window.t - (index + 1) as f64).abs() < 1e-8 && positive(window.rate),
            "invalid timing window"
        );
        rates.push(window.rate);
    }
    let mut durations = [0.; 2];
    for (index, block) in run.blocks.iter().enumerate() {
        ensure!(
            block.stepped == (index + 1) * 250 && positive(block.duration),
            "invalid 5-second block"
        );
        durations[index % 2] += block.duration;
    }
    ensure!(
        (durations.iter().sum::<f64>() - run.duration).abs() < 1e-8
            && positive(run.rate)
            && (SUSTAINED_SECONDS / run.duration - run.rate).abs() < 1e-9,
        "inconsistent sustained timing"
    );
    rates.sort_by(f64::total_cmp);
    Ok(
        json!({"rate":run.rate, "slowest_one_second":rates[0], "p05_one_second":rates[4],
        "rate_by_order":[45./durations[0],45./durations[1]], "initialization_s":run.init/1000.}),
    )
}

fn positive(value: f64) -> bool {
    value.is_finite() && value > 0.
}

fn check_shore(path: &Path) -> Result<Value> {
    let pair: Pair<ShoreReplay> = read(path)?;
    check_receipts(&pair.before.receipt, &pair.after.receipt)?;
    let trace = &pair.after.trace;
    check_trace(&pair.before.trace, trace, 550, 0., 0.02)?;
    ensure!(
        trace[0].values.len() >= 7,
        "shore replay omits support forces"
    );
    let index = 5;
    let contact = trace
        .iter()
        .find(|point| point.values[index] > 1.)
        .context("shore replay never contacted sand")?;
    let peak = trace
        .iter()
        .map(|point| point.values[index])
        .fold(0., f64::max);
    let impulse: f64 = trace
        .windows(2)
        .map(|pair| (pair[0].values[index] + pair[1].values[index]) * (pair[1].t - pair[0].t) * 0.5)
        .sum();
    Ok(
        json!({"exact_checkpoints":trace.len(), "first_sand_contact_s":contact.t,
        "peak_sand_force_n":peak, "sand_impulse_ns":impulse}),
    )
}
