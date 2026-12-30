// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Matched crossover blocks. Sample a seed together with both engine orders.
//! In-process timings contribute to medians, never to the replicate count.

use super::{Args as PairArgs, Blocks, Group, blocks, inputs::Health, median};
use crate::benchmark_cmd::gradient_widths::GradientWidths;
use crate::benchmark_cmd::training_drift::replays::{self, Receipt};
use anyhow::{Context, Result, ensure};
use std::{
    collections::{BTreeMap, BTreeSet},
    fmt::Write,
    fs,
    path::{Path, PathBuf},
};

#[derive(clap::Args, Clone, Debug, PartialEq, Eq)]
pub(crate) struct Args {
    /// Robot and workload used throughout the manifest.
    #[arg(value_parser = ["microduck", "agibot"])]
    task: String,
    /// Root with plan.tsv and one directory per SEED/WORLDS pair.
    root: PathBuf,
    /// Warmed samples per engine and order.
    #[arg(long, default_value_t = 5, value_parser = clap::value_parser!(u32).range(5..))]
    samples: u32,
    /// Compare both deterministic reductions. Requires a timed Warp ALL arm (MicroDuck).
    #[arg(long, conflicts_with = "replay_report")]
    deterministic: bool,
    /// Check four recordings under each SEED/WORLDS/replays and save the paired errors.
    #[arg(long)]
    replay_report: Option<PathBuf>,
    /// All durations and available diagnostics before aggregation.
    #[arg(long)]
    sample_report: Option<PathBuf>,
    /// Validate a single seed and its replays before discarding large temporary tensors.
    /// Omit the population estimates. No plan.tsv is read in this mode.
    #[arg(long, value_names = ["SEED", "WORLDS"], num_args = 2, requires_all = ["sample_report", "replay_report"])]
    check_pair: Vec<u32>,
}

impl Args {
    fn pair(&self, seed: u32, worlds: u32) -> PairArgs {
        let dir = self.root.join(seed.to_string()).join(worlds.to_string());
        let mjlab = |name: &str| (self.task == "agibot").then(|| dir.join(name));
        PairArgs {
            log: dir.join("warp-first.log"),
            mjlab: mjlab("warp-first-mjlab.log"),
            worlds,
            samples: self.samples,
            matched: true,
            seed: Some(seed),
            reverse_log: Some(dir.join("rumoca-first.log")),
            reverse_mjlab: mjlab("rumoca-first-mjlab.log"),
        }
    }
}

fn plan(path: &Path) -> Result<BTreeMap<u32, BTreeSet<u32>>> {
    let mut widths = BTreeMap::<u32, BTreeSet<u32>>::new();
    for line in fs::read_to_string(path)?.lines() {
        let mut fields = line.split_ascii_whitespace();
        let seed = fields.next().context("missing seed")?.parse::<u32>()?;
        let n = fields
            .next()
            .context("missing world count")?
            .parse::<u32>()?;
        ensure!(
            fields.next().is_none() && (1..=8192).contains(&n),
            "invalid plan entry {line}"
        );
        ensure!(
            widths.entry(n).or_default().insert(seed),
            "duplicate plan entry {line}"
        );
    }
    let first = widths.values().next().context("empty plan")?;
    ensure!(
        first.len() >= 4 && widths.values().all(|s| s == first),
        "use the same set of at least four distinct seeds at each width"
    );
    Ok(widths)
}

pub(in crate::benchmark_cmd) fn mean(values: &[f64]) -> f64 {
    values.iter().sum::<f64>() / values.len() as f64
}

// A fixed resampling stream keeps the reported percentiles reproducible.
// Draw entire paired log ratios. Reject the modulo tail for arbitrary N.
pub(in crate::benchmark_cmd) fn interval(logs: &[f64]) -> [f64; 2] {
    const DRAWS: usize = 20_000;
    let n = logs.len() as u64;
    let mut stream =
        blake3::Hasher::new_derive_key("Rumoca paired seed resampling v1").finalize_xof();
    let mut select = || loop {
        let mut bytes = [0; 8];
        stream.fill(&mut bytes);
        let word = u64::from_le_bytes(bytes);
        if word >= n.wrapping_neg() % n {
            break logs[(word % n) as usize];
        }
    };
    let mut means = Vec::with_capacity(DRAWS);
    for _ in 0..DRAWS {
        let sum: f64 = (0..n).map(|_| select()).sum();
        means.push(sum / n as f64);
    }
    means.sort_unstable_by(f64::total_cmp);
    [
        means[DRAWS / 40 - 1].exp(),
        means[DRAWS * 39 / 40 - 1].exp(),
    ]
}

#[derive(Debug, PartialEq, Eq)]
struct Configuration {
    device: String,
    submissions: Option<u64>,
    gradient: Option<GradientWidths>,
    assets: BTreeMap<String, String>,
}

impl Configuration {
    fn from_blocks(b: &Blocks) -> Result<Self> {
        let device = b
            .first
            .device
            .clone()
            .filter(|name| !name.is_empty())
            .context("missing reference GPU")?;
        let assets = b
            .inputs
            .iter()
            .filter(|(name, _)| !name.ends_with(".bin"))
            .map(|(name, value)| (name.clone(), value.clone()))
            .collect();
        Ok(Self {
            device,
            submissions: b.submissions,
            gradient: b.first.gradient,
            assets,
        })
    }
}

fn initial_policy(b: &Blocks) -> Result<[String; 2]> {
    if b.task == "agibot" {
        b.first.policy.clone().context("missing initial policy")
    } else {
        Ok([
            b.inputs["policy_weights.bin"].clone(),
            b.inputs["policy_noise.bin"].clone(),
        ])
    }
}

#[derive(Default)]
struct Width {
    deterministic: bool,
    config: Option<Configuration>,
    fingerprints: [BTreeSet<String>; 2],
    raw: BTreeSet<Vec<u64>>,
    rumoca: Vec<f64>,
    warp: Vec<f64>,
    first: Vec<f64>,
    second: Vec<f64>,
    ratios: Vec<f64>,
}

fn midpoint(a: f64, b: f64) -> f64 {
    (a.ln() + b.ln()) * 0.5
}

impl Width {
    fn record(&mut self, b: &Blocks, transitions: f64) -> Result<()> {
        let config = Configuration::from_blocks(b)?;
        ensure!(
            self.config.as_ref().is_none_or(|c| *c == config),
            "device, graph count, learner launches or assets changed"
        );
        self.config = Some(config);
        for (seen, digest) in self.fingerprints.iter_mut().zip(initial_policy(b)?) {
            ensure!(
                seen.insert(digest),
                "same policy or random draws under distinct seeds"
            );
        }
        self.append(
            &b.first,
            b.second.as_ref().context("missing second order")?,
            transitions,
        )
    }

    fn append(&mut self, a: &Group, b: &Group, transitions: f64) -> Result<()> {
        let arms = if self.deterministic {
            [&a.ordered, &a.warp_all, &b.ordered, &b.warp_all]
        } else {
            [&a.native, &a.warp, &b.native, &b.warp]
        };
        for times in arms {
            ensure!(
                !times.is_empty(),
                "missing measurements for selected reduction"
            );
            let values = times.iter().map(|x| x.to_bits()).collect();
            ensure!(self.raw.insert(values), "reused series of timing samples");
        }
        let [native_first, warp_first, native_second, warp_second] =
            arms.map(|times| median(times));
        self.rumoca
            .push(transitions.ln() - midpoint(native_first, native_second));
        self.warp
            .push(transitions.ln() - midpoint(warp_first, warp_second));
        let first = warp_first / native_first;
        let second = warp_second / native_second;
        self.first.push(first.ln());
        self.second.push(second.ln());
        self.ratios.push(midpoint(first, second));
        Ok(())
    }

    fn row(&self, task: &str, worlds: u32, output: &mut String) -> Result<()> {
        let [lo, hi] = interval(&self.ratios);
        let n = self.ratios.len();
        let wins = self.ratios.iter().filter(|x| **x > 0.).count();
        writeln!(
            output,
            "{task}\t{worlds}\t{n}\t{wins}\t{:.4}\t{:.4}\t{:.6}\t{:.6}\t{:.6}\t{lo:.6}\t{hi:.6}",
            mean(&self.rumoca).exp(),
            mean(&self.warp).exp(),
            mean(&self.first).exp(),
            mean(&self.second).exp(),
            mean(&self.ratios).exp()
        )?;
        Ok(())
    }
}

struct Reports {
    errors: String,
    samples: String,
}

impl Reports {
    fn record(&mut self, b: &Blocks, seed: u32, worlds: u32, count: u64) -> Result<()> {
        for (order, group) in [
            ("warp-first", &b.first),
            (
                "rumoca-first",
                b.second.as_ref().context("missing second order")?,
            ),
        ] {
            self.record_order(group, b.task, (seed, worlds), count, order)?;
        }
        Ok(())
    }

    fn record_order(
        &mut self,
        group: &Group,
        task: &str,
        (seed, worlds): (u32, u32),
        count: u64,
        order: &str,
    ) -> Result<()> {
        for (mode, times) in group.measurements(task) {
            let health = group.health.get(mode);
            ensure!(
                match health {
                    Some(rows) => rows.len() == times.len(),
                    None => task == "microduck",
                },
                "incomplete diagnostics for {mode}"
            );
            for (i, seconds) in times.iter().enumerate() {
                write!(
                    self.samples,
                    "{}\t{seed}\t{worlds}\t{order}\t{mode}\t{}\t{count}\t{seconds}\t",
                    task,
                    i + 1
                )?;
                self.record_health(health.map(|rows| &rows[i]))?;
            }
        }
        Ok(())
    }

    fn record_health(&mut self, health: Option<&Health>) -> std::fmt::Result {
        match health {
            Some(row) => writeln!(
                self.samples,
                "{}\t{}\t{}",
                row.reward, row.falls, row.flagged
            ),
            None => writeln!(self.samples, "NA\tNA\tNA"),
        }
    }
}

fn add_seed(
    args: &Args,
    seed: u32,
    worlds: u32,
    series: &mut Width,
    reports: &mut Reports,
) -> Result<()> {
    let b = blocks(&args.pair(seed, worlds))?;
    let count = if b.task == "agibot" { 48 } else { 6 } * u64::from(worlds);
    series.record(&b, count as f64)?;
    if args.sample_report.is_some() {
        reports.record(&b, seed, worlds, count)?;
    }
    if args.replay_report.is_none() {
        return Ok(());
    }
    let dir = args
        .root
        .join(seed.to_string())
        .join(worlds.to_string())
        .join("replays");
    let receipt = if b.task == "agibot" {
        Receipt::Agibot(initial_policy(&b)?)
    } else {
        Receipt::Microduck(&b.inputs)
    };
    replays::append(&mut reports.errors, &dir, seed, worlds, receipt)
}

pub(crate) fn run(args: &Args) -> Result<()> {
    let widths = match args.check_pair.as_slice() {
        [] => plan(&args.root.join("plan.tsv"))?,
        &[seed, worlds @ 1..=8192] => BTreeMap::from([(worlds, BTreeSet::from([seed]))]),
        _ => anyhow::bail!("expected a seed and a width of 1 to 8192"),
    };
    ensure!(
        args.sample_report.is_none() || args.sample_report != args.replay_report,
        "sample and replay reports need distinct files"
    );
    let mut reports = Reports {
        errors: replays::header(),
        samples: "task\tseed\tworlds\torder\tmode\tsample\ttransitions\tseconds\tmean_reward\tfall_resets\tworlds_with_iteration_flags\n".to_owned(),
    };
    let mut output = String::from(
        "task\tworlds\tseeds\trumoca_wins\trumoca_steps_s\twarp_steps_s\twarp_first_ratio\trumoca_first_ratio\tratio\tbootstrap_p025\tbootstrap_p975\n",
    );
    if args.deterministic {
        ensure!(
            args.task == "microduck",
            "no timed deterministic Warp arm in this task"
        );
        output = output.replace("_steps_s", "_deterministic_steps_s");
    }
    let mut devices = BTreeSet::new();
    for (worlds, seeds) in widths {
        let mut series = Width {
            deterministic: args.deterministic,
            ..Width::default()
        };
        for seed in seeds {
            add_seed(args, seed, worlds, &mut series, &mut reports)
                .with_context(|| format!("seed {seed} with {worlds} worlds"))?;
        }
        devices.insert(
            series
                .config
                .as_ref()
                .context("missing configuration")?
                .device
                .clone(),
        );
        if args.check_pair.is_empty() {
            series.row(&args.task, worlds, &mut output)?;
        }
    }
    ensure!(
        devices.len() == 1,
        "reference GPU model changed across widths"
    );
    if let Some(path) = &args.replay_report {
        fs::write(path, reports.errors)?;
    }
    if let Some(path) = &args.sample_report {
        fs::write(path, reports.samples)?;
    }
    if args.check_pair.is_empty() {
        print!("{output}");
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn require_complete_balanced_plan() -> Result<()> {
        let dir = tempfile::tempdir()?;
        let path = dir.path().join("plan.tsv");
        let full = "1 1\n2 1\n3 1\n4 1\n";
        fs::write(&path, full)?;
        assert_eq!(plan(&path)?[&1].len(), 4);
        for bad in ["1 1", "1 4", "1 0", "5 1 extra"] {
            fs::write(&path, format!("{full}{bad}"))?;
            assert!(plan(&path).is_err());
        }
        Ok(())
    }

    fn group(start: f64, scale: f64) -> Group {
        let native = vec![start, start * 0.8, start * 1.25];
        Group {
            warp: native.iter().map(|x| x * scale).collect(),
            native,
            ..Group::default()
        }
    }

    #[test]
    fn raw_samples_keep_acquisition_order_and_missing_fields() -> Result<()> {
        let mut b = Blocks {
            task: "microduck",
            first: group(0.1, 1.5),
            second: Some(group(0.2, 1.5)),
            inputs: BTreeMap::new(),
            submissions: None,
        };
        let mut reports = Reports {
            samples: String::new(),
            errors: String::new(),
        };
        reports.record(&b, 41, 4, 24)?;
        let rows = reports.samples.lines().collect::<Vec<_>>();
        assert_eq!(rows.len(), 12);
        assert_eq!(
            rows[6],
            "microduck\t41\t4\trumoca-first\trumoca_nondeterministic\t1\t24\t0.2\tNA\tNA\tNA"
        );
        b.task = "agibot";
        assert!(reports.record(&b, 41, 4, 192).is_err());
        Ok(())
    }

    #[test]
    fn orders_have_equal_log_weight_regardless_of_latency() -> Result<()> {
        let a = group(0.01, 2.);
        let b = group(1., 0.5);
        let mut series = Width::default();
        series.append(&a, &b, 10.)?;
        assert!(series.ratios[0].abs() < 1e-14);
        assert!((series.rumoca[0].exp() - 100.).abs() < 1e-10);
        assert!(series.append(&b, &a, 10.).is_err());
        Ok(())
    }

    #[test]
    fn deterministic_series_cannot_substitute_the_default_warp_arm() -> Result<()> {
        let mut a = group(0.01, 2.);
        let mut b = group(0.1, 2.);
        let mut series = Width {
            deterministic: true,
            ..Width::default()
        };
        assert!(series.append(&a, &b, 10.).is_err());
        a.ordered = vec![0.2];
        a.warp_all = vec![0.8];
        b.ordered = vec![0.05];
        b.warp_all = vec![0.45];
        series.append(&a, &b, 10.)?;
        assert!((series.ratios[0].exp() - 6.).abs() < 1e-12);
        Ok(())
    }

    #[test]
    fn study_does_not_pool_different_learner_widths_under_one_grid() -> Result<()> {
        let mut b = Blocks {
            task: "microduck",
            first: group(0.1, 1.5),
            second: Some(group(0.2, 1.5)),
            inputs: BTreeMap::new(),
            submissions: Some(60),
        };
        b.first.device = Some("gpu".to_owned());
        b.first.gradient = Some(GradientWidths::recorded(Some("64"), Some("32"))?);
        let first = Configuration::from_blocks(&b)?;
        b.first.gradient = Some(GradientWidths::recorded(Some("64"), Some("64"))?);
        assert!(first != Configuration::from_blocks(&b)?);
        Ok(())
    }

    #[test]
    fn resampling_unit_is_a_whole_seed() {
        assert_eq!(interval(&[0.; 4]), [1., 1.]);
        let positive = [0.01, 0.02, 0.03, 0.04, 0.05];
        let bounds = interval(&positive);
        assert_eq!(bounds, interval(&positive));
        assert!(
            bounds[0] > 1.
                && bounds[0] < mean(&positive).exp()
                && bounds[1] > mean(&positive).exp()
        );
    }
}
