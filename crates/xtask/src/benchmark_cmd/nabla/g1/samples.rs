// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! A G1 forward pair has two independent process blocks in opposite orders.
//! Only the timed final-state entry supplies the native throughput samples.

mod acquire;

use super::{Capture, inspect, matched};
use crate::benchmark_cmd::training_samples::{append, number, record};
use anyhow::{Context, Result, ensure};
use std::{
    collections::BTreeMap,
    fmt::Write,
    fs,
    path::{Path, PathBuf},
};

#[derive(clap::Args, Clone, Debug, Eq, PartialEq)]
pub(crate) struct Args {
    /// Directory holding block-1 and block-2, or a fresh directory for acquire.
    directory: PathBuf,
    #[arg(long, value_parser = super::super::g1_width)]
    worlds: u32,
    /// Write all five retained samples for each engine, case and order.
    #[arg(long)]
    output: Option<PathBuf>,
    #[command(subcommand)]
    operation: Option<Operation>,
}

#[derive(clap::Subcommand, Clone, Debug, Eq, PartialEq)]
enum Operation {
    /// Perform both orders in new processes before reducing them.
    Acquire(acquire::Acquire),
}

#[derive(Debug)]
struct Samples {
    calls: u64,
    warm_calls: u64,
    warm: f64,
    seconds: Vec<f64>,
}

impl Samples {
    fn new(calls: u64, warm_calls: u64, warm: f64) -> Result<Self> {
        ensure!(
            (1..=200).contains(&calls) && warm_calls >= 5 && warm.is_finite() && warm >= 1.,
            "invalid G1 batching or warmup"
        );
        // The paper timer rounds the reported warmup time to milliseconds.
        let batch = |delta: f64| {
            (0.25 * warm_calls as f64 / (warm + delta))
                .round_ties_even()
                .clamp(1., 200.) as u64
        };
        ensure!(
            (batch(0.0005)..=batch(-0.0005)).contains(&calls),
            "wrong G1 batch size"
        );
        Ok(Self {
            calls,
            warm_calls,
            warm,
            seconds: Vec::new(),
        })
    }

    fn add(&mut self, i: u64, seconds: f64, config: Self) -> Result<()> {
        ensure!(
            (self.calls, self.warm_calls, self.warm)
                == (config.calls, config.warm_calls, config.warm),
            "G1 sample protocol changed mid-block"
        );
        append(&mut self.seconds, i, seconds)
    }

    fn median(&self) -> Result<f64> {
        ensure!(self.seconds.len() == 5, "expected five retained G1 samples");
        let mut times = self.seconds.clone();
        times.sort_by(f64::total_cmp);
        Ok(times[2])
    }

    fn write(&self, out: &mut String, label: &str, engine: &str) -> Result<()> {
        for (i, t) in self.seconds.iter().enumerate() {
            writeln!(
                out,
                "{label}\t{engine}\t{}\t{t}\t{}\t{}\t{}",
                i + 1,
                self.calls,
                self.warm_calls,
                self.warm
            )?;
        }
        Ok(())
    }
}

fn nabla_rounds(dir: &Path) -> Result<Samples> {
    let timing = fs::read_to_string(dir.join("timing.tsv"))?;
    let mut rows = timing.lines();
    ensure!(
        rows.next() == Some("round\tseconds_per_call\tcalls_per_round\twarmup_calls\twarmup_s"),
        "invalid G1 timings"
    );
    let mut samples = None;
    for row in rows {
        let v: Vec<_> = row.split('\t').collect();
        ensure!(v.len() == 5, "incomplete G1 timing row");
        let cfg = || Samples::new(v[2].parse()?, v[3].parse()?, v[4].parse()?);
        samples
            .get_or_insert(cfg()?)
            .add(v[0].parse()?, v[1].parse()?, cfg()?)?;
    }
    let data = samples.context("empty G1 timings")?;
    let bytes: Vec<_> = data.seconds.iter().flat_map(|t| t.to_le_bytes()).collect();
    ensure!(
        bytes == fs::read(dir.join("rounds.bin"))?,
        "G1 round entries differ from binary"
    );
    Ok(data)
}

fn rumoca_rounds(
    log: &str,
    cases: [&'static str; 3],
    worlds: u32,
) -> Result<BTreeMap<String, Samples>> {
    let mut samples = BTreeMap::new();
    for row in log.lines().filter(|s| s.starts_with("g1_sample_v1 ")) {
        let values = record(row)?;
        let case = *values.get("case").context("missing case")?;
        ensure!(
            values.get("engine") == Some(&"rumoca")
                && cases.contains(&case)
                && number(&values, "worlds")? == u64::from(worlds),
            "wrong G1 workload"
        );
        let cfg = || {
            Samples::new(
                number(&values, "calls_per_round")?,
                number(&values, "warmup_calls")?,
                values
                    .get("warmup_s")
                    .context("missing warmup duration")?
                    .parse()?,
            )
        };
        let seconds = values
            .get("seconds_per_call")
            .context("missing G1 duration")?
            .parse()?;
        samples.entry(case.to_owned()).or_insert(cfg()?).add(
            number(&values, "round")?,
            seconds,
            cfg()?,
        )?;
    }
    ensure!(samples.len() == 3, "incomplete G1 cases");
    Ok(samples)
}

fn order(tsv: &str, first: bool, previous: u128) -> Result<u128> {
    let mut rows = tsv.lines();
    ensure!(
        rows.next() == Some("arm\tstart_ns\tend_ns\texit"),
        "invalid order header"
    );
    let sequence = if first {
        ["nabla", "rumoca"]
    } else {
        ["rumoca", "nabla"]
    };
    let mut end = previous;
    for arm in sequence {
        let parts: Vec<_> = rows.next().context("missing arm")?.split('\t').collect();
        ensure!(
            parts.len() == 4 && parts[0] == arm && parts[3] == "0",
            "missing, failed or out-of-order G1 arm"
        );
        let start = parts[1].parse::<u128>()?;
        ensure!(start >= end && start > 0, "overlapping G1 processes");
        end = parts[2].parse()?;
        ensure!(end > start, "invalid G1 acquisition clock");
    }
    ensure!(rows.next().is_none(), "unexpected extra process");
    Ok(end)
}

fn unique<'a>(log: &'a str, prefix: &str) -> Result<&'a str> {
    let mut rows = log.lines().filter_map(|s| s.strip_prefix(prefix));
    let value = rows.next().with_context(|| format!("missing {prefix}"))?;
    ensure!(rows.next().is_none(), "duplicate {prefix}");
    Ok(value)
}

fn binary(log: &str, name: &str) -> Result<String> {
    let digest = unique(log, &format!("G1 {name} cubin SHA-256 "))?;
    ensure!(
        digest.len() == 64 && digest.bytes().all(|b| b.is_ascii_hexdigit()),
        "invalid cubin hash"
    );
    Ok(digest.to_owned())
}

fn validate_state(dir: &Path, case: &str, worlds: u32) -> Result<()> {
    let nabla = dir.join("nabla").join(case);
    let rumoca = dir.join("rumoca").join(case);
    let reference = fs::read(nabla.join("ticks.bin"))?;
    let trace = fs::read(rumoca.join("ticks.bin"))?;
    let control = fs::read(rumoca.join("control.bin"))?;
    let mut finals = Vec::new();
    for (key, n) in [("next_q", 36), ("next_v", 35), ("next_w", 35), ("info", 4)] {
        finals.push((fs::read(nabla.join(format!("{key}.bin")))?, n * 4));
    }
    check_words(&reference, &trace, &control, &finals, worlds as usize)
}

fn check_words(
    reference: &[u8],
    trace: &[u8],
    control: &[u8],
    finals: &[(Vec<u8>, usize)],
    worlds: usize,
) -> Result<()> {
    const TICK: usize = 110 * 4;
    const STATE: usize = 109 * 4;
    ensure!(
        trace == reference && trace.len() == worlds * 4 * TICK && control.len() == worlds * STATE,
        "G1 diagnostic replay or shape mismatch"
    );
    ensure!(
        trace
            .as_chunks::<4>()
            .0
            .iter()
            .all(|&x| f32::from_le_bytes(x).is_finite()),
        "non-finite G1 state"
    );
    ensure!(
        finals.len() == 4
            && finals.iter().map(|f| f.1).sum::<usize>() == TICK
            && finals
                .iter()
                .all(|(bytes, n)| *n > 0 && bytes.len() == n * worlds),
        "incomplete G1 reference"
    );
    for (w, output) in control.as_chunks::<STATE>().0.iter().enumerate() {
        let start = (w * 4 + 3) * TICK;
        ensure!(
            &trace[start..start + STATE] == output,
            "timed G1 state disagrees with trajectory in world {w}"
        );
        let mut offset = 0;
        for (bytes, n) in finals {
            let part = &bytes[w * n..(w + 1) * n];
            let take = (*n).min(STATE - offset);
            ensure!(
                part[..take] == output[offset..offset + take]
                    && part[take..].iter().all(|&b| b == 0),
                "Nabla final output or support status disagrees in world {w}"
            );
            offset += take;
        }
    }
    Ok(())
}

struct Block {
    capture: Capture,
    end_ns: u128,
    binaries: [String; 2],
    ratios: [f64; 3],
}

fn reduce(dir: &Path, worlds: u32, prior: Option<&Block>, out: &mut String) -> Result<Block> {
    let block = if prior.is_none() { 1 } else { 2 };
    let dir = dir.join(format!("block-{block}"));
    let end_ns = order(
        &fs::read_to_string(dir.join("order.tsv"))?,
        block == 1,
        prior.map_or(0, |b| b.end_ns),
    )?;
    let capture = inspect(&dir.join("nabla"), worlds, false)?;
    let log = fs::read_to_string(dir.join("rumoca.log"))?;
    let device = unique(&log, "G1 GPU 0: ")?;
    ensure!(
        device == unique(&fs::read_to_string(dir.join("nabla.log"))?, "G1 GPU 0: ")?
            && capture
                .meta
                .get("device_sha256")
                .is_some_and(|h| device.ends_with(h)),
        "G1 device changed"
    );
    let binaries = [binary(&log, "native")?, binary(&log, "diagnostic")?];
    if let Some(b) = prior {
        matched(&b.capture, &capture)?;
        ensure!(
            b.binaries == binaries && b.capture.meta == capture.meta,
            "different compilation, device or reference settings between orders"
        );
    }
    let samples = rumoca_rounds(&log, capture.cases, worlds)?;
    let mut ratios = [0.; 3];
    for (index, case) in capture.cases.iter().enumerate() {
        validate_state(&dir, case, worlds).with_context(|| format!("block {block} {case}"))?;
        ensure!(log.lines().any(|s|s==format!("{case} Rumoca vs NablaEngine all ticks and final pass=true")),
            "missing G1 parity result for {case}");
        let left = nabla_rounds(&dir.join("nabla").join(case))?;
        let right = &samples[*case];
        ratios[index] = left.median()? / right.median()?;
        let label = format!("{worlds}\t{case}\t{block}");
        left.write(out, &label, "nabla")?;
        right.write(out, &label, "rumoca")?;
        println!(
            "G1 block {block} {case} Nabla {:.2} Rumoca {:.2} control steps/s",
            f64::from(worlds) / left.median()?,
            f64::from(worlds) / right.median()?
        );
    }
    Ok(Block {
        capture,
        end_ns,
        binaries,
        ratios,
    })
}

pub(crate) fn run(root: &Path, args: &Args) -> Result<()> {
    if let Some(Operation::Acquire(setup)) = &args.operation {
        setup.run(root, args)?;
    }
    let mut out="worlds\tcase\tblock\tengine\tround\tseconds_per_call\tcalls_per_round\twarmup_calls\twarmup_s\n".to_string();
    let a = reduce(&args.directory, args.worlds, None, &mut out)?;
    let b = reduce(&args.directory, args.worlds, Some(&a), &mut out)?;
    for (i, case) in a.capture.cases.iter().enumerate() {
        let x = a.ratios[i];
        let y = b.ratios[i];
        let ratio = (x * y).sqrt();
        println!(
            "{case} Rumoca/Nabla forward {x:.6}× and {y:.6}×, geometric mean {ratio:.6}×, time ratio {:.2}×",
            1. / ratio
        );
    }
    if let Some(path) = &args.output {
        fs::write(path, out)?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_complete_nonoverlapping_pairs_pass() {
        let a = "arm\tstart_ns\tend_ns\texit\nnabla\t1\t3\t0\nrumoca\t4\t5\t0\n";
        assert_eq!(order(a, true, 0).unwrap(), 5);
        assert!(order(a, false, 0).is_err());
        assert!(order(a, true, 2).is_err());
        assert!(order(&a.replace("4\t", "2\t"), true, 0).is_err());
        assert!(order(&a.replace("5\t0", "5\t1"), true, 0).is_err());
    }

    #[test]
    fn validates_warmup_rounds_and_adaptive_batch_size() {
        assert!(Samples::new(1, 4, 2.).is_err());
        assert!(Samples::new(1, 1000, 1.).is_err());
        assert!(Samples::new(1, 5, 0.999).is_err());
        let new = || Samples::new(200, 1000, 1.).unwrap();
        let mut s = new();
        assert!(s.add(1, 1., Samples::new(10, 40, 1.).unwrap()).is_err());
        assert!(s.add(2, 1., new()).is_err());
        assert!(s.median().is_err());
        for i in 1..=5 {
            s.add(i, i as f64, new()).unwrap();
        }
        assert_eq!(s.median().unwrap(), 3.);
    }

    #[test]
    fn rejects_a_changed_intermediate_or_unsupported_final_state() {
        let trace = vec![0; 440 * 4];
        let finals = [36, 35, 35, 4].map(|n| (vec![0; n * 4], n * 4));
        let output = vec![0; 109 * 4];
        check_words(&trace, &trace, &output, &finals, 1).unwrap();
        let mut bad = trace.clone();
        bad[0] = 1;
        assert!(check_words(&trace, &bad, &output, &finals, 1).is_err());
        let mut invalid = finals.clone();
        invalid[3].0[13] = 1;
        assert!(check_words(&trace, &trace, &output, &invalid, 1).is_err());
    }
}
