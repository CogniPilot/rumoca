// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Sum the kernels for each decision before comparing whole-sequence times.
//! Reverse kernels assign one block per world. A preceding map may pack worlds.

use super::device_events;
use anyhow::{Context, Result, ensure};
use std::{
    collections::{BTreeMap, BTreeSet},
    fs,
    num::NonZeroU32,
    path::{Path, PathBuf},
};

#[derive(clap::Args, Debug)]
pub(super) struct Args {
    /// Number of independently simulated systems in the grid.
    #[arg(long)]
    worlds: NonZeroU32,
    /// Number of physics ticks per decision.
    #[arg(long)]
    ticks: NonZeroU32,
    /// Number of warmup decisions to check and then discard.
    #[arg(long, default_value_t = 0)]
    warmup: u32,
    /// Exact number of post-warmup decisions in each trace.
    #[arg(long)]
    samples: NonZeroU32,
    /// Kernel immediately preceding each reverse sequence. Excluded from the sum.
    #[arg(long)]
    boundary: String,
    /// Independent worlds processed by each boundary block. The timed kernels still own one world each.
    #[arg(long, default_value = "1")]
    boundary_worlds_per_block: NonZeroU32,
    /// Ordered kernel names per split tick, separated by commas.
    #[arg(long, value_delimiter = ',', required = true)]
    split: Vec<String>,
    /// Kernel covering a joined span of ticks.
    #[arg(long)]
    joined: String,
    /// Repeat for each uniform schedule. Zero means split.
    #[arg(long, num_args=2, required=true, value_names=["SPAN","SQLITE"])]
    trace: Vec<PathBuf>,
    /// Compare with per-invocation times from this deployment's pullback table.
    #[arg(long)]
    deployment: Option<PathBuf>,
    #[arg(long, default_value = "sqlite3")]
    sqlite: PathBuf,
}

impl Args {
    fn query(&self) -> Result<String> {
        let mut symbols = BTreeSet::new();
        for name in self.split.iter().chain([&self.boundary, &self.joined]) {
            ensure!(
                !name.is_empty()
                    && name.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'_')
                    && symbols.insert(format!("'{name}'")),
                "expected distinct CUDA kernel names"
            );
        }
        let filter = symbols.into_iter().collect::<Vec<_>>().join(",");
        Ok(format!(
            "SELECT g.uuid, k.globalPid || '/' || k.contextId || '/' || k.streamId,
             k.gridX,k.gridY,k.gridZ,k.start,k.end,s.value
             FROM CUPTI_ACTIVITY_KIND_KERNEL k
             JOIN StringIds s ON s.id=k.shortName
             JOIN TARGET_INFO_GPU g ON g.id=k.deviceId
             WHERE s.value IN ({filter}) ORDER BY k.start"
        ))
    }

    fn invocations(&self, span: u32) -> Result<u32> {
        let width = span.max(1);
        ensure!(
            self.ticks.get().is_multiple_of(width),
            "a uniform trace must cover a whole number of spans"
        );
        Ok(self.ticks.get() / width)
    }
}

fn prices(path: &Path, worlds: u32) -> Result<BTreeMap<u32, u32>> {
    #[derive(serde::Deserialize)]
    struct Timing {
        worlds: NonZeroU32,
        span: u32,
        duration_ns: NonZeroU32,
    }
    let raw: toml::Table = toml::from_str(&fs::read_to_string(path)?)?;
    let rows: Vec<Timing> = raw
        .get("cuda_maps")
        .and_then(|t| t.get("pullback"))
        .and_then(|t| t.get("timings"))
        .context("missing cuda_maps.pullback.timings")?
        .clone()
        .try_into()?;
    let mut prices = BTreeMap::new();
    for row in rows.into_iter().filter(|row| row.worlds.get() == worlds) {
        ensure!(
            prices.insert(row.span, row.duration_ns.get()).is_none(),
            "duplicate timing at this batch size"
        );
    }
    ensure!(
        prices.contains_key(&0),
        "no split timing at {worlds} worlds"
    );
    Ok(prices)
}

#[derive(Default)]
struct Origin<'a> {
    device: Option<&'a str>,
    stream: Option<&'a str>,
    start: u64,
    end: u64,
    max_overlap: u64,
}

impl<'a> Origin<'a> {
    fn event(&mut self, line: &'a str, blocks: u32) -> Result<(&'a str, u64)> {
        let mut fields = line.split('\t');
        let [
            Some(gpu),
            Some(stream),
            Some(x),
            Some("1"),
            Some("1"),
            Some(start),
            Some(end),
            Some(symbol),
            None,
        ] = std::array::from_fn(|_| fields.next())
        else {
            anyhow::bail!("expected a one-dimensional device launch");
        };
        ensure!(
            !gpu.is_empty() && *self.device.get_or_insert(gpu) == gpu,
            "ambiguous device"
        );
        ensure!(
            *self.stream.get_or_insert(stream) == stream,
            "expected one process, context and stream"
        );
        ensure!(x.parse::<u32>()? == blocks, "wrong grid size");
        let start = start.parse::<u64>()?;
        let end = end.parse::<u64>()?;
        // Adjacent kernels on a single stream can have slightly overlapping
        // profiler timestamps. Keep the sum of kernel durations and expose
        // the largest overlap so the trace can be inspected.
        ensure!(
            end > start && (self.end == 0 || (start > self.start && end > self.end)),
            "invalid or out-of-order launches"
        );
        self.max_overlap = self.max_overlap.max(self.end.saturating_sub(start));
        self.start = start;
        self.end = end;
        Ok((symbol, end - start))
    }
}

fn samples<'a>(args: &Args, raw: &'a str, span: u32) -> Result<(&'a str, Vec<u64>, u64)> {
    let invocations = args.invocations(span)?;
    let kernels = if span == 0 {
        &args.split[..]
    } else {
        std::slice::from_ref(&args.joined)
    };
    let mut origin = Origin::default();
    let mut lines = raw.lines();
    let mut results = Vec::new();
    let decisions = args
        .warmup
        .checked_add(args.samples.get())
        .context("decision count overflow")?;
    for i in 0..decisions {
        let mut next = |expected: &str| -> Result<u64> {
            let line = lines.next().context("incomplete trace")?;
            let blocks = if expected == args.boundary {
                args.worlds
                    .get()
                    .div_ceil(args.boundary_worlds_per_block.get())
            } else {
                args.worlds.get()
            };
            let (symbol, dt) = origin.event(line, blocks)?;
            ensure!(
                symbol == expected,
                "decision {i} expected {expected}, got {symbol}"
            );
            Ok(dt)
        };
        next(&args.boundary)?;
        let mut ns = 0_u64;
        for _ in 0..invocations {
            for symbol in kernels {
                ns = ns.checked_add(next(symbol)?).context("duration overflow")?;
            }
        }
        if i >= args.warmup {
            results.push(ns);
        }
    }
    ensure!(
        lines.next().is_none(),
        "extra launches after the last decision"
    );
    Ok((
        origin.device.context("empty trace")?,
        results,
        origin.max_overlap,
    ))
}

fn median(sorted: &[u64]) -> f64 {
    let mid = sorted.len() / 2;
    (sorted[mid] as f64 + sorted[(sorted.len() - 1) / 2] as f64) * 0.5
}

fn row(args: &Args, span: u32, mut times: Vec<u64>, price: Option<u32>) -> Result<String> {
    times.sort_unstable();
    let n = times.len();
    let mid = median(&times);
    let p95 = times[(n * 95).div_ceil(100) - 1];
    let count = args.invocations(span)?;
    let per_call = (mid / f64::from(count)).round() as u64;
    let prediction = if let Some(unit) = price {
        let total = u64::from(count) * u64::from(unit);
        let error = 100.0 * (total as f64 / mid - 1.);
        format!("{total}\t{error:.3}")
    } else {
        String::from("\t")
    };
    Ok(format!(
        "{}\t{span}\t{n}\t{mid:.1}\t{p95}\t{per_call}\t{prediction}",
        args.worlds
    ))
}

pub(super) fn run(args: &Args) -> Result<()> {
    let query = args.query()?;
    let prices = args
        .deployment
        .as_deref()
        .map(|path| prices(path, args.worlds.get()))
        .transpose()?;
    let mut rows = BTreeMap::new();
    let mut gpu = None;
    for trace in args.trace.as_chunks::<2>().0 {
        let span = trace[0].to_str().context("invalid span")?.parse::<u32>()?;
        let path = &trace[1];
        let raw = device_events(&args.sqlite, path, &query)?;
        let (id, times, overlap) =
            samples(args, &raw, span).with_context(|| format!("reading {}", path.display()))?;
        ensure!(
            gpu.get_or_insert_with(|| id.to_string()) == id,
            "different GPUs across traces"
        );
        let price = prices
            .as_ref()
            .map(|p| p.get(&span).copied().context("missing timing at this span"))
            .transpose()?;
        let result = row(args, span, times, price)?;
        ensure!(
            rows.insert(span, format!("{result}\t{overlap}")).is_none(),
            "duplicate span"
        );
    }
    println!(
        "worlds\tspan\tsamples\tmedian_ns\tp95_ns\tper_invocation_ns\tpredicted_ns\terror_pct\tmax_overlap_ns"
    );
    for result in rows.values() {
        println!("{result}");
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::{Args, row, samples};
    use clap::Parser;

    #[derive(Parser)]
    struct Tool {
        #[command(flatten)]
        args: Args,
    }
    fn arguments() -> Args {
        Tool::parse_from([
            "test",
            "--worlds",
            "4",
            "--ticks",
            "2",
            "--boundary",
            "B",
            "--joined",
            "J",
            "--split",
            "D,G",
            "--warmup",
            "1",
            "--samples",
            "2",
            "--trace",
            "0",
            "a",
            "--trace",
            "2",
            "b",
        ])
        .args
    }

    fn events(symbols: &str) -> String {
        let mut start = 0;
        symbols
            .chars()
            .enumerate()
            .map(|(i, symbol)| {
                let end = start + i + 1;
                let line = format!("gpu\tpid/1/1\t4\t1\t1\t{start}\t{end}\t{symbol}\n");
                start = end + 8;
                line
            })
            .collect()
    }

    #[test]
    fn sum_each_decision_before_taking_the_median() {
        let args = arguments();
        assert_eq!(args.trace.len(), 4);
        let split = events("BDGDGBDGDGBDGDG");
        let (_, times, overlap) = samples(&args, &split, 0).unwrap();
        assert_eq!(overlap, 0);
        let near = split.replacen("\t0\t1\tB", "\t0\t10\tB", 1);
        let (_, still, overlap) = samples(&args, &near, 0).unwrap();
        assert_eq!(overlap, 1);
        assert_eq!(still, times);
        assert_eq!(times, [34, 54]);
        assert_eq!(
            row(&args, 0, times, Some(11)).unwrap(),
            "4\t0\t2\t44.0\t54\t22\t22\t-50.000"
        );
        assert_eq!(samples(&args, &events("BJBJBJ"), 2).unwrap().1, [4, 6]);
        assert_eq!(samples(&args, &events("BJJBJJBJJ"), 1).unwrap().1, [11, 17]);
    }

    #[test]
    fn packed_boundary_does_not_change_the_reverse_grid() {
        let mut args = arguments();
        args.boundary_worlds_per_block = 3.try_into().unwrap();
        let packed = events("BJBJBJ")
            .lines()
            .map(|line| {
                if line.ends_with('B') {
                    line.replace("\t4\t1\t1\t", "\t2\t1\t1\t")
                } else {
                    line.to_owned()
                }
            })
            .collect::<Vec<_>>()
            .join("\n");
        assert_eq!(samples(&args, &packed, 2).unwrap().1, [4, 6]);
        assert!(samples(&args, &packed.replace("\t4\t1\t1\t", "\t2\t1\t1\t"), 2).is_err());
        assert!(samples(&args, &events("BJBJBJ"), 2).is_err());
    }

    #[test]
    fn reject_incomplete_wrong_or_interleaved_measurements() {
        let mut args = arguments();
        let valid = events("BJBJBJ");
        for invalid in [
            events("BJBJB"),
            events("BJBBBB"),
            events("BJBJBJBJ"),
            valid.replacen("gpu", "other", 1),
            valid.replacen("pid/1/1", "pid/1/2", 1),
            valid.replacen("\t4\t", "\t8\t", 1),
            valid.replacen("\t0\t1\tB", "\t0\t12\tB", 1),
        ] {
            assert!(samples(&args, &invalid, 2).is_err());
        }
        assert!(args.invocations(3).is_err());
        args.joined = String::from("D");
        assert!(args.query().is_err());
        args.joined = String::from("bad'");
        assert!(args.query().is_err());
    }
}
