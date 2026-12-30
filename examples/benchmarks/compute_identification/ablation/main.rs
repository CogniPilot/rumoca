// SPDX-License-Identifier: Apache-2.0
//! Run the held-out timing comparison without changing placement or a stored profile.
use clap::Parser;
use rumoca_lab::timing::{identification::MapPrior, processor};
use std::{
    collections::BTreeMap,
    fs,
    path::{Path, PathBuf},
};

#[path = "../machine/cache.rs"]
mod cache;
mod profiles;
mod report;
#[path = "../machine/sizes.rs"]
mod sizes;

type Result<T> = std::result::Result<T, Box<dyn std::error::Error>>;
type Rows = BTreeMap<(String, String), [Vec<f64>; 2]>;

#[derive(Parser)]
#[command(about = "Compare timing predictors on whole unseen sizes. No files are written.")]
struct Args {
    /// Read five whitespace-separated columns (route, layout, split, count, ms).
    #[arg(long, conflicts_with = "profile")]
    input: Option<PathBuf>,
    /// Repeat for independent Lab captures. The first provides training sizes.
    #[arg(long)]
    profile: Vec<PathBuf>,
    /// Number of native acquisitions per size when collecting new data.
    #[arg(long, default_value_t = 3, value_parser = clap::value_parser!(u8).range(1..=31))]
    rounds: u8,
    /// Measured private CPU L2 capacity in bytes. Local probes discover this on Linux.
    #[arg(long, value_parser = clap::value_parser!(u64).range(1..))]
    l2_bytes: Option<u64>,
    /// GPU L2 capacity in bytes when the exact device is known.
    #[arg(long, requires_all = ["gpu_resident_lanes","gpu_width"], value_parser = clap::value_parser!(u64).range(1..))]
    gpu_l2_bytes: Option<u64>,
    /// Resident lanes across the device for this kernel and thread count.
    #[arg(long, requires = "gpu_l2_bytes", value_parser = clap::value_parser!(u32).range(1..))]
    gpu_resident_lanes: Option<u32>,
    /// Thread count for which resident lanes were measured.
    #[arg(long, requires = "gpu_l2_bytes", value_parser = clap::value_parser!(u32).range(1..))]
    gpu_width: Option<u32>,
    /// Treat error differences this small, in percentage points, as unresolved.
    #[arg(long, default_value_t = 1.0)]
    tie_pp: f64,
}

impl Args {
    fn facts(&self, route: &str, layout: &str) -> Option<MapPrior> {
        if matches!(route, "native" | "cpu" | "v8") {
            return Some(MapPrior {
                depth: layout.strip_prefix("depth_")?.parse().ok()?,
                l2_bytes: self.l2_bytes?,
                precision: 64,
                resident_lanes: None,
            });
        }
        let rest = layout.strip_prefix(&format!("width_{}_depth_", self.gpu_width?))?;
        (route == "gpu").then_some(MapPrior {
            depth: rest.split('_').next()?.parse().ok()?,
            l2_bytes: self.gpu_l2_bytes?,
            precision: 32,
            resident_lanes: Some(self.gpu_resident_lanes?),
        })
    }
}

fn local_l2() -> Result<u64> {
    let mut values = cache::allowed()?.into_iter().map(cache::detect);
    let first = values.next().ok_or("empty affinity mask")??.l2;
    for value in values {
        if value?.l2 != first {
            return Err("mixed L2 capacities in affinity mask".into());
        }
    }
    Ok(first as u64)
}

fn replay(path: &Path) -> Result<Rows> {
    let mut rows = Rows::new();
    for (i, line) in fs::read_to_string(path)?.lines().enumerate() {
        let fields = line
            .split('#')
            .next()
            .unwrap_or("")
            .split_whitespace()
            .collect::<Vec<_>>();
        if fields.is_empty() {
            continue;
        }
        let &[route, layout, phase, count, time] = fields.as_slice() else {
            return Err(format!("expected five columns at line {}", i + 1).into());
        };
        let split = match phase {
            "train" => 0,
            "test" => 1,
            _ => return Err(format!("invalid split at line {}", i + 1).into()),
        };
        rows.entry((route.into(), layout.into())).or_default()[split]
            .extend([count.parse::<f64>()?, time.parse::<f64>()?]);
    }
    Ok(rows)
}

fn native(rounds: u8) -> Result<Rows> {
    let mut rows = Rows::new();
    for held_out in [false, true] {
        let mut counts = sizes::sizes(5, 16);
        counts.retain(|&n| (sizes::split(n) == sizes::Split::Test) == held_out);
        for round in 0..rounds {
            sizes::mix(&mut counts, 317 + u64::from(round));
            for &n in &counts {
                for depth in [1, 4, 16, 64] {
                    let sample = processor::measure_map(n, depth).ok_or("unsupported map")?;
                    let ms = sample.ns * sample.accesses as f64 / 1e6;
                    let key = ("native".into(), format!("depth_{depth}"));
                    rows.entry(key).or_default()[usize::from(held_out)].extend([n as f64, ms]);
                }
            }
        }
    }
    Ok(rows)
}

fn main() -> Result<()> {
    let mut args = Args::parse();
    if !args.tie_pp.is_finite() || args.tie_pp < 0. {
        return Err("tie threshold must be finite and nonnegative".into());
    }
    let rows = if let Some(path) = &args.input {
        replay(path)?
    } else if !args.profile.is_empty() {
        profiles::read(&args.profile)?
    } else {
        if args.l2_bytes.is_none() {
            match local_l2() {
                Ok(bytes) => args.l2_bytes = Some(bytes),
                Err(e) => eprintln!("Skipping physical CPU prior ({e})"),
            }
        }
        native(args.rounds)?
    };
    report::print(&rows, &args)
}
