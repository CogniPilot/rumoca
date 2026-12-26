// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Calibrate a native free-flight kernel before collecting paired samples.

use super::{Benchmark, hash};
use crate::benchmark_cmd::microduck_speed::median;
use anyhow::{Context, Result, ensure};
use std::{
    collections::BTreeSet,
    fs,
    path::{Path, PathBuf},
};

#[derive(Clone, Copy)]
pub(super) enum Bound {
    Default,
    ThreadsOnly,
    Minimum(u32),
}

impl Bound {
    pub(super) fn label(self) -> String {
        match self {
            Self::Default => "default".into(),
            Self::ThreadsOnly => "threads-only".into(),
            Self::Minimum(blocks) => blocks.to_string(),
        }
    }
}

struct Candidate {
    cubin: PathBuf,
    label: String,
    resources: String,
    micros: f64,
}

fn calibration_time(times: &str) -> Result<f64> {
    let samples = times
        .lines()
        .enumerate()
        .map(|(index, line)| -> Result<f64> {
            let (trial, sample) = line.split_once('\t').context("missing calibration time")?;
            ensure!(trial.parse::<usize>()? == index, "unexpected trial number");
            Ok(sample.parse()?)
        })
        .collect::<Result<Vec<_>>>()?;
    ensure!(samples.len() == 10, "expected ten calibration samples");
    median(samples)
}

fn measure(
    bench: &Benchmark,
    build: &Path,
    dir: &Path,
    model: &str,
    worlds: usize,
    bound: Bound,
) -> Result<(Candidate, Vec<u32>)> {
    let label = bound.label();
    let cubin = if matches!(bound, Bound::Default) {
        build.join("model.cubin")
    } else {
        let artifact = format!("model-{label}.cubin");
        if !build.join(&artifact).is_file() {
            bench.compile_variant(build, model, &artifact, bound)?;
        }
        build.join(artifact)
    };
    let run = dir.join(format!("launch-{label}"));
    fs::create_dir(&run)?;
    fs::hard_link(&cubin, run.join("model.cubin"))?;
    // replay rejects a single changed bit in any archived frame before selection.
    bench.replay(
        &run,
        model,
        "calibration",
        true,
        Some((worlds, "--calibrate-launch")),
    )?;
    let micros = calibration_time(&fs::read_to_string(run.join("calibration.tsv"))?)?;
    let report = fs::read_to_string(run.join("calibration.bounds"))?;
    let mut lines = report.lines();
    let resources = lines.next().context("missing kernel resources")?.to_owned();
    let proposed = lines.map(str::parse).collect::<Result<Vec<u32>, _>>()?;
    Ok((
        Candidate {
            cubin,
            label,
            resources,
            micros,
        },
        proposed,
    ))
}

pub(super) fn select(
    bench: &Benchmark,
    build: &Path,
    dir: &Path,
    model: &str,
    worlds: usize,
) -> Result<PathBuf> {
    // Declaring the exact block size can alter register use even when the
    // unrestricted kernel already reaches maximum occupancy.
    let mut candidates = Vec::new();
    let mut bounds = BTreeSet::new();
    for control in [Bound::Default, Bound::ThreadsOnly] {
        let (candidate, proposed) = measure(bench, build, dir, model, worlds, control)?;
        candidates.push(candidate);
        bounds.extend(proposed);
    }
    for blocks in bounds {
        let (candidate, _) = measure(bench, build, dir, model, worlds, Bound::Minimum(blocks))?;
        candidates.push(candidate);
    }
    // The default is first, so it wins ties. Paired timings never enter this decision.
    let winner = candidates
        .iter()
        .min_by(|a, b| a.micros.total_cmp(&b.micros))
        .context("missing launch baseline")?;
    let mut report = String::from(
        "worlds\tlaunch_bound\tregisters_per_thread\tstatic_shared_bytes\tlocal_bytes_per_thread\tresident_blocks_per_sm\tcalibration_us_per_tick\tselected\tcubin_sha256\n",
    );
    for variant in &candidates {
        report.push_str(&format!(
            "{worlds}\t{}\t{}\t{:.6}\t{}\t{}\n",
            variant.label,
            variant.resources,
            variant.micros,
            variant.label == winner.label,
            hash(&variant.cubin)?,
        ));
    }
    fs::write(dir.join("launch-bounds.tsv"), &report)?;
    print!("{report}");
    Ok(winner.cubin.clone())
}

#[cfg(test)]
mod tests {
    use super::calibration_time;

    #[test]
    fn rank_only_complete_independent_calibrations() {
        let samples = (0..10)
            .map(|i| format!("{i}\t{}\n", i + 1))
            .collect::<String>();
        assert_eq!(calibration_time(&samples).unwrap(), 5.5);
        assert!(calibration_time(&samples[4..]).is_err());
        assert!(calibration_time(&samples.replace("9\t10", "9\tNaN")).is_err());
        assert!(calibration_time(&samples.replace("9\t10", "9\t10\t9")).is_err());
    }
}
