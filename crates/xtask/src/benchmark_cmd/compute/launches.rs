// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Join a hosted runner's admitted partitions to the device measurements.
//! The profiler sees several child processes. A name alone is not a key.

use super::fit;
use crate::run_status;
use anyhow::{Context, Result, ensure};
use std::{
    collections::{BTreeMap, BTreeSet},
    fs::{self, File},
    io::Write,
    num::NonZeroU32,
    path::{Path, PathBuf},
    process::Command,
};

const MODELS: &[(&str, &str)] = &[
    ("InitializeFit", "initialize_fit"),
    ("FitStep", "fit_step"),
    ("PredictStep", "predict_step"),
    ("LaunchContrast", "launch_contrast"),
    ("LaunchCurve", "launch_curve"),
    ("ExplorationRadius", "exploration_radius"),
];

#[derive(clap::Args, Debug)]
pub(super) struct Args {
    /// Rumoca compiler executable.
    compiler: PathBuf,
    /// Fresh directory for the observed times, calibration and proposal.
    output: PathBuf,
    /// Warp scheduler partitions on each SM, from the device architecture.
    #[arg(long)]
    schedulers_per_sm: NonZeroU32,
    /// Runner log from --profile-maps and matching Nsight Systems SQLite export.
    #[arg(long, num_args=2, required=true, value_names=["LOG","SQLITE"])]
    baseline: Vec<PathBuf>,
    /// Repeat for each calibration width.
    #[arg(long, num_args=2, required=true, value_names=["LOG","SQLITE"])]
    probe: Vec<PathBuf>,
    /// Additional widths excluded from fitting and selection.
    #[arg(long, num_args=2, value_names=["LOG","SQLITE"])]
    holdout: Vec<PathBuf>,
    /// Path to the SQLite command line program.
    #[arg(long, default_value = "sqlite3")]
    sqlite: PathBuf,
}

type Key = (u32, String);

fn records(log: &str) -> Result<BTreeMap<Key, String>> {
    let mut maps = BTreeMap::new();
    for line in log.lines().filter(|s| s.starts_with("map_v1\t")) {
        let row: [&str; 16] = line
            .split('\t')
            .collect::<Vec<_>>()
            .try_into()
            .map_err(|_| anyhow::anyhow!("invalid map record"))?;
        let key = (row[15].parse()?, row[2].to_string());
        ensure!(
            !row[2].is_empty()
                && row[2]
                    .bytes()
                    .all(|b| b.is_ascii_alphanumeric() || b == b'_'),
            "invalid kernel name"
        );
        ensure!(
            maps.insert(key, row[1..15].join("\t")).is_none(),
            "ambiguous kernel record"
        );
    }
    ensure!(!maps.is_empty(), "expected a log from --profile-maps");
    Ok(maps)
}

fn timings(sqlite: &Path, path: &Path, maps: &BTreeMap<Key, String>) -> Result<String> {
    let symbols = maps
        .keys()
        .map(|(_, name)| format!("'{name}'"))
        .collect::<BTreeSet<_>>();
    let filter = symbols.into_iter().collect::<Vec<_>>().join(",");
    let query = format!(
        "SELECT p.pid,s.value,g.smMajor,g.smMinor,g.smCount,g.threadsPerWarp,
         g.maxWarpsPerSm,g.maxBlocksPerSm,g.maxRegistersPerSm,g.maxShmemPerSm,
         k.gridX,k.blockX,k.gridY,k.gridZ,k.blockY,k.blockZ,k.dynamicSharedMemory,k.end-k.start
         FROM CUPTI_ACTIVITY_KIND_KERNEL k
         JOIN StringIds s ON s.id=k.shortName
         JOIN PROCESSES p ON p.globalPid=k.globalPid
         JOIN TARGET_INFO_GPU g ON g.id=k.deviceId
         WHERE s.value IN ({filter}) ORDER BY k.start"
    );
    let result = Command::new(sqlite)
        .args(["-batch", "-readonly", "-noheader", "-tabs"])
        .arg(path)
        .arg(query)
        .output()
        .context("starting sqlite3")?;
    ensure!(
        result.status.success(),
        "cannot read GPU events from {}: {}",
        path.display(),
        String::from_utf8_lossy(&result.stderr)
    );
    Ok(String::from_utf8(result.stdout)?)
}

fn join(maps: &BTreeMap<Key, String>, raw: &str, dest: &mut impl Write) -> Result<()> {
    let mut found = BTreeSet::new();
    for event in raw.lines() {
        let row: [&str; 18] = event
            .split('\t')
            .collect::<Vec<_>>()
            .try_into()
            .map_err(|_| anyhow::anyhow!("invalid timing record"))?;
        let key = (row[0].parse()?, row[1].to_string());
        let Some(map) = maps.get(&key) else { continue };
        let manifest: Vec<_> = map.split('\t').collect();
        let threads = manifest[9].parse::<NonZeroU32>()?.get();
        let blocks = manifest[7].parse::<u32>()?.div_ceil(threads);
        ensure!(
            row[2..6] == manifest[3..7]
                && row[10].parse::<u32>()? == blocks
                && row[11].parse::<u32>()? == threads
                && row[12..17] == ["1", "1", "1", "1", "0"],
            "profile and launch disagree for {}",
            key.1
        );
        found.insert(key);
        writeln!(dest, "{map}\t{}\t{}", row[6..10].join("\t"), row[17])?;
    }
    ensure!(
        found.len() == maps.len(),
        "missing CUDA events for one or more admitted maps"
    );
    Ok(())
}

fn extract(args: &Args, paths: &[PathBuf], name: &str) -> Result<()> {
    let mut dest = File::create(args.output.join(format!("{name}.tsv")))?;
    let (pairs, remainder) = paths.as_chunks::<2>();
    ensure!(remainder.is_empty(), "pair each launch log with a trace");
    for pair in pairs {
        let maps = records(&fs::read_to_string(&pair[0])?)?;
        let raw = timings(&args.sqlite, &pair[1], &maps)?;
        join(&maps, &raw, &mut dest).with_context(|| format!("reading {}", pair[0].display()))?;
    }
    Ok(())
}

pub(super) fn run(root: &Path, args: &Args) -> Result<()> {
    ensure!(
        args.baseline.len() == 2,
        "provide a single baseline log and trace"
    );
    fs::create_dir(&args.output).context("expected a fresh output directory")?;
    extract(args, &args.baseline, "baseline")?;
    extract(args, &args.probe, "probe")?;
    extract(args, &args.holdout, "holdout")?;
    fit::stage(root, &args.output, "launches")?;
    fit::compile(&args.compiler, &args.output, MODELS)?;
    run_status(fit::compiler(root, &args.output)?)?;
    let mut run = Command::new(args.output.canonicalize()?.join("estimator"));
    run.current_dir(&args.output)
        .arg(args.schedulers_per_sm.to_string());
    run_status(run)
}

#[cfg(test)]
mod tests {
    use super::*;
    const MAP: &str =
        "map_v1\tdeterministic\tLinear\t16\t8\t6\t82\t32\t48\t32\t32\t30\t0\t0\t32:16\t500";
    const OBSERVATION: &str =
        "500\tLinear\t8\t6\t82\t32\t48\t16\t65536\t102400\t2\t32\t1\t1\t1\t1\t0\t4200";

    #[test]
    fn a_repeated_symbol_in_a_different_process_is_not_a_measurement() -> Result<()> {
        let maps = records(MAP)?;
        let other = OBSERVATION.replace("500", "501");
        let mut output = Vec::new();
        join(&maps, &format!("{other}\n{OBSERVATION}"), &mut output)?;
        assert_eq!(String::from_utf8(output)?.lines().count(), 1);
        assert!(join(&maps, &other, &mut Vec::new()).is_err());
        Ok(())
    }

    #[test]
    fn an_unknown_grid_or_duplicate_is_rejected() -> Result<()> {
        let maps = records(MAP)?;
        for bad in ["3\t32", "2\t64"] {
            assert!(
                join(
                    &maps,
                    &OBSERVATION.replace("2\t32\t1", &format!("{bad}\t1")),
                    &mut Vec::new()
                )
                .is_err()
            );
        }
        assert!(records(&format!("{MAP}\n{MAP}")).is_err());
        assert!(records(&MAP.replace("Linear", "bad'name")).is_err());
        Ok(())
    }
}
