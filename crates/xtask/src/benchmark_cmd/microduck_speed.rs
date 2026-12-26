//! Validate the pinned MicroDuck traces and compare paired step timings.

use anyhow::{Context, Result, ensure};
use clap::{Args as ClapArgs, ValueEnum};
use serde::{Deserialize, Serialize};
use std::{
    collections::BTreeMap,
    fs,
    path::{Path, PathBuf},
};

#[derive(Clone, Copy, Debug, PartialEq, Eq, ValueEnum)]
pub(crate) enum Backend {
    Cpu,
    Gpu,
}

impl Backend {
    fn name(self) -> &'static str {
        match self {
            Self::Cpu => "cpu",
            Self::Gpu => "gpu",
        }
    }
}

#[derive(ClapArgs, Clone, Debug, PartialEq, Eq)]
pub(crate) struct Args {
    backend: Backend,
    directory: PathBuf,
    #[arg(long)]
    baseline: Option<PathBuf>,
}

#[derive(Deserialize, Serialize)]
struct Report {
    backend: String,
    rumoca_over_mujoco: BTreeMap<String, f64>,
    passed: bool,
}

#[derive(Deserialize)]
struct WarpRun {
    njmax: Option<usize>,
    worlds: usize,
    steps: usize,
    contacts: Vec<usize>,
    timings_us: Vec<f64>,
}

fn positive(value: f64) -> Result<f64> {
    ensure!(
        value.is_finite() && value > 0.,
        "invalid timing sample {value}"
    );
    Ok(value)
}

pub(super) fn median(mut values: Vec<f64>) -> Result<f64> {
    ensure!(!values.is_empty(), "no timing samples");
    for &value in &values {
        positive(value)?;
    }
    values.sort_by(f64::total_cmp);
    Ok((values[values.len() / 2] + values[(values.len() - 1) / 2]) * 0.5)
}

fn cpu(directory: &Path) -> Result<BTreeMap<String, f64>> {
    let data: serde_json::Value =
        serde_json::from_slice(&fs::read(directory.join("summary.json"))?)?;
    [
        ("free", "free_motion_same_process_vs_mujoco"),
        ("contact", "same_process_vs_mujoco"),
    ]
    .into_iter()
    .map(|(scene, key)| {
        let sample = &data[key]["cpu"];
        ensure!(
            sample["pairs"].as_u64() == Some(12),
            "{scene}: expected twelve CPU timing pairs"
        );
        let ratio = sample["median_rumoca_over_reference"]
            .as_f64()
            .with_context(|| format!("{scene}: CPU median missing"))?;
        Ok((scene.to_owned(), positive(ratio)?))
    })
    .collect()
}

fn trace(path: &Path) -> Result<Vec<f32>> {
    let bytes = fs::read(path)?;
    ensure!(
        bytes.len() == 1032 * 4,
        "unexpected trajectory size in {}",
        path.display()
    );
    let values: Vec<_> = bytes
        .as_chunks::<4>()
        .0
        .iter()
        .copied()
        .map(f32::from_le_bytes)
        .collect();
    ensure!(
        values.iter().all(|value| value.is_finite()),
        "nonfinite trajectory in {}",
        path.display()
    );
    Ok(values)
}

fn gpu_pair(
    directory: &Path,
    scene: &str,
    attempt: usize,
    worlds: usize,
    column: usize,
    rows: Option<usize>,
) -> Result<(f64, f64)> {
    let prefix = if rows == Some(0) { "warp-zero" } else { "warp" };
    let current = trace(&directory.join(format!("rumoca-{attempt}.f32")))?;
    let reference = trace(&directory.join(format!("{prefix}-{attempt}.f32")))?;
    for (index, (a, b)) in current.into_iter().zip(reference).enumerate() {
        let tolerance = if index % 43 < 22 { 1e-5 } else { 1e-4 };
        ensure!(
            (f64::from(a) - f64::from(b)).abs() <= tolerance,
            "{scene} pair {attempt}: trajectory mismatch at cell {index}: {a} vs {b}"
        );
    }
    let candidate = fs::read_to_string(directory.join(format!("rumoca-{attempt}.tsv")))?;
    let candidate = candidate
        .lines()
        .map(|line| -> Result<f64> {
            Ok(line
                .split_whitespace()
                .nth(column)
                .context("missing Rumoca timing")?
                .parse()?)
        })
        .collect::<Result<Vec<_>>>()?;
    let reference = fs::read_to_string(directory.join(format!("{prefix}-{attempt}.log")))?;
    let reference: WarpRun =
        serde_json::from_str(reference.lines().last().context("missing Warp timing")?)?;
    ensure!(
        reference.worlds == worlds
            && (rows.is_none() || reference.njmax == rows)
            && reference.steps == 24
            && reference.contacts.len() == 24
            && reference.contacts.iter().any(|count| *count > 0) == (scene == "contact"),
        "{scene} pair {attempt}: unexpected reference workload"
    );
    ensure!(
        candidate.len() == 10 && reference.timings_us.len() == 10,
        "{scene} pair {attempt}: expected ten samples from each engine"
    );
    Ok((median(candidate)?, median(reference.timings_us)?))
}

/// This diagnostic deliberately cannot issue a passing free + contact gate.
pub(super) fn free_scaling(directory: &Path, worlds: usize) -> Result<()> {
    let mut report = String::from("worlds\tnjmax\tticks_per_launch\trumoca_us\twarp_us\tspeedup\n");
    for rows in [8, 0] {
        for (column, ticks) in ["24", "4", "1", "selected"].into_iter().enumerate() {
            let mut rumoca = Vec::new();
            let mut warp = Vec::new();
            let mut speedup = Vec::new();
            for attempt in 1..=5 {
                let (us, reference) =
                    gpu_pair(directory, "free", attempt, worlds, column + 1, Some(rows))?;
                rumoca.push(us);
                warp.push(reference);
                speedup.push(positive(reference / us)?);
            }
            report.push_str(&format!(
                "{worlds}\t{rows}\t{ticks}\t{:.3}\t{:.3}\t{:.4}\n",
                median(rumoca)?,
                median(warp)?,
                median(speedup)?
            ));
        }
    }
    print!("{report}");
    fs::write(directory.join("scaling.tsv"), report)?;
    Ok(())
}

fn gpu(directory: &Path) -> Result<BTreeMap<String, f64>> {
    ["free", "contact"]
        .into_iter()
        .map(|scene| {
            let pairs = (1..=5)
                .map(|attempt| {
                    let (us, reference) =
                        gpu_pair(&directory.join(scene), scene, attempt, 1024, 1, None)?;
                    positive(us / reference)
                })
                .collect::<Result<Vec<_>>>()?;
            Ok((scene.to_owned(), median(pairs)?))
        })
        .collect()
}

fn compare_baseline(current: &Report, baseline: &Report) -> Result<()> {
    ensure!(
        current.backend == baseline.backend,
        "MicroDuck baseline backend does not match"
    );
    ensure!(
        current
            .rumoca_over_mujoco
            .keys()
            .eq(baseline.rumoca_over_mujoco.keys()),
        "MicroDuck baseline workload does not match"
    );
    for (case, ratio) in &current.rumoca_over_mujoco {
        let previous = positive(baseline.rumoca_over_mujoco[case])?;
        ensure!(
            *ratio <= previous,
            "{case}: ratio {ratio:.4} regressed from {previous:.4}"
        );
    }
    Ok(())
}

pub(crate) fn check(backend: Backend, directory: &Path, baseline: Option<&Path>) -> Result<()> {
    let ratios = match backend {
        Backend::Cpu => cpu(directory)?,
        Backend::Gpu => gpu(directory)?,
    };
    let mut report = Report {
        backend: backend.name().into(),
        passed: ratios.values().all(|ratio| *ratio < 1.),
        rumoca_over_mujoco: ratios,
    };
    let regression = baseline
        .map(|path| -> Result<()> {
            let previous = serde_json::from_slice(&fs::read(path)?)?;
            compare_baseline(&report, &previous)
        })
        .transpose();
    report.passed &= regression.is_ok();
    let text = serde_json::to_string_pretty(&report)?;
    println!("{text}");
    fs::write(directory.join("gate.json"), text + "\n")?;
    regression?;
    ensure!(report.passed, "MicroDuck lost a step-speed comparison");
    Ok(())
}

pub(crate) fn run(args: &Args) -> Result<()> {
    check(args.backend, &args.directory, args.baseline.as_deref())
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn cpu_requires_both_scenes_to_win() {
        let output = tempfile::tempdir().unwrap();
        for (ratio, passed) in [(0.9, true), (1.0, false), (1.1, false)] {
            let summary = json!({
                "same_process_vs_mujoco": {"cpu": {"pairs": 12, "median_rumoca_over_reference": ratio}},
                "free_motion_same_process_vs_mujoco": {"cpu": {"pairs": 12, "median_rumoca_over_reference": 0.8}},
            });
            fs::write(output.path().join("summary.json"), summary.to_string()).unwrap();
            assert_eq!(check(Backend::Cpu, output.path(), None).is_ok(), passed);
        }
    }

    #[test]
    fn scaling_targets_the_device_and_cannot_claim_a_contact_win() {
        let output = tempfile::tempdir().unwrap();
        let dir = output.path();
        for trial in 1..=5 {
            let trace = [0u8; 1032 * 4];
            fs::write(dir.join(format!("rumoca-{trial}.f32")), trace).unwrap();
            fs::write(
                dir.join(format!("rumoca-{trial}.tsv")),
                "0\t2\t3\t4\t2\n".repeat(10),
            )
            .unwrap();
            for (prefix, rows) in [("warp", 8), ("warp-zero", 0)] {
                let run = json!({"worlds":8192,"steps":24,"contacts":vec![0;24],"njmax":rows,"timings_us":vec![10.;10]});
                fs::write(dir.join(format!("{prefix}-{trial}.f32")), trace).unwrap();
                fs::write(dir.join(format!("{prefix}-{trial}.log")), run.to_string()).unwrap();
            }
        }
        free_scaling(dir, 8192).unwrap();
        assert!(
            fs::read_to_string(dir.join("scaling.tsv"))
                .unwrap()
                .contains("8192\t0\tselected\t2.000\t10.000\t5.0000")
        );
        assert!(!dir.join("gate.json").exists());
        assert!(free_scaling(dir, 1024).is_err());
        fs::copy(dir.join("warp-1.log"), dir.join("warp-zero-1.log")).unwrap();
        assert!(free_scaling(dir, 8192).is_err());
    }

    #[test]
    fn cuda_requires_every_pair_to_match() {
        let output = tempfile::tempdir().unwrap();
        let trace = [0u8; 1032 * 4];
        for scene in ["free", "contact"] {
            let case = output.path().join(scene);
            fs::create_dir(&case).unwrap();
            let contacts = vec![if scene == "contact" { 1024 } else { 0 }; 24];
            let oracle =
                json!({"worlds":1024,"steps":24,"contacts":contacts,"timings_us":vec![10.;10]});
            for trial in 1..=5 {
                fs::write(case.join(format!("rumoca-{trial}.f32")), trace).unwrap();
                fs::write(case.join(format!("warp-{trial}.f32")), trace).unwrap();
                fs::write(
                    case.join(format!("rumoca-{trial}.tsv")),
                    "0\t8.0\n".repeat(10),
                )
                .unwrap();
                fs::write(case.join(format!("warp-{trial}.log")), oracle.to_string()).unwrap();
            }
        }
        assert!(check(Backend::Gpu, output.path(), None).is_ok());
        let last = output.path().join("contact/rumoca-5.f32");
        let mut wrong = trace;
        wrong[..4].copy_from_slice(&1.0_f32.to_le_bytes());
        fs::write(&last, wrong).unwrap();
        assert!(
            check(Backend::Gpu, output.path(), None)
                .unwrap_err()
                .to_string()
                .contains("trajectory mismatch")
        );
        fs::remove_file(last).unwrap();
        assert!(check(Backend::Gpu, output.path(), None).is_err());
    }

    #[test]
    fn regression_is_reported_even_while_faster_than_mujoco() {
        let report = |ratio: f64, backend: &str| Report {
            backend: backend.into(),
            rumoca_over_mujoco: BTreeMap::from([("free".into(), ratio)]),
            passed: true,
        };
        assert!(compare_baseline(&report(0.4, "gpu"), &report(0.5, "gpu")).is_ok());
        assert!(compare_baseline(&report(0.6, "gpu"), &report(0.5, "gpu")).is_err());
        assert!(compare_baseline(&report(0.4, "gpu"), &report(0.5, "cpu")).is_err());
    }

    #[test]
    fn invalid_measurements_do_not_pass() {
        assert_eq!(median(vec![1., 3., 2.]).unwrap(), 2.);
        assert_eq!(median(vec![1., 2.]).unwrap(), 1.5);
        assert!(median(vec![1., f64::NAN]).is_err());
        assert!(median(vec![0.]).is_err());
    }
}
