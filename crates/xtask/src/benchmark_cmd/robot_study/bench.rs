// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! One fixed acquisition protocol, with separate reports per GPU.

mod archive;
mod snapshot;
#[cfg(test)]
mod tests;

use super::{self as study, Method, Plan, Robot, Scale, capture, compile, report};
use crate::benchmark_cmd::microduck_cuda::hash;
use anyhow::{Context as _, Result, ensure};
use std::{
    fs,
    path::{Path, PathBuf},
    time::{SystemTime, UNIX_EPOCH},
};

#[derive(clap::Args, Debug, Clone, PartialEq, Eq)]
pub(crate) struct Args {
    /// Recompute the archived RTX 3090 measurements. No GPU or downloads.
    #[arg(long,conflicts_with_all=["report","plan","smoke","output","resume"])]
    check: bool,
    /// Show the workload without running it.
    #[arg(long,conflicts_with_all=["resume","output","report"])]
    plan: bool,
    /// Short diagnostic on both widths. Never included in full-study ratios.
    #[arg(long, conflicts_with = "report")]
    smoke: bool,
    /// Retry interrupted cases in this directory. Keep --smoke for a short run.
    #[arg(long,value_name="DIR",conflicts_with_all=["output","report"])]
    resume: Option<PathBuf>,
    /// Recheck one or more returned archives or run directories without a GPU.
    #[arg(long,num_args=1..,value_name="RUN_OR_ZIP")]
    report: Vec<PathBuf>,
    /// New run or comparison directory. Defaults to a fresh timestamped directory.
    #[arg(long, value_name = "DIR")]
    output: Option<PathBuf>,
}

fn protocol(smoke: bool) -> Result<(study::Args, Plan)> {
    let mut settings = study::Args {
        smoke,
        scale: Some(Scale::Both),
        carry_seeds: if smoke { vec![] } else { vec![0, 1, 2, 3] },
        ..Default::default()
    };
    let mut plan = Plan::new(&settings)?;
    plan.uniform_carry(&mut settings);
    // The 2,560-world reference exceeded memory on the display-attached
    // 3090. Hold this lower width fixed on both GPUs and both engines.
    for case in &mut plan.cases {
        if case.robot == Robot::G1 && case.method == Method::NablaPo && case.worlds > 1 {
            case.worlds = 2048;
        }
    }
    Ok((settings, plan))
}

fn compare(inputs: &[PathBuf], out: &Path) -> Result<()> {
    let tmp = tempfile::tempdir()?;
    let mut runs = Vec::new();
    let mut builds = String::from("study\tgpu\tworkload\tmedian_seconds\tmax_seconds\n");
    for (i, input) in inputs.iter().enumerate() {
        let run = if input.is_dir() {
            input.clone()
        } else {
            let dir = tmp.path().join(i.to_string());
            archive::extract(input, &dir)?;
            dir
        };
        let evidence = run.join("evidence");
        let data = capture::load_manifest(&evidence)?;
        ensure!(
            data.plan == protocol(data.plan.smoke)?.1,
            "unexpected benchmark workloads in {}",
            input.display()
        );
        compile::append_timings(&evidence, &data, i + 1, &mut builds)?;
        runs.push(run);
    }
    let options = study::Args {
        report: runs,
        output: Some(out.to_owned()),
        ..Default::default()
    };
    report::compare(&options, out)?;
    fs::write(out.join("compilation.tsv"), builds)?;
    Ok(())
}

fn finish(dir: &Path) -> Result<PathBuf> {
    let manifest = capture::load_manifest(&dir.join("evidence"))?;
    let device = manifest.machine["name"].as_str().context("missing GPU")?;
    let label: String = device.chars().filter(char::is_ascii_alphanumeric).collect();
    let kind = if manifest.plan.smoke { "smoke" } else { "full" };
    let path = dir.join(format!("robot-bench-{label}-{kind}.zip"));
    let tmp = tempfile::tempdir_in(dir)?;
    let zip = tmp.path().join("results.zip");
    archive::write(dir, &zip)?;
    // Reopen the exact file the other researcher will receive.
    let verified = dir.join(format!(
        "verified-{}",
        SystemTime::now().duration_since(UNIX_EPOCH)?.as_millis()
    ));
    compare(std::slice::from_ref(&zip), &verified)?;
    fs::rename(zip, &path)?;
    println!("Verified results at {}", path.display());
    println!("SHA-256  {}", hash(&path)?);
    println!("Review the logs and paths before sharing this ZIP privately.");
    Ok(path)
}

pub(crate) fn run(root: &Path, args: &Args) -> Result<()> {
    if args.check {
        return snapshot::verify(root);
    }
    let (mut settings, plan) = protocol(args.smoke)?;
    let base = crate::verify_cmd::cargo_target_dir(root).join("robot-study");
    let stamp = SystemTime::now().duration_since(UNIX_EPOCH)?.as_millis();
    let out = args
        .resume
        .clone()
        .or_else(|| args.output.clone())
        .unwrap_or_else(|| base.join(format!("bench-{stamp}")));
    if !args.report.is_empty() {
        return compare(&args.report, &out);
    }
    plan.show();
    if args.plan {
        return Ok(());
    }
    settings.output = Some(out.clone());
    settings.resume = args.resume.is_some();
    let prefix = if args.smoke { "--smoke " } else { "" };
    println!(
        "To resume after an interruption use cargo xtask verify robot-bench {prefix}--resume {}",
        out.display()
    );
    let (dir, compiler) = study::acquire(&root.canonicalize()?, &base, &settings, plan)?;
    let evidence = dir.join("evidence");
    let tmp = tempfile::tempdir_in(&dir)?;
    let timings = tmp.path().join("compile.json");
    compile::benchmark(root, &dir, compiler, timings.clone(), args.smoke)?;
    fs::write(evidence.join("compile.sha256"), hash(&timings)?)?;
    fs::rename(timings, evidence.join("compile.json"))?;
    finish(&dir)?;
    Ok(())
}
