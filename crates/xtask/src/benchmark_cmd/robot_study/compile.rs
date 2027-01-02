// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Measure the fresh compiler processes for one whole training workload.
//! Preparation, code verification and NVIDIA compilation are outside the clock.

mod inputs;
#[cfg(test)]
mod tests;
mod validate;

#[cfg(test)]
pub(super) use inputs::models as test_models;
pub(super) use validate::append_timings;
pub(super) const METRIC: &str = "Cold Modelica to CUDA source, wall seconds per prepared workload";

use super::{Method, Robot, Scale};
use crate::benchmark_cmd::{
    cuda_builds::{BuildOptions, Builds, modelica},
    cuda_radix::model_command,
    microduck_cuda::hash,
};
use anyhow::{Context, Result, ensure};
use serde::{Deserialize, Serialize};
use std::{
    collections::BTreeMap,
    fs,
    num::NonZeroUsize,
    path::{Path, PathBuf},
    time::Instant,
};

#[derive(clap::Args, Clone, Debug, PartialEq, Eq)]
pub(crate) struct Args {
    /// Prepared robot-study directory containing modules and raw runs.
    #[arg(long)]
    study: PathBuf,
    /// Optimized Rumoca executable. Build this before timing.
    #[arg(long)]
    compiler: PathBuf,
    /// Regenerate reference sources once per case with this compiler.
    /// By default use the saved study's generated sources.
    #[arg(long)]
    reference_compiler: Option<PathBuf>,
    /// New JSON evidence file with per-stage times and source digests.
    #[arg(long)]
    output: PathBuf,
    #[arg(long, value_enum, value_delimiter = ',')]
    robot: Vec<Robot>,
    #[arg(long, value_enum, value_delimiter = ',')]
    method: Vec<Method>,
    #[arg(long, value_enum, default_value = "both")]
    scale: Scale,
    /// Number of independent compiler processes allowed to run concurrently.
    #[arg(long, default_value = "10")]
    build_jobs: NonZeroUsize,
    #[arg(long, default_value = "3")]
    repeats: NonZeroUsize,
    /// Additionally time a prepared MicroDuck Velocity2 physics and learner pair.
    #[arg(long, requires = "velocity2_learner")]
    velocity2_physics: Option<PathBuf>,
    #[arg(long, requires = "velocity2_physics")]
    velocity2_learner: Option<PathBuf>,
    /// Fail after writing the report if any complete pass reaches this limit.
    #[arg(long)]
    max_seconds: Option<NonZeroUsize>,
}

struct Stage {
    path: PathBuf,
    model: String,
    source: PathBuf,
    roots: Vec<PathBuf>,
}

impl Stage {
    fn emit(&self, compiler: &Path, out: &Path) -> Result<f64> {
        fs::create_dir(out)?;
        let roots = self.roots.iter().map(PathBuf::as_path).collect::<Vec<_>>();
        let mut command = model_command(
            compiler,
            out,
            &self.source,
            &self.model,
            &roots,
            &self.path.join("target"),
        );
        let start = Instant::now();
        let result = command
            .output()
            .with_context(|| format!("start {command:?}"))?;
        ensure!(
            result.status.success(),
            "{} failed for {}\n{}\n{}",
            compiler.display(),
            self.path.display(),
            String::from_utf8_lossy(&result.stdout),
            String::from_utf8_lossy(&result.stderr)
        );
        Ok(start.elapsed().as_secs_f64())
    }
}

#[derive(Serialize, Deserialize)]
struct Pass {
    wall_seconds: f64,
    stage_seconds: Vec<f64>,
}

#[derive(Serialize, Deserialize)]
struct Product {
    stage: PathBuf,
    model: String,
    sha256: BTreeMap<String, String>,
}

#[derive(Serialize, Deserialize)]
struct Measurement {
    stages: Vec<Product>,
    passes: Vec<Pass>,
    median_seconds: f64,
    max_seconds: f64,
}

#[derive(Serialize, Deserialize)]
struct Report {
    metric: String,
    compiler_sha256: String,
    reference_compiler_sha256: Option<String>,
    build_jobs: usize,
    cases: BTreeMap<String, Measurement>,
}

fn emit(stages: &[Stage], compiler: &Path, jobs: NonZeroUsize, dir: &Path) -> Result<Pass> {
    let mut builds = Builds::default();
    let handles = stages
        .iter()
        .enumerate()
        .map(|(i, stage)| builds.submit(move || stage.emit(compiler, &dir.join(i.to_string()))))
        .collect::<Vec<_>>();
    let start = Instant::now();
    builds.run(&BuildOptions::uncached(jobs), false);
    let stage_seconds = handles
        .into_iter()
        .map(|job| job.finish())
        .collect::<Result<Vec<_>>>()?;
    Ok(Pass {
        wall_seconds: start.elapsed().as_secs_f64(),
        stage_seconds,
    })
}

fn check(stages: &[Stage], dir: &Path, reference: Option<&Path>) -> Result<Vec<Product>> {
    let mut results = Vec::new();
    for (i, stage) in stages.iter().enumerate() {
        let emitted_dir = dir.join(i.to_string()).join("generated");
        let expected = reference
            .map_or_else(|| stage.path.clone(), |base| base.join(i.to_string()))
            .join("generated");
        // Check every declared file. A study can have extra bridge headers
        // supplied during assembly, and path-dependent product receipts.
        let names = modelica::products(&stage.path.join("target"), &stage.model)
            .with_context(|| format!("invalid target {}", stage.path.display()))?;
        let mut emitted = BTreeMap::new();
        for name in names {
            let path = emitted_dir.join(&name);
            let digest = hash(&path).with_context(|| path.display().to_string())?;
            ensure!(
                digest == hash(&expected.join(&name))?,
                "output differs from {}. Use --reference-compiler to compare with another build.",
                expected.join(&name).display()
            );
            emitted.insert(name, digest);
        }
        results.push(Product {
            stage: stage.path.clone(),
            model: stage.model.clone(),
            sha256: emitted,
        });
    }
    Ok(results)
}

fn measure(stages: &[Stage], args: &Args, base: &Path) -> Result<Measurement> {
    let reference = if let Some(compiler) = &args.reference_compiler {
        let dir = tempfile::tempdir_in(base)?;
        emit(stages, compiler, args.build_jobs, dir.path())?;
        Some(dir)
    } else {
        None
    };
    let mut passes = Vec::new();
    let mut outputs = Vec::new();
    for _ in 0..args.repeats.get() {
        let dir = tempfile::tempdir_in(base)?;
        passes.push(emit(stages, &args.compiler, args.build_jobs, dir.path())?);
        outputs = check(stages, dir.path(), reference.as_ref().map(|r| r.path()))?;
    }
    let mut times = passes.iter().map(|p| p.wall_seconds).collect::<Vec<_>>();
    times.sort_by(f64::total_cmp);
    let n = times.len();
    let median_seconds = (times[n / 2] + times[(n - 1) / 2]) * 0.5;
    Ok(Measurement {
        stages: outputs,
        passes,
        median_seconds,
        max_seconds: times[n - 1],
    })
}

pub(super) fn benchmark(
    root: &Path,
    study: &Path,
    compiler: PathBuf,
    output: PathBuf,
    smoke: bool,
) -> Result<()> {
    run(
        root,
        &Args {
            study: study.to_owned(),
            compiler,
            output,
            scale: Scale::Both,
            build_jobs: NonZeroUsize::new(10).unwrap(),
            repeats: NonZeroUsize::new(if smoke { 1 } else { 3 }).unwrap(),
            robot: vec![],
            method: vec![],
            reference_compiler: None,
            velocity2_physics: None,
            velocity2_learner: None,
            max_seconds: None,
        },
    )
}

pub(crate) fn run(root: &Path, args: &Args) -> Result<()> {
    ensure!(!args.output.exists(), "choose a new report file");
    let parent = args
        .output
        .parent()
        .filter(|p| !p.as_os_str().is_empty())
        .unwrap_or(Path::new("."));
    fs::create_dir_all(parent)?;
    let scratch = tempfile::tempdir_in(parent)?;
    let cases = inputs::workloads(root, args, scratch.path())?;
    ensure!(!cases.is_empty(), "no selected workloads");
    let mut report = Report {
        metric: METRIC.to_owned(),
        compiler_sha256: hash(&args.compiler)?,
        reference_compiler_sha256: args.reference_compiler.as_deref().map(hash).transpose()?,
        build_jobs: args.build_jobs.get(),
        cases: BTreeMap::new(),
    };
    for (name, stages) in cases {
        let result = measure(&stages, args, scratch.path()).with_context(|| name.clone())?;
        println!(
            "{name}  {} stages  median {:.3} s  max {:.3} s",
            stages.len(),
            result.median_seconds,
            result.max_seconds
        );
        report.cases.insert(name, result);
    }
    ensure!(
        hash(&args.compiler)? == report.compiler_sha256,
        "compiler changed during timing"
    );
    let out = fs::File::create_new(&args.output)?;
    serde_json::to_writer_pretty(out, &report)?;
    if let Some(limit) = args.max_seconds {
        ensure!(
            report
                .cases
                .values()
                .all(|r| r.max_seconds < limit.get() as f64),
            "compilation reached the {limit} s limit. See {}",
            args.output.display()
        );
    }
    Ok(())
}
