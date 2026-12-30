// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

use super::super::{Engine, Method, capture};
use super::{METRIC, Measurement, Report, inputs};
use anyhow::{Context, Result, ensure};
use std::{fmt::Write, path::Path};

fn validate(row: &Measurement, models: &[String], repeats: usize) -> Result<()> {
    ensure!(
        row.stages.iter().map(|s| &s.model).eq(models.iter()),
        "unexpected Modelica stage inventory"
    );
    for product in &row.stages {
        ensure!(
            !product.sha256.is_empty()
                && product
                    .sha256
                    .values()
                    .all(|h| h.len() == 64 && h.bytes().all(|x| x.is_ascii_hexdigit())),
            "missing CUDA source digest"
        );
    }
    ensure!(
        row.passes.len() == repeats,
        "wrong number of compiler passes"
    );
    let mut wall = Vec::new();
    for pass in &row.passes {
        ensure!(
            pass.wall_seconds.is_finite()
                && pass.wall_seconds > 0.0
                && pass.stage_seconds.len() == models.len()
                && pass
                    .stage_seconds
                    .iter()
                    .all(|t| t.is_finite() && *t > 0.0 && *t <= pass.wall_seconds),
            "invalid compiler timing"
        );
        wall.push(pass.wall_seconds);
    }
    wall.sort_by(f64::total_cmp);
    ensure!(
        row.median_seconds == wall[repeats / 2] && row.max_seconds == wall[repeats - 1],
        "compiler timing statistics differ from recorded passes"
    );
    Ok(())
}

pub(in super::super) fn append_timings(
    dir: &Path,
    manifest: &capture::Manifest,
    i: usize,
    out: &mut String,
) -> Result<()> {
    let mut report: Report = capture::read_verified(dir, "compile")?;
    ensure!(
        report.metric == METRIC
            && report.build_jobs == 10
            && report.reference_compiler_sha256.is_none()
            && manifest.tools.get("compiler") == Some(&report.compiler_sha256),
        "compiler or timing protocol differs"
    );
    let gpu = manifest.machine["name"]
        .as_str()
        .context("missing device name")?;
    let repeats = if manifest.plan.smoke { 1 } else { 3 };
    for case in &manifest.plan.cases {
        if !case.engines.contains(&Engine::Rumoca)
            || (case.method == Method::NablaPo && case.seeds != [0])
        {
            continue;
        }
        let key = case.id();
        let row = report
            .cases
            .remove(&key)
            .with_context(|| format!("no compiler measurements for {key}"))?;
        validate(&row, &inputs::models(case)?, repeats).with_context(|| key.clone())?;
        writeln!(
            out,
            "{i}\t{gpu}\t{key}\t{:.6}\t{:.6}",
            row.median_seconds, row.max_seconds
        )?;
    }
    ensure!(report.cases.is_empty(), "unknown compiler measurements");
    Ok(())
}
