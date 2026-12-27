// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Errors use one median per cell. A second acquisition tests transfer across time.

use super::{
    Result,
    cases::Split,
    data::{Data, median},
    learn::{METHODS, Method, Models},
};
use std::{collections::BTreeMap, fs::File, io::Write, path::Path};

#[derive(Default)]
struct Errors {
    relative: Vec<f64>,
    log_sum: f64,
    jitters: Vec<f64>,
}

fn name(split: Split) -> &'static str {
    match split {
        Split::Train => "fit",
        Split::Validate => "validation",
        Split::Test => "test",
    }
}

fn report(
    errors: &mut Errors,
    metric: &str,
    split: &str,
    method: Method,
    chosen: bool,
    out: &mut File,
) -> Result<()> {
    let n = errors.relative.len();
    let mean = errors.relative.iter().sum::<f64>() / n as f64;
    errors.relative.sort_by(f64::total_cmp);
    let p90 = errors.relative[(n * 9).div_ceil(10) - 1];
    let log = errors.log_sum / n as f64;
    let mad = median(errors.jitters.clone());
    writeln!(
        out,
        "{metric}\t{split}\t{method:?}\t{chosen}\t{n}\t{mean:.4}\t{p90:.4}\t{log:.6}\t{mad:.4}"
    )?;
    if chosen && split != "fit" {
        println!(
            "{metric} {split}, {method:?} over {n} cells: mean error {mean:.1}%, p90 {p90:.1}%, within-cell MAD {mad:.1}%"
        );
    }
    Ok(())
}

pub(crate) fn run(
    data: &Data,
    model: &Models,
    index: usize,
    test: bool,
    details: bool,
) -> Result<()> {
    let mut output = File::create_new(format!("errors-{index}.tsv"))?;
    writeln!(
        output,
        "kind\tsplit\tmethod\tselected\tcells\tmape_pct\tp90_ape_pct\tlog_mae\tmedian_mad_pct"
    )?;
    let mut detail = if details {
        Some(File::create_new(format!("predictions-{index}.tsv"))?)
    } else {
        None
    };
    if let Some(log) = &mut detail {
        writeln!(
            log,
            "kind\tcpu\tworkers\tbytes\tdepth\tsplit\tmedian_ns\tmad_ns\tparametric_ns\tneural_ns\thybrid_ns\tselected_ns"
        )?;
    }
    let mut stats = BTreeMap::new();
    for s in &data.rows {
        let cell = &s.cell;
        let split = cell.split();
        if !test && split == Split::Test {
            continue;
        }
        let label = name(split);
        let x = model.cal.describe(data, cell)?;
        let fit = &model.models[&cell.kind];
        let mut predictions = [0.; 3];
        for (k, method) in METHODS.into_iter().enumerate() {
            let t = fit.predict(&x, method)?;
            predictions[k] = t;
            let key = (cell.kind.as_str(), label, k);
            let row = stats.entry(key).or_insert_with(Errors::default);
            row.relative.push(100. * (t / s.ns - 1.).abs());
            row.log_sum += (t / s.ns).ln().abs();
            row.jitters.push(100. * s.mad / s.ns);
        }
        if let Some(log) = &mut detail {
            let [a, b, c] = predictions;
            writeln!(
                log,
                "{}\t{}\t{}\t{}\t{}\t{label}\t{}\t{}\t{a}\t{b}\t{c}\t{}",
                cell.kind,
                cell.cpu,
                cell.mask(),
                cell.bytes,
                cell.depth,
                s.ns,
                s.mad,
                fit.predict(&x, fit.chosen)?
            )?;
        }
    }
    for ((kind, split, k), mut scores) in stats {
        report(
            &mut scores,
            kind,
            split,
            METHODS[k],
            model.models[kind].chosen == METHODS[k],
            &mut output,
        )?;
    }
    Ok(())
}

pub(crate) fn check_hardware(
    first: &Data,
    next: &Data,
    original: &Path,
    replay: &Path,
) -> Result<()> {
    if first.cpus != next.cpus
        || first.device != next.device
        || std::fs::read(original.join("cpu.txt"))? != std::fs::read(replay.join("cpu.txt"))?
    {
        return Err("host affinity, CPU, cache topology, or accelerator changed".into());
    }
    Ok(())
}
