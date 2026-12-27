// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Validation-only learning curves and host-side timing diagnostics.

use super::{
    Result,
    comparison::Stream,
    data::Split,
    model::{Case, Machine, Method, Predictors},
    scores,
};
use std::{
    collections::BTreeSet,
    fs::File,
    hint::black_box,
    io::{BufWriter, Write},
    time::Instant,
};

fn point(model: &Predictors, method: Method, cases: &[Case]) -> Result<(f64, f64)> {
    let mut log_ratio = 0.;
    let mut error = 0.;
    let mut grids = 0;
    let mut n = 0;
    for case in cases.iter().filter(|c| c.work.split() == Split::Validation) {
        let ns = case
            .inputs
            .iter()
            .map(|x| model.estimate(method, x))
            .collect::<Result<Vec<_>>>()?;
        let selected = scores::choose(&ns)?;
        let fastest = case.measured.iter().copied().fold(f64::INFINITY, f64::min);
        log_ratio += (case.measured[selected] / fastest).ln();
        grids += 1;
        for (&estimate, &measured) in ns.iter().zip(&case.measured) {
            error += (estimate / measured - 1.).abs();
            n += 1;
        }
    }
    Ok((
        (log_ratio / f64::from(grids)).exp(),
        100. * error / f64::from(n),
    ))
}

fn family(c: &Case) -> (u32, u32) {
    (c.work.groups, c.work.points)
}

fn learning_curve(cases: &[Case]) -> Result<()> {
    let mut log = BufWriter::new(File::create_new("learning.tsv")?);
    writeln!(
        log,
        "repetition\tworkloads\tmedians\tmethod\tvalidation_slowdown\tvalidation_mape_pct"
    )?;
    let mut rng = Stream::new();
    let mut families = cases
        .iter()
        .filter(|c| c.work.split() == Split::Fit)
        .map(family)
        .collect::<BTreeSet<_>>()
        .into_iter()
        .collect::<Vec<_>>();
    if families.len() != 28 {
        return Err("unexpected training design".into());
    }
    for i in 0..32 {
        for j in (1..families.len()).rev() {
            families.swap(j, rng.index(j + 1));
        }
        for count in [2, 4, 7, 14, 21, 28] {
            if count == 28 && i != 0 {
                continue;
            }
            let selected = cases
                .iter()
                .filter(|c| families[..count].contains(&family(c)))
                .cloned()
                .collect::<Vec<_>>();
            let (model, _) = Predictors::train(&selected, 0)?;
            for method in [Method::Parametric, Method::Neural, Method::Hybrid] {
                let (slow, error) = point(&model, method, cases)?;
                let medians: usize = selected.iter().map(|c| c.inputs.len()).sum();
                writeln!(
                    log,
                    "{i}\t{}\t{medians}\t{method:?}\t{slow:.7}\t{error:.6}",
                    selected.len()
                )?;
            }
        }
    }
    log.flush()?;
    Ok(())
}

fn timings(device: &Machine, cases: &[Case]) -> Result<()> {
    let mut log = BufWriter::new(File::create_new("host.tsv")?);
    writeln!(
        log,
        "round\tfit_parametric_ns\tfit_neural_ns\tfit_hybrid_ns\tfeature_vectors\tdescribe_ns\tdecision_count\tdecisions_ns"
    )?;
    let grids: Vec<_> = cases
        .iter()
        .filter(|c| c.work.split() == Split::Validation)
        .collect();
    let n: usize = grids.iter().map(|c| c.inputs.len()).sum();
    for i in 0..31 {
        let (model, [param, neural, hybrid]) = Predictors::train(black_box(cases), 0)?;
        let start = Instant::now();
        for case in &grids {
            for &layout in &case.layouts {
                black_box(device.describe(case.work, layout)?);
            }
        }
        let features = start.elapsed();
        let start = Instant::now();
        for case in &grids {
            let ns = case
                .inputs
                .iter()
                .map(|x| model.estimate(Method::Hybrid, x))
                .collect::<Result<Vec<_>>>()?;
            black_box(scores::choose(&ns)?);
        }
        let rank = start.elapsed();
        writeln!(
            log,
            "{i}\t{}\t{}\t{}\t{n}\t{}\t{}\t{}",
            param.as_nanos(),
            neural.as_nanos(),
            hybrid.as_nanos(),
            features.as_nanos(),
            grids.len(),
            rank.as_nanos()
        )?;
    }
    log.flush()?;
    Ok(())
}

pub fn run(device: &Machine, cases: &[Case]) -> Result<()> {
    let mut log = File::create_new("ranking.tsv")?;
    let (model, _) = Predictors::train(cases, 0)?;
    writeln!(
        log,
        "method\tabsolute_loss_slowdown\trelative_loss_slowdown"
    )?;
    for method in [Method::Parametric, Method::Neural, Method::Hybrid] {
        let relative = model.relative(cases, method)?;
        let baseline = point(&model, method, cases)?.0;
        let ratio = point(&relative, method, cases)?.0;
        writeln!(log, "{method:?}\t{baseline:.7}\t{ratio:.7}")?;
    }
    timings(device, cases)?;
    learning_curve(cases)
}
