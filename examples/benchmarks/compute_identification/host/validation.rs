// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Compare residual models on unseen values of each axis. Hold all layouts together.

use super::{
    Result,
    data::{Split, Work},
    model::{Case, Method, Predictors, Residual},
    scores,
};
use std::{
    collections::BTreeSet,
    fs::File,
    io::{BufWriter, Write},
};

pub fn order(predicted: &[f64]) -> Result<Vec<usize>> {
    let mut ranked = (0..predicted.len()).collect::<Vec<_>>();
    ranked.sort_by_key(|&i| predicted[i].round().max(1.) as u64);
    let selected = scores::choose(predicted)?;
    let pos = ranked
        .iter()
        .position(|&i| i == selected)
        .ok_or("missing schedule")?;
    ranked.swap(0, pos);
    Ok(ranked)
}

#[derive(Default)]
struct Stats {
    log_ratios: [f64; 3],
    errors: f64,
    samples: usize,
    count: usize,
}

impl Stats {
    fn update(&mut self, model: &Predictors, method: Method, case: &Case) -> Result<()> {
        let predicted = case
            .inputs
            .iter()
            .map(|x| model.estimate(method, x))
            .collect::<Result<Vec<_>>>()?;
        let fastest = case.measured.iter().copied().fold(f64::INFINITY, f64::min);
        let ranked = order(&predicted)?;
        let mut elapsed = f64::INFINITY;
        for (log_ratio, &i) in self.log_ratios.iter_mut().zip(&ranked) {
            elapsed = elapsed.min(case.measured[i]);
            *log_ratio += (elapsed / fastest).ln();
        }
        for (estimate, actual) in predicted.iter().zip(&case.measured) {
            self.errors += (estimate / actual - 1.).abs();
            self.samples += 1;
        }
        self.count += 1;
        Ok(())
    }

    fn write(&self, out: &mut impl Write, split: &str, basis: &str) -> Result<()> {
        let [one, two, three] = self.log_ratios.map(|v| (v / self.count as f64).exp());
        let mape = 100. * self.errors / self.samples as f64;
        writeln!(
            out,
            "{split}\t{basis}\t{}\t{one:.7}\t{two:.7}\t{three:.7}\t{mape:.5}",
            self.count
        )?;
        Ok(())
    }
}

type Axis = fn(Work) -> u32;

fn blocked(cases: &[Case], method: Method, axis: Axis) -> Result<Stats> {
    let mut stats = Stats::default();
    let fitting = cases
        .iter()
        .filter(|c| c.work.split() == Split::Fit)
        .cloned()
        .collect::<Vec<_>>();
    let folds = fitting
        .iter()
        .map(|c| axis(c.work))
        .collect::<BTreeSet<_>>();
    for held in folds {
        let (test, train): (Vec<_>, Vec<_>) =
            fitting.iter().cloned().partition(|c| axis(c.work) == held);
        let (model, _) = Predictors::train(&train, 0)?;
        for case in &test {
            stats.update(&model, method, case)?;
        }
    }
    Ok(stats)
}

fn evaluate(log: &mut impl Write, cases: &[Case], method: Method, basis: &str) -> Result<()> {
    let (model, _) = Predictors::train(cases, 0)?;
    let mut stats = Stats::default();
    for case in cases.iter().filter(|c| c.work.split() == Split::Validation) {
        stats.update(&model, method, case)?;
    }
    stats.write(log, "validation", basis)?;
    let axes: [(&str, Axis); 3] = [
        ("groups", |w| w.groups),
        ("points", |w| w.points),
        ("depth", |w| w.depth),
    ];
    for (name, axis) in axes {
        blocked(cases, method, axis)?.write(log, name, basis)?;
    }
    Ok(())
}

pub fn run(cases: &[Case]) -> Result<()> {
    let mut log = BufWriter::new(File::create_new("residuals.tsv")?);
    writeln!(
        log,
        "held_out\tbasis\tworkloads\tslowdown\tbest_of_two\tbest_of_three\tmape_pct"
    )?;
    evaluate(&mut log, cases, Method::Parametric, "Parametric")?;
    evaluate(&mut log, cases, Method::Hybrid, "Hybrid")?;
    for (basis, kind) in [("Local", Residual::Local), ("Expert", Residual::Expert)] {
        let mut changed = cases.to_vec();
        for case in &mut changed {
            case.reproject(kind)?;
        }
        evaluate(&mut log, &changed, Method::Hybrid, basis)?;
    }
    log.flush()?;
    Ok(())
}
