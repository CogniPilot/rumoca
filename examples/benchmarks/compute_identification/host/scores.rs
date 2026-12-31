// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Evaluate the selected deployment against the fastest measured legal deployment.

use super::{
    Result,
    data::Split,
    model::{Case, METHODS, Method, Predictors},
};
use rumoca_phase_schedule::search::{Task, Variant, search};
use std::{
    collections::BTreeMap,
    fs::File,
    io::{BufWriter, Write},
};

pub fn choose(ns: &[f64]) -> Result<usize> {
    let variants = ns
        .iter()
        .map(|v| Variant {
            resources: vec![0_u8],
            duration_ns: v.round().max(1.) as u64,
        })
        .collect();
    let task = Task {
        predecessors: Vec::new(),
        variants,
    };
    let solution = search(&[task], ns.len())?;
    Ok(solution.choices[0])
}

fn best(ns: &[f64]) -> usize {
    ns.iter()
        .enumerate()
        .min_by(|a, b| a.1.total_cmp(b.1))
        .unwrap()
        .0
}

pub fn fixed(cases: &[Case]) -> usize {
    let mut log_totals = vec![0.; cases[0].inputs.len()];
    for case in cases.iter().filter(|c| c.work.split() == Split::Fit) {
        for (sum, &time) in log_totals.iter_mut().zip(&case.measured) {
            *sum += time.ln();
        }
    }
    best(&log_totals)
}

#[derive(Default)]
struct Metric {
    slowdowns: Vec<f64>,
    absolute_errors: Vec<f64>,
}

impl Metric {
    fn avg(&self) -> f64 {
        (self.slowdowns.iter().map(|x| x.ln()).sum::<f64>() / self.slowdowns.len() as f64).exp()
    }

    fn summarize(&mut self) -> String {
        self.slowdowns.sort_by(f64::total_cmp);
        self.absolute_errors.sort_by(f64::total_cmp);
        let slow = &self.slowdowns;
        let error = &self.absolute_errors;
        let mape = if error.is_empty() {
            String::new()
        } else {
            format!("{:.5}", error.iter().sum::<f64>() / error.len() as f64)
        };
        let percentile = |v: &[f64], p: usize| {
            if v.is_empty() {
                String::new()
            } else {
                format!("{:.5}", v[(p * v.len()).div_ceil(100) - 1])
            }
        };
        format!(
            "{}\t{:.6}\t{}\t{}\t{}\t{}\t{}\t{}",
            slow.len(),
            self.avg(),
            percentile(slow, 50),
            percentile(slow, 95),
            percentile(slow, 100),
            mape,
            percentile(error, 50),
            percentile(error, 95)
        )
    }

    fn score(
        &mut self,
        case: &Case,
        model: &Predictors,
        method: Method,
        log: &mut impl Write,
    ) -> Result<()> {
        let actual = &case.measured;
        let oracle = best(actual);
        let mut predicted = Vec::new();
        let chosen = if method == Method::Fixed {
            model.fixed
        } else {
            for (x, &time) in case.inputs.iter().zip(actual) {
                let ns = model.estimate(method, x)?;
                self.absolute_errors.push((ns / time - 1.).abs() * 100.);
                predicted.push(ns);
            }
            choose(&predicted)?
        };
        self.slowdowns.push(actual[chosen] / actual[oracle]);
        let work = case.work;
        for (i, layout) in case.layouts.iter().enumerate() {
            let estimate = predicted
                .get(i)
                .map(|x| format!("{x:.4}"))
                .unwrap_or_default();
            writeln!(
                log,
                "{:?}\t{method:?}\t{}\t{}\t{}\t{}\t{}\t{}\t{estimate}\t{}\t{}",
                work.split(),
                work.groups,
                work.points,
                work.depth,
                layout.lanes,
                layout.threads,
                actual[i],
                chosen == i,
                oracle == i
            )?;
        }
        Ok(())
    }
}

pub struct Report {
    table: BufWriter<File>,
}

impl Report {
    pub fn start() -> Result<Self> {
        let mut table = BufWriter::new(File::create_new("summary.tsv")?);
        writeln!(
            table,
            "run\tsplit\tmethod\tworkloads\tgeomean_slowdown\tp50_slowdown\tp95_slowdown\tworst_slowdown\tmape_pct\tmedian_ape_pct\tp95_ape_pct"
        )?;
        Ok(Self { table })
    }

    pub fn scores(&mut self, id: usize, model: &Predictors, cases: &[Case]) -> Result<Method> {
        let mut log = BufWriter::new(File::create_new(format!("layouts-{id}.tsv"))?);
        writeln!(
            log,
            "split\tmethod\tgroups\tpoints\tdepth\tlanes\tthreads\tobserved_ns\tpredicted_ns\tchosen\tfastest"
        )?;
        let mut metrics = BTreeMap::new();
        for case in cases {
            for method in METHODS {
                metrics
                    .entry((case.work.split(), method))
                    .or_insert_with(Metric::default)
                    .score(case, model, method, &mut log)?;
            }
        }
        let mut winner = (Method::Fixed, f64::INFINITY);
        for ((split, method), metric) in &mut metrics {
            if *split == Split::Validation && metric.avg() < winner.1 {
                winner = (*method, metric.avg());
            }
            let row = format!("{id}\t{split:?}\t{method:?}\t{}", metric.summarize());
            writeln!(self.table, "{row}")?;
            if *split != Split::Fit {
                println!("{row}");
            }
        }
        self.table.flush()?;
        log.flush()?;
        Ok(winner.0)
    }
}
