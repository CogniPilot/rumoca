// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Fixed-prefix transfer check. The estimator is fitted once, before the
//! first held-out trial is read. Timing and allocation are labels only.

use super::{
    Result,
    data::{Trial, columns},
    estimator::Model,
};
use std::{collections::BTreeSet, fs::File, io::Write, path::Path};

#[derive(Clone, Copy, Debug)]
struct Point {
    id: u32,
    predicted: f64,
    measured: f64,
    with_resources: f64,
}

/// Count ties separately. A flat scorer cannot get credit for a ranking
/// merely because it happens to visit a good candidate first.
#[derive(Default, Debug)]
pub(super) struct Order {
    pub(super) concordant: usize,
    pub(super) discordant: usize,
    pub(super) tied: usize,
}

impl Order {
    fn compare(&mut self, a: Point, b: Point) {
        self.record(a.predicted - b.predicted, a.measured - b.measured);
    }

    pub(super) fn record(&mut self, predicted: f64, measured: f64) {
        if predicted.abs() <= 1e-12 || measured.abs() <= 1e-12 {
            self.tied += 1;
        } else if predicted.is_sign_positive() == measured.is_sign_positive() {
            self.concordant += 1;
        } else {
            self.discordant += 1;
        }
    }
}

fn evaluate(
    models: &[Model; 2],
    base: &Trial,
    candidate: &Trial,
    id: u32,
    resources: &mut impl Write,
) -> Result<Point> {
    candidate.check(base)?;
    let mut predicted = 0.;
    let mut with_resources = 0.;
    for (stage, model) in models.iter().enumerate() {
        let knobs = columns(candidate.plan, stage);
        let prediction = model.predict(knobs)?;
        let measured = candidate.used[stage];
        let compiled = model.with_allocation(knobs, measured)?;
        predicted += prediction.fraction;
        with_resources += compiled;
        write!(
            resources,
            "{id}\t{stage}\t{}\t{compiled}",
            prediction.fraction
        )?;
        for value in prediction.allocation.into_iter().chain(measured) {
            write!(resources, "\t{value}")?;
        }
        writeln!(resources)?;
    }
    let measured = candidate.ratio(base, None).0;
    if ![predicted, with_resources, measured]
        .iter()
        .all(|x| x.is_finite() && *x > 0.)
    {
        return Err(format!("invalid duration in trial {id}").into());
    }
    Ok(Point {
        id,
        predicted,
        measured,
        with_resources,
    })
}

const SCORE_HEADER: &str = "trials\tconstant_mape_pct\tpredicted_mape_pct\tcompiled_mape_pct\tconcordant\tdiscordant\ttied\tchoice\tbest\tslowdown";

/// Fit each distinct deployment size before seeing any validation schedules.
/// Grid-specific predictions are diagnostics. The pooled decision remains
/// the one made by the search for the complete workload.
struct Grid {
    worlds: u32,
    base: Trial,
    models: [Model; 2],
    rows: Vec<Point>,
}

impl Grid {
    fn fit(prefix: &[Trial], worlds: u32) -> Result<Self> {
        let mut trials = prefix
            .iter()
            .map(|trial| trial.at_size(worlds))
            .collect::<Result<Vec<_>>>()?;
        let models = [Model::fit(&trials, 0)?, Model::fit(&trials, 1)?];
        Ok(Self {
            worlds,
            base: trials.swap_remove(0),
            models,
            rows: Vec::new(),
        })
    }

    fn record(&mut self, candidate: &Trial, pooled: Point, out: &mut impl Write) -> Result<()> {
        let row = evaluate(
            &self.models,
            &self.base,
            &candidate.at_size(self.worlds)?,
            pooled.id,
            &mut std::io::sink(),
        )?;
        writeln!(
            out,
            "{}\t{}\t{}\t{}\t{}\t{}",
            row.id, self.worlds, pooled.predicted, row.predicted, row.with_resources, row.measured
        )?;
        self.rows.push(row);
        Ok(())
    }

    fn report(&self, pooled: &[Point], out: &mut impl Write) -> Result<()> {
        // Score the same pooled choice against each grid's measurement.
        let projected = pooled
            .iter()
            .zip(&self.rows)
            .map(|(&all, grid)| Point {
                measured: grid.measured,
                ..all
            })
            .collect::<Vec<_>>();
        for (name, scores) in [
            ("pooled", projected.as_slice()),
            ("grid", self.rows.as_slice()),
        ] {
            write!(out, "{}\t{name}\t", self.worlds)?;
            summarize(scores, out, false)?;
        }
        Ok(())
    }
}

fn summarize(rows: &[Point], out: &mut impl Write, verbose: bool) -> Result<()> {
    let mut order = Order::default();
    let mut errors = [0.; 3];
    let mut choice = rows.first().ok_or("empty holdout")?;
    let mut best = choice;
    for (i, row) in rows.iter().enumerate() {
        for prior in &rows[..i] {
            order.compare(*prior, *row);
        }
        for (error, estimate) in errors
            .iter_mut()
            .zip([1., row.predicted, row.with_resources])
        {
            *error += (estimate / row.measured - 1.).abs();
        }
        if row.predicted < choice.predicted {
            choice = row;
        }
        if row.measured < best.measured {
            best = row;
        }
    }
    let [constant, predicted, resources] = errors.map(|e| 100. * e / rows.len() as f64);
    let slowdown = choice.measured / best.measured;
    writeln!(
        out,
        "{}\t{constant:.6}\t{predicted:.6}\t{resources:.6}\t{}\t{}\t{}\t{}\t{}\t{slowdown:.8}",
        rows.len(),
        order.concordant,
        order.discordant,
        order.tied,
        choice.id,
        best.id
    )?;
    if !verbose {
        return Ok(());
    }
    println!(
        "Held out {} schedules. Error {predicted:.2}% vs constant {constant:.2}%, known resources {resources:.2}%. {} concordant, {} discordant, {} tied. Predicted choice took {slowdown:.4}x best.",
        rows.len(),
        order.concordant,
        order.discordant,
        order.tied
    );
    Ok(())
}

pub fn run(input: &Path, prefix: &[Trial], budget: u32) -> Result<()> {
    let base = prefix.first().ok_or("missing baseline")?;
    for item in prefix {
        item.check(base)?;
    }
    let models = [Model::fit(prefix, 0)?, Model::fit(prefix, 1)?];
    let sizes = base
        .cases
        .values()
        .map(|case| case.worlds)
        .collect::<BTreeSet<_>>();
    let mut grids = sizes
        .into_iter()
        .map(|size| Grid::fit(prefix, size))
        .collect::<Result<Vec<_>>>()?;
    let mut sizes = File::create("holdout-grids.tsv")?;
    writeln!(
        sizes,
        "trial\tworlds\tpooled_ratio\tpredicted_ratio\tcompiled_ratio\tmeasured_ratio"
    )?;
    let mut out = File::create("holdout.tsv")?;
    writeln!(
        out,
        "trial\tpredicted_ratio\tcompiled_ratio\tmeasured_ratio"
    )?;
    let mut resources = File::create("holdout-resources.tsv")?;
    writeln!(
        resources,
        "trial\tstage\tpredicted_fraction\tcompiled_fraction\tpredicted_registers\tpredicted_shared\tpredicted_local\tpredicted_resident\tregisters\tshared\tlocal\tresident"
    )?;
    let tiles = &models[1].tiles;
    let fitted = prefix
        .iter()
        .map(|t| tiles.canonical(t.plan))
        .collect::<BTreeSet<_>>();
    let mut rows = Vec::new();
    for id in prefix.len() as u32..budget {
        let candidate = Trial::read(input, id)?;
        if fitted.contains(&tiles.canonical(candidate.plan)) {
            return Err(format!("held-out plan {id} was in the fit set").into());
        }
        let r = evaluate(&models, base, &candidate, id, &mut resources)?;
        writeln!(
            out,
            "{id}\t{}\t{}\t{}",
            r.predicted, r.with_resources, r.measured
        )?;
        for grid in &mut grids {
            grid.record(&candidate, r, &mut sizes)?;
        }
        rows.push(r);
    }
    let mut report = File::create("holdout-grids-summary.tsv")?;
    writeln!(report, "worlds\tfit\t{SCORE_HEADER}")?;
    for grid in grids {
        grid.report(&rows, &mut report)?;
    }
    let mut out = File::create("holdout-summary.tsv")?;
    writeln!(out, "{SCORE_HEADER}")?;
    summarize(&rows, &mut out, true)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn choice_cannot_use_compiler_or_timing_labels_and_breaks_ties_by_order() {
        let rows = [
            Point {
                id: 20,
                predicted: 1.,
                measured: 2.,
                with_resources: 2.,
            },
            Point {
                id: 21,
                predicted: 1.,
                measured: 1.,
                with_resources: 1.,
            },
            Point {
                id: 22,
                predicted: 2.,
                measured: 0.5,
                with_resources: 0.5,
            },
        ];
        let mut bytes = Vec::new();
        summarize(&rows, &mut bytes, false).unwrap();
        let text = String::from_utf8(bytes).unwrap();
        let fields = text.trim_end().split('\t').collect::<Vec<_>>();
        assert_eq!(fields[3], "0.000000");
        assert_eq!(fields[4..], ["0", "2", "1", "20", "22", "4.00000000"]);
    }

    #[test]
    fn pair_decisions_are_based_on_order_not_absolute_error() {
        let mut order = Order::default();
        let row = |predicted, measured| Point {
            id: 0,
            predicted,
            measured,
            with_resources: 0.,
        };
        let a = row(1., 1.);
        order.compare(a, row(2., 1.01));
        order.compare(a, row(1.01, 0.99));
        order.compare(a, row(1., 2.));
        order.compare(a, row(2., 1.));
        assert_eq!((order.concordant, order.discordant, order.tied), (1, 1, 2));
    }
}
