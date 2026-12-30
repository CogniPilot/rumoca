// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Compare the measured anchor, compiled instruction prior and fitted residual.
//! Only fit rows update a model. Scores use reserved observations within one family.

mod data;
mod fit_step;
mod grid;
mod initialize_fit;
mod launch_curve;
mod predict_step;
pub mod regression;
mod serial;
mod stage_footprint;
mod stage_local_traffic;
#[cfg(test)]
mod tests;

use data::{FAMILY, Family, Observation, Split};
use regression::Update;
use std::{fmt::Write, fs};

type Result<T> = std::result::Result<T, Box<dyn std::error::Error>>;

struct Transfer {
    prior: f64,
    residual: [f64; 32],
    probe: bool,
    correction: &'static str,
}

fn footprint(row: &Observation, anchor: &Observation) -> Result<(f64, [f64; 32], bool)> {
    let (prior, residual, probe) = stage_footprint::apply(
        &row.work,
        &anchor.work,
        &row.layout,
        &anchor.layout,
        anchor.elapsed.ok_or("unmeasured anchor")?,
        anchor.fixed,
        row.fixed == anchor.fixed,
    )
    .map_err(|e| format!("footprint transfer {e:?}"))?;
    if prior <= anchor.fixed || !prior.is_finite() || !residual.iter().all(|x| x.is_finite()) {
        return Err("unsupported transfer, check geometry, counts and fixed cost".into());
    }
    Ok((prior, residual, probe))
}

fn transfer(row: &Observation, anchor: &Observation) -> Result<Transfer> {
    let (prior, residual, probe) = footprint(row, anchor)?;
    if let (Some(work), Some(origin)) = (row.traffic, anchor.traffic) {
        let (residual, supported) = stage_local_traffic::apply(&work, &origin)
            .map_err(|e| format!("local traffic {e:?}"))?;
        if !supported && row.split == Split::Fit {
            return Err("unsupported fit traffic, use another anchor or a separate family".into());
        }
        return Ok(Transfer {
            prior,
            residual,
            probe: probe || work != origin || !supported,
            correction: if supported { "traffic" } else { "prior" },
        });
    }
    Ok(Transfer {
        prior,
        residual,
        probe,
        correction: "shares",
    })
}

fn anchor(family: &Family) -> Result<(&str, &Observation)> {
    let mut references = family.iter().filter(|(_, r)| r.split == Split::Anchor);
    let (id, base) = references.next().ok_or("missing anchor")?;
    if references.next().is_some() {
        return Err("multiple anchors".into());
    }
    transfer(base, base)?;
    Ok((id, base))
}

struct Prediction<'a> {
    variant: &'a str,
    measured: Option<f64>,
    estimates: [f64; 3],
    probe: bool,
    correction: &'static str,
}

fn evaluate(family: &Family) -> Result<Vec<Prediction<'_>>> {
    let (_, base) = anchor(family)?;
    let mut model = Update::new(0.2)?;
    for row in family.values().filter(|r| r.split == Split::Fit) {
        let t = transfer(row, base)?;
        model.observe(
            &t.residual,
            row.elapsed.ok_or("missing fit duration")? - base.fixed,
            t.prior - base.fixed,
        )?;
    }
    let mut predictions = Vec::new();
    for (variant, row) in family {
        if !matches!(row.split, Split::Holdout | Split::Forecast) {
            continue;
        }
        let t = transfer(row, base)?;
        let fitted = base.fixed + model.estimate.predict(&t.residual, t.prior - base.fixed)?;
        if !fitted.is_finite() || fitted <= base.fixed {
            return Err("invalid fitted duration".into());
        }
        predictions.push(Prediction {
            variant,
            measured: row.elapsed,
            estimates: [base.elapsed.ok_or("unmeasured anchor")?, t.prior, fitted],
            probe: t.probe,
            correction: t.correction,
        });
    }
    if predictions.is_empty() {
        return Err("no holdouts or forecasts".into());
    }
    Ok(predictions)
}

fn scores(
    output: &mut String,
    key: &str,
    family: &Family,
    predictions: &[Prediction<'_>],
) -> Result<()> {
    let test: Vec<_> = predictions
        .iter()
        .filter_map(|p| Some((p, p.measured?)))
        .collect();
    if test.is_empty() {
        return Ok(());
    }
    // Keep the established option on ties. Holdout latency is only read to score a choice.
    let (id, row) = anchor(family)?;
    let baseline = row.elapsed.ok_or("unmeasured anchor")?;
    let best = test.iter().fold(baseline, |best, (_, ns)| best.min(*ns));
    for (index, model) in ["anchor", "prior", "fitted"].into_iter().enumerate() {
        let error = test
            .iter()
            .map(|(p, ns)| (p.estimates[index] / ns - 1.).abs());
        let mape = error.sum::<f64>() * 100. / test.len() as f64;
        let mut selection = id;
        let mut predicted = baseline;
        let mut ns = baseline;
        for &(p, elapsed) in &test {
            if p.estimates[index] < predicted {
                selection = p.variant;
                predicted = p.estimates[index];
                ns = elapsed;
            }
        }
        let regret = 100. * (ns / best - 1.);
        if !mape.is_finite() || !regret.is_finite() {
            return Err("non-finite score".into());
        }
        writeln!(
            output,
            "{key}\t{model}\t{}\t{mape}\t{}\t{regret}",
            test.len(),
            selection
        )?;
    }
    Ok(())
}

struct Reports {
    rows: String,
    scores: String,
    grid: String,
    serial: Option<String>,
}

fn reports(input: &str, reference: Option<&str>, serial: bool) -> Result<Reports> {
    let target = data::parse(input)?;
    let other = reference.map(data::parse).transpose()?;
    if other
        .as_ref()
        .is_some_and(|set| !set.keys().eq(target.keys()))
    {
        return Err("different grid families".into());
    }
    let mut sequence = serial.then(|| serial::Sequence::new(&target)).transpose()?;
    let mut grid = grid::header();
    let mut rows = format!(
        "{FAMILY}\tvariant\tanchor_ns\tprior_ns\tfitted_ns\tprobe\telapsed_ns\tcorrection\n"
    );
    let mut summary = format!("{FAMILY}\tmodel\tholdouts\tmape_pct\tselected\tregret_pct\n");
    for (key, family) in &target {
        let predictions = evaluate(family).map_err(|e| format!("family {key}: {e}"))?;
        let ratios = other
            .as_ref()
            .map(|set| grid::compare(&mut grid, key, family, &set[key]))
            .transpose()
            .map_err(|e| format!("family {key}: {e}"))?;
        if let Some(sequence) = &mut sequence {
            sequence.add(family, &predictions, ratios.as_ref())?;
        }
        scores(&mut summary, key, family, &predictions)?;
        for p in predictions {
            let [anchor, prior, fitted] = p.estimates;
            let ns = p.measured.map_or_else(|| "-".to_owned(), |n| n.to_string());
            writeln!(
                rows,
                "{key}\t{}\t{anchor}\t{prior}\t{fitted}\t{}\t{ns}\t{}",
                p.variant, p.probe, p.correction
            )?;
        }
    }
    let serial = sequence.map(|s| s.report(other.is_some())).transpose()?;
    Ok(Reports {
        rows,
        scores: summary,
        grid,
        serial,
    })
}

#[cfg(test)]
fn replay(input: &str) -> Result<(String, String)> {
    let report = reports(input, None, false)?;
    Ok((report.rows, report.scores))
}

fn main() -> Result<()> {
    let input = fs::read_to_string("input.tsv")?;
    let path = std::path::Path::new("reference-grid.tsv");
    let reference = path
        .try_exists()?
        .then(|| fs::read_to_string(path))
        .transpose()?;
    let rank = match std::env::args().skip(1).collect::<Vec<_>>().as_slice() {
        [] => false,
        [arg] if arg == "--rank-serial" => true,
        _ => return Err("expected optional --rank-serial".into()),
    };
    let r = reports(&input, reference.as_deref(), rank)?;
    if reference.is_some() {
        fs::write("grid.tsv", r.grid)?;
    }
    if let Some(serial) = r.serial {
        fs::write("serial.tsv", serial)?;
    }
    fs::write("predictions.tsv", r.rows)?;
    fs::write("scores.tsv", r.scores)?;
    Ok(())
}
