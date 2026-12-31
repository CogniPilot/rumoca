// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Choose partitions by the sum of scheduled GPU service times. Other work,
//! overlap and end-to-end throughput must be checked in the complete replay.

mod data;
mod exploration_radius;
mod fit_step;
mod initialize_fit;
mod launch_contrast;
mod launch_cost;
mod launch_curve;
mod model;
mod predict_step;
mod regression;
#[cfg(test)]
mod tests;

use data::{Dataset, Key, Series};
use model::{Estimate, Model};
use rumoca_phase_schedule::search::{Task, Variant, search};
use std::{collections::BTreeMap, env, fs::File, io::Write, path::Path};

type Result<T> = std::result::Result<T, Box<dyn std::error::Error>>;

fn choices(model: &Model, key: &Key, series: &Series) -> Result<Vec<(u32, Estimate)>> {
    let entry = &series.entry;
    let mut rows = vec![(entry.baseline, model.estimate(key, series, entry.baseline)?)];
    let low = entry
        .baseline
        .min(*model.support.first().ok_or("missing lower bound")?);
    let high = entry
        .baseline
        .max(*model.support.last().ok_or("missing upper bound")?);
    for &width in entry.residency.range(low..=high).map(|(width, _)| width) {
        if width != entry.baseline {
            rows.push((width, model.estimate(key, series, width)?));
        }
    }
    Ok(rows)
}

fn task(
    series: &Series,
    alternatives: &[(u32, Estimate)],
    previous: Option<usize>,
) -> Result<Task<()>> {
    let work = series.base()? * series.samples[&series.entry.baseline].len() as f64;
    let mut variants = Vec::new();
    for (_, estimate) in alternatives {
        let duration = estimate.cost * work;
        if !duration.is_finite() || duration <= 0.0 || duration >= u64::MAX as f64 {
            return Err("invalid service time".into());
        }
        variants.push(Variant {
            resources: vec![()],
            duration_ns: duration.round().max(1.) as u64,
        });
    }
    Ok(Task {
        predecessors: previous.into_iter().collect(),
        variants,
    })
}

fn write_rule(out: &mut impl Write, key: &Key, series: &Series, width: u32) -> Result<()> {
    let e = &series.entry;
    let settings = match e.cyclic {
        Some(grid) => format!(
            "threads = {}, groups = {width}, team_size = {}",
            grid.block(),
            e.domain.team_size()
        ),
        None => format!("threads = {width}"),
    };
    writeln!(
        out,
        "{} = {{ {settings}, baseline = {}, teams = {}, registers = {}, local = {}, shared = {}, resident = {} }}",
        key.symbol,
        e.baseline,
        e.domain.teams(),
        e.registers,
        e.local,
        e.shared,
        e.residency[&width]
    )?;
    Ok(())
}

fn propose(
    model: &Model,
    base: &Dataset,
    mode: &str,
    out: &mut impl Write,
    table: &mut impl Write,
) -> Result<()> {
    let mut tasks = Vec::new();
    let mut labels = Vec::new();
    for (key, series) in base.iter().filter(|(k, _)| k.mode == mode) {
        let variants = choices(model, key, series)?;
        tasks.push(task(series, &variants, tasks.len().checked_sub(1))?);
        labels.push((key, series, variants));
    }
    if tasks.is_empty() {
        return Ok(());
    }
    let plan = search(&tasks, 2)?;
    if plan.schedule.makespan_ns != plan.lower_bound_ns {
        return Err("serial launch schedule did not attain the separable cost bound".into());
    }
    let mut changes = 0;
    writeln!(out, "\n[{mode}]")?;
    for ((key, series, variants), chosen) in labels.iter().zip(&plan.choices) {
        for (index, (width, estimate)) in variants.iter().enumerate() {
            writeln!(
                table,
                "{}\t{}\t{}\t{}\t{:.7}\t{:.7}\t{:.7}\t{}\t{:.7}",
                key.mode,
                key.symbol,
                width,
                series.base()?,
                estimate.ratio,
                estimate.radius,
                estimate.cost,
                index == *chosen,
                estimate.worst_window,
            )?;
        }
        if *chosen != 0 {
            changes += 1;
            write_rule(out, key, series, variants[*chosen].0)?;
        }
    }
    let total = tasks.iter().map(|t| t.variants.len()).sum::<usize>();
    println!(
        "{mode} {total} candidates over {} stages, {changes} proposals, {} complete schedules scored",
        tasks.len(),
        plan.evaluations
    );
    Ok(())
}

/// A holdout can veto a proposal for one mode. It cannot select a new
/// method, pick a different coordinate, or enter the fitted data.
#[derive(Default)]
struct Check {
    count: u32,
    constant: f64,
    fitted: f64,
}
impl Check {
    fn observe(&mut self, reference: f64, estimated: f64, actual: f64) {
        self.count += 1;
        self.constant += (reference / actual - 1.).abs();
        self.fitted += (estimated / actual - 1.).abs();
    }
    fn accepts(&self) -> bool {
        self.count != 0 && self.fitted < self.constant
    }
}
type Checks = BTreeMap<String, Check>;

fn select(model: &Model, base: &Dataset, validation: &Checks) -> Result<()> {
    let entry = &base.values().next().ok_or("empty reference")?.entry;
    let d = entry.device;
    let mut table = File::create("ranking.tsv")?;
    let mut plan = File::create("map-target.toml")?;
    writeln!(
        table,
        "mode\tsymbol\tcoordinate\treference_ns\tratio\tradius\tguarded_cost\tselected\tworst_window"
    )?;
    writeln!(
        plan,
        "worlds = {}\ndevice = {{ major = {}, minor = {}, sms = {}, warp = {} }}",
        entry.worlds, d.major, d.minor, d.sms, d.warp
    )?;
    for mode in ["deterministic", "nondeterministic"] {
        if let Some(check) = validation.get(mode)
            && !check.accepts()
        {
            println!(
                "{mode} original launch retained, predictor did not beat the constant on validation"
            );
            writeln!(plan, "\n[{mode}]")?;
        } else {
            propose(model, base, mode, &mut plan, &mut table)?;
        }
    }
    Ok(())
}

fn validate(
    model: &Model,
    base: &Dataset,
    holdout: &Dataset,
    out: &mut impl Write,
) -> Result<Checks> {
    let mut checks = Checks::new();
    if holdout.is_empty() {
        return Ok(checks);
    }
    data::check(base, holdout)?;
    writeln!(
        out,
        "mode\tsymbol\tcoordinate\tactual_ns\tbaseline_ns\tissue_ns\tlearned_ns\thybrid_ns\tcurve_ns\tissue_curve_ns\thybrid_curve_ns\tselected_ns"
    )?;
    let mut errors = [0.0; 8];
    let mut count = 0;
    for (key, series) in base {
        let baseline = series.base()?;
        let check = checks.entry(key.mode.clone()).or_default();
        for &width in holdout[key].samples.keys() {
            if width == series.entry.baseline {
                continue;
            }
            if model.support.contains(&width) {
                return Err("calibration and holdout widths overlap".into());
            }
            let estimate = model.estimate(key, series, width)?;
            let actual = holdout[key].median(width)?;
            check.observe(baseline, estimate.ratio * baseline, actual);
            write!(out, "{}\t{}\t{width}\t{actual}", key.mode, key.symbol)?;
            for (i, r) in estimate
                .ratios
                .into_iter()
                .chain([estimate.ratio])
                .enumerate()
            {
                let predicted = r * baseline;
                errors[i] += (predicted / actual - 1.0).abs();
                write!(out, "\t{predicted:.6}")?;
            }
            writeln!(out)?;
            count += 1;
        }
    }
    if count == 0 {
        return Err("no held-out alternative widths".into());
    }
    let mape = errors.map(|total| 100.0 * total / f64::from(count));
    println!(
        "{count} held-out contrasts, MAPE % [constant, issue, learned, hybrid, curve, issue curve, hybrid curve, selected] {mape:.4?}"
    );
    Ok(checks)
}

fn main() -> Result<()> {
    let partitions = env::args()
        .nth(1)
        .ok_or("missing scheduler count")?
        .parse()?;
    let base = data::load(Path::new("baseline.tsv"))?;
    let calibration = data::load(Path::new("probe.tsv"))?;
    data::check(&base, &calibration)?;
    let model = Model::fit(&base, &calibration, partitions)?;
    let holdout = data::load(Path::new("holdout.tsv"))?;
    let validation = if !holdout.is_empty() {
        validate(
            &model,
            &base,
            &holdout,
            &mut File::create("validation.tsv")?,
        )?
    } else {
        Checks::new()
    };
    select(&model, &base, &validation)
}
