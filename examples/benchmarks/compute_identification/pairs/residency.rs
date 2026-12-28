// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Fit the marginal response to launch occupancy on a single compiled graph.
//! Recheck the proposed pair after deployment, with both changes applied.

use super::{
    Result,
    data::{Case, Plan, Trial, median},
    holdout::Order,
    regression::Update,
    residency_contrast,
};
use std::{
    collections::{BTreeMap, BTreeSet},
    fs::{self, File},
    io::Write,
    ops::Range,
    path::Path,
};

type Curves = BTreeMap<[u32; 2], f64>;
type Choices = [BTreeSet<u32>; 2];

pub(super) fn baseline(trial: &Trial) -> [u32; 2] {
    trial.used.map(|a| a[3])
}

fn curves(raw: &str, full: [u32; 2]) -> Result<Curves> {
    let series = super::paired::observations(raw, full)?;
    let reference = median(series[&full].values().copied().collect())?;
    let mut ratios = BTreeMap::new();
    for (&blocks, times) in &series {
        if blocks[0] != full[0] && blocks[1] != full[1] {
            return Err("joint change in a single-stage contrast".into());
        }
        ratios.insert(
            blocks,
            median(times.values().copied().collect())? / reference,
        );
    }
    Ok(ratios)
}

fn features(trial: &Trial, case: &Case, stage: usize, cap: u32) -> Result<[f64; 32]> {
    let hw = trial.device.hw;
    let original = trial.used[stage][3];
    // The capture reader checks exactly one warp and one block per instance.
    let layout = [
        case.worlds,
        1,
        hw.multiprocessors,
        hw.register_partitions,
        original,
        cap.min(original),
    ]
    .map(f64::from);
    let share = case.stages[stage] / case.stages.iter().sum::<f64>();
    let (contrast,) = residency_contrast::apply(&layout, share)
        .map_err(|e| format!("residency features {e:?}"))?;
    Ok(contrast)
}

struct Response {
    fit: [Update; 2],
    choices: Choices,
}

impl Response {
    fn calibrate(input: &Path, trial: &Trial) -> Result<Option<Self>> {
        let root = input.join("trial-000");
        let mut model = Self {
            fit: [Update::new(1.)?, Update::new(1.)?],
            choices: Default::default(),
        };
        let mut count = 0;
        for (name, case) in &trial.cases {
            let path = root.join(name).join("residency.tsv");
            if !path.try_exists()? {
                continue;
            }
            let rows = curves(&fs::read_to_string(path)?, baseline(trial))?;
            let options = model.observe(trial, case, &rows)?;
            // Tiny grids can already satisfy some ceilings without any
            // change in launch parameters. Those options have no observation.
            for (observed, limits) in model.choices.iter_mut().zip(options) {
                observed.extend(limits);
            }
            count += 1;
        }
        if count == 0 {
            return Ok(None);
        }
        if count != trial.cases.len() {
            return Err("incomplete residency calibration".into());
        }
        Ok(Some(model))
    }

    fn observe(&mut self, trial: &Trial, case: &Case, curves: &Curves) -> Result<Choices> {
        let full = baseline(trial);
        let mut observed = [BTreeSet::new(), BTreeSet::new()];
        for (&blocks, &time) in curves {
            if let Some(i) = (0..2).find(|&i| blocks[i] != full[i]) {
                let x = features(trial, case, i, blocks[i])?;
                self.fit[i].observe(&x, time, 1.)?;
                observed[i].insert(blocks[i]);
            }
        }
        Ok(observed)
    }

    fn predict(&self, trial: &Trial, case: &Case, stage: usize, cap: u32) -> Result<f64> {
        self.fit[stage]
            .estimate
            .predict(&features(trial, case, stage, cap)?, 1.)
    }

    fn rank(&self, trial: &Trial, output: &mut impl Write) -> Result<[u32; 2]> {
        let mut choice = [0; 2];
        for (stage, limits) in self.choices.iter().enumerate() {
            let mut best = 1.;
            for &limit in limits.iter().rev() {
                if limit >= trial.used[stage][3] {
                    continue;
                }
                let scores = trial
                    .cases
                    .values()
                    .map(|case| self.predict(trial, case, stage, limit))
                    .collect::<Result<Vec<_>>>()?;
                let mean = (scores.iter().map(|v| v.ln()).sum::<f64>() / scores.len() as f64).exp();
                let worst = scores.into_iter().fold(0.0_f64, f64::max);
                writeln!(output, "{stage}\t{limit}\t{mean}\t{worst}")?;
                if mean < best && worst <= 1. {
                    best = mean;
                    choice[stage] = limit;
                }
            }
        }
        Ok(choice)
    }
}

pub(super) fn propose(input: &Path, trials: &[Trial], best: Plan) -> Result<()> {
    let Some(model) = Response::calibrate(input, &trials[0])? else {
        return Ok(());
    };
    let id = trials
        .iter()
        .position(|trial| trial.plan == best)
        .ok_or("missing incumbent")?;
    let mut out = File::create("residency-ranking.tsv")?;
    writeln!(out, "stage\tblocks_per_sm\tgraph_ratio\tworst_ratio")?;
    let [a, b] = model.rank(&trials[id], &mut out)?;
    fs::write("residency-choice.tsv", format!("{id}\t{a}\t{b}\n"))?;
    Ok(())
}

pub(super) fn holdout(input: &Path, first: &Trial, ids: Range<u32>) -> Result<()> {
    let Some(model) = Response::calibrate(input, first)? else {
        return Ok(());
    };
    let mut out = File::create("residency-holdout.tsv")?;
    writeln!(
        out,
        "trial\tcase\tstage\tlimit\tpredicted_ratio\tmeasured_ratio"
    )?;
    let mut report = File::create("residency-holdout-summary.tsv")?;
    writeln!(
        report,
        "trial\tcase\tstage\tcaps\tconstant_mape_pct\tmape_pct\tconcordant\tdiscordant\ttied\tchosen_cap\tchosen_ratio\tbest_ratio\tregret_pct"
    )?;
    for id in ids {
        let trial = Trial::read(input, id)?;
        trial.check(first)?;
        let root = input.join(format!("trial-{id:03}"));
        // Predict using the unperturbed graph before reading its responses.
        let chosen = model.rank(&trial, &mut std::io::sink())?;
        for (name, case) in &trial.cases {
            let path = root.join(name).join("residency.tsv");
            if path.try_exists()? {
                let raw = fs::read_to_string(path)?;
                let samples = curves(&raw, baseline(&trial))?;
                for (stage, limit) in chosen.iter().enumerate() {
                    let key = format!("{id}\t{name}\t{stage}");
                    let mut curve = BTreeMap::new();
                    for (&caps, &actual) in &samples {
                        let cap = caps[stage];
                        if cap < trial.used[stage][3] {
                            let pred = model.predict(&trial, case, stage, cap)?;
                            writeln!(out, "{key}\t{cap}\t{pred}\t{actual}")?;
                            curve.insert(cap, (pred, actual));
                        }
                    }
                    summarize(&mut report, &key, &curve, *limit, case.worlds)?;
                }
            }
        }
    }
    Ok(())
}

fn summarize(
    out: &mut impl Write,
    key: &str,
    curve: &BTreeMap<u32, (f64, f64)>,
    choice: u32,
    blocks: u32,
) -> Result<()> {
    let count = curve.len();
    if count == 0 {
        return Ok(());
    }
    let mut order = Order::default();
    let mut constant = 0.;
    let mut error = 0.;
    let mut best: f64 = 1.;
    for (&cap, &(predicted, actual)) in curve {
        best = best.min(actual);
        constant += (1. / actual - 1.).abs();
        error += (predicted / actual - 1.).abs();
        for (_, &(p, a)) in curve.range(..cap) {
            order.record(predicted - p, actual - a);
        }
    }
    let mape = |sum| 100. * sum / count as f64;
    let applied = if choice == 0 || choice >= blocks {
        1.
    } else {
        curve.get(&choice).map_or(f64::NAN, |&(_, v)| v)
    };
    writeln!(
        out,
        "{key}\t{count}\t{}\t{}\t{}\t{}\t{}\t{choice}\t{applied}\t{best}\t{}",
        mape(constant),
        mape(error),
        order.concordant,
        order.discordant,
        order.tied,
        100. * (applied / best - 1.)
    )?;
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn score_changes_against_the_same_unrestricted_reference() {
        let curve = BTreeMap::from([(8, (1., 2.)), (9, (1., 0.8)), (10, (2., 1.2))]);
        let mut out = Vec::new();
        summarize(&mut out, "test", &curve, 0, 4096).unwrap();
        let report = String::from_utf8(out).unwrap();
        let row = report.trim_end().split('\t').collect::<Vec<_>>();
        assert_eq!(&row[4..], &["1", "1", "1", "0", "1", "0.8", "25"]);
    }

    #[test]
    fn missing_rounds_unbound_caps_and_joint_changes_fail() {
        let base = "header\n12 9 0 0 0 99\n12 9 0 0 1 100\n12 9 0 0 2 134\n";
        let valid = "10 9 17 0 0 98\n10 9 17 0 1 90\n10 9 17 0 2 96\n";
        let checked = format!("{base}{valid}");
        assert_eq!(curves(&checked, [12, 9]).unwrap()[&[10, 9]], 0.96);
        for bad in [
            "10 9 17 0 2 96",
            "10 9 17 0 3 96",
            "10 8 17 31 0 96",
            "12 8 0 0 0 96",
            "12 9 0 0 3 99",
        ] {
            assert!(curves(&format!("{checked}{bad}"), [12, 9]).is_err());
        }
    }

    #[test]
    fn a_ceiling_above_the_grid_demand_has_zero_effect() {
        for blocks in [1., 82., 164.] {
            let (x,) = residency_contrast::apply(&[blocks, 1., 82., 4., 12., 2.], 0.63).unwrap();
            assert_eq!(x, [0.; 32]);
        }
        let (x,) = residency_contrast::apply(&[165., 1., 82., 4., 12., 2.], 0.63).unwrap();
        assert!(x[0] > 0.);
    }
}
