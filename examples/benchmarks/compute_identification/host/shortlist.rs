// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Estimate selective measurement from two acquisitions independent of the fit.

use super::{
    Result,
    data::Split,
    model::{Case, Method, Predictors},
    validation::order,
};
use std::{
    fs::File,
    io::{BufWriter, Write},
};

#[derive(Default)]
struct Cost {
    regret: f64,
    event_ns: f64,
    saved_ns: f64,
    count: usize,
    wins: usize,
    losses: usize,
}

impl Cost {
    fn update(&mut self, order: &[usize], tune: &Case, check: &Case) {
        let winner = *order
            .iter()
            .min_by(|&&a, &&b| tune.measured[a].total_cmp(&tune.measured[b]))
            .unwrap();
        if order.len() > 1 {
            self.event_ns += order.iter().map(|&i| tune.acquisition_ns[i]).sum::<f64>();
        }
        let elapsed = check.measured[winner];
        let best = check.measured.iter().copied().fold(f64::INFINITY, f64::min);
        let saved = check.measured[order[0]] - elapsed;
        self.wins += usize::from(saved > 0.);
        self.losses += usize::from(saved < 0.);
        self.regret += (elapsed / best).ln();
        self.saved_ns += saved;
        self.count += 1;
    }

    fn write(&self, log: &mut impl Write, id: usize, method: Method, k: usize) -> Result<()> {
        let n = self.count as f64;
        let ratio = (self.regret / n).exp();
        let cost_us = self.event_ns / (n * 1000.);
        let saved = self.saved_ns / n;
        let launches = if saved > 0. {
            format!("{:.0}", (self.event_ns / self.saved_ns).ceil())
        } else {
            "NA".to_owned()
        };
        writeln!(
            log,
            "2\t{id}\t{method:?}\t{k}\t{}\t{ratio:.7}\t{}\t{}\t{cost_us:.5}\t{saved:.4}\t{launches}",
            self.count, self.wins, self.losses
        )?;
        Ok(())
    }
}

pub struct Study {
    tune: Vec<Case>,
    log: BufWriter<File>,
}

impl Study {
    pub fn start(cases: &[Case]) -> Result<Self> {
        let tune = cases
            .iter()
            .filter(|c| c.work.split() == Split::Validation)
            .cloned()
            .collect();
        let mut log = BufWriter::new(File::create_new("shortlist.tsv")?);
        writeln!(
            log,
            "tune_run\teval_run\tmethod\tcandidates\tworkloads\tslowdown\twins\tlosses\tevent_us_per_workload\tsaved_ns_per_launch\tmin_launches"
        )?;
        Ok(Self { tune, log })
    }

    pub fn score(&mut self, id: usize, model: &Predictors, cases: &[Case]) -> Result<()> {
        let held: Vec<_> = cases
            .iter()
            .filter(|c| c.work.split() == Split::Validation)
            .collect();
        if self.tune.len() != held.len() {
            return Err("validation workloads changed".into());
        }
        for method in [Method::Parametric, Method::Hybrid] {
            let mut costs: [Cost; 4] = std::array::from_fn(|_| Cost::default());
            for (tune, &check) in self.tune.iter().zip(&held) {
                if tune.work != check.work || tune.layouts != check.layouts {
                    return Err("incomparable replays".into());
                }
                let predicted = tune
                    .inputs
                    .iter()
                    .map(|x| model.estimate(method, x))
                    .collect::<Result<Vec<_>>>()?;
                let ranked = order(&predicted)?;
                for (cost, k) in costs.iter_mut().zip([1, 2, 3, ranked.len()]) {
                    cost.update(&ranked[..k], tune, check);
                }
            }
            for (cost, k) in costs.iter().zip([1, 2, 3, held[0].layouts.len()]) {
                cost.write(&mut self.log, id, method, k)?;
            }
        }
        self.log.flush()?;
        Ok(())
    }
}
