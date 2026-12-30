// SPDX-License-Identifier: Apache-2.0
use super::{Args, Result, Rows};
use rumoca_lab::timing::identification::{Ablation, ablate_with_prior};
use std::collections::BTreeMap;

#[derive(Default)]
struct Scores {
    train: usize,
    test: usize,
    log_errors: [f64; 4],
}

impl Scores {
    fn add(&mut self, r: Ablation) {
        self.train += r.training_sizes;
        self.test += r.held_out_sizes;
        let pct = [
            r.prior_percent,
            r.linear_percent,
            r.parametric_percent,
            r.hybrid_percent,
        ];
        for (sum, error) in self.log_errors.iter_mut().zip(pct) {
            *sum += (error / 100.).ln_1p() * r.held_out_sizes as f64;
        }
    }
    fn show(&self, basis: &str, route: &str, layout: &str, penalty: &str, tie_pp: f64) {
        let [raw, linear, model, hybrid] = self
            .log_errors
            .map(|sum| 100. * (sum / self.test as f64).exp_m1());
        let outcome = outcome(model, hybrid, tie_pp);
        println!(
            "{basis}\t{route}\t{layout}\t{}\t{}\t{penalty}\t{raw:.4}\t{linear:.4}\t{model:.4}\t{hybrid:.4}\t{outcome}",
            self.train, self.test
        );
    }
}

fn outcome(model: f64, hybrid: f64, tie_pp: f64) -> &'static str {
    if (model - hybrid).abs() <= tie_pp {
        "unresolved"
    } else if hybrid < model {
        "improved"
    } else {
        "worse"
    }
}

pub(super) fn print(rows: &Rows, args: &Args) -> Result<()> {
    if rows.is_empty() {
        return Err("no eligible trials".into());
    }
    eprintln!(
        "Tie band ±{} percentage points. CPU L2 {:?}, GPU L2 {:?}, thread count {:?}, resident lanes {:?}",
        args.tie_pp, args.l2_bytes, args.gpu_l2_bytes, args.gpu_width, args.gpu_resident_lanes
    );
    let mut totals = BTreeMap::<(&str, &str), Scores>::new();
    println!(
        "basis\troute\tlayout\ttrain\ttest\tpenalty\tprior_pct\tlinear_pct\tparametric_pct\thybrid_pct\tresidual"
    );
    for ((route, layout), [training, test]) in rows {
        let facts = args.facts(route, layout);
        for basis in ["endpoints", "physical"] {
            let physical = basis == "physical";
            if physical && facts.is_none() {
                continue;
            }
            let prior = if physical { facts } else { None };
            let r = ablate_with_prior(training, test, prior)
                .ok_or_else(|| format!("invalid {route} {layout} trials for {basis}, check durations, coverage and split"))?;
            let mut summary = Scores::default();
            summary.add(r);
            summary.show(basis, route, layout, &r.penalty.to_string(), args.tie_pp);
            for group in [route.as_str(), "all"] {
                totals.entry((basis, group)).or_default().add(r);
            }
        }
    }
    for ((basis, route), summary) in totals {
        summary.show(basis, route, "total", "-", args.tie_pp);
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn timer_ties_have_no_winner() {
        assert_eq!(outcome(2., 2., 0.), "unresolved");
        assert_eq!(outcome(2., 2.1, 1.), "unresolved");
        assert_eq!(outcome(3., 1.9, 1.), "improved");
        assert_eq!(outcome(1.9, 3., 1.), "worse");
    }
}
