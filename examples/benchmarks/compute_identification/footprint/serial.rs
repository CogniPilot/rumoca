// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Rank intact deployments of a serial sequence. The caller certifies that
//! stage intervals partition the work and that a variant ID names one build.

use super::{Family, Prediction, Result, anchor, data::Acquisition};
use std::{
    collections::{BTreeMap, BTreeSet},
    fmt::Write,
};

struct Cost {
    ns: [f64; 3],
    measured: Option<f64>,
}

pub(super) struct Sequence<'a> {
    anchor: &'a str,
    prices: BTreeMap<&'a str, Cost>,
}

impl<'a> Sequence<'a> {
    pub(super) fn new(inputs: &'a Acquisition) -> Result<Self> {
        let first = inputs.values().next().ok_or("no stages")?;
        let mut stages = BTreeSet::new();
        let mut deployment = None;
        for (key, family) in inputs {
            let (prefix, _) = key.rsplit_once('\t').ok_or("missing exposure")?;
            let (context, stage) = prefix.rsplit_once('\t').ok_or("missing stage")?;
            if deployment.is_some_and(|other| other != context) || !stages.insert(stage) {
                return Err("expected one deployment with distinct serial stages".into());
            }
            deployment = Some(context);
            if !family
                .iter()
                .map(|(id, row)| (id, &row.split))
                .eq(first.iter().map(|(id, row)| (id, &row.split)))
            {
                return Err("expected matching variants and splits across stages".into());
            }
        }
        Ok(Self {
            anchor: anchor(first)?.0,
            prices: BTreeMap::new(),
        })
    }

    pub(super) fn add(
        &mut self,
        family: &'a Family,
        predictions: &[Prediction<'a>],
        ratios: Option<&BTreeMap<&str, f64>>,
    ) -> Result<()> {
        let ns = family[self.anchor].elapsed.ok_or("missing anchor time")?;
        self.accumulate(self.anchor, [ns; 3], Some(ns))?;
        for p in predictions {
            let [_, prior, fitted] = p.estimates;
            let ratio = match ratios {
                Some(map) => *map.get(p.variant).ok_or("missing matched grid estimate")?,
                None => 0.,
            };
            self.accumulate(p.variant, [prior, fitted, ratio], p.measured)?;
        }
        Ok(())
    }

    fn accumulate(&mut self, id: &'a str, delta: [f64; 3], measured: Option<f64>) -> Result<()> {
        let t = self.prices.entry(id).or_insert_with(|| Cost {
            ns: [0.; 3],
            measured: Some(0.),
        });
        for (sum, value) in t.ns.iter_mut().zip(delta) {
            *sum += value;
        }
        t.measured = t.measured.zip(measured).map(|(a, b)| a + b);
        if t.ns.iter().any(|t| !t.is_finite()) || t.measured.is_some_and(|t| !t.is_finite()) {
            return Err("non-finite stage sum".into());
        }
        Ok(())
    }

    pub(super) fn report(&self, paired: bool) -> Result<String> {
        let mut out = String::from(
            "model\trank\tvariant\tpredicted_ns\telapsed_ns\tprobes\tbest_measured_ns\tregret_pct\n",
        );
        let models = ["prior", "fitted", "ratio"];
        for (i, name) in models
            .into_iter()
            .enumerate()
            .take(if paired { 3 } else { 2 })
        {
            self.rank(&mut out, i, name)?;
        }
        Ok(out)
    }

    fn rank(&self, out: &mut String, index: usize, model: &str) -> Result<()> {
        let mut bids: Vec<_> = self.prices.iter().collect();
        bids.sort_by(|(a, x), (b, y)| {
            x.ns[index]
                .total_cmp(&y.ns[index])
                .then_with(|| (**a != self.anchor).cmp(&(**b != self.anchor)))
        });
        // Labels only enter after fixing the entire probe order. Even the
        // first new measurement competes against the already timed control.
        let mut best = self.prices[self.anchor].measured.ok_or("missing control")?;
        let optimum = bids
            .iter()
            .try_fold(best, |v, (_, cost)| Some(v.min(cost.measured?)));
        let mut probes = 0;
        for (i, (&id, cost)) in bids.into_iter().enumerate() {
            probes += usize::from(id != self.anchor);
            let label = cost
                .measured
                .map_or_else(|| "-".to_owned(), |t| t.to_string());
            write!(
                out,
                "{model}\t{}\t{id}\t{}\t{label}\t{probes}\t",
                i + 1,
                cost.ns[index]
            )?;
            if let Some(optimum) = optimum {
                best = best.min(cost.measured.ok_or("incomplete labels")?);
                let regret = 100. * (best / optimum - 1.);
                if !regret.is_finite() {
                    return Err("non-finite ranking regret".into());
                }
                writeln!(out, "{best}\t{regret}")?;
            } else {
                writeln!(out, "-\t-")?;
            }
        }
        Ok(())
    }
}
