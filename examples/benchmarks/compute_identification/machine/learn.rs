// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Validate independently per measurement family. The generated Modelica functions own
//! the features, fitting updates, and inference for all three regressors.

use super::{
    Result, cache_features,
    cases::Split,
    data::{Cell, Data, LINKS, Sample},
    features, fit_link, initialize_fit, map_features,
    regression::{Fit, Update},
    transfer_features,
};
use std::{
    collections::{BTreeMap, BTreeSet},
    fs::File,
    io::Write,
    time::Instant,
};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum Method {
    Parametric,
    Neural,
    Hybrid,
}

pub(crate) const METHODS: [Method; 3] = [Method::Parametric, Method::Neural, Method::Hybrid];

pub(crate) struct Calibration {
    projection: Box<[f64; 403]>,
    pub anchors: BTreeMap<String, (f64, f64)>,
}

pub(crate) struct Features {
    analytic: [f64; 32],
    hidden: [f64; 32],
    base: f64,
}

fn fit_anchors(rows: &[Sample], kind: &str) -> Result<(f64, f64)> {
    let mut training = rows
        .iter()
        .filter(|r| r.cell.kind == kind && r.cell.split() == Split::Train)
        .collect::<Vec<_>>();
    training.sort_by_key(|s| s.cell.bytes);
    let small = training.first().ok_or("no small anchor")?;
    let large = training.last().ok_or("no large anchor")?;
    if small.ns >= large.ns || small.cell.bytes >= large.cell.bytes {
        return Err("nonincreasing link anchors".into());
    }
    let (fixed, rate) = fit_link::apply(
        small.cell.bytes as f64,
        large.cell.bytes as f64,
        small.ns,
        large.ns,
    )
    .map_err(|_| "invalid transfer calibration")?;
    if !(fixed.is_finite() && fixed >= 0. && rate.is_finite() && rate > 0.) {
        return Err("invalid link model".into());
    }
    Ok((fixed, rate))
}

impl Calibration {
    pub fn train(data: &Data) -> Result<Self> {
        let (projection, _) = initialize_fit::apply(1.).map_err(|_| "invalid projection")?;
        let projection = projection
            .into_boxed_slice()
            .try_into()
            .map_err(|_| "wrong projection shape")?;
        let mut anchors = BTreeMap::new();
        if !data.device.is_empty() {
            for kind in LINKS {
                anchors.insert(kind.to_string(), fit_anchors(&data.rows, kind)?);
            }
        }
        Ok(Self {
            projection,
            anchors,
        })
    }

    pub fn describe(&self, data: &Data, x: &Cell) -> Result<Features> {
        let cpu = data.cpu(x.cpu);
        let bytes = x.bytes as f64;
        let (analytic, shape, base) = match x.kind.as_str() {
            "chase" | "stream" | "strided" => {
                let peers = x
                    .workers
                    .iter()
                    .filter(|&&id| data.cpu(id).domain == cpu.domain)
                    .count();
                cache_features::apply(
                    bytes,
                    cpu.l1 as f64,
                    cpu.l2 as f64,
                    cpu.l3 as f64,
                    peers as f64,
                    x.workers.len() as f64,
                    cpu.line as f64,
                )
                .map_err(|_| "cache features")?
            }
            "cpu_map" => map_features::apply(bytes / 8., x.depth as f64, cpu.l2 as f64, 1., 0.)
                .map_err(|_| "CPU map features")?,
            "gpu_map" => map_features::apply(
                bytes / 8.,
                x.depth as f64,
                data.device["l2"] as f64,
                data.device["resident"] as f64 * 128.,
                1.,
            )
            .map_err(|_| "GPU map features")?,
            kind => {
                let &(fixed, rate) = self.anchors.get(kind).ok_or("unknown transfer")?;
                transfer_features::apply(bytes, fixed, rate, cpu.l3 as f64)
                    .map_err(|_| "transfer features")?
            }
        };
        let (_, hidden, _) = features::apply(&shape, 1., 1., 1., 1., &self.projection, &[0.; 11])
            .map_err(|_| "hidden features")?;
        if base <= 0. || !base.is_finite() || !analytic.iter().chain(&hidden).all(|x| x.is_finite())
        {
            return Err("nonfinite feature".into());
        }
        Ok(Features {
            analytic,
            hidden,
            base,
        })
    }
}

pub(crate) struct Model {
    analytic: Fit,
    neural: Fit,
    hybrid: Fit,
    pub chosen: Method,
}

impl Model {
    pub fn predict(&self, x: &Features, method: Method) -> Result<f64> {
        match method {
            Method::Parametric => self.analytic.predict(&x.analytic, x.base),
            Method::Neural => self.neural.predict(&x.hidden, 1.),
            Method::Hybrid => self
                .hybrid
                .predict(&x.hidden, self.analytic.predict(&x.analytic, x.base)?),
        }
    }

    fn fit(rows: &[(&Sample, Features)], penalty: f64) -> Result<Self> {
        let mut analytic = Update::new(penalty)?;
        let mut neural = Update::new(penalty)?;
        let training = rows.iter().filter(|(s, _)| s.cell.split() == Split::Train);
        for (s, x) in training.clone() {
            analytic.observe(&x.analytic, s.ns, x.base)?;
            neural.observe(&x.hidden, s.ns, 1.)?;
        }
        let mut hybrid = Update::new(penalty)?;
        for (s, x) in training {
            hybrid.observe(
                &x.hidden,
                s.ns,
                analytic.estimate.predict(&x.analytic, x.base)?,
            )?;
        }
        Ok(Self {
            analytic: analytic.estimate,
            neural: neural.estimate,
            hybrid: hybrid.estimate,
            chosen: Method::Parametric,
        })
    }

    fn select(&mut self, rows: &[(&Sample, Features)]) -> Result<f64> {
        let mut best = f64::INFINITY;
        for method in METHODS {
            let mut loss = 0.;
            let mut count = 0;
            for (s, x) in rows
                .iter()
                .filter(|(s, _)| s.cell.split() == Split::Validate)
            {
                loss += (self.predict(x, method)? / s.ns).ln().abs();
                count += 1;
            }
            if count == 0 {
                return Err("no validation cells".into());
            }
            loss /= count as f64;
            if loss < best {
                best = loss;
                self.chosen = method;
            }
        }
        Ok(best)
    }

    fn save(&self, out: &mut File, kind: &str, penalty: f64) -> Result<()> {
        writeln!(
            out,
            "\n[{kind}]\nmethod = \"{:?}\"\nridge = {penalty}",
            self.chosen
        )?;
        for (key, fit) in [
            ("parametric", &self.analytic),
            ("neural", &self.neural),
            ("hybrid", &self.hybrid),
        ] {
            writeln!(out, "{key} = {:?}", fit.weights)?;
        }
        Ok(())
    }
}

pub(crate) struct Models {
    pub cal: Calibration,
    pub models: BTreeMap<String, Model>,
}

impl Models {
    pub fn train(data: &Data) -> Result<Self> {
        let cal = Calibration::train(data)?;
        let mut out = File::create_new("machine.toml")?;
        writeln!(
            out,
            "version = 1\narithmetic = \"binary64\"\nprimary_cpu = {}",
            data.cpus[0].id
        )?;
        let mut models = BTreeMap::new();
        let kinds = data
            .rows
            .iter()
            .map(|s| s.cell.kind.as_str())
            .collect::<BTreeSet<_>>();
        let mut log = File::create_new("fit.tsv")?;
        writeln!(
            log,
            "kind\ttraining\tvalidation\tpenalty\tmethod\tvalidation_log_mae\tfit_us"
        )?;
        for kind in kinds {
            let rows = data
                .rows
                .iter()
                .filter(|r| r.cell.kind == kind && r.cell.split() != Split::Test)
                .map(|r| Ok((r, cal.describe(data, &r.cell)?)))
                .collect::<Result<Vec<_>>>()?;
            let train = rows
                .iter()
                .filter(|(s, _)| s.cell.split() == Split::Train)
                .count();
            let mut best = None;
            let mut loss = f64::INFINITY;
            let start = Instant::now();
            for penalty in [0.001, 0.03, 1.] {
                let mut model = Model::fit(&rows, penalty)?;
                let value = model.select(&rows)?;
                if value < loss {
                    loss = value;
                    best = Some((model, penalty));
                }
            }
            let elapsed = start.elapsed().as_micros();
            let (model, penalty) = best.ok_or("model selection failed")?;
            writeln!(
                log,
                "{kind}\t{train}\t{}\t{penalty}\t{:?}\t{loss:.7}\t{elapsed}",
                rows.len() - train,
                model.chosen
            )?;
            model.save(&mut out, kind, penalty)?;
            if let Some((setup, rate)) = cal.anchors.get(kind) {
                writeln!(out, "setup_ns = {setup}\nbytes_per_ns = {rate}")?;
            }
            models.insert(kind.to_owned(), model);
        }
        Ok(Self { cal, models })
    }

    pub fn cost(&self, data: &Data, kind: &str, bytes: usize, depth: usize) -> Result<u64> {
        let cell = Cell::new(kind, data.cpus[0].id, bytes, depth);
        let model = self.models.get(kind).ok_or("missing cost model")?;
        let ns = model.predict(&self.cal.describe(data, &cell)?, model.chosen)?;
        if ns >= u64::MAX as f64 {
            return Err("predicted interval out of range".into());
        }
        Ok(ns.round().max(1.) as u64)
    }
}
