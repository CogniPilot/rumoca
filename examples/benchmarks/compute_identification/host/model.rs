// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Generated Modelica functions own the propagation, fit and prediction equations.

use super::{
    Result, contrast_batch,
    data::{self, Layout, Split, Work},
    features, grid, initialize_fit,
    regression::{Fit, Update},
    residual_batch,
};
use std::{
    collections::BTreeMap,
    fs::File,
    io::Write,
    path::Path,
    time::{Duration, Instant},
};

const GPU_SLOTS: &[(&str, &str)] = &[
    ("sm", "multiprocessors"),
    ("warp_size", "warpSize"),
    ("warps_per_sm", "warpsPerSm"),
    ("blocks_per_sm", "blocksPerSm"),
    ("registers_per_sm", "registersPerSm"),
    ("shared_per_sm", "sharedBytesPerSm"),
    ("reserved_shared", "sharedReservedBytes"),
];

#[derive(Clone)]
pub struct Machine {
    p: [f64; grid::P_LEN],
    projection: Box<[f64; 403]>,
    pub repeats: u32,
    pub hardware: BTreeMap<String, f64>,
}

fn get(p: &[f64], key: &str) -> Result<f64> {
    Ok(p[grid::p_slot(key).ok_or_else(|| format!("unknown parameter {key}"))?])
}

fn set(p: &mut [f64], key: &str, value: f64) -> Result<()> {
    p[grid::p_slot(key).ok_or_else(|| format!("unknown parameter {key}"))?] = value;
    Ok(())
}

impl Machine {
    pub fn read(dir: &Path) -> Result<Self> {
        let hardware = data::parameters(&dir.join("hardware.tsv"))?;
        let profile = data::parameters(Path::new("profile.tsv"))?;
        let mut p = grid::DEFAULT_P;
        for (key, value) in profile {
            if !get(&p, &key)?.is_finite() && key != "clockGHz" && key != "dispatchNs" {
                return Err(format!("{key} comes from the measurement").into());
            }
            set(&mut p, &key, value)?;
        }
        for &(name, key) in GPU_SLOTS {
            let predicted = get(&p, &format!("grid.gpu.{key}"))?;
            if hardware.get(name) != Some(&predicted) {
                return Err(format!(
                    "GPU profile mismatch for {key}: expected {predicted}, measured {:?}",
                    hardware.get(name)
                )
                .into());
            }
        }
        for (slot, key) in [("registers", "registers"), ("sharedBytes", "shared")] {
            set(
                &mut p,
                slot,
                *hardware.get(key).ok_or("missing kernel resource count")?,
            )?;
        }
        if hardware.get("local") != Some(&0.) {
            return Err("unmodelled local storage in probe".into());
        }
        let repeats = *hardware.get("repeats").ok_or("missing repeat count")?;
        if repeats.fract() != 0. {
            return Err("invalid repeat count".into());
        }
        let (matrix, _) = initialize_fit::apply(1.).map_err(|e| format!("projection {e:?}"))?;
        let projection = matrix
            .into_boxed_slice()
            .try_into()
            .map_err(|_| "wrong projection shape")?;
        Ok(Self {
            p,
            projection,
            repeats: repeats as u32,
            hardware,
        })
    }

    pub fn describe(&self, work: Work, layout: Layout) -> Result<Basis> {
        let mut p = self.p;
        for (key, value) in [
            ("groups", work.groups),
            ("points", work.points),
            ("depth", work.depth),
            ("lanes", layout.lanes),
            ("threads", layout.threads),
            ("residentLimit", layout.resident),
        ] {
            set(&mut p, key, value.into())?;
        }
        grid::init_params(&mut p).map_err(|e| format!("initialization {e:?}"))?;
        if !p.iter().all(|x| x.is_finite()) {
            return Err("missing grid inputs".into());
        }
        let mut y = [0.; grid::Y_LEN];
        grid::refresh_algebraics(0., &mut y, &p).map_err(|e| format!("execution time {e:?}"))?;
        let slot = |name| grid::y_slot(name).ok_or("missing execution time output");
        let value = |name| slot(name).map(|i| y[i]);
        let resident = value("resident")?;
        if resident <= 0. || resident != f64::from(layout.resident) {
            return Err(format!("invalid layout {layout:?}: Modelica resident={resident}").into());
        }
        let offset = slot("shape")?;
        let shape = &y[offset..offset + 12].try_into()?;
        let start = slot("service")?;
        let service = &y[start..start + 11].try_into()?;
        let (linear, hidden, base) = features::apply(
            shape,
            value("issueNs")?,
            value("memoryNs")?,
            value("dependencyNs")?,
            get(&p, "dispatchNs")?,
            &self.projection,
            service,
        )
        .map_err(|e| format!("basis {e:?}"))?;
        let raw = value("estimatedNs")?;
        if !(raw > 0.
            && base > 0.
            && linear
                .iter()
                .chain(&hidden)
                .chain(&[raw, base])
                .all(|x| x.is_finite()))
        {
            return Err("invalid probe descriptor".into());
        }
        Ok(Basis {
            linear,
            hidden,
            base,
            raw,
        })
    }
}

#[derive(Clone)]
pub struct Basis {
    linear: [f64; 32],
    hidden: [f64; 32],
    base: f64,
    raw: f64,
}

#[derive(Debug, Clone, Copy)]
pub enum Residual {
    Local,
    Expert,
}

#[derive(Clone)]
pub struct Case {
    pub work: Work,
    pub layouts: Vec<Layout>,
    pub measured: Vec<f64>,
    pub acquisition_ns: Vec<f64>,
    pub inputs: Vec<Basis>,
}

impl Case {
    pub fn reproject(&mut self, residual: Residual) -> Result<()> {
        for input in &mut self.inputs {
            let (local, expert) = residual_batch::apply(&input.linear, &input.hidden)
                .map_err(|e| format!("alternative neural feature {e:?}"))?;
            input.hidden = match residual {
                Residual::Local => local,
                Residual::Expert => expert,
            };
        }
        Ok(())
    }
}

pub fn cases(machine: &Machine, root: &Path, test: bool) -> Result<Vec<Case>> {
    let examples = data::read(root, machine.repeats, test)?;
    examples
        .into_iter()
        .map(|(work, observations)| {
            let layouts = observations
                .iter()
                .map(|row| row.layout)
                .collect::<Vec<_>>();
            let inputs = layouts
                .iter()
                .map(|&l| machine.describe(work, l))
                .collect::<Result<Vec<_>>>()?;
            let measured = observations.iter().map(|o| o.ns).collect();
            let acquisition_ns = observations.iter().map(|o| o.acquisition_ns).collect();
            Ok(Case {
                work,
                layouts,
                measured,
                inputs,
                acquisition_ns,
            })
        })
        .collect()
}

impl Update {
    fn relative(&mut self, case: &Case, predictor: &Predictors, method: Method) -> Result<()> {
        let mut inputs = [0.; 11 * 32];
        let mut prior = [1.; 11];
        let ns: &[f64; 11] = case.measured.as_slice().try_into()?;
        for (i, x) in case.inputs.iter().enumerate() {
            let (row, base) = match method {
                Method::Parametric => (&x.linear, x.base),
                Method::Neural => (&x.hidden, 1.),
                Method::Hybrid => (&x.hidden, predictor.estimate(Method::Parametric, x)?),
                _ => return Err("expected a learned predictor".into()),
            };
            prior[i] = base;
            inputs[32 * i..32 * (i + 1)].copy_from_slice(row);
        }
        let (centered, ratios) = contrast_batch::apply(&inputs, ns, &prior)
            .map_err(|e| format!("relative targets {e:?}"))?;
        for (x, y) in centered.chunks_exact(32).zip(ratios) {
            self.observe(x.try_into()?, y, 1.)?;
        }
        Ok(())
    }
}

impl Fit {
    fn learn<'a>(
        cases: &'a [Case],
        features: impl Fn(&'a Basis) -> Result<(&'a [f64; 32], f64)>,
    ) -> Result<(Self, Duration)> {
        let start = Instant::now();
        let mut update = Update::new(1.)?;
        for case in cases.iter().filter(|c| c.work.split() == Split::Fit) {
            for (sample, &ns) in case.inputs.iter().zip(&case.measured) {
                let (x, base) = features(sample)?;
                update.observe(x, ns, base)?;
            }
        }
        Ok((update.estimate, start.elapsed()))
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Method {
    Fixed,
    Raw,
    Parametric,
    Neural,
    Hybrid,
}

pub const METHODS: [Method; 5] = [
    Method::Fixed,
    Method::Raw,
    Method::Parametric,
    Method::Neural,
    Method::Hybrid,
];

#[derive(Clone)]
pub struct Predictors {
    pub analytic: Fit,
    pub neural: Fit,
    pub hybrid: Fit,
    pub fixed: usize,
}

impl Predictors {
    pub fn train(cases: &[Case], fixed: usize) -> Result<(Self, [Duration; 3])> {
        let (analytic, t1) = Fit::learn(cases, |x| Ok((&x.linear, x.base)))?;
        let (neural, t2) = Fit::learn(cases, |x| Ok((&x.hidden, 1000.)))?;
        let (hybrid, t3) = Fit::learn(cases, |x| {
            Ok((&x.hidden, analytic.predict(&x.linear, x.base)?))
        })?;
        Ok((
            Self {
                analytic,
                neural,
                hybrid,
                fixed,
            },
            [t1, t2, t1 + t3],
        ))
    }

    pub fn relative(&self, cases: &[Case], method: Method) -> Result<Self> {
        let mut update = Update::new(1.)?;
        for case in cases.iter().filter(|c| c.work.split() == Split::Fit) {
            update.relative(case, self, method)?;
        }
        let mut result = self.clone();
        match method {
            Method::Parametric => result.analytic = update.estimate,
            Method::Neural => result.neural = update.estimate,
            Method::Hybrid => result.hybrid = update.estimate,
            _ => return Err("invalid relative estimator".into()),
        }
        Ok(result)
    }

    pub fn save(&self, output: &mut File) -> Result<()> {
        for (key, fit) in [
            ("parametric", &self.analytic),
            ("neural", &self.neural),
            ("hybrid", &self.hybrid),
        ] {
            writeln!(output, "{key} = {:?}", fit.weights)?;
        }
        Ok(())
    }

    pub fn estimate(&self, method: Method, x: &Basis) -> Result<f64> {
        match method {
            Method::Fixed => Err("fixed uses no per-instance estimates".into()),
            Method::Raw => Ok(x.raw),
            Method::Parametric => self.analytic.predict(&x.linear, x.base),
            Method::Neural => self.neural.predict(&x.hidden, 1000.),
            Method::Hybrid => self
                .hybrid
                .predict(&x.hidden, self.analytic.predict(&x.linear, x.base)?),
        }
    }
}
