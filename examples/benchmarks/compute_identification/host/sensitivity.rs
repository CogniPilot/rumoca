// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

//! Screen legal map layouts with a pullback at a measured baseline.
//! A directional score is only a proposal. Re-evaluate the complete
//! predictor on each shortlisted layout before comparing durations.
//! The multi-candidate refinement is inspired by Zhao et al., Felix,
//! ASPLOS 2024, https://doi.org/10.1145/3620666.3651348.

use super::{
    Result,
    data::Split,
    features,
    model::{Case, Machine, Method, Predictors, Service},
    scores::choose,
};
use std::{
    fs::File,
    io::{BufWriter, Write},
    time::Instant,
};

pub(super) struct Derivative {
    pub value: f64,
    pub primary: [f64; 32],
    pub residual: Option<[f64; 32]>,
    shape: [f64; 12],
    time: [f64; 4],
    service: [f64; 11],
}

impl Derivative {
    pub fn at(model: &Predictors, method: Method, point: &Service<'_>, seed: f64) -> Result<Self> {
        let pb = model.duration_vjp(method, &point.basis()?, seed)?;
        let zero = [0.; 32];
        let (linear, hidden, base) = match method {
            Method::Neural => (&zero, &pb.primary.features, 0.),
            Method::Parametric | Method::Hybrid => (
                &pb.primary.features,
                pb.residual.as_ref().map_or(&zero, |r| &r.features),
                pb.primary.base,
            ),
            Method::Fixed | Method::Raw => return Err("expected a fitted method".into()),
        };
        let [issue, memory, dependency, dispatch] = point.time;
        let (_, _, _, shape, a, b, c, d, _, service) = features::reverse::apply(
            &point.shape,
            issue,
            memory,
            dependency,
            dispatch,
            point.projection,
            &point.service,
            linear,
            hidden,
            base,
        )
        .map_err(|e| format!("feature pullback {e:?}"))?;
        let time = [a, b, c, d];
        if !shape
            .iter()
            .chain(&time)
            .chain(&service)
            .all(|v| v.is_finite())
        {
            return Err("nonfinite service sensitivity".into());
        }
        Ok(Self {
            value: pb.value(),
            primary: pb.primary.weights,
            residual: pb.residual.map(|r| r.weights),
            shape,
            time,
            service,
        })
    }

    // The projection, weights and hardware stay fixed. Both endpoints use
    // the grid model's exact admission, tail, residency and service counts.
    pub fn toward(&self, from: &Service<'_>, to: &Service<'_>) -> Result<f64> {
        let change = |g: &[f64], a: &[f64], b: &[f64]| {
            g.iter()
                .zip(a)
                .zip(b)
                .map(|((&d, &x), &y)| d * (y - x))
                .sum::<f64>()
        };
        let score = change(&self.shape, &from.shape, &to.shape)
            + change(&self.time, &from.time, &to.time)
            + change(&self.service, &from.service, &to.service);
        if !score.is_finite() {
            return Err("nonfinite directional score".into());
        }
        Ok(score)
    }
}

// Keep the unmodified baseline as a fallback. Every candidate retains its
// layout index through sorting, filtering and exact rescoring.
fn price(indices: &[usize], evaluate: impl Fn(usize) -> Result<f64>) -> Result<Vec<(usize, f64)>> {
    // A cost tie must use the same original candidate order at every budget.
    let mut kept = indices.to_vec();
    kept.sort_unstable();
    kept.into_iter().map(|i| Ok((i, evaluate(i)?))).collect()
}

fn select(priced: &[(usize, f64)]) -> Result<(usize, f64)> {
    let ns: Vec<_> = priced.iter().map(|&(_, value)| value).collect();
    Ok(priced[choose(&ns)?])
}

pub fn shortlist(
    model: &Predictors,
    method: Method,
    points: &[Service<'_>],
    k: usize,
) -> Result<Vec<(usize, f64)>> {
    let anchor = model.fixed;
    if k == 0 || anchor >= points.len() {
        return Err("empty map budget or missing anchor".into());
    }
    let evaluate = |i: usize| model.estimate(method, &points[i].basis()?);
    if k == 1 {
        return Ok(vec![(anchor, evaluate(anchor)?)]);
    }
    if k >= points.len() {
        return (0..points.len()).map(|i| Ok((i, evaluate(i)?))).collect();
    }
    let from = &points[anchor];
    let derivative = Derivative::at(model, method, from, 1.)?;
    let mut options = Vec::new();
    for (i, target) in points.iter().enumerate() {
        if i != anchor {
            options.push((i, derivative.toward(from, target)?));
        }
    }
    options.sort_by(|a, b| a.1.total_cmp(&b.1).then(a.0.cmp(&b.0)));
    let candidates: Vec<_> = std::iter::once(anchor)
        .chain(options.into_iter().map(|(i, _)| i))
        .take(k)
        .collect();
    price(&candidates, |i| {
        if i == anchor {
            Ok(derivative.value)
        } else {
            evaluate(i)
        }
    })
}

pub fn validate(
    machine: &Machine,
    model: &Predictors,
    cases: &[Case],
    split: Split,
    file: &str,
) -> Result<()> {
    let mut log = BufWriter::new(File::create_new(file)?);
    writeln!(
        log,
        "groups\tpoints\tdepth\tmethod\tbudget\tlanes\tthreads\tpredicted_ns\tmeasured_ns\tbest_ns\tsearch_ns"
    )?;
    for case in cases.iter().filter(|c| c.work.split() == split) {
        let work = case.work;
        let points = case
            .layouts
            .iter()
            .map(|&layout| machine.sample(work, layout))
            .collect::<Result<Vec<_>>>()?;
        let best = case
            .measured
            .iter()
            .copied()
            .reduce(f64::min)
            .ok_or("empty layout set")?;
        for method in [Method::Parametric, Method::Neural, Method::Hybrid] {
            for k in [1, 2, 3, points.len()] {
                let start = Instant::now();
                let (i, predicted) = select(&shortlist(model, method, &points, k)?)?;
                let search_ns = start.elapsed().as_nanos();
                let layout = case.layouts[i];
                writeln!(
                    log,
                    "{}\t{}\t{}\t{method:?}\t{k}\t{}\t{}\t{}\t{}\t{best}\t{search_ns}",
                    work.groups,
                    work.points,
                    work.depth,
                    layout.lanes,
                    layout.threads,
                    predicted,
                    case.measured[i]
                )?;
            }
        }
    }
    log.flush()?;
    Ok(())
}

#[test]
fn filtered_candidates_keep_identity_and_input_tie_order() {
    let prices = [9.3, 1., 9.1, 8., 13.];
    let pick = |ids: &[usize]| select(&price(ids, |i| Ok(prices[i])).unwrap()).unwrap().0;
    assert_eq!(pick(&[4, 3, 0]), 3);
    assert_eq!(pick(&[2, 4, 0]), 0);
    assert_eq!(pick(&[3, 0, 4, 1, 2]), choose(&prices).unwrap());
}

#[test]
fn screen_keeps_the_baseline_and_rescores_every_selected_endpoint() {
    let projection = [0.05; 403];
    let model = Predictors {
        fixed: 2,
        analytic: Default::default(),
        neural: Default::default(),
        hybrid: Default::default(),
    };
    let points = [980., 300., 500., 180.].map(|issue| Service {
        shape: [1.; 12],
        time: [issue, 120., 100., 15.],
        projection: &projection,
        service: [1.; 11],
        raw: issue,
    });
    for method in [Method::Parametric, Method::Hybrid, Method::Neural] {
        let exact = shortlist(&model, method, &points, points.len()).unwrap();
        assert_eq!(exact.len(), points.len());
        assert_eq!(
            shortlist(&model, method, &points, usize::MAX).unwrap(),
            exact
        );
        for k in 1..points.len() {
            let kept = shortlist(&model, method, &points, k).unwrap();
            assert_eq!(kept.len(), k);
            assert!(kept.contains(&exact[model.fixed]));
            assert!(kept.windows(2).all(|p| p[0].0 < p[1].0));
            assert!(kept.iter().all(|p| *p == exact[p.0]));
        }
    }
    assert!(shortlist(&model, Method::Hybrid, &points, 0).is_err());
    assert!(shortlist(&model, Method::Hybrid, &points[..2], 2).is_err());
}
