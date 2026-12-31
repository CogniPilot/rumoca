//! Geometry-only log-linear baseline and a small residual. The Modelica
//! function defines the forward model, loss and all weight derivatives.

#[cfg(test)]
mod tests;

use crate::{
    kernel,
    observations::{Observation, quantile},
};
use anyhow::{Context, Result, ensure};
use rumoca_eval_solve::linalg::DenseMatrix;
use serde::Serialize;

pub use crate::inference::Model;
use crate::inference::{Features, WEIGHTS, check_kernel};

/// Accumulate normal equations one sample at a time and share the factor
/// across targets. Each result column holds the weights of a single target.
pub(crate) fn fit_columns<const N: usize, const M: usize>(
    samples: impl IntoIterator<Item = ([f64; N], [f64; M])>,
) -> Option<[[f64; N]; M]> {
    let mut normal = DenseMatrix::zeros(N, N);
    let mut rhs = DenseMatrix::zeros(N, M);
    for (features, targets) in samples {
        normal.add_outer_product(&features, &features)?;
        rhs.add_outer_product(&features, &targets)?;
    }
    let factor = normal.lu();
    let mut weights = [[0.; N]; M];
    for (column, target) in weights.iter_mut().enumerate() {
        target.copy_from_slice(rhs.column(column));
        factor.solve_mut(target).then_some(())?;
    }
    Some(weights)
}

impl Model {
    fn sample(&self, x: Features, target: [f64; 2]) -> Result<[f64; 147]> {
        let mut p = self.parameters(x, true);
        p[168..].copy_from_slice(&target);
        let mut out = [0.; kernel::Y_LEN];
        kernel::refresh_algebraics(0., &mut out, &p).map_err(|e| anyhow::anyhow!("{e:?}"))?;
        ensure!(out.iter().all(|v| v.is_finite()), "Non-finite roof result");
        Ok(out)
    }

    fn regress(&mut self, rows: &[(Features, [f64; 2])]) -> Result<()> {
        let samples = rows.iter().map(|&(raw, [hi, lo])| {
            let [a, b, c, d, ..] = self.normalize(raw);
            let slope = ((hi - lo) / 0.35 - 1.).clamp(-0.95, 0.95).atanh();
            ([a, b, c, d], [hi, slope])
        });
        let weights = fit_columns(samples).context("Singular footprint regression")?;
        self.baseline.copy_from_slice(weights.as_flattened());
        Ok(())
    }

    fn gradient(&self, rows: &[(Features, [f64; 2])]) -> Result<[f64; WEIGHTS]> {
        let mut gradient = [0.; WEIGHTS];
        for &(x, target) in rows {
            let out = self.sample(x, target)?;
            for (sum, dy) in gradient.iter_mut().zip(&out[3..]) {
                *sum += dy;
            }
        }
        Ok(gradient)
    }

    /// Fixed full-batch Adam steps without holdout-dependent stopping.
    fn optimize(&mut self, rows: &[(Features, [f64; 2])]) -> Result<()> {
        let mut first = [0.; WEIGHTS];
        let mut second = [0.; WEIGHTS];
        for epoch in 1..=100 {
            let gradient = self.gradient(rows)?;
            let step = 0.02 * (1. - 0.999_f64.powi(epoch)).sqrt() / (1. - 0.9_f64.powi(epoch));
            for (i, w) in self.weights.iter_mut().enumerate() {
                let g = gradient[i] / rows.len() as f64 + 0.001 * *w;
                first[i] = 0.9 * first[i] + 0.1 * g;
                second[i] = 0.999 * second[i] + 0.001 * g * g;
                *w -= step * first[i] / (second[i].sqrt() + 1e-8);
            }
        }
        Ok(())
    }
}

pub fn train(data: &[Option<Observation>]) -> Result<Model> {
    check_kernel()?;
    let rows: Vec<_> = data
        .iter()
        .flatten()
        .filter_map(|row| Some((row.input, row.reference?.map(f64::ln))))
        .collect();
    ensure!(rows.len() >= WEIGHTS, "Not enough usable roofs");
    let n = rows.len() as f64;
    let mut mean = [0.; 16];
    let mut scale = [1.; 16];
    for i in 1..16 {
        mean[i] = rows.iter().map(|(x, _)| x[i]).sum::<f64>() / n;
        let std = (rows
            .iter()
            .map(|(x, _)| (x[i] - mean[i]).powi(2))
            .sum::<f64>()
            / n)
            .sqrt();
        if std > 1e-8 {
            scale[i] = std;
        }
    }
    let mut seed = 1729_u64;
    let weights = (0..WEIGHTS)
        .map(|_| {
            seed = seed.wrapping_mul(6364136223846793005).wrapping_add(1);
            ((seed >> 32) as f64 / u32::MAX as f64 - 0.5) * 0.32
        })
        .collect();
    let mut model = Model {
        mean,
        scale,
        weights,
        baseline: [0.; 8],
    };
    model.regress(&rows)?;
    model.optimize(&rows)?;
    Ok(model)
}

#[derive(Serialize)]
pub struct Stats {
    mae_m: f64,
    median_m: f64,
    p95_m: f64,
}

fn stats(mut errors: Vec<f64>) -> Stats {
    errors.sort_unstable_by(f64::total_cmp);
    Stats {
        mae_m: errors.iter().sum::<f64>() / errors.len() as f64,
        median_m: quantile(&errors, 0.5),
        p95_m: quantile(&errors, 0.95),
    }
}

pub fn scores(model: &Model, data: &[Option<Observation>], correct: bool) -> Result<[Stats; 2]> {
    let mut upper = Vec::new();
    let mut lower = Vec::new();
    for obs in data.iter().flatten() {
        let Some([high, low]) = obs.reference else {
            continue;
        };
        let [a, b] = model.heights(obs.input, correct)?;
        upper.push((a - high).abs());
        lower.push((b - low).abs());
    }
    ensure!(!upper.is_empty(), "No reference samples");
    Ok([stats(upper), stats(lower)])
}
